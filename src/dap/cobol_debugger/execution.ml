(**************************************************************************)
(*                                                                        *)
(*                        SuperBOL OSS Studio                             *)
(*                                                                        *)
(*                                                                        *)
(*  Copyright (c) 2026 OCamlPro SAS                                       *)
(*                                                                        *)
(*  All rights reserved.                                                  *)
(*  This source code is licensed under the MIT license found in the       *)
(*  LICENSE.md file in the root directory of this source tree.            *)
(*                                                                        *)
(*                                                                        *)
(**************************************************************************)

open Gdb_lwt.Types

(* C line after the PERFORM of the line of the current frame, if any *)
let current_perform_end (ctx : Context.t) =
  let%lwt frame = Gdb_lwt.Commands.stack_info_frame ctx.gdb in
  let file = Option.value ~default:"" frame.file in
  let line = Option.value ~default:(-1) frame.line in
  match Source_map.has_line_subroutine ctx.map file line with
  | -1 -> Lwt.return None
  | c_line -> Lwt.return (Some c_line)

let continue (ctx : Context.t) =
  ctx.last_step <- Continue;
  Gdb_lwt.Commands.exec_continue ctx.gdb

let step_over (ctx : Context.t) =
  ctx.last_step <- Step_over;
  match%lwt current_perform_end ctx with
  | None -> Gdb_lwt.Commands.exec_next ctx.gdb
  | Some c_line -> Gdb_lwt.Commands.exec_until ctx.gdb (string_of_int c_line)

let step_into (ctx : Context.t) =
  ctx.last_step <- Step_into;
  let%lwt () =
    match%lwt current_perform_end ctx with
    | None -> Lwt.return_unit
    | Some c_line ->
        let%lwt _number =
          Gdb_lwt.Commands.break_insert ctx.gdb ~temporary:true
            (string_of_int c_line)
        in
        Lwt.return_unit
  in
  Gdb_lwt.Commands.exec_step ctx.gdb

let step_out (ctx : Context.t) =
  ctx.last_step <- Step_out;
  Gdb_lwt.Commands.exec_finish ctx.gdb

(* Repeats the last step *)
let resume (ctx : Context.t) =
  match ctx.last_step with
  | Continue -> continue ctx
  | Step_over -> step_over ctx
  | Step_into -> step_into ctx
  | Step_out -> step_out ctx

(* Runs the launched program, or resumes the attached one *)
let start (ctx : Context.t) =
  ctx.started <- true;
  match ctx.debuggee_kind with
  | Launched -> Gdb_lwt.Commands.exec_run ctx.gdb
  | Attached -> continue ctx (* TODO: Maybe step to the next COBOL instruction instead? *)

(* [on_stopped ctx ~reason ~frame] is [true] if the stop is to be shown to
   the user. Otherwise the program has been resumed: it stopped in C code
   without COBOL line, or on a library event. *)
let on_stopped (ctx : Context.t) ~reason ~frame =
  let file = Option.value ~default:"" frame.file in
  let line = Option.value ~default:(-1) frame.line in
  let has_line_cobol = Source_map.has_line_cobol ctx.map file line in
  match reason with
  | _ when not ctx.started ->
      (* We get a stop event before configuration is over on attach: hide it *)
      Lwt.return false
  | Signal_received | Exited_normally | Exited _ -> Lwt.return true
  | Breakpoint_hit _ | Location_reached | End_stepping_range | Function_finished
    when has_line_cobol ->
      Lwt.return true
  | Other reason when has_line_cobol ->
      Log.warn ctx.logger (fun k -> k "Unimplemented stop reason: %s" reason);
      Lwt.return true
  | Breakpoint_hit { temporary } ->
      let%lwt () =
        if ctx.last_step = Continue && temporary then
          resume ctx
        else
          step_over ctx
      in
      Lwt.return false
  | Location_reached ->
      let%lwt () = step_over ctx in
      Lwt.return false
  | End_stepping_range | Function_finished ->
      let%lwt () = resume ctx in
      Lwt.return false
  | Solib_event { added; removed } ->
      let%lwt () = Breakpoints.on_libraries ctx ~added ~removed in
      let%lwt () = resume ctx in
      Lwt.return false
  | Other _ ->
      let%lwt () = continue ctx in
      Lwt.return false
