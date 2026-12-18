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

open EzCompat
open Gdb_lwt.Types

(* Top frame of the PERFORM stack in the selected GDB frame, or [None] if that
   frame is not in the C code of a COBOL program *)
let current_perform_frame (ctx : Context.t) =
  try%lwt
    let%lwt stack =
      Gdb_lwt.Commands.data_evaluate_expression ctx.gdb "&frame_stack"
    in
    let%lwt depth =
      Gdb_lwt.Commands.data_evaluate_expression ctx.gdb
        "frame_ptr - frame_stack"
    in
    Lwt.return
      (Option.map (fun depth -> Context.{ stack; depth })
         (int_of_string_opt depth))
  with Gdb_lwt.Commands.Error _ -> Lwt.return None

(* Runs until the paragraph performed at [depth] of the PERFORM stack returns,
   i.e. until the return label recorded in its frame is reached. Like
   [exec_finish], this also stops if the C function of the program returns
   first (e.g. on GOBACK from the performed paragraph). *)
let run_until_perform_returns (ctx : Context.t) depth =
  Gdb_lwt.Commands.exec_until ctx.gdb
    (Printf.sprintf "*frame_stack[%d].return_address_ptr" depth)

let continue (ctx : Context.t) =
  ctx.step_action <- Continue;
  Gdb_lwt.Commands.exec_continue ctx.gdb

(* Executes the statement, then pauses at the next one: called programs and
   performed paragraphs execute entirely *)
let step_over (ctx : Context.t) =
  let%lwt perform_frame = current_perform_frame ctx in
  let%lwt frame = Gdb_lwt.Commands.stack_info_frame ctx.gdb in
  let c_location =
    match frame.file, frame.line with
    | Some file, Some line -> Some (file, line)
    | _ -> None
  in
  let%lwt stack_depth = Gdb_lwt.Commands.stack_info_depth ctx.gdb in
  ctx.step_action <-
    Stop_after_statement
      {
        statement =
          Option.map
            (fun perform_frame -> Context.{ perform_frame; c_location })
            perform_frame;
        stack_depth;
      };
  (* exec-next follows the jumps to performed paragraphs, which are in the
     same C function: [handle_step_end] skips them *)
  Gdb_lwt.Commands.exec_next ctx.gdb

(* Executes the statement, then pauses at the next one: goes into called
   programs and performed paragraphs *)
let step_into (ctx : Context.t) =
  ctx.step_action <- Stop_at_next_statement;
  Gdb_lwt.Commands.exec_step ctx.gdb

(* Executes the rest of the performed paragraph, or of the program if no
   paragraph is performed, then pauses at the next statement *)
let step_out (ctx : Context.t) =
  let%lwt stack_depth = Gdb_lwt.Commands.stack_info_depth ctx.gdb in
  match%lwt current_perform_frame ctx with
  | Some perform_frame when perform_frame.depth > 0 ->
      (* Proceed as if stepping over the PERFORM statement that led here: this
         also skips the next iterations of that PERFORM *)
      ctx.step_action <-
        Stop_after_statement
          {
            statement =
              Some
                {
                  perform_frame =
                    { perform_frame with depth = perform_frame.depth - 1 };
                  c_location = None;
                };
            stack_depth;
          };
      run_until_perform_returns ctx perform_frame.depth
  | _ ->
      (* Proceed as if stepping over the CALL statement that led here *)
      ctx.step_action <-
        Stop_after_statement { statement = None; stack_depth = stack_depth - 1 };
      Gdb_lwt.Commands.exec_finish ctx.gdb

(* [resume_step_action ctx] carries on the step action after a stop that does
   not end it, and returns [true]; it returns [false] if the action has no GDB
   command to carry on with ([Stop_anywhere]) *)
let resume_step_action (ctx : Context.t) =
  let resume_with command =
    let%lwt () = command ctx.gdb in
    Lwt.return true
  in
  match ctx.step_action with
  | Stop_anywhere -> Lwt.return false
  | Continue -> resume_with Gdb_lwt.Commands.exec_continue
  | Stop_at_next_statement -> resume_with Gdb_lwt.Commands.exec_step
  | Stop_after_statement { stack_depth; _ } ->
      let%lwt depth = Gdb_lwt.Commands.stack_info_depth ctx.gdb in
      if depth > stack_depth then
        (* Stopped in a function called by the statement (e.g. on the loading
           of a library, which GDB reports in the loader on Windows, where
           [exec_next] would step through the loader function by function):
           return to the frame of the step *)
        let%lwt () =
          Gdb_lwt.Commands.stack_select_frame ctx.gdb (depth - stack_depth - 1)
        in
        resume_with Gdb_lwt.Commands.exec_finish
      else resume_with Gdb_lwt.Commands.exec_next

(* [handle_step_end ctx ~frame] carries on the step action after the end of a
   GDB step at [frame], unless the action ends there. It returns [true] if the
   program has been resumed. *)
let handle_step_end (ctx : Context.t) ~(frame : frame) =
  match frame.file, frame.line with
  | Some file, Some line when Source_map.has_line_cobol ctx.map file line ->
      begin match ctx.step_action with
        | Stop_after_statement { statement = Some stepped; _ } ->
            begin match%lwt current_perform_frame ctx with
              | Some { stack; depth }
                when stack = stepped.perform_frame.stack
                  && depth > stepped.perform_frame.depth ->
                  (* In a paragraph performed, directly or not, by the
                     statement stepped over: skip the rest of it *)
                  let%lwt () =
                    run_until_perform_returns ctx
                      (stepped.perform_frame.depth + 1)
                  in
                  Lwt.return true
              | Some perform_frame
                when perform_frame = stepped.perform_frame
                  && stepped.c_location = Some (file, line) ->
                  (* Back at the start of the statement stepped over: this
                     happens on each iteration of PERFORM ...
                     TIMES|UNTIL|VARYING, whose loop header is the first line
                     of the statement *)
                  resume_step_action ctx
              | _ -> Lwt.return false
            end
        | Stop_anywhere | Continue | Stop_at_next_statement
        | Stop_after_statement { statement = None; _ } ->
            Lwt.return false
      end
  | _ ->
      (* The PERFORM stack may be inaccurate outside COBOL statements (e.g.
         right at a return label, before [frame_ptr--]): it is only checked on
         COBOL statements *)
      resume_step_action ctx

(* Runs the launched program, or resumes the attached one *)
let start (ctx : Context.t) =
  ctx.started <- true;
  match ctx.debuggee_kind with
  | Launched ->
      ctx.step_action <- Continue;
      Gdb_lwt.Commands.exec_run ctx.gdb
  | Attached -> continue ctx (* TODO: Maybe step to the next COBOL instruction instead? *)

(* [handle_spurious_stop ctx ~reason ~frame] hides the stop of the program for
   [reason] at [frame] if it is not to be shown to the user: an intermediate
   stop of the step action, or the hit of a function breakpoint, after which
   the program is resumed, or a stop before the program is started. It returns
   [true] if the stop is hidden. Otherwise, the step action ends. *)
let handle_spurious_stop (ctx : Context.t) ~reason ~frame =
  let%lwt spurious =
    match reason with
    | _ when not ctx.started ->
        (* We get a stop event before configuration is over on attach: hide
           it *)
        Lwt.return true
    | Signal_received | Exited_normally | Exited _ -> Lwt.return false
    | Breakpoint_hit { breakpoint_number } ->
        begin match
            IntMap.find_opt breakpoint_number ctx.breakpoints
          with
          | Some { location = Function _; _ } ->
              (* Function breakpoints stop at the start of the C function,
                 before its first COBOL statement *)
              let%lwt () = step_into ctx in
              Lwt.return true
          | Some { location = FileLine _; _ } | None ->
              (* Breakpoints interrupt any step action, even outside COBOL
                 code (e.g. a breakpoint inserted from the debug console) *)
              Lwt.return false
        end
    | Location_reached | End_stepping_range | Function_finished ->
        handle_step_end ctx ~frame
    | Solib_event { added; removed } ->
        let%lwt () = Breakpoints.on_libraries ctx ~added ~removed in
        resume_step_action ctx
    | Other reason ->
        Log.warn ctx.logger (fun k -> k "Unimplemented stop reason: %s" reason);
        Lwt.return false
  in
  if not spurious then ctx.step_action <- Stop_anywhere;
  Lwt.return spurious
