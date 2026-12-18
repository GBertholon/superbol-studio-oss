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
open Types

(* Outcome of the insertion of a breakpoint *)
type breakpoint_status =
  | Inserted
  | Pending  (* Its COBOL file is not in the source map yet *)
  | Rejected of string  (* With the reason *)

(* [add ctx breakpoint] inserts [breakpoint] in GDB, at the C location of
   its COBOL location, and returns the status of [breakpoint] *)
let add (ctx : Context.t) (breakpoint : Breakpoint.t) =
  let gdb_loc =
    match breakpoint.location with
    | Function fun_name -> Ok fun_name
    | FileLine { file; line } ->
        begin match Source_map.get_line_c ctx.map file line with
          | Some sline -> Ok (sline.c_file ^ ":" ^ string_of_int sline.c_line)
          | None when Source_map.has_file_cobol ctx.map file ->
              (* TODO: move the breakpoint to the next statement *)
              Error (Rejected "No COBOL statement on this line")
          | None ->
              Log.debug ctx.logger (fun k ->
                  k "breakpoint kept pending, for a source file not loaded \
                     yet: %s:%d" file line);
              ctx.pending_breakpoints <-
                Breakpoint.Set.add breakpoint ctx.pending_breakpoints;
              Error Pending
        end
  in
  match gdb_loc with
  | Error status -> Lwt.return status
  | Ok gdb_loc ->
      let temporary, ignore_count =
        match breakpoint.count_condition with
        | None | Some "" -> (false, None)
        | Some count ->
            let at_least = String.starts_with ~prefix:">" count in
            let count =
              if at_least then String.sub count 1 (String.length count - 1)
              else count
            in
            (* The ignore count of GDB is the number of hits to skip *)
            begin match int_of_string_opt count with
              | Some count when at_least && count >= 0 ->
                  (* Stop on every hit after the [count]th *)
                  (false, Some count)
              | Some count when count >= 1 ->
                  (* Stop on the [count]th hit only *)
                  (true, Some (count - 1))
              | _ -> (true, None) (* Invalid condition: temporary bp *)
            end
      in
      let condition =
        match breakpoint.condition with
        | None | Some "" -> None
        | condition -> condition
      in
      begin match%lwt
          Gdb_lwt.Commands.break_insert ctx.gdb ~temporary ?ignore_count
            ?condition ~pending:true gdb_loc
        with
        | exception Gdb_lwt.Commands.Error msg -> Lwt.return (Rejected msg)
        | number ->
            ctx.breakpoints <- IntMap.add number breakpoint ctx.breakpoints;
            begin match breakpoint.location with
              | FileLine { file; _ } ->
                  ctx.breakpoints_in_file <-
                    StringMap.update file
                      (fun numbers ->
                         Some (number :: Option.value ~default:[] numbers))
                      ctx.breakpoints_in_file
              | Function _ ->
                  ctx.function_breakpoints <- number :: ctx.function_breakpoints
            end;
            Lwt.return Inserted
      end

let is_breakpoint_for_file file (bp : Breakpoint.t) =
  match bp.location with
  | FileLine { file = f; line = _ } when file = f -> true
  | FileLine _ | Function _ -> false

(* [clear_file ctx file] deletes the breakpoints in the COBOL [file] *)
let clear_file (ctx : Context.t) file =
  let file_breakpoints =
    Option.value ~default:[] (StringMap.find_opt file ctx.breakpoints_in_file)
  in
  let%lwt () = Gdb_lwt.Commands.break_delete ctx.gdb file_breakpoints in
  ctx.breakpoints <-
    List.fold_left
      (fun map breakpoint_number -> IntMap.remove breakpoint_number map)
      ctx.breakpoints file_breakpoints;
  ctx.breakpoints_in_file <- StringMap.remove file ctx.breakpoints_in_file;
  ctx.pending_breakpoints <-
    Breakpoint.Set.filter
      (fun bp -> not (is_breakpoint_for_file file bp))
      ctx.pending_breakpoints;
  Lwt.return_unit

(* [clear_functions ctx] deletes the function breakpoints *)
let clear_functions (ctx : Context.t) =
  let%lwt () = Gdb_lwt.Commands.break_delete ctx.gdb ctx.function_breakpoints in
  ctx.breakpoints <-
    List.fold_left
      (fun map breakpoint_number -> IntMap.remove breakpoint_number map)
      ctx.breakpoints ctx.function_breakpoints;
  ctx.function_breakpoints <- [];
  Lwt.return_unit

(* Inserts the pending breakpoints whose COBOL file is now known *)
let reload (ctx : Context.t) =
  let pending = ctx.pending_breakpoints in
  ctx.pending_breakpoints <- Breakpoint.Set.empty;
  Lwt_list.iter_p
    (fun breakpoint ->
       match%lwt add ctx breakpoint with
       | Inserted | Pending -> Lwt.return_unit
       | Rejected msg ->
           Log.warn ctx.logger (fun k -> k "Breakpoint rejected: %s" msg);
           Lwt.return_unit)
    (Breakpoint.Set.elements pending)

(* [on_libraries ctx ~added ~removed] updates the source map with the
   libraries [added] and [removed] by the program, then inserts the pending
   breakpoints *)
let on_libraries (ctx : Context.t) ~added ~removed =
  let process_libs libs msg update_fun =
    List.fold_left
      (fun changed lib ->
         Log.debug ctx.logger (fun k -> k "%s library: %s" msg lib);
         let map, res = update_fun ctx.map lib in
         ctx.map <- map;
         changed || res)
      false libs
  in
  let added = process_libs added "loaded" Source_map.add_lib in
  let removed = process_libs removed "unloaded" Source_map.rem_lib in
  if added || removed then begin
    Log.debug ctx.logger (fun k ->
        k "Source map updated\n %a" Source_map.print ctx.map);
    reload ctx
  end
  else Lwt.return_unit
