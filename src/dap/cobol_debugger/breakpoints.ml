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

open Types

(* [add ctx breakpoint] inserts [breakpoint] in GDB, at the C location of
   its COBOL location. It is [None] if [breakpoint] was already inserted, or if
   it is pending: its COBOL file is not in the source map yet. *)
(* TODO: add in map according to input data file/line/fun *)
let add (ctx : Context.t) (breakpoint : Breakpoint.t) =
  if Breakpoint.Map.mem breakpoint ctx.breakpoints then
    Lwt.return None
  else
    let loc_opt =
      match breakpoint.location with
      | Function fun_name -> Some fun_name
      | FileLine { file; line } -> (
          match Source_map.get_line_c ctx.map file line with
          | Some sline ->
              Some (sline.c_file ^ ":" ^ string_of_int sline.c_line)
          | None ->
              Log.debug ctx.logger (fun k ->
                  k "breakpoint kept pending, for a source file not loaded \
                     yet: %s:%d" file line);
              ctx.pending_breakpoints <-
                Breakpoint.Set.add breakpoint ctx.pending_breakpoints;
              None)
    in
    match loc_opt with
    | None -> Lwt.return None
    | Some location ->
        let temporary, ignore_count =
          match breakpoint.count_condition with
          | None | Some "" -> (false, None)
          | Some count when Util.is_numeric count ->
              (true, Some (int_of_string count))
          | Some count when count.[0] = '>' ->
              let count = String.sub count 1 (String.length count - 1) in
              if Util.is_numeric count then (false, Some (int_of_string count))
              else (true, None) (* Invalid condition: temporary bp *)
          | Some _count -> (true, None) (* Invalid condition: temporary bp *)
        in
        let condition =
          match breakpoint.condition with
          | None | Some "" -> None
          | condition -> condition
        in
        let%lwt number =
          Gdb_lwt.Commands.break_insert ctx.gdb ~temporary ?ignore_count ?condition
            ~pending:true location
        in
        ctx.breakpoints <- Breakpoint.Map.add breakpoint number ctx.breakpoints;
        Lwt.return (Some breakpoint)

(* [clear_file ctx file] deletes the breakpoints in the COBOL [file] *)
let clear_file (ctx : Context.t) file =
  let is_breakpoint_for_file file (bp : Breakpoint.t) =
    match bp.location with
    | FileLine { file = f; line = _ } when file = f -> true
    | FileLine _ | Function _ -> false
  in
  let to_delete, remaining =
    Breakpoint.Map.fold
      (fun (bp : Breakpoint.t) n (del, rem) ->
         if is_breakpoint_for_file file bp then (n :: del, rem)
         else (del, Breakpoint.Map.add bp n rem))
      ctx.breakpoints ([], Breakpoint.Map.empty)
  in
  let%lwt () = Gdb_lwt.Commands.break_delete ctx.gdb to_delete in
  ctx.breakpoints <- remaining;
  ctx.pending_breakpoints <-
    Breakpoint.Set.filter
      (fun bp -> not (is_breakpoint_for_file file bp))
      ctx.pending_breakpoints;
  Lwt.return_unit

(* Inserts the pending breakpoints whose COBOL file is now known *)
let reload (ctx : Context.t) =
  let pending = ctx.pending_breakpoints in
  ctx.pending_breakpoints <- Breakpoint.Set.empty;
  let%lwt _added =
    Lwt_list.map_p (add ctx) (Breakpoint.Set.elements pending)
  in
  Lwt.return_unit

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
