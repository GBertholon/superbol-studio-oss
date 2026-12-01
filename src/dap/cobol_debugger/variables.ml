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

(* TODO: an exception of this library, rather than that of GDB errors *)
let error fmt =
  Format.kasprintf (fun s -> raise (Gdb_lwt.Commands.Error s)) fmt

(* Name of the current function, in lowercase as in [Source_map], or [None]
   if unknown *)
let current_function (ctx : Context.t) =
  try%lwt
    let%lwt frame = Gdb_lwt.Commands.stack_info_frame ctx.gdb in
    Lwt.return (Option.map String.lowercase_ascii frame.func)
  with _exn -> Lwt.return None

(* Global "storage" symbols (i.e. those starting with b_), by file *)
let global_storage_symbols (ctx : Context.t) =
  Gdb_lwt.Commands.symbol_info_variables ctx.gdb ~name:"^b_[0-9]*$"

(* Local "storage" variables (i.e. those starting with b_) of [frame] in
   [thread], with their values *)
let local_storage (ctx : Context.t) ~thread ~frame =
  match%lwt current_function ctx with
  | None -> Lwt.return []
  | Some fun_name ->
      let%lwt variables =
        Gdb_lwt.Commands.stack_list_variables ctx.gdb ~thread ~frame
      in
      variables
      |> List.filter_map (fun (c_name, value) ->
          if String.starts_with ~prefix:"b_" c_name then
            Source_map.find_local_by_c ctx.map fun_name c_name
            |> Option.map (fun dv ->
                Debugger_variable.set_value dv value;
                dv)
          else None)
      |> Lwt.return

(* [eval ctx dv ?thread_id ?frame_level ()] updates the value of [dv];
   [thread_id] 0 is the global scope *)
let rec eval (ctx : Context.t) (dv : Debugger_variable.t) ?(thread_id = 0)
    ?(frame_level = 0) () =
  let thread, frame =
    if thread_id <> 0 then (Some thread_id, Some frame_level) else (None, None)
  in
  let expression =
    if ctx.has_cob_get_field_str && dv.is_field then
      "(char *)cob_get_field_str_buffered(&" ^ dv.c_name ^ ")"
    else if dv.is_field then dv.c_name ^ ".data"
    else dv.c_name
  in
  (* NOTE: cob_get_field_str added (06/2020) in GC 3.1 (12/2020) *)
  let re = Str.regexp_string "No symbol \"cob_get_field_str_buffered\"" in
  match%lwt
    Gdb_lwt.Commands.data_evaluate_expression ctx.gdb ?thread ?frame expression
  with
  | value ->
      begin if ctx.has_cob_get_field_str && dv.is_field then
          Debugger_variable.set_value_preformatted dv value
        else Debugger_variable.set_value dv value
      end;
      Lwt.return_unit
  | exception Gdb_lwt.Commands.Error msg when Util.matches re msg ->
      ctx.has_cob_get_field_str <- false;
      eval ctx dv ~thread_id ~frame_level ()
  | exception exn ->
      Log.warn ctx.logger (fun k -> k "Failed to evaluate %s: %s" dv.c_name
                   (Printexc.to_string exn));
      raise exn

(* Finds a local variable by its C name, and evaluates it *)
let eval_local_c (ctx : Context.t) c_name =
  match%lwt current_function ctx with
  | None -> Lwt.return None
  | Some fun_name ->
      match Source_map.find_local_by_c ctx.map fun_name c_name with
      | Some dv ->
          let%lwt () = eval ctx dv () in
          Lwt.return (Some dv)
      | None -> Lwt.return None

(* Finds a global variable by its C name, and evaluates it *)
let eval_global_c (ctx : Context.t) c_name =
  match Source_map.find_global_by_c ctx.map c_name with
  | Some dv ->
      let%lwt () = eval ctx dv () in
      Lwt.return (Some dv)
  | None -> Lwt.return None

(* Finds a global symbol by its C name, and evaluates it *)
let eval_global_symbol (ctx : Context.t) (s : Localized_symbol.t) =
  match Source_map.find_global_by_c ctx.map ~c_file:s.filename s.symbol.name with
  | Some v ->
      let%lwt () = eval ctx v () in
      Lwt.return v
  | None ->
      (* NOTE: a rejected promise, as callers evaluate several symbols *)
      Lwt.fail (Gdb_lwt.Commands.Error ("Unknown symbol: " ^ s.symbol.name))

(* Evaluates the COBOL variable [expression]; [thread_id] 0 is the global
   scope *)
let eval_expression (ctx : Context.t) expression ~thread_id ~frame_level =
  match%lwt current_function ctx with
  | None -> Lwt.return None
  | Some fun_name ->
      (* TODO: finish the parse expression feature *)
      let dv_opt =
        match Source_map.find_local_by_cobol ctx.map fun_name expression with
        | None -> Source_map.find_global_by_cobol ctx.map expression
        | dv_opt -> dv_opt
      in
      match dv_opt with
      | None -> Lwt.return None
      | Some dv ->
          let%lwt () = eval ctx dv ~thread_id ~frame_level () in
          Lwt.return (Some dv.value)

(* [set ctx dv raw_value] assigns [raw_value] to [dv], and returns the
   areas of the client to refresh *)
let rec set (ctx : Context.t) (dv : Debugger_variable.t) raw_value =
  let cleaned_raw_value = Util.clean_raw_value raw_value in
  (* C string literal *)
  let c_string s = "\"" ^ Util.escape s ^ "\"" in
  let assign () =
    if dv.attribute.type_ = INTEGER then
      Gdb_lwt.Commands.gdb_set_var ctx.gdb dv.c_name cleaned_raw_value
    else
      let expression =
        if ctx.has_cob_put_field_str && dv.is_field then
          "(int)cob_put_field_str(&" ^ dv.c_name ^ ", "
          ^ c_string cleaned_raw_value ^ ")"
        else
          let final_value = Debugger_variable.format_value dv cleaned_raw_value in
          let c_name = if dv.is_field then dv.c_name ^ ".data" else dv.c_name in
          "(void)strncpy(" ^ c_name ^ ", " ^ c_string final_value ^ ", "
          ^ string_of_int dv.size ^ ")"
      in
      let%lwt _value =
        Gdb_lwt.Commands.data_evaluate_expression ctx.gdb expression
      in
      Lwt.return_unit
  in
  (* NOTE: cob_put_field_str added (06/2020) in GC 3.1 (12/2020) *)
  let re = Str.regexp_string "No symbol \"cob_put_field_str\"" in
  match%lwt assign () with
  | () ->
      if dv.parent <> None || Debugger_variable.has_children dv then
        Lwt.return [ "variables" ]
      else Lwt.return []
  | exception Gdb_lwt.Commands.Error msg when Util.matches re msg ->
      ctx.has_cob_put_field_str <- false;
      set ctx dv raw_value
  | exception exn ->
      Log.warn ctx.logger (fun k -> k "Failed to set cob field value on %s: %s" dv.c_name
                   (Printexc.to_string exn));
      raise exn

let set_local find_func (ctx : Context.t) name raw_value =
  let%lwt fun_name_opt = current_function ctx in
  match Option.bind fun_name_opt (fun fun_name -> find_func ctx.map fun_name name) with
  | Some dv -> set ctx dv raw_value
  | None -> error "Local variable not found: %s" name

(* Assigns [raw_value] to the local variable named [cob_name] in COBOL *)
let set_local_cobol ctx cob_name raw_value =
  set_local Source_map.find_local_by_cobol ctx cob_name raw_value

(* Assigns [raw_value] to the local variable named [c_name] in C *)
let set_local_c ctx c_name raw_value =
  set_local Source_map.find_local_by_c ctx c_name raw_value

(* Assigns [raw_value] to the global variable named [c_name] in C *)
let set_global_c (ctx : Context.t) c_name raw_value =
  match Source_map.find_global_by_c ctx.map c_name with
  | Some dv -> set ctx dv raw_value
  | None -> error "Global variable not found: %s" c_name

(* Global variable named [cob_name] in COBOL, in the C file of [c_name] if
   it has the form ['file'::name] *)
let lookup_global_cobol_with_c_name (ctx : Context.t) cob_name c_name =
  let re_file = Str.regexp {|^'\([^']+\)'::.*$|} in
  let c_file =
    if Util.matches re_file c_name then Some (Util.group c_name 1) else None
  in
  Source_map.find_global_by_cobol ctx.map ?c_file cob_name
