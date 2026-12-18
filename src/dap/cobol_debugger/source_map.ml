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

type line = {
  cob_file : string;
  cob_line : int;
  c_file : string;
  c_line : int;
  root_c_file : string;
  fun_name : string;
  cobol_line : string; (* used by stack trace to show cobol code *)
}

type t = {
  cwd : string;
  source_dirs : string list;
  c_to_cob : line IntMap.t StringMap.t;
  cob_to_c : line IntMap.t StringMap.t;
  vars_by_cobol : Debugger_variable.t StringMap.t;
  vars_by_c : Debugger_variable.t StringMap.t;
  attributes : Attribute.t StringMap.t;
  data_storages : Debugger_variable.t StringMap.t;
  loaded_libs : StringSet.t;
}

let empty =
  {
    cwd = "";
    source_dirs = [];
    c_to_cob = StringMap.empty;
    cob_to_c = StringMap.empty;
    vars_by_cobol = StringMap.empty;
    vars_by_c = StringMap.empty;
    attributes = StringMap.empty;
    data_storages = StringMap.empty;
    loaded_libs = StringSet.empty;
  }

let global_namespace = "<global>"
let scope a b = a ^ "." ^ b (* for namespaces, attributes and COBOL idents *)
let c_scope a b = a ^ "::" ^ b (* for C variables *)

let add_line_aux map key_file key_line line =
  StringMap.update key_file
    (function
      | None -> Some (IntMap.singleton key_line line)
      | Some imap ->
          Some
            (IntMap.update key_line
               (function
                 | None -> Some line
                 | Some l -> Some (if l = line then l else line))
               imap))
    map

let add_line sm line =
  {
    sm with
    c_to_cob = add_line_aux sm.c_to_cob line.c_file line.c_line line;
    cob_to_c = add_line_aux sm.cob_to_c line.cob_file line.cob_line line;
  }

let filter_lines_aux map f =
  StringMap.filter_map
    (fun _key_file imap ->
       let imap' = IntMap.filter (fun _key_line line -> f line) imap in
       if IntMap.is_empty imap' then None else Some imap')
    map

let filter_lines sm f =
  {
    sm with
    c_to_cob = filter_lines_aux sm.c_to_cob f;
    cob_to_c = filter_lines_aux sm.cob_to_c f;
  }

(* On Windows, the same file may be named in several ways: with either
   separator, any case, or short (8.3) directory names, by GDB, the client,
   and the generated C files. [normalize_filename f] is then the real path of
   the file [f] (with backslashes, long names and their actual case), or [f]
   with backslashes if it does not exist. It is [f] on other systems. *)
let normalize_filename =
  let cache = Hashtbl.create 17 in
  fun f ->
    if f = "" || not Sys.win32 then f
    else
      match Hashtbl.find_opt cache f with
      | Some path -> path
      | None -> (
          let f' = String.map (function '/' -> '\\' | c -> c) f in
          match Unix.realpath f' with
          | path ->
              Hashtbl.add cache f path;
              path
          | exception Unix.Unix_error _ -> f')

(* returns only the filename (no path) *)
let get_c_file f = Filename.remove_extension (Filename.basename f) ^ ".c"

let cob_encode_invalid_chars s =
  (* TODO: mimick libcob:encode_invalid_char *)
  Str.global_replace (Str.regexp_string "-") "__" s

let lookup_line_in_cobol_file =
  let current_cobol_filename = ref "" in
  let current_cobol_file_contents = ref [||] in
  fun file_cobol line_cobol ->
    if file_cobol <> "" && !current_cobol_filename <> file_cobol then begin
      current_cobol_filename := file_cobol;
      let file_contents =
        try Util.fold_file_lines (fun lines l -> l :: lines) [] file_cobol
        with _ -> []
      in
      current_cobol_file_contents := Array.of_list (List.rev file_contents)
    end;
    try !current_cobol_file_contents.(line_cobol - 1) with _ -> ""

let re_file_cobol =
  Str.regexp_case_fold
    {|/\*[ 	]Generated from[ 	]+\([0-9a-z_/. 	\:-]+\)[ 	]+\*/|}

let re_function =
  Str.regexp_case_fold
    {|/\*[ 	]Program[ 	]local[ 	]variables[ 	]for[ 	]'\(.*\)'[ 	]\*/|}

let re_procedure =
  Str.regexp_case_fold {|/\*[ 	]Line:[ 	]\([0-9]+\)\([ 	]+:[ 	]Entry[ 	]\)?|}

let re_procedure_fix = Str.regexp_case_fold {|#line[ 	]\([0-9]+\)[ 	]".*\.c"|}

(* Lines without code: blank, or with only a comment *)
let re_no_code = Str.regexp {|^[ 	]*\(/\*.*\*/[ 	]*\)?$|}

let re_attribute =
  Str.regexp_case_fold
    {|static[ 	]const[ 	]cob_field_attr[ 	]\(a_[0-9]+\).*{\(0x[0-9]+\),[ 	]*\([0-9-]*\),[ 	]*\([0-9-]*\),[ 	]*\(0x[0-9][0-9][0-9][0-9]\),.*|}

let re_data_storage =
  Str.regexp_case_fold
    {|static[ 	]+\([^ 	]*\)[ 	]+\(b_[0-9]+\)\(;\|\[[0-9]+\]\).*/\*[ 	]+\([0-9a-z_ 	-]+\)[ 	]+\*/|}

let re_field =
  Str.regexp_case_fold
    {|static[ 	]+cob_field[ 	]+\([0-9a-z_]+\)[ 	]+=[ 	]+{\([0-9]+\),[ 	]+\([0-9a-z_]+\).+\&\(a_[0-9]+\).*/\*[ 	]+\([0-9a-z_\-]+\)[ 	]+\*/|}

let re_file_include = Str.regexp_case_fold {|#include[ 	]+"\([0-9a-z_. 	-]+\)"|}
let ( // ) = Filename.concat

let rec create cwd cob_files source_dirs =
  let cwd = Unix.realpath cwd in
  let source_dirs =
    List.filter_map
      (fun sd ->
         let sd = if Filename.is_relative sd then cwd // sd else sd in
         if Sys.file_exists sd then
           Some (normalize_filename (Unix.realpath sd))
         else None)
      source_dirs
  in
  let source_dirs = source_dirs @ [ cwd ] in
  let sm = { empty with cwd; source_dirs } in
  List.fold_left
    (fun sm cobol_file ->
       let c_file_opt = lookup_source_file sm (get_c_file cobol_file) in
       match c_file_opt with Some c_file -> register sm c_file | None -> sm)
    sm cob_files

and lookup_source_file sm file =
  List.find_map
    (fun sd ->
       let file_path = Filename.concat sd file in
       if Sys.file_exists file_path then Some (normalize_filename file_path)
       else None)
    sm.source_dirs

and add_lib sm lib_file =
  if StringSet.mem lib_file sm.loaded_libs then (sm, false)
  else
    let sm = { sm with loaded_libs = StringSet.add lib_file sm.loaded_libs } in
    let c_file_opt = lookup_source_file sm (get_c_file lib_file) in
    match c_file_opt with
    | Some c_file -> (register sm c_file, true)
    | None -> (sm, false)

and rem_lib sm lib_file =
  if not (StringSet.mem lib_file sm.loaded_libs) then (sm, false)
  else
    let sm = { sm with loaded_libs = StringSet.remove lib_file sm.loaded_libs } in
    let c_file_opt = lookup_source_file sm (get_c_file lib_file) in
    match c_file_opt with
    | Some c_file -> (unregister sm c_file, true)
    | None -> (sm, false)

and unregister sm c_file =
  let c_file, _cleaned_file = ensure_absolute sm c_file in
  let sm = filter_lines sm (fun l -> l.root_c_file <> c_file) in
  (* TODO: remove variables_by_c and variables_by_cobol *)
  sm

and ensure_absolute sm c_file =
  let c_file =
    if Filename.is_relative c_file then Unix.realpath (sm.cwd // c_file)
    else c_file
  in
  let basename = Filename.basename c_file in
  let cleaned_file = Util.remove_after_and_including basename ".c" in
  (normalize_filename c_file, cleaned_file)

and register sm c_file = parse sm c_file

and parse sm c_file =
  let open struct
    type global_acc = {
      lines : line list;
      fun_name : string;
    }

    (* State of the C line of the last statement *)
    type statement_c_line =
      | Resolved
      | Awaiting_fix  (* Given by the next #line directive to the C file *)
      | Awaiting_code  (* May still be a line without code *)

    type local_acc = {
      cob_file : string;
      c_line : int;
      statement_c_line : statement_c_line;
    }
  end in
  let rec parse_aux sm gacc c_file root_c_file =
    let c_file, cleaned_file = ensure_absolute sm c_file in
    let root_c_file = if root_c_file = "" then c_file else root_c_file in
    let lacc = { cob_file = ""; c_line = 0; statement_c_line = Resolved } in
    let sm, gacc, _lacc =
      Util.fold_file_lines
        (fun (sm, gacc, lacc) line ->
           (* GDB never stops on lines without code (e.g. the comment that
              starts the code of PERFORM statements): map the statement to
              the next line instead *)
           let gacc, lacc =
             if lacc.statement_c_line <> Awaiting_code then (gacc, lacc)
             else if Util.matches re_no_code line
                  && not (Util.matches re_procedure line) then
               let lines =
                 Util.map_hd
                   (fun (l : line) -> { l with c_line = l.c_line + 1 })
                   gacc.lines
               in
               ({ gacc with lines }, lacc)
             else (gacc, { lacc with statement_c_line = Resolved })
           in
           let sm, gacc, lacc =
             (* Handle includes (.c) *)
             if Util.matches re_file_include line then
               let c_file = Filename.dirname root_c_file // Util.group line 1 in
               (* Other includes than the generated ones may be quoted, like
                  "windows.h" in modules generated for Windows *)
               if not (Sys.file_exists c_file) then (sm, gacc, lacc)
               else
                 let c_file = Unix.realpath c_file in
                 let sm, gacc = parse_aux sm gacc c_file root_c_file in
                 (sm, gacc, lacc)
               (* Find Cobol file for given C file (.c, .c.h, .c.l.h) *)
               (* "Generated from dir/prog.cob" *)
               (* Cobol file name often relative but might be absolute *)
               (* NOTE: for main programs, we know the Cobol file in advance. *)
               (* Look for the following:
                  c-file-dir/dir/prog.cob   rel
                  c-file-dir/prog.cob       rel
                  sources/dir/prog.cob      rel
                  sources/prog.cob          rel/abs *)
             else if Util.matches re_file_cobol line then
               let filename = Util.group line 1 in
               let filebase = Filename.basename filename in
               let cob_file =
                 if not (Filename.is_relative filename) then filename
                 else
                   let cob_file =
                     Unix.realpath (Filename.dirname c_file // filename)
                   in
                   if Sys.file_exists cob_file then cob_file
                   else
                     let cob_file =
                       Unix.realpath (Filename.dirname c_file // filebase)
                     in
                     if Sys.file_exists cob_file then cob_file
                     else Util.unopt_string (lookup_source_file sm filename)
               in
               let cob_file =
                 if Sys.file_exists cob_file then
                   normalize_filename cob_file
                 else Util.unopt_string (lookup_source_file sm filebase)
               in
               (sm, gacc, { lacc with cob_file })
               (* Determine function/program name (.c.l.h) *)
               (* NOTE: we want the name with _ *)
             else if Util.matches re_function line then
               let fun_name = cob_encode_invalid_chars (Util.group line 1) in
               let fun_name = String.lowercase_ascii fun_name ^ "_" in
               (sm, { gacc with fun_name }, lacc)
               (* Match instruction lines between C and COBOL (.c) *)
             else if Util.matches re_procedure line && not (Util.has_group 2) then
               let cob_line = Util.group_int line 1 in
               let cobol_line = lookup_line_in_cobol_file lacc.cob_file cob_line in
               let line =
                 {
                   cob_file = lacc.cob_file;
                   cob_line;
                   c_file;
                   c_line = lacc.c_line + 2;
                   fun_name = gacc.fun_name;
                   root_c_file;
                   cobol_line;
                 }
               in
               let lines = line :: gacc.lines in
               (sm, { gacc with lines }, { lacc with statement_c_line = Awaiting_fix })
               (* Fixup COBOL/C line (.c) *)
             else if Util.matches re_procedure_fix line then
               begin match gacc.lines with
               | l :: lines
                 when lacc.statement_c_line = Awaiting_fix
                      && l.fun_name = gacc.fun_name
                      && l.cob_file = lacc.cob_file ->
                   let l = { l with c_line = Util.group_int line 1 } in
                   (sm, { gacc with lines = l :: lines },
                    { lacc with statement_c_line = Awaiting_code })
               | _ -> (sm, gacc, { lacc with statement_c_line = Resolved })
               end
               (* Handle attributes (.c.h) *)
               (* static const cob_field_attr a_3 = {0x10, 18, 0, 0x0000, NULL}; *)
             else if Util.matches re_attribute line then
               let attr_name = Util.group line 1 in
               (* a_N *)
               let attribute =
                 Attribute.create attr_name
                   (TypeInt (Util.group_int line 2))
                   (Util.group_int line 3) (Util.group_int line 4)
                   (Util.group_int line 5)
               in
               let attributes =
                 StringMap.add (scope cleaned_file attr_name) attribute sm.attributes
               in
               ({ sm with attributes }, gacc, lacc)
               (* Handle data_storage (.c.l.h (local), .c.h (global)) *)
             else if Util.matches re_data_storage line then
               let type_ = Util.group line 1 in
               let c_name = Util.group line 2 in
               (* b_N *)
               let size = Util.group line 3 in
               let cob_name = Util.group line 4 in
               let cob_name_upper = String.uppercase_ascii cob_name in
               let size =
                 if size = ";" then 1 (* TODO: or 0/-1 ? *)
                 else int_of_string (String.sub size 1 (String.length size - 2))
               in
               let global = gacc.fun_name = "" in
               let namespace, c_name, full_cob_name =
                 if not global then (gacc.fun_name, c_name, cob_name_upper)
                 else
                   ( global_namespace,
                     c_scope ("'" ^ c_file ^ "'") c_name,
                     scope ("'" ^ c_file ^ "'") cob_name_upper )
               in
               let attribute = Attribute.create "" (TypeStr type_) 0 0 0 in
               let data_storage =
                 Debugger_variable.create cob_name c_name namespace root_c_file false
                   attribute size
               in
               let data_storages =
                 StringMap.add (scope namespace c_name) data_storage sm.data_storages
               in
               let vars_by_c =
                 StringMap.add (scope namespace c_name) data_storage sm.vars_by_c
               in
               let vars_by_cobol =
                 StringMap.add
                   (scope namespace full_cob_name)
                   data_storage sm.vars_by_cobol
               in
               ({ sm with data_storages; vars_by_c; vars_by_cobol }, gacc, lacc)
               (* Handle fields (.c.l.h (local), .c.h (global)) *)
             else if Util.matches re_field line then
               let c_name = Util.group line 1 in
               (* f_N *)
               let size = Util.group_int line 2 in
               let c_record = Util.group line 3 in
               (* b_N *)
               let attr_name = Util.group line 4 in
               (* a_N *)
               let cob_name = Util.group line 5 in
               let cob_name_upper = String.uppercase_ascii cob_name in
               let global = gacc.fun_name = "" in
               let namespace, c_name, c_record =
                 if not global then (gacc.fun_name, c_name, c_record)
                 else
                   ( global_namespace,
                     c_scope ("'" ^ c_file ^ "'") c_name,
                     c_scope ("'" ^ c_file ^ "'") c_record )
               in
               let attribute =
                 StringMap.find_opt (scope cleaned_file attr_name) sm.attributes
                 |> Option.value
                   ~default:(Attribute.create attr_name (TypeInt 1) 0 0 0)
               in
               let field =
                 Debugger_variable.create cob_name c_name namespace root_c_file true
                   attribute size
               in
               let data_storage_opt =
                 StringMap.find_opt (scope namespace c_record) sm.data_storages
               in
               let storage_key =
                 match data_storage_opt with
                 | None -> namespace
                 | Some data_storage ->
                     Debugger_variable.add_child data_storage field;
                     let cob_name_upper = String.uppercase_ascii data_storage.cob_name in
                     let full_cob_name =
                       if not global then cob_name_upper
                       else scope ("'" ^ c_file ^ "'") cob_name_upper
                     in
                     scope namespace full_cob_name
               in
               let vars_by_c =
                 StringMap.add (scope namespace c_name) field sm.vars_by_c
               in
               let vars_by_cobol =
                 StringMap.add (scope storage_key cob_name_upper) field sm.vars_by_cobol
               in
               ({ sm with vars_by_c; vars_by_cobol }, gacc, lacc)
             else (sm, gacc, lacc)
           in
           (sm, gacc, { lacc with c_line = lacc.c_line + 1 }))
        (sm, gacc, lacc) c_file
    in
    (sm, gacc)
  in

  let gacc = { lines = []; fun_name = "" } in
  let sm, gacc = parse_aux sm gacc c_file "" in
  List.fold_left add_line sm gacc.lines

(* Find a local variable by its C name, of the form:
   - progN_.b_N
   - progN_.f_N *)
let find_local_by_c sm fun_name c_name =
  StringMap.find_opt (scope fun_name c_name) sm.vars_by_c

(* Find a global variable by its C name, of the form:
   - <global>.'/path/to/prog.c.h'::b_N
   - <global>.'/path/to/prog.c.h'::f_N *)
let find_global_by_c sm ?c_file c_name =
  let c_name_full =
    match c_file with
    | None | Some "" -> c_name
    | Some c_file ->
        let c_file = normalize_filename c_file in
        c_scope ("'" ^ c_file ^ "'") c_name
  in
  StringMap.find_opt (scope global_namespace c_name_full) sm.vars_by_c

(* Find a local variable by its COBOL name, of the form:
   - progN_.COBNAME
   - progN_.COBNAME.COBNAME *)
let find_local_by_cobol sm fun_name cob_name =
  let prefix = fun_name ^ "." in
  let suffix = "." ^ String.uppercase_ascii cob_name in
  StringMap.filter
    (fun k _v -> String.starts_with ~prefix k && String.ends_with ~suffix k)
    sm.vars_by_cobol
  |> StringMap.choose_opt |> Option.map snd

(* Find a global variable by its COBOL name, of the form:
   - <global>.'/path/to/prog.c.h'.COBNAME
   - <global>.'/path/to/prog.c.h'.COBNAME.COBNAME *)
let find_global_by_cobol sm ?c_file cob_name =
  let prefix =
    match c_file with
    | None | Some "" -> global_namespace ^ "."
    | Some c_file ->
        let c_file = normalize_filename c_file in
        scope global_namespace ("'" ^ c_file ^ "'") ^ "."
  in
  let suffix = "." ^ String.uppercase_ascii cob_name in
  StringMap.filter
    (fun k _v -> String.starts_with ~prefix k && String.ends_with ~suffix k)
    sm.vars_by_cobol
  |> StringMap.choose_opt |> Option.map snd

let has_line_cobol sm c_file c_line =
  let c_file = if Filename.is_relative c_file then sm.cwd // c_file else c_file in
  let c_file = normalize_filename c_file in
  StringMap.exists
    (fun c_file' imap -> c_file = c_file' && IntMap.mem c_line imap)
    sm.c_to_cob

let get_line_cobol sm c_file c_line =
  let c_file = normalize_filename c_file in
  Option.bind (StringMap.find_opt c_file sm.c_to_cob) (fun imap ->
      IntMap.find_opt c_line imap)

(* let has_line_c sm cob_file cob_line = *)
(*   StringMap.exists (fun cob_file' imap -> *)
(*       cob_file = cob_file' && IntMap.mem cob_line imap *)
(*     ) sm.cob_to_c *)

let get_line_c sm cob_file cob_line =
  let cob_file = normalize_filename cob_file in
  Option.bind (StringMap.find_opt cob_file sm.cob_to_c) (fun imap ->
      IntMap.find_opt cob_line imap)

(* [has_file_cobol sm cob_file] tells if the code of [cob_file] is in [sm] *)
let has_file_cobol sm cob_file =
  StringMap.mem (normalize_filename cob_file) sm.cob_to_c

let print fmt sm =
  StringMap.iter
    (fun file imap ->
       Format.fprintf fmt "File: %s\n" file;
       IntMap.iter
         (fun line (tline : line) ->
            Format.fprintf fmt "Line %d -> %s:%d (%s)\n" line tline.cob_file
              tline.cob_line tline.fun_name)
         imap)
    sm.c_to_cob;

  StringMap.iter
    (fun file imap ->
       Format.fprintf fmt "File: %s\n" file;
       IntMap.iter
         (fun line (tline : line) ->
            Format.fprintf fmt "Line %d -> %s:%d (%s)\n" line tline.c_file
              tline.c_line tline.fun_name)
         imap)
    sm.cob_to_c;

  StringMap.iter
    (fun an (a : Attribute.t) -> Format.fprintf fmt "Attr %s = %s\n" an a.c_name)
    sm.attributes;

  StringMap.iter
    (fun cn (v : Debugger_variable.t) ->
       Format.fprintf fmt "C Var %s = %s %s %s / %s\n" cn v.c_name v.cob_name
         v.fun_name
         (Variable_type.to_string v.attribute.type_))
    sm.vars_by_c;

  StringMap.iter
    (fun cn (v : Debugger_variable.t) ->
       Format.fprintf fmt "COB Var %s = %s %s %s / %s\n" cn v.c_name v.cob_name
         v.fun_name
         (Variable_type.to_string v.attribute.type_))
    sm.vars_by_cobol

let to_string sm = Format.asprintf "%a" print sm
