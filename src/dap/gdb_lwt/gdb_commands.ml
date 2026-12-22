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

exception Error of string

(* Quote [s] as a MI string *)
let quote s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (function
      | '\\' -> Buffer.add_string b "\\\\"
      | '"' -> Buffer.add_string b "\\\""
      | '\n' -> Buffer.add_string b "\\n"
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b

(* Raises [Error] unless the class of [reply] is [expect] *)
let check_reply ~expect (reply : Mi_record.result) =
  if reply.class_ <> expect then
    let msg =
      match reply.class_ with
      | Mi_record.Error -> Mi_record.(rfield reply "msg" |> Value.string)
      | class_ -> "unexpected reply " ^ Mi_record.string_of_result_class class_
    in
    raise (Error msg)

(* [send_command gdb ~expect fmt ...] sends the GDB/MI command built from
   [fmt], and returns the reply of GDB if is has the correct reply class
   [expect], else rejects with [Error]. *)
let send_command gdb ~expect fmt =
  Printf.ksprintf
    (fun command ->
       let%lwt reply = Gdb_process.send_command gdb command in
       check_reply ~expect reply;
       Lwt.return reply)
    fmt

(* Same as [send_command], but ignoring the command result *)
let send_unit_command gdb ~expect fmt =
  Printf.ksprintf
    (fun command ->
       let%lwt reply = Gdb_process.send_command gdb command in
       check_reply ~expect reply;
       Lwt.return_unit)
    fmt

(* Settings *)

let gdb_set gdb setting =
  send_unit_command gdb ~expect:Done "gdb-set %s" setting

let gdb_set_var gdb name value =
  send_unit_command gdb ~expect:Done "gdb-set var %s=%s" name value

(* Sets the working directory of the target program (unlike [environment-cd], which
   changes the one of GDB) *)
let gdb_set_cwd gdb dir =
  send_unit_command gdb ~expect:Done "gdb-set cwd %s" dir

let set_source_directories gdb dirs =
  send_unit_command gdb ~expect:Done "environment-directory -r %s"
    (String.concat " " (List.map quote dirs))

let exec_arguments gdb ?input_file ?output_file ?(output_append = false)
    ?error_file ?(error_append = false) args =
  (* The text is passed as is to the shell (or to CreateProcess on Windows),
     so the arguments and files are quoted for it, and not as MI strings *)
  let redirections =
    List.filter_map
      (fun (op, file) ->
         Option.map (fun file -> op ^ " " ^ Filename.quote file) file)
      [
        ("<", input_file);
        ((if output_append then ">>" else ">"), output_file);
        ((if error_append then "2>>" else "2>"), error_file);
      ]
  in
  send_unit_command gdb ~expect:Done "exec-arguments %s %s"
    (String.concat " " (List.map Filename.quote args))
    (String.concat " " redirections)

let file_exec_and_symbols gdb file =
  send_unit_command gdb ~expect:Done "file-exec-and-symbols %s" (quote file)

type inferior_io =
  | Tty of string
  | New_console
  | Redirect_outputs of { stdout : string; stderr : string }

let load_program gdb ?cwd ?(env = []) ~io ?(args = []) program =
  let%lwt () =
    match cwd with
    | Some cwd -> gdb_set_cwd gdb cwd
    | None -> Lwt.return_unit
  in
  let%lwt () =
    (* NOTE: there is no MI command for the environment of the program *)
    Lwt_list.iter_s
      (fun (name, value) -> gdb_set gdb ("environment " ^ name ^ "=" ^ value))
      env
  in
  let%lwt () = file_exec_and_symbols gdb program in
  match io with
  | Tty tty ->
      (* Redirected rather than set with [inferior-tty-set], with which GDB
         tries to make the tty the controlling terminal of the program: this
         fails when the tty belongs to another session (e.g. the shell of a
         terminal), and GDB then writes a warning to the tty *)
      exec_arguments gdb args ~input_file:tty ~output_file:tty ~error_file:tty
  | New_console ->
      let%lwt () = exec_arguments gdb args in
      gdb_set gdb "new-console on"
  | Redirect_outputs { stdout; stderr } ->
      (* The program must not read the input of GDB. Its outputs are appended
         to the files, since truncating them may fail on Windows named
         pipes *)
      let null = if Sys.win32 then "NUL" else "/dev/null" in
      exec_arguments gdb args ~input_file:null ~output_file:stdout
        ~output_append:true ~error_file:stderr ~error_append:true

let interpreter_exec_console gdb command =
  (* Any reply class is fine: the errors of the command are in its output,
     and commands that resume the program get a [running] reply *)
  let%lwt _reply, output =
    Gdb_process.send_command_capturing_output gdb
      (Printf.sprintf "interpreter-exec console %s" (quote command))
  in
  Lwt.return output

(* Targets *)

let target_attach gdb pid =
  send_unit_command gdb ~expect:Done "target-attach %d" pid

let target_select_remote gdb target =
  send_unit_command gdb ~expect:Connected "target-select remote %s" target

let target_detach gdb =
  send_unit_command gdb ~expect:Done "target-detach"

(* Execution *)

let exec_run gdb = send_unit_command gdb ~expect:Running "exec-run"
let exec_continue gdb = send_unit_command gdb ~expect:Running "exec-continue"
let exec_next gdb = send_unit_command gdb ~expect:Running "exec-next"
let exec_step gdb = send_unit_command gdb ~expect:Running "exec-step"
let exec_finish gdb = send_unit_command gdb ~expect:Running "exec-finish"

let exec_until gdb location =
  (* Not quoted: GDB passes the argument as is to the CLI command until *)
  send_unit_command gdb ~expect:Running "exec-until %s" location

let exec_interrupt gdb = send_unit_command gdb ~expect:Done "exec-interrupt"

(* Breakpoints *)

let break_insert gdb ?(temporary = false) ?ignore_count ?condition
    ?(pending = false) location =
  let options =
    (if temporary then [ "-t" ] else [])
    @ (if pending then [ "-f" ] else [])
    @ (match condition with Some c -> [ "-c"; quote c ] | None -> [])
    @ (match ignore_count with Some n -> [ "-i"; string_of_int n ] | None -> [])
  in
  let%lwt (reply : Mi_record.result) =
    send_command gdb ~expect:Done "break-insert %s"
      (String.concat " " (options @ [ quote location ]))
  in
  Mi_record.(rfield reply "bkpt" |> Value.field "number" |> Value.int)
  |> Lwt.return

let break_delete gdb numbers =
  match numbers with
  | [] -> Lwt.return_unit
  | _ ->
      send_unit_command gdb ~expect:Done "break-delete %s"
        (String.concat " " (List.map string_of_int numbers))

(* Threads and stack *)

let thread_info gdb =
  let%lwt (reply : Mi_record.result) =
    send_command gdb ~expect:Done "thread-info"
  in
  Mi_record.rfield reply "threads"
  |> Mi_record.Value.map (fun thread ->
      let open Mi_record.Value in
      {
        id = field "id" thread |> int;
        target_id = field "target-id" thread |> int;
        name = field "name" thread |> opt string;
      })
  |> Lwt.return

let stack_list_frames gdb ?thread ?max_level () =
  let thread =
    match thread with Some t -> Printf.sprintf " --thread %d" t | None -> ""
  in
  let levels =
    match max_level with Some l -> Printf.sprintf " 0 %d" l | None -> ""
  in
  let%lwt (reply : Mi_record.result) =
    send_command gdb ~expect:Done "stack-list-frames%s%s" thread levels
  in
  Mi_record.rfield reply "stack"
  |> Mi_record.Value.kv_filter_map (fun key frame ->
      if key = "frame" then Some (Mi_record.frame_of_value frame) else None)
  |> Lwt.return

let stack_info_frame gdb =
  let%lwt (reply : Mi_record.result) =
    send_command gdb ~expect:Done "stack-info-frame"
  in
  Lwt.return Mi_record.(frame_of_value (rfield reply "frame"))

let stack_info_depth gdb =
  let%lwt (reply : Mi_record.result) =
    send_command gdb ~expect:Done "stack-info-depth"
  in
  Lwt.return Mi_record.(rfield reply "depth" |> Value.int)

let stack_select_frame gdb level =
  send_unit_command gdb ~expect:Done "stack-select-frame %d" level

let stack_list_variables gdb ~thread ~frame =
  let%lwt (reply : Mi_record.result) =
    send_command gdb ~expect:Done
      "stack-list-variables --thread %d --frame %d --all-values" thread frame
  in
  Mi_record.rfield reply "variables"
  |> Mi_record.Value.map (fun v ->
      Mi_record.Value.(field "name" v |> string, field "value" v |> string))
  |> Lwt.return

(* Data and symbols *)

let data_evaluate_expression gdb ?thread ?frame expression =
  let thread =
    match thread with Some t -> Printf.sprintf " --thread %d" t | None -> ""
  in
  let frame =
    match frame with Some f -> Printf.sprintf " --frame %d" f | None -> ""
  in
  let%lwt (reply : Mi_record.result) =
    send_command gdb ~expect:Done "data-evaluate-expression%s%s %s" thread frame
      (quote expression)
  in
  Lwt.return Mi_record.(rfield reply "value" |> Value.string)

let symbol_info_variables gdb ~name =
  let%lwt (reply : Mi_record.result) =
    send_command gdb ~expect:Done "symbol-info-variables --name %s" (quote name)
  in
  Mi_record.(rfield reply "symbols" |> Value.field "debug")
  |> Mi_record.Value.map (fun file_symbols ->
      let open Mi_record.Value in
      let symbol s =
        {
          line = field "line" s |> int;
          name = field "name" s |> string;
          type_ = field "type" s |> string;
          description = field "description" s |> string;
        }
      in
      {
        filename = field "filename" file_symbols |> string;
        fullname = field "fullname" file_symbols |> string;
        symbols = field "symbols" file_symbols |> map symbol;
      })
  |> Lwt.return
