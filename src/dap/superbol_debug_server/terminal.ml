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

(** Terminal where the debugged program runs *)

module Util = Cobol_debugger.Util

type t =
  (* External terminal: its tty, and the process that runs it *)
  | Tty of { name : string; pid : int }
  (* New console, on Windows *)
  | New_console
  (* The program writes to named pipes that the server reads *)
  | Output_pipes of {
      stdout : Ez_pipe.t;
      stderr : Ez_pipe.t;
      (* Lines of the outputs of the program, closed when it closes both
         pipes *)
      stream : (Gdb_lwt.Types.output_kind * string) Lwt_stream.t;
    }

(* Unique session ID to distinguish external terminals.
   In practice we will rarely have more than
   one terminal par VSCode instance. *)
let gen_id =
  let counter = ref 0 in
  fun () ->
    counter := !counter + 1;
    if !counter >= 512 then counter := 1;
    (!counter * 4194304) + Unix.getpid ()

type system = Unix | Windows | Macos

let detect_system () =
  if Sys.unix then Unix else if Sys.win32 then Windows else Macos (* FIXME *)

let re_ps_line = Str.regexp_case_fold {|\([^ 	]*\)[ 	]+\([0-9]+\)[ 	]+\(.*\)|}

let find_tty id : (string * int) option Lwt.t =
  let tty_prefix =
    match detect_system () with
    | Unix -> "pts/"
    | Macos -> "ttys"
    | Windows -> assert false
  in
  let sleep_val = string_of_int id in
  let command = Lwt_process.shell "ps -A -o tty,pid,command" in
  Lwt_process.with_process command @@ fun process ->
  let%lwt lines = Lwt_io.read_lines process#stdout |> Lwt_stream.to_list in
  let sleep_line_opt =
    List.find_opt
      (fun l ->
         Util.index_of l ("sleep " ^ sleep_val) >= 0
         && String.starts_with ~prefix:tty_prefix l)
      lines
  in
  Option.bind sleep_line_opt (fun line ->
      if Util.matches re_ps_line line then
        let tty = Util.group line 1 in
        let pid = Util.group_int line 2 in
        Some (tty, pid)
      else None)
  |> Lwt.return

let find_tty_retry id =
  let rec loop tries : (string * int) option Lwt.t =
    if tries <= 0 then Lwt.return None
    else
      match%lwt Lwt_unix.with_timeout 0.3 @@ fun () -> find_tty id with
      | exception Lwt_unix.Timeout -> loop (tries - 1)
      | None -> loop (tries - 1)
      | Some _ as r -> Lwt.return r
  in
  loop 15

(* [read_output kind pipe] is the stream of the lines that the program writes
   to [pipe], with [kind], closed when the program closes it *)
let read_output kind pipe =
  let stream, push = Lwt_stream.create () in
  Lwt.async (fun () ->
      match%lwt Lwt_preemptive.detach Ez_pipe.wait_writer pipe with
      | exception Unix.Unix_error _ ->
          (* The pipe was deleted before the program started *)
          push None;
          Lwt.return_unit
      | fd ->
          let ic = Lwt_io.of_unix_fd ~mode:Input fd in
          let%lwt () =
            Lwt_stream.iter
              (fun line -> push (Some (kind, line)))
              (Lwt_io.read_lines ic)
          in
          push None;
          Lwt_io.close ic);
  stream

(* [setup kind target] opens a terminal of [kind] for the program [target].
   Without terminal, or if its tty is not found, the output of the program
   goes to a pipe instead *)
let setup (kind : Custom_protocol.Terminal_option.t) target : t Lwt.t =
  let output_pipes () =
    let stdout = Ez_pipe.create () in
    let stderr = Ez_pipe.create () in
    let stream =
      Lwt_stream.choose
        [
          read_output Gdb_lwt.Types.Program_stdout stdout;
          read_output Gdb_lwt.Types.Program_stderr stderr;
        ]
    in
    Lwt.return (Output_pipes { stdout; stderr; stream })
  in
  match kind with
  | No_terminal -> output_pipes ()
  | External when Sys.win32 -> Lwt.return New_console
  | _ when Sys.win32 ->
      Custom_protocol.raise_error ~kind:Invalid_configuration
        "Only the external terminal is available on Windows"
  | _ -> (
      let disp_target =
        if String.length target > 50 then
          "..." ^ String.sub target (String.length target - 50) 50
        else target
      in
      let title = "GnuCOBOL Debug - " ^ disp_target in
      let id = gen_id () in
      let sleep_cmd = "sleep " ^ string_of_int id in
      let cmd, args =
        match kind with
        | Gnome_terminal ->
            ( "gnome-terminal",
              [| "--title"; title; "--"; "bash"; "-c"; sleep_cmd ^ ";" |] )
        | Konsole ->
            ( "konsole",
              [|
                "--title";
                title;
                "--separate";
                "--nofork";
                "--hold";
                "-e";
                sleep_cmd;
              |] )
        | Xfce4_terminal ->
            ( "xfce4-terminal",
              [|
                "--title";
                title;
                "--font=DejaVu Sans Mono 14";
                "--command";
                sleep_cmd;
              |] )
        | External | Xterm ->
            ( "xterm",
              [|
                "-title";
                title;
                "-fa";
                "DejaVu Sans Mono";
                "-fs";
                "14";
                "-e";
                sleep_cmd ^ ";";
              |] )
        | No_terminal -> assert false (* handled above *)
      in
      let _process = Lwt_process.open_process (cmd, args) in
      (* FIXME: wait for the spawn? *)
      match%lwt find_tty_retry id with
      | Some (name, pid) -> Lwt.return (Tty { name; pid })
      | None -> output_pipes ())

(* NOTE: this clears the terminal upon start, to hide a GDB warning *)
let clear term =
  match term with
  | New_console | Output_pipes _ -> Lwt.return_unit
  | Tty { name; _ } ->
      Lwt_io.with_file ~mode:Output (Filename.concat "/dev" name)
      @@ fun oc -> Lwt_io.write oc "\x1B[2J\x1B[H"

(* TODO: closing the terminal of the program belongs to the code that opened
   it (see [setup]), which should do it on the [Terminated] event. *)
let close term =
  match term with
  | Tty { pid; _ } -> Unix.kill pid Sys.sigterm
  | New_console -> ()
  | Output_pipes { stdout; stderr; _ } ->
      Ez_pipe.delete stdout;
      Ez_pipe.delete stderr

(* Standard streams of the program, for GDB *)
let inferior_io term : Gdb_lwt.Commands.inferior_io =
  match term with
  | Tty { name; _ } -> Tty (Filename.concat "/dev" name)
  | New_console -> New_console
  | Output_pipes { stdout; stderr; _ } ->
      Redirect_outputs
        { stdout = Ez_pipe.path stdout; stderr = Ez_pipe.path stderr }

(* Lines of the outputs of the program that do not go to a terminal, with
   their kind; the stream ends when the program has closed its outputs *)
let program_output term =
  match term with
  | Tty _ | New_console -> Lwt_stream.of_list []
  | Output_pipes { stream; _ } -> stream
