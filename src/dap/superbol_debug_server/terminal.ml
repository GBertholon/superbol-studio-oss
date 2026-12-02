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

type t = {
  (* Unique id, to find the terminal *)
  id : int;
  mutable tty_name : string option;
  mutable tty_pid : int option;
  mutable new_console : bool;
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

let create () =
  { id = gen_id (); tty_name = None; tty_pid = None; new_console = false }

type system = Unix | Windows | Macos

let detect_system () =
  if Sys.unix then Unix else if Sys.win32 then Windows else Macos (* FIXME *)

let re_ps_line = Str.regexp_case_fold {|\([^ 	]*\)[ 	]+\([0-9]+\)[ 	]+\(.*\)|}

let find_tty term : (string * int) option Lwt.t =
  let tty_prefix =
    match detect_system () with
    | Unix -> "pts/"
    | Macos -> "ttys"
    | Windows -> assert false
  in
  let sleep_val = string_of_int term.id in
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

let find_tty_retry term =
  let rec loop tries : (string * int) option Lwt.t =
    if tries <= 0 then Lwt.return None
    else
      match%lwt Lwt_unix.with_timeout 0.3 @@ fun () -> find_tty term with
      | exception Lwt_unix.Timeout -> loop (tries - 1)
      | None -> loop (tries - 1)
      | Some _ as r -> Lwt.return r
  in
  loop 15

(* [setup term kind target] opens a terminal of [kind] for the program
   [target] *)
let setup term (kind : Custom_protocol.Terminal_option.t) target : unit Lwt.t =
  match kind with
  | No_terminal -> Lwt.return ()
  | External when Sys.win32 ->
      term.new_console <- true;
      Lwt.return ()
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
      let sleep_cmd = "sleep " ^ string_of_int term.id in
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
      (* FIXME: ignore stdio *)
      let _process = Lwt_process.open_process (cmd, args) in
      (* FIXME: wait for the spawn? *)
      match%lwt find_tty_retry term with
      | Some (tty, pid) ->
          term.tty_name <- Some tty;
          term.tty_pid <- Some pid;
          Lwt.return_unit
      | None -> Lwt.return_unit)

(* NOTE: this clears the terminal upon start, to hide a GDB warning *)
let clear term =
  match term.tty_name with
  | None -> Lwt.return_unit
  | Some tty_name ->
      Lwt_io.with_file ~mode:Output (Filename.concat "/dev" tty_name)
      @@ fun oc -> Lwt_io.write oc "\x1B[2J\x1B[H"

(* TODO: closing the terminal of the program belongs to the code that opened
   it (see [setup]), which should do it on the [Terminated] event. *)
let close term = Option.iter (fun pid -> Unix.kill pid Sys.sigterm) term.tty_pid
