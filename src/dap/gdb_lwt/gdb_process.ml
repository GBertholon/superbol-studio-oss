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

exception Exited of Unix.process_status

exception Cygwin_gdb

type t = {
  process : Lwt_process.process_full;
  mutable tok : int;
  (* Pending commands, by token *)
  mutable pending : Mi_record.result Lwt.u IntMap.t;
  events : event Lwt_stream.t;
  logger : Log.t;
  (* Text of the console and log stream records, captured instead of being
     pushed as events while [capture_lock] is held by
     [send_command_capturing_output] *)
  captured_output : Buffer.t;
  capture_lock : Lwt_mutex.t;
}

let write_line gdb fmt =
  Format.kasprintf
    (fun s ->
       Log.gdb_input gdb.logger s;
       Lwt_io.write_line gdb.process#stdin s)
    fmt

let read_lines ic f =
  let rec loop () =
    match%lwt Lwt_io.read_line ic with
    | exception End_of_file -> Lwt.return_unit
    | line -> f line; loop ()
  in
  loop ()

let send_command gdb command =
  (* NOTE: checking the process state and adding to [pending] must be atomic:
     otherwise, the command could be sent after the rejection of [pending] *)
  begin match gdb.process#state with
    | Lwt_process.Running -> ()
    | Lwt_process.Exited status -> raise (Exited status)
  end;
  let reply, resolver = Lwt.wait () in
  gdb.tok <- gdb.tok + 1;
  gdb.pending <- IntMap.add gdb.tok resolver gdb.pending;
  let%lwt () = write_line gdb "%d-%s" gdb.tok command in
  reply

let send_command_capturing_output gdb command =
  Lwt_mutex.with_lock gdb.capture_lock (fun () ->
      Buffer.clear gdb.captured_output;
      (* GDB prints the output of the command before its reply *)
      let%lwt reply = send_command gdb command in
      Lwt.return (reply, Buffer.contents gdb.captured_output))

(* Events *)

(* Names of the libraries listed in [key] of a solib-event stop *)
let libraries async_record key =
  Mi_record.afield async_record key
  |> Mi_record.Value.kv_filter_map (fun k lib ->
      if k = "library" then Some (Mi_record.Value.string lib) else None)

let stop_reason logger async_record =
  let string key = Mi_record.(afield async_record key |> Value.string) in
  match string "reason" with
  | "breakpoint-hit" ->
      let breakpoint_number =
        Mi_record.(afield async_record "bkptno" |> Value.int)
      in
      Breakpoint_hit { breakpoint_number }
  | "location-reached" -> Location_reached
  | "end-stepping-range" -> End_stepping_range
  | "function-finished" -> Function_finished
  | "signal-received" -> Signal_received
  | "exited-normally" -> Exited_normally
  | "exited" ->
      (* NOTE: GDB gives the exit code in octal *)
      let exit_code = string "exit-code" in
      begin match int_of_string_opt ("0o" ^ exit_code) with
        | Some code -> Exited code
        | None ->
            Log.warn logger (fun k -> k "invalid exit code: %S" exit_code);
            Exited (-1)
      end
  | "exited-signalled" ->
      (* The program was killed by a signal: the session ends as well *)
      let signal = string "signal-name" in
      let number =
        List.assoc_opt signal
          [ "SIGHUP", 1; "SIGINT", 2; "SIGQUIT", 3; "SIGILL", 4; "SIGTRAP", 5;
            "SIGABRT", 6; "SIGEMT", 7; "SIGFPE", 8; "SIGKILL", 9; "SIGBUS", 10;
            "SIGSEGV", 11; "SIGSYS", 12; "SIGPIPE", 13; "SIGALRM", 14;
            "SIGTERM", 15 ]
      in
      begin match number with
        | Some n -> Exited (128 + n) (* as shells report it *)
        | None ->
            Log.warn logger (fun k -> k "program killed by %s" signal);
            Exited (-1)
      end
  | "solib-event" ->
      Solib_event
        {
          added = libraries async_record "added";
          removed = libraries async_record "removed";
        }
  | reason -> Other reason

let event_of_async logger (async_record : Mi_record.async) =
  let int key = Mi_record.(afield async_record key |> Value.int) in
  let string key = Mi_record.(afield async_record key |> Value.string) in
  match async_record.kind, async_record.class_ with
  | Mi_record.Exec, Mi_record.Running -> Some Running
  | Mi_record.Exec, Mi_record.Stopped ->
      let thread_id =
        Mi_record.(afield async_record "thread-id" |> Value.(opt int))
      in
      let frame = Mi_record.(frame_of_value (afield async_record "frame")) in
      Some (Stopped { reason = stop_reason logger async_record; thread_id; frame })
  | Mi_record.Notify, Mi_record.ThreadCreated -> Some (Thread_created (int "id"))
  | Mi_record.Notify, Mi_record.ThreadExited -> Some (Thread_exited (int "id"))
  | Mi_record.Notify, Mi_record.LibraryLoaded ->
      Some (Library_loaded (string "target-name"))
  | Mi_record.Notify, Mi_record.LibraryUnloaded ->
      Some (Library_unloaded (string "target-name"))
  | _ ->
      Log.debug logger (fun k ->
          k "%s events are ignored"
            (Mi_record.string_of_async_class async_record.class_));
      None

let event_of_stream ({ kind; output } : Mi_record.stream) =
  let kind =
    match kind with
    | Mi_record.Console -> Console
    | Mi_record.Log -> Log
    (* GDB only reports the output of the program for remote targets *)
    | Mi_record.Target -> Program_stdout
  in
  Output (kind, output)

let on_mi_record gdb ~push ~on_prompt (record : Mi_record.t) =
  match record with
  | Result ({ token = Some tok; _ } as result_record)
    when IntMap.mem tok gdb.pending ->
      let resolver = IntMap.find tok gdb.pending in
      gdb.pending <- IntMap.remove tok gdb.pending;
      Lwt.wakeup_later resolver result_record
  | Result _ ->
      Log.warn gdb.logger (fun k -> k "unexpected reply: %s" (Mi_record.to_string record))
  | Async async_record ->
      Option.iter (fun event -> push (Some event)) (event_of_async gdb.logger async_record)
  | Stream { kind = Console | Log; output }
    when Lwt_mutex.is_locked gdb.capture_lock ->
      Buffer.add_string gdb.captured_output output
  | Stream stream_record ->
      push (Some (event_of_stream stream_record))
  | Prompt ->
      on_prompt ()

let on_gdb_output gdb ~push ~on_prompt line =
  Log.gdb_output gdb.logger line;
  let lexbuf = Lexing.from_string ~with_positions:false line in
  try on_mi_record gdb ~push ~on_prompt (Mi_parser.record Mi_lexer.token lexbuf)
  with exn ->
    Log.warn gdb.logger (fun k -> k "%s" (Printexc.to_string exn))

(* Start and exit *)

let exit gdb =
  (* GDB process may die before its reply [^exit] is read *)
  match%lwt send_command gdb "gdb-exit" with
  | _ -> gdb.process#status
  | exception (Exited exit_status) -> Lwt.return exit_status

(* Settings that Gdb_lwt relies on, applied before any command *)
let settings =
  [
    (* NOTE: mi-async is GDB 7.8 (2014), was target-async before *)
    "mi-async on";
    (* Libraries may contain the code of breakpoints to insert *)
    "stop-on-solib-events 1";
    (* Values are printed completely, without pretty-printers *)
    "print null-stop off";
    "print raw-values on";
    "print elements 1000";
    "print repeats 1000";
    "charset UTF-8";
  ]

(* [is_cygwin gdb] tells if [gdb] is a Cygwin program run by a native Windows
   server, which is not supported: such a GDB only understands POSIX paths,
   does not apply the redirections of the program arguments, and reports exit
   codes below 128 as signals. It reports its working directory as a POSIX
   path. *)
let is_cygwin gdb =
  if not Sys.win32 then Lwt.return false
  else
    let%lwt (reply : Mi_record.result) = send_command gdb "environment-pwd" in
    match reply.class_ with
    | Mi_record.Done ->
        let cwd = Mi_record.(rfield reply "cwd" |> Value.string) in
        Lwt.return (String.length cwd > 0 && cwd.[0] = '/')
    | _ -> Lwt.return false

(* The settings are sent as commands, and not given with [-iex] on the
   command line: on Windows, the GDB of the MinGW-builds toolchain (shipped
   with the GnuCOBOL installer) is a wrapper that splits arguments on
   spaces. *)
let apply_settings gdb =
  Lwt_list.iter_s
    (fun setting ->
      let%lwt (reply : Mi_record.result) =
        send_command gdb ("gdb-set " ^ setting)
      in
      (match reply.class_ with
       | Mi_record.Done -> ()
       | _ -> Log.warn gdb.logger (fun k -> k "GDB rejected setting: %s" setting));
      Lwt.return_unit)
    settings

let spawn ~logger ~gdb_path =
  let args = [| gdb_path; "--interpreter=mi2"; "--quiet" |] in
  let process = Lwt_process.open_process_full ("", args) in
  let events, push = Lwt_stream.create () in
  let gdb =
    {
      process;
      tok = 0;
      pending = IntMap.empty;
      events;
      logger;
      captured_output = Buffer.create 0;
      capture_lock = Lwt_mutex.create ();
    }
  in
  let ready, on_ready = Lwt.wait () in
  let on_prompt () =
    (* GDB prints a prompt once started, and then after each output *)
    if Lwt.is_sleeping ready then Lwt.wakeup_later on_ready ()
  in
  let stdout = read_lines process#stdout (on_gdb_output gdb ~push ~on_prompt) in
  let stderr =
    read_lines process#stderr (fun line ->
        (* The program never writes there: its outputs go to a terminal, or
           are redirected (see [Gdb_commands.load_program]) *)
        push (Some (Output (Log, line ^ "\n"))))
  in
  Lwt.async (fun () ->
      let%lwt () = Lwt.join [ stdout; stderr ] in
      push None;
      Lwt.return_unit);
  Lwt.async (fun () ->
      let%lwt status = process#status in
      if Lwt.is_sleeping ready then Lwt.wakeup_later_exn on_ready (Exited status);
      IntMap.iter
        (fun _tok resolver -> Lwt.wakeup_later_exn resolver (Exited status))
        gdb.pending;
      gdb.pending <- IntMap.empty;
      Lwt.return_unit);
  let%lwt () = ready in
  if%lwt is_cygwin gdb then
    let%lwt _status = exit gdb in
    Lwt.fail Cygwin_gdb
  else
    let%lwt () = apply_settings gdb in
    Lwt.return gdb

let events gdb = gdb.events

let wait gdb = gdb.process#status
