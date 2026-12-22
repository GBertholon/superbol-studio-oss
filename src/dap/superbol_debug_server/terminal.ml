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

(* Identifier of a terminal, unique among all DAP servers: [counter * 4194304 +
   pid] where 4194304 is above any pid (the maximum on Linux), and [counter]
   tells apart the terminals of a server.  As it is also the duration of the
   [sleep] that keeps the terminal busy, it is at least 4194304 s (48 days) *)
let gen_id =
  let counter = ref 0 in
  fun () ->
    counter := !counter + 1;
    if !counter >= 512 then counter := 1;
    (!counter * 4194304) + Unix.getpid ()

(* Command run by [sh -c] in a terminal, so that the program runs on its tty:
   a [sleep <id>] that keeps the terminal busy, which [find_tty] finds; the
   keyboard signals are ignored, so that they do not end it and give the
   terminal back to its shell. *)
let holder_command id =
  Printf.sprintf
    "trap '' INT QUIT TSTP; exec 2>/dev/null; sleep %d; exit 0 # SuperBOL Debug"
    id

(* [find_tty id] is the terminal device, relative to [/dev], and the pid of
   the process that runs [sleep <id>] in a terminal, if any *)
let find_tty id : (string * int) option Lwt.t =
  let id = string_of_int id in
  let ps = ("ps", [| "ps"; "-A"; "-o"; "tty=,pid=,args=" |]) in
  let sleep_process line =
    match List.filter (fun word -> word <> "") (String.split_on_char ' ' line) with
    | [ tty; pid; "sleep"; sleep_id ]
      when not (String.starts_with ~prefix:"?" tty) && sleep_id = id ->
        Option.map (fun pid -> (tty, pid)) (int_of_string_opt pid)
    | _ -> None
  in
  Lwt_process.with_process_in ps (fun process ->
      Lwt_stream.find_map sleep_process (Lwt_io.read_lines process#stdout))

(* [find_tty_retry session id] is [find_tty id], tried again every 0.1 s while
   not found, for about 2 s: the time for the terminal to start [sleep <id>] *)
let find_tty_retry session id =
  let rec loop tries : (string * int) option Lwt.t =
    match%lwt find_tty id with
    | Some _ as found -> Lwt.return found
    | None when tries <= 1 ->
        Log.warn session (fun k -> k "The terminal did not start in time");
        Lwt.return None
    | None ->
        let%lwt () = Lwt_unix.sleep 0.1 in
        loop (tries - 1)
  in
  loop 20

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

(* [setup session kind target] opens a terminal of [kind] for the program
   [target]; the integrated terminal is opened by the client of [session], if
   it supports it. Without terminal, the output of the program goes to pipes
   instead *)
let setup (session : Session.t) (kind : Custom_protocol.Terminal_option.t)
    target : Session.terminal Lwt.t =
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
    Lwt.return (Session.Output_pipes { stdout; stderr; stream })
  in
  match kind with
  | No_terminal -> output_pipes ()
  | Default_terminal when Sys.win32 -> Lwt.return Session.New_console
  | _ when Sys.win32 ->
      Custom_protocol.raise_error ~kind:Invalid_configuration
        "Only the default terminal is available on Windows"
  | _ -> (
      let disp_target =
        if String.length target > 50 then
          "..." ^ String.sub target (String.length target - 50) 50
        else target
      in
      let title = "SuperBOL Debug - " ^ disp_target in
      let id = gen_id () in
      let command = holder_command id in
      (* Return a promise that resolves on failure, and should be cancelled
         whenever we are not interested in it anymore. *)
      let spawn command =
        let terminal = command.(0) in
        match%lwt (Lwt_process.open_process_none ("", command))#status with
        | WEXITED 0 ->
            (* Wait forever for commands that immediately return beacuse they
               interact with a terminal server (such as gnome-terminal) *)
            fst (Lwt.task ())
        | WEXITED 127 ->
            Log.warn session (fun k -> k "%s not found" terminal);
            Lwt.return None
        | WEXITED code ->
            Log.warn session (fun k -> k "%s exited with code %d" terminal code);
            Lwt.return None
        | WSIGNALED signal | WSTOPPED signal ->
            Log.warn session (fun k ->
                k "%s was killed by signal %d" terminal signal);
            Lwt.return None
      in
      (* Has the client run [command] in its terminal of [terminal_kind] (in
         which the settings of the user apply); resolved, after a warning, if
         it fails *)
      let run_in_terminal terminal_kind =
        let arguments =
          Debug_protocol.Run_in_terminal_command.Arguments.make
            ~kind:terminal_kind ~title ~cwd:(Sys.getcwd ())
            ~args:[ "sh"; "-c"; command ] ()
        in
        (* Not cancelled with the promise, which would cancel the request *)
        match%lwt
          Lwt.no_cancel
            (Debug_rpc.exec_command session.client
               (module Debug_protocol.Run_in_terminal_command) arguments)
        with
        | _ -> fst (Lwt.task ()) (* never resolved *)
        | exception Debug_rpc.Request_failed (message, error) ->
            let reason =
              match error, message with
              | Some { format; _ }, _ | None, Some (Custom format) -> format
              | _ -> "unknown error"
            in
            Log.warn session (fun k ->
                k "The client failed to open a terminal: %s" reason);
            Lwt.return None
      in
      (* Resolved with [None] if the terminal fails *)
      let spawn_failure =
        match kind with
        | Gnome_terminal ->
            spawn [| "gnome-terminal"; "--title"; title; "--";
                     "sh"; "-c"; command |]
        | Konsole ->
            spawn [| "konsole"; "--title"; title; "--separate"; "--nofork";
                     "-e"; "sh"; "-c"; command |]
        | Xfce4_terminal ->
            spawn [| "xfce4-terminal"; "--title"; title; "--execute";
                     "sh"; "-c"; command |]
        | External when session.supports_run_in_terminal ->
            (* VS Code answers once the external terminal is closed *)
            run_in_terminal External
        | Integrated | Default_terminal when session.supports_run_in_terminal ->
            run_in_terminal Integrated
        | Integrated ->
            Log.warn session (fun k ->
                k "The client does not support integrated terminal");
            Lwt.return None
        | Xterm | External | Default_terminal ->
            spawn [| "xterm"; "-title"; title; "-e"; "sh"; "-c"; command |]
        | No_terminal -> assert false (* handled above *)
      in
      (* The first one to resolve cancels the other *)
      match%lwt Lwt.pick [ find_tty_retry session id; spawn_failure ] with
      | Some (name, pid) -> Lwt.return (Session.Tty { name; pid })
      | None ->
          Log.warn session (fun k ->
              k "Could not spawn a terminal: program outputs will go to the \
                 debug console");
          output_pipes ())

(* TODO: closing the terminal of the program belongs to the code that opened
   it (see [setup]), which should do it on the [Terminated] event. *)
let close (term : Session.terminal) =
  match term with
  | Tty { pid; _ } -> Unix.kill pid Sys.sigterm
  | New_console -> ()
  | Output_pipes { stdout; stderr; _ } ->
      Ez_pipe.delete stdout;
      Ez_pipe.delete stderr

(* Standard streams of the program, for GDB *)
let inferior_io (term : Session.terminal) : Gdb_lwt.Commands.inferior_io =
  match term with
  | Tty { name; _ } -> Tty (Filename.concat "/dev" name)
  | New_console -> New_console
  | Output_pipes { stdout; stderr; _ } ->
      Redirect_outputs
        { stdout = Ez_pipe.path stdout; stderr = Ez_pipe.path stderr }

(* Lines of the outputs of the program that do not go to a terminal, with
   their kind; the stream ends when the program has closed its outputs *)
let program_output (term : Session.terminal) =
  match term with
  | Tty _ | New_console -> Lwt_stream.of_list []
  | Output_pipes { stream; _ } -> stream
