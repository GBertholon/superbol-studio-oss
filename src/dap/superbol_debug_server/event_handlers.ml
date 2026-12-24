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

(** Handlers of the events of GDB, reported to the client as DAP events *)

open Gdb_lwt.Types
open Debug_protocol

(* The session ends with the program: GDB exits, and then [on_gdb_exit]
   reports the end of the session *)
let on_program_exit (session : Session.t)
    (debug_session : Session.debug_session) exit_code =
  Log.debug session (fun k -> k "Program exited with code %d" exit_code);
  let%lwt () =
    (* The outputs of the program end once it has closed them, unless a
       process that it started keeps them open: then, the rest of the output
       may come after [Exited] *)
    Lwt.choose [ debug_session.program_output_sent; Lwt_unix.sleep 1. ]
  in
  let%lwt () =
    Debug_rpc.send_event session.client (module Exited_event)
      (Exited_event.Payload.make ~exit_code)
  in
  let%lwt _status = Gdb_lwt.Process.exit debug_session.ctx.gdb in
  Lwt.return_unit

(* Reports a stop shown to the user *)
let send_stopped_event (session : Session.t) debug_session ~reason ~thread_id =
  let send reason ?all_threads_stopped () =
    Debug_rpc.send_event session.client (module Stopped_event)
      (Stopped_event.Payload.make ~reason ?all_threads_stopped ?thread_id ())
  in
  match reason with
  | Breakpoint_hit _ | Location_reached | End_stepping_range
  | Function_finished -> send Step ~all_threads_stopped:true ()
  | Signal_received -> send (Custom "signal received") ()
  | Other _ -> send Exception ()
  | Exited_normally -> on_program_exit session debug_session 0
  | Exited exit_code -> on_program_exit session debug_session exit_code
  | Solib_event _ -> send (Custom "shared library event") ()

let on_stopped_event session (debug_session : Session.debug_session) ~reason
    ~thread_id ~frame =
  match%lwt
    Cobol_debugger.Execution.handle_spurious_stop debug_session.ctx ~reason
      ~frame
  with
  | true -> Lwt.return_unit
  | false -> send_stopped_event session debug_session ~reason ~thread_id

let on_running_event (_session : Session.t) =
  (* TODO: send a [continued] event when the program was resumed without a
     request of the client, e.g. by a command typed in the debug console. This
     needs the thread id of [*running] in [Gdb_lwt]. We should skip it after
     hidden stops, for clients that expect a [continued] event to match a
     [stopped] event. *)
  Lwt.return_unit

let on_thread_created_event (session : Session.t) thread_id =
  Debug_rpc.send_event session.client (module Thread_event)
    (Thread_event.Payload.make ~reason:Started ~thread_id)

let on_thread_exited_event (session : Session.t) thread_id =
  Debug_rpc.send_event session.client (module Thread_event)
    (Thread_event.Payload.make ~reason:Exited ~thread_id)

(* These library loaded events are necessary for programs in attach mode *)
let on_library_loaded_event ctx lib =
  Cobol_debugger.Breakpoints.on_libraries ctx ~added:[ lib ] ~removed:[]

let on_library_unloaded_event ctx lib =
  Cobol_debugger.Breakpoints.on_libraries ctx ~added:[] ~removed:[ lib ]

let on_output_event (session : Session.t) kind output =
  match kind with
  | Console when not session.show_debug_logs ->
      Lwt.return_unit
  | Program_stdout | Program_stderr | Log | Console ->
      let output =
        if String.ends_with ~suffix:"\n" output then output else output ^ "\n"
      in
      let category =
        match kind with
        | Program_stdout -> Output_event.Payload.Category.Stdout
        | Program_stderr -> Stderr
        | Log | Console -> Console
      in
      Debug_rpc.send_event session.client (module Output_event)
        (Output_event.Payload.make ~category ~output ())

let on_event session (debug_session : Session.debug_session) (event : event) =
  match event with
  | Running -> on_running_event session
  | Stopped { reason; thread_id; frame } ->
      on_stopped_event session debug_session ~reason ~thread_id ~frame
  | Thread_created thread_id -> on_thread_created_event session thread_id
  | Thread_exited thread_id -> on_thread_exited_event session thread_id
  | Library_loaded lib -> on_library_loaded_event debug_session.ctx lib
  | Library_unloaded lib -> on_library_unloaded_event debug_session.ctx lib
  | Output (kind, output) -> on_output_event session kind output

let on_gdb_exit (session : Session.t) (debug_session : Session.debug_session)
    _exit_code =
  Option.iter Terminal.close debug_session.debuggee_io;
  Debug_rpc.send_event session.client (module Terminated_event)
    (Terminated_event.Payload.make ())

(* [setup session debug_session] setups the events handlers on the GDB of
   [debug_session] *)
let setup session (debug_session : Session.debug_session) =
  Lwt.async (fun () ->
      Lwt_stream.iter_s
        (fun event ->
           (* NOTE: events are handled one at a time, in the order of GDB *)
           try%lwt on_event session debug_session event
           with exn ->
             Log.warn session (fun k ->
                 k "Failed to handle a GDB event: %s" (Printexc.to_string exn));
             Lwt.return_unit)
        (Gdb_lwt.Process.events debug_session.ctx.gdb));
  Lwt.async (fun () ->
      let%lwt exit_code = Gdb_lwt.Process.wait debug_session.ctx.gdb in
      on_gdb_exit session debug_session exit_code)
