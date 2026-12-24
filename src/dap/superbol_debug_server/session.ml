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

(** State of a debugging session, i.e. of one client connection. *)

open EzCompat
open Cobol_debugger.Types

type int_or_string = Int of int | String of string
type var_cat = Local | Global

(* Where the standard streams of the debugged program go (see {!Terminal}) *)
type debuggee_io =
  (* Terminal, external or integrated: its tty, and the [pid] of the holder
     process that keeps it busy (see [Terminal.holder_command]) *)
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

(* A program debugged under GDB, by launch or attach *)
type debug_session = {
  ctx : Cobol_debugger.Context.t;
  debuggee_io : debuggee_io option;
  (* Resolved once the outputs of the program, if they do not go to a
     terminal, are sent to the client *)
  program_output_sent : unit Lwt.t;
  variable_handles : (int_or_string * var_cat) Handles.t;
  mutable global_variables : Debugger_variable.t list Lwt.t IntMap.t;
}

(* What runs the program, if the server started it *)
type debug_state =
  (* Also when a terminal runs the program without debugging *)
  | Not_attached
  | Debugging of debug_session
  (* Without debugging, its outputs read by the server *)
  | Running_without_debug of Lwt_process.process_full

type t = {
  (* Connection with the client *)
  client : Debug_rpc.t;
  (* Set by initialize: the client can be sent [runInTerminal] requests *)
  mutable supports_run_in_terminal : bool;
  (* Set by launch or attach: debug messages are sent to the client *)
  mutable show_debug_logs : bool;
  (* Set by launch or attach *)
  mutable display_variable_attributes : bool;
  (* Set by launch or attach *)
  mutable state : debug_state;
}

let create client =
  {
    client;
    supports_run_in_terminal = false;
    show_debug_logs = false;
    display_variable_attributes = false;
    state = Not_attached;
  }

(* [f debug_session], or fails with a [Not_started] error if GDB is not
   started *)
let with_debug_session session f =
  match session.state with
  | Debugging debug_session -> f debug_session
  | Not_attached | Running_without_debug _ ->
      Custom_protocol.raise_error ~kind:Not_started
        "The debugger is not started"

(* [f ctx], or fails with a [Not_started] error if GDB is not started *)
let with_debug_ctx session f =
  with_debug_session session (fun debug_session -> f debug_session.ctx)

(* [f gdb], or fails with a [Not_started] error if GDB is not started *)
let with_gdb session f =
  with_debug_session session (fun debug_session -> f debug_session.ctx.gdb)
