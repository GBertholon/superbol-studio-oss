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

module Types = Cobol_debugger.Types

type int_or_string = Int of int | String of string
type var_cat = Local | Global

type t = {
  (* Connection with the client *)
  client : Debug_rpc.t;
  (* Set by launch or attach: debug messages are sent to the client *)
  mutable verbose : bool;
  (* Set by launch or attach *)
  mutable debug_ctx : Cobol_debugger.Context.t option;
  (* Set by launch: the program runs without debugging *)
  mutable no_debug : bool;
  terminal : Terminal.t;
  show_details : bool;
  mutable started : bool;
  mutable need_continue : bool;
  mutable attached : bool;
  variable_handles : (int_or_string * var_cat) Handles.t;
  mutable global_variables : Types.Debugger_variable.t list Lwt.t IntMap.t;
}

let create client =
  (* let show_details = Settings.displayVariableAttributes () in *)
  {
    client;
    verbose = false;
    debug_ctx = None;
    no_debug = false;
    terminal = Terminal.create ();
    started = false;
    need_continue = false;
    attached = false;
    variable_handles = Handles.create Handles.var_handles_start;
    global_variables = IntMap.empty;
    show_details = true;
  }

(* [f ctx], or fails with a [Not_started] error if GDB is not started *)
let with_debug_ctx session f =
  match session.debug_ctx with
  | Some ctx -> f ctx
  | None ->
      Custom_protocol.raise_error ~kind:Not_started
        "The debugger is not started"

(* [f gdb], or fails with a [Not_started] error if GDB is not started *)
let with_gdb session f =
  match session.debug_ctx with
  | Some ctx -> f ctx.gdb
  | None ->
      Custom_protocol.raise_error ~kind:Not_started
        "The debugger is not started"
