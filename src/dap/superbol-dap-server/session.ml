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

module Mi2 = Superbol_gdb_adapter.Mi2
module Types = Superbol_gdb_adapter.Types

type int_or_string = Int of int | String of string
type var_cat = Local | Global

type t = {
  debugger : Mi2.t;
  show_details : bool;
  mutable started : bool;
  mutable need_continue : bool;
  mutable attached : bool;
  mutable variable_handles : (int_or_string * var_cat) Handles.t;
  mutable global_variables : Types.Debugger_variable.t list Lwt.t IntMap.t;
}

let create server =
  (* let show_details = Settings.displayVariableAttributes () in *)
  let event_emitter : 'a. 'a Mi2.event_sender =
    fun m x -> Debug_rpc.send_event server m x
  in
  let debugger = Mi2.create Mi2.{ event_emitter } in
  {
    debugger;
    started = false;
    need_continue = false;
    attached = false;
    variable_handles = Handles.create Handles.var_handles_start;
    global_variables = IntMap.empty;
    show_details = true;
  }
