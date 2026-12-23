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

(** Handlers of the GDB events. *)

(** [setup session debug_session] sets the handlers for the events of the GDB of
    [debug_session]. *)
val setup: Session.t -> Session.debug_session -> unit

(** [on_output_event session kind output] sends [output] to the client, as a
    line of the category of [kind]. *)
val on_output_event
  : Session.t
  -> Gdb_lwt.Types.output_kind
  -> string
  -> unit Lwt.t
