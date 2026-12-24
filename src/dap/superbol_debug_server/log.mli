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

(** Logging of the DAP server. *)

(** {1 Messages of a client session} *)

(** [debug session msgf] sends a debug message, shown only if the session
    shows debug logs *)
val debug : Session.t -> 'a Gdb_lwt.Log.msgf -> unit

(** [warn session msgf] sends a warning *)
val warn : Session.t -> 'a Gdb_lwt.Log.msgf -> unit

(** [gdb_logger session] and [cobol_logger session] send the warnings to the
    client as output events, and the other log messages only if the
    [session] shows debug logs. *)
val gdb_logger: Session.t -> Gdb_lwt.Log.t
val cobol_logger: Session.t -> Cobol_debugger.Log.t

(** {1 Messages of the whole server, written on stdout/stderr} *)

val server_info : 'a Logs.log
val server_warn : 'a Logs.log
val server_err : 'a Logs.log

(** [Logs] reporter writing to stdout/stderr through Lwt.
    [App] messages go to stdout, all other levels to stderr. *)
val server_reporter : unit -> Logs.reporter
