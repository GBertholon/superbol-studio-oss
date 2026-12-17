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

open Types

(** A running GDB process *)
type t

(** Raised by commands sent to a GDB that exits (or crashes) before
    replying, with the exit status of GDB. *)
exception Exited of Unix.process_status

(** Raised by [spawn] on Windows when GDB is a Cygwin program, which is currently
    not supported. *)
exception Cygwin_gdb

(** [spawn ~gdb_path] starts a GDB process and setups it for use with this
    library. The promise resolves once GDB is ready (on its first prompt), or
    fails with [Exited] if GDB exits before (for instance with status 127 when
    [gdb_path] cannot be executed). *)
val spawn: logger:Log.t -> gdb_path:string -> t Lwt.t

(** Stream of events reported by GDB. The stream ends with the output of GDB.
    It should be consumed, as its events are kept until then. *)
val events: t -> event Lwt_stream.t

(** [exit gdb] asks GDB to exit, and returns its exit status once it has
    exited. *)
val exit: t -> Unix.process_status Lwt.t

(** [wait gdb] waits for GDB to exit, and returns its exit status. *)
val wait: t -> Unix.process_status Lwt.t

(**/**)

(* Semi-private functions for other modules in [Gdb_lwt] *)

(* [send_command gdb command] sends the GDB/MI [command],
   and returns the reply of GDB, whatever its class (including [Error]). *)
val send_command: t -> string -> Mi_record.result Lwt.t

(* [send_command_capturing_output gdb command] is like [send_command], but
   also returns the text of the console and log stream records read until the
   reply. These records are not pushed as events.
   Capturing commands are executed sequentially. *)
val send_command_capturing_output
  : t -> string -> (Mi_record.result * string) Lwt.t
