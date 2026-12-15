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

(** Named pipes, read by the program that creates them: FIFOs on Unix, and
    \\.\pipe\ pipes on Windows.

    The functions raise [Unix.Unix_error] on failure. *)

type t

(** [create ()] creates a pipe with a new random name: in $TMPDIR (or
    /tmp) on Unix, and in \\.\pipe\ on Windows. Only the current user can
    open it. *)
val create : unit -> t

(** Path of the pipe, for the writer to open it *)
val path : t -> string

(** [wait_writer pipe] blocks until a writer opens [pipe], and returns its
    read end, which reaches the end of file once the writer closes it. The
    caller closes this descriptor.

    The OCaml runtime lock is released meanwhile, so that other threads can run
    (with [Lwt_preemptive.detach], for instance). Called at most once, and not
    after [delete]. *)
val wait_writer : t -> Unix.file_descr

(** [delete pipe] makes a [wait_writer] still waiting return, at the end of
    file, and then deletes the pipe. *)
val delete : t -> unit
