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

(** Debug Adapter Protocol server. *)

(** [run ?sockaddr ()] serves a single client over stdin/stdout, until the
    client closes the connection.  With [sockaddr], it instead serves every
    client connecting to that address, until SIGINT or SIGTERM. *)
val run : ?sockaddr:Unix.sockaddr -> unit -> unit
