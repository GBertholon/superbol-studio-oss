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

type kind =
  | Gdb_input  (** GDB/MI line sent to GDB *)
  | Gdb_output  (** GDB/MI line received from GDB *)
  | Debug
  | Warning

(** Message builder, called by a logger only if it keeps the message *)
type 'a msgf = (('a, Format.formatter, unit, unit) format4 -> 'a) -> unit

type t = { log : 'a. kind -> 'a msgf -> unit }

let gdb_input logger line = logger.log Gdb_input (fun k -> k "%s" line)
let gdb_output logger line = logger.log Gdb_output (fun k -> k "%s" line)
let debug logger msgf = logger.log Debug msgf
let warn logger msgf = logger.log Warning msgf
