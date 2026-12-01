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

type kind = Debug | Warning

type 'a msgf = 'a Gdb_lwt.Log.msgf

type t = { log : 'a. kind -> 'a msgf -> unit }

let debug logger msgf = logger.log Debug msgf
let warn logger msgf = logger.log Warning msgf
