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

type t

external create : unit -> t = "ez_pipe_create"
external path : t -> string = "ez_pipe_path"
external wait_writer : t -> Unix.file_descr = "ez_pipe_wait_writer"
external delete : t -> unit = "ez_pipe_delete"
