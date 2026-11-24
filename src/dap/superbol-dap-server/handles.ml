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

(** Integer handles given to the DAP client to refer to server-side values
    (stack frames, variables). *)

open EzCompat

type 'a t = { mutable map : 'a IntMap.t; mutable next : int; start : int }

let create start = { map = IntMap.empty; next = start; start }

let reset handles =
  handles.map <- IntMap.empty;
  handles.next <- handles.start

let set handles value =
  let handle = handles.next in
  handles.next <- handles.next + 1;
  handles.map <- IntMap.add handle value handles.map;
  handle

let get handle handles = IntMap.find handle handles.map
let get_opt handle handles = IntMap.find_opt handle handles.map

let stack_handles_start = 1000
let var_handles_start = (512 * 256) + stack_handles_start
