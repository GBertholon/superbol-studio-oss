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

type debuggee_kind =
  | Launched  (* GDB runs the program, and kills it when it exits *)
  | Attached  (* GDB attached to a running program, and detaches at exit *)

(* Commands that resume the program, at the COBOL level *)
type step = Continue | Step_over | Step_into | Step_out

(* COBOL state of a debugging session *)
type t = {
  gdb : Gdb_lwt.Process.t;
  logger : Log.t;
  debuggee_kind : debuggee_kind;
  mutable started : bool;
  mutable map : Source_map.t;
  (* Breakpoints inserted in GDB, with their GDB number *)
  mutable breakpoints : int Breakpoint.Map.t;
  (* Breakpoints in COBOL files not in [map] yet *)
  mutable pending_breakpoints : Breakpoint.Set.t;
  (* NOTE: cob_get_field_str and cob_put_field_str are in GnuCOBOL >= 3.1 *)
  mutable has_cob_get_field_str : bool;
  mutable has_cob_put_field_str : bool;
  (* Repeated when the program stops on a line without COBOL source *)
  mutable last_step : step;
}

let create ~gdb ~logger ~debuggee_kind ~map =
  {
    gdb;
    logger;
    debuggee_kind;
    started = false;
    map;
    breakpoints = Breakpoint.Map.empty;
    pending_breakpoints = Breakpoint.Set.empty;
    has_cob_get_field_str = true;
    has_cob_put_field_str = true;
    last_step = Continue;
  }
