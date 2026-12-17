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

type thread = { id : int; target_id : int; name : string option }

type frame = {
  level : int;
  func : string option;
  from : string option;  (** Library of the function *)
  file : string option;  (** Full name of the source file *)
  line : int option;
}

type symbol = { line : int; name : string; type_ : string; description : string }

type file_symbols = { filename : string; fullname : string; symbols : symbol list }

type stop_reason =
  | Breakpoint_hit of { breakpoint_number : int }
  | Location_reached
  | End_stepping_range
  | Function_finished
  | Signal_received
  | Exited_normally
  | Exited of int  (** Exit code *)
  | Solib_event of { added : string list; removed : string list }
      (** Libraries loaded or unloaded *)
  | Other of string

type output_kind =
  | Console  (** Output of GDB commands *)
  | Log  (** Log messages of GDB *)
  | Program_stdout  (** Standard output of the program *)
  | Program_stderr  (** Error output of the program *)

(** Events that GDB reports on its own, outside replies to commands *)
type event =
  | Running
  | Stopped of { reason : stop_reason; thread_id : int option; frame : frame }
  | Thread_created of int
  | Thread_exited of int
  | Library_loaded of string
  | Library_unloaded of string
  | Output of output_kind * string
