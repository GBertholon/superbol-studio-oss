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


(** Commands of GDB/MI, sent to a {!Gdb_process.t}.

    The promises of these commands are rejected with {!Error} when GDB replies
    with an error. They stay pending if no reply comes, for instance if GDB
    ends before replying. *)

open Types

(** Error reply of GDB to a command, or reply of an unexpected class. *)
exception Error of string

(** [interpreter_exec_console gdb command] runs a command of the CLI of GDB,
    and returns its output, errors and warnings included. It never rejects
    with {!Error}. *)
val interpreter_exec_console : Gdb_process.t -> string -> string Lwt.t

(** [set_source_directories gdb dirs] makes GDB look for source files in
    [dirs] (only). *)
val set_source_directories : Gdb_process.t -> string list -> unit Lwt.t

(** {2 Program} *)

(** How do we handle the inferior program IO *)
type inferior_io =
  | Tty of string  (** Use the Unix TTY at the given path *)
  | New_console    (** Use a new console (only on Windows) *)
  | Redirect_outputs of { stdout : string; stderr : string }
  (** The standard input is the null device, and the standard and error
      outputs are appended to the given files *)

(** [load_program gdb ?cwd ?env ~io ?args program] sets GDB up to debug the
    executable [program], without running it.

    The program runs in the directory [cwd] (by default, the working directory
    of GDB), with the variables of [env] added to its environment, the
    arguments [args], and its standard streams set by [io]. *)
val load_program
  : Gdb_process.t
  -> ?cwd:string
  -> ?env:(string * string) list
  -> io:inferior_io
  -> ?args:string list
  -> string
  -> unit Lwt.t

(** {2 Targets} *)

val target_attach : Gdb_process.t -> int -> unit Lwt.t
val target_select_remote : Gdb_process.t -> string -> unit Lwt.t
val target_detach : Gdb_process.t -> unit Lwt.t

(** {2 Execution} *)

val exec_run : Gdb_process.t -> unit Lwt.t
val exec_continue : Gdb_process.t -> unit Lwt.t
val exec_next : Gdb_process.t -> unit Lwt.t
val exec_step : Gdb_process.t -> unit Lwt.t
val exec_finish : Gdb_process.t -> unit Lwt.t

(** [exec_until gdb location] runs the program until it reaches
    [location]. *)
val exec_until : Gdb_process.t -> string -> unit Lwt.t

val exec_interrupt : Gdb_process.t -> unit Lwt.t

(** {2 Breakpoints} *)

(** [break_insert gdb location] inserts a breakpoint, and returns its number.
    [temporary] breakpoints are deleted when hit, [ignore_count] is the number
    of hits to ignore, and [pending] (default [false]) allows breakpoints
    whose location is not known yet, e.g. in a library loaded later. *)
val break_insert
  : Gdb_process.t
  -> ?temporary:bool
  -> ?ignore_count:int
  -> ?condition:string
  -> ?pending:bool
  -> string
  -> int Lwt.t

val break_delete : Gdb_process.t -> int list -> unit Lwt.t

(** {2 Threads and stack} *)

val thread_info : Gdb_process.t -> thread list Lwt.t

(** [stack_list_frames gdb ?thread ?max_level ()] lists the frames of the
    stack of [thread] (the current one by default), up to [max_level]. *)
val stack_list_frames
  : Gdb_process.t
  -> ?thread:int
  -> ?max_level:int
  -> unit
  -> frame list Lwt.t

(** Current frame *)
val stack_info_frame : Gdb_process.t -> frame Lwt.t

(** Number of frames in the stack of the current thread *)
val stack_info_depth : Gdb_process.t -> int Lwt.t

(** [stack_select_frame gdb level] selects the frame at [level] of the stack
    of the current thread, e.g. for [exec_finish] to return from it. *)
val stack_select_frame : Gdb_process.t -> int -> unit Lwt.t

(** [stack_list_variables gdb ~thread ~frame] lists the names and values of
    the variables of [frame] in [thread]. *)
val stack_list_variables
  : Gdb_process.t
  -> thread:int
  -> frame:int
  -> (string * string) list Lwt.t

(** {2 Data and symbols} *)

(** [data_evaluate_expression gdb ?thread ?frame expression] returns the
    value of [expression], in [frame] of [thread] if given. *)
val data_evaluate_expression
  : Gdb_process.t
  -> ?thread:int
  -> ?frame:int
  -> string
  -> string Lwt.t

(* TODO: We should probably replace that with a cleaner API such as -var-assign *)
(** [gdb_set_var gdb name value] assigns [value], a C expression, to the
    variable [name] of the program. *)
val gdb_set_var : Gdb_process.t -> string -> string -> unit Lwt.t

(** [symbol_info_variables gdb ~name] lists the global variables whose name
    matches the regular expression [name], with debug information, by
    file. *)
val symbol_info_variables : Gdb_process.t -> name:string -> file_symbols list Lwt.t
