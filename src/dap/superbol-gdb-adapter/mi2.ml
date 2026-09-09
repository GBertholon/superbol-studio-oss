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

include Types
module Dict = Map.Make (String)

type 'a event_sender =
  (module Debug_protocol.EVENT with type Payload.t = 'a) -> 'a -> unit Lwt.t

type event_emitter = { event_emitter : 'a. 'a event_sender }

type t = {
  mutable gdb_path : string;
  mutable proc_env : string Dict.t;
  mutable no_debug : bool;
  mutable gdb_tty : Types.Gdb_tty.t;
  mutable cobcrun_path : string;
  mutable gdb_target_wrapper_path : string;
  mutable use_cobcrun : bool;
  mutable source_dirs : string list;
  mutable breakpoints : int Breakpoint.Map.t; (* or set *)
  mutable ignored_breakpoints : Breakpoint.Set.t;
  mutable last_step_command : t -> bool Lwt.t;
  mutable has_cob_put_field_str : bool;
  mutable has_cob_get_field_str : bool;
  mutable subroutine : int; (* for step into / step over *)
  mutable map : Source_map.t;
  mutable tok : int;
  mutable handlers : (Mi_node.result -> unit) Int_map.t;
  mutable process : Lwt_process.process_full option;
  mutable tty_name : string option;
  mutable tty_pid : int option;
  mutable new_console : bool;
  buffer : Smart_buffer.t;
  errbuf : Smart_buffer.t;
  event_emitter : 'a. 'a event_sender;
  session_id : int;
}

type system = Unix | Windows | Macos

let detect_system () =
  if Sys.unix then Unix else if Sys.win32 then Windows else Macos (* FIXME *)

exception Error of string

let error ?src fmt =
  Format.kasprintf
    (fun s ->
       let msg =
         match src with None -> s | Some src -> s ^ " (from " ^ src ^ ")"
       in
       Error msg)
    fmt

let init mi2 gdb_path proc_env no_debug gdb_tty cobcrun_path gdb_target_wrapper_path
    use_cobcrun source_dirs =
  let proc_env =
    let env = Dict.of_seq @@ Util.get_env () in
    Dict.union (fun _n _v1 v2 -> Some v2) env proc_env
  in
  mi2.gdb_path <- gdb_path;
  mi2.proc_env <- proc_env;
  mi2.no_debug <- no_debug;
  mi2.gdb_tty <- gdb_tty;
  mi2.cobcrun_path <- cobcrun_path;
  mi2.gdb_target_wrapper_path <- gdb_target_wrapper_path;
  mi2.use_cobcrun <- use_cobcrun;
  mi2.source_dirs <- source_dirs

type failure_handling = Resolve | Reject

module Events : sig
  val quit : t -> unit
  val signal_stop : t -> Mi_node.async -> unit
  val stopped : t -> Mi_node.async -> unit
  val step_end : t -> Mi_node.async -> unit
  val step_out_end : t -> Mi_node.async -> unit
  val thread_created : t -> Mi_node.async -> unit
  val thread_exited : t -> Mi_node.async -> unit
  val exited_normally : t -> Mi_node.async -> unit
  val message : t -> Mi_node.stream_kind -> string -> unit
end = struct
  module Dp = Debug_protocol

  let quit ({ event_emitter; _ } : t) =
    let payload = Dp.Terminated_event.Payload.make () in
    Lwt.async @@ fun () -> event_emitter (module Dp.Terminated_event) payload

  let signal_stop ({ event_emitter; _ } : t) anode =
    let thread_id = Mi_node.(afield anode "id" |> Value.int) in
    let payload =
      Dp.Stopped_event.Payload.make ~reason:(Custom "user request")
        ~thread_id:(Some thread_id) ()
    in
    Lwt.async @@ fun () -> event_emitter (module Dp.Stopped_event) payload

  let stopped ({ event_emitter; _ } : t) anode =
    let thread_id = Mi_node.(afield anode "id" |> Value.int) in
    let payload =
      Dp.Stopped_event.Payload.make ~reason:Exception ()
        ~thread_id:(Some thread_id)
    in
    Lwt.async @@ fun () -> event_emitter (module Dp.Stopped_event) payload

  let step_end ({ event_emitter; _ } : t) anode =
    let thread_id = Mi_node.(afield anode "id" |> Value.int) in
    let payload =
      Dp.Stopped_event.Payload.make ~reason:Step
        ~all_threads_stopped:(Some true) ~thread_id:(Some thread_id) ()
    in
    Lwt.async @@ fun () -> event_emitter (module Dp.Stopped_event) payload

  let step_out_end ({ event_emitter; _ } : t) anode =
    let thread_id = Mi_node.(afield anode "id" |> Value.int) in
    let payload =
      Dp.Stopped_event.Payload.make ~reason:Step
        ~all_threads_stopped:(Some true) ~thread_id:(Some thread_id) ()
    in
    Lwt.async @@ fun () -> event_emitter (module Dp.Stopped_event) payload

  let thread_created ({ event_emitter; _ } : t) anode =
    let thread_id = Mi_node.(afield anode "id" |> Value.int) in
    let payload = Dp.Thread_event.Payload.make ~reason:Started ~thread_id in
    Lwt.async @@ fun () -> event_emitter (module Dp.Thread_event) payload

  let thread_exited ({ event_emitter; _ } : t) anode =
    let thread_id = Mi_node.(afield anode "id" |> Value.int) in
    let payload = Dp.Thread_event.Payload.make ~reason:Exited ~thread_id in
    Lwt.async @@ fun () -> event_emitter (module Dp.Thread_event) payload

  let exited_normally ({ event_emitter; _ } : t) _anode =
    let payload = Dp.Exited_event.Payload.make ~exit_code:0 in
    Lwt.async @@ fun () -> event_emitter (module Dp.Exited_event) payload

  let message ({ event_emitter; _ } : t) kind output =
    let category =
      match kind with
      | Mi_node.Target -> Dp.Output_event.Payload.Category.Stdout
      | Log -> Stderr
      | Console -> Console
    in
    let payload =
      Dp.Output_event.Payload.make ~category:(Some category) ~output ()
    in
    Lwt.async @@ fun () -> event_emitter (module Dp.Output_event) payload
end

(* Unique session ID to distinguish external terminals.
   In practice we will rarely have more than
   one terminal par VSCode instance. *)
let gen_session_id =
  let counter = ref 0 in
  fun () ->
    counter := !counter + 1;
    if !counter >= 512 then counter := 1;
    (!counter * 4194304) + Unix.getpid ()

let failwith_s fmt = Format.kasprintf failwith fmt

let stdin mi2 fmt =
  Format.kasprintf
    (fun s ->
       match mi2.process with
       | Some process ->
           Logs.debug (fun k -> k "stdin: %s" s);
           Lwt_io.write_line process#stdin s
       | None -> Lwt.return_unit)
    fmt

let target_cob_executable target cwd =
  let target = Util.remove_path_extension target in
  let target =
    if Filename.is_relative target then Filename.concat cwd target else target
  in
  let target = if Sys.win32 then target ^ ".exe" else target in
  Util.escape target

(* NOTE: this is never rejected unless on_failure=Reject ;
   however this may be pending forever if the reply cannot be read/parsed *)
let send_command mi2 command ?(on_failure = Reject) () : Mi_node.result Lwt.t =
  let promise, resolver = Lwt.wait () in
  match mi2.process with
  | Some _ ->
      mi2.tok <- mi2.tok + 1;
      mi2.handlers <-
        Int_map.add mi2.tok
          (fun (rnode : Mi_node.result) ->
             (* NOTE: node is always valid (if it can't be
                parsed, the handler can not even be called *)
             if rnode.class_ = Error && on_failure = Reject then (* default *)
               let msg = Mi_node.(rfield rnode "msg" |> Value.string) in
               Lwt.wakeup_later_exn resolver (error ~src:command "%s" msg)
             else Lwt.wakeup_later resolver rnode)
          mi2.handlers;
      let%lwt () = stdin mi2 "%d-%s" mi2.tok command in
      Lwt_unix.with_timeout 2. @@ fun () -> promise
  | None ->
      Lwt.wakeup_later_exn resolver (error "Child process not started");
      promise

let send_user_input mi2 command ?(thread_id = 0) ?(frame_level = 0) () : unit Lwt.t =
  ignore thread_id;
  ignore frame_level;
  match mi2.process with
  | Some _ ->
      mi2.tok <- mi2.tok + 1;
      mi2.handlers <- Int_map.add mi2.tok ignore mi2.handlers;
      stdin mi2 "%d%s" mi2.tok command
  | None -> Lwt.fail @@ error "Child process not started"

let init_commands mi2 target ?target_args cwd =
  let cwd' = "\"" ^ Util.escape cwd ^ "\"" in
  let dirs =
    "\""
    ^ String.concat "\" \"" (List.map Util.escape mi2.map.source_dirs)
    ^ "\""
  in
  let commands =
    (* NOTE: mi-async is GDB 7.8 (2014), was target-async before *)
    [
      send_command mi2 "gdb-set mi-async on" ();
      send_command mi2 "gdb-set print null-stop off" ();
      send_command mi2 "gdb-set print raw-values on" ();
      send_command mi2 "gdb-set print elements 1000" ();
      send_command mi2 "gdb-set print repeats 1000" ();
      send_command mi2 "gdb-set charset UTF-8" ();
      send_command mi2 ("environment-directory " ^ cwd') ();
      send_command mi2 "gdb-set stop-on-solib-events 1" ();
      send_command mi2 ("gdb-set directories " ^ dirs) ();
    ]
    |> List.rev
  in
  let commands =
    match target_args with
    | Some target_args ->
        let target_args =
          if mi2.use_cobcrun then
            Util.remove_path_extension target ^ " " ^ target_args
          else target_args
        in
        send_command mi2 ("gdb-set args " ^ target_args) () :: commands
    | None -> commands
  in
  let target_exec =
    if mi2.use_cobcrun then mi2.cobcrun_path else target_cob_executable target cwd
  in
  let commands =
    send_command mi2 ("file-exec-and-symbols \"" ^ target_exec ^ "\"") ()
    :: commands
  in
  let commands =
    match (mi2.tty_name, mi2.new_console) with
    | Some _, _ ->
        send_command mi2 ("gdb-set exec-wrapper " ^ mi2.gdb_target_wrapper_path) ()
        :: commands
    | None, true -> send_command mi2 "gdb-set new-console on" () :: commands
    | None, false ->
        (* TODO: Win32 *)
        send_command mi2 "gdb-set inferior-tty /dev/null" () :: commands
  in
  commands |> List.rev

let ( // ) = Filename.concat

let get_stack mi2 thread_id max_frame_levels : Stack.t list Lwt.t =
  Log.debug [ "getStack" ];
  let command = "stack-list-frames" in
  let command =
    if thread_id <> 0 then command ^ " --thread " ^ string_of_int thread_id
    else command
  in
  let command =
    if max_frame_levels <> 0 then command ^ " 0 " ^ string_of_int max_frame_levels
    else command
  in
  let%lwt (rnode : Mi_node.result) = send_command mi2 command () in
  let stack = Mi_node.rfield rnode "stack" in
  let stack =
    Mi_node.Value.kv_filter_map
      (fun key frame ->
         if key <> "frame" then None
         else
           let level, func, from, file, line =
             Mi_node.Value.
               ( field "level" frame |> int,
                 field "func" frame |> opt string,
                 field "from" frame |> opt string,
                 field "fullname" frame |> opt string,
                 field "line" frame |> opt int )
           in
           let function_ =
             match (func, from) with
             | Some func, _ -> func
             | None, Some from -> from
             | _ -> ""
           in
           let file, line, line_contents =
             match (file, line) with
             | Some file, Some line ->
                 begin match Source_map.get_line_cobol mi2.map file line with
                   | Some sline -> (sline.cob_file, sline.cob_line, sline.cobol_line)
                   | None -> (file, line, "")
                 end
             | _ -> ("(unknown)", 0, "")
           in
           Some Stack.{ level; function_; file; line; line_contents })
      stack
  in
  Lwt.return stack

(* NOTE: never rejected *)
let get_stack mi2 thread_id max_frame_levels : Stack.t list Lwt.t =
  try%lwt get_stack mi2 thread_id max_frame_levels with _exn -> Lwt.return []

let rec create ({ event_emitter } : event_emitter) =
  {
    gdb_path = "";
    proc_env = Dict.empty;
    no_debug = false;
    gdb_tty = Bool false;
    cobcrun_path = "";
    gdb_target_wrapper_path = "";
    use_cobcrun = false;
    source_dirs = [];
    breakpoints = Breakpoint.Map.empty;
    ignored_breakpoints = Breakpoint.Set.empty;
    last_step_command = continue;
    has_cob_put_field_str = true;
    has_cob_get_field_str = true;
    subroutine = -1;
    map = Source_map.empty;
    tok = 0;
    handlers = Int_map.empty;
    process = None;
    tty_name = None;
    tty_pid = None;
    new_console = false;
    buffer = Smart_buffer.create ~size:4096 ();
    errbuf = Smart_buffer.create ~size:4096 ();
    event_emitter;
    session_id = gen_session_id ();
  }

(* target = /path/to/prog.cob *)
and load mi2 cwd target target_args group : unit Lwt.t =
  let target =
    (* TODO: differs from target_cob_executable ? *)
    if mi2.use_cobcrun then target
    else
      let target = Unix.realpath (cwd // Filename.basename target) in
      let target = Filename.remove_extension target in
      if Sys.win32 then target ^ ".exe" else target
  in
  load_or_attach mi2 cwd target ~target_args group

and attach mi2 cwd target group : unit Lwt.t =
  let target =
    (* TODO: why file name is different between load and attach ?*)
    if Filename.is_relative target then Filename.concat cwd target else target
  in
  (* TODO: how about .exe under Windows ? *)
  load_or_attach mi2 cwd target group

and load_or_attach mi2 cwd target ?target_args group =
  if not (Sys.file_exists cwd) then Lwt.fail @@ error "cwd does not exist"
  else (
    begin try mi2.map <- Source_map.create cwd (target :: group) mi2.source_dirs
      with e -> Log.error [ Printexc.to_string e ]
    end;
    Log.debug [ "Source map created" ];
    Log.info [ Source_map.to_string mi2.map ];
    let%lwt () =
      match target_args with
      | Some _target_args -> setup_terminal mi2 target
      | None -> Lwt.return_unit
    in
    let args = [| "gdb"; "--interpreter=mi2"; "--quiet" |] in
    let env =
      Dict.to_seq mi2.proc_env
      |> Seq.map (fun (k, v) -> Format.sprintf "%s=%s" k v)
      |> Array.of_seq
    in
    let process = Lwt_process.open_process_full ~cwd ~env (mi2.gdb_path, args) in
    Logs.debug (fun k -> k "process launched");
    Lwt.async (fun () ->
        let rec loop () : unit Lwt.t =
          match%lwt Lwt_io.read_line process#stdout with
          | exception End_of_file -> Lwt.return_unit
          | line ->
              stdout mi2 line;
              loop ()
        in
        loop ());
    Lwt.async (fun () ->
        let rec loop () : unit Lwt.t =
          match%lwt Lwt_io.read_line process#stderr with
          | exception End_of_file -> Lwt.return_unit
          | line ->
              stderr mi2 line;
              loop ()
        in
        loop ());
    (* REVIEW: il faut peut-être capturer les exceptions dans ce async? *)
    Lwt.async (fun () ->
        match%lwt process#status with
        | WEXITED _ | WSIGNALED _ | WSTOPPED _ ->
            (* REVIEW: there is no Lwt_unix.kill? *)
            Option.iter (fun pid -> Unix.kill pid Sys.sigterm) mi2.tty_pid;
            Events.quit mi2;
            Lwt.return_unit);
    (* REVIEW: on doit peut-être attendre que le processus soit prêt comme
       dans le code précédent? *)
    mi2.process <- Some process;
    let commands = init_commands mi2 target ?target_args cwd |> List.rev in
    let%lwt _ : Mi_node.result list = Lwt.all commands in
    Logs.debug (fun k -> k "command sent");
    Lwt.return_unit)

and stdout mi2 data =
  Logs.debug (fun k -> k "stdout: %s" data);
  (* Smart_buffer.append mi2.buffer data; *)
  (* Smart_buffer.foreach_line mi2.buffer (fun b off len -> *)
  (* let line = Bytes.sub_string b off len in *)
  let lexbuf = Lexing.from_string ~with_positions:false data in
  try on_mi_node mi2 (Mi2_parser.node Mi2_lexer.token lexbuf) with _ -> ()
(* NOTE: (gdb) marker arrives here *)
(* ) *)

and stderr mi2 data =
  Logs.debug (fun k -> k "stderr: %s" data);
  Smart_buffer.append mi2.errbuf data;
  Smart_buffer.foreach_line mi2.errbuf (fun b off len ->
      log mi2 (Bytes.sub_string b off len))

and on_mi_node mi2 (node : Mi_node.t) =
  match node with
  | Result ({ token; class_; _ } as rnode) ->
      (* result = ^ *)
      let tok = match token with Some t -> t | _ -> 0 in
      begin match Int_map.find_opt tok mi2.handlers with
        | Some handler ->
            mi2.handlers <- Int_map.remove tok mi2.handlers;
            handler rnode
        | None ->
            if class_ = Error then
              log mi2 Mi_node.(rfield rnode "msg" |> Value.string)
            else Log.error [ "Unhandled: "; Mi_node.to_string node ]
      end
  | Stream { kind; output } ->
      (* stream = ~ @ & *)
      log mi2 ~kind output
  | Async ({ kind = Exec; class_; _ } as anode) ->
      (* async/exec = * *)
      (* Events.exec_async_output mi2 anode; *)
      let frame = Mi_node.afield anode "frame" in
      let frame_fullname, frame_line =
        Mi_node.Value.
          (field "fullname" frame |> string, field "line" frame |> int ~def:(-1))
      in
      mi2.subroutine <-
        Source_map.has_line_subroutine mi2.map frame_fullname frame_line;
      begin match class_ with
        | Running ->
            (* Event.(emit mi2 Running anode) *) ()
        | Stopped ->
            let reason = Mi_node.(afield anode "reason" |> Value.string) in
            Log.debug [ "stop:"; reason ];
            let has_line_cobol =
              Source_map.has_line_cobol mi2.map frame_fullname frame_line
            in
            begin match reason with
              | "breakpoint-hit" ->
                  (* extra fields: disp, bkpto, frame *)
                  if has_line_cobol then Events.step_end mi2 anode
                  else
                    let disposition =
                      (* del / keep *)
                      Mi_node.(afield anode "disp" |> Value.string)
                    in
                    if mi2.last_step_command == continue && disposition = "del" then
                      resume mi2 |> ignore
                    else step_over mi2 |> ignore
              | "location-reached" ->
                  if has_line_cobol then Events.step_end mi2 anode
                  else step_over mi2 |> ignore
              | "end-stepping-range" ->
                  if has_line_cobol then Events.step_end mi2 anode
                  else resume mi2 |> ignore
              | "function-finished" ->
                  if has_line_cobol then Events.step_out_end mi2 anode
                  else resume mi2 |> ignore
              | "signal-received" -> Events.signal_stop mi2 anode
              | "exited-normally" -> Events.exited_normally mi2 anode
              | "exited" ->
                  let exit_code =
                    Mi_node.(afield anode "exit-code" |> Value.string)
                  in
                  Log.info [ "Program exited with code "; exit_code ];
                  Events.quit mi2
              | "solib-event" ->
                  on_solib_event mi2 anode;
                  resume mi2 |> ignore
              | _ ->
                  if has_line_cobol then begin
                    Log.info [ "Unimplemented stop reason: "; reason ];
                    Events.stopped mi2 anode
                  end
                  else continue mi2 |> ignore
            end
        | Other _ | _ -> Log.debug [ Mi_node.to_string node ]
      end
  | Async ({ kind = Notify; class_; _ } as anode) ->
      (* async/notify = = *)
      let process_lib update_fun lib_msg map_msg =
        let lib = Mi_node.(afield anode "target-name" |> Value.string) in
        let map, changed = update_fun mi2.map lib in
        if changed then begin
          mi2.map <- map;
          Log.debug [ lib_msg; lib ];
          Log.debug [ map_msg; Source_map.to_string mi2.map ];
          reload_breakpoints mi2 |> ignore
        end
      in
      begin match class_ with
        | ThreadCreated -> Events.thread_created mi2 anode
        | ThreadExited -> Events.thread_exited mi2 anode
        | LibraryLoaded ->
            process_lib Source_map.add_lib "Added library to map: "
              "Source map created\n "
        | LibraryUnloaded ->
            process_lib Source_map.rem_lib "Removed library from map: "
              "Source map updated\n "
        | Running | Stopped | Other _ | _ -> Log.debug [ Mi_node.to_string node ]
      end
  | Async { kind = Status; _ } ->
      (* async/status = + *)
      ()

and on_solib_event mi2 anode =
  let process_libs event msg update_fun =
    let libs = Mi_node.(afield anode event) in
    let map, changed =
      Mi_node.Value.kv_fold
        (fun (map, changed) key lib ->
           if key <> "library" then (map, changed)
           else begin
             let lib = Mi_node.Value.string lib in
             Log.debug [ msg; "library:"; lib ];
             let map, res = update_fun map lib in
             (map, changed || res)
           end)
        (mi2.map, false) libs
    in
    mi2.map <- map;
    changed
  in
  let added = process_libs "added" "loaded" Source_map.add_lib in
  let removed = process_libs "removed" "unloaded" Source_map.rem_lib in
  if added || removed then begin
    Log.debug [ "Source map updated\n "; Source_map.to_string mi2.map ];
    reload_breakpoints mi2 |> ignore
  end

and start mi2 ?attach_target () : bool Lwt.t =
  Logs.debug (fun k -> k "start");
  let send cmd expected =
    let%lwt (rnode : Mi_node.result) = send_command mi2 cmd () in
    (* NOTE: this clears the terminal upon start, to hide a GDB warning *)
    let%lwt () =
      match mi2.tty_name with
      | None -> Lwt.return_unit
      | Some tty_name ->
          let path = "/dev" // tty_name in
          Lwt_io.with_file ~mode:Output path @@ fun oc ->
          Lwt_io.write oc "\x1B[2J\x1B[H"
    in
    if rnode.class_ = expected then Lwt.return false
    else Lwt.fail @@ error "Unexpected outcome on start"
  in
  if mi2.no_debug then send "exec-run" Running
  else
    (* let%lwt _args = Event.oncep mi2 Event.DebugReady in *)
    match attach_target with
    | None | Some "" -> send "exec-run" Running
    | Some t when Util.is_numeric t -> send ("target-attach " ^ t) Done
    | Some t -> send ("target-select remote " ^ t) Connected

and stop mi2 =
  Log.debug [ "stop" ];
  stop_or_detach mi2 "gdb-exit" Mi_node.Exit

and detach mi2 =
  Log.debug [ "detach" ];
  stop_or_detach mi2 "target-detach" Mi_node.Done

and stop_or_detach mi2 cmd expected =
  (* NOTE: pid might be null when calling this function
     (if called when launching gdb failed) *)
  match mi2.process with
  | Some process ->
      (* REVIEW: the previous code killed the process group itself. *)
      process#terminate;
      send_command mi2 cmd ~on_failure:Resolve () |> result_is expected
  | None -> Lwt.return false

and interrupt mi2 : bool Lwt.t =
  Log.debug [ "interrupt" ];
  send_command mi2 "exec-interrupt" () |> result_is Mi_node.Done

(* Repeats the last step command (continue, step_over, step_into, step_out) *)
and resume mi2 =
  Log.debug [ "resume" ];
  mi2.last_step_command mi2

and continue mi2 : bool Lwt.t =
  mi2.last_step_command <- continue;
  Log.debug [ "continue" ];
  send_command mi2 "exec-continue" () |> result_is Running

and step_over mi2 : bool Lwt.t =
  mi2.last_step_command <- step_over;
  Log.debug [ "stepOver" ];
  let cmd =
    if mi2.subroutine < 0 then "exec-next"
    else "exec-until " ^ string_of_int mi2.subroutine
  in
  send_command mi2 cmd () |> result_is Running

and step_into mi2 : bool Lwt.t =
  Log.debug [ "stepInto" ];
  mi2.last_step_command <- step_into;
  if mi2.subroutine < 0 then send_command mi2 "exec-step" () |> result_is Running
  else
    let%lwt (_rnode : Mi_node.result) =
      send_command mi2 ("break-insert -t " ^ string_of_int mi2.subroutine) ()
    in
    send_command mi2 "exec-step" () |> result_is Running

and step_out mi2 : bool Lwt.t =
  Log.debug [ "stepOut" ];
  mi2.last_step_command <- step_out;
  send_command mi2 "exec-finish" () |> result_is Running

and goto mi2 filename line : bool Lwt.t =
  Log.debug [ "goto" ];
  let filename = if filename = "" then "" else Util.escape filename ^ ":" in
  let target = "\"" ^ filename ^ string_of_int line ^ "\"" in
  let%lwt (_rnode : Mi_node.result) =
    send_command mi2 ("break-insert -t " ^ target) ()
  in
  send_command mi2 "exec-step" () |> result_is Running

and reload_breakpoints mi2 =
  Log.debug [ "reloadBreakpoints" ];
  let breakpoints = mi2.ignored_breakpoints in
  mi2.ignored_breakpoints <- Breakpoint.Set.empty;
  let promises =
    Breakpoint.Set.fold
      (fun bkpt promises -> add_breakpoint mi2 bkpt :: promises)
      breakpoints []
  in
  Lwt.all promises

(* TODO: add in map according to input data file/line/fun *)
and add_breakpoint mi2 (breakpoint : Breakpoint.t) : Breakpoint.t option Lwt.t =
  Log.debug [ "addBreakpoint" ];
  if Breakpoint.Map.mem breakpoint mi2.breakpoints then Lwt.return None
  else
    let loc_opt =
      match breakpoint.location with
      | Function fun_name -> Some ("\"" ^ Util.escape fun_name ^ "\"")
      | FileLine { file; line } -> (
          match Source_map.get_line_c mi2.map file line with
          | Some sline ->
              Some
                ("\"" ^ Util.escape sline.c_file ^ ":"
                 ^ string_of_int sline.c_line ^ "\"")
          | None ->
              Log.debug
                [
                  "addBreakPoint: ignoring breakpoint ";
                  "for unknown source file: ";
                  file;
                  ":";
                  string_of_int line;
                ];
              mi2.ignored_breakpoints <-
                Breakpoint.Set.add breakpoint mi2.ignored_breakpoints;
              None)
    in
    match loc_opt with
    | None -> Lwt.return None
    | Some loc ->
        let count =
          match breakpoint.count_condition with
          | None | Some "" -> ""
          | Some count when Util.is_numeric count -> "-t -i " ^ count
          | Some count when count.[0] = '>' ->
              let count = String.sub count 1 (String.length count - 2) in
              if Util.is_numeric count then "-i " ^ count
              else "-t" (* Invalid condition: temporary bp *)
          | Some _count -> "-t" (* Invalid condition: temporary bp *)
        in
        let cond =
          match breakpoint.condition with
          | None | Some "" -> ""
          | Some cond -> "-c " ^ cond
        in
        let%lwt (rnode : Mi_node.result) =
          send_command mi2
            ("break-insert -f " ^ loc ^ " " ^ count ^ " " ^ cond)
            ()
        in
        let bkpt = Mi_node.rfield rnode "bkpt" in
        let number = Mi_node.Value.(field "number" bkpt |> int) in
        (* NOTE: the following does not seem to be necessary *)
        (*
        let location =
          Mi_node.Value.(field "original-location" bkpt |> string) in
        let file, line =
          match String.split_on_char '\'' location with
          | file :: line :: [] ->
              file, (try int_of_string line with _ -> -1)
          | _ ->
              "", -1
        in
        let breakpoint = Breakpoint.{
          location = FileLine { file; line };
          condition = None;
          count_condition = None;
        } in
        *)
        mi2.breakpoints <- Breakpoint.Map.add breakpoint number mi2.breakpoints;
        Lwt.return (Some breakpoint)

(* NOTE: never rejected *)
and clear_breakpoints mi2 file : bool Lwt.t =
  Log.debug [ "clearBreakpoints" ];
  let is_breakpoint_for_file file (bp : Breakpoint.t) =
    match bp.location with
    | FileLine { file = f; line = _ } when file = f -> true
    | FileLine _ | Function _ -> false
  in
  let to_delete, remaining =
    Breakpoint.Map.fold
      (fun (bp : Breakpoint.t) n (del, rem) ->
         if is_breakpoint_for_file file bp then (string_of_int n :: del, rem)
         else (del, Breakpoint.Map.add bp n rem))
      mi2.breakpoints ([], Breakpoint.Map.empty)
  in
  if to_delete = [] then Lwt.return true
  else
    let%lwt (_rnode : Mi_node.result) =
      send_command mi2 ("break-delete " ^ String.concat " " to_delete) ()
    in
    mi2.breakpoints <- remaining;
    mi2.ignored_breakpoints <-
      Breakpoint.Set.filter
        (fun bp -> not (is_breakpoint_for_file file bp))
        mi2.ignored_breakpoints;
    Lwt.return true

and get_threads mi2 : Thread.t list Lwt.t =
  Log.debug [ "getThreads" ];
  if mi2.no_debug then Lwt.return []
  else
    let%lwt (rnode : Mi_node.result) = send_command mi2 "thread-info" () in
    let threads = Mi_node.rfield rnode "threads" in
    let threads =
      Mi_node.Value.map
        (fun thread ->
           let id, target_id, name =
             Mi_node.Value.
               ( field "id" thread |> int,
                 field "target-id" thread |> int,
                 field "name" thread |> opt string )
           in
           Thread.{ id; target_id; name })
        threads
    in
    Lwt.return threads

(* Retrive the list of global "storage" symbols (ie those stating with b_);
   results are grouped by file *)
(* NOTE: never rejected *)
and get_global_storage_symbols mi2 : File_symbols.t list Lwt.t =
  Log.debug [ "getGlobalStorageSymbols" ];
  try%lwt
    let%lwt (rnode : Mi_node.result) =
      send_command mi2 "symbol-info-variables --name \"^b_[0-9]*$\"" ()
    in
    let debug = Mi_node.(rfield rnode "symbols" |> Value.field "debug") in
    let symbols =
      Mi_node.Value.map
        (fun file_symbols ->
           let filename, fullname, symbols =
             Mi_node.Value.
               ( field "filename" file_symbols |> string,
                 field "fullname" file_symbols |> string,
                 field "symbols" file_symbols
                 |> map (fun symbol ->
                     let line, name, type_, description =
                       ( field "line" symbol |> int,
                         field "name" symbol |> string,
                         field "type" symbol |> string,
                         field "description" symbol |> string )
                     in
                     Symbol.{ line; name; type_; description }) )
           in
           File_symbols.{ filename; fullname; symbols })
        debug
    in
    Lwt.return symbols
  with _exn -> Lwt.return []

(* Retrieve the list of local "storage" variables (ie those strating with b_) *)
(* NOTE: never rejected *)
and get_local_storage_variables mi2 thread_id frame_level :
  Debugger_variable.t list Lwt.t =
  Log.debug [ "getLocalStorageVariables" ];
  let%lwt fun_name_opt = get_current_function_name mi2 in
  match fun_name_opt with
  | None -> Lwt.return []
  | Some fun_name -> (
      try%lwt
        let%lwt (rnode : Mi_node.result) =
          send_command mi2
            ("stack-list-variables --thread " ^ string_of_int thread_id
             ^ " --frame " ^ string_of_int frame_level ^ " --all-values")
            ()
        in
        Mi_node.(rfield rnode "variables")
        |> Mi_node.Value.fold
          (fun vars v ->
             let c_name, value =
               Mi_node.Value.
                 (field "name" v |> string, field "value" v |> string)
             in
             if String.starts_with ~prefix:"b_" c_name then
               Source_map.find_local_by_c mi2.map fun_name c_name
               |> Option.fold ~none:vars ~some:(fun dv ->
                   Debugger_variable.set_value dv value;
                   dv :: vars)
             else vars)
          []
        |> List.rev |> Lwt.return
      with _exn -> Lwt.return [])

(* Find a (local) variable by its C name and get its value *)
(* NOTE: thread_id and frame_level are actually never passed to this function *)
and eval_local_c_variable mi2 c_name ?(thread_id = 0) ?(frame_level = 0) () :
  Debugger_variable.t option Lwt.t =
  Log.debug [ "evalCLocalVariable "; c_name ];
  let%lwt fun_name_opt = get_current_function_name mi2 in
  match fun_name_opt with
  | None -> Lwt.return None
  | Some fun_name -> (
      let dv_opt = Source_map.find_local_by_c mi2.map fun_name c_name in
      match dv_opt with
      | Some dv ->
          let%lwt () = eval_variable mi2 dv ~thread_id ~frame_level () in
          Lwt.return (Some dv)
      | None -> Lwt.return None)

(* Find a global variable by its C name and get its value *)
and eval_global_c_variable mi2 c_name : Debugger_variable.t option Lwt.t =
  Log.debug [ "evalCGlobalVariable "; c_name ];
  let dv_opt = Source_map.find_global_by_c mi2.map c_name in
  match dv_opt with
  | Some dv ->
      let%lwt () = eval_variable mi2 dv () in
      Lwt.return (Some dv)
  | None -> Lwt.return None

(* Find a global symbol by its C name and get its value *)
and eval_global_symbol mi2 (s : Localized_symbol.t) : Debugger_variable.t Lwt.t =
  Log.debug [ "evalGlobalSymbol" ];
  let dv_opt =
    Source_map.find_global_by_c mi2.map ~c_file:s.filename s.symbol.name
  in
  match dv_opt with
  | Some v ->
      let%lwt () = eval_variable mi2 v () in
      Lwt.return v
  | None -> Lwt.fail @@ error "Unknown symbol: %s" s.symbol.name

(* This updates the variable description *)
and eval_variable mi2 (dv : Debugger_variable.t) ?(thread_id = 0) ?(frame_level = 0)
    () =
  let command = "data-evaluate-expression " in
  let arguments =
    if thread_id <> 0 then
      "--thread " ^ string_of_int thread_id ^ " --frame "
      ^ string_of_int frame_level ^ " "
    else ""
  in
  let c_name = Util.escape dv.c_name in
  let expression =
    if mi2.has_cob_get_field_str && dv.is_field then
      "\"(char *)cob_get_field_str_buffered(&" ^ c_name ^ ")\""
    else if dv.is_field then c_name ^ ".data"
    else c_name
  in
  try%lwt
    let%lwt (rnode : Mi_node.result) =
      send_command mi2 (command ^ arguments ^ expression) ()
    in
    let value = Mi_node.(rfield rnode "value" |> Value.string) in
    begin if mi2.has_cob_get_field_str && dv.is_field then
        Debugger_variable.set_value_preformatted dv value
      else Debugger_variable.set_value dv value
    end;
    Lwt.return_unit
  with exn ->
    (* review this code *)
    let msg = Printexc.to_string exn in
    (* NOTE: cob_get_field_str added (06/2020) in GC 3.1 (12/2020) *)
    let re = Str.regexp_string "No symbol \"cob_get_field_str_buffered\"" in
    if Util.matches re msg then (
      mi2.has_cob_get_field_str <- false;
      eval_variable mi2 dv ~thread_id ~frame_level ())
    else (
      log mi2 msg;
      Lwt.fail exn)

and set_local_cobol_variable mi2 cob_name raw_value : string list Lwt.t =
  Log.debug [ "setLocalCobolVariable" ];
  set_local_variable Source_map.find_local_by_cobol mi2 cob_name raw_value

and set_local_c_variable mi2 c_name raw_value : string list Lwt.t =
  Log.debug [ "setLocalCVariable" ];
  set_local_variable Source_map.find_local_by_c mi2 c_name raw_value

and set_local_variable find_func mi2 name raw_value =
  let%lwt fun_name_opt = get_current_function_name mi2 in
  let dv_opt =
    Option.bind fun_name_opt (fun fun_name -> find_func mi2.map fun_name name)
  in
  match dv_opt with
  | Some dv -> set_debugger_variable mi2 dv raw_value
  | None ->
      log mi2 ("Failed to set cob field value on " ^ name);
      Lwt.fail @@ error "Local variable not found: %s" name

and lookup_global_cobol_with_c_name mi2 cob_name c_name : Debugger_variable.t option =
  let re_file = Str.regexp {|^'\([^']+\)'::.*$|} in
  let c_file =
    if Util.matches re_file c_name then Some (Util.group c_name 1) else None
  in
  Source_map.find_global_by_cobol mi2.map ?c_file cob_name

and set_global_c_variable mi2 c_name raw_value : string list Lwt.t =
  Log.debug [ "setGlobalCVariable" ];
  let dv_opt = Source_map.find_global_by_c mi2.map c_name in
  match dv_opt with
  | Some dv -> set_debugger_variable mi2 dv raw_value
  | None ->
      log mi2 ("Failed to set cob field value on " ^ c_name);
      Lwt.fail @@ error "Global variable not found: %s" c_name

and set_debugger_variable mi2 (dv : Debugger_variable.t) raw_value =
  let cleaned_raw_value = Util.clean_raw_value raw_value in
  try%lwt
    let%lwt (_rnode : Mi_node.result) =
      let c_name = Util.escape dv.c_name in
      if dv.attribute.type_ = INTEGER then
        send_command mi2 ("gdb-set var " ^ c_name ^ "=" ^ cleaned_raw_value) ()
      else if mi2.has_cob_put_field_str && dv.is_field then
        send_command mi2
          ("data-evaluate-expression \"(int)cob_put_field_str(&" ^ c_name
           ^ ", \\\"" ^ cleaned_raw_value ^ "\\\")\"")
          ()
      else
        let final_value = Debugger_variable.format_value dv cleaned_raw_value in
        let c_name = if dv.is_field then c_name ^ ".data" else c_name in
        send_command mi2
          ("data-evaluate-expression \"(void)strncpy(" ^ c_name ^ ", \\\""
           ^ final_value ^ "\\\", " ^ string_of_int dv.size ^ ")\"")
          ()
    in
    if dv.parent <> None || Debugger_variable.has_children dv then
      Lwt.return [ "variables" ]
    else Lwt.return []
  with exn ->
    let msg = Printexc.to_string exn in
    (* NOTE: cob_put_field_str added (06/2020) in GC 3.1 (12/2020) *)
    let re = Str.regexp_string "No symbol \"cob_put_field_str\"" in
    if Util.matches re msg then (
      mi2.has_cob_put_field_str <- false;
      set_debugger_variable mi2 dv raw_value)
    else (
      log mi2 ("Failed to set cob field value on " ^ dv.c_name);
      log mi2 msg;
      Lwt.fail exn)

(* NOTE: thread_id 0 => global scope *)
and eval_expression mi2 expression thread_id frame_level : string option Lwt.t =
  Log.debug [ "evalExpression" ];
  let%lwt fun_name_opt = get_current_function_name mi2 in
  match fun_name_opt with
  | None -> Lwt.return None
  | Some fun_name -> (
      (* TODO: finish the parse expression feature *)
      let dv_opt = Source_map.find_local_by_cobol mi2.map fun_name expression in
      let dv_opt =
        if dv_opt = None then Source_map.find_global_by_cobol mi2.map expression
        else dv_opt
      in
      match dv_opt with
      | None -> Lwt.return None
      | Some dv ->
          let%lwt () = eval_variable mi2 dv ~thread_id ~frame_level () in
          Lwt.return (Some dv.value))

(* NOTE: never rejected *)
and get_current_function_name mi2 =
  Log.debug [ "getCurrentFunctionName" ];
  try%lwt
    let%lwt (rnode : Mi_node.result) = send_command mi2 "stack-info-frame" () in
    let frame = Mi_node.rfield rnode "frame" in
    let res =
      Mi_node.Value.(
        field "func" frame |> opt (fun v -> String.lowercase_ascii (string v)))
    in
    (* TODO: might need to directly extract the string (because quotes) *)
    Lwt.return res
  with _exn -> Lwt.return None

and log mi2 ?(kind = Log) msg =
  let msg = if String.ends_with ~suffix:"\n" msg then msg else msg ^ "\n" in
  Events.message mi2 kind msg

and result_is expected p =
  let%lwt (rnode : Mi_node.result) = p in
  Lwt.return (rnode.class_ = expected)

and setup_terminal mi2 target : unit Lwt.t =
  match mi2.gdb_tty with
  | Bool false | Other _ -> Lwt.return ()
  | (Bool true | String _) when Sys.win32 ->
      mi2.new_console <- true;
      Lwt.return ()
  | String "vscode" -> (
      (* NOTE: only on Unix-like *)
      let sleep_cmd = "sleep " ^ string_of_int mi2.session_id in
      let t = Vscode.Window.create_terminal ~name:"GnuCOBOL Debug Display" () in
      (* TODO: missing location argument *)
      Vscode.Terminal.send_text t ~text:"trap '' 2;" ();
      Vscode.Terminal.send_text t ~text:("clear; " ^ sleep_cmd) ();
      Vscode.Terminal.show t ();
      let%lwt tty_pid_opt = find_tty_retry mi2 in
      match tty_pid_opt with
      | Some (tty, pid) ->
          mi2.tty_name <- Some tty;
          mi2.tty_pid <- Some pid;
          Lwt.return ()
      | None ->
          Vscode.Terminal.dispose t;
          Lwt.return ())
  | Bool true | String _ -> (
      let disp_target =
        if String.length target > 50 then
          "..." ^ String.sub target (String.length target - 50) 50
        else target
      in
      let title = "GnuCOBOL Debug - " ^ disp_target in
      let sleep_cmd = "sleep " ^ string_of_int mi2.session_id in
      let cmd, args =
        match mi2.gdb_tty with
        | String "gnome-terminal" ->
            ( "gnome-terminal",
              [| "--title"; title; "--"; "bash"; "-c"; sleep_cmd ^ ";" |] )
        | String "konsole" ->
            ( "konsole",
              [|
                "--title";
                title;
                "--separate";
                "--nofork";
                "--hold";
                "-e";
                sleep_cmd;
              |] )
        | String "xfce4-terminal" ->
            ( "xfce4-terminal",
              [|
                "--title";
                title;
                "--font=DejaVu Sans Mono 14";
                "--command";
                sleep_cmd;
              |] )
        | Bool true | String ("xterm" | "external" | _) | _ ->
            ( "xterm",
              [|
                "-title";
                title;
                "-fa";
                "DejaVu Sans Mono";
                "-fs";
                "14";
                "-e";
                sleep_cmd ^ ";";
              |] )
      in
      (* FIXME: ignore stdio *)
      let _process = Lwt_process.open_process (cmd, args) in
      (* FIXME: wait for the spawn? *)
      match%lwt find_tty_retry mi2 with
      | Some (tty, pid) ->
          mi2.tty_name <- Some tty;
          mi2.tty_pid <- Some pid;
          Lwt.return_unit
      | None -> Lwt.return_unit)

and re_ps_line = Str.regexp_case_fold {|\([^ 	]*\)[ 	]+\([0-9]+\)[ 	]+\(.*\)|}

and find_tty mi2 : (string * int) option Lwt.t =
  let tty_prefix =
    match detect_system () with
    | Unix -> "pts/"
    | Macos -> "ttys"
    | Windows -> assert false
  in
  let sleep_val = string_of_int mi2.session_id in
  let command = Lwt_process.shell "ps -A -o tty,pid,command" in
  Lwt_process.with_process command @@ fun process ->
  let%lwt lines = Lwt_io.read_lines process#stdout |> Lwt_stream.to_list in
  let sleep_line_opt =
    List.find_opt
      (fun l ->
         Util.index_of l ("sleep " ^ sleep_val) >= 0
         && String.starts_with ~prefix:tty_prefix l)
      lines
  in
  Option.bind sleep_line_opt (fun line ->
      if Util.matches re_ps_line line then
        let tty = Util.group line 1 in
        let pid = Util.group_int line 2 in
        Some (tty, pid)
      else None)
  |> Lwt.return

and find_tty_retry mi2 =
  let rec loop tries : (string * int) option Lwt.t =
    if tries <= 0 then Lwt.return None
    else
      match%lwt Lwt_unix.with_timeout 0.3 @@ fun () -> find_tty mi2 with
      | exception Lwt_unix.Timeout -> loop (tries - 1)
      | None -> loop (tries - 1)
      | Some _ as r -> Lwt.return r
  in
  loop 15
