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

(** Test harness driving debugging sessions of the bundled extension through
    VS Code commands, and observing them through a debug adapter tracker. *)

open Vscode_debug
open Debug_protocol

let debug_type = "superbol-gdb"
let extension_id = "OCamlPro.SuperBOL"
(* Longest wait for an event of the debug session: the GDB 11.2 of the
   GnuCOBOL installer for Windows sometimes stalls for 21s *)
let event_timeout_ms = 30_000

(* Longest time a test may take, building its program included *)
let test_timeout_ms = 120_000

let log fmt = Printf.ksprintf Node.Console.log fmt

let sleep ms = Promise.make (fun ~resolve ~reject:_ -> ignore (Node.setTimeout resolve ms))

(* --- Results ------------------------------------------------------------ *)

(** Outcome of a test step: failures are values, not exceptions. *)
type 'a res = ('a, string) result Promise.t

let ok x : _ res = Promise.return (Ok x)
let error fmt = Printf.ksprintf (fun s -> Promise.return (Error s)) fmt

(** [check cond "..."] fails with the given message unless [cond]. *)
let check cond fmt =
  Printf.ksprintf (fun s -> Promise.return (if cond then Ok () else Error s)) fmt

let expect_int ~what expected actual =
  check (actual = expected) "%s: expected %d, got %d" what expected actual

let expect_string ~what expected actual =
  check (actual = expected) "%s: expected %S, got %S" what expected actual

(** Turns rejections of [p] (from VS Code) into [Error]s. *)
let catch p =
  Promise.map (Result.map_error Node.JsError.message) (Promise.Result.from_catch p)

(** [with_timeout ~ms ~what p] is [p], or an error if [p] has not resolved
    after [ms] milliseconds: an unresponsive debug adapter then fails a test,
    instead of blocking the whole run. *)
let with_timeout ~ms ~what (p : ('a, string) result Promise.t) =
  Promise.race_list
    [ p;
      Promise.map
        (fun () -> Error (Printf.sprintf "timed out after %ds %s" (ms / 1000) what))
        (sleep ms) ]

(** Digits of [s] as a number, ignoring any other character (quotes,
    padding, etc.). *)
let digits s =
  let b = Buffer.create 8 in
  String.iter (function '0'..'9' as c -> Buffer.add_char b c | _ -> ()) s;
  int_of_string_opt (Buffer.contents b)

let contains ~sub s =
  let n = String.length sub and m = String.length s in
  let rec at i = i + n <= m && (String.sub s i n = sub || at (i + 1)) in
  at 0

(** [s] with every occurrence of [sub] replaced by [by]. *)
let replace_all ~sub ~by s =
  let n = String.length sub and m = String.length s in
  if n = 0 then s else begin
    let b = Buffer.create m in
    let rec go i =
      if i > m - n then Buffer.add_string b (String.sub s i (m - i))
      else if String.sub s i n = sub then (Buffer.add_string b by; go (i + n))
      else (Buffer.add_char b s.[i]; go (i + 1)) in
    go 0;
    Buffer.contents b
  end

(* --- Transcripts ---------------------------------------------------------- *)

(** When the [SUPERBOL_TEST_TRANSCRIPTS] environment variable names a
    directory, each suite writes there a transcript of its tests, in a file
    named after the suite (see {!transcript_file}), and updates it after
    each test.  Transcripts only show what does not vary from one run to the
    next (no timings, and directories of the test instance replaced with
    placeholders), so that [make test-vscode-debug] can compare them with
    the expected ones in [expected/], and [make promote-vscode-debug] can
    replace those. *)
let transcripts_dir () =
  match Node.Process.Env.get "SUPERBOL_TEST_TRANSCRIPTS" with
  | None | Some "" -> None
  | Some dir -> Some dir

(** Base name of the transcript of a suite: its name in lower case, with
    dashes instead of other characters than letters and digits. *)
let transcript_file suite =
  String.map (function 'a'..'z' | '0'..'9' as c -> c | _ -> '-')
    (String.lowercase_ascii suite) ^ ".output"

let transcript = Buffer.create 1024

(** Replaces the directories of the test instance with placeholders. *)
let normalize s =
  List.fold_left (fun s (var, placeholder) ->
      match Node.Process.Env.get var with
      | None | Some "" -> s
      | Some dir -> replace_all ~sub:dir ~by:placeholder s) s
    [ "SUPERBOL_TEST_WORKDIR", "$WORKDIR"; "SUPERBOL_TEST_PROJECT", "$PROJECT" ]

let add_to_transcript fmt =
  Printf.ksprintf (fun s -> Buffer.add_string transcript (normalize s ^ "\n")) fmt

(** [note "..."] adds an observation of the running test to the transcript
    of its suite (and to the log): use it to record what the debugger does
    without asserting what it should do, and let the comparison with the
    expected transcript catch changes. *)
let note fmt =
  Printf.ksprintf (fun s ->
      log "            | %s" s;
      add_to_transcript "            | %s" s) fmt

(** Details of the outcome of the running test that only go to the log, as
    they vary from one run or machine to the next (see {!diagnose}). *)
let diagnostics = Buffer.create 256

(** [diagnose "..."] adds details to the failure message of the running
    test in the log, but not in the transcript of its suite. *)
let diagnose fmt =
  Printf.ksprintf (fun s -> Buffer.add_string diagnostics ("\n               " ^ s)) fmt

(** Writes the transcript of [suite] so far. *)
let write_transcript suite =
  Option.iter (fun dir ->
      Node.Fs.writeFileSync (Node.Path.join [ dir; transcript_file suite ])
        (Buffer.contents transcript)) (transcripts_dir ())

(* --- Programs under test ------------------------------------------------ *)

type program =
  {
    name: string;                       (** also the build directory *)
    sources: (string * string) list;    (** file names and contents *)
    cobc_args: string list;             (** before the source file names *)
  }

(** A program made of the given sources, built as an executable with debug
    information. *)
(** Arguments of [cobc] for programs to debug: like those of SuperBOL's debug
    build tasks, they disable C optimizations that [cobc] may enable by
    default, and that break debugging. *)
let debug_args = [ "-g"; "-A"; "-O0"; "-A"; "-U_FORTIFY_SOURCE" ]

let program ?(cobc_args = "-x" :: debug_args) name sources = { name; sources; cobc_args }

(** Where a test finds the program it debugs. *)
type ctx = { dir: string }

let path ctx file = Node.Path.join [ ctx.dir; file ]

let built : (string, (ctx, string) result) Hashtbl.t = Hashtbl.create 7

(** Builds [p] once, in a sub-directory of [workdir]. *)
let build p ~workdir : ctx res =
  match Hashtbl.find_opt built p.name with
  | Some r -> Promise.return r
  | None ->
      let dir = Node.Path.join [ workdir; p.name ] in
      Node.Fs.mkdirSync dir ~recursive:true;
      List.iter
        (fun (file, text) ->
           Node.Fs.writeFileSync (Node.Path.join [ dir; file ]) text)
        p.sources;
      let args = Array.of_list (p.cobc_args @ List.map fst p.sources) in
      Node.ChildProcess.spawn "cobc" args
        ~options:(Node.ChildProcess.Options.create ~cwd:dir ())
      |> Promise.map (fun (r : Node.ChildProcess.return) ->
          let res =
            if r.exitCode = 0 then Ok { dir }
            else Error (Printf.sprintf "cobc failed on %s: %s" p.name r.stderr) in
          Hashtbl.replace built p.name res;
          res)

(* --- Recording debug sessions ------------------------------------------ *)

(** A stop of the program, with the call stack VS Code fetched for it *)
type stop =
  {
    event: Stopped_event.Payload.t;
    frames: Stack_frame.t list;         (** at least the top one *)
  }

(** Line of the top frame. *)
let line_of stop = match stop.frames with f :: _ -> f.line | [] -> 0

(** Base name of the source file of [frame]. *)
let frame_file (frame : Stack_frame.t) =
  match frame.source with
  | Some { path = Some path; _ } -> Some (Node.Path.basename path)
  | _ -> None

(** Base name of the source file of the top frame. *)
let file_of stop = match stop.frames with f :: _ -> frame_file f | [] -> None

(** Thread that stopped. *)
let thread_of stop = Option.value stop.event.thread_id ~default:1

type event =
  | Stopped of stop
  | Terminated

(** Something that VS Code reports, which [wait_for] can wait for *)
type signal = {
  (* Resolved at the next [emit_signal] *)
  mutable next : unit Promise.t;
  mutable resolve : unit -> unit;
}

let new_signal () =
  let s = { next = Promise.return (); resolve = ignore } in
  s.next <- Promise.make (fun ~resolve ~reject:_ -> s.resolve <- resolve);
  s

let emit_signal s =
  let resolve = s.resolve in
  s.next <- Promise.make (fun ~resolve ~reject:_ -> s.resolve <- resolve);
  resolve ()

(** Emitted whenever the adapter sends a message *)
let adapter_messages = new_signal ()

(** Emitted whenever a debug session starts, terminates, or becomes the
    active one *)
let sessions_changes = new_signal ()

(** Emitted whenever VS Code focuses another thread or stack frame *)
let stack_changes = new_signal ()

(** [wait_for ~timeout ~recheck_on cond] resolves to [true] once [cond ()]
    holds, checking it again whenever one of the signals [recheck_on] is
    emitted, or to [false] after [timeout] milliseconds. *)
let wait_for ~timeout ~recheck_on cond : bool Promise.t =
  let timed_out = ref false in
  let timer =
    Promise.map (fun () -> timed_out := true) (sleep timeout)
  in
  let rec check () =
    if cond () then Promise.return true
    else if !timed_out then Promise.return false
    else
      Promise.bind check
        (Promise.race_list (timer :: List.map (fun s -> s.next) recheck_on))
  in
  check ()

let events : event Queue.t = Queue.create ()

let push e = Queue.push e events

(** What the program printed on its standard output, and what the debug
    console showed otherwise. *)
let stdout_buf = Buffer.create 256
let console_buf = Buffer.create 256
let program_output () = Buffer.contents stdout_buf
let console_output () = Buffer.contents console_buf

(** [wait_for_output ~timeout sub] resolves to [true] once the program has
    printed [sub] on its standard output, or to [false] after [timeout]
    milliseconds. *)
let wait_for_output ~timeout sub : bool Promise.t =
  wait_for ~timeout ~recheck_on:[ adapter_messages ] (fun () ->
      contains ~sub (program_output ()))

(* A stop is only recorded once VS Code has fetched the corresponding stack
   trace, as debug commands act on the thread VS Code focuses at that
   point. *)
let pending_stop : Stopped_event.Payload.t option ref = ref None

(* Number of breakpoint updates the adapter has answered. *)
let breakpoint_updates = ref 0

(* Commands of the requests the adapter has rejected since the last
   [stop_debugging], with their errors, latest first. *)
let failed_requests : (string * Message.t option) list ref = ref []

(* DAP messages are decoded from their JSON text, with the types of the debug
   server *)
include [%js:
  val json_stringify : Ojs.t -> string [@@js.global "JSON.stringify"]
  val json_parse : string -> Ojs.t [@@js.global "JSON.parse"]
]

let json_of_js js = Yojson.Safe.from_string (json_stringify js)
let js_of_json json = json_parse (Yojson.Safe.to_string json)

(* [decode (module M) json] is the [M.t] of [json], or fails if it is not
   valid DAP *)
let decode (type t) (module M : JSONABLE with type t = t) json : t =
  match M.of_yojson json with
  | Ok v -> v
  | Error e -> failwith ("invalid DAP message: " ^ e)

let on_adapter_message message =
  let json = json_of_js (Vscode.DebugProtocolMessage.t_to_js message) in
  begin match (decode (module Protocol_message) json).type_ with
  | Event ->
      let event = decode (module Event) json in
      (match event.event with
       | "stopped" ->
           pending_stop := Some (decode (module Stopped_event.Payload) event.body)
       | "output" ->
           let body = decode (module Output_event.Payload) event.body in
           (match body.category with
            | Some Stdout -> Buffer.add_string stdout_buf body.output
            | _ -> Buffer.add_string console_buf body.output)
       | _ -> ())
  | Response ->
      let response = decode (module Response) json in
      (match response.command with
       | "setBreakpoints" | "setFunctionBreakpoints" -> incr breakpoint_updates
       | _ -> ());
      if not response.success then begin
        let error =
          match response.body with
          | `Assoc fields ->
              Option.map (decode (module Message)) (List.assoc_opt "error" fields)
          | _ -> None
        in
        failed_requests := (response.command, error) :: !failed_requests
      end;
      (match !pending_stop with
       | Some event
         when response.command = "stackTrace" && response.success ->
           pending_stop := None;
           let body = decode (module Stack_trace_command.Result) response.body in
           push (Stopped { event; frames = body.stack_frames })
       | _ -> ())
  | Request | Custom _ -> ()
  end;
  emit_signal adapter_messages

(* Debug sessions started since the last [stop_debugging], latest first. *)
let started_sessions : Vscode.DebugSession.t list ref = ref []

(* Identifiers of the debug sessions that have started and not terminated
   yet, including those started before the last [stop_debugging]. *)
let live_sessions : string list ref = ref []

let record_sessions () =
  let tracker _session = DebugAdapterTracker.create ~onDidSendMessage:on_adapter_message () in
  ignore @@ Debug.registerDebugAdapterTrackerFactory ~debugType:debug_type
    ~factory:(DebugAdapterTrackerFactory.create ~createDebugAdapterTracker:tracker ());
  ignore @@ Debug.onDidTerminateDebugSession () ~listener:(fun session ->
      if Vscode.DebugSession.type_ session = debug_type then begin
        let id = Vscode.DebugSession.id session in
        live_sessions := List.filter (( <> ) id) !live_sessions;
        (* VS Code may report that a session terminated after it stopped
           being the active one: ignore sessions of previous tests. *)
        if List.exists (fun s -> Vscode.DebugSession.id s = id) !started_sessions then
          push Terminated
      end;
      emit_signal sessions_changes);
  ignore @@ Debug.onDidStartDebugSession () ~listener:(fun session ->
      if Vscode.DebugSession.type_ session = debug_type then begin
        started_sessions := session :: !started_sessions;
        live_sessions := Vscode.DebugSession.id session :: !live_sessions
      end;
      emit_signal sessions_changes);
  ignore (Debug.onDidChangeActiveDebugSession () ~listener:(fun _ -> emit_signal sessions_changes));
  ignore (Debug.onDidChangeActiveStackItem () ~listener:(fun _ -> emit_signal stack_changes))

let next_event ~timeout : event res =
  Promise.map (fun arrived ->
      if arrived then Ok (Queue.take events)
      else Error "timed out waiting for the debug session")
    (wait_for ~timeout ~recheck_on:[ adapter_messages; sessions_changes ] (fun () ->
         not (Queue.is_empty events)))

let describe = function
  | Terminated -> "the program terminated"
  | Stopped s ->
      Printf.sprintf "the program stopped (%s) at line %d"
        (Yojson.Safe.to_string (Stopped_event.Payload.Reason.to_yojson s.event.reason))
        (line_of s)

(** Waits for the next stop. *)
let next_stop ?(timeout = event_timeout_ms) () : stop res =
  let open Promise.Result.Syntax in
  let* e = next_event ~timeout in
  match e with
  | Terminated -> error "the program terminated instead of stopping"
  | Stopped stop ->
      (* Debug commands act on the thread that VS Code focuses *)
      let focused () =
        match Debug.activeStackItem (), Debug.activeDebugSession () with
        | Some item, Some session ->
            Vscode.DebugSession.id (DebugStackItem.session item)
            = Vscode.DebugSession.id session
            && DebugStackItem.threadId item = thread_of stop
        | _ -> false
      in
      Promise.map (fun focused ->
          if focused then Ok stop
          else Error "VS Code does not show frame information for the stopped thread")
        (wait_for ~timeout:1000 ~recheck_on:[ stack_changes ] focused)

(** Waits for the end of the session. *)
let terminated ?(timeout = event_timeout_ms) () : unit res =
  let open Promise.Result.Syntax in
  let* e = next_event ~timeout in
  match e with
  | Terminated -> ok ()
  | Stopped _ as e -> error "expected the program to terminate, but %s" (describe e)

(* --- Driving debug sessions -------------------------------------------- *)

type breakpoint =
  | Line of { file: string; line: int; enabled: bool;
              condition: string option; hit: string option }
  | Function of string

let bp ?(enabled = true) ?condition ?hit file line =
  Line { file; line; enabled; condition; hit }

let add_breakpoints ctx bps =
  let make = function
    | Line { file; line; enabled; condition; hit } ->
        let position = Vscode.Position.make ~line:(line - 1) ~character:0 in
        let location = Vscode.Location.make ~uri:(Vscode.Uri.file (path ctx file))
            ~rangeOrPosition:(`Position position) in
        (SourceBreakpoint.make () ~location ~enabled:(Some enabled) ~condition
           ~hitCondition:hit
         :> Vscode.Breakpoint.t)
    | Function name ->
        (FunctionBreakpoint.make () ~functionName:name :> Vscode.Breakpoint.t)
  in
  if bps <> [] then Debug.addBreakpoints (List.map make bps)

let remove_all_breakpoints () = Debug.removeBreakpoints (Debug.breakpoints ())

(** Waits until the adapter has answered at least one breakpoint update sent
    after [before] updates, and VS Code has not sent any other update for a
    while (it may send several for a single change). *)
let rec breakpoints_updated ~before ~timeout : unit res =
  let open Promise.Syntax in
  let* answered =
    wait_for ~timeout ~recheck_on:[ adapter_messages ] (fun () ->
        !breakpoint_updates > before)
  in
  if not answered then error "breakpoints were not updated"
  else
    let seen = !breakpoint_updates in
    let* more =
      wait_for ~timeout:300 ~recheck_on:[ adapter_messages ] (fun () ->
          !breakpoint_updates > seen)
    in
    if more then breakpoints_updated ~before:seen ~timeout else ok ()

(** Changes breakpoints during a session, and waits until the adapter has
    taken the change into account. *)
let update_breakpoints f : unit res =
  let before = !breakpoint_updates in
  f ();
  breakpoints_updated ~before ~timeout:3000

(** Waits until the adapter rejects a [command] request, and returns the
    error it reported, if any. *)
let failed_request ?(timeout = event_timeout_ms) command : Message.t option res =
  Promise.map (fun failed ->
      if failed then Ok (List.assoc command !failed_requests)
      else Error (Printf.sprintf "the %s request did not fail" command))
    (wait_for ~timeout ~recheck_on:[ adapter_messages ] (fun () ->
         List.mem_assoc command !failed_requests))

(** Starts debugging the program built from [target] (a source file in
    [ctx]), with the given breakpoints. Paths are absolute, as the session
    has no workspace folder. *)
let launch ?(cobol_modules = []) ?(bps = []) ctx target : unit res =
  let open Promise.Result.Syntax in
  add_breakpoints ctx bps;
  let config =
    Vscode.DebugConfiguration.create () ~type_:debug_type ~request:"launch"
      ~name:"debugger test"
      ~properties:[ "program", [%js.of: string]
                      (path ctx (Filename.remove_extension target));
                    "cwd", [%js.of: string] ctx.dir;
                    "sourceDirs", [%js.of: string list] [ ctx.dir ];
                    "cobolModules", [%js.of: string list] cobol_modules;
                    "preLaunchTask", [%js.of: string] "" ] in
  let* started = catch (Debug.startDebugging None config) in
  check started "could not start debugging"

(** Like [launch], and waits for the first stop. *)
let start ?cobol_modules ?bps ctx target : stop res =
  let open Promise.Result.Syntax in
  let* () = launch ?cobol_modules ?bps ctx target in
  next_stop ()

(** Starts debugging the running process [pid] of the program built from
    [target] (a source file in [ctx]), with the given breakpoints. *)
let attach ?(bps = []) ctx ~pid target : unit res =
  let open Promise.Result.Syntax in
  add_breakpoints ctx bps;
  let config =
    Vscode.DebugConfiguration.create () ~type_:debug_type ~request:"attach"
      ~name:"debugger test"
      ~properties:[ "cobolModules", [%js.of: string list] [ path ctx target ];
                    "sourceDirs", [%js.of: string list] [ ctx.dir ];
                    "pid", [%js.of: int] pid ] in
  let* started = catch (Debug.startDebugging None config) in
  check started "could not start debugging"

let command name =
  catch (Vscode.Commands.executeCommand ~args:[] ~command:("workbench.action.debug." ^ name))
  |> Promise.map (Result.map ignore)
  |> with_timeout ~ms:event_timeout_ms ~what:("running the command " ^ name)

let then_stop p =
  let open Promise.Result.Syntax in
  let* () = p in
  next_stop ()

let step_over () = then_stop (command "stepOver")
let step_into () = then_stop (command "stepInto")
let step_out () = then_stop (command "stepOut")
let continue_ () = then_stop (command "continue")
let pause () = then_stop (command "pause")

(** Runs a command that should end the session. *)
let to_end name =
  let open Promise.Result.Syntax in
  let* () = command name in
  terminated ()

(** Waits for the sessions to end after [stop_debugging] or termination:
    VS Code may deactivate a session before reporting its termination, so
    wait for both. *)
let session_gone ~timeout =
  wait_for ~timeout ~recheck_on:[ sessions_changes ] (fun () ->
      Debug.activeDebugSession () = None && !live_sessions = [])

(** Ends the debug session, if any, without waiting more than a few seconds
    for an unresponsive debug adapter. *)
let stop_debugging () =
  let open Promise.Syntax in
  let* () = match Debug.activeDebugSession () with
    | None -> Promise.return ()
    | Some _ ->
        Promise.map ignore
          (with_timeout ~ms:5000 ~what:"stopping the debug session"
             (catch (Debug.stopDebugging ()))) in
  let* gone = session_gone ~timeout:5000 in
  if not gone then log "  (the debug session did not end)";
  remove_all_breakpoints ();
  Queue.clear events;
  pending_stop := None;
  started_sessions := [];
  failed_requests := [];
  Buffer.clear stdout_buf;
  Buffer.clear console_buf;
  Promise.return ()

(* --- DAP requests --------------------------------------------------------- *)

(** [request (module C) args] sends the request [C] with the arguments
    [args] to the active session, and decodes its result. *)
let request (type a r) (module C : COMMAND with type Arguments.t = a and type Result.t = r) (args : a) : r res =
  match Debug.activeDebugSession () with
  | None -> error "no active debug session"
  | Some session ->
      catch (DebugSession.customRequest session C.type_
               (js_of_json (C.Arguments.to_yojson args)))
      |> Promise.map (fun result ->
          Result.bind result (fun body -> C.Result.of_yojson (json_of_js body)))

(** Whole call stack at [stop]. *)
let stack_trace stop : Stack_frame.t list res =
  let open Promise.Result.Syntax in
  let+ result =
    request (module Stack_trace_command)
      (Stack_trace_command.Arguments.make ~thread_id:(thread_of stop) ()) in
  result.stack_frames

let variables reference : Variable.t list res =
  let open Promise.Result.Syntax in
  let+ result = request (module Variables_command)
      (Variables_command.Arguments.make ~variables_reference:reference ())
  in
  result.variables


(** Scopes of the top frame at [stop], as names and references. *)
let scopes stop : (string * int) list res =
  let open Promise.Result.Syntax in
  match stop.frames with
  | [] -> error "no frame"
  | f :: _ ->
      let+ result =
        request (module Scopes_command)
          (Scopes_command.Arguments.make ~frame_id:f.id) in
      List.map (fun (s : Scope.t) -> s.name, s.variables_reference) result.scopes

(** Variables of the [Local] scope of the top frame at [stop], with the
    reference of that scope. *)
let locals stop : (int * Variable.t list) res =
  let open Promise.Result.Syntax in
  let* scopes = scopes stop in
  match List.assoc_opt "Local" scopes with
  | None -> error "no Local scope"
  | Some reference -> let+ vars = variables reference in reference, vars

let find_variable name vars : Variable.t res =
  match List.find_opt (fun (v : Variable.t) -> v.name = name) vars with
  | Some v -> ok v
  | None ->
      error "no variable %s (have: %s)" name
        (String.concat ", " (List.map (fun (v : Variable.t) -> v.name) vars))

(** Value of the local variable [name] at [stop]. *)
let local stop name : Variable.t res =
  let open Promise.Result.Syntax in
  let* _, vars = locals stop in
  find_variable name vars

let evaluate ?(context = Evaluate_command.Arguments.Context.Watch)
    stop expression : string res =
  match stop.frames with
  | [] -> error "no frame"
  | f :: _ ->
      let open Promise.Result.Syntax in
      let+ result =
        request (module Evaluate_command)
          (Evaluate_command.Arguments.make ~expression ~frame_id:f.id ~context ())
      in
      result.result

let set_variable ~reference name value : string res =
  let open Promise.Result.Syntax in
  let+ result =
    request (module Set_variable_command)
      (Set_variable_command.Arguments.make ~variables_reference:reference ~name ~value ()) in
  result.value

(* --- Tests and their classification ------------------------------------- *)

(** [Expected] tests check behaviors a COBOL debugger should have, and that
    the extension is believed to have: failures are regressions.  [Probe]
    tests check behaviors that the extension is suspected to get wrong:
    failures point at likely bugs, and do not fail the run.  [Skipped] tests
    are not run on this platform, for the given reason. *)
type kind = Expected | Probe | Skipped of string

type test =
  {
    title: string;
    kind: kind;
    prepare: workdir:string -> ctx res;   (** sets up what [body] works on *)
    body: ctx -> unit res;
  }

(** Tests that debug the given program, built beforehand. *)
let expected title prog body = { title; kind = Expected; prepare = build prog; body }
let probe title prog body = { title; kind = Probe; prepare = build prog; body }

(** Tests that work on what [prepare] sets up. *)
let expected_with title prepare body = { title; kind = Expected; prepare; body }
let probe_with title prepare body = { title; kind = Probe; prepare; body }

(** [unix_only test] is [test], skipped on Windows. *)
let unix_only test =
  if Node.Process.platform = "win32"
  then { test with kind = Skipped "not on Windows" }
  else test

type suite = { suite: string; tests: test list }

type outcome = { test: test; suite_name: string; result: (unit, string) result }

let run_test ~workdir ~suite_name test : outcome Promise.t =
  let open Promise.Syntax in
  Buffer.clear diagnostics;
  let* result =
    match test.kind with
    | Skipped _ -> Promise.return (Ok ())
    | Expected | Probe ->
        with_timeout ~ms:test_timeout_ms ~what:"waiting for the test to end"
          (let open Promise.Result.Syntax in
           let* ctx = test.prepare ~workdir in
           test.body ctx) in
  let* () = stop_debugging () in
  let label = match test.kind, result with
    | Expected, Ok () -> "ok      "
    | Expected, Error _ -> "FAIL    "
    | Probe, Ok () -> "no bug  "
    | Probe, Error _ -> "BUG?    "
    | Skipped _, _ -> "skipped " in
  let details = match test.kind, result with
    | Skipped reason, _ -> "\n            -> " ^ reason
    | _, Ok () -> ""
    | _, Error msg -> "\n            -> " ^ msg in
  log "  %s%s%s%s" label test.title details
    (if Result.is_error result then Buffer.contents diagnostics else "");
  add_to_transcript "  %s%s%s" label test.title details;
  write_transcript suite_name;
  Promise.return { test; suite_name; result }

let summary outcomes =
  let count kind ok =
    List.length (List.filter (fun o ->
        o.test.kind = kind && Result.is_ok o.result = ok) outcomes) in
  log "";
  log "Expected behaviors: %d ok, %d FAILED" (count Expected true) (count Expected false);
  log "Probes for suspected bugs: %d BUG?, %d no bug" (count Probe false) (count Probe true);
  let skipped =
    List.length (List.filter (fun o ->
        match o.test.kind with Skipped _ -> true | Expected | Probe -> false)
        outcomes) in
  if skipped > 0 then log "Skipped tests: %d" skipped;
  let bugs = List.filter (fun o -> o.test.kind = Probe && Result.is_error o.result) outcomes in
  if bugs <> [] then begin
    log "";
    log "Suspected bugs:";
    List.iter (fun o -> log "  - [%s] %s" o.suite_name o.test.title) bugs
  end;
  count Expected false

let available command =
  Promise.map (fun r -> r.Node.ChildProcess.exitCode = 0)
    (Node.ChildProcess.spawn command [| "--version" |])

let activate_extension () =
  match Vscode.Extensions.getExtension extension_id with
  | None -> error "extension not found: %s" extension_id
  | Some extension -> catch (Extension.activate extension)

(** Runs all suites, and returns the number of failed [Expected] tests. *)
let run_suites suites : int Promise.t =
  let open Promise.Syntax in
  let* have_cobc = available "cobc" in
  let* have_gdb = available "gdb" in
  match Node.Process.Env.get "SUPERBOL_TEST_WORKDIR" with
  | _ when not (have_cobc && have_gdb) ->
      log "SKIPPED: `cobc` or `gdb` is not available";
      (* Let the comparison with expected transcripts show it. *)
      List.iter (fun { suite; _ } ->
          Buffer.clear transcript;
          add_to_transcript "SKIPPED: `cobc` or `gdb` is not available";
          write_transcript suite) suites;
      Promise.return 0
  | None ->
      log "FAILED: SUPERBOL_TEST_WORKDIR is not set";
      Promise.return 1
  | Some workdir ->
      let* activated = activate_extension () in
      match activated with
      | Error msg ->
          log "FAILED: could not activate %s: %s" extension_id msg;
          Promise.return 1
      | Ok () ->
          record_sessions ();
          let rec loop acc = function
            | [] -> Promise.return (List.rev acc)
            | (suite_name, test) :: rest ->
                let* o = run_test ~workdir ~suite_name test in
                loop (o :: acc) rest in
          let rec suites_loop acc = function
            | [] -> Promise.return acc
            | { suite; tests } :: rest ->
                log "";
                log "%s" suite;
                Buffer.clear transcript;
                add_to_transcript "%s" suite;
                write_transcript suite;
                let started = Node.Date.now () in
                let* outcomes = loop [] (List.map (fun t -> suite, t) tests) in
                log "  (%s: %.0fs)" suite ((Node.Date.now () -. started) /. 1000.);
                suites_loop (acc @ outcomes) rest in
          let* outcomes = suites_loop [] suites in
          Promise.return (summary outcomes)
