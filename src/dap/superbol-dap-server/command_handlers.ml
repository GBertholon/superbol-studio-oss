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

open EzCompat
open Debug_protocol
open Custom_protocol

module Mi2 = Superbol_gdb_adapter.Mi2
module Types = Superbol_gdb_adapter.Types
module Variable_detail = Types.Variable_detail
module Util = Superbol_gdb_adapter.Util
module Debugger_variable = Types.Debugger_variable

let error ~id fmt =
  Format.kasprintf
    (fun s ->
       let msg = Message.make ~id ~format:s ~show_user:(Some true) () in
       raise (Debug_rpc.Error_with_message msg))
    fmt

let handle_launch server session (args : Launch_command.Arguments.t) =
  Log.debug (fun k ->
      k "Launch arguments: %a" Launch_command.Arguments.pp args);
  (* Normalize GDB arguments *)
  let no_debug = Option.value ~default:false args.no_debug in
  let cwd = Option.value ~default:(Filename.dirname args.target) args.cwd in
  let env = StringMap.of_seq @@ List.to_seq args.env in
  (* TODO: locate the gdb target wrapper *)
  let target_wrapper_path = "" in
  (* Initialize Mi2 module *)
  Mi2.init session.Session.debugger "gdb" env no_debug args.terminal
    args.cobcrun_path target_wrapper_path args.use_cobcrun args.source_dirs;
  let%lwt () =
    Mi2.load session.debugger cwd args.target args.arguments args.group
  in
  (* The program is started once the client is done configuring the session
     (see [handle_configuration_done]), so that its breakpoints are set. *)
  Debug_rpc.send_event server (module Initialized_event) ()

let handle_attach server session (args : Attach_command.Arguments.t) =
  Log.debug (fun k ->
      k "Attach arguments: %a" Attach_command.Arguments.pp args);
  let attach_target = match args.pid with None -> args.pid | a -> a in
  if Option.is_none attach_target then
    error ~id:100
      "Failed to start MI Debugger: PID or remote-debugger argument required"
  else
    (* Normalize GDB arguments *)
    let cwd = Option.value ~default:(Filename.dirname args.target) args.cwd in
    let env = StringMap.of_seq @@ List.to_seq args.env in
    let no_debug = false in
    (* TODO: locate the gdb target wrapper *)
    let target_wrapper_path = "" in
    (* Initialize Mi2 module *)
    (* TODO: factorize this code with the code in handle_launch *)
    Mi2.init session.Session.debugger "gdb" env no_debug No_terminal
      args.cobcrun_path target_wrapper_path args.use_cobcrun args.source_dirs;
    let%lwt () = Mi2.attach session.debugger cwd args.target args.group in
    let%lwt () =
      Debug_rpc.send_event server (module Initialized_event) ()
    in
    let%lwt _started = Mi2.start session.debugger () in
    session.need_continue <- true;
    (* TODO: not sure should be here *)
    session.attached <- true;
    (* TODO: review this *)
    (* TODO: handle crash *)
    Lwt.return ()

let handle_disconnect _server (session : Session.t)
    (_args : Disconnect_command.Arguments.t) =
  if session.attached then
    let%lwt _done = Mi2.detach session.debugger in
    Lwt.return_unit
  else
    let%lwt _done = Mi2.stop session.debugger in
    Lwt.return_unit

let handle_set_breakpoints _server (session : Session.t)
    (args : Set_breakpoints_command.Arguments.t) =
  (* NOTE: path is actually always defined *)
  let path = Option.value ~default:"" args.source.path in
  let bkpts = args.breakpoints |> Option.value ~default:[] in
  let%lwt _done = Mi2.clear_breakpoints session.debugger path in
  let all =
    List.fold_left
      (fun acc (bp : Source_breakpoint.t) ->
         let bp =
           Types.Breakpoint.
             {
               location = FileLine { file = path; line = bp.line };
               condition = bp.condition;
               count_condition = bp.hit_condition;
             }
         in
         Mi2.add_breakpoint session.debugger bp :: acc)
      [] bkpts
  in
  let%lwt _bp_opt_list = Lwt.all all in
  let breakpoints =
    List.map
      (fun (bp : Source_breakpoint.t) ->
         Breakpoint.make ~verified:true ~line:(Some bp.line) ())
      bkpts
  in
  Lwt.return @@ Set_breakpoints_command.Result.make ~breakpoints ()

let handle_threads _server session (_args : Threads_command.Arguments.t) =
  let%lwt threads = Mi2.get_threads session.Session.debugger in
  let threads =
    List.map
      (fun (t : Types.Thread.t) ->
         let name =
           string_of_int t.id ^ ":" ^ Option.value ~default:"" t.name
         in
         Thread.make ~id:t.id ~name)
      threads
  in
  Lwt.return @@ Threads_command.Result.make ~threads ()

let encode_frame_id thread_id frame_level = (frame_level lsl 8) lor thread_id
let decode_frame_id frame_id = (frame_id land 0xff, frame_id lsr 8)

let handle_stack_trace _server session
    (args : Stack_trace_command.Arguments.t) =
  let levels = Option.value ~default:0 args.levels in
  let%lwt stack =
    Mi2.get_stack session.Session.debugger args.thread_id levels
  in
  let stack_frames =
    List.map
      (fun (elem : Types.Stack.t) ->
         let name = String.trim (elem.function_ ^ " " ^ elem.line_contents) in
         let source =
           Source.make
             ~name:(Some (Filename.basename elem.file))
             ~path:(Some elem.file) ~source_reference:(Some 0) ()
         in
         Stack_frame.make
           ~id:(encode_frame_id args.thread_id elem.level)
           ~name ~source:(Some source) ~line:elem.line ~column:0 ())
      stack
  in
  Lwt.return @@ Stack_trace_command.Result.make ~stack_frames ()

let handle_scopes _server session (args : Scopes_command.Arguments.t) =
  let scopes =
    [
      Scope.make ~name:"Local"
        ~variables_reference:(Handles.stack_handles_start + args.frame_id)
        ~expensive:false ();
    ]
  in
  let%lwt fsl = Mi2.get_global_storage_symbols session.Session.debugger in
  let scopes, gv =
    List.fold_left
      (fun (scopes, gv) (fs : Types.File_symbols.t) ->
         if fs.symbols <> [] then
           let base = Util.strip_path_extension fs.filename in
           let scope_id = List.length scopes in
           let scopes_variables =
             (* NOTE: eval_global_symbol might return rejected promises *)
             Types.Localized_symbol.of_file_symbols fs
             |> List.map (fun s -> Mi2.eval_global_symbol session.debugger s)
           in
           let gv = IntMap.add scope_id (Lwt.all scopes_variables) gv in
           let scope =
             Scope.make ~name:("Globals " ^ base)
               ~variables_reference:scope_id ~expensive:false ()
           in
           (scope :: scopes, gv)
         else (scopes, gv))
      (scopes, IntMap.empty)
      fsl
  in
  session.global_variables <- gv;
  let scopes = List.rev scopes in
  Lwt.return @@ Scopes_command.Result.make ~scopes ()

(* Retrieve a scope/frame id or variable by its VSCode reference.
   This can retrive either:
   - a scope id (global variables)
   - a frame id (local variables)
   - a variable name *)
let lookup_variable session ref_ =
  if ref_ < Handles.var_handles_start then (* < 132072 *)
    if ref_ < Handles.stack_handles_start then (* < 1000 *)
      (Session.Int ref_, Session.Global (* Id: 1 - 999 *))
    else (Int (ref_ - Handles.stack_handles_start), Local (* Id: 1000 - 132071 *))
  else Handles.get ref_ session.Session.variable_handles (* Id: 132072 - * *)

let make_var_ref session (dv : Debugger_variable.t) cat =
  (* NOTE: for locals, dv.c_name is b_n,
     for globals it is '/path/to/prog.c.h'::b_n *)
  if session.Session.show_details || not (StringMap.is_empty dv.children) then
    Handles.set session.variable_handles (String dv.c_name, cat)
  else 0

let make_var (dv : Debugger_variable.t) value var_ref =
  Variable.make ~name:dv.cob_name ~evaluate_name:(Some dv.cob_name)
    ~type_:(Some dv.displayable_type) ~value ~variables_reference:var_ref ()

let to_debug_protocol_variable session (dv : Debugger_variable.t) cat =
  let reference = make_var_ref session dv cat in
  let value =
    if session.show_details then dv.value ^ " " ^ dv.displayable_type
    else dv.value
  in
  make_var dv value reference

let to_debug_protocol_variable_with_details session (dv : Debugger_variable.t) =
  let vars =
    if session.Session.show_details then
      List.fold_left
        (fun vars (detail : Variable_detail.t) ->
           let v =
             Variable.make ~name:detail.name ~value:detail.value
               ~evaluate_name:(Some dv.cob_name) ~type_:(Some detail.type_)
               ~variables_reference:0 ()
           in
           v :: vars)
        [] dv.details
    else []
  in
  let v =
    Variable.make ~name:"value" ~value:dv.value
      ~evaluate_name:(Some dv.cob_name) ~variables_reference:0 ()
  in
  v :: vars

(* Retrieve the global variables for a given scope *)
let global_storage_variable_request session scope_id =
  (* NOTE: should always be found, if handle_scopes is correct *)
  let%lwt scope_variables =
    IntMap.find scope_id session.Session.global_variables
  in
  let variables =
    List.map
      (fun dv -> to_debug_protocol_variable session dv Global)
      scope_variables
  in
  Lwt.return @@ Variables_command.Result.make ~variables ()

(* Retrieve the local/stack variables for a given frame *)
let local_storage_variable_request session frame_id =
  let thread_id, frame_level = decode_frame_id frame_id in
  let%lwt local_variables =
    Mi2.get_local_storage_variables session.Session.debugger thread_id
      frame_level
  in
  let variables =
    List.map
      (fun dv -> to_debug_protocol_variable session dv Local)
      local_variables
  in
  Lwt.return @@ Variables_command.Result.make ~variables ()

let child_variable_request (session : Session.t) var_name cat =
  let eval_func =
    match cat with
    | Session.Local -> fun mi2 c_name -> Mi2.eval_local_c_variable mi2 c_name ()
    | Global -> Mi2.eval_global_c_variable
  in
  let%lwt variables =
    match%lwt eval_func session.debugger var_name with
    | None -> Lwt.return []
    | Some dv ->
        let variables =
          if session.show_details then
            to_debug_protocol_variable_with_details session dv
          else []
        in
        let%lwt (l : Variable.t list) =
          StringMap.to_seq dv.children |> Lwt_seq.of_seq
          |> Lwt_seq.map_s (fun (_n, (child : Debugger_variable.t)) ->
              let reference = make_var_ref session child cat in
              let%lwt value =
                if session.show_details then Lwt.return child.displayable_type
                else
                  match%lwt eval_func session.debugger child.c_name with
                  | None -> Lwt.return "?"
                  | Some evaluated_child -> Lwt.return evaluated_child.value
              in
              Lwt.return @@ make_var child value reference)
          |> Lwt_seq.to_list
        in
        (* REVIEW: simplify *)
        Lwt.return (List.rev l @ variables)
  in
  let variables = List.rev variables in
  Lwt.return @@ Variables_command.Result.make ~variables ()

let handle_variables _server session (args : Variables_command.Arguments.t) =
  match lookup_variable session args.variables_reference with
  | Int scope_id, Global -> global_storage_variable_request session scope_id
  | Int frame_id, Local -> local_storage_variable_request session frame_id
  | String var_name, cat -> child_variable_request session var_name cat

let handle_pause _server session (_args : Pause_command.Arguments.t) =
  let%lwt _done = Mi2.interrupt session.Session.debugger in
  (* TODO: handle error of continue. *)
  Lwt.return ()

let handle_continue _server session (_args : Continue_command.Arguments.t) =
  let%lwt _done = Mi2.continue session.Session.debugger in
  (* TODO: handle error of continue. *)
  Lwt.return @@ Continue_command.Result.make ()

let handle_next _server session (_args : Next_command.Arguments.t) =
  let%lwt _done = Mi2.step_over session.Session.debugger in
  (* TODO: handle error of step in *)
  Lwt.return ()

let handle_step_in _server session (_args : Step_in_command.Arguments.t) =
  let%lwt _done = Mi2.step_into session.Session.debugger in
  (* TODO: handle error of step in *)
  Lwt.return ()

let handle_step_out _server session (_args : Step_out_command.Arguments.t) =
  let%lwt _done = Mi2.step_out session.Session.debugger in
  (* TODO: handle error of step in *)
  Lwt.return ()

(* TODO: optional? *)
let handle_evaluate _server (session : Session.t)
    (args : Evaluate_command.Arguments.t) =
  let frame_id = Option.value ~default:0 args.frame_id in
  let thread_id, frame_level = decode_frame_id frame_id in
  match args.context with
  | Some (Watch | Variables | Hover) ->
      let%lwt res_opt =
        Mi2.eval_expression session.debugger args.expression thread_id
          frame_level
      in
      let result = Option.value ~default:"not available" res_opt in
      let presentation_hint =
        Variable_presentation_hint.make ~kind:(Some Data) ()
      in
      Lwt.return
      @@ Evaluate_command.Result.make ~variables_reference:0
        ~presentation_hint:(Some presentation_hint) ~result ()
  | Some (Repl | Clipboard | Custom _) | None ->
      let%lwt result =
        match%lwt
          Mi2.send_user_input session.debugger args.expression
            ~thread_id:thread_id ~frame_level:frame_level ()
        with
        | _ -> Lwt.return ""
        | exception Mi2.Error s -> Lwt.return s
      in
      Lwt.return
      @@ Evaluate_command.Result.make ~variables_reference:0 ~result ()

let handle_goto_targets _server (session : Session.t)
    (args : Goto_targets_command.Arguments.t) =
  let name = Option.get args.source.name in
  let path = Option.get args.source.path in
  let line = Obj.magic 0 in
  let column = Obj.magic 0 in
  let%lwt _done = Mi2.goto session.debugger path line in
  let targets = [ Goto_target.make ~id:1 ~label:name ?column ~line () ] in
  Lwt.return @@ Goto_targets_command.Result.make ~targets ()

(* NOTE: goto actually performed in handle_goto_targets *)
let handle_goto _server _session (_args : Goto_command.Arguments.t) =
  Lwt.return ()

(* Optionals *)

let handle_configuration_done _server (session : Session.t)
    (_args : Configuration_done_command.Arguments.t) =
  if session.need_continue then begin
    (* attached *)
    session.need_continue <- false;
    let%lwt _done = Mi2.continue session.debugger in
    Lwt.return_unit
  end else if not session.started then begin
    (* launched: breakpoints are set by now *)
    (* TODO: handle GDB crash *)
    let%lwt _started = Mi2.start session.debugger () in
    session.started <- true;
    Lwt.return_unit
  end else
    Lwt.return_unit

let handle_set_variable server (session : Session.t)
    (args : Set_variable_command.Arguments.t) =
  if session.show_details && args.name <> "value" then
    error ~id:14 "%s cannot be changed" args.name
  else
    let%lwt invalidated_areas =
      match lookup_variable session args.variables_reference with
      | Int _, Local ->
          (* top / raw storage *)
          (* NOTE: only happens when session.show_details is false *)
          (* name is COBOL name *)
          Mi2.set_local_cobol_variable session.debugger args.name args.value
      | String c_name, Local when session.show_details (* sub / field *) ->
          Mi2.set_local_c_variable session.debugger c_name args.value
      | String _c_name, Local
        (* not session.show_details *)
        (* sub / field *) ->
          (* name is COBOL name, c_name is short C name (b_n) *)
          Mi2.set_local_cobol_variable session.debugger args.name args.value
      | Int scope_id, Global -> (
          (* NOTE: only happens when session.show_details is false *)
          (* top / raw storage *)
          match IntMap.find scope_id session.global_variables with
          | exception Not_found ->
              (* NOTE: should always be found if [handle_scopes] is correct. *)
              assert false
          | scope_variables -> (
              let%lwt scope_variables in
              (* name is COBOL name *)
              let p (dv : Debugger_variable.t) = dv.cob_name = args.name in
              match List.find p scope_variables with
              | exception Not_found -> Lwt.return []
              | dv ->
                  (* c_name is full C name
                     (ie '/path/to/prog.c.h'::b_n) *)
                  Mi2.set_global_c_variable session.debugger dv.c_name args.value)
        )
      | String c_name, Global when session.show_details ->
          (* sub / field *)
          (* name is "value", c_name is full C name
             (ie '/path/to/prog.c.h'::b_n / f_n) *)
          Mi2.set_global_c_variable session.debugger c_name args.value
      | String c_name, Global -> (
          (* name is COBOL name, c_name is full C name
             (ie '/path/to/prog.c.h'::b_n) *)
          (* not session.show_details *)
          (* sub / field *)
          match
            Mi2.lookup_global_cobol_with_c_name session.debugger args.name c_name
          with
          | None -> Lwt.return []
          | Some (dv : Debugger_variable.t) ->
              Mi2.set_global_c_variable session.debugger dv.c_name args.value)
    in
    match invalidated_areas with
    | [] ->
        Lwt.return @@ Set_variable_command.Result.make ~value:args.value ()
    | _ ->
        let areas =
          List.map (fun a -> Invalidated_areas.Custom a) invalidated_areas
        in
        let%lwt () =
          let payload =
            Invalidated_event.Payload.make ~areas:(Some areas) ()
          in
          Debug_rpc.send_event server (module Invalidated_event) payload
        in
        Lwt.return @@ Set_variable_command.Result.make ~value:args.value ()

let setup server session =
  let set_handler m h =
    Debug_rpc.set_command_handler server m (h server session) in
  set_handler (module Launch_command) handle_launch;
  set_handler (module Attach_command) handle_attach;
  set_handler (module Disconnect_command) handle_disconnect;
  set_handler (module Set_breakpoints_command) handle_set_breakpoints;
  set_handler (module Threads_command) handle_threads;
  set_handler (module Stack_trace_command) handle_stack_trace;
  set_handler (module Scopes_command) handle_scopes;
  set_handler (module Variables_command) handle_variables;
  set_handler (module Pause_command) handle_pause;
  set_handler (module Continue_command) handle_continue;
  set_handler (module Next_command) handle_next;
  set_handler (module Step_in_command) handle_step_in;
  set_handler (module Step_out_command) handle_step_out;
  set_handler (module Evaluate_command) handle_evaluate;
  set_handler (module Goto_targets_command) handle_goto_targets;
  set_handler (module Goto_command) handle_goto;
  set_handler (module Configuration_done_command) handle_configuration_done;
  set_handler (module Set_variable_command) handle_set_variable;
  (* Capabilities supported by the commands above: keep them in sync. *)
  let capabilities =
    Capabilities.make ()
      ~supports_configuration_done_request:(Some true)
      ~supports_set_variable:(Some true)
  in
  Debug_rpc.set_command_handler server (module Initialize_command)
    (fun _ -> Lwt.return capabilities)
