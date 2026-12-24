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
open Gdb_lwt.Types
open Cobol_debugger.Types
open Debug_protocol
open Custom_protocol

(* [spawn_gdb ... session] starts GDB to debug a program made of the COBOL
   sources [cobol_modules], whose standard streams go to [debuggee_io] when
   launched. Relative paths are relative to the working directory of the
   server. *)
let spawn_gdb ?debuggee_io ~start_mode ~gdb_path ~cobol_modules ~source_dirs
    (session : Session.t) =
  let map =
    try Cobol_debugger.Source_map.create (Sys.getcwd ()) cobol_modules source_dirs
    with e ->
      Log.warn session (fun k ->
          k "Failed to create the source map: %s" (Printexc.to_string e));
      Cobol_debugger.Source_map.empty
  in
  Log.debug session (fun k ->
      k "Source map created: %a" Cobol_debugger.Source_map.print map);
  let%lwt gdb =
    try%lwt Gdb_lwt.Process.spawn ~gdb_path ~logger:(Log.gdb_logger session)
    with
    | Gdb_lwt.Process.Exited (WEXITED code | WSIGNALED code | WSTOPPED code) ->
        raise_error ~kind:Gdb_start_error "%s failed to start (exit code %d)"
          gdb_path code
    | Unix.Unix_error (error, _, _) ->
        raise_error ~kind:Gdb_start_error "%s failed to start (%s)" gdb_path
          (Unix.error_message error)
    | Gdb_lwt.Process.Cygwin_gdb ->
        raise_error ~kind:Gdb_start_error
          "%s is a Cygwin GDB, that this build of SuperBOL does not support: \
           use the GDB that comes with the GnuCOBOL installer for Windows \
           (https://superbol.eu/ressources/gnucobol/installer-gnucobol-windows/), \
           or another MinGW GDB (for instance, from MSYS2)" gdb_path
  in
  let ctx =
    Cobol_debugger.Context.create ~gdb ~start_mode ~map
      ~logger:(Log.cobol_logger session)
  in
  let program_output_sent =
    match debuggee_io with
    | Some debuggee_io ->
        Lwt_stream.iter_s
          (fun (kind, line) ->
             Event_handlers.on_output_event session kind line)
          (Terminal.program_output debuggee_io)
    | None -> Lwt.return_unit
  in
  let debug_session : Session.debug_session =
    {
      ctx;
      debuggee_io;
      program_output_sent;
      variable_handles = Handles.create Handles.var_handles_start;
      global_variables = IntMap.empty;
    }
  in
  session.state <- Debugging debug_session;
  Event_handlers.setup session debug_session;
  let%lwt () = Gdb_lwt.Commands.set_source_directories gdb map.source_dirs in
  Lwt.return ctx

(* [spawn_no_debug session ~title ~cwd ~env terminal command] runs
   [command] without GDB, from [cwd] with the variables of [env]: in the
   [terminal] named [title], or with its outputs sent to the client. Without
   terminal, the session ends with the program (and [Unix_error] is raised if
   it cannot start); in a terminal, where the server cannot stop it, the
   session ends at once *)
let spawn_no_debug (session : Session.t) ~title ~cwd ~env
    (terminal : Terminal_option.t) command =
  match terminal with
  | No_terminal ->
      let process =
        Lwt_process.open_process_full ~cwd ~env:(Env.full env)
          ("", Array.of_list command)
      in
      session.state <- Running_without_debug process;
      let send_lines kind channel =
        Lwt_stream.iter_s (Event_handlers.on_output_event session kind)
          (Lwt_io.read_lines channel)
      in
      Lwt.async (fun () ->
          let%lwt () = Lwt_io.close process#stdin in
          let%lwt () =
            Lwt.join
              [ send_lines Program_stdout process#stdout;
                send_lines Program_stderr process#stderr ]
          in
          let%lwt () =
            match%lwt process#status with
            | WEXITED code ->
                let%lwt () =
                  Event_handlers.on_output_event session Log
                    (Printf.sprintf "Program exited with code %d" code)
                in
                Debug_rpc.send_event session.client (module Exited_event)
                  (Exited_event.Payload.make ~exit_code:code)
            | WSIGNALED signal | WSTOPPED signal ->
                Event_handlers.on_output_event session Log
                  (Printf.sprintf "Program killed by signal %d" signal)
          in
          Debug_rpc.send_event session.client (module Terminated_event)
            (Terminated_event.Payload.make ()))
  | kind ->
      (* Its failures are only warned about *)
      ignore
        (Terminal.exec_in_terminal session ~title ~cwd ~env ~hold:true kind
           command);
      Lwt.async (fun () ->
          (* After the response to launch *)
          let%lwt () = Lwt.pause () in
          Debug_rpc.send_event session.client (module Terminated_event)
            (Terminated_event.Payload.make ()))

(* [program_to_run args] is the executable to run with its arguments:
   [args.program], or [cobcrun] with the module of the same name. Unless
   [args.use_cobcrun] tells, [cobcrun] is used if there is a module but no
   executable. *)
let program_to_run (args : Launch_command.Arguments.t) =
  let program =
    (* Absolute, since the program may run from another directory ([cwd]):
       GDB looks for a name without directory in the PATH *)
    if Filename.is_relative args.program
    then Filename.concat (Sys.getcwd ()) args.program
    else args.program
  in
  let executable =
    if Sys.win32 && not (Filename.check_suffix program ".exe")
    then program ^ ".exe" else program
  in
  let module_extensions =
    (* the extensions of GnuCOBOL modules (COB_MODULE_EXT) *)
    if Sys.win32 || Sys.cygwin then [ ".dll" ] else [ ".so"; ".dylib" ]
  in
  let executable_exists = Sys.file_exists executable in
  let module_exists =
    List.exists (fun ext -> Sys.file_exists (args.program ^ ext))
      module_extensions
  in
  let use_cobcrun =
    match args.use_cobcrun with
    | Some false when not executable_exists ->
        raise_error ~kind:Program_not_found
          "Cannot find the executable '%s'" executable
    | Some true when not module_exists ->
        raise_error ~kind:Program_not_found
          "Cannot find a module for program '%s'" args.program
    | Some use_cobcrun -> use_cobcrun
    | None when executable_exists -> false
    | None when module_exists -> true
    | None ->
        raise_error ~kind:Program_not_found
          "Cannot find an executable or a module for program '%s'"
          args.program
  in
  if use_cobcrun then
    match args.entry_point with
    | Some entry_point ->
        (args.cobcrun_path, "-M" :: program :: entry_point :: args.args)
    | None -> (args.cobcrun_path, program :: args.args)
  else (executable, args.args)

let handle_launch (session : Session.t) (args : Launch_command.Arguments.t) =
  session.show_debug_logs <- args.show_debug_logs;
  session.display_variable_attributes <- args.display_variable_attributes;
  Log.debug session (fun k ->
      k "Launch arguments: %a" Launch_command.Arguments.pp args);
  begin match args.cwd with
    | Some cwd when not (Sys.file_exists cwd) ->
        raise_error ~kind:Invalid_working_dir
          "The requested working directory (%s) does not exist" cwd
    | _ -> ()
  end;
  let program, program_args = program_to_run args in
  let title =
    (* The end of the name of the program, which tells it apart *)
    let length = String.length args.program in
    if length > 50 then
      "SuperBOL Debug - ..." ^ String.sub args.program (length - 50) 50
    else "SuperBOL Debug - " ^ args.program
  in
  if args.no_debug then begin
    spawn_no_debug session ~title
      ~cwd:(Option.value args.cwd ~default:(Sys.getcwd ()))
      ~env:args.env args.terminal (program :: program_args);
    Lwt.return_unit
  end else
    let%lwt debuggee_io =
      Terminal.setup_debuggee_io session ~title args.terminal
    in
    let%lwt ctx =
      spawn_gdb session ~debuggee_io ~start_mode:Launched
        ~gdb_path:args.gdb_path
        ~cobol_modules:(args.program :: args.cobol_modules)
        ~source_dirs:args.source_dirs
    in
    let%lwt () =
      Gdb_lwt.Commands.load_program ctx.gdb ?cwd:args.cwd ~env:args.env
        ~io:(Terminal.to_gdb_io debuggee_io) ~args:program_args program
    in
    (* The program is started once the client is done configuring the session
       (see [handle_configuration_done]), so that its breakpoints are set. *)
    Debug_rpc.send_event session.client (module Initialized_event) ()

let handle_attach (session : Session.t) (args : Attach_command.Arguments.t) =
  session.show_debug_logs <- args.show_debug_logs;
  session.display_variable_attributes <- args.display_variable_attributes;
  Log.debug session (fun k ->
      k "Attach arguments: %a" Attach_command.Arguments.pp args);
  (* GDB finds the executable from the process *)
  let%lwt ctx =
    spawn_gdb session ~start_mode:Attached ~gdb_path:args.gdb_path
      ~cobol_modules:args.cobol_modules ~source_dirs:args.source_dirs
  in
  let%lwt () = match args.pid, args.gdb_server_address with
    | Some pid, _ -> Gdb_lwt.Commands.target_attach ctx.gdb pid
    | None, Some address ->
        Gdb_lwt.Commands.target_select_remote ctx.gdb address
    | None, None ->
        raise_error ~kind:Missing_attach_target
          "A \"pid\" or a \"gdbServerAddress\" is required to attach"
  in
  Debug_rpc.send_event session.client (module Initialized_event) ()

let handle_disconnect (session : Session.t)
    (_args : Disconnect_command.Arguments.t) =
  match session.state with
  | Not_attached -> Lwt.return_unit
  | Running_without_debug process ->
      (* Does nothing if the program has exited *)
      process#terminate;
      Lwt.return_unit
  | Debugging { ctx; _ } ->
      let%lwt () =
        match ctx.start_mode with
        | Attached -> (
            try%lwt Gdb_lwt.Commands.target_detach ctx.gdb with
            | Gdb_lwt.Commands.Error msg ->
                Log.warn session (fun k -> k "Failed to detach: %s" msg);
                Lwt.return_unit
            | Gdb_lwt.Process.Exited _ -> Lwt.return_unit)
        | Launched -> Lwt.return_unit
      in
      let%lwt _status = Gdb_lwt.Process.exit ctx.gdb in
      Lwt.return_unit

(* Breakpoint reported to the client, from the [status] of its insertion *)
let reported_breakpoint ?line
    (status : Cobol_debugger.Breakpoints.breakpoint_status) =
  match status with
  | Inserted | Pending ->
      (* TODO: report pending breakpoints as such, and update them with
         breakpoint events once inserted or rejected *)
      Breakpoint.make ~verified:true ?line ()
  | Rejected msg ->
      Breakpoint.make ~verified:false ~reason:Failed ~message:msg ?line ()

let handle_set_breakpoints (session : Session.t)
    (args : Set_breakpoints_command.Arguments.t) =
  (* NOTE: path is actually always defined *)
  let path = Option.value ~default:"" args.source.path in
  let bkpts = args.breakpoints |> Option.value ~default:[] in
  let%lwt breakpoints =
    Session.with_debug_ctx session (fun ctx ->
        let%lwt () = Cobol_debugger.Breakpoints.clear_file ctx path in
        Lwt_list.map_p
          (fun (bp : Source_breakpoint.t) ->
             let%lwt status =
               Cobol_debugger.Breakpoints.add ctx
                 Cobol_debugger.Types.Breakpoint.
                   {
                     location = FileLine { file = path; line = bp.line };
                     condition = bp.condition;
                     count_condition = bp.hit_condition;
                   }
             in
             Lwt.return (reported_breakpoint ~line:bp.line status))
          bkpts)
  in
  Lwt.return @@ Set_breakpoints_command.Result.make ~breakpoints ()

let handle_set_function_breakpoints (session : Session.t)
    (args : Set_function_breakpoints_command.Arguments.t) =
  let%lwt breakpoints =
    Session.with_debug_ctx session (fun ctx ->
        let%lwt () = Cobol_debugger.Breakpoints.clear_functions ctx in
        Lwt_list.map_p
          (fun (bp : Function_breakpoint.t) ->
             let%lwt status =
               Cobol_debugger.Breakpoints.add ctx
                 Cobol_debugger.Types.Breakpoint.
                   {
                     location = Function bp.name;
                     condition = bp.condition;
                     count_condition = bp.hit_condition;
                   }
             in
             Lwt.return (reported_breakpoint status))
          args.breakpoints)
  in
  Lwt.return (Set_function_breakpoints_command.Result.make ~breakpoints ())

let handle_threads (session : Session.t)
    (_args : Threads_command.Arguments.t) =
  let%lwt threads = Session.with_gdb session Gdb_lwt.Commands.thread_info in
  let threads =
    List.map
      (fun (t : thread) ->
         let name =
           string_of_int t.id ^ ":" ^ Option.value ~default:"" t.name
         in
         Thread.make ~id:t.id ~name)
      threads
  in
  Lwt.return @@ Threads_command.Result.make ~threads ()

let encode_frame_id thread_id frame_level = (frame_level lsl 8) lor thread_id
let decode_frame_id frame_id = (frame_id land 0xff, frame_id lsr 8)

let handle_stack_trace (session : Session.t)
    (args : Stack_trace_command.Arguments.t) =
  let thread = if args.thread_id <> 0 then Some args.thread_id else None in
  let levels = Option.value ~default:0 args.levels in
  let max_level = if levels <> 0 then Some levels else None in
  let%lwt stack =
    Session.with_debug_ctx session (fun ctx ->
        let%lwt frames =
          Gdb_lwt.Commands.stack_list_frames ctx.gdb ?thread ?max_level ()
        in
        Lwt.return (List.map (Cobol_debugger.Frames.cobol_frame ctx) frames))
  in
  let stack_frames =
    List.map
      (fun (elem : Stack.t) ->
         (* Without source, VS Code does not select the frame when the
            program stops, but the first one with a source *)
         let source, line =
           match elem.location with
           | Some (file, line) ->
               (Some
                  (Source.make ~name:(Filename.basename file) ~path:file
                     ~source_reference:0 ()),
                line)
           | None -> (None, 0)
         in
         Stack_frame.make
           ~id:(encode_frame_id args.thread_id elem.level)
           ~name:elem.function_ ?source ~line ~column:0
           ())
      stack
  in
  Lwt.return @@ Stack_trace_command.Result.make ~stack_frames ()

let handle_scopes session (args : Scopes_command.Arguments.t) =
  Session.with_debug_session session (fun debug_session ->
      let scopes =
        [
          Scope.make ~name:"Local"
            ~variables_reference:(Handles.stack_handles_start + args.frame_id)
            ~expensive:false ();
        ]
      in
      let%lwt fsl =
        try%lwt
          Cobol_debugger.Variables.global_storage_symbols debug_session.ctx
        with _exn -> Lwt.return []
      in
      let scopes, gv =
        List.fold_left
          (fun (scopes, gv) (fs : file_symbols) ->
             if fs.symbols <> [] then
               let base =
                 Cobol_debugger.Util.strip_path_extension fs.filename
               in
               let scope_id = List.length scopes in
               let scopes_variables =
                 (* NOTE: eval_global_symbol might return rejected promises *)
                 Localized_symbol.of_file_symbols fs
                 |> List.map
                   (Cobol_debugger.Variables.eval_global_symbol
                      debug_session.ctx)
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
      debug_session.global_variables <- gv;
      let scopes = List.rev scopes in
      Lwt.return @@ Scopes_command.Result.make ~scopes ())

(* Retrieve a scope/frame id or variable by its VSCode reference.
   This can retrive either:
   - a scope id (global variables)
   - a frame id (local variables)
   - a variable name *)
let lookup_variable (debug_session : Session.debug_session) ref_ =
  if ref_ < Handles.var_handles_start then (* < 132072 *)
    if ref_ < Handles.stack_handles_start then (* < 1000 *)
      (Session.Int ref_, Session.Global (* Id: 1 - 999 *))
    else (Int (ref_ - Handles.stack_handles_start), Local (* Id: 1000 - 132071 *))
  else Handles.get ref_ debug_session.variable_handles (* Id: 132072 - * *)

let make_var_ref (session : Session.t) (debug_session : Session.debug_session)
    (dv : Debugger_variable.t) cat =
  (* NOTE: for locals, dv.c_name is b_n,
     for globals it is '/path/to/prog.c.h'::b_n *)
  if session.display_variable_attributes
  || not (StringMap.is_empty dv.children) then
    Handles.set debug_session.variable_handles (String dv.c_name, cat)
  else 0

let make_var (dv : Debugger_variable.t) value var_ref =
  Variable.make ~name:dv.cob_name ~evaluate_name:dv.cob_name
    ~type_:dv.displayable_type ~value ~variables_reference:var_ref ()

let to_debug_protocol_variable session debug_session
    (dv : Debugger_variable.t) cat =
  let reference = make_var_ref session debug_session dv cat in
  let value =
    if session.display_variable_attributes then dv.value ^ " " ^ dv.displayable_type
    else dv.value
  in
  make_var dv value reference

let to_debug_protocol_variable_with_details session (dv : Debugger_variable.t) =
  let vars =
    if session.Session.display_variable_attributes then
      List.fold_left
        (fun vars (detail : Variable_detail.t) ->
           let v =
             Variable.make ~name:detail.name ~value:detail.value
               ~evaluate_name:dv.cob_name ~type_:detail.type_
               ~variables_reference:0 ()
           in
           v :: vars)
        [] dv.details
    else []
  in
  let v =
    Variable.make ~name:"value" ~value:dv.value
      ~evaluate_name:dv.cob_name ~variables_reference:0 ()
  in
  v :: vars

(* Retrieve the global variables for a given scope *)
let global_storage_variable_request session
    (debug_session : Session.debug_session) scope_id =
  (* NOTE: should always be found, if handle_scopes is correct *)
  let%lwt scope_variables =
    IntMap.find scope_id debug_session.global_variables
  in
  let variables =
    List.map
      (fun dv -> to_debug_protocol_variable session debug_session dv Global)
      scope_variables
  in
  Lwt.return @@ Variables_command.Result.make ~variables ()

(* Retrieve the local/stack variables for a given frame *)
let local_storage_variable_request session
    (debug_session : Session.debug_session) frame_id =
  let thread_id, frame_level = decode_frame_id frame_id in
  let%lwt local_variables =
    try%lwt
      Cobol_debugger.Variables.local_storage debug_session.ctx
        ~thread:thread_id ~frame:frame_level
    with _exn -> Lwt.return []
  in
  let variables =
    List.map
      (fun dv -> to_debug_protocol_variable session debug_session dv Local)
      local_variables
  in
  Lwt.return @@ Variables_command.Result.make ~variables ()

let child_variable_request (session : Session.t)
    (debug_session : Session.debug_session) var_name cat =
  let eval_func c_name =
    match cat with
    | Session.Local ->
        Cobol_debugger.Variables.eval_local_c debug_session.ctx c_name
    | Global -> Cobol_debugger.Variables.eval_global_c debug_session.ctx c_name
  in
  let%lwt variables =
    match%lwt eval_func var_name with
    | None -> Lwt.return []
    | Some dv ->
        let variables =
          if session.display_variable_attributes then
            to_debug_protocol_variable_with_details session dv
          else []
        in
        let%lwt (l : Variable.t list) =
          StringMap.to_seq dv.children |> Lwt_seq.of_seq
          |> Lwt_seq.map_s (fun (_n, (child : Debugger_variable.t)) ->
              let reference = make_var_ref session debug_session child cat in
              let%lwt value =
                if session.display_variable_attributes then Lwt.return child.displayable_type
                else
                  match%lwt eval_func child.c_name with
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

let handle_variables session (args : Variables_command.Arguments.t) =
  Session.with_debug_session session (fun debug_session ->
      match lookup_variable debug_session args.variables_reference with
      | Int scope_id, Global ->
          global_storage_variable_request session debug_session scope_id
      | Int frame_id, Local ->
          local_storage_variable_request session debug_session frame_id
      | String var_name, cat ->
          child_variable_request session debug_session var_name cat)

let handle_pause session (_args : Pause_command.Arguments.t) =
  Session.with_gdb session Gdb_lwt.Commands.exec_interrupt

let handle_continue (session : Session.t) (_args : Continue_command.Arguments.t) =
  let%lwt () =
    Session.with_debug_ctx session Cobol_debugger.Execution.continue
  in
  Lwt.return (Continue_command.Result.make ())

let handle_next (session : Session.t) (_args : Next_command.Arguments.t) =
  Session.with_debug_ctx session Cobol_debugger.Execution.step_over

let handle_step_in (session : Session.t) (_args : Step_in_command.Arguments.t) =
  Session.with_debug_ctx session Cobol_debugger.Execution.step_into

let handle_step_out (session : Session.t) (_args : Step_out_command.Arguments.t) =
  Session.with_debug_ctx session Cobol_debugger.Execution.step_out

(* TODO: optional? *)
let handle_evaluate (session : Session.t)
    (args : Evaluate_command.Arguments.t) =
  let frame_id = Option.value ~default:0 args.frame_id in
  let thread_id, frame_level = decode_frame_id frame_id in
  let is_gdb_command =
    match args.context with
    | Some (Watch | Variables | Hover | Clipboard) -> false
    | Some (Repl | Custom _) | None ->
        (* Commands for GDB start with '/', which cannot start a COBOL
           expression *)
        String.starts_with ~prefix:"/" args.expression
  in
  if is_gdb_command then
    let command =
      String.sub args.expression 1 (String.length args.expression - 1)
    in
    let%lwt output =
      (* TODO: run the command in the thread and frame of [frame_id] *)
      Session.with_debug_ctx session (fun ctx ->
          Gdb_lwt.Commands.interpreter_exec_console ctx.gdb command)
    in
    let result =
      if String.ends_with ~suffix:"\n" output then
        String.sub output 0 (String.length output - 1)
      else output
    in
    Lwt.return (Evaluate_command.Result.make ~variables_reference:0 ~result ())
  else
    let%lwt res_opt =
      Session.with_debug_ctx session (fun ctx ->
          Cobol_debugger.Variables.eval_expression ctx args.expression ~thread_id
            ~frame_level)
    in
    let result = Option.value ~default:"not available" res_opt in
    let presentation_hint =
      Variable_presentation_hint.make ~kind:Data ()
    in
    Lwt.return
    @@ Evaluate_command.Result.make ~variables_reference:0
      ~presentation_hint ~result ()

(* Optionals *)

let handle_configuration_done (session : Session.t)
    (_args : Configuration_done_command.Arguments.t) =
  Session.with_debug_ctx session (fun ctx ->
      if ctx.started then Lwt.return_unit
      else Cobol_debugger.Execution.start ctx)

let handle_set_variable (session : Session.t)
    (args : Set_variable_command.Arguments.t) =
  if session.display_variable_attributes && args.name <> "value" then
    raise_error ~kind:Variable_not_settable "%s cannot be changed" args.name
  else
    let%lwt invalidated_areas =
      Session.with_debug_session session (fun debug_session ->
          let ctx = debug_session.ctx in
          match lookup_variable debug_session args.variables_reference with
          | Int _, Local ->
              (* top / raw storage *)
              (* NOTE: only happens when session.display_variable_attributes is false *)
              (* name is COBOL name *)
              Cobol_debugger.Variables.set_local_cobol ctx args.name args.value
          | String c_name, Local when session.display_variable_attributes (* sub / field *) ->
              Cobol_debugger.Variables.set_local_c ctx c_name args.value
          | String _c_name, Local
            (* not session.display_variable_attributes *)
            (* sub / field *) ->
              (* name is COBOL name, c_name is short C name (b_n) *)
              Cobol_debugger.Variables.set_local_cobol ctx args.name args.value
          | Int scope_id, Global -> (
              (* NOTE: only happens when session.display_variable_attributes is false *)
              (* top / raw storage *)
              match IntMap.find scope_id debug_session.global_variables with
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
                      Cobol_debugger.Variables.set_global_c ctx dv.c_name args.value)
            )
          | String c_name, Global when session.display_variable_attributes ->
              (* sub / field *)
              (* name is "value", c_name is full C name
                 (ie '/path/to/prog.c.h'::b_n / f_n) *)
              Cobol_debugger.Variables.set_global_c ctx c_name args.value
          | String c_name, Global -> (
              (* name is COBOL name, c_name is full C name
                 (ie '/path/to/prog.c.h'::b_n) *)
              (* not session.display_variable_attributes *)
              (* sub / field *)
              match
                Cobol_debugger.Variables.lookup_global_cobol_with_c_name ctx args.name c_name
              with
              | None -> Lwt.return []
              | Some (dv : Debugger_variable.t) ->
                  Cobol_debugger.Variables.set_global_c ctx dv.c_name args.value))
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
            Invalidated_event.Payload.make ~areas ()
          in
          Debug_rpc.send_event session.client (module Invalidated_event) payload
        in
        Lwt.return @@ Set_variable_command.Result.make ~value:args.value ()

let setup (session : Session.t) =
  let set_handler m h =
    Debug_rpc.set_command_handler session.client m (fun args ->
        (* Requests pending after the end of the debugger are reported as cancelled,
           which clients do not show *)
        try%lwt h session args with
        | Gdb_lwt.Process.Exited _ -> Lwt.fail Lwt.Canceled
        | Gdb_lwt.Commands.Error format ->
            Lwt.fail
              (Debug_rpc.Error_with_message
                 (Message.make ~kind:Gdb_error ~format ())))
  in
  set_handler (module Launch_command) handle_launch;
  set_handler (module Attach_command) handle_attach;
  set_handler (module Disconnect_command) handle_disconnect;
  set_handler (module Set_breakpoints_command) handle_set_breakpoints;
  set_handler (module Set_function_breakpoints_command)
    handle_set_function_breakpoints;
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
  set_handler (module Configuration_done_command) handle_configuration_done;
  set_handler (module Set_variable_command) handle_set_variable;
  (* Capabilities supported by the commands above: keep them in sync. *)
  let capabilities =
    Capabilities.make ()
      ~supports_cancel_request:true (* Directly handled by [Debug_rpc] *)
      ~supports_configuration_done_request:true
      ~supports_function_breakpoints:true
      ~supports_hit_conditional_breakpoints:true
      ~supports_set_variable:true
  in
  set_handler (module Initialize_command)
    (fun session (args : Initialize_command.Arguments.t) ->
       session.supports_run_in_terminal <-
         args.supports_run_in_terminal_request = Some true;
       Lwt.return capabilities)
