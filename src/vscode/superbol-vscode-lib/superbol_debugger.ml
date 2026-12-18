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

open Vscode

(* Build tasks of {!Superbol_tasks} *)
let task_source = "SuperBOL"
let build_task_name = "build executable (debug)"
let module_build_task_name = "build module (debug)"

(* Labels of the executable and module debug build tasks, if they exist. *)
let find_superbol_build_tasks () =
  let open Promise.Syntax in
  let find tasks name =
    let is_task t =
      Task.source t = task_source && Task.name t = name in
    if List.exists is_task tasks
    then Some (Printf.sprintf "%s: %s" task_source name)
    else None
  in
  let filter = TaskFilter.create ~type_:Superbol_tasks.type_ () in
  let+ tasks = Tasks.fetchTasks ~filter () in
  (find tasks build_task_name,
   find tasks module_build_task_name)

module GdbDebugConfiguration = struct
  open Interop
  include Interface.Extend (DebugConfiguration) ()
  include DebugConfiguration

  (* NOTE: name, type and request are mandatory in launch.json,
           but will be undefined if launch.json is absent *)
  include [%js:
    val name: t -> string or_undefined [@@js.get]
    val type_: t -> string or_undefined [@@js.get]
    val request: t -> string or_undefined [@@js.get]
    val preLaunchTask: t -> string or_undefined [@@js.get]
    (* PID can be a string before its decoded as an int *)
    val pid : t -> Ojs.t or_undefined [@@js.get]
    val gdbServerAddress : t -> string or_undefined [@@js.get]
    val program : t -> string or_undefined [@@js.get]
    val args : t -> string maybe_list [@@js.get]
    val cwd : t -> string or_undefined [@@js.get]
    val env : t -> string Interop.Dict.t [@@js.get]
    val verbose : t -> bool or_undefined [@@js.get]
    val displayVariableAttributes : t -> bool or_undefined [@@js.get]
    val terminal : t -> Ojs.t or_undefined [@@js.get]
    val gdbPath : t -> string or_undefined [@@js.get]
    val useCobcrun : t -> bool or_undefined [@@js.get]
    val cobcrunPath : t -> string or_undefined [@@js.get]
    val entryPoint : t -> string or_undefined [@@js.get]
    val sourceDirs : t -> string maybe_list [@@js.get]
    val cobolModules : t -> string maybe_list [@@js.get]

    val set_name: t -> string -> unit [@@js.set]
    val set_type: t -> string -> unit [@@js.set]
    val set_request: t -> string -> unit [@@js.set]
    val set_preLaunchTask: t -> string or_undefined -> unit [@@js.set]
    val set_pid : t -> int or_undefined -> unit [@@js.set]
    val set_gdbServerAddress : t -> string or_undefined -> unit [@@js.set]
    val set_program : t -> string or_undefined -> unit [@@js.set]
    val set_args : t -> string maybe_list -> unit [@@js.set]
    val set_cwd : t -> string or_undefined -> unit [@@js.set]
    val set_env : t -> string Interop.Dict.t -> unit [@@js.set]
    val set_verbose : t -> bool or_undefined -> unit [@@js.set]
    val set_displayVariableAttributes : t -> bool or_undefined -> unit [@@js.set]
    val set_terminal : t -> Ojs.t or_undefined -> unit [@@js.set]
    val set_gdbPath : t -> string or_undefined -> unit [@@js.set]
    val set_useCobcrun : t -> bool or_undefined -> unit [@@js.set]
    val set_cobcrunPath : t -> string or_undefined -> unit [@@js.set]
    val set_entryPoint : t -> string or_undefined -> unit [@@js.set]
    val set_sourceDirs : t -> string maybe_list -> unit [@@js.set]
    val set_cobolModules : t -> string maybe_list -> unit [@@js.set]

    val create :
      name:string -> type_:string -> request:string
      -> ?preLaunchTask:string -> ?gdbServerAddress:string
      -> ?program:string -> ?args:string list -> ?cwd:string
      -> ?env:string Interop.Dict.t -> ?verbose:bool
      -> ?terminal:bool -> ?useCobcrun:bool -> ?cobcrunPath:string
      -> ?sourceDirs:string list -> ?cobolModules:string list
      -> unit -> t [@@js.builder]]
end

(* [program_id text] is the name of the first program of the COBOL source
   [text], as given by its PROGRAM-ID (or its AS clause), if any. *)
let program_id text =
  let program_id_regexp =
    Js_of_ocaml.Regexp.regexp_case_fold
      {|PROGRAM-ID\s*\.?\s*(?:"([^"]+)"|'([^']+)'|([\w-]+))(?:\s+AS\s+(?:"([^"]+)"|'([^']+)'))?|}
  in
  let is_comment line =
    (* Comment lines of the fixed format, then of the free format *)
    (String.length line > 6 && (line.[6] = '*' || line.[6] = '/'))
    || String.starts_with ~prefix:"*>" (String.trim line)
  in
  let line_program_id line =
    if is_comment line then None
    else
      Option.bind (Js_of_ocaml.Regexp.search program_id_regexp line 0)
        (fun (_, result) ->
           List.find_map (Js_of_ocaml.Regexp.matched_group result) [4; 5; 1; 2; 3])
  in
  List.find_map line_program_id (String.split_on_char '\n' text)

module GdbConfigurationProvider = struct

  (* This function is called only when creating a new launch.json.
     It is not called when adding configurations to launch.json:
     in this case, only snippets from package.json are used.
     Ideally, the code here should match the snippets in package.json. *)
  let provideDebugConfigurations ~folder:_ ?token:_ () :
    DebugConfiguration.t list ProviderResult.t =
    let open Promise.Syntax in
    `Promise (
      let+ (build_task, module_build_task) = find_superbol_build_tasks () in
      (* Without program, the active file is built and debugged *)
      let current_file_config = GdbDebugConfiguration.create
          ~name:"SuperBOL: debug current file"
          ~type_:"superbol-gdb"
          ~request:"launch"
          ?preLaunchTask:build_task
          ~useCobcrun:false
          ~terminal:true ()
      in
      let current_file_module_config = GdbDebugConfiguration.create
          ~name:"SuperBOL: debug current file as a module"
          ~type_:"superbol-gdb"
          ~request:"launch"
          ?preLaunchTask:module_build_task
          ~useCobcrun:true
          ~terminal:true ()
      in
      let program_config = GdbDebugConfiguration.create
          ~name:"SuperBOL: debug program"
          ~type_:"superbol-gdb"
          ~request:"launch"
          ~program:"myprogram"
          ~args:[]
          ~terminal:true ()
      in
      let attach_local_config = GdbDebugConfiguration.create
          ~name:"SuperBOL: debug running program"
          ~type_:"superbol-gdb"
          ~request:"attach"
          ~cobolModules:["${file}"] ()
      in
      let attach_remote_config = GdbDebugConfiguration.create
          ~name:"SuperBOL: debug through running gdbserver"
          ~type_:"superbol-gdb"
          ~request:"attach"
          ~gdbServerAddress:"host:port"
          ~cobolModules:["${file}"] ()
      in
      Some [current_file_config; current_file_module_config; program_config;
            attach_local_config; attach_remote_config]
    )

  (* This function is called when lauching/attaching a program.
     The input config is populated with whatever task has been
     selected by the user (from his launch.json file), or has
     all its fields undefined if no launch.json file is present. *)
  let resolveDebugConfiguration
      ~folder:workspace_folder ~debugConfiguration:config ?token:_ () :
    DebugConfiguration.t ProviderResult.t =
    let open GdbDebugConfiguration in
    let open Promise.Syntax in
    let error message =
      let+ _ = Window.showErrorMessage ~message () in
      None
    in
    `Promise (
      (* Without launch.json, VS Code gives an empty configuration (that is
           the only one without our type) *)
      let* () =
        if type_ config = None then begin
          let+ (_build_task, module_build_task) = find_superbol_build_tasks () in
          set_name config "SuperBOL: default debug";
          set_type config "superbol-gdb";
          set_request config "launch";
          set_preLaunchTask config module_build_task;
          set_useCobcrun config (Some true)
        end else Promise.return ()
      in
      match name config, type_ config, request config with
      | None, _, _ ->
          error "The debug configuration has no \"name\""
      | _, type_, _ when type_ <> Some "superbol-gdb" ->
          error "The \"type\" of the debug configuration must be \"superbol-gdb\""
      | _, _, request when request <> Some "launch" && request <> Some "attach" ->
          error "The \"request\" of the debug configuration must be \"launch\" \
                 or \"attach\""
      | _ ->
          if verbose config = None then
            set_verbose config (Some false);
          if gdbPath config = None then
            set_gdbPath config
              (Some (Superbol_config.string "debugger.gdbPath"));
          if displayVariableAttributes config = None then
            set_displayVariableAttributes config
              (Some (Superbol_config.bool "debugger.displayVariableAttributes"));
          if request config = Some "attach" then
            Promise.return (Some config)
          else begin
            if cobcrunPath config = None then
              set_cobcrunPath config
                (Some (Superbol_config.string "debugger.cobcrunPath"));
            let libcobpath = Superbol_config.string "debugger.libcobPath" in
            if libcobpath <> "" then begin
              let env = env config in
              let libpath =
                match Interop.Dict.find_opt "LD_LIBRARY_PATH" env with
                | None -> libcobpath
                | Some (libpath) ->
                    Printf.sprintf "%s%c%s" libcobpath
                      Node.Path.delimiter libpath
              in
              let env = Interop.Dict.add "LD_LIBRARY_PATH" libpath env in
              set_env config env
            end;
            match program config, Window.activeTextEditor () with
            | Some _, _ -> Promise.return (Some config)
            | None, Some editor ->
                (* Debugging of the active file: the program is named after it,
                   and cobcrun runs its first program *)
                let document = TextEditor.document editor in
                let file = TextDocument.fileName document in
                let name = Filename.remove_extension (Node.Path.basename file) in
                (* Without folder, the DAP server has no working directory to
                   resolve relative paths *)
                set_program config
                  (Some (if Ojs.is_null (WorkspaceFolder.t_to_js workspace_folder)
                         then Node.Path.join [ Node.Path.dirname file; name ]
                         else name));
                if entryPoint config = None then
                  set_entryPoint config (program_id (TextDocument.getText document ()));
                Promise.return (Some config)
            | None, None ->
                error "No program to debug: open a COBOL file, or set \
                       \"program\" in the launch configuration"
          end
    )

  let resolveDebugConfigurationWithSubstitutedVariables
      ~folder:_workspaceFolder ~debugConfiguration:config ?token:_ () :
    DebugConfiguration.t ProviderResult.t =
    let open GdbDebugConfiguration in
    let open Promise.Syntax in
    if request config = Some "attach" then
      match pid config, gdbServerAddress config with
      | Some _, Some _ ->
          `Promise (
            let+ _ = Window.showErrorMessage ()
                ~message:("Cannot use both \"pid\" and \"gdbServerAddress\" at the same time")
            in
            None
          )
      | None, Some _ -> `Value (Some config)
      | Some pid, None when Ojs.type_of pid = "string" ->
          let pid = Ojs.string_of_js pid in
          begin match int_of_string_opt pid with
            | Some pid ->
                set_pid config (Some pid);
                `Value (Some config)
            | None ->
                `Promise (
                  let+ _ = Window.showErrorMessage ~message:("Invalid PID: " ^ pid) () in
                  None
                )
          end
      | Some _, None -> `Value (Some config)
      | None, None ->
          let validateInput ~value =
            Promise.return
              (match int_of_string_opt value with
               | Some _ -> None
               | None -> Some "Invalid PID")
          in
          let open Promise.Option.Syntax in
          `Promise (
            let* pid = Window.showInputBox ()
                ~options:(InputBoxOptions.create ()
                            ~prompt:"PID of the process to attach to"
                            ~validateInput) in
            begin match int_of_string_opt pid with
              | None -> Promise.return None
              | Some pid ->
                  set_pid config (Some pid);
                  Promise.return (Some config)
            end
          )
    else
      `Value (Some config)

  let create () =
    DebugConfigurationProvider.create
      ~provideDebugConfigurations
      ~resolveDebugConfiguration
      ~resolveDebugConfigurationWithSubstitutedVariables

end

module GdbAdapterDescriptorFactory = struct

  (* The DAP server runs in the workspace folder, if any: the build outputs
     are there, and the relative paths of the configuration are relative to
     it. *)
  let createDebugAdapterDescriptor command ~session ~executable:_ :
    DebugAdapterDescriptor.t ProviderResult.t =
    let options =
      Option.map
        (fun folder ->
           DebugAdapterExecutableOptions.create ()
             ~cwd:(Uri.fsPath (WorkspaceFolder.uri folder)))
        (DebugSession.workspaceFolder session)
    in
    let executable =
      DebugAdapterExecutable.make () ~command ~args:["dap"] ?options
    in
    `Value (Some (`DebugAdapterExecutable executable))

  let create command =
    DebugAdapterDescriptorFactory.create
      ~createDebugAdapterDescriptor:(createDebugAdapterDescriptor command)

end

(* Command that runs the DAP server: the bundled executable, or the one in the
   PATH if there is none.  The JS executable has no DAP server. *)
let dap_command ~superbol_exe_prefix extension =
  let dist =
    Uri.joinPath (ExtensionContext.extensionUri extension)
      ~pathSegments:["_dist"]
  in
  match Superbol_extension.find_executable ~prog_prefix:superbol_exe_prefix dist with
  | `exe, command -> Some command
  | `js, _ -> None
  | exception Not_found -> Some superbol_exe_prefix

(* [find_data_name client ~document ~position ~token] returns the range of the
   data name at [position] in [document], as found by the language server *)
let find_data_name client ~document ~position ~token =
  let open Promise.Syntax in
  let data =
    let open Jsonoo.Encode in
    object_
      [ "textDocument",
        object_ [ "uri", string (Uri.toString (TextDocument.uri document) ()) ];
        "position",
        object_ [ "line", int (Position.line position);
                  "character", int (Position.character position) ] ]
  in
  let decode_range json =
    let open Jsonoo.Decode in
    let position json =
      Position.make ~line:(field "line" int json)
        ~character:(field "character" int json)
    in
    Range.makePositions
      ~start:(field "start" position json)
      ~end_:(field "end" position json)
  in
  let+ reply =
    Vscode_languageclient.LanguageClient.sendRequest client
      ~meth:"superbol/findDataName" ~data ~token ()
  in
  Jsonoo.Decode.nullable decode_range reply

(* Expression evaluated when hovering [position] in [document] while
   debugging *)
let provide_evaluatable_expression instance ~document ~position ~token =
  (* TODO: we should return fully qualified data names for evaluation
     and highlight the name with all its qualifiers when we will
     fully support qualified names in the debug evaluation *)
  match Superbol_instance.client instance with
  | None ->
      `Value None
  | Some client ->
      let expressions =
        Promise.Option.map
          (fun range -> EvaluatableExpression.create ~range ())
          (find_data_name client ~document ~position ~token)
      in
      `Promise expressions

let register_adapter instance extension ~command =
  ExtensionContext.subscribe extension
    ~disposable:(Debug.registerDebugConfigurationProvider
                   ~debugType:"superbol-gdb"
                   ~provider:(GdbConfigurationProvider.create ()) ());
  ExtensionContext.subscribe extension
    ~disposable:(Debug.registerDebugAdapterDescriptorFactory
                   ~debugType:"superbol-gdb"
                   ~factory:(GdbAdapterDescriptorFactory.create command) ());
  ExtensionContext.subscribe extension
    ~disposable:(Languages.registerEvaluatableExpressionProvider
                   ~selector:(`String "cobol")
                   ~provider:(EvaluatableExpressionProvider.create
                                ~provideEvaluatableExpression:
                                  (provide_evaluatable_expression instance)))

let register instance =
  let extension = Superbol_instance.context instance in
  let superbol_exe_prefix = Superbol_instance.superbol_exe_prefix instance in
  Option.iter (fun command -> register_adapter instance extension ~command)
    (dap_command ~superbol_exe_prefix extension)
