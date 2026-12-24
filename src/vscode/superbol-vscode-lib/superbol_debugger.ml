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
    val showDebugLogs : t -> bool or_undefined [@@js.get]
    val displayVariableAttributes : t -> bool or_undefined [@@js.get]
    val terminal : t -> Ojs.t or_undefined [@@js.get]
    val gdbPath : t -> string or_undefined [@@js.get]
    val useCobcrun : t -> bool or_undefined [@@js.get]
    val cobcrunPath : t -> string or_undefined [@@js.get]
    val entryPoint : t -> string or_undefined [@@js.get]
    val sourceDirs : t -> string maybe_list [@@js.get]
    val cobolModules : t -> string maybe_list [@@js.get]
    (* Set by VS Code before resolveDebugConfiguration, even without
       launch.json: run without debugging (Ctrl+F5) *)
    val noDebug : t -> bool or_undefined [@@js.get]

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
    val set_showDebugLogs : t -> bool or_undefined -> unit [@@js.set]
    val set_displayVariableAttributes : t -> bool or_undefined -> unit [@@js.set]
    val set_terminal : t -> Ojs.t or_undefined -> unit [@@js.set]
    val set_gdbPath : t -> string or_undefined -> unit [@@js.set]
    val set_useCobcrun : t -> bool or_undefined -> unit [@@js.set]
    val set_cobcrunPath : t -> string or_undefined -> unit [@@js.set]
    val set_entryPoint : t -> string or_undefined -> unit [@@js.set]
    val set_sourceDirs : t -> string maybe_list -> unit [@@js.set]
    val set_cobolModules : t -> string maybe_list -> unit [@@js.set]

    val create :
      name:string -> type_:string -> request:string -> ?noDebug:bool
      -> ?preLaunchTask:string -> ?gdbServerAddress:string
      -> ?program:string -> ?args:string list -> ?cwd:string
      -> ?env:string Interop.Dict.t -> ?showDebugLogs:bool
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

(* [path_setting name] is the path given by the setting [superbol.name],
   with a leading [~/] replaced by [${userHome}/]: VS Code substitutes this
   variable in debug configurations, but nothing expands [~] for the
   programs that the DAP server runs *)
let path_setting name =
  let path = Superbol_config.string name in
  if String.starts_with ~prefix:"~/" path
  then "${userHome}" ^ String.sub path 1 (String.length path - 1)
  else path

module GdbConfigurationProvider = struct

  (* No configurations besides the initialConfigurations of package.json,
     with which VS Code creates a launch.json (an empty list, as VS Code
     fails if None is returned) *)
  let provideDebugConfigurations ~folder:_ ?token:_ () :
    DebugConfiguration.t list ProviderResult.t =
    `Value (Some [])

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
      if type_ config = None then begin
        set_name config "SuperBOL: default debug";
        set_type config "superbol";
        set_request config "launch";
        set_preLaunchTask config
          (Some (if noDebug config = Some true then "SuperBOL: build module"
                 else "SuperBOL: build module (debug)"));
        set_useCobcrun config (Some true)
      end;
      match name config, type_ config, request config with
      | None, _, _ ->
          error "The debug configuration has no \"name\""
      | _, type_, _ when type_ <> Some "superbol" ->
          error "The \"type\" of the debug configuration must be \"superbol\""
      | _, _, request when request <> Some "launch" && request <> Some "attach" ->
          error "The \"request\" of the debug configuration must be \"launch\" \
                 or \"attach\""
      | _ ->
          if showDebugLogs config = None then
            set_showDebugLogs config (Some false);
          if gdbPath config = None then
            set_gdbPath config
              (Some (path_setting "debugger.gdbPath"));
          if displayVariableAttributes config = None then
            set_displayVariableAttributes config
              (Some (Superbol_config.bool "debugger.displayVariableAttributes"));
          if request config = Some "attach" then
            Promise.return (Some config)
          else begin
            if cobcrunPath config = None then
              set_cobcrunPath config
                (Some (path_setting "debugger.cobcrunPath"));
            (* Without debugging, the program runs in a terminal by default *)
            if noDebug config = Some true && terminal config = None then
              set_terminal config (Some (Ojs.bool_to_js true));
            let libcobpath = path_setting "debugger.libcobPath" in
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
                   ~debugType:"superbol"
                   ~provider:(GdbConfigurationProvider.create ()) ());
  ExtensionContext.subscribe extension
    ~disposable:(Debug.registerDebugAdapterDescriptorFactory
                   ~debugType:"superbol"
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
