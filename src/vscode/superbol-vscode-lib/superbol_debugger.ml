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
module SuperBOLConsts = struct
  let taskSource = "SuperBOL"
  let buildTaskName = "build executable (debug)"
  let moduleBuildTaskName = "build module (debug)"
end

(* Labels of the executable and module debug build tasks, if they exist. *)
let findSuperBOLBuildTasks () =
  let find tasks name =
    let is_task t =
      Task.source t = SuperBOLConsts.taskSource && Task.name t = name in
    if List.exists is_task tasks
    then Some (Printf.sprintf "%s: %s" SuperBOLConsts.taskSource name)
    else None
  in
  let filter = TaskFilter.create ~type_:Superbol_tasks.type_ () in
  Tasks.fetchTasks ~filter () |>
  Promise.then_ ~fulfilled:(fun tasks ->
      Promise.resolve (find tasks SuperBOLConsts.buildTaskName,
                       find tasks SuperBOLConsts.moduleBuildTaskName))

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
    val target : t -> string or_undefined [@@js.get]
    val arguments : t -> string or_undefined [@@js.get]
    val cwd : t -> string or_undefined [@@js.get]
    val group : t -> string maybe_list [@@js.get]
    val env : t -> string Interop.Dict.t [@@js.get]
    val verbose : t -> bool or_undefined [@@js.get]
    val terminal : t -> Ojs.t or_undefined [@@js.get]
    val useCobcrun : t -> bool or_undefined [@@js.get]
    val cobcrunPath : t -> string or_undefined [@@js.get]
    val sourceDirs : t -> string maybe_list [@@js.get]

    val set_name: t -> string -> unit [@@js.set]
    val set_type: t -> string -> unit [@@js.set]
    val set_request: t -> string -> unit [@@js.set]
    val set_preLaunchTask: t -> string or_undefined -> unit [@@js.set]
    val set_pid : t -> int or_undefined -> unit [@@js.set]
    val set_gdbServerAddress : t -> string or_undefined -> unit [@@js.set]
    val set_target : t -> string or_undefined -> unit [@@js.set]
    val set_arguments : t -> string or_undefined -> unit [@@js.set]
    val set_cwd : t -> string or_undefined -> unit [@@js.set]
    val set_group : t -> string maybe_list -> unit [@@js.set]
    val set_env : t -> string Interop.Dict.t -> unit [@@js.set]
    val set_verbose : t -> bool or_undefined -> unit [@@js.set]
    val set_terminal : t -> Ojs.t or_undefined -> unit [@@js.set]
    val set_useCobcrun : t -> bool or_undefined -> unit [@@js.set]
    val set_cobcrunPath : t -> string or_undefined -> unit [@@js.set]
    val set_sourceDirs : t -> string maybe_list -> unit [@@js.set]

    val create :
      name:string -> type_:string -> request:string
      -> ?preLaunchTask:string -> ?gdbServerAddress:string
      -> ?target:string -> ?arguments:string -> ?cwd:string
      -> ?group:string list -> ?env:string Interop.Dict.t -> ?verbose:bool
      -> ?terminal:bool -> ?useCobcrun:bool -> ?cobcrunPath:string
      -> ?sourceDirs:string list -> unit -> t [@@js.builder]]
end

module GdbConfigurationProvider = struct

  let wrapPromise p = `Promise p

  (* This function is called only when creating a new launch.json.
     It is not called when adding configurations to launch.json:
     in this case, only snippets from package.json are used.
     Ideally, the code here should match the snippets in package.json. *)
  let provideDebugConfigurations ~folder:_ ?token:_ () :
    DebugConfiguration.t list ProviderResult.t =
    findSuperBOLBuildTasks () |>
    Promise.then_ ~fulfilled:(fun (buildTask, moduleBuildTask) ->
        let launchConfig = GdbDebugConfiguration.create
            ~name:"SuperBOL: debug (launch)"
            ~type_:"superbol-gdb"
            ~request:"launch"
            ?preLaunchTask:buildTask
            ~target:"${file}"
            ~arguments:""
            ~cwd:"${workspaceFolder}"
            ~terminal:true ()
        in
        let launchModuleConfig = GdbDebugConfiguration.create
            ~name:"SuperBOL: debug (launch module)"
            ~type_:"superbol-gdb"
            ~request:"launch"
            ?preLaunchTask:moduleBuildTask
            ~target:"${file}"
            ~arguments:""
            ~cwd:"${workspaceFolder}"
            ~terminal:true
            ~useCobcrun:true ()
        in
        let attachLocalConfig = GdbDebugConfiguration.create
            ~name:"SuperBOL: debug (attach local)"
            ~type_:"superbol-gdb"
            ~request:"attach"
            ~target:"${file}"
            ~cwd: "${workspaceFolder}" ()
        in
        let attachLocalModuleConfig = GdbDebugConfiguration.create
            ~name:"SuperBOL: debug (attach local module)"
            ~type_:"superbol-gdb"
            ~request:"attach"
            ~target:"${file}"
            ~cwd: "${workspaceFolder}"
            ~useCobcrun:true ()
        in
        let attachRemoteConfig = GdbDebugConfiguration.create
            ~name:"SuperBOL: debug (attach remote)"
            ~type_:"superbol-gdb"
            ~request:"attach"
            ~gdbServerAddress:"host:port"
            ~target:"${file}"
            ~cwd: "${workspaceFolder}" ()
        in
        let attachRemoteModuleConfig = GdbDebugConfiguration.create
            ~name:"SuperBOL: debug (attach remote module)"
            ~type_:"superbol-gdb"
            ~request:"attach"
            ~gdbServerAddress:"host:port"
            ~target:"${file}"
            ~cwd: "${workspaceFolder}"
            ~useCobcrun:true ()
        in
        Promise.return
          (Some [launchConfig; launchModuleConfig;
                 attachLocalConfig; attachLocalModuleConfig;
                 attachRemoteConfig; attachRemoteModuleConfig])) |>
    wrapPromise

  (* This function is called when lauching/attaching a program.
     The input config is populated with whatever task has been
     selected by the user (from his launch.json file), or has
     all its fields undefined if no launch.json file is present.
     IMPORTANT: this should replace any "None" with suitable defaults
     (except for preLaunchTask, pid, gdbServerAddress and cwd), as this
     makes GdbLaunchArguments and GdbAttachArguments easier to
     define and use *)
  let resolveDebugConfiguration
      ~folder:_workspaceFolder ~debugConfiguration:config ?token:_ () :
    DebugConfiguration.t ProviderResult.t =
    findSuperBOLBuildTasks () |>
    Promise.then_ ~fulfilled:(fun (_buildTask, moduleBuildTask) ->
        begin
          let open GdbDebugConfiguration in
          let noLaunchJson =
            name config = None ||
            type_ config = None ||
            request config = None
          in
          if name config = None then
            set_name config "SuperBOL: default debug";
          if type_ config = None then
            set_type config "superbol-gdb";
          if request config = None then
            set_request config "launch";
          (* Default build tasks produce modules, so we run them with
             cobcrun. *)
          if preLaunchTask config = None && noLaunchJson &&
             moduleBuildTask <> None then begin
            set_preLaunchTask config moduleBuildTask;
            if useCobcrun config = None then
              set_useCobcrun config (Some true)
          end;
          if target config = None then
            set_target config (Some "${file}");
          if arguments config = None then
            set_arguments config (Some "");
          if verbose config = None then
            set_verbose config (Some (false));
          if terminal config = None then
            set_terminal config (Some (Ojs.bool_to_js false));
          if useCobcrun config = None then
            set_useCobcrun config (Some (false));
          if cobcrunPath config = None then
            set_cobcrunPath config
              (Some (Superbol_config.string "debugger.cobcrunPath"));
          let libcobpath = Superbol_config.string "debugger.libcobPath" in
          if libcobpath <> "" then
            begin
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
            end
        end;
        Promise.return (Some (config))) |>
    wrapPromise

  let resolveDebugConfigurationWithSubstitutedVariables
      ~folder:_workspaceFolder ~debugConfiguration:config ?token:_ () :
    DebugConfiguration.t ProviderResult.t =
    let open GdbDebugConfiguration in
    let open Promise.Syntax in
    match pid config with
    | Some pid when Ojs.type_of pid = "string" ->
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
    | Some _ -> `Value (Some config)
    | None
      when request config = Some "attach" && gdbServerAddress config = None ->
        let validateInput ~value =
          Promise.return
            (match int_of_string_opt value with
             | Some _ -> None
             | None -> Some "Invalid PID")
        in
        `Promise (
          let+ pid = Window.showInputBox ()
              ~options:(InputBoxOptions.create ()
                          ~prompt:"PID of the process to attach to"
                          ~validateInput) in
          let pid = Option.bind pid int_of_string_opt in
          Option.map (fun pid ->
              set_pid config (Some pid);
              config
            ) pid
        )
    | None -> `Value (Some config)

  let create () =
    DebugConfigurationProvider.create
      ~provideDebugConfigurations
      ~resolveDebugConfiguration
      ~resolveDebugConfigurationWithSubstitutedVariables

end

module GdbAdapterDescriptorFactory = struct

  let createDebugAdapterDescriptor command ~session:_ ~executable:_ :
    DebugAdapterDescriptor.t ProviderResult.t =
    let executable = DebugAdapterExecutable.make () ~command ~args:["dap"] in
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

let register_adapter extension ~command =
  let provider = GdbConfigurationProvider.create () in
  ExtensionContext.subscribe extension
    ~disposable:(Debug.registerDebugConfigurationProvider
                   ~debugType:"superbol-gdb" ~provider ());
  let factory = GdbAdapterDescriptorFactory.create command in
  (* TODO: the former TypeScript debugger extension also registered an
     evaluatable expression provider for COBOL (evaluation of the hovered
     data item while debugging). *)
  ExtensionContext.subscribe extension
    ~disposable:(Debug.registerDebugAdapterDescriptorFactory
                   ~debugType:"superbol-gdb" ~factory ())

let register ~superbol_exe_prefix extension =
  Option.iter (fun command -> register_adapter extension ~command)
    (dap_command ~superbol_exe_prefix extension)
