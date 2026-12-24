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

(** Overrides of {!Debug_protocol} for the SuperBOL debug adapter: the launch
    and attach requests, with their arguments completed by the
    implementation-specific part (i.e. the launch.json configuration of the
    VS Code extension).  Meant to be opened after [Debug_protocol]. *)

(** Messages of the errors sent to the client *)
module Message = struct
  include Debug_protocol.Message

  (** Kinds of errors, each with its own message identifier *)
  type kind =
    | Invalid_configuration  (** Invalid launch or attach arguments *)
    | Missing_attach_target  (** An attach request without a process *)
    | Invalid_working_dir  (** The requested working directory does not exist *)
    | Program_not_found  (** No executable nor module for the program *)
    | Gdb_error  (** Error reported by GDB *)
    | Not_started  (** A request that needs a launched debugger before launch *)
    | Gdb_start_error  (** GDB exited while setting up the session *)
    | Variable_not_settable  (** A variable cannot be changed *)

  let make ~kind =
    let id =
      match kind with
      | Invalid_configuration -> 100
      | Missing_attach_target -> 101
      | Invalid_working_dir -> 102
      | Program_not_found -> 103
      | Gdb_error -> 200
      | Not_started -> 201
      | Gdb_start_error -> 202
      | Variable_not_settable -> 301
    in
    make ~id ~show_user:true
end

(** [raise_error ~kind fmt] raises the error message [fmt], of kind [kind], to be
    sent to the client as the response to the current request *)
let raise_error ~kind fmt =
  Format.kasprintf
    (fun format ->
       raise (Debug_rpc.Error_with_message (Message.make ~kind ~format ())))
    fmt

(* [camel_case "use_cobcrun" = "useCobcrun"]; leading underscores are kept
   ([camel_case "__restart" = "__restart"]). *)
let camel_case name =
  let n = String.length name in
  let rec skip_underscores i =
    if i < n && name.[i] = '_' then skip_underscores (i + 1) else i
  in
  let i = skip_underscores 0 in
  match String.split_on_char '_' (String.sub name i (n - i)) with
  | [] -> name
  | first :: rest ->
      String.sub name 0 i ^ first
      ^ String.concat "" (List.map String.capitalize_ascii rest)

(* [Debug_rpc] decodes request arguments with [Result.get_ok], so a decoding
   error would only reach the client as an uninformative [Invalid_argument].
   Report the offending JSON key instead.

   ppx_deriving_yojson errors are paths ending with the OCaml field name
   (e.g. ["M.t.use_cobcrun"]).  The JSON key is derived from it by
   [camel_case], which relies on the convention followed by the argument
   records below: the [@key] of a field is always the camel case of its
   name. *)
let decode_or_fail of_yojson json =
  match of_yojson json with
  | Ok _ as ok -> ok
  | Error path ->
      let field =
        match String.rindex_opt path '.' with
        | None -> path
        | Some i -> String.sub path (i + 1) (String.length path - i - 1)
      in
      let key = camel_case field in
      let problem =
        match json with
        | `Assoc fields when not (List.mem_assoc key fields) ->
            Printf.sprintf "missing key \"%s\"" key
        | `Assoc _ -> Printf.sprintf "invalid value for key \"%s\"" key
        | _ -> "expected a JSON object"
      in
      let format = "Invalid debug configuration: " ^ problem in
      let msg =
        Message.make ~kind:Invalid_configuration ~format ()
      in
      raise (Debug_rpc.Error_with_message msg)

(* The decoders below report errors with the name of the field they decode,
   as expected by [decode_or_fail]. *)

(* Environment variables, given as a JSON object. *)
module Env = struct
  type t = (string * string) list

  let of_yojson json =
    let open Yojson.Safe.Util in
    try Ok (List.map (fun (name, value) -> name, to_string value)
              (to_assoc json))
    with Type_error _ -> Error "env"

  let to_yojson env =
    `Assoc (List.map (fun (name, value) -> name, `String value) env)

  let pp ppf env = Yojson.Safe.pretty_print ppf (to_yojson env)

  (* [full env] is the environment of the server, with the variables of
     [env] replaced or added, for [Lwt_process] (which replaces the whole
     environment) *)
  let full env =
    let add_binding map binding =
      let name, value = EzString.cut_at binding '=' in
      EzCompat.StringMap.add name value map
    in
    let inherited =
      Array.fold_left add_binding EzCompat.StringMap.empty (Unix.environment ())
    in
    let merged =
      EzCompat.StringMap.union
        (fun _name _inherited value -> Some value)
        inherited (EzCompat.StringMap.of_list env)
    in
    Array.of_seq
      (Seq.map (fun (name, value) -> name ^ "=" ^ value)
         (EzCompat.StringMap.to_seq merged))
end

(* Either a boolean, or the name of the terminal to run the program in. *)
module Terminal_option = struct
  (* Terminal where the debugged program runs. *)
  type t =
    | No_terminal
    (* The integrated terminal, or else the external one *)
    | Default_terminal
    | Integrated
    | External
    (* Only on Unix: *)
    | Xterm
    | Gnome_terminal
    | Xfce4_terminal
    | Konsole

  let of_yojson = function
    | `Bool false -> Ok No_terminal
    | `Bool true -> Ok Default_terminal
    | `String "integrated" -> Ok Integrated
    | `String "external" -> Ok External
    | `String "xterm" -> Ok Xterm
    | `String "gnome-terminal" -> Ok Gnome_terminal
    | `String "xfce4-terminal" -> Ok Xfce4_terminal
    | `String "konsole" -> Ok Konsole
    | _ -> Error "terminal"

  let to_yojson = function
    | No_terminal -> `Bool false
    | Default_terminal -> `Bool true
    | Integrated -> `String "integrated"
    | External -> `String "external"
    | Xterm -> `String "xterm"
    | Gnome_terminal -> `String "gnome-terminal"
    | Xfce4_terminal -> `String "xfce4-terminal"
    | Konsole -> `String "konsole"

  let pp ppf terminal = Yojson.Safe.pretty_print ppf (to_yojson terminal)
end

module Launch_command = struct
  include Debug_protocol.Launch_command

  module Arguments = struct
    type t = {
      no_debug : bool; [@key "noDebug"] [@default false]
      __restart : Debug_protocol.Any.t option; [@default None] [@opaque]

      program : string;
      args : string list; [@default []]
      (* Working directory of the program, if not the one of the server *)
      cwd : string option; [@default None]
      env : Env.t; [@default []]
      terminal : Terminal_option.t; [@default No_terminal]

      show_debug_logs : bool; [@key "showDebugLogs"] [@default false]
      display_variable_attributes : bool;
      [@key "displayVariableAttributes"] [@default false]
      gdb_path : string; [@key "gdbPath"] [@default "gdb"]

      (* If useCobcrun is absent, guess its value:
         use the executable without cobcrun if it exists,
         else use cobcrun on the target module *)
      use_cobcrun : bool option; [@key "useCobcrun"] [@default None]
      cobcrun_path : string; [@key "cobcrunPath"] [@default "cobcrun"]
      (* Entry point (PROGRAM-ID or ENTRY) of the module called by cobcrun,
         if not the one named after the module file *)
      entry_point : string option; [@key "entryPoint"] [@default None]

      source_dirs : string list; [@key "sourceDirs"] [@default []]
      cobol_modules : string list; [@key "cobolModules"] [@default []]
    }
    [@@deriving yojson { strict = false }, show]

    let of_yojson = decode_or_fail of_yojson
  end
end

module Attach_command = struct
  include Debug_protocol.Attach_command

  module Arguments = struct
    type t = {
      __restart : Debug_protocol.Any.t option; [@default None] [@opaque]
      pid : int option; [@default None]
      gdb_server_address : string option; [@key "gdbServerAddress"] [@default None]

      show_debug_logs : bool; [@key "showDebugLogs"] [@default false]
      display_variable_attributes : bool;
      [@key "displayVariableAttributes"] [@default false]
      gdb_path : string; [@key "gdbPath"] [@default "gdb"]

      source_dirs : string list; [@key "sourceDirs"] [@default []]
      cobol_modules : string list; [@key "cobolModules"] [@default []]
    }
    [@@deriving yojson { strict = false }, show]

    let of_yojson = decode_or_fail of_yojson
  end
end
