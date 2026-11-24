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

(** Registers the [superbol-gdb] debugger, which runs the DAP server of the
    superbol executable (e.g, [superbol-free dap]).  Does nothing when that
    executable is the JS one, as it has no DAP server. *)
val register
  : superbol_exe_prefix:string
  -> Vscode.ExtensionContext.t
  -> unit
