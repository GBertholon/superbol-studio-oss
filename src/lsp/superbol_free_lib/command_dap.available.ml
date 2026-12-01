(**************************************************************************)
(*                                                                        *)
(*                        SuperBOL OSS Studio                             *)
(*                                                                        *)
(*  Copyright (c) 2026 OCamlPro SAS                                       *)
(*                                                                        *)
(* All rights reserved.                                                   *)
(* This source code is licensed under the GNU Affero General Public       *)
(* License version 3 found in the LICENSE.md file in the root directory   *)
(* of this source tree.                                                   *)
(*                                                                        *)
(**************************************************************************)

(* Compiled only if the DAP server is available (i.e. not in JS builds) *)

open Ezcmd.V2
open EZCMD.TYPES

let cmd =
  let sockaddr = ref None in
  EZCMD.sub "dap"
    (fun () -> Superbol_debug_server.Server.run ?sockaddr:!sockaddr ())
    ~doc:"run DAP server"
    ~args:[
      ["socket"],
      Arg.String (fun path -> sockaddr := Some (Unix.ADDR_UNIX path)),
      EZCMD.info ~docv:"PATH"
        "Serve every client connecting to the Unix socket $(docv), instead \
         of a single client on the standard input and output.";
    ]
    ~man:[
      `S "DESCRIPTION";
      `Blocks [
        `P "Start a Debug Adapter Protocol server, to debug COBOL programs \
            with GDB."
      ];
    ]

let cmds = [ cmd ]
