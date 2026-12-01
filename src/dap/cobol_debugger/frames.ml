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

open Gdb_lwt.Types
open Types

(* COBOL location of a GDB frame, or its C location if not in a COBOL
   program *)
let cobol_frame (ctx : Context.t) { level; func; from; file; line } =
  let function_ =
    match (func, from) with
    | Some func, _ -> func
    | None, Some from -> from
    | _ -> ""
  in
  let file, line, line_contents =
    match (file, line) with
    | Some file, Some line ->
        begin match Source_map.get_line_cobol ctx.map file line with
          | Some sline -> (sline.cob_file, sline.cob_line, sline.cobol_line)
          | None -> (file, line, "")
        end
    | _ -> ("(unknown)", 0, "")
  in
  Stack.{ level; function_; file; line; line_contents }
