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

(* Messages of a client session, sent to that client as output events *)

(* [send session origin output] shows [output] in the debug console, prefixed
   with its [prefix] *)
let send (session : Session.t) prefix output =
  Lwt.async (fun () ->
      Debug_rpc.send_event session.client (module Debug_protocol.Output_event)
        (Debug_protocol.Output_event.Payload.make ~category:Console
           ~output:(Printf.sprintf "%s%s\n" prefix output) ()))

let debug (session : Session.t) msgf =
  if session.show_debug_logs then
    msgf (Format.kasprintf (send session "[DAP server] "))

let warn session msgf =
  msgf (Format.kasprintf (send session "[DAP server] warning: "))

(* Loggers sending warnings to the client, and the other messages only if
   the session shows debug logs *)

let gdb_logger (session : Session.t) : Gdb_lwt.Log.t =
  let log kind msgf =
    match kind with
    | Gdb_lwt.Log.Warning ->
        msgf (Format.kasprintf (send session "[GDB interface] warning: "))
    | Debug when session.show_debug_logs ->
        msgf (Format.kasprintf (send session "[GDB interface] "))
    | Gdb_input when session.show_debug_logs ->
        msgf (Format.kasprintf (send session ""))
    | Gdb_output when session.show_debug_logs ->
        msgf (Format.kasprintf (send session ""))
    | Gdb_input | Gdb_output | Debug -> ()
  in
  { log }

let cobol_logger (session : Session.t) : Cobol_debugger.Log.t =
  let log kind msgf =
    match kind with
    | Cobol_debugger.Log.Warning ->
        msgf (Format.kasprintf (send session "[COBOL debug] warning: "))
    | Debug when session.show_debug_logs ->
        msgf (Format.kasprintf (send session "[COBOL debug] "))
    | Debug -> ()
  in
  { log }

(* Messages of the server, and of [Debug_rpc], written on stderr *)

let src = Logs.Src.create ~doc:"DAP server" "DAP"

let server_info msgf = Logs.info ~src msgf
let server_warn msgf = Logs.warn ~src msgf
let server_err msgf = Logs.err ~src msgf

(* Reporter *)

let app_style = `Cyan
let err_style = `Red
let warn_style = `Yellow
let info_style = `Blue
let debug_style = `Green

let pp_brackets pp_v ppf v =
  Fmt.char ppf '[';
  pp_v ppf v;
  Fmt.char ppf ']'

let pp_h ppf style h =
  Fmt.char ppf '[';
  Fmt.(styled style string) ppf h;
  Fmt.char ppf ']';
  Fmt.char ppf ' '

let pp_header ppf (l, h) =
  match l with
  | Logs.App ->
      begin match h with
        | None -> ()
        | Some h ->
            pp_brackets Fmt.(styled app_style string) ppf h;
            Fmt.char ppf ' '
      end
  | Logs.Error ->
      pp_h ppf err_style (match h with None -> "ERROR" | Some h -> h)
  | Logs.Warning ->
      pp_h ppf warn_style (match h with None -> "WARNING" | Some h -> h)
  | Logs.Info ->
      pp_h ppf info_style (match h with None -> "INFO" | Some h -> h)
  | Logs.Debug ->
      pp_h ppf debug_style (match h with None -> "DEBUG" | Some h -> h)

let add_colors fd oc =
  if Unix.isatty fd then Fmt_tty.setup ~style_renderer:`Ansi_tty oc
  else Format.formatter_of_out_channel oc

let server_reporter () =
  let stdout = add_colors Unix.stdout stdout in
  let stderr = add_colors Unix.stderr stderr in
  let buf_fmt ~like =
    let b = Buffer.create 512 in
    let ppf = Fmt.with_buffer ~like b in
    ( ppf,
      fun () ->
        let m = Buffer.contents b in
        Buffer.reset b;
        m )
  in
  let app, app_flush = buf_fmt ~like:stdout in
  let dst, dst_flush = buf_fmt ~like:stderr in
  let reporter = Logs_fmt.reporter ~pp_header ~app ~dst () in
  let report src level ~over k msgf =
    let k () =
      let write () =
        match level with
        | Logs.App -> Lwt_io.write Lwt_io.stdout (app_flush ())
        | _ -> Lwt_io.write Lwt_io.stderr (dst_flush ())
      in
      let unblock () =
        over ();
        Lwt.return_unit
      in
      Lwt.finalize write unblock |> Lwt.ignore_result;
      k ()
    in
    reporter.Logs.report src level ~over:(fun () -> ()) k msgf
  in
  { Logs.report }
