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

let pp_sockaddr ppf sockaddr =
  match sockaddr with
  | Unix.ADDR_UNIX s -> Fmt.string ppf s
  | ADDR_INET (s, p) -> Fmt.pf ppf "%s:%d" (Unix.string_of_inet_addr s) p

let serve ~in_ ~out =
  let client = Debug_rpc.create ~in_ ~out () in
  let session = Session.create client in
  Command_handlers.setup session;
  Debug_rpc.start client

(* Serves every client connecting to [sockaddr], until SIGINT or SIGTERM. *)
let run_server sockaddr =
  Log.server_info (fun k -> k "listening on: %a" pp_sockaddr sockaddr);
  let%lwt server =
    Lwt_io.establish_server_with_client_address sockaddr
    @@ fun _sockaddr (in_, out) -> serve ~in_ ~out
  in
  let stopped, stop = Lwt.wait () in
  let on_signal _signum = Lwt.wakeup_later stop () in
  let _ = Lwt_unix.on_signal Sys.sigint on_signal in
  let _ = Lwt_unix.on_signal Sys.sigterm on_signal in
  let%lwt () = stopped in
  Log.server_info (fun k -> k "shutting down");
  Lwt_io.shutdown_server server

let run ?sockaddr () =
  Logs.set_reporter @@ Log.server_reporter ();
  Logs.set_level ~all:true (Some Logs.Debug);
  match sockaddr with
  | None -> Lwt_main.run @@ serve ~in_:Lwt_io.stdin ~out:Lwt_io.stdout
  | Some sockaddr -> Lwt_main.run @@ run_server sockaddr
