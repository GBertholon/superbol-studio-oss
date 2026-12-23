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

(** Debug configurations, with and without [launch.json], started with F5
    ([workbench.action.debug.start]) or Ctrl+F5 ([workbench.action.debug.run])
    from the active editor. *)

open Harness
open Promise.Result.Syntax
open Project

let hello = [ "hello.cbl", marker_program () ]

let launch_json configs = Printf.sprintf {|{ "version": "0.2.0", "configurations": [ %s ] }|}
    (String.concat ", " configs)

(** The "SuperBOL: debug current file as a module" snippet of [package.json]. *)
let snippet = {|{ "name": "SuperBOL: debug current file as a module", "type": "superbol-gdb",
                 "request": "launch", "preLaunchTask": "SuperBOL: build module (debug)",
                 "useCobcrun": true, "terminal": true }|}

let minimal = {|{ "name": "minimal", "type": "superbol-gdb", "request": "launch" }|}

(** A configuration that debugs the active file as a module in [terminal]. *)
let in_terminal terminal = Printf.sprintf
    {|{ "name": "in terminal", "type": "superbol-gdb", "request": "launch",
        "preLaunchTask": "SuperBOL: build module (debug)", "useCobcrun": true,
        "terminal": %s }|} terminal

(** Opens [file] with a breakpoint on [line], and presses F5. *)
let f5_at ?(file = "hello.cbl") ?(line = display_line) ctx : stop res =
  let* () = open_file ctx file in
  add_breakpoints ctx [ bp file line ];
  let* s = f5_stop () in
  let+ () = expect_stop_at file line s in
  s

let check_output ~sub =
  check (contains ~sub (program_output ())) "program output: %S" (program_output ())

(** Checks that the program wrote [text] to [marker], waiting at most
    [timeout] for that file to be created: give a short one when the program
    has already terminated. *)
let check_marker ?(marker = "hello.out") ?(text = "HELLO") ?timeout ctx =
  with_context begin
    let* contents = file_contents ?timeout ctx marker in
    check (contains ~sub:text contents) "%s contains %S" marker contents
  end

(** Checks that F5 stops at a breakpoint, and that the program then runs to
    its end in a terminal of VS Code: its output is not in the debug
    console. *)
let check_runs_in_a_terminal ctx =
  let* _ = f5_at ctx in
  let* () = to_end "continue" in
  let* () = check_marker ctx in
  let* () =
    check (Vscode.Window.terminals () <> []) "%s" (describe_terminals ())
  in
  let output = program_output () in
  check (not (contains ~sub:"HELLO" output)) "program output: %S" output

let args_program = [ "args.cbl", {|       IDENTIFICATION DIVISION.
       PROGRAM-ID. args.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 ARGS  PIC X(40).
       01 GREET PIC X(20).
       PROCEDURE DIVISION.
           ACCEPT ARGS FROM COMMAND-LINE.
           ACCEPT GREET FROM ENVIRONMENT "GREETING".
           DISPLAY "ARGS=" FUNCTION TRIM (ARGS) ";"
                   "GREETING=" FUNCTION TRIM (GREET) ";".
           STOP RUN.
|} ]

let calls = [
  "caller.cbl", {|       IDENTIFICATION DIVISION.
       PROGRAM-ID. caller.
       PROCEDURE DIVISION.
           CALL "callee".
           DISPLAY "BACK IN CALLER".
           STOP RUN.
|};
  "callee.cbl", {|       IDENTIFICATION DIVISION.
       PROGRAM-ID. callee.
       PROCEDURE DIVISION.
           DISPLAY "IN CALLEE".
           GOBACK.
|} ]

(** Builds callee.cbl with the default task, then opens caller.cbl. *)
let build_callee ctx =
  let* () = open_file ctx "callee.cbl" in
  let* r = run_task "SuperBOL: build module (debug)" in
  let* () = check_exit r in
  open_file ctx "caller.cbl"

let suite = { suite = "Debug configurations"; tests = [

    (* Without launch.json *)

    expected_with "F5 builds the active file as a module and stops at its breakpoints"
      (in_project hello) (fun ctx ->
          let* _ = f5_at ctx in
          let* r = prelaunch_task () in
          let* () = check (task_label r = "SuperBOL: build module (debug)") "%s" (describe_run r) in
          let* () = to_end "continue" in
          check_output ~sub:"HELLO");

    expected_with "F5 fills in the default debug configuration" (in_project hello) (fun ctx ->
        let* _ = f5_at ctx in
        let* config = session_config () in
        let v = config_value config in
        check (v "preLaunchTask" = {|"SuperBOL: build module (debug)"|}
               && v "useCobcrun" = "true"
               && v "program" = {|"hello"|})
          "preLaunchTask: %s, useCobcrun: %s, program: %s"
          (v "preLaunchTask") (v "useCobcrun") (v "program"));

    expected_with "Ctrl+F5 builds without debug information and runs the program"
      (in_project hello) (fun ctx ->
          let* () = open_file ctx "hello.cbl" in
          debug_run ();
          let* () = check_marker ctx in
          let* r = prelaunch_task () in
          let* () =
            check (task_label r = "SuperBOL: build module" && not (has_arg "-g" r))
              "%s" (describe_run r)
          in
          (* By default, it runs in the integrated terminal *)
          let* () =
            check (Vscode.Window.terminals () <> []) "%s" (describe_terminals ())
          in
          let output = program_output () in
          check (not (contains ~sub:"HELLO" output)) "program output: %S" output);

    expected_with "F5 rebuilds the program after it changed" (in_project hello) (fun ctx ->
        let* () = open_file ctx "hello.cbl" in
        let* () = f5_end () in
        let* () = check_output ~sub:"HELLO" in
        let* () = stop_debugging () |> Promise.map Result.ok in
        write_file ctx.dir ("hello.cbl", marker_program ~text:"CHANGED" ());
        let* () = f5_end () in
        check_output ~sub:"CHANGED");

    expected_with "F5 does not start debugging when the build fails"
      (in_project [ "broken.cbl", broken_program ]) (fun ctx ->
          let* () = open_file ctx "broken.cbl" in
          debug_start ();
          let* r = task_after ~before:0 "the build" in
          let* () = check_failed r in
          let* started =
            Promise.map Result.ok
              (wait_for ~timeout:500 ~recheck_on:[ sessions_changes ] (fun () ->
                   !started_sessions <> []))
          in
          check (not started) "a debug session started");

    expected_with "F5 debugs a program whose PROGRAM-ID differs from the file name"
      (in_project [ "main-prog.cbl", marker_program ~id:"MAINPROG" () ]) (fun ctx ->
          let* _ = f5_at ctx ~file:"main-prog.cbl" in
          ok ());

    expected_with "a program can CALL a module built beforehand" (in_project calls) (fun ctx ->
        let* () = build_callee ctx in
        let* () = f5_end () in
        check_output ~sub:"IN CALLEE");

    expected_with "breakpoints in a CALLed module are hit" (in_project calls) (fun ctx ->
        let* () = build_callee ctx in
        add_breakpoints ctx [ bp "callee.cbl" 4 ];
        let* s = f5_stop () in
        expect_stop_at "callee.cbl" 4 s);

    expected_with "F5 on a file in a sub-directory" (in_project [ "src/hello.cbl", marker_program () ])
      (fun ctx -> let* _ = f5_at ctx ~file:"src/hello.cbl" in ok ());

    expected_with "F5 on a file whose name contains a space"
      (in_project [ "my prog.cbl", marker_program ~id:"myprog" () ])
      (fun ctx -> let* _ = f5_at ctx ~file:"my prog.cbl" in ok ());

    (* With launch.json *)

    expected_with "the launch configuration snippet builds and debugs the active file"
      (in_project hello ~launch:(launch_json [ snippet ])) (fun ctx ->
          let* _ = f5_at ctx in
          ok ());

    (* The integrated terminal has no tty for the program on Windows *)
    unix_only (expected_with "\"terminal\": \"integrated\" runs the program in the integrated terminal"
      (in_project hello ~launch:(launch_json [ in_terminal {|"integrated"|} ]))
      check_runs_in_a_terminal);

    expected_with "a launch configuration with only a type and a request debugs the active file"
      (in_project hello ~launch:(launch_json [ minimal ])) (fun ctx ->
          (* Such a configuration builds nothing: build the program beforehand *)
          let* () = open_file ctx "hello.cbl" in
          let* r = run_task "SuperBOL: build module (debug)" in
          let* () = check_exit r in
          let* _ = f5_at ctx in
          ok ());

    expected_with "a launch configuration can build and debug an executable"
      (in_project hello ~launch:(launch_json [
           {|{ "name": "exe", "type": "superbol-gdb", "request": "launch",
             "preLaunchTask": "SuperBOL: build executable (debug)",
             "useCobcrun": false }|} ])) (fun ctx ->
          let* _ = f5_at ctx in
          check_exists ctx (executable_file "hello"));

    expected_with "an executable is debugged without cobcrun when useCobcrun is not given"
      (in_project hello ~launch:(launch_json [
           {|{ "name": "exe", "type": "superbol-gdb", "request": "launch",
             "preLaunchTask": "SuperBOL: build executable (debug)" }|} ])) (fun ctx ->
          let* _ = f5_at ctx in
          ok ());

    expected_with "arguments are passed to the program"
      (in_project args_program ~launch:(launch_json [
           {|{ "name": "args", "type": "superbol-gdb", "request": "launch",
             "preLaunchTask": "SuperBOL: build module (debug)",
             "args": [ "one", "two" ] }|} ])) (fun ctx ->
          let* () = open_file ctx "args.cbl" in
          let* () = f5_end () in
          check_output ~sub:"ARGS=one two;");

    expected_with "environment variables are passed to the program"
      (in_project args_program ~launch:(launch_json [
           {|{ "name": "env", "type": "superbol-gdb", "request": "launch",
             "preLaunchTask": "SuperBOL: build module (debug)",
             "env": { "GREETING": "bonjour" } }|} ])) (fun ctx ->
          let* () = open_file ctx "args.cbl" in
          let* () = f5_end () in
          check_output ~sub:"GREETING=bonjour;");

    expected_with "the program runs in a configured working directory"
      (in_project (("run/README", "the program runs here\n") :: hello) ~launch:(launch_json [
           {|{ "name": "cwd", "type": "superbol-gdb", "request": "launch",
             "preLaunchTask": "SuperBOL: build module (debug)",
             "cwd": "${workspaceFolder}/run" }|} ])) (fun ctx ->
          let* () = open_file ctx "hello.cbl" in
          let* () = f5_end () in
          (* The session has ended: the file is there, or will never be. *)
          check_marker ctx ~marker:"run/hello.out" ~timeout:3_000);

    expected_with "Ctrl+F5 with a launch configuration runs the program"
      (in_project hello ~launch:(launch_json [ snippet ])) (fun ctx ->
          let* () = open_file ctx "hello.cbl" in
          debug_run ();
          check_marker ctx);

    expected_with "Ctrl+F5 with \"terminal\": false shows the outputs in the debug console"
      (in_project hello ~launch:(launch_json [ in_terminal "false" ])) (fun ctx ->
          let* () = open_file ctx "hello.cbl" in
          debug_run ();
          let* () = check_marker ctx in
          (* The session ends with the program *)
          let* () = terminated () in
          check_output ~sub:"HELLO");

    expected_with "a launch configuration with a fixed program debugs that program"
      (in_project (("other.cbl", marker_program ~id:"other" ~marker:"other.out" ()) :: hello)
         ~launch:(launch_json [
             {|{ "name": "hello", "type": "superbol-gdb", "request": "launch",
               "program": "hello" }|} ])) (fun ctx ->
          (* With a program, F5 builds nothing: build it beforehand *)
          let* () = open_file ctx "hello.cbl" in
          let* r = run_task "SuperBOL: build module (debug)" in
          let* () = check_exit r in
          let* () = open_file ctx "other.cbl" in
          add_breakpoints ctx [ bp "hello.cbl" display_line ];
          let* s = f5_stop () in
          expect_stop_at "hello.cbl" display_line s);

    expected_with "F5 without a build task nor a built program reports the missing program"
      (in_project hello ~launch:(launch_json [ minimal ])) (fun ctx ->
          let* () = open_file ctx "hello.cbl" in
          debug_start ();
          let* reported = failed_request "launch" in
          let expected =
            "Cannot find an executable or a module for program 'hello'"
          in
          match reported with
          | Some (e : Debug_protocol.Message.t) ->
              check (e.id = 103 && e.format = expected) "error %d: %S" e.id e.format
          | None -> check false "the launch was rejected without any error");
  ] }
