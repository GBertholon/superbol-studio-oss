This is a modified copy of

https://github.com/hackwaly/ocaml-dap.git

release 1.1.0, commit ca76090bf46b501213109b42ddb7d4cb323ab9e6

The libraries are named after their main module:
* `dap.types` -> `debug_protocol` (`src/debug_protocol`, with
  `scripts/gen_protocol.js` and `debugAdapterProtocol.json` next to the files
  they generate, `debug_protocol.ml` and `debug_protocol.mli`)
* `dap.rpc_lwt` -> `debug_rpc` (`src/debug_rpc`), with its tests in
  `debug_rpc_test/` (`src/debug_rpc_test`, run by `dune test`)

The generator needs node, with the `lodash` and `yargs` modules. From
`debug_protocol/`:

    node gen_protocol.js -- ml debugAdapterProtocol.json > debug_protocol.ml
    node gen_protocol.js -- mli debugAdapterProtocol.json > debug_protocol.mli

ChangeLog since then:

* `debug_protocol`: optional fields only have a default for yojson 
  (`[@yojson.default None]`), so that `make` has type `?field:t -> ...` 
  instead of `?field:t option -> ...`

* `debug_rpc`: read messages while requests are handled
  * reverse request responses can be therefore be read without deadlock
  * requests go to a stream and are handled one at a time (except for `cancel`
    requests that are handled immediately) to preserve request order
  * the output is only locked while one message is written, so that events
    are sent while a request is handled, and not after its response
  * `send_event` now wait until the event is actually sent
  * `cancel` cancels queued requests, which are then answered as
    cancelled without being handled; it fails nicely for requests already
    handled

* `debug_rpc`: `exec_command` reports failures with `Request_failed`, 
  holding the short and the structured errors from the opposite side
  * the short error sent for an `Error_with_message` is now its format,
    as in @vscode/debugadapter, instead of the printed exception

* `debug_rpc`: Fix parsing mistakes on JSON with spaces
