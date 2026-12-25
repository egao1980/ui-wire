---
system: ui-wire/ws
test-system: ui-wire/ws/tests
brief: ../lane-cl-stack-ui-flutter-4c9e/docs/capabilities/ui.md
---

# `ui-wire/ws`: the wire over a WebSocket (ui-wire#3)

Brief: `docs/capabilities/ui.md` in cl-stack, section **"`ui-wire/ws` contract
(the wire over a WebSocket)"** (the contract of this slice), on top of **"UW
contract"** and **"UW as built (ui-wire 0.1.0)"** (the wire, its channels, the
endpoint and the view as they are).

## What exists (the contract; read-only)

- `tests/ws/*.lisp`: the Rove tests, one package `ui-wire/ws/tests`:
  `ws-channel-test`, `ws-listener-test`, `ws-session-test`, with the helpers in
  `tests/ws/package.lisp`. 44 tests. They fail now because the functions they
  call do not exist. Every socket in them is a real one on 127.0.0.1.
- `ui-wire.asd`: the systems `ui-wire/ws` (0.2.0) and `ui-wire/ws/tests`. The
  component list of `ui-wire/ws/tests` is final. The list of `ui-wire/ws` is a
  skeleton: add files after `package`. Its `:depends-on` is the contract's;
  add a first-party cl-stack system only if the brief names it.
- `ws/package.lisp`: the package `ui-wire.ws` with every exported symbol.
- `src/package.lisp`: `ui-wire` exports one more symbol,
  `wire-endpoint-authenticated-p`.
- `ui-wire` 0.1.0 as it is: its own tests (`ui-wire/tests`, 130) pass and stay
  green. They are run by `asdf:test-system "ui-wire"`.

## What to build

In `ui-wire/ws` (directory `ws/`, package `ui-wire.ws`), as the brief's section
says, table by table:

1. `+wire-subprotocol+`.
2. **The channel**: `ws-channel`, `make-ws-channel`, `ws-channel-connection`
   and the methods of `channel-send`, `channel-receive`, `channel-close`,
   `channel-open-p`. Any thread may call them; ws-protocol calls the
   connection's handlers on threads of its own.
3. **The view end**: `wire-dial`, `wire-dial-error` with its readers.
4. **The run end**: `wire-listener`, `make-wire-listener`,
   `start-wire-listener`, `stop-wire-listener`, `with-wire-listener`, the
   `wire-listener-*` readers, `wire-listener-app`, `wire-listener-open` with its
   `continue` restart. "What the app answers" and "Origins" in the brief are
   the rules; the origin decision is a policy-protocol policy, not a `cond`
   chain, and a refusal can say which rule refused.

In `ui-wire` (`src/`): `wire-endpoint-authenticated-p`.

Also: a section "Over a WebSocket (`ui-wire/ws`)" in `README.md` (what it is,
the dial, the listener, the origin rule, the `:app` seam, what is not built:
`wss` in the listener's own server, static files).

## Rules for every agent

- **Lisp source only through the `lisp-code` MCP server.** `.lisp` and `.asd`
  files are read with `source-outline`, `source-read`, `source-find-*` and
  written with `edit` (op `new-file` for a new file; several changes in one
  call). No generic read, write, grep or shell text tool on Lisp source.
  Markdown uses the ordinary file tools.
- **Every shell command goes through the wrapper**, from the workspace root
  `D:\work\cl-workspace`: `pwsh scripts/run_cmd.ps1 -- <command>` (git:
  `pwsh scripts/run_cmd.ps1 -C <dir> -- git ...`). PowerShell, not Git Bash. It
  prints the last ten lines and the path of the full log; read the log with the
  file reader.
- **One named `lisp-image` connection** for the whole step: load the checkout,
  reproduce one case, edit, `repl-compile` the changed forms, run that case
  again on the same connection. No temporary driver scripts, no new process per
  change. Pass the connection's name on every `repl-*` call: other lanes have
  images of their own on the same server; never use or stop theirs.
- **Starting the image.** `repl-spawn` with `command: "ros +Q run --"` and
  `directory` the checkout's directory name. The image then has no systems:
  evaluate the form in `.team-solve/registry.lisp` once (read that one file
  with the ordinary reader and pass its text to `repl-eval`): it puts this
  checkout and the newest version of every installed stack system on the ASDF
  registry. Then `(asdf:load-system "ui-wire/ws/tests")`. Run the suite with
  `(rove:run-suite :ui-wire/ws/tests)` on a thread of its own or as a job: it
  takes about 30 s, and one eval call must stay under a minute.
- **Public interface only.** Outside its own system code uses only what a
  system exports: no `pkg::internal`, no `find-symbol`. `ui-wire/ws` is another
  system than `ui-wire`: it uses what `ui-wire` exports (that is why
  `wire-endpoint-authenticated-p` is exported). Something missing from
  ws-protocol, its backend, http-server-protocol, policy-protocol or ui-protocol
  is written in notes.md as an issue for the coordinator to file. It is not
  worked around.
- **Own stack first.** The server is http-server-protocol's with
  `http-server-backend-hunchentoot`; the upgrade is `ws:upgrade`; the client is
  `ws:connect`. No direct use of Hunchentoot, Clack, websocket-driver or
  usocket; no private handshake, framing or HTTP code; nothing reads a file.
  No new third-party dependency.
- **Errors are conditions with restarts** (cl-stack-conditions): typed
  conditions under `wire-error`, standard restart names, no `ignore-errors`
  and no catch-all `error` handler in `ws/` or `src/`.
- ws-protocol 0.9.0 and ws-backend-websocket-driver 0.12.0 are not edited.
- `tests/`, this file and the brief are read-only. Do not delete, skip or
  weaken an assertion. A sealed test that cannot pass is reported to the
  coordinator with the reason.
- Do not push, do not open pull requests or issues, do not run queue commands,
  do not run `cl-repo`. Commits end with the line
  `Co-Authored-By: Claude Fable 5.2 <noreply@anthropic.com>` and carry no
  session id.
- Stop only the processes you started. Leave no server listening and no thread
  running when you return.
