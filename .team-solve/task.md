---
system: ui-wire
test-system: ui-wire/tests
brief: ../lane-cl-stack-ui-uw-7d2b/docs/capabilities/ui.md
---

# Slice UW: the wire of ui-protocol and its conformance suite (cl-stack#1104)

Brief: `docs/capabilities/ui.md` in cl-stack, sections **"UW contract"**,
**"UW contract decisions"** and **"Tests (slice UW)"** (the contract of this
slice), on top of **"UD contract"**, **"UR contract"**, **"UL contract"** and
**"UV contract"** with **"UV as built (0.7.0)"** (what ui-protocol 0.7.0 does).

## What exists (the contract; read-only)

- `tests/*.lisp`: the Rove tests, one package `ui-wire/tests`, nine files:
  `value-test`, `message-test`, `admission-test`, `channel-test`,
  `endpoint-test`, `view-test`, `session-test`, `conformance-test`,
  `condition-test`, with the helpers in `tests/package.lisp`. 113 tests; 110
  fail now because the functions they call do not exist.
- `tests/conformance/`: `protocol.json` (the wire version, the message table,
  the admission table, the reasons), `run/*.json` (25 scripts for an
  implementation of the run end) and `view/*.json` (15 scripts for an
  implementation of the view end). They are data and they are the specification:
  the Lisp ends replay them, and so does a view or a run in another language.
- `ui-wire.asd`: the systems `ui-wire` (0.1.0), `ui-wire/conformance` and
  `ui-wire/tests`. The component list of `ui-wire/tests` is final. The lists of
  `ui-wire` and of the module `conformance` are a skeleton: add files after the
  ones that are there.
- `src/package.lisp` and `conformance/package.lisp`: the two packages with every
  exported symbol. `src/conditions.lisp`: the conditions. `src/channel.lisp`:
  `wire-channel` and its four generic functions. `conformance/harness.lisp`: the
  harness protocol. They are the contract's API; add to them only what the brief
  names.

## What to build

In `ui-wire` (package `ui-wire`, nickname `stack-ui-wire`), as the brief's
section **"UW contract"** says, paragraph by paragraph:

1. **Values and names**: `wire-value`, `wire-datum`, `wire-name`,
   `wire-keyword`, `wire-op`, `wire-op-datum`.
2. **Messages**: `encode-message`, `decode-message`, `wire-message-types`,
   `wire-reserved-types`, `wire-versions`.
3. **Admission**: `wire-admission-rules` (logic-protocol rules as data) and
   `wire-admission-table`; both ends decide by these rules.
4. **Channels**: `make-memory-channel-pair`, `make-stream-channel`, and the
   methods of `channel-send`, `channel-receive`, `channel-close`,
   `channel-open-p` for them.
5. **The run end**: `wire-endpoint`, `make-wire-endpoint`,
   `wire-endpoint-run`, `wire-endpoint-run-id`, `wire-endpoint-connections`,
   `wire-view-acked`, `wire-connection`, `wire-accept`, `wire-pump`,
   `wire-serve`, `wire-connection-state`, `wire-connection-view`,
   `wire-connection-capabilities`, `wire-transport`.
6. **The view end**: `wire-view`, `make-wire-view`, `wire-view-connect`,
   `wire-view-pump` and the `wire-view-*` readers and operations the package
   exports.

In `ui-wire/conformance` (package `ui-wire.conformance`), as the brief's
paragraphs **"The conformance program"** and **"The conformance suite"** say:

7. `conformance-program` and `make-conformance-run`.
8. `conformance-scripts`, `run-conformance-script` (the script runner with its
   patterns and steps), `conformance-report-passed-p`,
   `conformance-report-failures`, `conformance-report-script`.
9. The two reference harnesses: methods of `conformance-connect`,
   `conformance-break`, `conformance-do`, `conformance-state`,
   `conformance-settle` and `conformance-close` for the Lisp run end and the
   Lisp view end.

Also finish `README.md` where it says what is not built yet, and add a demo
under `cl-stack-demos/harness/ui/` (a run behind an endpoint and a wire view
over a memory channel and over a stream channel, with the captured output):
that is part of the lane, after the tests pass.

## Rules for every agent

- **Lisp source only through the `lisp-code` MCP server.** `.lisp` and `.asd`
  files are read with `source-outline`, `source-read`, `source-find-*` and
  written with `edit` (op `new-file` for a new file; several changes in one
  call). No generic read, write, grep or shell text tool on Lisp source. JSON
  and Markdown use the ordinary file tools.
- **Every shell command goes through the wrapper**, from the workspace root:
  `pwsh scripts/run_cmd.ps1 -- <command>` (git:
  `pwsh scripts/run_cmd.ps1 -C <dir> -- git ...`). It prints the last ten lines
  and the path of the full log; read the log with the file reader.
- **One named `lisp-image` connection** for the whole step: load the checkout,
  reproduce one case, edit, `repl-compile` the changed forms, run that case
  again on the same connection. No temporary driver scripts, no new process per
  change. Pass the connection's name on every `repl-*` call: other lanes have
  images of their own on the same server.
- **Public interface only.** Outside `ui-wire` use only what a system exports:
  no `pkg::internal`, no `find-symbol`, in tests and in `ui-wire/conformance`
  too (it uses only what `ui-wire` exports). Something missing from
  ui-protocol, json-protocol or logic-protocol is written in notes.md as an
  issue for the coordinator to file. It is not worked around.
- **Own stack first.** JSON text only through `json-protocol:encode` and
  `json-protocol:decode`. The admission table is logic-protocol rules evaluated
  on `logic-protocol:*logic-backend*`: no `cond` chain over states and types,
  no private rule interpreter. No private JSON encoder or parser. No new
  third-party dependency; `json-backend-jzon` is not a dependency (the wire
  works on json-protocol's built-in backend and on any backend a program
  loads).
- **Errors are conditions with restarts** (`wire-error` and its subtypes, as
  `src/conditions.lisp` and the brief say). Nothing a peer sends is a condition
  on the run end: it is answered as data.
- ui-protocol is not edited and not vendored. The wire runs on the published
  0.7.0.
- `tests/`, this file and the brief are read-only. Do not delete, skip or
  weaken an assertion; do not special-case a script. A sealed test that cannot
  pass is reported to the coordinator with the reason.
- Do not push, do not open pull requests or issues, do not run queue commands.
  Commits end with the `Co-Authored-By:` line the coordinator gives and carry
  no session id.
- Stop only the processes you started.
