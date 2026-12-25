---
system: ui-wire
test-system: ui-wire/tests
brief: ../lane-cl-stack-ui-flutter-4c9e/docs/capabilities/ui.md
---

# `ui-wire` 0.3.0: pairing and credentials, wire 1.1 (ui-wire#2 item 7)

Brief: `docs/capabilities/ui.md` in cl-stack, section **"ui-wire pairing and
credentials contract (`ui-wire` 0.3.0, wire 1.1)"** (the contract of this
slice), on top of **"UW contract"**, **"UW as built (ui-wire 0.1.0)"** and
**"`ui-wire/ws` contract"** (the wire, the endpoint and the listener as they
are). It is a public API on a security boundary: where the brief and a habit
disagree, the brief holds. Its lines marked "(lane's reading)" and its "Owner
questions" are decided for this run: build the default each one names.

## What exists (the contract; read-only)

- `tests/credential-test.lisp`, `tests/pairing-test.lisp`,
  `tests/attach-policy-test.lisp`: 50 Rove tests in the package
  `ui-wire/tests`. They fail now because the functions they call do not exist.
  The helpers of all three are at the top of `credential-test.lisp` and of
  `pairing-test.lisp`.
- `tests/message-test.lisp`, test `the-message-table-is-data`, and
  `tests/conformance/protocol.json`: changed for wire 1.1 (the four new keys,
  version 1.1, the member `minors`). They fail now too.
- The other 128 tests of `ui-wire/tests` and the 122 of `ui-wire/ws/tests`
  pass now and stay green: an end of wire 1.0 and an `:authenticate` caller
  see no change.
- `ui-wire.asd`: version 0.3.0; the new dependencies of `ui-wire`
  (policy-protocol, secrets-protocol, crypto-protocol, encoding-protocol) and
  of `ui-wire/tests`; the component list of `ui-wire/tests` is final. The list
  of `ui-wire` is a skeleton: add files to it.
- `src/package.lisp`: `ui-wire` exports the 21 new names, with no definitions.

## What to build

In `ui-wire` (`src/`), as the brief's section says, part by part:

1. **Wire 1.1 in the message table**: `minor` and `pairing` in `hello`,
   `credential` and `expires` in `welcome`, after the keys of 1.0;
   `(wire-versions)` → `((1 1))`.
2. **The store**: `credential-store`, `make-credential-store` (`:clock`,
   `:random`), `credential` and its readers, `credential-state`,
   `issue-credential`, `list-credentials`, `revoke-credential`,
   `issue-pairing-code`, `pairing-code-live-p`, `revoke-pairing-code`, the
   `print-object` methods. Only digests are kept. Random octets from
   `secrets-protocol:random-bytes`, the digest from `crypto-protocol:digest`,
   the comparison `secrets-protocol:constant-time-equal` over every stored
   digest with no early exit, hex and UTF-8 from encoding-protocol. Thread
   safe.
3. **`pairing-url`** and **`wire-credential-error`** with its reasons and
   restarts.
4. **The attach decision as rules**: `wire-attach-policy` (the table of the
   brief, in that order), the facts, and the endpoint deciding by it in the
   place of the chain in the `hello` handler and in `admit`; `:attach-rules`
   as an inner layer. No `cond` over the cases beside the rules.
5. **The endpoint**: `make-wire-endpoint` with `:credentials` and
   `:attach-rules`; `wire-endpoint-credentials`,
   `wire-connection-credential`; `wire-endpoint-authenticated-p` true with a
   store; how a hello is judged (the five steps); the minor of a channel and
   the `version` of its welcome; a pairing (the credential in the welcome,
   none left behind when the hello is refused after all); `expired`,
   `revoked` and `pairing` refusals, and what an end of 1.0 is told in their
   place; a session that ends with its credential (pumped and served).

Also: a section "Credentials and pairing (0.3.0, wire 1.1)" in `README.md`
(the store, a preshared token and where it may go, a pairing from the code to
the welcome with the example lines of the brief, `pairing-url`, what a 1.0 end
sees, the attach rules and `:attach-rules`, the limits: no channel binding, a
store in memory, no view end yet).

## Rules for every agent

- **Lisp source only through the `lisp-code` MCP server.** `.lisp` and `.asd`
  files are read with `source-outline`, `source-read`, `source-find-*` and
  written with `edit` (op `new-file` for a new file; several changes in one
  call). No generic read, write, grep or shell text tool on Lisp source, also
  not on the source of a library. A library outside the workspace root is
  explored in the live image (`repl-describe`, `repl-apropos`, `repl-arglist`,
  `documentation`) and through its README. Markdown and JSON use the ordinary
  file tools.
- **Every shell command goes through the wrapper**, from the workspace root
  `D:\work\cl-workspace`: `pwsh scripts/run_cmd.ps1 -- <command>` (git:
  `pwsh scripts/run_cmd.ps1 -- git -C <dir> ...`). PowerShell, not Git Bash. It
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
  registry. Then `(asdf:load-system "ui-wire/tests")`. The suite,
  `(rove:run-suite :ui-wire/tests)`, takes a few seconds; `ui-wire/ws/tests`
  about thirty: run that one as a job. One eval call stays under a minute.
- **Public interface only.** Of policy-protocol, secrets-protocol,
  crypto-protocol, encoding-protocol, ui-protocol and json-protocol use only
  what they export: no `pkg::internal`, no `find-symbol`. Something missing is
  written in notes.md as an issue for the coordinator to file. It is not worked
  around.
- **Own stack first, and nothing private where the stack has it.** No
  generator of random numbers of ui-wire's own (not `cl:random`, not a
  counter, not the clock), no hash of its own, no comparison of secrets by
  `equal`, `string=` or a hash-table lookup, no third-party crypto, random or
  policy library, no new third-party dependency. The decision is rules
  (policy-protocol), not a table or a chain written by hand.
- **A secret is nowhere but where the brief says.** No token and no code in a
  slot, a closure, a special variable, a log line, a condition's report, a
  refusal's text, a printed form or a URL. Do not add logging of hellos.
- **Errors are conditions with restarts** (cl-stack-conditions): typed
  conditions under `wire-error`, standard restart names, no `ignore-errors`
  and no catch-all `error` handler in `src/`. Nothing a peer sends signals out
  of `wire-pump`.
- `ws/` and `conformance/` need no change; do not edit them without a failing
  test that says so.
- `tests/`, this file and the brief are read-only. Do not delete, skip or
  weaken an assertion. A sealed test that cannot pass is reported to the
  coordinator with the reason.
- Do not push, do not open pull requests or issues, do not run queue commands,
  do not run `cl-repo`. Commits end with the line
  `Co-Authored-By: Claude Fable 5.2 <noreply@anthropic.com>` and carry no
  session id.
- Stop only the processes you started. Leave no thread running when you
  return.
