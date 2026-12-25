# ui-wire

The versioned wire between a [ui-protocol](https://github.com/egao1980/ui-protocol) run and a view that is not Lisp or not in the same image (slice UW of the cl-stack UI roadmap, [cl-stack#1104](https://github.com/egao1980/cl-stack/issues/1104)).

Contract: [ui.md, UW contract](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/ui.md#uw-contract).

**Status:** the contract is written: the failing tests, the conformance data and the packages. The code is not built and nothing is published. `(asdf:test-system "ui-wire")` loads, runs and fails until it is.

## What the wire is

A run and a view exchange whole messages over a channel. Each message is one JSON object with a `type`. The wire is version 1.0. It carries what ui-protocol 0.7.0 gives a transport and takes from a view: frames, events and their results, link changes, restoration records and view facts.

| Type | Direction | Carries |
|------|-----------|---------|
| `hello` | view to run | the first message on every channel: the versions the view speaks, the id, commit and run id it had, its class, root, principal and token |
| `welcome` | run to view | the accepted hello: the version, the run id, the view id, the class, the run's commit |
| `refused` | run to view | the refused hello, with a reason; the channel closes |
| `frame` | run to view | `tree`, `ops` or `end`: the ops, the commit, the commit they start after (`from`), the last event id of this view the run judged (`seen`), the keys of the nodes created, the offline rules |
| `events` | view to run | events with ids; a retry keeps its id |
| `results` | run to view | one result per event, with the run's explanation of a refusal |
| `ack` | view to run | the commit the view has applied and the highest event id up to which it holds every result |
| `resync` | view to run | the view missed a frame and asks from its commit |
| `restoration` | both | restoration records per key path |
| `facts` | view to run | view facts (a width, a theme) |
| `link` | run to view | the run gave the view up |
| `bye` | view to run | the view closes on purpose |
| `ping`, `pong`, `error` | both | liveness, and a notice about a message the receiver could not use |

Lisp data travels as JSON by one table (a keyword is `{"$kw":"name"}`, a symbol `{"$sym":"package:name"}`, a list an array, and so on). The table, the rules of each end and the choices made are in the contract.

## Systems

| System | Package | Holds |
|--------|---------|-------|
| `ui-wire` | `ui-wire` (nickname `stack-ui-wire`) | values and messages, the version rule, the admission rules, channels, the run end (`wire-endpoint`), the view end (`wire-view`), conditions |
| `ui-wire/conformance` | `ui-wire.conformance` | the conformance program, the script runner, the data files |
| `ui-wire/tests` | `ui-wire/tests` | the Rove tests |

## The conformance suite

`tests/conformance/` is data. It is the same for every implementation of an end, in any language.

- `protocol.json`: the version, the message table (each key in the order it is written), the reserved types, the reasons, and the admission table: what an end does with a message of a type in a state.
- `run/*.json`: 25 scripts for an implementation of the **run end**. The suite plays the view.
- `view/*.json`: 15 scripts for an implementation of the **view end**. The suite plays the run.

A script is `{"name", "end", "about", "setup", "steps"}`. Each step is one of:

| Step | Means |
|------|-------|
| `{"send": MESSAGE}` | the suite sends this message to the end under test. A JSON string is sent as it is (for malformed text) |
| `{"expect": PATTERN}` | the next message from the end under test matches |
| `{"expect-none": true}` | no message is waiting |
| `{"expect-closed": true}` | the end under test closed the channel |
| `{"do": OP, …}` | the harness of the end under test does something outside the wire |
| `{"state": {…}}` | the harness reports its state and it matches |

In a pattern `{"$any": true}` matches anything, `{"$bind": "x"}` matches and remembers, `{"$ref": "x"}` is the remembered value (also in `send`), `null` also matches a key that is not there, an array matches in full, and keys the pattern leaves out are not compared.

### Running the scripts against an end in another language

Write a harness: a small program that owns the end under test and a channel to it. For each script:

1. Make the end as `setup` says. A run end runs the conformance program (the contract specifies it: a window with a name field, a save button, a counter and an ask button) with the options of `setup` (`view-access`, `token`, `away-timeout`, `commit-history`). A view end is made with `id`, `class`, `principal`, `token`, `versions` and `reports`.
2. Connect a channel. A view end says `hello` at once.
3. Play the steps in order. Before each `expect`, `expect-none`, `expect-closed` and `state`, let the end handle everything it has been sent.
4. Perform the `do` steps:

| End | `do` | Does |
|-----|------|------|
| run | `message` (`message`) | sends the decoded wire value to the program |
| run | `advance` (`seconds`) | moves the run's clock |
| run | `quit` | ends the run |
| view | `fire` (`path`, `event`, `payload`) | the user acts on the node at the key path |
| view | `resend` (`id`) | sends an event again under its id |
| view | `note` (`path`, `data`) | notes restoration state for a node |
| view | `fact` (`name`, `value`) | reports a view fact |
| view | `close` | closes the view on purpose |
| both | `break` | the channel drops without a `bye` |
| both | `connect` | a new channel |

5. For a `state` step report the keys the step names: `link`, `commit`, `run`, `view`, `outbox` (event ids), `results`, `rules`, `values` (`[key-path, prop, value]` each) and `missing` (key paths with no node).

The end conforms to wire 1.0 when every script of its side passes.

In Lisp the same is `(ui-wire.conformance:run-conformance-script pathname)` for the reference ends, or with `:harness` an object that has methods on `conformance-connect`, `conformance-break`, `conformance-do`, `conformance-state`, `conformance-settle` and `conformance-close`. The report says whether the script passed and which step failed.

## Tests

```lisp
(asdf:test-system "ui-wire")
```

## License

MIT, see [LICENSE](LICENSE).
