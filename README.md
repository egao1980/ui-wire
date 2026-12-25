# ui-wire

The versioned wire between a [ui-protocol](https://github.com/egao1980/ui-protocol) run and a view that is not Lisp or not in the same image (slice UW of the cl-stack UI roadmap, [cl-stack#1104](https://github.com/egao1980/cl-stack/issues/1104)).

Contract: [ui.md, UW contract](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/ui.md#uw-contract).

**Status:** 0.1.0, wire version 1.0: both ends, two channels and the conformance suite are built and pass their tests. Nothing is published yet.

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

## Use

A run behind an endpoint, and a view that knows it only through a channel:

```lisp
(asdf:load-system "ui-wire/conformance")   ; for a program to show; ui-wire alone is enough for yours

(defvar *run*)
(defvar *endpoint*)
(multiple-value-setq (*run* *endpoint*) (ui-wire.conformance:make-conformance-run :run-id "run-1"))
;; for a run of your own: (ui-wire:make-wire-endpoint run :authenticate #'who)

(defvar *view* (ui-wire:make-wire-view :principal "Ada" :reports '((:change . :value))))
(defvar *connection*)
(multiple-value-bind (ours theirs) (ui-wire:make-memory-channel-pair)
  (setf *connection* (ui-wire:wire-accept *endpoint* ours))
  (ui-wire:wire-view-connect *view* theirs))     ; says hello

(ui-wire:wire-pump *connection*)                 ; => 1, the hello: welcome and the tree go out
(ui-wire:wire-view-pump *view*)                  ; => 2
(ui-wire:wire-view-link *view*)                  ; => :CONNECTED

(ui-wire:wire-view-fire *view* '("w" "name") :change "Ada")  ; => (:ID 1 :STATUS :SENT)
(ui-wire:wire-pump *connection*)                 ; => 2, the ack of the tree and the event
(stack-ui-headless:ui-step *run*)                ; the run commits
(ui-wire:wire-pump *connection*)                 ; => 0, writes the frame
(ui-wire:wire-view-pump *view*)                  ; => 2, the results and the frame
(ui-wire:wire-view-results *view*)               ; => ((:ID 1 :STATUS :APPLIED))
(ui-wire:wire-view-commit *view*)                ; => 2
(stack-ui:ui-stop *run*)
```

- **The run end.** `wire-pump` belongs on the UI thread. A run with a loop uses `wire-serve` instead: one reader thread that hands every message to the run. An endpoint that faces a network needs `:authenticate`, a function of the hello that returns a principal, a name, `T` or NIL. Without it every claim is believed.
- **Channels.** `make-memory-channel-pair` (one image) and `make-stream-channel` (JSON Lines over two character streams, which it closes). Another transport is a subclass of `wire-channel` with methods on `channel-send`, `channel-receive`, `channel-close` and `channel-open-p`. `channel-send` runs on the UI thread: a channel that can block has to buffer.
- **Admission.** What an end does with a message in a state is a logic-protocol rule set. `(wire-admission-rules)` returns it and `:admission-rules` takes it with your own rules added; `(wire-admission-table)` shows it resolved.
- **Conditions.** All are `wire-error`s: `wire-encode-error` (`use-value`: another datum), `wire-decode-error` (`use-value` for an unknown symbol), `wire-channel-closed`, and at the view end `wire-refused` (`continue`, or `use-value` with other versions). At the run end nothing a peer sends is signalled: it is answered.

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
