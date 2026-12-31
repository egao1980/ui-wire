# ui-wire

The versioned wire between a [ui-protocol](https://github.com/egao1980/ui-protocol) run and a view that is not Lisp or not in the same image (slice UW of the cl-stack UI roadmap, [cl-stack#1104](https://github.com/egao1980/cl-stack/issues/1104)).

Contract: [ui.md, UW contract](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/ui.md#uw-contract).

**Status:** 0.16.0. Both ends speak wire version 1.3: 1.1 is credentials and pairing, 1.2 the classes a view does not know, assets and the source of a drop, 1.3 where nodes go in a view that solves no layout. The run end serves ends of every earlier minor; the view end is one of 1.0 unless it is given a pairing code or a `:minor`. The channels (memory, streams, WebSocket) and the conformance suite, with scripts of 1.0, 1.2 and 1.3 for both ends and of 1.1 for the view end, are built and pass their tests.

## What the wire is

A run and a view exchange whole messages over a channel. Each message is one JSON object with a `type`. The wire is version 1.3. It carries what ui-protocol 0.7.0 gives a transport and takes from a view: frames, events and their results, link changes, restoration records and view facts.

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
| `layout` | run to view | where nodes go in their containers (wire 1.3) |
| `bye` | view to run | the view closes on purpose |
| `ping`, `pong`, `error` | both | liveness, and a notice about a message the receiver could not use |

Lisp data travels as JSON by one table (a keyword is `{"$kw":"name"}`, a symbol `{"$sym":"package:name"}`, a list an array, and so on). The table, the rules of each end and the choices made are in the contract.

## Systems

| System | Package | Holds |
|--------|---------|-------|
| `ui-wire` | `ui-wire` (nickname `stack-ui-wire`) | values and messages, the version rule, the admission rules, channels, the run end (`wire-endpoint`), the view end (`wire-view`), conditions |
| `ui-wire/conformance` | `ui-wire.conformance` | the conformance program, the script runner, the data files |
| `ui-wire/sessions` | `ui-wire.sessions` | records the galleries of ui-protocol and ui-layout as scripts for a view end |
| `ui-wire/ws` | `ui-wire.ws` (nickname `stack-ui-wire-ws`) | the wire over a WebSocket: the channel, the dial, the listener |
| `ui-wire/tests`, `ui-wire/ws/tests` | the same names | the Rove tests |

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

- **The run end.** `wire-pump` belongs on the UI thread. A run with a loop uses `wire-serve` instead: one reader thread per connection that hands every message to the run; a channel that drops leaves the view away. An endpoint that faces a network needs `:credentials` (below) or `:authenticate`, a function of the hello that returns a principal, a name, `T` or NIL. With neither every claim is believed.
- **Channels.** `make-memory-channel-pair` (one image) and `make-stream-channel` (JSON Lines over two character streams, which it closes). Another transport is a subclass of `wire-channel` with methods on `channel-send`, `channel-receive`, `channel-close` and `channel-open-p`. `channel-send` runs on the UI thread: a channel that can block has to buffer, as the WebSocket one does. `channel-close` of a memory channel wakes every thread that waits in `channel-receive`, at both ends. A dropped link is a `wire-channel-closed` or a `stream-error`; any other error of a method ends the channel too, and is told as a warning with the operation, the class and the type of the error (0.4.1). The text of the error is not in it: it may quote a message.
- **Bounds.** `make-wire-endpoint` and `make-wire-view` take `:max-message-size`, the characters of one inbound message, and `make-stream-channel` takes `:max-line-length`. Both default to 1048576; `NIL` is no bound. A longer message or line is malformed: refused in the handshake, answered with `error malformed` afterwards. It is not decoded, and the rest of a long line is not kept. A `$int` of more than 4300 characters is malformed too (`json-protocol:*json-max-number-length*` when that is set). A view may have 1024 facts at a time, of 4096 characters each with its name (0.12.0; `:max-facts` and `:max-fact-size` of `make-wire-endpoint`, `NIL` for no bound). One beyond that is not taken, the others of the message are, and the message is answered with one `error malformed` whose `text` names the limit; a fact the view has may still change or go. Raise `:max-facts` on both ends for a view that reports more, and know that each new fact costs the run more than the one before it. Its notes have limits of the same kind (0.14.0): 1024 entries in the record the run holds for the view, of 65536 characters each with the key path (`:max-notes`, `:max-note-size`). They are per view: one that notes without end costs no other view its notes. At the limit an entry whose node the view does not have goes to make room, the oldest first; when every node is there, the new note is refused as a fact is, and what is kept stays.
- **Records of gone views** (0.15.0). A view that is given up leaves its restoration record in the run, so that a program can hand it to another view. `:max-gone-views` of `make-wire-endpoint` is how many such records stay, 64 by default, `NIL` for any number.
  - Counted are the views this endpoint attached that ended, in whatever way: a `bye`, the run's `:away-timeout`, a revoked or expired credential, `ui-detach-view`. A view that left no notes takes no place.
  - A record counts from when the program has handled the message that the view is gone, so a hand-off made there always finds it. One made later finds it while it is among those that stay. Save it with `ui-restoration` when it is needed for longer.
  - Beyond the number the oldest record goes of the peer that has the most, so one peer that comes and goes pushes out its own. A peer is a principal, or else a credential. **Views with neither cannot be told apart and count as one peer.** Without `:authenticate` or `:credentials` a principal is what the hello claims, and a peer that claims a new name each time can push out the records of others.
  - Never dropped: the record of a view that is connected or away, of a view the program or another endpoint attached, and any once the run is over.
  - A view whose link broke is away, not gone. It stays, with its record, until the run's `:away-timeout`; without one it stays for ever, and this bound does not count it. Give a run that strangers can dial a timeout.
- **Closing a connection.** `wire-connection-close` closes one connection of the run end from any thread. Its view is away and may come back, as after a dropped link.
- **A view that comes back** says the commit it has and gets the ops since then. Without one the run counts from the commit it acknowledged last; a view that acknowledged none has nothing and gets the tree (0.11.0). What was sent on a channel that broke may never have been read, so the run does not count from that. For the same reason a frame has the offline table again when the view's commit is older than the table.
- **What a view reported** goes the same way (0.12.0). `wire-view-set-fact` and `wire-view-note` send at once, and every return says the last value of each fact and the last state of each note again, after the frame and before the events that waited; a run that started again gets them too. A fact that was withdrawn is said as withdrawn. A note never replaces what another wrote into the record meanwhile, by a hand-off or in the program: the run's entry stays, the run sends its record again, and the view has that state from then on. **What is lost:** a note made while the view was away, for an entry that was also changed elsewhere. So is one the run never read, when the same happened. `make-wire-view` keeps 1024 facts and 1024 notes for this, `:max-facts` and `:max-notes`, `NIL` for any number; beyond that the one reported longest ago is not said again.
- **A busy run.** `wire-serve` puts at most 64 messages or 1048576 characters of a connection into the run's queue. Until the run has caught up it reads no more from the channel.
- **Reported props.** An event such as `change` reports the new value of a prop, and a view shows it at once. `make-wire-view` takes in `:reports` which ones: `t` for what ui-protocol says of each class (`ui-reported-props`), or rows, `(class event prop)` for the nodes of one class and `(event . prop)` for those of any; the first that fits counts. The default is none. The view's own tree then holds what the user typed, in a secret field too.
- **Secrets** (0.6.0, with ui-protocol 0.14.0). `:a11y (:secret t)` marks a node and everything below it.
  - What is typed or chosen there goes from the view to the run and never back: no frame, resync, result or restoration record carries it. A view shows an empty field after a `tree` frame.
  - No text of a node below a secret container leaves the run, nor of a marked node that is no field. A field marked itself keeps its caption, options, placeholder, description and error, so a person can fill it in.
  - A node that becomes secret, by a mark or a move, is cleared in the views that had it.
- **A value with no wire form** is the program's error, signalled where the run commits. A peer that asks for the same value later (an attach, a return, `resync`) gets the frame with `null` in its place, and a refusal leaves `current` out.
- **Admission.** What an end does with a message in a state is a logic-protocol rule set. `(wire-admission-rules)` returns it and `:admission-rules` takes it with your own rules added; `(wire-admission-table)` shows it resolved.
- **Conditions.** All are `wire-error`s: `wire-encode-error` (`use-value`: another datum), `wire-decode-error` (`use-value` for an unknown symbol), `wire-channel-closed`, `wire-credential-error` (`continue` for an unknown credential, `use-value` for what is no code, or no string), and at the view end `wire-refused` (`continue`, or `use-value` with other versions). At the run end nothing a peer sends is signalled: it is answered.

## Credentials and pairing (0.3.0, wire 1.1)

A **credential store** lets a run decide who may attach. It issues tokens, each with a name, a principal, an expiry and a revoked flag, and keeps only their SHA-256 digests. Contract: [ui.md, pairing and credentials](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/ui.md#ui-wire-pairing-and-credentials-contract-ui-wire-030-wire-11).

```lisp
(defvar *store* (ui-wire:make-credential-store))
(setf *endpoint* (ui-wire:make-wire-endpoint *run* :credentials *store*))
```

An endpoint with a store never takes a hello's own `principal`, so `make-wire-listener` accepts it off loopback as it accepts one with `:authenticate`. Its tokens still have to stay private: opening such a listener without TLS signals `wire-listener-cleartext` (see "In clear" below).

**A preshared token.** Issue it before the view starts:

```lisp
(ui-wire:issue-credential *store* "laptop" :principal '(:person "Ada"))
;; => the token, 64 characters of hex; #<CREDENTIAL 1 "laptop" live>
```

- The token is told once: the store cannot tell it again. The view sends it as `token` in its `hello`.
- Where it may go: the stdin of a child process, a file only its user can read, the memory of a page. Not a command line, an environment variable, a URL or a log, which others can read.
- It lives thirty days, or the seconds of `:life`; `:life nil` is no end. `:principal` is `(kind name)`, a person's name, or NIL for the run's default.
- `(revoke-credential *store* credential-or-id)` ends it, `list-credentials` lists all, and `credential-state` is `:live`, `:expired` or `:revoked`. A credential, or a pairing code, that was once seen expired stays so, also when the clock is set back.
- A session lives as long as the credential it attached with. When that is revoked or expires, the view is told `link detached`, its channel is closed and the run gives it up: at the next pump, message or frame of that connection. A connection under `wire-serve` is looked at four times a second, so its session ends also when neither side says anything. A view whose channel had dropped does not outlive its credential either: the next pump, message or hello at the endpoint gives it up, and its id does not come back.
- A view belongs to the credential that attached it. A hello that names the view with another credential is refused with `denied`, also when both have the same principal, and so is one that pairs (its code is spent): leave `view` out to attach a new view. A view that `:authenticate` admitted has no credential and returns for its principal.

**A pairing.** The run shows a short code, the person types it into the view, and the view is given a token of its own:

```lisp
(ui-wire:issue-pairing-code *store* "phone" :principal '(:person "Ada"))
;; => "K7QX-2M9D" and the time it dies
```

The code lives 120 seconds, works once and dies at the fifth failed try. A store has one live code: a new one takes the place of the old, `revoke-pairing-code` takes it back. The view sends it as it was typed (case, spaces and hyphens do not count, `O` is `0`, `I` and `L` are `1`), with `minor` to say that it speaks 1.1. The welcome carries the token, and the seconds it lives:

```json
{"type":"hello","versions":[1],"minor":1,"pairing":"K7QX-2M9D"}
{"type":"welcome","version":[1,1],"run":"run-1","view":1,"class":"full","commit":1,"credential":"9f2c…(64 hex)","expires":2592000}
{"type":"hello","versions":[1],"view":1,"run":"run-1","token":"9f2c…(64 hex)","minor":1}
{"type":"welcome","version":[1,1],"run":"run-1","view":1,"class":"full","commit":4}
{"type":"refused","reason":"pairing","text":"pairing: the code is not accepted"}
{"type":"refused","reason":"expired","text":"expired: the credential has expired"}
{"type":"refused","reason":"revoked","text":"revoked: the credential is revoked"}
{"type":"refused","reason":"token","text":"token: not accepted"}
{"type":"link","link":"detached","reason":"revoked"}
{"type":"link","link":"detached","reason":"expired"}
```

- Every code that fails is answered with the one `pairing` line, whether it was wrong, old or used.
- A code is spent by the hello that says it, also when that hello is then refused. In that case no credential stays in the store.
- When the random source fails during a pairing, the pairing fails closed: the view is refused with `denied`, nothing is attached, no credential is in the store and the code stays spent. The program sees the refusal only: `wire-pump` does not signal the `secrets-error`. (The contract does not say what happens here; this is this library's reading.)

**`pairing-url`.** `(ui-wire:pairing-url "http://127.0.0.1:8080/" code)` returns `http://127.0.0.1:8080/#pairing=K7QX-2M9D`, to open or to show as a QR code. A fragment is not sent to a server. Only a code may go there: anything else, which every token is, signals `wire-credential-error` (reason `:not-a-code`, restart `use-value`). The base has to be an `http` or `https` address with a host, no user or password and no fragment, else the reason is `:url`. A query is kept as it is: put no secret there.

**The view end** (0.7.0). A `wire-view` is given the code as the person typed it, and pairs with its first hello:

```lisp
(defvar *phone* (ui-wire:make-wire-view :pairing "k7qx 2m9d"))
;; connect and pump as any view; then
(ui-wire:wire-view-link *phone*)              ; => :CONNECTED
(ui-wire:wire-view-credential-life *phone*)   ; => 2592000, the seconds from the welcome, or NIL
(ui-wire:wire-view-token *phone*)             ; the credential: its next hello says it
```

- A hello with a code says `minor` and `pairing` and no `token`, `view`, `run` or `commit`, whatever the view was made with. The credential of the welcome that answers it is the view's token from then on, so a link that drops comes back without the code. A `credential` in any other welcome is ignored.
- A code is said on one channel only. When the channel drops before the answer the code may be spent: the view has neither code nor token, so make a new view with a new code. After a refusal of the version, `use-value` says hello again on the same channel, with the code: the run judged nothing.
- A refused code signals `wire-refused` with the reason `:pairing`. A welcome without a credential leaves `wire-view-token` NIL: the run is of 1.0 or has no store, and the view did not pair.
- `:minor 1` with a `:token` makes the view an end of 1.1, which is told why its credential is dead: `wire-refused` with the reason `:expired` or `:revoked` at a hello, link `:detached` with that `wire-view-detach-reason` in a session. Without it the view is an end of 1.0, as before, and is told `:token` and `:closed`.
- Neither the code nor the token is in what the view or a condition prints: a refusal whose text repeats one loses its text. `wire-view-token` gives the token to the program, to keep where a preshared token may be kept (above).

**An end of 1.0** sees nothing of this. The welcome is `[1,0]` to a hello without `minor`, with no new key; its `pairing` is not looked at; an expired or revoked token is refused with `token`; a session that ends with its credential is told `closed`.

**With `:authenticate`.** The function is asked only about a hello the store does not decide: not about a code, nor about a token the store knows, dead or live. A view the function admitted is known by its principal only, so give your codes and credentials a `:principal`: one with none has the run's default, and so may take over a view the function admitted as the default.

**The attach rules.** What a hello gets is decided by a policy-protocol policy, `(ui-wire:wire-attach-policy)`. Its documentation lists the facts it reads. `:attach-rules` lays a policy of your own on it, which can only forbid more:

```lisp
(ui-wire:make-wire-endpoint
 *run* :credentials *store*
 :attach-rules (policy-protocol:parse-policy
                '(policy-protocol:defpolicy house ()
                  (:forbid :id "full-house" :when (:view :new) :feedback "no new views today"))))
;; a new view is told: refused, reason denied, "denied: no new views today"
```

The id of a rule that is a reason of the wire (`ended`, `token`, …) becomes the reason of the refusal; any other id is told as `denied`. An end of 1.0 is never told a reason of 1.1: when your rule has the id `pairing`, `expired` or `revoked`, a hello without `minor` is refused with `token`. The text is your rule's feedback either way.

**Limits.**

- The wire has no channel binding: who can read a `hello` has its token, and who can read the welcome of a pairing has the new one. Off loopback use TLS; `ui-wire/ws` signals when you do not.
- The store is in memory: credentials do not outlive the image.
- Who can read the store's memory finds digests. That of a token is of no use: a token is 256 random bits. That of a live code is worth the code: 40 bits can be searched within its two minutes, and a salt would not change that. It is dropped with the code.
- A paired credential is not renewed. When it expires, pair again.
- Anyone who can dial can use up the five tries of a code. That denies a pairing and grants none.
- A view holds its token in memory as a string: who can read that memory has it.

## Over a WebSocket (`ui-wire/ws`)

The system `ui-wire/ws` (package `ui-wire.ws`) carries the wire over a WebSocket: a `wire-channel` on a [ws-protocol](https://github.com/egao1980/ws-protocol) connection, a dial for the view end and a listener for the run end. Contract: [ui.md, `ui-wire/ws` contract](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/ui.md#ui-wirews-contract-the-wire-over-a-websocket).

```lisp
(asdf:load-system "ui-wire/ws")

;; the run end: *endpoint* stands in front of a run with a loop
(defvar *listener* (ui-wire.ws:start-wire-listener (ui-wire.ws:make-wire-listener *endpoint*)))
(ui-wire.ws:wire-listener-url *listener*)        ; => "ws://127.0.0.1:61181/ws", a free port

;; the view end, in this image or another
(ui-wire:wire-view-connect *view* (ui-wire.ws:wire-dial "ws://127.0.0.1:61181/ws"))

(ui-wire.ws:stop-wire-listener *listener*)       ; every view it accepted is away
```

- **The dial.** `wire-dial` offers the subprotocol `ui-wire.1` and returns a `ws-channel`. No answer, a refusal or a server that does not select the subprotocol signals `wire-dial-error` (a `wire-error`, with `wire-dial-error-url` and `wire-dial-error-cause`). When the server refused with an HTTP answer, `wire-dial-error-status` is its status and `wire-dial-error-answer` its text, as one plain line of 200 characters at most, and the report says both: `the server answered 403: origin-not-allowed: …`. Without an answer they are `NIL`. It dials once: to come back, dial again and give the view the new channel.
- **The listener.** `make-wire-listener` takes `:host` (`"127.0.0.1"`), `:port` (0, a free one) and `:path` (`"/ws"`). Each accepted socket becomes a `wire-connection`, and `:on-accept` is called with it before the handshake is answered, so it has to return soon. When it signals, that socket is closed, its client gets a 500 and the listener serves on. The default is `wire-serve`, for a run with a loop. For a run stepped by hand, pass a function that keeps the connection, and `wire-pump` it. A stopped listener can be started again; with port 0 it gets another free port. `with-wire-listener` starts and stops one around a body.
- **Hosts.** `:hosts` is every name the listener is reached by: strings such as `"shell.example"` or `"::1"`, without port, brackets or trailing dot, compared without case, or `:any`. A request for the wire path whose `Host` names another host is refused with 403, whatever its origin: that is what a page does whose name was rebound to this machine (DNS rebinding). A request without `Host` is judged by its origin alone. The default is `127.0.0.1`, `localhost`, `::1` and `:host` when `:host` is loopback, and otherwise `:host`. A wildcard address (`0.0.0.0`, `::`) is no name: a listener bound to one refuses every request that names a host until you give it `:hosts`. A list you give is the whole list. `wire-listener-hosts` reads it.
- **Off loopback** the endpoint has to authenticate. Without `:authenticate` or `:credentials`, `make-wire-listener` signals `wire-listener-open` when `:host` or one of `:hosts` is anything but `localhost`, `127.x.x.x` or `::1`, or when `:hosts` is `:any`; `wire-listener-open-hosts` says which. The restart `continue` makes the listener anyway. The token travels in `hello`, not in a header or the URL.
- **In clear.** The listener's own server speaks cleartext. When the endpoint has `:credentials` and `:host` or one of `:hosts` is not loopback, `start-wire-listener` (and so `with-wire-listener`) signals `wire-listener-cleartext`, a `wire-error` with the reason `:cleartext`, before anything is bound and at each opening; `wire-listener-cleartext-hosts` says which hosts. Loopback is `localhost`, `127.x.x.x` and `::1`, by their spelling: no name is looked up, and a wildcard address (`0.0.0.0`, `::`) is off loopback, as is any other spelling of a loopback address (`127.1`, `0:0:0:0:0:0:0:1`, `::ffff:127.0.0.1`). The restart `continue` listens all the same. It is for a proxy that ends TLS in front of the listener, best one on the same machine with the listener on `127.0.0.1`, the public name in `:hosts` and the proxy passing `Host` on:

  ```lisp
  (handler-bind ((ui-wire.ws:wire-listener-cleartext #'continue))   ; TLS ends at the proxy
    (ui-wire.ws:start-wire-listener
     (ui-wire.ws:make-wire-listener *endpoint* :port 7000 :hosts '("shell.example"))))
  ```

  Nothing is signalled for a listener that is only mounted (`wire-listener-app`): the server is yours, so see that it has TLS. Nor for an endpoint with only `:authenticate`, which starts as it always did, off loopback too: the wire does not know what your function checks. If that is a secret, it needs TLS as much.
- **Origins.** Any page open in a browser can dial a listener on loopback, so the listener looks at `Origin`. It admits a request without one (not a browser), the page's own origin (`http://` or `https://` plus the request's `Host`, when that is one of the hosts above), and the origins in `:origins`, a list of strings such as `"https://shell.example"` or `:any`. Every other origin gets a 403, `null` and a repeated `Origin` included. The 403 names the rule; the rules are a policy-protocol policy.
- **Wrong arguments.** An origin is `scheme://host` or `scheme://host:port`, with no path, query or slash at the end. `:path` begins with `/`. Anything else could never match, so it is a `type-error` with the restart `store-value`.
- **Other paths: `:app`.** A plain request for the wire path is answered 426, and a client that offers only other subprotocols 400. Every other path goes to `:app`, a Clack app; without one the answer is 404. The listener does not check `Host` for `:app`: an app beside a loopback listener should do that itself, or a rebound page can read what it serves.
- **In a server of your own.** `wire-listener-app` is the whole listener as a Clack app. The listener does not see the server it is mounted in, so say in `:hosts` by which names that server is reached: `(make-wire-listener *endpoint* :hosts '("shell.example"))`. `stop-wire-listener` closes the channels accepted there too, and upgrades after it are answered 503.
- **Stop and resume.** `stop-wire-listener` closes the channels and answers 503 from then on, `wire-listener-accepting-p` says which it is. `start-wire-listener` binds again. A listener that is only mounted has nothing to bind: `resume-wire-listener` takes views again.
- **The URL.** `wire-listener-url` can be dialed on the same machine: for a listener on `0.0.0.0` it names `127.0.0.1`, for one on `::` it names `[::1]`.
- **Limits.** What one peer may hold on to. A client that says hello when it connects and reads what it is sent notices none of them. `NIL` takes a limit away.

  | Option of `make-wire-listener` | Default | What happens |
  |------|------|------|
  | `:hello-timeout` | 10 seconds | a socket that says nothing for so long is closed with code 1008 |
  | `:max-handshakes` | 32 | with so many sockets connected that have said nothing, the next is answered 503; the paths of `:app` are served on |
  | `:max-inbox-size` | 1048576 characters | the socket is not read until the run has taken something |
  | `:max-outbox-size` | 8388608 characters | the view does not read: its channel is closed and it is away |

  `make-ws-channel` and `wire-dial` take the last two as well. Each message counts 64 characters more than it has, and one is taken whole while the queue is below its limit. The endpoint's `:max-message-size` also reaches the WebSocket: a message of more than four times as many octets is refused with code 1009 before it is whole. That holds for the backend the listener makes; one given as `:backend` or in `ws-protocol:*ws-backend*` has its own.
- **Sending does not block.** `channel-send` puts the text into the outbox and returns; a thread of the channel writes it. So a view that stops reading holds up neither the run nor the other views. `channel-close` lets what was sent before go out, for one second at most: a dialed channel waits for that, one of a listener does not.

Not built: `wss` in the listener's own server, which speaks cleartext (mount `wire-listener-app` in a server with TLS), and static files (pass an `:app` that serves them).

## Wire 1.2: classes, assets, the source of a drop

Three optional keys, and no new message. Each is said only on a channel whose `hello` has `minor` 2; an end of 1.0 or 1.1 gets and sends the texts it did before. In Lisp a view of 1.2 is `(make-wire-view :minor 2 …)`.

**What an unknown class is.** A view that says which classes it knows is told, in the frame that creates a node of another one, the ui node classes above it, nearest first:

```json
{"type":"hello","versions":[1],"minor":2,"capabilities":{"catalog":["ui-protocol:stack","ui-protocol:text"]}}
{"type":"frame", …, "classes":[["my-app:panel",["ui-protocol:stack"]]]}
```

- `ui-protocol:ui-node`, which all have, and classes that are no node class are left out, so the list may be empty. A view with no class of the list shows the children, as before.
- A `catalog` is a list of strings. Without one, or with anything else there, the run tells nothing.
- Every frame that creates such a node tells it again. In Lisp: `(make-wire-view :minor 2 :capabilities '(:catalog ("ui-protocol:stack")))` and `(wire-view-class-ancestors view "my-app:panel")`.

**Assets by name.** The `source` of an `image` and the `name` of an `icon` are the program's names. The program declares where they are, and the welcome tells the table:

```lisp
(ui-wire:make-wire-endpoint *run* :assets '(("logo" . "https://assets.example/logo.png")))
(ui-wire:wire-view-asset-url *view* "logo")   ; => "https://assets.example/logo.png"
(ui-wire:wire-view-asset-url *view* "other")  ; => NIL
```

```json
{"type":"welcome","version":[1,2], …, "assets":[["logo","https://assets.example/logo.png"]]}
```

- `(wire-endpoint-assets *endpoint*)` returns the table, `(name . url)` each, as it is after the restarts below (0.11.0). A server that puts a page beside the wire reads there which origins the page's `Content-Security-Policy` has to name.
- No message asks for an asset, and the wire serves none. A name that is not in the table has no URL: a view does not make one from the name.
- A URL is `http` or `https` with a host. The host is a name of letters, digits, hyphens and underscores, in any script, or an IP address, IPv6 in brackets and without a zone; the port is at most 65535 (0.15.0). A host with anything else in it (`;`, `,`, a quote, `*`, `%`, an empty label) is refused, since a page's policy header is made of these origins. One with a user, a query, a fragment, a step up its path (`..`, also as `%2e`) or a backslash signals `wire-asset-error` in `make-wire-endpoint` (restarts `use-value`, another URL, and `continue`, leave the asset out), and so does a server path or a `data:` URL. The report names the asset and not the URL. A view leaves such an entry out of what it was told.
- Every attached view of 1.2 is told the whole table, also one that may only read or shows only a part. The wire cannot see a secret in the path of a URL: declare only what every view may load.

**The source of a drop.** The rules of a run judge a drop by the node that is dragged, when they know it. An event may say its handle:

```json
{"id":3,"commit":7,"handle":4,"event":"drop","payload":[[{"$kw":"item"},"a"],{"$kw":"after"},"b"],"source":5}
```

- The source is a node the view was sent and still has. An event that names another is refused `gone` and does not reach the program; sent again it is refused again.
- In Lisp `(wire-view-drop view source-path target-path payload position key)` makes the drop, and says the source when the run is of 1.2. After a new run the source of a drop that waited is found again by its key path, as its target is; without it the drop is `gone`.

## Wire 1.3: where nodes go

A view that solves no constraints, such as one in another language, reports the sizes of its containers as facts, and the run solves for it. One message brings the answer:

```json
{"type":"layout","commit":12,"rectangles":[[5,[0,0,180,400]],[7,[188,0,712,352]]]}
```

- A row is a handle and left, top, width and height: integers of less than 2^53, the last two not negative, relative to the top left corner of the node's own container. A message names the nodes whose place is new; the others stay where they are.
- `commit` is the tree they are for. The frame of it was sent before. A layout is no commit, so other views are sent nothing for it, and it is not acknowledged.
- It is said only on a channel whose `hello` has `minor` 3. An end of an earlier minor gets the texts it got before.
- A view ignores a handle it has no node for, and a whole message for a commit it does not have. A message with a number that is not as above is `malformed`, and nothing of it is taken.
- **Said again.** After the first `ack` on a channel and after a `resync` the view may have none, and the run says every one. By the first `ack` it has heard the facts, which a view says again on each return.
- **A slow view.** The run sends a `ping` behind each layout and no other layout before its `pong`. What comes meanwhile waits, and a newer rectangle of a node takes the place of the older. So a view that lags in a drag gets the last rectangles and not each one between. A view end only has to answer `ping`, as before.

**In Lisp, the run end.** ui-wire solves nothing and does not depend on [ui-layout](https://github.com/egao1980/ui-layout). `:after-turn` is a function called on the UI thread after messages were handled or frames were written, once for all of them. It is given the views that have lost their rectangles.

```lisp
(defvar *layouts*)
(defvar *endpoint*
  (ui-wire:make-wire-endpoint
   *run* :after-turn (lambda (lost)
                       (dolist (view lost)
                         (ui-layout:repeat-view-layouts *layouts* view))
                       (ui-layout:update-view-layouts *layouts*))))
(setf *layouts* (ui-layout:make-view-layouts
                 *run* (lambda (view commit rectangles)
                         (ui-wire:wire-send-layout *endpoint* view commit rectangles))))
```

Set `*layouts*` before the endpoint takes a view. `(wire-send-layout endpoint view commit '((5 0 0 180 400)))` returns true when the view is told, now or after its `pong`. It is `NIL` for a view that is away, that is of an earlier minor, or that has not said its first `ack` on this channel; one of 1.3 is among the lost ones later.

**In Lisp, the view end.** `(make-wire-view :minor 3 …)` and `(wire-view-rectangle view key-path)` → `(left top width height)`, or `NIL` when nobody said. The rectangle goes with its node.

## The conformance suite

`tests/conformance/` is data. It is the same for every implementation of an end, in any language.

- `protocol.json`: the version, the message table (each key in the order it is written), the reserved types, the reasons, and the admission table: what an end does with a message of a type in a state.
- `run/*.json`: 26 scripts for an implementation of the **run end**. The suite plays the view. New in 0.11.0 is `return-unread`; a run end that answers a view with no commit and no `ack` with the ops since the last frame it sent, as ui-wire did before, fails it.
- `view/*.json`: 26 scripts for an implementation of the **view end**. The suite plays the run. New in 0.12.0 is `return-report`; a view end that says on a return only what it noted while away, as ui-wire did before, fails it. The ten whose `setup` has a `minor` are of wire 1.1; an end of 1.0 leaves them out.
- `1.2/run/*.json` and `1.2/view/*.json`: 6 and 6 scripts of wire 1.2, for an end that speaks it. They are in their own directory, so an earlier end plays the same files as before.
- `1.3/run/*.json` and `1.3/view/*.json`: 5 and 5 scripts of wire 1.3, in the same way.
- `gallery/*.json`: 12 more scripts for a view end, programs of a gallery run with their scripts: ten of ui-protocol's, and `workbench` and `dialog` of ui-layout's (0.11.0). They have the frames of the whole vocabulary; the scripts of `view/` use four classes.
- `values.json`: the value table as vectors, for the codec of an end.

`(conformance-scripts)`, `(conformance-scripts :minor 2)`, `(conformance-scripts :minor 3)`, `(conformance-gallery-sessions)` and `(conformance-value-vectors)` give their pathnames.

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

### The value vectors

`values.json` has three arrays. `json` is always a string: the JSON text of one wire value.

- `both`: `{"json", "is"}`. The end reads the text as what `is` says, and writes that value as this JSON again. Compare JSON values, not texts: an end may write a number or an escape another way.
- `read`: `{"json", "is"}`. The end takes it, and would write the value in another form.
- `refused`: `{"json", "reason"}`. The end refuses it. `malformed` holds for every end. `unknown-symbol` is a symbol that does not exist where it is read; what an end without Lisp symbols does is under "What an end that is not Lisp does".

`is` is an array, a kind and what belongs to it:

| `is` | Value |
|------|-------|
| `["nil"]`, `["true"]` | NIL, T |
| `["string", s]`, `["character", s]` | the text |
| `["integer", s]`, `["float", s]` | the number in decimal, a string: no reader of the file rounds it |
| `["ratio", n, d]` | two integers as above, in lowest terms, `d` above 0 |
| `["keyword", name]`, `["symbol", package, name]` | the names as Lisp has them, `"ON-CHANGE"`; the package is null for a symbol without one. An end that keeps names as the wire writes them compares by the name rule: lower case on the wire is upper case in Lisp, and what follows a `|` is exact |
| `["list", …]`, `["vector", …]` | descriptions of the items |
| `["cons", a, b]` | descriptions of the two parts; `b` is no list |

### The gallery sessions

A session is a script as any other, and one player plays them all. It needs two things more of a view's harness: the `setup` key `reported`, and `tree` in a `state` step, which the last step names. They were recorded by `ui-wire/sessions`: `(ui-wire.sessions:write-gallery-sessions)` writes them again, `(record-gallery-session :form)` returns one as data, and a name that is no session signals `gallery-session-unknown` (`use-value`: another name). Their views are of wire 1.0.

`workbench` and `dialog` have a class of another library, `ui-layout:constrained`, with constraints among its props, and the sizes a view reports as facts (`do` `fact`). The names of some constraints are symbols of the package `ui-layout/gallery`. An end takes `ui-layout` and `ui-layout/gallery` into its list of packages (below) and shows the node's children as best it can. In Lisp, load the system `ui-layout/gallery` first, or these are unknown symbols and both scripts fail. The rectangles that the constraints give are in neither session: a view of 1.0 is not told them.

### What an end that is not Lisp does

- **Classes and packages.** It has no packages to look a symbol up in, so it carries a list of those whose classes it takes: `ui-protocol`, and the libraries it has widgets for. A `create` of a class of another package is malformed: answer `error` `malformed`, leave the frame out and `resync` (`view/unknown-message.json`). A class it does not know of a package on its list is none: show it as best it can, with its children. The wire does not send the list.
- **`null` and `false`.** NIL is written `null`. An end takes `false` for it and never writes it.
- **Numbers.** An integer and a float are two kinds here (`2` and `2.0`). An end whose language has one number type, such as JavaScript, cannot keep them apart, and may write `2` where it read `2.0`; it passes the vectors but for that kind. So a program takes an integer where an event reports a real: a slider's `change`.
- **A `welcome` with no frame** leaves the view without a commit, and its next `hello` says none (`view/hello.json`).
- **Over a WebSocket** the subprotocol is `ui-wire.1`.

### Running the scripts against an end in another language

Two programs take part. The **player** reads a script, plays the steps in order and compares what comes back with the patterns. The **harness** owns the end under test and does for the player what does not go over the wire. There are two ways to have them:

- **The Lisp player with a harness in Lisp.** The player is `run-conformance-script`. Write a class with methods on the six generic functions below; `conformance-connect` returns a `wire-channel` to the other process (`make-stream-channel` over its standard output and input, or a class of your own for a socket). The harness also needs a way of its own, outside the wire, to tell that process to do a `do` step, to report its state and to say that it is quiet.
- **A player of your own**, in the language of the end. It has to do what this section says, patterns included. The scripts are plain JSON.

| Generic function | The harness |
|------------------|-------------|
| `conformance-connect` | opens a new channel to the end and returns the suite's end of it. A view end says `hello` on it before this returns |
| `conformance-break` | drops the channel, with no `bye` (`{"do": "break"}`) |
| `conformance-do` | performs any other `do` step |
| `conformance-settle` | returns when the end is quiet (see below) |
| `conformance-state` | returns the state of a view end |
| `conformance-close` | releases the end, once, when the script is over |

**1. Make the end** as the member `setup` of the script says. It is optional, and so is each key in it.

| End | Key of `setup` | Value |
|-----|----------------|-------|
| run | `view-access` | a name: `"read"` (events are refused `denied`) or `"none"` (no view may attach) |
| run | `token` | a string. The run accepts only a hello with this `token`, and takes its `principal` from that hello. Without the key every hello is accepted |
| run | `away-timeout` | seconds after which a view that is away is given up |
| run | `commit-history` | how many commits the run keeps to answer a return or a `resync` with `ops`; before them it answers with the `tree` |
| run | `assets` | `[[name, url], …]`, the assets the program declares. Only scripts of 1.2 have it |
| view | `id` | the view id to ask for, a wire value |
| view | `class` | the view class, a name |
| view | `principal` | a name string or `[kind, name]`, as in `hello` |
| view | `token` | the `token` of its hello, a string |
| view | `minor` | the minor of wire 1 the script is of, a number. The hello has to say it, so an end that speaks an earlier one leaves the script out. An end that always says its minor has nothing to do with the key |
| view | `pairing` | the pairing code the person typed, a string. Its first hello says it |
| view | `catalog` | the classes it says it knows, an array of names: `capabilities.catalog` of its hello. Only scripts of 1.2 have it |
| view | `versions` | the majors it speaks, an array of numbers |
| view | `reports` | `[[event, prop], …]`, two names each: `[["change", "value"]]` says that the first payload value of `change` is the new `value` of the node, so the view shows it at once. Without the key no event reports a prop |
| view | `reported` | `[[class, event, prop], …]`, by class (`"ui-protocol:text-input"`): the same for the nodes of one class, as `:reports` of `make-wire-view` takes it. Only the gallery sessions have it, and an end that knows from its own table what each class reports has nothing to do with it |

A run end runs the conformance program, which the contract specifies: a window with a name field, a save button, a counter and an ask button.

**2. Play the steps.** Open the first channel, then play each step and settle after it.

`expect`, `expect-none` and `expect-closed` **read the channel without waiting**. An answer that comes a moment later is taken for silence. So settling must block until the end under test has handled everything it was sent, has written every answer, and those answers can be read at the suite's end. For an end in another process that means a question and an answer outside the wire, after what was sent has arrived there; a fixed pause is not enough. For a run end it includes the commit: program messages and events are handled, and the frames they cause are written. For a view end it includes the one `ack` that ends a batch. Settling after *every* step matters, since a view acknowledges what it handled together. A refusal is no error here: the view is `detached` and the script goes on.

| Step | The player |
|------|-----------|
| `{"send": MESSAGE}` | puts the remembered values in the place of each `$ref` and writes the message as one JSON text. When MESSAGE is a JSON string, its characters are the text, sent exactly as they are and not as a JSON string: `{"send": "this is not JSON"}` sends `this is not JSON`. A channel the end has closed is no failure here |
| `{"expect": PATTERN}` | takes one message and compares. Nothing there, or a closed channel, is a failure |
| `{"expect-none": true}` | fails when a message waits. A closed channel passes |
| `{"expect-closed": true}` | passes when the end has closed the channel **and** every message before that was taken. A message that still waits is a failure, and so is an open channel |
| `{"do": OP, …}` | has the harness do OP (3) |
| `{"state": {…}}` | asks the harness for the state and compares the keys the step names (4) |

**3. The `do` steps.**

| End | `do` | Members | Does |
|-----|------|---------|------|
| run | `message` | `message`: a wire value | sends the decoded value to the program |
| run | `advance` | `seconds`: a number | moves the run's clock |
| run | `quit` | | ends the run |
| run | `layout` | `rectangles`: rows as in the message `layout` | the program puts these nodes there: every view is told, for the tree as it is now. The harness keeps the last rectangle of each node, and says all of them to a view that has lost its own. Only scripts of 1.3 have it |
| view | `fire` | `path`: an array of keys; `event`: a name; `payload`: an array of wire values, optional | the user acts on the node at the key path |
| view | `drop` | `source`: the key path of the node that is dragged; `path`: that of the node it is dropped on; `payload`: `[drag]`, or `[drag, position, key]` | the user drops one on the other: the event `drop` with that payload, position `on` and key null when they are left out. Only scripts of 1.2 have it |
| view | `resend` | `id`: a number | sends an event again under its id, also one that has its result |
| view | `note` | `path`; `data`: a flat array, name and wire value in turn | notes restoration state for a node |
| view | `fact` | `name`, `value`: wire values | reports a view fact |
| view | `close` | | closes the view on purpose |
| both | `break` | | the channel drops without a `bye` |
| both | `connect` | | a new channel, on which the next steps are played |

**4. The state** of a view end is one JSON object. Only view scripts have `state` steps.

| Key | Value |
|-----|-------|
| `link` | `"away"`, `"connecting"`, `"connected"` or `"detached"` |
| `commit` | the commit of the last frame applied; null before one |
| `run` | the run id of the last `welcome`; null before one |
| `view` | the view id, a wire value; null while the view has none |
| `outbox` | the ids of the events that wait for the link, in order: `[2, 3]` |
| `results` | every result taken since the view was made, once each, in the order it came, local ones (`gone`) included. The objects of a `results` message: `{"id": 2, "status": "refused", "reason": "disabled", "text": "…", "current": …}`; `id` and `status` always, the others when the result has them |
| `rules` | the offline table the run sent last, the objects of a frame's `rules` in its order: `[{"handle": 2, "event": "change", "offline": "queue"}]`; `[]` when it is empty |
| `assets` | `[[name, url], …]`, the assets it can load, in the order of the last `welcome`. Only scripts of 1.2 name it |
| `classes` | `[[class, [ancestor, …]], …]`, for the classes in its tree the run told of. Only scripts of 1.2 name it |
| `rectangles` | `[[path, [left, top, width, height]], …]`, for the nodes in its tree the run said a place of, in tree order. Only scripts of 1.3 name it |
| `tree` | what the view shows, an array of root nodes; `[]` before the first tree |

A node of `tree` is an object with exactly these members:

```json
{"class": {"$sym": "ui-protocol:window"},
 "key": "w",
 "props": ["title", "Conformance", "on-close", null],
 "children": [{"class": {"$sym": "ui-protocol:text"}, "key": "count", "props": ["string", "0"], "children": []}]}
```

`class` and `key` are wire values. The key of a node came in the `keys` of the frame that created it. `props` is a flat array, a prop name and its wire value in turn. The children are in the order they are shown.

A step of `run/` and `view/` never names `tree`; the last step of a gallery session does, in full. The others name two things the player looks up in it:

- `values`: `[[key-path, prop, value], …]`. The node at the key path exists and the prop matches the value, a pattern. A prop the node does not have is null.
- `missing`: `[key-path, …]`. There is no node at the key path.

A key path is the array of keys from a root node down: `["w", "name"]` is the child `"name"` of the root `"w"`. Every other key of the step is a pattern for the member of the state with that name.

**5. The report.** The player stops at the first step that fails. The end conforms to wire 1.0 when every script of its side without a `minor` passes, to 1.1 when those with `minor` 1 pass too, to 1.2 when those of its side in `1.2/` do as well, and to 1.3 with those in `1.3/`. The scripts see the wire only. That a view shows neither its code nor its token, in a log, an error or its state, is a rule they cannot check: test it in the end's own language.

In Lisp `(ui-wire.conformance:run-conformance-script pathname)` plays a script against the reference end, and `:harness` puts another end under test. `conformance-report-passed-p` says whether it passed; `conformance-report-failures` has `(:step N :expected E :got G)`, steps counted from 0. `G` is the message or the state as JSON. For an `expect` it is `NIL` when nothing came and `:CLOSED` when the channel is closed. It is a string, the text of the error, when a method of the harness signalled or the step is of no known kind.

## Without a thread: a post channel and a view end in JavaScript (0.16.0)

Where a run cannot have a thread of its own (a Lisp image in a web worker, behind `postMessage`), the host calls the run once for each message that arrives. Two pieces serve that.

**A post channel.** `(make-post-channel post &key on-close max-inbox-size)` is a `wire-channel` whose sending side is your function and whose receiving side you feed:

```lisp
(defvar *posted* '())
(defvar *channel* (ui-wire:make-post-channel (lambda (text) (push text *posted*))))
(defvar *connection* (ui-wire:wire-accept endpoint *channel*))

(defun on-message (text)                    ; called by the host, once per message
  (ui-wire:post-channel-deliver *channel* text)
  (ui-wire:wire-pump endpoint)              ; judge it: events go to the run
  (when (ui:ui-run-live-p run) (ui:ui-step run))
  (ui-wire:wire-pump endpoint)              ; send the results and the frame
  (shiftf *posted* '()))                    ; newest first: what to post back
```

`post-channel-deliver` returns true when the text was taken, and `NIL` when the channel is closed or its inbox is full (`max-inbox-size` characters waiting, 4194304 by default): a peer that sends faster than the run reads loses messages and resyncs, it does not grow the image. `channel-send` on a closed channel signals `wire-channel-closed`. `on-close` is called once, when the channel closes. No thread is made by any of it.

**A view end in JavaScript**, in `js/`, with no dependency:

- `wire-view.js`: the view end of the wire with no DOM in it (module `WireView`, for a page, a worker or Node). It keeps the tree, the rules of the admission table, events and their results, acks, resync, returns, facts, assets and rectangles. `new WireView(options)`, `view.connect(channel)`, `view.pump()`, `view.fire(keyPath, event, payload)`, `view.tree`, `view.onchange`. `WireView.portChannel(post)` is the channel for a `postMessage` port: `channel.deliver(text)` when a message comes.
- `dom-view.js`: `WireDom.mount(view, element)` draws the tree as DOM and turns clicks and input into events. It draws `window`, `stack`, `text`, `heading`, `button`, `link`, `text-input`, `number-input`, `slider`, `checkbox`, `switch`, `select-input`, `progress`, `separator`, `item-list`, `details` and `code-block` of ui-protocol. Every other class (tables, trees, menus, tabs, dialogs, alerts, radio groups, split panes, canvas, `ui-layout:constrained` and the rest) is drawn as the nearest class above it that the run told of and it knows, else as a plain box with its children. It solves no layout and does not place nodes by the rectangles of wire 1.3.
- `run-conformance.js`: a player of the view scripts for it. `node js/run-conformance.js` plays `view/`, `1.2/view/`, `1.3/view/` and `gallery/`: 49 scripts, and all 49 pass (wire 1.3). They check `wire-view.js`; what `dom-view.js` draws is not under test here.

A page that uses both, with the run in a web worker: `harness/wasm-pages` of [cl-stack-demos](https://github.com/egao1980/cl-stack-demos).

## Tests

```sh
node js/run-conformance.js        # the JavaScript view end against the view scripts
```

```lisp
(asdf:test-system "ui-wire")
(asdf:test-system "ui-wire/ws")   ; real sockets on 127.0.0.1
```

## License

MIT, see [LICENSE](LICENSE).
