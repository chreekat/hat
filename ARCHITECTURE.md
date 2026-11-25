# Hat Architecture

How Hat is laid out, and why. It started as a sketch that committed early
to the few decisions that ripple widely (process model, concurrency
substrate, interface boundaries) and deferred the rest; it now describes
the build as shipped, with the reasoning kept where it still explains the
shape. It is a *guide*, not a spec: when the code and this doc disagree,
fix whichever is wrong.

Some claims carry a tag from the design phase: **(verified)** against the
upstream tmux source or the author's config, **(inferred)** from how tmux
works and standard Haskell practice.

## Guiding principles

These come from `~/.claude/CLAUDE.md` and
`~/.claude/architecture-defaults.md` — repeating them here so they're
load-bearing in design choices, not just in code review.

- **Functions are the unit of organization.** Types and records grow on
  demand around functions, not before them.
- **Pass dependencies as arguments.** No reader monads layered "just in
  case." Most code is plain `IO` over concrete handles passed in.
- **Small monad stacks.** If a function doesn't need a stack, don't give
  it one.
- **No test-only typeclasses or mock seams.** Find pure logic, test it
  directly. Integration tests hit real PTYs and real sockets.
- **BDD milestones.** Each step delivers a demoable behavior.
- **TDD.** Failing test first, even when the test is a one-line property
  check on the emulator parser.

## What this doc commits to

1. **Server/client split over a Unix domain socket.**
2. **Custom wire protocol** carried over a schema-based encoding (see
   "Wire protocol shape" for the CBOR proposal) — not tmux-compatible
   on the wire, but with explicit back-/forward-compat machinery from
   day one.
3. **STM for the session/window/pane tree**, with a global
   render-generation `TVar` that renderers wait on (STM `retry`).
4. **One reader thread per PTY, one reader thread per client connection,
   one renderer thread per attached client.** Green threads by default;
   bound threads only where a specific FFI or syscall demands it.
5. **The terminal emulator is wrapped, not written from scratch (yet).**
   Strangler pattern: start by binding to a mature implementation in
   another language (`libghostty-vt` via FFI), behind our own
   narrow Haskell interface. A pure-Haskell emulator can grow inside
   that interface later if and when it's worth it.
6. **Megaparsec** for the config-language, command-language, and
   format-string parsers.
7. **Pure parsers and evaluators** for all three languages above.
8. **No effect system.** `IO` and concrete records; revisit if pain
   appears.
9. **Modern Haskell record style.** `NoFieldSelectors` +
   `OverloadedRecordDot` + `DuplicateRecordFields` everywhere. Field
   names are short and unprefixed; access is `server.sessions`,
   `pane.pty`. CLAUDE.md and architecture-defaults both call for this.

## Compatibility (first-class)

Hat exists to keep running programs alive across upgrades: detach and
reattach, continuous persistence, and in-place `hat restart`. Each of those
means **bytes written by one version of the binary are read by another**, so
the goal is that *any* version can hand off to *any* other, newer or older:

- **Back-compat**: a new build reads what an older one wrote — an older
  server's wire, an older store, an older reload handover.
- **Forward-compat**: an older build reads what a newer one wrote — so a
  downgrade, or a client older than its server, works too.

Pre-1.0 we break the *payloads* freely; what never ships without it is the
*substrate* — versioning plus tolerance — on every boundary where one
binary version's bytes are read by another, from the day that boundary is
introduced:

- **Client↔server wire** (`Hat.Transport.Wire`): each greeting exchanges wire
  versions and both peers speak `min` of the two (`negotiate`); the
  acceptance window is every version ≥ the floor (4), forever, in both
  directions. Append-only CBOR tags with unknown-tag tolerance; leaves
  evolve by tolerant append under dialect levels, encoded per peer
  (`encodeServerMessageAt`). Golden-byte and dialect corpus tests are the
  contract. See "Wire protocol shape".
- **Persistence store** (`Hat.Server.Persist`): additive columns, per-row
  `extra` JSON, reads default anything absent — see "Compatibility is the
  schema" below. Both directions hold.
- **In-place reload handover** (`Hat.Server.Reload`): a frozen envelope with a
  version-independent cleanup core around an era-tagged payload. A build
  reads and migrates every *older* era, but not a newer one: the running
  server asks the target build which eras it reads and refuses a reload it
  could not adopt, so a downgrade across an era bump takes a full stop and
  a restore from the store. See "In-place reload".

A format that skips the substrate can orphan a running program or corrupt a
store on the next upgrade — the exact failure the substrate exists to prevent.
The contributor-facing rules and the list of boundaries live in `CLAUDE.md`.

## Process architecture

There are exactly two kinds of process: **server** and **client**. They
communicate over a Unix domain socket in `$TMUX_TMPDIR/hat-$UID/` (or
`/tmp/hat-$UID/` if unset). **(verified — this mirrors tmux exactly and
matches the FEATURES.md P0 commitment.)**

```
+------------------+            socket          +----------------+
|    hat server    | <----------------------->  |   hat client   |
|                  |                            |                |
|  - owns PTYs     |    framed binary msgs      |  - raw TTY     |
|  - emulator      |                            |  - bytes in/out|
|  - state tree    |                            |  - resize evts |
|  - cmd engine    |                            |                |
+------------------+                            +----------------+
        ^
        | spawned children
        v
   /bin/sh, vim, ...
```

The server is started lazily on first `hat` invocation if not already
running, exactly like tmux. **(inferred — matches `-N` semantics in
tmux(1).)**

A client is *thin*: put the terminal in raw mode, register `SIGWINCH`,
shuttle bytes between the socket and `stdin`/`stdout`, exit on detach.
Almost no logic lives there. **(inferred.)**

### Why one process per role

- We want detach/reattach for free: if clients hold any state, reattach
  is a sync problem. Make clients stateless.
- Multiple simultaneous clients on one session (P0 in FEATURES.md) is
  trivial when the server owns everything and clients are renderers.

### What we deliberately don't do

- **No tmux protocol compatibility.** We own both ends. Inventing our
  own typed protocol is much cheaper than reverse-engineering theirs,
  and tmux's `tmux-protocol.h` is not stable across versions anyway.
- **Control mode (`hat -C`) speaks tmux's text protocol** — reply blocks,
  notifications, `%output` with flow control, `%exit` — because that
  protocol *is* the interface its users (iTerm2, scripts) program against.
  The client process only relays lines; the server owns the protocol
  (`Hat.Server.Control`). Listed P3 in FEATURES.md.

## Rex attach mode

`hat attach --rex <socket>` makes the client process a client of a
[Rex](https://www.superlogical.com/rex) server instead of a hat server. Rex
ships terminal *state* (a libghostty snapshot, then the raw pty stream) and
a layout, not frames, so in this mode the client emulates and draws
locally. It shows one session's active window, read-only: it sends no
input and asks for no sizes, so each pane's terminal keeps the size its
owner gave it and is clipped or padded to its place.

- No hat server is involved, and Rex panes never enter a hat session. What
  Rex calls a block is a pane here wherever one is shown; things tmux has
  no word for keep Rex's (a floating layer).
- The client still holds no durable state: a reattach starts over from
  fresh snapshots.
- The protocol codec is the pure `Hat.Rex.*` modules, split by protocol
  layer (control messages, session view, data handshake, terminal
  stream). Nothing in them depends on `Hat.Client.Rex`.
- `Hat.Rex.Session` is the client's state as a pure machine: it takes the
  server's events and views and says what to do (fetch the view, open or
  close a pane's stream). The view is only ever replaced whole by a newer
  revision; events say that it changed, not how. A view asked for and not
  answered within 30 s ends the attach with an error.
- `Hat.Rex.Layout` turns a window's split tree, given in fractions, into
  cell rectangles with exactly one border cell between the sides of a
  split. `Hat.Rex.Compose` draws the frame from those with the scene,
  compositor and status formats the hat server draws its own windows
  with, under hat's default options: Rex mode reads no hat or tmux
  configuration.
- `Hat.Rex.Pane` is one mirrored pane's life as a second pure machine:
  told of its ticket, of each thing its stream's thread says, and of that
  thread's end, it says whether to start a stream, wait and ask again, or
  rest on a reason. One total function reads every way a data connection
  can end. A stream is asked for again only when it had given its snapshot
  or was refused as still held, a bounded number of times in a row with a
  growing wait; the count starts over once a stream has lasted. A pane at
  rest always draws why. A pane with nothing to show waits only so long:
  30 s for its ticket, 10 s for its data connection's welcome, 300 s for
  its snapshot. Past a deadline its stream is stopped and the pane fails,
  saying which wait it was; it is not asked for again.
- Text from the server is drawn, and written to standard error, only as a
  `Hat.Printable`, which nothing but the sanitiser makes.
- `Hat.Client.Rex` is the shell around them, and decides nothing. One
  thread follows the session: it takes the server's messages and what
  every other thread says, steps the two machines and carries out what
  they call for, so the order of an attach's requests depends on the
  server's messages alone, which is what lets a recorded attach be
  replayed. Each stream of a pane has a thread holding its data connection
  and its libghostty terminal, born from the server's snapshot
  (`Emulator.fromSnapshot`) and fed the stream as it is
  (`Emulator.feedMirror`). The control reader, the stream threads and the
  waits all run in one `Hat.Scope`: none outlives the attach, and each
  one's end reaches the follower as a value that tells a stop the
  follower asked for from a death of any other cause. The control
  connection is not resumed, so losing it ends the attach.
- Rex endpoints are a transport decision apart from hat's own wire, which
  stays Unix-socket only. Today a Rex endpoint is a Unix socket too, spoken
  to through the `websockets` library; a `wss://` endpoint would add a TLS
  client beside it.
- `HAT_REX_LOG=<dir>` records an attach in the layout of the scenarios
  under `test/fixtures/rex/`: `control.jsonl` (one control message per
  line, tickets and reconnect tokens redacted) and, for each data
  connection, `stream-<n>.bin` (its bytes) with `stream-<n>.jsonl` (its
  channel nonce and where each message ended), `<n>` being the id of the
  `data.connect` request that opened it.
- Two suites exercise the wiring. The default one runs the real binary
  against `Hat.Rex.ReplayServer`, which replays a recorded scenario and
  knows nothing of the protocol. `hat-rex-live` drives a real Rex server
  and is opt-in (`HAT_REX=1`, `HAT_REX_BIN`); it is also how a scenario is
  recorded (`HAT_REX_CAPTURE`).

The boundary's compatibility rule is in CLAUDE.md's table.

## Concurrency model

Haskell's strength here. The shape:

- **Server state** lives in `TVar`s under a top-level `ServerState`
  record. Sessions, windows, panes, options, key bindings, paste
  buffers — all under STM.
- **Each pane has its own PTY reader thread** that reads bytes off the
  PTY master fd and feeds them into that pane's emulator. The emulator
  is *not* under STM: libghostty holds the grid behind a per-pane
  `MVar` lock (see "Threading and callback re-entrancy"), so a feed is
  atomic and snapshots read only between whole operations. The reader
  bumps the `dirty` generation after each feed.
- **Each pane has its own writer fd** — when the input router decides a
  keystroke goes to a pane, it writes to that PTY directly. No queue
  needed; the OS pipe is the queue.
- **Each attached client runs three threads:** a *socket reader*
  (`inputLoop`) that parses incoming messages (keys, resize, command
  requests) and executes any commands synchronously, a *renderer*
  (`renderLoop`) that wakes on a single global `dirty` generation `TVar`
  (STM `retry`, not a per-client broadcast `TChan`) and re-renders the
  visible panes + status line + overlays into output bytes, and a
  *socket writer* (`withClientWriter`) — the only thread that writes the
  client's socket. Everything sent to a client (frames, replies, bells,
  farewells) is queued on its bounded `Outbound`, so a client that stops
  reading stalls nobody else (`Hat.Server.ClientIO`, Note [Falling
  behind]). The wake gate is `awaitRenderable`: a renderer runs only
  once `reconciled` has caught up to `dirty`, no user-command batch is
  open (`commandDepth`), and the client has room for another frame, so
  it never paints a frame whose panes the resize pass hasn't reached
  yet.
- **One server-wide reconcile loop** (`Hat.Server.Resize`) is the sole
  writer of `pane.size`: it walks the layouts after each dirty bump,
  resizes emulator before PTY, and advances `reconciled`. Commands that
  must observe a completed resize wait on the same generation.
- **Threads are the queues.** Tmux has per-client command queues plus a
  global one for the config (`cmd-queue.c`, `cfg.c`), with `if-shell`
  parking its queue item on a job callback. Hat gets the same semantics
  from its threads: the config/startup thread *is* the global queue (an
  `if-shell` condition blocking it *is* a parked item — green threads
  make that free), and each connection thread is that client's queue.
  What threads alone don't give is cross-flow *ordering* at startup;
  that is the `StartupPhase` machine (`LoadingConfig → Restoring →
  Ready`, landed exception-safely by `finallyReady`) plus the autostart
  barrier — `startupGate` holds the client that spawned the server until
  `Ready` (tmux's `cfg_client_done`), while a client the config itself
  spawned (a nested `hat run` in an `if-shell` condition) is served
  during `LoadingConfig`, so the config can never deadlock on its own
  child. **(shipped.)**
- **`async`** ties the renderer's lifetime to the client's:
  `withAsync (renderLoop …) (\_ -> inputLoop …)`, so detach cancels the
  renderer. **(shipped.)**

### Green threads vs. OS threads

When this doc says "thread" it means **green thread** (`forkIO` /
`async`) unless specifically noted. GHC multiplexes them onto a small
pool of capabilities (OS threads), one per RTS capability. We rely on
the IO manager to make `read`/`write` on PTY fds, sockets, and signal
delivery cooperative.

**Bound threads (`forkOS`) — only where needed.** A bound thread is
pinned to one OS thread for its lifetime. Use cases that *might* apply:

- **FFI calls into libraries with thread-local state.** libghostty-vt holds
  all state on the terminal handle, not in TLS — so plain green
  threads are fine. **(verified by reading the libghostty-vt headers; the
  API takes the terminal handle everywhere, no `pthread_self()`-like calls.)**
- **Signal handling that must run on the main OS thread.** GHC
  install-once handlers don't care, but if we ever sigwait or call
  `signal()` directly we want the main thread, which is bound by
  default.
- **Calling libraries that require "same thread for init and use"**
  (GUI toolkits, mostly). N/A for Hat.

`safe` FFI calls release the RTS so other green threads keep running;
this is the default we want for `ghostty_terminal_vt_write` because callbacks
back into Haskell would otherwise deadlock on the capability lock.
`unsafe` FFI is faster but blocks all green threads on that capability
for the duration — only for very short C calls.

**Current verdict**: no bound threads needed. Revisit if profiling or
deadlocks suggest otherwise. **(confirmed in the shipped build: no bound
threads needed.)**

### STM granularity

Shipped fine-grained: each mutable field of `ServerState` / `Session` /
`Window` / `Pane` is its own `TVar` (name, layout, active pane, MRU
stacks, option overlays, …), so a transaction touches exactly what it
reads. The grid never entered STM at all — it lives in libghostty on
the other side of the FFI, guarded by the emulator's `MVar`.

### What lives outside STM

- The emulator itself: the libghostty terminal handle, one `MVar`-locked
  handle per pane.
- PTY reader and writer fds (file handles are themselves stateful).
- Socket connection handles.
- The renderer's last-frame cache (per client — for delta encoding).
- Logs.

## Module map

The layering below is what shipped. The server grew in two moves: first
it consolidated into one large `Hat.Server`, then it was cut into a
family of parallel `Hat.Server.*` siblings around a thin `Hat.Server`
top (accept loop, lifecycle, spawn/attach orchestration). The *layering
discipline* held throughout — pure lower layers, an `IO` server on top,
the emulator and wire behind narrow seams. Modules at lower layers don't
import higher ones, and two siblings carry an extra rule: `Conn` and
`Dispatch` never import each other — a key binding reaches the command
engine through a `Dispatch` record of handles, which is what breaks the
keys→commands cycle.

```
  Main (app/Main.hs)                          -- CLI entry, server vs client mode
  +-----------------------------------------+
  |  Hat.Server                             | -- wiring: accept loop, lifecycle,
  |                                         |    spawn/attach orchestration
  +-----------------------------------------+
  |  Hat.Server.Conn / .ClientIO            | -- a connection's life; output choke point
  |  Hat.Server.Dispatch / .Command.*       | -- command table + per-area impls
  |  Hat.Server.View / .Render / .Toast     | -- tree -> frames -> DrawOps; toasts
  |  Hat.Server.Pane / .Resize              | -- pane lifecycle; the reconcile loop
  |  Hat.Server.Overlay / .Prompt           | -- keyboard-grabbing overlays
  |  Hat.Server.PaneMode / .ModeKey         | -- a pane's mode stack; keys to a mode
  |  Hat.Server.CopyMode / .ViewMode        | -- copy mode over a frozen snapshot
  |  Hat.Server.ModeTree / .TreeMode        | -- tmux's list screens: choose-tree,
  |    / .Customize                         |    -buffer, -client, customize-mode
  |  Hat.Server.Editor                      | -- text in the editor option's program
  |  Hat.Server.Format / .FormatEnv         | -- #{...} engine; env construction
  |  Hat.Server.Layout / .LayoutString      | -- pane geometry + layout-string codec
  |  Hat.Server.Keys / .Keymap /            | -- key names; default binds;
  |    .Target / .Locate                    |    target lookup over the live tree
  |  Hat.Server.Mouse / .MouseIO           | -- mouse reports -> mouse keys (pure);
  |                                         |    placing, sending, dragging
  |  Hat.Server.Style / .ColorScheme        | -- style strings; light/dark palette
  |  Hat.Server.Snapshot / .Persist /       | -- persistence: capture+mirror+rebuild,
  |    .WindowStruct                        |    SQLite codec, shared tree-reader
  |  Hat.Server.Reload / .Handover          | -- in-place reload payload; adopt
  |  Hat.Server.Rebuild                     | -- rebuild a captured tree (restore, reload)
  |  Hat.Server.Hooks / .HookTypes /        | -- hook engine; hook state;
  |    .HookMonitor                         |    -B monitors + silence timers
  |  Hat.Server.Flash                       | -- prefix highlight on the active pane
  |  Hat.Server.Startup / .Mru / .Environ   | -- startup phases; MRU stacks; environ
  +-----------------------------------------+
  |  Hat.Model / .Ids / .Options            | -- sessions/windows/panes, IDs, options
  +-----------------------------------------+
  |  Hat.Term.Emulator / .Types            | -- the emulator seam: feed, snapshot, replay
  |  Hat.Term.Ghostty (.hsc)                | -- raw libghostty-vt shim binding + layouts
  |  Hat.Term.Cell                          | -- grid cell + style
  |  Hat.Term.HostProtocol                  | -- host-aware sequences libghostty can't answer
  |  Hat.Term.Pty / .Winsize (.hsc)         | -- forkpty, signals; winsize ioctls
  +-----------------------------------------+
  |  Hat.Transport.Wire                     | -- protocol types + CBOR framing
  |  Hat.Transport.Socket                   | -- Unix socket open/listen/accept
  |  Hat.Client / .Draw / .Tty              | -- client loop; DrawOps -> escapes; raw mode
  +-----------------------------------------+
  |  Hat.Command.Parser / .Arg              | -- pure (megaparsec); argv words, UTF-8 or raw
  |  Hat.Geometry / .Path / .Intern         | -- Size/Pos; path building; interning
  |  Hat.TextWidth / .Glob / .PtrEq         | -- wcwidth; fnmatch; identity equality
  |  Hat.Colour / .X11                      | -- tmux colour names, palette, escapes
  |  Hat.FuzzyMatch / .Debug                | -- fuzzy scorer; ghc-debug socket
  |  Hat.Log                                | -- structured JSON events
  +-----------------------------------------+
  |  Hat.Bench.*                            | -- benchmark fitting + reports (tools only)
```

Notable interface boundaries — these are where flexibility lives:

- **`Hat.Term.Emulator`** hides libghostty-vt (bound raw in `Hat.Term.Ghostty`)
  behind `newEmulator` / `feed` / `resize` plus read-only snapshot and
  replay accessors. The state machine is opaque;
  getting it wrong means replacing one module. **(the seam held — it survived
  swapping the whole backend from libvterm to libghostty-vt, bug 17.)**
- **`Hat.Term.HostProtocol`** owns the sequences libghostty *can't* answer
  because they need host knowledge (OSC 10/11 colors, mode 2031, tmux
  passthrough). Keeping them out of the emulator seam is what lets the
  emulator stay a pure wrap.
- **`Hat.Term.Pty`** hides `forkpty` / `ioctl` resize / read / write so
  the rest of the server never sees an `ioctl` number.
- **`Hat.Transport.Wire`** owns the on-wire format. Server and client both
  depend on it; nobody else does. Changing the wire = appending to this
  module's tag registries (or a new dialect level) + bumping
  `protocolVersion`, never reshaping what an older peer reads.
- **`Hat.Server.Format`** is a pure evaluator over a format env. The cache
  for `#(shell)` lives one layer up, wired in by the renderer.

### Mapping back to tmux source for sanity

Handy when cross-referencing behavior against upstream:

| Hat module                         | tmux file(s)                                  |
| ---------------------------------- | --------------------------------------------- |
| `Main` / `Hat.Client`              | `tmux.c`, `client.c`                          |
| `Hat.Server.Dispatch` / `.Command.*` | `cmd.c`, `cmd-queue.c`, all `cmd-*.c`       |
| `Hat.Server.Format` / `.FormatEnv` | `format.c`, `format-draw.c`                   |
| `Hat.Server.View` / `.Render`      | `screen-redraw.c`, `tty-draw.c`, `status.c`   |
| `Hat.Server.Keys` / `.Keymap` (+ `.Conn`) | `input-keys.c`, `key-bindings.c`, `key-string.c` |
| `Hat.Server.Layout` / `.LayoutString` | `layout.c`, `layout-set.c`, `layout-custom.c` |
| `Hat.Server.Target` / `.Locate`    | `cmd-find.c`                                  |
| `Hat.Server.Environ`               | `environ.c`                                   |
| `Hat.Server.PaneMode`              | `window.c` (`window_pane_set_mode` et al.)    |
| `Hat.Server.ModeTree` / `.TreeMode` | `mode-tree.c`, `window-{tree,buffer,client}.c` |
| `Hat.Server.Customize`             | `window-customize.c`                          |
| `Hat.Server.Editor`                | `spawn.c` (`spawn_editor`)                    |
| `Hat.Server.Snapshot` / `.Persist` | (no tmux analogue — native, vs. resurrect)    |
| `Hat.Model` / `.Options`           | `session.c`, `window.c`, `options.c`          |
| `Hat.Term.Emulator`                | `input.c`, `grid.c`, `grid-view.c`            |
| `Hat.Term.Cell` / `Hat.Server.Style` | `style.c`, `attributes.c`, `colour.c`      |
| `Hat.Term.Pty`                     | `spawn.c`, `osdep-linux.c`                    |
| `Hat.Transport.Wire`               | `tmux-protocol.h`, `proc.c`                   |
| `Hat.Server.ClientIO` / `.Outbound` | `tty.c` (`tty_block_maybe`), `control.c` (buffer marks) |
| `Hat.Client.Tty`                   | `tty.c`, `tty-keys.c`, `tty-term.c`           |
| `Hat.Command.Parser` (config too) | `cfg.c`, `cmd-parse.y`                        |

## Data types (sketched, grow on demand)

Per the rule "types are secondary artifacts" — these are *enough to
start*, not final.

Style: every module that defines a record uses

```haskell
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE DuplicateRecordFields #-}
```

so field names are short, unprefixed, and read with dot syntax. No
`paneFoo` / `sessionBar` prefixes. This is house *style*, not access
control: fields stay public. `NoFieldSelectors` only drops the
auto-generated accessor functions (removing Prelude-shadow concerns
with names like `id`), and `OverloadedRecordDot` makes `pane.pty` the
ergonomic access path. A type that must protect an invariant earns
privacy the normal way — an explicit module export list that hides its
constructor — never by leaning on these pragmas.

The shipped shapes (`Hat.Model`), abbreviated — the "grow on demand"
rule held, and each record has grown far past the original sketch:

```haskell
data ServerState = ServerState        -- ~30 fields now: MRU state, startup
  { sessions   :: TVar (Map SessionId Session)   -- phase, reload plumbing,
  , clients    :: TVar (Map ClientId Client)     -- option scopes, buffers, …
  , dirty      :: TVar Int    -- render generation; renderers wait on it
  , reconciled :: TVar Int    -- generation the reconcile loop has resized through
  , options    :: TVar Options
  , keymap     :: TVar Keymap
  , logger     :: Logger
  , ...
  }

data Session = Session
  { id         :: SessionId
  , name       :: TVar Text
  , windows    :: TVar (Map Int Window)   -- keyed by window index (sparse)
  , currentIx  :: TVar Int
  , windowHist :: TVar [Int]              -- MRU; see Hat.Server.Mru
  , ...
  }

data Window = Window
  { id       :: WindowId
  , layout   :: TVar Layout
  , panes    :: TVar (Map PaneId Pane)
  , activeId :: TVar PaneId
  , paneHist :: TVar [PaneId]             -- MRU
  , zoomed   :: TVar (Maybe PaneId)
  , ...
  }

data Pane = Pane
  { id       :: PaneId
  , pty      :: PtyHandle
  , emulator :: Emu.Emulator    -- libghostty handle, own MVar — not STM
  , size     :: TVar Size
  , mode     :: TVar (Maybe PaneMode)     -- Just = copy mode
  , ...
  }

newtype SessionId = SessionId Int   deriving (Eq, Ord, Show)  -- prints as "$N"
newtype WindowId  = WindowId  Int   deriving (Eq, Ord, Show)  -- prints as "@N"
newtype PaneId    = PaneId    Int   deriving (Eq, Ord, Show)  -- prints as "%N"
```

**Boolean blindness avoidance** (CLAUDE.md rule): `window-size`
resolves to `data WindowSizeMode = SizeLargest | SizeSmallest | SizeManual
| SizeLatest`, not an `Int`. `mode-keys` is `data ModeKeys = KeysVi | KeysEmacs`.

## Wire protocol shape

A length-prefixed framed stream of typed messages. The encoding is
**CBOR** (RFC 8949) via the `serialise` library — *not* `Data.Binary`,
because the stability-and-compatibility goal above wants unknown-field
tolerance baked into the format, and CBOR maps give us that for free.

Why CBOR over alternatives:

- **vs. `Data.Binary` / `cereal`**: those expose Haskell's structure
  raw on the wire. Adding a field is a breaking change; we'd write
  the version-negotiation machinery by hand.
- **vs. Protobuf**: protobuf has the same compat properties as CBOR
  (field numbers, unknown fields ignored) and is the right answer
  *if* we expect a non-Haskell client (a Rust TUI plugin, a Go
  automation driver). Today both ends are Haskell. Protobuf adds a
  codegen step, a less ergonomic mapping to ADTs (`oneof` is OK but
  not great), and a heavier dep tree, in exchange for cross-language
  capability we don't need. If that need ever appears, the wire shape
  here (envelope `{ version, payload }`) lets us swap encodings
  inside `Hat.Transport.Wire` without touching call sites.
- **vs. Cap'n Proto**: zero-copy reads are overkill at PTY message
  rates; the schema-and-tooling overhead isn't justified.
- **vs. MessagePack**: very similar to CBOR; CBOR has an RFC and
  cleaner Haskell tooling.

`serialise` is well-maintained (used by Cardano, among others). Its
Generic-derived instances are **not** used for the message types: every
cross-version shape is hand-encoded as a tagged list against an
append-only tag registry, because Generic ties the bytes to the Haskell
constructor and field layout (the cause of the era-4 wire incident — see
`CLAUDE.md`). Only frozen leaves such as `Size` and `Pos` still derive.

Message space (as it shipped — the sketch firmed up but kept its shape):

```haskell
data ClientToServer
  = ClientHello Hello            -- greeting record: version, term, env, size, cwd, intent
  | Input ByteString             -- raw bytes from the TTY
  | Resize Size
  | Command [[Text]]             -- pre-tokenised, one inner list per ';'-separated command
  | Detach

data ServerToClient
  = Welcome Text                 -- attached session's name
  | Draw [DrawOp]                -- screen update for this client
  | SetTitle Text
  | RingBell
  | Notify ByteString            -- pass a pane's OSC 9/777 notification to the outer terminal
  | Message Text                 -- toast (display-message)
  | DetachOk
  | CommandDone                  -- all replies for one Command were sent
  | ServerError Text
  | Exited                       -- the client's session is gone
  | ServerVersion Word16         -- the server's own wire version; see negotiate
  | RestartClient                -- re-exec yourself in place, keeping the attachment
  | RestartClientTo Text [Text]  -- the same, naming the session and MRU history to rejoin
```

Explicit non-goals — and where reality went further:
- No streaming JSON. Binary CBOR. Latency matters and the message set is
  fixed. **(held.)**
- The `Hello` greeting carries the client's protocol version, and the
  server answers with its own (`ServerVersion`); both then speak
  `min(client, server)` — `negotiate` accepts every version ≥ the floor
  (4), forever, in both directions, so version skew never breaks
  `restart-server`. Each top-level message type has an append-only tag
  registry and decodes into
  `Inbound a = Known a | UnknownTag Word | Malformed String`, so a build
  tolerates a newer peer's unknown messages instead of dying on them.
  Leaves (e.g. `Style`) evolve by tolerant append under *dialect levels*:
  new readers default what shorter lists omit, the server writes each
  client's negotiated level (`encodeServerMessageAt`), and every
  historical level's bytes stay pinned in the `WireSpec` dialect corpus.
  A retired message keeps its tag, its codec and its corpus vectors
  forever, and a build still answers it safely: hat no longer locks
  clients, but a client hands the terminal a `LockClient` from an older
  server asks for straight back (`LockDone`) and says why
  (`Hat.Client.declinedLock`), so it never sits waiting for a lock that
  does not run.
  The forward/backward-compat substrate promised under "Stability and
  compatibility" is in the wire from day one, not deferred.

`DrawOp` was the deepest interface decision in this layer. The options
weighed:

1. **Full-screen pixel-grid diff.** Server computes a diff between last
   frame and current frame; sends only changed cells. Simple semantics,
   moderate bandwidth.
2. **Higher-level ops** (move cursor, set style, write text, scroll
   region). More efficient, more complex to implement and test.
3. **Just send terminal escape sequences.** Server pre-renders to the
   wire format the client's TTY expects, client blits it.

**Shipped: (2), a small higher-level op set** —
`Put Pos Style Text` (a styled run at a position), `ClearAll`, and
`CursorAt Pos Bool` (final cursor position + visibility). The server
diffs the previous frame against the current one and emits ops only for
what changed; the client turns them into terminal escapes. **(the "(1) is
simplest to test" bet didn't hold — a Put/Clear/Cursor op set proved just
as testable frame-in/ops-out, and lighter on the wire and on client
redraw.)**

## The terminal emulator (strangler-pattern wrap)

This is the part of Hat with the most unknown unknowns. We need
something good enough that vim, less, htop, ncurses apps, fzf, and
modern shells render correctly. Writing it from scratch in Haskell is
months of work to reach parity with what already exists in other
ecosystems. So: **we don't.** We wrap.

### Survey results (June 2026)

**Haskell native — nothing viable.**

- [`hs-term-emulator`](https://hackage.haskell.org/package/hs-term-emulator)
  (bitc) is the only candidate on Hackage. Last release 0.1.0.4 in July
  2021, ~68 GitHub stars, README does not document alternate-screen,
  scroll-region, OSC, or UTF-8-width coverage. The sibling
  `hs-sdl-term-emulator` is self-described as a "proof of concept."
  Status: dormant hobby project.
- [`vty`](https://hackage.haskell.org/package/vty) /
  [`vty-unix`](https://hackage.haskell.org/package/vty-unix) is the
  *client-side* renderer + input parser. Wrong layer.
- `termonad` is a full GTK terminal emulator that wraps GNOME's VTE
  widget. Not an embeddable library.
- `MarkLodato/vt100-parser` is output-only and GitHub-only.

**(verified — searched Hackage and GitHub directly.)** Nothing in the
Haskell ecosystem meets the bar.

**C — `libvterm` was the first binding; `libghostty-vt` is the current one
(bug 17).** The rationale below is why a mature C library was chosen over
writing our own or reaching for Rust; `libghostty-vt` (Ghostty's VT library,
extracted as a standalone C-ABI lib) later replaced `libvterm` behind the same
seam — it owns the grid *and* the scrollback, natively carries the SGR-2 faint
and resize-safety that `libvterm` needed patches for, and exposes state through
sized-struct accessors rather than a callback-per-cell.

- Pure C, no GUI. Hand it bytes; read the grid back through accessors.
- Battle-tested in Neovim (where it now lives bundled at
  [`src/nvim/vterm`](https://github.com/neovim/neovim/tree/master/src/nvim/vterm))
  and emacs-libvterm.
- Upstream lives at <https://www.leonerd.org.uk/code/libvterm>; the old
  `neovim/libvterm` mirror was archived June 19 2026 because Neovim
  bundled it inline. *Upstream is alive.*
- Covers: VT220 + xterm, alternate screen, scrollback hooks, mouse,
  OSC, mode flags. Effectively the union of what tmux's `input.c`
  handles.
- FFI is straightforward: `c2hs` against the public headers.

**Rust — second choice if libvterm bites us.**

- [`alacritty_terminal`](https://docs.rs/alacritty_terminal/) (crate
  0.26.0) exposes `Grid` and `Term` as a high-level API and bundles
  `vte` internally. The right shape, but pre-1.0 so expect some churn,
  and using it means cbindgen + cargo wired into the Nix build of Hat.
- [`alacritty/vte`](https://github.com/alacritty/vte) is the parser
  state machine only — same scope as writing the parser ourselves,
  doesn't save us anything meaningful.
- `termwiz` (wezterm's) is more comprehensive than alacritty_terminal
  but a much larger surface to bind against.

**Why libvterm first, not alacritty_terminal:**
1. C ABI is the simplest FFI from Haskell. `c2hs` does the work.
2. NixOS packaging is trivial — `libvterm` is already in nixpkgs.
   Rust crates linked into Haskell through cbindgen need a custom Nix
   derivation gluing cargo to cabal.
3. libvterm's API has been stable for a decade. alacritty_terminal is
   pre-1.0.
4. We can switch later. The whole point of the strangler interface is
   that the choice isn't load-bearing.

**(confirmed twice over: the FFI was written against `libvterm-neovim`, then
re-pointed at `libghostty-vt` — bug 17 — touching only this seam. Point 4 held.)**

### The Haskell interface we hide it behind

The wrap interface is the seam. It's *ours*; the underlying emulator
can be libghostty-vt, libvterm, a Rust crate, or eventually pure Haskell,
without the rest of Hat noticing.

The shipped surface, abbreviated (`Hat.Term.Emulator`):

```haskell
newEmulator :: Size -> Int -> IO Emulator      -- size, history-limit
feed        :: Emulator -> ByteString -> IO [Event]
resize      :: Emulator -> Size -> IO ()

data Event                                     -- what a feed reports back
  = TitleChanged Text | Bell
  | Output ByteString                          -- bytes to write back to the pty
  | ColorSchemeQuery | OscColorQuery OscColorTarget OscTerm
  | DesktopNotification ByteString             -- OSC 9 / 777, forwarded
  | ScreenChanged
  | UnknownProp PropKind Int | UnhandledPassthrough ByteString  -- fail loud
  | ...

-- read side: the renderer, copy mode, capture-pane
snapshot          :: Emulator -> IO Screen     -- grid + cursor
snapshotWithGens  :: Emulator -> IO (Screen, Vector Int)  -- + per-row stamps
modes             :: Emulator -> IO Modes      -- alt screen, mouse, keys, ...

-- replay side: restart handover
screenPainted     :: Emulator -> IO (Size, [ByteString])
scrollbackPainted :: Emulator -> IO [ByteString]
seedScrollback    :: Emulator -> [ByteString] -> IO ()
```

It's `IO` at this layer because libghostty-vt holds mutable state behind a
pointer. That's fine — it's a leaf, and we test it as a leaf. The replay
functions exist because a restart carries screens as painted escape bytes
rather than cell grids (see "In-place reload").

### Testing the wrap

Per architecture-defaults: don't fake the dependency, test the real
thing. Integration tests feed canned byte streams (captured from vim,
htop, fzf sessions) into the emulator and assert on the resulting grid
snapshot. These tests are short, fast, and detect regressions in *our*
wiring without trying to retest libghostty-vt itself.

### Threading and callback re-entrancy (resolved)

From the libghostty-vt headers:

- `ghostty_terminal_vt_write(t, bytes, len)` is the single byte-feed entry
  point. Registered effect callbacks (write_pty, bell, title) fire
  **synchronously during this call** — so re-entrancy means "don't call
  vt_write again from inside a callback," which the interface arranges.
- libghostty owns the grid *and* the scrollback; there is no per-cell damage
  callback. After a feed, the snapshot reads the live grid back through
  sized-struct accessors (`ghostty_terminal_grid_ref` / `ghostty_cell_get`),
  and history through the HISTORY point tag.
- Output bytes (mouse replies, CPR/DA responses) flow through the write_pty
  callback, accumulated for the PTY-writer thread to pick up.

**Concurrency rule for Hat:** each pane owns its libghostty terminal and is
touched by one thread at a time, guarded by an internal `MVar`. The PTY reader
feeds bytes (callbacks land in a plain `IORef` accumulator inside the feed),
and snapshot/render read the grid only between whole operations, so the
terminal never observes concurrent access.

### Nix packaging (resolved)

`libghostty-vt` (Ghostty's VT library, packaged standalone in nixpkgs) backs
the emulator. Its pkg-config files live in the `dev` output's
`share/pkgconfig`, which the pkg-config setup hook adds to the path. It is
pinned to a fixed nixpkgs rev in the flake — its pre-1.0 C ABI can drift, and
the pin keeps a `nix flake update` from swapping it out silently.

### When (if) we replace libghostty-vt with pure Haskell

Probably never: the wrap has already been swapped once (libvterm →
libghostty-vt) without the rest of Hat noticing, and libghostty-vt has been
fast, featureful, and easy to drive. Triggers that would make us
reconsider:
- libghostty-vt proves hard to drive from Haskell.
- We want emulator behavior that libghostty-vt doesn't expose.
- FFI overhead becomes measurable on large bursts (unlikely; PTY
  bandwidth is modest).

## Command engine and format strings

The command system is, after the emulator, the second-largest piece of
tmux. **(verified — over 70 `cmd-*.c` files.)**

Architecture:

1. **`Hat.Command.Parser`** — pure, using **Megaparsec**. Tokenizes
   tmux's command syntax (semicolons, braces, single/double quotes,
   line continuation) into `[ParsedCommand]`. A file of commands (a
   config, a `source-file`, a `bind` block) parses as a
   `Hat.Command.Script`: its commands, `NAME=value` assignments and
   `%if`/`%elif`/`%else`/`%endif` conditionals, which
   `Hat.Server.Script` runs as tmux does while parsing — conditions
   expanded, assignments made, before any command runs. Command
   strings (the prompt, `if-shell`'s commands) do not take
   conditionals yet. Megaparsec also drives the format-string
   parser in `Hat.Server.Format` — one parsing toolkit across the
   project.
2. **The command engine** lives in `Hat.Server.Dispatch` (`runCommands`
   over a `commandTable` that maps each name — and its aliases — to an
   impl function), with the implementations grouped by area under
   `Hat.Server.Command.*`. No giant case statement; a name lookup
   dispatches. **(shipped as a lookup table, close to how tmux registers
   commands.)** A client's argv runs as `Hat.Command.Arg` words
   (`runArgCommands`), so a word that is not UTF-8 arrives intact: a
   command taking a name refuses it in tmux's words (`Hat.Server.Name`),
   and any other command refuses it outright (`textOnly`).
3. **Execution is inline within a flow; startup ordering is the gate.**
   The socket-reader thread calls `runCommands` and blocks until they
   finish; `if-shell` runs its chosen branch in the same call. Per-flow
   order comes from that inlining; the only cross-flow ordering is at
   startup, where `awaitStartup`/`startupGate` hold a batch against the
   `StartupPhase` (everyone during `Restoring`; only the autostarting
   client during `LoadingConfig`) — see "Threads are the queues" in the
   concurrency section.
4. **Format strings** — `Hat.Server.Format` is a pure parser + pure
   evaluator over a `FormatEnv` record. The renderer constructs
   `FormatEnv` from current state and calls `evaluate`. `#(shell)`
   interpolation is *not* pure — shell substitutions are pre-expanded in
   the renderer with a per-command cache (mirroring tmux's `job.c`).

The format-string mini-language is bigger than it looks: `#{?cond,a,b}`,
`#{e|>:a,b}`, `#{=N:str}`, `#{T:format}` for time, `#{s/from/to:str}`
substitution, and more. tmux's exhaustive `format-strings.sh` regress
script is the conformance bar, and it passes.

Hat deliberately extends the language with two modifiers in characters
tmux leaves unused — `~` (abbreviate a home directory) and `J` (join parts,
collapsing from the left to fit a width) — so its desktop title is an
ordinary `set-titles-string` format rather than code. They are documented
in `docs/options-audit.md` ("Hat extensions").

## Hooks

Hat copies tmux's hook model directly: hooks are named command lists bound
with `set-hook` at a scope, and server code fires explicit
`Hat.Server.Hooks.notify` calls at the events tmux defines. No event bus,
no publish/subscribe layer.

- `Hat.Server.Hooks` is the engine: `notify` builds the event's payload
  formats (`#{hook}`, `#{hook_pane}`, …), wakes any `wait-for -E` waiters,
  looks the hook up along session → global → pane → window (tmux's
  `hooks_insert` order), and runs the bound commands under an ambient
  context — the payload formats plus the event's target, keyed by thread —
  which `expandFormat` and clientless target resolution consult, and whose
  presence suppresses hooks fired from inside a hook (tmux's `NOHOOKS`).
- `Hat.Server.HookTypes` holds the state (`HookScope` is the sum type
  `HookGlobal | HookSession _ | HookWindow _ | HookPane _`); it all lives
  in TVars, rebuilt by re-sourcing the config — nothing crosses the wire,
  persistence, or reload boundaries.
- `Hat.Server.Command.Hook` implements `set-hook`/`show-hooks` (`-a`
  append, `-u` unset, `-R` run now, `-E` fire a user event, `-B` format
  monitors) and `Hat.Server.Command.Wait` implements `wait-for` (channels,
  `-S`/`-L`/`-U`, `-l`/`-w`, and `-E` event waits with `-F` filters); a
  blocked waiter leaves its command batch so reconciliation keeps running.
- `Hat.Server.HookMonitor` samples `-B` monitors (and the
  `monitor-silence` timers) every 400ms; a changed value fires the
  monitor's name as an event and runs only the hook bound at the monitor's
  own scope, pre-expanding its commands in the change's context.
- `after-<command>` fires on every successful command with tmux's args
  payload, `command-error` on failure (`Hat.Server.Dispatch`); the alert
  hooks (`alert-bell`/`-activity`/`-silence`) fire from the bell/activity/
  silence machinery in `Hat.Server.Pane` and `HookMonitor`.

Why this and not a more general bus:

- Hooks are sparse (most names have no binding most of the time). The
  lookup cost is one `Map.lookup` per event; cheaper than a broadcast.
- The set of hook names is closed and known. We don't need late binding.
- It matches tmux exactly, so config compatibility (a user pasting
  `set-hook -g client-attached ...` from tmux docs) just works.

## Save and restore (session persistence)

Hat persists the session/window/pane tree itself, natively, rather than
leaning on a tmux-resurrect-style shell script. The server continuously
mirrors the tree to a per-socket SQLite store and rebuilds it on the next
start, so killing the server (or `kill-server`) and relaunching brings the
whole arrangement back — the Firefox model, not a manual save/restore
keybinding.

`Hat.Server.Persist` holds the pure `Snapshot` (sessions > windows >
panes) and the SQLite codec; capture, the mirror loop, and rebuild live
in `Hat.Server.Snapshot`, with `Hat.Server.WindowStruct` as the shared
tree-reader underneath. The reload handover reuses the capture itself:
`captureTree` returns the snapshot and the very panes it walked, so the
handover's tree and its per-pane hot state cannot disagree. The store is
`$HAT_STORE_DIR/<socket>.db` if that is set, else
`$XDG_DATA_HOME/hat/<socket>.db` — reboot-surviving and keyed per socket. A
poll thread rewrites it on any structural or working-directory change;
`kill-server` saves once more before teardown; an empty tree is never
written, so closing everything leaves the last arrangement for next time.
Restore runs at startup after the config loads, building the tree directly
(a fresh shell per pane in its saved cwd, the `window_layout` string for
geometry); the `Restoring` startup phase makes a bare attach wait so it
joins the restored tree instead of racing a fresh one.

Besides the live mirror, the store keeps **snapshot history**: retiring
a tree (`archiveSnapshot`) appends it to a history table as a whole-tree
JSON generation, capped by `@snapshot-limit` (default 10), so an accidentally killed
arrangement can be rebuilt on demand: `list-snapshots` lists the
generations and `restore-snapshot N` recreates one beside the live tree.

**Compatibility is the schema.** Core columns never change meaning;
evolving fields ride a per-row `extra` JSON column; DDL is additive only
(`bootstrap` adds missing columns to a store written by an older binary);
reads default anything absent. A new binary reads an old store and vice
versa. History rows carry whole trees as JSON evolved under the same
tolerant rule. A window linked into several sessions, and a session
group's shared windows, are captured once and referenced after that
(`Note [Captured links]` in `Hat.Server.Persist`).

**Running commands** come back too, when worthwhile: each pane's
foreground command line is captured, and on restore it is re-run, with its
arguments, if its program is on a whitelist (`vim`, `htop`, `top`, … —
overridable via `@restore-commands`); otherwise the pane returns to a shell.
The program name is normalised through NixOS's `.<name>-wrapped`
decoration. Not persisted: scrollback, which today survives only
`hat restart` ([#2](https://github.com/chreekat/hat/issues/2)).
`HAT_PERSIST=0` disables the whole layer.

The tmux-resurrect substrate still exists for anyone who wants the script
(`run-shell`, `list-panes -aF` / `list-windows -aF` with the resurrect
format strings, the construction commands), but native persistence is the
default and needs no configuration.

## In-place reload (`hat restart`)

The server upgrades itself without killing anyone's programs: it
serializes a handover payload, `execve`s its own (new) binary, and the
incoming image adopts what the old one held. OS handles survive the exec
— pane PTY fds, the listening socket fd, child pids — while the heap
does not, so the payload (`Hat.Server.Reload`) carries the tree —
serialized as the persistence store's own snapshot JSON — beside each
pane's *hot* state: its master fd, child pid, emulator modes, and its
screen with scrollback. The incoming image rebuilds a pane by *byte
replay*: the capture paints each grid row and scrollback line into its
escape-sequence replay form, and adoption feeds those bytes verbatim to
a fresh emulator (`Hat.Server.Handover` captures and adopts) — the
payload carries painted bytes, never per-cell structure, so its size
and codec cost scale with the text on screen rather than the cell
count. `hat restart` re-execs the server and every attached client;
`restart-server` and `restart-client` are its two halves. `-C` drops
scrollback from the handover as a memory-relief valve. A popup's command
(`display-popup`) is not carried: tmux has no reload to model, so the
floor applies — before the exec it is hung up and reaped
(`closeAllPopups`), and its pty is close-on-exec besides.

Compatibility uses both mechanisms, split by what evolves. The frozen
envelope (magic, `reloadEra`, and a version-independent cleanup core of
fds) wraps an era-tagged payload, and a build decodes and migrates every
era `1..current`. It does not read a *newer* era, so before the exec the
running server asks the target build which eras it reads
(`hat --reload-eras`, `Hat.Server.ReloadProbe`) and refuses the reload,
leaving itself running, when its own era is not among them. A payload
that still proves unreadable after the exec falls back to a clean restart
(the cleanup core hangs up the inherited handles, so nothing is orphaned,
but every pane ends): last-ditch recovery for a corrupt payload. Only the hot core is era-gated: the
tree inside evolves additively under the store's JSON rule, so a
tree-shape change costs no era bump. A payload whose hot list and tree
disagree pane-for-pane is refused like a corrupt one. The `ReloadSpec`
corpus pins one serialized vector per era. Attached clients ride through
via `RestartClient`: each re-execs itself in place, keeping the
attachment.

## Options registry

Every tmux option is a row in `Hat.Model.OptionTable`, in
`options-table.c`'s order: name, scope, kind (string, style, colour,
number with bounds, key, flag, choice list, command), array separator,
default, and an implementation gate. The rows drive everything generic:
name matching (unique prefixes, `-color` spellings, `name[key]`), scope
routing, typed validation with tmux's messages (`Hat.Server.OptionParse`),
and `set-option`/`show-options` (`Hat.Server.Command.Option`), so each
behaves like tmux for every option at once. A row that is `notYet` stays
registered — names still match as tmux's do — but `set` and `show` refuse
it loudly; a live row may still narrow what it honours (`choicesOnly`,
`paneLocal`, `refusing`). Giving an option behaviour touches its row and
its own subsystem, which reads the resolved value through the typed
accessors in `Hat.Model.Options` (`optionFlag`, `optionNumber`, …); the
long-standing options also decode into fields of the `Options` record.
Hooks are rows too, but their values live in the hook store
(`Hat.Server.Hooks`).

## Options persistence (resolved)

Tmux stores options in `options.c` as an in-memory tree. There's no
on-disk persistence; options reload from `~/.tmux.conf` on every server
start. **Hat: same.** No SQLite, no JSON dump. The architecture-defaults
"prefer SQL where it does the work" rule doesn't apply — there's no SQL
to do here.

Options resolve through a scope chain (`resolveForWindow` /
`resolveForSession` / `resolveGlobal` in `Hat.Model`): a window overlay
shadows its session's, which shadows the global-window / global-session /
server tables, which shadow the color scheme's base layer, all folded onto
the built-in defaults. Each scope is a partial `OptionsDelta`
(`Hat.Model.Options`); `set-option` routes an entry to one scope's table
(`chooseScope`), and a color scheme is just the lowest-priority overlay, so
a user's own set always wins. The overlays live only in `TVar`s — they
cross no persistence, reload, or wire boundary, so they need no version
corpus; a reload reconstructs them by re-sourcing the config through the
same `set-option` path. `ServerState.options` is a cache of the *global*
resolution, refreshed in the same transaction as every global-scope write.

## Clipboard (OSC 52, resolved)

OSC 52 is the escape sequence apps use to write (and query) the system
clipboard — a known footgun, since any program that can write to your
terminal could otherwise stomp your clipboard or read it back. Hat follows
tmux's two options rather than a policy of its own (`Hat.Server.Clipboard`):

- `set-clipboard` (`off` / `external` / `on`, default `external`): a copy
  made in copy mode goes to the attached terminals as an OSC 52 unless it is
  `off`; an app's own OSC 52 is honoured only under `on`, which also makes a
  paste buffer of it.
- `get-clipboard` (`off` / `buffer` / `request` / `both`, default `buffer`):
  an app's OSC 52 query (allowed only under `set-clipboard on`) is answered
  from the newest paste buffer, or under `request` and `both` asked of the
  terminal of the most recently active client attached to the window's
  session (`Hat.Server.InputRequestsIO`, tmux's input requests). The
  terminal's reply comes back in that client's input, which the server's key
  parser already reads, so the round trip needs no wire change; `both` also
  makes a paste buffer of it. An OSC 4 query of a palette entry the pane
  leaves unset is forwarded the same way. While a request is out, the pane's
  other replies wait behind it, and one unanswered for 500 ms lapses.

The pane's OSC 52 never reaches the grid engine: `scrubHost` lifts it out of
the stream for the server to decide. A tmux-passthrough payload hat does not
answer itself goes to the outer terminals under `allow-passthrough`, and is
logged (`UnhandledPassthrough`) under the default `off`.

## Logging (resolved)

Architecture-defaults: structured JSON, one event per unit of work, no
logging inside pure functions.

Hackage options surveyed:
- **`katip`** — production-proven (Soostone, years of use), JSON output,
  pluggable scribes (file, stdout, ElasticSearch).
- **`co-log`** / **`co-log-json`** — composable contravariant design;
  elegant but a heavier conceptual surface than Hat needs.
- **`monad-logger-aeson`** — drop-in JSON replacement for
  `monad-logger`; tied to the persistent ecosystem we won't otherwise
  use.

**Shipped: none of them.** The seam turned out to want so little that a
hand-rolled **`aeson` + `TQueue` + handle** writer was the whole
implementation — a `LogEvent` sum with a `Generic ToJSON`, a dedicated
drain thread so callers never block on disk, one JSON object per line
with a `time` field. `Hat.Log` exposes only:

```haskell
-- Hat.Log
data LogEvent
  = ServerStarted   { socket :: FilePath }
  | ServerStopping  { reason :: Text }
  | ClientConnected { client :: Int, term :: Text }
  | ClientDetached  { client :: Int, reason :: Text }
  | PaneSpawned     { pane :: Int, cmd :: Text }
  | PaneExited      { pane :: Int }
  | CommandRun      { client :: Int, command :: Text }
  | ConfigError     { file :: FilePath, err :: Text }
  | ProtocolError   { client :: Int, err :: Text }
  | ServerCrash     { err :: Text }
  -- ... grow on demand

logEvent :: Logger -> LogEvent -> IO ()
```

That module *is* the seam the survey was for: `katip` (or `co-log`) can
replace the hand-rolled writer without touching a single caller. Pulling
in a logging framework never paid for itself at Hat's volume.

## Configuration loading

- Pure tokenizer + parser produces `[ParsedCommand]`.
- Server-startup runs them through the same command engine clients use.
- `source-file` is just `runCommand` over a freshly parsed file.
- `bind`, `set`, `set -g @foo`, `if-shell` — all reuse engine machinery.

Result: the config language *is* the command language with no extra
work. This mirrors tmux exactly. **(verified.)**

## Testing strategy

Per CLAUDE.md and architecture-defaults: TDD, real dependencies, no
mock seams.

**Pure code — property + unit tests.** All of these go in `test/`,
run by `cabal test`:

- Emulator: QuickCheck. "Feeding ASCII text produces a grid that, when
  read out left-to-right top-to-bottom, equals the input."
  "`\r\n` advances cursor."  "Random valid CSI sequences don't crash."
  Shrinks must be real. **(verified — CLAUDE.md rule.)**
- Format strings: golden tests + properties. "Evaluating `#W` returns
  window name." "`#{?#{==:a,b},yes,no}` short-circuits."
- Config parser: round-trip property — `parse . render = id` on the
  subset that has a `render`. Plus the author's real `tmux.conf`
  (`test/fixtures/tmux.conf`) loaded end to end.
- Layout: properties on the tree zipper — splits and swaps preserve
  the set of pane IDs.
- Grid: scrollback and resize preserve content invariants.

**Integration tests — real PTYs, real sockets.** `IntegrationSpec` (in
the one `hat-test` suite under `test/`) drives the *real* `hat` binary
through a pty via a `withHat` harness: a private `HOME` and socket per
test, guaranteed teardown, commands delivered through `hatCtl`. Tests
run in parallel — the suite's time budget (under ~10s for everything)
depends on it. Scope discipline: integration tests exist only for
external-reality wiring (the emulator, the kernel pty layer, the
socket); feature logic gets fast unit tests instead.

**Performance gate — machine-independent.** `cabal bench hat-perf`
(`tools/PerfGate.hs`) drives typing and restart workloads through
`tools/bench/hat_perf` at several sizes, counts instructions retired with
`perf stat`, fits `instructions = slope × N + intercept` per series, and
judges each slope against `tools/bench/perf-baseline` (±20%). Instruction
counts per unit of work, not wall time, so a regression reads the same on
any machine. `HAT_PERF_RECORD=1` re-records the baseline. Where there is
no PMU (VMs), `hat_perf --counter valgrind` counts with callgrind instead,
for A/B comparisons between builds: its counts are its own scale, never
judged against the perf-stat baseline.

**No test-only typeclasses.** If something's awkward to test because
it's tangled with I/O, extract pure functions. The emulator core is
the canonical example.

**Upstream tmux's regression suite — borrowed verbatim.** Tmux's
`regress/` directory is ~120 POSIX shell scripts (122 at the pinned
commit) that drive a binary through the `tmux` CLI and compare output
to fixtures or string literals. Each script begins:

```sh
[ -z "$TEST_TMUX" ] && TEST_TMUX=$(readlink -f ../tmux)
TMUX="$TEST_TMUX -Ltest -f/dev/null"
```

— so swapping the binary is literally a one-variable change. We run
them as `TEST_TMUX=$(realpath path/to/hat) sh regress/<test>.sh`.

What carries over: command-syntax tests, formats (including the
exhaustive `format-strings.sh`), base-index, env propagation, copy
mode (vi + emacs), prompt mechanics, `if-shell`, `run-shell` output,
`capture-pane`, control-mode sanity, cursor and redraw including
resize behavior. Plus the fixture files (`*.result`, `cursor-test.txt`,
`UTF-8-test.txt`, `copy-mode-test.txt`).

What doesn't: the C fuzzers under `fuzz/` (`cmd-parse-fuzzer.c`,
`format-fuzzer.c`, `input-fuzzer.c`, `style-fuzzer.c`) link against
tmux internals. We write equivalents against our own modules —
Megaparsec is well-suited to fuzzing the command and format parsers.

Realistic caveats:
- **CLI byte-fidelity is the bar.** `display-message -p`,
  `list-windows -F`, error messages — must match upstream's exact
  output. This is much stricter than "feature equivalent." Pass-rate
  is a *trajectory*, not a gate.
- **Emulator divergence will surface.** Tests like `cursor-test1.sh`
  assert specific cursor positions after a resize. libghostty-vt and tmux's
  `input.c` agree on most VT220/xterm behavior but not all; when they
  diverge, tmux's test is right by definition (the test was authored
  against tmux's emulator). We allowlist with a note per failure.
- **`TERM=screen` is hardcoded** in the tests. Hat's panes advertise
  `default-terminal` (`tmux-256color` by default), which tmux-aware
  terminfo already covers; there is no Hat-specific terminfo entry.
- **License hygiene.** Tmux is ISC. We do **not** vendor `regress/`
  into Hat's repo. The tmux source is a flake input (`tmux-src`, pinned
  to a commit), exposed to the dev shell as `$HAT_TMUX_SRC`, so we stay
  clearly on the "use" side of the line and can track upstream as it
  adds tests.
- **`regress/Makefile` uses BSD make's `!=`.** POSIX `make` won't
  parse it. We invoke scripts directly via `sh`, ignore the Makefile.

Concrete shape:

```
tools/
  run-upstream-tests.sh        # iterate, record outcomes, summarize
  upstream-xfail.txt           # known-failing tests, one per line, with reason
  upstream-racy.txt            # racy tests, one per line, with the race
test-upstream/                 # cabal test-suite `hat-upstream`: wraps the
                               # runner; skips unless HAT_UPSTREAM=1
```

Each script run produces one of six outcomes:

| Outcome             | Listed in       | Script result | Suite result |
| ------------------- | --------------- | ------------- | ------------ |
| **PASS**            | —               | 0             | success      |
| **XFAIL** (known)   | `xfail.txt`     | non-zero      | success      |
| **XPASS** (unexpected pass) | `xfail.txt` | 0         | **failure**  |
| **FAIL**            | —               | non-zero      | failure      |
| **RPASS**           | `racy.txt`      | 0             | success      |
| **RFAIL**           | `racy.txt`      | non-zero      | success      |

XPASS is the important one: when a test we'd marked as known-failing
starts passing, the runner fails until someone removes its entry from
`xfail.txt`. This keeps the file from rotting into a stale list of
"we tried once and gave up." Every promotion to PASS is recorded as a
real change; every regression to FAIL is caught at the next run.

A few scripts race inside tmux's own script — a fixed `sleep`, or no wait
between `send-keys` and `capture-pane` — and lose under load; tmux itself
loses the same races more often. They usually pass, so an xfail entry
would turn each pass into an XPASS failure. `upstream-racy.txt` names them
instead, each with the race it hinges on: they run one at a time after the
parallel batch, and the summary reports how each fared without letting
either outcome fail the suite.

The suite is **opt-in** (`HAT_UPSTREAM=1`), not part of the default
`cabal test` or CI run (`scripts/ci.sh` runs build + `cabal test` +
`nix build`). Each run spawns one real hat server per script — ~122 of
them — so it is run deliberately and never in a loop. The pass count
over time is still the progress signal it was meant to be (as of
late September 2026 the xfail list stands at 90 of the 122 scripts — CLI
byte-fidelity is a high bar), because the tests were written by people
who know tmux better than we ever will.

## What flexibility costs us, and where we draw the line

We are *not* going to:

- Build a plugin ABI before there are plugins.
- Add an effect system because someone might want to swap effects
  later. Pure functions + `IO` + records-of-handles is the seam.
- Generalize the wire protocol over multiple transports. Unix socket
  only. If we ever want TCP, we'll add it then.
- Carve out modules for OS portability. Linux + NixOS first.
  Other-Unix support comes when someone runs it.

The flexibility we *are* spending design budget on:

- Emulator behind a narrow interface — it has already been swapped once
  (libvterm → libghostty-vt).
- Command engine that takes commands as data — adding new commands
  doesn't touch the dispatcher.
- Format-string evaluator pure and total — adding formats doesn't
  touch evaluation, only the env-construction step.
- Wire format owned by one module — it evolves in one place, by
  append-only tags and dialect levels, without breaking older peers.

---

This is the shape Hat was built on. The layering map and the concurrency
model remain the load-bearing decisions — a change that touches either is
expensive, while most everything else stays local.
