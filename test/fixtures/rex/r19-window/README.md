# Rex API revision 19: a window that changes

One `hat attach --rex` from attach to detach, recorded by hat itself
(`HAT_REX_LOG`) against a real Rex server: `rex 0.1.0-snapshot.2506` (commit
7635007b, API revision 19, supports 0 to 19), on Linux. The session's window
starts with two panes and then goes through every change a read-only client
has to follow.

## Files

| File | Content |
|---|---|
| `control.jsonl` | Every control message in order, one per line: `{"dir": "c2s" \| "s2c", "msg": ...}`. |
| `stream-<n>.bin` | The binary messages of one data connection after its WELCOME, concatenated, exactly as received. `<n>` is the id of the `data.connect` request whose ticket opened the connection. |
| `stream-<n>.jsonl` | What happened on that connection, one line each: first `{"block_id", "nonce"}` (the block, and the WELCOME's channel nonce), then `{"bin": <length>}` for each binary message, and `{"close": <code>, "reason": ...}` if the server closed it. A stream with no close line was closed by hat. |
| `format.json` | By block id, Rex's own text rendering (`com.superlogical.terminal.format`: scrollback, then screen) of each terminal still open at the end. |

## What happens

The session `main` is made before the attach: window `one` with a terminal,
split to the right. Every terminal is `/bin/sh` started directly. The steps
below are driven with the `rex` command line client, each on its own
connection, while hat is attached. hat waits for each step to show on its
screen before the next is made.

1. hat attaches: `hello`, `session.list`, `session.attach`, then one
   `data.connect` per pane.
2. `echo left-$((1+1))` is typed into the left pane, `echo right-$((2+2))`
   into the right.
3. Focus moves to the left pane.
4. The left terminal is resized to 30 columns by 5 rows
   (`com.superlogical.terminal.resize`) and a line longer than 30 is echoed:
   an in-stream `resize` between program output.
5. The left terminal's colours are set (`com.superlogical.terminal.set_theme`:
   foreground `#d6deeb`, background `#011627`, palette entry 1 `#ef5350`): an
   in-stream `theme`.
6. A terminal is split off below with `--keep-open`, running
   `/bin/sh -c 'echo bye; exit 3'`: an in-stream `child_exited`.
7. The right pane is moved to a floating layer (`session.float_block`, bounds
   `[0.25, 0.25, 0.5, 0.5]`).
8. The left pane is zoomed, then unzoomed.
9. A second window, `two`, is made and becomes active; `echo in-two` is typed
   into it.
10. The first window is made active again.
11. The kept-open terminal is closed (`block.close`): its stream ends with
    close 4000.
12. `printf '\033]2;my-title\007'` is typed into the left pane: a
    `title_changed` block event.
13. hat detaches.

hat's own requests after the attach are `session.view` whenever a
`session_view_changed` tells of a newer revision, and `data.connect` for each
pane that comes into view. Responses to requests sent together do not always
come back in the order sent (see requests 11 and 12).

## How it was captured

By the opt-in suite, which starts the server and drives the steps:

    HAT_REX=1 HAT_REX_BIN=/path/to/rex HAT_REX_CAPTURE=<empty dir> cabal test hat-rex-live

The server, the `rex` client and so the terminals' shells ran with this as
their whole environment, `$D` being a fresh directory under `/tmp`:

    HOME=$D/home XDG_RUNTIME_DIR=$D/run XDG_CONFIG_HOME=$D/home/.config
    XDG_DATA_HOME=$D/home/.local/share XDG_STATE_HOME=$D/home/.local/state
    XDG_CACHE_HOME=$D/home/.cache REX_RUNTIME_DIR=$D/rt HISTFILE=/dev/null
    PATH=/usr/bin:/bin PS1='$ ' LANG=C TERM=xterm-256color

and the server was started from `/` as
`rex server run --restore=false --state-dir $D/state`. `/bin/sh` was bash 5.3
in POSIX mode, reading no startup files; the prompt is `$ `. Terminals are
80x24 until resized.

## What was scrubbed

The stream files are byte-for-byte what the server sent, and their `.jsonl`
files are as hat wrote them. hat never writes a reconnect token or a ticket:
both read `"<redacted>"`, and a data connection's WELCOME is recorded only as
its channel nonce.

In `control.jsonl` the suite replaced these values after the run:

| Key | Written as | Why |
|---|---|---|
| `pid` | `1001`, `1002`, ... in order of first appearance | host detail |
| `uid`, `gid`, `user_id` | `1000` | host detail |
| `display` | `"uid 1000"` | host detail |
| `user` | `"user"` | account name |
| `path` (foreground process) | `"/usr/bin/bash"` | the real path named a package store directory |
| `connected_at` | `"2026-01-01T12:00:00.000000000+01:00"` | wall clock and time zone |

Everything else is as received, including the ids, which are random or
time-based UUIDs from a server state directory made for this capture.
