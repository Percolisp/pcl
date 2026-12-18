# The soak test -- `tools/soak.pl` (task #2945; first run s551b)

**What it answers:** *does a PCL program that runs for an hour behave like
the same program under perl over TIME* -- resident memory, open descriptors,
the garbage collector, signals, and how it dies when memory runs out?  Every
other population (the gate, the sweeps, the samples, the board) runs a
program to its end in seconds; a service runs for hours.  Exit criterion 3 of
`docs/supported-subset.md` ("the soak test passes: a server-shaped program
for an hour") is measured by this tool.  It is NOT in the gate: an hour a
program, on a quiet box, through `heavy.sh`.

## Running it

```bash
tools/soak.pl tools/soak/server.pl --minutes 60 --sample 10 --hup-at 300 \
    --out server-pcl.tsv --feed --rate=200 -- --mode close        # under PCL
tools/soak.pl tools/soak/server.pl --perl --minutes 10 ...        # the perl twin
prove tools/t/soak.t                                              # its test, ~30 s
```

The tool's header is the reference (every option).  The essentials:

* **The child** runs as `<root>/pcl PROG ARGS` (the tree's own driver, as
  `tools/everyday-smoke.pl` runs it) or, with `--perl`, under real perl.
  Both sides get the same world: `PCLEveryday::child_env`, a fresh
  `$SOAK_DIR` the tool makes and removes (the programs keep every file
  there), a FIXED cwd (`--cwd`, default the program's directory -- PCL's
  script cache keys on the cwd, `docs/caching.md` 2c, so a fresh cwd would
  make every soak run a first run), stdin `/dev/null`, the soft descriptor
  limit `--nofile` (default 1024, what a session or a systemd service gives a
  process) and a memory cap: its own systemd scope, `MemoryMax=--mem`
  (default 2G), `MemorySwapMax=--swap` (default 256M).  A leak kills the
  child, never the box.  Without `systemd-run --user --scope` the tool
  refuses (`--no-cap` overrides).
* **The progress protocol** is ONE protocol, on the child's STDERR: `SOAK
  <iterations>` after the first full iteration (it starts the soak clock) and
  then about once a second; `SOAK-SIG <NAME> <iteration>` from the program's
  `%SIG` handler; `SOAK-INFO <text>` for a fact worth keeping.  On STDOUT the
  program's last line is `RESULT ...`, identical under perl and PCL for the
  same iteration count.
* **A feeder** (`# soak-feeder: FILE ARGS` in the program's first 40 lines)
  is started first, always under real perl, in its own capped scope: the
  load generator is the same for both sides and is not what is measured.
* **The clock**: the warm-up (a first run transpiles and compiles) ends at
  the first `SOAK` line; then `--minutes` of soak; SIGTERM at the end,
  SIGKILL after `--term-grace` seconds; `--hup-at S` sends SIGHUP S seconds
  into the soak.  A child that exits early is a RESULT (`end=early@Ns`, its
  exit status, its last stderr lines), never a silent short run.
* **The TSV**: one row every `--sample` seconds -- `t_s phase rss_kb hwm_kb
  fds threads cpu_s iterations gc_count gc_trigger_kb` (from `/proc/PID`).
* **The GC columns** (PCL only).  SBCL's counters can be read only inside the
  image; the PAUSES come from the runtime's own log since s551c (the next
  section, "The GC log").  From OUTSIDE,
  `SBCL_DYNDEBUG__GENCGC_VERBOSE=1` makes SBCL's C runtime print `Next gc
  when N bytes have been consed` after every collection: `gc_count` counts
  them and `gc_trigger_kb` is N / 1024 = the heap in use after that
  collection PLUS the nursery (51.2 MB at SBCL's 1 GB default heap, a
  constant of the run).  It is the leak signal RSS hides (SBCL keeps freed
  pages resident; its RSS climbs while the nursery fills) -- read at its
  FLOOR: a collection of the nursery leaves the garbage already PROMOTED to
  an older generation in place until that generation is collected, so the
  figure climbs between those collections and DROPS at them (logproc: 23 ->
  35 MB of live heap and back, every ~210 collections, ~11 minutes).
  `gc_drops` counts the drops (> 5 % and > 1 MB), `gc_floor_q2_kb` /
  `gc_floor_q4_kb` are the lowest figures of the soak's second and last
  quarter; a floor judges memory only if its quarter holds a drop or the
  figure stays within ~2 % (nothing promoted to wait for).  The second-half
  SLOPE of `gc_trigger_kb` is kept in the summary but measures the
  promotion climb as much as a leak.  The line has no duration: the pauses
  are `gc_pause_max_ms` / `gc_pause_p99_ms`, read from "The GC log".
* **The summary line**: `SOAK: PROG minutes= iterations= rss_start= rss_end=
  rss_max= rss_slope_kb_per_min= fds_start= fds_max= fds_end= exit= side=
  end= warmup_s= iter_per_s= hwm_kb= cpu_s= gc= gc_warmup=
  gc_trigger_start_kb= gc_trigger_end_kb= gc_trigger_slope_kb_per_min=
  gc_drops= gc_floor_q2_kb= gc_floor_q4_kb= gc_pause_max_ms= gc_pause_p99_ms= hup_ms= term_ms= exit_ms= result=` (slopes by least squares over the
  SECOND HALF of the soak rows; `result` = the RESULT line's MD5, 8 hex).

## The GC log -- `PCL_GC_LOG=FILE` (s551c, #6520)

With `PCL_GC_LOG=FILE` in its environment -- and only then -- a PCL program
appends one row per garbage collection to FILE; `tools/soak.pl` sets it for
the PCL side (`OUT.gc.tsv`, beside the TSV; `--no-gc-log` leaves it out).
Unset or empty, the runtime installs nothing (no hook, no cost: the emitted
text and the program's speed are the same, measured below); a value that
reads as a switch (`0 1 on off yes no true false`) dies naming what the
variable takes, and a FILE that cannot be opened dies too (one `PCL:` line,
exit status 2, before the program runs).  The variable is read in ONE place
(`%p-gc-log-file` in `cl/pcl-runtime.lisp`), at the runtime's load (source
mode) and when a saved core boots; a core saved while the log runs stops it
first (a `# pcl-gc-log stopped ... the image is being saved` line), so no core
carries the hook.

```
# pcl-gc-log pid=1848006 start_epoch=1797161189.809329 sbcl=2.6.0.debian gcs=n_lisp_gcs
t_s	gcs	pause_ms	cpu_ms	gen	consed_bytes	dynamic_bytes
0.260	1	2.000	1.754	0	53731376	25230720
# summary pid=1848006 seconds=0.353 rows=1 gcs=1 pause_total_ms=2.000 pause_max_ms=2.000 pause_p99_ms=2.000 cpu_total_ms=1.754
# pcl-gc-log stopped pid=1848006: exit
```

* `t_s` seconds since the log started; `pause_ms` SBCL's `*gc-real-time*`
  -- the collection's WALL time, on SBCL's coarse real clock (1 ms ticks on
  Linux, so a short pause reads 0 or 1 ms); `cpu_ms` SBCL's `*gc-run-time*`
  -- the process's CPU time in the collection (1 us; the two agree within a
  tick: the collector is single-threaded and the world is stopped); `gen`
  the oldest generation whose collection count changed (SBCL counts the
  collections of each generation; `-` when none changed); `consed_bytes`
  allocated since the previous row; `dynamic_bytes` the heap in use when the
  row is written.
* **A row covers `gcs` collections**, normally one.  SBCL runs the after-GC
  hooks on its FINALIZER thread, after the collection (read in SBCL 2.6.0's
  `src/code/gc.lisp` and measured), and a hook reads SBCL's running totals
  when it runs: collections that came before that thread could run are seen
  together -- `gcs` is SBCL's own count (`n_lisp_gcs` of the C runtime; 1 a
  hook call where the runtime does not export it).  Their pauses are summed,
  so a maximum or a p99 can only OVERSTATE.  Measured: a program's first run
  (transpile + compile) had 57 rows for 86 collections; a warm run and a
  steady server, one collection a row (the soak legs below).
* **The summary line** at exit (after the END blocks and the flushes): rows,
  collections, the total / max / p99 pause (the p99 from a histogram of 2 %
  buckets: an upper bound within 2 %) and the CPU total.  A SIGKILL leaves no
  summary; the rows are on disk (each row is flushed).
* **One block per process.**  A process forked from the logging one does not
  log (its rows would interleave); a PCL program started with the variable
  still set (a child `pcl`, a core build) appends its own block.  `soak.pl`
  takes the block of its child's pid (else the last) and, of its rows, those
  inside the soak: `gc_pause_max_ms`, `gc_pause_p99_ms` (nearest rank), `-`
  when the soak holds no collection, for perl, or for a tree without the log.

## The corpus -- `tools/soak/`

**Why not `everyday/soak/`:** `tools/everyday-smoke.pl` takes EVERY
directory under `everyday/` as an area and every `.pl` in it as a battery
program, and it exits 2 on a program without an expectation -- the battery
would break, or with expectations it would run minute-long programs.  Under
`tools/` the corpus also adds no row to `Pl/t/license-tag-01.t` (one row per
top-level directory) and is not installed (`tools/install-pcl` copies
`tools/lib` only).

| program | feeder | what it does | the point |
|---|---|---|---|
| `logproc.pl` | `logproc-feed.pl` (a web log at `--rate` lines/s, rotated every `--rotate` lines) | follows the log `tail -F` style: reads lines, 2 regexes with captures, 9 hashes of counters, a report file every `--report-every` lines (open, print, close, rename) and a reopen of its input at its position; at a rotation drains, deletes and opens the next file; `--unbounded` also keeps every line (the memory-pressure reading) | bounded state: memory must stay flat |
| `server.pl` | `server-client.pl` (one request per connection at `--rate`/s) | accept on 127.0.0.1, read a request line, a regex, 4 hash updates, a `sprintf` reply; `--mode close` closes the socket, `--mode scope` lets the lexical leave its block; `--accept builtin` takes the connection with the builtin `accept(NEW, SERVER)` instead of IO::Socket's `->accept` | descriptors |
| `objchurn.pl` | none | 200 blessed-hash objects an iteration (a two-class hierarchy, `SUPER::`), every 10th opens a file and keeps the handle, a `DESTROY` closes it and counts; the batch is dropped at the block's end; `--mode moo`: the same with Moo (`tools/soak/MooShapes.pm`) | the listed limits (`DESTROY` at exit, an escaping handle closed late), MEASURED |

Each takes its length from the tool (`--lines` / `--requests` /
`--iterations` for a fixed count, else until SIGTERM), installs a TERM
handler (stop after the iteration) and a HUP handler (logproc: write a report
now and reopen), and prints a RESULT line that holds what it computed (not
the destructor counts: those differ by design and go to `SOAK-INFO`).

## What passing means -- the PROPOSED criterion (s551b; for the reviewing session and the owner)

Exit criterion 3 says "the soak test passes"; this is the proposal for what
that means, stated before the hour's numbers were read and not moved to fit
them.  A program PASSES when its PCL hour (`--minutes 60 --sample 10
--hup-at 300`, its perl twin's ten minutes as the reference) meets all five:

1. **The same answer**: for a fixed count (`--lines` / `--requests` /
   `--iterations`) the RESULT line is identical under perl and PCL
   (`result=` equal), checked before the long run.
2. **It runs the hour and stops when told**: `end=deadline`; the HUP handler
   ran (`hup_ms` <= 1000) and the program went on; the TERM handler ran and
   the program exited 0 within a second of it (`term_ms` <= 1000; `exit=0`).
3. **Flat memory**: the live heap after collection grows at most 20 kB a
   minute (1.2 MB an hour; the perl twins' RSS slope is 0.0 .. 0.3 kB a
   minute), and the RSS of the last quarter stays under 1.25 x the largest
   RSS of the second quarter.  [CORRECTED after the first run, the reason
   given, the bound unchanged: the live heap is read at its FLOOR --
   `gc_floor_q4_kb` - `gc_floor_q2_kb` <= 20 kB x the minutes between the
   two quarters' middles (600 kB for the hour) -- and judges only when each
   of the two quarters holds a drop or stays within ~2 %; the second-half
   slope proposed first also measures garbage awaiting an older
   generation's collection (the GC columns above).  A quarter that cannot
   judge leaves memory UNJUDGED (the RSS bound still applies).]  The
   RSS slope alone is not the test: SBCL's RSS climbs while its 51 MB nursery
   fills and falls at a collection (a trivial PCL program: about 1.5 MB a
   minute between collections).
4. **Flat descriptors**: `fds_max` <= the perl twin's `fds_max` + 2 (PCL
   holds one descriptor more from its start).  [NOTE s551c, the reason
   given, the program's margin unchanged: with the GC log on (`tools/soak.pl`
   sets `PCL_GC_LOG` for a PCL child since s551c; "The GC log" above) the
   PCL side also holds the log's own file -- TWO descriptors more than perl
   from its start (measured: a PCL program's 5 -> 6 with the variable set)
   -- so such a run's bound is the twin's `fds_max` + 3.  The instrument's
   descriptor is not the program's; a run with `--no-gc-log` keeps + 2.]
5. **Steady throughput**: a fed program keeps up with its feeder (the last
   quarter's iterations a second >= 95 % of the feed rate); an unfed one
   keeps its pace (the last quarter >= 80 % of the first).

A failure that a `docs/not-supported.md` entry LISTS is reported with its
measured size, and the program's verdict is then **PASS WITH A LISTED
LIMIT** when the limit stays bounded for the hour (it costs time or memory
up to a ceiling and no operation fails); a listed limit that makes an
operation fail, or grows without bound, is a FAIL like any other.  The
criterion is a proposal: the owner rules it (STOP.md of s551b names it as an
open decision).

## The first run (s551b, 2026-12-13, main `76de4e88` = MAIN-READY-145, v2-19900)

Every run went through `heavy.sh` (one leg at a time; s551a's legs ran
beside it, the box at load 4-6 with 6-11 GB available); the TSVs, outputs
and leg logs are under `~/pcl-agent-scratch/s551/soak/` (`perl10/`,
`pcl60/`, `precheck/`, `pressure/`, `scope/`, each leg's `.log` ending in
its `heavy.sh ... END` line).  `baselines/soak-baseline.tsv` holds one row
per run with its verdict.

**The same answer first** (`precheck.log`, END 09:20:02): for a fixed count
the RESULT line is identical -- logproc `--lines 30000` `f1ecbef9`, server
`--requests 3000 --mode close` `3f21d10b`, objchurn `--iterations 300`
`eed796a0`, objchurn `--mode moo --iterations 100` `f7fc9d1b`, perl = PCL
each.  The first PCL run of a program pays its compile (objchurn moo 22 s,
server 15 s); the hour's runs started warm (`warmup_s` 0.1-0.5).

**The hours** (perl twins 10 minutes, `perl10.log` END 09:18:51, run side by
side; PCL 60 minutes, `pcl60.log` END 10:20:27, the three side by side; all
`--sample 10 --hup-at 300`, SIGTERM at the end):

| program | side | iterations | it/s | RSS start / max / end (MB) | live heap after GC (gc_trigger - the 51.2 MB nursery): start -> end; FLOOR Q2 -> Q4; drops (MB) | fds start / max | CPU | HUP / TERM handled | verdict |
|---|---|---|---|---|---|---|---|---|---|
| logproc (feed 5,000 lines/s) | perl | 3,001,500 | 5,002 | 7.1 / 7.5 / 7.5 | -- (RSS +0.3 kB/min) | 4 / 4 | 3 % | 0.1 / 0.1 ms | reference |
| | PCL | 18,002,000 | 5,000 | 46.4 / 105.5 / 94.5 | 22.7 -> 28.1; floor 24.5 -> 24.4; 5 drops | 5 / 5 | 4 % | 0.1 / 0.2 ms | **PASS** |
| server, `--mode close` (feed 200 req/s) | perl | 120,001 | 200 | 8.9 flat | -- (RSS 0.0) | 4 / 4 | 2-3 % | 0.1 / 0.1 ms | reference |
| | PCL | 95,286 | 52 -> 14 | 66.1 / 462.3 / 391.9 | 22.7 -> 323.7; floor 101.6 -> 143.1 (+1,418 kB/min); 5,551 drops | 5 / 6 | 100 % | 0.1 / 0.1 ms | **FAIL** (3, 5): #6521 |
| objchurn (unfed) | perl | 1,098,648 | 1,831 | 8.3 / 8.3 / 8.3 | -- (RSS 0.0) | 17 / 23 | 100 % | 0.0 / 0.1 ms | reference |
| | PCL | 2,169,330 | 603 | 51.9 / 93.0 / 68.9 | 22.7 -> 25.1; floor 24.9 -> 24.9; no drop, every figure within 0.3 % | 29 / **1,024** | 100 % | 0.1 / 0.1 ms | **PASS WITH A LISTED LIMIT** (4) |

The curves in words (per quarter of the hour, from the TSVs):

* **logproc is flat.**  5,000 lines a second in every quarter (it kept up
  with its feeder all hour: 360 rotations, 902 report files, 902 reopens of
  its input), 19 collections a minute, the live heap after collection
  between 23 and 35 MB in every quarter (a sawtooth: it climbs
  with promoted garbage and drops when the older generation is collected,
  five times in the hour, every ~210 collections; the floor after each drop
  24.4-24.7 MB, no trend), RSS 89-106
  MB from the second quarter on.  4 % CPU against perl's 3 %.  The HUP at
  minute 5 wrote its report in 0.1 ms; the TERM at the end stopped it after
  the line in hand, exit 0 in 11 ms.
* **server collapses** -- #6521.  It answered 200 requests a second for
  about 40 seconds; then 52 / 23 / 17 / 14 requests a second per quarter,
  at 100 % CPU, the live heap after collection rising 23 -> 196 -> 280 -> 307 -> 392
  MB (the start, then each quarter's maximum), RSS to 462 MB.  The client never failed a request (it
  waits); every reply was right (`bad=0`, the RESULT's tables consistent).
  The cause, reduced: `IO::Socket::INET->accept` makes each connection's
  object with `Symbol::gensym` and stores into its glob's hash, and PCL's
  `delete $Symbol::{GENn}` builds a snapshot of package Symbol's whole stash
  to delete one key, while the symbols of every earlier connection stay in
  the package -- O(n) a connection, O(n^2) over a run (sb-sprof: 93 % in
  `%p-stash-add-variable-names`).  Descriptors (5-6) and signals were fine;
  the pace collapse is #6521's alone, the memory growth #6521's plus
  #6523's (the fast run below).
* **objchurn holds its memory and runs at a third of perl's pace.**  The
  live heap after collection stays at 24.9-25.1 MB for the hour; RSS
  43-93 MB.  It made 433,866,000 objects; **`DESTROY` ran for none of them
  during the run** (perl: every one, at its block's exit; ns-destroy-gc) and
  so none of the 43,386,600 handles kept in objects was closed by its
  destructor: the descriptors climb to the limit (1,024; 71 of 362 samples
  at 1,000 or more), the next `open` fails for want of a descriptor, and the
  trigger (`%p-with-fd-retry` -> `%p-collect-dead-handles`, ns-escaping-
  filehandle) runs a full collection and closes the dropped handles -- a
  sawtooth between ~15 and 1,024.  No open failed.  The cost: 43,387
  collections in the hour, one per ~1,000 opens (12 a second, every one a
  FULL collection), at 603 iterations a second against perl's 1,831.

**Signals.**  Every run, perl and PCL, handled its HUP at minute 5 in 0.1 ms
(the tool's clock from `kill` to the handler's `SOAK-SIG` line) and went on;
every TERM at the deadline was handled in 0.1-0.2 ms, the program finished
the iteration in hand and exited 0 (PCL's exit took 11 ms for logproc,
113-126 ms for server and objchurn: the exit-time work after the program's
last statement).  The `%SIG` handlers run at a safe point, as perl's do; no
signal was lost, none arrived twice.  (SBCL keeps SIGUSR2 for itself: a
program's `$SIG{USR2}` is announced and not reached, listed in
`not-supported.md` ns-sig; the corpus does not use it.)

**Memory pressure** (`pressure.log`, END 10:25:22): logproc `--unbounded`
keeps every line it reads (a hash keyed by the request id), fed 50,000 lines
a second, so its memory grows ~13 MB (perl) / ~26 MB (PCL) a second until
something stops it:

| cap | side | how it ended | when | lines kept | RSS at the end |
|---|---|---|---|---|---|
| `MemoryMax=512M`, no swap | perl | SIGKILL (the scope's OOM kill), no message | 41 s | 2,000,001 | 514 MB |
| | PCL | SIGKILL (the same), no message | 14 s | 700,001 | 382 MB (HWM 414 MB) |
| `MemoryMax=2G`, no swap | perl | SIGKILL, no message | 159 s | 7,910,001 | 2,043 MB |
| | PCL | `Heap exhausted, game over.` + a 19-frame Lisp backtrace, exit 1 | 35 s | 1,712,501 | 927 MB |

A kept line costs PCL ~525 bytes of live heap against perl's ~265 bytes of
RSS (2.0x), and PCL's heap is SBCL's fixed 1 GB dynamic space
(`tools/lib/PCLSbcl.pm` passes no `--dynamic-space-size` to a user program):
under a 2 GB cap PCL kept a fifth of what perl kept and died first, by its
own ceiling, untidily (CLAUDE.md "errors fail in the same places as perl and
are tidy").  Under a cap below the heap both die the same silent way.  This
is #5518 (filed s543q from the Rosetta sample, the same two halves: the fixed
ceiling and the untidy death); the soak's numbers are on it.

**Descriptors and the variants** (`scope.log`, END 11:15:34):

* **The socket left in scope** (server `--mode scope`: the accepted socket
  is a lexical of the loop body, never closed; perl closes it at the
  block's end).  perl: 36,001 connections in 3 minutes, 4 descriptors.
  PCL with IO::Socket's `->accept`: 1,007 descriptors after 5.5 s, then
  every `accept` failed "Too many open files" (the trigger's full
  collection, ~48 a second, freed nothing) until the program gave up at
  26 s -- the LISTED GLOB-handle limit (ns-escaping-filehandle: an
  IO::Socket object is a glob, named in the handle table, open until
  exit).  With the builtin `accept($c, $srv)` (`--accept builtin`, not a
  glob): the same end after 1,007 requests at 24 s, and that one is NOT
  listed -- #6522: the stream PCL makes for a socket's first read or write
  is cached in a table with strong keys, so the dropped socket stays
  reachable (without the I/O the trigger's collection closes it).
* **The server without #6521** (`--mode close --accept builtin`: no
  `Symbol::gensym` per connection), PCL 20 minutes at 200 requests a
  second: it kept the rate all the way (240,003 requests, 4 % CPU against
  perl's 2 %), descriptors 5-6, HUP 0.2 ms, TERM 0.2 ms, exit 0.  Its
  memory was NOT judged: 19 collections in 20 minutes and no older-
  generation collection among them, so the heap after collection climbed
  23 -> 146 MB with promoted garbage and never reached a floor (RSS 66 ->
  218 MB).  A reduction with forced full collections (`reduce/leak2.pl`:
  2,000 / 30,000 / 60,000 connections, the live heap after the trigger's
  full collection 24.9 / 26.7 / 28.0 MB) puts what survives a FULL
  collection at ~50 bytes a connection, and the heap census
  (`sb-vm:map-allocated-objects`) shows it is the capacity of two weak
  hash tables (5,221 -> 27,852 slots, 0 entries): SBCL's weak tables grow
  to the most entries alive between two collections and never shrink --
  bounded by the connection rate x the collection interval, not by the run.
  The fast run below judges the rest.
* **The fast run -- #6523** (`fast.log`, END 11:27:29; `fullgc.log`, END
  11:41:59): the same server (builtin accept + close) at 3,000 requests a
  second, so that collections come 20 times faster.  perl: 540,006 requests
  in 3 minutes, RSS flat 9.2 MB, 13 % CPU.  PCL kept the rate at ~26 % CPU,
  but the heap after collection rose ~6 MB at EVERY collection, never
  dropping (124 collections; 23 -> 381 MB live at 240 s, 807 MB at 510 s),
  until SBCL died at 522 s after 1,563,009 requests: "Heap exhausted during
  garbage collection" with its generation table (generation 3: 822 MB,
  never collected) and a Lisp backtrace, exit 1.  THE DISCRIMINATOR: a
  scratch copy of the server that forces a FULL collection every 20,000
  requests (it opens files until the descriptors run out, so PCL's trigger
  collects) ran the whole 10 minutes, 1,800,000 requests at 3,000 a second
  and 18 % CPU, its floor flat at 26.3 MB live and RSS at ~110 MB.  So the
  heap fills with GARBAGE that SBCL's generational policy does not collect
  in time -- objects that survive the nursery and die afterwards -- not with
  live data; the suspect (not confirmed, the measurement named on the task)
  is the per-handle registration in two weak-key tables
  (`*p-handle-names*`, `*p-handle-var-names*`) keeping each connection's
  socket and stream through the nursery collections.  At 200 requests a
  second the same climb is ~20 times slower (the 20-minute run: 23 -> 146
  MB), so a server at that rate would meet it after hours, not minutes.
* **objchurn without handles** (`--fh-every 1000000000`): PCL 2,222
  iterations a second against perl's 3,458 (0.64x), 34 collections a
  second, the floor flat (25.6 -> 25.8 MB live), `DESTROY` 0 of 133.3
  million.  With the handles PCL runs at 0.33x perl, so about half of the
  hour's gap is the descriptor trigger's full collections.
* **objchurn with Moo** (`--mode moo`; perl 5 minutes, PCL 10): PCL 342
  iterations a second against perl's 1,213 (0.28x); `DEMOLISH` ran for 0
  of 41.1 million objects (perl: all); the descriptors the same sawtooth to
  1,024 (no open failed); the floor flat (27.1 MB live); HUP 0.1 ms, TERM
  in the iteration, exit 0 -- PASS WITH A LISTED LIMIT over its ten
  minutes.  The first PCL run of the Moo mode compiled for 22 s (Moo and
  the program; later runs 0.6 s).

## The verdict of the first run (against the proposed criterion)

| program | 1 answer | 2 hour + signals | 3 memory (floor; RSS) | 4 descriptors | 5 pace | verdict |
|---|---|---|---|---|---|---|
| logproc | same | yes (0.1 / 0.2 ms, exit 0) | floor 24.5 -> 24.4 MB; RSS Q4 106 <= 1.25 x 105 | 5 (perl 4) | 5,000/s = the feed | **PASS** |
| server (IO::Socket) | same | yes (0.1 / 0.1 ms, exit 0) | floor +1,418 kB/min; RSS 462 MB | 5-6 | 14/s of 200 in Q4 | **FAIL** -- #6521 (the pace), #6521 + #6523 (the memory) |
| server without #6521 (`--accept builtin`) | same | yes (0.1-0.2 ms) | climbs at every collection, never a floor; at 3,000/s heap exhausted at 8.7 min | 5-6 | 200/s and 3,000/s kept | **FAIL** -- #6523 (with forced full collections: flat) |
| objchurn | same | yes (0.1 / 0.1 ms, exit 0) | floor 24.9 -> 24.9 MB; RSS Q4 94 <= 1.25 x 94 | **1,024** (perl 23): listed | Q4 595 >= 80 % of Q1 630 | **PASS WITH A LISTED LIMIT** (ns-escaping-filehandle; `DESTROY` never runs: ns-destroy-gc) |
| objchurn, Moo (10 min) | same | yes | floor 27.1 -> 27.1 MB | **1,024**: listed | Q4 356 >= Q1 328 | **PASS WITH A LISTED LIMIT** (10 minutes, not an hour) |

So criterion 3 does not pass on main `76de4e88`: the server -- the shape the
criterion names -- fails, by two ORDINARY tasks: #6521 (every IO::Socket
connection costs O(connections so far): the pace collapses) and #6523 (the
heap fills with garbage the collector does not reach in time: at a high
rate the program dies).  Beside the verdicts, what an owner of a long-running PCL
program should know: PCL runs `DESTROY` / `DEMOLISH` for nothing while the
program runs, so a resource an object releases in its destructor waits for
the descriptor trigger or exit; a handle or socket left to go out of scope is
closed only by that trigger, and not at all when it is a glob (every
IO::Socket and IO::File object); a growing program meets SBCL's fixed 1 GB
heap at a fifth of what perl reaches under the same cap (#5518).

**Not measured by the first run:** GC pauses (#6520: the only figure SBCL's
log gives from outside has no duration); `fork` and pipes under load;
ns-form-above-64k (a sub body past 64k forms runs unoptimized -- no soak
program has one); a run longer than an hour (the server without #6521 at 200 requests a
second would take hours to reach the heap exhaustion the fast run reached in
8.7 minutes).

## Running the next soak

Quiet box, one leg at a time through `heavy.sh`, the perl twin first; check
the RESULT pair for a fixed count before a long run (it also warms PCL's
script cache); record HEAVY.holder at the start and end; replace the
program's rows in `baselines/soak-baseline.tsv` by hand, citing the batch.
The first run's command lines (each side, `--perl` for the twin with
`--minutes 10`):

```bash
# the fixed-count check
tools/soak.pl tools/soak/logproc.pl  [--perl] --minutes 8 --sample 5 --out F.tsv --feed --rate=20000 --feed --rotate=7000 -- --lines 30000 --report-every 4000
tools/soak.pl tools/soak/server.pl   [--perl] --minutes 8 --sample 5 --out F.tsv --feed --rate=500 -- --requests 3000 --mode close
tools/soak.pl tools/soak/objchurn.pl [--perl] --minutes 8 --sample 5 --out F.tsv -- --iterations 300 [--mode moo]
# the hours
tools/soak.pl tools/soak/logproc.pl  [--perl] --minutes 60 --sample 10 --hup-at 300 --out F.tsv --feed --rate=5000
tools/soak.pl tools/soak/server.pl   [--perl] --minutes 60 --sample 10 --hup-at 300 --out F.tsv --feed --rate=200 -- --mode close
tools/soak.pl tools/soak/objchurn.pl [--perl] --minutes 60 --sample 10 --hup-at 300 --out F.tsv
# memory pressure
tools/soak.pl tools/soak/logproc.pl  [--perl] --minutes 8 --sample 2 --mem 512M --swap 0 --out F.tsv --feed --rate=50000 -- --unbounded --report-every 200000
```
