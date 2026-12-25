# PCL's caches

This page is for someone running `pcl`, `pl2cl` or `runpcl` on their own
Perl programs and CPAN modules. It says what PCL keeps between runs, where,
what makes each entry stale, and how to see or clear it. (How PCL's own
test suite uses the caches is in
[`test-infrastructure.md`](test-infrastructure.md).)

**None of the caches can change what a program does, only how fast a run
starts.** The one-line answer to "why did PCL not notice my change?" is
`pcl --cache-info`; the one-flag answer to "is it the cache?" is
`pcl --no-cache`.

Everything lives under `~/.pcl-cache/` (or `$PCL_CACHE_DIR`, §6):

| what | where | rebuilt when | turned off by |
|---|---|---|---|
| PCL's runtime, compiled into a saved SBCL image (§1) | `core/` | the runtime, its vendored library, SBCL or the checkout path changes | `PCL_NO_CORE=1` |
| each module a program `use`s or `require`s: its transpile and compiled form (§2) | `modules/` | the module, a module it reads facts from, the compiler, perl or PPI changes | `--no-cache` |
| the main script itself, the same way (§2c) | `scripts/` | as for a module, plus the `-I` list, the current directory and `PERL5LIB` | `--no-cache` |
| each distinct `eval "STRING"` text's transpile (§3) | `evals/` | as for a module | `--no-cache` |
| the compiled `pack`, `mro` and `warnings` extensions (§4) | `ext/` | the extension file's bytes or the runtime change | `PCL_NO_FASL_CACHE=1` |
| perl's answers under `--ask-perl-about-imports`: what a `use` line imports (§3a) | `ask/` | a file the line loaded changes (and a new entry for another line text, library-directory list or perl) | the setting off: never read or written |

`proto/` holds the compiler's notes on each module's prototypes and
exports, and `xs/` holds XS artifacts, which are installed rather than
cached (§6).

## 1. The saved runtime core

Every `pcl`, `pl2cl` or `runpcl` run needs PCL's runtime
(`cl/pcl-runtime.lisp`) loaded into SBCL. Loading it from source costs
about a second; PCL instead loads a pre-built SBCL image (a "core") with the
runtime already compiled in, which takes about 0.1 seconds.

- **Location and name:** `~/.pcl-cache/core/pcl-<path-hash>-<content-hash>.core`.
  The name comes from the runtime's absolute path, its source,
  `sbcl --version`, the contents of the `cl/vendor/` tree beside it (§1a),
  the size and modification time of `~/.sbclrc`, and a format version
  (`tools/lib/PCLSbcl.pm`). Editing the runtime, replacing the vendored
  library, upgrading SBCL, or using a different checkout each produce a
  *different* name. There is no stale core, only a miss that rebuilds.
- **Build:** on first use, under a file lock so that concurrent runs do not
  race, and written to a temporary file that is then renamed into place. A
  failed build leaves `<core>.failed` for one hour and falls back to loading
  from source, with a message.
- **One core per runtime that still exists**, and a second one for the driver
  when the machine has more than 1 GB (§1c). Editing the runtime replaces that
  runtime's cores. Each core also names its runtime in a
  `pcl-<path-hash>.path` file beside it, and the next core *build* removes
  any core whose runtime path no longer exists (a deleted checkout). A core
  without that file is stamped the first time it is used, and removed only
  if nothing has used it for a week. The core the current run needs is
  never removed, and the pruning happens at build time, never on a warm
  start.
- `PCL_NO_CORE=1` always runs from source, `PCL_CORE=path` uses a named
  core, and `pcl --make-core` builds the core now and exits.
- **A checkout's cached core and an installed core are different things.**
  `tools/install-pcl` compiles the runtime once, at install time, into
  `<prefix>/lib/pcl/pcl.core`, so an installed `pcl` never waits for a core
  build on first use. A plain checkout builds its own core under
  `~/.pcl-cache/core/` instead (§7 says what an install shares and what
  stays per user).
- `PCL_SHOW_SBCL=1 pcl -e 1` prints the exact `sbcl --core …` command, so
  you can see which core a run used.

### 1a. Where cl-ppcre comes from

The runtime's one external Lisp dependency is
[cl-ppcre](https://edicl.github.io/cl-ppcre/), the regex engine that `m//`,
`s///` and `split` run on. It is **vendored**: the sources live in
`cl/vendor/cl-ppcre/`, carried verbatim from upstream, and
`cl/pcl-runtime.lisp` adds that directory to ASDF's search list
(`asdf:*central-registry*`) before loading it. A machine therefore needs
SBCL and nothing else: no Quicklisp, no `~/.sbclrc`, no distribution Lisp
package. `cl/vendor/README.md` records the version, the upstream commit and
the rule that the directory is never edited here.

- **Fallback:** if `cl/vendor/cl-ppcre/` is missing (a repackaged tree, or
  a deliberate test against another version), ASDF's ordinary search runs
  instead: a distribution package, Quicklisp, or whatever a `~/.sbclrc` set
  up.
- **When neither finds it,** the load fails with a message naming which of
  the two was tried. It never falls back silently.
- Because the vendored sources are compiled *into* the saved core, they are
  part of the core's name (above): replacing them rebuilds the core.
- `sbcl … --load cl/pcl-runtime.lisp --eval '(print (asdf:system-source-directory :cl-ppcre))'`
  says which copy an image loaded. The test `Pl/t/vendored-ppcre-01.t`
  checks that it is the vendored one, with an empty `$HOME` and ASDF's
  inherited configuration ignored.

### 1b. The compiler's own limits

PCL turns two knobs of SBCL's own compiler (s553c). Both are internal names
of SBCL, so each is looked up by name when the core is built, checked for the
shape it had in 2.5.2 and 2.6.0, and left alone when it is not there. The core
build then prints one line, `PCL: this SBCL (VERSION) has no usable
SB-C::NAME: ...`: compiling costs more, no answer changes.
`Pl/t/local-module-fasl-01.t` has a canary row for each, comparing PCL's
setting with SBCL's own in one process.

- **`*reoptimize-limit*` is 1** (SBCL: 10; task #6593). SBCL repeats its type
  derivation over a form while it still finds something. A counter that
  starts at a literal and is added literals many times (`my $s = 0;` and then
  100 lines of `$s += N;`) gives it one small step per round, and the time was
  cubic: 478 such lines took over two minutes. One round costs a tenth of that
  and the generated code runs as fast. It is one global setting at the end of
  `cl/pcl-runtime.lisp`, so every way of compiling generated code (a script's
  load, a module's `.fasl`, string eval, the exit build, an executable) has
  it, whether from a saved core or from source; the runtime's own functions
  are compiled before it, with SBCL's default. It lowers the cost, not the
  exponent.
- **A `.fasl` build lets go of finished subs** (task #6762). SBCL enters a
  compiler structure of every form with a dynamic-extent value into a table
  that lives until the file ends, and with it the whole internal form of that
  sub: about 0.7 to 5.6 MB per sub, so a module of 200 subs could exhaust the
  1 GB heap. In a `.fasl` build each `p-sub` first removes those entries at
  compile time (`%p-drop-dx-constant-keys`). The finished form is the only one
  that could ask for its entry again, so the `.fasl` is the same.

### 1c. How SBCL is started: the heap

**The problem** (task #5518). SBCL fixes the size of its heap (the "dynamic
space") when it starts. Until s555af no runner passed a size, so every program
got SBCL's default, 1,024 MB on the usual builds, and one that needed more died
"Heap exhausted" where perl grows to what the machine has. The size is a
ceiling, not a reservation: memory is taken from the machine as the program
uses it. But it is not free either, and most of this section is about what it
costs.

**The rules**

1. **Only the driver `pcl` sizes the heap from the machine** (a checkout's and
   an installed one; the sample runners run the driver, so they measure what a
   user gets). Every instrument (the gate, the sweep, the companion suite,
   `run-dist-t`, `runpcl`) starts SBCL exactly as before: a verdict must not
   depend on the machine, and a runaway test must still end at 1 GB.
2. **The heap is the machine's physical memory, at most 16,384 MB**
   (`$HEAP_CAP_MB`). Linux; elsewhere SBCL's default until #2196: the policy
   has an arm for macOS and the BSDs, but no CI leg runs there, so the memory is
   not read. There is no flag at all, so SBCL's own default, where the
   memory cannot be read, under strict overcommit (`vm.overcommit_memory` 2),
   and on a machine of 1 GB or less. Under `ulimit -v` it is the limit minus
   2,048 MB, or no flag if that leaves 1 GB or less.
3. **The driver's core is saved under the heap it is started with.** It is a
   second file beside the instruments' core, `...-h16384.core` (the size
   rounded up to a power of two), 70 MB on disk and about 8 seconds to build.
   If it cannot be built the driver runs on the instruments' core with SBCL's
   default heap.
4. **`PCL_DYNAMIC_SPACE_MB` is the user's knob** and wins over the machine. A
   value that is not a positive integer dies naming the variable. A per-file
   allowance of an instrument (`baselines/perl-suite-heap.tsv`) wins over both.
5. **A larger heap keeps the garbage collector of a 1 GB heap.** Whenever the
   driver's command line carries a heap above 1,024 MB, from whatever source,
   its first `--eval` sets the nursery and the per-generation triggers to the
   1,024 MB figures (`nursery_form`). A heap below 1,024 MB is left alone:
   SBCL's own nursery is smaller there.

`tools/lib/PCLSbcl.pm` holds all of it: `resolve_heap` (who wins),
`machine_heap` (the policy, a pure function with a guard row per arm),
`machine_facts` (what it reads), `nursery_form`. `pcl --cache-info` prints the
heap and where the number came from.

**What a larger heap costs at a start, and why the cap is 16 GB.** The program
`print "hi\n"` through `./pcl`, SBCL 2.6.0, median of 15 interleaved runs,
against 48.0 ms of CPU and 26.5 MB of RSS at 1,024 MB:

| started at | core saved at 1 GB | core saved at its own size |
|---|---|---|
| 2,048 MB | +17.7 ms, +49.0 MB | +1.4 ms, +4.3 MB |
| 4,096 MB | +18.5 ms, +51.0 MB | +3.6 ms, +6.8 MB |
| 8,192 MB | +21.5 ms, +55.0 MB | +5.2 ms, +10.6 MB |
| 13,224 MB (the machine) | +25.4 ms, +63.0 MB | +9.1 ms, +20.2 MB |
| **16,384 MB** | +25.5 ms, +63.0 MB | **+8.1 ms, +19.2 MB** |
| 32,768 MB | +34.2 ms, +79.0 MB | +19.1 ms, +35.4 MB |
| 65,536 MB | +53.6 ms, +111.0 MB | +35.0 ms, +76.2 MB |

The bound was written before the measurement: the largest power of two within
+10 ms and +20 MB. **16,384 meets it on the line, not with room.** Its RSS reads
+19.2 MB in the table that set it, +19.8 and +20.2 MB in two later runs with both
core files dropped from the page cache first, and **+26.7 MB in a run without
that, right after the core was written**. What goes over is not memory the
program takes: RSS also counts pages of the core file mapped from the page
cache, and more of them are mapped when the file is hot there. The private part
is one thing, the card table below. `/proc/self/smaps_rollup` of the two started
images (`Private_Dirty`, all of it anonymous): 2.4 MB at 1,024 MB and 17.4 MB at
13,224 MB, so +15.0 MB; everything else was clean file pages.

The same comparison for programs that allocate (base at 1,024 MB against the
tree at the machine's size, median of 5, interleaved; the bound was 5 % of CPU
and 20 MB):

| program | core files dropped from the page cache | not dropped |
|---|---|---|
| makes garbage, keeps nothing | +0.3 %, +15.9 MB | -0.2 %, +21.3 MB |
| keeps what it makes | +3.0 %, +19.1 MB | +3.6 %, +23.4 MB |

**What SBCL derives from the size at every start** (read in the 2.5.2 and 2.6.0
sources; the same functions in both):

| quantity | where | what PCL does |
|---|---|---|
| nursery, `bytes_consed_between_gcs` = size / 20 | `gc_allocate_ptes`, `src/runtime/coreparse.c` | set back (rule 5) |
| each generation's `bytes_consed_between_gc` = nursery / 5 | the same | set back (rule 5) |
| width of the GC card table: a power of two that covers the heap in 1 KB cards, one byte each, **written whole at start** | `compute_card_table_size` and `gc_allocate_ptes`, the same file | cannot be set from Lisp; about 1 MB per GB. This is what the cap bounds |
| page table and pin table, one entry per 32 KB page | `gc_allocate_ptes` | zeroed pages, untouched until used: no cost measured |
| "a large allocation is close to the ceiling", and the next trigger when it would pass the ceiling | `src/runtime/gencgc.c` | act only near the ceiling, where a larger one is the point |

PCL's own runtime reads the size in two places, both as a fraction of what is
left: `%p-side-scrub` and `*p-exit-build-heap-fraction*`.

*Why rule 3.* Compiled code holds the card-table width as a constant. A core
started with a heap that needs a wider table than it was saved with has **every
code object patched at start** (`gengcbarrier_patch_code_range`), which copies
those pages: the step of +18 ms and +49 MB between 1 and 2 GB. It is not a
relocation of the heap. A core saved wide and started small keeps its width.

*Why rule 5.* At 13 GB SBCL's nursery would be 661 MB. A program that makes a
million short-lived strings then used 751 MB instead of 86 and ran 1.6 times
slower, because it walked fresh memory instead of reusing the cache. `(setf
bytes-consed-between-gcs)` also lowers the first trigger (`src/code/gc.lisp`),
so the form holds from the first collection: `PCL_GC_LOG` shows the same
collections at 1,024 MB and at 13,224 MB (garbage: 16, all of generation 0;
keeping: 7, generations 0 0 0 0 0 0 1, the same live size after each). The gate
row counts them; without the form it reads 0 against 3.

**When memory does run out**

- One allocation larger than what is left reaches Lisp as a condition. The
  program dies with one line after the report SBCL's C runtime prints itself:
  `PCL: the heap of 512 MB is full (PCL_DYNAMIC_SPACE_MB sets its size) at FILE
  line N.`, exit status 1, END blocks run. `eval` does not trap it, as perl's
  `Out of memory!` is not trapped.
- When the heap fills **inside a collection**, SBCL's C runtime ends the process
  itself (`gc_heap_exhausted_error_or_lose`, `src/runtime/alloc.c`: "Heap
  exhausted, game over." and a backtrace, exit 1). No Lisp code runs there, so
  this one stays untidy. A heap already about 80 % full can turn the first kind
  into this one, because the line is printed after a collection.
- A **container or cgroup limit below the machine's memory** is not read: the
  kernel kills the program at the limit, silently, as it kills perl.
  `PCL_DYNAMIC_SPACE_MB` can name a smaller heap.
- **A compile that explodes is bounded by the program's own heap**, not by
  1 GB: it runs in the program's process, so under the driver it can take the
  machine's memory, and minutes, before it is an error (Template-Alloy, #6372).
  It has no smaller heap of its own.
- **A sample program runs on a 3 GB heap**: `tools/rosetta-corpus` sets
  `PCL_DYNAMIC_SPACE_MB=3072` for every step (a caller's own value wins),
  because one program past the queue's 4 GB memory fence ends the whole leg. A
  sample number therefore means "the program on a 3 GB heap", not on the
  machine's.
- **PCL needs more memory per kept value than perl** (about twice per line kept
  in a hash). That is the size of the data, not of the heap; #8340 has the
  numbers of a `foreach` over a `split` list.

### 1d. What the runtime does before it is saved (s555ae)

`%p-warm-image` is on SBCL's own `sb-ext:*save-hooks*`, so it runs in every
process that saves an image of the runtime, whichever tool builds it, and never
in a program (source mode, `PCL_NO_CORE=1`, has the same behaviour and pays the
cost at first use).  It compiles one regex of each common kind and uses the
matcher, because SBCL otherwise compiles five small functions of CL-PPCRE's classes in
the first process that uses a regex.  The hook binds every variable it could
change, so the saved image holds no trace a program can read: `$1`, `pos`, the
regex memos, `%INC`, the symbol tables and the random state are as without it.

## 2. The module cache

Every module a program `use`s or `require`s is transpiled once and, when it
qualifies (below), compiled once, not on every run. Under
`~/.pcl-cache/modules/` there are three files per cached module (the format
is specified in [`ir-spec.md`](ir-spec.md) §9.2b):

| file | contents |
|---|---|
| `<key>.lisp` | the module transpiled to Common Lisp |
| `<key>.deps` | the **dependency manifest**: which other modules this transpile read facts from, and their content hashes |
| `<key>-<runtime-id>.fasl` | that text compiled to native code, for one runtime build and one SBCL |

**The key** is a hash of the module's path, the compiler's version, and a
fingerprint of the compiler, the `perl` binary and PPI; so upgrading any
of them re-transpiles. [Appendix A](#appendix-a-what-the-cache-key-holds-and-why)
says exactly what goes in and why.

**Validity is a content manifest: editing a dependency re-transpiles the
module that depends on it.** A module's own source changing is caught by
its modification time. But a module's *parse* also depends on facts about
the modules it `use`s (whether a sub has a `(&@)` prototype, what a module
exports), so editing **only** the dependency invalidates every module whose
cached transpile read from it. The check is the `.deps` file: every
dependency listed there is re-hashed (an MD5 of its content, never a
modification time, because a `git checkout` restoring an old time must not
look valid), and a mismatch, or a missing or unreadable manifest, makes the
entry invalid. For example, with a module `A3.pm` that `use`s `B2.pm` and
calls one of B2's subs without parentheses, editing *only* `B2.pm` to drop
that sub's empty prototype changes `A3`'s next-run answer to match perl's
new parse, although `A3.pm` itself did not change
(`Pl/t/module-fasl-cache-01.t` tests this shape).

**A dependency that moves counts as a change too.** The same `use`d *name*
can start resolving to a **different file**, which changes the parse just
as an edit does, while the recorded file still exists and still hashes the
same. Two ways this happens: you create `d1/B.pm` on an `-I` directory that
was already on the list, shadowing the `d2/B.pm` the transpile read; or you
change the `-I` list itself, which a script's key notices (§2c) and a
module's key cannot. Both re-transpile. The manifest records how each
dependency was found (a facts overlay beside the module itself was not searched
for and is a plain `file` dependency; else the directories the compiler searched before the hit,
and whether the hit was in a `use lib` directory or PCL's `lib/` rather
than on perl's own search path), and the next run re-checks exactly those
facts. A module you have not touched, whose dependencies have not moved,
stays valid indefinitely, and the check costs one `stat` per searched
directory.

**Every module is compiled once, wherever it was found** (since s540,
task #4986, the USER's ruling). A module under `use lib`, `-I`, `PERL5LIB`
or `.` (your own modules, or a CPAN distribution's `lib/` while its tests
run) gets a `.fasl` and reuses it, exactly like an installed module. Until
then such a module was cached as readable text only and SBCL compiled that
text again on every run: 0.53 s per run for a 2,434-line module, against
0.055 s from its `.fasl` (Appendix B), and 1,412 of the 2,154 seconds PCL
spent on the CPAN board (`docs/cpan-speed-comparison-s540.md`). Staleness
was never the reason: a `.fasl` is valid exactly while its `.lisp` is, by
the same manifest. Editing the module, editing only a module it `use`s,
replacing it by a file of the same size in the second its entry was written,
pointing `-I` at another directory with a module of the same name, and
changing `PCL_OPT` each rebuild it (`Pl/t/local-module-fasl-01.t` tests the
five). The one change no `stat` can see is a same-size rewrite whose
modification time is set BACK with `utime` (`docs/not-supported.md`
`ns-cache-same-size-rewrite`).

**A module first met while another module's `.fasl` is being built gets
its own `.fasl` in the same run** (task #4963). SBCL cannot nest one compile
inside another, so such a module runs from its text at that moment and its
build is done when the outer build finishes. Before s540 it was simply left
as text, and got its `.fasl` only on a later run: a program's cache needed
one run per level of nested `use` to settle.

**Entries are written under a name with the process id and renamed into place,
so a half-written one is never loaded.**  Programs that start at the same time
on an empty cache each do the work and the last rename wins: eight first
Test::More runs at once compile `lib/Test/Builder.pm` eight times (s555ae).
That is accepted, because it happens once per compiler version and a lock would
make every program wait for another one's compile.

**The compile policy is two directory lists**, read at run time
(`PCL_COMPILE_DIRS` and `PCL_NO_COMPILE_DIRS`, §6). Unset, every module is
compiled. `PCL_NO_COMPILE_DIRS=DIR` keeps the modules under `DIR` as
readable text (an edit loop that wants to read the transpiled module, say),
and `PCL_COMPILE_DIRS=DIR:...` compiles only what is under the listed
directories. A module that is not compiled still gets the `.lisp` cache and
the manifest check.

**The cache directory** is `$PCL_CACHE_DIR` (default `~/.pcl-cache`),
looked up once per **process** and never built into a saved core, so a
shared core built by root does not send every user's modules into root's
home. There is one resolver on each side: `PCLPaths::cache_root` in Perl
and `%p-default-cache-dir` in the runtime.

**Pruning is by last use, not age.** A cache hit re-stamps its entry (at
most once a day), and anything untouched for 30 days is deleted, in
`modules/`, `scripts/`, `evals/`, `ext/` and `proto/` alike
(`*pcl-cache-max-age*`). There is no age limit on *validity*: an untouched,
unedited entry stays a hit indefinitely. The prune never costs startup
time. It runs only on a cache **miss**, at most once per process, and the
scan itself happens at most once a day across processes (a `.last-prune`
file in the cache directory claims the day). It is one walk of those five
directories comparing modification times, and takes milliseconds.
A warm start never reaches it.

**The directory is created with mode `0700`, and an unsafe one is
refused**, because a cached module is compiled code that will be loaded and
run. PCL refuses a cache directory owned by another user, or writable by
group or others, with a normal `die` that `eval` can catch, naming the fix:

```
PCL: refusing to use the cache directory DIR: it is group- or
world-writable (mode 0775). A cached module is compiled code, so PCL keeps
its cache private. Fix it with: chmod 700 DIR -- or set PCL_CACHE_DIR to a
directory you own
```

(A directory PCL creates itself is always `0700`; this fires only on one
made by hand with `mkdir`, which follows the shell's umask.)

## 2c. The script cache: the program itself is an entry too

The program you run is cached like a module. On a 1,211-line script, a run
that transpiles and compiles everything takes about 6.6 seconds; a run
from the cache entry takes 0.037 seconds (measured 2026-09-17).

- **Where:** `~/.pcl-cache/scripts/`, with the same three files per entry
  as §2 (`.lisp`, `.deps`, `<key>-<runtime-id>.fasl`) and the same 30-day
  last-use prune. `pcl --cache-info` counts them separately.
- **Validity** is the same as §2: the entry must be newer than the script,
  and every module whose prototypes or exports its transpile read must
  still hash to what was read. Editing the script, **or editing only a
  module it uses**, re-transpiles it on the next run. A moved dependency
  (§2) is caught the same way.
- **The key holds more than a module's key**, because a program's output
  depends on more. Besides the absolute path, the generation and the
  compiler fingerprint (Appendix A), it holds **the path as you typed it** (`$0` is
  that string verbatim, so `pcl ./p.pl` and `pcl p.pl` are two entries),
  **the `-I` list, the current directory and `PERL5LIB`**. The last three
  matter: a different `-I` can resolve the same `use`d name to a
  *different* file, and which file that is changes the parse. With two
  directories whose `B.pm` differ only in an empty prototype, perl answers
  8 and then 107, and a key without the search path would answer 8 twice.
- **The main script is compiled to a `.fasl` by default**, like every
  module (§2), and it is also exempt from a `PCL_COMPILE_DIRS` list: a main
  script is always under `.`, `-I` or `PERL5LIB`, so a list that leaves
  those out would mean paying the SBCL compile on every run, and the cache
  would buy nothing. The off switches still apply: `PCL_NO_FASL_CACHE=1` or
  a `PCL_NO_COMPILE_DIRS` match leaves the entry as readable text, and
  `--no-cache` or `PCL_NO_CACHE` skips the cache entirely.
- **Not cached:** `pcl -e CODE` (written to a temporary file with a fresh
  random name, so an entry keyed on the path would leave one dead entry
  behind per run), and a file run with any source-changing switch on the
  command line (`-n -p -l -0 -g -a -F -i -s -x -E -M -m -w -C -T -t -c`):
  the entry's key does not carry the switches.  A script's OWN `#!`
  switches are part of its bytes, so it is cached.  `-I` alone does not
  stop the cache (the `-I` list is part of the key).  An uncached run
  compiles the program every time: measured 2026-10-04 (median of five,
  load 1.4), `pcl -e 'print "hi\n"'` took 181 ms, `pcl -l h.pl` 184 ms
  and `pcl -lane ... file` 191 ms, against 41 ms for the cached
  `pcl h.pl` (`h.pl` is the one-line `print "hi\n";`; Appendix B).
- **A script edited in the same second its entry was written is
  re-transpiled once more,** because validity requires the entry to be
  *strictly* newer than the source. That errs towards doing the work again.
- **The first run builds the script's fasl AFTER the program, in a forked
  worker** (s552e, #6704; ir-spec §9).  The run loads the program's text, and
  when the program has ended the process forks: the worker compiles the fasl
  and leaves with `_exit`, the program's process waits for it (so the second
  run finds the fasl) and then exits with the PROGRAM's status, whatever the
  worker died of -- SBCL ends a process with no condition to handle when its
  heap runs out inside a collection or its thread-local slots run out, and
  before s552e that turned a finished program's status into 1.  A build that
  fails is silent, like a module build's; its `<fasl>.failed` marker holds the
  cause (`exit 1: Heap exhausted, game over.`, `killed by signal 9`,
  `fork failed: ...`) and refuses the next build for an hour, as for a
  module.  `PCL_FASL_DEBUG=1` shows the worker's own lines.  Ctrl-C while the
  worker compiles ends both at once, with the program's status.  Module
  fasls built DURING a run are still built in the program's process; the
  modules a nested load deferred (#4963) are built by the worker.
- `runpcl`, and the runners for perl's test suites, do **not** use the
  script cache: they measure the transpile, and none of them goes through
  `pcl`.

## 3. String eval has its own disk cache

Generating code with `eval "STRING"` when a module loads is a standard
pure-Perl idiom (JSON::PP, Moo and Sub::Quote, Class::Accessor, Moose,
Type::Tiny; one measured case runs 80 such evals). So each distinct eval
text's transpile is kept under `~/.pcl-cache/evals/`, one `.lisp` and one
`.deps` per entry, and a program does not pay those transpiles every time
it starts.

The key is exactly what decides the output and nothing more: the Perl text,
the caller's package, the names of any captured lexical variables and the
feature set in force, plus the compiler generation and the same **compiler
fingerprint** a module's key holds. So an eval entry is no more shareable
between two PCL trees, or across a PPI upgrade, than a module's is
(`%p-eval-cache-stem`, and the section "THE STRING-EVAL DISK CACHE" in
`cl/pcl-runtime.lisp`). Validity uses the same `.deps` manifest as §2: an
eval that `use`s a module is re-transpiled when that module's content
changes. A **failing** eval (a syntax error in the string) writes no entry:
perl retries a failing eval every time, so PCL does too. This directory has
no natural size limit (an eval per loop iteration is ordinary Perl, and a
few of perl's own test files leave hundreds of entries each), so it is the
one where the 30-day last-use prune matters most.

`pcl --no-cache` or `PCL_NO_CACHE=1` disables this together with the module
and script caches: one switch for all three. `pcl --cache-info` lists
`evals/` beside the others, and `pcl --clear-cache` removes it.

## 3a. The answers of `--ask-perl-about-imports` (s552a)

`pcl --ask-perl-about-imports` (environment: `PCL_ASK_PERL_ABOUT_IMPORTS=1`,
or `=Module::A,Module::B` for only those modules' lines) is the OPT-IN second
source of parse facts (task #2610): for a `use` line whose imports PCL cannot
read from the module's source, the transpiler asks a child of the perl that
runs it what the line imports, and parses with that answer
(`Pl/AskPerl.pm`; which lines, `Pl::Parser::use_unresolved_reason`).
**Without the setting PCL runs no code of yours while it compiles; with it,
the child perl runs the module's top level**, as perl itself does at that
line.

Each answer is kept under `~/.pcl-cache/ask/`, one JSON file per line. The
key is the line's text, the module name, the library directories the child
was given (the program's `use lib` directories above the line, `-I`,
`PERL5LIB`, perl's own; never PCL's shim `lib/`, #6308) and the perl
binary. An entry also records the content hash of **every file the line
loaded** (the child's `%INC` difference), and a lookup whose files do not
all hash the same asks again. So a second transpile of the same program
asks nothing (`Pl/t/detect-01.t`: a module that writes a marker file at
load writes it once). A line perl cannot answer (the module is absent, dies
at load, or takes longer than 10 seconds, ``;
`PCL_ASK_PERL_TIMEOUT` shortens it for a test) leaves no entry; the static
reading stands for it and one STDERR line says so.

The setting is part of the **compiler fingerprint** (Appendix A) when it is
set, and only then: a module, script or eval entry written with it is never
read without it, and the other way round, while a run without it computes
every key exactly as before the setting existed. The files a line loaded
are also dependencies of the transpile that asked (the `.deps` manifest of
§2), so editing one re-transpiles the program. A **timed-out** line is the
one exception to "a cache cannot change a result": its static reading is
cached like any emission, and `pcl --clear-cache` (or touching the program)
asks again. `pcl --cache-info` lists `ask/`; `pcl --clear-cache` removes it.

## 4. The compiled extensions (pack, mro, warnings, xs)

`cl/pcl-pack.lisp`, `cl/pcl-mro.lisp` and `cl/pcl-warnings.lisp` are
Perl-to-Lisp transpiles of PCL's `pack`, `mro` and `warnings` support,
checked into the tree so that PCL does not need perl to build them at run
time; `cl/pcl-xs.lisp` is hand-written Lisp. They load into a running
program on first use of `pack`/`unpack`, `mro::...`, `warnings::...` or an
XS module, never before ([`extensions.md`](extensions.md)).

Each is compiled once and cached, with **the same machinery as §2**: a
temporary file renamed into place, the `.failed` marker, and the 30-day
last-use prune. The saving is large: `cl/pcl-pack.lisp` takes 4.26 seconds
to load as text and 0.004 seconds as a compiled file (measured 2026-09-20).
It matters beyond `pack` users: `Sub::Quote` calls `pack("F",0)` when it
loads, and Moo loads `Sub::Quote` for any `has`, so every Moo class with an
attribute reaches `pack`.

One thing differs from a module, because an extension is not a transpile:

> **The key is the extension file's own bytes**, plus the runtime identity
> (Appendix A). An entry is `<cache>/ext/<name>-<content stem>-<runtime
> identity>.fasl`.

A module entry is keyed by its *path* and checked against a dependency
manifest. An extension has no separate source to fall out of date with, so
there is nothing left to check: **a stale extension entry cannot be
reached.** Regenerate `cl/pcl-pack.lisp`, and the next run computes a
different name, builds a new entry, and deletes the superseded one *for
this runtime* (entries built against a different runtime belong to another
tree and simply age out).

Two notes:

* `--no-cache` and `PCL_NO_CACHE` do **not** turn this off, deliberately.
  That switch answers "is it the cache?" about a transpile of *your* code.
  An extension is a checked-in file compiled against this runtime and keyed
  by its bytes, which is exactly what the saved core of §1 is, and
  `--no-cache` does not disable the core either (`PCL_NO_CORE` does).
  Since s555ae the same holds for **a module file in PCL's own `lib/`** and for
  what such a file loads: `--no-cache` still uses and writes its entry
  (`%p-skip-cache-p`, decided by the file's place, never by a name).  The entry
  is keyed by the compiler, the generation, the runtime and the file, as every
  module's is, so an edit of any of them rebuilds it.
  **`PCL_NO_FASL_CACHE=1`** is the switch, and it turns off every compiled
  file at once.
* Every failure (an unreadable file, a refused build, a broken compiled
  file) ends in loading the text, so the worst case is the slow path, never
  a wrong answer. `PCL_FASL_DEBUG=1` names the path taken for each
  extension (`FASL HIT`, `fasl-build` or `TEXT`).

## 4a. In memory, for one run: the regex memos

Not a disk cache, but the same question ("does it grow?") is asked of it. A
running program keeps the patterns it has compiled, by their text, so a
pattern built at run time (`/$re/`, `split /$sep/`) is compiled once and not
per match. A pattern built from *data* (`/^\Q$user\E/`) is a new text per value,
so the memos are bounded: a pattern text and its compiled matcher are kept in two
generations of at most 4,096 entries each (`*p-regex-memo-cap*` in
`cl/pcl-runtime.lisp`; both memos full hold 25 MB of short patterns, 32 MB of
patterns with four groups). A pattern still in use stays; one that falls out is
compiled again (about 9 microseconds) if it comes back. Literal patterns and
`qr//` objects hold their own compiled form and are never dropped while the
program can reach them. The memo of `eval "STRING"` texts has no such bound
(about 0.85 KB per distinct text for the run).

## 5. Measured numbers

Moved to the end of the page: [Appendix B](#appendix-b-measured-numbers).

## 6. Settings

### Environment variables

| variable | meaning | default |
|---|---|---|
| `PCL_CACHE_DIR` | root of every per-user cache: `modules/`, `scripts/`, `evals/`, `ext/`, `proto/`, `ask/`, `core/`, `xs/` | `~/.pcl-cache` |
| `PCL_COMPILE_DIRS` | colon-separated directories (`PERL5LIB` syntax); a module under one is compiled to a `.fasl`, and set, the list REPLACES the default. `*` = every directory. The **main script** is exempt from this list (§2c) | every directory (since s540, #4986; before it, perl's installed library directories and PCL's own `lib/`) |
| `PCL_NO_COMPILE_DIRS` | same syntax; a module, or the main script, under one is **never** compiled to native code (it still gets the `.lisp` and manifest cache); wins over `PCL_COMPILE_DIRS` on any match. `*` = compile nothing | empty |
| `PCL_NO_FASL_CACHE=1` | the older name for `PCL_NO_COMPILE_DIRS='*'`; also the one switch that turns off the **compiled extensions** of §4 | |
| `PCL_NO_CACHE` / `pcl --no-cache` | this run reads and writes no module cache, **no script cache and no eval cache**: one switch. It does *not* disable the saved core (§1) or the compiled extensions (§4), which are compiles of files in PCL's own tree, keyed by their bytes, nor the modules of PCL's own `lib/` (§4, s555ae) | off |
| `PCL_OPT` | switch named speed optimizations off (`PCL_OPT=none` is the fully generic output). Not a cache setting, but it selects different compiler output, so it is part of the compiler fingerprint, together with `PCL_NO_RAW_VERDICT`, `PCL_FACTS` and `PCL_IR_PLAIN`: a run under one setting never reads an entry written under another. `pcl --cache-info` prints the ones in force | all optimizations on |
| `PCL_ASK_PERL_ABOUT_IMPORTS` | `1`: ask perl what each unresolved `use` line imports (§3a); `Module::A,Module::B`: only those modules' lines; unset or empty: never (PCL runs no code of yours at compile time). Part of the compiler fingerprint when set, and only then | unset |
| `PCL_ASK_PERL_LOG=FILE` | append one line per asked `use` line (asked / cached / failed, the line, the module, seconds, names, names perl and the static reading disagree on, why it was asked): the measurement side channel | unset |
| `PCL_NO_CORE=1` | never build or use a saved core; always load the runtime from source | off |
| `PCL_CORE=path` | use this specific saved core | |
| `PCL_DYNAMIC_SPACE_MB=N` | the heap of a run in MB (§1c): a ceiling, not a reservation. A value that is not a positive integer dies | `pcl`: the machine's memory, at most 16384 (Linux; elsewhere SBCL's default until #2196). Every other runner: SBCL's own default |
| `PCL_FASL_DEBUG=1` | trace each module and extension load: `FASL HIT`, `fasl-build` or `TEXT`, and why | off |
| `PCL_SHOW_SBCL=1` | print the exact `sbcl` command line a run starts (which core, which flags) | off |

### Which switch gives which run (s555ae)

| you want | say |
|---|---|
| your own code transpiled again, nothing of it kept | `pcl --no-cache` or `PCL_NO_CACHE=1`; files of PCL's own `lib/` and the extensions keep their compiled form |
| PCL's own `lib/` files from their text, everything else as usual | `PCL_NO_COMPILE_DIRS=<checkout>/lib` |
| every module and extension from its text | `PCL_NO_FASL_CACHE=1` |
| nothing taken from any earlier run | `PCL_CACHE_DIR=<a new empty directory>` |

### Flags

| flag | what it does |
|---|---|
| `pcl --cache-info` | where the cache is, size and count per kind, which core this run would use and why, the compile policy in effect, and the compiler fingerprint with the perl binary, the PPI sources and the output-selecting environment it hashed. **The** diagnostic for "PCL did not notice my change" |
| `pcl --clear-cache` | removes everything under `PCL_CACHE_DIR` that PCL made: modules, scripts and evals (`.lisp`, `.fasl`, `.deps`, `.failed`), compiled extensions, prototype notes, the answers of `--ask-perl-about-imports` (`ask/`) and saved cores. One flag, no selection; the core rebuilds on the next run (about 20 seconds). **Not** the XS artifacts (`tools/pcl-xs-install --clean` removes those) |
| `pcl --no-cache` | this run only: skip the module, script and eval caches entirely. Not the core (§1), the compiled extensions (§4) or the modules of PCL's own `lib/` (§4): `PCL_NO_CORE` and `PCL_NO_FASL_CACHE` are those |
| `pcl --ask-perl-about-imports[=LIST]` | ask perl what each unresolved `use` line imports (§3a); sets `PCL_ASK_PERL_ABOUT_IMPORTS` for every process of the run. A misspelled `--ask-perl-about-...` dies naming the questions there are |
| `pcl --version` | PCL version, cache generation, SBCL version, PPI version |
| `pcl --make-core` | build the core `pcl` starts now (§1c), then exit |

`pcl --help` has the live, authoritative text.

## 7. Several users, several checkouts, and CI

- **The cache is per `$HOME`** (or per `$PCL_CACHE_DIR`): two users, or one
  user with two different `PCL_CACHE_DIR`s, share nothing.
- **Each checkout or `git worktree` gets its own runtime core:** the core's
  name includes the runtime file's absolute path, so two trees never
  collide there, even with byte-identical runtime source.
- **The module and eval caches are shared** across every tree using the
  same `$PCL_CACHE_DIR`, but only between trees with the same **compiler
  fingerprint** (Appendix A: the PCL tree's path and its files, plus perl and PPI).
  Two checkouts, or two branches in development, get *different* keys and
  cannot read each other's entries. A checkout and an install of the same
  source are two trees by path, so they do not share either.
  `pcl --cache-info` prints the fingerprint the run computed.
- **The compiled extensions (§4) are shared more widely, on purpose:**
  their key is the extension file's bytes plus the runtime identity, and
  neither includes a path. So a checkout, a `git worktree` of it and an
  install of the same source all reach the *same* `ext/` entry, and only one
  of them pays the compile. Two trees whose runtime source differs get
  different entries, and neither deletes the other's.
- **A shared, system-wide install** (root installs to `/opt/pcl` and
  several users run it) works for the module and eval caches: each user's
  `pcl` writes its own cache under their own home, never under the install
  prefix. **One known limitation:** a saved core remembers the ASDF cache
  directory of whoever *built* it, so any `asdf:load-system` work done from
  a shared install's core (recompiling the vendored cl-ppcre, say) can
  target a directory another user cannot write to. Ordinary Perl `use` and
  `require` are unaffected.
- `tools/install-pcl --uninstall` removes the installed tree and its
  wrappers only. It never touches any user's `~/.pcl-cache`; use
  `pcl --clear-cache` for that.

See also: the "Caches" paragraph in [`README.md`](../README.md) (the short
version), [`ir-spec.md`](ir-spec.md) §9.2 and §9.2b (the on-disk format,
normative), and [`test-infrastructure.md`](test-infrastructure.md) (the
saved core's development history and how PCL's own tests use it).

## Appendix A. What the cache key holds, and why

**What the key holds, and so what a change to it re-transpiles.** The
`<key>` is a hash of the module's absolute path (its true name, plus the
path as the loader spelled it when that differs: the transpile embeds the
spelling in `__FILE__`, a die's location and the location registers, so
`require "./lib/M.pm"` and an `@INC` search finding `lib/M.pm` are two
entries; s543a), the cache *generation*
string (which changes whenever the compiler's output changes), and a
**fingerprint of the compiler that writes the entry**: the PCL tree's own
path, the modification time and size of every `Pl/**.pm` and of `pl2cl`,
the `perl` binary first on `$PATH`, and every one of PPI's own `.pm` files.
The `.fasl` name adds the runtime identity (`cl/pcl-runtime.lisp`'s content
plus the SBCL version), because a compiled file has this runtime's macro
expansions built in.

PPI and perl are part of the fingerprint because **a transpile's output
depends on PPI's token stream**. PCL's repairs of PPI's tokenizing are
keyed on PPI 1.291's stream, and a PPI release that fixes one of the bugs
in [`ppi-upstream-bugs.md`](ppi-upstream-bugs.md) changes that stream. A
perl *major* upgrade moves the library directories, so module paths and
keys move with them; the case this covers is the **in-place** upgrade (a
distribution PPI update, `cpanm PPI`, a same-version perl rebuild), where
nothing else in the key would move. The fingerprint uses modification time
and size rather than a version string because `$PPI::VERSION` does not
change for a patched PPI, and `$]` does not change for a rebuilt perl. The
cost, measured 2026-09-17: about 95 extra `stat` calls, about 0.8
milliseconds, paid once per process that loads a module and invisible in a
`pcl` run's wall time. The compiler's prototype notes (`proto/`) are keyed
on the same fingerprint.

The fingerprint also hashes the environment that selects an emission:
`PCL_OPT`, `PCL_NO_RAW_VERDICT`, `PCL_FACTS` and `PCL_IR_PLAIN` always (an
unset one as empty), and `PCL_ASK_PERL_ABOUT_IMPORTS` only when it is set
(s552a), so that a run without it computes the key it computed before the
setting existed (`*p-emission-env-vars*` / `*p-emission-env-vars-when-set*`
in the runtime, `@EMISSION_ENV` / `@EMISSION_ENV_WHEN_SET` in
`Pl/ProtoCache.pm`; `Pl/t/cache-surface-01.t` compares the two halves).

## Appendix B. Measured numbers

Each row is an A/B comparison on one machine, best of several interleaved
runs. Treat them as "this cache is worth roughly this much", not as a
portable benchmark. The rows stack: `use JSON::PP` with no compiled caching
at all took 13.4 seconds; module compilation (§2) brought it to 1.43
seconds, and the string-eval cache (§3) on top, since JSON::PP's own loader
uses `eval`, to 0.41 seconds.

| what | before | after | measured | what changed |
|---|---|---|---|---|
| startup, warm core, no `use` | | ~0.17 s | 2026-09-05 | |
| `use Carp` | 0.406 s | 0.216 s | 2026-09-05 | module compilation (§2) |
| `use Scalar::Util qw(blessed)` | 0.337 s | 0.170 s | 2026-09-05 | module compilation |
| `use Moo` | 1.127 s | 0.417 s | 2026-09-05 | module compilation |
| `use JSON::PP` | 2.751 s | 1.432 s | 2026-09-05 | module compilation alone |
| `use JSON::PP` (9 dependencies) | 1.118 s | 0.999 s | 2026-09-06 | the dependency-hash check adds no measurable cost |
| `use JSON::PP; print 1` | 1.13 s | 0.41 s | 2026-09-07 | the string-eval cache (§3), on top of the above |
| `eval "1"` | 0.304 s | 0.172 s | 2026-09-07 | the string-eval cache |
| `use Moo` | 0.343 s | 0.201 s | 2026-09-07 | the string-eval cache |
| `use JSON::PP`, cold, no compiled caching at all | 13.42 s | | 2026-09-05 | the baseline |
| `pack("N",1)` | 5.588 s | **0.280 s** | 2026-09-20 | the extension cache (§4) |
| a Moo class with one `has` | 5.774 s | **1.050 s** | 2026-09-20 | the extension cache; it never mentions `pack`, but `Sub::Quote` does |
| loading `cl/pcl-pack.lisp` | 4.262 s as text | **0.004 s** compiled | 2026-09-20 | the extension cache (the one-time compile costs 4.70 s) |
| `pcl hello.pl` (1 line) | 0.181 s | **0.033 s** | 2026-09-17 | the script cache (§2c); the first run costs 0.203 s |
| `pcl cl/pack-impl.pl` (1,211 lines) | 6.571 s | **0.037 s** | 2026-09-17 | the script cache; the first run costs 7.256 s, and perl itself takes 0.006 s |
| `pcl -e 'print "hi\n"'`, `pcl -l h.pl`, `pcl -lane ... file` (switches on the command line: never cached) | 0.181 s, 0.184 s, 0.191 s | | 2026-10-04 | median of five; the cached `pcl h.pl` took 0.041 s in the same run, `perl -e` 0.002 s |
| the compiler fingerprint, per process | 1.15 ms | 1.95 ms | 2026-09-17 | the perl and PPI part of the fingerprint (Appendix A) |
| a program using one 2,434-line module of its own (`use lib`), every run | 0.652 s | **0.056 s** | 2026-11-15 | every module compiled once (§2, #4986); perl takes 0.009 s |
| the same program's FIRST run (a fresh cache) | 5.224 s | 6.023 s | 2026-11-15 | the one-time compile of the module (+0.8 s), the path an installed module always took |
| Text-CSV's `t/16_import.t`, warm (the module cache filled by a first run) | 5.69 s | **0.81 s** | 2026-11-15 | the dist's modules compiled once (#4986): module compile 4.86 -> 0.00 s; the cold run 15.7 -> 16.6 s |
| Text-CSV's whole test suite, warm (23 files, CPU) | 115.6 s | **25.1 s** | 2026-11-15 | the same; before = `tools/board-timing.pl`'s 2026-11-13 run (95.8 s of it compiling the dist's modules), after = a quiet run (0.0 s of module compile; perl takes 2.3 s) |
| a program that uses PCL's bundled PPI as a library (`use lib` of `vendor/PPI/lib`, 112 modules), second and third run | 112.4 s, 107.2 s | **0.94 s, 0.91 s** | 2026-11-15 | the program's own `-I` of that directory is kept for the modules' transpiles (#4987), so nothing is rebuilt; the first run 121.7 -> 106.6 s |

## A package under the fasl loader (#7050, s553g)

Text and fasl do not meet a package in the same order.  From the TEXT the
preamble's `p-defpackage` makes the package, using `:cl` and `:pcl`, and
`p-declare-sub` then shadows the name of each sub the file defines before
anything reads it.  From the FASL SBCL reads the symbols of a whole top-level
component before the component runs; those of a package that does not exist yet
it keeps in a deferred package object, which `make-package` / `defpackage` then
hands over as the new package.  So `main::pl-ok` of a script's own `sub ok { }`
is already there when the package begins to use `:pcl`, which exports `pl-ok`
for the test shim: a name conflict, on every run from the second on.

`%p-make-package` is the one maker of a Perl package, in both doors and at run
time: it makes the package using nothing, shadows what it already holds, then
uses `:cl` and `:pcl`.  What it holds is the program's own by construction: an
inherited symbol is dumped under its home package.  Example: `sub ok { 1 }
print ok(), "\n"` prints `1` on every run.  Guard: `Pl/t/script-cache-01.t`.
