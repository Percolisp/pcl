# The TAP layer audited for unfalsifiable assertions (task #202, s330)

Ruled in `docs/fable-answers-s328.md` §3 and run before #204/#189.

**The question:** which assertion in `cl/pcl-test.lisp` has *no reachable
failure path* — i.e. reports `ok` for a claim it never checked?  This is
#152's bug ("a closed set of outcomes where one outcome is unreachable")
located in the instrument instead of the runtime, which is worse: a wrong
runtime answer shows up as a failing row, while a wrong HARNESS answer shows
up as a green board.

**Method:** one inverse probe per TAP-emitting function — drive it into the
state where it must say `not ok`, run the same file under real perl, and
compare row for row.  Probes live in the session scratchpad; the ones worth
keeping are `Pl/t/tap-assert-01.t` (16 rows).

**Accept criterion (Fable's):** every TAP-emitting function either (a) has a
reachable failure path proven by an inverse probe, or (b) says so loudly when
its claim cannot be checked.

---

## The policy question this raised, and the answer taken

Rule 12 (as sharpened in `fable-answers-s328.md` §1) says a missing case that
should have produced a VALUE the program consumes must DIE.  An assertion's
"value" is its verdict, which the sweep then publishes — so the literal
reading says *die inside the harness*.

**Decision taken here: an assertion whose claim cannot be evaluated emits
`not ok` with a diagnostic naming the reason, not a die.**  Reasons:

1. It cannot be mistaken for a pass — the disease #202 exists to cure.
2. It names itself in the row's own diagnostic, so it is not silent; the
   sin §1 identifies is the silence, not the fall-through.
3. A die in the harness converts ONE unverifiable row into an aborted file,
   losing every row after it — the measured 88-row lesson from s328's
   `goto` experiment, applied to the instrument that does the measuring.
4. It is what Test::More itself does: an operator its string eval cannot
   compile fails the test and diags the error.

The one exception is `plan()`, which does die: the plan is the count the
WHOLE file is judged against, so an unrecognized plan form leaves nothing
checkable and there is no row to attach a diagnostic to.

---

## Inventory: every TAP-emitting entry point

| function | failure path | verdict |
|---|---|---|
| `ok` / `pass` / `fail` | direct | reachable (pass/fail are *defined* as one-sided) |
| `is` / `isnt` | value compare incl. undef pairs | reachable |
| `like` / `unlike` | match / no-match | **was broken** — see F1 |
| `cmp_ok` | operator dispatch | **was broken** — see F3 |
| `is_deeply` | structural compare | reachable (diag improved, F8); Test::More's `_deep_check` since s548c (F17) |
| `use_ok` / `require_ok` | load error | reachable since s328; description fixed (F4) |
| `isa_ok` | the `isa` METHOD, UNIVERSAL::isa's reftype rule | reachable; descriptions were one key for four claims (F5); a NAME is quoted, the verdict is Test::More's (F15) |
| `new_ok` | `CLASS->new(@ARGS)` dies, or `isa_ok` on what it returns | added s548c (F18) |
| `can_ok` | `p-can` per method | reachable; naming + degenerate calls fixed (F6) |
| `skip` / `skip_all` | one-sided by definition | correct |
| `skip_without_dynamic_extension` | **never checked its claim** (F7) | fixed |
| `plan` / `done_testing` | count claim | unrecognized form was silent (F9) |
| `eq_array` (feeds `ok`) | length + element compare | reachable |
| `eq_hash` (feeds `ok`) | **type-errored on every call** (F2) | fixed |
| `eq_set` (feeds `ok`) | refs in order + string-sorted rest, deep compare | reachable (#3432, s521c: was absent -- "Undefined subroutine") |
| `todo_skip` | one-sided by definition (a TODO row) | added s539a (#4884): COUNT `not ok N # TODO & SKIP WHY` rows, `last TODO` |
| `subtest` | the child's own verdict (failures, plan mismatch, no tests run) | reachable (#1576, s521c: was absent); `plan skip_all` inside is a parent SKIP row, never an exit; a die inside closes the child, reports the parent row and propagates (perl 5.40); a forked child leaves the subtest to the parent (F19) |
| a test NAME (every row above) | -- | written as Test::Builder writes it: `\#`, a newline continued with `# ` (F16) |
| the STREAM (every row above) | -- | since #3530 (s521c): Test::More's OWN dup of descriptor 1, taken at the first `use Test::More` (`*tap-stream*`), so closing or re-opening STDOUT loses no row; test.pl callers keep the current STDOUT.  Since #6140 (s548c) TWO streams, as perl: diagnostics on a dup of descriptor 2 (`*tap-err-stream*`), a TODO row's on the TAP stream; `PCL_TAP_DIAG=stdout` = the runners' single stream (F20) |

## Findings

**F1 — `unlike` could not fail.**  Its scanner call ended in `(error () t)`:
any pattern cl-ppcre refused to compile became a **PASS**.  `unlike($s, "(")`
was an assertion with no reachable failure path in the most literal sense.
`like`'s twin arm was `(error () nil)` — safe by luck, not by design.
Fixed: `like` and `unlike` are now one function (`%test-like`) over one
matcher (`%test-regex-match-p`), and a scanner error is a `not ok` naming the
error in both directions.

**F2 — `eq_hash` had never worked.**  `(p-box-value (unbox ref))` unwraps
twice, so every real hashref type-errored (`The value #<hash-table …> is not
of type P-BOX`) and killed the file.  The inverse probe was the first code
ever to call it.  Fixed to the same single unwrap `eq_array` uses.

**F3 — `cmp_ok` manufactured verdicts for four ordinary operators.**  The
dispatch knew twelve operators and answered everything else with a comment
plus a **FAIL**, so `cmp_ok(1,'<=>',2)` (true in perl) and
`cmp_ok($s,'=~',qr/x/)` were published as failures.  `<=>`, `cmp`, `=~`, `!~`
implemented; anything still unhandled reports `not ok` naming the operator.
(Corpus check first: perl-tests uses only `== != < > <= >= eq`, and the ten
CPAN board dists only `< > eq gt` — so no live row moved.)

**F4 — `use_ok`'s description carried the import list.**  Test::More prints
`use Foo;` for every form; PCL printed `use List::Util first;`.  Descriptions
are join keys (skip-registry, `tools/sweep-diff.pl`), so a prettier text is a
different row.  Ruled in `fable-answers-s328.md` §3.

**F5 — `isa_ok` gave four different claims the same description.**  Object,
plain reference, class-like string and undef all printed `The object isa X`.
Now Test::More's wording, which names what the thing is (`An object of class
'Foo' isa 'Bar'` / `A reference of type 'ARRAY' …` / `The class (or
class-like) 'X' …` / `undef isa 'Bar'`), with matching diagnostics.  No
baseline row keys on the old text (checked: zero hits in
`baselines/fail-baseline.tsv`).

**F6 — `can_ok`'s degenerate calls said nothing useful.**  `can_ok('Foo')`
printed `->can(...)` (no class — `p-ref` of a string is `""`) and the diag
`method(s) not found:` with an empty list.  Now `ref $proto || $proto` for the
class, `Foo->can('m')` when there is exactly one method, and Test::More's two
diagnostics for the empty-invocant and no-methods calls.

**F7 — `skip_without_dynamic_extension` skipped unconditionally.**  Its skip
reason claimed the extension "is not available" without ever asking.  Perl's
t/test.pl asks `%Config`; PCL now asks the loader, which is our `%Config`.
Live effect: `Devel::Peek` (undef.t) really is missing and still skips; `IO`
(readline.t) resolves to `lib/IO.pm`, so those four rows now RUN — see the
sweep note below.

**F8 — TAP diagnostics leaked SBCL internals.**  `is_deeply(sub{}, sub{})`
printed `#<function (lambda (&rest %_args) :in "/tmp/…") {B800D1356B}>`.
`test-display-value`'s catch-all now stringifies the perl way (`CODE(0x…)`).

**F9 — `plan()` fell through unrecognized forms in silence**, printing no
`1..N` line at all, so the file's count claim could not be checked by anyone.
Now dies naming the form, with perl's text.  **The count itself enters at ONE
place** (`%test-plan-count`, #6860, s553i): `qw(tests 6)` hands the string "6",
which the END checks compared with `<`; it is an integer from there on, and in
the Test::Builder personality what is no count (`"abc"`, `"2.0"`, 0, undef) and
a second plan die as perl's do.  `Test::More->import(LIST)` written as a call
goes through the same `%test-import`.  (Corpus check: every call in `perl-tests/` is
`plan N`, `plan tests => N`, `plan 'no_plan'` or `plan skip_all => …`.)

**F10 (runtime, found by the audit's own probes) — `scalar()` dereferenced.**
`p-scalar` unboxed first, so a box holding a vector answered with the ELEMENT
COUNT (`ref(scalar($aref))` was `""`, `scalar([1,2])` was `2`) and a
ref-wrapper answered with its referent (`ref(scalar(\5))` was `""`).  An array
VARIABLE is a raw adjustable vector and is never boxed, so the distinction was
always available — the hash branch below it already carried exactly the
`(not (p-box-p val))` guard the array branch lacked, the "second copy of a
mechanism, one of them incomplete" shape again.  This is not a harness bug at
all: `scalar($ref)` is wrong everywhere in the language.  It surfaced here
because `isa_ok([1,2], 'Bar')` lowers its argument through `p-scalar`, so the
harness was reporting on a number that used to be a reference.

**F11 (s521c, #1576) -- `subtest` was absent**, so a file in the modern CPAN
style died at its first call with NO TAP at all (16 board files).  It is one
function over the existing machinery: the child stream is the SAME `%tap-out`
indented four spaces per level (`*tap-indent*`), and the child state is the
parent's counters REBOUND -- no second plan machine.  What it can claim:
the child passed (no failure, the plan met, at least one assertion).  What it
cannot: a child whose plan is unmet or empty FAILS the parent row naming the
reason (`No tests run for subtest "NAME"`), never a pass.  Guard
`Pl/t/tap-assert-01.t` rows 30-35.

**F12 (s521c, #3432) -- `eq_set` was absent** (IO-Compress 004gziphdr.t died at
row 450).  Test::More's rule: each side's references in their own order, then
the rest string-sorted, compared DEEPLY (is_deeply's comparison).

**F13 (s521c, #3530) -- the TAP stream was the program's CURRENT STDOUT**, so a
program that closed STDOUT died with SBCL's raw closed-stream error at its
next `ok`, and one that re-opened it lost the no_plan trailer.  Test::Builder
prints through its own dup of STDOUT taken at load; so does this layer now.
**Deviation, RULED and resolved (#6140, s548c -- F20):** Test::Builder writes
failure diagnostics to a dup of STDERR; this layer kept them on the TAP stream,
because the board runner reads the TAP from stdout alone and takes each failing
row's got / expected from the lines after it (#3241).  Since s548c the DEFAULT
is perl's two streams, and the three runners keep the one stream by the switch
`PCL_TAP_DIAG=stdout`.

**F14 (s545b, #4282 (c), #5882) -- `done_testing` and `is_deeply` read
their arguments as Test::More does.**  `done_testing` printed `1..N` at every
call, so `use Test::More tests => 2; ...; done_testing();` and `no_plan` +
`done_testing` published two plan lines on every run.  In the Test::Builder
personality (`*p-test-builder-used*`) it now prints a plan only when none was
printed and fails a row `planned to run N but done_testing() expects M` when a
declared plan disagrees; perl's t/test.pl personality keeps its unconditional
line.  `is_deeply` has no prototype, so its argument list flattens
(`is_deeply($g, $w, Dumper($x))` named the row `ARRAY(0x..)`), with Test::More's
two-or-three-arguments complaint; `pass` / `fail` got their `(;$)` prototype in
the shim.  Guards `Pl/t/tap-exit-01.t` (dt-*), `Pl/t/tap-assert-01.t` row 46.

**F15 (s548c, #6141, #206) -- `isa_ok` named its row with the bare NAME and
asked `p-isa`.**  Test::More writes `'NAME' isa 'CLASS'` for a given name
(`An object of class 'C' isa 'C'`, `A reference of type 'ARRAY' isa ...`, `The
class (or class-like) 'C' isa ...` without one) and asks the thing's own `isa` METHOD:
`Can't locate / call method "isa"` is false, any other error dies `WHOA! I
tried to call ->isa ...`; an unblessed reference answers by UNIVERSAL::isa's
reftype rule (#206: `isa_ok([], 'ARRAY')` passes); a `qr//` is an object
(class `Regexp`).  `%test-thing-kind`, `%test-isa-verdict`, `pl-isa_ok`.

**F16 (s548c, #6143) -- a test NAME holding `#` or a newline was printed
raw**, so a harness read the rest of the name as a directive or a comment.
Test2::Formatter::TAP's rule in the Test::Builder personality: `#` becomes
`\#` (a backslash before it doubled), a newline continues the name on a `# `
line; `skip` / `todo_skip` reasons and the subtest heading continue a newline
the same way (`%tap-row`, `%tap-skip-reason`).  perl's t/test.pl personality
prints names raw, as t/test.pl does.

**F17 (s548c, #6157) -- `is_deeply` compared a blessed hash against an equal
plain hash as different.**  Test::More's `_deep_check` is ported
(`%test-deep-check`): referents compared by REFTYPE, never by class; `Does not
exist` for a missing element; `%Refs_Seen` for cycles (the base crashed on a
cyclic structure); the reference-to-reference levels; a tied container read
through its tie.  A failure's diagnostic is `_format_stack`'s path
(`$got->{p}[1] = '1'` / `$expected->{p}[1] = '2'`), which `tools/lib/PCLTap.pm`
reads as the row's got / expected pair.

**F18 (s548c, #6142) -- `new_ok` was missing** ("Undefined subroutine").
Test::More's: `CLASS->new(@ARGS)` under an eval that leaves `$@` alone, then
`isa_ok`'s row on what it returned (`The object isa 'CLASS'` / `'NAME' isa
...`); when `new` dies the row is `CLASS->new() died` with `Error was: ...`;
it returns the object.

**F19 (s548c, #6144) -- a forked child ran the TAP ending.**  Test::Builder
records the pid at load (`Original_Pid`) and its END block does nothing in
another process; `subtest` remembers `$start_pid`: a child that leaves the
subtest by `exit` or `die` writes nothing of it, a child whose CODE returns
warns `Forked inside subtest, but subtest never finished!` and exits 255.
`*test-original-pid*` (the t/test.pl personality keeps the plan's pid),
`%subtest-forked-return`.

**F20 (s548c, #6140; RULED by the owner at the end of s548) -- the two
streams.**  perl's Test::Builder writes the rows, the plan, `note`, `# Subtest:`
and `Bail out!` to `output` (a dup of STDOUT taken at load); `diag`, a failing
row's `#   Failed test 'NAME'` / `#   at FILE line N.` header and its
got / expected lines, and the ending's `# Looks like ...` / `# No tests run!`
lines to `failure_output` (a dup of STDERR); the same diagnostics of a row
inside a TODO to `todo_output` (STDOUT).  The layer now does exactly that.
* **ONE decision point**: `%tap-stream-for` (a line's KIND -- `:out` or `:diag`
  -- the TODO state and the switch -> the stream, and the side as a second
  value); `%tap-out` and `%tap-diag` are the one writer `%tap-write` with a
  kind; no call site names a stream.  `*tap-err-stream*` is taken beside
  `*tap-stream*` (`%tap-open-stream`), autoflushed, so `2>&1` keeps perl's
  order.  The t/test.pl personality writes its diagnostics to the current
  STDERR (its `_diag` is `$TODO ? _print : _print_stderr`).
* **The failed-row header**: `#   Failed test 'NAME'` + `#   at FILE line N.`
  (`Failed (TODO) test` in a TODO; `#   Failed test at FILE line N.` for a row
  without a name), at the caller `$Test::Builder::Level` names
  (`%tap-caller-location`, `%tap-failure-diag`).  An assertion METHOD
  (`$tb->ok`, `->is_eq`: `%as-builder-method`, #6627) is called by a test
  module's own sub, which is the frame Level 1 skips.  Written in the default mode
  only: under the switch the runners' text is byte for byte what it was.
* **Test2::Formatter::TAP's harness line**: under `HARNESS_ACTIVE` a `Failed
  test` header written to the failure side right after a line on another handle
  starts with an empty line (`*tap-last-target*` is `_LAST_FH`).  Ported -- it is
  one rule at the decision point.
* **The redirect methods are real**: `output` / `failure_output` /
  `todo_output` take what `Test::Builder::_new_fh` takes -- a handle, glob, glob
  reference or lexical handle as it is; a scalar reference opened `>>` in
  memory; anything else a file name opened `>` and autoflushed -- and the getter
  answers what was set (else the layer's own stream), so
  `binmode(Test::More->builder->failure_output, ':utf8')` reaches it.  Census
  before the change (STOP.md of s548c): 0 setter calls with an argument in the
  board, CPAN-R, PWC, PWC-IN, Rosetta, perl-tests and perl's t/ (12 files of
  Test-Simple's own suite); the getter + `binmode` idiom in 6 board files and 1
  CPAN-R file.
* **THE SWITCH**: `PCL_TAP_DIAG=stdout` puts every line back on the TAP
  stream, byte for byte as before s548c (the setters ignored, the getters
  answering `STDOUT` / `STDERR`); `stderr` or unset is perl's; any other value
  dies at the first TAP line naming the two.  An environment variable, read once
  per process, so a test's child processes inherit it.  Set (`//=`) by
  `tools/sweep-perl-tests.pl`, `tools/run-perl-suite.pl` and
  `tools/run-dist-t.pl` (the board's `cpan-scoreboard.pl` spawns it): their
  verdicts read a failing row's diagnostics from the lines after it.  Not set by
  `pcl`, `runpcl`, the everyday battery, the Rosetta / PWC / CPAN-R samples or
  ir-conform: those are the product or measure it.
* **The PCL fact lines** `# PCL-EXIT` / `# PCL-INCOMPLETE` are diagnostics: on
  STDERR by default, on the TAP stream under the switch, where `PCLTap.pm`
  reads them.
* Guards: `Pl/t/tap-exit-01.t` st-t2 (the census reproducer), st-switch,
  st-typo, st-todo, st-fail (with and without `HARNESS_ACTIVE`), the
  closing-lines rows compared stream by stream, h-exit / h-exit-sw;
  `Pl/t/tap-assert-01.t` runs its programs under the switch (its rows assert the
  verdicts and diagnostic TEXT the runners read).  Listed differences:
  `docs/not-supported.md` `ns-tap-layer-rare`; the got / expected TEXT of a
  failing `is` / `like` / `cmp_ok` is still t/test.pl's (listed there too).

## The exit status (#3651, s523c; RULED s523)

A run that `use`d or `require`d a Test::Builder module ends AS Test::Builder
ENDS IT -- `Test::Builder::_ending`, probed on 5.40.3 shape by shape
(`Pl/t/tap-exit-01.t`, perl as the oracle):

| the run | the closing line(s) | exit |
|---|---|---|
| entered the END with a non-zero status (a die, `exit N`, an earlier END's `$?`, an unhandled host error) | `# Looks like your test exited with N just after M.` (`before it could output anything.` when M = 0) | N, kept |
| rows, no plan, no `done_testing` | `# Tests were run but no plan was declared and done_testing() was not seen.` | the failures, else 254 |
| a plan, no rows | `# No tests run!` | 255 |
| planned != ran | `# Looks like you planned N test(s) but ran M.` | the failures, else 255 |
| failures | `# Looks like you failed F test(s) of N[ run].` | min(F, 254) |
| `skip_all`, `BAIL_OUT` | nothing more | 0 / 255 |

A TODO row is not a failure.  The flag is PROCESS-wide
(`*p-test-builder-used*`, set by p-use's provided-module branch), unlike the
`like` rule below: Test::Builder's END runs once Test::Builder is loaded
anywhere, whichever package imported it.  A run driven by perl's t/test.pl
keeps THAT harness's ending, which sets no status (the planned-but-ran line,
always `tests`); a non-zero entry status there is announced by a PCL fact line
`# PCL-EXIT status=N after=M`, beside the existing `# PCL-INCOMPLETE`.
`skip_all` writes Test::More's `1..0 # SKIP why` in the first mode and
t/test.pl's `1..0 # Skip why` in the second.

**The runners ask two questions of a non-zero exit, never one**
(`tools/lib/PCLTap.pm`'s `exit_is_verdict`, the ONE answer): was an entry
status ANNOUNCED (either line above -- a crash or an explicit exit), and if
not, is the status the one the rows produce (`test_builder_exit`)?  Only an
unexplained status is a crash: the sweep's CRASH, the board's `*PLAN*` row
(`run-dist-t.pl --rows` reports the answer as the SBCL line's fourth field).
A file that runs its whole plan with failures exits F and is PARTIAL by its
rows, never short.  The sweep's recovery load (`p-load-with-recovery`)
catches a die, so a die mid-file reaches the END with status 0 there and
reads PARTIAL, as it did before.  Known edge: a t/test.pl run that ran MORE
rows than its plan and then died without reaching the exit hooks (a host
abort) reads as the verdict 255.

## Not changed, deliberately

- **A plain STRING as a `like`/`unlike` pattern** (the like-string-patterns
  rule).  SUPERSEDED for Test::More by #3436 (s521a; ruling s520 (2), on the
  first real CPAN cause line -- IO-Compress spells `like $@, "/^$T: .../"`):
  a package that `use`d Test::More (or Test::Simple) gets Test::Builder's
  `maybe_regex` -- `"/RE/flags"` and `"m<d>RE<d>flags"` (the same delimiter
  twice; `m{RE}` is NOT one) are that regex, any other string fails the row
  with "'X' doesn't look much like a regex to me."  Every OTHER caller --
  perl's t/test.pl, `require`d, whose own `like` is `$got =~ /$expected/` --
  keeps the interpolating reading `perl-tests/` needs.  The two are told
  apart by the IMPORT (`%test-module-imported`, called from p-use), as perl
  tells them apart by which `like` the caller's stash holds; never by a
  global flag.  Guard: `Pl/t/tap-assert-01.t` §1b.
- **`pl-which_perl` returns a hard-coded perlbrew path and `pl-run_perl`
  always returns undef.**  Both are stubs whose claims are unverified; neither
  is an assertion, and making them real means running a child interpreter.
  Filed as task #207.
- **`UNIVERSAL::isa` does not honour the reftype rule.**  Perl's
  `isa_ok([], 'ARRAY')` and `isa_ok(bless([],'Foo'), 'ARRAY')` both pass —
  `isa` is true when the class name equals the referent's reftype.  PCL's
  `p-isa` only walks `@ISA`, so both fail.  A runtime semantic, in #163's
  family; filed as task #206.

## Measured

- **Pl/t gate**: PASS **128 files / 4532** (was 127 / 4516; +1 file, +16 rows).
- **Full sweep**: TOTAL **18469 passing / 918 failing** across 108 files (was
  18462 / 925) — **+7 passing**, all from F10; fully-passing files **66**,
  unchanged.  `sweep-diff` **0 new / 0 fixed** after the baseline edit below
  (the two UNSTABLE rows and the one unverified row are the crash-file noise
  `baselines/fail-baseline.tsv` already carries for postfixderef.t and ref.t).
- **Baseline edits** (by hand, never by re-blessing a run): the 7 rows F10
  fixed were removed; ONE row added — `array.t` t128 "undef preserves
  identity in array [perl #109726]".  That row used to PASS *because* of the
  F10 bug: both `\$_[0]` and `\undef` were flattened to undef by `scalar()`,
  so `is` compared undef with undef.  With refs surviving, PCL answers
  `REF(0x1)` vs `REF(0x2)` where perl answers the same address twice —
  perl shares one immortal `PL_sv_undef` and PCL does not (and prints `REF`
  where perl prints `SCALAR`, the #163 half).  An honest failure replacing a
  fake pass, which is what this task is for.  689 → 683 blessed fails.
- **CPAN**: the four-dist board and File-Which are **byte-identical between a
  HEAD worktree and this tree** — #202 moved nothing there.  Both recorded
  `.tsv` baselines have drifted since s322 for unrelated reasons (task #208).
  `File-Which/t/01_use.t`, the file that was *nothing but* a fake assertion,
  now really loads the module and passes with Test::More's description.

**One measurement worth keeping:** F7's first version cost undef.t its clean
status — 35/35 PASS → 30/35 PARTIAL — without failing anything.  The failed
load of `Devel::Peek` printed SBCL's banner on `*error-output*`, the sweep
folds stderr into stdout, and the banner landed mid-row, splitting the TAP
stream.  The probe now runs with `*error-output*` bound to a broadcast
stream.  A diagnostic you did not ask for is a corrupted result.

## Guard

`Pl/t/tap-assert-01.t` — 16 rows, ~17 s.  Every row is an inverse probe, and
the ones whose inverse is the interesting half carry it (a *usable* pattern
still fails `unlike` when it matches; an unhandled `cmp_ok` operator does not
abort the file; `scalar(@a)`/`scalar(%h)` are still the counts).

## The Test::Builder methods (s539a: #3823, #3495, #4883, #4884, #4962)

*History: since s555ae Test::Builder is a Perl file with an object of its own
("The boundary" below), and the methods called absent here exist, except
`coordinate_forks` and the Test2 bridge `context` / `ctx`, which a program with
the Test2 stack gets from perl's own file.*

PCL's TAP layer IS the builder (no Test::Builder object behind it), so a
method exists only where it reads state the layer already keeps.  s539a added
the ones CPAN suites reached first: `parent` (undef: PCL never hands out a
child builder), `expected_tests` (the plan, 0 for none; the setter plans),
`level` (`$Test::Builder::Level`, 1 at load), `in_todo` / `todo`, `details`
(perl's five fields -- `ok actual_ok name type reason` -- for every row kind:
pass, fail, TODO fail / pass, skip, `todo_skip`, a subtest's parent row, a row
with no name), `summary`, `no_plan`, `BAIL_OUT` / `BAILOUT`, `explain`,
`is_eq` / `isnt_eq` / `is_num` / `isnt_num`, `like` / `unlike` (`maybe_regex`
always), `subtest` and `todo_skip`; and Test::More's `todo_skip(WHY, COUNT)`
(COUNT `not ok N # TODO & SKIP WHY` rows, then `last TODO`).  Every row is
recorded in ONE place, `%test-record-row` (`*test-results*`, rebound per
subtest), which `details` and `summary` read -- no second row log.

`diag` / `note` share one formatter (`%tap-comment`): the message list joined,
ONE trailing newline ending the last line (`diag "x\n"` is `# x`; `note
"\n\n"` two `# ` lines; `diag ""` one), each line commented -- probed 5.40.3.

**Census against perl's Test::Builder 1.302199** (`scratch/s539a/pr/tbm.pl` in
the s539a worktree; public methods only): base 17, after s539a 36.  STILL
ABSENT, each needing state the layer does not keep (task #4886): `child`,
`create`, `reset`, `reset_outputs`, `finalize`, `name`, `is_fh`, `find_TODO`,
`todo_start` / `todo_end`, `no_diag`, `no_ending`, `no_header`,
`no_log_results`, `use_numbers`, `coordinate_forks`, the Test2 bridge
`context` / `ctx`.  A call to one dies "Can't locate object method" (rule 12).

**Where the layer loads from (#4962):** `p-ensure-test-lib` loads
`cl/pcl-test.lisp` through the EXTENSION fasl cache (`%p-load-extension-file`,
the path `cl/pcl-pack.lisp` takes since #1202) -- compiled once per content +
runtime identity; a Test::More program measured 0.98 -> 0.32 s.
`PCL_NO_FASL_CACHE=1` loads the text.  The gate harness and the sweep still
`--load` the text first (`pl-ok` fbound short-circuits the lazy load).

Guards: `Pl/t/tap-assert-01.t` rows 40-45, `Pl/t/glob-undef-01.t` row 12
(Test::Warnings' `undef *{"main::done_testing"}` shadows the name in main,
never unbinds the TAP function program-wide).

**F21 (s555h, #7445) -- `note` / `diag` lost an undefined argument.**  They
joined their arguments as strings, so `note(undef)` was an empty comment where
Test::Builder writes `# undef`.  Each undefined argument is the word `undef`
now, an empty list writes no line, and both answer 0; `explain(undef)` answers
undef, so `note explain $x` prints the word too.

## The boundary (s555ae, #7671): Perl files over a Lisp kernel

Since s555ae the test layer is two halves.  Where a section above says that the
layer IS the builder, that a name is a function of `:pcl`, or that a method is
absent, this section holds.

* **The kernel, `cl/pcl-test.lisp`**, counts and writes: numbering, plan, TODO
  state, details, the ending, the exit status, the skip registry.  Its state is
  one `tap-hub` per TAP stream (a subtest and `Test::Builder->create` have their
  own).  It EXPORTS NOTHING.  Perl reaches it only as `builtin::tap_NAME`; the
  table is at the end of the file.  It is an extension, loaded by
  `builtin::load_extension('pcl-test')`.
* **The interface, `lib/Test/Builder.pm`, `More.pm`, `Simple.pm`,
  `Builder/Module.pm`**, is Perl: real packages, a real `import`, real `@_`, a
  real `$Level`.  So an alias, `&ok;`, `local *ok`, an import list, a call from
  a package that imported nothing, a redefinition and `can` answer as perl's
  without a rule of their own (#7560 #7561 #6843 #7602).
* **`lib/Test/Builder/Extra.pm`** has the methods a program seldom calls
  (`subtest` / `child` / `finalize`, `todo_start` / `todo_end`, `reset`,
  `details` ...).  Test::Builder loads it at the first call of one, so a first
  test run without them does not compile them.
* **perl's t/test.pl** (`perl-tests/t/test.pl`, a stub) binds the kernel's own
  first family (`tap_ok`, `tap_is`, ...) into `main`.  Those functions keep that
  file's semantics (a string pattern interpolates, its diagnostics' text).
* **Two families, one kernel**: `tap_ok` ... for t/test.pl, `tap_hub_*` for
  Test::Builder, whose first argument is the builder's hub (undef = the current
  stream).

**`cmp_ok` runs the operator** (#7562): `lib/Test/Builder.pm` has a table of 21
closures, `OP => sub { $_[0] OP $_[1] }`; any other operator is compiled once by
a string eval and kept.  So overloading, NaN, a tied value and a die are the
operator's own.  t/test.pl's `cmp_ok` (`%tpl-compare`) asks the runtime's
operators.  `like` with a string pattern makes the regex by perl's own rule
(`maybe_regex`, #6632), and `eq_hash` / `eq_array` / `eq_set` are perl's code
(#7408).

**One counter beside the Test2 stack** (#7563): a program that loads
`Test2::API` has a second counter, perl's own.  `lib/Test2/API.pm` loads perl's
file and then turns PCL's Test::Builder into perl's (`_move_to_test2`): the
kernel's count, failures and plan go to the top hub, the singleton object stays
the same reference, and the kernel writes nothing more.  With Test2 loaded first
the same happens at the end of `lib/Test/Builder.pm`.  Such a program pays the
start of the Test2 stack, which it loads anyway.  `Test::Builder::Tester` and
`Test::Tester` load Test2::API first (their shims) and then run as perl's text.

**Which text a failing row has.**  By default perl's Test::Builder text.  Under
`PCL_TAP_DIAG=stdout` (the runners) the got / expected lines keep t/test.pl's
form, because the baselines were measured with it.

Guards: `Pl/t/method-name-clash-01.t`, `Pl/t/tap-exit-01.t` (st-*),
`Pl/t/tap-assert-01.t`.  The table by route: `tools/closed-set/tap.pl`.

## The measurement of s555u (2026-12-25): perl's own Test::More under PCL (design #7671)

**The route.**  A copy of the tree (`git archive a424a2f23`) without the two must-win shims `lib/Test/More.pm` and
`lib/Test/Builder/Module.pm`, run on a saved core whose `*p-pcl-provided-modules*` is empty.  No file of `cl/`, `Pl/` or
`lib/` was edited; perl's 45 installed Test:: / Test2:: files load, the same number as under perl.  "Layer" is today's
PCL on a core built the same way.  Each side had a private cache.

**The ten rows** (`ok is isnt like is_deeply cmp_ok can_ok isa_ok subtest`, one failing `is`, `done_testing`): STDOUT,
STDERR and exit status equal perl byte for byte, on the first run and on both warm runs.  The layer differs on two
STDERR lines (the indent of got / expected).  Nothing had to be fixed for the modules to load.

Warm, minimum of 5, seconds; load average 2.6 to 6.3, one bounded leg on the box, no exclusive leg:

| | perl | layer | real modules |
|---|---|---|---|
| start: one `ok`, wall | 0.02 | 0.04 | 0.27 |
| the ten rows, wall | 0.03 | 0.06 | 0.41 |
| the ten rows, peak RSS (MB) | 13 | 49 | 110 |
| 10,000 `ok(1)`, the loop alone | 0.184 | 0.018 | 0.509 |
| 10,000 `is($i, $i)`, the loop alone | 0.314 | 0.015 | 14.1 |
| 200 `is` on 200 lines, the rows alone | 0.007 | 0.0003 | 0.31 |
| 200 `ok` on 200 lines, the rows alone | 0.003 | 0.0003 | 0.007 |

First runs, ONE run each: the ten rows with an empty cache 1.3 s (layer), 89 s (real modules, once per cache); then,
with the modules cached, a new file of 200 `is` lines 0.7 s (layer), 3.9 s (real modules).

**Why `is` costs 28 times an `ok`.**  `Test::Builder::is_eq` calls `cmp_ok`, which evaluates a STRING for every row; the
string holds the caller's line, so each source line is a new text.  A repeated string eval costs about 1 ms in PCL
whatever the text (perl: 0.002 to 0.004 ms), with or without the `BEGIN` and `#line` that `cmp_ok` writes: that is
#2191, and it is most of the 1.4 ms.  A text seen for the first time costs about 14 ms.

**Who asks Test::Builder for more** than `new` / `ok` / `diag` / `level`.  Static: each test file and the modules it
names, followed through the distribution, the samples' dependencies and perl's @INC; written, not proven reached.

| corpus | test files | ask the builder anything | ask for more | ask for a method the layer lacks |
|---|---|---|---|---|
| CPAN board | 967 | 170 | 134 | 0 |
| CPAN-R, -R2, -R3 | 1,247 | 118 | 118 | 1 |
| CPAN-D, -D2 | 746 | 134 | 102 | 2 |
| CPAN-X, -X2 | 502 | 124 | 113 | 5 |
| PWC-A, -IN, -FED, Rosetta | 1,662 | 6 | 0 | 0 |
| all | 5,124 | 552 | 467 | 8 |

Most asked: `plan` 340, `skip_all` 330, `exported_to` 233, `current_test` 156, `note` 104, `skip` 59, `has_plan` 50,
`maybe_regex` 48, `summary` 36, `failure_output` 30, `done_testing` 28.  Asked and absent: `todo_start` / `todo_end` 5
(Test::CheckDeps), `no_ending` + `use_numbers` 1 (Test::Fork), `reset` 1 (Apache::Test), `carp` + `croak` 1
(Test::JSON::More).

**Emitted names.**  No emission names a TAP function through `pcl:` or `pcl::`, in 324 transpiled files (perl-tests/ 111, lib/, everyday/, this batch's programs).  129 files name them unqualified.  18 files, all of perl-tests/, also hold `main::pl-is` and the like (117 uses): the compiler writes the package after an in-place `package` switch, and a few sources write `main::ok` themselves.  Another package appears only where the source names it or owns the sub (`&Test::More::ok`, an imported `Mine::ok`).  So a move to real packages has no spelling to re-emit; it needs t/test.pl's names to be main's own symbols.

**The open `tap-layer` tasks**, each one's own reproducer, STDOUT, STDERR and status against perl:

| task | layer | real modules |
|---|---|---|
| #7562 `cmp_ok` and an overloaded `==` (both forms) | wrong | same (an address in a diagnostic differs, as it must) |
| #7563 Test::Builder beside Test2::V0 | wrong | same |
| #7560 the import list | wrong | same |
| #7561 `local *diag` | wrong | same |
| #6843 `&Test::More::ok;`, a glob alias (its item 1) | wrong | same |
| #7602 `use_ok` with an array reference | wrong | same |
| #7408 `eq_hash` | wrong | same |
| #6632 a POSIX class in a string pattern | wrong | same |
| #4886 the 18 absent methods (`can` for all, 9 of them called) | wrong | same |
| #6260 Test::Builder::Tester | wrong | same |
| #6260 Test::Tester | wrong | STILL WRONG in one row, `checking depth` |

Test::Tester counts `caller` frames, and PCL has none for an `eval` block or for the anonymous sub inside it
(ns-caller-fidelity; the same on both sides).  Its first run also printed a warning perl does not (`You should load
Test::Tester before Test::Builder`); the second did not.  Items 2 to 4 of #6843 are not about Test::More and stay.
Of the closed tasks #7441 #7011 #7445 #6627 #4563 equal perl on both sides; #6696's `%INC` list is perl's only with the
real modules.

**Verdict: B, on the start-time bar.**  Perl's own modules are correct today (the ten rows byte for byte; 9 of the 10
open tasks gone, the tenth but for one row), but the warm start is 0.41 s against 0.06 s, about seven times and not
about twice, and an `is` costs 1.4 ms against 1.5 us.  So by the bar of the brief the layer stays, behind a package
boundary (shape B).  What A would cost: 0.05 ms per `ok` and 1.4 ms per `is` / `isnt` / `cmp_ok` in a loop, about 14 ms
for each such line on the first run of a changed file, 89 s once per cache, 60 MB more memory.  Two of these are not
Test::More's own: the cost of `is` is #2191's and would fall with it, the 89 s would go if an install compiled the
modules.  The 0.23 s of loading 45 files stays, and it alone misses the bar.
