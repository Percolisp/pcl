# CLAUDE.md REFERENCE -- the full text behind every section of `CLAUDE.md`

**What this is.**  `CLAUDE.md` (loaded into every Claude Code session) has a size
limit of 40,000 characters, so since s541 (2026-11-13) it states each rule
SHORTLY.  This ONE file holds the FULL text of the working sections -- the
worked examples, the reasons, every command with its commentary -- under THE
SAME HEADINGS `CLAUDE.md` uses.  If a rule in `CLAUDE.md` is too terse to
apply, or a brief sends you to a `CLAUDE.md` section for detail, read the
section of the same name here.  There is no third place: everything that is
not working reference (the numbers history, the old review record, V1-era
notes) is in `docs/claude-md/HISTORY.md`, and no task needs it.

**How to find things.**  `grep -n "^##" docs/claude-md/REFERENCE.md` lists the
sections: Design Principles (1-13, 9a) -- Quick Reference -- WHAT TO RUN WHEN
-- Pipeline and generated artifacts (with Runtime Symbols Must Be Exported)
-- The full sweep runs its own gate (the buckets) -- Standing rules from the
review rounds -- Semantic Deep-Dives -- Dependencies.  Principle numbers are the same as in `CLAUDE.md`
and in the code comments that cite them.

**The two files must AGREE.**  The text here was moved from the pre-split
`CLAUDE.md` (`git show 8afc7dda:CLAUDE.md`) and CORRECTED where it had gone
stale (s541: rule 2's prefix, rule 6's next file number, rule 7, rule 13's
push rule, the artifact commands, the companion cadence line, the gate
cadence).  If you find `CLAUDE.md` and this file saying different things,
that is a BUG in the docs: do the stricter of the two and report it in your
STOP.md / final report.  THE CURRENT NUMBERS (gate, sweep, everyday, board,
generation) are ONLY in `CLAUDE.md` "Test Status -- CURRENT NUMBERS": a
number in this file is the number of the day its sentence was written.

**Maintenance (the reviewing session).**  A rule that changes is changed in
BOTH files in the same commit.  A new design / review doc gets one line in
`CLAUDE.md` "Semantic Deep-Dives" and its description appended to the section
of the same name here.  Agents never edit `CLAUDE.md`; an agent appends its
doc description here and writes the index line into its STOP.md.

---

## Design Principles

1. **CPAN Compatibility**: Match Perl semantics exactly. The goal is to run real CPAN modules.

2. **Readable Generated Code — but speed wins**: Keep generated CL readable for Perl programmers where it is free. Use Perl-like naming (`p-sub`, `p-print`, `$varname`; the prefix was `pl-` until the v2 runtime) so the output is recognizable. **Priority decision (2026-07-02): when readability and performance of the generated code conflict, performance wins** — never sacrifice a speed transform for prettier output. See `docs/where-the-time-goes.md` and `docs/codegen-rewrite-review.md`.

3. **Compile-Time Visibility**: Wrap sub definitions and variable declarations in `eval-when` so BEGIN blocks can call subs and access variables defined before them in source order.

4. **No Easy Write-Offs**: Don't dismiss problems as "documented limitations" without discussion. Every incompatibility is serious because it blocks CPAN code. If something doesn't work, either fix it or discuss the tradeoffs with the user before marking it as a limitation.

5. **Never Simplify Tests**: When a test fails, fix the code, not the test. This applies to both `perl-tests/` (authoritative Perl test suite) and `Pl/t/` (PCL regression tests). Do NOT weaken a `Pl/t/` test to a simpler form just because the original form fails due to an unrelated bug — keep the test semantically equivalent to what it's supposed to verify. Commenting out failing tests or replacing them with `ok(1, 'SKIP: ...')` hides bugs. If a feature is genuinely out of scope, discuss with the user first — then mark it via the **declarative skip-registry** (`cl/skip-registry.lisp`), NOT by editing the `perl-tests/*.t` file. The registry keys on the test description, cites a `docs/not-supported.md` reason, still runs the assertion, and flags itself stale if the test ever starts passing. See `docs/test-skip-registry.md`. Crashing/aborting tests are NEVER auto-skipped — they stay CRASH/PARTIAL as fix targets.  **On the CPAN board** a failing row's cause is a leading marker with a key (`#N`, `NS:<id>`, `PERL-SKIP`, `PERL-FAILS`, `UNREDUCED #N`, `HARNESS #N`, and since s550d `AFTER-ABORT <key>` -- a row that fails only because a top-level form of its file was aborted, keyed on that abort's cause; `docs/failure-cause-classes.md` "The grammar"); `Pl/t/verdict-register-01.t` checks every key, and a task is closed only together with the rows keyed on it (**CLOSE-WITH-ROWS**, s531b).

6. **Add Regression Tests for Bug Fixes**: When fixing a bug, add a test case to an existing test file that covers the fixed behavior. This prevents regressions.

   **The constraint is a file's RUN TIME, not its test count** (user, 2026-07-28, restated and refined 2026-08-01). `prove -j8` parallelises across files, so the gate's wall time ≈ the *slowest single file* — a file with many fast rows is fine, a file with a few slow ones is not. What makes a row slow: `test_transpile` runs a perl oracle **and** an SBCL transpile+run; `run_cl` spawns SBCL. So before adding, ask *how long does this file take*, and measure with `prove --timer Pl/t/<file>`; if the answer is heading past the current slowest file, start the next `transpile-test-NN.t` instead (copy an existing file's header/helpers).  **A TIMED row's bound is RELATIVE to perl's own time on the same program, measured in the run (`8 * perl + 0.5 s`), never an absolute number of seconds: CI's runner is ~3x slower than this box (s513: an absolute 1.5 s turned main red).**  The timed row is the gross-regression bound; the lever's inverse guard is a mechanism row that fails on the base. `transpile-test-01.t` (118 rows) and `transpile-test-07.t` (45, closed by the user in s321) are the two to leave alone; as of s321 the files are 01, 01b, 02, 03, 04, 04b, 05, 06, 07, 08, so the next new one is **`-12`** (`-11` is s543c's guard rows, MAIN-READY-101; `-09` landed in s321-era, `-10` exists since then; s374 added the non-transpile-test `bareword-call-01.t`).

7. **Document Complex Semantics in `docs/`**: When solving a problem involving tricky Perl-vs-CL semantics, write a `docs/topic-name.md` file explaining the problem, the solution, and edge cases. Give it ONE LINE in CLAUDE.md's "Semantic Deep-Dives" index and its full description in the section of the same name in this file (an agent appends the description here and hands the index line to the reviewing session). This prevents re-investigating the same issue in future sessions. Examples: declaration ordering, wantarray context, string escapes.

8. **wantarray/context** — three-valued implementation is done (session 163). See `docs/wantarray-impl-plan.md`. A sweep regression exists (VOID_CTX sub-body wrap in `_process_expression_statement` is too broad); fix that regression before any further wantarray work.

9. **Assume Valid Perl Input**: PCL is a transpiler for functioning Perl code, not a validator. It does not need to detect or reject invalid Perl (syntax errors, non-associative operator chains, etc.). Tests that verify rejection of invalid Perl (e.g. `eval("sub { $a <=> $b <=> $c }")` returning `undef`) are out of scope and should be commented out, not implemented.

   **9a. Fix at the right LAYER — module behavior never goes in the parser or runtime.**
   When a CPAN module misbehaves, the parser (`Pl/*.pm`) or runtime (`cl/pcl-runtime.lisp`) is the *closest* place to patch, and therefore the wrong one by default. Three layers, each owning a different kind of fact:
   - **`lib/<Module>.pm` shim** — one module's behavior: its subs, prototypes, exports, constants.  A module that must keep running unchanged gets a FACTS OVERLAY instead (`lib/PCL/Facts/<Module>.pm`: forward declarations only; `docs/shipped-modules.md` "Facts overlays"). PCL transpiles it like user code. This is where module-specific facts live.
   - **`Pl/*.pm` parser/codegen** — *generic language mechanisms*, keyed on the **mechanism, never a name**: e.g. "a `(&@)` prototype makes the trailing block parse as a block-form." The shim supplies the data (the prototype); the parser consumes it generically.
   - **`cl/pcl-runtime.lisp`** — genuine Perl *core* semantics: builtins, the box model.

   **Decision rule:** *Could a user write this thing in plain Perl?* If yes → it belongs in a `.pm` shim, and your only parser/runtime job is to make the generic mechanism work so that plain Perl transpiles correctly.

   **Smell test (hard stop):** if your diff adds a literal CPAN module name *or a non-core function name* to a file under `Pl/` or `cl/`, you are at the wrong layer — back up. (Core builtins — `grep`/`map`/`sort`/`print` — are the only exception: they are language, not modules.)

   **Worked example (session 244):** `first { … } @list` (List::Util) parse-errored.
   - WRONG: add `first => {has_block_arg=>1}` to `Pl/Environment.pm` (module data in the core).
   - RIGHT: declare `sub first (&@)` in `lib/List/Util.pm` (the *data*), and stop `_extract_module_prototypes` from skipping List::Util so the *generic* block-form parser reads that prototype (the *mechanism*).

   See `docs/shipped-modules.md` for the module-override architecture.

10. **Lisp Parenthesis Discipline**: After every Write or Edit to a `.lisp` file, immediately run the paren checker and fix any failure before reporting done:
    ```bash
    sbcl --script tools/check-parens.lisp FILENAME.lisp   # "balanced: ..." + exit 0, or an UNBALANCED line
    ```
    It uses SBCL's own reader (`*read-suppress*`, nothing evaluated), so it is
    exact: pipe-quoted symbols (`|$"|`), `#| |#` block comments, `#\(` char
    literals and `#.(...)` are all handled.  Do NOT use a textual/perl paren
    scanner — the old one-liner false-positived on `cl/pcl-runtime.lisp`
    (its `|$"|` symbol reads as an unterminated string to a scanner, s308).
    Never write a Lisp function body longer than ~80 lines. If a function needs deeply nested dispatch (e.g. a `case` with many arms inside several `let`s), extract the arms into named helper functions first, then write the short dispatcher. A function that fits on one screen has countable parens; a 300-line function does not.

    **A runtime function or macro is defined ONCE per package** (s540c, guard `Pl/t/runtime-defun-unique-01.t`, pure perl, in the gate): the later `defun` of a name silently replaces the earlier, and nothing says so -- s540c's flock helper `%p-file-id (fd)` replaced s539d's `%p-file-id (path)` at a rebase and every `(p-file ...)` died.  Grep `cl/pcl-{runtime,test,xs}.lisp` for a helper's name before you add it.

    **Indentation must encode depth**: Use exactly 2 spaces per paren level. A line's indentation column divided by 2 equals the paren depth it runs at. This makes depth visually checkable without counting parens. When writing or reviewing CL code, if the indentation looks wrong, the parens are wrong. Never write a closing `)` on a line that is indented deeper than the line that opened its form.

    **Debugging paren problems: split on `defun`**: When a `.lisp` file has a paren or formatting problem, do NOT count parens across the whole file. Instead, split it into one file per `defun` in `/tmp/` by splitting on lines that start with `(defun ` at column 0 (no indentation). Format and check each chunk independently. Use the helper script:
    ```bash
    perl .claude/hooks/split-lisp.pl FILENAME.lisp   # writes /tmp/defun-FUNCNAME.lisp for each defun
    ```

11. **Reuse, Don't Duplicate — find the existing mechanism before adding code.**
    Before writing a fix, ask: *does this behaviour already exist for a sibling
    case, and can I route mine through the same path?* Most Perl features come in
    families (the named-unary `$_`-default family `uc`/`lc`/`length`/…; the
    list-operator filehandle family `print`/`say`/`printf`; the block-arg
    prototype family `grep`/`map`/`first`). A fix that copies a special-case
    branch for one member of a family is almost always wrong: it will miss the
    other parse paths the same input flows through, and it duplicates logic that
    will drift.

    **Procedure when fixing a bug:**
    - **Grep first.** Search for the data table, helper, or marker that already
      drives the sibling behaviour (e.g. the `[1,-2]` "defaults to `$_`" spec,
      `_is_print_term_start`, `add_implicit_default_param`). Read how a working
      sibling is handled end-to-end.
    - **Normalise into the existing path** rather than branching beside it. Often
      the smallest correct fix is a *single* pre-pass that rewrites your odd input
      into the shape the generic machinery already consumes (worked example: a
      bare filetest `-e` is tokenised as an Operator, not a Word, so it never hit
      the `$_`-default machinery — the fix inserts a `$_` token after it in one
      `_default_filetest_operand` pass, so *both* the single-element and
      operator-precedence parse paths handle it with zero new special cases,
      instead of duplicating the default in each path).
    - **Count the parse paths.** If the same input can arrive via more than one
      route (single-element dispatch, operator loop, funcall args, block body),
      a per-path fix is a smell — push the fix earlier, to the one place they all
      pass through.
    - **Smell test (hard stop):** if your diff adds the *same* logic in two
      places, or copies an existing branch with one token changed, stop and find
      the shared upstream point instead.

12. **A missing case DIES — never falls through to a default.** A runtime
    `cond`/`case`/dispatch over a closed set of legal values (bit widths,
    format letters, type tags, …) ends in an explicit error naming the
    unhandled value — never a `(t 0)`/`(t nil)` arm that swallows it. The
    archetype: `p-vec`'s width dispatch listed 64 as legal in its docstring
    but had no 64 branch, so `vec($x,1,64) = $q` silently wrote *nothing*
    (all-zero output that looked plausible). Silent-wrong is the worst
    failure mode in this codebase — same family as the #138 silently
    deleted statement. This is the runtime's version of the "Parser2 TODO:"
    discipline: anything not fully handled must say so loudly. (Adopted
    s317; retroactive audit is task #152.)

    **Boundary (RULED s329, `docs/fable-answers-s328.md` §1): DIE only when
    the missing case should have produced/written a VALUE the program then
    consumes.** An EFFECT-ONLY missing case (a jump, a tie, an attribute) in
    code that otherwise runs correctly ANNOUNCES itself on stderr and
    continues, with a `docs/not-supported.md` entry — measured live: making
    computed-label `goto` die cost state.t 88 verified rows while sweep-diff
    reported "0 new".  The sin is the silence, not the fall-through.

13. **Every PPI bug gets LOGGED, in the same commit as its workaround.**
    PPI is upstream software we depend on, and PCL keeps finding real bugs in
    it. Each one is worth reporting back — but only if it is written down while
    the repro is in hand, and that is exactly the moment it is easiest to skip
    (the workaround already works, so the bug feels finished). It is not: an
    unlogged PPI bug is a fix we owe upstream and never send, and it is also
    the thing a future session will re-derive from scratch.

    **When you work around a PPI mis-tokenization or mis-lex, add a section to
    `docs/ppi-upstream-bugs.md` in the same commit**, containing:
    - a MINIMAL repro (valid Perl, smallest that shows it) and what perl does;
    - the actual `PPI::Document` token/structure dump vs. the expected one;
    - the PPI version tested (`perl -MPPI -e 'print $PPI::VERSION'`);
    - PCL's workaround and which files/tests it unblocks.

    Then add the case to `docs/ppi-bug-report.t` — the self-contained
    Test::More file that IS the upstream report, where every row FAILS on
    STOCK PPI (1.291, the installed one; `PCL_SYSTEM_PPI=1`) (a failing row is the bug). Bump its `tests => N`. A **canary
    row** asserting the currently-broken behaviour is welcome in
    `Pl/t/misc-fixes-02.t`: when a PPI upgrade fixes the bug, that row fails,
    which is the signal to drop the workaround.

    **Scope (the file's own note):** only things PPI itself tokenizes or
    structures wrongly. A correct token stream that PCL's PExpr then interprets
    wrongly is PCL's bug, not PPI's, and belongs in a task instead.

    **Since s527a (DECIDED ## s527) the WORKAROUND IS THE FIX ITSELF**: PPI is
    vendored (`vendor/PPI`, the `pcl` branch), so a confirmed PPI bug is fixed on
    that branch in PPI's two-commit PR shape (its rows go into the branch's
    `t/ppi_bugs_pcl.t`, the twin of `docs/ppi-bug-report.t`; since 2026-12-12 the
    branch's rows are WHOLE-TREE tests in the maintainer's format, and a TODO is
    removed in the commit that fixes its row: `docs/ppi-fix-at-source-s527.md` 12), the registry row in
    `Pl/PPIBugs.pm` gets `fixed_in => 'pcl'`, and the catalogue section records
    the group and commit.  A repair pass in `Pl/` is written only when the fix
    cannot go on the branch yet, and it is deleted (one commit, corpus-diff
    identical) when the fix lands.  Lesson from the merge probes (s527a, s528): a
    PCL repair and the PPI fix can each cover shapes the other does not
    (`print $v.2` printed NOTHING on main), so a deletion is probed beyond the
    corpus -- the `print` argument slot, after `->`, statement start.

## Quick Reference

```bash
# Run all tests (from project root) — always use -j8 for parallel execution
prove -j8 Pl/t/

# THE RUNTIME IS KEPT COMPILED AND CACHED (USER s439): every runner that
# spawns SBCL through tools/lib/PCLSbcl.pm (the gate, the sweep, the companion
# suite, runpcl, pclperl-for-tests, pcl) starts from a saved core of
# cl/pcl-runtime.lisp under ~/.pcl-cache/core/, built on first use and NAMED
# by a hash of the runtime source + `sbcl --version` + ~/.sbclrc + the
# runtime's absolute path (a worktree gets its own) -- so it cannot be stale:
# an edit makes a new core and prunes the old.  Extensions (pack/mro/warnings/
# xs) load lazily from the tree and are NOT in the core.
# (#1202, s493: an extension is compiled ONCE into ~/.pcl-cache/ext/, keyed by the
# artifact's own BYTES + the runtime identity, so a regenerated artifact cannot reach
# the old entry; PCL_NO_FASL_CACHE=1 turns it off, --no-cache does not.  pack: 4.3 s -> 0.004 s.)
# EVERY MODULE IS COMPILED ONCE (s540d, #4986, the USER's s540 ruling): a module reached through `use lib` / -I / PERL5LIB / `.`
# gets a fasl like an installed one (until then it was compiled from cached text on every run); PCL_NO_COMPILE_DIRS=DIR keeps a
# directory as text; a module first met during another module's fasl build gets its fasl in the same run (#4963).  docs/caching.md.
# Plain `prove -j8 Pl/t/` therefore runs at prove-core speed (~3:45 wall, measured s439).
# PCL_NO_CORE=1 = source mode; PCL_SHOW_SBCL=1 prints which core; `pcl
# --clear-cache` removes the cores; a failed build leaves <core>.failed (one
# hour) and falls back to source, LOUDLY.  tools/t/sbcl-prefix.t is its test.
# THE HEAP (s555af, #5518): `pcl` sizes SBCL's heap from the machine's memory (Linux; at most 16 GB; `pcl --cache-info`
# prints the number and where it came from); PCL_DYNAMIC_SPACE_MB=N overrides and a value that is no positive integer
# dies; elsewhere, and for EVERY OTHER RUNNER (the gate, the sweep, the instruments), SBCL's default: a verdict must not
# depend on the machine.  `tools/rosetta-corpus` runs its samples under 3,072 MB; the merge gate's everyday runs too.
# docs/caching.md 1c.
tools/prove-core                 # == prove -j8 Pl/t/ on a FRESH temp core (belt and braces)
tools/prove-core Pl/t/foo-01.t   # any prove args
perl tools/sweep-perl-tests.pl --jobs 8          # the full sweep, ALONE on the box (it runs its own gate)
perl tools/sweep-perl-tests.pl --jobs 4          # the full sweep on a SHARED box: every agent, always (COMMON.md)
tools/ir-conform --jobs 2                        # after any cl/ or emission change: 0 fail / 0 stale

# Test single file
prove -v Pl/t/codegen-01.t

# Quick transpile test
echo 'my $x = 1 + 2;' | ./pl2cl

# THE OPTIMIZATION REGISTRY (Pl/Passes.pm, s411 Phase R, task #383): every
# speed transform is a NAMED, facts-licensed emission (Kind A) or a CLForm
# pass (Kind B, none registered yet); PCL_OPT switches them.  Kind-A names:
# raw-slot raw-numeric str-buffer foreach-range (+ insensitive-call elem-setf
# with Phase A).  A typo DIES naming the known list.  PCL_OPT=none is the
# general-form compiler: its emission must RUN identically (Pl/t/passes-01.t;
# the gate under it differs only in transpile-SHAPE rows).
PCL_OPT=none ./pl2cl < prog.pl               # everything off (line-track, fh-scope-close, outline-exits stay: %NOT_OFF_BY_NONE)
PCL_OPT=-line-track ./pl2cl < prog.pl        # no location registers: line tracking's A/B switch (ON by default since s543a, MAIN-READY-99)
tools/board-timing.pl --run [--fasl]            # the CPAN board RUN phase, perl vs PCL per file, compile / load / transpile taken out
                                             #  (s541a, docs/cpan-runtime-comparison-s541.md; its control: prove tools/t/board-timing.t)
tools/task-triage.pl [--list CLASS]             # the open tasks by TRIAGE class (in / out / tooling / decision / untriaged) against docs/supported-subset.md section 7, and the count exit criterion 1 asks for: IN and marked silent wrong (the fields `triage` + `triage_reason` in each task file, written by the reviewing session)
tools/task-triage.pl --mechanisms                # (s553m) the open tasks by MECHANISM -- the piece of PCL whose missing generality produced the bug (`docs/task-mechanisms.md`, a closed vocabulary) -- with open / silent-ordinary / silent-rare / loud, filed per session, found per fixed; a cluster that meets two of three conditions (30+ open; more found than fixed over 8+ tasks in the last four sessions; 6+ filed in the last four sessions) is flagged `STRUCTURAL-CANDIDATE` with the conditions that flagged it.  `--list mechanism:SLUG` / `mechanism:none`.  The live store `~/.claude/tasks/pcl` is the default everywhere (`PCL_TASK_STORE` overrides).
tools/review-calendar.pl [--due | --check | --done SLUG --session sNNN --commit SHA]   # (s553k) the STANDING reviews and measurements of `baselines/review-calendar.tsv`, each with a trigger read from the REPOSITORY, never the clock (sessions, merges, lines changed under paths, a history file`s newest row, a flagged mechanism cluster, an event): DUE at its threshold, the guard `Pl/t/review-calendar-01.t` fails at TWICE it (strict on main, advisory in a worktree).  A late row gets a `grace` with its reason, never a higher threshold.  RUN AT SESSION START (`briefs-and-rules-for-claude-subagents/session-start.md`).
tools/closed-set/run-all [--jobs N] [--quick] [--record] [TABLE ...]   # (s553t) THE CLOSED-SET TABLES as a standing instrument: fourteen tables (builtins, overload, local; places, hash-readers, decl-sites, list-items, proto-args, tap, barewords; op-matrix, op-alias, import-facts), each cell one small program under perl and PCL, run BATCHED (about 50 cells a program, each in a forked child; a pack that cannot be read whole is re-run cell by cell; proved equal to the per-cell mode on all 10,127 cells).  Steering line `CLOSED-SETS: N of 30057 (9567, + 1,229 in `builtins` s555e, + 752 `tap` s555ae, + 3,241 `barewords` s556s1, + 177 in `places` s556b, + 6,920 `op-matrix` and 1,640 `op-alias` s556m: the standing sixteenth of the whole matrix of 99,563 cells, + 2,583 `import-facts`, `term` (s557n: 3,948 cells of what a term is) s556t2) cells identical to perl`; per table NEW (a differing cell with no cause row: exit 1), FIXED (a cause row whose cells are identical now: the row leaves BY EDIT), and EMPTY ROWS / COLUMNS (at most 20 % identical: ONE finding, a missing mechanism).  Causes in `tools/closed-set/causes-<table>.tsv`, keys checked (strict on main); `--record` appends `baselines/closed-sets-history.tsv`.  Whole: about 45 minutes at `--jobs 4` on a busy box (the round); `--quick` = a fixed third, 3 minutes (session start).  `docs/closed-set-reads-s543.md` section s553t.
PCL_OPT=-const-fold ./pl2cl < prog.pl        # ONE name off: a literal `use constant` stays a call (#4982, s540d: by default a bare use
                                             #  of a literal `use constant` of this unit, in its package, IS the literal -- ir-spec, the fold rule)
PCL_OPT=-raw-numeric,-str-buffer ./runpcl x.pl   # named ones off (PCL_NO_RAW_VERDICT=1 = -raw-numeric)
pcl --ask-perl-about-imports[=M::A,M::B] x.pl   # OPT-IN (s552a, #2610): ask the host perl what each UNRESOLVED `use` line imports
                                             #  (Pl::Parser::use_unresolved_reason; PCL_ASK_PERL_ABOUT_IMPORTS=1|LIST for pl2cl / runpcl).
                                             #  Without it the transpiler executes NO user code; with it the child perl runs the module's
                                             #  top level -- ask only about code you would run under perl.  Answers cached in <cache>/ask/;
                                             #  PCL_ASK_PERL_LOG=FILE lists every line asked (docs/caching.md 3a)

# INSTALL PCL onto a machine (task #277, release phase 1).  The runtime and its
# saved core are COMPILED AT INSTALL — the XS model, never at first use.
# Copies the runtime tree (pcl, pl2cl, runpcl, Pl/, lib/, cl/, tools/lib/) in
# its repo-RELATIVE shape (the lookups depend on it), writes bin/ wrappers,
# builds <root>/pcl.core, writes <root>/VERSION (what `pcl --version` reads on
# an installed tree), and refuses to finish unless the INSTALLED tools
# transpile and run a program.  PCLSbcl picks the installed core up
# automatically; a checkout has none, so development runners are unaffected.
# EVERY script finds its tree through the ONE resolver PCLPaths::root (#1302):
# $PCL_ROOT when set, else the caller's own real directory or its parent,
# VERIFIED by cl/pcl-runtime.lisp being there — guard Pl/t/pcl-root-01.t.
tools/install-pcl --prefix ~/.local      # default prefix is $HOME/.local
tools/install-pcl --no-core --dry-run    # what it would do; no core build
tools/install-pcl --uninstall --prefix ~/.local   # removes the tree + its wrappers
prove tools/t/install-pcl.t              # its end-to-end test (not in the gate)

# THE INSTALLER IN A CONTAINER (task #1304): the same recipe the CI install
# matrix runs, locally, plus the two shapes the matrix cannot reach — a
# NON-ROOT user installing into $HOME/.local, and a SHARED install under
# /opt/pcl whose users each get their own module cache.  Run it before a tag
# and after any change to tools/install-pcl or tools/install-matrix/*.  It
# probes `podman` then `docker` and plan-skips cleanly when neither answers,
# so CI runners without a socket are fine.  The base image (ubuntu:24.04 +
# tools/install-matrix/deps.sh) is tagged by a hash of deps.sh + SBCL_VERSION
# and REUSED, so the first run pays the download and later ones do not.  The
# repo enters as a `git archive HEAD` extraction bind-mounted read-only —
# uncommitted work is NOT what it tests, and it says so.
prove tools/t/install-container.t        # minutes; never in the gate
PCL_INSTALL_CONTAINER_SKIP=1 prove tools/t/install-container.t   # skip it

# XS: build a distribution for PCL and put it where XSLoader::load looks.
# Compile happens HERE, at install time, like perl — not at first use.
# Cache key is the pclxs ABI from xs-pin, encoded in the PATH, so an ABI
# bump makes old artifacts unreachable rather than merely stale.
# See docs/xs-artifact-cache.md for the alternatives and revisit triggers.
# See docs/xs-abi5-and-destroy.md for pclxs ABI 5 / DESTROY (not done here yet).
# The ABI-6 `magic` group is IMPLEMENTED (s315, task #115): XS OO works —
# Digest::MD5->new->add->hexdigest, its own md5-aaa.t 256/256.  History and
# rules in docs/xs-blessed-ref-referent-bug.md (DONE section at the end);
# guard Pl/t/xs-03.t.  The `io` capability group (addfile/filehandles) is
# the remaining optional group not implemented here.
tools/pcl-xs-install ~/.cpan/build/Digest-MD5-2.59-0
tools/pcl-xs-install --list      # what is cached, and for which ABIs
tools/pcl-xs-install --clean     # drop artifacts built for other ABIs

# XS: run pclxs's CONFORMANCE CORPUS against PCL as a host.  This is the
# pclxs project's definition of "a host is done", and it answers a
# different question from Pl/t/xs-01.t: that file asks "does the bridge
# work at all", this asks "does PCL answer every case the way real perl
# does" -- 216 cases, with real perl as the oracle.  Minutes, not seconds
# (one SBCL launch per case set), so it is not part of the Pl/t gate.
tools/pcl-conform                # whole corpus
tools/pcl-conform 96-flags       # one case-set file

# perl's OWN t/ suite (the companion sweep).  A file that legitimately needs
# longer than the 90s default is registered in baselines/perl-suite-timeouts.tsv
# (rel<TAB>seconds<TAB>cause; effective timeout = max(row, --timeout), and the
# allowances in effect are printed per run) — never left to TIMEOUT into "no
# rows at all", which is how a file's passing rows vanish invisibly (#176).
tools/run-perl-suite.pl --all --quick --jobs 4   # THE DEFAULT FORM (#345)
tools/run-perl-suite.pl --all --jobs 4           # full: AT LEAST ONCE PER ROUND, by the reviewing session (see WHAT TO RUN WHEN)
# NB: --all --jobs 8 can OOM the 10 GB scope (each worker reserves a 512 MB
# control stack for a PCL side AND runs a perl side) — use --jobs 4 (s399).
# --quick does not run the files that spend a whole timeout to produce nothing
# (the #326 hang set) or whose registered allowance exceeds 120 s.  Each gets a
# NOT-RUN row naming which rule fired and why, and still counts as UNEXPLAINED,
# so the coverage hole is countable — never inferred from an absence.

# THE FIVE RUNNERS THAT SPAWN SBCL share one command-line builder,
# tools/lib/PCLSbcl.pm ($STACK_MB, --core placement, banner flags): the gate
# (Pl/t/PCLCore.pm), the sweep, this suite, ./runpcl, tools/pclperl-for-tests.
# A runner chooses WHAT to load, never HOW SBCL starts — one drifting runner
# is how #324 measured PCL on a 2 MB stack for months.
PCL_SHOW_SBCL=1 <any runner>      # print the exact command it spawns
PCL_TAP_DIAG=stdout <any runner>  # (#6140, s548c) the TAP layer writes `diag`, a failing row's diagnostics and the ending's
                                  # `# Looks like ...` lines to STDERR, as perl's Test::Builder and t/test.pl do (a TODO row's
                                  # stay on STDOUT); `stdout` puts every line back on the TAP stream.  SET by the three runners
                                  # whose verdicts read a failing row's got / expected from the lines after it (#3241):
                                  # tools/sweep-perl-tests.pl, tools/run-perl-suite.pl, tools/run-dist-t.pl (the board).
                                  # Not set by ./pcl, everyday-smoke, rosetta-corpus, ir-conform.  A typo dies naming the values.
PCL_GC_LOG=FILE <any runner>      # (#6520, s551c) the program's runtime appends ONE TSV row per garbage collection to FILE
PCL_TLS_LIMIT=N <any runner>      # (#6704, s552e) SBCL's `--tls-limit` (default 8192 thread-local slots; a program past it dies with one line, ns-tls-slots)
                                  # (t_s gcs pause_ms cpu_ms gen consed_bytes dynamic_bytes; a block per process headed
                                  # `# pcl-gc-log pid=N`, a `# summary` line at exit: rows, collections, total / max / p99
                                  # pause).  Unset or empty = OFF: no hook installed, nothing paid.  Read at the runtime's load
                                  # and at a core's boot; a value that reads as a switch (1, on, yes, ...) dies naming what it
                                  # takes, an unopenable FILE dies (exit 2).  tools/soak.pl sets it (OUT.gc.tsv) for the
                                  # gc_pause_max_ms / gc_pause_p99_ms fields.  docs/soak-test.md "The GC log".
# Paths OUTSIDE the checkout are derived, never written down:
# tools/lib/PCLPaths.pm (perl_suite_t -> $PCL_PERL_SUITE_T / $PERLBREW_ROOT /
# %Config).  Guards: Pl/t/no-hardcoded-paths-01.t (in the gate),
# tools/t/sbcl-prefix.t (run directly, like tools/t/tap-align.t).

# LICENSE = same as Perl, and EVERY PCL code file carries the tag (USER s401).
# A new .pm/.pl/.t/.lisp/.sh or shebang script:
tools/tag-license FILE           # idempotent; rules in tools/lib/PCLLicense.pm
tools/tag-license --check        # what Pl/t/license-tag-01.t (in the gate) checks
# Never tag files from the Perl distribution or CPAN (perl-tests/, cpan-tests/,
# the two lib/ carry-overs are excluded by name in PCLLicense.pm).

# PPI IS VENDORED (s527a, DECIDED ## s527): vendor/PPI/lib = PCL's `pcl` branch of
# upstream PPI master + its fix commits, loaded only through Pl::VendorPPI.
tools/vendor-ppi <clone> pcl                            # refresh vendor/PPI + UPSTREAM from a clone's branch
PCL_SYSTEM_PPI=1 prove Pl/t/ppi-bugs-registry-01.t     # the canary on the INSTALLED PPI ("did upstream catch up")
perl -I vendor/PPI/lib docs/ppi-bug-report.t            # the 91-row report on the vendored lib (33 ok at s527a; 14 on PPI 1.291)
```

### WHAT TO RUN WHEN (RULED s401, `docs/fable-answers-s400.md` §8 — replaces "every 3rd–5th change")

The cadence is keyed on WHAT CHANGED, because every measurement is blind to
a known set of change kinds.  Rows are ADDITIVE — every row that applies
fires.  **Always, per change:** the gate -- for a lone change `tools/prove-core`
(~4.5 min); **inside a BATCH (s477 ruling, USER): per MEMBER the TARGETED
gate** (`prove Pl/t/<your guard file> <the Pl/t files that name the area you
touched>`, about a minute) **and the FULL gate ONCE, at the END of the batch
before MERGE-READY** (a regression the final gate finds is bisected over the
per-member commits); if anything
under `Pl/` changed, `tools/corpus-diff.pl` (~2 min — READ its SILENT-DROP
line) + `tools/emission-ab.pl --ref <base> lib/**/*.pm` (seconds);
plus the targeted files the change names.

| what changed | full perl-tests sweep (~2–3 min since s439b's cached core; was ~10) | companion suite — **ROUND-LEVEL since s519 (USER 2026-10-17)**: Fable runs `--all --quick` + the CPAN board once per 3–4 merges on the merged main; a batch runs it only where this column says PER BATCH, plus ONE-FILE runs of the files its members name | also |
|---|---|---|---|
| `Pl/**`, corpus-diff IDENTICAL, lib byte-identical, NOT a name-resolution change | **NO — it cannot move; do not run it "to be safe"** | no | — |
| `Pl/**`, corpus-diff shows diffs | YES, after every diff is explained per file + probed vs perl | ROUND (Fable); the batch runs ONE-FILE acceptance of the files its members name | gen bump + ALL THREE artifacts regenerated (`tools/rebuild-pack` does `cl/pcl-pack.lisp` ONLY; the two other commands are under "Pipeline and generated artifacts") (staleness gate enforces it) + `tools/ir-conform --jobs 2` + `tools/ir-host-leak.pl` (the IR must stay in its three vocabularies — a new bare CL symbol in the emission is a LEAK, s470bm / ir-spec §11b) |
| `Pl/**` name-resolution / scoping / rename / capture / promotion (Parser2 `_rename_*`, `_promote_*`, VarAnnotator, GlobalPartition, eval capture, span passes) | **YES — the sweep IS the gate** (#296) | ROUND (Fable) — the per-batch gate is the SWEEP | gate-SET scan (`tools/gate-set-scan.pl`, on a base worktree and on the tree, then diff) over BOTH populations -- `perl-tests/*.t` and perl's own `t/` -- when a checker / refusal / decline WIDENS (s372) |
| `cl/**` runtime | YES (invisible to corpus-diff) | ROUND (Fable); PER BATCH only a bounded leg on files the brief NAMES (a coercion / stringification change: the brief names `op/` files -- the s421 "`cl/` coercion change runs the op/ leg" ruling, as narrowed by the s519 round-level cadence) | rule-12 read of the touched dispatch + `tools/ir-conform --jobs 2` + `tools/ir-inventory.pl` regenerated if an export moved (`Pl/t/ir-inventory-01.t` gates it) + `tools/ir-host-leak.pl` if a macro's expansion changed |
| `lib/**` shim | YES | ROUND (Fable); one-file runs of the dist files a member names | — |
| harness: `perl-tests/t/test.pl`, `cl/pcl-test.lisp`, `cl/skip-registry.lisp` | YES | **`--all --quick` PER BATCH** (the exception: both populations reach it) | baselines edited ROW BY ROW |
| runners: `tools/sweep-perl-tests.pl`, `tools/run-perl-suite.pl`, `tools/lib/PCLSbcl.pm`, `tools/pclperl-for-tests`, `Pl/t/PCLCore.pm` | the runner that changed, once; verdicts compared file-by-file | same | `PCL_SHOW_SBCL=1` before/after diff |
| `docs/**`, `tools/t/**`, memory | nothing beyond the gate | no | — |
| **any BATCH that changes `Pl/**`, `cl/**` or `lib/**`** (once per batch, not per change) | — | — | **`tools/everyday-smoke.pl`** (~2 min cold, ~20 s warm; needs no perl) -- AFTER A GENERATION BUMP READ THE SECOND RUN (#5127, s543b: the first run compiles Math/BigFloat.pm cold, `modules/Math-BigInt-BigFloat` times out and the line reads one low): quote its last line `EVERYDAY: N of M identical to perl` BEFORE → AFTER in the report.  A **NEW** row is yours to fix or explain; a **FIXED** row leaves `baselines/everyday-baseline.tsv` BY EDIT citing your batch; a **MOVED** row is re-attributed.  There is no bless option. |
tools/rosetta-corpus run [--record]  # the HELD-OUT corpus (650 Rosetta Code programs, GFDL: never checked in -- rebuilt by `tools/rosetta-corpus build` from the pinned commit into ~/.pcl-cache/rosetta or $PCL_ROSETTA_DIR, checked by `verify` against baselines/rosetta-corpus.tsv); prints `ROSETTA: N of 650 identical to perl` with NEW / FIXED against the cause table baselines/rosetta-causes.tsv; `classify --outdir OUT` gives the first-complaint classes; docs/rosetta-plan.md
tools/rosetta-corpus --corpus pwcin run [--record]   # KIND 2 of the sample loop (s545d): 242 Perl Weekly Challenge scripts that refer to input, run CONFINED with no arguments and an empty STDIN; prints `PWC-IN: N of 242`; cause table baselines/pwcin-causes.tsv, history baselines/pwcin-history.tsv; a run is a FIRST run only with a fresh `--outdir` (#6002).  `tools/rosetta-corpus --corpus NAME reduce [PROGRAM...]` is THE REDUCER (tools/lib/PCLReduce.pm): it shrinks a failing program statement by statement while perl stays clean and PCL keeps its class and first complaint; results beside the run's output, never in the repository (docs/rosetta-plan.md 8).
tools/rosetta-corpus --corpus cpanr run [--record]   # KIND 3 of the sample loop (s547a): 136 pure-Perl CPAN distributions that need only core perl (drawn by a fixed rule from a pinned index, 137 admitted, one left by the drift pass), each test file run CONFINED under perl and PCL; a distribution counts when EVERY file is identical; prints `CPAN-R: N of 136` and a `files:` line; a drift pass (perl against perl) runs first and takes a file whose own re-run moved out of the count; the cause table is baselines/cpanr-causes.tsv; the ONE run read 63 of 136 on MAIN-READY-136 (docs/rosetta-plan.md section 9)
tools/rosetta-corpus --corpus cpand run [--record]   # KIND 4 of the sample loop (s551f): 94 CPAN distributions whose WHOLE dependency closure is pure Perl (kind 3's `non-core-dep` candidates and the walk past them in the same pinned order, to 4,000 positions; the closure resolved through the pinned index by tools/lib/PCLDistPrereq.pm `closure`; two strata, M = the closure holds Moo (34, short of 60) and O (60)), each test file run CONFINED under perl and PCL with the closure's lib/ directories on -I (the ONE @INC rule, both sides), NOTHING built; prints `CPAN-D: N of 94`, a `files:` line and `M:` / `O:` lines; the drift pass first, as kind 3; the dependencies live in ~/.pcl-cache/cpand/deps (the manifest's `# dep:` lines; a half-B dependency marked `seen-as-dep`); the confined cache is ~/.pcl-cache/confined-cpand; the cause table is baselines/cpand-causes.tsv; the manifest's header holds THE REFUSAL TABLE (candidates per refusal reason; the direct requirements that refuse the most closures), the build's REFUSALS.tsv each refused closure's culprits, and docs/rosetta-plan.md 10b the road map of XS dependencies read from them; the ONE run read 38 of 94 on MAIN-READY-148 (docs/rosetta-plan.md section 10)
tools/rosetta-corpus --corpus cpanrb run [--record]  # KIND 3`s FRESH DRAW (s553d): 127 distributions drawn by the same rule from the next positions of the pinned order, run CONFINED; steering line `CPAN-R2: N of 127`; causes `baselines/cpanrb-causes.tsv`, history `baselines/cpanrb-history.tsv`; `docs/rosetta-plan.md` 9l.
tools/rosetta-corpus --corpus cpanx run [--record]   # KIND 5 (s553x): 100 distributions whose closure reaches XS, admitted by perl with NOTHING BUILT, run CONFINED; steering line `CPAN-X: N of 100` and the `own-code` split (files that load the distribution`s own code); `tools/cpanx-wall.pl` prints the wall`s census; `docs/rosetta-plan.md` 11.
tools/rosetta-corpus --corpus cpanrc run [--record]  # THE FRESH DRAWS OF s555 (cpanrc = CPAN-R3, kind 3`s second: 128 distributions from order digits c, d -- e, f reserved; cpandb = CPAN-D2, kind 4`s: 93 from the next 4,000 positions of half B1; cpanxb = CPAN-X2, kind 5`s: 100 from the next positions of the same candidate list): each run CONFINED like its first sample; cause tables `baselines/{cpanrc,cpandb,cpanxb}-causes.tsv`; `docs/rosetta-plan.md` 9m, 10h, 11g
tools/rosetta-corpus --corpus cpanxc run [--record]  # KIND 5`s SECOND FRESH DRAW (s558x, CPAN-X3): 99 distributions from the positions behind both earlier walks of the same candidate list; steering line `CPAN-X3: N of 99`; causes `baselines/cpanxc-causes.tsv`, history `baselines/cpanxc-history.tsv`; `docs/rosetta-plan.md` 11h.
tools/rosetta-corpus --corpus cpanre run [--record]  # KIND 3`s FOURTH FRESH DRAW (s558r1, CPAN-R5; draw round 2 of the details plan): 143 distributions from the order`s last reserved part (digit f); steering line `CPAN-R5: N of 143`; causes `baselines/cpanre-causes.tsv`, history `baselines/cpanre-history.tsv`; `docs/rosetta-plan.md` 9o.  The walks ask a second mirror (`www.cpan.org`) and an outage stops a walk undecided.
tools/rosetta-corpus --corpus cpandd run [--record]  # KIND 4`s THIRD FRESH DRAW (s558r2, CPAN-D4; draw round 2 of the details plan): 85 distributions from part e of the order (it ran out at 2,696 positions: M 27 of 60); steering line `CPAN-D4: N of 85`; causes `baselines/cpandd-causes.tsv`, history `baselines/cpandd-history.tsv`; `docs/rosetta-plan.md` 10j.

**ROUND-LEVEL CADENCE (USER 2026-10-17, DECIDED ## s519; EVALUATED s523 = KEPT, DECIDED ## s523: two one-round exposures in unnamed files, both fixed forward; legs-only agents per batch 2 -> 0):** the two SLOW instruments -- the CPAN board tree half (~20 min) and the companion `--all --quick` (15-25 min, exclusive) -- are no longer per-batch legs.  Fable runs both ONCE PER ROUND on the merged main (a review worktree at main's sha) after every 3-4 merges, or at session end if any merge happened since the last round run; a mover is attributed by `git bisect` over the merge range with a one-file run per step and its row edited with the cause (or handed to the next brief).  A batch still runs the gate, the sweep (per the table), corpus-diff + emission-ab, everyday, and ONE-FILE acceptance runs of the exact board / companion files its members claim (`tools/run-dist-t.pl --rows DIST t/FILE`; `tools/run-perl-suite.pl --jobs 1 FILE`) -- a FIXED blessed row leaves `baselines/cpan-board14-fails.tsv` BY EDIT on the strength of that run.  Reason: legs + attribution cost about one agent per batch (s518d: three agents for four members).  A regression in those two can sit on main for one round -- accepted, they are baselines, not the gate; the round run is a standing duty with no skip.

**THE NUMBER THE PROJECT STEERS BY (USER, end of s494; instrument #2099,
s495):** the `EVERYDAY:` line — ordinary programs whose STDOUT + exit status
are byte-identical to perl's — not the suite pass rate.  Goal **> 90 %**
(**114 of 122 = 93.4 % at s507, 2026-10-05**; 85 of 122 = 69.7 % at the first
run, s495 — the trend is `baselines/everyday-history.tsv`).  The baseline's cause column is the steering
input: the task that holds the most programs is the next correctness batch.
It is a steering number, never a compatibility percentage
(`docs/everyday-battery.md`).  `--record` (whole corpus, clean tree) appends
`baselines/everyday-history.tsv` — Fable runs it at each merge.

Companion: **`--quick` is the default form** (#345: skips the #326 hang
set, caps registered allowances at 120 s, LISTS every skipped/capped file as
NOT-RUN); **the full `--all --jobs 4` AT LEAST ONCE PER ROUND** (I4, #993,
s465az — was "at most once per session"), on a quiet box, run as
`PCL_SESSION=sNNN tools/run-perl-suite.pl --all --jobs 4 --bless-stamps` so
`baselines/perl-suite-notrun-stamps.tsv` records which session last measured
each hole (the #326 hang set is reached ONLY by the full form); every run
prints the NOT-RUN STAMPS block, and a stamp older than the current round is
the reason to run it.  The full run also prints the ROW DIFF
(`baselines/perl-suite-fails.tsv`, the companion's row-level fail baseline)
and SHORTFALL (`baselines/row-shortfall.tsv`) blocks — read them like the
sweep's buckets (`docs/test-debugging-runbook.md` §4c–§4e); a NEW ROW is
explained or fixed, never re-blessed over.  Fable review
sessions: cold gate + full sweep + probes, plus a `--quick` companion when
the batch touched name resolution or the harness.  The three s399 tools:
`corpus-diff`'s drop counter is per-change (free); `tools/gate-set-scan.pl`
is on-demand, MANDATORY only for the checker-widening row;
`tools/drop-census.pl` is a runner column (#343) — not a separate step.

### Pipeline and generated artifacts

**Pipeline (singular, since E4.1 step 2 / #242, s356) — and ONE expression
compiler (since s411, Phase A of `docs/plan-one-compiler-s411.md`):** the v2
structured-emission pipeline (`Pl/Parser2.pm` + `Pl/VarAnnotator.pm` +
`Pl/CLForm.pm`, expressions through PExpr → `Pl/ExprToCL.pm` ONCE — the
second generator `Pl/ExprToCL2.pm` and its discarded parse are DELETED; its
two emission rules are the Kind-A gates `insensitive-call` / `elem-setf` in
`Pl/Passes.pm`) is the **only** one. **`PCL_V1`,
`PCL_V1_FILES` and the whole-file v1 fallback are GONE** — anything v2
cannot lower is now a hard error, because a fallback meant a compiler gap
silently became a re-transpile through a second compiler with different
semantics. `PCL_V2=1` is still a no-op kept for old scripts. *(`Pl/Parser.pm`
is still LOADED — v1's expression seam is called from inside v2; what went
away is the file-level v1 entry. Its now-unreachable file-level chunks are
task #243.)* Ruled refusals are perl-shaped and trappable
(`PCL: unsupported in string eval: …` → `$@`), each with a
`docs/not-supported.md` entry. `--lenient-ppi` is accepted and inert; a PPI
failure dies naming the file. Module-cache paths are keyed by
`cl/pcl-runtime.lisp`'s `*pcl-cache-generation*` — bump the generation
string on any emission-changing commit, or stale cached module transpiles
will be reused. **Plan/status: `docs/v2-endgame-plan.md` (E1–E5 + §6 the two product
targets: beat-perl speed / clear macro-IR — perf worklist in
`docs/faster-codegen-suggestions.md`)
+ `docs/v2-opus5-execution-plan.md` (**the CURRENT ordered worklist +
per-session checklist + guardrails, s316t**; reader's overview:
`docs/v2-upcoming-work.md`).** `docs/v2-opus48-execution-plan.md` (E1/E2
era) and `docs/v2-completion-plan.md` (W-phase) are background. Verify emission changes with `tools/corpus-diff.pl`; track
gates with `perl tools/v2-census.pl`.

**Generated artifacts checked into the tree — regenerate them after an
emission-changing commit, or they keep running on the codegen that built
them.** They also embed the BUILD machine's absolute paths in their preamble
(`*pcl-pl2cl-path*`, the @INC pushes, perlbrew dirs), so any future
INSTALLATION process must regenerate them on the target machine — or make
the preamble relocatable first (task #217, user note s335).
`cl/pcl-pack.lisp` is `cl/pack-impl.pl` (pack/unpack, written in
Perl) transpiled by PCL plus a hand-written appendix: run
**`tools/rebuild-pack`**, then `perl tools/sweep-perl-tests.pl --jobs 1
--timeout 380 perl-tests/pack.t` and `tools/sweep-diff.pl` (expect 0 new;
s316b: 5635 pass / 90 fail).  It was found at gen v2-30 against a v2-71
compiler — 40 generations of drift, which made every pack.t run a test of
the *old* emitter (and again at s396: v2-136 vs v2-147, eleven generations).
**`tools/rebuild-pack` regenerates `cl/pcl-pack.lisp` ONLY.**  The two
others are transpiled with `--extension`:
`./pl2cl --extension lib/mro.pm > cl/pcl-mro.lisp && tools/tag-license cl/pcl-mro.lisp`
and
`./pl2cl --extension lib/warnings.pm > cl/pcl-warnings.lisp && tools/tag-license cl/pcl-warnings.lisp`
(an emission-changing batch runs all three on its final rebased tree).
`cl/pcl-mro.lisp` comes from `lib/mro.pm`, and
**`cl/pcl-warnings.lisp` from `lib/warnings.pm`** — there are THREE compiler-built
ones, plus a FOURTH that is DATA (s496a, task #2060): **`cl/pcl-uniprops.lisp`**,
perl's own Unicode property tables (`Unicode::UCD::prop_invlist`), written by
**`tools/rebuild-uniprops`** under the oracle perl (`tools/rebuild-uniprops &&
tools/tag-license cl/pcl-uniprops.lisp`).  Its line-1 stamp is `;;; pcl-uniprops
unicode=15.0.0 perl=5.40.3 tool=tools/rebuild-uniprops` — NO `gen=`, because it
depends on perl's Unicode version, not on the compiler, so a generation bump never
makes it stale; `Pl/t/artifact-staleness-01.t` discovers artifacts by the `;;; pcl:
pipeline=… gen=` stamp and does not adopt it — `Pl/t/uniprops-01.t` guards it instead
(regenerates and compares bytes; checks the stamp's Unicode version against perl's).
**The drift is now a GATE**: `Pl/t/artifact-staleness-01.t` compares each
artifact's line-1 `gen=` stamp against `*pcl-cache-generation*`, so bumping
the generation without regenerating fails a row the same session (s399,
task #331).  The artifacts are discovered by that stamp, not listed.

### Runtime Symbols Must Be Exported

When adding new special variables or functions to `pcl-runtime.lisp`, they must be exported from the `pcl` package. Generated code runs in user packages (e.g., `|File::Basename|`) that `(:use :pcl)`, so unexported symbols won't be visible.

Example: `*wantarray*` must be in the `:export` list, otherwise `(let ((*wantarray* t)) ...)` in a user package creates a different variable.

```lisp
;; In defpackage :pcl
(:export
 ...
 #:*wantarray*   ; Context variable - MUST be exported
 ...)
```


### The full sweep runs its own gate: the buckets

(Moved here from the old "Test Status" section: the mechanism is working
reference, the row counts quoted in it are the counts of the day.)

- **The full sweep RUNS ITS OWN GATE (s330, #204)**: `perl tools/sweep-perl-tests.pl
  --jobs 8` with no file arguments ends by running `tools/sweep-diff.pl diff
  baselines/fail-baseline.tsv .faillog` and **exits with that verdict** (`--no-gate`
  opts out; a sweep of named files stays informational).  The diff now has a
  **fourth bucket, LOST** — baseline PASSING rows the run did not produce,
  compared against `baselines/pass-baseline.tsv` (`sweep-diff.pl save-status .faillog
  baselines/pass-baseline.tsv` re-blesses it).  The first three buckets read failing
  rows only, so a change that makes a file abort EARLIER used to report
  `0 new / 0 fixed` while coverage evaporated (s328: state.t 157 → 69).  Every
  run prints `TOTAL passing: baseline N, current M`, and when no pass baseline
  is found it prints `LOST: NOT CHECKED` rather than nothing.
  **FIFTH bucket, DROPS (s402, #343)** — statements the compiler could not
  lower and replaced with `nil` (#138 family).  They are invisible to every
  other bucket: the row simply is not there (bless.t's drop IS a test row, in
  a file the sweep calls passing).  The sweep records a per-file `drops` count
  in `.faillog/_status.tsv` (columns: name, status, pass, fail, planned,
  **drops**, note) and `sweep-diff.pl` compares it against
  `baselines/parse-error-drop-census-s399.tsv` — **the census IS the baseline**, a
  drop leaves it by EDIT; more drops than the census fails the run like a NEW
  failure.  `tools/run-perl-suite.pl` prints the same comparison for perl's
  own t/, and every transpile now announces a drop as it happens:
  `PCL: statement dropped at F line N: <text> -- <reason>` (task #339; OFF in
  `pl2cl --module`, the runtime's module load — `PCL_DROP_ANNOUNCE=all`
  forces it back on).
- Full `perl-tests/` sweep, CURRENT (s406, re-run after #348 switched
  `which_perl`'s children to PCL): **TOTAL passing 18517** across 108
  files, GATE clean, drops 12 = census — identical to s405 in every bucket
  (closure.t stays OK 272/4, pack.t OK 5636/89).  The one row above the s399
  number is `ref.t` 190 → 191,
  edited into `baselines/pass-baseline.tsv` by hand with its cause (s404l's
  blank-line fix in `tools/pclperl-for-tests`, attributed by bisection in a
  worktree).  The s399 measurement it sits on: **704 blessed fails**,
  **64 files fully passing**, TOTAL passing 18516 across 108 files.  The
  s399 move is the only one that is not a regression to chase: task #323 made
  `warning_is`/`warning_like`/`warnings_like` in `perl-tests/t/test.pl` stop
  manufacturing a pass, so 24 rows (assignwarn.t 20, hashassign.t 4) became
  honest failures with ONE cause — PCL emits no warnings-gated diagnostic
  (`not-supported.md` "Warnings-gated diagnostics are absent", owner #221).
  Both baselines were edited ROW BY ROW, never re-blessed, and
  `baselines/pass-baseline.tsv` carries a header note saying so.
  Historical baseline text follows.
- Full `perl-tests/` sweep: **679 blessed fails** in `baselines/fail-baseline.tsv`,
  **65 files fully passing**, 18499 passing / 910 failing across 108 files
  (re-measured s356 at the E4.1 flip; GATE clean, +0.  The flip moved three
  files, all pre-authorized and edited into the baselines with their causes:
  **eval.t 110 → 114** — the ruled eval refusal makes the four `my $$x`-family
  rows fail as perl does, so they pass (and leave `fail-baseline` by EDIT);
  **tr.t 241 → 239** — `tr.t:494` builds a 73,769-char `eval` string, the one
  F6 oversized-run-form event, a ruled refusal per `fable-answers-s346.md`
  §2.3; **lex.t 46 → 45** — the #228 `[perl #129069]` registration, whose pass
  was an accident of `--lenient-ppi` truncating NUL source to nothing.
  (re-measured s341 on a COLD cache; `sweep-diff.pl diff
  baselines/fail-baseline.tsv .faillog` = **0 new / 0 fixed / 0 LOST**, plus 2 rows
  the tool
  itself flags UNSTABLE — new fails ABOVE the abort point of postfixderef.t and
  ref.t, both already PARTIAL, so they are crash-file noise, not regressions.
  **Both baselines were re-hygiened in s341 (#223)**: the two now-passing
  scalar.t rows edited out of the fail baseline, and `baselines/pass-baseline.tsv`
  re-blessed from that run after a per-file audit — it had been blessed at
  s337b from a run OLDER than its own commit, which is why every later session
  read a phantom `+8`.  `save-status` now stamps `# taken-at: <sha> <date>` so
  a stale bless is visible instead of inferred.
  689 → 683 in s330: the `scalar()`-never-dereferences fix made 7 rows pass
  (removed by EDITING them out, never by re-blessing from a run, which would
  silently absorb anything else that moved) and exposed 1 row that had been
  passing only because `scalar()` flattened both sides to undef — added by
  hand with its cause.  s323 had removed the `do.t` "$! is EISDIR on do dir"
  row the same way.)  Baseline from s315d —
  class-model target-first reads, $TODO honored again under :invert,
  no-match s/// write gate; fresh_perl/runperl children run under PCL via
  `tools/pclperl-for-tests`; `PCL_FRESH_PERL=real` restores the old compare
  mode.
  **pack.t and the TIMEOUT retry (#176, s322).**  A file that TIMEOUTs
  contributes NO rows, so `sweep-diff.pl` can only report its baseline
  failures as *unverified* — a regression inside a timing-out file is
  invisible, and the headline "0 new" says nothing about it.  pack.t was
  merely SLOWER than the timeout (~166 s at s322), not hung, so the sweep now
  **retries a TIMEOUT once at 3× the timeout, at the end of the queue**
  (`--no-retry` disables); no operator has to remember `--timeout 400`.
  Measured s322: pack.t completes at 5636 pass / 89 fail and its failures are
  **identical to the blessed baseline** — 0 new, 0 fixed.
  **s334 (#184): pack.t is now ~69 s — under the 90 s default.**  Its minute
  was COMPILE time, not run time (78.5 s transpile → 7.0 s; the run is 54.7 s
  either way), and the cause was a per-token tree-walking predicate in
  `_rewrite_var_uses`, not the regenerated artifact the task suspected.  The
  retry stays as the backstop for contention.
  **CORRECTION (s322): the earlier claim here that "pack.t has NO rows in the
  blessed baseline" was FALSE** — `baselines/fail-baseline.tsv` has always carried
  its 58 pack.t rows.  The claim came from `grep`ping that file, which
  contains NUL bytes: grep then treats it as binary and prints nothing.  Use
  `grep -a`, or perl, on any `.tsv` under `.faillog/` or `baselines/` (the
  blessed baselines moved from `docs/` to `baselines/` in s440 — USER: docs/
  must stay browsable).
  See `docs/sweep-bug-catalog.md`

## Standing rules from the review rounds

The same rules as the section of this name in `CLAUDE.md`, each with where it
came from and what it guards against.  (The narrative of each round is in
`docs/session-log.md`; `docs/claude-md/HISTORY.md` part 2 is the compressed
record, kept only as history.)

- **Errors fail in the SAME PLACES as perl and are TIDY; the exact text is
  not a goal** (USER, refined s494).  One line, never a Lisp backtrace.  A
  board / suite row that differs from perl only in message TEXT is keyed to
  its `ns-` id, not fixed.
- **`eval STRING` must be supported** (USER, 2026-07-07): never gate a string
  eval as unsupported; a refusal inside one is perl-shaped and trappable
  (`PCL: unsupported in string eval: …` in `$@`).
- **A statement the compiler cannot lower is a perl-shaped, trappable
  run-time die at the drop site** (RULED s433, shipped as "the flip"): ONE
  shape for every drop in every mode, no classifier.  The `;; PARSE ERROR`
  comment stays in the emission for the census; the transpile announces
  `PCL: statement dropped at F line N: <text> -- <reason>` on stderr; a drop
  inside a string eval dies there (s407/s409: "announce and continue" keeps
  the wrong value).  The census (`baselines/parse-error-drop-census-s399.tsv`)
  IS the baseline: a drop leaves it by edit; more drops than the census fails
  the sweep like a NEW failure.
- **Review probes run perl → BASE → tree** (s516 on).  A probe the base
  passes has not reached the bug.  A claimed bar must be on disk: a log whose
  last line is `=== heavy.sh <label> ... END rc=...`.
- **Expectation-rewrite rule** (s377, the "four conjuncts"), for any edit of
  what a `Pl/t` row EXPECTS: (1) the new text is perl-probed; (2) the diff is
  exactly the divergence; (3) the edit STRENGTHENS the row; (4) a guard row
  lands in the same commit.  A `Pl/t` expectation can encode the old bug
  (s438: `glob-01.t` asserted the one answer perl never gives).
- **A commit that removes a refusal greps `Pl/t` for the refusal's message
  text** (s416): a stale twin guard of the removed refusal otherwise fails the
  gate a session later (it happened twice: parser2-02.t t60, t62).
- **A detector, its rewriter and its promoter share ONE resolver** (s372,
  s438 #454): fixing only the detector turns a refusal into a SILENT WRONG.
  A sigil- or scope-blind capture refusal is a bug: delete or rename it,
  never narrow it.  When a fix widens what a CHECKER sees, the gate-SET scan
  over both populations is mandatory (the WHAT TO RUN WHEN table).
- **A fix that makes values real exposes rows that were passing on nothing**
  (s418, s438): read each newly failing row for its CAUSE, and edit the
  baseline by hand with that cause.  A COUNT is not a finding.
- **"Pre-existing" is WHEN, not WHY** (s421): a companion or board mover is
  spliced into a baseline only with its cause, attributed (bisect, one-file
  runs).  A `--quick` NOT-RUN row is never a mover (s409).
- **Bucket counts need the row TOTAL in both directions; a row number is
  meaningful only within its own run** (s386: a by-number TAP join across two
  runs put a failure in the wrong region).  TAP descriptions are the join
  keys.
- **A capture-dependent emission keys the eval cache** (s387).  **A
  diagnostic that can fire during a RUN answers "and on a warm cache?"**
  (s403: a module's cached transpile does not re-run the compiler, so a
  transpile-time message is silent on the second run).
- **A census increase is legal when it converts a worse failure (a crash)
  into a counted drop** (s409).
- **Compare a gate count against a measurement of the SAME tree** (s409).
- **No pipe after `git rebase` / `git merge` in a command chain** (s540: a
  `| tail` hid a failed rebase and the chain ran on); verify a fast-forward by
  its own exit status.
- **Never `git stash` for a compare**: a worktree (or a `git archive`
  extraction) at the base sha.  Never `cp` a snapshot over a live file.
- **The `cl/` coercion / stringification rule** (s421: such a change runs the
  `op/` companion leg) lives in the WHAT TO RUN WHEN table's `cl/**` row since
  the s519 round-level cadence: the BRIEF names the `op/` files as the
  batch's bounded leg.

### The cost flags (kept by the s536 rule; the list moved here from `CLAUDE.md` "Test Status" at s552, 2026-12-19)

The owner's s536 ruling: when a correctness fix slows something, KEEP the fix and FLAG the cost with its numbers;
real-program benchmarking decides later (#4621).  This is the list of the flags that are open -- one line per flag,
added by the reviewing session at the merge that brings it, removed when a later batch takes the cost back (say which).
The measurement behind each line is in `docs/session-log.md` at that batch's merge.

- s543g: `local($h{k}) = g(...)` +29 %.
- s543j: a valued `local` slice tail +58 % a call.
- s543n: bareword `print OUT` +9.5 %, `<IN>` +6.7 %.
- s543m: the drop flush's test -- `@a = ()` +81 %, `$h{k} = undef` +36..47 % (#5540).
- s543l: `local $a[1]` +12 %, `local %INC` +23 %.
- s543t: a sub that MATCHES +8.9 % in a loop (a sub without a match is back in noise since s543t2, #5545).
- s543v: a slice store from its own array +15.5 % (the copy).
- s543ab: a captured no-initialiser `my` reset at each call +11.4 %.
- s544a: a plain-scalar object's own `++` without `=` +85 % (the copy).
- s544b: an array of scalar references built and read +5.7 %.
- s548b: a clear through a reference -- `%$h = ()` +22 %, `@$a = ()` +51 %.
- s548d: a two-scalar `my ($a, $b) = @_` +2.2 % a call.
- s550a: a no-strict bareword of a glob-installed sub 2.9x a read.
- s550b: a block that MATCHES, per entry -- C-for body +5.5 %, map element +10.2 %.
- s550c: a sub body past 64k runs unoptimized (Digest::SHA::PurePerl 3 s, perl 0.01 s).
- s551d: one method-call program +8..11 % with identical emission (#6560); NOT reproduced on bench-exec's `methret` /
  `methinh` (there -148 is 3-6 % faster than -147; s551c's three-column bench); the program itself is lost: open.
- TAKEN BACK: s543y's `\b` and s543z's POSIX call costs (by s543ae; its pole functions, `log10` .., keep the trap mask).
- Line tracking (on by default since s543a): a median +0.8 % on the bench, the counting loops +16 % (#5103), +11 %
  emitted text (`docs/caller-implementation.md` "What it costs").
- s552b: a `for (A..B)` topic loop whose body calls code binds `$_` boxed, not raw -- a method named like an allowlisted builtin +14.2 %, a call inside an interpolation +8.7 %, a readline +8.8 % an iteration (#6641, #6660; a readline can call a tied READLINE, so it stays refused).
- s552c: a no-strict bareword the compiler cannot place, in a value position, asks the image at every evaluation -- `(..., foo)` +67 %, `$x . foo` +91 % an iteration (one `p-bareword-value` ~220 ns, a string literal ~4.5 ns; #6594, one design with #6595).
- s552c: a `?:` arm / `&&` `||` right side holding a list, in LIST context, is flattened -- `scalar(f($c ? (@a, @b) : ()))` +20 %, `for ($c ? (@a, @b) : ())` +16 %, `f($c && (@a, 4))` +19 % (the values are perl's now; #6680).
- s552e (#6704) member 4: the first run's peak memory gains the forked exit-build worker's dirty pages (+38 MB a 400-sub program, +39 MB Moo); wall unchanged within 1 s.
- s552e (#6704) member 1: a loop placed after a package-aggregate assignment moves +-10-20 % with where it lands -- the slot-free cell test lays the storage-making arm INLINE (bench-exec: feread3 +10 %, listcopy +6 %; feread -16 %, feread2 -12 %; a padded base stays at the base); per iteration the tree executes fewer instructions; the lever is #6725 (the arm out of line), the owner's decision.
- s553b (#6789), PROVISIONAL until the tip bench of s553 (no control core yet): the live readers of a growing buffer -- `ovlbool` +4.8 %, `json-rt` +3.4 % (one run, best of 4).  #6781 (a sub ending in an append): none measured; `anoncall` moves by up to 10 % between cores that run the same code for it (placement).  The control recipe: `~/pcl-agent-scratch/s553/s553b/STOP.md`.  **MEASURED by the tip bench (s553q, 2026-12-25):** the live readers of a growing buffer -- `ovlbool` +2 to +3 % (against its control core +6.9 / +3.0 %).  `json-rt` +4 to +6 % is there since -156 and is NOT theirs (#7481).
- s553a, PROVISIONAL until the tip bench of s553: the pos() / each() scrub (#6786) -- 1-2 ms per ~4,096 entries abandoned; ONE full collection when the heap in use passed twice what the last one left + 200 MB (382-400 ms at 400 MB live, where the base`s own longest is 256-262 ms); `textproc` +2.5 % (shared box).  The bounded regex memos (#6791): more than 8,192 patterns in rotation compile at every match (200,000 matches 1.03 s, before 0.09).  The control recipe: `~/pcl-agent-scratch/s553/s553a/STOP.md`.  **MEASURED by the tip bench (s553q, 2026-12-25):** `textproc` +1.1 % at its merge, inside the floor; a program that abandons 120,000 pos() entries of 1 KB: longest pause 118 -> 60 ms, all pauses 670 -> 219 ms (the 400 MB live-heap pause was not repeated).  The regex memos: 8,192 patterns or more in rotation compile at every match (200,000 matches 0.10 -> 1.02 s; #7485).
- s552i, NOT MEASURED until the tip bench of s553: a value-position `local` whose right side reads its target is hoisted before the `local` (#6706); `/p` keeps the three caret match variables (#1718).  **MEASURED by the tip bench (s553q, 2026-12-25):** a value-position `local` that reads its own target 92-97 ns (perl 69-72; refused before); the forms that worked before are the same; `/p` costs about 2 ns beside the plain match.
- s552h (#6709), NOT MEASURED on bench rows until the tip bench of s553: `next::method` / `next::can` / `maybe::next::method` cost about 5.4 us a call (perl 0.5 us; the lever is #6844); and (rule 12) an anonymous sub that calls through a code reference keeps a frame, +3.5 ns a call -- +486 of 21,718 anonymous subs (2.2 %) over the CPAN-D closure, +14 of 408 in Mojolicious.  `tools/bench-exec.pl` gained the rows `refarr` and `anonarr`.  **MEASURED by the tip bench (s553q, 2026-12-25):** `next::method` 3.6 us, `next::can` 2.9, `maybe::next::method` 3.1 (perl 0.24-0.31; #6844); an anonymous sub that calls through a code reference +3 to +4 ns a call, one that does not: unchanged.
- s553f (#6970), measured by the batch: a HASH `my` in a `while` condition (`while (my %h = ...)`) is a fresh container each round once something keeps it, about 2.4x on that loop head (about 0.2 us a round); the plain `while (my $x = shift @q)` is unchanged.  NOT on a bench row until the tip bench of s553.  **MEASURED by the tip bench (s553q, 2026-12-25):** `while (my %h = ...)` +36 ns a round (+27 %), +46 ns with the hash kept (+32 %, equal to perl); the 2.4x was not reproduced (this loop includes its `splice`); `while (my $x = shift @q)` unchanged.
- s553g (#860), measured by the batch: an argument that is an ELEMENT REACHED THROUGH A REFERENCE (`f($h->{k})`, `f($a->[0])`) takes the element`s cell unless the callee is shown to read -- about +0.11 us ONCE per element for a callee the compiler cannot see (200k elements: perl 0.043 / base 0.032 / tree 0.054 s); per 1e6 calls a reading named sub is the SAME emission (0.092 s), a code reference 0.099 -> 0.105 s, a method 0.202 -> 0.201 s.  One PWC-A program (00046, eval-heavy) read 251 -> 309 s in single runs on a loaded box (160 / 167 s in an earlier pair): NOT settled.  NOT on a bench row until the tip bench (s553q).  **MEASURED by the tip bench (s553q, 2026-12-25):** the first touch of an element through a reference +35 ns (not +110); per call: a named reader the same, a code reference +10 ns (+14 %), a method that reads `$_[1]` +14 ns (+10 %), a method that copies `@_` the same.  PWC-A 00046 was not run.
- s554v (#2955), measured by the batch: `Data::Dumper` asks of each plain value whether it is a string or a number (perl`s XS rule, written in Perl in the shipped `lib/Data/Dumper.pm`) -- a dump is about 5 % slower.  #6711 (a failing version check looks for the displaced copy): the PASSING check is unchanged (0.86 / 0.92 s -> 0.87 / 0.93 s per 300k checks).  NOT on a bench row.  **MEASURED by the tip bench (s553q, 2026-12-25):** a `Dumper` of 50 x 3 values +6.1 %; the passing version check unchanged.
- s554f (#6903, v2-22000), measured by the batch: a safe-point poll at each loop round and sub entry (where perl has PERL_ASYNC_CHECK).  Tight loops with a near-empty body +5 to +8 % (empty +8.1, while +5.5, boolif +4.5, collatz +7.7, feread3 +9.8); an anonymous call +2.3 ns (+3.2 %); textproc +4.0; json-rt +0.5, moo-objs 0.0; geomean +0.9 %.  A one-byte syswrite + sysread round trip with a %SIG handler installed +9.3 % (an fcntl and a poll in front of each call; 12.9 against 11.8 microseconds -- perl 2.4: #7460).  listcopy / splitcomma / splitstrre / sortstr +4 to +6 % at one poll a round are read as code displacement and are NOT separated; the tip bench of s555 (s553q) measures them again.  **MEASURED by the tip bench (s553q, 2026-12-25):** against a poll-off core: `intloop+=` +10.5 %, `collatz` +7.8, `feread` +10, `feread3` +4.8, `json-rt` +2.7; `textproc` none; `listcopy` `splitcomma` `splitstrre` `sortstr` `anoncall` SAME as before the trains.  A one-byte syswrite + sysread round trip with a %SIG handler +12.5 % (7.95 -> 8.94 us; perl 1.6), without one unchanged.  The region round every regex scan costs about 6 ns a match: `regexg` +8.5 % (#7483).
- s555l (#7424) and s555f (#7407), measured by the batches on a loaded box: `File::Spec` is a thin class over `File::Spec::Unix` and a filehandle`s class is `IO::File`, as in perl, so their methods are INHERITED, and `p-method-call` caches only a class`s own methods (#4523 is the fix).  `canonpath` 0.96 -> 1.52 microseconds a call, `catfile` 3.4 -> 5.2; a method call on a filehandle about +0.5 microseconds (300,000 `$f->fileno` 0.18 -> 0.35 s); hello and warm start-up unchanged.  **MEASURED by the tip bench (s553q, 2026-12-25):** -155 -> -173: `canonpath` 0.73 -> 1.06 us, `catfile` 2.3 -> 3.6, `$fh->fileno` 0.13 -> 0.52, `$fh->print` 0.25 -> 0.69 (#4523).
- s555w (#4523, the first half; MAIN-READY-178): an inherited method is found on ONE ancestor list kept per class (the cheap five of `docs/duplicate-implementations-s555.md`), which takes most of the line above back.  A quiet exclusive leg, ns a call, perl / before / after: `canonpath('a/b/../c')` 84 / 2,336 / 1,978; `catfile` 411 / 3,453 / 2,274; `$fh->fileno` 88 / 530 / 168; `$fh->print` 93 / 704 / 302; an inherited call three classes deep 44 / 696 / 150; `can` 69 / 1,971 / 373; `isa` 1,730 -> 425; `SUPER::` 779 -> 208; a class`s own method unchanged (54.5 -> 55.2).  **Slower, kept by ruling:** a program that grows ONE `@ISA` to 1,500 parents and calls after every push, 0.81 -> 10.8 ms for the whole program (perl 131 ms).  Measured on a snapshot taken before the batch`s alias and cycle fixes; not repeated on the final tree.
- s555s (#7620, #7621), measured by the bench s553q on a quiet box (perl / MAIN-READY-175 / -176, median of 5): a `foreach` whose variable goes AS ITSELF to a method or to a sub the compiler cannot see loses the read-only loop form (`p-foreach-raw` -> `p-foreach`), because the callee may write it through `$_[0]`: 100,000 iterations around an empty method 10.4 / 25.2 / 31.8 ms = 1.26x, +65 ns an element; a captured variable that an anonymous sub aliases in a list (`map`, `for`, `grep`) is a box: 1.4 / 0.5 / 0.6 ms per 100,000 reads, between 1.0x and 1.4x (a loaded leg`s 1.8x was not reproduced).  The batch counted 0 and 1 of 53 read-only loops in 298 held files losing the form.  The way back: keep the raw form when the callee is KNOWN not to write its arguments.
- s555y (#7303 and the `written_by` answerer; MAIN-READY-179), a quiet exclusive leg before its rebase, min seconds perl / base / tree: an argument that IS an element is handed on as itself and a hash behind an element is created only when missing, so `scalar(%{ELEM})` 0.356 / 0.494 / 0.542 (+10 %, 5 ns a call), `f(+$h{k})` 0.385 / 0.251 / 0.272 (+8 %, 4 ns), `$o->m($h{k} || 0)` 0.486 / 0.542 / 0.566 (+4 %), `each %{ELEM}` +1 to 3 %; `keys` / `values %{ELEM}`, `f($h{k} || 0)`, `f(+$x)` unchanged.  A sub that a COMPUTED glob name of its file can replace loses its "does not write its arguments" fact (the safe answer; narrowed by the name`s literal end): `version` compare and `->normal` were +7 to 9 % before the narrowing; re-timed on merged main in the soak`s quiet window (the number is added here).
- s555j (#6780 #6591; MAIN-READY-180), measured by the batch on a LOADED box (5 rounds; main against itself moved up to 10 %): a write into part of a long string edits a window over its buffer in place, which made the quadratic loops linear (80,000 characters: front consume 7.72 -> 0.019 s, 4-argument `substr` 5.18 -> 0.013 s; a `vec` sieve of 40,000 2.71 -> 0.011 s).  **Slower:** short strings under `use bytes`, re-measured by the batch`s second merge against the pre-batch base: the mix 1.07x, `length` alone 1.12x, `substr` alone 0.94x; single short `chop` / front cut / `substr` writes read 1.02x to 1.12x in a run where untouched rows read 1.11x (unclear; to be read on a quiet box).  **Memory:** a 100 MB string cut to 10 bytes four at a time peaks at 854 MB (perl 170 MB; a character is 4 bytes, and the window is compacted when the text is under a quarter of its vector); the base could not run it (heap exhausted at the second cut).
- s555j members 3-4 (#8110 #7961 #6950; MAIN-READY-186), measured by the batch on a LOADED box: a string built by `.=` in a loop that then leaves (returned, pushed, copied, a hash key ...) is a box from its first append, so that the loop is linear (nine shapes at 80,000 appends 3.6-10 s -> 0.003-0.011 s; perl 0.01-0.06 s at 640,000).  **Slower:** a built string that ENDS at 200 to 220 characters 1.5x to 1.64x (about 290 ns, once: the hand-over into a buffer at the bound `**p-strbuf-min**` = 200); about 15 ns for each boxed append, visible from 60 to 200 characters (60 x 2 characters 1.03-1.04x, 100 x 2 1.11-1.14x, 50 x 4 1.13-1.20x, 10 x 20 1.59x); a one-piece builder 165 -> 180 ns (1.09-1.19x).  **Faster:** 20 x 2 0.75-0.83x, 150 x 2 0.70x, 40 x 20 0.48x.  A string appended to only OUTSIDE a loop stays raw.
- s555ab member 1 (#7740 #1351; MAIN-READY-181): the logical assigns, every `OP=` and `++` / `--` build their place through ONE place form that evaluates it once.  **Nothing measured slower** (the reviewing session`s quick table, 2,000,000 iterations each on a loaded box, main -> tree: `$h{k}++` 0.15-0.24 -> 0.15-0.16 s, `$a[3] += 2` 0.10-0.13 -> 0.10-0.17, `$r->{c} += 1` 0.32-0.59 -> 0.32-0.46, `$r->{d} ||= $i` 0.11-0.14 -> 0.08, `$x ||= $i` 0.10 -> 0.06, `$r->{l}[2]++` 0.31 -> 0.19-0.20, `$h{EXPR} .= ""` 0.60 -> 0.35-0.37); the batch`s five-round table comes with its member 2 and replaces these numbers.
- s555o (#7442 #6625 #6636; MAIN-READY-182): a computed `use base` / `use parent` list takes the general `use MODULE LIST` road and loads perl`s own `base.pm`.  One class, wall seconds perl / PCL warm: `use base 'Literal'` 0.03 / 0.08-0.09, `use base $var` 0.03 / 0.10-0.11 -- about 0.01 s a warm run; the first run of a new script is 0.38-0.39 s in both forms.  No flag proposed by the batch; the line is here so the number is not re-derived.
- s555k (#6883, #6642 merged; MAIN-READY-187): NOTHING slower in ordinary code (5 interleaved rounds on the batch`s first base: 0.82 to 1.00 of the base).  The lift of `eval {}` / `local` bodies into local functions (`outline-exits`, a named entry kept under `PCL_OPT=none`) applies only to a sub or top-level form with MORE THAN 16 such scopes; forced on everywhere a bare `local` costs 1.13x (about 5 ns) and an `eval` 0.91 to 1.00.  A 45-attribute generated constructor: dies on the base from 30 attributes; 8.1 s and 207 MB on the tree.
- s555ad (#7741 #2575; MAIN-READY-185): a parameter never shares a cell with its argument -- a reference, object or code value gets a FRESH box (the 64-byte allocation the shared box of s501q had saved).  About +20 ns for each reference or object parameter of a call; CPU ns a call, medians of 5 rounds x 5,000,000 on a LOADED box (main against itself moved up to 5 ns), main -> tree (perl): `$self->{v} + 1` in a method 133 -> 154 (138), an accessor through `my $self = shift` 127 -> 146 (164), `$o->m($x)` 116 -> 135 (138), a sub given an array reference 48 -> 71 (100), a closure factory 51 -> 68 (274), a delegating method 253 -> 291 (230); `$_[0]{name}`, string and number parameters and `fib` unchanged.  The cut (no copy where the parameter cannot be seen to change) is the batch`s member 3; this line is replaced by its three-column table when it merges.
- The trains -156 .. -173 as a whole (the tip bench s553q, 2026-12-25; base -155): 24 of 79 bench rows slower, 5 faster, geomean +2.5 to +3.3 %; not separated: `feread` / `feread2` since -158..-166 (#7480), `json-rt` `fprint` since -156 (#7481), eight rows of 1 to 9 % (#7484).  Code placement alone moves tight rows by 10 to 40 % (#7482): `endanch`, `arrhash`, `localvar`, `sigarith`, `subste` are layout, no batch's cost.
- s555aa (-192, v2-24800): compile-phase code writes its location (`(p-loc FILE LINE)` before each `use` / `no` / BEGIN, `(p-line N)` before each statement of a phase block; the text of a string eval reads its file name from the register): the emission grows 0.42 % in bytes over the corpus; run time NOT separated from the noise of a loaded box (best of: cold -1.9 %, warm -7.1 %, where base against base read +26 % / -6.7 %) -- a quiet-box figure is owed with the window's other timings.
- s555af (-193; #5518): `pcl` starts a program with a heap sized from the machine (Linux, at most 16 GB): on this 13 GB box every `pcl` start costs +8 to +10 ms of CPU and about +20 MB of RSS (15 MB private: the GC card table, about 1 MB per GB of heap, at most 16), one more 70 MB core per checkout and about 8 s once to build it.  The collector's nursery is pinned to its 1,024 MB size (`nursery_form`), so a program that keeps nothing uses what it did.
- s556a (-195, v2-25150; #8331): an `s///` replacement in which the runtime's reading of `$N` and the scanner's differ (an escape right behind a numbered variable, an escaped `\$`) is compiled as a double-quoted string, the slower path; no program of the corpus or of `lib/` changes its emission (corpus-diff identical over 111 files), and the path is NOT TIMED.  s556b (-194, v2-25100; #7742 #8143): twelve common store and `foreach` forms expand to identical Lisp on base and tree; `map` over a parenthesised list of elements now aliases them -- five timing rounds on a loaded box showed nothing above the noise; a quiet-box figure is owed.
- s555ae (-197, v2-25400; #7671): Test::More and Test::Builder are Perl files over a Lisp kernel, so a user's FIRST Test::More program per compiler version compiles the layer once: 9.4 s against 1.5 s (the installer warms it; `pcl --clear-cache` brings it back), and the first program with Test::Tester compiles the Test2 stack, 188 s against 29 s on a loaded box.  Warm: ten rows 0.083 s against 0.081 s; 10,000 `cmp_ok` 0.162 s against 0.107 s (perl 0.434 s).  Three sample files pass the 60 s limit on a COLD cache only.
- s556l (-200; #1457 #5643): while a run replacement of `s///` executes, `pos()` of the target is the start of the match, so each match of an `s/x/$y/` writes one position: about +0.1 us a substitution (0-20 %, a noisy measurement on a loaded box); `s///ge` and an interpolated `s///g` within the noise.  The first `charnames::viacode` / `vianame` / `string_vianame` of a program reads the installed perl`s `unicore/Name.pl`: about 25 ms warm, 1.5 s once cold; a program that never asks pays nothing.
- s556k (-204, v2-25850; #8628): the stash element of a sub is its typeglob, so reading one (`$Foo::{f}`, `exists $Foo::{f}`) builds or finds the glob: about +0.35 us a read (200,000 reads 0.06 -> 0.13 s, `exists` 0.05 -> 0.09 s; ONE noisy run by the batch).  A dynamic method call, `local $h{$x, $y}` and `caller` after `set_subname` were not slower.
- s557e (-214, v2-26240; #8871, replaces s556n`s #8690 line): a raw scalar that is dereferenced is tested for undef where a value enters it, and an undef becomes a fresh box; no test at the accesses.  Run time, medians of eight alternating rounds: subs that dereference +1 to +4 %, others unchanged.  COMPILE time of 320 vivifying accesses in one sub 36-47 -> 19-20 s; 107 plain reads in one sub 2.9-3.3 -> 3.3-3.7 s.  (Timings taken on the batch`s earlier tip, not retaken after its last rebase; exact timings are owed to the quiet window.)
- s557y (-216, no generation; #1427): `local $h{k}` and `local $a[n]` each test the container`s type once more, so that a
  write through what is no reference dies as perl does; no other success path changed (not timed: one type test).
- s557s (-218, v2-26700; #7072 step 2): an item of a `foreach` / `map` / `grep` / `sort` list is the place its operand is, so `map` over `$x || $y` runs at 1.21 of the time before (the variable now needs a box) and `\($h{a}, $x)` at 1.19; element lists under `foreach`, `map` and `sort` run at 0.72 to 0.92.  Measured on a loaded box: the exact timings are owed to the quiet window.
- s557r (-220, v2-26800; term reducer steps 4 and 5, #7670): COMPILE time only, and NOT SETTLED -- one paired reading of +6 % over 153 files on a loaded box, five large files timed in turn equal (44.7 s both).  The paired run is owed to the quiet window (`cost2.pl BASEDIR TIPDIR` in the batch`s archived scratch).  No run-time change.
- s557u (-221, v2-26850; the interpolation tail, #9084 and the punctuation table): COMPILE time only, and NOT
  RECORDED -- #9084 asks PPI's tokenizer about the code of an interpolation block only when that code holds a quote,
  a slash or a `#` (the count stays the fast road); its brief asked for the cost over `lib/` and `perl-tests/`, its
  log holds no number.  Owed to the quiet window (base `bc6b0e2ba`, tip `364218058`).  Nothing at run time.
- s558a (-222, v2-26950; the line register put back after a block, #9291): a HOT `map` / `grep` whose block stands
  on lines of its own pays one `p-loc-save` a pass -- `map` with a two-statement block 0.153 -> 0.183 s user for 2M
  passes (+20 %, about 15 ns a pass; perl 0.270), a one-statement `map` 0.138 -> 0.147, `grep` 0.089 -> 0.103 (perl
  0.250); `sort`, `do` and string blocks within 7 ms.  A block on the statement's own line pays nothing.  Best of 4
  on a LOADED box: retake in the quiet window.  `PCL_OPT=-line-track` removes it with the register.

## Key Files to Read: the Semantic Deep-Dives

### Semantic Deep-Dives (read before touching these areas)
- `docs/pexpr-term-parsing-review.md` - **READ BEFORE TOUCHING PExpr.pm's operand/term machinery** (the `$end_pars` region, named-unary operands, postfix `->` chains, ~lines 2600-3700). The region is a maze of hand-derived boundary conditions; three s316v attempts to add a rule there all failed in ways probes did not catch (task #142 records them). The fix for that region is Option B (`_reduce_term`, task #153) — do not add guards there.
- `docs/term-reducer-design-s557.md` - **the design of #7670 (s557f, 2027-01-01; steps 1-3 in flight as s557n)**: one reader of a term in `Pl/PExpr.pm`.  It lists 36 askers (10 silent) and perl`s rules for the postfix chain, the cast run, the block and `indirob` as 4,407 cells run beside perl (2,975 equal, 1,016 loud, 148 silent of which 93 are this grammar`s); 9 rules have no answerer and 9 have two.  It shows why the parse comparer cannot see them (111 of 140 silent cells compare equal), gives six steps with the tasks and the breaking case of each, and names the guard `Pl/t/term-one-reader-01.t`.  READ IT BEFORE TOUCHING `op_info`, `_term_extent`, the arrow loop, `_cast_run_start` or the indirect-object pre-passes.
- `docs/b2-stale-operand-ceiling-s417.md` - **Track B2 (#343), MECHANISM LOCATED (s417), fix NOT designed**: `$last_low_prio_op` is an index saved during handle_subcalls's right-to-left scan and invalidated by the scan's own splices, so a paren-less list operator's argument list swallows the `or`/`and` that should end it. Has the trace table, the node dumps, the 658-file population scan (10 events / 3 sources) and the perl-probed verdict per site — including that the family's shift≥2 half is a SILENT WRONG the drop census cannot see, and that one of the three sites is stale-but-benign. Read before designing the fix.
- `docs/option-b-phase2-plan.md` - **Option B phase 2, SIZED from the census TEXT (s407)**: the #138 drop census is ~300 feature absences / ~40 term grammar / ~15 lexer bugs, so phase 2 is three tracks (refusals #371 → the named-unary operand grammar #372 → #343 → fillers → the announce→DIE flip), NOT a rewrite of `parse()`'s main loop.  Recipe: `tools/drop-census.pl` (counts) + `tools/drop-harvest.pl` (the text).
- `docs/v2-target-architecture.md` - **THE TARGET SHAPE of the v2 compiler** (s316t): the pipeline as data transformations, the Stmt-classifier/Facts/CLForm data structures, the pass plug-in contract for optimizations, module map, and the calibrated cost to v2-final. Read this FIRST when joining the compiler work; the E5 steps in `docs/v2-endgame-plan.md` converge on it.
- `docs/v2-code-review.md` - **The s316t design review** that produced the target: the token-splitter bug family (three precedence tables + probe-confirmed silent-drop), the seam-state inventory, the E4.1 reachability re-scope. Gap analysis behind the architecture doc.
- `docs/compiler-duplication-review-s386.md` - **USER-asked duplication/inefficiency review (s386, measured by full-corpus call trace)**: v1 is still the PRIMARY expression compiler (88% seam fallback, ExprToCL2 native ~12% — #153 FOLD's metric + chunk 0); ~3.5k lines confirmed dead (pre-E2 text emitters, BlockAnalyzer, W12 remnants — task #303, after #291); compile-time hot spots (DEBUG 4.3M calls, accessor churn, `_flat` ×1.24M → #213).
- `docs/duplicate-implementations-s555.md` - **the sweep for SECOND IMPLEMENTATIONS (the owner, s555; a study by s555v on MAIN-READY-174)**: 55 QUESTIONS the compiler or the runtime answers ("is this place written", "is this a handle", "class ancestors in order", "the number in a string", ...), perl's one answerer for each, every PCL site, and whether the sites AGREE: 17 single, 4 agree, 28 DRIFTED (14 shown by a probe), 6 not compared.  The textual census (`tools/dup-census.pl`) sees only two of the drifted ones.  Its section 5 is THE CHEAP FIVE (umbrella #7810); its last section says what was NOT read (six files, most shims, five question groups).  READ IT BEFORE ADDING A PREDICATE OR A WALKER: a fix that adds a second answerer is sent back to ask the first.  Repeating it: the matrix of every asker against every value kind as a ninth closed-set table.
- `docs/place-lowering-design-s557.md` - **the design of #7072 (s557c, 2027-01-01; NOT BUILT)**: who decides today what kind of lvalue a form is -- 62 askers (40 at compile time, 22 at run time), 52 of them silent on a shape they do not know.  The kind x need matrix with the `place-cross` counts (the disease is at the ALIAS need: 586 of the 925 silent cells).  `Pl::Place::of(NODE)` and `place_form(PLACE, NEED)` with NAMED gaps (`gap => '#N'`: counted, not silent); what stays at run time (one table of heads) and why; the five-line interface to the raw-slot verdict.  SIX STEPS, one consumer at a time, each in two commits ((a) a pure move with emission IDENTICAL, (b) the gaps filled), each with its tasks, its cells and the case a wrong build breaks; step 1 (the argument of a user call) is written as a brief (4a); the guard `Pl/t/place-one-answerer-01.t` (4b).  READ IT BEFORE TEACHING ANY CONSUMER (`p-setf`, `p-list-=`, `%p-aliasing-slice-form`, `_user_arg_lvalue_context`, ...) A NEW SHAPE.
- `docs/raw-slot-verdict-design-s557.md` - **the design study of the cluster `raw-slot-verdict` (s557b, 2027-01-01; task #8980; NOT BUILT)**: what a raw slot is; the SEVEN QUESTIONS the verdict asks of a program and who else answers each (five are answered in two places; Q4, "can the slot hold undef where perl vivifies", is asked of a parameter by nobody); the cluster`s 37 tasks placed on them.  What raw slots buy: 20 - 26 % of scalars are raw; boxed / raw per call 4.1 - 4.7 for arithmetic subs, 1.2 - 2.3 for subs that dereference (ratios on a loaded box).  FIVE designs run on the same tables (`casts2.pl`: 216 cells, main differs in 99); THE RECOMMENDATION: an undefined argument of a DEREFERENCED raw parameter is bound to a fresh box at the call (`:deref t` in `p-raw-params`; 99 -> 10, the same 10 as with everything boxed), `%p-viv-slot` goes, and the second answerers ask one predicate; NOT boxing every dereferenced parameter (48 of 164 `lib` subs would lose their raw parameters).  The five-line contract with #7072`s place function (a raw slot has NO cell).  Where the vivifying marker is wrong (`push @x, @$o`, `local $_ = @$o`, a bare `$o->@*;`: `_deref_is_rvalue` judges a call by its name, not the operand`s position).  READ IT BEFORE TOUCHING A RAW SLOT, `p-raw-params` OR THE DEREF MARKER.
- `docs/ir-spec.md` - **THE TRANSLATOR'S MANUAL for the generated CL** (s277, normative): data model (box/undef-vs-nil/aggregates/refs), coercion + truthiness tables, the *wantarray* context protocol, p-sub calling convention, control flow + non-local exits, OO dispatch (C3, string method names), magic globals, load model, op-family rules. Read this to translate PCL output to another environment; runtime is the reference where the doc is silent.
- `docs/generated-cl-ir-review.md` - **Review of the generated CL as an IR** (s277): the output's structure/vocabularies/shape tables, what to keep, ranked friction list (raw seams, control chars in strings, unstructured regex literals, host-idiom constructors, context-bind noise) with zero-runtime-cost fixes, and the consumer contract for translating to other targets. Supersedes stale `CODEGEN_DESIGN.md` §naming until that file is rewritten.
- `docs/uncaught-errors.md` - which raise of the runtime is a PERL die (`%p-die-error`: one line, trappable, 255) and which an INTERNAL error (`error`: a backtrace, exit 1); the census of all 177 raises (s557y, #1427), what was converted per family, and the measurement for the ruling on the internal half.  Read it before writing an `error` in `cl/`.
- `docs/caller-implementation.md` - **[s543a: line tracking is ON by default -- `caller`, `croak` and a runtime die name perl's file and line; the section "What it costs" holds the measured cost table (bench median +0.8 %, the counting loops +16 %, emitted text +11 %)]** How `caller()` reports the calling frame's **package** (dynamic `*pcl-current-package*` + per-sub caller stack; orig-case carried out-of-band since single-segment pkg names are upcased into CL packages). Cost analysis included.
- `docs/declaration-ordering.md` - Perl vs CL compile/load phases, defvar/defun ordering, local/dynamic scoping
- `docs/wantarray-context.md` - Wantarray/context system (work authorized 2026-05-29; previously deferred)
- `docs/ppi-glob-disambiguation.md` - **RESOLVED (fixed in PPI 1.291)**: PPI used to misread `< expr >` as glob and drop statements; now tokenizes correctly. Regression guard in `Pl/t/misc-fixes-02.t`. See `docs/ppi-upstream-bugs.md`.
- `docs/closure-lexical-scoping.md` - **NEXT TODO**: Why `defvar` breaks closures, plan for `$x__lex__N` renaming
- `docs/todo-features.md` - **Features left to implement** (tiered, with test counts and fix areas)
- `docs/not-supported.md` - **Deliberate non-support** (design decisions: `@_` aliasing, Unicode limits, etc.)
- `docs/not-supported-audit-s555.md` - **The audit of the published list (s555n)**: the 186 entries of `not-supported.md`, one verdict each (139 TRUE, 11 GONE, 7 NARROWER, 13 WIDER, 16 not a program), the first differing output line, the edits applied, the 23 entries nothing cites.  A new entry carries an `Example:` line (one line, the code in double backquotes); `tools/ns-ids.pl --examples` prints them all for the next audit.
- `docs/local-known-differences.md` - **WHERE `local` DIFFERS FROM PERL, BY EXAMPLE (s544, 2026-12-01; the USER decided LISTED, NOT PORTED from it)**: the closed-set table of `tools/closed-set/local.pl` (1,103 combinations of a target and a position; 277 differ, 110 silently) turned into nine causes, each a small program with perl`s and PCL`s output and a count of how often the form occurs in 8,910 CPAN / core files (none, bar one test helper and perl`s own tests): a `local` used as a VALUE (inside `@{[ ]}`, as a glob / special-variable / count / `%ENV` value, in a valued `?:`), three target spellings refused everywhere (`${h{k}}`, a nested paren group, a symbolic aggregate in a list), three run-time details (an element past the end, a slice in a list, a bare `local $0`).  Its "What already works" list is the ordinary uses.  The two forms real code writes are BUGS, not listed: #5796 (two `local`s of one hash chained) and #5797 (`*STDOUT = $fh` does not redirect).  Read it before touching the `local` lowering or filing a `local` task: a rare form in the list is a known difference, not a batch member.  Entry: `docs/not-supported.md` ns-local-rare-forms.
- `docs/v1-implementation-plan.md` - **V1 feature plan** (prioritized, with full implementation details for each item including `local $hash{key}`, bare-if return, string eval, etc.)
- `docs/test-infrastructure.md` - **Test infra notes**: why SBCL startup is slow, `fresh_perl_is` limitations, saved-core optimisation
- `docs/test-skip-registry.md` - **Marking not-supported tests**: declarative skip-registry (`cl/skip-registry.lisp`) instead of editing `perl-tests/*.t`; keyed on description (or test-number for unnamed); stale-detector; failure log + `tools/sweep-diff.pl`; crash/PARTIAL stay as fix targets, never auto-skipped
- `baselines/parse-error-drop-census-s399.tsv` - **The #138 family, counted**: every file whose emitted CL contains a `;; PARSE ERROR:` progn (a statement the compiler could not lower, replaced by nil and execution continuing) — 33 files / 106 drops as of s420 (72/379 at the s399 measurement), with the compiler's own message per file.  Rows leave BY EDIT with their cause, never by re-blessing. A drop is NOT cosmetic: bless.t's is a test row that never runs, in a file the sweep reports as passing. Task #343 has the minimised trigger and says the fix belongs in Option B phase 2, not in the `$end_pars` region in place.
- `docs/tap-assertion-audit.md` - **What the TAP layer can and cannot claim** (#202, s330): the per-function inventory of reachable failure paths, the ten findings (unlike could not fail; eq_hash had never run; cmp_ok manufactured verdicts for `<=>`/`cmp`/`=~`/`!~`), the rule that **a claim that cannot be evaluated reports `not ok` naming the reason and only `plan()` dies**, why TAP descriptions must be Test::More's (they are join keys), and the two deliberate non-changes. Read before touching `cl/pcl-test.lisp`.
- `docs/test-debugging-runbook.md` - **HOW-TO procedure**: the faillog-driven inner loop, the FIX-vs-REGISTER decision tree, the skip-migration steps, baseline re-blessing. Read this before triaging perl-tests failures.
- `docs/xs-artifact-cache.md` - **XS artifact cache + XSLoader::load**: where a shim-built .so lives (`~/.pcl-cache/xs/abi-N/auto/...`), why the key is the pclxs ABI encoded in the PATH, why the compile is at install time, and what would change each decision. Written as decisions-with-alternatives because this is new ground.
- `docs/xs-blessed-ref-referent-bug.md` - **XS OO: DONE end to end (s315, task #115).** The full history of the blocker (s314 diagnosis → pclxs ABI-6 magic group → PCL's `xs-magic-set`/`xs-magic-get` + the `xs-ref-target` referent-identity fix + the 64-arg argv cap removal) with the rules that made it correct. Read the DONE section before touching magic/ref_target; guard `Pl/t/xs-03.t`.
- `docs/xs-abi5-and-destroy.md` - **what pclxs ABI 5 changes here, and what it costs**: nothing is broken (filehandles are the first OPTIONAL vtable capability group, so the pin can stay at abi 4), but DESTROY is now callable and needs no ABI bump — an unimplemented destructor leaks the C side of every T_PTROBJ object, which is bounded in a script and unbounded in a long-lived image. Has the performance section: cache `pclxs_has_destroy` per CLASS or pay a bridge crossing per finalized object.
- `docs/extensions.md` - **Extension loading**: `p-load-extension`, self-loading stubs, standalone binaries, adding new extensions
- `docs/caching.md` - **PCL's caches, exactly (s1262; the module policy as of s540d)**: the saved runtime core, the module cache and its `.deps` CONTENT MANIFEST (every dependency re-hashed, a dependency that resolves to another file counts as a change, #4165's size beside the mtime), the compiled `.fasl` beside it -- since s540d EVERY module is compiled once, a `use lib` / `-I` / `PERL5LIB` / `.` module like an installed one (#4986, the USER's s540 ruling; `PCL_NO_COMPILE_DIRS` is the opt-out), and a module first met inside another module's fasl build gets its fasl in the same run (#4963) --, the script cache, the string-eval cache, the compiled extensions, the settings, Appendix B's measured numbers.  Read before touching `p-cache-valid-p`, `%p-dep-moved-p`, `%p-compile-module-p` or `%p-build-module-fasl`.
- `docs/point4-decisions-s539.md` - **The three USER decisions of the compatibility plan, sized (s539)**: the UTF-8 flag (#1389: the content rule emulated under real perl -- 273 failing rows become 20), `caller` fidelity (#233 + #1361: 458 board rows; tier 1 reads the registers `die` already has), scope-exit `DESTROY` (#2370: the parked Stage 2 reaches none of the board's whole-file losses).  Options and a recommendation each; nothing decided.  Read it before touching `utf8::is_utf8`, `caller` or the destroy design.
- `docs/one-form-design-s553.md` - **The design study of #6760 (s553p, Fable, 2026-12-23): the statements after a file-level `my` are ONE SBCL function.**  Recommends ONE IR form, `p-chain` / `p-chain-next` (a statement list in sibling parts whose meaning is a splice; for SBCL each part is a `lambda` in its own `load-time-value`, so its own component, in place; the emitter's promise about names and assignments is CHECKED at compile time), cut at 25 statements or 600 source characters, and FIRST and separately the comma lowering that writes every operand twice per nesting level (#6883: Moo's generated constructors).  Holds the mechanism from SBCL's source, fourteen options with what ruled each out, twenty hazards each with a program (H20 was found only by the corpus), the measurements (every cliff cell 0.1-1.6 s / 27-69 MB; run cost nothing but 1.14x-1.46x on a raw counter that crosses a cut), who meets it by population, the staging (batch 0 the comma; A the form with no emission change; B the cut behind `PCL_OPT` `split-forms`, first bar the whole sweep at K = 2; C the five devices one at a time), and the EIGHT decisions that are the owner's (section 9).  NO batch of it starts before the owner has decided.
- `docs/scaling-review-s552.md` - **The scaling review (s552, the owner's question; #6588 / #6589 / #6590)**: one instrument (`tools/scaling-probe.pl`) grows ONE axis of a program (N, 2N, 4N). Per phase (PPI, transpile, SBCL text load, compile-file) it measures CPU and peak memory, gives the exponent k, flags k > 1.3 or a cap hit, and samples the stack. A `--population` mode prices each finding over 2,956 real files (corpus, `lib/`, perl's lib, the CPAN-D closures). Part 1 (the parser, s552p) maps 77 source axes with no wrong answer, and ranks five findings by seconds at the largest real file: #6741 the file-lexical promotion is cubic (Perl::Tidy::Formatter's transpile times out; 9 s of B/Deparse.pm's 29 s), #6742 PExpr's reduction loop, #6740 `use constant` x N, #6743 the seven walk-back readers of "what is in effect at this site", #6744 PPI's dead `_continues` line. At p95 the parser's super-linear cost is under 0.1 s; it is a tail. A fix batch's bar is one cell's exponent before and after. Section 4.4 lists the instrument's limits: a literal-started counter measures #6593, real files get no C phase, and nothing is measured past the 120 s cap. Part 2 (s552q, #6589) measures the code generator and what SBCL pays for its output, adding `--split` (cost per pl2cl phase) and `--emit` (the emitted text's shape) to the probe. F1 (#6760): after a file-level `my`, the rest of the file is ONE SBCL function, whose constraint propagation and non-local-exit lifetime analysis grow superlinearly (scripts and test files; modules never build it); the cure measured is C', chunks of 25 statements lifted to top-level functions, 3-8x cheaper, with the closed-block rule and the MIXED raw-lexical rule. F2 (#6762): compile-file keeps the IR of every form with a dynamic-extent value in an eq-table until the file ends, about 5.6 MB per sub, fatal near 1 GB at a module's first use. F3 (#213): the printer is cubic in memory in the output depth. F4 (#6761): the closure gate re-scans nested anonymous subs once per captured name. F5: SBCL's iteration limits only mitigate #6593; the flat alternatives cost run time. F6: the size limits and the cliffs under them. Section 5.3 holds the seven design choices, each with its measured cost: THE CODE GENERATOR`S DESIGN IS DECIDED BY THE OWNER WITH THE REVIEWING SESSION (s552), so no fix batch is written from 5.3 before that. Part 3 (s552s, #6590, section 6; merged s553) grows ONE data axis per program beside perl (phase R, R.live; `tools/scaling-probe.pl --group data,retention --phase R --sprof`) and finds thirteen places where a running program's time or memory grows faster than perl's (#6780-#6791; #6591 and #4523 extended), with no wrong answer on any axis: a failing `\G` scans the rest of the string (#6787), a partial string write copies the whole string (#6780), the pos / `each` side tables (#6786: an ordinary loop dies of heap) and the regex scanner cache (#6791) are never released, `keys` counted builds the list (#6785), and smaller ones. 6.1 is the map of every axis, 6.2 the ranking and the order to fix, 6.5 the FINE list (do not re-measure), 6.6 the instrument's limits, 6.8 why the soak missed the retention class. Read it before a runtime perf or memory batch. Read it before a perf batch on transpile time or memory.  **Part 4 (section 7, s555a): the SAMPLE programs with multiplied input** -- 512 (program, rule) pairs over 300 programs, the input multiplied by rules chosen blind to PCL; four lists (does not finish 7, worse exponent 5, over 20x perl 9, output differs only at a larger size 26 pairs: half of them `ns-integers-unbounded`); it found #8110 (an escaping `.=` builder) and #8114 (a void `map` keeps its values); to be re-run once per fresh kind-2 draw (7.5), not per round.
- `docs/cpan-speed-comparison-s540.md` - **The CPAN board timed under perl and under PCL, file by file (s540a, #4787)**: it is COMPILE, not run -- perl 64.9 s CPU, PCL 2,154 s (33.2x) over the 638 files PCL runs as perl does: 82 % loading (the dist's own modules compiled from text every run 1,412 s, the Test::More layer from source 225 s), 10 % transpile, 8 % run; the ranked list of what should be faster with each lever's measurement (#4961-#4967, #4986), the known levers the board confirms or does not show, and the method (`tools/board-timing.pl`: the board's way of running a file, the phase split by an encapsulating hooks fasl; CPU is NOT load-proof here -- normalised by the TAP-layer compile).  Per-file table `baselines/board-timing-s540.tsv`.  Read it before quoting a CPAN speed number or picking a perf batch.
- `docs/cpan-runtime-comparison-s541.md` - **The CPAN board's RUN PHASE alone, perl vs PCL (s541a, #4791)**: with everything compiled and loaded before the clock, PCL runs the board 4.2x perl (137.7 vs 32.4 s CPU over 659 files); 40.5 s of it is LATE compile (string evals 32.5 s, run-time requires 8.0 s), without it 3.2x; the ranked list of what is slow at run time with each discriminating measurement (the string-eval compile and #2421's policy lever measured, JSON::PP, gensym, fork, run-time requires, failed eval transpiles, the interpolated s///, the long-string search, CLOS constructor compiles; #5061-#5068), s540a's run rows confirmed or refuted, the under-half files read, and the method (`tools/board-timing.pl --run`: PCL's window from the CHECK drain, the text path's own read + compile subtracted and checked against a fasl run; perl's INIT/END clock checked against `perl -c`).  Per-file table `baselines/board-runtime-s541.tsv`.  Read it before quoting a run-time speed number or picking a run-time perf batch.
- `docs/speed-low-hanging-review-s540.md` - **The rest of PCL read for low-hanging speed fruit (s540b, #4788)**: the emitted code's shapes, the runtime's hot helpers, the shims against perl's XS, the compile pipeline, each suspicion measured on a scratch copy; THE LIST of nine filed levers (#4981-#4985, #4988-#4991: `tr///` re-expanding per call is a Data::Dumper program's whole 12x, a literal `use constant` is a call at every use, `$|` makes every print probe a weak table, Digest::MD5 / dclone / base64 / canonpath / strftime in the shims), the refuted ones (the void-position bind, a string-compare plain arm, the detector table's bytes), the "not low-hanging" table with what each waits for (local modules compiled from text every run #4986, the policy, the frame, `caller`, boxes for references), and the older worklists item by item.  Read it before proposing a perf round.
- `docs/speed-review-s509.md` - **Where the remaining speed is, and what is cheap** (s509, the USER's question): start-up re-measured (a warm one-liner is 53 ms, half of it the Perl launcher -- the parked #2422 / #1862 / #2421), thirteen slow bench rows profiled and classified, four run-time levers filed with measurements (#2770 typed string copy: two rows halved by five lines; #2771 `print`; #2772 scalar `grep`; #2773 `unshift`), and what is NOT cheap. Read it before proposing a perf round.
- `docs/ctx-bind-fallback-analysis-s510.md` - **The list-context bind around built-in calls (#2775), ANALYSED and RULED (s510)**: the catch-all `(p-list-ctx …)` on every built-in call in a list slot goes, once the eight context-reading built-ins it was hiding are in `%WANTARRAY_SENSITIVE` (#2801); `join`'s bind stays until #2803. Has the counts (3,012 binds over 318 files; density 11.1 → 7.1 per 100 lines), the trial's gate / sweep / everyday, the four gate rows that change and the exact change for the batch (`s510/s510c-prompt.md`). Read it before touching the funcall context rule in `Pl/ExprToCL.pm`.
- `docs/static-parse-limits-review-s512.md` - **What a STATIC parse of Perl cannot know (s512, the USER's question)**: the seven families of parse facts perl learns by RUNNING code (BEGIN / import / pragmas / filters / keyword plugins / @INC / eval) and how PCL supplies, guesses or misses each; 18 probes; NEW #2871 (a prototype applies ABOVE its definition -- the table is whole-file, perl's is positional), #2872, #2873 (`use autodie` silent), #2874 (`use bigint`); the known discussion (Kegler 2008, PPI, Guacamole, Perlito5) and why the run-time detector (#2610) stays PCL's route.  Read it before promising a parse fact that only running code can produce.
- `docs/detector-measurement-s513d.md` - **The #2610 detector's first measurement (s513d)**: how PCL recognises, at run time, a call site whose parse a BEGIN-time sub install contradicts; 374 distinct sites / 69 names over the four populations, the five shapes with their verdicts (harmless constants, two real families, a registry gap behind the noise), the USER's ruling (a FLAG: announce vs die), the gate's 53 sites in full.  Read it before touching the detector or deciding its default.  **§6 (s514d): PRODUCTION MODE -- the table is emitted in every unit by default, `PCL_DETECT=announce|die|off|log`, the per-population line counts (gate 71 / sweep 17 / everyday 32 / board 63) and what they are (mostly #3143, the import-prototype gap); the DEFAULT was a USER decision: `off` from s514f (2026-10-11) until the import-tag gap closed; **§9 (s516a, 2026-10-13): the default is `announce` AGAIN** -- after #3184 + #3206 + #2879 the recount in log mode reads gate 0 / sweep 0 / everyday 0 / board 23 (18 real Sub::Uplevel `CORE::GLOBAL::caller` sites + 5 harmless Getopt-Long `GetOptions` `(@)` sites, #3261); `PCL_DETECT=off` stays available by name.**
- `docs/tie-aggregates.md` - **`tie` on scalars, arrays, hashes AND (§7, s514d) filehandles**: the empty-shell + side-table design for aggregates, why a handle has no free miss branch and how the one-counter entry test was measured free (a typed sentinel cost fhprint 11 %), the tied-handle method table and what `local *FH` undoes.  Read before touching any tie path or an I/O builtin's entry.
- `docs/review-calendar.md` - the calendar of standing reviews (s553k): trigger kinds (sessions, merges, lines, history, cluster, event), why none reads the clock, how a row is added and marked done, where each threshold comes from.  The guard fails at twice a threshold, strict on main; a late row gets a `grace` with its reason, never a higher threshold.  Read before adding a cadence or when `review-calendar-01.t` fails.
- `docs/task-mechanisms.md` - the CLOSED vocabulary of a task`s `mechanism` field (s553m): 40 mechanisms and 8 non-bug classes, each with what it is, where it lives in the code, the table it is a hole in, examples and what "fix it once" would be; how to choose; the fields a batch writes (`mechanism`, `found_by`, `fixed_by`, `duplicate_of`).  A new slug needs three tasks and the reviewing session.
- `docs/mechanism-clusters-s553.md` - the s553 READING of the clusters (a dated snapshot; the live table is `tools/task-triage.pl --mechanisms`): for the five largest clusters and each one where fixing finds more than it fixes, why that piece keeps producing bugs, what a structural fix would replace, its cost and its proof.  Recommends `place-lowering` first, a glob object + handle record as one design, then `bareword-resolution`; the ordinary silent wrongs are spread over thirteen mechanisms.
- `docs/supported-subset.md` - **The supported subset (s543, the USER`s decision 2026-11-16; a DRAFT until its section 6 is settled)**: the claim (perl`s STDOUT and exit status, or a LOUD failure; a silent wrong inside the subset is first priority), what is IN (the language minus the OUT list, the shipped shims, the pure-Perl core modules the everyday battery exercises, the board dists with their failing rows by cause), what is OUT (XS without a shim, scope-exit DESTROY, the UTF-8 flag until it is built LAST, warnings, format, ...), the five exit criteria (zero IN silent wrongs, a held-out sample, the soak test, no heap exhaustion, the everyday residue all OUT) and the triage rule (`in` / `out` / `tooling` / `decision` per open task; briefs name IN tasks only; board widening and new steering populations pause).  Reason: open silent-wrong tasks 105 on 2026-10-10 and 105 on 2026-11-16 while the board went 14 -> 30 dists.  Read before writing a brief or quoting a production date.
- `docs/rosetta-plan.md` - **The Rosetta plan (s543, the USER 2026-11-24: "prepare a plan for Rosetta; start with that seriously next session").**  The held-out sample of exit criterion 2: 652 perl-validated pure-computation programs by other authors (Rosetta Code, GFDL: no program and no expected output is ever checked in; the corpus, its expectations and the last run live under `~/pcl-agent-scratch/s543/rosetta/`).  Measured 2026-11-24 on MAIN-READY-110: 547 of 652 identical to perl (83.9 %; 73.0 % on 2026-09-20), 105 differ -- 43 SILENT, 28 loud, 12 announced not-supported, 11 dropped / refused, 4 XS, 3 with a notice, 2 timeouts, 2 heap / stack; 18 are outside the subset, 87 are ours.  The plan: a census (two agents, one cause per task, `frequency: ordinary` with the program as evidence, the cause table `baselines/rosetta-causes.tsv`), the instrument (a recipe, a baseline, a history file), fix batches ranked by programs broken, then ONE run of a fresh sample (proposed: the Perl Weekly Challenge solutions; the USER to confirm).  It is also where a `rare` silent wrong gets the evidence that makes it `ordinary`.  **Section 9 (s547a, s548): the third kind -- 136 pure-Perl CPAN distributions` own tests, `CPAN-R: 63 of 136` in its one run; the census (9e), what the next fix briefs take, the confirm-at-the-next-run key for a cause fixed between the run and the merge (9g).**
- `docs/method-review-s550.md` - **The second method review (s550, 2026-12-12): did turning the loop around work, and what does it not reach?**  Measured since the first review: fix batches file 0.28 tasks per task closed (was 0.80), probes next to a fix found 12.5 % of the new tasks (was 42.5 %), ordinary silent wrongs 17 -> 6, no code regression recorded.  A kind converges fast when its failures have a head (Weekly Challenge 81.8 -> 96.8 % in three batches); a second sample of the same population tells little (input scripts: 12 failures); CPAN distributions` own tests do NOT converge to 95 %: 14 % of the sample fails only for LISTED reasons spread over 15 entries, the ceiling is about 85 %.  Blind spots: size (#6154, the heap tasks), the soak test never run, code with non-core dependencies (874 of 1,500 distributions refused).  Its section 7 is the reviewing session`s changes to the way of working, section 8 the owner`s decisions.  Read it before planning a session or choosing the next kind.
- `docs/method-review-s545.md` - **The method review (s545, the USER 2026-12-01: fixing incompatibilities one by one "will never work" -- step back; task #5808).**  Six measured work packages.  What it found: bugs come by KIND OF PROGRAM (Rosetta and the fresh Weekly Challenge sample share no in-scope cause; the sample`s 86 failures are 20 causes and two hold 60); the held-out census is by far the cheapest finder of ordinary bugs (30 unfiled causes in two agent-hours, ROSETTA +79), probing next to a fix finds mostly rare spellings (273 of 643 tasks, 8 of the 45 causes held-out programs hit); the estimate "4.3 % of fresh programs fail for an unseen cause" FAILED its test (15.5 %) because it does not transfer across kinds; of 10 regressions that reached main the round`s companion found 6 and the batches` own bars none; a parse-agreement check against perl`s own parse works at the level of the lexer`s decisions (0 false flags on 626 programs, 19 of 27 known silent mis-parses); flagging "unverified constructs" works only for modules / import lists / regex features and falsely flags 19-50 % of correct programs; no other reimplementation converged one by one, all list their tail.  What it recommends: the main loop is a SAMPLE OF A KIND of real program (draw by a fixed rule, one confined run, census, fix the causes that break two or more, list the rare, check on a fresh draw) -- next kinds: scripts that read input, a random sample of CPAN dists` tests, module synopses, one-liners; run programs the way a user does (first run, cold cache); stop probing around fixes; companion-quick at every code merge; the contract sentence "a difference not listed is a bug".  Its section 9 lists the decisions that are the USER`s.  The work packages` reports and scripts: `~/pcl-agent-scratch/s545/method/wpN/`.
- `docs/where-we-are-s553.md` - **IS THE PROJECT REACHABLE (s553, the owner`s five questions, #6880)**: one page of answers, then the evidence (`tools/where-we-are.pl TABLE --md` prints every table; hand classifications under `baselines/where-we-are-s553/`).  Scripts work (96.5 to 97.5 % of drawn programs; 36 of the 41 failing are listed).  "CPAN" does not, as worded: of 3,249 distributions with a verdict 56.4 % reach XS in their closure and 9.8 % are XS, so CPAN-R (77.8 %) and CPAN-D (52.1 %) describe 28 %.  Found per fixed: 0.42 for ordinary code, 5.31 for rare spellings.  Faster than perl on 31 of 77 bench rows (computing loops); slower on objects, start-up and the first run.  A second target removes no failure and costs the runtime (35 % of the work) again.  The intermediate code still carries Lisp text in 51 to 96 % of programs.  Seven options, a recommendation, EIGHT DECISIONS for the owner (D1 .. D8).  The deciding measurement is the fresh draw CPAN-R2 (s553d).
- `docs/details-plan-s556.md` - **DOES FIXING CONVERGE, IS PCL VIABLE (s556, the owner, #8504: "we find a bug for every one we fix")**: the place where the measured answer is KEPT and updated.  Section 0 says where it stands and gives the short answer; section 1 is THE PLAN (one method per class of bug, with the number that says the class is done; written from the studies, brought to the owner before a batch runs); sections 2 .. 9 are the eight studies #8505 .. #8512 (where the bugs come from by root cause and by finder; the forecast per kind of program, `tools/draw-forecast.pl`; the parser measured against perl's own parse; perl's operator table as a generated matrix; feature interactions; perl's own suite as a worklist; one answerer per question; what "done" means).  The calendar row `details-plan` brings it up every third session.  Read it BEFORE answering "is this converging" from memory, and before proposing a new way of finding bugs (its task lists what has been tried).
- `docs/method-review-s553.md` - **The way of working, reviewed a third time (s553)**: the loop still finds the right work; dependency code comes in LAYERS (found per fixed 1.09 since s550, ordinary 0.40 against 0.09: the census gets a WALK step and a cause is weighed by the closures that load its code); the two steps without a merge slipped again (the fresh draw ten days, the round eleven merges): both become batches with a place, with a counter "merges since the round"; a rule in a brief that guards a resource says what it protects; ONE list of the decisions that wait for the owner (`docs/plan-post-s433.md` section 4); a batch`s merge note carries its agent`s tokens, tool calls and wall time.
- `docs/method-review-s556.md` - **The way of working, reviewed a fourth time (s556)**: the loop finds and closes the ordinary bugs as fast as they come (found per fixed 0.82, ordinary 0.22; 50 ordinary silent wrongs filed and 53 closed in a week), but it has no number that says when to stop -- no CPAN fresh draw came back clean (53 new causes in four draws, one in the script draw), EVERYDAY and Rosetta have not moved for 88 and 35 merges, and the round, the only net under CPAN code (#7740 #7741 #7742), reports fifteen merges late; five of the third review`s seventeen promises were lost, none of them held by a task; slips follow the number of agents (6 at seven, 35 at eleven).  WHAT CHANGES, each line a task (#8450 .. #8459): a sample canary in the merge gate, the round rolls with a priority ticket, `baselines/batch-cost.tsv`, THE ONE LIST rebuilt, three remembered rules become checks, the queue`s waiting measured, the next kind-1 fresh draw (half A behind the author cap), a rare member of a batch says why it is in.  Evidence tables: `baselines/method-review-s556/` (collected by s556w).
- `docs/production-readiness-review-s513.md` - **How long to the end of the bug queue, how long to production (s513, the USER's question, 2026-10-10)**: the queue is a FRONTIER (770 open; 13 closures / 18 filings a day; the number that can reach zero is the silent-wrongs inside a SUPPORTED SUBSET, 105 today, ~2 months); production in three TIERS -- your own scripts NOW with a diff-test gate, pure-Perl CPAN apps 3-5 months (two parked USER rulings hold it: scope-exit DESTROY #2370, caller fidelity #233), XS not on a measurable path; the measured module-load table (Encode / Storable / File::Glob / Digest::MD5 do not load); the recommendation order (Encode shim first).  Read it before quoting a production date.
- `docs/first-run-from-text-design-s510.md` - **The first run of a program (#2702), DESIGN measured with a prototype, nothing built**: today the run that builds a program's compiled file loses a module's load-time output, runs a printing `use` before an earlier BEGIN and imports twice (4 of 13 probe programs match perl; the second run 11 of 13). The design: run that first run from the transpiled TEXT and build the compiled file in the last exit hook, in the same image — every module body exactly once. Has the guards the build needs (same pid, compile phase completed, ordinary exits only), the precondition (#2764's plain-stream loader for the script text), what was decided against (a forked or a fresh builder process) and the bar. Read it before touching `%p-run-script-cached-1`.
- `docs/stable-booleans-design-s516.md` - **perl 5.36+ STABLE BOOLEANS (#3242), DESIGNED, nothing built (s516)**: perl's boolean is the shared `"1"` / `""` string buffer's identity, so PCL's is two interned strings `+p-yes+` / `+p-no+` returned by the ONE `p-bool` helper, `is_bool` = `eq`, plus two `eq` fast arms (truthiness, to-number) that keep the counting idiom in the bench band; the struct and box-flag alternatives are rejected there with reasons; §6 is the bar for the brief that builds it.  Read it before touching `p-bool`, `p-!`, `p-defined` or `builtin::is_bool`.
- `docs/cpan-board-failure-review-s521.md` - **The CPAN board's known failures by CAUSE, with the fix plan (s521, the USER's question, 2026-10-18)**: every blessed row's cause with its task status and a layer / size / blocked-by verdict, the ~98,000 rows the board never RUNS behind its `*PLAN*` / `*FILE*` lines, the stale rows, the six ordered batches (batch 1 = Capture-Tiny's two real mechanisms: `PerlIO::get_layers` missing + the `\Q`-newline regex bug, #3510) and the "NOT IN THE PLAN" cost table of the standing rulings (#233 + #1361 hold 237 rows).  Read it before picking the next board batch or quoting a board number.
- `docs/ppi-fix-at-source-s527.md` - **PPI FIXED AT THE SOURCE, not repaired after the fact (s527, the USER's question, 2026-10-24 evening; RULED)**: 12 token bugs fixed in PPI's own tokenizer in 54 lines (PPI's suite green, its own TODO "(1)-2" fixed, our report 14 -> 33) against 1,313 lines of PCL repair subs and a 0.95 s vs 0.25 s parse entry; upstream measured (101 unmerged bot PRs, our June issues unanswered); the decision = a `pcl` branch on upstream master, vendored as `vendor/PPI`, every fix a two-commit upstream PR, PCL's repairs deleted row by row (brief `s527/s527a-prompt.md`); the remaining token rows with their PPI sites in §6.  Read it before touching any `_repair_*` / `_fix_ppi_*` / `_merge_*` pass or `vendor/PPI`.
- `docs/parser-review-s525.md` - **THE PARSER REVIEWED AGAINST PERL'S OWN FRONT END (s525, the USER's question, 2026-10-24)**: sane as an artifact, not as a structure -- 69 passes in `Parser2::parse` (18 may re-serialize and re-parse the document), 18 scope-walk implementations, 34 term/operator predicates, ~35 PPI repair passes, 46 % of compile time in `PPI::Node::find`; perl's corner cases come from THREE single states (toke.c's `PL_expect`, the keyword classes with one perly.y rule each, pad.c's binding table) that PCL re-derives as unrelated special cases.  Three routes sized: copy the three states into the present shape (Option 1, 12-18 sessions, byte-diff gated), an own toke.c-shaped lexer (Option 2, not first), translate perl's OPTREE through `B` (Option 3: exact by construction, ~43k of 54k lines replaced, 40-60 sessions).  **USER RULED (same day): Option 3 OFF -- an exact perl version at transpile time is unrealistic, and the compiled-code cache would freeze the compile-time environment (perl FOLDS on it).  LIVE RECOMMENDATION (§5 box): Option 1 NOW in one slot per round, CHECKERS FIRST (an inert expect-state checker + the binder in dual-run), then 1a -> 1c -> 1b, 12-18 sessions (task #3694); standing rule: no new scope walk, no new suffix family, no new repair pass once the checker exists.  Read it before touching the pass pipeline, the repairs or the scope machinery.
- `docs/runtime-review-s525.md` - **THE RUNTIME REVIEWED AGAINST PERL'S OWN IMPLEMENTATION (s525r, the USER's question, 2026-10-24)**: sane as an artifact and, with three named exceptions, as a structure -- one coercion path, one value reader (`unbox`) with tie and magic inside it, duplication 0.85 %, growth = perl's surface; 25 op probes vs perl, 20 identical, the 5 divergent all the REPRESENTATION (the ruled IV/UV/NV faces, the missing "was numified" flag: #1040, #3760).  The exceptions: box-or-raw dispatch written per site (~1,000 type tests, 5 `typecase`s), the box has perl's caches but not its flags (the string-vs-number guess has an exact answer in the representation), 12 shape-dispatching macros (`p-setf` 16 arms) = a second lowering layer.  Recommendation R1-R6 (§10): three named repairs + one measured refactor, no restructuring program.  Read it before touching `box-set`, `unbox`, `%p-bitwise-kind-of`, `p-setf` or `p-list-=`.
- `docs/closed-set-reads-s543.md` - **THREE OF PERL'S CLOSED SETS READ AGAINST PCL (s543ad, #5740 point 2, 2026-11-29 / 30; measurement only)**: every named operator of perlfunc (228; 133 run x up to 32 parse shapes), every overload key (`%overload::ops`, 71 x 18 shapes) and every `local` target (71 kinds x 18 positions), each taken from perl's OWN table at run time and run as one bounded program per cell, perl vs PCL (`tools/closed-set/{builtins,overload,local}.pl gen / run / report`, A and B also `static`; re-runnable by anyone, a full run is a bounded `heavy.sh` leg).  4,871 cells reduced to 35 causes on tasks (A 20, B 6, C 9; #5750-#5766 filed).  The closing section "What a ported rule would cover" is the input to Option 1b and #5740's step 2: A -- one operand-extent rule per keyword class makes 51 of 243 finding cells SAME (21 %), the filehandle slot 40, a word as call-or-string 32, and the class table must come from toke.c (the prototype mispredicts 22 names; `results/builtins-static.tsv` IS the table); B -- perl's one "no method found" rule is 227 of 332 (#960 = #1915 = #3880; six runtime sites in PCL), six keys never dispatched; C -- the `local` family is finite: nine causes, 334 cells, the ternary arm (#5512, 118) the one ordinary.  Read it before a brief on the builtin class table, overload dispatch or `local`, and re-run the set a batch touches.
- `docs/method-lookup-eval-s534.md` - **METHOD LOOKUP EVALUATED (s534a, the USER's ask, 2026-11-08; recommendation awaiting the USER)**: own-class calls are 1.2x of perl, INHERITED ones had never been measured -- the four new bench rows read `methinh` 3.98x, `methinh3` 7.85x, `methpoly` 3.74x, `ovlbool` 6.53x, ~85 % of it the by-name `@ISA` re-walk (incl. an unguarded weak-table probe in `%p-isa-symbol`, 11-19 %).  Six prototypes A/B-measured + a 61-case probe matrix: #582's invalidate-on-every-`@ISA`-write design is REJECTED (an `@ISA` is a bare vector, so the mark taxes every array write -- PPI +19 % -- and a missed writer is silent: 12 of 61 cases went stale); VALIDATING a cached resolution (hit and miss, per (class, method), plus the ancestry) by re-reading each passed class's `@ISA` names and `pl-NAME` symbol gives 1.3-1.7x of perl and PPI 4.4x -> 2.75x with no audit (#4523 #4524 #4525).  Read it before touching `p-method-call`, `p-find-overload`, `%pcl-isa-ancestry` or the own-class cache.
- `docs/codegen-review-s526.md` - **[STATUS s541: C1 is DONE -- the statement classifier `Pl/Stmt.pm`, s533a / MAIN-READY-68, `_lower_block_1` is 49 lines now, not the 1,188 described below; C2's first kind `local` is DONE, s533c / MAIN-READY-72; the next C2 kinds and C3-C7 are open.]** **THE CODE GENERATION REVIEWED AGAINST PERL'S OP TREE AND THE IR SPEC (s526c, a Fable fork, the USER's third review, 2026-10-24)**: sane as an artifact and, in its EXPRESSION half and its registry, as a structure (one expression compiler, 95 IR heads; one printer; 24 Kind-A names + one Kind-B pass, `PCL_OPT=none` honest; duplication 3.2 %; the code generation is 6.0 % of compile time -- PPI is 60.5 %); the debt is the STATEMENT lowering, which has the parser's shape: no statement classifier (`_lower_block_1` 1,188 lines of `isa`/`content` shape tests at the point of use), the v1 TEXT seam as the DEFAULT for 1,058 of 20,825 corpus statements (`local` 337, `use` 244, `BEGIN` 147, `no` 133, signatured subs 89, loop-modifier `return` 37, `require` 34 -- 33 v1 `_process_*` stay live, 53 text heads, 160,000 `is_raw` calls per module), the mutable `_let_bound_vars` accumulator (51 uses).  The compiler NAMES 92 % of stores; `p-setf` is one store in thirteen (483 of ~6,200) -- the runtime review's "second lowering layer" is the tail; the representation verdicts are sound and conservative (90 % of lexicals stay boxed; a raw slot drops exactly one perl bit, #3780); context is DYNAMIC where perl's `OPf_WANT` is static (13.3 binds per 100 emitted lines; `p-void-ctx` the most frequent IR head, 8,636).  **RECOMMENDATION ADOPTED (DECIDED ## s526): no separate program -- C1 (a statement classifier, IDENTICAL emission, 2-3 sessions) + C2 (close the text seam one statement kind per session, `local` first) = step 1d of #3694 in the parser slot; C3 (facts on binding ids) rides on the 1c ports; C4 (the void-position bind as a Kind-A gate, measure first), C5 (#75's constructor macros, with the next generation bump), C6/C7 fillers.**  Read it before touching `_lower_block_1`, the seam (`Pl::CLForm::raw`, `fallback_parser`), VarAnnotator's verdicts or `p-setf`'s arms.
- `docs/everyday-battery.md` - **THE NUMBER THE PROJECT STEERS BY** (#2099, s495): `tools/everyday-smoke.pl` + the checked-in `everyday/` corpus — "N of M ordinary programs identical to perl", with a blessed per-program baseline (`baselines/everyday-baseline.tsv`, rows leave BY EDIT) and a batch-by-batch history (`baselines/everyday-history.tsv`). Read it before quoting the number: it is a steering number, never a compatibility percentage. `--corpus DIR --baseline FILE` measures another population (Rosetta, #2104) with the same tool.
- `docs/soak-test.md` - **THE SOAK TEST (s551b, #2945; exit criterion 3 of `docs/supported-subset.md`)**: `tools/soak.pl PROG.pl [--perl] --minutes N --sample S` runs one program for N minutes under PCL (or real perl) in its own capped systemd scope and samples it from OUTSIDE through `/proc` -- RSS, peak, descriptors, threads, CPU, the program's progress counter (`SOAK <n>` on STDERR), and PCL's collections from SBCL's `GENCGC_VERBOSE` line (count, and the heap after collection + the nursery, read at its FLOOR -- an older generation's collection -- as the leak signal; GC pauses are #6520) -- with SIGHUP at `--hup-at`, SIGTERM at the deadline, an early death reported as a result, and a summary `SOAK:` line (slopes over the second half).  The corpus `tools/soak/` (logproc: a rotated log followed `tail -F` style; server: one request per loopback connection; objchurn: blessed objects with handles and DESTROY, a Moo mode) has perl twins, feeders under real perl and RESULT lines identical to perl for a fixed count.  The first run's hours, the memory-pressure and descriptor readings, the PROPOSED pass criterion (five points; "pass with a listed limit") and the per-program verdict (logproc PASS; the server FAIL by #6521 -- the pace -- and #6523 -- garbage the collector does not reach in time, a heap exhaustion at 3,000 connections a second; objchurn PASS WITH A LISTED LIMIT) are in the doc; rows in `baselines/soak-baseline.tsv`, edited by hand.  Read it before quoting criterion 3, before a long-running-program claim, or before touching descriptor collection, `Symbol::gensym` / stash deletes, the socket stream cache, the handle-name tables or SBCL's collection policy.

- `docs/interp-scan.md` - **`Pl::InterpScan`, the ONE scanner of variable references inside strings and patterns (#237)**: its event contract and its consumers (the regex-pattern interpolator, StringInterpolation). STANDING RULE: interpolation scanning happens in `Pl/InterpScan.pm` or not at all -- no new scanner, no per-site fix. Read it before touching anything that looks for `$x` / `@x` / `${...}` inside a quoted string or a regex.
- `docs/interp-readers-design-s557.md` - **the design of #8536 (s557g, 2027-01-01; steps 0 and 1 in flight as s557m)**: every place that reads the text of a string, here-doc, pattern, replacement or `tr` list -- 69 readers, 15 through `Pl::InterpScan` alone, 54 with rules of their own (46 compile time, 8 run time), by question and with what each does with text it does not know.  Eleven shapes that differ from perl; the ordinary silent ones (#9080 #9085) sit in the rename (`Parser2::_interp_fixer`), which reads code as text.  `TokenUtils::interp_uses` (names WITH places, shared by binder and rename), the steps, step 1 far enough for a brief, the guard `Pl/t/interp-one-reader-01.t`.  READ IT BEFORE ADDING AN ARM TO `_interp_fixer` or a regex that looks for a sigil in literal text.
- `docs/var-handling-review-s379.md` - **The variable-handling design review (s379, the USER's ask)**: hoisting, declarations, renaming; 51 % of Parser2.pm is variable identity; directions A (bind-once symbol table -- became `Pl/Binder.pm`), B (one scanner = InterpScan), C (one promotion engine), D (defglobal). STANDING RULES: no new scanner fix, no new suffix family, no new scope walk. Read it before touching a rename / promotion / capture pass.
- `docs/b1-operand-grammar-s416.md` - **Stacked filetests (`-f -d $x`), designed from measurement (s416)**: one predicate (`_is_print_term_start`: a `-X` operator starts a term), the print-argument leg, the `_`-chain lowering (naive nesting is a SILENT WRONG). Read with `docs/option-b-phase2-plan.md` before touching filetest operands.
- `docs/shipped-modules.md` - **How `use Module` is resolved**: the search order, the module-override architecture (`lib/` shims: which module is replaced and why, per module), and the FACTS OVERLAYS (`lib/PCL/Facts/…`: forward declarations for facts a static parse cannot see). Read it before adding or changing a shim, and for rule 9a.  **The import-directive fact (s539a, #4881, ruled s541):** a sub declared `:pcl_import_directive` in a shim or overlay (`sub use_ok ($;@) :pcl_import_directive;`) makes its call, as a statement directly in a `BEGIN` body with a literal module name first, read as `use MODULE LIST` FOR THE PARSE FACTS ONLY; outside `BEGIN`, nested in an `if`, or with a computed name it has no effect; the parser keys on the marker, never on a name.
- `docs/failure-cause-classes.md` - **How a failing row's CAUSE is classified** (ruled s486a; the rule lives in `tools/lib/PCLCauses.pm`): the classes, and "The grammar" of the leading cause marker on a CPAN-board row (`#N`, `NS:<id>`, `PERL-SKIP`, `PERL-FAILS`, `UNREDUCED #N`, `HARNESS #N`, `AFTER-ABORT <key>`). Since s550d (#6371) `tools/run-dist-t.pl` loads a board file with `pcl::p-load-with-recovery`, as the sweep and the companion do: a file whose load aborts a form gets ONE `*ABORT*` row and never reads PASS, and a row that fails only because of the abort is caused `AFTER-ABORT <key>`; the recovery lines are read by ONE reader, `tools/lib/PCLRecovery.pm`. Read it before editing a cause column in any baseline.
- `docs/where-the-time-goes.md` - **A plain-language tour of PCL performance (2026-07-02)**: where a run's time goes and why; the source of the "speed wins over readable output" priority decision.
- `docs/faster-codegen-suggestions.md` - **Generating faster CL, measured variants per construct**: for each hot construct the CL emitted today, an alternative shape computing the identical result, and the measured difference. The perf worklist for Target A (absolute speed).
- `docs/boxed-aggregates-design-s455.md` - **Boxed aggregates → raw element storage (s455d; ALL PHASES SHIPPED)**: array / hash elements are stored RAW by default; `PCL_RAW_ELEMS=0` is the all-boxed A/B world. Read it before touching element access, aliasing of elements, or `p-aref` / `p-gethash` and their setters.
- `docs/sweep-bug-catalog.md` - **The perl-tests sweep's failures by cause -- a session 201-231 snapshot**: its row numbers are stale; its first section says where the causes live now (the baselines' cause columns). History; read only for the cause analysis of an old row.
- `docs/xs-shim-design.md` - **The XS bridge design** (libperlshim + host vtable; built as the separate public repo `~/pclxs`): how CPAN XS / C extensions run on PCL. Parked with pclxs (the three `Pl/t/xs-0N.t` files are `skip_all`).
- `docs/MOO_MOOSE_DESIGN.md` - **Moo / Moose support plan** (older): how the frameworks' metaprogramming maps onto PCL. Current state of Moo is `docs/moo-status.md`.
- `docs/js-target-plan.md` - **A JavaScript target for the PCL IR, the plan (s453)**: parked -- do not start unasked (speed and correctness first; task #622).
- `docs/c-target-notes.md` - **A C backend for the IR -- notes, not a plan**: reviewed NO (DECIDED §s481, its §8); perl stays the ORACLE and is never a runtime dependency.

## Dependencies

- Perl 5.20+
- SBCL 2.5.2+ (the full suite has passed on 2.5.2 — the prior dev env until
  2026-05-31 — and on 2.6.0, the current one; the runtime uses some
  SBCL-internal symbols, so the supported floor is whatever the suite is
  actually validated against, not a guessed range).  **The floor is TESTED, not
  assumed (s523c, #3528):** `tools/t/sbcl-floor.t` runs the pack rows under a
  second SBCL named by `PCL_SBCL_FLOOR` (skips without; its header says how to
  install 2.5.2 beside 2.6.0), and the container leg
  `PCL_CONTAINER_BASE=ubuntu:22.04 SBCL_VERSION=2.5.2 prove tools/t/install-container.t`
  is the install-matrix shape.  **Run `tools/t/sbcl-floor.t` on a `git archive HEAD` extraction, or ALONE** (#5006, s540c): building a core for one SBCL deletes the other SBCL's core of the same tree, so a gate running beside the floor leg in one tree loses its core mid-run.  2.5.2 has no `move-double-float-arg` VOP, so an
  unbounded inline `truncate` of a double (the old `p-int` double arm) does not
  compile there -- `p-int` open-codes the fixnum range and sends a wider double
  to the notinline `%p-int-wide`.
- PPI: VENDORED since s527a (MAIN-READY-48, 2026-10-25; USER decision 2026-10-24,
  DECIDED ## s527, `docs/ppi-fix-at-source-s527.md`): `vendor/PPI/lib` is PCL's
  `pcl` branch of upstream PPI master plus its fix commits (`vendor/PPI/UPSTREAM`
  names the upstream sha, the branch sha and every carried fix), loaded ONLY
  through the one loader `Pl::VendorPPI` (`use Pl::VendorPPI;`, never `use PPI;`
  -- a PPI loaded from elsewhere first is a die, not a silent mix).
  **Every PCL document is built with `keep_line_endings`** (s539c, ppi-upstream-bugs 65,
  `Pl::Parser::_ppi_new`): PPI's default rewrite of CR LF / lone CR to LF would lose a CR
  inside a string; PCL then applies perl's own rule per unit -- a source FILE reads
  CR LF as LF before `__DATA__` and keeps a lone CR (`_file_line_endings`), an EVAL STRING
  keeps every CR in a literal and reads only here-doc bodies' line ends as LF
  (`_eval_heredoc_line_endings`); ir-spec 3.2g2.
  `PCL_SYSTEM_PPI=1` uses the installed PPI on purpose (the registry canary's
  "did upstream catch up" run, A/Bs).  PPI's non-core deps must be installed:
  Clone, Params::Util, Task::Weaken, Safe::Isa -- THE ONE LIST is
  `PCLVendor::ppi_deps()` (#3924), checked by `Pl/t/core-deps-01.t`.  YAML::PP is
  not a dependency since s527b: PCL's PPI loads it only to read
  `PPI_CUSTOM_FEATURE_INCLUDES` (group YAML, `46ba7e81`); upstream master's hard
  `use YAML::PP` was found by the first red CI run of MAIN-READY-48.  Never edit `vendor/PPI/lib` by
  hand: `tools/vendor-ppi <clone> pcl` refreshes it and the stamp
  (`Pl/t/vendor-ppi-01.t` checks the tree id; run the canary at every refresh);
  the branch's PUBLIC home is the fork `https://github.com/Percolisp/PPI` (branch `pcl`, created and first pushed s532, 2026-11-02, `a376a6d8`; `gh` is logged in as Percolisp on this box), mirrored by the bare repo `~/pcl-agent-scratch/ppi/PPI.git` (remote `fork`, HTTPS) -- **who pushes:** a batch that carries a PPI fix (an agent; the dedicated PPI batches ended with s543i, `docs/ppi-fix-at-source-s527.md` section 11) fast-forwards the BARE MIRROR at MERGE-READY and nothing else (COMMON.md: an agent never pushes to GitHub); the REVIEWING SESSION pushes the fork after the batch's merge and refreshes upstream pull request #459 (`gh api -X PATCH`)
  (branches `master` = upstream, `pcl`) -- the fork exists since s532 (2026-11-02): `https://github.com/Percolisp/PPI`, branch `pcl`.
  A PPI bug is FIXED on that branch in PPI's two-commit PR shape (the failing
  rows first as TODO, then the fix; PPI's own suite green after every commit;
  perl 5.8 code), the registry row gets `fixed_in => 'pcl'`, and PCL's repair
  for it is DELETED -- a repair in `Pl/` is only for a bug whose fix is not on
  the branch yet.
- Moo (OO framework)
- Test::More (core)
- **Nothing else that is not core perl** (s440): `Data::Dump` was a non-core
  import in three `Pl/*.pm` files and 20 gate tests and broke the first CI run
  ("Can't locate Data/Dump.pm" in the installed `pl2cl`).  Diagnostics use
  core `Data::Dumper` (`Pl::PExpr::_dd`, `Pl/t/PCLDump.pm`); the two gate rows
  whose transpile SUBJECT is the CPAN module skip when it is not installed.
  Before adding a `use`, check `Module::CoreList::is_core` -- CI is a stock
  machine with exactly PPI's four deps (Clone Params::Util Task::Weaken Safe::Isa --
  `PCLVendor::ppi_deps()`), Moo, Data::Dump + Try::Tiny (fixtures); PPI itself is vendored and
  CI checks that the vendored lib loads.

