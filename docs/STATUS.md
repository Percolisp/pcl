# PCL status: what runs, what does not

This page gives the measured state of PCL's compatibility with perl. Every
number on it comes from a command you can run yourself (the last column of
each table), and nothing is estimated.

**The contract:** a difference from perl that
[`not-supported.md`](not-supported.md) does not list is a bug.

**Each number carries its own date.** The regression suite, the extracted
perl tests, the CPAN board and the untranslatable-statement count were
measured on 2026-10-17; the run of perl's full `t/` tree is from
2026-09-18 (the full `t/` figures are refreshed at each release); the
failure causes were re-counted on 2026-10-01 against that day's sweep and
the blessed baselines of the other populations. The speed numbers are in
[`faster-codegen-suggestions.md`](faster-codegen-suggestions.md).

**Contents:** [what runs](#what-runs) · [what deliberately does not](#what-deliberately-does-not-work) · [known sharp edges](#known-sharp-edges) · [speed](#speed) · [XS](#xs)

## What runs

| measurement | result | how to reproduce |
|---|---|---|
| PCL's own regression suite (`Pl/t/`) | **394 files, 14,359 assertions, all passing** (2026-12-24; PCL parses with its own vendored PPI, `vendor/PPI`: upstream master plus PCL's fix commits on the branch `pcl`, which fix 78 catalogued mis-lexes at the source -- the latest (s546b, found by the input-scripts sample): a `/` first after an opening `[` starts a match (`[ /b/g ]`), where it was read as a divide; before it (s543x): after `sort $by` the list's first token is read as a term, as after `print $fh` (`sort $by -1, 0`); before it (s543w, found by the Rosetta corpus): a word list written as a glob, `use List::Util <max sum>` and `[< 4 5 >]`, read as a less-than, and an anonymous hash after `not` / `!` read as a block; docs/ppi-fix-at-source-s527.md section 11). Three of the files test the [XS bridge](#xs) and are parked (`plan skip_all`) while that project is being reworked; `PCL_XS_TESTS=1` runs them | `tools/prove-core` (or `prove -j8 Pl/t/`) |
| perl's own tests, extracted (`perl-tests/`: 108 files from perl 5.40's `t/op`, `t/base` and others) | **18,862 assertions pass** (2026-12-27; 18,856 on 2026-12-26: five more with `caller` in a BEGIN block and a warning in a string eval naming perl's file and line; 2026-12-07: two more with `+() = LIST` yielding nothing in list context, as perl's list assignment does; 2026-12-01: five more with `length` under `use bytes` and the eval site`s features; before that three `bop.t` rows gained with the one overload dispatcher -- a string-overloaded operand makes `|` die "no method found" as perl does; 2026-11-29: five rows gained with the runtime and shim singles -- `sprintf.t`'s rows on a negative zero and on `%#g`, three planned `sprintf2.t` rows now produced; 2026-11-28: twelve rows gained with the Unicode batch -- `split.t`'s rows on white space above ASCII run, three `tr.t` rows on named characters pass; before it: two `sort.t` rows gained with the overloading batch, one `flip.t` row given up -- a warning PCL printed always is gone, and the row that tested for it under `use warnings` joins the unimplemented-warnings family; 2026-11-22: local.t gains a row, `local %ENV = %ENV` now copies the environment into the localized one; 2026-11-21 it read 18,807: one row left -- a test perl itself marks as expected to fail had passed only because of a PCL bug in `local $ENV{...}`, now fixed; 2026-11-16 it read 18,808: line numbers are recorded by default, so caller.t gains four rows -- the line `caller` reports is the call site, after a `# line` directive -- and method.t one, a runtime error now says where it happened; 2026-11-13 it read 18,803: caller.t gains five rows with the new sub-call frame, ref.t gains two rows now that `DESTROY` runs at program exit, and tr.t one -- a `tr` that only counts no longer turns a reference into its string; 2026-11-10 it read 18,795: each.t gains two rows -- a file-level `my $a` / `my $b` keeps its value across a later `package` section; before that, 2026-11-08: bop.t gains nine rows -- an assignment to a tied scalar is the variable itself, so reading its value FETCHes again as perl does; before that, magic.t gains a row -- a piped open whose program cannot be executed fails in the parent; scalar.t gains three rows and eval.t one -- a file lexical declared inside an expression is no longer cut off at a `package NAME { }` section; before that, bless.t and qr.t gain a row -- a FIRST bless of an array or code referent is seen through a copy taken before it; readline.t gains two rows, method.t and pos.t one each -- `defined *{NAME}` no longer claims every glob exists, `$AUTOLOAD` is set in the AUTOLOAD sub's own package, a paren-less `substr` in a `foreach` list is aliased; before that, 2026-11-01: pack/unpack `U` templates are character mode, +15 in pack.t, -2 in length.t; before that, 2026-10-24: a shift's left operand is read as a UV, so bop.t's two negative-shift rows pass; the stash-delete row is back: `delete $Pkg::{x}` now removes the symbol from the package's view). 60 files pass completely; 98 run to the end, 10 stop part-way, and all 108 compile. | `perl tools/sweep-perl-tests.pl --jobs 8` |
| perl's full `t/` tree, run in place (528 files, perl 5.40.3) | **182 files identical to perl** (2026-12-27, the round run on main 33a26b53f; 151 at the round of 2026-12-26, 145 at the round of 2026-12-24, 135 at the round of 2026-12-13: the rise is the method-resolution-order files and rows the fix batches recorded). 57 differ for a registered, explained reason (probes of perl's internals, threads, taint and so on; listed in `baselines/perl-suite-expected.tsv`); 234 differ and are the bug queue (the full run: 183 / 57 / 238); 6 do not compile; 10 time out in the full run; 31 produce no test output; 14 are not run in the `--quick` form (12 too slow, 2 quarantined); 1 is a harness fixture.  Eleven files moved against the recorded rows and were recorded by hand, each with its cause: three Unicode case-mapping files now produce all their 23,886 rows (1,861 of them fail, a listed limit of case folding), one regex file that used to time out now ends, and one row is lost on purpose to a listed refusal (`__SUB__` without its feature).  The full run, slow files included, on the same main: 146 identical, 93 registered, 238 queue, 10 time out.  The round of 2026-12-13 on main 5b51d05b read 135 identical, 104 registered, 232 queue; its full run 136 / 104 / 235.  2026-12-01 on main ed478822 it read 134 identical, 104 registered, 233 queue: against the recorded failing rows 49 passed and 4 newly failed, each with its cause -- of the 49, 40 are one file that splits on white space above ASCII (PCL's `\s` is Unicode white space since 2026-11-28), 4 are string evals whose text uses a very large code point as its quote delimiter, 1 is a `@` before a fullwidth digit in a string eval (a literal `@`, as in perl), 2 are `use 5.39.0` importing perl's builtin functions, 1 is an in-place edit test that now unpacks its own test table (a `my (...)` group nested in a list assignment), and 1 is `&CORE::chmod()` with no arguments; of the 4, 3 are a regression of 2026-11-28 (a string eval of a byte string with characters above ASCII decodes it as UTF-8 under `use v5.16` or later and inside a `no utf8` block, where perl keeps the bytes; filed), and 1 is a test the file never reaches that a log limit now shows.  No file meets the new "no method found" death of an overloaded operator where perl does not.  The full run, slow files included, on the same main the same day: 135 identical, 104 registered, 236 queue, 11 time out, 8 do not compile, 2 quarantined; against the recorded failing rows none newly pass and none newly fail, and the five slow regex files that read perl's shared table of regex tests pass one more of its tests each (a `[[:cntrl:]]` class under `/u` now holds the C1 control characters).  2026-11-28 on main e7ba7cf6 it read 132 identical, 102 registered, 236 queue: against the recorded failing rows 80 passed and 84 newly failed, each with its cause -- 78 of the 80 are in one regex file whose alphabetic assertions (`(*pla:...)` and their kin) are now translated (2026-11-28), and two read a filehandle named through a glob or chosen by a symbolic `select` correctly since the filehandle batch of 2026-11-27; of the 84, 83 are one file that now stops at its 58th test, a regression of that filehandle batch (reading a line through a tied variable whose value is a filehandle dies; filed -- before, it read nothing, and the file stopped later at a refused smart match), and one is a row that had passed only because PCL printed a flip-flop warning always (the warning is gone, and the row joins the unimplemented-warnings family, as in the extracted tests above).  One class file now runs to its end (its differing rows are registered), and one recorded difference of a registered file is gone (`\G` inside a group anchors where it stands).  The full run, slow files included, on the same main the next day (2026-11-29): 133 identical, 104 registered, 238 queue, 11 time out, 8 do not compile, 2 quarantined; against the recorded failing rows none newly pass and none newly fail, and the six slow regex files that read perl's shared table of regex tests pass six more of its tests each (`\K`, `\G` inside a group, `\b{wb}` and `\g{-N}` are translated since 2026-11-28).  2026-11-23 on main 4a0fd0ec it read 130 identical, 103 registered, 237 queue: 4 recorded failing rows passed and 7 newly failed -- the four were fixed by the batch of 2026-11-21 that corrected seven silent wrong results of ordinary code (among them `local` on environment variables); of the seven, one is a regression of 2026-11-22 (a string eval that switches package and defines an anonymous sub with a prototype attribute dies; filed), and six had passed only by accident: a test statement that perl refuses to compile runs in PCL, and since a fix of 2026-11-22 it does what it says and leaves a package variable aliased for the later tests; one recorded difference of a registered file is gone (a list slice as a sub's value).  The full run, slow files included, on main 26d0dac4 the next day (2026-11-24): 131 identical, 104 registered, 240 queue, 11 time out, 8 do not compile, 2 quarantined; against the recorded failing rows one more passes and none newly fail -- the regression above is fixed there for string evals (the same statement directly in a file still fails to compile), and twelve rows of the regex file pass because `${1}` written in code now reads the first capture group.  On 2026-11-21 (main 64353611) it read 128 identical, 103 registered, 239 queue: 7 recorded failing rows passed and none newly failed -- five because a runtime error now names the file and line where it happened and `caller` reports the line of the call, two because a `tr` with backslash-escaped characters is now read as perl reads it; one recorded difference of a registered file is gone for the first reason.  On 2026-11-16 (main cc36604b) it read 127 identical, 104 registered, 240 queue: 132 recorded failing rows passed and 78 newly failed -- 71 of those are the same files' rows moving (two files run further than before, one file's deferred feature passes different rows), 2 are a glob that a symbolic `select` / `open` does not create, and 7 are a regression of 2026-11-13 (re-opening a closed directory handle in the same variable dies), all with their causes.  On 2026-09-18 it read 107 identical, 105 registered, 258 queue, 9 not compiling | `tools/run-perl-suite.pl --all --quick --jobs 4` |
| pure-Perl CPAN distributions: 31 of them, 967 test files (Moo joined 2026-12-12; Template-Toolkit joined 2026-10-31; three joined 2026-10-25: YAML-PP, Pod-Simple, Log-Log4perl; six joined 2026-10-24: TimeDate, HTTP-Date, URI, HTTP-Message, YAML-Tiny, Data-Dumper; IO-Compress joined 2026-10-18; five joined 2026-10-11: Text-CSV, Getopt-Long, JSON-PP, HTTP-Tiny, Path-Tiny) | **745 files pass, 137 partly pass, 18 fail, 67 skip (perl skips them too); 112,321 assertions ok, 1,120 not ok** (2026-12-27, the round run on main 33a26b53f; the fall of 969 assertions is one file, Algorithm-Diff `oo.t`, fixed on main since; at the round of 2026-12-26: 745 / 138 / 17 / 67 and 113,285 / 1,120, on main 0862bb6c9; at the round of 2026-12-24: 701 / 183 / 20 / 63 and 94,361 / 1,182, the round run on main a73a4de95.  The fall from the last round has ONE cause: IO-Compress went from 47 passing files to 3, 19,857 assertions to 937, because the shipped zlib shim answered version 2.212 where the distribution asks for 2.214 -- fixed on 2026-12-24 after the run, and a run of its 93 files on the fixed main reads 47 passing again.  The other 30 distributions rose: 686 -> 698 files pass, 1,072 -> 1,012 assertions not ok.  The round of 2026-12-13 on main 5b51d05b read 733 / 150 / 17 / 67, 113,199 ok and 1,181 not ok: the same file verdicts as the day before; the assertion totals moved because the IO-Compress files with a known run-to-run heap limit ran in full this time.  Since 2026-12-12 the board now runs on past a test file's first uncaught error, as the other measurement runners do, and a file that hit such an error never counts as passing -- 35 files carry that mark; the rise in partly-passing files is visibility, not a change in PCL, and the ok total is lower only because one IO-Compress file with a known run-to-run heap limit read 1 row instead of 1,005 this time.  Before that change, the round run on main 11dd608f read 726 / 142 / 32 / 67, 111,042 ok and 1,142 not ok, every file also re-run under real perl.  Moo`s own suite alone: 49 files pass, 14 partly, 8 fail of 71; 712 assertions ok and 34 not ok of the 841 perl runs.  The 30 older distributions alone read 677 / 128 / 24 / 67 of 896.  Against the recorded causes one file lost rows: Try-Tiny `finally.t` runs 16 of its 30 assertions, because the board runs the distribution`s own Try::Tiny, whose `finally` is a scope guard`s DESTROY, and the garbage collector now reclaims those guards before exit (listed; PCL`s own Try::Tiny runs every `finally` in place).  2026-12-06 on main c9679184 it read 675 / 130 / 24 / 67 of 896, 109,326 ok and 1,119 not ok; the four files that need more memory than the default were counted by runs alone.  Against the recorded causes nothing newly fails; one HTTP-Message assertion now passes (`is_deeply` on a nested list), and the Data-Dumper, JSON-PP and Text-CSV gains under `use bytes` were already counted by the batch that made them.  No test file of the board meets the "no method found" death of an overloaded operator where perl does not.  2026-12-01 on main ed478822 it read 673 / 132 / 24 / 67, 109,297 ok and 1,148 not ok, six files that timed out on the loaded box and the four files that need more memory than the default counted by runs alone; against the recorded causes nothing newly failed and nothing newly passed: every change since the round before was already counted by the batch that made it -- one Role-Tiny file passes all its tests (an overloaded operator with no handler for it now dies where perl dies, and the file checks that it does), the Text-CSV files on UTF-8 run all their tests, and six JSON-PP assertions on incremental parsing under `use bytes` are counted under that documented reason.  No test file of the board meets the new "no method found" death of an overloaded operator where perl does not.  2026-11-28 on main e7ba7cf6 it read 672 / 133 / 24 / 67, 109,289 ok and 1,138 not ok, thirteen files that timed out on the loaded box counted by runs alone; against the recorded causes: 16 Text-CSV assertions about text written through an encoding layer now pass (a fix of 2026-11-22 that nobody had measured on the board yet), and the HTTP-Message file that needs more memory than the default runs none of its 9 tests this time -- whether it gets through 5 of them differs from one build of PCL to the next, in both directions, so it is recorded under its memory cause and not as a regression.  Already counted by the batches that made them: 22 Pod-Simple, 5 URI and 1 Data-Dump assertions pass since 2026-11-27, because a sub's regex captures are now restored when it returns.  The assertion total is 1,969 below the last round because three of the four IO-Compress files that need more memory than the default stopped after their first row this time (2,008 assertions).  2026-11-23 on main 4a0fd0ec it read 670 / 136 / 23 / 67, 111,258 ok and 1,188 not ok: one IO-Compress file ran all 52 of its tests (an array compared as a string is its element count), one Pod-Simple file passed all 13 (a file written through a handle held inside a dropped object is flushed in time), and the HTTP-Message file ran 5 of its 9 tests again; the assertion total was 2,067 above the round before, mostly because three of the four IO-Compress files that need more memory than the default compiled that time.  2026-11-21 on main 64353611 it read 668 / 137 / 24 / 67, 109,191 ok and 1,190 not ok: 2 failing rows passed and left the record (two Template-Toolkit templates with Windows line endings: the parser now keeps a source's CR LF), the 8 failing rows of one Pod-Simple file were counted under their documented reason (a file written through a handle that goes away with the object holding it, and read back at once, is short), and one IO-Compress file showed a second face: a zip entry name written under `use bytes` gets a wrong length, and whether the archive can still be read back depends on the timestamp, so that run stopped at its 22nd test -- both faces are recorded; the assertion total was 523 below the round before because the four IO-Compress files that need more memory than the default lost 1,004 assertions between them (three stopped after their first row that time, one ran all 1,008), while another IO-Compress file ran all 919 of its assertions for the first time in a round.  2026-11-16 on main cc36604b it read 661 / 144 / 24 / 67, 109,714 ok and 1,225 not ok, three files that timed out on the loaded box counted by runs alone: 44 failing rows passed and left the record; five rows were new and one changed shape, each with its cause -- three are rows perl fails too (a module's own to-do tests, now answered as perl answers them), one a file that stops early on an array compared as a string, one a name compared under `use bytes`, and one file that runs out of memory before its first test; the assertion total was 83 below the round before because one IO-Compress file, which needs more memory than the default, stopped after its first row.  2026-11-12 on main 7284c977 it read 641 / 161 / 27 / 67, 109,797 ok and 1,740 not ok.  2026-11-08 on main fcfcb5d3 it read 628 / 161 / 40 / 67, 101,388 ok and 1,525 not ok, on a loaded box where ten IO-Compress files timed out; 2026-11-02 on main b31345ca it read 596 / 193 / 40 / 67, 105,501 ok and 1,867 not ok -- of the failing rows 1,064 PCL bugs, 790 ruled out (not supported), 6 perl fails too; 31,314 assertions never reached behind 78 whole-file rows; 2026-11-01 on ade297e7 it read 558 / 205 / 66 / 67, 80,956 ok: the board now runs every test file under real perl as well, so a file perl skips too is SKIP instead of FAIL (one of the 66 is a timeout on a loaded box; the file passes alone), and each failing row is counted by its cause -- PCL bug, ruled out, or perl's own; the grammar of the cause column is [`failure-cause-classes.md`](failure-cause-classes.md).  Earlier, 2026-10-31, the s530b tree: 550 pass, 208 partly pass, 138 fail and 80,702 ok, when the 138 still counted the files perl skips too.  On the s530b tree: Template-Toolkit joins with all 121 of its test files running -- 57 / 44 / 20 and 2,081 ok -- once three fixes let its template parser load and its keywords lex; every failing row blessed with its cause, the largest one method-name parse bug (#4083, 314 rows).  Earlier on 2026-10-31, the widened board on the s526w2 tree: the 26 older distributions read the s526w1 board exactly, the three new ones 118 / 35 / 40 with 8,780 ok -- Template-Toolkit was censused too and joined later the same day.  On 2026-10-24 the board on the s526w1 tree: the 20 older distributions read the round-4 board's 277 / 107 / 65 and 66,729 exactly, the six new ones 85 / 29 / 19 with 2,747 ok, every failing row blessed with its cause.  On 2026-10-20 the round-3 board: the sigil-exact capture promoter let Text-CSV's 20 test files run for the first time -- 25,119 of the new assertions are its 55_combi.t alone -- and Path-Tiny, Mojo-DOM58 and IO-Compress gained files; the 908 new not-ok rows of Scalar-List-Utils exotic_names.t are one shim gap, set_subname.  On 2026-10-18 the round-2 board read 232 / 128 / 89 and 28,489 ok; on 2026-10-17 the 19-distribution board read 180 / 104 / 72 and 8,909 ok -- the day's four merges let Capture-Tiny go from 5,648 to 10,256 passing assertions and IO-Compress from 1,855 to 11,568: `PerlIO::get_layers` now exists, `\Q` is applied where a regex literal is compiled, a loop's embedded `my` is fresh per iteration, a re-blessed glob copy reaches the glob).  Counted under the runner's contract of 2026-10-13: a test file runs from its distribution's directory, as `prove` runs it, and counts as passing only when its whole plan ran. A partial file ran most of its suite; a failing file has zero passing assertions; a skipped file is one perl skips as well (a missing optional module, an author test). Every failing assertion, with its cause, is in [`../baselines/cpan-board14-fails.tsv`](../baselines/cpan-board14-fails.tsv); the review of those causes with the fix plan is [`cpan-board-failure-review-s521.md`](cpan-board-failure-review-s521.md). The per-file snapshot is [`../baselines/cpan-board-s521r2.tsv`](../baselines/cpan-board-s521r2.tsv) | the [board command](#the-cpan-board-command) below |
| statements the compiler cannot translate, counted over six populations (the two perl test sets above, the CPAN board, PCL's shipped `lib/`, the examples and the regression-suite fixtures) | **61 statements in 19 files** (2026-10-16), each classified with its cause; none in PCL's own shipped modules | `tools/drop-census.pl`, compared against [`../baselines/parse-error-drop-census-s399.tsv`](../baselines/parse-error-drop-census-s399.tsv) |
| a long-running program: a socket server written in plain Perl, 200 requests a second for an hour (`tools/soak.pl`, the criterion in [`soak-test.md`](soak-test.md)) | **runs the hour: 720,002 requests, none wrong; the heap floor and the open descriptors flat, garbage-collection pauses at most 18 ms** (2026-12-19; the first hour of the same day failed the heap-floor point by a table that grew per connection, fixed before the second). A log processor passes its hour too; an object-churn program passes with one listed limit | `tools/soak.pl` (an hour each) |
| XS bridge conformance corpus (real perl as the oracle) | 398 pass, 0 fail at its last run (2026-08-03), and `Digest::MD5`'s own `md5-aaa.t` passed 256 of 256 under PCL. Not re-run since: the bridge is being reworked separately | `tools/pcl-conform` |

**The numbers can only move honestly.** Failures are tracked assertion by
assertion in blessed baselines (`baselines/fail-baseline.tsv`,
`baselines/pass-baseline.tsv`, `baselines/perl-suite-fails.tsv`,
`baselines/row-shortfall.tsv`). A change that breaks a passing assertion,
or makes a file stop before rows it used to produce, fails the run.

### Why the failures fail

Every blessed failing row carries a cause, so the failures split into bugs
and the deliberate edges of the language PCL implements. The rule and the
reconciliation are in [`failure-cause-classes.md`](failure-cause-classes.md);
the command is `tools/cause-census.pl --markdown`. Measured 2026-12-27
(every population against its blessed baseline, which is edited row by row as
failures are fixed; no run was made for it):

| population | rows | not-supported | parked | bug | other | unexplained | perl-skip | perl-fails | unreduced | harness | not-supported + parked |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| perl-tests sweep | 410 | 200 | 47 | 155 | 8 | 0 | 0 | 0 | 0 | 0 | 60.2% |
| companion (perl's own t/) | 10,233 | 7,278 | 4 | 2,848 | 7 | 52 | 0 | 1 | 24 | 19 | 71.3% |
| CPAN board (31 distributions) | 1,262 | 757 | 0 | 425 | 0 | 1 | 67 | 12 | 0 | 0 | 64.0% |
| companion XDIFF rows | 2,219 | 2,217 | 0 | 0 | 0 | 2 | 0 | 0 | 0 | 0 | 99.9% |
| shortfall: perl-tests | 12,175 | 256 | 0 | 104 | 0 | 11,815 | 0 | 0 | 0 | 0 | 2.1% |
| shortfall: perl's t/ | 422,648 | 34,696 | 330 | 59,672 | 0 | 1 | 0 | 0 | 0 | 327,949 | 37.0% |
| **all populations** | **448,947** | **45,404** | **381** | **63,204** | **15** | **11,871** | **67** | **13** | **24** | **327,968** | **37.9%** |

How to read a shortfall row: it counts assertions PCL never printed, each under the
ONE cause that ended its file, so it says what stopped the file and nothing about
how many of those assertions PCL would pass. 324,376 of the 422,648 rows for
perl's `t/` are ten generated files (`re/uniprops01.t` to `10.t`) whose data file our own
runner does not supply (`harness`, #8561): PCL is never asked. Until 2026-12-27
those ten were counted as bugs.

The classes: `not-supported` means the cause names a section of
[`not-supported.md`](not-supported.md); `parked` is a scheduling decision;
`bug` is a filed bug; `perl-skip` means perl skips the file too (left out of
the share's denominator); `unexplained` is not attributed yet, and is counted
on every run so it cannot grow unnoticed. A "shortfall" row is an assertion
the file should have produced and did not, because the file stopped early.
Since 2026-11-01 the CPAN board's causes also spell `perl-fails` (perl fails
the row too), `unreduced` (a PCL bug whose mechanism is not isolated yet) and
`harness` (the board tooling); every cause is checked by a gate test against
the task it names and the not-supported section it cites.

Read the per-population rows, not the total: a few enormous generated files
in perl's `t/` tree dominate the total. The `perl-tests` sweep is the
population every change is measured against, and **60 % of its failing rows
are deliberate non-support or parked, not bugs.** The skip registry relabels
more rows as skips (191 rows in 23 files when last counted, 2026-10-01); they are
not-supported failures too, but sit outside that row.

### Untranslatable statements are never silent

A statement the compiler cannot translate is announced on stderr at compile
time (`PCL: statement dropped at FILE line N: …`). If the program reaches it,
it dies with a normal Perl exception that `eval` can catch (inside
`eval STRING`, the error lands in `$@`). A construct that is deliberately
unsupported dies the same way, naming its entry in
[`not-supported.md`](not-supported.md).

## What deliberately does not work

The full list, with the reason and the observable difference for each entry,
is [`not-supported.md`](not-supported.md). The main items:

| feature | status |
|---|---|
| XS / compiled C extensions | experimental, through the separate [XS bridge](#xs); not part of PCL itself. One exception: `Compress::Raw::Zlib` is provided over the system zlib library, as a temporary route until the bridge supplies the module (see [XS](#xs)) |
| `@_` argument aliasing | `$_[0] = 42` changes the caller's variable, array element or hash element when PCL sees the sub as it compiles the call; for a method, a code reference or a sub in another file, a plain scalar argument is copied in and written back after the call. An element reached through a reference (`f($r->{k})`) still gets a copy. Also not covered: the same variable passed twice, a kept reference to `$_[0]` written later, a write followed by `die`, a closure reading the variable mid-call, and a plain-string invocant (see "`@_` argument aliasing" in [`not-supported.md`](not-supported.md)) |
| `DESTROY` | called at program exit, after the `END` blocks, for every object still in memory (perl's global destruction); never at scope exit or at the last reference, and an object the garbage collector reclaimed before exit gets none. Close filehandles explicitly: a filehandle that leaves the block that opened it is closed, once the garbage collector finds nothing holding it, where the program would otherwise wait on its own `flock` or run out of descriptors, or at exit; what it wrote reaches the file there, before the next child process (`system`, `fork`, a pipe) or at exit, so a file written through it is short when the same program reads it back before then |
| regex code blocks `(?{…})`, `(??{…})` | removed from the pattern with a warning at compile time (cl-ppcre has no equivalent); the rest of the match runs |
| `given`/`when`, smart match `~~` | refused with a message (removed in perl 5.42 anyway) |
| `format`/`write` | refused with a message |
| perl 5.38 `class`/`field`/`method` | refused when the feature is provably in use; planned |
| taint mode | not supported |
| very deep recursion | a call chain more than about 15,000 calls deep (about 10,000 through an anonymous sub or a sub with `local`, about 6,700 through a recursive `sort` comparator) ends the program with one line, `PCL: recursion too deep ...`, exit status 1; `eval` cannot trap it. perl has no fixed limit. An accepted limit ([`ns-deep-recursion`](not-supported.md#ns-deep-recursion)) |
| memory | on Linux a program may use the machine's memory, up to 16 GB (`PCL_DYNAMIC_SPACE_MB=N` sets another ceiling; `pcl --cache-info` prints the number); on other systems SBCL's default heap, as before, until the macOS leg of the install matrix exists. A program that needs more ends with SBCL`s own `Heap exhausted` report, some forty lines and not a tidy one (#8501). perl grows until the machine refuses |
| warnings | PCL emits no warnings-gated diagnostics; `use warnings` is accepted and has no effect |
| exact error-message text | not a goal; error *behaviour* (`die`, `$@`, exit status) is |
| indirect object syntax with a scalar invocant (`method $obj LIST`) | maybe later; `new Foo(...)` with a class name works, `method $obj ...` is dropped with a message |

## Known sharp edges

* **PCL reads your program without running any of it.** What a `use` line imports is read from the module's source; when the source alone cannot say (a module that generates its exports in its own `import`, constants made at load time) a call of such a name can be parsed differently from perl, and PCL announces that at run time. An opt-in flag, `pcl --ask-perl-about-imports`, lets the transpiler ask the installed perl what those `use` lines import; without it PCL runs no code of yours while transpiling.
* **A wrong answer is usually silent, so check *your* program.** Most
  programs PCL gets wrong still exit 0 with nothing on stderr.
  `pcl --check prog.pl ARGS` runs the program under perl and under PCL and
  prints `IDENTICAL`, or the first line where they differ
  ([`pcl-check.md`](pcl-check.md)); its output is most of a good bug report
  ([`CONTRIBUTING.md`](../CONTRIBUTING.md)). It runs the program twice, so do
  not use it on a program whose side effects must happen only once.
* **A statement PCL cannot translate dies when reached**, and is announced
  at compile time, so a program runs up to the first such statement. The
  table above counts how many there are in the test populations.
* **The first run after an edit compiles.** A large program pays its
  compile once (about six seconds for 1,200 lines) and then starts from its
  cache entry in about 0.04 seconds. Modules (your own under `use lib`,
  `-I` or `PERL5LIB` as well as installed ones, since 2026-11-13) and the
  runtime itself are cached the same way, under `~/.pcl-cache`, and an
  edited module is compiled again; `pcl -e` one-liners, and a
  script run with a source-changing switch (`-n`, `-M`, `-l`, ...), are not.
  [`caching.md`](caching.md) says what is cached, where, and how to clear or
  disable it.
* **`pcl` takes perl's command-line switches** (`-lane`, `-pi.bak`,
  `-0777`, `-F:`, `-s`, `-x`, `-E`, `-C`, `-w` ...) by perl's rules, and a
  script's own `#!perl -SWITCHES` line; taint (`-T`) is accepted but not
  applied, and says so; the debugger (`-d`) is refused
  ([`pcl-commands.md`](pcl-commands.md)).
* **Signatures are read as signatures whenever the feature could be on.**
  In perl, a `sub f ($x)` before the pragma is an old-style prototype. PCL
  follows the pragma's region rules; see "Signature syntax" in
  [`not-supported.md`](not-supported.md).

## Speed

The speed table in the README measures the work a program does, with
start-up subtracted; every measurement behind it is in
[`faster-codegen-suggestions.md`](faster-codegen-suggestions.md). For a
short, ordinary program, start-up is most of the time, and **start-up has
deliberately not been optimized yet.** Measured 2026-09-27, over 101
ordinary programs whose output matches perl's:

* **A warm run** (the program already compiled and cached) takes 48 ms at
  the median, about ten times perl's time; a one-line program takes 43 ms
  under PCL and 1.4 ms under perl. About 40 ms of a typical run is fixed
  cost, and about 34 ms of that is the `pcl` launcher: a Perl script that,
  on every run, loads its modules, starts `sbcl --version`, and hashes the
  1.5 MB runtime source to find the right saved core. SBCL itself, booting
  PCL's saved core, takes 3 to 7 ms.
* **The first run after an edit** runs the program from its transpiled
  text, then builds the program's compiled file after the program has
  ended, in the same process, using the modules it already loaded (their
  own compiled files when they exist). Measured 2026-10-07 on a quiet box:
  a script using Getopt::Long takes 0.22 seconds on its first run (3.6
  before), a 60-line script 0.56 (1.5 before); a 1026-line script
  using List::Util and POSIX takes 7.1 seconds (6.6 before). Every later
  run takes about 0.05 seconds.
* **Code created by string `eval`** is compiled by SBCL's full compiler
  every time it runs. The common case is a Moo class's set-up: one small
  program that defines a Moo class spends 2.7 seconds a run, most of it
  here.

Only about 5 % of these programs spend most of their time running their
own code. The three costs above are planned as **later extensions for
faster start-up**:

* a faster launcher: a native one, or one that remembers the saved core's
  name and hashes the runtime only when the runtime file has changed;
* a cheaper first compile of a large script;
* a cheaper compile for code created by string `eval`, and cached compiled
  `eval` strings.

## <a name="xs"></a>XS

XS support lives in a separate experimental project, **pclxs**: a `libperl`
shim that lets unmodified XS `.so` files talk to PCL's runtime. One real
module (`Digest::MD5`) has been validated end to end, and the 398-case
conformance corpus passed at its last run (2026-08-03). pclxs is **not
bundled**, and it is being reworked: PCL's three bridge test files are
parked until it works again. PCL itself is pure Perl only, so a module that
needs compiled C fails to load, with one exception: since 2026-10-17
`Compress::Raw::Zlib` is a Perl shim over the **system zlib library**, called
through SBCL's foreign-function interface (`libz.so.1` on Linux, `libz.dylib`
on macOS). `Compress::Zlib`, `IO::Compress::Gzip`, `IO::Uncompress::Gunzip`,
`IO::Zlib` and `Archive::Tar`'s compressed archives work and produce zlib's
own bytes; a machine without libz gets a one-line error at load. The route
is a stopgap until pclxs runs the real module; what it does not cover (zip
append scanning, `-LimitOutput` chunk sizes, the memory of a stream that is
abandoned before it ends) is listed under "Compress::Raw::Zlib" in
[`not-supported.md`](not-supported.md).

## The CPAN board command

The board's distributions are listed in
[`../baselines/cpan-board-dists.tsv`](../baselines/cpan-board-dists.tsv)
(19 since 2026-10-11; how a distribution joins is in
[`cpan-release-plan.md`](cpan-release-plan.md)).  One command runs them all,
passing Scalar-List-Utils with `--no-dist-lib` (its own unbuilt XS `lib/` must
not shadow PCL's shim):

```
tools/cpan-board.sh . /tmp/board      # writes /tmp/board.tsv and /tmp/board.rows.tsv
tools/cpan-scoreboard.pl --diff baselines/cpan-board14-fails.tsv /tmp/board.rows.tsv
```
