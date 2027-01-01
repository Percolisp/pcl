# Closed-set reads (s543ad, 2026-11-29): three of perl's closed sets against PCL

**What this is.**  Task #5740's step 1 found that where a batch read a CLOSED SET of perl against
perl's own list once (s543u: every regex escape), the neighbours stopped; where batches added
shapes one at a time, they kept coming.  This batch does that reading for three more sets,
mechanically: each set is taken from perl's OWN table at run time, crossed with the shapes that
decide its behaviour, and run as one small program per cell under perl 5.40.3 and under PCL.
Measurement only: nothing under `Pl/`, `cl/`, `lib/`, `vendor/` changed.

**Measured on** tree `25acbf98` (main = MAIN-READY-122, code `12128893`; last code-touching
commit `352955fb`), generation v2-17500, perl 5.40.3, 2026-11-29.  Every result TSV names its tree
in its header.  The tasks were filed 2026-11-29 (set A) and 2026-11-30 (sets B and C, after the
stop of 2026-11-29) from the same runs.

**At a glance** (all counts from `tools/closed-set/results/*-final.tsv`; a "finding cell" is a
differing cell keyed on a task -- harness artefacts, ruled representations and not-supported
cells are counted apart):

| set | cells | SAME | differing (SILENT + LOUD + DROP) | finding cells | causes (tasks) | known before | new tasks | ordinary : rare : not set |
|---|---|---|---|---|---|---|---|---|
| A named operators | 2,991 | 2,522 | 285 | 243 | 20 | 9 | 11 (#5750-#5760) | 3 : 11 : 6 |
| B overload keys | 777 | 401 | 373 | 332 | 6 | 4 | 2 (#5761 #5762) | 1 : 2 : 3 |
| C `local` targets | 1,103 | 640 | 334 | 334 | 9 | 5 | 4 (#5763-#5766) | 1 : 6 : 2 |

("not set" = a known task filed before the `frequency` field, or not a silent wrong: the read did
not re-classify it.)

**Re-run it** (anyone, any time; core perl only; each run is fenced, see below):

    tools/closed-set/builtins.pl static            # A: the static table diff
    tools/closed-set/builtins.pl gen DIR && tools/closed-set/builtins.pl run DIR --jobs 3
    tools/closed-set/overload.pl static            # B: which keys the runtime dispatches
    tools/closed-set/overload.pl gen DIR && tools/closed-set/overload.pl run DIR --jobs 3
    tools/closed-set/local.pl gen DIR && tools/closed-set/local.pl run DIR --jobs 3
    tools/closed-set/<set>.pl report RUN.tsv tools/closed-set/causes-<set>.tsv OUT.tsv

A full run is a heavy leg (A 2,991 cells, B 777, C 1,103; three runs per cell: `perl -c`, perl,
PCL): queue it through `heavy.sh`.  Each run goes through `~/pcl-agent-scratch/s513/probe.sh`
when it exists (`$PCL_PROBE` overrides; else `ulimit -v` 2 GB + `timeout`), in a fresh
directory of its own (perl's and PCL's apart), stdin from `/dev/null`.

**Classes per cell** (`tools/closed-set/ClosedSet.pm` `classify`): `SAME` (stdout + exit
status, addresses masked); `STDERR-ONLY` (only stderr differs: counted, not chased); `SILENT`
(stdout or exit differs, PCL said nothing); `LOUD` (PCL said something perl did not: a die, a
refusal, a Lisp condition, a harness `EVAL-ERR` line); `DROP` (`PCL: statement dropped`); `OUT`
(`PCL: unsupported`, an `ns-` id); `PERL-REFUSES` (`perl -c` rejects it: out by rule 9, PCL not run).

## A. The named operators

**perl's table, and where it was read.**  The set is `Pod::Functions`' `%Type` (perlfunc): 228
names.  Per name, read at run time: `prototype("CORE::NAME")` (arity, the `_` slot, undef =
special syntax); the macro `toke.c` `yyl_word_or_keyword` returns for the keyword (`UNI` /
`UNIDOR` / `UNIBRACK` = named unary, `LOP` = list operator, `FUN0` / `FUN0OP` = no operand,
`FUN1` = `not`); `regen/opcodes`' `u` flag (the `$_` default); the keyword's strength in
`regen/keywords.pl` (`-` = weak: an imported sub overrides it, `toke.c`
`yyl_secondclass_keyword`).  The build-tree facts come from
`~/perl5/perlbrew/build/perl-5.40.3/perl-5.40.3/` (found by `PCLPaths::perl_suite_t`'s search)
or, without it, from the checked-in extract `tools/closed-set/opcodes-5.40.3.tsv`
(`builtins.pl extract`).  PCL's side: `Pl/PExpr/Config.pm` `known_no_of_params` (501) and
`named_unary` (74).

**The static diff** (`builtins.pl static` -> `results/builtins-static.tsv`, one row per name with
the columns perl-class / proto-class / pcl-class / class-agree / proto-agree):
- **73 names disagree on the parse CLASS** (perl's toke.c class against PCL's tables): 42 named
  unaries PCL keeps as "strictly single" operands (`UNI/SINGLE`: close eof fileno getc gmtime
  localtime readline rmdir tell umask ... -- #5751); 27 names with NO entry in PCL's tables
  (`LOP/NONE` 18: pipe select unlink return dbmopen ioctl syscall and the SysV IPC; `UNI/NONE` 6:
  lock reset study chroot dbmclose write; `FUN0/NONE` 3: `__CLASS__` `__SUB__` break -- #5753 for
  the six that run); chomp / chop (`UNI/LOP`) and glob / getprotobynumber (`LOP/SINGLE`) (#5752).
- **22 names where docs/parser-review-s525.md Option 1b's derivation from the PROTOTYPE alone
  mispredicts toke.c**: 11 `LOP` with no prototype (exec grep map print printf return say select
  sort split system), 6 `UNI` with no prototype (chomp chop defined delete eval exists), 3 with a
  prototype but special syntax (continue dump method), and glob / getprotobynumber, whose `(_;)` /
  `($;)` read as one slot (UNI) where toke.c says LOP.  **The class table must be read from toke.c,
  not derived from the prototype**; the extract has that column.
- `$_` default: `prototype` (#260) and `alarm` lack the default perl's `(_)` gives them (alarm is
  excluded from the run: a STATIC-ONLY finding, not filed); five more rows (chomp chop eval reverse
  split) differ only in WHERE perl encodes the default (toke.c / the op, not the `u` flag) and are
  not findings.

**The run.**  133 names (127 + six filetests for `-X`: `-e -r -s -f -d -z`) x the shapes perl
allows for each, one program per cell, every value small and literal (`builtins.pl` header):
`s01` NAME alone (`$_` set), `s01d` `NAME // 9`, `s02` `NAME()`, `s03` / `s03s` `NAME ARG` in list /
scalar context, `s04` `NAME(ARG)`, `s05` `NAME ARG, 2`, `s06a/b/c` `NAME ARG` + a higher-precedence
operator / `< 3` / `|| 9`, `s07` `NAME(ARG) OP`, `s08a/b/c/d` `$a[NAME ARG]` / `$a[NAME]` /
`$h{NAME}` / `NAME => 1`, `s09a/b` `-NAME ARG` / `-NAME`, `s10a-e` the first word after `print`,
`return`, `push @q,`, `map {`, a ternary `?`, `s11` `&CORE::NAME(ARG)`, `s12a/b` a user sub of the
name declared before / imported by `use subs`, `s13a-g` the handle slot (`FH`, `*FH`, `\*FH`, a call
`hf()`, a block `{$fh}`; for the print family also `{*STDOUT}`, `$so`, `{$so}`, `{sof()}`) and the
block / comparator forms of grep / map / sort.  **2,991 cells: SAME 2,522, PERL-REFUSES 162,
STDERR-ONLY 22, SILENT 249, LOUD 36** (no DROP, no OUT).  Of the 285 differing cells 21 are
HARNESS (the cell's own prelude: `join` / `keys` under `use subs`, a time or pid read twice), 5
`DECIDED:ref-address` (a printed reference address), 16 `NS:ns-caller-fidelity`: **243 finding
cells on 20 tasks**.

**The cause table** (`tools/closed-set/causes-builtins.tsv`; each task holds its reproducer run
perl -> PCL and its cell list; where a reproducer shows two values they are PCL's, then perl's, in
all three tables; CLASS = the column the closing section groups by):

| cause | cells | classes | reproducer | task | known before | freq. | IN/OUT | CLASS |
|---|---|---|---|---|---|---|---|---|
| a file-level eval BLOCK does not pass its context to run-time readers (wantarray, a bare reverse, a failing open's value) | 27 | SILENT 27 | `my @w = eval { wantarray ? "L" : "S" }` -> void | #5750 | no | rare | IN | CONTEXT |
| six builtins with NO table entry (lock reset study unlink pipe select) parse as generic calls | 26 | LOUD 23, SILENT 3 | `(study "x", 2)` dies "invalid number of arguments" | #5753 | no | rare | IN | EXTENT 12, WORD 7, HANDLE 7 |
| a builtin name as an ARRAY subscript is autoquoted | 25 | SILENT 25 | `$_ = "abc"; $b[length]` reads `$b[0]` | #5463 | yes | ordinary | IN | WORD |
| 42 named unaries kept "strictly single" stop at the first term | 21 | SILENT 21 | `close $fh . "x"`; `(gmtime 0 + 86400)` has 1 element | #5751 | no | ordinary | IN | EXTENT |
| getpw* password field | 20 | SILENT 20 | `(getpwnam "root")[1]` "x" vs "!*" | #2802 | yes | not set | IN | RUNTIME |
| fileno of an opened file is two higher | 18 | SILENT 18 | `fileno($f1)` 6 vs 4 | #5759 | no | rare | IN | RUNTIME |
| chomp / chop / glob / getprotobynumber in the wrong class; `chmod` with no list dies | 18 | LOUD 3, SILENT 15 | `(chomp $s, 2)` has 1 element (perl 2) | #5752 | no | rare | IN | EXTENT 15, ARITY 3 |
| a `{$fh}` BLOCK accepted in every handle slot (perl: an anonymous hash, dies) | 17 | SILENT 17 | `close {$fh}` closes | #5754 | no | rare | IN | HANDLE |
| a CALL in a handle slot reads the bareword handle of its name | 16 | SILENT 16 | `close hf()` | #5400 | yes | rare | IN | HANDLE |
| `&CORE::NAME` runs where perl refuses (not callable / run-time arg check) | 15 | SILENT 15 | `&CORE::chdir(".")` runs | #5755 | no | rare | IN | RUNTIME |
| bare `close` / `tell`: the selected / last-read handle | 8 | SILENT 8 | `tell()` 0 vs -1 | #5758 | no | rare | IN | RUNTIME |
| an imported sub does not override six weak keywords; `sub lock` does not override `lock` | 7 | SILENT 7 | `use subs 'bless'; ... bless({})` | #5756 | no | rare | IN | OVERRIDE |
| utime's count of names, not of files changed | 6 | SILENT 6 | `utime undef, undef, "/missing"` 1 vs 0 | #5760 | no | rare | IN | RUNTIME |
| an overridden builtin's bareword operands are unbound | 5 | LOUD 5 | `use subs 'open'; open(NF, ...)` | #495 | yes | not set | IN | OVERRIDE |
| `\|\|` / `//`'s left operand in list context | 4 | SILENT 4 | `my @k = (keys %h \|\| 9)` gives the keys | #5757 | no | ordinary | IN | CONTEXT |
| `prototype` without an operand does not read `$_` | 2 | SILENT 2 | `$_ = "CORE::push"; prototype()` | #260 | yes | not set | IN | RUNTIME |
| `sort` in scalar context | 2 | SILENT 2 | `my $r = sort 3, 1, 2` | #5706 | yes | rare | IN | CONTEXT |
| `&CORE::bless` / `&CORE::readpipe` not callable | 2 | LOUD 2 | `&CORE::bless({})` dies | #1577 | yes | not set | OUT | RUNTIME |
| `seek` with an invalid whence | 2 | SILENT 2 | `seek($fh, 0, 9)` true | #2941 | yes | not set | IN | RUNTIME |
| `tie` to a class without TIESCALAR warns instead of dying | 2 | LOUD 2 | `tie my $tv, "TSZ"` | #2463 | yes | not set | IN | RUNTIME |

By CLASS: **EXTENT 48 + ARITY 3 = 51** (the operand extent of perl's keyword class and perl's
arity would make them SAME), HANDLE 40, CONTEXT 33, WORD 32, OVERRIDE 12, RUNTIME 75 (a builtin's
run-time answer).  Not findings: HARNESS 21, DECIDED 5, OUT 16.

**Excluded from the run** (they get the static diff; `builtins.pl` `%EXCLUDE`, printed in the
static TSV's last line), 68 names: processes (`dump exec exit fork kill system wait waitpid`),
time (`alarm sleep`), system state (`chroot fcntl flock ioctl setpgrp setpriority syscall`),
sockets (13), the SysV IPC (11), network name service (4), the `get*ent` / `set*ent` / `end*ent`
families (18), DBM files (2), format / write (3, `docs/not-supported.md` format).  NO-FIXTURE 4
(`__CLASS__ __SUB__ break return`), SYNTAX 29 (`my our local state do require use no import package sub
class field method goto last next redo continue`, the ten quote-likes and `-X` as a word: their parse
is other closed sets).

**After s543ag (2026-12-01, the builtin class table; the numbers above stay as measured on 25acbf98).**
PCL's parse class of a keyword is now perl's toke.c class (`Pl::PExpr::Config::%KEYWORD_TOKE`, the extract's
column, guarded) and the operand extent is ONE rule per class (`Pl::PExpr::_operand_extent`); the static diff's
class-agree column disagrees on 3 names only, `__SUB__` `break` `__CLASS__`, by design (keywords of another
name's feature: the parse never sees them as keywords).  THE GENERATOR CHANGED (the coordinator's harness fix):
a cell that declares a sub of its own NAME (s12a / s12b) spells `CORE::join` in that sub and `CORE::NAME` for
the join / keys / close / open its report uses -- `join` s12b recursed without limit under real perl to the 2 GB
probe fence, and `keys` s12b printed through the override.  Those 266 cells were re-run on the BASE (39976605)
and the tree with the new generator, and they are compared with each other, never with the table above.  BEFORE
(base 39976605, new generator, `scratch/s543ag/A-base2.tsv` in the batch's worktree) -> AFTER (s543ag's code
d3dc3788; `results/builtins-final.tsv` holds the re-run of the rebased tree, last sentence): **SAME 2,548 -> 2,605, SILENT 223 -> 188, LOUD 35 -> 13**; #5751 21 ->
0, #5752 19 -> 0, #5753 26 -> 0 -- 54 cells SAME, and 12 keep a difference of another cause: five `NAME $h .
"Z"` cells (closedir readdir rewinddir telldir getc: the operand is right, the run-time answer to a stringified
glob is not) #5813, `rmdir "d2" . "Z"`'s false #5810, getpwuid's password field #2802, and pipe / select with a
bareword operand of an operator in the handle slot #5814 (5, the HANDLE half handed back from #5753).  HARNESS
21 -> 19 on the base (`join` / `keys` s12b are real cells now, SAME on both trees) and 16 after (four
run-to-run values happened to agree); one base-SAME cell moved, `time` s05, re-run alone SAME -- a second
boundary between perl's run and PCL's, re-keyed HARNESS with `time` s09b / s10d.  No cell SAME on the base
moved for a class reason.  By the CLASS column, BEFORE -> AFTER (both with the new generator): EXTENT 48 -> 0,
ARITY 4 -> 0 (chmod's three + `$a[chmod]`, which #5463 made a call), WORD 7 -> 0 (#5753's negated words: the
arity rows made lock / reset / study / unlink builtins for that reader; #5463's 25 were already 0 on the base),
HANDLE 40 -> 38 (#5754 17, #5400 16 unchanged; pipe / select s09a SAME, five kept as #5814), CONTEXT 33 -> 33,
OVERRIDE 11 -> 11 (the old generator's 12: one #495 s12b cell agrees once the cell stops calling its own
override), RUNTIME 75 -> 82 (the seven re-keyed cells).  **Re-taken after the batch's rebase onto 5a872906
(2026-12-01 10:3x-10:58, both trees with the new generator): the base 5a872906 SAME 2,548 / SILENT 223 / LOUD 35, no
cell moved against 39976605 but two of the clock (`time` s10b / s10d; s543af's overload code moved none); the tree
e71def80 SAME 2,606 / SILENT 187 / LOUD 13 -- five cells moved against the d3dc3788 run, every one a HARNESS
run-to-run value (`localtime` s01 s02 s09b, `time` s05 s10a), the class columns exactly as above; HARNESS 19 on the
base, 15 on the tree (`time` s10b joins the clock row).  `results/builtins-final.tsv` / `-run.tsv` are this run.**

**Not measured:** the excluded names' run behaviour; the special-syntax keywords; each builtin's
full run-time semantics (one small argument per name -- the matrix measures the PARSE of a word and
its operands, and a run-time answer only where that argument shows it); `use feature` bundles; the
`CORE::GLOBAL::` override (only `use subs` and a plain sub).

## B. The overload keys

**perl's table, and where it was read.**  `%overload::ops` of the running perl (71 keys over the
categories, `~~` OUT: `docs/supported-subset.md`); the rules of `perldoc overload` ("Magic
Autogeneration", "Minimal Set of Overloaded Operations", "nomethod", "fallback", "Copy
Constructor"); perl's implementation is ONE function, `gv.c` `Perl_amagic_call` (the method
lookup, its two autogeneration switches, the `not_found:` label at gv.c:3969, the copy-constructor
step at gv.c:4129).  PCL's side: `p-find-overload` (cl/pcl-runtime.lisp:5124) and its callers.

**The static read** (`overload.pl static` -> `results/overload-static.tsv`: a key is dispatched when
its literal name is the operator argument of a dispatch entry point of `cl/pcl-runtime.lisp`):
**six keys are never dispatched -- `&.=` `^.=` `|.=` `qr` `${}` `<>`** (and `fallback`, a
pseudo-key); `~~` OUT.  `*{}` is named but `*{$o}{NAME}` does not reach it (the run).

**The run.**  Per key, 18 shapes (`overload.pl` header): `own-L / own-R / own-RR / own-LR` (the
key's own handler; the object left, right, two classes), `src-U / src-0 / src-1` (the key absent,
its autogeneration source present, fallback undef / 0 / 1), `conv-U / conv-0 / conv-1` (only the
conversions), `none-U / none-1` (nothing to autogenerate from), `nm` / `nm-R` (nomethod), `copy` /
`nocopy` / `pre` (a mutator on a shared object, with and without `=`), `list` (an iterator in list
context); each handler logs its arguments (the swapped flag, an undef third) and its context.
**777 cells: SAME 401, STDERR-ONLY 3, SILENT 361, LOUD 12.**  41 differing cells are
`DECIDED:ref-address` (fallback 1 with nothing to autogenerate: perl computes on the reference
ADDRESS, `docs/DECIDED.md` "One address per referent"): **332 finding cells on 6 tasks.**

| cause | cells | classes | reproducer | task | known before | freq. | IN/OUT |
|---|---|---|---|---|---|---|---|
| **no method found**: perl DIES `Operation "OP": no method found`, PCL computes (fallback undef / 0 with no handler, only a conversion, or the source under fallback 0; an assignment variant's own handler on the RIGHT) | 227 | SILENT 227 | `package P; use overload '""' => sub {"p"}; package main; (bless [], 'P') + 1` | #960 (= #1915 #3880) | yes | rare | IN |
| the copy constructor `=` is not consulted for a mutator on a shared object; `++` called in scalar context | 40 | SILENT 40 | `my $c = $o; $c %= 3` with only `%=` (perl dies `Operation "="`) | #1006 | yes | not set | IN |
| an autogenerated assignment variant / `++` passes '' as the third argument (perl undef) | 36 | SILENT 36 | `$o %= 3` with only `%`: `%('3',U)` vs `%('3','')` | #1001 | yes | not set | IN |
| seven keys never dispatched (`${}` `<>` `*{}` `qr` `&.=` `\|.=` `^.=`) | 21 | LOUD 12, SILENT 9 | `${$o}` dies "Not a SCALAR reference" | #5762 | no | rare | IN |
| autogeneration of `neg` (from `-`), `abs` (from `<` + `neg`), `!` (to nomethod) | 5 | SILENT 5 | `-$o` with only `-`: perl `-`($o, 0, swapped), PCL a number | #5761 | no | ordinary | IN |
| fallback 1 with only a conversion: `++` / `--` / `~.` on the ADDRESS (perl) vs the conversion | 3 | SILENT 3 | `++$o`: a big number vs 6 | #961 | yes | not set | IN |

**Not measured:** overloading through inheritance and `overload::Method` / `overload::StrVal` /
`overload::constant`; `no overload`; the `~~` key (OUT); a handler that dies or returns another
overloaded object (chains).

**After s543af (2026-11-30; overload dispatch as ONE function, the port of `Perl_amagic_call`:
`%p-amagic-call` + `*p-amagic-table*`, ir-spec 3.4 "Overload dispatch").**  The set was WIDENED by
ten shapes the port decides (`inh-own` `inh-fb0` `inh-fb1` `inh-ovr0` `inh-ovr1` `inh-nm`: the handler,
`fallback` and `nomethod` in a PARENT class and a subclass overriding `fallback`; `fb-LR` `fb-RL`: two
classes with different fallbacks; `chain`: a handler answering another overloaded object; `noov`: `no
overload KEY` and `overload::Method` / `Overloaded` after it) -- 1,433 cells, the 777 above byte-identical.
On the base (`8c6e3f0e`, v2-17700) the widened set read SAME 696, STDERR-ONLY 5, differing 732 (#960 437,
#1006 92, #5790 67, #5762 40, DECIDED 40, #1001 36, #961 9, #5761 6, #5791 4, #5792 1).  **After: SAME
1,183, STDERR-ONLY 10, differing 240, every one keyed** -- #1006 92 (the copy constructor's SHARED test:
measured, needs reference counts, handed back with three options), #5790 71 (`no overload` compiles to
nothing), DECIDED:ref-address 45, #5762 19 (`qr` and `<>` still undispatched), #5793 9 (`*{$ref}` of a
non-glob reference), #5791 4 (`x`'s conversion order).  The committed 777: SAME 402 -> 675, the 332 finding
cells -> 55 (#1006 40, #5762 11, #5793 4).  #960 #1915 #3880 #1001 #5761 #961 #5792: no cell left.
Inheritance itself agreed with perl before and after.

**s544a (2026-12-01): the PLAIN-SCALAR object kind, and #1006 closed.**  Every cell above builds a hash or an array
object, so the one face of the copy constructor perl handles WITHOUT a `=` handler -- a `bless \$n` object, which perl
copies itself before a mutator (gv.c `case copy_amg`) -- was never measured.  `overload.pl` gained the kind: per
mutator key (`++` `--` and the 16 assignment variants) `sc-own1` / `sc-own2` (own handler, the object held by one
variable / by two), `sc-copy1` / `sc-copy2` (with `=`), `sc-fb0` / `sc-fb1` (no `=`, fallback 0 / 1, held by two),
`sc-nm` (`nomethod` only) and, for `++` / `--`, `sc-via` (through `+=` / `-=`): 128 cells, the 1,433 above
byte-identical.  On the base (`d28be94c`): SAME 1,216 of 1,561 (the new cells 34 SAME; the old ones as the committed
run but three address-dependent `none-1` cells).  After the fix (the copy step at every site of gv.c's `force_cpy`
list, ir-spec 3.4 "The copy step"): **SAME 1,265, every differing cell keyed** -- `sc-own2`, `sc-fb1`, `sc-nm` (48
cells) became SAME, no base-SAME cell moved; what still differs is the LISTED difference
`NS:ns-overload-copy-constructor` (138: #1006's 92 cells re-keyed, `sc-copy1` 18 -- an object held once still gets
one `=` call --, `sc-fb0` 18 -- perl dies, PCL mutates in place --, and 10 `++` / `--` cells whose handler perl calls
in void context), #5790 71, DECIDED:ref-address 45, #5762 19, #5793 9, #5791 4.  The cause column takes a
not-supported key as `NS:<id>` (set A's `NS:ns-caller-fidelity` already did).

## C. The targets of `local`

**perl's table, and where it was read.**  `op.c` `Perl_localize` (4769) hands the target to
`op_lvalue_flags` (3059), whose `case` list is the closed set of lvalue op types it marks
`OPpLVAL_INTRO`, WHATEVER the position; the op's run time saves the target (`scope.c`
`save_scalar` / `save_ary` / `save_hash` / `save_gp` / `save_aelem_flags` / `save_helem_flags`;
`SAVEt_ADELETE` / `SAVEt_HDELETE` for an element that did not exist) and LEAVE restores it; the
expression's value is the op's ordinary value.  `perldoc perlsub` "Temporary Values via local()"
and "Localization of elements of composite types" (the elements of lexical aggregates, `delete
local`, the special variables).  PCL's side: the `local` lowering, `Pl/Stmt.pm` (`local_shape`
263 ...) and `Pl/Parser2.pm` (`_lower_local` 15262, `_lower_local_terms` 6705, `_hoist_local_term`
7143).

**The run.**  71 target kinds (`local.pl` `@T`: a package scalar / array / hash plain, qualified,
braced, symbolic and through a reference; elements and slices of each, negative, far, nested,
lexical, by expression; a key-value slice; a glob; `$_ $/ $, $\ $" $; $0 $| $@ @ARGV $ENV{K} %ENV
$SIG{K} %SIG $INC{K} %INC $#a`; paren lists of mixed, nested, symbolic, slice and glob members) x 18
positions (`@P`: a statement; assigned; with a modifier; in a ternary arm, void and valued; after
`&&`; inside a list and a concatenation; `delete local`, alone, after a binary operator and twice;
a sub's valued tail in scalar and list context; inside a string eval; in a `do {}`; not assigned
inside a list; inside a deref block; `unless`; `foreach`), where perl allows the pair.  Each cell
prints the value INSIDE the scope, from a sub called inside it, AFTER it, and the expression's
value.  **1,103 cells: SAME 640, PERL-REFUSES 71, STDERR-ONLY 58, SILENT 108, LOUD 162, DROP 64.
All 334 differing cells are on 9 tasks.**  The six open tasks of the family: **five reproduced**
(#5251 #5381 #5382 #5512 #5702); **#5330 NOT reproduced** (its own reproducer and the matrix's
`delete local` positions agree with perl: a CLOSE candidate, noted in the task).

| cause | cells | classes | reproducer | task | known before | freq. | IN/OUT |
|---|---|---|---|---|---|---|---|
| a `local` in a TERNARY ARM is refused (59 of the 71 kinds, both positions) | 118 | LOUD 118 | `$c ? (local $g = 2) : 0;` | #5512 | yes | ordinary | IN |
| a `local` inside a DEREF block is restored at the enclosing block's end | 53 | SILENT 53 | `@v = @{[ local $g = 8 ]}` | #5381 | yes | rare | IN |
| a `local` as an EXPRESSION: its value (a valued sub tail, a list / concatenation), symbolic / glob / special-variable tails, `local *g = REF` in a list empties the glob; `$#a` and postfix slices refused; `%ENV` / `%INC` crash | 50 | LOUD 20, SILENT 30 | `sub t { local %h = (n => 9) } scalar t()` 1 vs 2 | #5763 | no | rare | IN |
| the `${name[I]}` / `${name{K}}` element spelling under `local` | 32 | DROP 16, LOUD 16 | `local ${gh{k}} = "E"` dropped | #5382 | yes | not set | IN |
| a symbolic `@{"x"}` / `%{"x"}` inside a `local` LIST | 28 | DROP 24, LOUD 4 | `local ($g, @{"ga"}) = LIST` dropped | #5251 | yes | not set | IN |
| a NESTED paren group inside a `local` LIST | 28 | DROP 24, LOUD 4 | `local (($g, $g2), $z) = LIST` dropped | #5702 | yes | rare | IN |
| the restore extent of `local $a[N]` past the end (perl's placeholders) and of `delete local $a[-1]` | 12 | SILENT 12 | `{ local $a[5] = "x"; f(@a) } scalar @a` 3 vs 5 | #5765 | no | rare | IN |
| a hash SLICE inside a `local` LIST takes one value | 11 | SILENT 11 | `local ($g, @h{qw(k j)}) = (L1, L2, L3)` | #5764 | no | rare | IN |
| `local $0;` reads undef (perl "": the set magic stringifies it) | 2 | SILENT 2 | `{ local $0; defined $0 }` | #5766 | no | rare | IN |

**Not measured:** `local` on a TIED aggregate or element, on `$SIG{__WARN__}` / `__DIE__` handlers
in action, on a lexical (perl refuses: rule 9), `local our`, `local` inside a `sort` block or a
signal handler, the `PCL_OPT=none` build (the matrix ran the default build).

## What a ported rule would cover

This is the input to #5740's step 2 and to the structural program (`docs/parser-review-s525.md`
§5, Option 1b): for each set, the decisions that perl makes in ONE place, how many of the finding
cells each would make SAME, and where PCL makes that decision today.  "PCL today" names the sites
read for this table; a site not read is written "not determined".

| set | one-rule candidate | finding cells | perl decides it in | PCL decides it today in |
|---|---|---|---|---|
| A | **the operand EXTENT per keyword class** + perl's arity (UNIOP: one term up to the comparison level; LSTOP: a list; FUN0: nothing) | 48 + 3 = 51 of 243 (21 %): #5751 21, #5752 18, #5753 12 | `toke.c` `yyl_word_or_keyword` (the class macro per keyword) + `perly.y` `term : UNIOP term` / `LSTOP listexpr` | TWO tables, `Pl/PExpr/Config.pm` `named_unary` (74) and `known_no_of_params` (501), and TWO operand sites in `Pl/PExpr.pm`: the named-unary site (4436, `_term_extent` 2410 + `_extend_high_prec` 2548) and the "strictly single" site (4533-4549); the list ceiling `_listop_arg_ceiling` (called at 4426) |
| A | **the filehandle slot** (a bareword is a handle; any other expression is used as a handle at run time; a `{...}` there is an anonymous hash) | 40: #5754 17, #5400 16, #5753 7 | `op.c` `Perl_ck_fun` `case OA_FILEREF` (12874) | `Pl/Environment.pm` `_builtin_prototypes` (132, the `*` slots), `Pl/PExpr.pm` `_extract_paren_filehandle` (5443) / `_is_scalar_fh_token` (5380), `Pl/ExprToCL.pm` `_fh_designator` (5987), `cl/pcl-runtime.lisp` `%p-fh-arg` (24288, its call-form arm); which of them accepts `{$fh}` outside the print family: not determined |
| A | **a word as a call or a string** (a keyword is the builtin except where autoquoted: `$h{word}` / `{-word}` and `word =>`) | 32: #5463 25, #5753 7 | `toke.c` `yyl_leftcurly` `case XOPERATOR` (6323, the subscript autoquote) and `yyl_keylookup` (9012, the fat comma) | `Pl/PExpr.pm` `_bareword_subscript_autoquotes` (6512) / `_subscript_autoquote_text` (6532), used from `Pl/Parser2.pm` and `Pl/PExpr/StringInterpolation.pm` too; #5753's seven cells are the missing table entry (the first row) |
| A | context (33), overrides (12), a builtin's run-time answer (75) | 120 | several | not ONE rule each: CONTEXT is three unrelated causes (#5750 #5757 #5706), OVERRIDE two (#5756 `yyl_secondclass_keyword`; #495 a bareword operand), RUNTIME nine builtins' answers -- breadth, re-measured by re-running the matrix after each runtime batch |
| B | **no method found** (when neither the key, its autogeneration nor nomethod exists: delegate for a deref key, else compute only if every operand's class has fallback 1, else die) | 227 of 332 (68 %): #960 (= #1915 #3880) | `gv.c` `Perl_amagic_call`, the `not_found:` label (3969; the croak at 3993) | at least SIX sites in `cl/pcl-runtime.lisp`, each reading `%p-overload-fallback-of` (5065) itself: `%with-binary-overload` (6367), `%p-assign-op` (12834), `%compound-key-form` (12993), `%p-conversion-derive` (5317), `%p-abs-overload` (6874), `%p-incdec-autogen` (13126, the only one that dies "no method found" today) |
| B | the copy constructor + the third argument + autogeneration (#1006 40, #1001 36, #5761 5) | 81 | the same function: the copy step (4129), the swapped flag of an assignment variant, the second switch (`case neg_amg` 3890, `abs_amg` 3866, `not_amg` 3838) | the same six sites; a port of `Perl_amagic_call` as ONE dispatcher would carry all of B's 311 finding cells outside #5762; #5762's 21 need the ops to CALL the dispatcher as perl's do (`pp.c` `amagic_deref_call(sv, to_sv_amg)` 268 / `(sv, to_gv_amg)` 106, `pp_hot.c` `pp_readline`'s `iter_amg` call 1600, `regcomp.c` `S_concat_pat`'s `regexp_amg` 699) |
| C | **every target in every position** (`OPpLVAL_INTRO` on the target's op; its run time saves; the expression keeps its ordinary value) | 334 = all nine causes: POSITION 221 (#5512 118, #5381 53, #5763 50), LIST 67 (#5251 28, #5702 28, #5764 11), SPELLING 32 (#5382), RESTORE 12 (#5765), MAGIC 2 (#5766) | `op.c` `Perl_localize` (4769) -> `op_lvalue_flags` (3059) at compile time; `scope.c` `save_*` + `leave_scope` at run time | per position and per target shape: `Pl/Stmt.pm` (`is_local_stmt` 209, `local_shape` 263, `local_paren_unwrap` 353, `local_list_groups` 398, `local_elem_shape` 466, `local_delete_shape` 556), `Pl/Parser2.pm` (`_lower_local_terms` 6705 with the refusal at 6737, `_hoist_local_term` 7143, `_lower_local` 15262, the "unsupported `local` target" dies at 15554 / 16198 / 16232, `_local_drop` 15868), `Pl/ExprToCL.pm` `_local_push_ok` (3958); the run-time save per kind in `cl/pcl-runtime.lisp`: not determined |

**Reading it.**  A: one extent rule per class is a fifth of the operand findings (51 of 243) --
worth doing for the code it deletes and for those cells, and `results/builtins-static.tsv` (with
its toke.c class column) IS its table; the filehandle slot (40) and the call-or-string word (32)
are ONE-RULE candidates of their own, the s543n kind.  B: one rule is two thirds of the set (227),
and one dispatcher shaped like `Perl_amagic_call` would carry 311 of the 332 finding cells.  C: the
family is finite and listed -- nine causes, 334 cells, of which the ternary refusal alone is 118
(ordinary) and the rest rare; port perl's "any target, any position" or list them, with these
counts.

## s553t: the tables as a standing instrument (2026-12-23)

**Run it:** `tools/closed-set/run-all [--jobs N] [--quick] [--record] [TABLE ...]`.  Eight tables, 9,567 cells perl
accepts.  It prints the steering line, one line per table (NEW, FIXED, EMPTY ROWS, EMPTY COLUMNS), and exits 1 when a
cell differs that no line of `causes-<table>.tsv` stands for.  Measured at `--jobs 4` on the shared box: the whole run 9 to 13 minutes with the load (525, 551, 633 and 768 s), `--quick` (a fixed third, 3,192 cells) 163 s.  A table that shows 30 differing cells of ONE row is one
finding, a missing mechanism: that is what the EMPTY line is for.

    CLOSED-SETS: 8,472 of 9,567 cells identical to perl -- the code of MAIN-READY-158, gen v2-21200

| table | the set, x the shapes | cells | identical | EMPTY (at most a fifth identical) |
|---|---|---|---|---|
| builtins (A) | every named operator x its operand spellings | 2,829 | 2,667 | row `fileno`, column `{$fh}` as a handle |
| overload (B) | every overload key x how the class provides it | 1,561 | 1,344 | row `qr`; two copy-constructor columns |
| local (C) | 71 targets x 18 positions | 1,087 | 801 | eight rows, two columns (below) |
| places (D) | 21 kinds of scalar place x 59 ways of writing one | 1,228 | 1,070 | row `lvsub`, column `protoref` |
| hash-readers (E) | 25 hashes and arrays (`%ENV %INC %SIG %+ %-`, a stash, tied, locked) x every operation | 900 | 823 | none |
| list-items (F) | 27 things that give none, one or many items x 23 places a list stands in | 621 | 566 | none |
| decl-sites (G) | a `my` in 41 kinds of place x how it is used (read, `\`, closure, element) | 765 | 696 | none |
| proto-args (H) | 18 prototypes x 52 arguments | 576 | 505 | none |

Set B grew from 777 to 1,561 cells after s543 (s543af, s544a); the figures in the first table of this document are s543's.
The denominator leaves out what `perl -c` refuses: 16 cells in C, 162 in A, 11 in D, 11 in E, 360 in H (a prototype refuses most
wrong arguments).

**What the empty and nearly empty rows say.**
- `lvsub` (0 of 59): a user `:lvalue` sub has no place at all (deferred, `ns-lvalue-subs`).
- `ternelem`, a ternary of elements (12 of 59): #6973.  On s553f's unmerged tree the same row is 46 of 59; the rest is #7100 and a listed difference.
  This is the use the instrument is meant for: one number for a fix's reach.
- column `protoref`, a `\$` prototype (3 of 21), with proto-args' rows `(\$)` and `(\[$@%])`: #6982, #7010.
- proto-args `(+)`, `(*)`, `(_)`: these characters give no scalar context (#7092).
- list-items `eval` that dies or is empty (every column but two, four rows): #6920 (fixed by s553e; 52 -> 0 cells in the round s553r).
- decl-sites `while` / `until` / `for (;COND;)` conditions: one variable for all rounds (#6970).
- the stash row (16 of its cells): the snapshot model, `ns-live-stash-hashes`.
- in C, the spellings `${h{k}}` and `${a[1]}` (#5382), a nested or symbolic item in a `local` list (#5702, #5251, #5764), an element past the end
  (#5765), and the two positions a used `?:` and a deref block (#5763, #5381).
- in A, `fileno`'s numbers (#5759, a representation); in B, `qr` is never dispatched (#5762).  Its column `no overload` (0 of 71) was #5790: when s552i merged, the run printed `FIXED #5790 ... 71 -> 2`, and the two were other causes (#5793, #5762).

**The whole run of the round s553r (2026-12-24, MAIN-READY-162, 9 min at `--jobs 4`): 8,636 of 9,567 (8,472 on -158), NEW 0, FIXED 52.**  By table:
places 1,070 -> 1,125, list-items 566 -> 618, decl-sites 696 -> 734, proto-args 505 -> 534, hash-readers 823 -> 813 (s553f repaired
cells that had counted as identical by accident), builtins, overload and local unchanged.

**The whole run of the round s555z (2026-12-25, MAIN-READY-173, 14 min at `--jobs 4`): 8,651 of 9,567, NEW 0, FIXED 0.**  By table:
hash-readers 813 -> 823, places 1,125 -> 1,130, the other six unchanged.

**Table D grew by three rows (s556b, 2026-12-26, #8209): 24 kinds of place, 1,405 cells perl accepts, 1,299 identical, NEW 0.**  The first 21 rows held only
variables, literal subscripts and variable references, so a place evaluated twice (#7740) passed all of them.  `callelem` (`$F->()->{k}`), `callref`
(`${ $F->() }`) and `sidekey` (`$a[$N++]`) print how often their expression ran.  No cell runs it more often than perl does.  What the rows did find: 12 cells
of `callref` where the dereferenced call answers the VALUE and the write is lost (#8204, rare: an argument, a foreach / map / grep item, `chomp`, `chop`, `undef`,
`pos`, a vivifying `push`, and `->{x} =`, which is loud).  `ternelem` x map / grep are right now (#8141).  With the 177 new cells the whole instrument has
10,973; the sum of the tables' last runs is 9,750 (list-items 620 of 621), not measured as one run.

**New ordinary silent wrongs the tables found:** #7090 (a store that VIVIFIES `$_[0]`, `push @{ $_[0] }, 7`, never reaches the caller's
undefined variable or element) and #7091 (a tied array beside other items is dropped when the list fills an array).  Twenty rare
causes: #7092 - #7111.

**The batched mode.**  A cell alone costs a perl start, a `perl -c`, a transpile and a PCL start; almost all of it is the transpile of the shared
prelude.  So about 50 cells go into one program, with the prelude once; each cell runs in a FORKED child of its own, in its own directory,
between markers on both streams.  What a pack cannot answer for (a missing marker, a compile that fails, a message that names no cell) is asked
again in packs of seven and then alone.  Cells about the process itself (`%SIG`, a pid, END, a child process) are `solo` and never packed.
A clock, a pid and an inode are masked (`digits`).

**The proof.**  Every cell of all eight tables was run both ways and the verdicts compared: 10,127 cells, 25 differed, each explained and
its cause removed (`local` 0 of 1,103; list-items, decl-sites, proto-args 0 of 2,322).  14 in A: the pack put a package block before the shared
subs, which changed one emission fact and brought #5400's lost handle back; the pack keeps the standalone order now.  7 in D: a `my` in a batch's
block sits in a box, the same `my` at file level or in a sub in a raw slot; the cell's body is a sub of its own now, and the difference itself was a bug (#7111).
3 are values no two runs share (a clock; an address modulo 3; a sine whose digits the s543 mask had eaten): masked, or the mask corrected.  1 in E: an endless
`each` over a stash (#7105) that met a different fence; it is bounded now.  Table D, whose cells had changed, was run both ways again on the final tree: 1,239 cells, 0 differ.  Two whole runs of the final tree agree on all 10,127.

**The generator accident of s543.**  55 of set C's 71 "perl refuses" cells were our own broken program: in the string-`eval` template the
substitution of the value also hit the marker word `EVALFAIL`.  Fixed; the position is measured: 61 of its 70 cells agree, nine are
known causes (#5382 #5702 #5251 #5764 #5765 and one refusal perl makes and PCL does not).  The 16 cells still refused are `local %h{"k"}`.  The
other two generators were read for the same accident: none.  Every other standalone cell of the three old tables is byte-identical
to s543's: `diff -rq` of the `cells/` directories written by the old and the new generator names only `*p08_streval*` files.

**Keys.**  Every `#N` in a causes file must be an OPEN task and every `NS:` id must be in `docs/not-supported.md`; `run-all` and
`tools/t/closed-set.t` check it, strictly on main and as advice in a worktree (whose task store is as old as its branch).


## s555e: what each builtin ANSWERS (2026-12-25; the table half of #5804)

**The table.**  `tools/closed-set/builtins-returns.tsv`: 204 rows, 193 of perlfunc's 228 names and 11 file tests, 0 UNREAD.
Per operator: the pp_ function and the source line (perl 5.40.3, the version that runs), the value on success, on failure (scalar, and how
many items in a list), on an undefined or empty operand, and what it sets.  Left out: 35 names that have no failure value (declarations,
quote-likes, loop control, `__FILE__` and its kind).

**The failure value has four conventions in perl**, and each pp_ function names its own:

| convention | in the source | operators |
|---|---|---|
| undef | `RETPUSHUNDEF`, `PL_sv_undef`, a file test's `FT_RETURNUNDEF` | 92 |
| the integer 0 | `SETi( ... >= 0 )`, `PUSHi`, `PL_sv_zero`, the count of `apply()` | 24 |
| `PL_sv_no` ("" that is also 0) | `boolSV`, `RETPUSHNO` | 12 |
| the integer -1 | the system's own number, `index`, `tell` | 10 |

Six die, 58 have no failure value.  `shutdown` has two (undef for a closed handle, 0 for a failing call).  In LIST context 33 of them give the
empty list.

**The reading was checked by running perl** (`builtins.pl returns-check`, 7 s): 349 probes, the kind read from the value's flags.  The first
check disagreed in 12 places: four errors of the reading (`srand(undef)` is the largest integer, not "0 but true"; `index(undef, "a")` is -1),
the rest values of the C library.  Now 0.

**The columns.**  A probe `f1 f2 f3` fails, `u1 u2 u3` gets nothing, `a1 a2 a3` gets an array.  Each is seen through views: `v` the scalar
answer (defined, `eq ""`, `== 0`, the value), `l` the list, `e` whether `$!`, `$?`, `$@` are set, `n` whether the value carries a number
(`$r | "abc"`, the question of #1050).

**The numbers** (`tools/closed-set/run-all builtins`, gen v2-22900, tree of MAIN-READY-175; the same on v2-23000; the table alone):

| | cells perl accepts | identical | differing, all keyed |
|---|---|---|---|
| before the columns | 2,829 | 2,667 | 162 |
| the new cells | 1,229 | 928 | 301 |
| with them | 4,058 | 3,595 | 463 |

The whole instrument was 8,636 of 9,567 (round s553r, on -162).  The other seven tables were not run again; with the new cells the sum is
**9,564 of 10,796**.  The next whole run (`--record`, the round's) is the first that measures it.  No existing row was re-blessed: the 162 keep
their lines (four of them got `shape=^s`, so that they do not take new cells), the 301 have 32 new lines.

**The conventions PCL breaks** (301 cells; perl's convention, then what PCL does):

| convention | builtins | cells | task | reach |
|---|---|---|---|---|
| the failure is the integer 0; PCL undef or "" | chdir exec flock link mkdir rename rmdir shutdown (seek: `PL_sv_no`, PCL undef) | 49 | #5810 | rare |
| the failure is ONE item; PCL's nil is the empty list, so a hash or a list shifts | binmode chdir getc mkdir open opendir rename rmdir seek sysopen syswrite truncate | 29 | #7902 | rare |
| the failure is undef; PCL "" | ten socket builtins, shutdown, socket | 44 | #7903 | rare |
| the failure is NO item; PCL one undef | gmtime localtime | 4 | #7905 | rare |
| an unusable handle sets `$!`; PCL leaves 0 | eleven socket builtins, getc read readdir sysread sysseek syswrite tell | 29 | #7904 | rare |
| an operand is refused; PCL accepts it | seek sysseek (bad whence) 8, alarm rewinddir sleep 9, log 3, kill 4 | 24 | #2941 #7906 #7907 #7901 | rare; **kill sends SIGTERM** |
| the value for nothing | srand study chop | 10 | #7908 | rare |
| a list operand is flat before the call | chmod chown kill | 5 | #5812 | rare |
| `PL_sv_no` is "" that is also 0; PCL's false is "" | seven file tests, close defined eof exists lstat ref stat wantarray | 20 | #1050 | the owner's decision |
| outside the subset: the call dies | chroot ioctl msg* sem* shm* syscall, socketpair's DOMAIN | 66 | NS | -- |
| one builtin's own | mkdir's default mode 1 (**ordinary**), readpipe 2, bless 1, -r 1, sort 2, tie 5, getpwuid 1 | 13 | #7900 #7909 #7910 #7911 #5706 #2463 #2802 | mkdir ordinary |
| not PCL's | undef 2, six name lookups 6 | 8 | DECIDED | -- |

"Reach" was looked for in 14,629 perl files (everyday/, cpan-tests/, the Rosetta corpus, the trees of CPAN-R2, CPAN-R3, CPAN-D2) with line patterns.
A pattern sees the spelling, not a call three subs away: "rare" means none was found.

**Two of perl's own.**  `my $r = undef(@a)` leaves `@a` FULL in perl 5.40.3 (`our $r = undef(@a)` empties it): the assignment is folded into the op
(`OPpTARGET_MY`), and pp_undef then clears only the target.  PCL empties the array, as perlfunc says.  And a failing getpwnam, getgrnam or
getservbyname leaves in `$!` whatever the C library's lookup left there.

**One mistake of the instrument, found by its size.**  In the first run 115 of 119 array cells differed.  The tail of a cell prints the modes of the
setup's files, and the setup's own `mkdir "d1"` is #7900.  The tail now shows the owner bits of `d1`; `mkdir`'s cell keeps the full mode.

**#1050 beside the integer 0.**  20 cells differ ONLY because PCL's false carries no number (`$r | "abc"` tells; `-B -d -f -l -r -t -z`, `close`,
`defined`, `eof`, `exists`, `lstat`, `ref`, `stat`, `wantarray`).  They are the owner's decision and no fix batch touches them.  In 49 cells (#5810) the VALUE
is wrong: perl gives 0, or for seek "", and PCL prints another string.  15 of the 49 are the same number view seen a second time.

**The proposal (text only, for #7672).**  Two columns beside each builtin's arity in the class table (`Pl::PExpr::Config::%KEYWORD_TOKE` has the parse
half): `fail` (UNDEF, 0, NO, -1, DIE) and `fail-list` (one item, or none).  Both are read already.  One runtime wrapper applies them: an arm
answers its value or "failed", and never writes its own false.  #7672 also asks for an `args` column (where the flat list starts); **the
array column does not support it**: 5 cells in one task, below that design's own bar of about 15.  The failure value does: 126 cells, 29 builtins.

**The batches, in this order:**

1. **Harm first, no wrapper** (#7900 #7901 #7907, with #5812 #7908): `mkdir`'s default mode is the only ordinary one, `kill` of an unknown name ends
   processes, `log` of a negative leaks a Lisp number.  One line each; #5812 is one flattening step in three functions.
2. **The failure value by data** (#5810 #7902 #7903 #7905; 126 cells, 29 builtins): the wrapper.  It is the structural batch: four tasks are one cause.
3. **`$!` for a handle that cannot** (#7904, with #2941 and rewinddir of #7906; 41 cells, 20 builtins): one helper that finds the handle or sets
   EBADF / ENOTSOCK, in place of the "no handle" exit of each function.

The rest (#7906's other half, #7909 #7910 #7911) waits; #7909 belongs to #7461.

**What the wrapper costs.**  One test for nil on success, a constant on failure; not measured.  The measurement to take, on the batch's
tree against its base: two million `seek($fh, 0, 0)` and two million `binmode($fh)` in a loop (the cheapest builtins it would wrap), five interleaved runs
of each, alone on the box, and the board's RUN phase (`tools/board-timing.pl --run`) once.

**Not measured.**  A failure that needs another machine state (a full disk, a dead peer, a signal in the middle) has no probe.  35 names have no row.
The table reads perl 5.40.3; the local 5.40.2 tree was compared (pp*.c, doio.c, doop.c, av.c are the same bytes, sv.c is not; only `bless` cites it).
A tied, magical or overloaded operand is not an axis of these cells.  `defined(close $c)` answers as perl does in the four `close` probes: #632 may be stale, look before
fixing it.

## s555ae: the ninth table, `tap` (2026-12-27; #7671 shape B)

**Test::More's functions and Test::Builder's methods, by the route a program reaches them on** (`tools/closed-set/tap.pl`,
752 cells): a named call, `&ok;` over the live `@_`, a reference, a glob alias, the full name, a package that imported nothing,
an import list, an import at run time, the program's own sub, `local *NAME`, a redefinition; for the methods, the kind of call.
A cell's answer is the TAP text, STDERR, the value returned and the exit status.  Two axes at once, because the bugs were in
the pair: each function was right by its name and wrong by some other route.

**Before (MAIN-READY-186): 344 of 750 cells identical** (208 loud, 198 silent).  **After: 725 of 752, and the 27 have a cause**
(`causes-tap.tsv`):

| cells | cause |
|---|---|
| 12 | a package's own sub imported over Test::More's: perl warns `Prototype mismatch`, PCL announces the call it parsed (#2610); STDOUT is perl's |
| 8 | the text of a failing `new` names a place inside PCL's own Test/More.pm (#9061; 7 cells under #8301 until s557t, when the `alias` cells became calls) |
| 3 | an undef operand of `cmp_ok`: perl's Test::Builder itself warns `uninitialized` (ns-warnings) |
| 2 | an uncaught die under `runpcl`: SBCL's load line stands before perl's (#1595) |
| 1 each | `depth` of Test::Tester (ns-caller-fidelity), three methods only the Test2 stack has (ns-tap-layer-rare), `is_fh` of an IO object (#7524) |

**It found a regression of its own batch.**  The sweep had moved nothing and the guard files were green, and a failing subtest named a
line of PCL's `Test/Builder/Extra.pm` as its place: `local` on a glob alias of `$Level` does not reach the original (#8230).
No instrument that reads only STDOUT sees that; the table compares STDERR.

**A new flag, `cached`** (with `solo`): the cell runs through `pcl` and not `runpcl`.  A program that loads the Test2 stack
transpiles it on every `runpcl`, 60 to 200 s; one warm-up at `gen` and the module cache make it a few seconds.

**The sum is 11,548 cells in nine tables** (10,796 + 752).

## s556s1: what a bare WORD is (2026-12-27; the table `barewords`, #7073)

`tools/closed-set/barewords.pl`: 27 rows, WHAT IS KNOWN of a word (nothing, in four spellings; a sub above, in four spellings and three prototypes;
a constant; a sub only below; another package's sub; an import by glob; an open handle; a handle and a sub; a package; a package and a sub; a
builtin of arity 0, 1 and list), x 108 SLOTS (an operand, an operator's side, a list element, a statement, `=>`, a subscript, print's slot, a
builtin's handle slot, a user's `*` slot, filetest and stat, class of bless / tie, invocant, indirect object, sort, `{`, label), some also under
`strict`.  Every cell prints the value AND how often the sub ran, so a call that perl does not make differs though the value agrees.  perl accepts
3,241 of the 3,828 cells.

    BEFORE (d713f3330, v2-25300): barewords: 2,656 of 3,241 identical (585: 286 loud, 285 silent, 14 dropped statements)
    AFTER  (s556s1, v2-25650):      barewords: 3,038 of 3,241 identical (203: 86 loud, 117 silent, 0 dropped statements)
    s556j (v2-25800):               barewords: 3,056 of 3,241 identical (#5701 17 cells, #6698 one)

## s556m: the operator matrix, whole (2026-12-27, #8539)

**The set is perl's operator table, x the VALUE an operand holds, x the context.**  238 operators (the 291 with operands less the 53
that the tables or a ruling leave out), 30 values, 7 contexts: void, scalar, list, boolean, inside a string, assigned to, `local`.
The lists and the generator are `tools/closed-set/OpMatrix.pm`.  One operand: every value in every context.  Two: every pair of values, the context along
the diagonals.  Three and four: an affine plane, in which any two operands meet in every pair of values.  99,563 cells, of which perl refuses 576.

**Run it.**

| command | what | time at `--jobs 4` on the shared box |
|---|---|---|
| `tools/closed-set/op-matrix.pl leg STATE`, again until `ALL DONE` | the whole table; an operator is written when its last cell is in | 75 minutes in three legs; 1.9 CPU-hours |
| `tools/closed-set/op-matrix.pl keys STATE` | every differing cell to its cause (`op-matrix-keys.tsv`), the number per operator, the causes in the order of the cells they close; exits 1 on a cell without a key | 20 s |
| `tools/closed-set/op-matrix.pl show STATE OP [REGEX]` | the differing cells with both answers | |
| `tools/closed-set/run-all op-matrix` | the STANDING table: a fixed sixteenth (by a hash of the cell's id) and at least three cells of every operator, 6,952 cells; `--quick` takes a third of them | 9 minutes (`--quick` 4.5), both tables |
| `tools/closed-set/run-all op-alias` | the operators' results as `foreach` items that are written, 1,640 cells | with the above |

`baselines/op-matrix.tsv` is the whole run, blessed: one `OP` line per operator, and the differing cells by operator and key.  It is taken again after a
round that closed several of its causes; `causes-op-matrix.tsv` and `causes-op-alias.tsv` list the standing tables' cells one by one.

**Since then** (s557y, #1427): an unknown open mode and a tie with no constructor die as perl's do.  Run again whole: `open` 252 -> 861 of 960 cells identical, `tie` 25 -> 894 of 929; `sysopen` 536 -> 510 of 961, because 26 cells had matched on the wrong die (access mode 3) and now show ns-strict-refs.  Causes 3 and 5 below are closed.

**The numbers** (generation v2-25650 for 78 operators, v2-25150 for 157, v2-25400 for 3):

| | cells | |
|---|---|---|
| perl accepts | 98,987 | |
| identical | 85,663 | 86.5 % |
| differing, ruled (`NS:`, `DECIDED:`) | 5,932 | |
| differing, an open task or a `ROW:` | 7,392 | |
| without a key | 0 | |
| **identical or ruled** | 91,595 | **92.5 %** |

**138 of 238 operators are done** (every cell identical or ruled); 106 of them have no differing cell at all.

**A key of its own: `ROW:<slug>`.**  A rare new cause is no task (the details plan, 1c (3)).  It is a comment line of `op-matrix-keys.tsv` with a one-line reproducer,
what perl prints and what PCL prints, and its rule uses the slug as the key.  `run-all` and the tests check that a used slug is described.

**The causes, by the cells each closes** (the first twenty; all of them: `op-matrix.pl keys`):

| | cause | cells | silent | operators | read |
|---|---|---|---|---|---|
| 1 | NS:ns-strict-refs | 4,715 | 4,715 | 20 | 32 |
| 2 | #8538 | 1,733 | 0 | 29 | 44 |
| 3 | #2463 | 899 | 0 | 1 | 4 |
| 4 | #5813 | 882 | 882 | 5 | 4 |
| 5 | ROW:open-with-a-mode-perl-does-not-know | 690 | 24 | 1 | 8 |
| 6 | NS:ns-integers-unbounded | 689 | 633 | 38 | 32 |
| 7 | #661 | 359 | 359 | 16 | 4 |
| 8 | ROW:system-call-number-out-of-range | 340 | 126 | 9 | 16 |
| 9 | #1829 | 266 | 266 | 2 | 4 |
| 10 | NS:ns-number-flag | 263 | 201 | 4 | 4 |
| 11 | #5161 | 262 | 262 | 13 | 12 |
| 12 | ROW:read-looks-at-the-handle-first | 256 | 256 | 2 | 4 |
| 13 | #1683 | 180 | 180 | 1 | 4 |
| 14 | ROW:weaken-of-no-reference | 180 | 180 | 2 | 4 |
| 15 | ROW:syswrite-looks-at-the-offset-first | 176 | 0 | 1 | 4 |
| 16 | #7853 | 155 | 155 | 8 | 12 |
| 17 | ROW:vec-size-checked-first | 83 | 0 | 1 | 4 |
| 18 | DECIDED:ref-address | 82 | 82 | 7 | 12 |
| 19 | #1391 | 69 | 69 | 2 | 8 |
| 20 | ROW:a-failed-open-makes-no-handle | 66 | 66 | 3 | 4 |

"Read" is how many of the cause's cells were read with both answers in the last pass over the finished rules (four of every rule, spread over its cells); before
that, up to six cells of every signature of every operator were read to write the rules.  The other cells carry the key by the rule.

**The new ordinary one: #8587**, fixed by s556f before this batch ended.  `open(my $fh, '<', $file)` with an undefined `$file` succeeded, in every mode: PCL
took the variable for the literal `undef` and opened perl's anonymous temporary file, so the `or die` never fired.

**Against the study's generator** (`docs/details-plan-s556.md` 5): the `foreach` alias is a table of its own; no plain reference goes into an operand that is
read as a number or an address; an operand that takes a word of its own (an open mode, a pack template, a printf format, a class) also gets one legal word;
runs of more than eleven digits are broken with `_`, because the address mask had hidden every 64-bit result; string ranges of a million items are skipped.

**Two cautions of the instrument.**  An answer can depend on the other cells of the batch, because the compiler keeps an undefined `my` raw in one program
and in a box in another: the whole and the `--quick` run agreed on every common cell of `op-matrix` but not on two of `op-alias` (`utime`, which is #5760, and
`aslice`); those two run alone.  And a group of operators is a process of its own (`leg` starts it): the transpile servers of `ClosedSet.pm` (one a worker, 50 MB)
live as long as the process that asked for them, and a leg that ran every group itself held 88.

**What it does not see**: warnings (cells that differ on STDERR alone are counted identical), the SPELLING of an operand (every value sits in a `my` variable, in
`$1`, in `$_` or in a constant), and two operators together.


## s556t2: what a `use` line tells the parse (2026-12-27; the table `import-facts`, step zero of #7300)

**The question.**  perl reads a line after the `use` lines above it have RUN, so the subs, prototypes, constants, replaced builtins and hints they install
decide how it is read.  PCL reads the file first and learns those facts through separate doors (#7300).  Which door knows what, and where is "not known" taken for
"no such fact"?

**A cell** is a directory: `main.pl` and its one or two modules.  perl runs it once, PCL TWICE in a cache directory of the cell's own (cold, then warm).
NAME = the fact (34), SHAPE = how the module installs it (29) . where the `use` line stands (12) . how the module is found (4).  The whole product is about 47,000
programs.  The cut: every fact x every how; every fact x every place and every way to be found, for an Exporter module and for a hand-written `import`;
and the other three pairs of dimensions for three witnesses, `($)`, `(&@)` and `()`.  So every PAIR of values of two dimensions that can be built is there.  Left out: a rare fact installed in a
rare way at a rare place.  `warnings` has no row: PCL does not model `use warnings` (#221), so no cell could tell whether the import was read.

**The run** (2027-01-01, the code of MAIN-READY-205, `7aa741af2` = main `8ebe94417` + this table, v2-25950; 2,637 cells, perl refuses 54):

| | cells |
|---|---|
| identical on the first run | 1,753 of 2,583 |
| identical only on the second run, or only on the first | 0 |
| wrong, then right with `--ask-perl-about-imports` | 207 |
| wrong with it too | 623 |
| of the 830 wrong: announced by the run-time detector / silent / dies / dropped statement | 395 / 346 / 68 / 21 |

The first run, on MAIN-READY-199 (2026-12-27), had 1,593 identical.  Between the two s556g closed #8659 (a `use` inside a `use`) and #3201 (`$FindBin::Bin`): 163 cells turned.
Three went the other way: with `$FindBin::Bin` the module was not found and PCL's guess was right; it is found now, and they fail as the same cells do with `use lib DIR`.

**There is no sidecar door.**  #7300 counts five doors, one of them "the learned sidecar".  It does not exist: #3024 is open, and the module cache keeps
what the text scan found and nothing a run learned.  The table says the same: not one cell of 2,583 changes between the cold and the warm run.

**The door map** (at the file's top, `use lib DIR`; c = known to the text scan, A = only when perl is asked, - = never, . = no such cell):

| fact | Exporter in four ways, a literal BEGIN or string-eval definition, a stub for AUTOLOAD, `List::*` `POSIX::*`, PCL's shims | own `import` assigning `*{"${c}::f"}` | glob at file level; `@EXPORT = @Other::EXPORT` | glob loop over names | `export_to_level`; an `import` that calls another's | a second package in the file; `IO::*` `File::*` `Carp::*` `Exporter::*` | `set_prototype` |
|---|---|---|---|---|---|---|---|
| a sub called with a list, bare, `f or 3`; `()` before `/` `<` `=>` | c | c | c | c | c | c | c |
| `($)` `(_)` `(;$)` before `$x, 5` | c | c | c | c | c | c | - |
| a block; `($)` and `($$)` with an array; `\@` `\[$@%]` `\&`; `()` before `+` | c | c | c | A | A | - | - |
| "it is a sub" before `$x, 5`; bare `(_)`; `(*)`; `-NAME` | c | A | - | A | A | - | - (`(_)`, `(*)`) |
| a replaced `time`, `open`, `die` | c | - | - | c | - | - | . |
| a replaced `hex 10, 5` | - (#781) | - | - | - | - | - | . |
| hint: `say`, signatures | . | c | . | c | c | c | . |
| hint: `utf8` | . | c | . | c | c | - | . |
| hint: `strict` | . | - (#6697) | . | - | - | - | . |

Two exceptions: a constant made by `constant->import` in a BEGIN block, a loop or a string eval is A before `+` and after `-`; `*CORE::GLOBAL::NAME` in the module is - for every builtin (#8830).
The first two rows are c where the scan knows nothing too: there PCL's guess for an unknown word happens to be perl's answer.  `(f $x, 5)` under `($)` is right because PCL
reads `$x->f, 5`.


What it says, by how the module installs the fact:

- **Known to the scan**: `@EXPORT`, `@EXPORT_OK`, a tag, `use Exporter 'import'`, a BEGIN-block or string-eval definition with a literal name, a stub for AUTOLOAD, PCL's own shims.
- **Seen, then dropped** (97 cells): a hand-written `import` that assigns a glob, a glob at file level, `our @EXPORT = @Other::EXPORT`.  The scan holds the prototype, but nothing
  records that the name is exported, and the merge lets only some prototypes through (a `$`, `@`, `%`, a reference, a block, `()`).  "This is a sub", `(_)`, `(*)` and every
  replaced builtin are lost there.  Asking perl is no cure for the last two forms: the line counts as resolved, so perl is never asked.
- **Never seen** (209 cells): a glob loop, `export_to_level`, an `import` that calls another module's, a package inside another file, `set_prototype`.  Asking perl cures 84 of the 100 cells of the first three.
- **Refused by NAME**: a user's `IO::*`, `File::*`, `Carp::*`, `Exporter::*` module (#8656); `List::*` and `POSIX::*` are read.  These are not asked about either:
  `use_unresolved_reason` answers "resolved" for a skipped module.

And by the place of the line (all hows):

| place | identical | silent | announced | dies or dropped | why |
|---|---|---|---|---|---|
| top | 768 of 1,105 | 80 | 242 | 15 | the map above |
| in a block / after `no M` | 108 of 142 each | 6 | 27 | 1 | as at the top |
| after `package` | 95 of 142 | 5 | 27 | 15 | as at the top; a word before `$x` dies there |
| BEGIN { require; import } | 105 of 142 | 10 | 25 | 2 | replaced builtins (#2053) and `utf8` are not read there |
| the call in a string eval below | 128 of 142 | 14 | 0 | 0 | replaced builtins do not reach the eval |
| the `use` itself in a string eval | 56 of 142 | 86 | 0 | 0 | the eval's compile looks in PERL5LIB only, not in the program's `use lib` or -I |
| inside another `use`'s argument | 108 of 142 | 21 | 0 | 13 | as at the top, but the detector does not speak there |
| the call in another package | 26 of 98 | 33 | 37 | 2 | #8652 |
| `use M ()`, bare call | 99 of 130 | 0 | 2 | 29 | without strict an unknown word before an operator |
| `use M ()`, `M::f ...` | 118 of 134 | 4 | 8 | 4 | as at the top |
| `require M;` `M::f ...` | 34 of 122 | 81 | 0 | 7 | the reverse error: PCL HAS the fact, perl does not (#4324) |

`use lib "$FindBin::Bin/..."`, `-I` and PERL5LIB: 121, 121 and 123 of 162 identical; the way the module is found no longer matters.

**Where "not known" is silent.**  Of the 830 wrong cells 395 are announced.  The detector never speaks in a string eval (100 cells), nor inside the argument of a `use` line, nor for a missing hint, a replaced
builtin installed under `CORE::GLOBAL`, `-WORD`, or a word before `$x`.

**The causes** (`causes-import-facts.tsv`, 830 cells, none without a key):

| key | cells | of them silent | what |
|---|---|---|---|
| #8656 | 188 | 48 | modules skipped by name |
| NS:ns-begin-installed-parse | 161 | 0 | installed by running code; every one announced |
| #4324 | 88 | 81 | `require` merges the module's facts |
| #2610 | 76 | 0 | `set_prototype` |
| ROW:eval-use-of-an-unfound-module | 72 | 72 | rare |
| #8652 | 64 | 27 | the other package |
| ROW:unseen-sub-before-scalar | 39 | 15 | rare: `(note $x, 5)` is read as `$x->note` |
| #6698 | 32 | 32 | `-WORD` |
| ROW:unknown-word-before-an-operator | 24 | 0 | rare |
| ROW:use-line-without-the-detector | 21 | 12 | rare: a running-code prototype inside a `use` line's argument |
| #6697 | 24 | 24 | strict from an import |
| #781 | 17 | 17 | a replaced named unary takes one argument |
| #2053, ROW:eval-without-the-overrides | 8, 8 | 3, 8 | replaced builtins |
| **#8830** | 4 | 3 | new, ORDINARY: a used module's `*CORE::GLOBAL::time = ...` (the mock-clock idiom) |
| two more ROW: lines | 4 | 4 | rare |

Which merges first is in #7300.  **The instrument:** `import-facts.pl doors DIR RUN OUT` prints the map again; `run-all` does not ask perl.  A cell compiles its modules
anew, so the table costs about two seconds of one core a cell: 1,955 s at `--jobs 4` on a busy box, about a third of that with `--quick`.  All thirteen tables, run whole on 2027-01-01 on MAIN-READY-205: 22,451 of 26,109 cells identical, NEW 0, 2,663 s at `--jobs 4`.

**An accident of the instrument.**  A cell's cache directory is part of the name of its transpile server (`PCL_XSERVER`), so the first full run left one server of 50 MB per
cell alive, 139 before it was stopped.  A twice-run cell now has no server, and every `run_batched` call ends the servers it started.


## s557n: the grammar of a term (2027-01-01; the table `term`, #7670)

**The question.**  What is one term to perl, and does PCL read the same one?  perly.y has four rules for it: what follows a term, what a run of `$` `@` `&` `*`
binds to, what a block in term position is, and which word is the object, the handle or the comparator and where its arguments end.

**A cell** is one statement.  Its NAME is the row with the part it belongs to (`chain` `two` `block` `front` `indir` `handle` `after`), its SHAPE the column.  The parts are the
seven tables of `docs/term-reducer-design-s557.md` section 2 in one file.  The generator asks perl which cells compile and live; the others are no cells.
Against the design's 4,407: 268 perl dies, 47 noise (addresses) and the cells of `_` after `-M` are out, and 100 are new, what may stand where perl expects a term after an object (`new C * 2`, `new C <FH>`).

| tree | cells | equal | loud | silent |
|---|---|---|---|---|
| base (main `100202923`, the code of MAIN-READY-206) | 3,948 | 2,716 | 1,076 | 156 |
| step 1: a cast is part of the term (#9070 #8202) | | 2,763 | 1,066 | 119 |
| step 2: where a call's arguments end (#8053 #6309) | | 2,993 | 855 | 100 |
| step 3: the cast run has one reader (#7521 #7781 #5700 #6601) | | 3,149 | 724 | 75 |
| the same base and the same tree over s556j (MAIN-READY-207) | | 2,731 -> 3,164 | 1,076 -> 724 | 141 -> 60 |
| step 4 (s557r): a block in term position (#1952 #2096) | | 3,348 | 540 | 60 |
| step 5 (s557r): the slot of a list operator (#5621 #5622) | | 3,413 (two of them s557v's) | 478 | 57 |

No cell got worse at any step.  s556j (#5701, `print WORD;`) cures the 15 cells of the last line by itself.  The rest is keyed in `causes-term.tsv`: the block in term position and the slots (steps 4 and 5 of the design), `new $obj` (ns-indirect-object-scalar, 274 cells), and nine rare rows described in the file.

**What it does not see**: `my` variables (the cells use globals, so the raw slots are not crossed), `strict`, three chain steps and more, a term inside a string.

## s557u: the punctuation variables in a literal (2027-01-01; the table `interp-punct`, #7650)

31 punctuation characters x `$` and `@` x 17 places in a text or a pattern (`tools/closed-set/interp-punct.pl`): 1,052 cells, of which perl accepts 947.
Before the batch 805 were identical, and the 142 others nearly all silent; after it 941.  The six left are #9240: perl dies on `"$&->[0]"` and on `qr/a@$u/` with `$u`
undefined, PCL reads nothing.  One table of characters in `Pl/InterpScan.pm` (`%PUNCT_NAME`) closed the rest: seven places had each listed the characters they had met.
