# The detector's first measurement (s513d, 2026-10-09): where a parse fact only running code produces would have changed a value

**Question (the USER, s510):** "can we recognize when we will fail because of that problem?" -- the class of Perl programs
where a sub, or a prototype, exists only after BEGIN-time code ran (brian d foy's `*{$name} = COND ? sub ($) {…} : sub ($$) {…}`,
merlyn's `BEGIN { eval "sub zany ();" }`, `set_prototype` in BEGIN, `BEGIN { Module->import }` with a computed list, a displaced
built-in), which a static transpile parses before anything has run.  Task #2610; the design sketch is in that task; the review
that ranked it is `docs/static-parse-limits-review-s512.md`.

**Answer (this measurement):** yes.  The compiler can record how it parsed every bareword call, the runtime knows every place a
sub gets a name and whether the unit is still in its compile phase, and the two disagree in a countable set of places.  Run over
PCL's four test populations the disagreement is **374 distinct call sites from 69 names**, and reading them by shape says that the
commonest member is harmless, two members are real, and one is instrument noise that points at a registry gap.

**Ruling (the USER, 2026-10-09 09:1x):** the detector's reaction is a FLAG -- an error message on stderr with the run continuing,
or a die.  Not scheduled yet.  The log-only instrument below stays as built.

## 1. The instrument (s513d, log-only, off by default)

- `PCL_DETECT_TABLE=1` at transpile time: every program or module unit (never a string eval's) carries, right after its
  `(in-package :pcl)`, one form `(p-eval-always (pcl::p-detect-table UNIT CALLS DEFS))`.  CALLS is every answer the prototype
  lookup gave at a call site: `(PKG NAME STATEMENT-LINE KIND)` with KIND in the closed set `builtin` / `proto:<text>` /
  `list-call` / `unknown` / `method`; DEFS is the unit's own definitions with their prototypes.  Without the switch the emission
  is byte-identical (an emission row in `Pl/t/detect-01.t` says so).
- `PCL_DETECT_LOG=FILE` at run time: `%p-note-sub-install`, the one hook every install site already calls (`p-sub`, the
  glob-assign CODE arms, the glob-copy CODE slot, `set_prototype`), compares -- while a table is active and the unit's compile
  phase is not over -- the installed sub's prototype with the KIND assumed at every call site of that name whose statement line
  is after the install, and appends one line per disagreement:
  `unit \t name \t install-line \t install-kind \t call-line \t assumed-kind \t installed-prototype`.
- Cost: nothing on any hot path; the comparison runs only when a sub is installed during a compile phase and a table exists.
- Guard `Pl/t/detect-01.t` (11 rows): foy's example, merlyn's example and `set_prototype` in BEGIN log exactly one line each; a
  plain program logs none; the program's output is identical with and without the switches.

## 2. Method

Each population was transpiled and run with both switches set and a FRESH module cache (`PCL_CACHE_DIR` pointing at an empty
directory per population), so every module's table was emitted and registered:

| population | what it is | log lines | distinct (unit, name, call line) | distinct names | distinct units |
|---|---|---|---|---|---|
| gate | PCL's own regression suite, `Pl/t/` (291 files) | 185 | **53** | 18 | 8 |
| sweep | perl's own tests extracted, `perl-tests/` (108 files) | 107 | 107 | 2 | 1 |
| everyday | the 122 ordinary programs, `everyday/` | 205 | 99 | 24 | 10 |
| CPAN board | the board's distributions' `t/` files | 1,308 | 115 | 25 | 18 |

Lines exceed distinct sites because a module's FASL build registers its table at compile time and again at load.  Under the
instrument the sweep reads TOTAL 18,740 and EVERYDAY 114 of 122, both equal to main: measuring changes nothing.

Each site was then classified by the agent's `classify.pl` on the token after the name at the call line, by rule 12's VALUE
boundary: **SAFE** (the next token cannot start an argument and the installed prototype takes none the old parse would have
given differently), **RISK** (an argument follows, or a built-in was displaced), **PAREN** (`NAME(...)`: the argument list is the
same, only a slot's context can differ), **METHOD** (`->NAME`: no parse effect), **UNREAD** (the unit is gone -- the gate's test
programs are temp files -- or the line does not name it).

| population | SAFE | RISK | PAREN | METHOD | UNREAD |
|---|---|---|---|---|---|
| gate | 20 | 1 | 0 | 0 | 32 |
| sweep | 0 | 0 | 26 | 28 | 53 |
| everyday | 27 | 22 | 16 | 0 | 34 |
| board | 16 | 50 | 10 | 0 | 39 |

## 3. The five shapes, with the verdict per shape

1. **Computed-name `()` constants glob-installed in BEGIN** -- the bulk of the gate, everyday and the board: core File::Path's
   `_IS_VMS` / `_IS_MSWIN32` / `_IS_OS2` / `_IS_MACOS` (installed at its line 42 by a loop over a list of names), Sub::Quote's
   `_CAN_TRACK_BOOLEANS` / `_CAN_TRACK_NUMBERS` / `_HAVE_HEX_FLOAT` / `_HAVE_IS_UTF8`, `Moo::sification::_in_global_destruction`,
   IO::Socket::UNIX's `AF_UNIX` / `SOCK_STREAM` / `SOCK_DGRAM`, Text::Wrap's `REGEXPS_USE_BYTES`, and the gate's own fixtures
   (`_T_AAA`, `_T_BBB`, `amb`, the `LOCK_*` constants of a fixture).  The compiler assumed `unknown` (a bareword string in operator
   position) where perl has a nullary constant.  **Harmless at every readable site**: the sites are `if (_IS_VMS)`,
   `_IS_MSWIN32 ? … : …`, `return _IS_VMS;` -- a bareword string "File::Path::_IS_VMS" and the constant's value are both true or
   both false there.  A program that did `_IS_VMS + 1` would be wrong.
2. **A displaced built-in** -- REAL: core File::Copy's `BEGIN { eval q{ use Time::HiRes qw( stat utime ) } }` (everyday: 14
   `stat` + 3 `utime` sites, assumed `builtin`, installed `(;$)` / `(@)`; `copy`/`move` keep integer timestamps under PCL where
   perl keeps fractions); Sub::Uplevel's `*CORE::GLOBAL::caller = sub (;$) {…}` in BEGIN (board: 18 sites in its own t/ files);
   a gate fixture's BEGIN-imported `unlink`.
3. **A prototyped sub from a computed export list** -- REAL: Capture::Tiny's `t/lib/Cases.pm` does `use Capture::Tiny ':all'`
   where `@EXPORT_OK = keys %api` and the subs are glob-installed (`capture {…}` / `tee {…}` with `(&;@)`; board: 60 sites, 36 with a
   block argument -- the five board test files that fail today, #1509); Getopt::Long's `GetOptionsFromArray` imported into main
   (everyday, PAREN).
4. **Fcntl tag constants** in one everyday program (`use Fcntl qw(:DEFAULT :flock :seek :mode)`; `O_WRONLY | O_CREAT | O_EXCL`,
   `LOCK_EX | LOCK_NB`): the classifier says RISK because it does not list `|` as a safe follower; read by hand they are SAFE and
   the program is identical to perl.
5. **Instrument noise -- and a registry gap behind it.**  92 of the sweep's 107 sites are `Math::BigInt::modify`, recorded as
   `assumed proto:() installed none`, plus `Math::BigInt::blessed` / `Math::BigFloat::blessed` (`use Scalar::Util qw< blessed
   refaddr >`, every site `blessed(...)` = PAREN, harmless) and, on the board, Text::Balanced's `extract_*` recorded as
   `assumed proto:;$$ installed none`.  "Installed none" against a source that plainly says `sub modify () { 0; }` and
   `sub extract_delimited (;$$$$)` means the RUNTIME's prototype registry (`%pcl-sub-prototypes`, what `prototype()` reads) has
   no entry for a definition the compiler read correctly -- the same gap #2961 found for Getopt::Long.  Here the compiler is
   right and the registry is incomplete: the detector reported a disagreement, which is its job, but the fix is in the
   registration path, not in the parse.

**What this says for the die-vs-announce question:** working programs DO trip the detector -- every population loads File::Path
or Sub::Quote through Moo -- and the commonest member is harmless at every readable site, while the two real members (a displaced
built-in, a computed export list) run correctly in their own suites today except for Capture::Tiny's block-form calls.  A DIE on
every event would therefore kill File::Path, Sub::Quote and Moo users in every population; an ANNOUNCE costs nothing and names the
site.  Hence the flag.

**s513g: what moved.**  Shapes 1 and 3 got FACTS OVERLAYS (#2878, `lib/PCL/Facts/`, `shipped-modules.md` "Facts
overlays"): File::Path, Sub::Quote, Moo::_Utils (the module that installs `_in_global_destruction`), IO::Socket::UNIX,
Text::Wrap, Capture::Tiny.  Re-measured the same way (both switches, a fresh cache per population, on gen v2-5284), distinct
sites BEFORE -> AFTER: **gate 53 -> 7, sweep 107 -> 107, everyday 99 -> 46, board 115 -> 31** -- every overlaid name is GONE
from every log (none reappears as "installed differs").  Shape 4 also left (gate `LOCK_*`, everyday `O_*`/`LOCK_*`/`SEEK_SET`)
and the gate's BEGIN-imported `unlink` with it: an import list's `:tag` now expands through the module's `%EXPORT_TAGS`
(generic, not an overlay).  The residue is exactly the rest of the table: the gate's own detector fixtures (`_T_AAA`,
`_T_BBB`, `amb`), shape 2 (File::Copy's `stat`/`utime`, `CORE::GLOBAL::caller`), shape 5 (Math::BigInt/BigFloat
`blessed`/`modify`, Text::Balanced `extract_*`) and Getopt::Long's `GetOptionsFromArray` (PAREN).  Capture::Tiny's five
#1509 files now compile their `capture { ... }` calls and stop on the next cause, #3023 (SEEK_END on a File::Temp handle).

## 4. Limits, said plainly

- The call line is the STATEMENT's line as `Pl::Environment::parse_site` publishes it; inside a fragment re-parse it is relative
  to the fragment, so some events are misplaced (above or below the install) and about 35 % of sites are UNREAD by the
  classifier (the gate's programs are also temp files, gone by the time the classifier runs).
- Method-name questions the parser asked are recorded too (class 5's `->modify` sites, METHOD, no parse effect).
- `CORE::GLOBAL` overrides of names the compiler never asked about are not seen (the table holds call sites, not names).
- The sweep population is perl's test files, whose only two names are both Math::BigInt's: perl's own tests rarely install subs
  at BEGIN time by computation.

## 5. Where the data is

The raw logs (`detect-{gate,sweep,everyday,board}.log`, the first-run `detect1-*.log`, `classify.pl`, `m2610.txt`) are in the
s513d agent's scratch (`.claude/worktrees/agent-a32d9284777ba37b9/scratch/s513d/`, not under version control); the deduplicated
per-site tables and the classifier's output are in `~/pcl-agent-scratch/s513/review/detector-report/`.  The appendix below is
the durable copy: the gate's 53 sites in full, and the per-name tables of the other three populations.

## 6. Production mode (s514d): the FLAG, and what it prints per population

The USER's ruling became the default (ir-spec §9.3c): every program and module
unit carries the table, and a disagreement is ANNOUNCED once per call site per
process on stderr (`PCL_DETECT=die` dies trappably, `=off` is silent, `=log`
keeps §1's line) -- the default from s514d until the USER ruling of 2026-10-11
(§7: the default was `off` from s515; §9: `announce` again since s516a).  The known-harmless shapes are never announced: shape 1 (a
nullary `()` sub where the compiler read an unknown bareword term) and shape 5
(a call parsed against the unit's own definition's prototype that the registry
lost).  Cost of the table: warm one-liners interleaved best-of-10, base vs
tree, `print 1` -0.6 %, `use Moo` +0.7 %, `use File::Path` +1.1 % (noise; the
lists stay constant data until a unit's first comparison).

Measured as §2 measured (a fresh `PCL_CACHE_DIR` per population, gen v2-5584 on
main d8936ef7 + the batch), with `PCL_DETECT=announce` and `PCL_DETECT_LOG`
naming a file the announcer also copies each line into:

| population | stderr lines (all processes) | distinct sites | names | units | s513d distinct (§2, every shape) |
|---|---|---|---|---|---|
| gate (303 files) | 206 | **71** | 8 | 5 | 53 |
| sweep (108 files) | 17 | **17** | 2 | 2 | 107 |
| everyday (122 programs) | 32 | **32** | 3 | 2 | 99 |
| CPAN board (14 dists) | 63 | **63** | 4 | 7 | 115 |

Everyday: **2 of 122 programs gain a stderr line** (modules/File-Compare-Copy,
modules/Math-BigInt-BigFloat); no stdout or exit status moves (EVERYDAY 115 of
122 either way).  The sweep's verdicts are unchanged (TOTAL 18,741, GATE clean).

What is announced, by shape:

- **Shape 2, a displaced built-in -- REAL.**  everyday: File::Copy's `stat` (14)
  and `utime` (3) (`BEGIN { eval q{ use Time::HiRes qw(stat utime) } }`);
  board: Sub::Uplevel's `CORE::GLOBAL::caller` (18).
- **A module's own prototype the COMPILER did not import -- the new largest
  class.**  The import reached the runtime with its prototype, the parse did
  not: Encode's `decode` / `encode` / `decode_utf8` / `from_to` in the gate's
  encode-shim programs (43) and Mojo-DOM58 (4) -- filed #3143 (suspect the
  bare-name prototype key, #421); Text::Balanced's `extract_multiple` in its
  board t-files (41); `use Scalar::Util qw< blessed >` in core Math::BigInt /
  Math::BigFloat (15 + 13: the `qw< >` spelling).  Almost all of these sites
  are written `NAME(...)` (§2's PAREN class: the argument list is the same, at
  most a slot's context differs), so they are noise to a user -- the fix is in
  the compiler's import of the prototype, not in the detector.
- Shapes 1 and 5 are gone from the output by construction; shape 3 left with
  s513g's facts overlays.

For the USER's default (announce vs off): with announce on, a user of core
File::Copy, Math::BigInt/BigFloat or Encode sees up to ~30 lines on stderr per
run until #3143-family imports carry their prototypes.

## 7. After #3143 (s514f): the import-prototype noise, re-counted

Measured exactly as §6 (`PCL_DETECT=announce`, `PCL_DETECT_LOG` naming a file
per population; distinct = unique announced lines), on the s514f tree
(gen v2-5787: #3143's package-keyed import records + the bare-quote `use M
'name'` arm):

| population | §6 distinct sites | after #3143 | what is left |
|---|---|---|---|
| gate (305 files) | 71 | **32** | all #3184: `use Encode qw(:all)` in encode-shim-01.t's two programs (decode 18, encode 11, decode_utf8 2, from_to 1) |
| sweep (108 files) | 17 | **0** | -- (the Math::BigInt `qw< blessed >` sites were the pre-pass registering into `main`) |
| everyday (122 programs) | 32 | **17** | shape 2, REAL: File::Copy's `stat` (14) and `utime` (3) displaced by Time::HiRes |
| CPAN board (14 dists) | 63 | **59** | shape 2, REAL: Sub::Uplevel's `CORE::GLOBAL::caller` (18); #3184: Text::Balanced 05_extmul.t's `use Text::Balanced qw(:ALL)` (41) |

What moved: Encode's exported `decode`/`encode` were shadowed under the bare
key by prototype-less same-named subs of Encode's encoding-object packages;
Math::BigInt / Math::BigFloat's `blessed` sites were the include pre-pass
registering a module unit's imports under `main`; Mojo-DOM58's 4 were the
`use Encode 'decode'` bare-quote spelling, a second import arm that still asked
the bare key.  What is left that is NOISE is one cause, #3184: an export TAG's
list is read statically, and both remaining tags are built in a way the read
does not follow (Encode's `[ @EXPORT, @EXPORT_OK ]`; Text::Balanced's `&name`
entries).  With #3184 the gate would announce 0 and the board 18 -- every
remaining line a real displaced built-in.

**THE DEFAULT FLIPPED TO `off` on these numbers (superseded by §9: `announce` again since s516a) (USER ruling 2026-10-11,
s515):** with PCL_DETECT unset no table registers; `PCL_DETECT=announce|die|log`
opts in.  The condition for returning to `announce` is #3184 closing (the gate's
32 and 41 of the board's 59 sites are that one gap; the rest -- everyday 17,
board 18 -- are real displaced built-ins).  Everyday: the only unit still announcing is
core File/Copy.pm (§6 named two programs with a line: File-Compare-Copy and
Math-BigInt-BigFloat; the Math::BigInt ones are gone).

## 8. After #3184 (s515a): the tag imports, re-counted

Measured as §6 / §7 (`PCL_DETECT=announce` + `PCL_DETECT_LOG` naming a file per
population; distinct = unique announced lines), on the s515a tree (gen v2-5884,
rebased onto main 973bdb1d): #3184 (an export tag resolves through the module's
own arrays, `&` stripped; a literal `BEGIN { eval q{ use M LIST } }` is an import)
plus the IO::Compress::Base::Common facts overlay (#3205) that this recount found.

| population | §7 | after #3184 | what is left |
|---|---|---|---|
| gate (310 files) | 32 | **4** | #3206: `use File::Glob qw(:bsd_glob)` -- every `glob(...)` in file-glob-shim-01.t's program is announced as a displaced built-in; the VALUE is perl's (noise).  Before the overlay: +4 in core Compress/Zlib.pm = #3205 |
| sweep (108 files) | 0 | **0** | -- (log mode: not even a harmless line) |
| everyday (122 programs) | 17 | **0** | -- (File::Copy's 17 gone; the 10 Compress::Zlib / IO::Uncompress::Base sites a first run on this tree showed are #3205, closed by its overlay) |
| CPAN board (14 dists) | 59 | **18** | shape 2, REAL: Sub::Uplevel's `CORE::GLOBAL::caller` (18, t/02 07 04 05 06) -- nothing else |

What moved: the gate's 32 (Encode `:all` = `[ @EXPORT, @EXPORT_OK ]`) and the
board's 41 (Text::Balanced `:ALL` = BEGIN-block `&name` lists) are gone; File::Copy's
17 `stat` / `utime` sites (Time::HiRes through `BEGIN { eval q{ use ... } }`) are
gone.  NEW, found by the recount and fixed in the batch: core Compress::Zlib and
IO::Uncompress::Base call `isaFilehandle` / `isaFilename` / `whatIsInput` /
`setBinModeInput` from IO::Compress::Base::Common, which the prototype scan never
read (every `IO::` module is skipped by name for cost) -- a SILENT wrong
(`isaFilename "x", "y"` passed both arguments; perl passes one), closed by a facts
overlay (#3205).  The default stays the USER's call (DECIDED ## s515): what an
`announce` default would print now is the 18 real Sub::Uplevel sites and #3206's
glob noise.

## 9. After #3206 / #2879 (s516a): the default is `announce` again

Measured as §6-§8 (`PCL_DETECT=announce` + `PCL_DETECT_LOG` naming a file per
population; a fresh private `PCL_CACHE_DIR` for the gate and the sweep), on the
s516a tree (gen v2-5984, rebased onto main c406f613 = MAIN-READY-21): #3206 (a site
where an override of the builtin is in force is a `list-call` entry, never
`builtin`), #2879 (`use M ':tag'` is the same import as `qw(:tag)`), and #3260's
second half, which the first gate recount found: an `&NAME(...)` call asks no
prototype (perl ignores it there), so it is no table entry -- core IO::Dir's
`&lstat(...)` under `use File::stat` had been announced as a displaced built-in.

| population | §8 | after s516a | what is left |
|---|---|---|---|
| gate (314 files) | 4 | **0** | -- (file-glob-shim-01.t's 4 glob sites gone; the IO::Dir `&lstat` site the new opendir guard brought in, gone with #3260 half 2) |
| sweep (108 files) | 0 | **0** | -- |
| everyday (122 programs) | 0 | **0** | -- |
| CPAN board (now 19 dists) | 18 | **23** | shape 2, REAL: Sub::Uplevel's `CORE::GLOBAL::caller` (18, the same sites -- 4 of them in 04/05_honor_*_override.t now read "a list-operator call", the kind a recorded override gives); NEW DIST Getopt-Long (5, gol-basic.t): `GetOptions` parsed as an unknown list call where Getopt::Long's own `import` installs it with prototype `(@)` -- the same parse either way (a `(@)` sub is a list operator), so noise of the harmless kind (#3261) |

**THE DEFAULT FLIPPED BACK TO `announce` (USER ruling s516, s516a):** what it
prints on these populations is the real Sub::Uplevel sites and Getopt::Long's 5
harmless `(@)` sites.  `PCL_DETECT=off` silences it.  Still open: #3260 half 1
(`use File::stat;` displaces nothing at the parse -- `lstat($f)` stays the
built-in; the detector announces it, correctly).

## 10. The six dists the board gained in s526w1 (`PCL_DETECT=log`)

Measured as §8 (`tools/cpan-board.sh` with a six-line list, `PCL_DETECT=log
PCL_DETECT_LOG=FILE`) on the s526w1 tree (gen v2-8585, rebased onto main
27e30d07): 155 logged lines, **109 distinct sites (unit, name, call line) in 3
dists**; TimeDate, HTTP-Date and Data-Dumper log nothing.  Every site is the
harmless kind -- a call site the parse took as `unknown` where the sub that arrives
at run time has prototype `()` or `($)`, and every one of them is a bare constant
or a parenthesised call, so the parse is the same either way.  No displaced built-in.

| dist | distinct sites | what |
|---|---|---|
| URI-5.34-0 | 26 | `t/heuristic.t`: `uf_urlstr`, imported from URI::Heuristic, where it is a run-time GLOB alias (`*uf_urlstr = \*uf_uristr;`, line 250) of a `($)` sub -- no static read can see the prototype; every call is `uf_urlstr(...)` |
| HTTP-Message-7.01-0 | 33 + 46 | `t/status.t` / `t/status-old.t`: the `HTTP_*` / `RC_*` constants, which HTTP::Status builds in a STRING EVAL and pushes onto `@EXPORT` / `@EXPORT_OK` at load (statically unknowable, `docs/static-parse-limits-review-s512.md`'s eval family); and 46 sites in core IO::Compress::Gzip / Adapter::Deflate / IO::Uncompress::Base (the content-decoding path): Compress::Raw::Zlib's `Z_*` / `MAX_WBITS` and IO::Seekable's `SEEK_*` constants re-exported through an import the prototype does not cross (the #3143 family) |
| YAML-Tiny-1.74 | 4 | core IO::Dir: `O_CREAT` / `O_RDWR` from Fcntl, the same import family |

The default stays `announce` (§9): on these dists it prints only the harmless kind.

## 11. The four dists of s526w2 (`PCL_DETECT=log`)

Measured on the s526w2 tree (gen v2-8688, rebased onto main 2c2b83cc) with
`tools/cpan-scoreboard.pl --jobs 4 --timeout 120` over YAML-PP-v0.39.0,
Pod-Simple-3.47, Log-Log4perl-1.58 and Template-Toolkit-3.106 **minus TT's 29
files that hang behind #3856 (#3869), excluded BY NAME** through `--only`
(block capture case compile1 dumper foreach format html image macro math object
outline output plugin_list prefix proc process ref service skel
stash-xs-unicode strcat strict switch table tags throw zz-plugin-leak; they say
nothing about the detector and cost 58 minutes of timeouts): 285 files, 13 logged
lines, **7 distinct sites in 2 dists**; Pod-Simple and Template-Toolkit log
nothing.  ONE site is real, and it is already filed.

| dist | distinct sites | what |
|---|---|---|
| YAML-PP-v0.39.0-0 | 1 | `t/32.cyclic-refs.t:38`: `warning_like`, assumed `unknown`, installed `(&$;$)` -- imported by `use Test::Warn` (line 5), which makes it by GLOB ALIAS (`*warning_like = *warnings_like`), so no static read sees the prototype and the block-first call does not parse as perl parses it.  This is **#3851**, the cause of the file's blessed row: the detector names the bug the census found by hand |
| YAML-PP-v0.39.0-0 | 3 | site_perl Test::Deep::Cache::Simple (reached by 37 / 49 / 54): `weaken`, imported at run time by `Scalar::Util->import('weaken')` (or a no-op glob), assumed `list-call`, installed `($)`; every call is parenthesised (`eval{weaken($d1)}`), so the parse is the same -- harmless |
| Log-Log4perl-1.58-0 | 3 | core Opcode.pm (reached by `t/041SafeEval.t` through Safe): `opset`, assumed `;@`, installed none -- Opcode is XS and its object does not load (NS:DynaLoader, the file's blessed row); a list call either way -- harmless |

Ten further TT files (anycase assert blocks compile4 datafile directive directry
evalperl vmethods/hash wrapper) reached the 120 s timeout in this run at load ~9;
in the census they died at ~24 s with the binding-stack exhaustion, the other face
of #3869.  The default stays `announce` (§9).

## 12. After #4793 member 1 (s551a): the table says what the parse DID

**The change.**  The harmless class (§6: a `()` sub where the compiler read an
unknown word) covered TWO parses: the TERM (`print Y, "\n"`: no argument either
way, truly harmless) and the word the parse then GAVE arguments (`Y + 1` read
as the list call `Y(+1)`: perl calls `Y` with none and adds 1).  The second hid
real silent wrongs -- the reproducer prints 7 where perl prints 8, Data-Float's
generated `max_finite_exp + 1` and Data::Float's own tests (#4793).  Since s551a
the table's KIND is `unknown-args` for the second (Pl::PExpr::handle_subcalls
notes it at the one place a paren-less word is given arguments, through
Environment::detect_note_args), and only `unknown` stays harmless.  A
parenthesised `Y(...)` stays `unknown`: perl itself refuses arguments in
parentheses to a `()` sub, and against any other prototype `unknown` already
mismatches.

**The re-count -- the STOP rule's measurement, BEFORE the announcement
shipped.**  Measured with `PCL_DETECT=log` on the member-1 tree (WIP 74a4b8af,
gen v2-20000; base main 8d189b89): the log lines whose assumed kind is
`unknown-args` and whose installed prototype is `()` are exactly the sites that
turn from harmless (silent) to reported.

| population | log lines | of them `unknown` + `()` (terms, still silent) | `unknown-args` + `()` (newly reported) |
|---|---|---|---|
| gate (382 files) | 162 | 159 | **0** |
| sweep (`--jobs 4`) | 0 | 0 | **0** |
| everyday (122 programs; EVERYDAY 116 of 122 unchanged) | 46 | 46 | **0** |
| CPAN board chunk a (13 dists, 145 files) | 4 (`list-call` vs `(;$)`) | 0 | **0** |

The emission moves only in those table rows: corpus-diff against main e02c741e
shows 82 of 111 perl-tests files changed and every changed line is a table row
whose kind went `unknown` -> `unknown-args` (2,385 rows; `is` 1,578, `like` 290,
`ok` 163, `skip` 129, `plan` 57, ...: test.pl's functions, required at run time
and called without parentheses), plus, after the review fix below, four DEFS
rows whose line moved to the LAST line the unit declares the sub on (each.t
`Hash::Util::num_buckets` 72 -> 119, split.t `foo` 671 -> 677, sub.t
`predeclared` 221 -> 222, undef.t `f` 187 -> 191: a second declaration, a second
definition, or a forward declaration followed by its definition).  One attribution limit seen there, older than
this change: the row's LINE is the parse clock's (`parse_site`), and a statement
parsed once more with a stale clock records under that stale line too --
perl-tests/aassign.t's line 549's `is "..."` also marks line 450's `is(...)`.
Both the lookup and the argument note read the same clock, so the row stays
consistent with itself; a report could name the stale line beside the real one.

No program of the four populations gains a line, so no announcement prints on
a program whose output is right; the sites it does report are the computed
`()` constants given arguments, every one a wrong answer (the probe table of
s551a: 21 programs, stdout unchanged base -> tree, 6 announced, the 13 terms and
right answers silent).  What stays silent is listed in not-supported.md
`ns-begin-installed-parse` ("Still silent"): the word in print's handle slot,
a no-strict lowercase term compiled as a string, an import a later BEGIN-time
definition replaces.

**And two static reads shrank what the detector must catch** (s551a members 2
and 3): a literal braced glob name `*{"PKG::NAME"} = sub (P) {...}` in a BEGIN
body now declares its prototype like `*NAME` (the reproducer prints `7 8`), and
a literal `eval "use M ..."` anywhere in a BEGIN body imports like a file-level
`use` (Astro-Sunrise's `BEGIN { $ok = 1; eval "use Test::Warn"; $ok = 0 if $@ }`).
What is left for the detector is the COMPUTED: a glob name built at run time,
a constant a module generates through a helper.

After the review (s551a, the order rule, ir-spec 5.2): the facts of one name are
read in source order, so a named definition written after a BEGIN-time install
decides the calls below it.  The runtime compare now skips such a call (DEFS
carries the LAST line the unit declares the sub on), so the detector no
longer reports a disagreement where the parse is perl's.  On the order probes
(`BEGIN { *V = sub () { 5 } } sub V {...} V + 1` and twelve siblings) every
right program is silent (the unfixed base announced none either: it parsed
them wrong, with the install).  merlyn's shape (detect-01.t rows 4 / 5): the
eval-made `()` declaration followed by `sub zany { 42 }` is no longer an event
(perl prints 42, the parse is right); a call ABOVE the definition still is.
This only removes reports, so the re-count above stands.

## 13. The detector names `--ask-perl-about-imports` (s552a, #2610 member 3)

**The change.**  Since s552a the transpiler can ask the host perl what a `use`
line imports (`pcl --ask-perl-about-imports`, opt-in: `Pl/AskPerl.pm`,
docs/caching.md 3a).  So when the detector reports a call the parse got wrong
of an IMPORTED sub, and the unit was compiled without that setting, the report
says the setting exists -- one clause before the mode's tail, the same words in
every mode:

    PCL: t.pl line 5: 'main::gen_max' was parsed as a call of a sub it did not
    know but code that ran at line 3 installed a sub with prototype () (the
    parse gave that call arguments; perl reads it without) (imported from
    DetectGen: pcl --ask-perl-about-imports may read that import as perl does);
    set PCL_DETECT=die to stop here

**What "imported" means here** (`%p-detect-imported-from`): the installed sub
was COMPILED in another package than the one it is installed in -- its
recorded name (`sub NAME`, %pcl-sub-names) or an anonymous sub's home package
(%p-sub-stash-of) differs from the target's.  That is the case an Exporter
import, a module's own `import` and a BEGIN-time `*main::f = \&Other::f` all
have; a BEGIN block's glob assignment of a sub written in the unit's own
package is not imported and keeps the line of before (detect-01.t's
`$ARGS_SITE`, unchanged).  The clause says "may": it shows for every imported
sub, also one the flag does not read -- an import a BEGIN block's own code
calls, `"autouse"->import(...)` (autouse's t/autouse.t, #2610's S4: unchanged
with the flag, still announced), and a name the module defines and BEGIN-time
code in it then redefines (resolved statically, never asked).  Telling a `use`
line's install from the others at run time would take a second marker (p-use
and Test::More's use_ok, which the flag reads, both binding it); not done.  (perl's own flag, GvIMPORTED_CV, keys on the
package of the CODE DOING the assignment instead; the two agree on every
import through a `use`, which is the case the clause is for.)

**"Compiled without the setting"**: a unit compiled with it writes a fourth
argument into its table form, `(p-detect-table UNIT CALLS DEFS ASKED)` -- `t`,
or the list of modules its `=LIST` named -- and a sub imported from a module
the unit was asked about gets no clause.  A unit compiled without the setting
writes the three-argument form of before (the default emission is unchanged:
corpus-diff IDENTICAL).

**Counts.**  The clause changes only the text of lines the detector already
printed: no line is added or removed, so §12's re-count stands (gate 0 /
sweep 0 / everyday 0 newly reported).

## Appendix A -- the gate's 53 distinct call sites

`unit  name  install:line/kind  call:line  assumed  installed`  (CORE: = perl's own lib; /tmp/*.pl = a gate test's program)

```
~/perl5/perlbrew/perls/perl-5.40.3/lib/site_perl/5.40.3/Moo/sification.pm	Moo::sification::_in_global_destruction	install:8/glob	call:13	assumed:unknown	installed:()
~/perl5/perlbrew/perls/perl-5.40.3/lib/site_perl/5.40.3/Moo/sification.pm	Moo::sification::_in_global_destruction	install:8/glob	call:17	assumed:unknown	installed:()
~/perl5/perlbrew/perls/perl-5.40.3/lib/site_perl/5.40.3/Sub/Quote.pm	Sub::Quote::_CAN_TRACK_BOOLEANS	install:85/glob	call:156	assumed:unknown	installed:()
~/perl5/perlbrew/perls/perl-5.40.3/lib/site_perl/5.40.3/Sub/Quote.pm	Sub::Quote::_CAN_TRACK_BOOLEANS	install:85/glob	call:95	assumed:unknown	installed:()
~/perl5/perlbrew/perls/perl-5.40.3/lib/site_perl/5.40.3/Sub/Quote.pm	Sub::Quote::_CAN_TRACK_BOOLEANS	install:85/glob	call:99	assumed:unknown	installed:()
~/perl5/perlbrew/perls/perl-5.40.3/lib/site_perl/5.40.3/Sub/Quote.pm	Sub::Quote::_CAN_TRACK_NUMBERS	install:85/glob	call:156	assumed:unknown	installed:()
~/perl5/perlbrew/perls/perl-5.40.3/lib/site_perl/5.40.3/Sub/Quote.pm	Sub::Quote::_CAN_TRACK_NUMBERS	install:85/glob	call:95	assumed:unknown	installed:()
~/perl5/perlbrew/perls/perl-5.40.3/lib/site_perl/5.40.3/Sub/Quote.pm	Sub::Quote::_CAN_TRACK_NUMBERS	install:85/glob	call:99	assumed:unknown	installed:()
~/perl5/perlbrew/perls/perl-5.40.3/lib/site_perl/5.40.3/Sub/Quote.pm	Sub::Quote::_HAVE_HEX_FLOAT	install:85/glob	call:151	assumed:unknown	installed:()
~/perl5/perlbrew/perls/perl-5.40.3/lib/site_perl/5.40.3/Sub/Quote.pm	Sub::Quote::_HAVE_HEX_FLOAT	install:85/glob	call:99	assumed:unknown	installed:()
~/perl5/perlbrew/perls/perl-5.40.3/lib/site_perl/5.40.3/Sub/Quote.pm	Sub::Quote::_HAVE_IS_UTF8	install:85/glob	call:156	assumed:unknown	installed:()
~/perl5/perlbrew/perls/perl-5.40.3/lib/site_perl/5.40.3/Sub/Quote.pm	Sub::Quote::_HAVE_IS_UTF8	install:85/glob	call:99	assumed:unknown	installed:()
CORE:File/Path.pm	File::Path::_IS_MACOS	install:42/glob	call:267	assumed:unknown	installed:()
CORE:File/Path.pm	File::Path::_IS_MACOS	install:42/glob	call:353	assumed:unknown	installed:()
CORE:File/Path.pm	File::Path::_IS_MSWIN32	install:42/glob	call:127	assumed:unknown	installed:()
CORE:File/Path.pm	File::Path::_IS_MSWIN32	install:42/glob	call:267	assumed:unknown	installed:()
CORE:File/Path.pm	File::Path::_IS_MSWIN32	install:42/glob	call:337	assumed:unknown	installed:()
CORE:File/Path.pm	File::Path::_IS_MSWIN32	install:42/glob	call:338	assumed:unknown	installed:()
CORE:File/Path.pm	File::Path::_IS_MSWIN32	install:42/glob	call:356	assumed:unknown	installed:()
CORE:File/Path.pm	File::Path::_IS_MSWIN32	install:42/glob	call:82	assumed:unknown	installed:()
CORE:File/Path.pm	File::Path::_IS_OS2	install:42/glob	call:173	assumed:unknown	installed:()
CORE:File/Path.pm	File::Path::_IS_OS2	install:42/glob	call:183	assumed:unknown	installed:()
CORE:File/Path.pm	File::Path::_IS_VMS	install:42/glob	call:173	assumed:unknown	installed:()
CORE:File/Path.pm	File::Path::_IS_VMS	install:42/glob	call:186	assumed:unknown	installed:()
CORE:File/Path.pm	File::Path::_IS_VMS	install:42/glob	call:267	assumed:unknown	installed:()
CORE:File/Path.pm	File::Path::_IS_VMS	install:42/glob	call:341	assumed:unknown	installed:()
CORE:File/Path.pm	File::Path::_IS_VMS	install:42/glob	call:366	assumed:unknown	installed:()
CORE:File/Path.pm	File::Path::_IS_VMS	install:42/glob	call:396	assumed:unknown	installed:()
CORE:File/Path.pm	File::Path::_IS_VMS	install:42/glob	call:484	assumed:unknown	installed:()
CORE:File/Path.pm	File::Path::_IS_VMS	install:42/glob	call:532	assumed:unknown	installed:()
CORE:File/Path.pm	File::Path::_IS_VMS	install:42/glob	call:550	assumed:unknown	installed:()
CORE:File/Path.pm	File::Path::_IS_VMS	install:42/glob	call:569	assumed:unknown	installed:()
CORE:File/Path.pm	File::Path::_IS_VMS	install:42/glob	call:574	assumed:unknown	installed:()
CORE:File/Path.pm	File::Path::_IS_VMS	install:42/glob	call:610	assumed:unknown	installed:()
CORE:Text/Wrap.pm	Text::Wrap::REGEXPS_USE_BYTES	install:15/sub	call:27	assumed:unknown	installed:()
CORE:Text/Wrap.pm	Text::Wrap::REGEXPS_USE_BYTES	install:15/sub	call:97	assumed:unknown	installed:()
/tmp/5hlKtIPOor.pl	main::unlink	install:8/glob	call:9	assumed:builtin	installed:(@)
/tmp/CLERn8dwMf.pl	main::LOCK_EX	install:2/glob	call:13	assumed:unknown	installed:()
/tmp/CLERn8dwMf.pl	main::LOCK_EX	install:2/glob	call:20	assumed:unknown	installed:()
/tmp/CLERn8dwMf.pl	main::LOCK_EX	install:2/glob	call:6	assumed:unknown	installed:()
/tmp/CLERn8dwMf.pl	main::LOCK_NB	install:2/glob	call:13	assumed:unknown	installed:()
/tmp/CLERn8dwMf.pl	main::LOCK_NB	install:2/glob	call:6	assumed:unknown	installed:()
/tmp/CLERn8dwMf.pl	main::LOCK_SH	install:2/glob	call:22	assumed:unknown	installed:()
/tmp/CLERn8dwMf.pl	main::LOCK_SH	install:2/glob	call:6	assumed:unknown	installed:()
/tmp/CLERn8dwMf.pl	main::LOCK_UN	install:2/glob	call:18	assumed:unknown	installed:()
/tmp/CLERn8dwMf.pl	main::LOCK_UN	install:2/glob	call:6	assumed:unknown	installed:()
/tmp/KHavK8RgtN.pl	main::amb	install:1/glob	call:2	assumed:unknown	installed:()
/tmp/McczvrVK52.pl	main::_T_AAA	install:4/glob	call:5	assumed:unknown	installed:()
/tmp/McczvrVK52.pl	main::_T_AAA	install:4/glob	call:6	assumed:unknown	installed:()
/tmp/McczvrVK52.pl	main::_T_AAA	install:4/glob	call:7	assumed:unknown	installed:()
/tmp/McczvrVK52.pl	main::_T_BBB	install:4/glob	call:10	assumed:unknown	installed:()
/tmp/McczvrVK52.pl	main::_T_BBB	install:4/glob	call:5	assumed:unknown	installed:()
/tmp/McczvrVK52.pl	main::_T_BBB	install:4/glob	call:7	assumed:unknown	installed:()
```

## Appendix B -- the gate by name

```
 12  File::Path::_IS_VMS                        install:42/glob assumed:unknown installed:() CORE:File/Path.pm
  6  File::Path::_IS_MSWIN32                    install:42/glob assumed:unknown installed:() CORE:File/Path.pm
  3  Sub::Quote::_CAN_TRACK_BOOLEANS            install:85/glob assumed:unknown installed:() ~/perl5/perlbrew/perls/perl-5.40.3/lib/site_perl/5.40.3/Sub/Quote.pm
  3  Sub::Quote::_CAN_TRACK_NUMBERS             install:85/glob assumed:unknown installed:() ~/perl5/perlbrew/perls/perl-5.40.3/lib/site_perl/5.40.3/Sub/Quote.pm
  3  main::LOCK_EX                              install:2/glob assumed:unknown installed:() /tmp/CLERn8dwMf.pl
  3  main::_T_AAA                               install:4/glob assumed:unknown installed:() /tmp/McczvrVK52.pl
  3  main::_T_BBB                               install:4/glob assumed:unknown installed:() /tmp/McczvrVK52.pl
  2  File::Path::_IS_MACOS                      install:42/glob assumed:unknown installed:() CORE:File/Path.pm
  2  File::Path::_IS_OS2                        install:42/glob assumed:unknown installed:() CORE:File/Path.pm
  2  Moo::sification::_in_global_destruction    install:8/glob assumed:unknown installed:() ~/perl5/perlbrew/perls/perl-5.40.3/lib/site_perl/5.40.3/Moo/sification.pm
  2  Sub::Quote::_HAVE_HEX_FLOAT                install:85/glob assumed:unknown installed:() ~/perl5/perlbrew/perls/perl-5.40.3/lib/site_perl/5.40.3/Sub/Quote.pm
  2  Sub::Quote::_HAVE_IS_UTF8                  install:85/glob assumed:unknown installed:() ~/perl5/perlbrew/perls/perl-5.40.3/lib/site_perl/5.40.3/Sub/Quote.pm
  2  Text::Wrap::REGEXPS_USE_BYTES              install:15/sub assumed:unknown installed:() CORE:Text/Wrap.pm
  2  main::LOCK_NB                              install:2/glob assumed:unknown installed:() /tmp/CLERn8dwMf.pl
  2  main::LOCK_SH                              install:2/glob assumed:unknown installed:() /tmp/CLERn8dwMf.pl
  2  main::LOCK_UN                              install:2/glob assumed:unknown installed:() /tmp/CLERn8dwMf.pl
  1  main::amb                                  install:1/glob assumed:unknown installed:() /tmp/KHavK8RgtN.pl
  1  main::unlink                               install:8/glob assumed:builtin installed:(@) /tmp/5hlKtIPOor.pl
```

## Appendix C -- the sweep, everyday and the CPAN board, by name (sites, install, assumed, installed, units)

```
=== sweep: per name (sites, install, assumed, installed, units)
 92  Math::BigInt::modify                       install:270/sub assumed:proto: installed:none core Math/BigInt.pm
 15  Math::BigInt::blessed                      install:25/glob assumed:unknown installed:($) core Math/BigInt.pm
=== everyday: per name (sites, install, assumed, installed, units)
 15  Math::BigInt::blessed                      install:25/glob assumed:unknown installed:($) core Math/BigInt.pm
 14  File::Copy::stat                           install:19/glob assumed:builtin installed:(;$) core File/Copy.pm
 13  Math::BigFloat::blessed                    install:21/glob assumed:unknown installed:($) core Math/BigFloat.pm
 12  File::Path::_IS_VMS                        install:42/glob assumed:unknown installed:() core File/Path.pm
  6  File::Path::_IS_MSWIN32                    install:42/glob assumed:unknown installed:() core File/Path.pm
  4  IO::Socket::UNIX::AF_UNIX                  install:10/glob assumed:unknown installed:() core x86_64-linux/IO/Socket/UNIX.pm
  3  File::Copy::utime                          install:19/glob assumed:builtin installed:(@) core File/Copy.pm
  3  Sub::Quote::_CAN_TRACK_BOOLEANS            install:85/glob assumed:unknown installed:() ~/perl5/perlbrew/perls/perl-5.40.3/lib/site_perl/5.40.3/Sub/Quote.pm
  3  Sub::Quote::_CAN_TRACK_NUMBERS             install:85/glob assumed:unknown installed:() ~/perl5/perlbrew/perls/perl-5.40.3/lib/site_perl/5.40.3/Sub/Quote.pm
  2  File::Path::_IS_MACOS                      install:42/glob assumed:unknown installed:() core File/Path.pm
  2  File::Path::_IS_OS2                        install:42/glob assumed:unknown installed:() core File/Path.pm
  2  IO::Socket::UNIX::SOCK_DGRAM               install:10/glob assumed:unknown installed:() core x86_64-linux/IO/Socket/UNIX.pm
  2  IO::Socket::UNIX::SOCK_STREAM              install:10/glob assumed:unknown installed:() core x86_64-linux/IO/Socket/UNIX.pm
  2  Moo::sification::_in_global_destruction    install:8/glob assumed:unknown installed:() ~/perl5/perlbrew/perls/perl-5.40.3/lib/site_perl/5.40.3/Moo/sification.pm
  2  Sub::Quote::_HAVE_HEX_FLOAT                install:85/glob assumed:unknown installed:() ~/perl5/perlbrew/perls/perl-5.40.3/lib/site_perl/5.40.3/Sub/Quote.pm
  2  Sub::Quote::_HAVE_IS_UTF8                  install:85/glob assumed:unknown installed:() ~/perl5/perlbrew/perls/perl-5.40.3/lib/site_perl/5.40.3/Sub/Quote.pm
  2  Text::Wrap::REGEXPS_USE_BYTES              install:15/sub assumed:unknown installed:() core Text/Wrap.pm
  2  main::O_CREAT                              install:7/glob assumed:unknown installed:() everyday/modules/Fcntl-Errno.pl
  2  main::O_EXCL                               install:7/glob assumed:unknown installed:() everyday/modules/Fcntl-Errno.pl
  2  main::O_WRONLY                             install:7/glob assumed:unknown installed:() everyday/modules/Fcntl-Errno.pl
  1  main::GetOptionsFromArray                  install:7/glob assumed:proto:@ installed:none everyday/modules/Getopt-Long.pl
  1  main::LOCK_EX                              install:7/glob assumed:unknown installed:() everyday/modules/Fcntl-Errno.pl
  1  main::LOCK_NB                              install:7/glob assumed:unknown installed:() everyday/modules/Fcntl-Errno.pl
  1  main::SEEK_SET                             install:7/glob assumed:unknown installed:() everyday/modules/Fcntl-Errno.pl
=== board: per name (sites, install, assumed, installed, units)
 18  CORE::GLOBAL::caller                       install:11/glob assumed:builtin installed:(;$) Sub-Uplevel-0.2800-0/t/02_uplevel.t Sub-Uplevel-0.2800-0/t/04_honor_later_override.t Sub-Uplevel-0.2800-0/t/05_honor_prior_override.t Sub-Uplevel-0.2800-0/
 18  Cases::capture                             install:5/glob assumed:unknown installed:(&;@) Capture-Tiny-0.50-0/t/lib/Cases.pm
 13  main::capture                              install:14/glob assumed:unknown installed:(&;@) Capture-Tiny-0.50-0/t/09-preserve-exit-code.t Capture-Tiny-0.50-0/t/16-catch-errors.t Capture-Tiny-0.50-0/t/17-pass-results.t Capture-Tiny-0.50-0/t/18-cus
 12  File::Path::_IS_VMS                        install:42/glob assumed:unknown installed:() core File/Path.pm
  6  File::Path::_IS_MSWIN32                    install:42/glob assumed:unknown installed:() core File/Path.pm
  5  Cases::capture_stderr                      install:5/glob assumed:unknown installed:(&;@) Capture-Tiny-0.50-0/t/lib/Cases.pm
  4  Cases::tee                                 install:5/glob assumed:unknown installed:(&;@) Capture-Tiny-0.50-0/t/lib/Cases.pm
  4  IO::Socket::UNIX::AF_UNIX                  install:10/glob assumed:unknown installed:() core x86_64-linux/IO/Socket/UNIX.pm
  4  main::extract_delimited                    install:6/glob assumed:proto:;$$$$ installed:none Text-Balanced-2.07-0/t/04_extdel.t
  3  main::extract_quotelike                    install:6/glob assumed:proto:;$$ installed:none Text-Balanced-2.07-0/t/06_extqlk.t
  2  Cases::capture_merged                      install:5/glob assumed:unknown installed:(&;@) Capture-Tiny-0.50-0/t/lib/Cases.pm
  2  Cases::capture_stdout                      install:5/glob assumed:unknown installed:(&;@) Capture-Tiny-0.50-0/t/lib/Cases.pm
  2  Cases::tee_merged                          install:5/glob assumed:unknown installed:(&;@) Capture-Tiny-0.50-0/t/lib/Cases.pm
  2  Cases::tee_stderr                          install:5/glob assumed:unknown installed:(&;@) Capture-Tiny-0.50-0/t/lib/Cases.pm
  2  Cases::tee_stdout                          install:5/glob assumed:unknown installed:(&;@) Capture-Tiny-0.50-0/t/lib/Cases.pm
  2  File::Path::_IS_MACOS                      install:42/glob assumed:unknown installed:() core File/Path.pm
  2  File::Path::_IS_OS2                        install:42/glob assumed:unknown installed:() core File/Path.pm
  2  IO::Socket::UNIX::SOCK_DGRAM               install:10/glob assumed:unknown installed:() core x86_64-linux/IO/Socket/UNIX.pm
  2  IO::Socket::UNIX::SOCK_STREAM              install:10/glob assumed:unknown installed:() core x86_64-linux/IO/Socket/UNIX.pm
  2  main::extract_codeblock                    install:6/glob assumed:proto:;$$$$$ installed:none Text-Balanced-2.07-0/t/03_extcbk.t
  2  main::extract_multiple                     install:6/glob assumed:proto:;$$$$ installed:none Text-Balanced-2.07-0/t/04_extdel.t
  2  main::extract_variable                     install:6/glob assumed:proto:;$$ installed:none Text-Balanced-2.07-0/t/08_extvar.t
  2  main::tee                                  install:12/glob assumed:unknown installed:(&;@) Capture-Tiny-0.50-0/t/16-catch-errors.t
  1  main::capture_merged                       install:13/glob assumed:unknown installed:(&;@) Capture-Tiny-0.50-0/t/17-pass-results.t
  1  main::capture_stdout                       install:13/glob assumed:unknown installed:(&;@) Capture-Tiny-0.50-0/t/17-pass-results.t
```

## Appendix D -- the classifier's verdict per shape and population (classify.pl)

```
== board: 115 events; PAREN 10, RISK 50, SAFE 16, UNREAD 39
  36	proto-glob	RISK	Cases::capture Cases::capture_merged Cases::capture_stderr Cases::capture_stdout Cases::tee Cases::tee_merged Cases::tee_stderr Cases::tee_stdout (+4)
  24	proto-glob	UNREAD	Cases::capture Cases::capture_merged Cases::capture_stderr Cases::capture_stdout Cases::tee Cases::tee_merged Cases::tee_stderr Cases::tee_stdout (+6)
  15	const-glob	UNREAD	File::Path::_IS_MACOS File::Path::_IS_MSWIN32 File::Path::_IS_OS2 File::Path::_IS_VMS IO::Socket::UNIX::AF_UNIX IO::Socket::UNIX::SOCK_DGRAM IO::Socket::UNIX::SOCK_STREAM
  15	const-glob	SAFE	File::Path::_IS_MSWIN32 File::Path::_IS_OS2 File::Path::_IS_VMS IO::Socket::UNIX::AF_UNIX IO::Socket::UNIX::SOCK_STREAM
  14	displaced-builtin	RISK	CORE::GLOBAL::caller
  10	proto-glob	PAREN	CORE::GLOBAL::caller main::extract_codeblock main::extract_delimited main::extract_quotelike main::extract_variable
  1	proto-glob	SAFE	CORE::GLOBAL::caller
== everyday: 99 events; PAREN 16, RISK 22, SAFE 27, UNREAD 34
  26	const-glob	SAFE	File::Path::_IS_MSWIN32 File::Path::_IS_OS2 File::Path::_IS_VMS IO::Socket::UNIX::AF_UNIX IO::Socket::UNIX::SOCK_STREAM Moo::sification::_in_global_destruction Sub::Quote::_CAN_TRACK_BOOLEANS Sub::Quote::_CAN_TRACK_NUMBERS (+5)
  20	const-glob	UNREAD	File::Path::_IS_MACOS File::Path::_IS_MSWIN32 File::Path::_IS_OS2 File::Path::_IS_VMS IO::Socket::UNIX::AF_UNIX IO::Socket::UNIX::SOCK_DGRAM IO::Socket::UNIX::SOCK_STREAM Moo::sification::_in_global_destruction (+4)
  17	displaced-builtin	RISK	File::Copy::stat File::Copy::utime
  16	proto-glob	PAREN	Math::BigFloat::blessed Math::BigInt::blessed main::GetOptionsFromArray
  13	proto-glob	UNREAD	Math::BigFloat::blessed Math::BigInt::blessed
  5	const-glob	RISK	main::LOCK_EX main::O_CREAT main::O_WRONLY
  1	const-sub	UNREAD	Text::Wrap::REGEXPS_USE_BYTES
  1	const-sub	SAFE	Text::Wrap::REGEXPS_USE_BYTES
== gate: 53 events; RISK 1, SAFE 20, UNREAD 32
  31	const-glob	UNREAD	File::Path::_IS_MACOS File::Path::_IS_MSWIN32 File::Path::_IS_OS2 File::Path::_IS_VMS Moo::sification::_in_global_destruction Sub::Quote::_CAN_TRACK_BOOLEANS Sub::Quote::_CAN_TRACK_NUMBERS Sub::Quote::_HAVE_HEX_FLOAT (+8)
  19	const-glob	SAFE	File::Path::_IS_MSWIN32 File::Path::_IS_OS2 File::Path::_IS_VMS Moo::sification::_in_global_destruction Sub::Quote::_CAN_TRACK_BOOLEANS Sub::Quote::_CAN_TRACK_NUMBERS Sub::Quote::_HAVE_HEX_FLOAT Sub::Quote::_HAVE_IS_UTF8
  1	const-sub	SAFE	Text::Wrap::REGEXPS_USE_BYTES
  1	const-sub	UNREAD	Text::Wrap::REGEXPS_USE_BYTES
  1	displaced-builtin	RISK	main::unlink
== sweep: 107 events; METHOD 28, PAREN 26, UNREAD 53
  46	proto-sub	UNREAD	Math::BigInt::modify
  28	proto-sub	METHOD	Math::BigInt::modify
  18	proto-sub	PAREN	Math::BigInt::modify
  8	proto-glob	PAREN	Math::BigInt::blessed
  7	proto-glob	UNREAD	Math::BigInt::blessed
```

## 8. The five dists the board gained in s515c (`PCL_DETECT=log`)

Measured on the s515c tree (main code 973bdb1d + a File::Glob shim fix) with
`PCL_DETECT=log PCL_DETECT_LOG=FILE` over the five dists alone (the same
scoreboard run as the board, `tools/cpan-board.sh` with a five-line list): 24
logged lines, **7 distinct sites in 2 dists**; Text-CSV, JSON-PP and Path-Tiny
log nothing.

| dist | distinct sites | what |
|---|---|---|
| Getopt-Long-2.58-0 | 5 | `t/gol-basic.t`: `GetOptions` called at lines 23-64, installed at line 12 with prototype `(@)` while the call sites assumed `unknown` -- harmless: `(@)` parses exactly like a list call |
| HTTP-Tiny-0.090-0 | 2 | `lib/HTTP/Tiny.pm`: `SOCK_STREAM` from `use IO::Socket qw[SOCK_STREAM]` (line 1053), prototype `()`, called at 1099 / 1110 as `unknown` -- the #3143 import-prototype family (IO::Socket re-exports Socket's constants; the prototype is not carried across the import); harmless at these sites (`Type => SOCK_STREAM,`) |

Neither shape is a real displaced built-in.  #3184 (an export TAG's list read
statically) does not show here: none of the five imports through a tag the
read cannot follow.
