# The audit of the published limitations (s555n, 2026-12-25)

`docs/not-supported.md` has 186 entries.  Each entry's example was run under perl 5.40.3 and under PCL (main `0e9ad3048`,
the code of MAIN-READY-166, generation v2-21900), and each got one verdict.  Nothing in the compiler, the runtime or a shim changed.

| verdict | meaning | entries |
|---|---|---|
| `TRUE` | PCL differs, in the way the text says | 139 |
| `GONE` | PCL gives perl's output and exit status on the example and on at least two variants | 11 |
| `NARROWER` | part of what is listed is gone | 7 |
| `WIDER` | the difference is larger than, or another kind than, the text says | 13 |
| `UNCLEAR` | the text does not say what to expect | 0 |
| `not-a-program` | an index heading or a build limit: not probed | 16 |

## Method

1. The entry's own example was used where it has one (17 did, as a perl block); otherwise a small program was written from its text.
2. perl first, then `./runpcl`, one at a time, each through the probe fence (2 GB, 120 s), with an empty STDIN and a fresh directory.
3. STDOUT and the exit status were compared; STDERR was read where the entry makes a claim about it.
4. An entry whose first example gave perl's output got two or more variants before it was called `GONE`.
5. An entry that promises a loud failure was checked for a silent one, and for a Lisp backtrace.
6. The table shows the FIRST differing line only.  A `TRUE` says the listed difference is there, not that every sentence of the entry was tested.
7. Affected-test lists, history paragraphs and reasons were not re-checked.
8. Of the 16 not probed, 15 are headings or the reader's guide; `ns-tls-slots` is a size limit (see its row).
9. Three entries were probed through `pcl` instead: `ns-first-run`, `ns-cache-same-size-rewrite`, `ns-command-line-switches` (of it only `-T` and `-d`).
10. `ns-package-stash-pp` and `ns-scope-end-is-unit-end` need modules that are not core perl; copies already on this machine were used.

The programs and full outputs were kept in the batch's worktree (`scratch/s555n/ex`, `res`), which is removed after the merge.  What stays in the
tree is the example in each entry.

## How to run it again

`tools/ns-ids.pl --examples` prints `id TAB code`, one line per entry that has an example (`\n` and `\\` are escaped): 141 entries now, an
``Example: ``...`` `` line where there is one, else the entry's first perl block.  Write each to a file, run it under perl and `./runpcl`, and read the entries
whose two outputs AGREE first: those are the candidates for `GONE`.  An entry that still differs needs its text read only when the
first differing line is not the one the `Example:` line quotes.  A new entry should come with an `Example:` line.

## What the guards check, and what they do not

`Pl/t/verdict-register-01.t` reads the file: every heading has one stable id, and every `NS:` key in a baseline names an entry.  43 other `Pl/t` files
name the document in comments beside rows that pin single behaviours; they run in the gate and were not re-checked here.  No guard compared an entry's
text with what PCL does, which is how 26 entries went stale without a note (31 are not TRUE; five of the GONE already say so).

## WIDER: 13 entries, 9 with a new task

| id | what the text says | what happens | task |
|---|---|---|---|
| ns-triple-deref | no longer a limitation | `"$$$r"` in a string, here-doc or pattern prints the PID | #7570, SILENT, ordinary |
| | | `$$$q++`, `chomp $$$q`, `for ($$$q)` change a copy | #7571, SILENT, rare |
| | | `&$$r(1)` is a dropped statement | #7521 (open), loud |
| ns-max-nested-eval-begin | a transpile error | the store is accepted and has no effect | #7573, SILENT, rare |
| ns-extra-paired-delimiters | loud, with one literal and with two | `qw` with a paired delimiter drops the rest of the file, exit 0 | #7580, SILENT, rare |
| ns-encode-codecs | Encode::Encoder fails at load | it loads, and `->utf8` gives wrong octets | #7577, SILENT, rare |
| ns-indirect-object-scalar | `print h F` dies | it calls `main::h("F")` | #381 (open), SILENT, rare; its subject says CRASH |
| ns-lvalue-subs | a run-time die | `$o->n = 5` is lost without a word | #6979 (open), SILENT, rare |
| ns-sig | an unhandled signal kills, as in perl | `kill 'USR2', $$` hangs the process | #2374 (open), a hang; no `frequency` field |
| ns-warnings | a default-off diagnostic stays absent | `substr`, `sprintf` (missing argument, bad conversion) warn with no `use warnings` | #7579, STDERR, rare; also #2940, #5211 |
| ns-nesting-depth | 2,500 levels load and run | 500 levels 11.4 s, 1,000 not done in 110 s | #7572, time, rare |
| ns-eval-unconvertible-decl | every such text is perl-invalid | the valid `my ($p, $q), $x` is refused too | #7574, loud, rare |
| ns-computed-goto | announced, then falls through | `goto ("A", "B")[1]` dies `Undefined subroutine &main::goto` | #7575, loud, rare |
| ns-builtins-ruled-out | dies `Undefined subroutine &main::ioctl` | `ioctl(STDIN, ...)` dies `The variable STDIN is unbound.` | #7576, untidy, rare |
| ns-error-location | lists what is left | a failed method lookup dies `at - line 1.`, not listed | #2109 (open), message text; no `frequency` field |

Not an entry, met on the way: a call `main::note(...)` from another package above `sub note` reaches `pcl::note` (#7578, loud, rare).

#5844 (a reference copied out of an array element) looks like #7570: each of its reproducers prints inside a string, and the same copies read right in code.

## The edits

Approved by the reviewing session and applied in a910ab21f ("s555n: the audit's edits of the published list ...").  The probe behind each is in its row of the table.

### GONE: 11 entries

Four already say so in their text (ns-anon-sub-prototype-attr, ns-bare-if-empty, ns-pow-exact-integer, ns-eval-multi-package) and ns-fork says SUPPORTED:
nothing to change.  For the other six, put this under the heading and keep the id:

- **ns-ternary-array-lvalue**: `**NOT a limitation any more (audit s555n).**  ($c ? @a : @b) = LIST assigns the list to the chosen array, as in perl.  The text below is history.`  #6689 can be closed on a re-probe.
- **ns-sort-ab-package-switch**: `**NOT a divergence any more (audit s555n).**  A package statement at the start of a sort block re-homes $a and $b as in perl.  The text below is history.`
- **ns-hex-float**: `**NOT a limitation any more (audit s555n).**  Hex floating-point literals work; what differs is the rounding of a mantissa that does not fit a double (the rows of t/op/hexfp.t keyed here).  The text below is history.`
- **ns-scalar-copy-identity**: `**NOT a limitation any more (audit s555n).**  bless through one copy of a scalar reference is seen through the other, and \(state $x) is the same reference on every call.  The text below is history.`
- **ns-env-tz**: `**NOT a limitation any more (audit s555n).**  localtime and mktime follow $ENV{TZ} at run time.  What differs is the zone NAME: strftime "%Z" gives UTC+09 where perl gives JST (#5042).`
- **ns-string-eval-context**: `**NOT a limitation any more (audit s555n).**  A string eval has its caller's context in void, scalar and list.  Rows keyed here are owned by ns-warnings and #1460.`

### NARROWER: 7 entries

- **ns-lazy-arg-eval**: replace the PCL paragraph's `join` claim: `join reads its separator as perl does since the warning is raised inside it.  Left: an argument list or a concatenation in which a __WARN__ handler, run for one operand, writes a LATER one -- sprintf("%s%s%s", $u, $g, $g) and "" . $u . $g use the old $g.`
- **ns-digest-corners**: strike `but without perl's " at FILE line N." suffix (PCL's Carp does not append it)`: the location is there now.
- **ns-hash-bucket-stats**: replace the PCL paragraph: `The functions exist (lib/Hash/Util.pm) and answer placeholders, announced once on STDERR; bucket_stats answers the empty list.`  The entry then says what ns-hash-util says and can point to it.
- **ns-unicode-properties**: move `\p{gcb=...}` out of the list of ungenerated properties.
- **ns-autodie**: strike the bullet `No " at FILE line N" in the message` and `no location` in the heading: message, `file` and `line` are perl's.  The rows t/open.t 7 and 11 may pass now (not run).
- **ns-regex-escapes**: the row `(?p)`: `perl's | passed`, and drop #2635 from it.
- **ns-quote-delimiters**: its example `ok /q*/, "four"` runs as in perl now.  Name the one known way to reach the form: a paired Unicode delimiter (ns-extra-paired-delimiters).

### WIDER: the text until each task is fixed

- **ns-triple-deref**: after `NO LONGER A LIMITATION`: `in code.  Inside a string, a here-doc or a pattern "$$$r" still reads $$ as the PID (#7570; write "${$$r}"), and ++, --, chomp, chop, a foreach alias and an @_ alias of $$$r change a copy (#7571).`
- **ns-max-nested-eval-begin**: `The variable can be set and has no effect: nested BEGIN blocks are not limited, and nothing says so (#7573).`
- **ns-extra-paired-delimiters**: replace `Probed with one and with two literals in a file: loud both times.` by `Usually loud; but qw with a paired delimiter, or a literal inside an eval block, silently loses the rest of the file (#7580).`
- **ns-encode-codecs**: `Encode::MIME::Header works once it is loaded with use.  Encode::Encoder loads, and its ->utf8 gives wrong octets for characters 128-255 (#7577).  Encode::Guess does not load.`
- **ns-indirect-object-scalar**: the #381 sentence: `PCL calls h("F") -- silently, when h is defined in the calling package.`
- **ns-lvalue-subs**: add `The METHOD spelling ($o->n = 5, $o->n += 1) does not die: the value is lost without a word (#6979).`
- **ns-sig**: add `USR2 is used by SBCL itself: kill 'USR2' on the own process HANGS it, with a handler or without (#2374).`
- **ns-warnings**: add `Five default-off warnings are printed always, and call $SIG{__WARN__}: join over undef (#2940), sprintf's redundant argument (#5211), its missing argument and invalid conversion, substr outside of string (#7579).`
- **ns-nesting-depth**: replace `at depth 2,500 loads and runs correctly` by `measured s555n on a shared box: 300 levels 4.5 s, 500 levels 11.4 s, 1,000 not done in 110 s (#7572).`
- **ns-eval-unconvertible-decl**: replace `Every measured instance is input perl itself rejects`: `Most measured instances are; my ($p, $q), $x as the LAST statement is valid perl and is refused too (#7574; put 1; after it).`  Its fourth example is also valid without `use strict` (`my($a,$b),$x,my($c,$d)`).
- **ns-computed-goto**: add `The spelling goto ("A", "B")[$i] is read as a call and dies "Undefined subroutine &main::goto" (#7575).`
- **ns-builtins-ruled-out**: add `With a bareword STDIN / STDOUT argument the text is "The variable STDIN is unbound." (#7576).`
- **ns-error-location**: add to the list: `a failed method lookup (Can't locate object method ...) names "-" line 1 (#2109).`

### TRUE entries with a stale sentence

- **ns-reset**: the reason says one-time matches were removed in perl 5.38.  `m?pat?` is still in perl; only the form without `m` is gone.
- **ns-xs**: "POSIX and other XS modules must be stubbed in `lib/` by hand": POSIX has a shim.
- **ns-format-write**: `write` answers 1 and prints nothing, without an announcement: a silent loss of output.  The entry says so now; the missing announcement (rule 12) is the open task #5962.

## Entries nothing cites

23 entries are named by no task, no skip-registry row and no baseline row, searched by id and by the first words of the heading; the 15 index and guide
headings are not counted, nor are the tasks filed here.  An entry may still name its task in its own text.

ns-ruled-refusal-shape, ns-use-open-computed, ns-use-list-barewords, ns-version-core-inc, ns-fork, ns-lazy-arg-eval, ns-re-optimization, ns-env-tz,
ns-tie-filehandle, ns-sort-ab-package-switch, ns-autodie, ns-ternary-array-lvalue, ns-eval-unconvertible-decl, ns-our-alias-region,
ns-anon-sub-prototype-attr, ns-my-sub-only-body, ns-lexical-sub-indirect, ns-scalar-glob-iterator, ns-symbolic-demote, ns-fcntl-struct,
ns-loop-control-indirect, ns-builtins-ruled-out, ns-attributes.

## The nine rare forms of `local` (`docs/local-known-differences.md`)

One program per form; all nine still differ as listed: `TRUE`.

| form | perl | PCL |
|---|---|---|
| A1 a `local` inside `@{[ ... ]}` | `outer` | `inner` (silent) |
| A2 the value of a `local` hash, of `local $,` | `4 -` | `2 undef` (silent) |
| A3 a `local` inside `?:` | `q q` | dies, not supported (#3370) |
| B1 `local ${h{k}}` | `in 2` | dies, statement not supported |
| B2 a nested group in a `local` list | `123` | dies, statement not supported |
| B3 a symbolic array in a `local` list | `x/y` | dies, statement not supported |
| C1 a `local` element past the end | `5` | `3` (silent) |
| C2 a hash slice in a `local` list | `- red blue` | `- b red` (silent) |
| C3 a bare `local $0;` | defined, empty | undef (silent) |

## The table

| id | verdict | perl | PCL | evidence |
|---|---|---|---|---|
| ns-how-to-read | **not-a-program** |  |  | the reader's guide |
| ns-ruled-refusal-shape | TRUE | `1 (exit 0)` | `trapped: PCL: smart match (~~) is not supported -- removed in perl 5.42, at s-ns-ruled-...` | first differing line |
| ns-short-list | **not-a-program** |  |  | a list of pointers into the entries |
| ns-index | **not-a-program** |  |  | an index heading |
| ns-index-values | **not-a-program** |  |  | an index heading |
| ns-index-strings | **not-a-program** |  |  | an index heading |
| ns-index-regexes | **not-a-program** |  |  | an index heading |
| ns-index-subs | **not-a-program** |  |  | an index heading |
| ns-index-control-flow | **not-a-program** |  |  | an index heading |
| ns-index-oo | **not-a-program** |  |  | an index heading |
| ns-index-packages | **not-a-program** |  |  | an index heading |
| ns-index-compile-model | **not-a-program** |  |  | an index heading |
| ns-index-errors | **not-a-program** |  |  | an index heading |
| ns-index-builtins | **not-a-program** |  |  | an index heading |
| ns-index-internals | **not-a-program** |  |  | an index heading |
| ns-index-no-longer | **not-a-program** |  |  | an index heading |
| ns-boolean-ref-identity | TRUE | `same ref: yes (exit 0)` | `same ref: no (exit 0)` | first differing line |
| ns-literal-writable-in-foreach | TRUE | `died: Modification of a read-only value attempted at s-ns-literal-writable-in-foreach.p...` | `written (exit 0)` | first differing line |
| ns-raw-topic-for-range | TRUE | `<9><9><9> (exit 0)` | `<1><2><3> (exit 0)` | first differing line |
| ns-weaken-no-free | TRUE | `freed (exit 0)` | `still there (exit 0)` | first differing line |
| ns-readonly-undef-stash | TRUE | `died: Modification of a read-only value attempted at s-ns-readonly-undef-stash.pl line ...` | `lived (exit 0)` | first differing line |
| ns-live-stash-hashes | TRUE | `GLOB (exit 0)` | `REF (exit 0)` | first differing line |
| ns-caller-fidelity | TRUE | `main::__ANON__ (exit 0)` | `none (exit 0)` | first differing line |
| ns-error-text | TRUE | `syntax error at (eval 1) line 1, near "* 2 ) (exit 0)` | `PCL: statement dropped at (eval) line 1: 1 +* 2 -- Handle single node of unknown type. ...` | first differing line |
| ns-error-location | **WIDER** | `x at (eval 1) line 1. (exit 0)` | `x at - line 1. (exit 0)` | the list of what is left omits a failed METHOD lookup: `Foo->bar`, `$o->nometh` die `at - line 1.`: open task #2109 (LOUD; it carries no frequency) |
| ns-unicode-semantics | TRUE | `0 (exit 0)` | `1 (exit 0)` | first differing line |
| ns-use-bytes | TRUE | `226 (exit 0)` | `9786 (exit 0)` | first differing line |
| ns-above-10ffff | TRUE | `1114112 (exit 0)` | `65533 (exit 0)` | first differing line |
| ns-quote-delimiters | **NARROWER** | `<none> (exit 255)` | `a (exit 0)` | its own example (`ok /q*/, "four"`) runs now, also with `ok` declared first (qd1); the form is still reached by a paired Unicode delimiter (epd1), uncaught with a Lisp backtrace (#7580) |
| ns-use-vn-warnings | TRUE | `W: Use of uninitialized value $u in concatenation (.) or string at ns-use-vn-warnings.p...` | `7 (exit 0)` | first differing line |
| ns-control-char-globs | TRUE | `line one (exit 0)` | `undef (exit 0)` | first differing line |
| ns-unicode-case-folding | TRUE | `2 (exit 0)` | `1 (exit 0)` | first differing line |
| ns-unicode-properties | **NARROWER** | `match (exit 0)` | `died: Can't find Unicode property definition "lb=AL" in regex; marked by <-- HERE in m/...` | `\p{gcb=...}` works; `wb` `sb` `ea` `lb` `nv` `bc` still die tidily |
| ns-encode-codecs | **WIDER** | `a (exit 0)` | `died: Unknown encoding 'big5' at s-ns-encode-codecs.pl line 1. (exit 0)` | says Encode::Encoder fails at load; it loads and `->utf8` gives wrong octets (#7577, SILENT, rare). Encode::MIME::Header works once `use`d (NARROWER there) |
| ns-unicode-normalize | TRUE | `MAYBE (exit 0)` | `[] (exit 0)` | first differing line |
| ns-sig-die-warn | TRUE | `D: called (exit 0)` | `err (exit 0)` | first differing line |
| ns-diagnostics-explanations | TRUE |  |  | STDOUT and exit the same; perl's 19 STDERR lines of explanation are absent |
| ns-indirect-object-scalar | **WIDER** | `did FOO (exit 0)` | `died: PCL: statement not supported at s-ns-indirect-object-scalar.pl line 1: my $d = do...` | says `print h F` dies; it calls `main::h("F")` and prints (`main h(F)`, perl `F-h`; .b, hF, hF2): SILENT, open task #381 (rare), whose subject also says CRASH |
| ns-given-when | TRUE | `two (exit 0)` | `died: PCL: given/when (feature 'switch') is not supported -- removed in perl 5.42, at s...` | first differing line |
| ns-cfor-init-my-hash | TRUE | `3 (exit 0)` | `<none> (exit 1)` | first differing line |
| ns-args-aliasing | TRUE | `ab (exit 0)` | `b (exit 0)` | first differing line |
| ns-use-english | TRUE | `2 (exit 0)` | `0 (exit 0)` | first differing line |
| ns-regex-code-blocks | TRUE | `set (exit 0)` | `undef (exit 0)` | first differing line |
| ns-regex-recursion | TRUE | `m (exit 0)` | `died: Character '1' may not follow '(?' in regex; marked by <-- HERE in m/^(\((?:x\|(? <...` | first differing line |
| ns-regex-control-verbs | TRUE | `m (exit 0)` | `died: Quantifier '*' not allowed in regex; marked by <-- HERE in m/a+( <-- HERE *SKIP)b...` | first differing line |
| ns-format-write | TRUE | `ab        3 (exit 0)` | `written (exit 0)` | first differing line |
| ns-internals | TRUE | `died (exit 0)` | `written (exit 0)` | first differing line |
| ns-local-elements-globs | TRUE | `died: Can't use an undefined value as an ARRAY reference at s-ns-local-elements-globs.p...` | `lived (exit 0)` | first differing line |
| ns-stash-alias-symbolic | TRUE | `aliased::PKG::sub (exit 0)` | `pal::sub (exit 0)` | first differing line |
| ns-typeglob-internals | TRUE | `pie (exit 0)` | `undef (exit 0)` | first differing line |
| ns-glob-value-ops | TRUE | `7 (exit 0)` | `*main::7 (exit 0)` | first differing line |
| ns-local-rare-forms | TRUE | `outer (exit 0)` | `inner (exit 0)` | first differing line |
| ns-sort-scalar-context | TRUE | `undef (exit 0)` | `ARRAY (exit 0)` | first differing line |
| ns-compile-form-names-sub-lexical | TRUE | `begin [undef] (exit 0)` | `3 (exit 0)` | first differing line |
| ns-empty-list-default-arg | TRUE | `undef (exit 0)` | `4 (exit 0)` | first differing line |
| ns-dollar-zero | TRUE | `os renamed (exit 0)` | `os not renamed (exit 0)` | first differing line |
| ns-exec-argv0 | TRUE | `myname (exit 0)` | `sh (exit 0)` | first differing line |
| ns-in-memory-std-handle | TRUE | `failed: Bad file descriptor (exit 0)` | `opened (exit 0)` | first differing line |
| ns-use-open-computed | TRUE | `1 (exit 0)` | `2 (exit 0)` | first differing line |
| ns-use-list-barewords | TRUE | `2 3 (exit 0)` | `<none> (exit 255)` | first differing line |
| ns-computed-constant-names | TRUE | `5 (exit 0)` | `<none> (exit 0)` | first differing line |
| ns-bareword-run-time-sub | TRUE | `true (exit 0)` | `false (exit 0)` | first differing line |
| ns-version-vstring-literal | TRUE | `v1.02.3 v1.2.3 v1.02.3 (exit 0)` | `v1.2.3 v1.2.3 v1.02.3 (exit 0)` | first differing line |
| ns-version-core-inc | TRUE | `inc unset (exit 0)` | `inc set (exit 0)` | first differing line |
| ns-perlio-layers | TRUE | `3 (exit 0)` | `2 (exit 0)` | first differing line |
| ns-defer | TRUE | `body (exit 0)` | `died: PCL: defer blocks are not supported, at ns-defer.pl line 1 (exit 0)` | first differing line |
| ns-hex-float | **GONE** | `identical` | `identical` | 4 programs identical (.pl .v1 .v2 .v3) |
| ns-xs | TRUE | `loaded (exit 0)` | `died: Can't locate Compress/Raw/Bzip2.pm in @INC (the module is XS and has no PCL build...` | one sentence is stale (POSIX has a shim); see "The edits" |
| ns-begin-installed-parse | TRUE | `one(a) b (exit 0)` | `one(a b) (exit 0)` | first differing line |
| ns-source-filters | TRUE | `loaded (exit 0)` | `died: Can't locate Filter/Util/Call.pm in @INC (the module is XS and has no PCL build -...` | first differing line |
| ns-fork | **GONE** | `identical` | `identical` | 3 programs identical (.pl .v1 .v2); the text already says SUPPORTED. Its caveat (a fork after threads) cannot be written in Perl under PCL and was not probed |
| ns-sig | **WIDER** | `-1 (exit 0)` | `512 (exit 0)` | says a signal without a handler kills as in perl; `kill 'USR2', $$` hangs the process: open task #2374 (LOUD, a hang; it carries no frequency) |
| ns-regex-charset-modifiers | TRUE | `0 (exit 0)` | `1 (exit 0)` | first differing line |
| ns-regex-n-modifier | TRUE | `undef (exit 0)` | `[hello] (exit 0)` | first differing line |
| ns-reset | TRUE | `cleared (exit 0)` | `still set (exit 0)` | the reason given is stale: `m?pat?` is still in perl; see "The edits" |
| ns-current-sub | TRUE | `__SUB__ (exit 0)` | `CODE (exit 0)` | first differing line |
| ns-scalar-copy-identity | **GONE** | `identical` | `identical` | 4 programs identical (.pl .v1 .v2, statid) |
| ns-computed-goto | **WIDER** | `b (exit 0)` | `skipped (exit 255)` | says announced, then falls through; `goto ("A", "B")[1]` dies `Undefined subroutine &main::goto` (#7575, LOUD, rare) |
| ns-goto-nested-block | TRUE | `in (exit 0)` | `died: PCL: unsupported goto into a while loop at s-ns-goto-nested-block.pl line 1. (exi...` | first differing line |
| ns-goto-forward-unlowered | TRUE | `m (exit 0)` | `skipped (exit 0)` | first differing line |
| ns-lvalue-subs | **WIDER** | `42 (exit 0)` | `died: PCL: statement not supported at ns-lvalue-subs.pl line 1: field() = 42; -- PCL: C...` | says a run-time die; the method spelling `$o->n = 5` is lost without a word: open task #6979 (SILENT, rare) |
| ns-prototype | TRUE | `2 (exit 0)` | `4 (exit 0)` | first differing line |
| ns-signature-feature-off | TRUE | `outer (exit 0)` | `arg (exit 0)` | first differing line |
| ns-bare-if-empty | **GONE** | `identical` | `identical` | 3 programs identical (.pl .v1 .v2); the text already says RESOLVED |
| ns-invalid-perl | TRUE | `rejected (exit 0)` | `accepted (exit 0)` | first differing line |
| ns-pack-pointers | TRUE | `8 (exit 0)` | `died: Invalid type 'p' in pack (exit 0)` | first differing line |
| ns-destroy-gc | TRUE | `D1 (exit 0)` | `after block (exit 0)` | first differing line |
| ns-escaping-filehandle | TRUE | `5 (exit 0)` | `0 (exit 0)` | first differing line |
| ns-dirhandle-snapshot | TRUE | `fd (exit 0)` | `undef (exit 0)` | first differing line |
| ns-utime-handle-path | TRUE | `1 (exit 0)` | `0 (exit 0)` | first differing line |
| ns-reopen-through-copy | TRUE | `same (exit 0)` | `new (exit 0)` | first differing line |
| ns-lazy-arg-eval | **NARROWER** | `yy (exit 0)` | `xx (exit 0)` | its own example (`join`) is perl's now, 3 programs; `sprintf("%s%s%s", $u, $g, $g)` and `"" . $u . $g` with a handler that writes `$g` still differ |
| ns-refaliasing | TRUE | `rejected (exit 0)` | `accepted (exit 0)` | first differing line |
| ns-declared-refs | TRUE | `5 (exit 0)` | `died: PCL: a declared reference after 'state' is not supported (write '\state ...'; #33...` | first differing line |
| ns-perl-internals-readouts | TRUE | `leavesub (exit 0)` | `died: B::OP::name is not supported by PCL (PCL has no op tree; see docs/not-supported.m...` | first differing line |
| ns-re-optimization | TRUE | `3 (exit 0)` | `died Undefined subroutine &re::optimization called at ns-re-optimization.pl line 1. (ex...` | first differing line |
| ns-constant-folding-readout | TRUE | `W: Constant subroutine main::c1 redefined at (eval 1) line 1. (exit 0)` | `end (exit 0)` | first differing line |
| ns-triple-deref | **WIDER** | `42 (exit 0)` | `798199REF(0x1) (exit 0)` | says no longer a limitation; `"$$$r"` in a string, here-doc or pattern prints the PID (#7570, SILENT, ordinary); `$$$q++`, `chomp $$$q`, `for ($$$q)` write a copy (#7571, SILENT, rare); `&$$r(1)` is a dropped statement (#7521, open, loud) |
| ns-string-eval-context | **GONE** | `identical` | `identical` | 3 programs identical (.pl .v1, sevctx). What is left is ns-warnings (.v2: a warning is missing) and #1460 |
| ns-env-tz | **GONE** | `identical` | `identical` | 3 programs identical (.pl .v2 .v3): `localtime` follows `$ENV{TZ}`. The zone NAME of `%Z` still differs (.v1: `JST` / `UTC+09`): open task #5042, in no entry |
| ns-hash-bucket-stats | **NARROWER** | `256 (exit 0)` | `128 (exit 0)` | "not available in lib/" is stale: the shim answers placeholders and announces them; `bucket_stats` is still empty |
| ns-max-nested-eval-begin | **WIDER** | `refused (exit 0)` | `ran (exit 0)` | says a transpile error; the store is accepted and has no effect (#7573, SILENT, rare) |
| ns-tied-hash-scalar | TRUE | `none (exit 0)` | `keys (exit 0)` | first differing line |
| ns-tied-inc | TRUE | `loaded (exit 0)` | `died: Can't locate TiMod.pm in @INC (@INC contains: ) at s-ns-tied-inc.pl line 1. (exit 0)` | first differing line |
| ns-tie-filehandle | TRUE | `destroyed (exit 0)` | `end (exit 0)` | first differing line |
| ns-sparse-arrays | TRUE | `vivified (exit 0)` | `hole (exit 0)` | first differing line |
| ns-sort-ab-writes | TRUE | `10 (exit 0)` | `-1 (exit 0)` | first differing line |
| ns-block-ends-in-package | TRUE | `42 (exit 0)` | `XT (exit 0)` | first differing line |
| ns-require-caller-package | TRUE | `Foo (exit 0)` | `main (exit 0)` | first differing line |
| ns-sort-ab-package-switch | **GONE** | `identical` | `identical` | 3 programs identical (.pl .v1 .v3); the .v2 variant is rejected by perl |
| ns-mro | TRUE | `D B A C (exit 0)` | `D B C A (exit 0)` | first differing line |
| ns-split-lhs-limit | TRUE | `1 (exit 0)` | `3 (exit 0)` | first differing line |
| ns-integers-unbounded | TRUE | `18446744073709551615 (exit 0)` | `394020061963944792122790401001436138050797392704654466679482934042457217714972106114142...` | first differing line |
| ns-number-flag | TRUE | `49.48 (exit 0)` | `56 (exit 0)` | first differing line |
| ns-use-integer | TRUE | `-9223372036854775808 (exit 0)` | `9223372036854775808 (exit 0)` | a pointer heading (to ns-integers-unbounded): a large shift is perl's, wraparound is not |
| ns-use-integer-overload | TRUE | `42 (exit 0)` | `died: Operation "0+": no method found, argument in overloaded package S at s-ns-use-int...` | first differing line |
| ns-pow-exact-integer | **GONE** | `identical` | `identical` | 3 programs identical (.pl .v1 .v2); the text already says FIXED |
| ns-class-syntax | TRUE | `3 (exit 0)` | `died: PCL: feature 'class' is not supported, at ns-class-syntax.pl line 1 (exit 0)` | first differing line |
| ns-nul-identifiers | TRUE | `3 (exit 0)` | `undef (exit 0)` | first differing line |
| ns-nesting-depth | **WIDER** | `2999 (exit 0)` | `<none> (exit 124)` | says 2,500 levels load and run; 1,000 did not end in 110 s, 500 took 11.4 s (#7572, LOUD: time, rare) |
| ns-autodie | **NARROWER** | `outside: plain (exit 0)` | `outside: dies (exit 0)` | the message now carries `at FILE line N`; the file scope and the unwrapped list still differ |
| ns-bigint | TRUE | `Math::BigInt (exit 0)` | `plain (exit 0)` | first differing line |
| ns-compile-hints | TRUE | `undef (exit 0)` | `1 (exit 0)` | first differing line |
| ns-scope-end-is-unit-end | TRUE | `inner block hook (exit 0)` | `b3 (exit 0)` | first differing line |
| ns-fieldhash-no-gc | TRUE | `0 (exit 0)` | `1 (exit 0)` | first differing line |
| ns-package-stash-pp | TRUE | `has (exit 0)` | `hasnt (exit 0)` | run with the CPAN-D sample's copies of the module: it is not installed here |
| ns-ternary-array-lvalue | **GONE** | `identical` | `identical` | 3 programs identical (.pl .v1 .v2) |
| ns-eval-multi-package | **GONE** | `identical` | `identical` | 3 programs identical (.pl .v1 .v2); the text already says RESOLVED |
| ns-eval-unconvertible-decl | **WIDER** | `   Can't declare scalar dereference in "my" at (eval 1) line 1, at EOF (exit 0)` | `   PCL: unsupported in string eval: trailing declaration has no value at (eval 1) line ...` | says every such text is perl-invalid; `my ($p, $q), $x` as the last statement is valid and refused (#7574, LOUD, rare) |
| ns-eval-tail-compile-time | TRUE | `0 (exit 0)` | `1 (exit 0)` | first differing line |
| ns-form-above-64k | TRUE | `300 (exit 0)` | `PCL: unsupported: a single generated top-level form of 134859 chars exceeds the 64000-c...` | first differing line |
| ns-our-alias-region | TRUE | `1 2 (exit 0)` | `<none> (exit 1)` | first differing line |
| ns-anon-sub-prototype-attr | **GONE** | `identical` | `identical` | 3 programs identical (.pl .v1 .v3); the text already says RESOLVED |
| ns-variable-attributes | TRUE | `MOD Foo (exit 0)` | `5 (exit 0)` | first differing line |
| ns-regex-script-run | TRUE | `m (exit 0)` | `died: Quantifier '*' not allowed in regex; marked by <-- HERE in m/( <-- HERE *sr:\w+)/...` | first differing line |
| ns-regex-extended-class | TRUE | `m (exit 0)` | `died: Character '[' may not follow '(?' in regex; marked by <-- HERE in m/(? <-- HERE [...` | first differing line |
| ns-warnings | **WIDER** | `W: Use of uninitialized value $u in addition (+) at ns-warnings.pl line 1. (exit 0)` | `undef (exit 0)` | says a default-off diagnostic stays absent; five are printed with no `use warnings`: `substr` and `sprintf` (#7579, LOUD, rare), `join` #2940, `Redundant argument` #5211 |
| ns-will-not-stay-shared | TRUE | `10 (exit 0)` | `<none> (exit 1)` | first differing line |
| ns-my-sub-only-body | TRUE | `0 undef (exit 0)` | `1 [1] (exit 0)` | first differing line |
| ns-unary-plus-one-paren-lhs | TRUE | `2 7 (exit 0)` | `8 8 (exit 0)` | first differing line |
| ns-operator-named-subs | TRUE | `5 (exit 0)` | `died: PCL: statement not supported at s-ns-operator-named-subs.pl line 1: my $r = \&+; ...` | first differing line |
| ns-deep-recursion | TRUE | `20000 (exit 0)` | `END 1 (exit 1)` | first differing line |
| ns-tls-slots | **not-a-program** |  |  | a size limit (about 3,550 packages). Two probes under `PCL_TLS_LIMIT` 1024 and 900 (300 and 250 sort packages) ran to the end like perl, so I did not reach the death; `Pl/t/die-exit-status-01.t` does reach it, in the gate |
| ns-insensitive-begin-window | TRUE | `scalar (exit 0)` | `void (exit 0)` | first differing line |
| ns-lexical-sub-indirect | TRUE | `L (exit 0)` | `undef Undefined subroutine &main::f called at (eval 1) line 1. (exit 0)` | first differing line |
| ns-scalar-glob-iterator | TRUE | `gg_1.t gg_1.t (exit 0)` | `gg_1.t  (exit 0)` | first differing line |
| ns-symbolic-demote | TRUE | `7 (exit 0)` | `3 (exit 0)` | first differing line |
| ns-fcntl-struct | TRUE | `0 but true (exit 0)` | `died: PCL: fcntl with a packed-structure argument is not implemented at cl/pack-impl.pl...` | first differing line |
| ns-nonblocking-read | TRUE | `at once (exit 0)` | `waited (exit 0)` | first differing line |
| ns-loop-control-indirect | TRUE | `1 (exit 0)` | `died: Can't "last" outside a loop block at LcM.pm line 1. (exit 0)` | first differing line |
| ns-strict-refs | TRUE | `died: Can't use string ("xx") as a HASH ref while "strict refs" in use at s-ns-strict-r...` | `lived (exit 0)` | first differing line |
| ns-undef-glob-slot | TRUE | `ref (exit 0)` | `undef (exit 0)` | first differing line |
| ns-digest-corners | **NARROWER** | `d3065faeb29819ea7bc2f7b8ac9b10c38d57c09f (exit 0)` | `died: Digest::SHA::add_bits: a bit count that is not a multiple of 8 (3) is not impleme...` | the wide-character death now carries perl's location; `context`, `add_bits`, `getstate` still differ |
| ns-storable | TRUE | `050b02000000011705636166c3a9 (exit 0)` | `050b02000000010a04636166e9 (exit 0)` | first differing line |
| ns-hires-timers | TRUE | `alrm (exit 0)` | `died: Undefined subroutine &Time::HiRes::ualarm called at s-ns-hires-timers.pl line 1. ...` | first differing line |
| ns-data-handle-no-file | TRUE | `none (exit 0)` | `got section (exit 0)` | first differing line |
| ns-builtin-override | TRUE | `overridden (exit 0)` | `end (exit 0)` | first differing line |
| ns-posix | TRUE | `POSIX::SigSet (exit 0)` | `died: Can't locate object method "new" via package "POSIX::SigSet" (perhaps you forgot ...` | first differing line |
| ns-match-scope-residue | TRUE | `b (exit 0)` | `x (exit 0)` | first differing line |
| ns-undef-code-stub | TRUE | `exists (exit 0)` | `no (exit 0)` | first differing line |
| ns-regex-escapes | **NARROWER** | `m (exit 0)` | `died: PCL: \b{sb} is not supported (docs/not-supported.md ns-regex-escapes) at s-ns-reg...` | the row `(?p)` says refused; it works. The rest of the table as listed |
| ns-charnames-runtime | TRUE | `WHITE SMILING FACE (exit 0)` | `died: PCL: charnames::viacode is not supported (the run-time charnames API; \N{NAME} li...` | first differing line |
| ns-builtins-ruled-out | **WIDER** | `undef (exit 0)` | `died: Undefined subroutine &main::msgget called at s-ns-builtins-ruled-out.pl line 1. (...` | says `Undefined subroutine &main::ioctl`; `ioctl(STDIN, ...)` dies `The variable STDIN is unbound.` (#7576, LOUD, rare) |
| ns-builtin-lexical | TRUE | `died: Undefined subroutine &main::true called at (eval 1) line 1. (exit 0)` | `seen outside (exit 0)` | first differing line |
| ns-command-line-switches | TRUE |  |  | not Perl code: `pcl -T` announces and `${^TAINT}` is 0 (perl 1); `pcl -d` is refused, exit 2. The `-C`, `-U`, `-f` and `#!` bullets were not probed |
| ns-first-run | TRUE |  |  | `pcl` on a script whose module is new, three runs: the module's own import ran 2, 1, 1 times (perl once a run) |
| ns-cache-same-size-rewrite | TRUE |  |  | `pcl`: a module rewritten at the same size and mtime answers `one`, perl `two` |
| ns-attributes | TRUE | `assigned 5 (exit 0)` | `died: PCL: Can't modify non-lvalue subroutine call in assignment at (eval 1) line 1. (e...` | first differing line |
| ns-hash-util | TRUE | `a value (exit 0)` | `0 (exit 0)` | first differing line |
| ns-zlib | TRUE | `Compress::Raw::Zlib::inflateScanStream (exit 0)` | `died: Compress::Raw::Zlib::InflateScan is not implemented in PCL (task #3161) at s-ns-z...` | first differing line |
| ns-b | TRUE | `B::CV (exit 0)` | `died: B::main_cv is not supported by PCL (PCL has no perl interpreter internals: no SVs...` | first differing line |
| ns-extra-paired-delimiters | **WIDER** | `a b c (exit 0)` | `<none> (exit 0)` | says loud both times; `qw` with a paired delimiter drops the rest of the file, exit 0 (#7580, SILENT, rare) |
| ns-overload-copy-constructor | TRUE | `<none> (exit 255)` | `o=6 c=6 (exit 0)` | first differing line |
| ns-tap-layer-rare | TRUE | `[0] (exit 1)` | `[] (exit 1)` | first differing line |
| ns-test2 | TRUE | `# Seeded srand with seed '20261225' from local date. (exit 0)` | `<none> (exit 124)` | perl `ok 3 - after`, PCL `ok 3 - after # TODO why`; from its own leg (the first compile passes the probe's 120 s) |
| ns-version-check-gaps | TRUE | `died: strict version 99 required--this is only version 1.13 at (eval 1) line 1. (exit 0)` | `accepted (exit 0)` | first differing line |
| ns-socket-subset | TRUE | `140 (exit 0)` | `94 (exit 0)` | first differing line |
| ns-import-effect-conditions | TRUE | `2 (exit 0)` | `1 (exit 0)` | first differing line |
| ns-seam-shadow-brace | TRUE | `1 (exit 0)` | `<none> (exit 255)` | first differing line; gone since s557u (#6662) |
| ns-qualified-beside-lexical | TRUE | `2g (exit 0)` | `22 (exit 0)` | first differing line |
| ns-my-init-reads-inner | TRUE | `<5 1> (exit 0)` | `< 1> (exit 0)` | first differing line |
| ns-list-refgen-deref | TRUE | `2 SCALAR (exit 0)` | `1 ARRAY (exit 0)` | first differing line |
| ns-use-version-filetest | TRUE | `[undef] (exit 0)` | `[-w] (exit 0)` | first differing line |
| ns-cfor-cond-my | TRUE | `1,2,3 (exit 0)` | `undef,undef,undef (exit 0)` | first differing line |
| ns-env-values-copy | TRUE | `qx (exit 0)` | `q (exit 0)` | first differing line |
| ns-ternary-elem-alias | TRUE | `ax (exit 0)` | `a (exit 0)` | first differing line |
