# What PCL deliberately does not do

Perl behaviours PCL does not reproduce, each with the reason and the
observable difference.  If a `perl-tests/` assertion fails and the cause is
listed here, that is by design — **grep this file before investigating a
failure.**

**The contract (the project`s owner, 2026-12-02): a difference from perl that this
file does not list is a bug.**  It is either fixed or, if it is a rare spelling or
too expensive to follow, listed here with its reason -- there is no third state.
Every compatibility number PCL publishes names its corpus, its date, its pass
count and its total ([`STATUS.md`](STATUS.md)).

Nothing here is hidden at run time: the assertions that cover these
behaviours still run, matched by the declarative skip registry
(`cl/skip-registry.lisp`), which is why `perl-tests/*.t` stays
byte-identical to perl's own test files ([`test-skip-registry.md`](test-skip-registry.md)).

<a id="ns-how-to-read"></a>
## How to read an entry

Every entry has the same shape: **Perl behaviour** → **PCL behaviour** →
**Rationale**, usually followed by **Affected tests**.  A tag in the heading
says how permanent it is:

| tag in the heading | meaning |
|---|---|
| *(no tag)* | **permanent.** Replicating it would mean copying an interpreter implementation detail with no payoff for real code. |
| **[DEFERRED]**, **[MAYBE LATER]** | **planned.** Implementable, not rejected — tracked in the README roadmap. |
| **[PARTIAL]**, **[INTERIM]** | **half there.** The common spelling works; the entry says which one does not. |
| **[RESOLVED]**, **[IMPLEMENTED]** | **no longer a limitation.** Kept so the history and the test rows stay traceable. |

> **Every section has a STABLE ID** (s531b, Fable ruling s531 #5): the
> `<a id="ns-..."></a>` line above its heading.  A failing row that this
> section explains cites it as `NS:<id>` in its cause
> ([`failure-cause-classes.md`](failure-cause-classes.md), "The grammar"),
> and `Pl/t/verdict-register-01.t` checks that every cited id exists.  The id
> is assigned by the section's author when the section is written and NEVER
> changes with the heading text (the Index's links below follow the heading
> and do); a split keeps the parent's id; a section that stops being a
> limitation keeps its id with `<!-- RETIRED -> <successor id> -->` (or a bare
> `<!-- RETIRED -->`) after the anchor, and a cause citing a retired id is
> stale, like one citing a closed task.  `tools/ns-ids.pl --list | --check` is
> the one reader.

> **A note on citations.** Entries that cite `docs/fable-answers-sNNN.md` name
> a design-review record removed from the tree in s440; the ruling itself is
> indexed in [`DECIDED.md`](DECIDED.md), and the record is readable from
> history (`git show 959bf43:docs/fable-answers-sNNN.md`).  `sNNN` names a
> working session, `#NNN` an internal task.

<a id="ns-ruled-refusal-shape"></a>
### The shape of a ruled refusal (RULED s465 by the USER; task #1037)

A handful of entries below are **refusals**: PCL recognises the construct,
declines to translate it, and says so in perl's own words.  Since s466 every
one of them is a **STATEMENT-level** event, the same shape as the drop form
(`docs/ir-spec.md` §9.3):

* the file **transpiles**, and every other statement in it compiles and runs;
* the refused statement is replaced by a run-time `die` at its own site,
  carrying `PCL: <reason>, at FILE line N` — perl-shaped, and **trappable**:
  `eval { … }; $@` sees it like any other `die`;
* the emitted marker is `;; RULED REFUSAL: <reason>`, deliberately **not** the
  drop census's `;; PARSE ERROR:` key — a refusal is not a compiler gap to be
  closed, so it never enters the census that exists to be shrunk;
* the transpile also announces it once on stderr, with its own verb:
  `PCL: refused statement at FILE line N: <text> -- <reason>`;
* a program that never *reaches* the statement is unaffected;
* in `eval STRING` the refusal still arrives at transpile time and lands in
  `$@`, because there the emission is discarded and nothing could carry a
  run-time form — which is also exactly what perl does with code that does not
  compile.

**A refusal that aborted the whole transpile was a bug in the refusal, not a
property of the feature**: `perl-tests/state.t` and perl's own `t/op/state.t`
each contain exactly one `given` block in an otherwise supported file, and
each lost every one of its ~160 rows to it.

Three refusals are **not** statement-level, each for a reason of its own, and
each says so in its entry: [an `our` alias whose requalified region cannot be
determined](#an-our-alias-whose-requalified-region-contains-a-nested-package-statement-or-an-inner-scope-re-declaration)
(the unit is a *region*, not a statement), [a single generated top-level form
above 64k characters](#a-single-generated-top-level-form-above-64k-characters)
(the unit is a *generated form*), and the two [string](#string-eval-with-multiple-package-sections)
[eval](#string-eval-ending-in-an-unconvertible-declaration) refusals (the unit
is the eval, which is what perl's compile error covers too).

Example: ``print "before\n"; { no warnings; eval { print 1 ~~ [1, 2], "\n"; 1 } or print "trapped: $@" } print "after\n";`` -- first differing line: perl `1`, PCL `trapped: PCL: smart match (~~) is not supported -- removed in perl 5.42, at x...`.

<a id="ns-short-list"></a>
## The short list

The handful most likely to matter to a program that is otherwise portable:

* [`@_` argument aliasing](#_-argument-aliasing--partial-plain-my-lexicals-only) — partial: `$_[0] = 42` writes back to the caller's variable, array element or hash element; an element reached through a reference (`f($r->{k})`) gets a copy, and so can a number-only variable passed to a code reference or a method.
* [`tie` on a filehandle](#tie-on-a-filehandle--announced-not-silent-scalar-array-and-hash-tie-work) — announced, not silent; `tie` on a scalar, an array and a hash works.
* [Regex code blocks `(?{…})`](#regex-code-blocks-code-and-code) — CL-PPCRE has no equivalent.
* [`DESTROY` at GC time](#destroy-called-by-garbage-collector) — called at program exit only (global destruction), never at the last reference.
* [Warnings-gated diagnostics](#warnings-gated-diagnostics-are-absent-use-warnings-is-not-modelled) — `use warnings` is not modelled yet.
* [Error message text](#error-message-text-and-format) — die/`$@` *behaviour* matches; the wording is not a goal.
* [`format` / `write`](#format--write-report-formatting) and [source filters](#source-filters-filterutilcall-filtersimple-use-switch-).
* [Live symbol-table hashes `%Foo::`](#live-symbol-table-hashes-main-foo--deferred--see-roadmap) — keys/exists, sub and variable deletes and `*A:: = *B::` work; other writes do not.

<a id="ns-index"></a>
## Index

<a id="ns-index-values"></a>
### Values, scalars and the data model

* [Boolean REFERENCE identity and read-only booleans (`\!0`)](#boolean-reference-identity-and-read-only-booleans-0)
* [A LITERAL reached through `sort` / `reverse` / `grep` in a `foreach` list is writable](#a-literal-reached-through-sort--reverse--grep-in-a-foreach-list-is-writable)
* [A raw-topic `for (A..B)` loop: user code that WRITES the global `$_` is not seen by the body](#a-raw-topic-for-ab-loop-user-code-that-writes-the-global-_-is-not-seen-by-the-body)
* [Read-only constants via `\undef` stash tricks](#read-only-constants-via-undef-stash-tricks)
* [Scalar copy does not preserve reference/SV identity](#scalar-copy-does-not-preserve-referencesv-identity)
* [Sparse arrays (holes), element aliasing, and SV identity](#sparse-arrays-holes-element-aliasing-and-sv-identity)
* [Writing to `$a`/`$b` inside a sort comparator](#writing-to-ab-inside-a-sort-comparator)
* [Integers are unbounded: PCL has no 64-bit boundary](#integers-are-unbounded-pcl-has-no-64-bit-boundary--by-design--user-2026-09-07-revisit-pointer-task-1513) — no overflow to NV, no `use integer` wrap, no `%u`/`%d` clamp
* [`**` returns an exact integer where Perl returns a float (NV)](#-returns-an-exact-integer-where-perl-returns-a-float-nv--fixed-s473d--task-1248b) — **FIXED s473d (#1248(b))**; heading kept as a pointer for older citations
* [Bitwise operators on strings: PCL has no used-as-a-number flag](#bitwise-operators-on-strings-pcl-has-no-used-as-a-number-flag) — `"12" & "10"` is 8, perl's is the string "10"; listed 2026-12-06
* [`use integer` — large shift / overflow edge cases](#use-integer--large-shift--overflow-edge-cases) — pointer into the section above
* [Hex floating-point literals (`0x1.8p+1`)](#hex-floating-point-literals-0x18p1)
* [A ternary of two ARRAYS as a list-assignment target is assigned as a scalar (s552c, listed)](#ns-ternary-array-lvalue)

<a id="ns-index-strings"></a>
### Strings and Unicode

* [Unicode semantics differences](#unicode-semantics-differences) — and its four sub-cases:
  [`use bytes`](#use-bytes--byte-view-of-upgraded-strings),
  [code points above U+10FFFF](#code-points-above-u10ffff-perls-extended-utf-8),
  [`use vN` and default warnings](#use-vn-does-not-toggle-default-warnings),
  [control-character glob names](#control-character-glob-names-mordor-v-strings)
* [NUL bytes (and other control characters) in identifiers](#nul-bytes-and-other-control-characters-in-identifiers)
* [Unicode case folding and case mapping — DEFERRED, owner #1036](#unicode-case-folding-and-case-mapping--deferred-ruled-s465-owner-1036) — the ~370,000-row class ruled out of scope for v0.2 (regex PROPERTIES left it in s496a)
* [Unicode properties PCL does not generate](#unicode-properties-pcl-does-not-generate-s496a-task-2060) — `\p{ea=W}` `\p{lb=AL}` `\p{nv=1}` … die with perl's own "Can't find" text
* [Encode: encodings with no codec, and the out-of-scope sub-modules](#encode-encodings-with-no-codec-and-the-out-of-scope-sub-modules-task-2946) — big5, euc-kr, iso-2022-* … die `Unknown encoding`; Encode::Guess is absent

<a id="ns-index-regexes"></a>
### Regexes

* [Regex code blocks: `(?{code})` and `(??{code})`](#regex-code-blocks-code-and-code)
* [Regex recursion `(?R)` `(?1)` `(?&name)` — DIES at the first match (#2382)](#regex-recursion-r-1-1--1-name-pname-task-2382)
* [Unicode properties PCL does not generate](#unicode-properties-pcl-does-not-generate-s496a-task-2060)
* [Regex encoding modifiers (`/a`, `/d`, `/l`, `/u`)](#regex-encoding-modifiers-a-d-l-u)
* [Regex `/n` modifier — non-capturing groups](#regex-n-modifier--non-capturing-groups)
* [Regex script-run assertions `(*script_run:…)`](#regex-script-run-assertions-script_run--sr-and-the-atomic-pair)
* [Regex extended character classes `(?[ … ])`](#regex-extended-character-classes---)
* [`reset()` for one-match `?pattern?` and named captures](#reset-for-one-match-pattern-and-named-captures)
* [Regex control verbs: `(*SKIP)`, `(*FAIL)`, `(*MARK:name)`, `(*PRUNE)`, …](#regex-control-verbs-skip-fail-markname-prune-)
* [Regex escapes and constructs: passed through, translated, or refused (the audit table)](#ns-regex-escapes)
* [`charnames` at run time: the options are the file's, not the scope's](#ns-charnames-runtime)
* [The match variables' block scope: the residue (s550b, listed)](#ns-match-scope-residue)

<a id="ns-index-subs"></a>
### Subroutines, arguments and closures

* [`@_` argument aliasing — PARTIAL](#_-argument-aliasing--partial-plain-my-lexicals-only)
* [Lvalue subroutines — DEFERRED for now](#lvalue-subroutines--deferred-for-now-task-930)
* [`prototype()` — every definition spelling is registered; the residue](#prototype--every-definition-spelling-is-registered-s500a-the-residue)
* [Signature syntax is read as a signature even with the feature off](#signature-syntax-is-read-as-a-signature-even-with-the-feature-off)
* [`:prototype(...)` on an anonymous sub at the START of an expression](#prototype-on-an-anonymous-sub-at-the-start-of-an-expression)
* [Attributes on a variable declaration (`my $x : shared`)](#attributes-on-a-variable-declaration-my-x--shared-my-a--foo1)
* [`__SUB__` (current sub reference) — PARTIAL](#__sub__-current-sub-reference--partial--works-one-no-feature-residue)
* [A NAMED sub whose captured lexical is re-created per call or per iteration](#a-named-sub-whose-captured-lexical-is-re-created-per-call-or-per-iteration-perls-will-not-stay-shared)
* [A lexical sub (`my sub NAME`) reached from outside the token stream](#a-lexical-sub-my-sub-name-reached-from-a-place-that-is-not-the-token-stream)
* [A sub whose ONLY statement is a `my sub` declaration returns a value (s546, listed)](#ns-my-sub-only-body)
* [Subs NAMED by punctuation, and operator-shaped DSL spellings (List::Gen; s547a, listed)](#ns-operator-named-subs)
* [Deep recursion: about 15,000 nested calls (SBCL's binding stack; s551d)](#ns-deep-recursion)
* [Too many package variables: SBCL's thread-local slots (s552e)](#ns-tls-slots)
* [A BEGIN-time call between an import of `f` and the file's own proven `sub f` (s551d)](#ns-insensitive-begin-window)
* [Lazy argument evaluation / `$SIG{__WARN__}` side effects during argument build](#lazy-argument-evaluation--sig__warn__-side-effects-during-argument-build)

<a id="ns-index-control-flow"></a>
### Control flow

* [Computed goto (`goto EXPR`)](#computed-goto-goto-expr)
* [`given`/`when` / smart match (`~~`)](#givenwhen--smart-match-)
* [A C-style `for` whose init declares a hash in a `my` list dies untidily (s545d, listed)](#ns-cfor-init-my-hash)
* [A `my` in the CONDITION of a C-style `for` is one variable for all rounds (s553f, listed)](#ns-cfor-cond-my)
* [The VALUES of `%ENV` in a `foreach` list or `values %ENV` are copies (s553f, listed)](#ns-env-values-copy)
* [`re::regname`, `regnames`, `regnames_count`, `regmust`, `optimization` die when called (s555g, listed)](#ns-re-functions)
* [`defer { … }` blocks — DEFERRED](#defer----blocks--deferred--implementable-not-rejected)
* [An unlabelled `last`/`next`/`redo` through an indirect call, a string eval, or across compilation units](#an-unlabelled-lastnextredo-through-an-indirect-call-a-string-eval-or-across-compilation-units) — INTERIM, owner #1022 half (b)

<a id="ns-index-oo"></a>
### Objects and OO

* [`DESTROY` called by garbage collector](#destroy-called-by-garbage-collector)
* [A filehandle that ESCAPES its block is closed at a trigger or at exit, not at its last reference](#a-filehandle-that-escapes-its-block-is-closed-at-a-trigger-or-at-exit-not-at-its-last-reference) — owner #2006 (the moment), #5003, #5004
* [Perl 5.38 `class` / `field` / `method` syntax — DEFERRED](#perl-538-class--field--method-syntax--deferred--future-version)
* [Indirect object syntax with a SCALAR invocant — MAYBE LATER](#indirect-object-syntax-with-a-scalar-invocant-method-obj-list--maybe-later--user-decision-s425)
* [`tie` on a filehandle — announced, not silent](#tie-on-a-filehandle--announced-not-silent-scalar-array-and-hash-tie-work)
* [A tied hash with no `SCALAR` method, in scalar context, when it is empty (s547a, listed)](#ns-tied-hash-scalar)
* [A tied `@INC` (s551e, listed)](#ns-tied-inc)
* [`mro`: `get_isarev` answers the empty list, `get_pkg_gen` is not there](#ns-mro)
* [Overloaded `+=`, `++` on an object held by two variables (the `=` copy constructor)](#overloaded---on-an-object-held-by-two-variables-the--copy-constructor) — a class that overloads a mutating operator ITSELF, without `=`; the usual class (`+`, `-`, `.`) is unaffected

<a id="ns-index-packages"></a>
### Packages, globs and the symbol table

* [Live symbol-table hashes (`%main::`, `%Foo::`) — DEFERRED](#live-symbol-table-hashes-main-foo--deferred--see-roadmap)
* [`local` on hash/array elements and typeglobs](#local-on-hasharray-elements-and-typeglobs)
* [`local`: the rare forms that differ, listed by example](#local-the-rare-forms-that-differ-listed-by-example) — nine rare forms, each with a small program: [`local-known-differences.md`](local-known-differences.md)
* [Value of a block whose LAST statement is a `package` declaration](#value-of-a-block-whose-last-statement-is-a-package-declaration)
* [`sort` comparator `$a`/`$b` re-homing after an inline `package` switch](#sort-comparator-ab-re-homing-after-an-inline-package-switch)
* [An `our` alias whose requalified region contains a nested `package`](#an-our-alias-whose-requalified-region-contains-a-nested-package-statement-or-an-inner-scope-re-declaration)
* [A SYMBOLIC spelling of a package variable does not demote an identity-promoted lexical](#a-symbolic-spelling-of-a-package-variable-does-not-demote-an-identity-promoted-lexical-470)
* [`undef *GLOB` leaves an EMPTY aggregate slot where perl REMOVES it](#undef-glob-leaves-an-empty-aggregate-slot-where-perl-removes-it--a-read-does-not-re-vivify-it-and-a-write-is-noticed-at-the-next-read-1117)
* [A typeglob VALUE called as code: the one spelling left, `*{EXPR}->(...)` (s547a, narrowed s555f)](#ns-glob-value-ops)
* [`\&$x` of an UNDEF `$x` makes no `&main::` stub (s550b, listed)](#ns-undef-code-stub)
* [A required file with no `package` statement is compiled in `main`, not in the caller's package (s551e, listed)](#ns-require-caller-package)
* [`Package::Stash`: PCL's own pure-Perl backend, and the answers it cannot make exact (s552c, listed)](#ns-package-stash-pp)

<a id="ns-index-compile-model"></a>
### The compile model, `eval` and pragmas

* [Context propagation into string eval](#context-propagation-into-string-eval)
* [String eval with multiple package sections — RESOLVED s551e](#ns-eval-multi-package)
* [A scope-end hook runs when the FILE has compiled, not when its block has (`B::Hooks::EndOfScope`, s552c)](#ns-scope-end-is-unit-end)
* [String eval ending in an unconvertible declaration](#string-eval-ending-in-an-unconvertible-declaration)
* [A generated form too large to compile: a top-level form above 64k characters that cannot be split, a sub body above 600k](#a-generated-form-too-large-to-compile-a-top-level-form-above-64k-characters-that-cannot-be-split-a-sub-body-above-600k)
* [Pathological expression nesting depth (≥ ~10k) — DEFERRED](#pathological-expression-nesting-depth--10k--deferred--revisit-after-release-1)
* [Lexical compile-time hints (`$^H` / `%^H` scoping)](#lexical-compile-time-hints-h--h-scoping)
* [`autodie` — file scope, the built-ins it does not wrap](#ns-autodie)
* [`use strict 'refs'` — what is still not enforced (the write path, module imports, code refs)](#use-strict-refs--what-is-still-not-enforced-the-write-path-module-imports-code-refs)
* [A sub or prototype that only BEGIN-time code installs does not change the FILE's parse (the detector reports it)](#a-sub-or-prototype-that-only-begin-time-code-installs-does-not-change-the-files-parse-the-detector-reports-it)
* [Source filters (`Filter::Util::Call`, `Filter::Simple`, …)](#source-filters-filterutilcall-filtersimple-use-switch-)
* [`use feature 'extra_paired_delimiters'`: Unicode bracket pairs as quote delimiters](#use-feature-extra_paired_delimiters-unicode-bracket-pairs-as-quote-delimiters-task-1876) — experimental (5.36), in no bundle; refused loudly

<a id="ns-index-errors"></a>
### Errors, warnings and diagnostics

* [Error message text and format](#error-message-text-and-format)
* [Error messages: no "at FILE line N" location info](#error-messages-no-at-file-line-n-location-info)
* [Error compatibility for invalid Perl input](#error-compatibility-for-invalid-perl-input)
* [`$SIG{__DIE__}` and `$SIG{__WARN__}` handler invocation](#sig__die__-and-sig__warn__-handler-invocation)
* [`use diagnostics`: the long explanations are not printed](#use-diagnostics-the-long-explanations-are-not-printed) — the pragma loads and runs (a no-op shim); STDERR only
* [Warnings-gated diagnostics are absent (`use warnings` is not modelled)](#warnings-gated-diagnostics-are-absent-use-warnings-is-not-modelled)

<a id="ns-index-builtins"></a>
### Built-ins, I/O and the OS

* [`format` / `write` report formatting](#format--write-report-formatting)
* [Assigning `$0` does not change the OS process name](#assigning-0-does-not-change-the-os-process-name)
* [`exec { PROG } LIST` cannot set argv[0]; an emulated `exec` keeps a parent](#exec--prog--list-cannot-set-argv0-an-emulated-exec-keeps-a-parent)
* [`fork` — supported, with two narrow caveats](#fork--supported-with-two-narrow-caveats-not-a-general-gap)
* [Runtime `$ENV{TZ}` changes not reflected in `localtime`](#runtime-envtz-changes-not-reflected-in-localtime)
* [`glob` in SCALAR context — iterator keyed by pattern, not call site](#glob-in-scalar-context-the-iterator-is-keyed-by-the-pattern-perl-keys-it-by-the-call-site--accepted-divergence-for-v01--task-489)
* [`split` implicit LHS-arity limit](#split-implicit-lhs-arity-limit-my-ab--split-----split-)
* [`sort` in SCALAR context](#ns-sort-scalar-context) — perl documents it as undefined (5.40: undef); PCL answers the list
* [An explicitly EMPTY argument `(())` to an operator that defaults to `$_`](#ns-empty-list-default-arg) — read as no argument
* [A compile-time form in a SIGNATURE sub that names one of the sub's own lexicals](#ns-compile-form-names-sub-lexical) — runs at each call
* [`pack`/`unpack` — pointer types (`p`/`P`) and 80-bit long double (`D`)](#packunpack--pointer-types-pp-and-80-bit-long-double-d)
* [An IN-MEMORY handle opened onto STDOUT/STDERR/STDIN](#an-in-memory-handle-opened-onto-stdoutstderrstdin)
* [`use open` with a COMPUTED layer list](#use-open-with-a-computed-layer-list)
* [A `use constant` whose NAMES are computed: the bareword in five positions (s548d, listed)](#ns-computed-constant-names)
* [A no-strict bareword that names a sub only at RUN time, or one an import makes invisibly (s550a, listed)](#ns-bareword-run-time-sub)
* [`version->new` of a v-string LITERAL keeps no original text (s550a, listed)](#ns-version-vstring-literal)
* [A `use` line's LIST is evaluated before the module is loaded (s556g, listed)](#ns-use-list-before-load)
* [`version`'s methods without `use version`: `%INC` has no `version.pm` (s552h, listed)](#ns-version-core-inc)
* [The value of an eval text whose LAST statement does nothing at run time (s550e, listed)](#ns-eval-tail-compile-time)
* [A bareword in a `use` line's OWN import list that the line imports is called there (s552a, listed)](#ns-use-list-barewords)
* [`open FH, MODE, undef`: four rare ways perl's own undef reaches `open` unseen (s556f, listed)](#ns-open-own-undef)
* [PerlIO layer stacks and `PerlIO::get_layers`](#perlio-layer-stacks-and-perlioget_layers)
* [`Hash::Util` bucket statistics](#hashutil-bucket-statistics)
* [Field hashes keep their entries after the key object is gone (`Hash::Util::FieldHash`, s552c)](#ns-fieldhash-no-gc)
* [`${^MAX_NESTED_EVAL_BEGIN_BLOCKS}`](#max_nested_eval_begin_blocks)
* [`use English` — everything works except `@ARG` inside a sub](#use-english--everything-works-except-arg-inside-a-sub)
* [`%SIG`](#sig)
* [`fcntl` with a packed-structure argument (`F_GETLK`, `F_SETLK`, …)](#fcntl-with-a-packed-structure-argument-f_getlk-f_setlk-)
* [Time::HiRes: the signal-driven timers (`ualarm`, `setitimer`, `getitimer`)](#timehires-the-signal-driven-timers-ualarm-setitimer-getitimer)
* [`$fh->sync` writes the handle's buffer out first (s555f)](#ns-sync-flushes)
* [POSIX: the classes and the syscalls that need a real libc](#posix-the-classes-and-the-syscalls-that-need-a-real-libc)
* [Builtin override: only the COMPILE-TIME spellings perl can be shown](#builtin-override-only-the-compile-time-spellings-perl-can-be-shown)
* [Builtins ruled out: SysV IPC, `syscall`, `ioctl`, `chroot`, `dbmopen`, `dump`](#builtins-ruled-out-sysv-ipc-syscall-ioctl-chroot-dbmopen-dump)
* [`use builtin`: the import is the PACKAGE's, not the scope's; `export_lexically` announces](#ns-builtin-lexical)
* [`DATA` where there is no source file: `-e`, a piped program, `do FILE`, an eval text](#ns-data-handle-no-file)
* [Perl's command-line switches: what `pcl` does not do](#perls-command-line-switches-what-pcl-does-not-do-s506f) — taint, `-d`/`-u`, `-C` i/o scope, a `#!` without `perl`

<a id="ns-index-internals"></a>
### Perl's own internals, and C extensions

* [`Internals::*` C-level introspection](#internals-c-level-introspection)
* [Readouts of perl's own internals: `B::`, `re::optimization`, `XS::APItest`](#readouts-of-perls-own-internals-b-optree-inspection-reoptimization-xsapitest)
* [DynaLoader / XS binary extensions](#dynaloader--xs-binary-extensions)
* [`caller()` fidelity — DEFERRED for now (task #233)](#caller-fidelity--deferred-for-now--task-233) — the whole family: 3-vs-4 fields, filename/line, `$0`, `#line`, frame hiding, `CORE::GLOBAL::caller`; USER 2026-09-17

<a id="ns-index-no-longer"></a>
### No longer limitations — kept for the record

* [Bare `if` with empty true branch — RESOLVED](#bare-if-with-empty-true-branch--resolved-on-the-default-v2-pipeline)
* [Ref aliasing (`use feature 'refaliasing'`) — IMPLEMENTED](#ref-aliasing-use-feature-refaliasing---implemented-s396-325)
* [Triple (and higher) dereference without braces: `$$$ref` — RESOLVED](#triple-and-higher-dereference-without-braces-ref---resolved-s390-305)

---

<a id="ns-boolean-ref-identity"></a>
## Boolean REFERENCE identity and read-only booleans (`\!0`)

**The VALUE identity half is IMPLEMENTED (s517a, #3242):** every boolean
producer returns one of two interned strings (`+p-yes+` / `+p-no+`), so
`builtin::is_bool` answers as perl 5.36+ does and JSON::PP encodes
`true` / `false` (ir-spec "Comparison operators").  What stays absent is
below: a REFERENCE to a boolean is to a fresh temp box, and the value is
writable.

**Perl behaviour:** `!0` and `!1` return a single globally-shared, read-only
scalar each time.  Because the same scalar is returned on every call, taking a
reference (`\!0`) gives the same address, and trying to modify the value
through `for (!0) { $_ = 43 }` throws "Modification of a read-only value".

**PCL behaviour:** `p-!` returns the interned boolean, but `\!0` takes a
reference to a fresh temp BOX holding it, so references to successive
calls are distinct, and a write lands on the alias box, never on the
interned object -- `for (!0) { $_ = 43 }` does not die.

**Rationale:** This is a CPython-style implementation detail of the Perl
interpreter.  Real application code never relies on the reference identity of
boolean results; the feature exists only so that Perl can avoid allocating a
new scalar for every negation.  Replicating it in CL would require a global
constant table and read-only box semantics, with no practical benefit for
running CPAN modules.

**Affected tests:** `perl-tests/not.t` tests 21–24.  They were **commented out
of the .t file** until s337 (#150 part 2); the file is now byte-identical to
`t/op/not.t` and the four assertions run, matched by the skip registry
(`cl/skip-registry.lisp`, `:read-only`).  Note task #159 gave read-only
*arrays* a real representation — the storage itself is fixed-size — but a
read-only **scalar** has nowhere to carry the flag, and interning would need a
global constant table besides.

Example: ``print "same ref: ", (\!0 == \!0 ? "yes" : "no"), "\n"; print eval { for (!0) { $_ = 43 } 1 } ? "written\n" : "died: read-only\n"; print builtin::is_bool(!0) ? "bool\n" : "not bool\n";`` -- first differing line: perl `same ref: yes`, PCL `same ref: no`.

---

<a id="ns-literal-writable-in-foreach"></a>
## A LITERAL reached through `sort` / `reverse` / `grep` in a `foreach` list is writable

**Mostly IMPLEMENTED since s497b (tasks #1391 / #2103)**: a literal in the
LIST of a promoting foreach — `for my $x (1) { $x = 2 }`, `$_++ for (1, 2)`,
`for ("abc") { chop }` — is a read-only box and a write dies *"Modification of
a read-only value attempted"*, while a range, an array, a variable and a `map`
result stay writable (`docs/ir-spec.md` §6.2).

**Still missing:** the read-only mark does not PROPAGATE through `sort` /
`reverse` / `grep` (`for my $x (sort "b", "a") { $x .= "!" }` still modifies)
— the rest of #1391, owner of ir-conform `272-sort`.

**`Scalar::Util::readonly` answers 0 for everything (#1391, measured s500a).**
perl: `readonly("lit")`, `readonly(5)`, `readonly(undef)` are 1, a variable or
a temporary 0.  A literal ARGUMENT reaches a PCL sub as a raw CL value, and so
does a temporary (`$x . "a"`) and a variable the compiler proved unboxable
(`my $x = "abc"` binds `:scalar` raw) — at run time the three are the same
object kind, so no run-time test can separate them.  The fix is compile-time:
a literal argument of a user-sub call passed as a read-only box (a
`load-time-value` constant box per site, so no allocation per call), which is
also perl's `sub { $_[0] .= "!" }->("a")` die — a call-convention change for
every call with a literal argument, sized in #1391, not a Scalar::Util fix.

Example: ``print eval { for my $x (sort "b", "a") { $x .= "!" } 1 } ? "written\n" : "died: $@";`` -- first differing line: perl `died: Modification of a read-only value attempted at x.pl line 1.`, PCL `written`.

---

<a id="ns-raw-topic-for-range"></a>
## A raw-topic `for (A..B)` loop: user code that WRITES the global `$_` is not seen by the body

When the body of `for (A..B) BLOCK` (or the statement-modifier form) cannot
reach code the compiler cannot see, `$_` is bound to the RAW counter instead
of a fresh box per iteration (task #761, `Pl/Parser2.pm` `_topic_raw_ok`; the
allowlist is `%TOPIC_RAW_WORD`).  `$_` keeps its name and dynamic binding, so
any callee that READS it sees the current element.  The residue is a handler
reached with no token to see -- an `overload` handler, a tied variable's
FETCH, a DESTROY -- that ASSIGNS to the global `$_`: perl's loop body then
sees the new value; in PCL the assignment DIES, one line that names the file
and line and says so: "Modification of a read-only value attempted: $_ is the
counter of an enclosing for (A..B) loop; use for my $i (A..B), or local $_ in
the code that assigns it" (since s555w's #7070; until then the write was lost
in silence).  **The workaround is either of the two**: `for my $i (1..3)` in
the loop, or `local $_` in the handler.  A NAMED sub, a method or a code
reference called in the body is not this case: the loop sees the call and
keeps a box, and the write is right.
**Since s517c (#3221) `print` / `say` /
`printf` are on the allowlist, which adds one route: a TIED handle's PRINT /
PRINTF method** (`for (1..3) { print {$fh} $_; print "<$_>" }` with a PRINT
that does `$_ = 9`: perl `<9><9><9>`, PCL dies; guard
`Pl/t/perf-levers-15.t`).  `PCL_OPT=-raw-topic` turns the optimization off
and restores perl's answer.  **Since s552b (#6641, #6660) no CALL the
compiler cannot see licenses the raw counter**: a method call (`$o->next`,
whatever the method's name -- an allowlisted word after `->` is a user's
method), `&$code`, a readline (`<$fh>`, which assigns `$_` in a
`while`), and the same inside an interpolated string (`"@{[ $o->m ]}"`) keep
the boxed loop; a body with none of them keeps the raw one.  (Corrected in s555w,
#7856: this entry listed `&name` as covered since s552b.  It was not -- `&f;` in
the body lost the callee's write until s555w; it keeps the boxed loop now.)

Example: ``package O; use overload '""' => sub { $_ = 9; "o" }; package main; my $o = bless [], 'O'; for (1..3) { my $s = "$o"; print "<$_>" } print "\n"; print "[$_]" . "$o" . "($_)" for 1..2; print "\n";`` -- first differing line: perl `<9><9><9>`, PCL dies `Modification of a read-only value attempted: $_ is the counter of an enclosing for (A..B) loop; ...`.

---

<a id="ns-weaken-no-free"></a>
## Weak references: `weaken` sets the flag, it does not free (s500a)

**Perl behaviour:** `weaken($ref)` makes that SCALAR's reference not count, so
the referent is freed (and every weak copy becomes undef) when the last strong
reference goes; `isweak` reports the flag, a COPY of a weak reference is
strong, and any store into the scalar clears it.

**PCL behaviour:** the FLAG is modelled exactly — `weaken` marks the variable
box (also an array/hash element), `isweak` reads it, a copy is strong, a store
clears it (box-set's general path; asked only once a program has weakened
something), `unweaken` clears it.  The referent's LIFETIME is not: there is no
refcount, so a weakened reference never turns undef — the GC frees the object
when nothing at all reaches it.  A variable the compiler kept UNBOXED cannot
carry the mark (weaken sees only the reference value, marks nothing, and
isweak stays false).  Same family as *`DESTROY` called by garbage collector*.

Example: ``use Scalar::Util 'weaken'; my $s = { a => 1 }; my $w = $s; weaken($w); undef $s; print defined $w ? "still there\n" : "freed\n";`` -- first differing line: perl `freed`, PCL `still there`.

---

<a id="ns-readonly-undef-stash"></a>
## Read-only constants via `\undef` stash tricks

**Perl behaviour:** `BEGIN { $::{z} = \undef }` creates a constant slot in the
symbol table pointing to the undef scalar, making `z` a read-only constant.
Attempts to assign to it throw "Modification of a read-only value".

**PCL behaviour:** Stash manipulation (`%::`) is not fully supported; the
read-only flag on scalars is not emulated.

**Affected tests:** `perl-tests/undef.t` tests 16 and 18 (need `$SIG{__WARN__}`
and read-only scalars).

**Not this entry — CAPTURE variables (s460ap, task #873).**  `$1`, `$2`, … are
read-only in perl too, but that is a *named* family with a *named* set of write
slots, and PCL now implements it: an assignment target (`$1 = 5`) and `open`'s
handle both raise perl's own "Modification of a read-only value attempted",
trappably.  `open` is CONDITIONAL, as perl makes it — `open $1` on a DEFINED
capture is an ordinary symbolic filehandle NAME and does not die, `open $99`
on a group that never participated does.  `undef $1` (the `undef` BUILTIN, not
an assignment) is still this entry's silent no-op — undef.t test 16 — and so
are `.=` / `++` / `chop` / substr-lvalue / `\$1`, which a 1247-file scan found
zero real occurrences of.  `$1 =~ s///` and `$1 =~ tr///` are an OPEN BUG with
an owner, not non-support: perl decides them at RUN time (a no-match `s///`,
any `/r`, and a `tr` that cannot change its target are all fine) and PCL warns
where it should croak — **task #911**.

Example: ``"abc" =~ /(b)/; print eval { undef $1; 1 } ? "lived\n" : "died: $@";`` -- first differing line: perl `died: Modification of a read-only value attempted at x.pl line 1.`, PCL `lived`.

---

<a id="ns-live-stash-hashes"></a>
## Live symbol-table hashes (`%main::`, `%Foo::`)  [DEFERRED — see roadmap]

**Perl behaviour:** `%main::` (and any `%Pkg::`) is a live view of the package
symbol table: its keys are symbol names, its values are typeglobs, and writing
to it (`$main::{foo} = \&bar`) installs into the package.  Code that walks or
mutates the stash (`Exporter`, plugin loaders, `*{...}` glob tricks) relies on
this being live.

**PCL behaviour:** The syntax (`$Pkg::`, `%Pkg::`, `@Pkg::{…}`, `$::`, `%::`,
`*Pkg::`, `%{"Pkg::"}`) parses and routes to `(p-stash "Pkg")`, which returns a
**snapshot** built from the CL package on each call.  WHAT WORKS (bounded by
the s522 ruling, task #1510 / #3511 / #3321):

* **Keys.**  The snapshot lists every symbol PCL records: subs, package
  variables with a cell (`our` / qualified scalars, arrays, hashes; `@ISA`
  when non-empty, `$a`/`$b` when they hold a value) and filehandles — so
  `keys`, `exists`, `scalar %{"Pkg::"}` answer as perl does.
* **Sub values** (#8628, s556k).  A sub's element is its TYPEGLOB, as every
  other symbol's: `ref \$Pkg::{f}`, `*{$Pkg::{f}}{CODE}`, `values %Pkg::`, a
  method called by it (`$o->${\ $Pkg::{f}}`).  A sub `package main` defines by
  name, nothing else under that name, is a bare CODE reference, as in perl.
  Not perl's: a main sub perl UPGRADED to a glob (called as a method, looked up
  by name, called before its definition, defined as `sub main::f`) still
  reads as the CODE reference (`*{...}{CODE}` of it finds the sub all the same);
  a CONSTANT's element is the glob (perl: a reference to the value until the
  constant is looked up by name) and so is a forward declaration's (perl: -1
  or the prototype).
* **Deleting a sub** writes through, in every spelling — `delete $Pkg::{n}`,
  `delete @Pkg::{LIST}`, `delete @{"Pkg::"}{LIST}`, through a `\%{"Pkg::"}`
  ref: each snapshot is registered in `*p-stash-pkg-table*` and `p-delete` (the
  one path; a slice goes through it per key) MARKS the sub (s531a, #3831: it
  used to unbind it, which killed every compiled call), so a RUN-TIME lookup
  (`defined &{"Pkg::n"}`, `*{"Pkg::n"}{CODE}`, method dispatch, `can`) misses
  it while a call compiled before the delete still reaches it and a literal
  `defined &Pkg::n` answers by WHEN it was compiled (#3696: loaded before the
  delete, true; after, false) — perl's op pins the glob.  Residue: a later
  install under the name un-marks the SAME symbol, so code compiled before
  the delete sees the new sub where perl's pinned glob keeps the old one, and
  `*P::n = sub {...}` compiled in the same statement as the delete reaches
  the stash again where perl's assignment goes to the removed glob.
* **A stash alias** `*A:: = *B::` is recorded once and redirects RUN-TIME name
  resolution (bless — `ref` names B —, method calls, `isa`, `can`, symbolic
  refs, `%A::`) to B's stash.  Names bound at COMPILE time stay with A's own
  package, as they stay with A's original stash in perl -- `SUPER::` too: it
  walks the @ISA of the package the code was compiled in.
* **The stash glob's HASH slot** `*Pkg::{HASH}` (and `*{"Pkg::"}{HASH}`) is a
  reference to the same snapshot (#4020, s531c), so reads through it answer
  as `%Pkg::` does; `*Pkg::{NAME}` / `{PACKAGE}` are the glob's own.  A WRITE
  through it (`*main::{HASH}->{k} = 5`) is lost like the other writes below.
* **The element VALUE of a non-sub symbol** reads as its TYPEGLOB `*Pkg::name`
  — perl's own value (core Exporter reads `${$pkg."::"}{EXPORT_FAIL}` on every
  import), so `values %Pkg::` and `each` over a stash holding variables answer
  as perl.  (Fable ruling s522, 01:1x: accepted in place of the brief's
  "value dies".)

* **A child package's key** (`Foo::` in `%main::`, `Bar::` in `%Foo::`)
  holds the child's STASH GLOB, perl's value (#6311, s550a; it held a
  placeholder 1): `ref \$main::{"Foo::"}` is GLOB, and the glob read as a
  hash -- `$main::{"Foo::"}->{f}`, `%{$main::{"Foo::"}}`, `%$g` for `$g =
  *{"main::Foo::"}` -- is Foo's stash, so the walk down the tree an
  is-it-loaded helper takes (`$t = $t->{"A::"}` per segment) answers as
  perl's.  A module PCL supplies itself (Test::More) has its package key once
  used (`Test::` in `%main::`, `More::` in `%Test::`).

* **A LEXICAL is no key** (#3695, s548a): `my` / `state` variables -- in a
  sub, at file level (a promoted cell), a `state` once-flag -- have no glob,
  so `keys %Pkg::` does not list them; a name the program ALSO uses as a
  package variable of that package (a global use, `our`, `local`, `use vars`,
  a string eval's global, another file's `$Pkg::x`) keeps its key.

* **Deleting a non-sub symbol** (`delete $Pkg::{x}`, #3691, s523d) removes the
  GLOB from the package: the runtime MARKS the package's own `$x` / `@x` / `%x`
  symbols deleted, so code that names them keeps its cells (perl's pinned
  glob) while the stash view, `exists`, a symbolic read `${"Pkg::x"}` and
  every `@ISA` reader (`isa`, method resolution) miss them, and `delete`
  returns the glob.  A glob install of a REFERENCE under the name afterwards
  (`*{"Pkg::x"} = \@new` -- how Package::Stash's `remove_symbol` and
  namespace::clean put a name's other slots back) returns the name to the
  stash, as a CODE install always did (s552c); code compiled before the
  delete then sees the new container where perl's pinned glob keeps the old.
  A by-name SLOT read `*{"Pkg::x"}{HASH}` of a deleted name still finds the
  old container (listed, #6682).
* **A glob value made just before the delete keeps the glob** (s551c,
  #6521): `my $r = \*{"Symbol::GENn"}; delete $Symbol::{GENn}` -- the
  Symbol::gensym idiom under every IO::Handle / IO::Socket object -- hands
  the glob to `$r` under a private name, so its slots (`${*$r}{k}`, its IO,
  `*$r{CODE}`) are its own, out of the stash, released once `$r` and its
  copies are gone; and every element read / `exists` / `delete` asks its one
  key (a server's IO objects cost a constant each, not the size of package
  Symbol).  "Just before" is the last 16 glob values a glob literal or
  `*{"..."}` made; one made earlier keeps sharing the name's symbols (the
  marking above).

WHAT DOES NOT (still DEFERRED): a SYMBOLIC write or vivifying access after the
delete (`${"Pkg::x"} = 2`, `push @{"Pkg::a"}, 9`, `scalar @{"Pkg::a"}`) makes
a NEW variable in perl; PCL un-marks the name and SHARES the old cell, so the
compiled `$x` sees the write (#3691's residue; one cell per symbol is the
model -- uninterning to get a second one crashed every top-level statement
loaded after the delete); code compiled AFTER the delete (a later string
eval, a later file) also reads the old cell where perl's gets the new glob; a FILEHANDLE of a deleted name stays open
under its name (announced on stderr); an interpolated element `"$Pkg::{name}"` reads "" (#3635); other
writes (`$Pkg::{foo} = \&bar`, hash assignment into a stash)
are lost; `local` on a stash element is skipped; iteration order is not
perl's; any other `*A:: = VALUE` is announced on stderr and ignored.

Listed known divergences found by the #6521 probe table (s551c, rare; perl
5.40.3 vs PCL): a by-name glob READ `*{"Pkg::n"}{HASH}` of a name not in
the stash does not create the stash entry (perl's lookup vivifies the glob,
so a later `exists $Pkg::{n}` is true); deleting a FORMAT's name finds no
element (`exists` false, `delete` returns undef); deleting a child
namespace `delete $Pkg::{"Sub::"}` leaves it in place (`Pkg::Sub->can`
still answers); `Symbol::geniosym` returns undef where perl returns an
IO::File object, and `Symbol::delete_package` leaves the package's stash
key.

Listed known divergences of the KEY SET (s548a, rare spellings; each found by
the #3695 probe table, `scratch` of s548a):
* a package variable reached ONLY symbolically (`${"Pkg::s"} = 2`,
  `*{"Pkg::s"}{CODE}`) whose name is also a `my` of that package is not
  listed (perl's symbolic access makes the glob; PCL's cell is the lexical's,
  marked no-glob);
* a lexical sub (`my sub f`) is listed under its compiler name
  (`f__lexsub__N`);
* the `$a` / `$b` globs `use List::Util qw(...)` makes in the importer are not
  listed, nor a bareword filehandle after its `close`, nor (in `keys
  %main::`) a package no `package` statement names -- one only ever spelled
  in a qualified sub name (`sub palatable::f {...}`), which otherwise reads
  back by its own name (#3671);
* a name the TAP layer provides (`ok`, `is`, `like` ...) answers in EVERY
  package once the program loaded Test::More: `*{"Pkg::ok"}{CODE}` and
  `defined &Pkg::ok` are true where perl's are false unless Pkg imported it
  (every package inherits the runtime's names), while `main->can('ok')` is
  false although main imported it (method lookup skips an inherited name);
* a name `use subs` declares answers `defined &NAME` true (perl: false, it
  is a stub until a body is defined);
* the `BEGIN` key (perl: a package that compiled a BEGIN block or a `use`; kept
  since s557h, #6694) is missing when the package's only such statement is one
  the compiler lowers by itself -- `use constant`, `use vars`, `use overload`,
  `use VERSION`, a literal `use parent` / `use base` --, and is there for a
  run-time `require strict` (perl: none);
* (s550a, the #6311 probe table) the NAMESPACES perl's `%main::` holds from
  the start or that a pragma or a module PCL implements in its runtime makes
  are no keys -- `CORE::`, `Internals::`, `UNIVERSAL::`, `utf8::`, `re::`,
  `DynaLoader::`, `PerlIO::`, `main::`, `strict::`, `warnings::`,
  `constant::`: `keys %main::` lists the packages the program and its modules
  declare, plus `Test::More` and `Test::Builder` once used (s555h, #6696);
* a stash glob's NAME reads without its `main::`: the value of `Foo::` in
  `%main::`, and `*{"main::Foo::"}`, print `*Foo::` (perl: `*main::Foo::`);
* `*{$main::{f}}{CODE}` for a plain sub of main answers its code, where perl (whose
  stash holds a sub with nothing else in its glob as a bare CODE reference,
  `ref \$main::{f}` = REF in both) dies "Not a GLOB reference".

**Why deferred, not permanent:** PCL package vars and subs already *are* CL
symbols in a CL package, so the stash is introspectable via `do-symbols`.  The
plan (README roadmap) is to make `p-stash` return a **live proxy** over the CL
package and teach the hash primitives (`p-hash-get`/`-set`, `p-exists`,
`p-delete`, `p-keys`, …) to dispatch to package introspection — a pure runtime
change needing no new compiler analysis, and cheap because normal `$Foo::bar`
access compiles to a direct symbol reference and never touches the stash.  Full
typeglob slots are the fiddly remainder.

**Affected tests:** `perl-tests/caller.t` (needs `%::`), `perl-tests/undef.t`
(stash-slot tricks), and any stash-walking module code.

Example: ``package Foo; sub a1 { 1 } package main; $Foo::{b1} = \&Foo::a1; print Foo->can("b1") ? 1 : 0, "\n";`` -- first differing line: perl `1`, PCL `0`.

---

<a id="ns-caller-fidelity"></a>
## `caller()` fidelity — the tier-1 residue  [task #233; s539d]

**History.**  Deferred whole by the USER in s488 ("for now"); re-opened in
part in s539 (DECIDED `## s539`): make `caller` better WHERE THAT IS CHEAP in
execution time and code size.  Batch s539d did the cheap tier
(`docs/caller-implementation.md`); this entry is what it left, each item with
the reason or the measured cost.  Rows that fail on it carry
`NS:ns-caller-fidelity` (+ #233).

**Perl behaviour:** `caller` with no argument returns `($package, $filename,
$line)`; `caller(N)` returns the Nth frame's eleven fields; every sub call,
`eval` and `require` is a frame; `#line` directives adjust the reported
location; `*CORE::GLOBAL::caller` may be overridden; frames belong to the
program, so `Sub::Uplevel` can hide one; `@DB::args` holds a frame's
arguments.

**PCL behaviour since s539d:** the package, the sub name, hasargs and the
wantarray field are perl's; `caller` with no argument is three fields and
`caller(N)` eleven; the empty list past the outermost frame; an anonymous sub
whose body calls `caller` is a frame; `# line` directives are honoured; Carp
reports its caller's location by perl's algorithm.  **Since s543a the FILE
and LINE are perl's in the default build** (the USER's ruling of s543: the
location registers are always written, `docs/caller-implementation.md` has
the cost); `PCL_OPT=-line-track` is the A/B switch that turns them off again
(`-` line 0).  What is NOT perl's:

- **A die or warning in an `elsif` condition** names the `if` line; perl
  names the `elsif` line (#5102).  `caller` in a sub called there answers the
  `if` line in both.
- **`DESTROY` at global destruction** sees the main program's last line;
  perl says line 0 there.
- **A Carp backtrace line** names a sub without its argument list's parens
  (`main::f called at`, perl `main::f() called at`) and has no
  `eval {...} called at` lines (no eval frames, below).
- **A frame for EVERY anonymous sub.**  Only one whose body calls `caller`
  (or compiles perl at run time) is a frame: the frame costs +3.5 ns on a
  28 ns anonymous call (+12 %; the anoncall bench row +4 %) — LEFT OUT.  So a
  named sub called from an anonymous sub that does not itself read `caller`
  sees that sub's CALLER one level up, not the anonymous frame.  Log::Log4perl
  counts perl's frames past its anonymous logger methods (#5106, with the
  bitmask below).
- **`eval` frames** — `(eval)`, evaltext.  The same prologue on every eval
  execution (~+3.5 ns each); not built.  caller(N) across an `eval {}`
  counts one frame fewer than perl.  (The `require` / `use` / `do FILE`
  frame IS kept since s550f, #2266: `caller` at a loaded file's top level
  is the loading statement.)
- **The hint fields 8-10** (hints, bitmask, hinthash) are undef: PCL keeps
  no per-frame pragma state.  perl's bitmask is defined under `use warnings`,
  and Log::Log4perl's PatternLayout reads an undefined one as "caller choked"
  and prints `[undef]` for %F %L %C (#5106).  (hasargs is right: `''` for a frame `&name;`
  made, which `p-amp-call` records -- that spelling's cost only.)
- **Tier 2, not scheduled:** frames a program can hide (`Sub::Uplevel`, which
  `Test::Exception` is built on), the `*CORE::GLOBAL::caller` override,
  `@DB::args` (so a Carp backtrace names each sub without its arguments).
- `$0` is right (it was by s539).

**Affected tests:** `perl-tests/caller.t` (the rows left in the sweep
baseline); t/op/caller.t and neighbours in the companion; the CPAN board's
`Sub-Uplevel` files (frame hiding) and the Log-Log4perl layout rows (#5106:
the anonymous-sub frames and the bitmask; the location itself is recorded).

Example: ``sub up2 { (caller(2))[3] // 'none' } sub n2 { up2() } my $f = sub { my $r = n2(); $r }; print $f->(), "\n";`` -- first differing line: perl `main::__ANON__`, PCL `none`.

---

<a id="ns-error-text"></a>
## Error message text and format

**Perl behaviour:** Perl's compile-time and runtime errors have specific,
documented text (e.g. `"Can't find string terminator"`, `"syntax error at
FILE line N"`, `"Undefined subroutine &foo called"`).  Many test files use
`fresh_perl_like` / `eval { }; like($@, qr/.../)` to match exact error
wording.

**PCL behaviour:** PCL does not guarantee that error messages match Perl's
wording.  A parse error in PCL produces a different message than Perl's; a
runtime error (SBCL condition) has a completely different format.  Some
errors that Perl detects at compile time are silently ignored by PCL (see
"Error compatibility for invalid Perl input" below).

**Rationale:** PCL is a transpiler targeting correct execution of valid
CPAN code.  Replicating Perl's exact error vocabulary would require
duplicating Perl's full error-reporting infrastructure.  No CPAN module
depends on the exact wording of error messages it never triggers in normal
operation.

**Affected tests:** Any `perl-tests/` file that uses `like($@, qr/text/)`
on error strings, `fresh_perl_like(..., qr/error pattern/)`, or similar
error-message pattern matching (e.g. `heredoc.t` tests 17–43, parts of
`die.t`, `chop.t`, `anonsub.t`).

**Re-confirmed by the user 2026-07-28 (s316e)** — also covers the perl-suite
fatal-death rows (`run/fresh_perl.t` expected-tsv row).  If a CPAN module
pattern-matches a specific message it actually triggers, fix that one message
at the point that raises it.

**Refined by the user 2026-09-21 (s494): "It is OK if errors aren't the same as
Perl, as long as they fail in the same places. But we don't want it to be
horribly messy either."**  So this entry blesses the TEXT of a message and
nothing else:
- **WHERE a program fails is NOT covered by this entry.**  A program must die
  at the statement perl dies at, with a non-zero status.  The run-time fatals
  perl raises and PCL lives through (task #2103: `strict refs`, modification of
  a read-only value, an `@$undef` rvalue, …) are BUGS, not message-fidelity
  rows, and may not be registered under this section.
- **TIDY is a requirement.**  An uncaught error of any kind — perl-level or
  PCL-internal — is one readable line on stderr, not an SBCL backtrace, a
  `#S(p-box …)` struct dump, or a "While evaluating the form…" load note
  (tasks #2108, #1595, #1970, #1929).  The Lisp backtrace belongs behind
  `PCL_BACKTRACE=1`.
- `pcl --check` (task #2194) follows the same split: it compares STDOUT and
  the exit status by class, and never the text on stderr.

Example: ``eval "1 +* 2 )"; print $@;`` -- first differing line: perl `syntax error at (eval 1) line 1, near "* 2 )`, PCL `PCL: statement dropped at (eval) line 1: 1 +* 2 -- Handle single node of unkn...`.

---

<a id="ns-error-location"></a>
## Error messages: the "at FILE line N" location (narrowed s539d, s543a)

**Perl behaviour:** Die/warn/croak messages append `" at FILE line N.\n"` when
the message does not already end with a newline (Carp appends it always);
`die if $@` propagates with `"... propagated at FILE line N."`.

**PCL behaviour since s543a:** the SHAPE and the CONTENT are perl's: an
explicit `die` / `warn` carries its file and line as a compile-time constant
(s473c, after any `# line` directive since s539d); a die raised BY THE
RUNTIME (`Illegal division by zero`, `Can't "last" outside a loop block`,
...) and a Carp message (croak / carp / confess, s539d, #1361) name the
location from the location registers, which every build writes since s543a
(`PCL_OPT=-line-track`, the A/B switch, gives back the placeholders `at
(eval 0) line 0.` and `at - line 0.`).  What is left:

- a module found through a relative or symlinked `@INC` entry (`-Ilib`,
  `use lib 'lib'`, `push @INC, 'lnk'`) is named by its absolute real path
  where perl keeps the spelling (`lib/M.pm`, `lnk/M.pm`) -- every build,
  `$INC{...}` and `__FILE__` alike (probed s543a; #5104).

**Affected tests:** rows that compare the exact file of a die in the cases
above.

---

<a id="ns-unicode-semantics"></a>
## Unicode semantics differences

PCL uses SBCL's native Unicode strings and CL-PPCRE's regex engine.  These
diverge from Perl in several respects:

> **Supported (session 2026-06-28):** `use utf8` now decodes the *source* as
> UTF-8 before parsing (`_maybe_decode_utf8` in `Pl/Parser.pm`), so multi-byte
> sequences in string literals — and UTF-8 *identifiers* (`my $café`, `*ワルド`)
> — are single characters: `use utf8; length("café")` is `4`, `substr`/`index`
> are character-based.  Without the pragma, the source's high bytes stay
> single chars (byte semantics) for `length`/`substr`/`index`, matching Perl.
> CASE MAPPING and CHARACTER CLASSES are a different question, answered by
> perl's REGIMES — see "The per-scalar UTF-8 flag" below (task #2092).  The
> items below are the *remaining* divergences.
>
> **Caveat — `use utf8` is whole-file, not lexically scoped.**  Perl's `use
> utf8` is a *lexical* pragma: only literals/identifiers inside its block are
> UTF-8.  PCL decodes the **entire source** as UTF-8 whenever `use utf8` appears
> anywhere in the file.  The reason is the *input shape*, not PPI: PCL passes
> the source to PPI as a single Perl scalar, and a scalar's UTF-8 flag is
> all-or-nothing (per-scalar), so `utf8::decode` on it is necessarily
> whole-string.  Honoring lexical scope would mean splitting the source into its
> `use utf8` regions and decoding each independently — but locating those
> regions requires parsing the source first, which needs the encoding decided
> first (circular).  The observable divergence is a file that mixes a `use utf8`
> block with raw high-byte literals *outside* any such block:
> `{ use utf8; length("café") }` is `4` in both, but a later unscoped
> `length("café")` is `5` in Perl (bytes) and `4` in PCL (still decoded).  Real
> code puts `use utf8` at the top and treats the whole file as UTF-8, so this
> never bites in practice.
>
> **The same holds for a module that turns utf8 on from its `import`** (since
> s552b, #6638): `require utf8; utf8->import` (or `'utf8'->import`,
> `utf8::import()`, Mojo::Base's `$_->import for qw(strict warnings utf8)`)
> in the module's `sub import`, directly or through a no-argument delegate
> `Other->import()` (Test2::V0 -> Test2::Plugin::UTF8), decodes the whole
> caller file, as a `use utf8` at that `use` line would; a literal ABOVE the
> `use`, a `no utf8` after it and a `{ use M; }` block are whole-file too.
> Three spellings are NOT read, and the file stays octets: a COMPUTED `$^H`
> (common::sense's `$^H |= 0x...`), utf8 imported into another package
> (`'utf8'->import::into($target)`, utf8::all, which also needs the XS
> PerlIO::utf8_strict) and a delegate called WITH arguments.  A CONDITION
> around the call is not read either (as for a module's `feature->import`):
> `use Test2::V0 -no_utf8 => 1`, or a module that turns utf8 on only for one
> import argument, used without it, decodes the file where perl does not.

- **The per-scalar UTF-8 flag** (`utf8::is_utf8`, task **#1389**): Perl has an
  internal UTF-8 flag per scalar, and `utf8::is_utf8` reports it.  CL strings
  are always Unicode; the flag does not exist, so `utf8::is_utf8` answers
  **1 for every STRING** (Perl answers 1 only for a string it has upgraded).
  That is the ONE remaining divergence of the seven read shapes #1115 probed
  against perl 5.40.3 — every `length` and every `ord` now agrees.
  `utf8::upgrade` likewise has no representation to change; it answers perl's
  OCTET COUNT so a program that uses the return value gets a number of the
  right shape, but a subsequent `is_utf8` still says 1 either way.

  > **A MALFORMED string (s536d, task #4624).**  perl's lax `:utf8` input
  > layer does not validate: invalid octets arrive as a utf8-flagged MALFORMED
  > buffer (`length` counts by the lead byte, `utf8::valid` is false, every
  > use warns "Malformed UTF-8 character").  A PCL string cannot be malformed,
  > so each bad byte arrives as its own character (`"caf\xE9: x\n"` is 8
  > characters in PCL, 6 in perl) and `utf8::valid` stays 1 -- YAML::Tiny's
  > "invalid UTF-8 string" check (`is_utf8 && !valid`) cannot fire
  > (YAML-Tiny t/11_read_string.t row 4).  Before s536d the whole read was
  > LOST (undef).  The `:encoding(UTF-8)` layer is exact (perl's `\xHH`).

  > **Case mapping of chars 128-255 (s494u, task #2092; ir-spec §3.2h).**
  > perl maps them by REGIME.  Under `unicode_strings` (`use v5.12`+, `use
  > feature 'unicode_strings'`) every string gets Unicode rules — PCL is exact
  > there (lexical, per site, inherited by a string eval).  Everywhere else
  > (perl's /d) a char 128-255 gets Unicode rules only if the string carries
  > the flag, and PCL APPROXIMATES the flag from the data: a string whose high
  > chars all sit in well-formed UTF-8 byte sequences is undecoded bytes and
  > gets ASCII rules (`lc` of raw UTF-8 leaves it valid UTF-8, as perl does);
  > anything else is treated as decoded text and gets Unicode rules.  This
  > covers `lc uc lcfirst ucfirst fc` and the `\L \U \l \u \F` escapes.  The
  > two known errors, both non-corrupting:
  > (i) decoded text that happens to be valid UTF-8 as bytes (a decoded
  > "CAF\x{C9}\x{BB}" — C9 BB is a well-formed pair) is not folded where perl
  > folds it — rare;
  > (ii) a genuine Latin-1 byte or `chr(0xC9)` alone at a /d site IS folded
  > (`lc chr(0xC9)` is `chr(0xE9)`; perl leaves it) — what a Latin-1 script's
  > author wanted.
  > **Regex classes are NOT regime-dependent yet** (#2092 phase 2, a
  > measurement): at a /d site `\w \s \b`, the POSIX classes and `/i` still
  > match chars 128-255 by Unicode rules for every string, so
  > `s/\W+/_/g` over undecoded UTF-8 text eats the continuation bytes and
  > leaves the lead bytes behind (perl: `caf\xC3\xA9 x` → `caf_x`; PCL:
  > `caf\xC3_x`, invalid UTF-8).  Decode first, or use `/a`.

  > **The NAMES of a string eval's text under `unicode_eval` (s545a, task
  > #5860; ir-spec §3.2g).**  Under the feature (every `use v5.16`+ bundle)
  > perl lexes the eval text by the text's OWN flag: a decoded string has
  > Unicode identifiers, a string of octets ASCII ones.  PCL keeps the text's
  > octets as octets (exact) but takes the NAME regime from the site's `use
  > utf8` -- right for a literal of a use-utf8 file (`eval q{ my $ü = 7; $ü }`),
  > wrong for a byte text whose interpolated name is followed directly by a
  > high byte: `use v5.16; use utf8; eval "my \$x = 5; \"\$x\xC3\xBC\""` is
  > `5\xC3\xBC` in perl and `\xBC` in PCL (it reads the name `$x\xC3`).

  > **NARROWED s492a (task #1995): only a STRING answers 1.**  The ruling below
  > is about strings, and answering 1 for a value that is not a string at all —
  > an integer, a double, undef, a reference, a code ref, a glob — was not a
  > divergence of the flag model but a plain wrong answer: such a value has no
  > character form to be upgraded and Perl answers false for every one of them
  > (probed 5.40.3, 21 shapes).  It was load-bearing: core `JSON::PP`'s
  > `_looks_like_number` starts `return if utf8::is_utf8($value)`, so PCL
  > encoded **every number as a JSON string** (`encode([1,2.5])` was
  > `["1","2.5"]`).  `pl-is_utf8` is now `stringp` of the unboxed value; the
  > *representation* decides, so `my $n = 5; "$n"` leaves `$n` a number and
  > `my $s = "7"; $s + 0` leaves `$s` a string.
  >
  > The one place Perl and PCL still part company is Perl's own SV-flag quirk
  > in the other direction: after `$s + 0`, Perl's `"7"` carries IOK as well as
  > POK, and `JSON::PP` then emits it UNQUOTED, where PCL (which keeps the two
  > representations apart) emits `"7"`.  That is the no-per-SV-flag gap this
  > section documents, and it is not chased.  Unrelated to it, a JSON *decode*
  > still brings integers back as strings — that is task **#1513** (no 64-bit
  > integer boundary), because `JSON::PP`'s `$max_intsize` BEGIN loop looks for
  > the digit count at which Perl renders an integer in exponential form, never
  > finds one under PCL's exact integers, and leaves `$max_intsize` undef.

  > **RULED s473h**, after a 15-shape probe matrix vs perl 5.40.3 (the matrix
  > is in task #1389).  perl's flag means "this SV is in the UPGRADED
  > (character) form"; in PCL **every** string is in that form, so `1` is the
  > honest answer for PCL's model and `0` would claim a downgraded
  > representation that does not exist.  The two cheaper rules were measured
  > and both rejected: "1 iff the string holds a character > 0xFF" gets 14 of
  > 15 shapes right but misses `utf8::upgrade` — the one shape the corpus case
  > pins — and would newly answer 0 after a `decode` of pure-ASCII octets,
  > where perl says 1; a flag set by `utf8::upgrade` would need a box slot and
  > would still be lost across `my $c = $s`, where perl's SV flag survives (the
  > s335 no-new-box-slot ruling, same shape as #154).  Reopening it takes a
  > string representation with a byte form — a data-model change, not an
  > `is_utf8` fix.  `ir-conform/known-fail.tsv` row `243-string` is owned by
  > #1389.

  > **Fixed in s470br (#1221): `utf8::encode`, `utf8::decode` and
  > `utf8::downgrade` really transform the string.**  They used to be no-op
  > stubs returning 1, which is what the paragraph here used to document.
  > `utf8::encode($s)` now replaces `$s` with its UTF-8 octets in place
  > (`"\x{2080}x"` becomes 4 characters, as perl reports 4); `utf8::decode`
  > reads the octets back and answers FALSE without touching the string when
  > they are not valid UTF-8 (perl's own behaviour, probed — a decode error is
  > answered, never signalled); `utf8::downgrade` answers, and keeps perl's
  > die without a true `FAIL_OK`.  They modify in place, so the four names sit
  > in `Pl::VarAnnotator`'s `%MUTATING_FN` beside `chomp`, which is what makes
  > the argument arrive as a box.  A non-box argument (a literal, an
  > unpromoted raw slot) is answered without being changed — the same shape
  > `chomp "literal"` has.
  >
  > Two second-order consequences that used to be documented here are gone
  > with it: `t/op/chop.t`'s `next if $end_utf8 eq $end` guard no longer fires
  > on every iteration (`perl-tests/chop.t` went 96 → 144 of 148 rows), and
  > the ten `index.t` `:utf8` skip-registry entries were dropped as STALE.

- **Multi-character case mappings**: `uc("\x{DF}")` in Perl returns `"SS"` (two
  characters).  SBCL's `string-upcase` returns `"SS"` too, but `uc("\x{587}")`
  (Armenian ligature) titlecase expansion differs.  CL-PPCRE may not apply
  context-sensitive sigma lowercasing (`\x{3C2}` vs `\x{3C3}`).

- **`use bytes`**: Perl's `use bytes` pragma forces byte-level string operations.
  PCL does not implement `use bytes`.

- **`pack 'U', N` / `chr` as UTF-8 flag**: `pack('U', 0)` produces a
  UTF-8-flagged empty string in Perl; PCL's `pl-pack` does not replicate the
  flag.

**Affected tests:** Unicode-sensitive tests in `perl-tests/lc.t` (tests 57, 59,
61, 63, 66, 71, 73, 74, 89–121, 127–131) and `perl-tests/chop.t` (the
`@chars` loop generating `start=N end=N` tests, the `pack('U',0)` utf8-NUL
tests) are commented out.

Example: ``print utf8::is_utf8("abc") ? 1 : 0, "\n";`` -- first differing line: perl `0`, PCL `1`.

<a id="ns-use-bytes"></a>
### `use bytes` — byte view of upgraded strings

**IN since s545a (task #5642; ir-spec §3.2h2): `length` and `substr`.**
Inside the pragma's lexical region they count the string's UTF-8 OCTETS:
`length` is perl's `bytes::length`, `substr` cuts at byte offsets and hands
back the bytes as characters 0-255 (2-, 3- and 4-argument, and the lvalue
writes).  JSON::PP's incremental parser in character mode works
(`t/119_incr_parse_utf8.t` rows 19-24), and so does Data::Dumper's
`{ use bytes; length }` test that picks `\x{...}` for a wide string.  Five
limits stay LISTED:
- a string of characters below 256 answers as NOT upgraded (bytes =
  characters): perl answers by the string's UTF-8 flag, which PCL does not
  keep ("The per-scalar UTF-8 flag", #1389) -- `utf8::upgrade`d `"caf\xE9"`
  is 5 bytes in perl, 4 in PCL, and a decoded Latin-1 string likewise;
- a `substr` write under the pragma that cuts a character of a wide string
  in two leaves perl a MALFORMED string; PCL cannot hold one and keeps the
  edited OCTETS (the bytes perl's pragma sees, so further `length` / `substr`
  / `print` under it agree; read outside the pragma perl's string is
  malformed, PCL's is those octets);
- the concatenation of a byte string and a wide one under the pragma (perl
  joins the raw bytes; PCL joins characters) -- IO::Compress builds its Zip
  header so (`t/112utf8-zip.t`, the Name `"a\xFF\x{100}"` with Efs => 0);
- a write through a substr WINDOW (`for (substr(...))`, `\substr(...)`, a sub
  argument) of a wide string under the pragma DIES (rule 12: the window
  re-anchors by characters).
- a `substr` handed DIRECTLY to `sprintf` / `printf` under the pragma reads
  CHARACTERS in perl (`printf "%vd", substr($w, 2, 1)` formats the third
  character; `my $x = substr($w, 2, 1)` is the third byte) -- a quirk of perl`s
  deferred substr value; PCL answers the byte in both spellings (s545, rare,
  listed and not chased).  The same deferred value makes a COMPOUND
  assignment through `substr` under the pragma re-read by CHARACTERS in perl:
  `use bytes; my $s = "\x{263a}x"; substr($s, 3, 1) .= "!"` dies `substr
  outside of string` (the plain `=` spelling writes the byte); PCL edits the
  byte, scalar and element alike (s548b, rare, listed).

**Every OTHER operator under the pragma is still listed:** perl's `use bytes`
makes them see the UTF-8 *bytes* of characters above 255 too (`sprintf "%vd",
v1.22.333.4444` under the pragma yields `1.22.197.141.225.133.156` — the 333 and
4444 expand to their UTF-8 byte sequences), and `chr` / `ord` / `index` /
`rindex` / `pos` / `lc` / `uc` / `.` / a regex work on bytes.  PCL strings are SBCL character
vectors with no byte view; for those the pragma is a no-op, so such characters
format as their code points.  Affects `op/ver.t` tests 21/23/25 and `op/chr.t`
tests 10-13 (both the `use bytes` block; chr.t asks for `chr(-1)` to be the
single byte `\xFF` under the pragma, where PCL keeps the un-pragma'd
`\x{FFFD}`; `chr(300)` is `chr(44)` there); Text::CSV_PP's `quote_binary`
regex under `use bytes` (Text-CSV `50_utf8.t` 71, `70_rt.t` 450).

**The pragma's CALLABLE half — `bytes::length`, `substr`, `ord`, `chr`, `index`,
`rindex` — DOES work** (tasks #1698, #6984): the last five are `lib/bytes.pm`,
loaded by the first call, over the same octets rule.
`bytes::length($s)` is `utf8::is_utf8($s) ? <utf8 octet count> : length($s)` in
perl, and PCL's stand-in — "a character above 255 has no octet form, so measure
as UTF-8; otherwise the string IS its octets" — agrees with perl on every
naturally-occurring string (thirteen shapes probed, plus a number and undef).
The one divergence is the same missing flag this section is about: a string
ARTIFICIALLY upgraded with `utf8::upgrade` (`"\xa3\xff"` → perl 4, PCL 2).

Example: ``my $w = "\x{263a}x"; { use bytes; print ord($w), "\n" }`` -- first differing line: perl `226`, PCL `9786`.

<a id="ns-above-10ffff"></a>
### Code points above U+10FFFF (perl's extended UTF-8)

**Perl behaviour:** perl can hold and encode code points *beyond* Unicode's
maximum using its own extended UTF-8 — `chr(0x110000)` encodes as
`f4 90 80 80`, `chr(0x1FFFFF)` as `f7 bf bf bf`, and `chr(0x200000)` as the
five-byte `f8 88 80 80 80`.

**PCL behaviour** — two answers, because the two spellings are known at
different times:

* **`chr(N)` at run time** yields a value whose *character* form is
  `\x{FFFD}` (the Unicode replacement character) — which is already what perl
  itself gives for other unrepresentable arguments such as `chr(-1)` — and
  whose *number* survives: the value is a `p-superchar` payload, so `ord`
  round-trips N through assignment, copying, array and hash elements, in
  every optimizer regime (`ord(chr(N))`, `my $s = chr(N); ord($s)`, `my $t =
  $s; ord($t)` are all N, as in perl).  The number is lost the moment a real
  *string* operation runs on it (`ord(uc($s))`, `substr($s,0,1)`,
  interpolation, a `.` concatenation) — that is where PCL must produce a CL
  string and U+FFFD is what a CL string can hold.
  (s422 measured the assigned case as 65533 and recorded it here; that was
  the raw-string slot's eager freeze pre-empting the collapse, which made the
  answer depend on an optimizer verdict — task **#442**, fixed s427.  Guard:
  `Pl/t/wide-codepoint-01.t` rows 8-11.)
* **A string LITERAL that contains such a code point** (`"\x{4000000}"`,
  `"\N{U+4000000}"`, `qq{…}`, a heredoc, a `tr///` set, an `s///`
  replacement, …) is a compile-time fact, and the compiler emits
  `(p-unrepresentable-char N)` in the character's place: the form READS, and
  **evaluating it dies** with

  ```
  PCL: string literal: code point 0x4000000 is not implemented — above SBCL's
  char-code-limit (U+10FFFF); see docs/not-supported.md "Code points above
  U+10FFFF (perl's extended UTF-8)"
  ```

  The die is a normal perl-visible death: `eval { }` traps it into `$@`, and
  a literal in code that never runs costs nothing.

  Emitting the character *raw* is what PCL used to do, and it cost the whole
  FILE (task #419): perl's encoder writes `chr(0x4000000)` as the pre-2003
  six-byte form `fc 84 80 80 80 80`, which is not valid UTF-8, so SBCL's
  reader rejected the source file at the first buffer holding one and nothing
  in it loaded.  `t/re/pat.t` — 1263 passing rows under perl, eight such
  characters — measured as 0 rows.  The rule is the #138 rule: the failure
  must be the size of the expression, not of the file.

**Why:** Perl strings are SBCL character vectors, and SBCL's `char-code-limit`
is 1114112 (`#x110000`) — measured, s319/s320 — so the largest character that
can exist in a CL string is `#x10FFFF` and `(code-char #x110000)` yields no
character at all.  Supporting these would mean changing the representation of
every Perl string away from a CL string, which is a data-model change of the
same scale as boxed aggregates, for a perl-private extension: no CPAN module
emits code points past U+10FFFF, and Unicode itself defines none.  Ruled a
blessed gap in `docs/fable-answers-s318.md` §11.

Affects `op/chr.t` tests 40-42.  (`ord` still round-trips the number — PCL
carries the numeric value in the box — so only the *character/encoded* form
is lost.)  The literal spelling occurs in exactly two files of the four
populations (measured s422 over perl-tests/, perl's `t/`, `lib/**` and
cpan-tests/modules — 1205 files): `t/re/pat.t` (8) and `t/uni/variables.t`
(1, `"\x{11_1111}"`); `perl-tests/`, `lib/` and the CPAN dists have none.

Example: ``no warnings; my $s = chr(0x110000); print ord(substr($s, 0, 1)), "\n";`` -- first differing line: perl `1114112`, PCL `65533`.

<a id="ns-quote-delimiters"></a>
### A quote-like literal whose delimiters the compiler cannot read

`Pl::ExprToCL::convert_perl_string_form` recognises `'…'`, `"…"`, `q…`, `qq…`
and their bracketing forms.  A token of none of those shapes — which in
practice means PPI handed over an UNTERMINATED quote-like operator, usually
because an earlier mis-lex derailed it (task #940's `ok /q*/, "four";`) —
becomes `(p-unparsable-quote "…")` in the character's place, exactly as an
unrepresentable code point becomes `p-unrepresentable-char` above.  The form
READS, and **evaluating it dies** with

```
PCL: quote-like literal: q*/, "four";\n is not implemented — the compiler
could not read its delimiters
```

trappable by `eval { }` like any perl death, and costing nothing in code that
never runs.

**What reaches it now (audit s555n):** `ok /q*/, "four";` runs as in perl.  The one
known way to the form is a paired Unicode delimiter
([ns-extra-paired-delimiters](#ns-extra-paired-delimiters)).

**Why it is written down at all:** the arm used to `return $str` — the token's
RAW PERL TEXT, emitted straight into the CL file.  Whether that was loud
depended entirely on the bytes: `q*/, "four";` happened to contain a comma and
SBCL's reader refused the file, but different content would have READ as CL
and RUN as garbage.  That is the #138 family one level worse than a drop, and
rule 12 says the sin is the silence.

<a id="ns-use-vn-warnings"></a>
### `use vN` does not toggle default warnings

Perl ≥ 5.35 as a `use VERSION` target enables warnings by default in that
lexical scope (`op/ver.t` test 54).  PCL treats `use v5.x` purely as a
version check.

Example: ``use v5.36; local $SIG{__WARN__} = sub { print "W: $_[0]" }; my $u; my $s = "a" . $u; my $n = "3abc" + 4; print "$n\n";`` -- first differing line: perl `W: Use of uninitialized value $u in concatenation (.) or string at x.pl line 2.`, PCL `7`.

<a id="ns-control-char-globs"></a>
### Control-character glob names ("Mordor" v-strings)

`*{"\3"} = *DATA; readline v3` — aliasing a glob under a control-character
name and reading through a v-string handle designator (`op/ver.t` test 52)
exercises symbolic-glob machinery PCL does not model for non-identifier
names.

Example: ``BEGIN { open my $f, '>', 'cc.txt'; print $f "line one\n"; close $f } open FH, '<', 'cc.txt'; no strict 'refs'; *{"\3"} = *FH; my $l = readline(v3); print $l // "undef\n";`` -- first differing line: perl `line one`, PCL `undef`.

---

<a id="ns-unicode-case-folding"></a>
## Unicode case folding and case mapping — [DEFERRED] (RULED s465, owner #1036)

**Perl behaviour.** `lc`/`uc`/`ucfirst`/`lcfirst`/`fc` and `/i` matching
follow perl's own Unicode tables (`lib/unicore`, the Unicode version perl was
built with), including full case folding and special casing (`ß` → `SS`,
`ǅ` titlecase).

**PCL behaviour.** Case mapping and folding go through SBCL's `sb-unicode`
(simple mappings; SBCL 2.6.0 carries the same Unicode 15.0 as perl 5.40.3),
and cl-ppcre folds a character by `char-downcase`/`char-upcase`.  The common
ASCII and simple-mapping cases are right; the full-table behaviour is not,
and the files that test it row by row abort early or produce no rows at all.

**Regex PROPERTIES are no longer in this class (s496a, task #2060).**
`\p{…}` / `\pX` / `\P{…}` are answered from perl's OWN tables — the inversion
lists `Unicode::UCD::prop_invlist` hands out, generated into
`cl/pcl-uniprops.lisp` by `tools/rebuild-uniprops` — so every General_Category,
Script, Script_Extensions, Block, Age / Present_In value and every binary and
POSIX/perl class is perl's set, code point for code point, including perl's
caseless equivalents under `/i` (`docs/regex-unicode-properties.md`).  What
stays here is case FOLDING and case MAPPING.

**Rationale.** RULED by the USER s465 (plan-test-audit §5.2): this is ONE
class of ~370,000 perl rows (uni/fold.t 18,072, uni/lower.t 11,720,
uni/upper.t 6,228, uni/title.t 5,936, re/reg_fold.t 6,891, re/uniprops01–10.t
~325,000 registered XDIFF, the re/fold_grind_* family), out of scope for
v0.2.  It is DEFERRED, not rejected: the tables are data and can be
generated from perl's own `lib/unicore` into a CL table post-v0.2 (task
#1036 owns the implementation decision).  Phase 1 of the ignored-tests
audit STILL reads each member's FIRST error so the crash reason is named
in the shortfall baseline — a member whose first error is not a table gap
leaves the class and becomes an ordinary fix target.

**Affected tests:** the companion files above (`baselines/perl-suite-run.tsv`
statuses DIFF-with-0-rows / XDIFF); the sweep's `lc.t` shortfall (85 of
2,662 planned rows produced since s496a restored its three `\p{IsWord}` rows) is in this class too.  See task #1036 and
`docs/plan-test-audit-s464.md` §2d.

Example: ``print length(uc("\x{FB01}")), "\n";`` -- first differing line: perl `2`, PCL `1`.

<a id="ns-unicode-properties"></a>
## Unicode properties PCL does not generate (s496a, task #2060)

**Perl behaviour.** `\p{…}` accepts every property in perl's Unicode tables,
including the enumerated ones: East_Asian_Width `\p{ea=W}`, Line_Break
`\p{lb=AL}`, Numeric_Value `\p{nv=1}`, Bidi_Class `\p{bc=L}`,
Canonical_Combining_Class `\p{ccc=0}`, Decomposition_Type `\p{dt=…}`,
Word/Sentence_Break `\p{wb=…}` `\p{sb=…}`,
Hangul_Syllable_Type, Joining_Type / Joining_Group, Indic_Syllabic_Category /
Indic_Positional_Category, Numeric_Type, Vertical_Orientation,
Bidi_Paired_Bracket_Type, the NF*_QC quick-checks, Identifier_Status /
Identifier_Type, and the wildcard forms `\p{name=/…/}` / `\p{gc=:…:}`.

**PCL behaviour.** `tools/rebuild-uniprops` generates General_Category, Script,
Script_Extensions, Block, Age and Present_In (every value, every alias), every
binary property and every POSIX / perl class — 9,000 spellings, 717 inversion
lists.  A property outside that set **dies at the pattern's compile** with
perl's own text for an unknown name — `Can't find Unicode property definition
"ea=W" in regex; marked by <-- HERE in m/…/` — trappable by `eval`, never a
silent no-match and never another property's set (approximating one property
by another is a silent wrong).

**Rationale.** Sized from the census (`docs/uniprops-census-s496.tsv`): of the
146 distinct spellings in perl's `t/`, the core library and `perl-tests/`, the
generated set answers every one perl accepts except the `name=` wildcards and
the `_Perl_*` internals (a census spelling of an otherwise ungenerated property
-- `lb=cr`, `bc=AL` -- is stored as that one spelling); the enumerated properties add roughly as many
lists again for no program we have seen.  Adding one is a one-line change to
`@ENUM_PROPS` in the tool.

**Also:** perl rejects a lowercase `is` before a `name=value` form
(`\p{isgc=punct}`, while `\p{Isgc=Punct}` and `\p{isword}` work); PCL's loose
matching lowercases first and so ACCEPTS it — valid-input only (principle 9).

<a id="ns-encode-codecs"></a>
## Encode: encodings with no codec, and the out-of-scope sub-modules (task #2946)

`lib/Encode.pm` (s513i) converts through the runtime's codec table — the one
`:encoding(NAME)` layers use, which is SBCL's set of external formats.  An
encoding perl's Encode knows and SBCL has no codec for — **big5 (big5-eten,
big5-hkscs), euc-kr, cp949, cp950, euc-cn / gb2312, hz, johab, iso-2022-jp /
-kr, 7bit-jis**, and perl's `*-raw` / Mac* sets beyond MacRoman /
MacCyrillic — is not decoded as something else (rule 12), and since s539a
(#4167) it is not ADVERTISED either: `resolve_alias` and `find_encoding` both
answer undef (they agree, as in perl, where both know every name), and
`encode` / `decode` die perl's own `Unknown encoding 'big5'`.  (s513i had kept
perl's canonical name in `resolve_alias`; Pod-Simple read it and died at the
decode.)  **cp932** is SBCL's codec too and is wired since s539a: its whole
double-byte repertoire decodes, fails and round-trips as perl's does.  The
missing tables, sized, are task #4885; a codec SBCL adds later is reached by
adding its name to the shim's `%INFO`.

Of the sub-modules (corrected, audit s555n): **Encode::MIME::Header** (the
MIME-Header / MIME-B / MIME-Q encodings) works once it is loaded with `use`; without
that the names answer `Unknown encoding`.  **Encode::Encoder** loads, and its
`->utf8` gives wrong octets for characters 128-255 (#7577).  **Encode::Guess**
does not load.  (Perl's own pure-Perl `Encode::Alias` and
`encoding.pm` do load, and `Encode` consults `Encode::Alias` when a program
has loaded it.)  The answers `Encode` itself gives differently
from perl are listed in [`shipped-modules.md`](shipped-modules.md) (`Encode`
row): the UTF-8 flag (#1389), a read-only source, the croak location (#233),
the in-place remainder through a raw slot (#3060), and code points above
U+10FFFF (the host's `char-code-limit`).

<a id="ns-unicode-normalize"></a>
## Unicode::Normalize: perl's MAYBE, and the names over data SBCL does not expose (s552d, #6647)

`lib/Unicode/Normalize.pm` (s552d) has perl 5.40.3's version (1.32), export
lists and tags.  It normalizes through SBCL's own `sb-unicode:normalize-string`,
over SBCL's Unicode data, which is **Unicode 15.0** (SBCL 2.5.2 and 2.6.0
both); perl 5.40.3's tables are **Unicode 15.0.0** too.  The four forms agree
with perl's on all 17,029 code points that have a canonical or compatibility
decomposition, and on 200 more drawn across the code space
(`0xA0 + 1153 * i`, i = 0..199), each alone and followed by U+0301 (s552d,
`scratch/s552d/m3/p2.pl`).  `normalize`, `check`, `decompose`, `reorder`,
`compose`, `composeContiguous`, `FCD`, `FCC`, `checkFCD`, `getCombinClass`,
`getCanon`, `getCompat`, `splitOnLastStarter` and the partial forms give perl's
answers.  perl's own `dist/Unicode-Normalize/t` (twelve files, run with the
module's undocumented test helpers supplied: `scratch/s552d/m3/dist-run.pl`):
ten files identical (form, illegal, norm, null, partial1, partial2, proto,
split, test, tie); `fcdc.t` 63 of 70, the seven being perl's MAYBE; `func.t`
34 of 217, stopping at its first `getComposite` call (test 35).

**Where the answers differ.**  perl's `checkNFC`, `checkNFKC` and `checkFCC`
are Unicode's quick check: for a string holding a character that may compose
with the one before it, they answer MAYBE (undef).  The shim compares the
string with its normalized form, so it answers YES (1) or NO ("") there:
`checkNFC("e\x{301}")` is undef in perl and "" here; `checkNFC("\x{1E9B}\x{323}")`
is undef in perl and 1 here.  Where perl answers YES or NO, the shim gives the
same answer.  Rare, and a program that normalizes "unless the check says yes"
does the right thing either way (`checkNFC($s) ? $s : NFC($s)`); the one shape
that differs is `defined checkNFC($s)`.

**Names that die when called.**  `getComposite` (perl's composite includes
the composition exclusions; SBCL's composition excludes them),
`isExclusion`, `isSingleton`, `isNonStDecomp`, `isComp2nd`, `isComp_Ex`,
`isNFD_NO`, `isNFC_NO`, `isNFC_MAYBE`, `isNFKD_NO`, `isNFKC_NO` and
`isNFKC_MAYBE` need Unicode property tables that SBCL does not expose (the
one-level decomposition and the composition-exclusion list are internal to
SBCL).  perl's module also carries undocumented helpers for its own test
files (`ok`, `dot_t_pack_U`, `dot_t_unpack_U`, `get_printable_string`): not
shipped.  They exist, so an import
list that names them loads, and each dies when called:
`Unicode::Normalize::NAME is not supported by PCL`.  Code points above
U+10FFFF cannot be represented (the host's `char-code-limit`).

Example: ``use Unicode::Normalize 'checkNFC'; my $r = checkNFC("e\x{301}"); print defined $r ? "[$r]\n" : "MAYBE\n";`` -- first differing line: perl `MAYBE`, PCL `[]`.

<a id="ns-sig-die-warn"></a>
## `$SIG{__DIE__}` and `$SIG{__WARN__}` handler invocation

**IMPLEMENTED since s497b (task #1554)**: `pl-warn` invokes `$SIG{__WARN__}`,
and every perl-level die — `die LIST` and the runtime's own fatals — calls
`$SIG{__DIE__}` at the raise site, before unwinding, inside `eval {}` too
(`docs/ir-spec.md` §6.3c).

**Still missing:** a string eval's COMPILE error (`eval '1+;'`, `eval
'$undeclared'` under strict vars) is reported without a perl die, so the
handler is not called for it (op/eval.t "nested eval … calls sig die as
expected", op/die.t 21-25) — task #2409.  Other rows that cite this section
have their own causes and are to be re-cited: op/die_keeperr.t is `DESTROY`
("`(in cleanup)`" warnings), op/warn.t 24/26 is a TIED `$@`, op/die.t 7/8/10/12
are the stub test.pl's unnumbered `isa_ok` (#1953).

Example: ``$SIG{__DIE__} = sub { print "D: called\n" }; $SIG{__WARN__} = sub { print "W: $_[0]" }; eval { die "x\n" }; warn "w\n"; eval '1+;'; print "err\n" if $@; eval 'use strict; $undeclared = 1;'; print "err2\n" if $@;`` -- first differing line: perl `D: called`, PCL `err`.

---

<a id="ns-diagnostics-explanations"></a>
## `use diagnostics`: the long explanations are not printed

**Perl behaviour**: `use diagnostics` (perl's `lib/diagnostics.pm`) sets
`$^W = 1`, reads `perldiag.pod` from `$Config{privlibexp}` and compiles ONE
sub of about 1,100 arms (about 150 KB, a substitution per message) through
`eval STRING`; from then on every warning and every uncaught die is followed
on STDERR by its explanation from perldiag, and an uncaught die is re-raised
as "Uncaught exception from user code: ...".

**PCL behaviour** (s545c, task #5889): `lib/diagnostics.pm` is a no-op
pragma.  It loads, sets `$^W = 1` and has `enable` / `disable`; the flags
(`-verbose`, `-traceonly`, `-warntrace`, `-pretty`, `-debug`) are accepted.
A warning or a die prints its own first line as without the pragma; no
explanation follows.  STDOUT and the exit status are perl's.

**Rationale**: the explanations are message text on STDERR (not a goal:
`docs/DECIDED.md`, errors fail in the same places and are tidy).  Running
perl's own module was measured: with `privlibexp` supplied, the `eval STRING`
of its generated sub exhausts SBCL's 1 GB compiler heap after 37 s, before
the program's first statement (the family of #5891, a very large eval'd
text).  Before the shim the pragma died at the `use` ("couldn't find
diagnostic data": PCL's `%Config` has no `privlibexp`), so every program that
said it stopped.

Example: ``use diagnostics; my $u; my $x = "a$u"; print "$^W done\n"; warn "mine\n"; die "end\n";`` -- only STDERR differs.

---

<a id="ns-indirect-object-scalar"></a>
## Indirect object syntax with a SCALAR invocant (`method $obj LIST`)  [MAYBE LATER — USER decision s425]

**Perl behaviour:** the pre-arrow method call syntax `METHOD INVOCANT LIST`
— `new Foo(1, 2)`, `new Foo`, `doit $object "FOO"`, `method $obj "a", "b"`,
`method {expr} LIST`.  Perl still parses all of it (only `no feature
'indirect'` is the 5.36 default); the bareword after a callable word is an
indirect OBJECT exactly when it is not itself a declared sub (probed both
ways vs perl 5.40.3, task #381).

**PCL behaviour — two halves:**

* **The CLASS-NAME spellings WORK**: `new Foo`, `new Foo LIST`, `new Foo(LIST)`,
  `ref(new Foo)` and the general `WORD ClassName …` form for a known class go
  through the indirect-object pre-pass in `Pl/PExpr.pm` (the `new` pre-pass
  and the general one next to it).  Measured s425: every occurrence of the
  constructor shape in the corpora (cpan-tests 3 lines — `new Test::Builder;`,
  `new Text::CSV`, `new HTML::Lint`; perl's own t/ 3 lines; perl-tests 0;
  lib/ 0) is one of these, and all probe identical to perl.
* **The SCALAR / BLOCK invocant spelling does NOT**: `my $d = doit $c "FOO";`
  is a #138-family **drop**, announced at transpile time as
  `PCL: statement dropped at FILE line N: … -- Bug. Fell through. Missing case`
  — and, since the s435 flip, the statement DIES when the program reaches it
  (`PCL: statement not supported at FILE line N: … -- Bug. Fell through.
  Missing case`, perl-shaped and trappable in `$@`).  It no longer vanishes
  silently: the cost is the rest of the statement's own top-level form, which
  both measurement runners recover from (`p-load-with-recovery`, #467), not
  the file.  The whole drop census carries
  exactly two such rows — `perl-tests/ref.t:334` (`$foo = doit $object
  "FOO";`) and `perl-tests/method.t:72` (`is((method $obj "a","b","c"), …)`)
  plus their `t/op/` twins.  **The two cost very different amounts, measured
  s473t1: ref.t's drop is its OWN top-level form and costs 0 test rows (the
  next `main::is` runs and fails); method.t's sits inside the `p-let` that
  binds the file-level `my $obj` at line 66, which spans source lines 66–199,
  so ONE drop takes 35 assertions with it** — the file's whole 124-of-163
  stop.  Task #1433.  (`WORD CLASS LIST` where WORD is a declared sub, #381, is
  the method call since s555m, #7428; an all-caps WORD, `CLASS::` and a class
  only `require`d since s555o, #6636.  Before a class, an operator that ends
  the call, `$c ? new Foo : 0`, is still a drop: #8053.)

**Why "maybe later" and not "refused" (USER, 2026-08-22, s425):** refusing
the spelling would turn 2 loud drops into the loss of the two files that
carry them — ref.t and method.t contribute 191 + 97 passing rows today (the
opposite trade from the Track A refusal families, whose files were already
unproductive) — and implementing it is a `WORD $scalar TERM` extent
question of exactly the shape Track B / B3 (`_reduce_term`, task #153) is
built to answer, so it is cheapest AFTER B3.  It is not scheduled; the two
drops stay loud and counted in `baselines/parse-error-drop-census-s399.tsv`.

**Revisit triggers:** (a) a CPAN board module whose tests use the scalar
invocant spelling (the s425 count found none); (b) B3 lands — then the
extent question is one walker rule and #381's discriminator (#266's
callable classifier, "is there a sub of that name in scope") is already in
the tree; (c) the two drops start blocking the announce→DIE flip's bar.
Tasks: #399 (closed with this decision), #381 (the mis-compile, fixed s555m).

---

<a id="ns-given-when"></a>
## `given`/`when` / smart match (`~~`)

**Perl behaviour:** `given`/`when` (the "switch" statement) and the `~~`
smart-match operator were introduced experimentally in Perl 5.10
(`use feature 'switch'`), deprecated through 5.34–5.38, and **removed in
Perl 5.42** — a file using them no longer compiles at all.

**PCL behaviour:** Not implemented, and since s415 (task #371) **PCL refuses
the statement the way perl 5.42 refuses the construct**, rather than dropping
it and running on:

```
PCL: given/when (feature 'switch') is not supported -- removed in perl 5.42, at FILE line N
PCL: smart match (~~) is not supported -- removed in perl 5.42, at FILE line N
```

**The refusal is STATEMENT-level** — see [the shape of a ruled
refusal](#the-shape-of-a-ruled-refusal-ruled-s465-by-the-user-task-1037).
Since s466 (task #1037, the USER's s465 ruling) the file transpiles, the
`given` dies with that text *when it is reached* (trappable in `eval`), and
every other statement runs.  Until s466 it died at transpile time and took the
whole file with it, which is what cost `perl-tests/state.t` and `t/op/state.t`
their ~160 rows each for one `given` block.

The refusal is decided at the drop site (`Pl/Parser.pm`
`_ruled_refusal_for_drop`), so a statement that compiles never reaches it.
In string-eval mode the same message arrives in `$@`, as perl's compile
error does.  `~~` is recognised only as an **infix** operator: `~~$x` is a
double bitwise complement (perl-tests/bop.t uses it), and PPI lexes both as
one `~~` token.

**Rationale:** The feature no longer exists in modern Perl.  No maintained
CPAN module targets it.  PCL's goal is to run real CPAN code, so
implementing a deleted construct would add complexity for zero practical
gain — and running a *silently different* program is worse than refusing.

**Affected tests:** `perl-tests/switch.t` — entire file skipped.
`perl-tests/state.t` and `t/op/state.t` each contain one `given` block, inside
a loop at file scope; their rows left the baselines in s415 when the refusal
was file-level and **came back in s466** when it became statement-level — the
file now runs up to the `given` and dies there, so it contributes every row
before it (`perl-tests/state.t` 88 of 166; the rest are lost with the
enclosing top-level form, `docs/ir-spec.md` §9.3).
`t/op/switch.t`, `t/op/smartmatch.t`, `t/op/coreamp.t` and
`t/op/tie_fetch_count.t` register as expected divergences.  The `~~`
operator is also excluded from `perl-tests/cmpchain.t` (the few tests that
used it are commented out).

Example: ``use feature 'switch'; no warnings; eval { given (2) { when (2) { print "two\n" } } 1 } or print "died: $@";`` -- first differing line: perl `two`, PCL `died: PCL: given/when (feature 'switch') is not supported -- removed in perl ...`.

---

<a id="ns-cfor-init-my-hash"></a>
## A C-style `for` whose init declares a hash in a `my` list dies untidily (s545d, listed)

```perl
my $n = 3; my $i = 0;
for (my ($first, %seen) = (); $n; $i++) { $n--; }
print "$i\n";
```
- perl 5.40.3: `3`
- PCL: an untidy Lisp `type-error` (a scalar box where a hash table is bound), rc 1

LOUD, and listed as RARE (the s545 ruling on rare findings): a hash declared
inside a C-style `for`'s init list is an unusual spelling.  An ARRAY in the list
(`for (my ($v, @w) = f(); ...)`) dies the same way (s553t).  The same list
with scalars only (`my ($first, $x) = ()`) runs.  Found by the census of the
pwcin sample's one run (pwcin/09117, s545d, CODE MAIN-READY-133); not fixed.

---

<a id="ns-args-aliasing"></a>
## `@_` argument aliasing — PARTIAL (plain `my` lexicals only)

**Perl behaviour:** Elements of `@_` are aliases to the caller's actual
arguments.  `$_[0] = 42` modifies the caller's variable in place.  This
is how many Perl idioms pass by reference without explicit `\`.

**PCL behaviour (since task #131, 2026-08-01):** most argument shapes DO
alias — the box already in play is passed through:

- package globals, `our` vars, `$_` and other magic globals;
- array/hash spreads (`f(@a)` — element boxes, holes as lazy defelem);
- named-container ELEMENTS (`f($h{k})`, `f($a[i])`): the live slot box
  when the element exists, a lazy defelem cell when it does not (a
  read-only callee never vivifies; the first write through `$_[N]`
  creates the key / extends the array).  Named subs, coderef calls
  (`$c->(...)`, `&$c(...)`), and method calls.
- elements reached through a REFERENCE (`f($r->{k})`, `f($$r[0])`, chains, a
  blessed `$obj->{k}`), the same way (s553g, #860); also under a `$` prototype
  (s513a, #2860; guards `Pl/t/elem-alias-01.t` E15, `Pl/t/proto-alias-01.t`).
- an ASSIGNMENT to an element (`f($h{k} = V)`, `f($a[i] .= "x")`,
  `f($r->{k} = V)`, any assignment operator, parenthesised or not): the
  element's box after the store -- perl's assignment returns its left side as
  an lvalue (s536d, task #4622; a scalar-variable assignment `f($x = V)`
  already passed its box).  A TIED element too (`f($t{k} = V)`, `f($t{k} .= V)`,
  s536f, task #4644).
- `scalar(SCALAR)` (`f(scalar($x))`, `f(scalar($h{k}))`, `f(scalar($$r))`):
  the operand itself, as the bare argument passes it (s536f, task #4323); the
  OTHER aliasing consumers too -- `for (scalar($x))`, `map { } scalar($x)`,
  `\scalar($x)` (s536i, task #4685).
- an item of a parenthesised list, of `(X) x N`, the value of `do { X }` and of
  `${ f() }`, an arm that assigns, a one-scalar place in a `$` slot (s557d,
  #7072; ir-spec "The place record").
- a LIST SLICE argument (`w((@a)[1])`, `w(($x, 1)[0])`): the selected
  elements themselves, and so in a foreach / map / grep list (s536i, task
  #4682).
- an element CHAIN through an undef scalar (`f($d->[0]{a}{b})`): every level
  above the last vivifies, the last is the lazy defelem (s536i, task #4283).
- a dereferenced blessed hash (`f(%$obj)`) spreads its pairs (s536i, #4683).

**Plain `my` lexicals: CLOSED for KNOWN callees (task #189, s330).**  A sub
whose body writes through `@_` is detected where the fact lives — the callee's
body (`Parser2::_sub_writes_args`) — the fact rides `sub_info` as
`writes_args`, and VarAnnotator turns it into an `arg-to-writer` boxing event
at that sub's call sites.  So `sub setit { $_[0] = "x" } setit($lexical)` now
writes the caller's variable, and only files containing such a sub pay for it.
The scan is deliberately conservative: an `@_`/`$_[N]` occurrence it cannot
prove is a read (including the escapes `\$_[N]`, `\@_`, `&callee;`,
`goto &sub`, handing `@_` to an unknown callee) sets the flag.

**COPY-IN / COPY-OUT for an UNSEEN callee (task #2636, s517b; ir-spec §5.2).**
A raw-slot `my` scalar passed whole to a METHOD, a CODEREF, or a qualified /
imported / not-yet-declared sub now rides a box the caller makes and stores
back after the call, so `my $out; $z->deflate($in, $out)`, Tie::File's
`_fixrecs($rec)` and a cross-file `WA::app($s)` (#3060's symptom) write the
caller's variable.  What copy-back does NOT give (probed vs perl 5.40.3):
- a callee that KEEPS `\$_[N]` and writes through it after returning (the
  write lands in the caller's discarded box);
- a closure reading the caller's variable WHILE the callee writes `$_[N]`
  (it sees the pre-call value until the call returns);
- a callee that writes `$_[N]` and then DIES (the read-back is skipped: the
  caller keeps the pre-call value; perl keeps the write).
- the INVOCANT: a raw-slot invocant is not copied back -- `my $c = "Obj"; sub Obj::inv { $_[0] = "replaced" } $c->inv; print $c` prints `replaced` in perl and `Obj` in PCL (ACCEPTED, Fable s517: a raw-slot invocant is a class-name string; a reference invocant is already a box and its rewrite reaches the caller).
Probes: ~/pcl-agent-scratch/s513/review/p517b/cb1.pl rows t8 (retained ref, late write: `aL` / `a`), t9 (die after a partial write: `ap` / `a`), t10 (closure reads mid-call: `seen=aw` / `seen=a`).

What still COPIES (beyond the copy-back's reach):

- a write to `$_` by code that runs BEHIND a builtin or an operator inside
  `for (@_)` / `map` / `grep` over `@_`: a tied handle's `PRINT`, a tied
  scalar's `FETCH`, an overload handler, a `__WARN__` hook.  `sub f { for (@_) { print $tied "x" } }`
  with a `PRINT` that does `$_ = 'T'`: after `f($x)` perl's `$x` is `T`, PCL's
  is unchanged (s555y, task #7879; a CALL written in the body is seen, #7876).
- calls the scan cannot see the callee of — **coderef calls (`$c->(…)`),
  method dispatch, and cross-file callees** (the fact is same-file today).
  The runtime's "Cannot modify non-boxed value" warning is the loud backstop
  for exactly these, and must not be removed.
  **The backstop is SILENT when the argument is a sub's own `my` parameter
  (probed s505, task #2636):** the callee receives a fresh box holding the
  copy, so `$_[0] .= "x"` or `for (@_) { $_ .= … }` succeeds — into the copy —
  and nothing warns.  A package-QUALIFIED call to a same-file sub
  (`T::fix($self, $rec)`) copies too.  Real victim: core `Tie::File`, whose
  `STORE` appends the record separator through `$self->_fixrecs($rec)` — under
  PCL `$lines[1] = "x"` writes the record WITHOUT its separator (the file on
  disk is corrupted, silently).
- a raw-slot `my` variable below `||`, `&&`, `//` or `do { }` (`$c->($x || 0)`; #165
  #1008), a list or a slice under `scalar(...)` (#9020), an array
  under `x` and a `do` block whose last statement is compound or has a modifier (#9020).

**Affected tests:** `perl-tests/args.t` rows touching coderef/method-dispatch
argument aliasing.

**What it used to cost (s323 → closed s330):** perl's own `File::Basename`
uses the in-place idiom — `sub _strip_trailing_sep { $_[0] =~ s{(.)/*\z}{$1}s }`
called as `_strip_trailing_sep($dirname)` — so `dirname("/a/b/c")` answered
`/a/b/`, wrong for every path, and PCL shipped `lib/File/Basename.pm` to work
around it.  **That shim is deleted**: core's File::Basename now runs correctly,
guarded by `Pl/t/writes-args-01.t`.

Example: ``my $c = sub { $_[0] .= "a"; die }; my $t = "x"; eval { $c->($t) }; print "$t\n";`` -- first differing line: perl `xa`, PCL `x`.

---

<a id="ns-use-english"></a>
## `use English` — everything works except `@ARG` inside a sub

**Perl behaviour:** `English.pm` aliases each English name to its punctuation
variable with a whole-GLOB assignment (`*ARG = *_ ;`), so the two names share
one symbol-table entry.  For `@ARG` that matters: perl swaps the AV in the
`*main::_` glob on every sub call, so `@ARG` inside a sub is that sub's `@_`.

**PCL behaviour (task #502, s446l):** `lib/English.pm` is a shim.  Core
English.pm cannot be transpiled at all — its right-hand sides are punctuation
GLOBS (`*+`, `*^N`, `*-{ARRAY}`), the glob-value family PCL does not lower
(#463 items 3–5) — so before the shim, `use English` died at transpile and
every English name was unreachable.  The shim supplies the same aliases with
core's own glob alias (`*EVAL_ERROR = *@ ;`, `local` included: #8230) for
the punctuation variables PCL keeps in an ordinary cell; a SCALAR-slot alias
for a few; and `tie` for the ones it does not — `$&`, `` $` ``, `$'`,
`$+`, `$^N` (raw globals the runtime rebinds on every match) and `$!` (a call
into C errno, not a variable at all).  `$ARG` is tied too, because perl's
shared glob tracks the *dynamic* `$_` that `foreach`/`map`/`grep` bind and a
value alias cannot.  (Since task #561 `$!` and `$^E` DO have canonical magic
boxes — `\$!` aliases and `*Y = *!` works — so their tie is no longer forced;
swapping it for a scalar-slot alias is a `lib/` change with its own sweep, and
is filed, not done here.)

**The one gap: `@ARG` is not the running sub's `@_`.**  PCL binds `@_` per
call, no pure-Perl mechanism can reach the caller's copy (a tied array's
`FETCH` runs in its own frame), so `@ARG` holds what perl's `@main::_` holds
outside a sub — nothing.  Probed: `sub f { scalar @ARG }` called as `f("A","B")`
is 2 in perl and 0 in PCL; every other English name in the module, read and
written, is byte-identical to perl (`Pl/t/english-01.t`).  Use `@_` directly,
which works.  Glob aliasing itself is shared (`*A = *B` makes
both names of ONE body, so a slot replaced through either reaches the other,
#7993); the gap is the per-call `@_`, which is not the glob's array.

`$EXTENDED_OS_ERROR` is served by the errno tie rather than by perl's
`*EXTENDED_OS_ERROR = \$^E` alias.  That was forced when `$^E` was only the
errno ACCESSOR (task #571); since task #561 it is a canonical magic box and a
`\$^E` alias would work, so the tie is now a choice, not a limit.  Either way
the value is perl's on POSIX, probed identical.  `$COMPILING` is an ordinary `\$^C` alias (also #571).
`$PROGRAM_NAME` is `$0`, which PCL answers as `sbcl` rather than the script
path; that is `$0`'s own bug, not English's.

Example: ``use English; sub f { scalar @ARG } print f("A", "B"), "\n";`` -- first differing line: perl `2`, PCL `0`.

---

<a id="ns-regex-code-blocks"></a>
## Regex code blocks: `(?{code})` and `(??{code})`

**Perl behaviour:** `(?{code})` runs arbitrary Perl code during pattern
matching; `(??{code})` evaluates code and uses the result as a sub-pattern.
Both allow the regex engine to call back into Perl mid-match.

**PCL behaviour:** Not implemented.  CL-PPCRE does not expose a hook for
embedded Perl-side callbacks during scanning.  The block is REMOVED from the
pattern (cl-ppcre hangs on it otherwise) and the rest of the match runs —
**silently**, which puts it in the #138 family: `1 while /b(?{$foo = $_})c/g`
leaves `$foo` undef and says nothing.

**It is no longer silent (task #874, s459an): the strip ANNOUNCES at COMPILE
time**, on the transpile's stderr, once per pattern:

```
PCL: regex code block (?{...}) is STRIPPED at FILE line N -- cl-ppcre has no
mid-match callback, so the match runs WITHOUT the block and its side effects
never happen
```

**A RUN-TIME announcement was implemented in s458 and MEASURED, then reverted**
(`%pcl-strip-regex-code-blocks`).  It cost `perl-tests/split.t` four passing
rows, because they are `fresh_perl_is(…, '')` — the child asserts EMPTY output,
so any stderr line makes them fail permanently and, worse, unable ever again to
detect the crash they exist to catch.  That is a coverage LOSS, not the
exposure of a row passing on nothing.  So the line is emitted where the
COMPILER holds the pattern (`Pl::Parser::_announce_regex_gaps`, the `PCL:`
channel the #339 drop announcer already uses): a child program's transpile
stderr is discarded on success by `tools/pclperl-for-tests`, so no row's
observed output can capture it.  Only a LITERAL pattern carries its text at
compile time; one built at run time out of an interpolated variable is out of
reach and stays silent, rather than reintroducing the channel that was
measured and rejected.

**Rationale:** These features require deep integration between the regex
engine and the Perl interpreter.  They are rarely used in CPAN modules and
have no clean mapping to CL-PPCRE's interface.

**Also stripped, since s496a:** perl 5.38's OPTIMISTIC block `(*{code})`
(announced like `(?{…})`) — unstripped it reached cl-ppcre, which since task
#2372 is a DIE.  **Not strippable:** a code block used as a CONDITION,
`(?(?{code})yes|no)` — removing the block leaves `(?yes|no)`, which is not a
pattern, so it DIES at its first match (task #2383; t/re/pat.t stops there,
C_ok 245 → 206).

**Affected tests:** `perl-tests/study.t` (tests using `(?{...})`);
`t/re/pat.t` and `t/re/pat_advanced.t`, whose `1 while /…(?{…})…/g` counting
loops became honest failures when #872 stopped dropping the statement.
The regex CONTROL VERBS `(*SKIP)` / `(*FAIL)` / `(*MARK:name)` are a DIFFERENT
gap, with the opposite answer — see the next section.

Example: ``our $foo; "abc" =~ /b(?{ $foo = "set" })c/ and print $foo // 'undef', "\n";`` -- first differing line: perl `set`, PCL `undef`.

---

<a id="ns-regex-recursion"></a>
## Regex recursion: `(?R)`, `(?1)`, `(?+1)`, `(?-1)`, `(?&name)`, `(?P>name)` (task #2382)

**Perl behaviour:** a group may call itself or another group recursively —
`/^(<(?:[^<>]+|(?1))*>)$/` matches balanced angle brackets.

**PCL behaviour:** cl-ppcre has no recursion.  The pattern **DIES at its first
match, trappably** (`Character '1' may not follow '(?' in regex; …`) since
s496a (task #2372); before, it was a stderr warning and a silent no-match.
Measured: t/re/pat_advanced.t's top-level `(?1)` at line 1122 aborts the file,
C_ok 1262 → 698 (the rows past it ran on the old no-match).  Owner #2382, which
has the fix options (a bounded expansion that dies at its bound, a
`:filter` sub-matcher, or the PCRE2 spike).

Example: ``print eval { "((x))" =~ /^(\((?:x|(?1))\))$/ ? "m\n" : "no\n" } // "died: $@";`` -- first differing line: perl `m`, PCL `died: Character '1' may not follow '(?' in regex; marked by <-- HERE in m/^(\...`.

---

<a id="ns-regex-control-verbs"></a>
## Regex control verbs: `(*SKIP)`, `(*FAIL)`, `(*MARK:name)`, `(*PRUNE)`, …

**Perl behaviour:** backtracking control verbs steer the regex engine —
`(*SKIP)` marks a point the engine may not backtrack past, `(*FAIL)` forces
the current attempt to fail, `(*MARK:name)` names a position.  Together with
`(?{code})` they are how perl writes a "find every non-overlapping match with
side effects" loop.

**PCL behaviour:** the bare `(*FAIL)` and `(*F)` ARE supported since s499k
(task #2386): perlre defines them as `(?!)`, and the runtime writes exactly
that (ir-spec §10-verb), so they are neither announced nor fatal.
`(*FAIL:NAME)` and every other verb are not supported, and — unlike a code
block — **not stripped**.
Removing a verb would change the meaning of the match it appears in (removing
`(*FAIL)` would INVERT it), which
is worse than failing: the pattern would start succeeding where the author
wrote "always fail here".  So the verb is left in the pattern and cl-ppcre
rejects it, in cl-ppcre's own words — and **since s496a (task #2372) that
rejection is a trappable DIE at the pattern's first match**, where it used to
be a stderr warning and a silent no-match.  `(*:NAME)` (the MARK shorthand) is
announced as `(*MARK)`.  Measured: t/re/pat_rt_report.t stops at its line 872
(`s/(*:B)A/…/`), C_ok 2459 → 2431.

Because a `(?{…})` beside it has already been stripped by then, cl-ppcre's
message names a **position in a pattern the program never wrote**, which is
why a compile-time line says whose gap it is first (task #874, s459an):

```
PCL: regex control verb (*SKIP) is NOT supported at FILE line N -- it is
left in the pattern on purpose -- removing a verb would change the match --
so cl-ppcre rejects the pattern and it DIES at its first match (#2372; ...)
```
(Owner of the remaining verbs: #2386's engine half.)

Same channel and same limits as the code-block announcement above: the
transpile's stderr, once per construct per site, literal patterns only, silent
under `pl2cl --module`.

**Affected tests:** `t/re/pat_advanced.t` lines 1235/1255/1267/1285 — census
DROPS until #872, honest failures since.

Example: ``print eval { "aaab" =~ /a+(*SKIP)b/ ? "m\n" : "no\n" } // "died: $@";`` -- first differing line: perl `m`, PCL `died: Quantifier '*' not allowed in regex; marked by <-- HERE in m/a+( <-- HE...`.

---

<a id="ns-format-write"></a>
## `format` / `write` report formatting

**Perl behaviour:** The `format` keyword defines a report template;
`write()` fills it in and sends it to a filehandle.  `$^A` accumulates
the formatted text.

**PCL behaviour:** Not implemented.  A `format NAME = … .` declaration **does
nothing**, and, crucially, does not corrupt the surrounding code: PCL's PPI
(vendor/PPI, `docs/ppi-upstream-bugs.md` §40, s532e) reads the picture and
argument lines as one `PPI::Token::Format` and ends the statement with it, and
`Pl::Parser::_elide_format_declarations` takes that statement out of the parsed
document, leaving its newlines so line numbers stay perl's.  (Before s532e a
line-based SOURCE pass blanked the lines first, because upstream PPI swallows
the picture lines *and the following statement* into one bogus statement; it
also blanked format-shaped text inside here-docs and strings.)  `write()` is a
no-op runtime stub returning `1` (Perl's success value) rather than an
undefined-function crash: the loss of the report is SILENT, exit status 0 and nothing on
STDERR (rule 12 asks for one announcement: #5962).  The format-control specials exist as writable globals
with Perl-like defaults (`$~`→`"STDOUT"`, `$^`→`"STDOUT_TOP"`, `$=`→60, `$-`/`$%`
→0) so reading/setting them never crashes — but since `write()` does nothing,
values that Perl updates *as a side effect of writing* (e.g. `$-` lines-left)
stay at their defaults.

PCL's PPI takes a quoted or package-qualified name (`format 'one =`,
`format ::two =`) as the declaration's name.  A `format` statement PPI does
not read as a declaration -- the header not alone on its line, or not where a
statement starts -- reaches the parser and loses its statement.  Since s415
(task #371) that case **refuses** instead — and since s466
(task #1037) the refusal is [STATEMENT-level](#the-shape-of-a-ruled-refusal-ruled-s465-by-the-user-task-1037):
the file transpiles and only that statement dies, when it is reached:

```
PCL: format/write report formatting is not supported, at FILE line N
```

**`formline PICTURE, LIST` and `$^A`** (s495f, task #2093) follow the same
ruling: `formline` IS the engine `write` drives, and its product is `$^A`, a
value the program reads afterwards — so under rule 12's value boundary a call
**dies**, one trappable line, rather than leaving `$^A` silently empty:

```
PCL: formline (format/write report formatting) is not supported
```

`$^A` itself exists as a plain writable global (default `""`).  Sizing, for
whoever lifts this ruling: the picture language is `@<<<` / `@>>>` / `@|||`
(justify), `@##.##` / `@0##` (numeric, blank on undef), `@*` / `^*`
(multi-line), `^<<<` (continuation — it CHOPS the consumed text off the
caller's variable, so the arguments must arrive as places, not values), `~`
and `~~` (suppress / repeat a line while any `^` field has text), `...` after
a `^` field, and `$:` as the break set — more than one agent-hour to do
against perl-probed rows, and `format`/`write` would then need the
per-filehandle `$~`/`$^`/`$=`/`$-`/`$%` state on top.

**Rationale:** Perl's report-formatting system is essentially unused in
modern CPAN code.  No maintained module targets it.

**Affected tests:** None in `perl-tests/`.  `t/io/defout.t` reaches 21/22 (the
one fail is `$-`, which only changes once a real `write()` has run).
`t/comp/parser.t`, `t/op/gv.t`, `t/uni/gv.t`, `t/op/closure.t`, `t/op/write.t`
and `t/uni/write.t` carry the unstripped spellings and now refuse.

Example: ``our ($n, $v) = ("ab", 3); eval "format STDOUT =\n@<<<< @>>>>\n\$n, \$v\n.\n1" or print "died: $@"; print eval { write; 1 } ? "written\n" : "died: $@";`` -- first differing line: perl `ab        3`, PCL `written`.

---

<a id="ns-internals"></a>
## `Internals::*` C-level introspection

**Perl behaviour:** `Internals::SvREADONLY($ref, 1)` marks a scalar
read-only; `Internals::SvREFCNT($ref)` returns the reference count of an
SV.  These are direct windows into Perl's C-level runtime.

**PCL behaviour:** split, since task #159 (s337):

- **`Internals::SvREADONLY(@array, FLAG)` — IMPLEMENTED.**  Perl's read-only
  AV is a *fixed-size* array whose elements stay writable, and PCL gets that
  by taking the fill pointer off the array IN PLACE (s553e, #6624).  Every
  size change then fails by construction and reports perl's `Modification of
  a read-only value attempted`; in-bounds element writes still work.  Clearing
  the flag gives the fill pointer back.  Through a reference too:
  `Internals::SvREADONLY(@$ref, 1)`, `&Internals::SvREADONLY($ref, 1)`,
  `\&Internals::SvREADONLY`.  Guard: `Pl/t/readonly-array-01.t`.
- **`Internals::SvREADONLY($scalar, FLAG)` and `(%hash, FLAG)` — still not
  implemented**, and now say so: one deduped stderr line per kind
  (`PCL: Internals::SvREADONLY on a SCALAR is not implemented (task #159) —
  ignored`).  A read-only *scalar* needs a per-box flag; a read-only *hash* is
  a different perl feature entirely (a **restricted hash**, whose error is
  `Attempt to access disallowed key '…' in a restricted hash`), not the same
  fixed-size rule.
- `Internals::SvREFCNT` still returns 1 — a GC runtime has no refcount.

**One known divergence of the array implementation**, announced: `$#ro = N`
where N would *shrink* the array.  perl does not guard this — it truncates;
PCL announces and does nothing.  (Growing correctly dies, as in perl.)

**Affected tests:** `perl-tests/undef.t` 16–18 (read-only **scalars**, still
registered).  `push.t`, `unshift.t`, `splice.t` and `sort.t`'s in-place-sort
row now pass and are no longer in the skip registry.

Example: ``my $x = 1; Internals::SvREADONLY($x, 1); print eval { $x = 2; 1 } ? "written\n" : "died\n";`` -- first differing line: perl `died`, PCL `written`.

---

<a id="ns-local-elements-globs"></a>
## `local` on hash/array elements and typeglobs

**PCL behaviour (supported; two element corners below):**
- `local $scalar`, `local @array`, `local %hash` — supported.
- `local $hash{key}`, `local @arr[N]`, `local @hash{@keys}` — supported (sessions 85–86, via `p-local-hash-elem` / `p-local-array-elem` macros).
- `local *GLOB` — supported (sessions 75–79, via `p-local-glob`).
- `local` as a TERM that is not the first term of its statement — supported in a void comma list, in `COND and/or/&&/|| (LIST)` / `COND and/or local …`, and where it is the first thing its statement evaluates (#3370, ir-spec §7.2); in any other VALUE position (`f($y, local $x = 1)`, `@{1, local $x}`) it is a ruled REFUSAL at that statement; in a VOID position no lowering reaches (`(my $x, local $_) = @_;` — ExtUtils::CBuilder's Windows.pm, dumpvar.pl) it is read without being localized and the transpile ANNOUNCES it (`PCL: local in an unsupported expression position … -- not localized`; RULED s519 #4, the shapes listed in #3414); signature defaults: still silent, #3410.

**Affected tests:** `perl-tests/local.t` still fails due to `Tie::Array` dependency which causes a hang — not a `local` issue.

**Two element corners (s470, Fable, probed vs perl 5.40.3):**

- **The RT #130727 quirk — ACCEPTED DIVERGENCE.**  `@{local $x[0][0]} = 1` (and
  `@{1, local $x[0][0]} = 1`) when `$x[0]` is undef: perl dies `Can't use an
  undefined value as an ARRAY reference` and leaves `$x[0][0]` undef — a deliberate
  perl decision for an op that is both `OPpLVAL_INTRO` and `OPpDEREF` (perl's own
  test comments "it may not make much sense").  PCL localizes, vivifies and assigns,
  exactly what both perl and PCL do for the non-`local` `@{$x[0][0]} = 1`.  Affected:
  `perl-tests/multideref.t` rows 47 and 49 ("RT #130727 array not autovivified"), in
  `cl/skip-registry.lisp`; they passed BY ACCIDENT before s470bk (#1058) — PCL never
  died there either, but nothing was vivified, so `!defined` happened to hold.
  **Since s519a (#3370) both rows PASS and left the registry (s519b, Fable ruling s520)**: row 47
  honestly (the hoisted `local` restores the element), row 49 by ACCIDENT (the
  multideref.t:220 refusal dies before its assignment runs, #3414 -- re-examine when :220 is lowered).
- **`local` on a nested element — SUPPORTED since s543g (#540 #1190 #3415).**
  `local $y[0][0] = 5` vivifies `$y[0]` and reads 5 inside the scope, `my $q =
  local $w[0][0]` vivifies `$w[0]`; every chain spelling, a call or method
  container, a postfix slice, the `local (…)` list and `delete local` localize the
  target's LAST subscript (ir-spec §7.2 "A `local` element target is its LAST
  subscript").  The RT #130727 corner above is unchanged.

Example: ``our @x; print eval { @{local $x[0][0]} = 1; 1 } ? "lived\n" : "died: $@";`` -- first differing line: perl `died: Can't use an undefined value as an ARRAY reference at x.pl line 1.`, PCL `lived`.

---

<a id="ns-stash-alias-symbolic"></a>
## A package's symbol table aliased through a symbolic glob, and a glob alias inside it

Ruled not supported 2026-12-01 (the project's owner's rule: what is expensive
in code, in complexity or in speed is listed, not built).  After

    *palatable:: = *{"aliased::native::PKG::"};          # one package's symbol table IS another's
    ${"palatable::"}{"sub"} = ${"palatable::"}{"foo"};   # ... and the entry `sub` is the glob `foo`
    eval 'sub palatable::sub { (caller(0))[3] }';

perl compiles the sub into the ALIASED package under the ALIASED name
(`aliased::native::PKG::foo`); PCL compiles it where it was written
(`palatable::sub`; `PALATABLE::sub` until s548a fixed the spelling, #3671).  To follow perl, every sub definition would have to ask
the symbol table where its name really lives.  The literal spelling
`*A:: = *B::` IS honoured (#3321); what is listed is the symbolic right side
together with the entry alias.  PCL announces `PCL: stash assignment: ... is
not implemented -- ignored` at the assignment.  Rows: Scalar-List-Utils
`t/exotic_names.t`, 388 (the sub names that are not legal identifiers; the 33
legal ones pass).  Was task #3670.

Example: ``no strict 'refs'; *pal:: = *{"aliased::PKG::"}; eval 'sub pal::sub { (caller(0))[3] }'; print eval { &{"pal::sub"}() } // "died: $@", "\n";`` -- first differing line: perl `aliased::PKG::sub`, PCL `pal::sub`.

<a id="ns-typeglob-internals"></a>
## A symbol-table entry written by hand: a string as a prototype, a scalar reference as a constant sub, the "fake" glob

Ruled not supported 2026-12-01 (the same rule).  In perl, what a symbol-table
entry HOLDS decides what the name MEANS:

    $::{oonk} = "pie";         prototype \&oonk    # perl: "pie" -- a string in the slot is a prototype
    $::{oonk} = \"Value";      oonk()              # perl: "Value" -- a scalar reference is a constant sub
    our $bar; $::{phake} = *bar;
    \$::{phake} == \*{"phake"}                     # perl: 1 -- a glob VALUE in the slot is the glob itself

PCL's symbol table is a view over CL symbols and a sub is a CL function, so a
slot holding a string or a reference is not a sub, and a glob value stored in
a slot is a copy.  Following perl would put a test of the slot's contents on
every sub lookup.  `use constant` itself is NOT affected (PCL's `constant`
defines real subs); what is listed is writing such entries by hand, the
identity of a stored glob value, and the printed name of the anonymous glob
behind `*STDOUT{IO}` (`*__ANON__::__ANONIO__`).  The ordinary uses of a glob's
slots work: `*STDOUT{IO}` as a handle, `*{$fh}{IO}`, `*x{SCALAR}`, `{PACKAGE}`,
`{NAME}`.  Rows: perl's own `t/op/gv.t` (159) and `t/uni/gv.t` (137), both of
which stop in their proxy-constant block.  Was the larger part of task #1664;
the rows of ELEVEN OTHER files that carry that number (88: a glob value in a
slot met in passing, `constant::_CAN_PCS`, `my Dog $spot`) are read by cause
in #5802's read of globs and filehandles, not listed here unread.

Example: ``BEGIN { $::{oonk} = "pie" } no strict; print prototype(\&oonk) // 'undef', "\n";`` -- first differing line: perl `pie`, PCL `undef`.

<a id="ns-glob-value-ops"></a>
## A typeglob VALUE called as code: the one spelling left (s547a, narrowed s555f)

A glob used where a code reference is wanted calls its CODE slot, and a glob
assignment's value is the glob: both are perl's since s555f (#7440, #7004;
`docs/ir-spec.md` 7.2 "A typeglob value as code").  What still differs:

    sub thing { $_[0] || 100 }
    *{"main::$name"}->(7)                # perl 7, PCL "*main::7" (silent, #7520)
    my $q = (*a = *b);  print $q         # perl *main::b, PCL *main::a
    &{"*main::thing"}(7)                 # perl 7, PCL dies (#7525)

The first is the compiler's (the call arrow binds before the `*`):
`&{*{"main::$name"}}(7)`, `"main::$name"->(7)`, `*thing->(7)` and `$glob->(7)`
work.  The second is the NAME an aliased glob shows; the value is the right
glob all the same.  Met in Data-LNPath's tests (CPAN-R); perl 5.40.3.

Example: ``no strict 'refs'; sub thing { $_[0] } my $n = "thing"; print *{"main::$n"}->(7), "\n";`` -- first differing line: perl `7`, PCL `*main::7`.

<a id="ns-local-rare-forms"></a>
## `local`: the rare forms that differ, listed by example

The ordinary uses of `local` agree with perl (the section above, and "What
already works" in the list).  What differs is nine rare forms, measured over
1,103 combinations of a target and a position (277 differ: 110 silently, 167
with an error), each shown with a small program and both outputs in
**[`local-known-differences.md`](local-known-differences.md)**:

- **a `local` used as a value** in three places: inside `@{[ ... ]}` (undone
  too late, silent); as the value of a glob, a `$,`-style variable, a hash or
  slice count, `%ENV` (wrong value, or refused); inside a `?:` whose result is
  used (refused);
- **three spellings of the target** PCL accepts nowhere, all refused loudly:
  `local ${h{k}}`, a nested parenthesis group, a symbolic array or hash
  inside a list;
- **three run-time details**, silent: an array element past the end, a hash
  slice inside a `local (...)` list, a bare `local $0;`.

Beside the nine, refused loudly (s553f, #6993): a compound assignment to a
`local` whose operand cannot be named twice -- `local $h{$i++} .= "x"`, `local
our $x += 1`.  `local $x OP= V` and `local $h{k} OP= V` are right.

**Rationale:** decided by the USER (2026-12-01) from that list.  None of the
nine was found in 8,910 CPAN and core-library files (one test helper and
perl's own tests apart), so they are written down instead of rebuilding `local`
on perl's one rule (the value of a `local` is its target, the restore belongs
to the enclosing block).  Two forms real code DOES write were found on the way
and were bugs, not listed here: #5796 (`local $SIG{INT} = local
$SIG{TERM} = ...`) and #5797 (`*STDOUT = $fh` did not redirect), both FIXED
by s544b.  A chain link whose own right side reads what it localizes (`local
$x = local $y = $y * 10`) is perl's since s552i (#5842, with #6706).

Tasks (rare, open): #5381 #5763 #5382 #5702 #5251 #5765 #5764 #5766.

Example: ``our $level = "outer"; { my @p = @{[ local $level = "inner" ]}; print "$level\n" }`` -- first differing line: perl `outer`, PCL `inner`.

---

<a id="ns-sort-scalar-context"></a>
## `sort` in SCALAR context

**Perl behaviour:** perlfunc: "In scalar context, the behaviour of `sort` is
undefined."  perl 5.40 answers undef: `my $n = sort @a` is undef, and
`(sort(keys %h) || 9)` is 9.

**PCL behaviour:** the sorted list's ARRAY reference (`ARRAY(0x..)`) where a
scalar is read, and the whole list as the left operand of `||` / `//` in list
context (`(sort(keys %h) || 9)` is the sorted keys).

**Rationale:** perl documents no value for it, and a program that works does
not ask a `sort` for a scalar (`scalar(@sorted)` or `scalar(@list)` is how the
count is spelled).  Met while closing #5757 (the left operand of `||` is ONE
scalar -- for every other list builtin it now is); rare, listed (s546a).

Example: ``my @a = (3,1,2); my $n = sort @a; print defined $n ? (ref $n || $n) : 'undef', "\n"; my %h=(b=>1,a=>1); my @r = (sort(keys %h) || 9); print "@r\n";`` -- first differing line: perl `undef`, PCL `ARRAY`.

---

<a id="ns-compile-form-names-sub-lexical"></a>
## A compile-time form in a SIGNATURE sub that names one of the sub's own lexicals

**Perl behaviour:** a `BEGIN` block, `use constant K => $lex` or `use lib $lex`
inside a sub body runs ONCE, while the body is compiled, and sees the sub's
`my` variables and parameters undefined (for a BEGIN perl warns `Variable
"$lex" will not stay shared`): `sub f ($x = 5) { my $lex = 3; use constant K
=> $lex; K }` makes `K` undef.

**PCL behaviour:** for a signature sub the old compiler writes (an empty,
defaulted or multi-line signature, `@_` read in its body, every signature
under `PCL_OPT=none`), such a form stays inside the sub's body and runs at
EACH CALL with the variables' current values (`K` is 3; the BEGIN prints at
every call).  A plain sub, and a form that names none of the sub's lexicals,
behave as perl (the form runs once, ahead of the sub).

**Rationale:** perl itself warns about the BEGIN case, and a working program
does not compute a constant or an `@INC` entry from a variable that cannot
have a value yet.  Hoisting such a form out of the sub's `let` would leave the
name unbound (a load-time Lisp condition), so it keeps the old placement.
Met while closing #6003 (s546a, the v1 seam); rare, listed.

Example: ``use feature 'signatures'; no warnings; sub f ($x = 5) { my $lex = 3; use constant K => $lex; K } print f() // 'undef', "\n"; sub g ($x = 5) { my $lex = $x; BEGIN { print "begin [", $lex // 'undef', "]\n" } 1 } g(); g(6);`` -- first differing line: perl `begin [undef]`, PCL `3`.

---

<a id="ns-empty-list-default-arg"></a>
## An explicitly EMPTY argument `(())` to an operator that defaults to `$_`

**Perl behaviour:** `length(())`, `uc(())`, and a call of a sub with a `_`
prototype written `f(())`, pass the empty list's SCALAR value -- undef -- as
the one argument: `length(())` is undef, `f(())` passes `(undef)`.

**PCL behaviour:** the empty list is read as NO argument, so the operator takes
its `$_` default: `length(())` is the length of `$_`, `f(())` passes `$_`.

**Rationale:** nobody writes an empty list where an operand is expected; the
spelling only arises from a generated or golfed program.  The builtin family
and the `_` prototype slot share the one defaulting mechanism
(`PExpr::add_implicit_default_param`), so they answer alike.  Met while
closing #260 (s546a); rare, listed.

Example: ``$_ = "abcd"; my $l = length(()); print $l // 'undef', "\n"; sub f(_) { defined $_[0] ? "[$_[0]]" : "undef" } print f(()), "\n"; print "[", uc(()), "]\n";`` -- first differing line: perl `undef`, PCL `4`.

---


<a id="ns-dollar-zero"></a>
## Assigning `$0` does not change the OS process name

**Perl behaviour:** writing `$0` sets both the value read back AND, best effort
on the platform, the name `ps` and `/proc/PID/cmdline` report — perl rewrites
the argv area the kernel exposes.

**PCL behaviour (s446i, task #512):** `$0` is an ordinary writable scalar: the
write is kept, `local $0` saves and restores it, it starts out as the script
`pl2cl` was given, and `$0 = "H"; print $0 LIST` reaches the handle named H.
What does NOT happen is the OS-level rename: `/proc/$$/cmdline` and `ps` keep
reporting the SBCL process, because SBCL exposes no way to rewrite the argv
area the kernel reads (`sb-ext:*posix-argv*` is a copy).

**Affected tests:** `perl-tests/magic.t` test 204 (`altering $0 is effective
(testing with /proc/)`) and the `ps` row beside it.  Test 204 **used to pass by
accident** — `$0` was not writable, so it still held the process name and the
comparison was one unchanged value against itself; making the write real made
it an honest failure, in exchange for tests 104/105/110 (`compare $0 to
UTF8-flagged` and friends), which now pass.  Net magic.t 150/39 → 152/37.

Example: ``$0 = "renamed"; print "$0\n"; open my $f, '<', "/proc/$$/cmdline"; my $c = <$f>; print $c =~ /^renamed/ ? "os renamed\n" : "os not renamed\n";`` -- first differing line: perl `os renamed`, PCL `os not renamed`.

---

<a id="ns-exec-argv0"></a>
## `exec { PROG } LIST` cannot set argv[0]; an emulated `exec` keeps a parent

**Perl behaviour:** the indirect-object form runs PROG with LIST as its WHOLE
argv, so LIST[0] is what the program sees as its own name:
`exec { "sh" } "myname", "-c", 'echo $0'` prints `myname`.  `exec` replaces
the process image, so the program keeps perl's PID.

**PCL behaviour (s501b, task #2082):** PROG runs with LIST[1..] as its
arguments (never through a shell), but argv[0] is always PROG — the probe
prints `sh`.  SBCL cannot replace its own image, so `exec` is EMULATED: the
program runs as a child of the PCL process, which closes every descriptor it
holds (so pipes see EOF exactly when the program lets go), waits, and exits
with the program's status.  The program's PID is therefore not `$$`.

**Rationale:** SBCL's `run-program` always passes the program name as argv[0]
and offers no override, and there is no `execve` in its image model.  Both
would need a small C spawn helper; a program that depends on either is rare
(argv[0] spoofing, `exec` to keep a PID for a supervisor).

**Affected tests:** none known in the gate or the sweep; review probe
`r501b-exec` rows for argv[0] (two rows).

Example: ``$| = 1; print "$$ " ? "x\n" : ""; my $p = $$; open my $f, '>', 'pid'; print $f $p; close $f; exec { "sh" } "myname", "-c", 'echo $0; test "$(cat pid)" = "$$" && echo samepid || echo otherpid';`` -- first differing line: perl `myname`, PCL `sh`.

---

<a id="ns-in-memory-std-handle"></a>
## An IN-MEMORY handle opened onto STDOUT/STDERR/STDIN

**Perl behaviour (probed 5.40.3):** `open(STDOUT, '>', \my $buf)` **FAILS** —
it returns undef with `$!` set to `Bad file descriptor`.  PerlIO's `:scalar`
layer has no file descriptor, and perl will not attach it to a standard handle.

**PCL behaviour (s448n, task #535):** the open SUCCEEDS and the capture works:
`print` with no filehandle, `print STDOUT` and `warn` (for STDERR) all land in
the scalar, and a later `open(STDOUT, '>&', $saved)` restores.  This is PCL
being MORE permissive than perl, not less, and it was already true before #535
made the default `print` follow — what #535 added is that the two spellings now
agree.

**The one thing PCL does not do:** perl's `open` on an already-open handle
closes it first, so on the (hypothetical) perl where this worked, descriptor 1
would be released.  PCL leaves descriptor 1 open, because closing it out from
under the image is a worse failure than a forked child seeing the old stdout.
`fileno(STDOUT)` therefore still answers 1 while the in-memory handle is
installed, where perl would answer -1.

**Why this is not a fix target:** perl-compatible code cannot reach the state
at all (perl refuses the open), so no perl program depends on either answer.
Capturing STDOUT portably is done with a dup and a temp file, which PCL matches
exactly — that is what `Pl/t/std-handle-open-01.t` rows 1 and 5 assert.

Example: ``open(my $s, '>&', \*STDOUT); my $buf = ''; my $ok = open(STDOUT, '>', \$buf); print $s $ok ? "opened\n" : "failed: $!\n";`` -- first differing line: perl `failed: Bad file descriptor`, PCL `opened`.

---

<a id="ns-use-open-computed"></a>
## `use open` with a COMPUTED layer list

**Perl:** the `open` pragma's `import` runs at compile time with whatever its
argument list evaluates to, so `use open ($layers)` is legal and takes effect.

**PCL (tasks #1115, #1222):** the pragma's layers are read STATICALLY out of the
source, which is what lets the compiler attach them to each `open`/`readpipe`
site inside the pragma's lexical extent (`docs/ir-spec.md` §7.7).  A list element
that is not a literal — a variable, a call, an interpolated string — cannot be
read that way, so PCL ANNOUNCES it and the pragma has no effect on that scope:

    PCL: use open: a computed layer list is not read at compile time —
    the pragma has no effect on this scope

The measured population needs none of it: all 71 `use open` statements in perl's
own `t/`, in `perl-tests/`, in `lib/` and on the CPAN board spell the list with
`qw()`, quoted strings or fat commas.

**What IS supported, and was not before #1222:** the pragma is LEXICAL.  A
`use open` inside a block, a sub or a module affects only the opens in that
scope; an inner pragma overrides only the directions it names; a module's own
pragma does not reach its caller.  `:std` stays a runtime effect applied once,
where the pragma sits, as perl applies it.

**`no open` is a NO-OP — and that is perl's answer, not a divergence:** perl's
`open.pm` defines `import` and no `unimport`, so `use open qw(:utf8); no open;`
still decodes, and `no open ':utf8'` is a fatal *Attempt to call undefined
unimport method* (probed 5.40.3).

Example: ``our $l; BEGIN { $l = ':utf8'; open my $o, '>:raw', 'u.txt'; print $o "\xC3\xA9\n"; close $o } use open IN => $l; open my $f, '<', 'u.txt'; my $x = <$f>; chomp $x; print length($x), "\n";`` -- first differing line: perl `1`, PCL `2`.

---

<a id="ns-use-list-barewords"></a>
## A bareword in a `use` line's OWN import list that the line imports is called there (s552a, listed)

**Perl behaviour:** `use M LIST` is `BEGIN { require M; M->import(LIST) }`,
and perl compiles the whole statement before it runs: a name the line
imports is not yet a sub inside its own list, so without `use strict` a
bareword there is a STRING:

    use POSIX floor, ceil;          # imports "floor" and "ceil"
    print floor(2.5), " ", ceil(2.5), "\n";   # 2 3

**PCL behaviour:** the static reading puts a module's imports in force AT
the `use` statement (`Pl::Parser::use_reg_site`), so `floor, ceil` in the
line's own list are calls of the subs being imported, run at BEGIN:
"Undefined subroutine &main::floor called".  The answers of
`--ask-perl-about-imports` are in force BELOW the line
(`use_reg_site_below`), as perl's are: `use Class::Constant ZERO, ONE, TWO;`
is read as perl reads it with the flag, and without it too (the static
reading does not know the names that import makes).  Write the list quoted,
`use POSIX qw(floor ceil);`, as `use strict` requires anyway.

**Rationale:** listed by the census rule (rare: a bareword import list only
compiles without `use strict`; found beside s552a's fix of the same order
for the flag's answers).  Moving the static imports below the line is ONE
switch (`use_reg_site` to `use_reg_site_below` at the `use` handlers) but
changes the default emission (a generation bump), which s552a was not to do.

Example: ``use POSIX floor, ceil; print floor(2.5), " ", ceil(2.5), "\n";`` -- first differing line: perl `2 3`, PCL nothing more (exit 255).

<a id="ns-computed-constant-names"></a>
## A `use constant` whose NAMES are computed: the bareword in five positions (s548d, listed)

**Perl behaviour:** `use constant LIST` runs `constant->import` at compile
time with the evaluated list, so a name built from data -- `use constant
\%c` of a hash filled in a `BEGIN` block, `use constant { reverse %h }` --
is a declared nullary sub for the rest of the file, and its bareword parses
as a term everywhere:

    my %c; BEGIN { %c = (KA => 6, KB => 2) } use constant \%c;
    print KA;  print KA + 1;   # 6  7    -- a term, not a filehandle
    my $x = KA - 1;            # 5       -- binary minus
    my $y = KA -1;             # 5
    my $n = -KA;               # -6

**PCL behaviour:** the list is evaluated at the `use`, in `BEGIN`, through the
shipped `constant` module's `import` (task #6147: it used to be dropped
without a word), so the constants EXIST and every call form works --
`KA()`, `&KA`, `__PACKAGE__->KA`, `main::KA()`, `main->can('KA')`,
`defined &KA` in a later `BEGIN` -- and so does the bareword in every other
position probed (an operand of `/ * x . % < ==`, a condition, `?:`, a list
or array reference, a subscript `$a[KA]` / `$h{+KA}`, `sort`, a sub body).
The parse cannot know a name it never sees, so the bareword differs in five
positions: `print KA;` and `print KA + 1` read `KA` as a FILEHANDLE (nothing
is printed), `KA - 1` and `KA -1` read `KA(-1)` (6), and `-KA` is the string
`"-KA"`.  The names ARE known -- and all five positions agree with perl --
when the list spells them: a hash literal `{ A => 1 }` or `+{ A => 1 }`,
`(NAME => VALUE)` with a computed value, and the keys of `{ map { ($_ =>
...) } qw(A B) }` (`Pl::Parser::use_constant_read`, the one reading of the
statement); a spelled name may carry a package part, `"rua::rua" => 2` or
`"toru'toru" => 3`, and defines that package's constant, as perl's.  Write
`KA()` where the name is built from data.  `--ask-perl-about-imports`
(s552a, #ns-begin-installed-parse) does NOT read these: the `use constant`
line is the program's own and `constant` is resolved statically, so it is
never asked; it reads a MODULE's generated constants that a `use` line
imports (Data::Float's).

A literal `use constant` is folded by the compiler and never loads
`constant.pm`, so `$INC{'constant.pm'}` is not set by it (perl sets it); a
computed list loads the module and sets it.

**Rationale:** what a list built from data names is a run-time fact the
static parse cannot read (`docs/static-parse-limits-review-s512.md`); listed
by the census rule (rare: the five positions beside a name built in `BEGIN`;
the CPAN-R sample's one computed list, ZMQ-Constants, is the module that
defines its constants, and its tests import them by name).  Probe: 21
positions of `use constant \%c` (perl 5.40.3 against s548d): 16 agree.

Example: ``my %c; BEGIN { %c = (KA => 6) } use constant \%c; print KA -1; print "\n";`` -- first differing line: perl `5`, PCL nothing more.

<a id="ns-bareword-run-time-sub"></a>
## A no-strict bareword that names a sub only at RUN time, or one an import makes invisibly (s550a, listed)

**Perl behaviour:** without `strict subs` a bareword is a call when a sub of
that name exists WHEN THE WORD IS COMPILED, else its own string:

    require "./helpers.pl";          # defines is_mini() at RUN time
    print "skipped\n" if is_mini;    # "skipped" -- compiled before the sub existed: the string
    use Cc FOO, Wq;                  # Wq installed through a glob in BEGIN: CALLED

**PCL behaviour:** a word nothing in the compiled source can place (no sub
declared above it, no import the export scan reads, no constant) asks the
IMAGE at run time (`p-bareword-value`, s550a #6148: it used to die "Undefined
subroutine" for an ALL-CAPS word or one with no operator before it), so the
first line CALLS `is_mini` (a sub that exists by the time the line runs) and
prints nothing.  Since s552c (#6695) a word in ANY value position asks -- a
list element, an operator's operand, a call argument -- so `Wq` above is
called as perl calls it, and so is a sub an import installs at BEGIN through
a computed glob (`has x => (isa => Bool)`, Mojo's `$min - steady_time`).  A
glob the UNIT ITSELF assigns in a statement that runs at run time -- a
`*NAME = …` / `*{"PKG::NAME"} = …` / `*{"${pkg}::NAME"} = …` outside every
BEGIN block and sub body, inside an `if`, a loop or a bare block included --
keeps perl's string in those positions (`*rt = sub { ... }; my @l = (1,
rt);` gives `"rt"`).  The other side of the same question: a sub installed
at RUN time ABOVE the line that the unit does not spell as such a statement
(a computed NAME `*{"main::$n"} = sub { ... }` -- #6595: the base gave the
string there, s552c's member 6 calls it -- an install inside a sub the
program calls at run time, another unit's run-time code) is called where
perl, which compiled the line before the glob was assigned, gives the
string; the lone value `my $y = rt;` (#6148's site) is called even when the
unit assigns the glob itself; and a name an import installs invisibly at
BEGIN that the unit ALSO assigns at run time (`*inv = \&other;`) stays the
string where perl calls it.  The ordinary cases
agree: a sub declared above, a `use` whose exports are readable, a constant,
a word no sub ever names (`use Class::Constant ZERO, ONE;`, `my @x = (FOO,
BAR)`, `my $y = Foo;`, `print "x=", nosuch;`).  The same question in a
FILEHANDLE slot (listed s550e, rare): with
`sub FH { ... }` defined, perl compiles `open(FH, "<", $f)` as a CALL of `FH` (the handle is the
name the sub returns) and a later `<FH>` reads nothing; PCL opens the bareword handle `FH`.

**Rationale:** what exists at the moment a word is compiled is a run-time fact
of perl's single pass that a whole-unit parse cannot replay
(`docs/static-parse-limits-review-s512.md`); listed by the census rule (rare:
a sub defined by a run-time `require` of a file named as a bareword, or
installed through a glob at run time above a no-strict line that names it).
Probes: `scratch` of s550a, `m2/k01.pl` and `m2/d02.pl`; s552c's
`p/m6/brk1.pl` (32 positions; row 28, the run-time glob, agrees since the
unit's own run-time assignment keeps the string) and `p/m6/gate/r91b.pl`,
`t1.pl` .. `t4.pl` (perl 5.40.3).

Example: ``BEGIN { open my $f, '>', 'h.pl'; print $f "sub is_mini { 0 } 1;"; close $f } require "./h.pl"; print is_mini ? "true\n" : "false\n";`` -- first differing line: perl `true`, PCL `false`.

<a id="ns-version-vstring-literal"></a>
## `version->new` of a v-string LITERAL keeps no original text (s550a, listed)

**Perl behaviour:** a v-string literal remembers the text it was written as,
and the version object stringifies to it: `version->new(v1.02.3)` prints
`v1.02.3` (its `normal` is `v1.2.3`).

**PCL behaviour:** the shipped `lib/version.pm` rebuilds the text from the
ordinals (`sprintf "v%vd"`), so it prints `v1.2.3`.  A QUOTED version
(`version->new("v1.02.3")`, `qv("1.02.3")`), `declare` and every comparison
agree.

**Rationale:** listed by the census rule (rare: a leading zero inside an
unquoted v-string literal handed to `version`).  Probe: `scratch` of s550a,
`m1/q1.pl`.

Example: ``use version; print version->new(v1.02.3), " ", version->new(v1.02.3)->normal, " ", version->new("v1.02.3"), "\n";`` -- first differing line: perl `v1.02.3 v1.2.3 v1.02.3`, PCL `v1.2.3 v1.2.3 v1.02.3`.

---

<a id="ns-use-list-before-load"></a>
## A `use` line's LIST is evaluated before the module is loaded (s556g, listed)

**Perl behaviour:** `use M LIST` is `BEGIN { require M; M->import(LIST) }`: M's
body runs first, then LIST is evaluated.

**PCL behaviour:** LIST is an argument of the one call that loads and imports,
so it is evaluated first.  A `use` line inside LIST runs in its right place.

**Rationale:** listed (rare): seen only when LIST has a side effect M's body can
observe, or calls into M itself (`use M M::defaults()`).

Example: ``BEGIN { open my $f, ">", "Mnsl.pm" or die; print $f 'package Mnsl; print "loaded\n"; sub import {} 1;'; close $f } use lib "."; use Mnsl do { print "arg\n"; 5 }; unlink "Mnsl.pm";`` -- first differing line: perl `loaded`, PCL `arg` (perl prints `loaded` then `arg`, PCL `arg` then `loaded`).

---

<a id="ns-version-core-inc"></a>
## `version`'s methods without `use version`: `%INC` has no `version.pm` (s552h, listed)

**Perl behaviour:** perl's INTERPRETER defines `version::new`, `parse`, `qv`,
`declare`, `stringify`, `numify`, `normal`, `vcmp`, `is_alpha`, `is_qv` (and
`_VERSION`, `boolean`, `noop`) at start-up, in C (universal.c, vxs.inc), so
`version->new("1.2")` works in a program that never loaded `version.pm`, and
`$INC{"version.pm"}` stays unset until something does.

**PCL behaviour:** the same methods exist from the start, as self-loading
stubs (`cl/pcl-runtime.lisp`, "SUBS PERL'S INTERPRETER DEFINES AT START-UP",
over `%pcl-def-ext-stub`): the FIRST call of one requires the shipped
`lib/version.pm` and then runs its sub.  So the answers are perl's, and the
one visible difference is that after that first call `$INC{"version.pm"}` is
set (perl: unset until a `use version` / `require version`).  `_VERSION`,
`boolean` and `noop` are absent (the shim does not define them).

**Rationale:** listed by the census rule (rare: a program that calls a
`version` method without loading `version` AND then reads `%INC` for it).
The alternative -- the shim's subs compiled into the core -- costs every
program's start-up for a difference no program on the samples observes.
Probe: s552h `scratch/s552h/p/vinc.pl`; task #6485, #6840 (the rest of the
start-up sub table).

Example: ``print version->new("1.2") > version->new("1.1") ? "gt\n" : "le\n"; print exists $INC{"version.pm"} ? "inc set\n" : "inc unset\n"; for (qw(_VERSION boolean noop vcmp is_qv)) { print "$_ ", version->can($_) ? "can" : "cannot", "\n" }`` -- first differing line: perl `inc unset`, PCL `inc set`.

---

<a id="ns-perlio-layers"></a>
## PerlIO layer stacks and `PerlIO::get_layers`

**Perl:** a handle carries a STACK of layers (`:unix:perlio:encoding(UTF-8)`),
`binmode` pushes and `:raw`/`:pop` pop, and `PerlIO::get_layers($fh)` reports
the stack.

**PCL (task #1115):** a handle carries ONE character discipline — the external
format of the CL stream behind it — computed from the layers left to right, with
the last one that names a discipline winning.  That is enough for every layer
spelling that decides bytes-vs-characters (`:raw`, `:bytes`, `:utf8`,
`:encoding(NAME)`, and the `use open` defaults), and it is what makes
`length`/`tell`/`-s`/`read`/`getc` agree with perl.  What it does not model:

* `:crlf` line-ending translation.  (The old reading "a no-op on Unix" is
  WRONG for an EXPLICIT `:crlf`: probed perl 5.40.3 on Linux, `binmode($fh,
  ":crlf"); print $fh "x\n"` writes `78 0d 0a`; PCL writes `78 0a`.  It is a no-op only as perl's
  Unix DEFAULT stack.  Task #2853, s510b.);
* `binmode` on a PARTLY-READ handle whose descriptor cannot SEEK (a pipe, a
  socket, a terminal): perl re-decodes its buffered read-ahead under the new
  layer; PCL re-reads a seekable handle from its logical position (the same
  answer) but on a pipe the read-ahead is LOST — probed s510b:
  `open(my $p, "-|", "printf 'a\\n\\303\\251\\n'"); <$p>; binmode($p, ":utf8");
  <$p>` is `"\x{e9}\n"` in perl and undef in PCL (before s510b too).  Task
  #2852;
* stacking as HISTORY — `binmode(, ':raw')` after `:encoding(UTF-8)` gives
  bytes, which is perl's answer, but there is no stack to pop TO;
* `PerlIO::get_layers` reports the layers PCL APPLIES (s521b, task #3326;
  ir-spec §7.7) in the SPELLING binmode / an open suffix applied them (s521e,
  #3515: `encoding(utf-8-strict) utf8`, `encoding(iso-8859-1) utf8`, as
  perl), so it differs from perl only where the stack does: `crlf` is never
  listed (not applied, above); a repeated push (`:utf8:perlio`) is not a second
  entry; `details => 1` dies (rule 12);
* `binmode FH, ':pop'` of a BASE layer (`perlio`, then `unix`) changes the
  LIST only: perl's handle becomes unbuffered (and, with `unix` gone,
  unusable); PCL's keeps its buffering and keeps working;
* an IN-MEMORY handle (`\$buf`) takes the same layers (s550b, #6240), with the
  same two gaps (`:crlf` not applied) and two of its own: perl's `:encoding()`
  layer BUFFERS output until close / flush, so the scalar read while such a
  handle is open does not hold the text yet, where PCL writes at once; and a
  malformed sequence read through `:utf8` is one character per bad octet in
  PCL, a malformed string in perl;
* an `:encoding(NAME)` SBCL has no codec for DIES naming the encoding (rule 12)
  rather than decoding as something else.  Measured over perl's `t/`,
  `perl-tests/`, `lib/` and the CPAN board, the only such name is `cp1047`
  (EBCDIC), in a file that skips on an ASCII platform.

Example: ``open my $f, '>', 'c.txt'; binmode $f, ':crlf'; print $f "x\n"; close $f; print -s 'c.txt', "\n";`` -- first differing line: perl `3`, PCL `2`.

---

<a id="ns-defer"></a>
## `defer { … }` blocks  [DEFERRED — implementable, not rejected]

**Perl behaviour:** Perl 5.36 added `defer BLOCK` (`use feature 'defer'`): the
block runs when control leaves the enclosing block, in reverse order of
declaration, however it leaves — fall-through, `return`, `last`, or `die`.

**PCL behaviour:** Not implemented.  Since s415 (task #371) a `defer` block
**refuses** rather than dropping the statement (which would silently skip the
cleanup the program depends on), and since s466 (task #1037) that refusal is
[STATEMENT-level](#the-shape-of-a-ruled-refusal-ruled-s465-by-the-user-task-1037)
— the file transpiles and only the `defer` statement dies, when reached:

```
PCL: defer blocks are not supported, at FILE line N
```

Since s527f the refused statement is the `defer BLOCK` alone: PCL's PPI builds
it as a compound statement under the feature (`docs/ppi-upstream-bugs.md`
§52), where it used to join the NEXT statement into the refused one (and a
`defer` ending its block lowered as a call to a sub named `defer`).

**Why deferred, not rejected:** the semantics are `unwind-protect` over the
enclosing block's lowering, which PCL already emits for other unwinding
(`p-try`'s `finally`, `local` restoration), so the work is a `Pl/Parser2.pm`
lowering arm plus a runtime macro — the same shape `try`/`catch` took in s405.
It is scheduled with Option B phase 2's Track C, not before, because no CPAN
code targets it yet.

**Affected tests:** `t/op/defer.t` (13 statements) — registered as an expected
divergence.

Example: ``use feature 'defer'; no warnings; print "a\n"; eval { { defer { print "deferred\n" } print "body\n"; } 1 } or print "died: $@"; print "end\n";`` -- first differing line: perl `body`, PCL `died: PCL: defer blocks are not supported, at x.pl line 1`.

---

<a id="ns-hex-float"></a>
## Hex floating-point literals (`0x1.8p+1`)

**NOT a limitation any more (audit s555n).**  Hex floating-point literals work;
what differs is the rounding of a mantissa that does not fit a double (the rows
of `t/op/hexfp.t` keyed here).  The text below is history.

**Perl behaviour:** Perl 5.22+ accepts C99-style hex float literals:
`0x1.8p+1` means `1.5 * 2^1 = 3.0`.

**PCL behaviour:** PPI does not tokenize hex floats as a single literal;
the source reaches PCL in a broken form.

**Rationale:** Hex floats are a niche syntax used almost exclusively in
low-level numerical code that also depends on XS.  Not worth a custom PPI
workaround.

**Affected tests:** `perl-tests/hexfp.t` — entire file skipped (PPI parse
error).

---

<a id="ns-xs"></a>
## DynaLoader / XS binary extensions

**Perl behaviour:** `DynaLoader` loads compiled `.so`/`.dll` extension
modules at runtime.  Most POSIX, POSIX-adjacent, and performance-sensitive
CPAN modules use XS.

**PCL behaviour:** PCL can only load pure-Perl modules.  Any `require` or
`use` that ultimately calls `DynaLoader::bootstrap` fails or is silently
skipped by the stub.

**Rationale:** XS bridge support is a designed future phase (see
`docs/xs-shim-design.md` — source-recompile against `libperlshim` shim
headers; `docs/history/XS_BRIDGE_DESIGN.md` is the superseded sketch).  Until the bridge
ships, an XS module works only where `lib/` has a shim for it (POSIX has one).

Note (session 223c): individual XS *functions* can be bridged directly via
`sb-alien` when there is a stable libc entry point.  `crypt()` is now
implemented (`p-crypt` → system `crypt(3)` in `libcrypt.so.1`), so it is no
longer in this not-supported bucket.

**Affected tests:** `perl-tests/chdir.t` (uses POSIX).

Example: ``print eval { require Compress::Raw::Bzip2; 1 } ? "loaded\n" : "died: $@";`` -- first differing line: perl `loaded`, PCL `died: Can't locate Compress/Raw/Bzip2.pm in @INC (the module is XS and has no...`.

---

<a id="ns-begin-installed-parse"></a>
## A sub or prototype that only BEGIN-time code installs does not change the FILE's parse (the detector reports it)

**Perl behaviour:** perl parses a statement only after the one before it has
RUN, so a sub or a prototype that a BEGIN block installs by running code --
`*{$name} = COND ? sub ($) {…} : sub ($$) {…}` (brian d foy), `BEGIN { eval
"sub zany ();" }` (merlyn), `Scalar::Util::set_prototype(\&f, '$$')`, `BEGIN {
my $m = "Time::HiRes"; eval "use $m qw(stat utime)" }` (#3200), a constant a
module GENERATES through a helper and exports by name (Data::Float's
`*{__PACKAGE__."::".$name} = sub () { $value }`), a module found only through
a `use lib` path the compiler cannot compute (`use lib where()`; what it can:
ir-spec 9.0e) -- governs every LATER statement: `do_it 'a', 'b'` passes one
argument under `($)`, `Y + 1` is `Y() + 1` under `()`.

**What PCL reads statically (so it is NOT this entry):** a LITERAL `use` in an
eval text in a BEGIN body -- `BEGIN { eval q{ use M LIST } }` since s515a
(#3184), and since s551a also beside other statements, as the first operand
of `or` / `||`, an assignment's value or an `if` / `unless` condition, one or
more `use` lines, a true `1` at the end (needed where the eval's value is
read: `eval "use M" or <fallback>` stays unread, perl runs the fallback too);
and a glob assigned code in a BEGIN body with a literal name, `*NAME` /
`*PKG::NAME` and since s551a `*{"PKG::NAME"}` / `*{'NAME'}` (#4793).  Since
s551a a `use constant` in such an eval text declares its names (`BEGIN { eval
"use constant PI4 => 4; 1" }  PI4 + 1` is 5), and a glob alias and a named
`sub NAME` of the same file are read in SOURCE ORDER: the later of the two
decides a call below both (ir-spec 5.2).

**PCL behaviour:** the whole unit is parsed before anything runs, so such a
name keeps the parse the TEXT gives it (an unknown word, a plain list call, the
built-in).  A computed `()` constant used as a TERM -- `if (_IS_VMS)`, `X |
Y`, `print Y, "\n"` -- is harmless (no argument either way); one the parse
GIVES arguments (`Y + 1` read as `Y(+1)`), a `($)` sub called with a list, and
a displaced built-in are not.  A STRING EVAL compiled after the install does
see it (task #2870, ir-spec §9.1 piece 4).

**The detector (task #2610) -- a FLAG (USER ruling, DECIDED ## s513); ON
(`announce`) by default -- from s514d, and again since s516a after an OFF
interval (USER ruling 2026-10-11, s515) that lasted until #3184 and #3206 /
#2879 closed.**  What follows describes `announce`.  Every program and module unit carries a table of
how it read each bareword call name; a sub installed during a unit's compile
phase that contradicts the reading of a call site BELOW the install is
reported ONCE per site per process on stderr --
`PCL: FILE line N: 'NAME' was parsed as <how> but code that ran at line L
installed a sub with prototype (P); set PCL_DETECT=die to stop here` -- and the
run continues.  `PCL_DETECT=die` dies there instead (perl-shaped, trappable),
`PCL_DETECT=off` silences it, `PCL_DETECT=log` (or `PCL_DETECT_LOG=FILE`
alone) keeps the s513d measurement line in a file.  The contract is ir-spec
§9.3c.  **Announced since s551a (#4793):** a `()` sub installed where the
compiler read an unknown word and GAVE it arguments -- the line ends `(the
parse gave that call arguments; perl reads it without)`; the program still
runs the wrong parse (`Y + 1` prints 7 where perl prints 8), but no longer
silently.  **Never announced (known harmless):** a nullary `()` constant
installed where the compiler read an unknown bareword TERM (File::Path's
`_IS_VMS`, Sub::Quote's `_CAN_TRACK_*`: no argument either way), and a call
parsed against the unit's own definition's prototype that the runtime
registry lost (a registry gap, #2961's family).  The measurements per
population are in `docs/detector-measurement-s513d.md` §3 (s513d), §6
(s514d, production mode) and §12 (s551a).

**Still silent (rare, listed; each a task labelled silent wrong, rare):**
(1) an ALL-CAPS word given arguments in print's HANDLE slot is read as a
filehandle and prints nothing -- a computed `()` constant (`BEGIN { my $n =
"Y"; *{"main::$n"} = sub () { 7 } } print Y + 1, "\n";`: perl 8) and, the
same mechanism, a sub the compiler KNOWS (`sub T { "t(@_)" } print T + 1,
"\n";`: perl `t(1 \n)`; `sub ZZ ($) { $_[0] * 2 } print ZZ 4, 5;`: perl 85);
the print slot asks only whether a declared name is a `()` TERM (#6500);
(2) READ since s552c (#6695): under `no strict` a LOWERCASE unknown word
used as a term before a comma asks the image like every value-position
bareword, so `use My::Gen qw(abc defgh); print defgh, "\n";` (an `import`
that installs `*{"${caller}::$n"} = sub () { length $n }`) prints 5 as perl
does (#6501's shape; `abc + 0` is still the announced `abc(+0)`); (3) a call
BETWEEN a BEGIN-time `()` alias and a later named definition of the same name
-- `BEGIN { *V = sub () { 5 } } my @a = (V + 1, "x"); sub V { "v(@_)" }` --
is parsed as perl parses it (the term), but perl INLINED the constant at that
call and PCL calls the sub, redefined by then: `1 x`, perl `6 x` (#6502).
(4) a unary minus on such a word -- `BEGIN { my $n = "Num"; *{"main::$n"} =
sub () { 40 } } my $x = -Num;` -- is the string `"-Num"` even under `use
strict` (PPI's one-token `-WORD`; the compiler's `-WORD` rule asks no image),
where perl gives -40 (#6698).
**Read since s551e (#6503):** a literal eval text of `sub NAME (PROTO) {...}`
definitions in a BEGIN body declares them (`BEGIN { eval "sub HAS () { 1 }" }
my $h = HAS + 1;` is 2; ir-spec 9.3c).  **Announced, not read (rare,
listed):** such a text whose sub NAME is interpolated (`eval "sub $n () { 8
}"`); two arms of an `if` / `else` that define one name with DIFFERENT
prototypes (the parse takes the later arm's, perl the arm that ran:
`BEGIN { if (time > 0) { eval "sub arm () { 1 }" } else { eval 'sub arm ($) {
0 }' } } my @a = (arm + 1, "x");` gives `1 x` and the detector's line, perl `2
x`); a text that also holds a `package` line or other code; a guarded text of
`use` lines (`eval "use constant GC => 3" unless defined &GC`).
**Announced falsely (rare, listed):** an import that a LATER BEGIN-time
definition replaces (`BEGIN { eval "use M qw(f)" or eval 'sub f {...}' }`,
perl's "Prototype mismatch") is announced against the import although the
parse matches the final sub.
**Read where perl does not (rare, listed, no task: the s545 rule):** a
FILE-SCOPE `*K = sub () { 5 }` runs at run time, but PCL reads it as declaring
the `()` term for the code below it when nothing else declares K (an arity
hint; it never displaces an earlier fact, s551a): under `no strict`, `*K = sub
() { 5 }; my $x = K + 1;` gives 6, perl compiled K before the assignment ran,
as the string, and gives 1.  Under `use strict` perl refuses the bareword, so
only no-strict code meets it.

**What `--ask-perl-about-imports` resolves (s552a, task #2610; OPT-IN).**
`pcl --ask-perl-about-imports` (`PCL_ASK_PERL_ABOUT_IMPORTS=1`, or
`=Module::A,Module::B`) asks a child of the host perl, for each `use` line the
static reading leaves unresolved (`Pl::Parser::use_unresolved_reason`: the
module's file not found, the module's own package defines `import`, or a
name / `:tag` the line imports that the module's source does not show), what
the line imports, and parses with that answer (`Pl/AskPerl.pm`; docs/caching.md
3a).  It RESOLVES: a constant a module GENERATES and exports by name
(Data::Float), a sub a module's own `import` installs (List::Gen's `use
List::Gen::Lazy '*'`, a `(&@)` sub's block form), a module the static reading
does not find but perl does.  It does NOT resolve: the program's OWN BEGIN
blocks (brian d foy's glob, merlyn's eval -- they are not `use` lines); a
`use` whose import is computed at run time (`use autouse 'Carp' => qw(carp
croak)` installs stubs perl replaces at the first call: S4 of
docs/static-parse-limits-review-s512.md); a module the host perl cannot load
(it is absent, dies at load, or takes longer than 10 s: the static reading
stands and ONE stderr line names the line and why); a module found only
through a `use lib` path the compiler cannot compute (the child is given the
readable ones above the line: ir-spec 9.0e); a `use M;` whose
`@EXPORT` the module builds at load time, and a name the module's source
DEFINES that BEGIN-time code in the module then redefines (no gap the static
reading can see in the first, a record of the name in the second: the line is
resolved and never asked; the detector still announces such a mis-parse,
which is why its clause says the flag MAY read the import);
a `use` in a RUN-TIME eval text when the module is found only through the
program's run-time `@INC` (the eval's transpile does not see that list, so
perl cannot find the module either; a module on the program's `-I` /
`PERL5LIB` / perl's own directories is answered as for a file, and the
failure line of an eval's transpile is not shown).  **WITHOUT THE SETTING
NOTHING IS EXECUTED:** the transpiler runs no code of the program or its
modules while it compiles (the owner's guarantee, `Pl/t/detect-01.t`).
When the detector announces a mis-parsed call of an IMPORTED sub (compiled
in another package) in a unit compiled without the setting, the line ends
`(imported from PKG: pcl --ask-perl-about-imports may read that import as
perl does)`, in every mode.

**Affected tests:** none in the gate or the sweep beyond the detector's own
guard (`Pl/t/detect-01.t`); an announcement is a stderr line, so no
stdout-compared row moves.

Example: ``BEGIN { no strict 'refs'; my $n = "do_it"; *{"main::$n"} = sub ($) { "one(@_)" } } my @r = (do_it 'a', 'b'); print "@r\n";`` -- first differing line: perl `one(a) b`, PCL `one(a b)`.

<a id="ns-source-filters"></a>
## Source filters (`Filter::Util::Call`, `Filter::Simple`, `use Switch`, …)

**Perl behaviour:** A source filter is code installed by a module's `import`
(via `filter_add` from `Filter::Util::Call`, or the `Filter::Simple` sugar on
top of it) that intercepts and rewrites the *source text* of the file being
compiled, from the line after the `use` to end-of-file (or until
`filter_del`).  The filter hooks perl's parser reader: as the interpreter
reads each source line, the filter gets to transform it before compilation.
Classic users: `Switch` (removed from core in 5.14), `Filter::cpp`,
obfuscators/decryptors, and legacy syntax-extension modules.

**PCL behaviour:** Not supported.  A filter module's `import` runs, but
`filter_add` does not exist (Filter::Util::Call is XS), and there is no
parser reader to hook: PCL parses the whole file with PPI at transpile time.
Code that relies on a filter rewriting subsequent source will be transpiled
from the *unfiltered* text and misbehave or fail to parse.

**Could it be done?**  Two distinct routes, one dead and one live:

- **At runtime — no, and the planned XS bridge does not change that.**
  `Filter::Util::Call`'s XS talks to perl parser internals (the
  `PL_parser`/`PL_rsfp_filters` filter stack), which are exactly the
  internals `docs/xs-shim-design.md` classifies as Tier X (§8.6): the shim
  exposes the documented value API, not the parser, and PCL's "parser" is
  PPI in a separate process — there is nothing at runtime for a filter to
  hook.

- **At transpile time — yes, faithfully, if ever needed.**  Source filters
  run at *compile* time in perl too, so applying the filter to the remaining
  source text during transpilation and then transpiling the result is
  semantically correct.  The transpiler runs under real perl, so the
  mechanism is: on `use Foo ARGS` where `Foo` installs a filter, have the
  system perl execute the real filter over the rest of the file (build a
  temp program of `use Foo ARGS;` + remaining text and capture the
  post-filter source via a `filter_read` loop — the `Filter::ExtractSource`
  technique), splice the filtered text back, and continue the normal PPI
  parse.  Caveats: the filter module itself runs under the *system* perl
  (it must be installed there, and its XS runs natively — which is fine,
  that is where it ran for real perl too); filters that consult program
  compile-time state beyond their import arguments (variables set by
  earlier `BEGIN` blocks of the *user* program) would not see it; and
  detecting "is `Foo` a filter module?" requires actually running its
  import under real perl, so it would be driven by a known-filter-modules
  list rather than general detection.

**Rationale for not implementing now:** source filters are rare, fragile,
and actively discouraged in modern Perl (`Switch` was expelled from core;
`Filter::Simple`'s own docs warn against filters; the ecosystem moved to
keyword plugins, which are a different, also-unsupported mechanism).  No
CPAN module in PCL's scope uses one.  The transpile-time route above is
recorded so that if a real module ever needs it, the feasible design is
already on file — revisit then, not before.

**Affected tests:** `perl-tests/closure.t` — the `[perl #114888]` block
(a perl-internals pad-name regression test that builds a filter inside
`fresh_perl_is`; it is skipped territory anyway since `fresh_perl_*` spawns
a separate perl binary).  No other test or in-scope module uses a filter.

Example: ``print eval { require Filter::Util::Call; 1 } ? "loaded\n" : "died: $@";`` -- first differing line: perl `loaded`, PCL `died: Can't locate Filter/Util/Call.pm in @INC (the module is XS and has no P...`.

---

<a id="ns-fork"></a>
## `fork` — SUPPORTED (with two narrow caveats), not a general gap

`fork` **is implemented** via `sb-posix:fork` (`p-fork` in
`cl/pcl-runtime.lisp`), together with `wait`, `waitpid` (sets `$?`), `getppid`,
`kill SIGNAL, LIST` (numeric or named signals), and `exec LIST`.  The parent
gets the child PID, the child gets `0`, both continue running the program, and
`$Config{d_fork}` reports true.  The classic patterns work and match perl:

- `fork; exec PROG` (spawn a program in the child) — verified byte-for-byte.
- `fork; …Perl…; exit` + `waitpid`/`wait` reaping with the right `$? >> 8`.
- `kill 'TERM', $pid` / `kill 9, @pids` (returns the count signalled).

Output streams are flushed before the fork so buffered text is not duplicated
into the child.

**Caveat 1 — no fork after CL threads.**  A raw `fork(2)` keeps only the
*calling* thread in the child.  If the program has spawned CL/Perl threads
before forking, the child is missing them and fork-then-continue is undefined.
Ordinary single-threaded Perl (the overwhelming majority) is fine.

**(Caveat 2 is GONE, s494g / task #2107.)**  A fork-then-*continue* child used
to inherit SBCL's own signal handlers, so `kill 'TERM'` turned into a clean exit
0 and `kill 'INT'` into a backtrace.  The runtime now gives every process
perl's dispositions at start-up, and a fork child inherits them: re-probed,
TERM INT HUP USR1 QUIT all kill the child by the signal, `$? & 127` identical to
perl.  What remains of signals is the "%SIG" section below.

**Affected tests:** `t/io/pipe.t`, `t/io/openpid.t` and similar now *run* rather
than crashing.  (`t/io/socket.t`/`socketpair.t` still need the socket-server
plumbing, and Perl's `runperl`/`fresh_perl_*` helpers spawn a *separate*
`./perl` binary — those are different, unrelated gaps.)

---

<a id="ns-sig"></a>
## %SIG

Since s494g (task #2107) `%SIG` works the way perl's does for every signal a
program can own: a store installs the handler, `"IGNORE"` / `"DEFAULT"` /
`delete` / `local` behave as in perl, and a signal with no handler kills the
process BY the signal (the normative contract is `docs/ir-spec.md` §8, "The
%SIG contract").  What is left:

- **Runtime-owned signals take no Perl handler.**  The signals SBCL itself
  catches when the process starts are its own — derived from the running image
  at boot, never listed; on SBCL 2.6 / Linux: ILL TRAP ABRT BUS FPE SEGV
  **USR2** URG (USR2 is the garbage collector's stop signal, and it is the one
  a Perl program is likely to want).  `$SIG{USR2} = sub {…}` is stored and
  reads back, but the handler is NOT installed, and the runtime says so once:
  `PCL: %SIG: $SIG{USR2} is not implemented — the SBCL runtime uses this
  signal itself; the handler is NOT installed`.  A program that owns its
  signal protocol should use USR1 or HUP.  (Design limit: a Lisp handler on
  SBCL's stop signal would deadlock the collector.)  USR2 is used by SBCL itself:
  `kill 'USR2'` on the own process HANGS it, with a handler or without (#2374,
  audit s555n).
- **`$SIG{CHLD} = 'IGNORE'` reaps the program's `fork` children only** (since
  s550a, #6310).  SBCL's own SIGCHLD handler must stay in force (run-program's
  bookkeeping), so PCL cannot hand the kernel SIG_IGN; it chains a reaper to
  SBCL's handler that asks the children `fork` made, by pid: an exited one is
  gone (`kill 0, $pid` answers 0) and `wait` / `waitpid` answer -1 with `$!` =
  ECHILD, as perl's.  What is left: a child the program did not make with a
  bare `fork` keeps its status -- `system` and qx return the child's status
  (perl's return -1 and `$?` = -1 under this setting), a pipe open's `close`
  answers the child's status (perl's answers false with `$?` = -1), and `wait`
  under 'IGNORE' does not wait for a pipe open's child (perl's blocks until it
  has exited).  A CHLD *handler* works and is chained after SBCL's.
- **A reaping CHLD handler cannot take a qx or command pipe-open child's
  status.**  perl does not block SIGCHLD around qx / a `-|` command open, so a
  `waitpid(-1, WNOHANG)` handler reaps that child first and `$?` reads -1.
  Under PCL SBCL's handler reaps a run-program child before any Perl handler
  runs, so `$?` keeps the real status (better than perl, but different).
  `system` agrees with perl (both keep it).
- **A wholesale `%SIG = (...)` holds PLAIN slots** for its extent: a handler
  stored through them is not installed (task #2264), except ALRM, which `alarm`
  installs from whatever `$SIG{ALRM}` holds.  `local %SIG` keeps the magic
  since s543l (#5333): the scope's %SIG is perl's EMPTY hash, a store to a signal
  key installs, and the caller's handlers and `__WARN__` / `__DIE__` stay in
  force until a store, as perl's do; inside it `delete $SIG{NAME}` removes the
  key as in perl.  A wholesale `%SIG = (...)` INSIDE the scope is the plain-slot
  case above.
- **An inherited SIG_IGN on INT TERM ALRM PIPE is invisible in SOURCE MODE
  only** (`PCL_NO_CORE=1`, a development switch): those signals start at
  perl's default there.  Every saved core (the cached one, an installed
  `pcl.core`, an executable) captures the inherited dispositions before SBCL's
  start-up resets them and keeps the ignore, as perl does (task #2263, closed
  s498c); an SBCL without `sb-kernel:signal-cold-init-or-reinit` says so once
  at load (`PCL: %SIG: …`).
- **An inherited BLOCKED signal mask is cleared at start-up** (SBCL unblocks
  every signal when it boots): perl keeps the mask, so a signal the parent
  blocked stays pending and no handler runs; under PCL the handler runs
  (task #2377).
- **Signal NAMES are Linux's.**  `%SIG`'s key set is perl's Linux `sig_name`
  list; the NUMBERS come from SBCL's constants by name, so `kill USR1` sends
  the right signal on macOS, but a macOS-only name (`INFO`, `EMT`) is not a key.

<a id="ns-signal-safe-points"></a>
### When a handler runs: what the safe points leave out

Since s554f (#6903) a handler runs only between operations, as in perl
(`docs/ir-spec.md` §8, "Safe points and regions").  perl looks at the signals
at more places than PCL does (many ops do it), so the first two points
below differ in WHEN the handler runs, never in whether it runs:

- **A straight run of statements is not interrupted.**  Statements with no
  loop, no call of a Perl sub, no `eval` and no waiting call between them run
  to the next safe point first; perl may run the handler between two of them.
  `kill SIG => $$` is itself a safe point, so a program that signals itself
  sees no difference.
- **One runtime operation is not interrupted**, in perl as in PCL, but the
  operations are not all the same: a `sort` without a comparator, a `pack`, a
  `join` of a huge list or a string repetition runs to its end first (perl's
  too); a regex match and every call that waits can be left at once in both.
  A `require` or a string `eval` waits for the transpiler as one operation.
- **A socket's own timeout can come late.**  With SO_RCVTIMEO or SO_SNDTIMEO set
  the wait in front of `accept`, `recv`, `sysread`, `send` and `syswrite` starts
  the whole timeout again after an interruption no handler of the program
  caused (a child's exit, a collection): late by the time already waited.

- **A signal that arrives while an END block runs** calls the handler; perl
  5.40.3 dies of the signal when the handler was stored before the END phase
  (#7354).

---

<a id="ns-regex-charset-modifiers"></a>
## Regex encoding modifiers (`/a`, `/d`, `/l`, `/u`)

**Perl behaviour:** Perl 5.14+ added regex modifiers that select which
Unicode semantics to use:
- `/a` — ASCII-only matching for `\d`, `\s`, `\w`, `\b`.
- `/d` — "default" Unicode-degraded behaviour (Perl 5.6 compat).
- `/l` — locale-dependent character class matching.
- `/u` — full Unicode semantics (the default on `use utf8` source).

**PCL behaviour:** `/a` and `/aa` are IMPLEMENTED (s494u, task #2092;
ir-spec §3.2h): `\w \W \s \S \b \B` are ASCII-only under the trailing
modifier, an inline `(?a)` / `(?a:…)` scope, and a `qr//a` interpolated into a
bigger pattern (its stringification carries the `a`).  `/aa`'s extra rule —
no ASCII/non-ASCII match under `/i` (KELVIN SIGN vs `k`) — holds because
cl-ppcre never makes that fold at all (which is itself the separate `/i`
multi-char/cross-script folding gap, #1036).  `/d`, `/u` and `/l` remain
accepted and ignored: CL-PPCRE matches with Unicode semantics (roughly `/u`)
for every string — the regex half of #2092 (phase 2).

**"Ignored" was not true of the INLINE spelling until s473t5e (task #1715).**
`(?a:…)` `(?aa:…)` `(?u:…)` `(?l:…)` `(?d:…)` and the flag-only `(?a)` are not
cl-ppcre flags, and cl-ppcre does not ignore an unknown one — it rejected the
whole pattern (`Regex syntax error: Character 'a' may not follow '(?'`), so
`"0" =~ /(?a:\d)/` was **0** where perl says 1, with a warning on stderr.
`%pcl-strip-charset-flags` now drops just the charset letters from an inline
modifier group, keeping any real flag (`(?ai:x)` → `(?i:x)`, `(?a-i:x)` →
`(?-i:x)`, `(?a)` → nothing).  The SEMANTICS of `(?a…)` arrived in s494u
(`"\x{100}" =~ /(?a:\w)/` is 0, as in perl): the rewrite scan applies the
ASCII classes inside the scope before the letters are stripped.  Guards
`Pl/t/regex-extended-mode-01.t`, `Pl/t/case-regime-01.t`.

**Rationale:** The difference between `/a` and `/u` matters for
`\d`/`\s`/`\w` on non-ASCII text, which is uncommon in real CPAN code.
Emulating `/l` (locale) would require calling SBCL locale-aware functions,
which is not worth the complexity.

**Affected tests:** Various regex tests that use `/a` for strict ASCII
matching.

Example: ``print "\xE9" =~ /\w/ ? 1 : 0, "\n";`` -- first differing line: perl `0`, PCL `1`.

---

<a id="ns-regex-n-modifier"></a>
## Regex `/n` modifier — non-capturing groups

**Perl behaviour:** Perl 5.22+ added the `/n` modifier, which makes the grouping
metacharacters `( )` *not* capture: `"hello" =~ /(hi|hello)/n` matches but leaves
`$1` undef.  It has three non-trivial wrinkles:
- **Named captures are exempt**: `(?<a>.)` under `/n` *still* captures (sets `$1`
  and `%+`), so `/n` cannot be a blanket "make every group non-capturing".
- **Scoped overrides**: `(?n:…)` turns nocapture *on* for a sub-pattern even
  without the flag, and `(?-n:…)` turns it *off* inside an otherwise-`/n` pattern.
  Correctly honouring these needs a real modifier-scope stack while scanning the
  pattern.
- **Stringification preserves the original**: `qr/(what)/n` stringifies as
  `(?^n:(what))` — the literal `(what)` is kept; only *matching* must skip the
  capture.  So any rewrite has to be match-time only, not alter the stored
  pattern text.

**PCL behaviour:** `/n` is accepted in the source but silently ignored — groups
capture as usual.  CL-PPCRE has no `/n` equivalent.

**Rationale:** Faithful `/n` would require a mini regex-pattern rewriter that
(a) converts only *unescaped, non-special, non-named* `(` to `(?:` while skipping
character classes and `\(`, (b) tracks `(?n:)`/`(?-n:)` scope, and (c) compiles
the rewritten pattern for matching while keeping the original for stringification
— a sizeable, self-contained feature.  `/n` is rare in real CPAN code (the common
way to avoid a capture is to just write `(?:…)`), so the payoff does not justify
the machinery.  Revisit if a real module is shown to depend on it.

**Affected tests:** `t/re/reg_nocapture.t` (the `/n`, `(?n:)`, `(?-n:)` rows),
parts of `t/re/rxcode.t`.

Example: ``print "hello" =~ /(hi|hello)/n ? defined $1 ? "[$1]\n" : "undef\n" : "no\n";`` -- first differing line: perl `undef`, PCL `[hello]`.

---

<a id="ns-reset"></a>
## `reset()` for one-match `?pattern?` and named captures

**Perl behaviour:** `reset()` clears all `?pattern?` patterns so they can
match again, and optionally resets package variables whose names start with
a given letter.  `reset` with no argument inside a `while` loop is
sometimes used to clear `%+` named-capture variables.

**PCL behaviour:** `pl-reset` is not implemented.  `?pattern?` (one-match
patterns) are also not implemented — they are parsed identically to
`/pattern/`.

**Rationale:** only the form without `m` (`?pattern?`) is gone from perl (since
5.22); `m?pattern?` is still in it, and is rare.  `reset()` for variables is an obscure feature not used in
modern CPAN code.

**Affected tests:** `perl-tests/reset.t` (most tests pass via other means;
the `reset` / `?pat?` tests fail).

Example: ``our $xa = 1; reset 'x'; print defined $xa ? "still set\n" : "cleared\n";`` -- first differing line: perl `cleared`, PCL `still set`.

---

<a id="ns-current-sub"></a>
## `__SUB__` (current sub reference)  [PARTIAL — works; one no-feature residue]

**Perl behaviour:** `use feature 'current_sub'; __SUB__` returns a
reference to the currently executing subroutine, enabling anonymous subs
to recurse without a named variable; outside of a subroutine it is `undef`.

**PCL behaviour:** every shape is resolved at the shared PPI entry
(`_rewrite_current_sub` in `Pl/Parser.pm`), so `__SUB__` costs nothing at run
time:

- a NAMED sub — body or signature default — becomes `(\&name)` (since
  s316o): correct recursion (op/signatures.t t122), late-bound, so a
  redefinition is honored;
- an ANONYMOUS sub becomes a source-level SELF-REFERENCE (task #378, s410):
  `sub { … __SUB__ … }` → `do { my $__SUB__N; $__SUB__N = sub { … $__SUB__N
  … }; $__SUB__N }`, innermost enclosing sub wins.  `__SUB__ == $f` holds,
  because the variable holds the very coderef being built;
- in NO sub, and in a STRING EVAL's text (which perl also treats as no sub,
  even when the eval sits in one — probed), it is `undef` where the feature is
  on (`use feature`, a `:5.16`+ bundle, `use v5.16`+, the eval site's own
  features) and for `CORE::__SUB__` (task #2691).  Without the feature, in no
  sub, perl reads it as the bareword STRING `"__SUB__"`; PCL REFUSES it with a
  one-line, `eval`-trappable die (`PCL: __SUB__ outside any sub without the
  current_sub feature is not supported`, status 255): the feature can be
  turned on by spellings the parse does not see (a module that imports it),
  where answering the string would be silently wrong.  `__SUB__ => …` and `$h{__SUB__}` are autoquoted
  strings.

**What differs:** in no sub without the feature, the refusal above.  Inside a sub, a bare `__SUB__` is rewritten whether or not
the feature is on; perl reads it as a bareword there when it is off.  No real
code relies on that.

**Affected tests:** none known.

Example: ``sub f { no strict; __SUB__ } my $r = eval { f() }; print ref $r || $r // "undef: $@", "\n";`` -- first differing line: perl `__SUB__`, PCL `CODE`.

---

<a id="ns-scalar-copy-identity"></a>
## Scalar copy does not preserve reference/SV identity

**NOT a limitation any more (audit s555n).**  `bless` through one copy of a
scalar reference is seen through the other, and `\(state $x)` is the same
reference on every call.  The text below is history.

**Perl behaviour:** A Perl scalar variable holds an SV with a stable identity.
Copying a *reference* into another scalar (`my $b1 = $b`) makes both point at the
same referent, so `bless $b, 'Pie'` is visible through `$b1`, and `\state $x`
returns the *same* address on every call (the state SV persists).

**PCL behaviour:** A PCL scalar is a `p-box`; copying it (`my $b1 = $b`) unboxes
and re-boxes the value, so the two scalars do not share a single underlying SV.
Re-blessing through one copy is not seen through another, and `\(state $x)` yields a
fresh address each call.  (Blessed *hash*/*array* refs DO share identity — the class
lives in the referent — so this only affects blessed/aliased **scalar** refs.)

**Rationale:** Faithful scalar SV-identity would require every scalar to be a shared
mutable cell threaded by reference everywhere, a pervasive change to the box model
for a corner real CPAN code does not depend on (it shows up only in identity/aliasing
torture tests).  Related: "`@_` argument aliasing" and "Sparse arrays … SV identity".

**Affected tests:** `perl-tests/qr.t` test 6 (`my $b1=$b; bless $b` — `$b1` should
also be blessed), `perl-tests/state.t` "Reference to state variable", and the C3
rebless-in-place rows in `perl-tests/bless.t` (`my $c1 = bless $c1, "C3"` not seen
through the outer `$c1`).

---

<a id="ns-computed-goto"></a>
## Computed goto (`goto EXPR`)

**Perl behaviour:** `goto EXPR` where EXPR evaluates to a label name (or `&sub`)
transfers control to that label/sub.  `state.t` uses `goto state $flower = $f` to
jump to a label held in a state variable.

**PCL behaviour:** Not implemented for the label form.  CL has no first-class labels,
so a label name computed at runtime cannot be resolved to a `tagbody` tag.
`p-goto-computed` now NAMES the label on stderr and falls through
(`%p-goto-target`); it used to be a silent no-op returning undef.  Announced,
not fatal (the #155 tie shape): a die aborts a whole file over one rare
construct — measured, `state.t` runs 157 of 166 rows with the warning and 69
with a die.  Fixed s328.  **Only the label form is unsupported**: `goto &sub`
AND `goto EXPR` where EXPR evaluates to a **code ref** (`goto \&NAME`,
`goto $coderef`) are both real tail calls and both supported — `goto \&NAME`
was also silently doing nothing before s328, which is what hid Capture::Tiny's
entire public API (task #199).

The spelling `goto ("A", "B")[$i]` is read as a call and dies `Undefined subroutine
&main::goto` (#7575, audit s555n).

**Scope note (s295):** this entry covers only the *computed-name* form.  `goto
LABEL` with a **literal** label is fully supported — backward gotos as lexical
`(go)` jumps, forward gotos (including from inside a `map`/`grep` lambda) via
the throw-based `:pcl-goto-<label>` catch-wrap — see `ir-spec.md` §6.4.  That
mechanism does not extend to computed names: backward targets are still lexical
`tagbody` tags (not first-class), and the forward catch-wrap is placed at
compile time per label, which requires knowing the target label at the goto
site.

**Rationale:** Runtime-computed `goto LABEL` has no clean CL target (tags are lexical,
not first-class).  It is rare and discouraged in modern Perl.

<a id="ns-goto-nested-block"></a>
### goto into a nested block: the shapes PCL does not lower (#1747, s517a)

A literal `goto LABEL` into an `if`/`elsif`/`else`/`unless` branch or a bare
block is lowered (`ir-spec.md` §6.4).  Three neighbouring shapes DIE at the
goto, at run time, with a trappable `PCL: unsupported goto into …` message
where perl takes the jump: a target inside a `while`/`until`/C-style `for`
body (perl enters it and skips the first test), inside a `do`/`eval`/`map`
block or a `package NAME { ... }` block (t/comp/package_block.t rows 6-7,
reached since s551e), or reached past a `my`/`local` declaration on the way (the goto's own
statement included -- `my $x = f() or goto L;` with L nested).  A target in a
`foreach` body dies with perl's own text, as perl does.  A label on an
expression statement inside an EXPRESSION's `do` block (`defined undef ${;
do { j: \(my $foo = "foo") } }`, perl's own t/op/goto.t lines 832-836) is a
dropped statement (announced at compile time, a die if reached; the drop
census counts the three since s550f, when the file stopped being a
whole-file refusal).  perl 5.40 itself
deprecates the whole construct ("will become fatal in Perl 5.42"); PCL does
not print that warning.  Owner of the residue: task #3320.

Example: ``no warnings; my $n = 0; eval { goto W; while ($n < 1) { print "top\n"; W: print "in\n"; $n++ } 1 } or print "died: $@";`` -- first differing line: perl `in`, PCL `died: PCL: unsupported goto into a while loop at x.pl line 1.`.

<a id="ns-goto-forward-unlowered"></a>
### A goto PCL cannot lower: announced, falls through (#2013, s550f)

A forward `goto LABEL` to a label later in the same statement list is
lowered with a catch around the statements before the label, and their `my`
declarations hoisted out of it (`ir-spec.md` §6.4 "Scope guard and the
decl-hoist" -- every `my` shape).  Four shapes are not lowered:

- a statement between the goto and the label that the hoist cannot take --
  a `local`, an `our` or `state` declaration, a `my` with a statement
  modifier, an initializer that reads one of its own names, a name an
  earlier statement reads, a promoted file lexical;
- a label between the goto and its target that is ALSO reached by a goto
  from after it (`goto M; ... B: ... M: ... goto B;`: the forward catch
  would cut B's tagbody);
- a forward goto in the statements before a goto INTO a nested block of the
  same list (`goto M; ... goto L; if (...) { L: ... } M: ...`);
- a label in ANOTHER package section of the file -- across a file-level
  `package NAME;` or a `{ package NAME; ... }` block (each section is its
  own top-level form; t/op/goto.t's `goto moretests`).

Such a goto is lowered as `p-goto-unlowered`: when it is reached it prints
`PCL: goto LABEL is a jump PCL cannot lower here -- execution falls through`
on stderr and execution continues after the goto, where perl jumps (rule
12's effect-only boundary; the computed-label goto above has the same
shape).  Before s550f the same shapes were a whole-file refusal ("Parser2
TODO: forward goto to a standalone label") or a bare `(go)` that SBCL
refused with a backtrace.  No row of the samples, the board or the sweep
moved with the change; perl's own t/op/goto.t, a torture test of goto, is
the one file known to reach these shapes.

A `goto LABEL` whose LABEL is also the name of a sub declared in the file
(`sub foo { goto bar; ... bar: ... } sub bar { }`, t/op/goto.t row 8) parses
as the computed form `goto bar()` and is announced as a computed label
(above); perl takes the label.  The same on the base before s550f.

**Depth note (s329; the number measured s555v, #8112):** `goto &sub` replaces the frame in perl, so an unbounded
goto CHAIN (a goto-based trampoline) runs at constant stack.  PCL's frame
replacement is throw-based and still nests dynamic bindings (a hop holds the
leaving frame's and binds its own: about twice a plain call's), so a chain is
BOUNDED: about 7,640 chained gotos exhaust SBCL's binding stack, half the
depth of plain recursion, and the program dies in the one line of
[ns-deep-recursion](#ns-deep-recursion).  Every CPAN use
seen so far is a bounded chain (usually depth 1: `unshift @_, …; goto \&impl`),
which is fully supported; a true trampoline loop is not.

**Affected tests:** `perl-tests/state.t` "computed goto" rows (70–73).

Example: ``print "a\n"; goto M; { local $_ = 1; } our $o = 5; local $x = 3; print "skipped\n"; M: print "m\n"; my $c = 0; goto M2; B: print "b\n"; M2: print "m2\n"; goto B if !$c++; print "end\n";`` -- first differing line: perl `m`, PCL `skipped`.

---

<a id="ns-lvalue-subs"></a>
## Lvalue subroutines — [DEFERRED] for now (task #930)

**Perl behaviour:** A sub marked `: lvalue` can appear on the left-hand
side of an assignment.  The sub must return a reference to a writable
location; Perl then stores the assigned value there.

```perl
sub field : lvalue { $obj->{field} }
field() = 42;           # modifies $obj->{field}
```

The built-in `substr` also acts as an lvalue: `substr($s, 0, 4) = "new"`.

**Status: DEFERRED, not rejected — "for now" (USER, 2026-09-17; first deferred
s464, task #930).**  The user-defined `: lvalue` attribute is not implemented.
It is the single largest item in the compiler's census of untranslatable
statements: **43 of the 62** statements in
`baselines/parse-error-drop-census-s399.tsv` (2026-09-16) are this one
refusal — 33 of them in `t/op/sub_lval.t`, the rest in `op/coreamp.t`,
`substr.t` (both suites), `op/signatures.t` and `op/try.t` — and 178 companion
rows, 7 CPAN-board rows and 2 sweep rows carry `NS:Lvalue subroutines` as their
cause.  Taking #930 would remove all 43 in one step.

Note (session 219): the *built-in* magic lvalues `substr`, `pos` and `vec` **are**
supported, both as direct assignment targets and as live references:
- `substr($s, 0, 4) = "new"` works (rewritten to the four-argument form).
- `\substr($s, $off, $len)`, `\pos($s)` and `\vec($s, $o, $b)` now produce live
  write-through references (`my $r = \substr($s,0,1); $$r = "J"` mutates `$s`),
  via the `p-magic-cell` mechanism (`p-substr-ref` / `p-pos-ref` / `p-vec-ref` in
  `cl/pcl-runtime.lisp`).  `ref`/`reftype`/stringification report `LVALUE`.

Only user-defined `: lvalue` subs remain unsupported.

**What happens instead (since s555j, #6979): the store DIES, in every spelling
and every door.**  A target that is a call -- `f() = V`, `$o->m = V`,
`$o->$m = V`, `Class->m = V`, `$r->(...) = V` -- under `=`, `op=`, `++` / `--`,
as an element of a list assignment, as an arm of a ternary target, or as the
string of a `substr` / `pos` / `vec` window, ends the statement with

    Can't modify non-lvalue subroutine call of &Pkg::m (PCL: a user :lvalue sub is not supported)

when it is REACHED: the right side of `=` has run, the sub has not.  For a sub
that is not `:lvalue` that is perl's own order and message.  (`f() = V` by name
is refused at compile time, as before, and `local $o->m = V` is a dropped
statement; both die at the same place.)  Until then the METHOD spelling lost the
store without a word.  **Still silent (rare, task #7600):** `chop` / `chomp` /
`undef` / `read` on a method call, and the loop variable of `foreach ($o->m)`.

**How common (s555j, a count of bodies):** the modules of the six CPAN samples
and of their dependency closures hold 37 distinct `:lvalue` bodies.  In 19 the
last statement is a plain element or a plain variable (`$_[0]{rbuf}`,
`$self->{$method}[0]`, `shift->{_prefix}`), in 3 a lexical TIED in the body.

**What happens to the assignment (ruled s401, `docs/fable-answers-s400.md`
§6.3; re-ruled `docs/fable-answers-s433.md` §A.1 and FLIPPED s435).**  perl
refuses to compile the whole FILE; PCL is finer-grained and deliberately so.
In FILE mode PCL replaces the assignment statement with a **run-time `die`**:
the program runs normally until it REACHES the statement, and then dies with

```
PCL: statement not supported at F line N: bar = "XXX"; -- PCL: Can't modify non-lvalue subroutine call in assignment
```

which is perl-shaped and TRAPPABLE — `eval { … }; $@` sees it like any other
`die`.  It is no longer replaced by `nil` with execution continuing: that was
the #138 silent-drop family, and this flip is Option B phase 2's last step.
The transpile-time announcement stays as well (`PCL: statement dropped at F
line N: … -- PCL: Can't modify non-lvalue subroutine call in assignment`,
task #339), so the drop is visible when the file is COMPILED and again when it
is REACHED.  In EVAL-STRING mode the error still propagates at transpile time
instead, so the `eval` returns undef and sets `$@` exactly as perl's compile
error does — which is what a feature probe (`eval 'return 1; &_sub = 1'`) is
asking.  Dying at TRANSPILE is still refused: that would take every other row
of `perl-tests/substr.t` and `t/op/sub_lval.t` with it, whereas the run-time
die costs only the rows at or after the statement inside its own top-level
form (the s329 boundary — the sin was the silence).  43 of the 62 statements in
`baselines/parse-error-drop-census-s399.tsv` (2026-09-16) are this refusal.

**Rationale (why deferred, and what it would take — SIZED in task #930 from a
measured table, s461ar):** implementing user lvalue subs means an *lvalue
context* that propagates into the sub body's tail and `return` positions,
returns a settable location, and then performs the store — a different
calling convention from an ordinary call, not a bounded fix.  PCL's box model
already makes the simplest body work by accident: `sub f :lvalue { $x }`
returns `$x`'s box, so `\f()` writes through today.  That is **one of eight**
measured body shapes; the other seven (`return $x`, `$_[0]`, `${\shift}`,
`substr(...)`, `vec(...)`, `$h{k}`, `$a[0]`) return a COPY, so a half-fix that
merely accepted `f() = V` would turn 33 loud refusals into 33 silent wrongs —
the project's worst failure mode — unless the runtime store also died on a
non-box.  Every piece the real feature needs already exists in the runtime
(the eager element accessors `p-aref-box` / `p-gethash-box`, the `substr` /
`pos` / `vec` magic cells that `box-set` already delegates to); what does not
exist is the compile mode that selects them.  No maintained CPAN module in
scope requires custom lvalue subs, which is why it waits behind the census
items that block real modules.

**Affected tests:** `perl-tests/aassign.t` (a few tests use user `: lvalue` subs).
The `\substr`/`\pos`/`\vec` lvalue-ref rows in `perl-tests/ref.t` now pass.

**`perl-tests/substr.t`: 44 rows, counted s473t1.**  Two drops — `bar = "XXX"`
(line 697, after `sub bar: lvalue { substr $krunch, 0 }`) and `ta_tindex() = 23`
(line 900) — each die at run time and take the REST OF THEIR TOP-LEVEL FORM
with them: 40 rows and 4 rows.  That is the whole of the file's 353-of-397
shortfall bar its two registered skips.  Read "its own top-level form" above
with task #1433 beside it: the form can be very large (`perl-tests/method.t`
loses 35 assertions to one drop, because a file-level `my` makes the enclosing
`p-let` span the rest of the file).

---

<a id="ns-prototype"></a>
## `prototype()` — every definition spelling is registered (s500a); the residue

**Perl behaviour:** `prototype(\&foo)` returns the prototype string for `&foo`
(e.g. `"\$a"` for `sub foo ($a) { }` without `use feature 'signatures'`), or
`undef` if the sub has no prototype.

**PCL behaviour (since s500a, task #2533): perl-exact for every spelling
probed.**  A runtime registry (`%pcl-sub-prototypes`, keyed on the function
object, weak) backs `prototype()`, and ONE registrar (`p-__pcl_set_prototype`)
fills it from: every NAMED definition whose `p-sub` facts carry `:prototype`
(a classic `sub f ($$)`, `sub e0 ()`, a `:prototype(...)` attribute, and
every `use constant` sub, which reports `''`) — the p-sub macro registers it
AT DEFINITION, so an earlier statement or a code ref taken before the `sub`
sees it; an ANONYMOUS `sub ($) {…}` (wrapped in `__pcl_set_prototype` by the
anonymous-sub handler in PExpr) and an anonymous `sub :prototype($) {…}` (the
attribute pre-pass's wrap); `Sub::Util::set_prototype($proto, $code)` and
`Scalar::Util::set_prototype(\&code, $proto)` (s502e, #2538: it was an empty stub).  The text is
perl's: the characters between the parens, whitespace KEPT (`sub f ( $ ; $ )`
answers `' $ ; $ '`).  A plain sub and a signature (any paren list where the
feature is in force) answer `undef`.  The measurement that closed the old gap:
core Archive::Tar::Constant builds `@EXPORT` with `defined prototype($sub) and
not length prototype($sub)`, so it exported NOTHING under PCL; Memoize,
Test2::Mock, Fatal/autodie and Net::Ping also read prototypes back (all now
get perl's text).

**Residue:** (1) the prototype RECORD is keyed by the BARE sub name (#421's
per-package table settles most collisions), so a `:prototype(...)` attribute
on `A::f` can be read for an unrelated `B::f` of the same name in the same
file — probed only by construction, no population hit; (2) perl's "Prototype
mismatch" warning on a redefinition is not emitted (the new definition's
prototype does apply, as in perl); (3) a prototype set at RUN time
(`set_prototype` in a BEGIN block) is reported by `prototype()` but does not
change how LATER calls of the FILE parse -- perl: `BEGIN { set_prototype(\&sp,
q($$)) } sp(@l, 5)` passes 2 arguments, PCL 4 (task #2610; the file was parsed
before the BEGIN ran -- the detector instrument `PCL_DETECT_TABLE` +
`PCL_DETECT_LOG` reports each such install, s513d).  A STRING EVAL compiled
after the set DOES see it since s513d (task #2870: the eval request carries the
prototypes visible at the eval site, ir-spec §9.1 piece 4).

**`prototype("CORE::NAME")` IS supported (task #1586, s484a)** and is a
different mechanism: perl's own prototype strings are LANGUAGE data, so they
live in the runtime as `%pcl-core-prototypes`, GENERATED from perl's answers
by `tools/gen-core-protos.pl` (`--check` re-asks the live perl and diffs;
guard `Pl/t/core-proto-01.t`).  All three of perl's answers are given: a
keyword's string (`abs` → `_`, `push` → `\@@`), `undef` for the ~70
control-flow words, and the fatal `Can't find an opnumber for "NAME"` for a
name that is not a keyword.  `prototype("CORE::")` — the empty name — is
`undef`, not a fatal, as in perl.  A *user* sub is never looked up there.

**Affected tests:** none known (the commented-out `perl-tests/signatures.t:19`
row, `is prototype(\&t000), "\$a"`, would now pass).

Example: ``use Scalar::Util 'set_prototype'; sub sp { scalar @_ } BEGIN { set_prototype(\&sp, '$$') } my @l = (1, 2, 3); print sp(@l, 5), "\n";`` -- first differing line: perl `2`, PCL `4`.

---

<a id="ns-signature-feature-off"></a>
## Signature syntax is read as a signature even with the feature off

(The other direction is NOT a divergence since s513f, task #2872: with the
feature ON, a prototype-shaped head `($)` / `(@)` / `()` is a signature, also
on the pragma's own line and through a module's `feature->import` — ir-spec
§5.  One residue: an ANONYMOUS `sub ($) {…}` whose feature comes from a module
found only through a `use lib` directory is classified before that `use lib`
applies, and stays a prototype.)

**Perl behaviour:** a parameter list is a *signature* only where
`use feature 'signatures'` (or `use v5.36`, `use experimental 'signatures'`) is
lexically in scope.  Without it, `sub f ($a) { $a }` declares the *prototype*
`($a)` — perl warns `Illegal character in prototype` and binds nothing, so the
body's `$a` is the outer `$a`.

**PCL behaviour** (narrowed s553g, #6848 #486): a list with a NAMED parameter (a
sigil immediately followed by a word character: `($a)`, `($x, $y = 1)`) in a
file or string eval where NOTHING visible ever turns the feature on is compiled
as a signature.  Where the unit does hold an enabling `use`, its position
decides: the head of a named sub ABOVE it is an illegal prototype that binds
nothing, as in perl.  (Not followed: the end of the block that holds the `use`,
and the head of an ANONYMOUS sub -- both are read as signatures.)  Real prototypes -- `()`, `($$)`, `(&@)`,
`(\@\@)`, `($;$)` -- contain no named parameter and keep their prototype meaning.

**Rationale:** the feature can come from where PCL does not see it: a string
`eval`'s enclosing scope, or an import whose call stands behind a condition
(`use Mojo::Base -base, -signatures`, ns-import-effect-conditions).  Measured
s553g over the seven samples and the CPAN-D dependencies (24,000 files): of
350 files with such a sub head, every one a program runs has the feature on;
the only prototypes with names are perl's own refusal tests (`comp\/proto.t`,
`comp\/uproto.t`).  **Residue** (#7171): in a file whose feature comes from such
an unread import, a head WITHOUT names (`()`, `($)`, `(@)`) stays a prototype,
so its arity check is lost.

Guards: `Pl\/t\/sig-vs-proto-01.t`, `Pl\/t\/transpile-test-07.t`.

Example: ``no warnings; our $a = "outer"; sub f ($a) { $a } print &f("arg"), "\n"; print prototype(\&f) // 'undef', "\n";`` -- first differing line: perl `outer`, PCL `arg`.

---

<a id="ns-bare-if-empty"></a> <!-- RETIRED -->
## Bare `if` with empty true branch  [RESOLVED on the default v2 pipeline]

**Perl behaviour:** `sub f { if(1) {} }` returns `undef`.  When the condition is
true but the branch body is empty, the last expression evaluated is the empty block,
which produces `undef`.

**PCL behaviour:** The default (v2) pipeline matches perl: its `--pcl-if-ret--N`
ret-var transform overwrites the saved condition with the branch body's value
(`(progn)` = `nil` = undef for an empty branch), so `f()` is `undef`.  Only the
legacy `PCL_V1=1` pipeline still returns the condition value (`1`) — its tail-if
transform saves the condition into the ret-var and an empty branch never
overwrites it.

**Affected tests:** None in `perl-tests/` (no test exercises this combination).

---

<a id="ns-invalid-perl"></a>
## Error compatibility for invalid Perl input

**Perl behaviour:** Perl validates code at compile time and produces specific error
messages (e.g., "Illegal declaration of anonymous subroutine", "syntax error") for
certain invalid constructs.

**PCL behaviour:** PCL's goal is to run valid CPAN code, not to validate or reject
invalid Perl.  When given invalid Perl, PCL may silently accept it, produce different
output, or simply ignore the erroneous construct — but it will not produce the same
error message that Perl would.

**Rationale:** PCL is a transpiler for functioning Perl code, not a linter or
Perl-compatible compiler.  Implementing Perl's full error-detection logic would
require replicating large parts of Perl's parser and semantic analysis, with no
benefit for running CPAN modules (which are valid Perl by definition).

**Affected tests:** `perl-tests/anonsub.t` tests 1–5 (invalid anonymous sub syntax);
`perl-tests/signatures.t` tests for syntax errors when `use feature 'signatures'`
is not in effect (commented out).

Example: ``print eval('my $x = sub; 1') ? "accepted\n" : "rejected\n"; print eval('1 = 2; 1') ? "accepted\n" : "rejected\n"; print eval('local my $x; 1') ? "accepted\n" : "rejected\n";`` -- first differing line: perl `rejected`, PCL `accepted`.

---

<a id="ns-pack-pointers"></a>
## `pack`/`unpack` — pointer types (`p`/`P`) and 80-bit long double (`D`)

**Perl behaviour:**
- `pack "p", \$str` / `pack "P", \$str` pack a raw memory address (pointer) into the
  binary string.  `unpack "p"` / `unpack "P"` recover the pointer and dereference it.
- `pack "D", $val` / `unpack "D", $str` use 80-bit extended-precision floating point
  (x87 `long double`).  Perl uses the platform C `long double` type.

**PCL behaviour:**
- `p`/`P` in a pack/unpack template signals `"Invalid type 'p' in pack"` (or `"in unpack"`).
- `D` signals `"Invalid type 'D' in pack"` (or `"in unpack"`).

These errors match `qr/^Invalid type '\w'/`, so the `is_valid_error()` helper in
`pack.t` counts them as **skipped** (TAP pass) rather than failures.

**Rationale:**
- **`p`/`P`**: CL's garbage collector moves objects; there are no stable raw memory
  addresses.  Providing a fake address would be dangerously wrong.  No CPAN module
  that runs on PCL would use raw pointer pack/unpack.
- **`D`**: SBCL uses 64-bit IEEE 754 doubles only (`double-float`).  There is no
  SBCL type for 80-bit extended precision.  `sb-kernel:single-float-bits` and
  `sb-kernel:double-float-bits` only cover 32- and 64-bit; there is no 80-bit
  equivalent.

**Affected tests:** `perl-tests/pack.t` — the `p`/`P` and `D` format tests are
handled via `is_valid_error()` skip, so they count as passes once the error is thrown.

Example: ``my $s = "abc"; print eval { length pack("p", $s) } // "died: $@", "\n";`` -- first differing line: perl `8`, PCL `died: Invalid type 'p' in pack`.

---

<a id="ns-destroy-gc"></a>
## `DESTROY` called by garbage collector

> **Since s538b (task #2371) `DESTROY` runs at PROGRAM EXIT** — perl's global destruction, after the `END` blocks (`docs/ir-spec.md` §7.4a).  What stays unsupported is the TIMING: `DESTROY` at scope exit or at the last reference (Stage 2 of `docs/scope-exit-destroy-design.md` = #2370, PARKED by the USER, s495 and s539).

**Perl behaviour:** When a blessed object's reference count drops to zero — at the end of
its block, at `undef $obj`, when its container is cleared — Perl calls its `DESTROY` method
(or its class's `AUTOLOAD`) at that moment.  Objects still alive when the program ends
are destroyed at exit (global destruction).  Code that relies on deterministic destruction
(releasing a lock, closing a handle, a scope guard, a "was it released" counter) puts this
logic in `DESTROY`.

**PCL behaviour:** memory is reclaimed by SBCL's garbage collector, not by reference
counting, so nothing happens at the last reference.  At program exit, after the `END`
blocks, every object still in memory gets its `DESTROY` (or `AUTOLOAD`), newest first, each
at most once — the same exit path for `exit`, falling off the end, an uncaught `die`, `exit`
in an `END` block and a forked child's exit; `exec` and `POSIX::_exit` run nothing.  Two
consequences, both measured (s538b):
* an object perl would have destroyed earlier gets its `DESTROY` LATE, at exit — after the
  code that checks for it has run;
* an object the garbage collector reclaimed before exit gets NONE: in a loop that made and
  dropped 100,000 objects, 9,727 were still there at exit (perl: 100,000 calls, each at its
  scope exit), and an object held only by a variable that is never read again can be
  reclaimed early too.  **Measured over an hour (s551b, the soak test,
  `docs/soak-test.md`):** `tools/soak/objchurn.pl` made and dropped 433,866,000 objects
  of a two-class hierarchy in 60 minutes and its `DESTROY` ran for NONE of them while the
  program ran (perl: every one, at its block's exit); a destructor that releases a
  resource (it closed a filehandle kept in every tenth object) never runs, so the
  resource is released only by whatever else PCL has (here the descriptor trigger of
  ns-escaping-filehandle).  Memory stays flat all the same (the live heap 24.9-25.1 MB
  for the hour): the collector reclaims the objects, it just calls nothing.
perl also destroys an object held by a file-level lexical before the `END` blocks; PCL
destroys it after them.  perl calls `IO::Handle::DESTROY` / `UNIVERSAL::DESTROY` for the
standard handles' IO objects at exit; PCL does not.  An EXPLICIT method call `$obj->DESTROY()` (or
`$obj->P::DESTROY()`) on a class with no `DESTROY` does not reach `AUTOLOAD` (perl: it does, like any
method name); the exit-time destruction does (listed s550e, rare).

**Rationale:** a GC finalizer runs after the object is gone (no `$self` to pass), and
reference counts on every container would tax every program (`docs/scope-exit-destroy-design.md`
§3–§5).  A strong registry would pin every object until exit (unbounded memory in a loop).

**Affected tests — the rows that need SCOPE timing, still failing:** `perl-tests/`
hash.t (timely hash destruction, freed elements), pos.t "Timely scalar destruction",
delete.t `[perl #30733]`, closure.t RT #1028 / RT #10085, caller.t `` leak rows,
method.t "AUTOLOAD called for DESTROY" (it asserts before exit), postfixderef.t "no stooges
outlast their scope", ref.t "STDOUT destructor" (the IO-object destructor above); on the
CPAN board IO-Compress `104destroy-*.t` (the compressor is checked right after its block),
Try-Tiny `finally.t` rows 10–12 (the `finally` blocks run at exit, after the row that counts
their warnings), Path-Tiny `temp.t`, YAML-PP `49.include.t`, Log-Log4perl `016Export.t`,
Template-Toolkit `leak.t`.  NOW PASSING (s538b): ref.t "DESTROY called on array elem" /
"on closure variable" (global destruction proper); Try-Tiny `context.t` and `finally.t` now run
all their rows (`context.t` passes all 25), but both still exit with Test::More's count
taken in its `END` block, before the `finally` blocks ran at exit.  Since MAIN-READY-138
(measured s548e; the board's `*PLAN*` row "ran 16 of 30") a collection runs before exit in
`finally.t` and reclaims 14 of its dropped guards, whose `finally` blocks then never run --
the second bullet above, its timing moved by an unrelated change (one-file runs:
MAIN-READY-136 / -137 26 ok, -138 11, -139 / -140 12).  Which guards survive to exit
depends on when the collector runs, so a later tree may read either face.  On the board
since s548e, Moo's `demolish-basics.t`, `demolish-throw.t` and
`demolish-global_destruction.t` (DEMOLISH at scope exit, at `undef $obj`, at exit) are
this entry's too (7 rows).

**Rows MISSING, not failing, when the assertion is inside a destructor.**  A destructor that
runs at exit can produce its row after the plan's other rows, or after the harness has
counted; a row asserted inside a `DESTROY` fired by a last-reference overwrite (ref.t lines
310/313, postfixderef.t's four `*::DESTROY` subs) still runs at the wrong moment.

Example: ``package O; sub new { bless {n=>$_[1]} } sub DESTROY { print "D$_[0]{n}\n" } package main; { my $x = O->new(1); } print "after block\n"; my $y = O->new(2); undef $y; print "after undef\n"; my $z = O->new(3); END { print "END\n" }`` -- first differing line: perl `D1`, PCL `after block`.

---

<a id="ns-escaping-filehandle"></a>
## A filehandle that ESCAPES its block is closed at a trigger or at exit, not at its last reference

**Perl behaviour:** a lexical handle is freed — closed and flushed — when its
last reference goes: for `open(my $fh, …)` in a block that is the block's
exit; for a handle passed to a helper, stored, returned or captured by a
closure it is whenever the LAST holder lets go.

**PCL behaviour (task #2006 (b), s494h; PART 2, s540c):** a handle that does
NOT escape its block is closed at the block's exit exactly as perl does
(normal exit, `return`, `next`/`last`, a die unwinding through it; a
condition-`my` handle at the ENCLOSING block's exit; `undef $fh` /
`$fh = undef` right there) — `docs/ir-spec.md` §6.5.  A filehandle that
ESCAPES the block that opened it — passed to a sub, stored, returned,
captured, `select`ed, a method called on it — is closed once the GARBAGE
COLLECTOR finds it unreachable, at one of two triggers or at exit (§6.5b): a
`flock` that would block on a file this program has locked before closes the
dropped handles of THAT file (Path::Tiny's `slurp`, then a locked `append` —
its `t/input_output*.t` hung there until s540c), and an opener out of
descriptors closes them all (a loop over more files than `ulimit -n`).  What
stays different from perl, measured s540c / s541:
* **the MOMENT**: perl closes at the last reference.  PCL writes a dropped
  handle's bytes at the first of: a trigger, the next `system` / `fork` /
  `exec` / backticks / piped open (every open handle is flushed before a
  child starts), exit (after the `END` blocks).  A file written through a
  dropped handle and read back by the same program before any of those is
  SHORTER, and an `END` block sees it short too (Path-Tiny
  `input_output*.t`'s 8 `openw`/`opena` -> `openr` rows -- their task #5005
  half is fixed since s543b; a `{ my $fh = $f->openw; print $fh ...; }` block followed
  by a read).  Close it explicitly when another step reads the file.  No
  byte of an output-only handle is lost.  Where the program SAYS it is done
  -- `undef $fh;`, `undef($fh);` or `$fh = undef;` on a lexical holding the
  escaped handle (at file level too) -- the buffer is written at that
  statement (s543b, #4794; ir-spec §6.5b): a flush, never a close, so a
  second holder still writes through it, its bytes merely reach the file
  sooner than perl's (perl keeps them buffered while another reference
  lives), and the descriptor and a `flock` held through it stay until a
  trigger or exit.  Since s543g the same flush reaches a lexical a sub or
  closure CAPTURES (`undef $g;` inside the sub, #5128), a GLOB handle
  (`IO::File->new`, `Symbol::gensym` + open, an fdopen alias
  `IO::Handle->new_from_fd`, `\*FH` -- a named glob the program still uses
  gets its bytes early, never wrongly; #5160), the element `delete $h{K};` /
  `delete $r->{K};` drops as a whole statement, and a handle held ONE level
  inside the hash or array an `undef $obj;` / `$obj = undef;` drops (an object
  holding its handle: Pod::Simple::HTMLBatch's `undef($page)`; at most the
  first 64 elements are looked at, no tie, method or overload is touched;
  #4794); since s543j a PACKAGE variable as well (an `our` alias, `undef
  $Foo::fh`, a `use vars` or `local`ized global; #5254); since s543m a
  container CLEARED or SHRUNK (`%h = ();`, `@a = ();`, `undef %h;`, `undef
  @a;`: the old contents, one level; a void `pop @a;` / `shift;` / `splice(@a,
  ...);`: what it takes off; #5354), an element overwritten with `undef`
  (`$h{fh} = undef;`, `$self->{fh} = undef` as a method's tail) and a sub's
  TAIL `delete $h{fh}` / `pop` / `shift` whose caller discards the value
  (#5405); the element store on any holder the clear reads (an `our`
  aggregate, a promoted file lexical, a qualified global) and under an `if` /
  `unless` modifier (the s543m review's F1); since s548b a container cleared
  THROUGH A REFERENCE (`%$self = ();`, `@$ar = ();`, `undef %$r;`, `@{
  $self->{l} } = ();`, `@{ $h{l} } = ();`: the referent's contents, one
  level; #5407).  A handle another holder still
  has is written EARLY when one holder drops it (`my $dup = $x[0]; shift
  @x;`: perl keeps the bytes buffered until `$dup` lets go) -- a flush,
  never a loss.  NOT flushed at a
  statement: a handle let go at a BLOCK EXIT (`{ my $fh = $f->openw; print
  $fh ...; }`, a method's returned handle, a `local`ized global's handle at
  its scope's end -- the moment above), a handle two levels down
  (`$o->{inner}{fh}`, a scalar ref `\$fh` in an object, a handle one level
  inside an element of a CLEARED container: `%h = (o => {fh => $fh}); %h =
  ()`, #5408), a string eval's `undef $g` on an unqualified name (#5255), an
  element two levels down overwritten (`$o->{a}{fh} = undef`,
  `$self->{list}[0] = undef`, #5406), a container cleared through a
  reference that a CALL or a deeper chain yields (`%{ f() } = ();`, `@{
  $o->{a}{l} } = ();`), through an overloaded `%{}` / `@{}`, or given a new
  non-empty list (`@$ar = (1, 2);`, the #5411 family; s548b), an explicit
  `return delete $h{fh};` (#5409), a handle that is only a temporary of its
  statement (`print { take() } ...;`, `my $n = () = take();`, #5410), a
  holder OVERWRITTEN BY ANOTHER VALUE than a literal `undef` (`$self->{fh} =
  open_next();`, `$fh = $other;`: perl closes the old handle there, #5411),
  `undef $fh if C;` / `%h = () if C;` / `%$h = () if C;` with a modifier and a TAIL drop with a
  modifier (#5412), `$_[0] = undef;` on a caller's variable (#5412); and
  the flush never releases a lock or a descriptor;
* a dropped handle's DESCRIPTOR (and a lock held through it) stays in use
  until one of the triggers or exit; only a blocking `flock` on the same file
  and running out of descriptors are triggers.  **Measured over an hour
  (s551b, the soak test, `docs/soak-test.md`):** a program that opens files
  into objects and drops them (`tools/soak/objchurn.pl`, 20 opens an
  iteration, the handle closed by the object's `DESTROY` in perl) holds
  descriptors in a sawtooth from ~15 to the soft limit (1,024) under PCL
  where perl holds 3-23; no open failed in 43.4 million, but every ~1,000th
  open runs the trigger's FULL collection -- 43,387 collections in the hour,
  12 a second -- and the program ran at 603 iterations a second against
  perl's 1,831 (0.33x; without the handles it runs at 0.64x perl, so about
  half of that gap is the trigger path);
* a lexical still IN SCOPE but never used again (a lock guard: `my $guard =
  lock_it(); work();`) looks dropped to the collector, so at a trigger PCL
  closes it too: a blocking `flock` of the SAME file proceeds where perl
  blocks on its own guard, and running out of descriptors releases every such
  guard's lock where perl's open fails.  It is never closed at a collection
  (that released a guard's lock at a random moment: Path-Tiny `locking.t`,
  s541 -- and SBCL's own finalizer did so on main for `open`-spelled guards);
* a READ-WRITE handle (`+<`, `+>`, `+>>`) closed by a trigger or at exit after
  the collector found it loses its unflushed writes (task #5003: SBCL's
  read-write buffer state cannot be read once the stream is gone);
* a PIPE handle with a child (`open my $p, "-|", …`) is not collected: the
  child is reaped at `close` or exit (perl reaps it at the drop);
* a GLOB handle made by `Symbol::gensym` -- every `IO::File->new`,
  `IO::Handle->new`, IO::Socket object -- is collected like a lexical one
  since s551c (#6521, #6522): its glob has a private name once gensym's
  stash delete ran, released when the object's last value is gone, and the
  descriptor trigger's collection then closes its IO (measured s551c: 400
  IO::File objects dropped unclosed under `ulimit -n 64`, 1,000 IO::Socket
  accepts dropped unclosed under `ulimit -n 256`: all served, a kept one still
  works; the 1754e489 base died at the 61st / 126th).  A SOCKET dropped
  unclosed (`accept(my $c, $srv); print $c ...` in a loop, a `socketpair`,
  or an IO::Socket object) is the same since s551c: its stream closes its
  descriptor when collected (#6522: the strong stream cache and SBCL's
  cancelled socket finalizer kept every socket ever read or written), and
  `socketpair` has the openers' descriptor retry since the s552 review
  (measured: 300 pairs dropped under `ulimit -n 64`, perl = tree; the
  ad838cc9 base died at the 30th).  **Measured before
  that (s551b, the soak test, `docs/soak-test.md`):** a server that takes
  connections with `$srv->accept` and lets each socket leave its block
  without `close` (perl closes it there) ran out of descriptors:
  `tools/soak/server.pl --mode scope` at 200 connections a second reached
  1,007 descriptors in 5.5 s and then every `accept` failed "Too many open
  files" -- the trigger's full collection (~48 a second) freed nothing it
  could close -- until the program gave up at 26 s (perl: 36,001 connections
  in 3 minutes, 4 descriptors).  The descriptors of such a server now follow
  the sawtooth of the bullet above (up to the soft limit, then a trigger);
  `close $c` (`--mode close`) holds them flat.  A glob handle named in source
  (`open(FH, ...)`, `\*FH`) stays open until exit, as in perl (the stash
  holds it); one whose glob a stash delete removed more than 16 glob values
  after the glob was made (a hand-written gensym that builds globs in
  between) stays open until exit too (its bytes are written at an `undef
  $x;` statement, above);
* `$.` keeps a dropped last-read handle's count until a trigger (perl: undef
  as soon as the handle is freed);
* the collector is CONSERVATIVE: a stale word on a stack can keep a dropped
  handle alive through a collection, and then the old behaviour holds (the
  lock is kept, the descriptor stays used).  Measured s540c: it found the
  dropped handle in 10 of 10 runs of each of Path-Tiny's three
  `input_output*.t` files and of the plain-Perl reduction;
* a `fork` while a dropped handle's descriptor is still open copies it, and
  any `flock` held through it, into the child: a child's `LOCK_NB` lock of
  that file fails, and a child's BLOCKING lock while the parent waits for the
  child deadlocks (task #5004; perl closed the handle at the drop).

**Owner:** #2006 (the moment: refcount semantics are #2370's, parked);
#5003 (read-write buffers); #5004 (fork after a dropped lock).

Example: ``sub op { open my $h, '>', $_[0] or die; $h } { my $h = op("e.txt"); print $h "data\n" } print -s "e.txt", "\n";`` -- first differing line: perl `5`, PCL `0`.

---

<a id="ns-dirhandle-snapshot"></a>
## A dirhandle holds no descriptor: `fileno $dh` is undef, and the listing is read at `opendir`

**Perl behaviour:** `opendir` keeps a `DIR*` open for the handle's life.
`fileno $dh` is its dirfd (Linux), `-d $dh` / `stat $dh` fstat it, and
`readdir` / `rewinddir` read the directory as it is NOW: a file created after
`opendir` is seen by a later `readdir` (filesystem-dependent) and always after
`rewinddir`.

**PCL behaviour (task #5123, measured s543n):** `opendir` reads the whole
listing with readdir(3) and closes the `DIR*` at once; the handle is a record
holding that snapshot and the directory's path (`docs/ir-spec.md` 7.5a, task
#5082).  So `fileno $dh` is undef (an open handle that answers like a closed
one), a stat / filetest of the handle answers through the remembered PATH
(the same file unless the directory was renamed or removed meanwhile; task
#1048), and `readdir` / `telldir` / `seekdir` / `rewinddir` index the
snapshot: an entry created after `opendir` is never listed (perl: `02 sees a
b`, `03 after rewind a b`; PCL: `a`, `a`).  Keeping the `DIR*` would need
`dirfd(3)` (sb-posix has none: a foreign call) and a descriptor per open
dirhandle that a DROPPED dirhandle would leak -- the #2006 collector closes
dropped STREAMS only.  The record gaining an fd is not enough, so it is left.

**Owner:** #5123.

Example: ``opendir my $d, '.'; print defined fileno $d ? "fd\n" : "undef\n";`` -- first differing line: perl `fd`, PCL `undef`.

---

<a id="ns-utime-handle-path"></a>
## `utime` on a filehandle whose file was renamed or removed since its open

**Perl behaviour:** a FILEHANDLE in `utime`'s list (a lexical, a glob, a glob
reference) is futimes(2) on its descriptor, so it sets the times of the open
file whatever has happened to its name since.

**PCL behaviour (task #3451, s543n):** sb-posix has no futimes, so PCL sets
the times through the PATH the handle was opened on -- and only while that
path still names the descriptor's file (stat's device and inode equal
fstat's).  A file renamed, removed or replaced since the open is not touched:
the element counts as a failure (`$!` ENOENT) and `PCL: utime: a filehandle
whose file was renamed, removed or replaced since its open is not
implemented` is said on stderr once.  Every other answer is perl's (the
count, a closed handle's EBADF, a later flush moving the time on).  The full
fix is a foreign call (`futimens(fd, times)` on Linux and macOS 10.13+; the
`timespec` pair with `UTIME_NOW` for `utime undef, undef`), a platform change
that ships only with the install matrix and a macOS leg.

**Owner:** #3451.

Example: ``open my $f, '>', 'ut1'; rename 'ut1', 'ut2'; print utime(1000, 1000, $f), "\n"; print +(stat 'ut2')[9] == 1000 ? "set\n" : "not set\n"; open my $g, '>', 'ut3'; print utime(1000, 1000, $g), " ", (stat 'ut3')[9], "\n";`` -- first differing line: perl `1`, PCL `0`.

---

<a id="ns-utime-own-undef"></a>
## `utime` with perl's own undef handed over by a rare form sets the epoch

**Perl behaviour:** `utime` sets the present time when both times are perl's OWN
undef (the one shared value), however it got there; any other undefined time is 0.

**PCL behaviour (task #5760, s556o):** the operand's FORM decides (ir-spec, "What
`utime` answers").  Not seen, so the file gets the time 0 (1970) where perl sets
the present time: a SLICE of missing keys (`utime(@o{qw(a m)}, $f)`) or of `@_`,
the holes of an array (`$#t = 1; utime(@t, $f)`), `do { undef }`,
`scalar(undef)`, `(undef) x 2`, and an `@_` handed through TWO subs
(`sub a { b(@_) } sub b { utime(@_) }`).  The other way round, a sub's returned
undef that arrives in a wrapper's `@_` reads as a literal one.  The warnings
("Use of uninitialized value in utime") are ns-warnings.

**Rationale:** as ns-open-own-undef: seeing them needs a mark on every undefined
value.

Example: ``open my $o, '>', 'uo1'; close $o; my %h; utime(@h{'a', 'm'}, 'uo1'); print +(stat 'uo1')[9] > 1000 ? "now\n" : "epoch\n"; unlink 'uo1';`` -- first differing line: perl `now`, PCL `epoch`.

---

<a id="ns-open-own-undef"></a>
## `open FH, MODE, undef`: four rare ways perl's own undef reaches `open` unseen

**Perl behaviour:** the three-argument `open` makes its anonymous temporary file
when the file name is perl's OWN undef (the one shared value), however it got
there; any other undefined name is the file `""` and the open fails.

**PCL behaviour (task #8587, s556f):** the operand's FORM decides (ir-spec,
"WHICH undefined file name"): the literal `undef`, an element that does not
exist, `shift` or `pop` of an empty array, and `?:`, `||`, `//` over these.  Not
seen, so the open FAILS with ENOENT where perl opens the temporary file (loud:
the program's `or die` runs): `scalar(undef)`, `do { undef }`, `$_[0]` or `shift`
in a sub that was passed a literal `undef`, and a slice `@h{'k'}` of a missing
key.  Beside it: a DUP mode (`<&`, `>&`, `>&=`) given an undefined VARIABLE fails
with EBADF where perl dies "Can't use an undefined value as filehandle
reference", and `<:nosuch` with a literal `undef` fails where perl opens.

**Rationale:** no program held in the samples, the board or perl's library writes
one of them; seeing them needs a mark on every undefined value.

Example: ``print open(my $fh, '+>', scalar(undef)) ? "opened\n" : "failed\n";`` -- first differing line: perl `opened`, PCL `failed`.

---

<a id="ns-reopen-through-copy"></a>
## Re-opening a LEXICAL filehandle through a COPY of it re-opens the copy only

**Perl behaviour:** `open my $fh` stores a reference to a GLOB, so a copy
(`my $c = $fh`, a hash value, a `my ($h) = @_` parameter) is the SAME glob:
`close $fh; open $c, ...` re-opens the handle every holder sees (`$c == $fh`,
`<$fh>` reads the new file).  The same holds for a dirhandle.

**PCL behaviour (task #5121, measured s543n):** a lexical handle's variable
holds the handle (the stream, or the dirhandle record) itself, so an opener
installs a NEW one into the variable it was given and the other holders keep
the old, closed one (`new`, `undef` where perl says `same`, `b1`).  Right
already, because their holder is a GLOB: `IO::File` / `IO::Handle` objects
(`$io->close; $io->open(...)`, `->fdopen`), `Symbol::gensym`, `\*FH`, and a
re-open through an alias (`open $_[0], ...`).  Measured s543n: no raw-copy
re-open in the 30 board dists' 1,242 files, the everyday corpus, perl-tests
or perl's own 755 core modules (every param-copy open there is on a glob
object).  Making the lexical handle a shared glob is a REPRESENTATION change
(every print would resolve through it) and is left for a ruling.

**Owner:** #5121.

Example: ``open my $fh, '<', '/dev/null'; my $c = $fh; close $fh; open $c, '<', '/dev/null'; print $c == $fh ? "same\n" : "new\n";`` -- first differing line: perl `same`, PCL `new`.

---

<a id="ns-lazy-arg-eval"></a>
## Lazy argument evaluation / `$SIG{__WARN__}` side effects during argument build

**Perl behaviour:** In Perl, function arguments are evaluated left-to-right.  If evaluating
one argument triggers a `$SIG{__WARN__}` handler that modifies a variable that appears in a
later argument, the later argument sees the modified value.

Example from `join.t` tests 9–10:
```perl
my $s = ':';
$SIG{__WARN__} = sub { $s = '-' };
# Each undef element warns; $s changes after the first warn;
# subsequent elements are joined with '-', not ':'.
is join($s, undef, undef, undef), "-";
```

**PCL behaviour (narrowed, audit s555n):** `join` reads its separator as perl does, since the
warning is raised inside it: the example above is perl's.  Left: an argument list or a
concatenation in which a `__WARN__` handler, run for one operand, writes a LATER one --
`sprintf("%s%s%s", $u, $g, $g)` and `"" . $u . $g` use the old `$g`.

**Rationale:** CL function calls are strict (not lazy).  Replicating Perl's left-to-right
side-effect semantics would require thunk-wrapping every argument and forcing them one at a
time inside the function — a pervasive change to calling convention with essentially zero
benefit for real CPAN code (no module intentionally modifies its own separator mid-join).

**Affected tests:** `perl-tests/join.t` tests 9–10.  Do not attempt to fix these —
the fix requires a fundamentally different argument-passing model.

---

<a id="ns-refaliasing"></a> <!-- RETIRED -->
## Ref aliasing (`use feature 'refaliasing'`)  — IMPLEMENTED s396 (#325)

> **NO LONGER A LIMITATION for the assignment forms.**  `\$x = \$y`,
> `\my $x = \$y` (and the `@`/`%` spellings), `our \$T = \$::TODO`,
> `\$h{k} = \$v` / `\$a[i] = \$v`, `\&c = \&d`, the list spellings
> `(\$x) = @_` / `\($x) = @_` / `\(my $p) = @_` / `\my($s) = @_`, and the
> FOREACH spellings `for \my %e (@list)` / `for \%::a (@list)` all alias,
> probed row-for-row against perl 5.40.3.  Guard: `Pl/t/refaliasing-01.t`.
>
> The mechanism is one arm in `p-setf`'s place dispatch: a `\`-cast lvalue
> REBINDS THE NAME'S STORAGE to the right-hand referent, which in PCL's model
> is exactly "both names now hold the same box / vector / hash-table".  Before
> it, four of the six spellings were **silent wrong** (the write landed in a
> throwaway ref box) and two were hard refusals.

**What is still missing** (each its own cause, none of them the alias itself):

- **`my \$x` in RVALUE position** (`is \$x, my \$y, …`) — the declarator as an
  expression whose value is a ref.  `t/op/decl-refs.t` is mostly this plus
  diagnostics.
- **the feature-gating diagnostics** — `Experimental aliasing via reference not
  enabled` when the feature is off, and the `Aliasing via reference is
  experimental` warning when it is on.  PCL accepts the syntax unconditionally
  and warns for neither; 135 of `t/op/decl-refs.t`'s rows are exactly these.
  Same family as the general `use warnings` model (task #221).
- **`\state @a = [1..3]`** — blocked by the pre-existing non-scalar `state`
  outside a named sub refusal (#314 family F-F), not by aliasing.  Blocks
  `t/op/lvref.t` (s545a: the file's FIRST stop is now the refaliased slice
  `\(@a[0,1]) = ...`, the rule-12 die at transpile time).

**Affected tests:**
- `perl-tests/substr.t` — last block (`{ # [perl #132527] ... }`) commented out (1 test)
- `perl-tests/aassign.t` — blocks at lines 124–175 and 284 use refaliasing
- `perl-tests/each.t` — block at lines 319–320 uses refaliasing

Example: ``no feature 'refaliasing'; my $y = 1; print eval('\my $w = \$y; 1') ? "accepted\n" : "rejected\n";`` -- first differing line: perl `rejected`, PCL `accepted`.

<a id="ns-declared-refs"></a>
### Declared references (`use feature 'declared_refs'`) — IN since s545a (#332)

(ir-spec §2b.2.)  perl defines `my \X` as `\my X`, and PCL lowers it so:
`my \$x = \$y`, `my \@a = \@b`, `my \%h = \%g`, `my \($a, $b) = (\$p, \$q)`,
`my (\$a, @b, $c) = ...`, `our \@o = \@y`, `for my \%h (...)`, and the list
spellings `\my ($a, $b) = LIST` / `\($a, $b) = LIST` / `\(my $a, my $b) = LIST`
(they died "Assigned value is not a SCALAR reference": the right side was taken
in scalar context) all alias as perl's do; a closure, a string eval and a loop
see the declared variable as they see any `my`.  LISTED, rare:
- `state \$x = REF` and `local \$x = REF` — perl's own `\state $x` / `\local
  $x` spelling works in PCL; this one is REFUSED at its statement (a trappable
  run-time die: "a declared reference after `state` / `local` is not
  supported").  Before s545a `local \$x = \$y` STORED the reference in `$x`
  (silent) and `state \$x` refused the whole file;
- a declared reference through TWO backslashes in an expression
  (`$r = my \\$i`) and an EMBEDDED `state \$a` (`my $r = state \$a`) declare
  nothing: the name is the package variable (perl's `t/op/decl-refs.t` rows
  161 182 203 and 209-219);
- `\my (@x) = \(my @w = (5, 6))` — a refgen over a parenthesised LIST
  ASSIGNMENT on the right dies "not a SCALAR reference" (perl: the elements of
  @w); `\(@y)` / `\(LIST)` there work;
- what perl refuses at compile time (`\(%h) = ...`, `\local(@a) = ...`): PCL
  refuses the first at transpile time and RUNS the second (it aliases the
  elements of `@a` itself, never a temporary).

Example: ``use feature qw(refaliasing declared_refs state); no warnings; my $y = 5; eval { state \$s = \$y; print "$s\n"; 1 } or print "died: $@";`` -- first differing line: perl `5`, PCL `died: PCL: a declared reference after 'state' is not supported (write '\state...`.


---

<a id="ns-perl-internals-readouts"></a>
## Readouts of perl's own internals: `B::` optree inspection, `re::optimization`, `XS::APItest`

**What this covers:** test code that inspects perl's IMPLEMENTATION rather than
the language perl implements — the optree its compiler built and the decisions
it made while building it, the regex engine's optimizer state, the SV-level
bookkeeping XS sees.  These are not observable Perl SEMANTICS: two conforming
implementations of the language can disagree on every one of them and both be
right.  PCL compiles to Common Lisp and matches with cl-ppcre, so there is no
answer it could give that would be *perl's* answer.

**What would lift it:** nothing.  PCL has no perl optree, no perl SV, and a
different regex optimizer, so the only way to report these numbers would be to
reimplement perl's compiler and matcher alongside PCL's own purely so a test
file could inspect them.  This section is where a registration goes when it is
unfixable by construction rather than merely unimplemented — a module PCL could
one day shim (IPC::SysV, XS::APItest's *language* surface) is ordinary
not-implemented and gets its own entry instead.

**Counting the class:** every suite registration that cites *this section name*
is a member, so `grep -c 'Readouts of perl.s own internals'
baselines/perl-suite-expected.tsv` IS the population (ruled s397,
`docs/fable-answers-s396.md` §4).

Example: ``use B; print eval { B::svref_2object(sub { 1 })->ROOT->name } // "died: $@", "\n";`` -- first differing line: perl `leavesub`, PCL `died: B::OP::name is not supported by PCL (PCL has no op tree; see docs/not-s...`.

<a id="ns-re-optimization"></a>
### `re::optimization` — the regex engine's internal optimizer report

`re::optimization($qr)` (XS, in perl's `re` module) returns a hashref
describing what perl's regex COMPILER decided about a pattern: `minlen`,
`minlenret`, the `anchored` and `floating` substrings with their offsets and
utf8-ness, `noscan`, `isall`, `skip`, `implicit`, the anchor flags
(`SBOL`/`MBOL`/`GPOS`) and the start-class (`stclass`).  PCL: absent —
`t/re/opt.t` dies `undef-fn: re::optimization`.  cl-ppcre's optimizer is a
different program making different decisions.

**Affected tests:** `t/re/opt.t` (639 rows).  Registered XDIFF.  Found s396
while implementing refaliasing: the file's ONLY blocker had been the
`our \$TODO = \$::TODO` on line 46, and task #325 sized its 639 rows as
reachable on that basis — with the declaration lowering fixed, the file
transpiles and runs, and this is what it hits instead.

Example: ``use re; print eval { my $o = re::optimization(qr/abc/); $o->{minlen} } // "died $@", "\n";`` -- first differing line: perl `3`, PCL `died Undefined subroutine &re::optimization called at x.pl line 1.`.

<a id="ns-constant-folding-readout"></a>
### Constant-folding / inlinability and the `:method` attribute readout

`t/op/const-optree.t` asks, for ~40 spellings of `sub () { … }`, whether
*perl's compiler* turned the sub into an inlinable constant, and whether the
`:method` attribute was recorded.  Neither is asked directly: inlinability is
read out of the exact wording of a redefinition warning (`Constant subroutine
… redefined` vs `Subroutine … redefined`), and `:method` out of whether
`use warnings 'ambiguous'` produced `Ambiguous call resolved as CORE::time()`.
Both are diagnostics ABOUT an optree PCL does not build.

**That file IS registered, since s408 — and only since then.**  The s397
ruling authorised registering it on the premise that *every* diverging row is
such a readout; the per-row read the bar demands said otherwise, and the four
rows that were NOT readouts were a real fix target that a registration would
have silenced.  #337 fixed them, a fresh per-row read of all 58 that remain
confirmed the file is now fully explained (28 inlinable + 25 `:method` = this
section, 5 RT 134138 = §Error compatibility for invalid Perl input), and the
row was added with both reasons.  Keep the history below: it is the worked
example of why the bar is per-row and all-or-nothing.

Of the **62** diverging rows at the s399 reading:

* **53** are the internals readouts above (28 `… is/is not inlinable`,
  25 `… has (no) :method attribute`) — this section;
* **5** are `… now throws exception (RT 134138)`: perl REJECTS
  `sub () { $x }` when `$x` is modified elsewhere ("Constants from lexical
  variables potentially modified elsewhere are no longer permitted"), PCL
  compiles it and closes over `$x` — §Error compatibility for invalid Perl
  input (CLAUDE.md §9), a different blessed class;
* **4** were `retval of my sub …` — a REAL FIX TARGET, not a readout: PCL
  compiled `my sub x () { 8 }` as a PACKAGE sub, so two lexical subs of the
  same name in different scopes clobbered each other and every `\&x` resolved
  to the last one (probed: `sub { my sub x () {8} \&x }` and
  `sub { my sub x () {3} \&x }` give perl `8 3`, PCL `3 3` — silent wrong).
  **Task #337, FIXED s408** — the file went 86/62 → 90/58, and those four rows
  are why it could not be registered for nine sessions.

All-or-nothing (the `baselines/perl-suite-expected.tsv` header rule): those four
kept the file UNEXPLAINED, because a registration would have silenced them.

Example: ``use warnings; local $SIG{__WARN__} = sub { print "W: $_[0]" }; sub c1 () { 5 } eval 'no strict; *{"c1"} = sub () { 6 }; 1'; print "end\n";`` -- first differing line: perl `W: Constant subroutine main::c1 redefined at (eval 1) line 1.`, PCL `end`.

---

<a id="ns-triple-deref"></a> <!-- RETIRED -->
## Triple (and higher) dereference without braces: `$$$ref`  — RESOLVED s390 (#305)

> **NO LONGER A LIMITATION**, in code (s390, #305) or in a string, a here-doc or a
> pattern (s555m, #7570).  Left: `++`, `--`, `chomp`, `chop`, a foreach alias and an
> `@_` alias of `$$$r` change a copy (#7571), and a `$` run that ends in the PID
> itself, `"x$$$ y"` (#7650, rare).
> `$$$ref`, `$$$$ref`, the arrow forms
> (`$$$rrr->{k}`), the no-arrow element forms (`$$$rr{k}`) and the
> mixed-sigil runs (`@$$arr[0,1]`, `%$$hrr{"a"}`) all work and are probed
> byte-identical to perl.  The PPI mis-lex is repaired by ONE token pre-pass,
> `Pl::PExpr::_split_pid_magic_cast_run`; see `docs/ppi-upstream-bugs.md` §1.
> Bare `$$` is still the PID (guarded).  The rationale below is kept as the
> record of why it was deferred — note it proposed a fragile SOURCE rewrite in
> `_preprocess_source`; the fix that worked is a TOKEN-stream repair instead.

**Perl behaviour:** `$$$ref` is a triple dereference: Perl parses it as
`${$$ref}` — dereference `$$ref` (which is itself a scalar ref), then
dereference the result.

**PCL behaviour:** The `$$$ref` syntax does not work.  PPI — the Perl parser
PCL relies on — tokenizes `$$$ref` as the two-token sequence `$$` (the special
PID variable) followed by `$ref`, rather than as a triple dereference.  PCL
therefore generates incorrect code and typically emits a PARSE ERROR.

**Workaround:** Write the explicit block form `${$$ref}`, which PPI tokenizes
correctly and PCL handles:

```perl
my $y = 42;
my $r  = \$y;
my $rr = \$r;
print ${$$rr};   # prints 42 — works in PCL
print $$$rr;     # PARSE ERROR in PCL — use block form above
```

**Rationale:** This is a PPI tokenizer limitation, not a PCL semantic gap.
Fixing it would require either patching PPI or adding a pre-processing pass
in `Pl/Parser.pm`'s `_preprocess_source()` to rewrite `$$$var` → `${$$var}`
before PPI sees the source.  That rewrite is fragile (e.g. `$$\$ref` is not
the same) and `$$$var` is extremely rare in real code; `${$$var}` is the
idiomatic form taught in Perl documentation.

**Affected tests:** `perl-tests/test_ref_pass.t` (removed; the `${$$ref}` form
is covered by `Pl/t/transpile-test-02.t`).

---

<a id="ns-string-eval-context"></a>
## Context propagation into string eval

**NOT a limitation any more (audit s555n).**  A string eval has its caller's
context in void, scalar and list.  Rows keyed here are owned by
[ns-warnings](#ns-warnings) and #1460.  The text below is history.

> **Update (s510c, #2800): the VOID-context gap below is FIXED** -- `eval STRING` is
> bound by its own static context exactly as `eval BLOCK` is, so `eval $code;` reports
> `V` (t/op/wantarray.t 28/0, t/op/eval.t's two void rows, t/op/kvhslice.t's
> `scalar eval "%h{...}"`).  What still cites this section is the warnings half (#221)
> and eval.t row 10/99 (#1460).

> **Update (session 250): lexical *variable* capture is now IMPLEMENTED** — the
> eval'd code reads and writes the enclosing scope's `my` lexicals, and closures
> built inside the eval close over them (see
> [`docs/eval-lexical-capture.md`](eval-lexical-capture.md)). This section is now
> scoped to the remaining gap: propagation of the *calling context*
> (`wantarray()` / scalar-vs-list), which is still deferred.

**Perl behaviour:** `eval "code"` inherits the calling context.  Code inside the string
eval can call `wantarray()` and get the correct answer; built-ins such as `%hash{keys}`
emit a warning when the eval is called in scalar context (e.g. `scalar eval '...'` or
`my $v = eval '...'`).

**PCL behaviour (corrected s319 — MEASURED, the previous text overstated the gap):**
`p-eval` calls the `pl2cl` subprocess to transpile the string, then calls `(load ...)`
in the same SBCL process.  Because `*wantarray*` is a CL dynamic variable, `(load ...)`
inherits whatever dynamic binding is in scope at the call site — and that turns out to
be enough for two of the three contexts.  PCL still emits no explicit
`(let ((*wantarray* ctx)) (p-eval ...))` wrapper, so what actually happens is:

| call site | perl | PCL | |
|---|---|---|---|
| `eval $code;` (void) | `V` | **`S`** | **WRONG — the only real gap** |
| `my $s = eval $code;` (scalar) | `S` | `S` | correct (inherits the ambient scalar binding) |
| `my @l = eval $code;` (list) | `A` | `A` | correct (inherits the list binding) |

So `wantarray()` inside a string eval IS reliable in scalar and list context; the
remaining divergence is that a **void-context** eval reports scalar, because nothing
binds `*wantarray*` to `:void` at a void call site and the ambient binding is `nil`
(= scalar).  Context-sensitive behaviour keyed on void-ness (e.g. warnings that only
fire in non-void context) therefore still misfires.

Probe: `t/op/wantarray.t` (the `$qcontext` block, ~line 44) — one failing row out of 28.
Tracked as a fix target, NOT a permanent limitation; it is gated behind the VOID_CTX
sub-body-wrap regression named in CLAUDE.md §8, which must be fixed before further
wantarray work.

**Path to fix:** Once `docs/ast-annotation-plan.md` is implemented, `gen_funcall` can
detect `eval "string"` calls annotated with a context and emit:

```lisp
(let ((*wantarray* nil))   ; or t / :void
  (p-eval ...))
```

This would propagate context through `(load ...)` correctly, since dynamic bindings cross
`load` boundaries within the same process.

**Affected tests:** `perl-tests/kvhslice.t` tests 9–12 and 25–28 (scalar-context warning
via `scalar eval '...'`); any test in other files that relies on `wantarray()` returning a
meaningful value inside `eval "string"`.

---

<a id="ns-env-tz"></a>
## Runtime `$ENV{TZ}` changes not reflected in `localtime`

**NOT a limitation any more (audit s555n).**  `localtime` and `mktime` follow
`$ENV{TZ}` at run time.  What differs is the zone NAME: strftime `%Z` gives
`UTC+09` where perl gives `JST` (#5042).  The text below is history.

**Perl behaviour:** Changing `$ENV{TZ}` at runtime causes subsequent `localtime` calls to use
the new timezone, because Perl calls `tzset()` (or equivalent) after each `$ENV{TZ}` assignment.

**PCL behaviour:** `p-localtime` uses CL's `decode-universal-time`, which reads the system timezone
at load time and does not re-query the C library's `TZ` environment variable on subsequent calls.
Setting `$ENV{TZ} = "GMT+5"` has no effect on results returned by subsequent `localtime` calls.

**Rationale:** CL's `decode-universal-time` is a portable abstraction that does not expose the
underlying `tzset()` call.  Implementing this correctly would require FFI to `tzset()` and
re-reading SBCL's timezone offset on every `localtime` call — not worth the complexity for code
that rarely changes TZ at runtime.

**Affected tests:** `perl-tests/time.t` test 7 — commented out and replaced with `ok(1, 'SKIP: ...')`.

<a id="ns-hash-bucket-stats"></a>
## `Hash::Util` bucket statistics

**Perl behaviour:** `Hash::Util::bucket_ratio(\%h)` returns a string like `"3/8"` describing
how many hash buckets are used vs. available.  `Hash::Util::num_buckets`, `bucket_array`, and
`bucket_stats` expose similar internal CL-level metrics.  `perl-tests/hash.t` uses these in the
`torture_hash` / `validate_hash` routines to verify hash bucket behaviour across insertions and
deletions.

**PCL behaviour (corrected, audit s555n):** the functions exist (`lib/Hash/Util.pm`) and answer
placeholders, announced once on STDERR; `bucket_stats` answers the empty list.  CL hash tables
have completely opaque internals — there is no API for querying bucket count or fill ratio.
See also [ns-hash-util](#ns-hash-util).

**Rationale:** No CPAN module in scope depends on `Hash::Util` bucket statistics; they exist only
for Perl's own internal test suite.  Replicating them would require either maintaining a parallel
bucket-metadata table alongside every CL hash table (high cost) or forking SBCL's hash
implementation (not feasible).

**Affected tests:** `perl-tests/hash.t` — the `validate_hash` / `torture_hash` calls (originally
~225 tests) are commented out.  Remaining failures in `hash.t` are DESTROY-via-GC and tie/weak-ref
tests, also documented as not-supported.

<a id="ns-max-nested-eval-begin"></a>
## `${^MAX_NESTED_EVAL_BEGIN_BLOCKS}`

**Perl behaviour:** This special variable (introduced in Perl 5.38) controls the maximum number
of nested `BEGIN` blocks allowed inside `eval "string"`.  Setting it to 0 prevents any `BEGIN`
blocks from running inside string eval; higher values limit nesting depth.

**PCL behaviour (corrected, audit s555n):** Not implemented.  The variable can be set and has no
effect: nested `BEGIN` blocks are not limited, and nothing says so (#7573).

**Rationale:** This is a very new, rarely-used safety valve for deeply nested `eval` in
adversarial code.  No CPAN module in scope uses it.

**Affected tests:** `perl-tests/eval.t` — the block using `${^MAX_NESTED_EVAL_BEGIN_BLOCKS}`
is commented out (6 tests).

<a id="ns-tied-hash-scalar"></a>
## A tied hash with no `SCALAR` method, in scalar context, when it is empty (s547a, listed rare)

**Perl behaviour:** `scalar(%h)` of a tied hash whose class has no `SCALAR`
method asks `FIRSTKEY`: a key gives 1, none gives perl's false, the empty
string -- `print "[", scalar(%h), "]"` prints `[]`.

**PCL behaviour:** the same answer as a number: `[0]` for the empty tied hash
(`[1]` with a key, as perl).  As a boolean (`if (%h)`) both are false; the
difference shows only when the count is printed or compared as a string.

The same family (s553c, listed rare): `if (keys %tied)` -- `keys` of a tied
hash as a BOOLEAN -- asks the class's `SCALAR` method in perl, where PCL walks
the keys with `FIRSTKEY` / `NEXTKEY` (as both do for the number,
`my $n = keys %tied`).  The truth differs only for a class whose `SCALAR`
disagrees with its keys.

**Rationale:** listed by the census rule (rare: printing the scalar value of
an empty tied hash; one CPAN-R distribution, Hash-Type's `t/04_nested_each.t`,
which prints it).  A class with `SCALAR` gets its method's answer.

Example: ``package S; require Tie::Hash; our @ISA = 'Tie::StdHash'; sub SCALAR { 0 } package main; tie my %s, 'S'; $s{a} = 1; print %s ? "true\n" : "false\n"; print scalar(keys %s) ? "keys\n" : "none\n"; if (keys %s) { print "T\n" } else { print "F\n" }`` -- first differing line: perl `none`, PCL `keys`.

<a id="ns-tied-inc"></a>
## A tied `@INC` (s551e, listed rare)

**Perl behaviour:** `tie @INC, 'Tie::StdArray'; @INC = ('./d', @orig);
require TiMod;` searches the tied array's elements (FETCHSIZE / FETCH):
`./d/TiMod.pm` loads.

**PCL behaviour:** the tie answers reads of `@INC` from Perl code
(`$INC[0]` is `./d`), but `require` / `use` / `do FILE` search PCL's own
`@INC` vector, which the tie leaves empty: `Can't locate TiMod.pm in @INC
(@INC contains: )`.

**Rationale:** listed by the census rule (rare: nobody ties `@INC` outside
perl's own t/op/inccode-tie.t, which reaches its first `require` only since
s551e's #6306 and stops there after 1 of 89 rows).

Example: ``use Tie::Array; BEGIN { mkdir 'ti'; open my $f, '>', 'ti/TiMod.pm'; print $f "package TiMod; 1;"; close $f } tie @INC, 'Tie::StdArray'; @INC = ('./ti'); print eval { require TiMod; "loaded" } // "died: $@", "\n";`` -- first differing line: perl `loaded`, PCL `died: Can't locate TiMod.pm in @INC (@INC contains: ) at x.pl line 1.`.

<a id="ns-tie-filehandle"></a>
## `tie` on a filehandle  [IMPLEMENTED s514d (task #2590); what is left]

`tie *FH, 'T'`, `tie *STDOUT, 'T'`, `tie *$fh, 'T'` work: TIEHANDLE, and from
then on print / say / printf / readline / read / sysread / syswrite / getc /
eof / close / binmode / fileno / seek / tell / open dispatch to the methods,
`tied` / `untie` answer, and `warn` reaches a tied STDERR (the table and the
measurement are [`tie-aggregates.md`](tie-aggregates.md) §7).  `tie` on a
SCALAR, an ARRAY and a HASH work too (§1-§6 there).  An operand of no tieable
kind is still announced, named by its type:

```
PCL: tie: an operand of type <type> (class T) — it is left untied
```

**What is left:**

* A builtin with no tie dispatch that reaches the placeholder of an UNOPENED
  tied glob (format `write`, `truncate`, `flock`, a filetest) dies naming the
  operation (`PCL: a write on a tied filehandle is not dispatched to its tie
  object`) instead of writing nowhere (rule 12).  perl calls no method for
  these either.
* `local *FH` undoes a tie made inside its scope, but does not otherwise
  localize a glob's IO slot (pre-existing).
* `UNTIE` receives no reference-count argument (as for the tied aggregates).

**Also not done, by ruling:**

* **DESTROY** of a tie object is never called (USER ruling, permanent):
  `t/op/tiearray.t`'s three "... freed" rows fail for it.
* The tied-aggregate LOG differences (an extra or a missing `FETCHSIZE` /
  `FETCH` in six named shapes, results identical) are listed in
  [`tie-aggregates.md`](tie-aggregates.md) §4.
* Refaliasing INTO a tied container (`\(@tied) = LIST`, `\$tied{k} = REF`,
  `\$tied[i] = REF`) dies `PCL: refaliasing ... on a tied ARRAY/HASH is not
  supported` (rule 12: it has no tied form).

**History.**  s320 made the old ARRAY / HASH / filehandle drop LOUD (it had
been silent); s473h measured that `t/op/tiearray.t`'s 20 missing rows were
this entry (#1429's `$NEGATIVE_INDICES`); s501 designed the aggregate half and
s501t built it (tiearray.t 26/29 -> see the session log).

Example: ``package T; sub TIEHANDLE { bless [] } sub DESTROY { print STDOUT "destroyed\n" } package main; tie *FH, 'T'; untie *FH; print "end\n";`` -- first differing line: perl `destroyed`, PCL `end`.

<a id="ns-sparse-arrays"></a>
## Sparse arrays (holes), element aliasing, and SV identity

**Perl behaviour:** A Perl array can have *holes* — index positions that have never
been assigned, which `exists $a[$i]` reports as false and which are distinct from an
element explicitly set to `undef`.  Holes survive being passed to a sub, sliced, or
iterated, and `map`/copy-assignment do not vivify them.  Separately, every array
element is an SV with its own identity: `\$_[0]` aliases the caller's element (so
`\$_[0] == \undef` holds for the shared `&PL_sv_undef`), and reading/refgen of a
not-yet-existing element can lazily create it as a *defelem* magical lvalue.

**PCL behaviour (updated s316e):** A PCL array is a CL adjustable vector of boxes
with `nil` for holes.  **Hole ALIASING is now implemented** as *lazy defelem-lite*
(`%p-defelem-box`, task #127): when foreach/grep/map/`@_` flattening visits a hole
slot it binds a box whose `p-magic-cell` (`:kind :defelem`) reads undef, stays
non-`exists`, and on first WRITE de-magics itself, stores itself into the source
slot, and re-dispatches through `box-set`.  So `for (@a) { $_ = 2 }`,
`grep { $_ = 5 } @a` and `$_[$i] = 5` vivify like perl, read-only iteration does
NOT vivify, and a hole passed to a sub keeps its position in `@_`.  Still
unsupported: per-element SV identity (`\$_[0] == \undef`, the shared read-only
`&PL_sv_undef`), hole-vs-real `exists` after a whole-array COPY (`my @b = @a`
keeps holes where perl vivifies on copy), general `@_` aliasing of NON-hole
elements, and position tracking through `unshift`/`splice` of a live alias.

**Rationale (remaining gaps):** Full defelem/SV-identity requires Perl's SV/refcount
lifecycle — a pervasive change to the box/vector model for behaviour real CPAN code
does not rely on.

> **History:** an eager hole-flagged-box sketch (s295b) was rejected 2026-07-19
> as a hot-path tax (a value sentinel costs every `unbox`, clear-on-write costs
> every `box-set`).  The s316e implementation avoids those placements: it rides
> the magic-cell dispatch that `unbox`/`box-set`/`box-nv`/`box-sv` already
> perform for arylen/`\substr`, creates boxes only for hole slots actually
> visited by a flattening, and never stores a still-magic box into an array
> (the setter de-magics before vivifying).  New hot-path cost is one `null`
> test per flattened element and one `p-magic-cell-p` test in
> `p-aref-unbox-elem`; the exec bench is unchanged (arrhash 0.268s before and
> after, s316e).  Beneficiary: run/fresh_perl.t cases 29/30 and the CPAN
> `for (@a) { $_ = … }` initialization idiom, which silently skipped holes.

**Affected tests:** `perl-tests/array.t` — `&PL_sv_undef` exists/identity, `undef
preserves identity`, `@_ alias to nonexistent elem`, and the holes-through-subs
position rows (registered in `cl/skip-registry.lisp`; the two `lazy element
creation` rows were DROPPED s316e — they pass under defelem-lite).  The
non-creatable negative-index case `$a[-1] = 0` is **no longer covered here**: it
left the registry in s471a because PCL now dies perl's `Modification of
non-creatable array value attempted, subscript -N` on every lvalue use of a
below-start subscript (#1273).  It was never "invalid Perl" either — it is valid
Perl that dies at run time.  The `@_`-alias spelling of the same death (`error
when setting alias to …`) left it in s555w: the alias carries the subscript and
dies at the first write, as perl's does (#1306).

**NOT covered here (still fix targets):** arylen magic (`\$#array`, freed-array length,
`arylen_p`) and the `map +(LIST)` unary-plus parse bug — see `docs/sweep-bug-catalog.md`.

**Update (s457ai, boxed aggregates):** `exists` no longer reads "the slot holds
a box" as "the element exists" — the hole marker is `nil`, full stop — which is
what let `exists returns true for &PL_sv_undef elem [perl #7508]` leave the skip
registry and pass honestly.  Element ALIASING is now general rather than
hole-only: `values`, slices, `%h` in list context and `\(@a)` all hand out the
container's own element cells (tasks #817/#818 and
`docs/boxed-aggregates-design-s455.md`).  What stays unsupported here is the SV
IDENTITY half — `\$_[0] == \undef` (the shared read-only `&PL_sv_undef`) and
hole-vs-real `exists` after a whole-array copy.

Example: ``my @a; $a[3] = 1; my @b = @a; print exists $b[1] ? "vivified\n" : "hole\n";`` -- first differing line: perl `vivified`, PCL `hole`.

---

<a id="ns-sort-ab-writes"></a>
## Writing to `$a`/`$b` inside a sort comparator

**Perl behaviour:** `sort` binds `$a` and `$b` to the list's elements, and perl's
own documentation says that **modifying an element during a sort is undefined
behaviour** ("the behaviour is undefined if the comparison subroutine modifies
the array"), because the elements are being moved under the comparator.

**PCL behaviour (ruled by the USER 2026-08-31,
`docs/boxed-aggregates-design-s455.md` §7.1):** the comparator binds an
element's existing BOX when the slot has one, and binds the RAW VALUE when it
does not.  A comparator that *writes* to `$a` or `$b` therefore reaches the
element only when that element happened to be boxed already — a raw-stored
element takes the write in a temporary and the container is unchanged.  Reads,
which are what every real comparator does, are unaffected either way.

**Rationale:** promoting both operands to cells on every comparison would put
an allocation in the hottest inner loop PCL has, to make one perl-undefined
behaviour deterministic.  The ruling buys the speed and spends nothing perl
guarantees.  A program that genuinely needs to mutate during a sort can do it
by index (`$list[$i] = …`), which is defined in both languages.

**Affected tests:** `perl-tests/sort.t` test 184 `sort block modifying $a and $b`
(`$#a = -1; () = [sort { $a = 10; $b = 10; 0 } $#a, $#a]; is $#a, 10`) is exactly
this shape.  It was invisible when this entry was written because the row had
been replaced by an inline `ok(1, "SKIP…")`; restored s464ay (task #965) and
registered here as a skip.  No OTHER file in the five populations writes
through a comparator operand.

Example: ``my @l = (3,1,2); my @s = sort { $a += 10 if $a < 10; $b += 10 if $b < 10; $a <=> $b } @l; print "@s | @l\n"; my @z; $#z = -1; () = [sort { $a = 10; $b = 10; 0 } $#z, $#z]; print $#z, "\n";`` -- first differing line: perl `10`, PCL `-1`.

---

<a id="ns-block-ends-in-package"></a>
## Value of a block whose LAST statement is a `package` declaration

**Perl behaviour:** A `package NAME;` statement is a declaration, not an
expression — it contributes no value.  When it is the *last* statement of a
value-producing block, the block's value is that of the last *expression*
statement before it: `my $t = do { 42; package XT; }` assigns `42`.

**PCL behaviour:** The inline package switch compiles to a
`(p-set-current-package ...)` form; when it is the block's tail form, its
return value (the package name, `"XT"` above) becomes the block's value.
All *scoping* of the switch is correct (compile-time and runtime state
revert at block end — session 282); only the block's *value* diverges, and
only when the trailing statement is the package declaration itself.

**Rationale:** Matching Perl would require per-statement value tracking in
block lowering (save every expression statement's value so a trailing
declaration can be skipped) — the same cost class as the documented "bare
`if` with empty true branch" corner.  A trailing `package` in a
value-consumed `do`/`eval` block is essentially never written intentionally:
the switch has nothing left to apply to.  Decision confirmed 2026-07-11.

**Affected tests:** None in `perl-tests/` (found by the session-282 edge
probe battery, `Pl/t/transpile-test-04b.t` covers the supported shapes).

**The same in a string eval or `do FILE` with several package sections
(s551e, #6306):** such a text was refused until s551e; it now lowers every
`package` statement in place, so a text that ends in one after a statement
that ran answers the package name: `eval "8; package Foo;"` and `eval
"package A; 9; package Foo;"` are "Foo" (perl: 8 and 9, in list context
too); so is `sub f { 7; package Foo; }` in a file (perl 7).  A text the
single-switch collapse takes (`my $q = 8; package Bar;`) answers the empty
list instead ([ns-eval-tail-compile-time](#ns-eval-tail-compile-time)).
Probe: s551e `p/m3b.pl`.

Example: ``my $t = do { 42; package XT; }; print "$t\n";`` -- first differing line: perl `42`, PCL `XT`.

---

<a id="ns-require-caller-package"></a>
## A required file with no `package` statement is compiled in `main`, not in the caller's package (s551e, listed)

**Perl behaviour:** `require` compiles the file it loads in the package of
the `require` statement (pp_require's doeval_compile takes the caller's
`CopSTASH`), so a file that does not begin with its own `package` statement
defines its subs and globals in the CALLER's package -- and `do FILE` does
the same:

    package Foo; require "./lib.pl";    # lib.pl: print __PACKAGE__;   perl: Foo

**PCL behaviour:** a required file is transpiled in MODULE mode, which
starts every file in `main` (`(in-package :main)`), so the file above prints
`main` and its subs land in `main`.  `do FILE` is RIGHT: it compiles the text
as an eval text in the caller's package (probed s551e, `p/d1.pl`, `p/d2.pl`).

**Rationale:** listed by the census rule (rare: a module file begins with
its `package` statement; a package-less library file is required from
`main` in the idiom).  Making it right means the caller's package in module
mode's preamble AND in the module cache's key.  Found by s551e's probe of
the `do FILE` route (#6306).

Example: ``BEGIN { open my $f, '>', 'libx.pl'; print $f 'print __PACKAGE__, "\n"; sub libf { 1 } 1;'; close $f } package Foo; require "./libx.pl"; print defined &Foo::libf ? "in Foo\n" : "not in Foo\n"; do "./libx.pl";`` -- first differing line: perl `Foo`, PCL `main`.

---

<a id="ns-sort-ab-package-switch"></a>
## `sort` comparator `$a`/`$b` re-homing after an inline `package` switch

**NOT a divergence any more (audit s555n).**  A `package` statement at the start
of a sort block re-homes `$a` and `$b` as in perl.  The text below is history.

**Perl behaviour:** `$a` and `$b` in a sort comparator are the globals of the
package the comparator block was *compiled* in.  A `package` statement at the
start of the block re-homes them: `sort { package XO; $b <=> $a } @list`
makes the comparator read `$XO::a`/`$XO::b`, which sort never sets — every
comparison warns "uninitialized value" and returns 0, so the list comes back
in its original order.

**PCL behaviour:** PCL's comparator lambda receives its two elements as
`$a`/`$b` parameters regardless of an inline package switch inside the block,
so the comparator actually works: the example above *sorts* the list
descending (and emits no warnings).

**Rationale:** Faithfully replicating this means making a working comparator
silently non-functional to honour a package-visibility artifact of Perl's
implementation — a pure foot-gun with no conceivable intentional use (code
that wants package-switched comparator helpers calls a named sub instead).
Decision confirmed 2026-07-11.

**Affected tests:** None in `perl-tests/` (found by the session-282 edge
probe battery).

---

<a id="ns-mro"></a>
## `mro` — `get_isarev` answers the empty list, `get_pkg_gen` is not there

**Perl behaviour:** `mro::get_isarev($class)` lists the classes that inherit
from `$class`, directly or not; `mro::get_pkg_gen($class)` counts the changes of
a package's symbol table.

**PCL behaviour:** the first answers `[]`; the second dies "Undefined subroutine
&mro::get_pkg_gen called" (MRO-Compat's 15pkg_gen.t, perl's own mro/pkg_gen.t).
Everything else of the API is perl's since s555w: the depth-first default order, `use mro 'c3'`, `mro::set_mro`,
`mro::get_mro`, `mro::get_linear_isa($class[, $type])`, `mro::is_universal`
(`invalidate_all_method_caches` and `method_changed_in` have nothing to do).
Until then PCL searched one order whatever the class asked for.

**`next::method`:** `lib/mro.pm` (a must-win shim) asks the runtime for the
list of ancestors (docs/ir-spec.md 7.3, "The ancestors of a class"), and -- since s552h (#6709; the reviewing session ruled it
NEEDED: Mojo::Base, Class::C3 and MRO::Compat call it) -- provides the
next-method family exactly as perl's `mro.pm` lays it out: `next::method`,
`next::can` and `maybe::next::method` over `mro::_nextcan`, which finds the
RUNNING method from `caller` (an anonymous frame, `(eval)` and `DB::sub`
skipped; a `Sub::Util::set_subname`'d anonymous sub is a frame of its own --
the compiler gives an anonymous sub a call frame when its body can reach one
of the three: the name in any spelling, a dynamic method call `->$m`, a call
through a code reference, `goto`, a string eval; `anon_reads_frames`) and
answers the next method after its package in the invocant's C3 linearization
(kept per class, validated by the @ISA lists); none found dies `No
next::method 'NAME' found for CLASS` (`maybe::` answers the empty list),
located as perl's is: at the wrapper's statement in mro.pm (perl: its own
mro.pm, line 30; PCL: lib/mro.pm).  ONE shape is not perl's: a renamed
anonymous sub that reaches next::method only through a NAMED sub doing
`goto &next::method` (the goto replaces the named sub's frame and the renamed
body has none): the walk finds the method that called the renamed sub -- the
ns-caller-fidelity residue.  Its cost is a flag (about 5.4 us a call against
perl's 0.5 us; task #6844).

Example: ``{ package A; package B; our @ISA = 'A' } require mro; print "[@{mro::get_isarev('A')}]\n";`` -- first differing line: perl `[B]`, PCL `[]`.

---

<a id="ns-split-lhs-limit"></a>
## `split` implicit LHS-arity limit (`my ($a,$b) = split …` / `() = split …`)

**Perl behaviour:** When a `split` is *directly* the RHS of a list assignment,
Perl passes the number of LHS lvalues **+ 1** as an implicit `LIMIT` to `split`,
so it never produces more fields than the assignment can consume.  The visible
consequence shows up only when the *cardinality* of the split is observed:

```perl
my $n = () = split /,/, "a,b,c";   # Perl: 1  (LHS has 0 scalars → LIMIT 1 →
                                   #           the whole string is one field)
```

The ordinary value-producing forms are unaffected by the limit because the extra
fields are either discarded (`my ($a,$b) = split …` keeps `$a`,`$b` regardless)
or the LHS is an unbounded array (`my @a = split …` → LIMIT 0 = unlimited).

**PCL behaviour:** `p-split` always splits fully (effectively `LIMIT 0`) and does
not know the arity of the enclosing list assignment, so `() = split …` counts the
*actual* field count (`3` above).  Every common case still matches Perl:
`my ($a,$b) = split`, `my ($p,$q,@rest) = split`, `my @a = split`, and
`scalar(my @t = split)` all agree (verified vs perl 5.40).

**Rationale:** Implementing the optimization requires context-dependent `split`
codegen — the generator would have to thread the enclosing list-assignment's
lvalue count down to the `split` call as a `LIMIT`.  That is a pervasive
calling-convention change for a single observable idiom (`() = split`, used to
*count* fields) that real code writes as `scalar(@parts)` instead.  No CPAN
module in scope depends on the field-count of a directly-assigned `split`.

**Found by:** `tools/difftest-ops.pl` context axis (session 241) — `ctx-count
split /,/, $s` → perl `[1]`, PCL `[3]`.  Logged as a deliberate divergence.

---

<a id="ns-integers-unbounded"></a>
## Integers are unbounded: PCL has no 64-bit boundary  *(by design — USER 2026-09-07; revisit pointer: task #1513)*

**This section absorbs one older one**: [`use integer` — large shift /
overflow edge cases](#use-integer--large-shift--overflow-edge-cases).  That
heading is kept as a pointer so older citations still resolve.

**It used to absorb a second, [`**` returns an exact
integer](#-returns-an-exact-integer-where-perl-returns-a-float-nv--fixed-s473d--task-1248b), and that
was WRONG — measured, s473d.**  perl returns an NV from `**` for results that
fit an IV (`2**52` is `4.5035996273705e+15`, `6**24` is
`4.73838133832162e+18`), so the `**` divergence was never this boundary; it
was pp_pow's own branch rule, and it is now implemented (`docs/ir-spec.md`
§3.6, task #1248(b)).  Nothing else in this section moved: the three faces
below are unchanged.

**A LITERAL is not arithmetic (s523b, #2016):** a decimal integer LITERAL
beyond the 64-bit range is an NV, as in perl (`111111111111111111111` prints
`1.11111111111111e+20`); ARITHMETIC that crosses it stays exact.

**Perl behaviour:** a perl scalar's numeric slots are an IV (signed 64-bit), a
UV (unsigned 64-bit) and an NV (a C double).  Every integer operation that
leaves the 64-bit range **promotes to NV**, and from there prints through
`%.15g`; `use integer` switches a lexical region to C signed arithmetic, which
**wraps**; and `sprintf "%u"` / `"%d"` clamp or reinterpret at the boundary.
The boundary is therefore observable in three places: the value of an
arithmetic result, the value inside a `use integer` region, and the rendering
of a number that is out of range for the conversion asked for.

**PCL behaviour:** PCL's numbers are Common Lisp integers (unbounded) and
double-floats.  There is no IV/UV distinction and no boundary anywhere, so
none of the three faces exists: arithmetic never overflows to a float, `use
integer` never wraps, and `%u`/`%d` never clamp.  Measured on perl 5.40.3 vs
`./runpcl` (s473a; `$uv = ~0`, `$iv = 9223372036854775807`):

| expression | perl 5.40.3 | PCL |
|---|---|---|
| `sprintf "%u", $uv ** 6` | `18446744073709551615` (clamped to UV_MAX) | `394020061963944792122790401001436138050797392704654466679482934042457217714972106114142662548849156408066279903 06816` — the NV's exact decimal, no clamp |
| `do { use integer; $uv * 16 }` | `-16` (C wraparound) | `295147905179352825840` |
| `$uv * 16` | `2.95147905179353e+20` (NV) | `295147905179352825840` |
| `$uv + 1` | `1.84467440737096e+19` (NV) | `18446744073709551616` |
| `do { use integer; $iv + 1 }` | `-9223372036854775808` | `9223372036854775808` |
| `sprintf "%d", $uv` | `-1` (reinterpreted as IV) | `18446744073709551615` |

and the neighbouring cases that **agree**, which is what makes the divergence
narrow rather than pervasive: `$iv + 1` *outside* `use integer` is
`9223372036854775808` on both sides (perl's IV overflows into a UV, which is
still exact); `-3 % 5` is `2` on both and `-3` on both under `use integer`
(truncating division is implemented); `~0 - 3 != ~0` on both; `~0` itself
prints `18446744073709551615` on both; and **since s473d the three `**` rows
this table used to carry agree too** — `$uv ** 6` is `3.94020061963945e+115`,
`2 ** 64` is `1.84467440737096e+19`, `do { use integer; 2 ** 63 }` is
`9.22337203685478e+18` on both sides (#1248(b); `use integer` does not
integerize `**` in perl either).

**Three more faces of the same model, found by the round-31 perf probes and
owned by task #1515** (`int()`, and division past `2**53` — the boundary shows
up wherever an exact integer meets a place perl has already left for an NV):

| expression | perl 5.40.3 | PCL |
|---|---|---|
| `printf "%s", int(1e20)` | `1e+20` | `100000000000000000000` |
| `printf "%s", 9007199254740992/2` | `4.5035996273705e+15` | `4503599627370496` |
| `printf "%.17g", 9007199254740993/7` | `1286742750677284.5` | `1286742750677284.8` |

**A fourth face, and it is the mirror of those three (task #1369, s473d).**
perl holds an *integral arithmetic result* as an IV and prints its digits,
while the *same value written as a float literal* is an NV and goes through
`%.15g`.  PCL has one representation for both:

| expression | perl 5.40.3 | PCL |
|---|---|---|
| `1e15` | `1e+15` | `1e+15` (agrees) |
| `1e14 * 10` | `1000000000000000` (IV) | `1e+15` |
| `-1 * 1e15` | `-1000000000000000` (IV) | `-1e+15` |
| `1e15 + 1` | `1000000000000001` (IV) | `1e+15` |
| `1e15 * 10` | `10000000000000000` (IV) | `1e+16` |
| `1000000 * 1000000000` | `1000000000000000` | `1000000000000000` (agrees) |

It is UNIFORM: the `1e15 * 10` row already read that way before s473d, which
fixed `%.15g` itself (#1012) and thereby extended the same residue one decade
down instead of leaving a decade-shaped special case.  Pure-INTEGER arithmetic
still produces an exact integer here and prints its digits, which is what
keeps it narrow.  Guard rows: `Pl/t/numeric-repr-01.t` D2.

The third is the one worth reading twice: **PCL is the more accurate side.**
perl converts both operands to NVs *before* dividing, so `2**53 + 1` becomes
`2**53` and the quotient is already wrong; PCL builds the exact rational and
rounds once.  Guard row `div-o53` in `Pl/t/perf-levers-04.t` asserts PCL's
answer and names #1515.

**The explicit-mask rule, and its limit.**  Code that masks its own
accumulator — the pure-Perl digest idiom — behaves identically, because every
intermediate stays inside the boundary and PCL's unbounded integers reproduce
it exactly:

```perl
$acc = (($acc * 31) + $c) & 0xffffffff;   # perl and PCL: 3685539155 over "The quick brown fox…"
```

The mask must come **before** the value leaves the range, not after it.  A
mask applied to an already-overflowed intermediate diverges, because perl's
intermediate is an NV that clamps to UV_MAX on the way into `&` while PCL's is
exact:

```perl
0xffffffff & (~0 * 16)     # perl 4294967295 (UV_MAX & mask), PCL 4294967280
```

**The hazard (the reason this is documented rather than silent).**  Code that
relies on *implicit* wrap gets the exact value, silently — no warning, no
error, just a bigger number than perl would have produced.  In a loop that is
not only a wrong value but a **cost**: an unmasked accumulator grows without
bound, so the arithmetic goes from machine words to bignums and the loop
becomes super-linear in time and memory where perl would have flattened to a
double:

```perl
my $u = 1; $u = $u * 31 + 7 for 1 .. 40;
# perl: 5.56606434686927e+59        PCL: the exact 60-digit integer
```

**Rationale:** the exactness is load-bearing for PCL's own transpiled code —
`cl/pack-impl.pl` needs an exact `2**($nbytes*8)` and `2**$checksum_width`
(since s473d it builds both by repeated multiplication instead, because `**`
now follows perl and returns an NV), and `lib/Math/BigInt/Calc.pm` builds its
masks with `2**$AND_BITS` — and the
survey that preceded this ruling found **no** dependency on wraparound in the
field: 22 modules across perl's core `lib/` and the on-disk CPAN dists use
`use integer` (B::Deparse, Locale::Maketext, Math::BigInt::Calc, Pod::Simple
×3, Tie::SubstrHash, Unicode::UCD, Digest::SHA, Time::Piece, Algorithm::Diff
×2, URI::\_punycode, …) and every one of them wants truncating division and
speed, not wrap.  Tie::SubstrHash bounds its own hash accumulator at `1e13`
every iteration; the pure-Perl digests mask with `0xffffffff` explicitly.
Authors never could rely on the boundary anyway — it is platform-dependent in
perl itself.  Implementing it means promoting at every arithmetic operator,
wrapping `use integer` regions, clamping in `sprintf`, and giving PCL's own
exact-power callers a separate helper: a change to a number-representation
decision, and **Target A** (speed) is the thing it would be paid for with.

**Revisit trigger:** a CPAN module failing *its own* test suite because it
relies on wraparound or on overflow-to-NV.  That is the evidence this ruling
says does not exist; one instance reopens task **#1513**, which carries the
sized design (promote at the operator, wrap the region, clamp the conversion,
explicit integer-power helper for our callers).

**Affected tests:** perl's own `t/op/numconvert.t` — **all 1446 rows**, and
all-or-nothing: the file's preamble computes `sprintf "%u", $max_uv1 ** 6` and
`do { use integer; $max_uv1 * 16 }` and prints `1..0 # Skip unsigned perl
arithmetic is not sane` unless the first equals `~0` and the second is `<= ~0`.
Both are bignums in PCL, so the file skips *itself* and plans nothing.
Registered in `baselines/perl-suite-expected.tsv`; the shortfall row in
`baselines/row-shortfall.tsv` carries the same cause.  Also `perl-tests/bop.t`
(large-shift and `use integer` edge-case rows — under `use integer` perl
defines `4 << 2147483648` as `0` and `-1 >> N` as `-1` by C's signed
semantics; PCL's shift is CL's, on unbounded integers).  Guard:
`Pl/t/int-boundary-01.t` asserts PCL's answers for every row of the table
above, so an implementation of the boundary trips it deliberately.

**Found by:** `tools/difftest-ops.pl` (session ~241) for the `**` face;
`perl-tests/bop.t` for the `use integer` face; s474b for `t/op/numconvert.t`'s
1446-row shortfall, which is what unified them.  Memory:
`project_power_op_float_divergence`.

---

<a id="ns-number-flag"></a>
## Bitwise operators on strings: PCL has no used-as-a-number flag

Ruled not supported 2026-12-06 (the project's owner's rule: what is expensive
in code, in complexity or in speed is listed, not built).

**Perl behaviour.**  `&`, `|`, `^` and `~` are two operators each: a NUMERIC
one and a bit-STRING one that works on the characters.  perl chooses by a
flag every value carries: "this value is a number, or has been USED as a
number" (`SvNIOKp`).  The text of the value plays no part:

    printf "%vd\n", "12" & "10";        # 49.48 -- the string "10": two string literals
    my ($p, $q) = ("12", "10");
    printf "%vd\n", $p & $q;            # 49.48 -- still two strings
    my $n = "12"; my $u = $n + 0;       # $n has now been used as a number ...
    print $n & "10";                    # 8     -- ... so this is the numeric operator
    my @a = ("ab"); my $t = $a[0] + 0;
    print $a[0] | "  ";                 # 0     -- the same for a string that is not a number at all

**PCL behaviour.**  PCL keeps most strings as plain strings with no such
flag, so for an operand that is a string it GUESSES from the text: a string
that looks like a number takes the numeric operator, any other string the
string operator.

    "12" & "10"                         # PCL 8   (perl "10")
    "12" | "3"                          # PCL 15  (perl "32")
    $p & $q   (both "12" / "10")        # PCL 8   (perl "10")
    $a[0] | "  "   after $a[0] + 0      # PCL "ab" (perl 0)
    use feature 'bitwise'; "ab" | "cd"  # PCL "cf" (perl 0: under the feature `|` is always numeric)

The guess is right in the cases programs normally have:

* an operand that IS a number (`12 & "10"`, `$count & 1`, `$x + 0 & $y + 0`) -- numeric in both;
* a numeric-looking string that the program has also used as a number (read
  from input, compared with `==`, then masked) -- numeric in both;
* two strings that do not look like numbers (`"AB" | "  "`, a bit vector,
  packed data) -- the string operator in both;
* a variable PCL keeps in a box -- an `our` variable, a lexical whose
  reference is taken, `$!` -- remembers that it was used as a number, as in
  perl.

It is wrong, silently, in two cases: two numeric-LOOKING strings neither of
which was ever used as a number (perl: string operator, PCL: numeric), and a
string that does NOT look like a number but was used as one, held in an
array or hash element or an ordinary `my` variable (perl: numeric, PCL:
string).  `use feature 'bitwise'` (on by default from `use v5.28`) is not
tracked for `&` `|` `^` `~`: they keep guessing.

**What to write instead.**  Say which operator is meant: `$x + 0 & $y + 0`
is numeric in perl and in PCL; under `use feature 'bitwise'` the dotted
operators `&.` `|.` `^.` `~.` are always the string ones in both
(`"12" &. "10"` is `"10"`).

**Rationale.**  Following perl exactly needs the flag on every value,
including the strings PCL stores raw in elements and plain lexicals (a
change of the value representation, paid by every program), and removing
the guess without the flag would turn the common second case above wrong.
What is listed is the choice the bitwise operators make.  What a module
reads about a value through `B` (`B::svref_2object($ref)->FLAGS`: YAML::PP
telling an integer from a float from a string) is NOT listed: it is an open
bug, task #6200.

**Affected tests.**  perl's `t/op/bop.t` rows 27-32 (a string variable and a
constant string).  Were tasks #1040 (the literal face) and #3780 (the
raw-value face).

Example: ``printf "%vd\n", "12" & "10";`` -- first differing line: perl `49.48`, PCL `56`.

---

<a id="ns-use-integer"></a>
## `use integer` — large shift / overflow edge cases

**See [Integers are unbounded: PCL has no 64-bit
boundary](#integers-are-unbounded-pcl-has-no-64-bit-boundary--by-design--user-2026-09-07-revisit-pointer-task-1513)** — this heading
is kept so older citations resolve; `use integer` not wrapping is one face of
that one mechanism, and the large-shift corners are the same C-ABI detail.

Example: ``use integer; my $big = 9223372036854775807; print $big + 1, "\n";`` -- first differing line: perl `-9223372036854775808`, PCL `9223372036854775808`.

---

<a id="ns-use-integer-overload"></a>
## An overloaded operator under `use integer` is not dispatched (found s550f review, listed)

Under `use integer`, perl still calls an object's overloaded `+` (the integer
ops are overloadable as the plain ones are): `package S; use overload "+" =>
sub { 42 }; ... use integer; S->new + 1` is 42.  PCL's integer arithmetic
numifies the operand instead and dies `Operation "0+": no method found,
argument in overloaded package S` -- loudly, at the operation (the same
before s550f).  Rare: found by a review probe, not by a program.

Example: ``package S; use overload "+" => sub { 42 }; package main; my $o = bless {}, 'S'; { use integer; print eval { $o + 1 } // "died: $@", "\n" }`` -- first differing line: perl `42`, PCL `died: Operation "0+": no method found, argument in overloaded package S at x....`.

---

<a id="ns-pow-exact-integer"></a> <!-- RETIRED -->
## `**` returns an exact integer where Perl returns a float (NV)  *(FIXED s473d — task #1248(b))*

**NOT a divergence any more.**  This heading is kept so older citations
resolve (`docs/difftest-fuzzer.md` cites it by name).  `p-**` now implements
`pp_pow`'s own branch rule — `docs/ir-spec.md` §3.6 — so `2**53` prints
`9.00719925474099e+15`, `2**63` prints `9.22337203685478e+18` and `7**19`
prints the exact `11398895185373143`, all as perl does.

**AND IT WAS NEVER THE 64-BIT BOUNDARY**, which is what makes fixing it
compatible with the ruling in [Integers are unbounded: PCL has no 64-bit
boundary](#integers-are-unbounded-pcl-has-no-64-bit-boundary--by-design--user-2026-09-07-revisit-pointer-task-1513).  The
discriminating measurement: perl returns an NV from `**` for results that fit
an IV comfortably — `2**52` is `4.5035996273705e+15`, `6**24` is
`4.73838133832162e+18`, `5**27` is `7.45058059692383e+18` — because pp_pow
computes a power-of-2 base in doubles by choice and gives up on integers when
`exponent * bitlength(base) > 64`, not when the result leaves the 64-bit
range.  It is a per-op branch rule, and implementing it needs no IV/UV
distinction anywhere else: `~0 * 16`, `~0 + 1` and `sprintf "%u"` are
unchanged and still diverge.

---

<a id="ns-class-syntax"></a>
## Perl 5.38 `class` / `field` / `method` syntax  [DEFERRED — future version]

**Perl behaviour:** Perl 5.38 introduced native object-oriented syntax as an
experimental core feature (`use feature 'class'`, stabilizing across 5.40):
`class Foo { … }` declares a class, `field $x [:param] [= DEFAULT]` declares
per-instance state, `method m { … }` declares a method with `$self`
implicitly bound, `ADJUST { … }` blocks run at construction, and `:isa(Base)`
declares inheritance.  Instances are opaque (not blessed hashes).

**PCL behaviour:** Not implemented.  The `class`/`field`/`method` keywords are
not recognized; a file using them mis-parses (PPI has only partial knowledge
of the syntax — it reads `method m { 1 }` as a `m{...}` MATCH, which is what
that text means in a Perl without the feature).  Since s415 (task #371) PCL
**refuses** instead of dropping the statement, and since s466 (task #1037) the
refusal is
[STATEMENT-level](#the-shape-of-a-ruled-refusal-ruled-s465-by-the-user-task-1037)
— the file transpiles and each `class`/`field`/`method`/`ADJUST` statement dies
with this text when it is reached:

```
PCL: feature 'class' is not supported, at FILE line N
```

Since s527f PCL's PPI builds the class syntax as statements of its own under
`use feature 'class'` / `use experimental 'class'` (`docs/ppi-upstream-bugs.md`
§53): `class NAME BLOCK` no longer swallows the statement after it, and the
refusal names the class statement alone.  The rules below still decide the
spellings PPI does not see as the feature.

`class NAME` is recognised on its own (a call would be followed by a list);
`field`, `method` and `ADJUST` are refused only when the file itself says the
feature is on — a `use feature 'class'` / `use experimental 'class'` / `use
v5.38`-or-later line, or a `class NAME` statement — so a Moose-style `method`
or a sub named `field` is never misdiagnosed.

**The statement form `class NAME ;` is covered too, since s417 (task #399),
and it needs a STRICTER key** because it is a refusal on code that COMPILES.
`class Foo;` *parses* — as the indirect-object call `Foo->class` — in PPI, in
PCL, and in **perl itself** when the feature is off (probed: perl dies
`Can't locate object method "class" via package "Foo"`).  The default reading
is therefore RIGHT, and refusing every `class NAME;` would break files that
work today.  So the refusal fires only when the file switched the feature on
EXPLICITLY: `use feature 'class'`, `use experimental 'class'`, or a
`class NAME { … }` BLOCK statement elsewhere in the file.  A version bundle is
**never** evidence here — `class` is experimental and in no bundle, and
`use v5.38; class Foo;` is a perl SYNTAX ERROR (probed) — though the bundle
stays acceptable at the drop sites above, where the statement is already lost.
The two readings share one scanner with a `$strict` flag
(`Pl::Parser::_class_feature_in_scope`) so they cannot drift.  This is the
SECOND route into the refusal emission — it is raised from `Pl::Parser2`'s own
`_lower_stmt`, not from the drop classifier — and both go through the one
builder `Pl::Parser::refused_statement_form` (task #1037).  Guard rows:
`Pl/t/class-refusal-01.t`, including the must-not-fire cases (`Foo->class`
written directly, `class Foo;` with no pragma, a file with its own
`sub class`, `use v5.38`, a `class` hash key), and `Pl/t/refusal-site-01.t`
for the statement-level shape.

**Why deferred, not rejected:** this is the future of Perl OO and PCL should
support it in a **future version** — but it is a *self-contained surface
feature*, not a semantic blocker.  Its semantics map cleanly onto machinery
PCL already has: a `class` is a package + CLOS class (the existing
`p-defpackage`/`defclass` pair), `field` is per-instance storage (a slot in
the instance box, like today's blessed-hash fields), `method` is a `p-sub`
with an implicit `$self = shift`, `ADJUST` is constructor code (the Moo
`BUILD` shape PCL already exercises), and `:isa` is `@ISA`/C3 (already
CLOS-backed).  The work is mostly *parsing*: PPI's coverage of the new
keywords must be assessed (possibly a `_preprocess_source`-level lowering of
`class`→`package` + `field`/`method` desugaring, the same route `state` and
hex floats took).  Deliberately postponed until after the v2-pipeline
endgame (E4/E5) and the compatibility phase: almost no CPAN code targets the
syntax yet (it went stable only in recent perls), so it blocks nothing
today.

**Affected tests:** `t/class/*.t` (9 files) — registered as expected
divergences in `baselines/perl-suite-expected.tsv`.  Revisit as a feature project
(parser desugaring + a `docs/class-feature-plan.md`) once the v2 endgame
lands.

Example: ``use v5.38; use feature 'class'; no warnings; print "start\n"; eval { class Foo { field $x :param = 5; method m { return $x } } 1 } or print "died: $@"; print eval { Foo->new(x => 3)->m } // "died: $@", "\n"; print "end\n";`` -- first differing line: perl `3`, PCL `died: PCL: feature 'class' is not supported, at x.pl line 1`.

<a id="ns-nul-identifiers"></a>
## NUL bytes (and other control characters) in identifiers

**Perl behaviour:** perl's lexer accepts control characters — including NUL —
as the *first* character of an identifier (the old "control-character
variable" path that gives `$^W`-style names their storage): `$\0eq` is a real
variable whose name is the two-character string `"\0eq"`, `&\0eq` calls the
sub of that name, and so on for every sigil.

**PCL behaviour:** Not supported.  PPI does not tokenize a NUL inside an
identifier (the statement mis-parses), and PCL makes no attempt to repair it.
Related existing behaviour: a NUL in a *symbolic reference* string is a
silent no-op (`${"a\0b"}`).

**Rationale (decision confirmed 2026-07-24):** no human-written code names a
variable with a NUL byte; the construct exists only in perl-lexer torture
tests.  Faking it would mean teaching a PPI pre-pass a token class for names
nothing real ever uses.

**Affected tests:** `perl-tests/lex.t` — the five `<sigil> <null> ident`
rows (registered in `cl/skip-registry.lisp`).

Example: ``no strict 'refs'; ${"a\0b"} = 3; print ${"a\0b"} // 'undef', "\n";`` -- first differing line: perl `3`, PCL `undef`.

---

<a id="ns-nesting-depth"></a>
## Pathological expression nesting depth (≥ ~10k)  [DEFERRED — revisit after Release 1]

**What:** expressions nested thousands of levels deep — the canonical case is
`t/op/cond.t`, which `eval`s a **20,000-deep right-nested ternary** (220 KB
string) as a regression comment on a historical perl SEGV.

**Behavior:** the transpile itself succeeds but needs quadratic memory and
time — PExpr's recursive descent copies each paren subexpression per nesting
level, so live memory ≈ n²/2 array slots (measured 2026-07-23: 335 MB /
785 MB / 2.1 GB / 6.75 GB at depths 2.5k / 5k / 10k / 20k, ~36 s at 20k) —
and SBCL then exhausts its control stack compiling the 20k-deep nested form.
PPI is linear and innocent (~10 KB/level); the generated CL is lean
(~12 B/level) and, measured s555n on a shared box, 300 levels take 4.5 s,
500 levels 11.4 s, and 1,000 were not done in 110 s (#7572).

**Why deferred (user decision, s309):** no real code nests 20k deep — perl's
own compiler goes quadratic on this input (its comment says so), which is why
the test caps at 20k.  Genuine incompatibility families (the
`docs/perl-suite-triage.md` table) take priority.  The sweep runs op/cond.t
safely regardless: it is in `tools/run-perl-suite.pl`'s `%HEAVY` set (solo
phase, nothing running beside it) and the sweep is contained in a
`systemd-run` scope with `MemoryMax=10G`.

**Revisit AFTER RELEASE 1 (the noted discussion, s309):**
1. **Flat-width check first:** verify whether long *flat* expressions
   (`a + a + … ` ×10k, machine-generated-code territory — far more plausible
   in the wild than deep nesting) hit the same quadratic via the
   per-reduction operator scan.  If they do, the fix gains real-world value
   and should be scheduled; if not, deep nesting alone stays parked.
2. **The known fix** (moderate, not a rewrite): parse index ranges over a
   shared element array instead of copying `@$e[...]` slices per level
   (ternary arm `@condition/@true_expr/@false_expr` and the paren-structure
   path); also fixes the quadratic wall time.  SBCL side: larger
   `--control-stack-size` for generated-code compiles, or flatten deep
   right-nested ternary/if chains in codegen.
3. **Not covered by this verdict:** `op/utf8cache.t` and `re/speed.t` share
   the control-stack-exhausted *signature* but almost certainly not the
   cause (utf8cache dies after 2 tests on ordinary code; re/speed smells
   like cl-ppcre recursion on long strings).  Triage those separately as
   real bugs.

<a id="ns-autodie"></a>
## `autodie` — file scope, the built-ins it does not wrap

**Perl behavior:** `use autodie` (Fatal.pm) replaces the named built-ins in
the calling package with wrappers that die with an `autodie::exception` on
failure, LEXICALLY: through `%^H`, the replacements end with the enclosing
block, and `no autodie` ends them for the rest of that block.

**PCL behavior (s513b, task #2873):** `lib/autodie.pm` (a shim: perl's
Fatal.pm builds its wrappers from string evals that do not compile here)
wraps open close opendir closedir unlink rename mkdir rmdir chdir binmode read
seek truncate chmod chown utime link symlink readlink umask flock sysopen
sysread syswrite sysseek pipe kill fork — the `:default` list minus the rows
below — and the builtin-override registry calls them from the `use`.  The
caveats, each deliberate:

* **Scope is the FILE, not the block.**  The wrappers are in force from the
  `use autodie` statement to the end of the file or to a `no autodie`
  statement, whatever block either sits in (`%^H` is file-global here, see
  the next section).  `eval { use autodie; … }` therefore also covers every
  call BELOW that eval in the file.
* **`$@` is an `autodie::exception` with the data accessors and `matches`**
  (function, args, file, line, package, errno, return, `matches('open')` /
  `matches(':io')`), not the rest of that class's interface.
* **Not wrapped, ANNOUNCED once on stderr** when a `use autodie` requests
  them (`PCL: autodie is not in effect for: …`): fcntl ioctl, the System V
  IPC calls (msg*, sem*, shm*) and the socket calls (accept bind connect
  getsockopt listen recv send setsockopt shutdown socketpair socket); they
  stay the plain built-ins.  `:system` (system, exec) is not in `:default`
  and perl itself needs IPC::System::Simple for it; requested, it is
  announced the same way.  Naming one of these EXPLICITLY in the list
  (`use autodie qw(socket)`) leaves the call site calling a sub that does
  not exist — `Undefined subroutine`.
* **One-argument `open`** under autodie fails (ENOENT) instead of opening the
  file named by the handle's package scalar.

**Affected tests:** autodie's own `t/open.t` rows 7 and 11 (keyed on the
location, which the message carries now: not re-run by the audit s555n);
`t/truncate.t` 5/6/9/10 are #2924 (truncate through a glob), not the shim.

<a id="ns-bigint"></a>
## `bigint` / `bignum` / `bigrat` and `overload::constant`

**Perl behaviour:** `overload::constant` installs compile-time handlers that
the TOKENIZER calls for each numeric (or string) literal in the lexical scope;
`bigint`, `bignum` and `bigrat` are built on it.

**PCL behaviour (task #2874):** a module whose `import` names its handlers as
`overload::constant KIND => \&NAME` is honoured statically (ir-spec §5:
each literal in scope becomes `NAME('TEXT')`), and `lib/bigint.pm` /
`lib/bignum.pm` are written that way.  Not perl's: a literal inside a STRING
EVAL is not converted; `hex` / `oct` from `use bigint` are exported into the
importing PACKAGE (perl makes them lexical); bignum's upgrade/downgrade is set
globally and not undone by `no bignum`; the `q` (string) kind is ignored.
**The import list is perl's** (s543t, task #5500; `bigint::_import_options`):
`a` / `accuracy`, `p` / `precision`, `round_mode`, `l` / `lib` / `try` / `only`,
bignum's `upgrade` / `downgrade`, `v`, `t` are taken, and `PI e bpi bexp` exported on
request; the library options are handed to Math::BigInt->import, which under PCL
always runs the pure-Perl Math::BigInt::Calc (as perl does on a box without the
GMP / Pari backends).  Under a NON-EMPTY import list `hex` / `oct` stay the
built-ins (perl overrides them lexically whatever the list says; the transpiler
reads the Exporter rule).
**`use bigrat` is ANNOUNCED** once on stderr and literals stay plain numbers.
Math::BigRat itself runs since s543t (#2560 / #3000: its `"N/D"` constructor read
a called sub's `$2`, #932) -- shipping bigrat as bignum's three lines is open.  A user module
whose handler is an ANONYMOUS sub (or computed) cannot be honoured: the
handler is code that would have to run while PCL parses — the static-parse
family of #2610 — and its literals stay plain numbers, silently.

Example: ``use bigint; print ref(eval 'my $q = 5; $q') || 'plain', "\n";`` -- first differing line: perl `Math::BigInt`, PCL `plain`.

<a id="ns-compile-hints"></a>
## Lexical compile-time hints (`$^H` / `%^H` scoping)

**Perl behavior:** `$^H` (hint bits) and `%^H` (the hints hash) are
*compile-time lexically scoped*: a BEGIN block inside a `{ … }` scope can set
`$^H |= bits` or `$^H{key} = val`, the values are visible while perl compiles
the rest of that scope (including to `eval ""` at run time via the captured
hints, and to `(caller)[8..10]`), and they are automatically RESTORED when
compilation leaves the scope.  This is the mechanism every lexical pragma
(`strict`, `warnings`, `feature`, user pragmas per perlpragma) is built on.
`comp/hints.t` tests exactly this: set-inside-BEGIN, visibility during
compilation, restoration at scope exit, `eval ""` capture, `%^H` not leaking
into runtime.

**PCL behavior:** `$^H` and `%^H` exist as inert always-bound GLOBALS (0 and
an empty hash) so reads, writes, `\%^H` and `keys %^H` never crash — but
there is no scoping: a write persists like any global write, nothing is
restored at scope exit, and `eval ""` sees whatever the globals currently
hold rather than a compile-time snapshot.

**Why (user decision, 2026-07-28 s316h):** PCL transpiles a whole file ahead
of time; it has no interleaved compile-run phase per scope, so honest `%^H`
semantics would mean modeling per-scope compile-time state in the transpiler
and threading captured hint snapshots into every sub, block and string-eval
— deep machinery whose only real consumers are hand-rolled lexical pragmas.
The pragmas real code uses (`strict`/`warnings`/`feature`) are handled by
PCL directly (stubs/semantics), not via `%^H`, so the mechanism's absence
does not block ordinary CPAN code.  Blessed as not-supported to keep the
incompatibility-fix budget on families that do block CPAN code.

**Effect:** `comp/hints.t` runs 17/31 (the passing rows are the unscoped
reads/writes); expected-tsv row cites this section.  A CPAN module
implementing its own lexical pragma via `%^H` + `(caller)[10]` would compile
but its pragma would behave file-globally rather than lexically.

**Revisit if:** a target CPAN module actually relies on `%^H` scoping
(autodie, indirect, namespace::clean are the known heavy users) — at that
point scope-tracked hint snapshots in the transpiler (a per-scope constant
alist captured at transpile time, restored via unwind-protect at runtime
scope exit) is the design sketch.

Example: ``{ BEGIN { $^H{myp} = 1 } } BEGIN { print $^H{myp} // 'undef', "\n" }`` -- first differing line: perl `undef`, PCL `1`.

<a id="ns-scope-end-is-unit-end"></a>
## A scope-end hook runs when the FILE has compiled, not when its block has (`B::Hooks::EndOfScope`)

**Perl behaviour:** `on_scope_end { ... }` (B::Hooks::EndOfScope, under
namespace::clean and namespace::autoclean) runs its block when perl finishes
compiling the innermost LEXICAL scope that was being compiled when the hook
was queued -- a `{ ... }` block, a `package NAME { ... }` block, a string
eval, a file.  Both of its implementations stand on what PCL does not have:
the XS one on Variable::Magic's free hook on `%^H`, the pure-Perl one on an
object in `%^H` whose field-hash entry perl deletes when it frees the
scope's hints (ns-compile-hints, ns-fieldhash-no-gc).

**PCL behaviour (s552c, task #6634):** PCL ships its own B::Hooks::EndOfScope
(`lib/B/Hooks/EndOfScope.pm`, a must-win shim) over the end-of-compile queue
(ir-spec 9.0a): the block runs when the FILE (the unit) compiling at the
time has compiled -- for namespace::clean's own hook, the end of the file
holding the `use` line -- before that file's UNITCHECK blocks, oldest
first; a dying hook is warned about and passed over, as the pure-Perl
implementation does.  Code that queues at run time never runs, as in perl's
pure-Perl mode.  So a file-level `use namespace::clean` (the ordinary
spelling) cleans what perl cleans.  What differs, probed perl 5.40.3:

    { BEGIN { on_scope_end { print "inner block hook\n" } } BEGIN { print "b2\n" } }
    BEGIN { print "b3\n" }

perl prints `b2`, `inner block hook`, `b3`; PCL `b2`, `b3`, and the hook at
the end of the file.  A `use namespace::clean` inside a `package NAME { ... }`
block or a bare block therefore also removes the imports of subs defined
LATER in the file in that package; a hook queued while a string eval
compiles (a BEGIN or a `use` in its text) runs at the end of the unit
compiling around the eval, or not at all when that is the run phase (perl:
at the end of the eval's compile -- the eval's UNITCHECK blocks do not run
either, #174).  `B::Hooks::EndOfScope::PP` / `::XS` are not provided (no
code but their own tests names them).  Task #6685.

Example: ``use B::Hooks::EndOfScope; { BEGIN { on_scope_end { print "inner block hook\n" } } BEGIN { print "b2\n" } } BEGIN { print "b3\n" } print "run\n";`` -- first differing line: perl `inner block hook`, PCL `b3`.

<a id="ns-fieldhash-no-gc"></a>
## Field hashes keep their entries after the key object is gone (`Hash::Util::FieldHash`)

**Perl behaviour:** a field hash (`fieldhash %h`, Hash::Util::FieldHash) keys
an entry by the reference ADDRESS of an object key and deletes the entry when
perl frees the object (its keys are weak); a thread clone re-keys it.

**PCL behaviour (s552c, task #6634):** PCL ships its own Hash::Util::FieldHash
(`lib/Hash/Util/FieldHash.pm`, a must-win shim: perl's is XS) as a tied hash
in plain Perl: `fieldhash` / `fieldhashes` / `idhash` / `idhashes` / `id` /
`id_2obj` / `register` answer as perl's -- a reference key is its `refaddr`
(an object with `""` overloading too), a field hash registers the object a
store keys by, an idhash does not, an existing hash keeps its pairs.  PCL's
reference address comes from a counter and is never reused (`%p-ref-address`),
so an entry is never found under a new object; but nothing deletes it when the object goes away:
`keys %h` / `scalar %h` keep counting entries of dead objects, and a program
that keys a long-lived field hash by many short-lived objects keeps their
entries for good (a leak).  Probed perl 5.40.3:
`fieldhash my %h; { my $o = {}; $h{$o} = 1 } print scalar keys %h` is 0,
PCL 1.  Threads are not supported, so the clone rule has no case.  Task #6686.

Listed known divergences found by the s552c probe table (rare; they hold
for every tied hash, a field hash included, perl 5.40.3 vs PCL): `local
$h{$obj}` hands EXISTS and STORE the reference's STRING (perl: the
reference; perl's own restore DELETE gets the string); and a lexical
initialised with a reference and used ONLY as a hash subscript or a string
is kept as its string when no `tie %...` appears in the file (the
raw-numeric B-regime freeze, docs/raw-numeric-verdict.md) -- a hash tied by
a called sub (`fieldhash my %h; my $k = []; $h{$k} = 1`) then stores under
`ARRAY(0x..)`.  A key that is a sub's argument, or is used any other way
(returned, a method called on it), is the reference.  Task #6687.

Example: ``use Hash::Util::FieldHash qw(fieldhash id); fieldhash my %h; { my $o = {}; $h{$o} = 1 } print scalar(keys %h), "\n"; my $k = []; $h{$k} = 2; print exists $h{id($k)} ? "by id\n" : "no\n";`` -- first differing line: perl `0`, PCL `1`.

<a id="ns-package-stash-pp"></a>
## `Package::Stash`: PCL's own pure-Perl backend, and the answers it cannot make exact (s552c, listed)

**Perl behaviour:** Package::Stash (CPAN; namespace::clean's one way into the
symbol table) manipulates a package's symbol table through an XS backend or
the pure-Perl `Package::Stash::PP`, which aliases a scratch stash to the
package's (`local *__ANON__:: = $namespace`), reads the glob back out of the
stash hash, and asks `B` which slots a glob has.

**PCL behaviour (s552c, task #6634):** PCL's stash hashes are views, not the
symbol table (ns-live-stash-hashes), so the CPAN backend's `add_symbol`,
`get_or_add_symbol` and `list_all_symbols('SCALAR')` died, and namespace::clean,
which adds a symbol on every import, could not load.  PCL ships its own
`Package::Stash::PP` (`lib/Package/Stash/PP.pm`, a must-win shim written
from the module's documentation); the real `Package::Stash` front and
Module::Implementation still load and pick it.  It speaks symbolic
references -- `*{"P::n"}{SLOT}`, `*{"P::n"} = REF`, `delete ${"P::"}{n}`,
`keys %{"P::"}` -- which PCL answers from the package itself.  `new`,
`name`, `namespace`, `add_symbol`, `get_symbol`, `get_or_add_symbol`,
`has_symbol`, `remove_glob`, `remove_symbol`, `list_all_symbols` and
`get_all_symbols` answer as perl's for code, arrays, hashes and the IO slot,
and for scalars as below.  What differs, each listed with its task:

* `has_symbol('$x')` and `list_all_symbols('SCALAR')` answer "the package
  scalar holds a DEFINED value"; perl answers "the glob has a scalar slot"
  (true for a declared undef `our $x`, and for a name the compiled source
  mentions as `$P::x`).  #6681.
* `remove_glob` / `remove_symbol` of a name that is BOTH a sub and a package
  variable removes the sub; a symbolic `${"P::n"}` read afterwards still finds
  the variable (perl: undef); and after `remove_symbol('%x')` (or `@x`, `$x`)
  `has_symbol` and `*{"P::x"}{HASH}` still find the removed container.  #6682.
* `namespace` returns the stash VIEW: a store through it is lost.  #6683.
* An anonymous stash (`new` with a hash reference) and `add_symbol` of an IO
  slot with no value die naming the call (`Symbol::geniosym` answers undef
  under PCL).  #6684.
* `*x{IO}` is a GLOB reference under PCL (perl: an IO::File object), so
  `add_symbol` refuses it as an IO value and `remove_symbol` of another slot
  of a name whose glob holds a filehandle dies.  #6693.
* A package variable the file names LATER already exists at BEGIN time
  (`get_symbol('%foo')` in a BEGIN before `%P::foo;` answers a hash; perl
  undef): PCL declares a unit's package variables before its BEGIN blocks
  run.  #6692.

namespace::clean asks `has_symbol` only for a code slot and its
`%__NAMESPACE_CLEAN_STORAGE`, and decides what to restore after a
`remove_glob` with `get_symbol`, so none of these is seen through it.

Measured (s552c): Package-Stash-0.40's own tests, confined, one file at a
time, perl 5.40.3 beside PCL.  18 of its 27 files answer as perl's (five
skip in both: the anonymous-stash and XS files; `zzz-check-breaks.t` dies
alike in both, a module absent).  `warnings-taint.t` is perl's own death in
that runner (`-T` on the `#!` line).  The 8 that differ, by cause:
`basic.t` and `impl-selection/basic-pp.t` 9 rows each (#6682 6 and an extra
row, #6693, #6694, #6681); `get.t` 7 rows, then the IO-slot die (#6692 3,
#6684 / #6693 4); `io.t` dies after 2 (#6693); `edge-cases.t` 1 row, then the
anonymous-stash die (#6681, #6684); `extension.t` 3 rows (#6683);
`scalar-values.t` (B's SV classes, listed "B"); `stash-deletion.t` 1 row
(deleting a child namespace, ns-live-stash-hashes).

Example: ``BEGIN { $ENV{PACKAGE_STASH_IMPLEMENTATION} = 'PP' } use Package::Stash; our $zz; print Package::Stash->new('main')->has_symbol('$zz') ? "has\n" : "has not\n";`` -- first differing line: perl `has`, PCL `has not`.

<a id="ns-ternary-array-lvalue"></a>
## A ternary of two ARRAYS as a list-assignment target is assigned as a scalar (s552c, listed)

**NOT a limitation any more (audit s555n).**  `($c ? @a : @b) = LIST` assigns the
list to the chosen array, as in perl.  The text below is history.

**Perl behaviour:** `($c ? @a : @b) = (10, 20)` assigns the list to the
array the condition chooses (the ternary is an lvalue, and with array arms
the assignment is a LIST assignment).

**PCL behaviour:** the parenthesised ternary is lowered as a SCALAR
assignment target (the rule that is right for scalar arms, `($c ? $x : $y)
= V`), so the chosen array is left unchanged -- probed perl 5.40.3:
`our @a = (1, 2); ($c ? @a : @b) = (10, 20)` gives `[10 20]`, PCL `[1 2]`.
The ordinary spelling `@{ $c ? \@a : \@b } = LIST` is right.  Listed (rare:
met in no sample), task #6689.

<a id="ns-eval-multi-package"></a> <!-- RETIRED -->
## String eval with multiple package sections  [RESOLVED s551e, task #6306]

**NOT a limitation any more.**  The heading is kept so older citations
resolve.  An `eval` string (or `evalbytes`, or a `do FILE`, which compiles
its file as an eval text) that changes package more than once, or whose
leading statements before one `package X;` the narrow s353 whitelist did
not accept, used to die `PCL: unsupported in string eval: multiple package
sections`.  The entry said the refusal stood "until a real consumer
re-opens it"; Moo held two (Sub::Quote's text for a curried delegation,
`handles => { n => [m => @args] }`, and a test's `do FILE` of a file with
two `package` statements), and the reviewing session re-opened it
(2026-12-13).

Such a text is now ONE region of the eval's own package whose statements
are the document's top level as written, and every `package` statement in
it -- at the top level, in a bare block, in a sub body -- is lowered in
place, by the arm a `package X;` inside a block or sub body of a FILE takes
(`docs/ir-spec.md` 9.1, "An eval text with several package sections").
The single-switch shapes below keep their own collapse and their emission
is unchanged:

```perl
eval 'package A; our $x = 1; package B; our $y = 2; 1';   # works (s551e)
eval 'my $v = some_free_global(); package X; $v';         # works (s551e)
eval 'package Foo 1.2;';  eval 'package Foo { 1 }';       # one switch (#1587)
```

What is left of the family is listed elsewhere: a text that ENDS in a
`package NAME;` statement answers NAME, not the value of the statement
before it ([ns-block-ends-in-package](#ns-block-ends-in-package)); a
versioned `package NAME VERSION;` nested in a sub body is refused in a file
and in an eval text alike (`Parser2 TODO: versioned nested package
statement`).

<a id="ns-eval-unconvertible-decl"></a>
## String eval ending in an unconvertible declaration

**What:** an `eval` string whose last statement is a declaration whose VALUE
the lowering cannot produce. Most measured instances are input perl itself
rejects — `my $$x`, `my $$$x`, `my @$x`; but `my ($p, $q), $x` as the LAST statement
is valid perl and is refused too (#7574, audit s555n; put `1;` after it), and so is
`my($a,$b),$x,my($c,$d)` without `use strict`.

**Error:** `PCL: unsupported in string eval: trailing declaration has no value`

**Why:** an eval returns its last statement's value; for a trailing `my`/`our`
the lowering converts the declaration into a value-producing form, and a few
shapes have no such form. All five sweep events are perl-INVALID source from
lexer-torture rows that assert perl *rejects* them, so a non-empty `$@` is
the answer those rows want (CLAUDE.md principle 9 — PCL is a transpiler for
valid Perl, not a validator, but it must not silently accept nonsense).

**Why it is NOT statement-level** (task #1037's classification, s466): as with
the sibling entry above, the unit is the eval — a discarded emission cannot
carry a run-time form, and `$@` is where perl puts a compile error too.

**Owner:** task #242.

<a id="ns-eval-tail-compile-time"></a>
## The value of an eval text whose LAST statement does nothing at run time (s550e, listed)

**Perl behaviour:** an `eval STRING` (or `do FILE`) whose text ends in a
statement that does nothing at run time -- a `use`, a `BEGIN` block, a
named `sub`, a `package NAME;` -- answers by context: in LIST context the
empty list, in SCALAR context the value of the last statement that RAN.
A text with no run-time statement at all is the empty list / undef in both:

    my @l = eval "1; use strict;";             # perl: ()   PCL: (1)
    my @l = eval "7; sub zz {1}";              # perl: ()   PCL: (7)
    my $s = eval "my \$q = 8; package Bar;";   # perl: 8    PCL: undef
    my @l = eval "\n# comment\n";              # perl: ()   PCL: ()  (s550e, #6403)

**PCL behaviour:** a text with NO run-time statement is the empty list /
undef (s550e, task #6403: it used to answer the symbol of a head form).  A
text with a run-time statement BEFORE a compile-time tail answers that
statement's value in both contexts; `my ...; package NAME;` at the end
answers the empty list.  A text with a `package NAME;` statement whose
run-time statements are followed by a named sub (`package Q1; my $x = 5;
sub a { 1 }`) answers undef in scalar context (perl: 5; s552c, #6688).
`8; package Foo;` (a refusal until s551e,
[ns-eval-multi-package](#ns-eval-multi-package)) answers "Foo": the
listed [ns-block-ends-in-package](#ns-block-ends-in-package).

**Rationale:** listed by the census rule (rare: a text that ends in a
declaration is a module body, read for its side effects, and `require`
checks a module's TRUE value, which the ordinary `1;` before the
declarations already gives -- met in no sample).  Probes: s550e
`m2/p06-mixed.pl` (perl 5.40.3).

Example: ``my @l = eval "7; sub zz { 1 }"; print scalar(@l), "\n"; @l = eval "1; use strict;"; print scalar(@l), "\n";`` -- first differing line: perl `0`, PCL `1`.

<a id="ns-form-above-64k"></a>
## A generated form too large to compile: a top-level form above 64k characters that cannot be split, a sub body above 600k

**What is left (s550c, task #6154 -- rewritten from the s466 entry):** the
compiler now keeps most large files under the cap by construction, and refuses
only what it cannot split:

- a large CONSTANT literal (`my %h = (...)`, `our @a = (...)`, `use constant
  T => {...}`, `return {...}`, a nested table) is emitted as data,
  `(p-const-tree (quote SPEC))`, and its quoted text is not counted (face 1a;
  ir-spec 2.4c); nor is a string literal's text (a file name printed into
  every anonymous sub made the refusal depend on the install directory);
- a top-level BARE block whose one form is refused is SPLIT on the unit's
  second attempt -- its `my`s promoted to cells renamed within the block, each
  statement a top-level form of its own (face 1b; Parser2 `_split_block_p`);
- a file-level `my` followed by more than 40 `eval` blocks is promoted so each
  statement is its own form (face 3: the compile is bounded by the non-local
  exits in one form, not by its text);
- a named sub body past the cap compiles at the cheap policy (face 2; ir-spec
  5.1);
- a sub (named or anonymous) or a file's top-level form that holds more than
  16 `eval { }` / `local` scopes compiles their bodies out of line (s555k, #6642; ir-spec 5.1 "A body of many exits"),
  and a comma list in tail position is emitted once, not twice per nesting
  level (#6883): the constructor Moo generates for a class of 40 type-checked
  attributes compiles, where some 15 exhausted the heap.

**Still refused -- error 1:** `PCL: unsupported: a single generated top-level
form of N chars exceeds the 64000-char limit (it would exhaust the SBCL
compiler heap at load): …` -- when ONE statement lowers past the cap by itself
(a `foreach` over a list of some 200 anonymous subs; one huge expression), or
when the oversized form is a block that cannot be split: a labeled block, a
`last` / `next` / `redo` / `goto` that could land on it, a `local`, a `package`,
a match (`=~`, `m//`, `s///`: the block is a match-variable scope, #684) or a
non-`my` declaration (`our`, `state`, a `my` inside an expression) at its own
level, or a `my` the promotion refuses.

**Still refused -- error 2:** `PCL: unsupported: a sub body of N chars exceeds
the 600000-char limit (it would exhaust the SBCL compiler heap even at the
cheap policy): …` -- one named sub whose emitted body is past 600k chars (640
fully unrolled hash rounds were 538k and compiled in 755 MB).

**Not refused, can still exhaust the heap at load (the EXHAUSTED face):** a
form under the cap that holds many non-local exits other than `eval` blocks --
60 `local` blocks or 60 loops in one file-level scope compile in 573-700 MB;
past ~100 they need more than the 1 GB heap.  Measured in task #6154 (what
bounds the compile); counted by the runners' `exhausted N` line.  **A sub
body is bounded by what it holds too, not by its characters** (the s551
review's probe at s550c's merge, `gen4.pl`: one sub whose unrolled rounds
assign the same two lexicals in every round, `$a = ($a * 31 + N) % M; $c ^=
...`): 368 rounds are a 63,665-char body, UNDER the cap, compiled at the
default policy -- heap exhausted (so on the base); 700 rounds (120k, the cheap
policy) compile in 570 MB and 1,000 (171k) in 797 MB, both identical to perl;
1,400 rounds (240k, far under error 2's 600k) exhaust the heap at the cheap
policy.  The 600k ceiling was measured on one generator; what bounds a body is
most likely the assignments to one variable (the mechanism of #6153).  Listed,
not filed: a generated, fully unrolled body is rare, and the real one of the
sample (Digest::SHA::PurePerl) compiles.  These figures are for SBCL's 1 GB
heap, which every instrument still has; a program run by `pcl` has a heap sized
from the machine since s555af (Linux; elsewhere SBCL's default until #2196;
docs/caching.md 1c), so such a form costs it
memory and time before it is an error: the compile runs in the program's own
process and has no smaller heap of its own.

**Why the cap stays:** SBCL's register allocator grows superlinearly in form
size; a 162k-char form OOMed a 1 GB heap outright.  The limit is never raised
(RULED s346 §2); what changed is what is MEASURED (code, not data or string
text) and that a block the compiler can split is split.

**Why it is NOT statement-level** (task #1037's classification, s466): the
unit is a GENERATED form, not a source statement, discovered after lowering;
replacing one statement inside it with a die leaves it just as oversized.

**Revisit if:** a sampled program or a CPAN distribution is refused by error 1
or 2, or EXHAUSTED by the non-eval face -- the next step is splitting a
foreach's list (evaluate the anonymous subs one form each into a vector) or
counting `local` / loops in the promotion criterion with a corpus that keeps
its emission.

**Owner:** tasks #230 / #242; #6154 (the s550c work and its measurements).

Example: ``my $t = 'for my $f (' . join(',', map "sub { my \$x = shift; \$x = \$x * $_ + 1; \$x .= 'abc'; substr(\$x, 0, 3) . join(',', map { \$_ + $_ } 1..3) }", 1..300) . ') { $n++ } $n'; our $n = 0; print eval($t) // substr($@, 0, 90), "\n";`` -- first differing line: perl `300`, PCL `PCL: unsupported: a single generated top-level form of 134859 chars exceeds t...`.

<a id="ns-our-alias-region"></a>
## An `our` alias whose requalified region contains a nested package statement or an inner-scope re-declaration

**What:** inside one block, an `our @x` declared after an in-block `package`
statement, where the region after a later `package` switch either contains a
*nested* `package` statement, or re-declares the same variable in an INNER
scope (a nested block, a sub body, or a `foreach my $x` head).

```perl
{ package tmp; our @c = (1,2);
  package main;
  { my @c = (9); }     # inner-scope re-declaration
  print "@c\n";        # PCL: unsupported (perl: tmp::c, i.e. "1 2")
}
```

**Error:** `PCL: unsupported: `our` alias for '@c' re-declared in an inner
scope of the same block` (or `… followed by a nested package statement …`).

**Why:** `our @x` binds the bare name to the *declaring* package's variable
for the rest of the enclosing scope, and a later `package` statement does not
re-home it — so the uses after the switch are requalified to the declaring
package. That rewrite is a flat one over the region. A block-level
re-declaration is fine (it simply ENDS the alias, #251/M7), but an
inner-scope one does not: the inner binding expires at its own scope's end
and the OUTER alias RESUMES, which a flat region rewrite cannot express.
Refusing beats requalifying the wrong half.

**Why it is NOT statement-level** (task #1037's classification, s466): the unit
is a REGION — the run of statements whose bare names must be requalified — not
a statement.  Emitting the die at the declaration would leave every statement
of the region compiled with the *wrong* variable identity; they are unreachable
only within that one top-level form, so a sub defined inside the region and
called from elsewhere would still run the mis-homed code.  Refusing the file is
the only answer that cannot be silently wrong.

**Revisit if:** the requalification is rebuilt as a scope-walk rather than a
region rewrite — then both shapes fall out.

**Owner:** tasks #251 / #242.

<a id="ns-anon-sub-prototype-attr"></a>
## `:prototype(...)` on an anonymous sub at the START of an expression

**RESOLVED (s527b, 2026-10-29):** PCL's own PPI no longer lexes `sub :attr` as a label (vendor/PPI, group S, ppi-upstream-bugs.md §7); the prototype is KEPT (`(sub :prototype($) { 42 })` answers `$` from `prototype`, as perl does) and nothing is announced.  The text below is the history.

**What:** the prototype attribute is DROPPED (loudly) when the anon sub
carrying it opens an expression — after `(`, `[`, `{` or a `,` that starts a
fresh expression statement:

```perl
my @a = (sub :prototype($$) { 1 }, 2);   # PCL: prototype dropped, announced
my $b = sub :prototype($) ($x) { $x };   # fine — the ordinary spelling works
```

**Message (stderr, at transpile time):** `PCL: attribute `:prototype($$)` on
an anonymous sub at the start of an expression is dropped (PPI lexes it as a
label; see docs/ppi-upstream-bugs.md §7)`

**Why:** PPI 1.291 lexes `sub :attr` at expression start as
`Label('sub :') Word('attr')` (upstream bug, `docs/ppi-upstream-bugs.md` §7).
`Pl::Parser::_extract_prototype_attributes` — which normally turns
`:prototype(…)` into a runtime `__pcl_set_prototype` wrap — keys on a
`PPI::Token::Attribute`, so it never sees this spelling, and it cannot be
re-run after the repair without a serialize+reparse that would just re-create
the mis-lex. The repair (`_normalize_anon_sub_attrs`) therefore drops the
attribute so the code RUNS, and says so.

The loss is effect-only: an anonymous sub has no name for the call-site
parser to consult, so even the correctly-lexed spelling only records the
prototype at runtime. Announcing rather than dying follows the s329 boundary
(`docs/fable-answers-s328.md` §1) — before the repair the whole statement was
silently replaced by a PARSE ERROR comment, which is the failure this entry
exists to prevent.

**Prototypes ending in `$` (s367, #270):** these are the same drop, but they
reach it by a second layer of the mis-lex — `prototype($)`'s closing paren is
tokenized as the magic variable `$)`, so PPI swallows the sub's block into
the attribute's parens (`docs/ppi-upstream-bugs.md` §7b). Every prototype
whose text ends in `$` is affected (`($)`, `(;$)`, `($;$)`, …). They are
repaired at source level before the §7 pass and land on this same
announce-and-drop path; the message is identical. Before s367 they did not
reach the announce at all — the §7 repair declined SILENTLY and the whole
statement vanished at exit 0. That silence is now a die: a `sub :` Label is
only ever produced by this mis-lex, so a run that does not end at a Block is
known-mangled input the repair does not cover, and it says so by name.

**Revisit if:** the mis-lexed spelling turns up in real code (it appears in
neither audit population today — s367 re-measured: 15 sources across both
populations carry a `sub :ATTR` spelling, none of them this one), or PPI
fixes the lexer — then the repair can produce proper `Attribute` tokens and
let the existing extractor run.

**Owner:** tasks #268 / #270.

---

<a id="ns-variable-attributes"></a>
## Attributes on a variable declaration (`my $x : shared`, `my @a : Foo(1)`)

**Perl behaviour:** an attribute list on a `my` / `our` / `state` declaration is
a compile-time call: perl looks up `MODIFY_SCALAR_ATTRIBUTES` /
`MODIFY_ARRAY_ATTRIBUTES` / `MODIFY_HASH_ATTRIBUTES` in the declaring package
(or in the class of a typed lexical) and passes it the package, a reference to
the fresh variable, and the attribute names.  Whatever the handler returns
unconsumed is a compile ERROR — `Invalid SCALAR attribute: Foo at … line N` —
so an unhandled attribute stops the program from compiling at all.
`attributes::get()` reads back what `FETCH_*_ATTRIBUTES` reports.

**PCL behaviour:** the attribute list is STRIPPED from the declaration before
anything else reads the statement, and the declaration then behaves exactly
like the same declaration without it (`my $x : shared = 1` binds and
initialises `$x` normally).  No `MODIFY_*_ATTRIBUTES` handler is called, no
attribute is recorded, and an attribute perl would reject is accepted.  Each
distinct attribute is ANNOUNCED once per file on stderr:

    PCL: attribute `:shared` on a variable declaration is dropped
    (MODIFY_*_ATTRIBUTES is not called; see docs/not-supported.md)

**Rationale:** this is rule 12's effect-only ANNOUNCE case
(`docs/fable-answers-s328.md` §1) — the declaration still binds the right
variable with the right value, so nothing downstream consumes a wrong VALUE;
only the hook does not run.  It is the same treatment attributes on a `sub`
already get (they are dropped by `Pl::PExpr`'s cast/attribute strip), and
stripping is what makes the declaration lower at all: before s395 the `:` was
read as an ordinary trailing operator, so `my $x : shared = 1;` lowered as a
bare `my $x` plus a discarded expression and printed EMPTY — a silent wrong.

**Cost, measured (s395):** `t/op/attrs.t` 0 → 28 ok / 61 not-ok (it was a whole
TRANSPILE-FAIL file), `t/uni/attrs.t` 0 → 8 / 26.  The remaining failures are
this entry: rows that require the compile error, and rows that read attributes
back through `attributes::get` (`undef-fn:attributes::pl-_guess_stash`).

**What would LIFT this:** implementing the attribute protocol — dispatch to
`MODIFY_*_ATTRIBUTES` at the declaration site, die with perl's message on what
comes back unconsumed, and a `lib/attributes.pm` shim for `get`/`reftype`.
That is a feature, not a rephrasing of this entry; filed as task #322 with the
row counts above as its bar.  Nothing about the box model blocks it.

**Owner:** task #322 (attribute protocol); the strip itself is #314 family F-A2.

Example: ``sub MODIFY_SCALAR_ATTRIBUTES { print "MOD @_[2..$#_]\n"; () } my $x : Foo = 5; print "$x\n";`` -- first differing line: perl `MOD Foo`, PCL `5`.

---

<a id="ns-regex-script-run"></a>
## Regex script-run assertions `(*script_run:…)` / `(*sr:…)` (and the atomic pair)

**Perl behaviour:** perl 5.28+ has `(*script_run: PATTERN)` (short form `(*sr:`)
and `(*atomic_script_run: …)` / `(*asr:`), which match only when every character
the group consumed belongs to a single Unicode script — the defence against
mixed-script spoofing (`раураl` with a Latin `l`).

**PCL behaviour:** not supported.  PCL's regex engine is cl-ppcre, which has no
script-run assertion, so the pattern fails to compile and every assertion built
on it diverges.

**Cost, measured (s395):** `t/re/script_run.t` is 185 rows, all of them.  The
file is registered as XDIFF (`baselines/perl-suite-expected.tsv`) — it still runs
and still prints its row count every sweep, so the number stays visible as a
fix target.  Its rows were never passing: before #202 made `unlike()` able to
fail, a pattern cl-ppcre refused to compile was reported as a PASS, which is
why the file's count DROPPED to zero when that hole was closed (s393, #315).

**What would LIFT this:** PCRE2 has had script runs since 10.33, so the PCRE2
backend (task #71) retires this registration outright.  Task #196
(exponential backtracking) is the same engine family.  This is non-support of
the CURRENT engine, not of PCL.

**Owner:** tasks #71 / #196; registration mechanics, task #320.

Example: ``print eval { "abc" =~ /(*sr:\w+)/ ? "m\n" : "no\n" } // "died: $@"; print eval { "a\x{430}b" =~ /^(*script_run:\w+)$/ ? "m\n" : "no\n" } // "died: $@"; print eval { "abc" =~ /(*asr:\w+)/ ? "m\n" : "no\n" } // "died: $@"; print "end\n";`` -- first differing line: perl `m`, PCL `died: Quantifier '*' not allowed in regex; marked by <-- HERE in m/( <-- HERE...`.

---

<a id="ns-regex-extended-class"></a>
## Regex extended character classes `(?[ … ])`

**Perl behaviour:** perl 5.18+ has `(?[ ... ])`, a set-operation syntax inside a
pattern — union `+`/`|`, intersection `&`, subtraction `-`, symmetric difference
`^`, complement `!`, over bracketed character classes and `\p{}` properties, with
whitespace ignored and nesting allowed.

**PCL behaviour:** not supported — cl-ppcre has no equivalent, and the syntax is
not a rewrite of ordinary alternation (intersection and subtraction have no
plain-class spelling).

**Cost, measured (s395):** `t/re/regex_sets.t`, 96 perl rows.  With
`capture_warnings` added to the transpilable `t/test.pl` stub (task #320 step 1
— it had been an `undef-fn` crash that stopped the file after 53 rows), the
file now runs end to end at 4 ok / 84 not-ok; the 84 are this entry.
Registered as XDIFF, still counted every sweep.

**What would LIFT this:** nothing currently planned — `(?[ ])` is perl-only, and
PCRE2 does NOT implement it, so task #71 does NOT retire this registration
(unlike the script-run entry above).  Lifting it means implementing set algebra
over character classes in the pattern translator.

**Owner:** task #320 (registration); no implementation task filed.

Example: ``print eval { "b" =~ /(?[ [a-z] - [aeiou] ])/ ? "m\n" : "no\n" } // "died: $@";`` -- first differing line: perl `m`, PCL `died: Character '[' may not follow '(?' in regex; marked by <-- HERE in m/(? ...`.

---

<a id="ns-warnings"></a>
## Warnings-gated diagnostics are absent (`use warnings` is not modelled)

**Perl behaviour:** most perl diagnostics are DEFAULT-OFF and switched on by
`use warnings` (or `-w`) in the enclosing lexical scope: `Use of uninitialized
value $x in addition (+)`, `Odd number of elements in hash assignment`,
`Reference found where even-sized list expected`, `Argument "…" isn't numeric`,
and the rest of the `uninitialized`/`numeric`/`misc` categories.

**PCL behaviour:** absent.  PCL tracks no warnings state anywhere (grepped
`Pl/` and `cl/`, s337c), so every diagnostic it has is UNCONDITIONAL — and
unconditional is the wrong answer for a default-off one: emitting `print() on
unopened filehandle` unconditionally broke `fileio-02.t` and
`transpile-test-09.t` (measured s337c).  So the standing rule is that a
default-off diagnostic stays ABSENT rather than being emitted always.

**Five default-off warnings are printed always** (audit s555n), and call
`$SIG{__WARN__}`: `join` over undef (#2940), `sprintf`'s redundant argument (#5211), its
missing argument and invalid conversion, and `substr outside of string` (#7579).

What DOES work, and is not part of this gap: `warn` itself, `$SIG{__WARN__}`
(so `capture_warnings` and the `warning_is`/`warning_like`/`warnings_like`
helpers evaluate honestly), and every diagnostic perl emits unconditionally.

**What would lift it:** task #221 — a minimal model (`use warnings`/`no
warnings` compiled per lexical scope into one dynamic boolean the runtime
consults; no categories).  It was UNSCHEDULED pending its own trigger, "the
first test family or CPAN module whose failure is *warning not emitted*".

**s399 IS that trigger.**  Task #323 replaced three `t/test.pl` stubs that had
been manufacturing a pass (they ran the code and never compared the warning —
the #202 class) with the real implementations, and the rows that had been
silently green became honest failures:

- `perl-tests/assignwarn.t` — 20 rows (96/20 vs 116/0 before), every one a
  `Use of uninitialized value` the compound assignment operators must warn;
- `perl-tests/hashassign.t` — 4 rows (305/4 vs 309/0), the `Odd number of
  elements in hash assignment` and `Reference found where even-sized list
  expected` pair, each in its plain and its `($s, %h)` spelling;
- `perl-tests/time.t` — unchanged at 72/0: its `warning_is` rows expect NO
  warning, and PCL emits none, so they pass honestly.
- `perl-tests/flip.t` — 13/1 → 12/2 (s543v): its `like($warn,
  qr/uninitialized/)` row passed only because the numeric flip-flop printed
  its `$.` uninitialized warning UNCONDITIONALLY; that default-off diagnostic
  is now absent like every other one (a program without `use warnings` — a
  compound assignment's flip-flop, `$m += 1 .. 3` — printed a stderr line
  perl does not).

In the companion suite the population is CLOSED and was measured whole — eight
files call the three helpers anywhere under perl's `t/`, and all eight were
run:

- `t/op/assignwarn.t` 116/0 → 96/20 and `t/op/hashassign.t` 309/0 → 305/4 (the
  same files as above), plus `t/op/numify.t` 32/0 → 21/11 (`Argument "…" isn't
  numeric` — each string's numified VALUE is asserted separately and PCL passes
  those).  All three registered XDIFF; `op/assignwarn.t` opts out of the ROW
  check as `*rows-unstable*` because the file iterates `keys %should_warn`, so
  both sides emit rows in per-process random order.
- `t/op/utf8decode.t` 644/42 → 620/90, and it stays UNEXPLAINED on purpose:
  86 of the 90 are this entry (the malformed-UTF-8 warnings), but 4 —
  "Got expected Unicode characters" — are a PRE-EXISTING divergence of a
  different kind, verified by re-running the file in a worktree at `f8ffd56`.
  All-or-nothing, so no registration until those four have a cause.  Note the
  file's row count now MATCHES perl's 710: the old stub emitted one row where
  perl emits two, which is what produced the "PCL's TAP numbering is offset for
  592 rows" note the snapshot used to carry.
- `t/op/time.t`, `t/op/inc.t`, `t/op/split_unicode.t`, `re/subst.t` — UNMOVED.

**Owner:** task #221.  A row failing for this reason is a registration, not a
regression — and it stops being one the day #221 lands.

**A row can be MISSING for this reason, not merely failing (s473t1).**  When
the assertion is INSIDE the handler — `local $SIG{__WARN__} = sub { pass("…") }`
— no warning means no row at all, which the sweep sees as shortfall, not as a
failure.  `perl-tests/length.t` is exactly that: its whole 2-row hole is the
two `pass()` calls at lines 184 and 191 (`'print length undef' warned` and
`[perl #106726] no crash with length @lexical warning`).

---

<a id="ns-will-not-stay-shared"></a>
## A NAMED sub whose captured lexical is re-created per call or per iteration (perl's "will not stay shared")

**Perl behaviour:** a named sub is compiled ONCE and closes over the pad entry
that exists at compile time.  When the enclosing `my` is re-created on every
call or every loop iteration, the sub therefore keeps the FIRST instance and
never sees the later ones — which is why perl emits `Variable "$x" will not
stay shared` for exactly this shape.  Perl's own `t/op/closure.t` is built
around the rule and asserts its answers.

**PCL behaviour:** the captured lexical is PROMOTED to a package-level cell
that the hoisted sub and the in-place code share, so the sub reads the LAST
value written rather than the first instance.  Four shapes, all probed
against perl 5.40.3 (the first three s405, the fourth s410):

```perl
for my $i (1, 2) { my $z = 10 * $i; sub h2 { $z } }  print h2();
#   perl: 10        PCL: 20
my $n = 0;
while ($n++ < 2) { my $w = 100 + $n; sub h5 { $w } } print h5();
#   perl: 101       PCL: 102
my $w = 10; sub uses_w { $w }
foreach my $w (1, 2) { sub in_loop { $w } }          print in_loop();
#   perl: undef     PCL: 10
sub outer { my $x = shift; sub inner { $x * 2 } inner() }
print outer(3), " ", outer(4);
#   perl: 6 6       PCL: 6 8
```

A closure in the arguments of a `use` line is the same case (a `use` line is a
BEGIN block, s556h, #8622): `for my $i (1, 2) { my $d = $i; use M x => sub {
$d++ }; ... }` shares every iteration's `$d` in PCL, the first one's in perl.

The fourth is the per-CALL member of the family — an enclosing sub's
PARAMETER, which is re-created on every call, captured by a nested PLAIN
`sub`.  Before task #377 it was a CRASH (an unbound promoted name), so the
divergence is what it turned into, not a new loss.  Written with `my sub
inner` instead — which is how post-5.26 code spells a private helper, and the
spelling the shape is usually reached through — PCL and perl AGREE (6 8),
because a lexical sub is re-created per call in perl too.  Since s543ab
(#2644) that holds for a captured `my` WITHOUT an initialiser as well, and for
a recursion: a `my` whose every capturer is a `my sub` is a NEW variable at
every execution of its declaration (`p-my-cell`, ir-spec 2b.3a).  A NAMED
capturer keeps the shared cell of this entry: `sub c { my $n; sub b { $n++ }
b() for 1 .. 2; $n } print c(), " ", c()` — perl `2 ` (the second call's `$n`
is a new, unread variable; `b` keeps the first), PCL `2 4`.  Two references
to a `my sub` taken in two executions still share one variable (#5720).

**What DOES match perl, and is not part of this gap** — the shapes that make up
almost all real code:

* the static-variable idiom, `{ my $x = 5; sub getx { $x++ } }` — a file-level
  block's lexical is created once, so perl shares it too (5 then 6, both);
* a named sub inside a NAMED sub (`sub outer { my $s = 70; sub h4 { $s } }`) —
  both give the first-instance answer (undef before `outer` runs, 70 after);
* the foreach loop VARIABLE captured by a named sub — both give the variable
  from OUTSIDE the loop, because `foreach` localizes and restores it (task
  #347, which made this shape compile at all: it used to be a hard refusal that
  cost the whole file);
* two same-named lexicals, one promoted and one block-scoped — the promotion
  machinery renames, so each sub sees its own.

**What would lift it:** the hoisted sub needs its own never-written cell when
the enclosing lexical's storage is per-call or per-iteration, instead of
sharing the promoted one.  That is a change to the promotion decision (which
lexical a nested named sub may share), not to the hoist — sized but not
scheduled.

**Why it is registered rather than refused:** the refusal it replaced took the
WHOLE FILE with it — `t/op/closure.t` builds programs of exactly this shape and
runs them in a child, so a compile-time die there cost every row of the child.
A wrong answer in this family is not silent in any measurement PCL runs: it
surfaces as a failing TAP row.

**A lexical sub in a loop body belongs to this family too** (#337 shape 10):

```perl
for my $i (1, 2) { my sub g { "g$i" } print g(), " " }
#   perl: g1 g2     PCL: the capture refusal, or one sub for both iterations
```

`my sub g` compiles to a hoisted named sub like any other, so it cannot be a
fresh closure per iteration.  The scope-unique rename (#337, below) gives it
its own NAME; what it cannot give it is its own per-iteration CELL, which is
the same promotion-decision change described above.

<a id="ns-my-sub-only-body"></a>
## A sub whose ONLY statement is a `my sub` declaration returns a value (s546, listed)

```perl
use feature 'lexical_subs';
sub f { my sub inner { 42 } }
my @r = f(); my $s = f();
print scalar(@r), " ", defined $s ? "[$s]" : "undef", "\n";
```
- perl 5.40.3: `0 undef` (the declaration is no statement with a value: the body is empty)
- PCL: `1 [1]`

SILENT, and listed as RARE (the s545 ruling on rare findings): a body that only
declares a lexical sub and never calls it does nothing in perl.  With any
statement before the declaration both sides return that statement's value
(`sub g { print ""; my sub inner { 42 } }`: one element on both).  Found by the
method review's study agents, probed once on MAIN-READY-132
(`~/pcl-agent-scratch/s546/review/q6/f1b.pl`).

<a id="ns-unary-plus-one-paren-lhs"></a>
## A unary `+` before a ONE-element parenthesised left side assigns a scalar (s548b, listed)

```perl
my $x; my $c = (+($x) = (7, 8));
print "$c $x\n";
```
- perl 5.40.3: `2 7` (the parentheses survive the `+`: a list assignment)
- PCL: `8 8` (the `+` unwraps `($x)` to `$x`: a scalar assignment of the
  comma expression)

SILENT, and listed as RARE (the s545 ruling on rare findings).  Every other
`+` left side is perl's since s548b (#1956): `+() = LIST` (perl's own
`t/op/eval.t` writes `is +()=eval '++', 0`), `+($x, $y) = LIST`, `+(@a) =
LIST`, `+@a = LIST` -- `Pl::PExpr::thru_unary_plus` reads the left side as
the node the `+` arm emits, and that node is `$x` for `+($x)`.  Without the
`+` (`($x) = (7, 8)`) both agree.  Probed once on 74de43a1
(`~/pcl-agent-scratch/s548/s548b/m2/probe2.pl`, rows `plus +($x)=`).

<a id="ns-operator-named-subs"></a>
## Subs NAMED by punctuation, and operator-shaped DSL spellings (List::Gen; s547a, listed rare)

**Perl behaviour:** a glob can hold a sub under a punctuation name, and perl
calls it through the ordinary sub spellings: List::Gen's `import` does
`*\ = \&cap`, so `&\(1 .. 3)` calls `main::\`; its operator subs are taken as
`\&+` and `\&*` (`foldl \&+`, `2->${\\&+}(3)`).  The same distribution builds
a DSL on the overridden glob operator (`<1..>`, `<1.. while \< 10>`, `<0...>`)
and on "hyper operator" spellings (`<<+>>`, `>>R,>>`).

**PCL behaviour:** each such statement is DROPPED at transpile time,
announced (`PCL: statement dropped at F line N`) and a trappable die where it
stood.  A sub with an ordinary name taken as `\&name`, the glob operator
itself (`<*.c>`) and `CORE::GLOBAL::glob` set at compile time work.  (The
same distribution's `t/listgen_lazy_haskell.t` stops on an ORDINARY cause,
#6151: `"@$fac[0 .. 10]"` inside a block that switches package.)

**Rationale:** listed by the census rule (rare: every spelling here was met in
ONE distribution of the CPAN-R sample, List-Gen, whose tests exercise its own
DSL; PPI does not round-trip several of its files).  The block-form
`gen {...} LIST` that List::Gen::Lazy re-exports by a glob tag is a separate,
ordinary cause (#2610).

Example: ``no strict; *{"main::+"} = sub { $_[0] + $_[1] }; print eval { my $r = \&+; $r->(2, 3) } // "died: $@", "\n";`` -- first differing line: perl `5`, PCL `died: PCL: statement not supported at x.pl line 1: my $r = \&+; -- Got op '+'...`.

<a id="ns-deep-recursion"></a>
## Deep recursion: about 15,000 nested calls (SBCL's binding stack; s551d, #1929 #2113 #2556)

**Perl behaviour:** perl has no recursion limit.  A recursion grows on the heap
until memory runs out (perl runs each shape below at 100,000 deep in about
0.05 s and 60 MB); a runaway one dies `Out of memory!` (5.40.3: `Out of memory
in perl:util:safesysrealloc`), exit status 1, after the END blocks, and
`eval {}` does not trap it.  (`-w` warns `Deep recursion` at 100 levels; that is
a warning, not a limit.)

**PCL behaviour:** every Perl sub frame binds four to nine Lisp special
variables, and SBCL keeps those bindings on its BINDING stack, a fixed 1 MB
compiled into SBCL's runtime (BINDING_STACK_SIZE; no command-line option sizes
it, in 2.5.2 or 2.6.0).  The deepest recursion that runs (measured s551d, SBCL
2.6.0):

| shape | deepest that runs | dies at |
|---|---|---|
| a named sub, a method call, a `&$code` call, a sub defined by a string eval | 15,305 | 15,500 |
| an anonymous recursive closure; a sub with a `local` | 10,045 | 10,240 |
| a chain of `goto &sub` / `goto &$code` (perl: any length, one frame; s555v, SBCL as above) | 7,642 | 7,679 |
| a sort block whose comparator recurses | 6,734 | 6,831 (perl itself dies by SIGSEGV between 2,000 and 4,000 here) |
| a named sub whose recursive call is a proven-insensitive site (`return 1 + down($n - 1)`, ir-spec §4) | 12,188 | 12,383 -- and 10,045 / 10,240 once the program has replaced a proven sub (Memoize; the guard of #6560 then binds the context at the site), as with `PCL_OPT=-insensitive-call` |

The control stack (512 MB, `tools/lib/PCLSbcl.pm`) is not the limit: 160 bytes a
named frame.  Past the limit the program DIES, as perl's does when memory runs
out, in one line -- after the one note SBCL's C runtime prints first:

```
INFO: Binding stack guard page unprotected
PCL: recursion too deep (the binding stack is exhausted) at prog.pl line 2.
```

exit status 1, through the END phase (they see `$?` = 1); `eval {}` and a
string eval do not trap it, nor does `$SIG{__DIE__}` see it.  The line names
perl's FILE and line of the statement that was running when the stack ran out
(`(eval 0) line 0` under `PCL_OPT=-line-track`).  A control stack that runs out
(a smaller `--control-stack-size`) says `control` in the same line.

**Rationale:** 66,000 or 100,000 frames need a call frame that binds NO
special variable (one binding a frame still caps at ~61,000): the context
(`*wantarray*`), the current package, the frame depth and the caller's context
passed or saved without a dynamic binding -- a calling-convention redesign
(#233, and the wantarray work of rule 8), not a parameter.  Relocating the
binding stack at start-up is not possible on x86-64 SBCL (its non-local-exit
points keep the stack's address in their frames).  The design options and what
not to retry are on #1929.  ON HOLD (the owner, 2026-12-13; `docs/DECIDED.md`
`## s551`): about 15,000 calls deep is an acceptable limit, and the redesign
is not scheduled.  Ordinary programs recurse far less deep (a tree
walk, a recursive descent parser: tens to hundreds); Rosetta's
`Count-the-coins` is a program that needs more.

**Affected tests:** perl's `t/op/recurse.t` rows 27 28 (66,000 deep, the
companion); perl-tests `recurse.t` rows 27 28 (the same program in a child:
its output and its status 1).  A file whose own recursion runs out is a CRASH
in the sweep, as before (exit 1 with the TAP layer's "exited with 1").

Example: ``no warnings; sub d { my $n = shift; return 0 if !$n; my $r = d($n - 1); $r + 1 } print d(14000), "\n"; END { print "END $?\n" } print eval { d(20000) } // "trapped", "\n"; print "after\n";`` -- first differing line: perl `20000`, PCL `END 1`.

<a id="ns-tls-slots"></a>
## Too many package variables: SBCL's thread-local slots (s552e, #6704)

**Perl behaviour:** perl has no limit on the number of package variables, nor
on how many of them are `local`ized or used by `sort`: a symbol table grows on
the heap.

**PCL behaviour:** SBCL keeps a fixed table of thread-local storage SLOTS, and
a symbol takes one, for good, the first time compiled code binds it
dynamically (or tests `boundp` of it).  When the table is full the next one
HALTS the image: a fatal internal error, not a Lisp condition -- a C backtrace,
no END blocks, nothing to trap.  Since s552e an ordinary package variable
(`our $x`, `$Pkg::x`, `local $x`, an array or hash) takes NO slot (the cell
macros test the global value, `%p-cell-bound-p`; ir-spec 7.2), so what takes
slots is what is REALLY bound: the runtime's own specials (the core uses 565)
and `$a` / `$b` in every package with a general sort block (two each).  The
table holds 8,192 slots (`--tls-limit`, tools/lib/PCLSbcl.pm; SBCL's default
is 4,096), so the check below stops a program at about 3,550 packages that
each have a general sort block (the halt itself would come at about 3,800).
Measured s552e: hello takes 565 slots, 10,000 `our` variables in ten files
569, a Moo class 573.

The death, when it comes, is one perl-shaped line at the next CODE LOAD -- a
module's fasl or text (`require` / `use`), the script's text, a string eval --
once the image is within a sixteenth of its limit (7,680 slots of 8,192):

```
PCL: too many package variables (7700 thread-local slots of 8192 used) at prog.pl line 12.
Compilation failed in require at prog.pl line 12.
```

It is a plain `die`: a string eval traps it (and sets `$@`; the next load dies
again the same way), a `require` does not, and the END blocks run and read the
status of any uncaught die.  **The hole:** the check runs once per load, so ONE
load that alone takes more than a sixteenth of the limit -- more than 512 slots
at 8,192, i.e. more than 256 packages with a general sort block in ONE file --
can still run out in the middle and halt as before.

**What to do:** `PCL_TLS_LIMIT=N` (a positive integer; anything else dies)
raises the table for one run: a slot costs 8 bytes a thread (65,536 slots: +1
MB of RSS, measured s552e; nursery GC time does not move).  A `pl2cl
--executable` binary keeps the number in force when it was BUILT
(`:save-runtime-options`): it does not read `PCL_TLS_LIMIT` when it starts.

**Two neighbouring size limits.**  (1) THE HEAP OF THE EXIT BUILD: the
first run compiles the program's fasl after the program, in a forked worker
(docs/caching.md 2c); a program so large that the compile runs out of heap
(measured: 4,000 packages of `local`, a 4.6 MB text, SBCL's 1 GB heap; a
program run by `pcl` has a larger one since s555af on Linux, docs/caching.md 1c) is
simply not cached -- the program's output and status are its own, the
`.failed` marker says `exit 1: Heap exhausted, game over.`, and the next runs
go from the text.  (2) ONE FILE DEFINING A SUB OF THE SAME NAME IN MORE THAN
255 PACKAGES dies on its compiled run with a Lisp type-error (#6721): SBCL's
compiler hashes a function name by its symbol name alone, and its probe
length overflows at 256.  SBCL 2.5.2 through 2.6.3 have it; SBCL 2.6.4 ends
it (its NEWS: "the hash set for function names will incur collisions less
frequently").

**Rationale:** the slot table is SBCL's, fixed when the image starts.  `$a` /
`$b` are bound by `sort` for real (perl saves and restores them around the
sort), so they keep their slots.

**Affected tests:** none in the suites; `Pl/t/die-exit-status-01.t` row 35
(the death at a lowered limit) and `Pl/t/our-local-01.t` row 38 (5,000
`our` variables run).

<a id="ns-insensitive-begin-window"></a>
## A BEGIN-time call between an import of `f` and the file's own proven `sub f` (s551d, #6560)

**Perl behaviour:** `use Foo qw(f); sub g { my $x = f(); ... } BEGIN { g() }
sub f { ... }` calls Foo's `f` from `g` at BEGIN time, with the call's own
context; the later `sub f` replaces it ("Subroutine f redefined" under
warnings).

**PCL behaviour:** `g`'s call of `f` is compiled against the FILE's `sub f`
(a call written in the BEGIN block itself is not: it binds as usual); when that body is proven `:wantarray-insensitive` the site is a
`p-insensitive-call` (ir-spec §4), and the guard that makes such a site bind its
context watches only the names a p-sub install has marked -- the file's `sub f`
is installed after that BEGIN block runs.  So the call reaches the imported
body WITHOUT the context bind: if that body reads `wantarray`, it sees the
surrounding context instead of the call's (probed s551d: `my $x = f()` in a
void statement sees void, scalar in perl;
`scratch/s551d/m4/p/q09-beginwin2.pl` in the batch's worktree).  After the file's `sub f` is
installed every call is right, and every replacement AFTER the install (a glob
assignment, `local *f`, Memoize, an `eval "sub f"`, an import over it) binds as
perl's calls do.

**Rationale:** covering it would need every insensitive site to register its
name at load time (`load-time-value`), for a program that imports a name, defines
the same name itself and calls it at BEGIN time in between -- perl's own
redefinition warning case.  `PCL_OPT=-insensitive-call` binds every site.

**Affected tests:** none known.

Example: ``BEGIN { package Foo; sub f { print defined wantarray ? "scalar\n" : "void\n"; 1 } $INC{'Foo.pm'} = 1; require Exporter; our @ISA = 'Exporter'; our @EXPORT_OK = 'f' } use Foo 'f'; no warnings; sub g { my $x = f(); return } BEGIN { g() } sub f { my $z = 1; return $z + 1 }`` -- first differing line: perl `scalar`, PCL `void`.

<a id="ns-lexical-sub-indirect"></a>
## A lexical sub (`my sub NAME`) reached from a place that is not the token stream

`my sub NAME {…}` / `state sub NAME {…}` are LEXICALS: the name is visible from
the declaration to the end of the enclosing block, and two declarations of the
same name in different scopes are two different subs.  PCL implements that by
giving each declaration a scope-unique name (`NAME__lexsub__N`) and rewriting
the uses its region owns — `Pl::Parser2::_rename_lexical_subs`, task #337.  The
rename reaches the token stream and the code embedded in interpolating text
(`"@{[ NAME() ]}"`, heredocs, patterns — via `Pl::InterpScan`).  It does not
reach two places, and both diverge:

**1. A STRING eval cannot see a lexical sub.**

```perl
my sub f { "L" }
print eval "f()";
#   perl: L      PCL: undef, with "Undefined subroutine &main::f" in $@
```

Perl finds the sub in the enclosing pad, exactly as a string eval finds a `my`
variable.  PCL's eval capture alist carries VARIABLES only, so the eval
compiles `f()` against the package stash, where a lexical sub is (correctly)
not present.  Loud, trappable, and it never produces a wrong value.
*(Before the rename this "worked" by accident, because every lexical sub WAS a
package sub — the same accident that made two of them clobber each other.
Lifting it means giving the eval request a sub-capture alist alongside the
variable one; sized with #364, not scheduled.)*

**2. A body's call to its own name is accepted, where perl rejects it.**

```perl
my sub rec { my $n = shift; return "" if $n <= 0; "r" . rec($n - 1) }
print rec(3);
#   perl: dies "Undefined subroutine &main::rec called"    PCL: rrr
```

A `my sub` is not in scope inside its own body — `state sub` is the spelling
that is.  PCL's region starts at the declaration and includes the body, so the
self-call resolves to the sub.  This is CLAUDE.md principle 9 (PCL is more
permissive on a program perl REJECTS), and `t/op/lexsub.t` asserts perl's
answer, so those rows fail there by design.

**3. A lexical sub named after a KEYWORD is renamed, and the statement it
appears in is then DROPPED.**

```perl
{ state sub if() { 44 }  my $x = if if if;  print $x }
#   perl: 44      PCL: the statement is dropped (announced), $x is undef
```

perl lets a lexical sub take a keyword's name and `t/op/lexsub.t` asserts it.
After the rename the statement is three juxtaposed zero-arg calls, which the
term grammar cannot lower — Option B phase 2's track, task **#374**.  What it
emitted BEFORE the rename was worse and is still what the un-renamed `our sub
if` spelling emits: a zero-argument `(p-if)`, whose macroexpansion error is
`t/op/lexsub.t`'s crash cause.  #374 owns both halves.

**Also unchanged, and matching perl:** `our sub NAME` (that IS a package sub);
prototypes and signatures on a lexical sub; a lexical sub closing over a `my`
variable; `\&NAME`, `&NAME`, `defined &NAME`, `goto &NAME` and `sort NAME LIST`
inside the region; and `__PACKAGE__->can('NAME')`, which is now correctly FALSE
(before the rename it lied).  Since s410 (task #376) that list also includes
the three spellings the rename used to miss: the forward-declaration idiom
`my sub c; sub c {…}` (perlsub's own way to write mutually recursive lexical
subs), a plain `sub NAME {…}` written inside the region — which DEFINES the
lexical in perl, and creates no package sub — and a use from code under
another `package NAME;`, since a lexical is scoped to the file, not to a
package.

---

<a id="ns-scalar-glob-iterator"></a>
## `glob` in SCALAR context: the iterator is keyed by the PATTERN, perl keys it by the CALL SITE  [ACCEPTED DIVERGENCE for v0.1 — task #489]

**Perl behaviour:** each `glob(PAT)` / `<PAT>` *op* owns its own iterator.
Two different call sites with the same pattern each start from the first
match; the same call site called again continues.  `t/op/glob.t` row 18
compares two separate `eval q{ glob(q(./"TEST")) }` call sites and expects
both to answer the value.

**PCL behaviour:** the scalar-context iterator is keyed by the pattern
STRING, so the second call site with the same pattern continues the first
one's iteration and answers `undef` once the first exhausted it.  The shape
that matters — `while (my $f = glob("*.c")) { … }`, one site looping — is
identical to perl.

**Why accepted (s439, Fable, `docs/fable-answers-s439.md` ask 11):** the fix
needs a call-site identity the emission does not carry today (`(p-glob PAT
:site N)` from a compile-time counter, at every glob emitter: the `<*.c>`
form, the builtin path, the readline/glob split).  That is an emission change
with the full bar, queued behind the v0.1 release under **#489**; the one
visible row (op/glob.t 18, edited 14/4 → 13/5 in `baselines/perl-suite-run.tsv`
s438i) carries this entry as its cause.  It surfaced only when #450 made
metacharacter-free patterns return themselves — the row had been passing on
two undefs (runbook §4b).

Example: ``for (1, 2) { open my $f, '>', "gg_$_.t" } my $c = <gg_1.*>; my $d = <gg_1.*>; print "$c $d\n";`` -- first differing line: perl `gg_1.t gg_1.t`, PCL `gg_1.t`.

<a id="ns-symbolic-demote"></a>
## A SYMBOLIC spelling of a package variable does not demote an identity-promoted lexical (#470)

**The rule it qualifies:** a file lexical the compiler promotes to a package
cell keeps its own name (`p-defcell $x`) only when the file never spells that
package variable another way — see `docs/ir-spec.md` §2b.3's `$x__file__N`
row, and `Pl::Parser2::_scan_pkg_global_spellings`, which is that scan.

**What the scan cannot see** — three spellings, all measured against perl
5.40.3 and all still ONE cell in PCL:

1. a SYMBOLIC reference — `${"main::y"}`, `${"y"}`, `*{"y"} = …`, `$$name`
   where `$name` holds `"main::y"`.  These are names computed at RUN time; no
   static scan of a file can find them.
2. the qualified BRACE spelling `${main::y}` in code — a PPI shape the
   brace-reference helper (`_brace_name_refs`) reads unqualified only,
   because an unqualified `${x}` IS the lexical's own spelling.
3. the qualified name inside a NON-interpolating string, which reaches the
   package variable when that string is `eval`ed: `eval '$main::y = 3'`.
   The scan reads interpolating tokens only (`_interp_token_text`), so a
   single-quoted literal is invisible to it.

```perl
my $y = 7;  sub nm { $y }  ${"main::y"} = 3;   print nm();   # perl 7, PCL 3
my $y = 7;  sub nm { $y }  ${main::y}   = 3;   print nm();   # perl 7, PCL 3
my $y = 7;  sub nm { $y }  eval '$main::y = 3';  print nm(); # perl 7, PCL 3
```

**Why accepted:** the ordinary spellings (`$main::y`, `$::y`, `our $y`, an
interpolated `"$main::y"` in a string / heredoc / regex, `*main::y`,
`$#main::a`) are all seen and demote the promotion to the `$y__file__N`
mangle, which is the general path — so what is left is the shapes where the
name is not written as a name.  Closing (1) would mean giving up the identity
promotion whenever a file contains any symbolic reference at all — the
promotion that keeps string eval and interpolation resolving.  (2) is a small
widening of `_brace_name_refs`, and (3) a widening of the token walk to
non-interpolating quote text; both are pure over-refusal (cost: a mangle) and
are worth doing if a real case turns up — no population measured for #470
contains one.

<a id="ns-fcntl-struct"></a>
## `fcntl` with a packed-structure argument (`F_GETLK`, `F_SETLK`, …)

`fcntl FILEHANDLE, FUNCTION, SCALAR` is implemented for the INTEGER argument
forms — `F_GETFD`, `F_SETFD`, `F_GETFL`, `F_SETFL`, `F_DUPFD` and anything else
whose third argument is a number — and those answer exactly as perl does: the
result when it is non-zero, the string `"0 but true"` when the result is 0, and
undef with `$!` set on failure (task #592).

The POINTER forms do not work.  Perl's rule is that a third argument which is a
STRING is passed as a pointer to that string's buffer, and the kernel writes the
answer back into it — that is how `F_GETLK` returns a lock description.  PCL
cannot hand out a pointer into a Lisp string, so those calls **die** rather than
pass a silent 0:

```perl
my $lock = pack('s s l l i', F_WRLCK, 0, 0, 0, 0);
fcntl($fh, F_GETLK, $lock);   # PCL: dies, "fcntl with a packed-structure
                              #       argument is not implemented"
```

**Why a die and not a false return** (CLAUDE.md rule 12, the s329 boundary):
the whole purpose of the pointer form is to write a VALUE back into the scalar
which the program then reads.  Answering 0 or undef would let the program go on
and unpack whatever was already in `$lock` — a silent wrong.  The die is
perl-shaped and trappable.

The discriminator is the argument's shape, plus the one Perl string that IS a
number: `"0 but true"`, which is what a successful `fcntl` RETURNS, so feeding a
result straight back in is not mistaken for a struct.

`ioctl` is not implemented at all, for the same reason plus the absence of any
constant table.

---

<a id="ns-sync-flushes"></a>
## `$fh->sync` writes the handle's buffer out first (s555f, #7446)

`IO::Handle::sync` is fsync(2) on the handle's descriptor, with perl's answers
("0 but true"; undef and `$!`: EINVAL for a closed handle, a pipe, a socket or
`/dev/null`, EBADF for an in-memory handle).  perl does not touch the PerlIO
buffer -- its documentation tells the program to call `flush` before `sync` --
while PCL writes the buffer first:

    print $fh "x"; $fh->sync; print -s $file;     # perl 0, PCL 1

A program that calls `flush` first, as documented, cannot see a difference, and
one that forgot has its data on the disk.  On macOS fsync(2) hands the data to
the drive without asking the drive to write it out, for perl as for PCL.  perl
has no `datasync` method, and PCL has none either.

---

<a id="ns-nonblocking-read"></a>
## A non-blocking handle: only `sysread` answers EAGAIN (s552d, #2011)

`IO::Handle::blocking` works since s552d: it reads and sets the descriptor's
`O_NONBLOCK` flag (SBCL's grovelled number, so it is right per OS) and answers
the state before, as perl's IO.xs does.  An `fcntl($fh, F_SETFL, ... |
O_NONBLOCK)` sets the same flag.  What PCL does on such a descriptor:

- **`sysread` with nothing ready** answers undef with `$!` = EAGAIN at once,
  as perl does (the runtime asks the flag on the would-block path only).  Data,
  EOF and a blocking descriptor are unchanged.  Guard rows: `Pl/t/io-shim-01.t`
  25-27.
- **`readline` (`<$fh>`), `read`, `getc` and `eof`** with nothing ready still
  WAIT for input, where perl answers undef with EAGAIN.  They read through
  SBCL's buffered fd-stream, which waits for input when `read(2)` says
  EWOULDBLOCK.
- **`syswrite` / `print` to a full pipe or socket** write EVERYTHING and wait
  for room, where perl's `syswrite` answers a partial count (or undef with
  EAGAIN).  The data is the same; a program that interleaves other work
  between partial writes only waits longer.
- **A reactor over `select` / `IO::Poll`** sees the descriptor's readiness.
  Bytes that a `readline` or `read` already pulled into the handle's buffer
  are not visible to it, as with perl's PerlIO buffer.  A `sysread` of LEN
  can also leave buffered bytes past LEN that the next poll does not see;
  perl's `read(2)` leaves them in the kernel, where poll does.  A reactor
  that reads 64 KB or more per call (Mojolicious reads 128 KB) does not meet
  this.

The probes (perl 5.40.3 vs PCL, s552d): `scratch/s552d/m5/b2.pl` (sysread:
identical); `b3.pl` (readline), `b4.pl` (read) and `b5.pl` (a 200,000-byte
syswrite to a non-blocking pipe) answer at once under perl and wait under PCL.

Example: ``use IO::Handle; pipe(my $r, my $w); $r->blocking(0); if (!fork) { sleep 1; syswrite $w, "late\n"; exit 0 } my $l = <$r>; print defined $l ? "waited\n" : "at once\n"; wait;`` -- first differing line: perl `at once`, PCL `waited`.

<a id="ns-loop-control-indirect"></a>
## An unlabelled `last`/`next`/`redo` through an indirect call, a string eval, or across compilation units

perl's unlabelled loop-control keywords act on the innermost **dynamically**
enclosing loop, so a sub called from inside a loop can exit its CALLER's loop:

```perl
sub do_last { last }
my $n = 0;
for my $i (1..3) { $n++; do_last(); $n += 100 }   # perl: n = 1
```

**This WORKS since task #1022 half (b)** (s470bl; `docs/ir-spec.md` §6.2): a
loop that can REACH such an exit establishes one `catch` of `p-loop-dyn` per
loop ENTRY, and the exit site throws to it.  Every loop shape carries the
frame when licensed (`while`/`until`, C-style `for`, both `foreach` families
and their raw twins, a bare block — labelled or not — and the `for`/`while`
STATEMENT MODIFIERS), and all three keywords behave as perl's do: `next` runs
the continue block / the C-for step and re-tests, `redo` re-runs the body on
the same element without re-testing, `last` leaves the loop.  A bare exit with
no dynamically enclosing loop keeps perl's own text,
`Can't "last" outside a loop block`, trappably — which is also perl's answer
for `do BLOCK while (…)` and for a `sort` comparator.

What is **NOT** supported is below — an exit reached **through an indirect
call, a string eval, or across compilation units**.  All of it is LOUD: the
exit site dies with perl's text rather than exiting the wrong loop or doing
nothing.

**THE LICENCE IS REACHABILITY BY NAME, INSIDE ONE COMPILATION UNIT** (the
#1162 ruling).  The compiler computes MAY-DYN-EXIT — the fixpoint over this
unit's call graph from the subs that contain a bare exit — and frames a loop
only when its body names one of those subs, or lexically contains a nested
`sub {…}` that carries an exit.  So these **do not** frame the loop, and an
exit reached that way dies:

- a sub from **another compilation unit** reached by a DIRECT NAMED call: a
  `use`d module's `Some::Module::f()` where `f` does a bare `last`.  That is
  now the ONLY shape left on this list.

An **indirect call** used to be on it and is not any more (#1244 (c), s473e):
`$c->()`, `&$c`, `&{$c}` and `$o->$m` name no sub, so the walk cannot follow the
callee, and perl exits the loop from every one of them (probed) — "it may" is
again the only sound answer, so the loop is framed on the CALL SHAPE.  Nothing
in the call PROTOCOL had to change: `*p-dyn-loop-frames*` is a dynamic
variable, carried by every call already.  A side effect worth knowing: this
makes a MODULE sub work when it is called through a coderef, because the frame
is in the calling unit and the callee's own unit emits the throw — only the
direct named call is left refusing.  MEASURED: `perl-tests` 167 frames -> 218,
the 94 bundled CPAN modules 5 -> 48, and a sweep of the eleven frame-heaviest
files is IDENTICAL before and after (5451 passing / 223 failing, the same five
partial-stop points).

A **string eval** used to be on that list and is not any more (#1244 (b), s473e).
Its text is compiled as its own unit, so the compiler cannot see whether it
performs an exit — and perl says it can, so the only sound answer is "it may":
a loop whose body contains a string `eval`, or calls a sub in this unit that
does, is framed.  `for my $i (1..3) { $n++; eval q{last}; $n += 100 }` is `n=1`
with `$@` empty, as in perl.  `eval BLOCK` needs nothing: its `last` is either
lexical or a call this unit already follows by name.  MEASURED: this takes the
`perl-tests` corpus from 1 frame to 167, and the eight frame-heaviest files
(eval.t 24, cmpchain.t 24, tr.t 13, sprintf2.t 10, kvhslice.t 10, signatures.t
9, closure.t 7, bop.t 8) produce **exactly** the rows they produced before —
5138 passing / 170 failing either way, same partial-stop points.

The reason the licence is narrow at all is measured, not stylistic: the frame's
`catch` costs about 4.8 MB of SBCL **compile** IR, and `t/op/loopctl.t` — 89
loops in one 64 KB top-level form — went from 244.6 MB to 691.2 MB of
compile-time consing and past the default 1 GB heap, producing no rows at all,
when every loop with a call was framed.  Under the reachability licence that
file carries **one** frame.  Task #1162 has the full measurement, including what
does NOT help (the frame's shape, `notinline`,
`(optimize (compilation-speed 3))`).

The name test is textual, so a word that merely COLLIDES with a MAY-DYN-EXIT
sub name (a hash key, a method of the same name) costs a frame — never a
missing one.

A **`continue` block** used to make a `foreach` or a bare block decline the
frame; it does not any more (#1161, s473e).  On a framed loop the continue
block becomes a per-iteration CLOSURE called from the driver's re-entry point
(`%p-foreach-continue-thunk`), and a bare block hands its continue to
`p-dyn-once` — so a caught `next` runs it and a caught `last` skips it, as in
perl.  A closure and not a saved value, because the body may write the loop
variable and that write must reach the continue block even when the compiler
proved the variable unboxable.

**User code reached through MAGIC** — an overloaded operator, a tie handler,
`DESTROY`, a `%SIG` handler — carries no name either, and here PCL and perl
AGREE: perl answers `Can't "last" outside a loop block` for a `last` inside an
overloaded `+`, an overloaded `""` and a tie `FETCH` even when the operation is
written inside a loop, and so does PCL (probed, including the nested spelling
where an outer loop is present).

**A `sort` comparator IS a boundary**, in perl and now here too (#1164, closed
s473e).  `for (…) { my @x = sort { f() } … }` with `sub f { last }` is
`Can't "last" outside a loop block` in both, and so are the `sort SUBNAME` and
`sort $cmp` spellings; `p-sort` binds the frame COUNT to 0 for its call, so the
exit site takes perl's own die instead of throwing past the sort.  A
`map`/`grep` block is transparent in BOTH (probed).  One special bind per sort
CALL — measured inside the bench's own noise on `sortnum`/`sortstr`.

**The Kind-A gate** `dyn-loop-exit` (`Pl/Passes.pm`) turns the whole mechanism
off: `PCL_OPT=-dyn-loop-exit` emits the frame-less loops PCL emitted before
half (b) and restores half (a)'s trappable
`PCL: unsupported: "last" exiting subroutine NAME (dynamic loop exit)` at the
exit site — the two halves must agree, since with no frame there is nothing to
throw to.  It is the one Kind-A gate whose OFF arm is not semantics-preserving,
and it says so in the registry.

<a id="ns-strict-refs"></a>
## `use strict 'refs'` — what is still not enforced (the write path, module imports, code refs)

**Enforced since s497b (task #2103)**: `strict refs` is a LEXICAL fact the
compiler reads per dereference site (`docs/ir-spec.md` §3.2f) — an rvalue
`@$x` / `%$x` / `$$x` / `"@$x"` of undef, and every cast or element READ of a
string or a number, dies as perl does; `no strict 'refs'` blocks keep the
symbolic arms; `use VERSION` >= 5.011 implies it; a string eval inherits it.
perl's own `t/lib/strict/refs` cases: 26 of 33 agree died/lived (13 before).

**Still NOT enforced** — each lives where perl dies, the safe direction:

* **the WRITE / vivifying-chain path through a string** — `$str->{k} = 1`,
  `push @{ $h->{list} }, …` over a string, `exists $h->{k}{j}{i}` through a
  non-reference (the `p-ensure-hashref` family has no site slot) — task #2403;
* **code and glob derefs** — `&$str()`, `*{"name"}` — task #2403;
* **a module that imports strict into its caller** (`use Moo`, `use Moose`,
  `use Mojo::Base`, `use Modern::Perl`, `use common::sense`) — the file reads as
  non-strict unless it says `use strict` itself — task #2406;
* **an rvalue site the whitelist does not name** (`Pl::ExprToCL::_deref_is_rvalue`)
  keeps the vivifying form;
* **`strict vars` and the compile-time half of `strict subs`** (a perl COMPILE
  error: `Global symbol "$x" requires explicit package name`) — the same
  missing hints model as the warnings (#221); comp/use.t's four remaining
  "ver decl enables vars/subs" rows are these.

Example: ``use strict; my $s = "xx"; print eval { $s->{k} = 1; 1 } ? "lived\n" : "died: $@";`` -- first differing line: perl `died: Can't use string ("xx") as a HASH ref while "strict refs" in use at x.p...`, PCL `lived`.


<a id="ns-undef-glob-slot"></a>
## `undef *GLOB` leaves an EMPTY aggregate slot where perl REMOVES it — a READ does not re-vivify it, and a write is noticed at the next read (#1117)

**Perl behaviour.** `undef *a` DELETES the glob's array slot, so `*a{ARRAY}`
is undef — and then perl **re-vivifies the slot on the next READ** of `@a`.
Any read does it (`my @x = @a`, `@a ? 1 : 0`, `\@a`, `keys %h`), and so does
an *empty* write (`@a = ()`, `$#a = -1`); afterwards `*a{ARRAY}` is a ref
again and stays one for good. Probed 5.40.3
(`scratch/s484b/probe/t3-residue.pl`, `t8-vivify.pl`):

| after `our @a=(9); undef *a;` then … | perl | PCL |
|---|---|---|
| *nothing* | `undef` | `undef` |
| `my @x = @a;` | **ref** | `undef` |
| `@a ? 1 : 0` | **ref** | `undef` |
| `my $r = \@a;` | **ref** | `undef` |
| `@a = ();` | **ref** | `undef` |
| `$#a = -1;` | **ref** | `undef` |
| `keys %h` (hash slot) | **ref** | `undef` |
| `push @a, 42;` | ref | ref |
| `push @a, 42; pop @a;` | **ref** | `undef` |
| `@a = (1); @a = ();` | **ref** | `undef` |
| `*a = \@other;` | ref | ref (and `== \@other`) |
| `our @o = ()` (never cleared) | ref | ref |

**PCL behaviour (task #1117, shipped s484b).** The cell stays BOUND to the
fresh empty container the clear installs; that container is registered in
`*p-removed-agg-slots*` (a weak-key `eq` set), and `*G{ARRAY}` / `*G{HASH}`
answer undef **while a registered container is still empty**. So the rule is:

> a cleared aggregate slot is ABSENT while it is empty, and PRESENT from the
> first read that finds it non-empty.

That gives perl's answer for every spelling that asks *before* touching the
variable — which is what the introspection idiom does (`perl-tests/sub.t` row
24, Carp's `*$_{HASH} && exists $$_{$sub}` guard) — and leaves two residue
halves:

* **(a) a READ (or an empty write) does not re-vivify.** Perl's re-vivification
  is a side effect of *every* aggregate read; modelling it needs a `boundp`
  guard in the symbol-macro expansion of every package aggregate — 1 207 read
  and write sites over 40 emitted files, measured **3–5 % slower** on a loop
  made of nothing but element access (s473h; 0 % on `for my $x (@a)`, which
  expands the cell once). Target A is absolute speed (USER 2026-09-05), and
  this buys an introspection corner whose only consumers are test files.
* **(b) a vivifying write is noticed at the next READ of the slot.** PCL asks
  "is the container still empty?", so a write whose effect is undone before
  anything asks (`push @a, 42; pop @a;`) reads as absent, where perl has been
  present since the push. A read that *does* observe the container non-empty
  deregisters it permanently, so `push @a,42; *a{ARRAY}; pop @a; *a{ARRAY}` is
  present twice, as in perl. Catching the write itself would mean a hook in
  every aggregate write path (`p-push-impl`, `p-array-=`, element setf, …) —
  the change the shape was chosen to avoid.

**`local *a` is the same rule (task #1727, shipped s484c).** Perl's `local *a`
installs a fresh glob, so `*a{ARRAY}` is undef inside the scope until
something writes `@a`. PCL's `local` path (`%p-glob-clear`) used to install
fresh empties without registering them, so the slot read as present; it now
takes its empties from `%p-glob-empty-slot` and registers the two aggregate
ones, like the other two clear paths. Residue (a) applies there too — a READ
of `@a` inside the scope re-vivifies the slot in perl and not here — so
`local *a; my @copy = @a; *a{ARRAY}` is a ref in perl and undef here.

**What would lift (a):** shape (A) of the s480 design — vivify-on-read in the
`p-defcell` symbol macro plus `makunbound` of the cleared slot — at the price
above. Nothing in the shipped shape blocks it: the table becomes dead code.
`docs/ir-spec.md` §7.2 carries the normative statement; the guard rows are
`Pl/t/glob-undef-01.t` 6–9 and 11 (`local`).

Example: ``our @a = (9); undef *a; my @x = @a; print defined *a{ARRAY} ? "ref\n" : "undef\n";`` -- first differing line: perl `ref`, PCL `undef`.

<a id="ns-digest-corners"></a>
## Digest::MD5 / Digest::SHA: the partial-byte and state-dump corners

`lib/Digest/MD5.pm` and `lib/Digest/SHA.pm` (task #2947, s514a) are plain Perl
and byte-identical to perl's XS modules for every digest they compute: MD5,
SHA-1, SHA-224/256/384/512, SHA-512/224 and SHA-512/256, the `_hex` / `_base64`
forms, the HMAC family and the OO interface (`Pl/t/digest-shim-01.t`).

**Absent, and loud about it** (each dies naming itself): `Digest::MD5::context`
(the XS state get/set); `Digest::SHA`'s `getstate` / `putstate` / `dump` /
`load`; and a bit count that is not a multiple of 8 (`add_bits` with a partial
byte, `addfile` mode `"0"` of such a file) -- perl's XS hashes partial bytes,
the shim hashes whole bytes only.

**Slower than XS, as any pure-Perl digest is**: hashing 1 MB takes ~0.5 s for
MD5 and ~2 s for SHA-256 under PCL, against ~0.002 s for perl's XS (the ratio is
in `docs/shipped-modules.md`).  Fine for checksums of keys, tokens and small
files; slow for hashing large downloads.

**A wide character** dies `Wide character in subroutine entry` as in perl,
with perl's location (audit s555n).

<a id="ns-storable"></a>
## Storable: what is not byte-identical, and what dies

`lib/Storable.pm` (task #2948, s514a) is plain Perl and writes and reads
**perl's own binary format** (Storable 2.x streams: `freeze`, `nfreeze`,
`store`, `nstore`, `*_fd`, `lock_*`, `dclone`), so a frozen string or a
Storable file moves between PCL and perl in both directions.  For numbers,
byte strings, wide strings, arrays, hashes (incl. wide keys), references,
blessed objects, shared substructures, cycles, regexps and tied containers the
bytes `freeze` / `nfreeze` write are perl's own under `$Storable::canonical`
(`Pl/t/storable-shim-01.t`).

**Not byte-identical, because PCL has no box slot for the fact perl writes**:
- a boolean (`!!1`, `!!0`) is written as the integer 1 / the empty string --
  perl 5.36+ writes `SX_BOOLEAN_TRUE` / `_FALSE` (PCL has no boolean SV,
  #1050); perl's booleans are READ correctly;
- an upgraded string whose characters are all below 0x100 is written as bytes
  (perl writes `SX_UTF8STR`).  PCL's `utf8::is_utf8` cannot tell the two apart:
  `my $s = "caf\x{E9}"; utf8::upgrade($s)` answers 1, but so do `"caf\x{E9}"` and
  `"abc"` never upgraded (perl: 1 0 0; PCL: 1 1 1, s514a probe `pr/upg.pl`; the
  #1389 ruling, "The per-scalar UTF-8 flag" above), so writing `SX_UTF8STR` for
  a flagged string would mis-write EVERY byte string; the value round-trips
  either way;
- a weak reference is written as a plain reference (it is read back as a plain
  reference too);
- a reference to an array element or hash value stored elsewhere in the same
  structure is thawed as a COPY of that element, not an alias of it (shared
  arrays, hashes and scalars referenced by `\` are shared, as in perl);
- without `$Storable::canonical`, hash keys come out in PCL's order (perl's
  is its own; neither promises one).

**Dies, naming the item**: CODE (`Can't store CODE items`; with
`$Storable::forgive_me` it warns and stores perl's `You lost CODE(0x...)`
placeholder), GLOB / IO / FORMAT / LVALUE items, `$Storable::Deparse` /
`$Storable::Eval` (no `B::Deparse`), a class with `STORABLE_freeze` /
`STORABLE_thaw` / `STORABLE_attach` hooks (`SX_HOOK`, in both directions),
`file_magic` / `read_magic`, and an object above 2 GB (`SX_LOBJECT`).  A
restricted (locked) hash perl wrote is read as an ordinary hash.  A stream with a newer
major version dies as perl does; a truncated stream thaws to `undef`, as perl
does.

Example: ``use Storable 'nfreeze'; my $u = "caf\xE9"; utf8::upgrade($u); print unpack("H*", nfreeze([$u])), "\n";`` -- first differing line: perl `050b02000000011705636166c3a9`, PCL `050b02000000010a04636166e9`.

<a id="ns-hires-timers"></a>
## Time::HiRes: the signal-driven timers (`ualarm`, `setitimer`, `getitimer`)

`lib/Time/HiRes.pm` (task #1992, s492c) is plain Perl over four runtime
primitives — a clock with sub-second resolution and a fractional sleep — and
covers `time`, `sleep`, `usleep`, `nanosleep`, `gettimeofday`, `tv_interval`,
`clock_gettime`, `clock_getres`, `stat` and `utime`.

**Absent, and loud about it** (`Undefined subroutine &Time::HiRes::ualarm`):
`ualarm`, `setitimer`, `getitimer`, `clock_nanosleep`, `clock()`.  All five are
*interval-timer* machinery: they need `setitimer(2)`, which PCL does not bind
(the `%SIG` side is in place since s494g — a `$SIG{ALRM}` / `$SIG{VTALRM}` /
`$SIG{PROF}` handler is installed like any other).  A program that wants a
sub-second timeout can use `alarm` with a whole second, or poll
`Time::HiRes::time()`.

**The clock ids are PCL's own consistent pair**: `CLOCK_REALTIME` 0 (the wall
clock) and `CLOCK_MONOTONIC` 1.  Those are Linux's numbers; PCL never hands
them to the OS, so the pair means the same thing on every host, but a program
that compares `CLOCK_MONOTONIC` against a number it got from elsewhere on
macOS (where the system value is 6) will disagree.  Any other id DIES naming
itself (CLAUDE.md rule 12) rather than answering a wrong time.

**`stat` and `utime` keep WHOLE seconds** (rare, listed s551a): the shim's two
are core's, so `utime 1000000000.5, 1000000000.25, $f; (stat $f)[9]` is
1000000000 where perl's Time::HiRes answers 1000000000.25 (perl's own
`$Config{d_hires_stat}`-style fractional fields are not read).  File::Copy
imports both; a copy that preserves times keeps the whole second.

Example: ``use Time::HiRes; local $SIG{ALRM} = sub { print "alrm\n" }; eval { Time::HiRes::ualarm(1000); select undef, undef, undef, 0.1; 1 } or print "died: $@";`` -- first differing line: perl `alrm`, PCL `died: Undefined subroutine &Time::HiRes::ualarm called at x.pl line 1.`.

<a id="ns-data-handle-no-file"></a>
## `DATA` where there is no source file: `-e`, a piped program, `do FILE`, an eval text (s543z)

**Perl behaviour:** `DATA` is the handle the parser read the source through,
left past the marker.  A `-e` program has no `DATA`; a program piped on STDIN
has STDIN as `DATA` (its `seek` fails, `tell` counts the bytes read); a
file loaded with `do` (like one loaded with `require`) opens no `DATA` for
`__END__`; an `eval` text opens none at all.

**PCL behaviour:** the program's and a required file's `DATA` are their source
FILE positioned at the section, as perl's (docs/ir-spec.md 3.2g3).  Where
the runtime has no file to open -- `-e`, a program from STDIN, an `eval` text
-- and for a `do FILE`'s `__END__`, `DATA` reads the section's text from
memory: it is readable, and `tell` / `seek` count within the section.

**Rationale:** the four are spellings no working program reads DATA through;
the in-memory text is the safe answer for each.

Example: ``eval "my \$l = <DATA>; print defined \$l ? \"got \$l\" : \"none\\n\";\n__END__\nsection\n";`` -- first differing line: perl `none`, PCL `got section`.

<a id="ns-builtin-override"></a>
## Builtin override: only the COMPILE-TIME spellings perl can be shown

A core builtin is displaced by a sub that reached the package at compile time
(tasks #1870/#1992): `use subs`, an import list (`use Time::HiRes qw(time)`),
`BEGIN { *CORE::GLOBAL::NAME = sub {…} }` and `BEGIN { *Other::NAME = sub {…} }`
all work.

**What does not**: an import whose NAMES are not in the source — the
`BEGIN { Some::Module->import }` spelling, where the module's `import` installs
globs at run time.  PCL decides the override at compile time from the `use`
statement's own import list, which that spelling does not have, so the call
stays the builtin (task #2053).  The `CORE::GLOBAL::` overrides of `require`,
`do` and `readline` are separate emission sites and are not routed yet
(task #2054).

Example: ``BEGIN { *CORE::GLOBAL::sleep = sub { print "overridden\n"; 0 } } sleep(0); print eval('sleep(0); 1') ? "end\n" : "died: $@";`` -- first differing line: perl `overridden`, PCL `end`.

<a id="ns-posix"></a>
## POSIX: the classes and the syscalls that need a real libc

`lib/POSIX.pm` (task #1997, which folds #1613, s492c; widened s543z, #5506) is
plain Perl with perl 5.40.3's own `@EXPORT` / `@EXPORT_OK` / `%EXPORT_TAGS`
restricted to what it implements -- **695 of perl's 766 names** (s552d: `dup2`): the C99 math
functions (libm's own answers through `builtin::libm`), the classification
macros, every constant (with its x86_64 Linux / glibc value), perl's plain-Perl
wrappers of core builtins (`getenv`, `abs`, `remove`, ...), perl's C-specific
refusals (`strcpy`, `malloc`, `fopen`, ... die at the import and at the call
with perl's advice), the names perl's XS refuses at the call (`ARG_MAX`, `stdin`,
...), perl's tags (an empty one where every member is left out: `:nan_payload`), `strftime`/`mktime`/`asctime`/`ctime`/`difftime`, `strtod`/`strtol`/`strtoul`
with perl's two-value return, the signal numbers (read from the runtime's own
table, never literals), `errno`/`strerror`, `access`, `dup`, `dup2`, `isatty`, `_exit`.

**Absent, and loud about it: the other 71 names** — Exporter's "not exported"
at the `use`, or "Undefined subroutine" at the call, never a stub that answers
a plausible value:

* the signal classes and masks (5): the OO classes `POSIX::SigSet`,
  `POSIX::SigAction`, `POSIX::SigRt` (`%SIGRT`), and `sigaction` `sigpending`
  `sigprocmask` `sigsuspend` — PCL installs a Unix handler for `SIGALRM` only
  (task #2094), so a sigset API would be a facade;
* the configuration queries (23): `sysconf` `pathconf` `fpathconf` and the
  eleven `_SC_*` and nine `_PC_*` names — they ask the running libc, and a
  frozen number would be this machine's;
* the terminal interface (12): `POSIX::Termios` and its `cfgetispeed`
  `cfgetospeed` `cfsetispeed` `cfsetospeed`, `tcdrain` `tcflow` `tcflush`
  `tcgetattr` `tcsendbreak` `tcsetattr` `tcgetpgrp` `tcsetpgrp` (the `B*`
  `V*` `TC*` constants ARE defined);
* raw descriptor I/O (7): `open` `creat` `read` `write` `close` `lseek` `pipe`
  — a C file descriptor is not a handle PCL reads through (`dup`, which
  hands back the number of a handle PCL keeps open, is implemented, and so is
  `dup2`, below);
* process identity and the session (12): `setuid` `setgid` `setpgid` `setsid`
  `nice` `pause` `times` (the POSIX one) `uname` `ttyname` `mkfifo` `lchown`
  `abort`;
* the locale-dependent string functions (7): `strcoll` `strxfrm` `mblen`
  `mbtowc` `mbstowcs` `wctomb` `wcstombs` — PCL has no locale machinery;
* the NaN payload functions (4): `getpayload` `setpayload` `setpayloadsig`
  `issignaling` (`nan(PAYLOAD)` answers a quiet NaN WITHOUT the payload);
* `fesetround` (1): PCL never changes the rounding mode (`fegetround` is
  `FE_TONEAREST`).

**`dup2` is REAL (s552d, #6646; decided by measurement):** dup2(2) on the two
descriptors (`builtin::dup2` over `sb-posix:dup2`), perl's SysRet answer (FD2,
`"0 but true"` for 0, undef + `$!`).  A handle PCL holds on the target
descriptor stays correct, because its stream IS the descriptor: probed against
perl, a read handle reads the new file, a write handle writes it (the text it
had buffered too), STDOUT redirected by `dup2` carries the program's prints and a
child's, and core IO::Socket::IP's own use -- `socket` on an object that has a
descriptor re-makes the socket onto that number -- connects.  One difference,
rare, and not dup2's own (#6705): a handle that has read to end of file reads
again from the descriptor, where perl's PerlIO keeps its end-of-file flag until a
`seek` -- so after a `dup2` onto it PCL reads the new file, perl reads nothing; and
`tell` of a handle that shares its offset with another (a dup) answers the
shared offset, perl's PerlIO its own buffer's.

What else differs from perl's POSIX: `defined &POSIX::NAME` is true before the
first call (perl's functions are AUTOLOADed); `isinf` answers glibc's -1 for
-Inf on every platform.

Still implemented as before:

* `setlocale` ANSWERS the locale the process started in (`$ENV{LC_ALL}` /
  `$ENV{LANG}` / `"C"`) and changes nothing — PCL has no locale machinery, so
  a "successful" `setlocale(LC_ALL, "de_DE")` would be a lie;
* `strftime` implements the C89 + common GNU conversions and **DIES naming any
  other letter** (`POSIX::strftime: unimplemented conversion %Q`), because a
  format letter produces a value the program consumes (CLAUDE.md rule 12).

`lib/POSIX.pm`'s errno, `O_*` and `F_*` numbers are Linux's, like
`lib/Fcntl.pm`'s and `lib/Errno.pm`'s; that portability gap is unchanged here.

Example: ``use POSIX (); print eval { ref POSIX::SigSet->new } // "died: $@", "\n";`` -- first differing line: perl `POSIX::SigSet`, PCL `died: Can't locate object method "new" via package "POSIX::SigSet" (perhaps y...`.

<a id="ns-match-scope-residue"></a>
## The match variables' block scope: the residue (s550b, listed)

**Perl behaviour:** the match variables (`$1`.., `$&`, `@-`, `%+`) are put
back when perl leaves any block -- an if / else / bare / do / eval block, a
loop (once), a C-for body and a map / grep / sort element (per iteration), a
sub, an eval STRING, a required file -- however it leaves (task #684).

**PCL behaviour (s550b):** the same scopes, on every exit (docs/ir-spec.md
"Match variables"), a `for` statement modifier included and an `if` /
`unless` / `while` / `until` one excluded as in perl.  What differs, all rare:

* a `foreach` whose LIST holds a match: perl evaluates the LIST outside the
  loop's scope, so PCL does not wrap such a loop at all, and a match in its
  BODY is then still visible after the loop (`for my $w ($s =~ /(\w+)/g) {
  $w =~ /(.)/ } print $1`: perl prints the list's last capture, PCL the
  body's).  A C-style `for` whose INIT matches is not wrapped either; its body
  keeps its own scope (one per iteration), so only a capture of its CONDITION
  or STEP outlives the loop there;
* a block the new compiler declines and the old compiler writes (a v1-text
  block) is no scope of its own; its sub frame still is;
* a top-level `{ package X; ... }` block is FLATTENED into the file's
  statements (T-A1), so a match at its own level outlives it (`{ package P;
  "ab" =~ /(a)/ } print $1`: perl prints nothing, PCL `a`; found by s550c,
  present on MAIN-READY-141 + s550b); the #6154 split's second attempt does
  not flatten or split such a block;
* perl restores which match OP is current, PCL restores the STATE, so a
  recursive call through the SAME op differs (#5543);
* a `next` / `redo` made by a SUB the block calls (a dynamic loop exit: `sub
  skip { next } ... for (...) { if (/(x)/) { skip() } }`) leaves a matching
  block without its restore when the block holds no loop control of its own
  (the cheap shape restores at the normal exit only); a `last` that way is
  restored by the loop it leaves.

**Cost (s550b, measured):** a block whose walk finds no match costs nothing;
a matching block is a snapshot at entry (reused while the state is unchanged)
and a check at its exit, a block a loop control can leave one special binding
and an unwind-protect, and either a restore when it matched: about 10 to 50 ns
each time a matching block is entered, +1 % to +10 % on a loop that does little
but match (a C-for body +5.5 %, a capturing if block in a read loop +4.1 %, a
map element +10.2 %) -- the numbers are in the session log `## Session s550b`.

Example: ``"ab" =~ /(b)/; { package P; "xy" =~ /(x)/ } print "$1\n";`` -- first differing line: perl `b`, PCL `x`.

<a id="ns-undef-code-stub"></a>
## `\&$x` of an UNDEF `$x` makes no `&main::` stub (s550b, listed)

**Perl behaviour:** `\&$x` with `$x` undef answers a code reference to the
empty-named sub `&main::` and CREATES that stub, so a later `exists &$x` is
true (an interpreter artifact; `defined &$x` stays false).

**PCL behaviour:** the reference is answered (s550b, #6302) but no stub is
made, so the later `exists &$x` is false.  Rare: no program reads it on
purpose.

Example: ``my $x; my $r = \&$x; print ref $r, "\n"; print exists &$x ? "exists\n" : "no\n"; print defined &$x ? "def\n" : "undef\n";`` -- first differing line: perl `exists`, PCL `no`.

<a id="ns-regex-escapes"></a>
## Regex escapes and constructs: what is passed through, translated, or refused (the audit table)

The escape rewriter (`%pcl-rewrite-scan`, named `%pcl-expand-hv-escapes` until
s499e) translates what cl-ppcre lacks; a construct cl-ppcre has with perl's
meaning is passed through; one it cannot run is REFUSED, loud and trappable.
Rule 12's worst case is an escape handed to the engine as a LETTER, which
silently never matches.  The AUDIT of s543u (the rule-12 read against perlre and
perlrebackslash, every escape and `(?...)` construct probed perl 5.40.3 ->
5d511ff8 -> the s543u tree) left ONE cell in that state, `\N{NAME}` (#1494), and s543y
emptied it: since s543y NO cell of the table silently never matches.

| escape / construct | PCL | how |
|---|---|---|
| `\a \e \f \n \r \t \cX \0 \012 \x41` | perl's | passed |
| `\x{HHHH}`, `\o{OOO}` | perl's | translated (`\o{}` since s543u; it read the letter o) |
| `\N{U+HHHH}` `\N{NAME}` | perl's (a literal's name by perl's own charnames, at transpile time) | translated (s543y, #1494; ir-spec §3.2g, §10-uni); a RUN-TIME pattern's name from SBCL's name table (below) |
| `\w \d \s \W \D \S`, `[[:NAME:]]` | perl's Unicode sets (`/a`: ASCII) | translated (s543y, #2440; §10-uni) |
| `\h \H \v \V \R`, `\N` | perl's | translated (#1713, #2050) |
| `\X` | perl's (UAX #29, Unicode 15.0) | translated (s543y, #2381; §10-uni) |
| `\pX \p{…} \PX \P{…} \p{^…}` | perl's own sets | translated (#2060); an ungenerated enumerated property DIES (above) |
| `\A \z \Z \b \B` | perl's | passed |
| `\K` | perl's | translated (s543u, #5560; ir-spec §10-keep) |
| `\G` | perl's | translated (s543u, #5461; §10-gpos); a floating `\G` a match can bypass is REFUSED under `//g` (s///g follows perl's underflow stop) |
| `\b{wb} \B{wb} \b{gcb} \b{g} \B{gcb}` | perl's (wb measured 17,511 / 17,514; gcb = `\X`'s) | translated (s543u, #5561; §10-bound) |
| `\b{sb} \b{lb} \B{sb} \B{lb}` | — | REFUSED at the compile (sentence / line-break boundaries: SBCL's sentence segmentation differs from perl on 7 % of random strings, line breaking has no boundary iterator) |
| `\1` .. `\9`, `\10` (backref or octal by perl's rule) | perl's | passed |
| `\gN \g{N} \g-N \g{-N} \g{name}` | perl's | translated (s543u, #5562) |
| `\k<n>`, `\k'n'`, `\k{n}`, `(?<n>…)`, `(?'n'…)`, `(?P<n>…)`, `(?P=n)` | perl's | translated (`\k'n'` `\k{n}` silently never matched, `(?'n'` `(?P<n>` `(?P=n)` died: s543u) |
| `\Q \E \U \L \u \l \F` in a RUN-TIME pattern | the letters, as perl reads them there | passed (the compiler applies them at a literal, #3510) |
| an unknown escape (`\y \_ \- \#`) | the character | passed |
| `(?#…) (?:…) (?imsx-imsx:…) (?^…:…)` | perl's | passed / translated (#2443) |
| `(?a) (?aa)` | perl's | translated (#2092) |
| `(?u) (?d) (?l)` | ignored | ns-regex-charset-modifiers |
| `(?p)` | perl's | passed |
| `(?n)` | refused | ns-regex-n-modifier |
| `(?= …) (?! …) (?<= …) (?<! …) (?> …)`, possessive `a++` | perl's | passed / translated (#2380) |
| `(*pla:` `(*plb:` `(*nla:` `(*nlb:` `(*positive_lookahead:` … `(*atomic:` | perl's | translated (s543u: they died) |
| `(*sr:` `(*script_run:` `(*asr:` | refused | ns-regex-script-run |
| `(?[ … ])` | refused | ns-regex-extended-class |
| `(?\|…)` branch reset | perl's | translated (s555p, #5564; ir-spec §10-reset) |
| `(?(1)…)`, `(?(?=…)…)` | perl's | passed |
| `(?(<n>)…)` `(?('n')…)` named condition | refused (cl-ppcre's syntax error) | #5565 (rare) |
| `(?R) (?1) (?+1) (?-1) (?&n) (?P>n) (?(DEFINE)…)` | refused | ns-regex-recursion |
| `(*FAIL) (*F)` | perl's | translated (#2386) |
| `(*PRUNE) (*SKIP) (*MARK:…) (*THEN) (*COMMIT) (*ACCEPT)` | refused | ns-regex-control-verbs |
| `(?{…}) (??{…})` | stripped, announced | ns-regex-code-blocks |
| `[[.a.]] [[=a=]]` | no match (perl DIES: invalid Perl, rule 9) | — |

Known divergences inside the translated rows (rare, listed): perl's own
`/\b{wb}/g` on a ONE-character string reports only the start (its optimizer;
`/\b{wb}|x/g` reports both), PCL both; perl's WB6 look-ahead does not skip a
ZWJ where its WB7 does (`"\x{915}.\x{200d}b"`: perl breaks before the period),
PCL follows UAX #29; a `\K` inside an ATOMIC group whose continuation failed
can leave a stale keep register, as cl-ppcre leaves a stale capture there.

**`\X` is UAX #29's extended grapheme cluster since s543y** (task #2381): rules
GB3-GB13 as Unicode 15.0 (perl 5.40's) states them, over perl's own gcb= and
Extended_Pictographic tables (`cl/pcl-uniprops.lisp`), atomic; measured
identical to perl on 40,000 random strings drawn from every gcb class.  Until
s543u it was the legacy rule `(?>\r\n|\P{M}\p{M}*|\p{M}+)`, which split a
regional-indicator pair, a Hangul syllable sequence and an emoji ZWJ sequence.

**`\N{NAME}` in a pattern assembled at RUN time** (`my $n = "\\N{DIGIT ONE}";
/$n/`) is resolved by the rewriter from SBCL's Unicode name table (equal to perl
5.40's for the 45,964 names both hold, on SBCL 2.5.2 and 2.6.0 alike): the
name ALIASES (`LINE FEED`, `NBSP`), the named sequences, the algorithmic CJK /
Hangul names and the `charnames` options (`:short`, a script list, `:loose`,
`:alias`) are not known there, and such a name dies "Unknown charname".  A
LITERAL's `\N{NAME}` -- every one in the corpora -- is perl's own answer.

**The `\p{…}` row left this table's "never matches" column in s496a** (task
#2060): the properties come from perl's own tables, and core `Text::Wrap`
5.40.3 (whose main loop is `\PM\pM*`) works.  See
`docs/regex-unicode-properties.md`.

---

<a id="ns-charnames-runtime"></a>
## `charnames` at run time: the options are the file's, not the scope's

**Perl behaviour:** `charnames::viacode`, `vianame` and `string_vianame` read
the `use charnames` options in force at the CALL, lexically (`:loose` in one
block does not reach the next).

**PCL behaviour** (`lib/charnames.pm`, s556l, #5643; they died by name before):
the three answer from perl's own `unicore/Name.pl`, but the options are the
union of the calling FILE's `use charnames` statements, as for the `\N{NAME}`
of its source (ir-spec §3.2g).  A file with one such statement, or none, is
perl's; a file that mixes options per block accepts a name in every block that
perl accepts in one.  Also not perl's: `use bytes` around the call is not
looked at, a code point above U+10FFFF is U+FFFD, the "No such script" and
"may clash" notices of a script list are not printed, and the warning for a
named sequence spells the name as the program did.

A **custom `\N{}` translator** -- a module that sets `$^H{charnames}` at
compile time, as perl's own t/lib/Cname.pm does -- is user code that would
have to run at transpile time (the USER's open question), so the names only it
defines are unknown: such a statement drops, announced (t/re/pat_advanced.t's
20 drops in the census).

**A string `eval`'s `\N{NAME}` does not inherit the file's `charnames`
options** (listed rare, s547a: the CPAN-R census).  perl compiles an eval's
text under the hints in force where the `eval` is, so after `use charnames
':loose'` the name `latin_capital_letter_q` resolves inside `eval qq("\\N{...}")`
too; PCL transpiles the eval's text as its own unit with the default options,
and the statement drops, announced ("Unknown charname"), trappable.  A literal
`\N{}` of the file itself takes the file's options.  Seen in one CPAN-R
distribution (Unicode-Char's AUTOLOAD builds the name and evals it).

Example: ``use charnames ':full'; { use charnames ':loose'; } print charnames::vianame('space') // 'undef', "\n";`` -- first differing line: perl `undef`, PCL `32`.

---

<a id="ns-builtins-ruled-out"></a>
## Builtins ruled out: SysV IPC, `syscall`, `ioctl`, `chroot`, `dbmopen`, `dump`

**Perl behaviour:** `msgctl` `msgget` `msgrcv` `msgsnd`, `semctl` `semget`
`semop`, `shmctl` `shmget` `shmread` `shmwrite` (System V IPC), `syscall`
(a raw numbered system call), `ioctl` (a device control request with a packed
C struct), `chroot` (root only), `dbmopen`/`dbmclose` (a DBM file tied to a
hash) and `dump` (a core dump for undump) are perl builtins.

**PCL behaviour:** absent.  A call **dies** where it is made
(`Undefined subroutine &main::NAME called`, one line, trappable by `eval`) —
never a silent value.  Probed s495f (task #2093): each of them lives in perl
and dies here; `lstat` on a handle and `readpipe` from the same static list
work.  `dump` is deliberately NOT made a runtime name: `use Data::Dump
qw(dump); dump($x)` must keep reaching the imported sub.

With a bareword `STDIN` / `STDOUT` argument the text is `The variable STDIN is unbound.`
(#7576, audit s555n).

**Rationale:** each one exposes a host C interface that has no portable
answer (struct layouts, syscall numbers, IPC keys) or none at all in a
garbage-collected image (`dump`).  The IPC family would be a `IPC::SysV`-style shim over libc if a
program ever needs it.

**Listed, not tidy (s546, task #5809):** the die above is the outcome when no
sub of that name exists in the calling package.  Where one does, the call --
also when written `CORE::ioctl(...)` -- finds THAT sub.  The shipped
`IO::Handle::ioctl` method is perl's own text, `return ioctl($io, $op,
$_[2]);`, so `$fh->ioctl($op, $buf)` calls itself until SBCL's binding stack
is exhausted (a crash with a Lisp message, not trappable by `eval`); perl
answers undef for a request the device refuses.  Probed once on MAIN-READY-132
(`~/pcl-agent-scratch/s546/review/q6/f4.pl`, `i2.pl`).  Rare: the builtin is
OUT; what #5809 owes is the one-line die in this shape too.

<a id="ns-builtin-lexical"></a>
## `use builtin`: the import is the PACKAGE's, not the scope's; `export_lexically` announces (s543z)

**Perl behaviour (5.40.3):** `use builtin LIST` and the version bundle
(`use builtin ':5.40'`, and `use v5.39` / `use v5.40`, which import it) make
each name a LEXICAL alias of `builtin::NAME`: it is visible to the end of the
enclosing block and is not a package sub (`{ use builtin 'trim'; } trim($x)`
dies "Undefined subroutine &main::trim"; `package K { use builtin 'true' }
K->true` finds no method).  `builtin::export_lexically(NAME => \&code, ...)`
lets a running `import` install such lexical names into the scope being
compiled.

**PCL behaviour:** every function perl 5.40.3's `builtin` exports is defined
(`Pl/t/builtin-01.t`), and the import list is perl's: a name perl does not
export -- also one of PCL's own primitives in that namespace (`openhandle`,
`dualvar`, ...) -- dies at the `use` ("'NAME' is not recognised as a builtin
function"), as an old or malformed bundle does.  The ALIAS is installed into
the PACKAGE the `use` was read in, so it is also visible outside the block
and as a method of that package.  `export_lexically` ANNOUNCES on stderr
(`PCL: builtin::export_lexically: a lexical export is not implemented`) and installs
nothing, so a later call of a name it should have made dies "Undefined
subroutine", loud.  `builtin::is_tainted` is always false: PCL models no taint
([command-line switches](#ns-command-line-switches)).  `builtin::weaken` sets
the flag without the free ([weak references](#ns-weaken-no-free)).

**Rationale:** PCL has no lexical sub scope that an import running at
compile time could write into; the package alias gives every program that
uses the name where it imported it perl's answer.  The difference shows only
in a program that calls the name OUTSIDE the importing block and expects the
call to fail.

Example: ``print eval('{ use builtin "true"; } my $r = true(); 1') ? "seen outside\n" : "died: $@";`` -- first differing line: perl `died: Undefined subroutine &main::true called at (eval 1) line 1.`, PCL `seen outside`.

<a id="ns-command-line-switches"></a>
## Perl's command-line switches: what `pcl` does not do (s506f)

`pcl` takes perl's switches by perl's argv grammar, and a program's own
`#!perl -SWITCHES` line by perl's rules (`docs/pcl-commands.md` has the
table; one parser, `tools/lib/PCLSwitches.pm`).  What remains different:

* **Taint (`-T`, `-t`).**  PCL does not model taint.  Both switches are
  accepted on the command line and on a `#!` line, the program RUNS, and one
  STDERR line says so: `pcl: taint checks (-T) are not applied: PCL does not
  model taint` (a security-relevant absence is never silent;
  `PCL_TAINT_QUIET=1` silences the line; the test-harness wrapper
  `tools/pclperl-for-tests` sets it, because a `fresh_perl` child's stderr is
  compared byte for byte -- the line cost op/utftaint.t two rows).
  `${^TAINT}` reads 0.  perl's
  death `"-T" is on the #! line, it must also be used on the command line` is
  NOT mirrored: it guards a state PCL never enters.
* **The debugger and core dumps (`-d`, `-u`).**  Refused with one line and
  exit 2 (`pcl: the perl debugger (-d) is not supported`).  On a `#!` line,
  `-d -u -v -h -?` are refused in one line with exit 255: perl prints a
  version or usage text, or enters the debugger, where running the program
  would be the wrong thing.  `-D` prints perl's own non-debugging message
  and the program runs, as on a perl built without `-DDEBUGGING`.
* **`-C` `i`/`o`/`D`** (the default layers of `open()`) are `use open`, which
  is LEXICAL in PCL as in perl: they reach the main program's opens, not a
  module's (perl's `-C` is global).  Under `L` they apply whatever the
  locale (`L` does govern `I`/`O`/`E`/`S`/`A`).  `a` (perl's UTF-8 cache
  self-check) has no effect to mirror.  `@ARGV` is bytes unless `-CA`
  decodes it, as in perl (#2685, s556e).
* **`-C` on a `#!` line** is applied.  perl refuses it (`Too late for "-CS"
  option`, exit 255) unless the command line carries the same `-C`.
* **`-U` and `-f`** are accepted and do nothing: PCL has no unsafe-operation
  checks for `-U` to lift and never runs `sitecustomize.pl`.
* **`-v`, `-h`, `-?`** print `pcl`'s version and usage texts, not perl's.
* **No program and no `-e` with STDIN a terminal:** `pcl` prints its usage;
  perl waits to read the program from the terminal.  From a pipe or a file
  both read the program from STDIN.
* **A `#!` line without `perl`** (`#!/bin/sh`): perl EXECS the named
  interpreter instead; `pcl` compiles the file as Perl, the line a comment.
* **`-w`** sets `$^W` (command line and `#!` line) and nothing else: PCL has
  no warnings model to switch on ([Warnings-gated diagnostics are
  absent](#warnings-gated-diagnostics-are-absent-use-warnings-is-not-modelled),
  task #221).  `-W` and `-X` are accepted and change nothing.
* **The exit status of a switch error** (`Unrecognized switch`, the `-M`/`-e`
  errors, `-S`'s "Can't find") is 25.  perl's is whatever `errno` it finds
  (25 on every probe here, 29 once).
* **`-V` and `-V:name`** answer from PCL's own `%Config` (`lib/Config.pm`),
  which holds a subset of perl's keys: a key it does not hold is
  `name='UNKNOWN';`, never an invented value.
* **`PERL5OPT`** is not read by `pcl` (task #2663; the harness wrapper
  `tools/pclperl-for-tests` does read it).

<a id="ns-first-run"></a>
## The first run of a program: a second `import`, and programs that never end ordinarily (s510f, #2702)

`pcl prog.pl` keeps a compiled file per program.  The run that finds none runs
the program from its transpiled text — every module body, BEGIN block and line
once, in perl's order — and builds the compiled file after the program has
ended, in the same process (ir-spec §9, "THE BUILDING RUN RUNS THE TEXT").  Two
things stay different from perl:

* **Since s545b (#4282) the build after the program runs NOTHING of it again**
  (ir-spec "A build of a text that has already run"): the script's `import`s
  happen once, as in perl (the build used to call each `M->import` again
  after the program -- Test::More's `tests => N` printed its plan twice).
  **What is left is a MODULE's own first build** (listed, rare): the run that
  first meets a module compiles its fasl BEFORE loading it, and that compile
  pass evaluates the module's own `use` lines (the reader needs their
  packages), so an import the MODULE calls runs twice on that one run -- an
  import with an external effect (printing, a file, a lock) does it twice.
  Probed s545b: a module that says `use Dup;` where Dup's import prints through
  a dup of STDOUT prints twice on the first run, once on every later run.
  The same pass leaves the module's imports in place before its load, so
  namespace::clean (s552c) on that one run also removes a function the module
  imports AFTER its `use namespace::clean`: a call to it as a METHOD (or a `can`)
  finds nothing on the first run and works on every later run (task #6690).
  And an import that PUSHES to its caller's `@ISA` leaves the parent there twice
  for that one run (s555j, #6710; Mojolicious-Plugin-Fondation, Mooish-Base):
  method lookup is not changed by it, but `mro::get_linear_isa` under `use mro
  'c3'` dies "Inconsistent hierarchy".  The cure -- run the module from its text
  and build its fasl after the program, as the script itself does -- is measured
  in #6710.
  And what a module LOADED BY that compile pass prints to STDOUT while it loads
  (`package V; use W;`, where W.pm says `BEGIN { print "hi\n" }`) is lost on that
  one run and printed on every later one (s557h; a module the program itself
  loads prints at once).
  Owner: #2702.
* **A program that never ends in an ordinary way is never cached.**  The build
  runs only at an ordinary exit: the end of the program, `exit N`, or an
  uncaught run-time die, in the process that started the program, after its
  compile phase.  A daemon stopped by a signal, a wrapper that always `exec`s,
  `POSIX::_exit`, a program that always leaves inside BEGIN, or one that holds
  more than half the heap at exit starts from its text every time — correct,
  only slower to start.  Owner: #2702.

<a id="ns-cache-same-size-rewrite"></a>
## The module cache: a rewrite with the SAME size and a restored mtime is not seen (s532d, #4165)

A cached module (and a program's own compiled file) is valid while its source's
mtime is older than the entry, its dependency manifest still hashes, and its
byte SIZE is the one the transpile read (RULED s532, task #4165).  A rewrite
that restores the old mtime with `utime` -- Template Toolkit's compile2.t
hacks a compiled template so -- is caught when the length changes; one that
keeps the length too runs the old compile, where perl reads the new text.
Hashing the source on every load would close it at one read of each module
per load; it is not built (measured only if a row needs it).  `PCL_CACHE_DIR`
pointed at a fresh directory, or a touch of the file, makes the next run read
it.

<a id="ns-attributes"></a>
## attributes: lvalue set at run time, and variable attributes (task #3162)

`use attributes __PACKAGE__, \&f, "lvalue"` (and `"-lvalue"`) at RUN time is
recorded, so `attributes::get(\&f)` answers it, but the sub keeps the shape it
was compiled with: PCL decides lvalue-ness when it COMPILES a sub (`:lvalue` on
the definition), perl flips a flag on the live sub.  The shim says so on
stderr each time (`PCL: attribute `lvalue' set at run time ...`).
`attributes::_guess_stash` knows the defining package only of a sub that
carries an attribute; for any other, `get` asks the CALLER's
`FETCH_CODE_ATTRIBUTES` where perl asks the defining package's.
Attributes on a variable declaration are the older entry above
("Attributes on a variable declaration").  Owner: #3162.

Example: ``use attributes; our $g = 1; sub lv : lvalue { $g } print eval('lv() = 5; 1') ? "assigned $g\n" : "died: $@";`` -- first differing line: perl `assigned 5`, PCL `died: PCL: Can't modify non-lvalue subroutine call in assignment at (eval 1) ...`.

<a id="ns-hash-util"></a>
## Hash::Util: perl's hash internals (task #3163)

`bucket_ratio`, `num_buckets`, `used_buckets`, `bucket_info`, `bucket_array`,
`bucket_stats`, `bucket_stats_formatted`, `hash_seed`, `hash_value` and
`hash_traversal_mask` describe perl's own hash implementation (bucket array,
seed, traversal randomisation).  PCL's hashes are SBCL hash tables with none of
these, so each answers a placeholder (`bucket_ratio` a plausible "used/total",
the rest empty or zero) and announces itself on stderr once.  t/op/hash.t's
bucket rows measure exactly this and stay red (XDIFF class).  A restricted
hash is a hidden tie (docs/shipped-modules.md), so a program that `tie`s or
`untie`s a hash it also restricted sees the shim's class underneath.
Owner: #3163.

Example: ``use Hash::Util 'hash_value'; print hash_value("a") ? "a value\n" : "0\n";`` -- first differing line: perl `a value`, PCL `0`.

<a id="ns-zlib"></a>
## Compress::Raw::Zlib (zlib) -- libz via sb-alien, TEMPORARY (task #3161)

Compress::Raw::Zlib is XS -- zlib itself.  Since s517b PCL ships
`lib/Compress/Raw/Zlib.pm`, a shim over the SYSTEM zlib called through
sb-alien (docs/ir-spec.md "Host libraries"; USER s516: temporary, until
pclxs runs the real XS module), so Compress::Zlib, IO::Compress::Gzip /
IO::Uncompress::Gunzip and IO::Zlib work and produce zlib's own bytes.
What is NOT covered:
- **A box without libz** (`libz.so.1` / `libz.dylib`): `use
  Compress::Raw::Zlib` dies at load in one line, "Compress::Raw::Zlib: the
  system zlib (libz.so.1) is not available" -- as a perl without the XS
  object dies at `use`.  Pl/t/zlib-01.t skips and says so.
- **InflateScan / inflateScanStream** (IO::Compress::Zip's append-to-an-
  existing-archive path) die naming themselves.
- **Output chunk sizes under `-LimitOutput`** follow `-Bufsize` exactly;
  the XS module fills whatever its SV buffer has room for, which perl rounds
  up -- a loop over `inflate` takes more iterations than perl's, with the same
  total output.
- **`$stream->status` numerics**: the XS module returns the status through
  an unsigned type (`Z_DATA_ERROR` reads 18446744073709551613); the shim
  returns the signed code with the same message.
- **What leaks**: a stream's z_stream (about 270 KB for deflate at the
  default memLevel, about 44 KB for inflate) lives in foreign memory and is
  freed when the stream ENDS (inflate's Z_STREAM_END, deflate's finishing
  flush) or when its DESTROY runs.  PCL has no scope-exit DESTROY (#2370), so
  a stream ABANDONED mid-way -- an inflate that never reaches the end of its
  data, a deflate never flushed with Z_FINISH -- keeps its z_stream until the
  process exits.

Example: ``use Compress::Raw::Zlib; print eval { my ($s, $e) = Compress::Raw::Zlib::InflateScan->new; ref $s } // "died: $@", "\n";`` -- first differing line: perl `Compress::Raw::Zlib::inflateScanStream`, PCL `died: Compress::Raw::Zlib::InflateScan is not implemented in PCL (task #3161)...`.

<a id="ns-b"></a>
## B: perl's interpreter internals (task #3281)

The core `B` module is perl's window onto its own interpreter (SVs, ops,
pads, stashes); PCL compiles to Lisp and has none of them.  `lib/B.pm`
(docs/shipped-modules.md) implements what CPAN code was measured to call --
`perlstring` / `cstring` byte-identical to perl, and `svref_2object`'s sub
facts (`->GV->NAME`, `->GV->STASH->NAME`, `->STASH->NAME`, `->XSUB`,
`->START` / `->ROOT` isa `B::NULL`) and scalar facts (the SV class, `->FLAGS`'
IOK / NOK / POK / ROK, `->IV` `->NV` `->PV` `->RV`).  Everything else DIES
naming itself, perl-shaped and trappable: every other `B::` function and
constant (`main_cv`, `walkoptree`, `ppname`, ...), every op accessor (`->line`,
`->file`, `->next`, `->name` of the object `->START` returns), `->FILE`,
`->PADLIST`, `->REFCNT`, `->MAGIC`, the `->FLAGS` of a dualvar.
NOT perl's, by representation: `->XSUB` is 0 for every sub (PCL runs no XS; the
bridge is parked); an anonymous sub answers the package it was compiled in
(#3492), but a stash perl has DETACHED or undefined is not tracked, so a sub
perl re-homes to `__ANON__` still answers that package, and a `\&{"name"}`
stub's `->STASH` (the package current when perl made it) dies; a string whose characters are all below 256 is quoted
as a byte string (octal escapes) -- PCL strings have no UTF-8 flag (#1389), and
perl quotes an UPGRADED one as `\x{..}`.  `->CvFLAGS` (#3362) answers the bits PCL
knows -- CVf_ANON (no recorded name), CVf_LVALUE and CVf_METHOD (the `:lvalue` /
`:method` attributes) -- and the UNKNOWN CV flag bits read 0: a value that is
consumed, so a claim (perl's own t/op/stash.t masks with CVf_ANON only); a
constant sub's CVf_CONST / CVf_ISXSUB and CVf_NAMED, CVf_LEXICAL, ... are not
recorded, so the RAW value differs from perl's.

**B::Deparse** dies at `require B::Deparse` (`lib/B/Deparse.pm`): it decompiles
perl's op tree, which PCL does not have, and no source is kept per sub.
Callers that try it inside an eval take their fallback; Type::Tiny's
`validate_explain` (the "is defined as" line of a failed assertion's
explanation) calls it unguarded and dies there.  Owner: #3281.

Example: ``use B; print eval { ref B::main_cv() } // "died: $@", "\n";`` -- first differing line: perl `B::CV`, PCL `died: B::main_cv is not supported by PCL (PCL has no perl interpreter interna...`.

<a id="ns-extra-paired-delimiters"></a>
## `use feature 'extra_paired_delimiters'`: Unicode bracket pairs as quote delimiters (task #1876)

**Perl behaviour:** since 5.36 an experimental feature lets a quote-like
operator be delimited by a Unicode bracket pair, the way `( )`, `[ ]`, `{ }`
and `< >` always could: `q«text»`, `qq「text」`, `qw⟨a b c⟩`, `m«pat»`.  The
opener closes at its mirror character and nests.  The feature is in no
`use vN` bundle; without it the same characters are ordinary delimiters that
close at THEMSELVES (`q«text«`).

**PCL behaviour:** not implemented.  PCL reads such a character as an ordinary
delimiter, finds no second one, and the program stops: either the file is
refused (`PCL: cannot parse F: PPI failed to tokenize it`) or the literal dies
when it is evaluated, with the message of
[the unreadable-delimiters entry](#a-quote-like-literal-whose-delimiters-the-compiler-cannot-read).
Usually loud; but `qw` with a paired delimiter, or a literal inside an eval
block, silently loses the rest of the file (#7580, audit s555n).

**Rationale:** ruled OUT by the USER (2026-12-01).  The feature is
experimental and in no bundle; no program of the test suites' own code, the
CPAN board, `lib/` or the held-out Rosetta corpus uses it -- its one user is
the block of `t/op/lex.t` that tests it.  The work would be in the lexer (PPI:
the feature state pushed to the tokenizer, and the bracket table generated
from perl's `unicode_constants.h`; the design is kept in task #1876).

**Affected tests:** `t/op/lex.t` rows 37-52, eleven rows of
`baselines/perl-suite-fails.tsv`: 37 46 50 assert the feature works; 38-41
count and read the deprecation warnings perl gives for these characters
OUTSIDE the feature (the warnings family, #221, ruled); 42 44 48 52 assert
that a wrong pairing FAILS (invalid input,
[principle 9](#error-compatibility-for-invalid-perl-input)).  All eleven sit
in the one block that needs the feature, so all are keyed on this entry.

<a id="ns-overload-copy-constructor"></a>
## Overloaded `+=`, `++` on an object held by two variables (the `=` copy constructor)

**Perl behaviour:** when a class overloads an operator that changes its left
side (`+=`, `-=`, `.=`, `++`, `--` ...) and the object is held by two variables
(`my $c = $o; $c += 1`), perl first gives `$c` its own copy through the class's
`=` handler (the "copy constructor"), so `$o` keeps its value; an object held
by one variable is not copied.  Without a `=` handler perl copies a
plain-scalar object (`bless \$n`) itself (not under `fallback => 0`); any
other object it changes in place under `fallback => 1`, and otherwise dies
`Operation "=": no method found`.

**PCL behaviour:** PCL cannot tell how many variables hold an object, so it
copies wherever perl would copy an object held by two.  If the class has a `=`
handler, PCL calls it before every such operator; without one, it copies a
plain-scalar object itself, as perl does (not under `fallback => 0`).  The
values are perl's.  Any other object without `=` is never copied and never
dies: it is changed in place, and every variable holding it sees the change.

```perl
package Counter;
use overload '+=' => sub { $_[0]{n} += $_[1]; $_[0] }, '""' => sub { $_[0]{n} };
sub new { bless { n => $_[1] }, $_[0] }
package main;
my $o = Counter->new(5);
my $c = $o; $c += 1;          # the object is held by $o and $c
print "o=$o c=$c\n";          # perl: dies  Operation "=": no method found
                              # PCL:  o=6 c=6
```

With `'=' => sub { bless { %{$_[0]} }, ref $_[0] }` added, both print `o=5 c=6`.

**Who notices:** a class that overloads one of these operators *itself*,
without `=`, on an object held by two variables.  A hash or array object: perl
dies (with a `nomethod` handler: `Copy method did not return a reference`),
PCL runs on.  So does a plain-scalar object under `fallback => 0`.  An object
held by ONE variable is copied too, where perl leaves it alone, so its address
changes: a `=` handler runs once more (seen only by a handler that counts or
prints), and a plain-scalar object of an "inside-out" class -- which keeps the
object's data in a table keyed on that address -- loses its data at the first
such operator unless the class has a `=` handler.  A `++` handler run as the
statement `$c++;` sees scalar `wantarray` where perl gives void.

**Who does not:** the usual class -- overload `+`, `-`, `.`, which return a new
object, and let perl build `+=` and `++` from them -- behaves exactly as in
perl.  So does a hash or array class with `fallback => 1` and no `=`.

**Rationale:** accepted by the USER (2026-12-01) as a known difference.  Perl counts the variables that hold each object (the reference
count, which also tells it when to call `DESTROY`); PCL runs on SBCL's garbage
collector, which keeps no count -- the reason `DESTROY` runs only at exit.

Task: #1006.

<a id="ns-tap-layer-rare"></a>
## Test::More's TAP layer: rare spellings that answer differently (s545b, listed; rewritten s555ae)

PCL's `Test::More` / `Test::Simple` / `Test::Builder` are Perl files over PCL's
own TAP kernel (`docs/tap-assertion-audit.md` "The boundary"), not perl's Test2
stack.  Most of the shapes listed here before s555ae answer as perl now: the
return values, the second `done_testing`, `skip` in a TODO block, the got /
expected text, `Test::Builder::Tester`.  Left, probed against perl 5.40.3:

* **A failing subtest's `#   at FILE line N.`** names the line the `subtest`
  statement STARTS on; perl names the line it ENDS on (its closing `};`).  A
  diagnostic on STDERR (s548c).
* **The layer's two fact lines for the runners**, `# PCL-EXIT status=N
  after=M` and `# PCL-INCOMPLETE ...`, are written only for perl's t/test.pl and
  under `PCL_TAP_DIAG=stdout`, where `tools/lib/PCLTap.pm` reads them (#6140).
* **Under the runners' switch `PCL_TAP_DIAG=stdout`** every line is on the TAP
  stream, `output` / `failure_output` / `todo_output` given a handle are IGNORED,
  and the got / expected lines have t/test.pl's text: the baselines were measured
  that way.  Without the switch, which is every program a user runs, all three
  are perl's.
* **The text of the error when `cmp_ok` is given something that is no operator**
  is PCL's parse error, not perl's `syntax error at (eval in cmp_ok) ...`; the
  row fails in both.
* **`Test::Tester`'s `depth` check** (`check_test` with a `depth` key) counts
  call frames, and an anonymous sub pushes none
  ([ns-caller-fidelity](#ns-caller-fidelity)): `not ok - checking depth`.
* **`context` / `ctx` / `coordinate_forks`** of Test::Builder exist only in a
  program that loads the Test2 stack; elsewhere the call dies `Can't locate
  object method`.

<a id="ns-test2"></a>
## Test2::V0 and perl's Test2 stack: what differs (s545b, listed)

Since s545b (#5881) a program that says `use Test2::V0` (or any `Test2::`
module) runs perl's OWN Test2 stack as text, as perl does: `is` / `isnt` /
`like` / `unlike` / `ok` / `pass` / `fail` / `note` / `diag` / `plan` /
`done_testing` / `skip_all` / `subtest` / `dies` / `lives` / `warnings` /
`warning`, the comparison builders (`hash`, `array`, `bag`, `field`, `item`,
`end`, `U`, ...), `-no_srand` and the srand note answer as perl's (probe table
`scratch/s545b/m2/v-table.txt` in the s545b worktree: 17 of 20 shapes =
perl).  `Test::Builder` and `Test::More` beside it write through Test2's hub, one
counter and one plan (s555ae, #7563).  Test2::Tools::Class's `can_ok` / `isa_ok` /
`DOES_ok` answer as perl's since s546a (#6000: a prototyped anonymous sub made in
a `for` loop inside BEGIN read its own `my` variables as undef).  What differs,
probed against perl 5.40.3:

* **`todo REASON => sub { ... }` leaks the TODO to every later row**: Test2::Todo
  ends its TODO in `DESTROY`, and PCL runs `DESTROY` at program exit only
  (`docs/point4-decisions-s539.md`).  `my $todo = todo 'why'; ...; $todo->end;`
  is perl's.
* **`use Test2::V0` and `use Test::More` in ONE program** die with an untidy
  `sb-ext:name-conflict` at the second import (perl warns `Prototype mismatch`
  and runs): the TAP layer's names and Test2's collide.  Rare -- a program
  picks one of the two.
* **`use Test2::V0 qw(-no_srand)`** (an explicit import list) prints one
  mis-parse detector notice per assertion name on STDERR (`'main::is' was
  parsed as a call of a sub it did not know ...`); STDOUT and the exit status
  are perl's.
* **The first run of a program after Test2's modules changed compiles them**:
  about 90 s for `Test2::V0` on this box, once (`docs/caching.md`).

Example: ``use Test2::V0; ok(1, "a"); my $t = todo 'why' => sub { ok(0, "in todo") }; ok(1, "after"); is([1,2], array { item 1; item 2; end }, "arr"); done_testing;`` -- first differing line: perl `ok 3 - after`, PCL `ok 3 - after # TODO why`.

<a id="ns-version-check-gaps"></a>
## A version requirement that is NOT checked: a pragma's, an XS-only module's, `use_ok`'s (s550f, listed)

Since s550f (#1689) `use VERSION`, `no VERSION` and `use MODULE VERSION LIST`
are checked as perl checks them (ir-spec "use VERSION").  Three spellings
still are not, each rare: (1) `use PRAGMA VERSION` for a pragma PCL lowers
itself (`strict`, `warnings`, `feature`, `utf8`, `integer`, `bytes`,
`parent`, `base`, `constant`, `lib`, `vars`, `overload`, `open`, `locale`,
`re`, `overloading`, `builtin`, `warnings::register`): the version is
skipped -- a version perl accepts runs (probed s550f review, every one of
them; `use overload 1.0 LIST` read the version as a handler key and died
before), and perl dies only when it is newer than perl 5.40's copy (core
File::Temp's `use parent 0.221` passes in both); (2) `use XSLoader VERSION`
/ `use DynaLoader VERSION`: the modules are never loaded and carry no
`$VERSION`; (3) Test::More's `use_ok('Module', VERSION)`: the TAP layer
loads the module and does not call `Module->VERSION(VERSION)`.  A failing
requirement of these three passes silently where perl dies.  `use feature
VERSION;` with no list differs the other way: perl calls feature's import
with nothing and dies `No features specified` (as for a bare `use
feature;`); PCL runs it -- input perl refuses (rule 9).  Every shipped shim
of a module perl 5.40.3 ships carries THAT perl's `$VERSION` (the s550f
review ruling; the table is `Pl/t/core-deps-01.t` section 4), so a
requirement perl's copy meets is met; what such a shim lacks of that
version's interface fails at the missing function, loudly.  The text perl
adds after a failed `use`, `BEGIN failed--compilation aborted at ...`, is not
printed (the requirement's own message is).  A fourth (s554v, #6711): a
MUST-WIN shim whose version fails a requirement takes the version of the
copy it displaced on `@INC` (ir-spec 9.0d); what that newer copy ADDED the
shim may lack, and the program then fails at the missing function, loudly.
The displaced copy's version is read statically: a computed version line
(`sprintf`, `do {...}`, another module's `$VERSION`, `our ($VERSION) =
(...)`) gives no answer and the requirement dies where perl, which runs the
file, passes; a literal the file normalises later (`$VERSION = eval
$VERSION`) is taken as it was written (`9.10`, where perl then prints `9.1`).

Example: ``print eval('use strict 99; 1') ? "accepted\n" : "died: $@";`` -- first differing line: perl `died: strict version 99 required--this is only version 1.13 at (eval 1) line 1.`, PCL `accepted`.

<a id="ns-socket-subset"></a>
## lib/Socket.pm says perl 5.40's version (2.038) and exports a subset of its names (s550f, listed)

Core modules require a Socket version (`IO::Socket` 1.3, `IO::Socket::IP`
1.97, `Net::Ping` 2.007), and since s550f the requirement is checked
(#1689), so the shim carries perl 5.40's `$VERSION`.  Its export list is a
SUBSET of that version's (79 of perl's 310 names since s550f member 4, which
added what core Net::Ping imports -- `IP_TOS`, `IP_TTL`, `IPPROTO_ICMP`,
`IPPROTO_IPV6` and the whole `:addrinfo` tag; 40 before): a name it lacks
dies at the IMPORT, naming the name (`"X" is not exported by the Socket
module`) -- loudly, never silently.  `getaddrinfo` / `getnameinfo` answer
for IPv4 only, over the core host and service databases: an IPv6 address (a
literal, a family-10 hint, an AF_INET6 sockaddr) DIES at the call with a
`Socket::NAME: IPv6 is not supported` text.  The four deprecated IDN flags
and the two error codes Linux does not define (`EAI_BADHINTS`,
`EAI_PROTOCOL`) die at the call with perl's own texts, and any other unknown
`Socket::NAME` dies as perl's AUTOLOAD does.

**Since s552d (#6635, #6701): 94 of the 310 names**, and where each number
comes from.  Added what core `IO::Socket::IP` and Mojolicious import:
`sockaddr_family`, `inet_pton` / `inet_ntop` (glibc's text forms),
`sockaddr_in6` / `pack_sockaddr_in6` / `unpack_sockaddr_in6` (perl's layout:
family, port, flowinfo, 16 address bytes, scope id), `SO_REUSEPORT`,
`SO_PROTOCOL`, `IPV6_V6ONLY`, and the `:crlf` tag (`CR LF CRLF $CR $LF
$CRLF`).  The other 216 still die at the IMPORT.

- **The OS's own numbers, from ONE source.**  Every constant SBCL's
  sb-bsd-sockets grovels from the platform's headers (the families, `SOCK_*`,
  `SOL_SOCKET`, the `SO_*` options, `TCP_NODELAY`, the `IPPROTO_*`, `SHUT_*`)
  is asked of the runtime's socket table (`builtin::socket_constant`, the
  same table `socket`, `bind`, `connect`, `send`, `shutdown`,
  `getsockname` read), never typed in the shim: setsockopt / getsockopt
  hand LEVEL and OPTNAME to the system call as they are, so a typed Linux
  number set another option on macOS (#6701: `SOL_SOCKET` is 1 on Linux,
  0xffff there).  On Linux every value is perl's (probed: all 35 numbers
  the OS sees); on macOS the numbers come from the same grovel, UNPROVEN
  there -- no CI leg runs on macOS.  The same holds for IO::Poll's event bits (s552d):
  five come from SBCL's grovel (`builtin::poll_constant`), the other five
  (`POLLPRI`, `POLLRDNORM`, `POLLRDBAND`, `POLLWRNORM`, `POLLWRBAND`) from a
  per-OS table in lib/IO.pm, and the darwin values are UNPROVEN the same way.
- **The names SBCL does not grovel** -- `SO_REUSEPORT`, `SO_PROTOCOL`,
  `IPV6_V6ONLY`, `IP_TOS`, `IP_TTL`, `SOMAXCONN` -- come from a per-OS table
  in the shim (Linux and darwin, each value cited from that OS's header);
  on any other OS the name stays declared and DIES at the CALL with perl's
  text for a macro the platform does not define (`Your vendor has not
  defined Socket macro X, used`), as it does on darwin for `SO_PROTOCOL`.
- **Left typed, on purpose:** the `AI_*`, `NI_*`, `NIx_*` and `EAI_*` numbers
  are the Linux values on every OS.  No system call sees them -- the shim's
  own getaddrinfo / getnameinfo are their only consumer -- so they differ
  from perl's only when a program PRINTS one on another OS.  `INADDR_*` are
  packed addresses, the same on every OS.
- **Not made:** a socket of a family other than `AF_INET` / `AF_UNIX`, or of
  a type other than `SOCK_STREAM` / `SOCK_DGRAM`, FAILS with
  `EAFNOSUPPORT` / `ESOCKTNOSUPPORT` (#6702; perl makes an `AF_INET6`
  socket, PCL has no IPv6 socket).  It made an IPv4 stream until s552d.  A
  packed sockaddr of another family (an `AF_INET6` one from
  `pack_sockaddr_in6`) given to `bind` / `connect` / `send` fails with
  `EAFNOSUPPORT`, a short one with `EINVAL`; until s552d it was read as an
  IPv4 address.  `shutdown` with a HOW other than the three `SHUT_*` fails
  with `EINVAL` (it shut both ways).
- **The sockaddr layout** PCL writes and reads is Linux's (a 16-bit family
  first): BSD's leading `sin_len` byte is not written.  A sockaddr PCL makes
  is read back by PCL only (the runtime unpacks it into sb-bsd-sockets'
  address and port), so the layout matters only to a program that takes a
  sockaddr apart by hand on macOS (#6701 lists it).
- `send` / `recv` FLAGS are ignored (the shim exports no `MSG_*`, so a
  program names a flag only by number); `socketpair`'s DOMAIN / TYPE /
  PROTOCOL are ignored -- it always makes a connected stream pair over
  loopback.

Example: ``use Socket (); print scalar(@Socket::EXPORT, @Socket::EXPORT_OK), "\n";`` -- first differing line: perl `140`, PCL `94`.

---

<a id="ns-import-effect-conditions"></a>
## A module's import EFFECT is read off its source text: a condition around it is not (s552b, listed)

A `use MODULE` can change how the CALLER's file is compiled: its `import` sub
turns on a feature (`feature->import('signatures')`, #2872) or the utf8 pragma
(`require utf8; utf8->import`, #6638; ir-spec §3.2g).  PCL compiles the whole
file before any import runs, so it reads those effects off the module's
SOURCE (`Pl::Parser::module_import_effects`), by the shape of the call.  What
that reading does not see:

* **A condition around the call.**  The call counts whatever decides it at run
  time: `use Test2::V0 -no_utf8 => 1` (or `-no_pragmas`) still decodes the
  file as UTF-8, and a module that turns utf8 (or a feature) on only for one
  import argument, used without that argument, turns it on for PCL.  Probed
  5.40.3: `length("é")` is 2 under perl, 1 under PCL in both.  These were right
  before s552b by accident (nothing was read); they are the cost of reading
  the ordinary unconditional case (Test2::V0's default).
* **What is not spelled as a call**: a COMPUTED `$^H` (common::sense's
  `$^H |= 0x...`), utf8 imported into another package
  (`'utf8'->import::into($target)`, utf8::all, which also needs the XS
  PerlIO::utf8_strict), a delegate called WITH arguments
  (`Other->import(@list)`), a loop over anything but a literal `qw(...)` of
  `$_->import`.  The file then stays octets (or the feature off).
* **Two levels at most**: the module's own import and one no-argument
  delegate's (Test2::V0 -> Test2::Plugin::UTF8).

The exact answer is perl's own: the hint bits after the real import.  The
place for it is the `--ask-perl-about-imports` flag (s552a), once it carries
hints; extending the text reading spelling by spelling is not the way.

Example: ``BEGIN { open my $f, '>', 'CUF.pm'; print $f 'package CUF; sub import { if (@_ > 1) { require utf8; utf8->import } } 1;'; close $f } use lib '.'; use CUF; print length("é"), "\n";`` -- first differing line: perl `2`, PCL `1`.

<a id="ns-seam-shadow-brace"></a>
## A `${x}` / `$#{a}` CODE brace of a name re-declared in an anonymous sub or a map block drops the statement (s552b, listed)

`my @a = (1); my $c = sub { my @a = (1, 2); return $#{a} };` (and the scalar
`my $x = 1; my $c = sub { my $x = 2; ${x} }`) is a DROPPED STATEMENT: `PCL:
statement dropped at F line N: ... cannot be renamed (brace-deref)` at
transpile time, and reaching it dies `PCL: statement not supported at F line
N: ...` (perl-shaped, trappable outside the statement; the rest of the file
runs).  Before s552b it was a transpile-time die of the whole file (a module
that held it failed to load with an SBCL backtrace).  The re-declaration
itself compiles since s552b for every sigil (#6643); only the CODE brace
spelling of the name inside the block (not `"${x}"` in a string, which is
renamed) keeps the refusal.  The unit is the statement the compiler was
lowering: inside `my $r = eval { ... }` that is the whole statement, so that
`eval` does not trap it.  Rare: the brace spelling of a plain name is uncommon.
Measured s552b: the one rename (`_rename_binding`) reaches the brace (the
binder records it, `via brace`), so with the `brace-deref` refusal taken out
of the two blockers the shapes probed (`${x}`, `$#{a}`, `${a}[1]`, `@{a}[0,2]`,
`%{h}`, `${h}{b}`) all answer as perl; taking it out is a change to the state,
exception and re-read renames too, not made here (#6662).

Example: ``print "s\n"; my @a = (1); my $c = eval { my $k = sub { my @a = (1, 2); return $#{a} }; $k }; print $c ? $c->() : "none $@", "\n";`` -- first differing line: perl `1`, PCL nothing more (exit 255).

<a id="ns-qualified-beside-lexical"></a>
## `${main::x}` beside a same-named lexical, and `$main::x` after `our $x; my $x` in one scope, read the lexical (s552b, listed)

`our $x = "g"; my $c = sub { my $x = 2; $x . ${main::x} }` is `2g` in perl,
`22` in PCL (the braced qualified spelling inside a block whose `my $x` was
renamed); `our $x = "g"; my $x = 2; print $main::x` (the `my` re-declaring an
`our` of the SAME scope) is `g` in perl, `2` in PCL.  `$main::x` inside the
sub, and the same with the `my` in an inner block, are right.  Found by a
probe beside #6643; rare spellings (#6663).

Example: ``our $x = "g"; my $c = sub { my $x = 2; $x . ${main::x} }; print $c->(), "\n"; our $y = "g"; my $y = 2; print $main::y, "\n";`` -- first differing line: perl `2g`, PCL `22`.

<a id="ns-my-init-reads-inner"></a>
## `my @x = ($x[0])` in an inner block reads the NEW `@x` (s552b, listed)

perl's `my` is visible only AFTER its statement, so `my @x = (5); { my @x =
($x[0], 1); print "<@x>" }` prints `<5 1>`; PCL's inner declaration's
initialiser reads the new, empty `@x` (`< 1>`).  The scalar spelling (`my $x = $x + 1`) and
a re-read of the whole array (`my @a = (@a, 1)`) are right (#2631, #4642).
Found by a probe beside #6620 (s552b); differs on the base too; rare (#6665).

Example: ``my @x = (5); { my @x = ($x[0], 1); no warnings; print "<@x>\n" } my %h = (a=>3); { my %h = (b => $h{a}); print $h{b} // 'undef', "\n" }`` -- first differing line: perl `<5 1>`, PCL `< 1>`.

<a id="ns-list-refgen-deref"></a>
## `\(@$ar)` -- a reference to each element of a dereferenced array -- is one reference to the array (s552b, listed)

`my @g = \(@$ar)` is a list of references to `$ar`'s elements in perl (`[1, 2]`
gives two SCALAR references); PCL gives ONE reference to the array, as `\@$ar`
would (the same under `local @a = \(@$ar)`).  `\(@a)` of a named array and
`map { \$_ } @$ar` are right.  Found by a probe beside #6620 (s552b); differs
on the base too; rare (#6664).

Example: ``my $ar = [1,2]; my @g = \(@$ar); print scalar(@g), " ", ref $g[0], "\n";`` -- first differing line: perl `2 SCALAR`, PCL `1 ARRAY`.

<a id="ns-system-string-flag"></a>
## A string handed to the system is read by its CONTENT, not by a UTF-8 flag (s556e, listed; #8540)

A file name or an argument of `system` / `exec` goes to
the system as perl's internal bytes, which depend on the string's UTF-8 flag.
PCL keeps no flag (#1389), so the content decides (ir-spec 2.6b): high characters
that read as valid UTF-8 are bytes, anything else is text and is written as UTF-8.
Right for undecoded UTF-8, for decoded text and for `use utf8` literals; wrong for:

- **(a) a deliberate byte string that is NOT UTF-8**: `open F, ">", "caf\xe9"`
  names one byte (e9) in perl and two (c3 a9) in PCL; `system "prog", "\xff"`
  likewise.  THE ROUND TRIP of a legacy Latin-1 name fails: `readdir` / `glob`
  return it exactly, but the returned string then names another file.  Measured:
  `-e`, `open "<"`, `rename` and `unlink` answer "No such file or directory" (loud
  when checked), while `open ">"`, `open ">>"` and `mkdir` SILENTLY create a second,
  UTF-8 name beside it (perl truncates, appends, answers "File exists").  Rename such files to UTF-8 first (`convmv`).
- **(b) decoded text that happens to read as UTF-8 octets**: `use utf8; open F,
  ">", "Ã©"` writes four bytes in perl and two in PCL.

Also: no `Wide character in setenv` warning; a character above 255 in an `%ENV`
KEY or in `$0` reads back as octets from `keys %ENV`, as characters from `$0`
(perl the other way round in both; #8568).

Example: ``use File::Temp (); chdir File::Temp::tempdir(CLEANUP => 1); open my $f, ">", "caf\xe9"; close $f; opendir my $d, "."; print join(" ", map { sprintf "%vd", $_ } grep { !/^\./ } readdir $d), "\n";`` -- first differing line: perl `99.97.102.233`, PCL `99.97.102.195.169`.

<a id="ns-use-version-filetest"></a>
## `use MODULE VERSION -X`: a one-letter file test after the version is a string (s552b, listed; #6661)

`use M 1.2 -w` hands `import` the STRING `-w` (perl: the value of the file
test `-w $_`); `use M 1.2 -f $0` dies `Undefined subroutine &main::f`.  PCL's
PPI branch lexes `-w` after a Number as a minus and a word
(`docs/ppi-upstream-bugs.md` §82).  The same list without a version, and
every `-word` of two or more letters (`use M 1.2 -setup => 1`, #6644), are
right.  Rare.

Example: ``BEGIN { package M; $INC{'M.pm'} = 1; our $VERSION = 2; sub import { shift; print "[", join("|", map { $_ // 'undef' } @_), "]\n" } } $_ = $0; use M 1.2 -w; print "end\n";`` -- first differing line: perl `[undef]`, PCL `[-w]`.

<a id="ns-cfor-cond-my"></a>
## A `my` in the CONDITION of a C-style `for` is one variable for all rounds (s553f, listed)

`for (; my $x = shift @q; ) { push @o, \$x }` keeps a fresh `$x` per round in
perl; PCL's references all see the last value, and `for (; my $v .= nx(); )` adds to
the value of the round before (so it may never end).  The same loop written as
`while (my $x = shift @q)` is right (#6970), and the INIT section's `my` is one
variable in both.  Found by a probe beside #6970; differs on the base too; rare.

Example: ``my @q = (1, 2, 3); my @o; for (; my $x = shift @q; ) { push @o, \$x } print join(",", map { $$_ // 'undef' } @o), "\n";`` -- first differing line: perl `1,2,3`, PCL `undef,undef,undef`.

<a id="ns-env-values-copy"></a>
## The VALUES of `%ENV` in a `foreach` list or `values %ENV` are copies (s553f, listed)

`$_ .= "x" for values %ENV;` and `for (%ENV) { $_ = ... }` change the
environment in perl; in PCL they change a copy.  `$_ .= "x" for @ENV{...}` and
every element spelling write through.  Found by a probe beside #6994; the same
on the base; rare.  Also listed (s553i, a probe beside #6995): a bare
`local @ENV{NEW}` exports `NEW=""` to a child until the scope ends, where perl
exports a localized NEW element only once it is assigned.

Example: ``$ENV{A1} = 'q'; $_ .= "x" for values %ENV; print $ENV{A1}, "\n";`` -- first differing line: perl `qx`, PCL `q`.

<a id="ns-re-functions"></a>
## `re::regname`, `regnames`, `regnames_count`, `regmust`, `optimization` die when called (s555g, listed)

`use re qw(NAMES)` imports every function re.pm exports (#7412).  `is_regexp`
and `regexp_pattern` answer as perl's do.  The other five die when CALLED, in
one line that names the function: `PCL: re::regnames is not implemented at F line N.`
`%+` and `%-` give the named groups `regname` / `regnames` /
`regnames_count` read; `regmust` and `optimization` report what perl's own
regex optimizer found, which PCL's engine does not have.

Example: ``use re "regname"; "ab" =~ /(?<x>a)/; print regname("x"), "\n";`` -- first differing line: perl `a`, PCL `PCL: re::regname is not implemented at x.pl line 1.`.
