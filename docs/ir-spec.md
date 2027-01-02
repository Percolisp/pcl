# PCL IR Manual — semantics of the generated Common Lisp

**What this is.** The normative description of what PCL's output *means*.
Read it to translate that output to another target, to build tooling on it,
or to debug it — you should be able to reimplement the semantics from this
document without reading any Lisp.

| | |
|---|---|
| **Status** | normative.  Where this document and the runtime disagree, [`cl/pcl-runtime.lisp`](../cl/pcl-runtime.lisp) is the reference implementation and *this document has a bug* — please fix it. |
| **Companion** | [`generated-cl-ir-review.md`](generated-cl-ir-review.md) — what the output *looks like*, its friction points and the roadmap.  This manual covers what the constructs *mean*. |
| **Verified against** | every claim verified at cache generation v2-7 (2026-07-06), maintained per-change since; last section-level review at v2-44 (2026-07-20).  Section headings name the defining runtime function, so any claim can be re-checked at the source. |

Sections marked *(normative, sNNN)* were added or revised by a specific
design ruling; `sNNN` names an internal working session.

## Contents

* [0. The one-paragraph model](#0-the-one-paragraph-model) — start here
* [1. Reading the output](#1-reading-the-output) — file shape, naming conventions
* [2. The data model](#2-the-data-model) — [undef](#21-undef) · [scalars and raw slots](#22-scalars-boxes-and-raw-slots) · [tied scalars](#22b-tied-scalars--the-raw-slot-behind-the-magic) · [arrays](#23-arrays) · [hashes](#24-hashes) · [tied arrays and hashes](#24a-tied-arrays-and-hashes--the-empty-shell-and-the-side-table-normative-s501t-task-155) · [references](#25-references) · [blessed objects](#26-blessed-objects-strings-numbers)
* [2b. Declarations, scoping, and the rename families](#2b-declarations-scoping-and-the-rename-families) — [the tension](#2b1-the-fundamental-tension) · [declaration forms](#2b2-the-declaration-forms) · [rename families](#2b3-the-rename-families) · [guard rails](#2b4-the-guard-rails-when-renaming-refuses)
* [3. Coercion](#3-coercion--the-heart-of-perl-semantics) — [numification](#31-to-number-numification) · [stringification](#32-to-string-stringification) · [interpolation extent](#32b-interpolation-extent--which-text-belongs-to-a--reference-inside-a-dq-string-regex-or-heredoc-normative-s426) · [case/quote modifiers read from the source](#32g-the-casequote-modifiers-of-a-dq-string-are-read-from-its-source-normative-s499h-task-2441) · [truthiness](#33-p-true-p-truthiness) · [what ops return](#34-what-ops-return)
* [4. Context (scalar / list / void)](#4-context-scalar--list--void) — [argument context is the callee's signature](#41-a-calls-argument-context-is-a-fact-of-the-callees-signature-normative-s492b-task-2004)
* [5. Calling convention](#5-calling-convention) — [definition](#51-definition) · [arguments](#52-arguments--two-body-shapes) · [return](#53-return) · [comparator frames](#54-comparator-frames--p-sort-cmp)
* [6. Control flow](#6-control-flow) — [conditionals](#61-conditionals) · [loops](#62-loops-and-loop-control) · [exceptions](#63-exceptions-die--eval----) · [goto](#64-goto)
* [7. Packages, variables, and OO](#7-packages-variables-and-oo) — [namespaces and case](#71-namespaces-and-case) · [weak-keyword override](#71a-a-weak-keyword-is-displaced-by-a-sub-the-package-has-at-compile-time-normative-s492c-task-18701992) · [package variables and `local`](#72-package-variables-and-local) · [method dispatch](#73-method-dispatch) · [scheduled blocks](#74-scheduled-blocks) · [bareword filehandles](#75-bareword-filehandle-names-normative-s443f) · [stdio buffering](#76-stdio-buffering-normative-s451) · [I/O layers](#77-io-layers-a-handle-carries-octets-unless-told-otherwise-normative-s470br-task-1115)
* [8. Magic globals](#8-magic-globals)
* [9. The load model and string eval](#9-the-load-model-and-string-eval) — [the eval protocol](#91-the-string-eval-protocol-normative-s295) · [the generation stamp](#92-the-generation-stamp-is-a-promise-normative-s402) · [the cache entry](#92b-a-cached-module-entry-and-what-makes-it-valid-normative-s470bw) · [the drop form](#93-the-drop-form-a-statement-the-compiler-could-not-lower-normative-s435)
* [10. Op inventory — family rules](#10-op-inventory--family-rules) — [`map` copies, `grep`/`sort` alias](#10-map-map-copies-what-its-block-returns-grep-and-sort-alias-normative-s492b-task-2005) · [a named operator's operand extent is its keyword class](#10-class-a-named-operators-operand-extent-is-its-keyword-class-normative-s543ag-tasks-5751-5752-5753) · [a list operator's first operand](#10-listop-a-list-operators-first-operand-the-indirect-object-slot-maps-expr-splits-defaults-the-fat-comma-normative-s543x-tasks-5510-5504-5513-5515) · [the `p-` vocabulary is unreachable from Perl](#10-name-the-p--vocabulary-is-not-reachable-from-a-perl-identifier-normative-s492b-task-2100) · [the global-match advance rule](#10-gmatch-what-a-global-match-attempts-after-a-zero-length-match-normative-s484c-task-1719) · [`\h \H \v \V \R`](#10-esc-h-h-v-v-r-are-character-classes-expanded-before-the-engine-sees-them-normative-s484c-task-1713) · [possessive quantifiers](#10-poss-a-possessive-quantifier-is-perls-own-atomic-group-normative-s499e-task-2380) · [`(*FAIL)` is `(?!)`, other control verbs die](#10-verb-fail-and-f-are--every-other-control-verb-dies-normative-s499k-task-2386) · [counted quantifiers, `{,n}`](#10-count-a-counted-quantifier-is-perl-534s-grammar-0n-is-00n-blanks-allowed-normative-s499h-task-2444) · [Unicode properties from perl's own tables](#10-prop-unicode-properties-are-answered-from-perls-own-tables-an-unknown-one-dies-at-compile-normative-s496a-tasks-2060-2372) · [the regex literal's `:tier`](#10-tier-the-regex-literals-tier--which-engine-a-target-needs-normative-s470bq-task-1211) · [the generated inventory and the `Contract:` tail](#10a-the-inventory-is-generated-and-each-ops-contract-is-a-docstring-tail-normative-s470bm-task-1170) · [the per-program manifest](#10b-the-per-program-manifest--pl2cl---manifest-normative-s470bm-task-1171) · [the stat / filetest family](#10c-the-stat--filetest-family-one-operand-resolution-and-what-_-remembers-normative-s470bs-tasks-1031-1033-1047-1048-1049) · [the shape macros are the IR's assembler](#10d-the-shape-dispatching-macros-are-the-irs-assembler-normative-s525u-r4-of-docsruntime-review-s525md)
* [11. What a translator may ignore](#11-what-a-translator-may-ignore) — [11b. the CL kernel a backend must implement](#11b-the-cl-kernel-a-backend-must-implement-normative-s470bm-task-1172)
* [12. Worked example](#12-worked-example) — [12b. the DATA form (`--emit-sexp`)](#12b-the-data-form--pl2cl---emit-sexp-normative-s470bq-task-1215) · [12c. the FACTS form (`--facts`)](#12c-the-facts-form--pl2cl---facts-normative-s470bq-task-1213)

---

## 0. The one-paragraph model

PCL compiles Perl to a tree of calls into a closed runtime vocabulary
(`p-*`). Perl scalars become mutable cells ("boxes") or, when the compiler
proves it safe, raw numbers/strings. Perl's implicit coercions live inside
the ops (`p-+` numifies, `p-.` stringifies), not in the code shape. Perl's
scalar/list context becomes a dynamically-scoped flag bound at call sites.
Non-local control (`return`, `last`, `die`) becomes tagged non-local exits.
Packages become namespaces loaded strictly in source order. A translator
reimplements the vocabulary and the five protocols below (§2–§8); the tree
itself carries no host-specific semantics beyond them.

## 1. Reading the output

- **Parse with an S-expression reader.** Symbols contain `$ @ % & : + - * /
  . < > = ~ ! # | ^` — never tokenize by regex. Strings are
  double-quoted with `\"` and `\\` as the only escapes. **A literal holding a
  character below 0x20 is not written raw: it goes out as `(p-esc "…")`**
  (task #1212), whose payload spells those characters with the data form's
  escape alphabet (§12b) and which a macro decodes at compile time — so **no
  emitted string literal spans a line**, and a line break in the file is
  always syntax. Or skip the CL syntax entirely: `pl2cl --emit-sexp` prints
  the same tree in the data form of §12b.
- **Comments (`;` to end of line) are non-semantic** — source echoes for
  humans — **with one exception, and a reserved second one.**  The exception
  is the first line, the pipeline marker (below, §9.2): a comment with a fixed
  grammar that tooling reads and that the compiler promises.  The reserved one
  is the **statement source map**, `;; @ FILE:LINE` before a statement's forms
  (task #1035 step 4, DECIDED s469bg, not emitted yet).  The grammar is a
  comment rather than a `(p-line N)` marker form for two measured reasons: a
  marker is a real form the host compiler has to see and delete, and in TAIL
  position it would change a block's value, whereas a comment costs the reader
  0.4 ms on the corpus's largest file even at one marker per LINE (measured
  s469bg) and cannot change what is evaluated.  A consumer may drop every
  comment and still read a correct program; what it must not do is invent
  meaning for a free-text echo, which stays free text.
- **The tree is explicit.** Perl's implicit operands are materialized at
  parse time: `$_` defaults (§8), `@_`/`@ARGV` for bare `shift`/`pop`,
  filetest operands. What you see in the tree is the complete argument
  list — there is **no** runtime-side argument default (bare
  `print;`/`say;`/`printf;` arrive as `(p-print $_)` etc., materialized by
  the codegen like every other `$_`-default form).
- **`(declare …)` forms are host compiler advice** — droppable wholesale.
- **No host-implementation symbols appear in the tree** (normative, and
  cheaply checkable: `./pl2cl FILE | grep -ac 'sb-[a-z]*:'` is **0** over
  the whole corpus, measured s382g). The runtime is free to use SBCL
  internals — it does, extensively — but every such mechanism reaches the
  emitted code wrapped in a `p-*` macro, so a translator reimplements the
  vocabulary of §10 and never an implementation detail.
  **This is an invariant to hold, not just a fact about today**: it would
  be easy to lose. Direction D (task #289) declares each ordinary package
  global as a symbol macro over a directly-addressed global cell, which in
  its natural spelling would put `sb-ext:symbol-global-value` at *every
  global declaration and every `local`* — thousands of sites. It does not,
  because both halves are runtime macros (`p-defcell`, `p-local-cell`) and
  the emitted forms stay `(p-defcell $x (make-p-box nil))` /
  `(p-local-cell $x INIT …)`. A port then owes two macro definitions
  instead of a new convention at every declaration. Any future change that
  needs a host primitive in emitted code should reach for the same shape.
- **Order is the program.** A file is a sequence of top-level forms
  executed in order by `load`. There is no linker step: a name must be
  defined by an earlier form (or a forward declaration) before a later
  form *executes* it. `(eval-when (:compile-toplevel :load-toplevel
  :execute) …)` marks forms that Perl requires visible to `BEGIN` blocks
  earlier in the same file; a translator with no compile/load phase split
  simply executes them in order — but see §9 for `BEGIN` itself.
- **The first line is the pipeline marker** — `;;; pcl: pipeline=v2
  gen=v2-NN` — a comment stamping which pipeline and cache generation
  emitted the file. Non-semantic like all comments, but it is the
  version key tooling should read, and it is a **promise**, not an
  incidental: see §9.2.
- **File layout:** preamble (`in-package`, `@INC` setup) → per-package
  *sections* in source order, each: package preamble → declarations
  (`p-declare-sub`, `defvar`) → definitions → runtime (top-level
  statements). Within the definitions stream, `p-sub` forms and
  scheduled blocks (`p-BEGIN`/`p-END`/…) are **interleaved by source
  position** (s300b, #55): a `BEGIN` form loads after exactly the subs
  defined above it in source and before those below — this ordering is a
  semantic guarantee (compile-time sub-existence introspection relies on
  it), not a formatting choice.  **A sub DEFINITION's position is its
  body's CLOSING brace** (normative, s546a, task #6003; `Parser2::_def_pos`):
  perl installs a sub when its body is compiled, so a `use` / `no` / `BEGIN`
  INSIDE the body runs before the sub exists (a BEGIN there sees `defined
  &f` false) and, here, before the sub's form is READ -- a nested `use M
  qw(plan is)` imports into the package before the body's calls are read,
  so they resolve to the import, not to a same-named symbol `:pcl` exports.
  A bodyless declaration keeps its own position.  A call of such an
  inherited `:pcl` name that no sub answers dies as perl's `Undefined
  subroutine &PKG::NAME called` of the CALLING package (its AUTOLOAD asked
  first; `%p-undefined-sub-handler`), never as a raw Lisp condition.  **The
  same holds for a sub the OLD compiler writes** (an empty, defaulted or
  multi-line signature, `@_` read in a signature sub, every signature under
  `PCL_OPT=none`;
  s546a, #6003): a compile-time form in its body (`use`, `no`, `use lib`,
  `use constant`, `BEGIN`, ...) is hoisted out of the sub's form to just
  ahead of it (`Pl::Parser::_with_bucket`), and the definition joins the
  interleave at its closing brace like any other, never the section head.
  **The ANONYMOUS faces too** (normative, s550b, task #6301): an anon
  sub body, a `(&)` block argument and a map / grep / sort / eval / do
  block that switches package (`exception { package R; use Moo::Role;
  sub m {} }`) lower natively -- the anon sub's lambda binds
  `*pcl-current-package*` per call, a body block is wrapped in
  `(let ((*pcl-current-package* *pcl-current-package*)) ...)` -- so a
  `use` nested there runs at its own source position in the interleave
  (once, never per element / call) and a named sub nested there is
  defined at its closing brace, uncalled.  The old compiler's route ran
  that `use` at the section head (ahead of every BEGIN and `use lib`
  above it) and left the named sub undefined until the anon sub first ran.
  A form that names one of the sub's own lexicals stays in the body and runs
  at each call (listed: `docs/not-supported.md`
  ns-compile-form-names-sub-lexical). A `package` statement mid-file starts a
  new section; a reopened package gets only `(in-package …)` +
  `p-set-current-package`.
- **A `package X;` INSIDE A BLOCK is not expressed by the emitted
  `in-package`** (#239, s378). A block lowers to ONE top-level form, and
  the CL reader interns every symbol of a top-level form before it is
  evaluated, so a nested `(in-package :X)` cannot re-home the symbols
  around it. Perl's switch is nonetheless lexical and covers the rest of
  the block — nested blocks and nested sub bodies included. The compiler
  therefore **spells the region's variables package-qualified at the
  source level** before lowering (`Pl/Parser2.pm`
  `_requalify_block_globals_after_pkg_switch`): `$z` → `$X::z`,
  `@a` → `@X::a`, `$a[0]` → `$X::a[0]`, `$#a` → `$#X::a`, and the same in
  interpolating text. A consumer reading the emitted CL therefore sees
  explicit `X::$z` symbols, never a bare name whose package depends on an
  enclosing `in-package`. Each bare name's home is the BINDER's answer
  (`Pl/Binder.pm` `requalify_home`, perl's pad model; s533b): a lexical
  (`my`/`state`/signature parameter/lexical sub, a string eval's captured
  caller lexical) and the declaring token itself stay as written; an
  in-scope `our` alias takes its DECLARING package; any other name is a
  global of the package POSITIONALLY in force at the use (a nested
  `package Y { … }` inside the region homes to Y); a name perl forces into
  `main::` in every sigil (`$STDOUT`, `@ENV`, …) takes `main::`.  Example:
  `sub f { package Q; for (my $i = 0; $i < 3; $i++) { … } $g = 1 }`
  leaves all three `$i` lexical and writes `$Q::g`.  Already-qualified
  names and the commonest specials (`$_ @_ %_ @ARGV $ARGV %ENV @INC %INC %SIG`)
  are left unrewritten; `$a`/`$b` are requalified like any global (the
  sort lowering binds the pair its comparator reads, #287). Sub definitions, `*glob`
  installs and bareword calls in such a region never had the problem —
  they resolve through the package stack at lowering time.
  **Three more region shapes take the same rewrite (normative, s535a).**
  (1) A block-form `package X { … }` that is not a section of its own — in a
  sub body or any block lowered in place, inside another package block, or a
  string eval's collapsed region — is a region of X (#4421: `sub run {
  package P { $x = 5 } }` writes `$P::x`); a block form at the top level or
  directly in a flattened top-level bare block is its own section and needs
  nothing.  (2) An `our` DECLARATOR whose statement's own lowering does not
  qualify it — a `for our $x` loop head, `local our $x`, an `our` inside an
  expression — is spelled in its declaring package like its uses (#4440,
  #4422: `sub f { package Z; for our $o (7) { … } }` aliases `$Z::o`); a plain
  `our $x …;` statement qualifies itself.  (3) A FILE-level `our` alias read
  in a LATER top-level section of another package is spelled in the
  declaring package (#475: `our $t = "m"; package A; $t .= "A"` appends to
  `$main::t`) — the binder's spans, kind `our`.
  **A one-token Prototype / signature is a use of a name only where one of
  its DEFAULTS reads it (normative, s543m, #5310).**  PPI hands a prototype
  and a same-line signature over as ONE token; every rename pass (the
  requalifier, the span and capture renamers) offers it to its scope
  question only when `Parser2::_proto_defaults_renamed` finds the name in a
  default -- never because the name is a substring of its text (`(bar)`
  names no `$r`; in `($a, $b = $a)` both `$a` are the parameter) -- and a
  name read ONLY in a default is a requalifier candidate (the binder's refs
  at the token, `Binder::use_canons`).  Example: `{ package Q; my $r =
  sub(bar) {}; }` transpiles (was "the binder holds no record of $r in
  `(bar)`"); `eval q{package Q10; use feature 'signatures'; sub n ($x, $y =
  $g) { $x + $y } n(4)}` reads `$Q10::g`.
  **Interpolating text names what `Pl::InterpScan` reads (normative, s548d,
  #6151).**  A region's candidates in a string, a regex or a heredoc are the
  binder's refs at the token (`Binder::use_canons`: the scanner's event canon,
  the code of `@{[ … ]}` included), and the rename of a variable
  writes at the places that same reading gives (`TokenUtils::interp_uses`, the
  names of a literal with their offsets; s557m, #9080 #9085), so what the binder
  calls a use of `$x` is what the rename changes, in text, in a pattern and in
  the code of `@{[ … ]}`, `${\ … }`, a subscript and an s///e replacement
  (`"${\$c}"`, `s/X/keys %h/e`); code nobody can read that spells the name, and a
  use the rename did not reach, DIE at compile time.  An aggregate's rename so
  never reaches a deref's name: `"$$r{k}"`,
  `"$$r[0]"`, `"@$r[0,1]"`, `"@$r{…}"` and `"$#$r"` read the SCALAR `$r`,
  never `%r` / `@r`.  Example: `{ package C; my $s = {k => 1}; print
  "$$s{k}\n" }` prints 1 (it died at compile time, "the binder holds no record
  of %s"), and `{ package C; our %r = (k => 'a'); my $r = {k => 'b'}; print
  "$r{k} $$r{k}" }` prints `a b`.
  **In a region the by-name `our` registry yields to the binder (normative,
  s543m, #5374).**  ExprToCL spells a bare name the Environment registered
  as an `our` of the current package `Pkg::NAME`; where the READER's package
  is not the current one (a region: a block's, an eval text's leading
  `package X;`) only a token the binder resolves to an `our` binding (the
  `our` statement's own declarator, a kept `$a`/`$b`) takes it -- every
  other use of the alias was requalified token by token above, and a lexical
  of that name is the lexical.  Example: `sub run { package Q; our $w = 1;
  my $w = 4; $w + 1 }` returns 5 (was 2), and so does the same text as an
  eval.

## 2. The data model

### 2.1 undef

Perl's `undef` is the singleton `:undef` (the keyword — held in
`*p-undef*`), **not** the host's null. The host null (`nil`) *also*
appears, with a different meaning: an array slot that was never assigned
(a hole), or "absent". `p-exists-array` distinguishes a hole (`nil`) from
a stored `undef`. Rules: `undef` numifies to 0, stringifies to `""`, is
false. A translator needs two distinguishable values here.

### 2.2 Scalars: boxes and raw slots

A Perl scalar is by default a **box** (`p-box`, defined at
`defstruct p-box`): a mutable cell with fields

| field | meaning |
|---|---|
| `value` | the authoritative value |
| `nv`/`nv-ok` | cached numeric view + validity flag |
| `sv`/`sv-ok` | cached string view + validity flag |
| `class` | blessed class name (nil unless blessed) |
| `is-ref` | t when the box was created by the reference operator `\` |

The nv/sv caches are **pure optimization** — every write
(`box-set`) invalidates them; a translator may omit caching entirely.
`class` and `is-ref` are semantic.

**One bit of the numeric cache is semantic: `nv-ok` on a box holding a
STRING is perl's pNOK, "this scalar has been used as a number"** (normative,
s525u, task #1040).  `box-nv` sets it on every numification, a copy carries
it, a store clears it, a dualvar is born with it (§3.2a), and the bitwise mode
decision reads it: `$x = "abc"; $x + 0; $x | "  "` is the NUMERIC op (`0`), as
in perl.  A translator that drops the caches must keep this bit.  A RAW value
(an element, a raw slot, a foreach alias of one) has no such bit, and a
string with no numification history takes the textual `looks-like-number`
guess; `use feature 'bitwise'` is not an emitted fact.  Both are LISTED
not supported since 2026-12-06 (`docs/not-supported.md` ns-number-flag; were
tasks #1040 and #3780; §10 bitwise row).

When the compiler (VarAnnotator) proves a `my` scalar is only ever written
raw-value shapes, it emits a **raw slot** instead: a plain host variable
holding a number or string directly. The shapes tell you which is which:

| kind | declaration | write | read |
|---|---|---|---|
| boxed lexical | `(let (($x (make-p-box nil)))` | `(p-my-= $x V)` | `$x` |
| raw lexical | `(let (($n 10))` | `(setf $n V)` | `$n` |
| package var | `(p-defcell $g (make-p-box nil))` — `defvar` for the exception set (§2b.1) | `(p-scalar-= $g V)` | `$g` |

**A package scalar holds a reference the way a boxed lexical holds it**
(normative, s543z, task #5471): `(p-scalar-= $g (p-backslash %h))` stores the
named aggregate's reference through `box-set`, as `p-my-=` does, never the
reference wrapper box-in-box -- so `ref(\$g)` is REF for `$g = \%h` as for
`my $g = \%h`, through every reader of the REF test (`ref`, the three
`reftype`s, `overload::StrVal`, the `REF(0x...)` stringification).

```perl
no strict; %h = (a => 1); $s = \%h; print ref(\$s);   # REF (was SCALAR)
```

A **coercing compound assignment** on a raw slot (`$n += V` and the whole
`-= *= /= %= **= x= .= <<= >>= &= |= ^= &.= |.= ^.=` family — every op
whose stored value is an operator result, so a raw number/string by
construction) lowers to the boxed macro's **`-raw` twin**:
`(p-incf-raw $n V)`, `(p-.=-raw $s V)`, … — each expands to
`(setf slot NEW)` with the *same* new-value form its boxed macro
(`p-incf`, `p-.=`, …) computes, so the two store disciplines cannot
diverge semantically (task #62; `docs/raw-numeric-verdict.md`).  The
non-coercing `||= &&= //=` store the RHS unchanged (it may be a
reference), so their targets never become raw slots.  A statement-root
`$x++;`/`$x--;` likewise lowers to `(p-incf-raw $x)`/`(p-decf-raw $x)`
when every other write to `$x` is numeric-valued (the A-num rule —
magical string increment is then unreachable); a tail-position postfix
wraps in `prog1` to return the old value.

**Invariant: a raw slot holds a host number or string** — never a box or a
reference — **with one exception, the freeze-licensed slot's runtime
decline described below.** Ops always accept either form (they unbox
internally), so reads look identical.

A raw slot may also be **freeze-licensed** (the B-regime, s303, task #62):
when every USE of the variable is provably numeric (resp. string/boolean)
but a write's value shape is unproven (`my $n = $h{k}`, `$x = $y`, a bare
sub call), the slot stays raw and every native write routes through
`(%pcl-to-number-strict V "$n")` / `(%pcl-to-string-strict V "$n")` — an
eager coercion that applies box-set's aggregate scalar-context collapse
and then freezes the value to a plain host number/string.  (The second
argument names the slot in the IR; the runtime does not read it.)

**The freeze DECLINES when the arriving value carries per-use behavior**
— its class overloads *any* operator, or it is a genuine dualvar.  Then
the coercer stores `(p-box-init V)` instead: a fresh box under box-set's
own assignment rules, i.e. **exactly what the general-form (boxed)
compiler would have stored for that write**.  That is the one exception to
the raw-slot invariant above, and it is what keeps the optimized emission
running identically to `PCL_OPT=none` — a translator therefore has to make
every raw-slot read box-tolerant, which it already is, since all reads go
through ordinary `p-*` ops.  A decline is silent and value-correct, not an
error: the compile-time licence is a textual scan of *this file* for `use
overload`, so an overloaded object arriving from a module, a container, or
a string `eval` is invisible to it, and only the runtime can see it (task
#890).  Semantics and the full licensing/disqualifier tables:
`docs/raw-numeric-verdict.md`.

A freeze-licensed slot whose only writes are plain roots + `.=` and whose
every use is a *transient* stringify/boolean read may further become a
**str-buffer** (S1): the slot holds an adjustable fill-pointer string,
plain writes replace it via `(%pcl-str-buffer V)`, and `.=` appends in
place via `(%pcl-str-append $s V)` — O(1) amortized instead of a fresh
concatenation per append.  `$s = $s . REST` IS that append (perl compiles
both to the same in-place concatenation): on a licensed slot it emits
`(%pcl-str-append $s REST)` too, when REST binds tighter than `.` at depth
0 (`x * / % ** -> =~ !~` only; `$s = $s . $a + 1` is `($s . $a) + 1` and
is not an append) — ONE predicate, `Pl::VarAnnotator::append_rest`, read by
the verdict and the emitter (s494p, task #2098; guard `Pl/t/loop-modifier-01.t`).
The INTERPOLATED spelling `$s = "${s}REST"` is the same append by the same
predicate (s553c, task #6782) when the string's first part is exactly the
scalar `$s` / `${s}` (`Pl::InterpScan`: not `$s[..]`, `$s{..}`, `$s->[..]`)
and something follows it: `(%pcl-str-append $s "ab")` for a literal rest, else
`(%pcl-str-append-interp $s P1 P2 …)`, the other pieces of the
`p-string-concat` it replaces.  Every piece is evaluated before anything is
appended, so a piece that reads `$s` reads the OLD value; a piece whose class
overloads `.` is called with everything before it, as perl's left fold does.
`$s = "$s"` stays a store (a stringification).
**Consumer contract: the buffer object never
crosses the IR boundary.**  Every escape channel — sub return, call
argument, store into a box/container, package var, hash key (the table
retains the key object) — is an opaque/retaining use that disqualifies
the verdict, so host code calling PCL-generated CL only ever receives
ordinary simple strings; and even internally, every standard string
operation respects the fill pointer.
An UNDEF start (`my $s;`, or an initialiser that yields undef) is the
ZERO-CAPACITY buffer (normative, s513c, task #2880): every admitted reader
reads it as perl reads undef (`""`), `length` answers undef for it, and the
first append always leaves capacity behind, so `$s .= ""` is a defined `""`.
The admitted reads are ONE table, `%STRBUF_USE` in `Pl::VarAnnotator`
(`str`, `bool`, `strlen`, and `undef-decl` = the bare declaration itself);
`defined`, `//` and every escape stay outside it.  The one observable
difference from perl is the uninitialized-value warning PCL does not emit
(#221).  Example: `my $s; $s .= "a" for 1..3; print length($s)` lowers to
`(p-let (($s :str-buffer (%pcl-str-buffer (p-undef)))) …)`.
A scalar whose verdict is withheld by its uses and which is appended to inside
a LOOP its declaration is outside of is a BOX, not a raw slot (normative,
s555j, task #8110; `_strbuf_wants_box`): the box's `.=` appends in place, and a
use that keeps the value (`return $s`, `push @o, $s`, `my $t = $s`, a hash key,
an argument, `vec`) reads a snapshot.  A raw slot would copy the string per
append.  Without a loop (`my $s = "a"; $s .= "b"; return $s`) it stays raw.

**A store needs a box** (normative, s555w, task #7070).  `box-set` on a target
that is not one dies, never returns: on a bare scalar -- a constant, `$1`, `$&`,
`$^V`, `${^TAINT}`, which perl holds read-only -- with `Modification of a
read-only value attempted`, on anything else with `PCL: store into a non-box
(KIND)`, a place lowered wrongly.  Every special variable a program may assign
(`$^O`, `$^X`, `$^H`, `${^WARNING_BITS}`, `$[`) is therefore a box.  A list
assignment as the TARGET of a list assignment, `(@a = LIST1) = LIST2`, consumes
one slot per lvalue it yields and stores into those cells.

`box-set` semantics worth knowing: assigning a whole array to a scalar box
stores its element **count** (Perl array-in-scalar-context); assigning a
box created by `\` (is-ref) stores the reference value, not the wrapper.

**A lexical scalar with NO write that is ever DEREFERENCED is a box**
(normative, s497b, task #2341).  Such a slot can hold nothing but undef at
the dereference — a `\$x` would already have boxed it — so it is always a
vivification TARGET, and a raw slot has no place to put the array or hash
the dereference creates.  Its first vivifying dereference writes the new
reference INTO the box:

    my $list; push @$list, $x;     # (p-let (($list :box (make-p-box nil))) (p-push (p-cast-@ $list) $x))

The rule is keyed on ZERO writes of any kind; a written scalar keeps its
verdict (a parameter, `my $r = shift`, stays a raw slot — boxing every
dereferenced root cost an accessor loop +97 %, s473b), so a raw slot that
was WRITTEN undef is still not vivified by a single-level read (#1350's
residue).  VarAnnotator's reason is `deref-of-unwritten` (`PCL_B_DEBUG`).

**A variable DEREFERENCED inside interpolating text is not STRINGIFIED there**
(normative, s543g, task #691).  A quote-like leaf the expression tree does not
parse -- an `s///` pattern and replacement, a `split` / `m//` pattern, a
heredoc -- is read for its variable uses by the ONE scanner
(`Pl::InterpScan::scan_one`): a reference of form `deref` (`$$r`, `@$ar`) is an
opaque use of its base, one of form `expr` (`${ EXPR }`, `@{ EXPR }`) an opaque
use of every scalar its code names; only a plain `$x` is the `str` use that
licenses the B-str freeze.  Example: `my $r = \"Z"; $x =~ s/A/${$r}/;` keeps
`$r`'s reference (perl: mZn; the freeze stored "SCALAR(0x…)" and the
replacement read it back empty).

### 2.2b Tied scalars — the raw slot behind the magic

`tie $x, 'Class'` replaces the box's `value` with a **`p-tie-proxy`**
holding the tie object and the box's previous value.  Every read
chokepoint (`unbox`, `box-nv`, `box-sv`, the invocant resolution in
`p-method-call`) dispatches to `FETCH`; every write chokepoint
(`box-set`, `p-scalar-=`) dispatches to `STORE`.

The proxy's `saved-value` is not merely a restore-on-untie snapshot — it
**is the SV's raw slot**, and the following rules make it behave like
perl's (mg.c).  A port that models tie must reproduce all four:

1. **A write hits the raw slot first, then calls `STORE`** (perl's
   `sv_setsv` + `mg_set` order), so `untie` after `$tied = "A"` leaves
   `"A"` behind.
2. **`FETCH`'s result is written back to the raw slot** (`magic_methpack`
   ends in `sv_setsv(sv, result)`), so `untie` after a read leaves the
   fetched value.
3. **While a handler for a cell is on the stack, that cell's magic is
   OFF** (`save_magic`/`restore_magic`): reads and writes of the tied
   variable *inside its own* `FETCH`/`STORE` hit the raw slot instead of
   re-entering the handler.  This is not an optimization — Math::BigInt's
   `sub STORE { $rnd_mode = (ref $_[0])->round_mode($_[1]) }` assigns to
   the very variable it proxies, and without suppression it recurses
   until the stack dies (task #224).  Suppression is **per cell** (a
   second tied variable still dispatches from inside), ends with the
   handler including on a non-local exit, and does **not** hide the tie
   from `tied()`, which still reports the object.
4. **Re-tying replaces the magic, it does not stack**: a second `tie` on
   an already-tied cell carries the existing raw slot forward rather than
   saving the old proxy as the new "value".

PCL implements 1–4 by swapping the raw value into the box for the
duration of the handler call (`%with-tie-magic-off`), so no read/write
site needs a special case; only `tied`/`untie` consult the suppression
list.

**5. AN OPERATOR READS ITS OPERAND ONCE** (task #1813).  The FETCH count
is observable — a `FETCH` may count, log, or advance an iterator — and
perl calls it exactly once per operator.  An operator that INSPECTS its
operand (to choose a string arm over a numeric one, or to find the old
value of a postfix `++`) and then COERCES *the same place* again is
reading it twice.  Every such site coerces the value the inspection
already produced; `%p-read-operand` is the one reading of the exception,
which is that a box carrying a **bless class**, the **is-ref** flag or a
**cached numeric half** must still be coerced as the box — the `""`/`0+`
handlers, a reference's address and a dualvar's numeric side all live on
the container, not in the value.

```perl
sub FETCH { $count++; ... }
tie my $v, 'Counter';
my $x = -$v;        # $count == 1, not 2
my $y = $v & 1;     # $count == 1
my $z = $v++;       # $count == 1 (one FETCH, one STORE)
```

**6. A TIED ELEMENT IS A TIED BOX IN THE CONTAINER'S SLOT** (task #1950).
`tie $h{k}` / `tie $a[i]` / `tie $r->{k}` / `tie $r->[i]` tie the ELEMENT,
not a copy of its value, so the argument of `tie`, `tied` and `untie` is the
element's **box** (§2.3's promotion event, the same one `\$h{k}` fires) and
never the value the element currently holds.  Reading such an element is
therefore a FETCH and writing it a STORE, exactly as for a named scalar: an
element read that hands back the raw proxy is a representation leak, and an
element read that skips the proxy is a missing FETCH the program can count.
Only a whole ARRAY or HASH tie (`tie @a` / `tie %h`) is unimplemented —
`docs/not-supported.md`, task #155.

```perl
tie $h{k}, 'Counter';      # the BOX in %h's "k" slot carries the proxy
my $x = $h{k};             # one FETCH
$h{k} = 5;                 # one STORE
print defined tied $h{k};  # the tie object, not undef
```

**7. STORE RECEIVES THE VALUE, A REFERENCE AS A REFERENCE; INTROSPECTION
FETCHES ONCE** (task #3672, s523b).  Assigning to a tied scalar calls STORE
with the value being stored: a plain atom as itself, and a reference as a
scalar holding that reference -- never the bare referent.  `ref`, `reftype`,
`refaddr` and `blessed` of a tied scalar run FETCH exactly once and answer for
the fetched value (`%p-fetch-once`).

```perl
tie my $v, 'H';           # H stores into $_[0]{v}
$v = [1];                 # STORE gets an ARRAY ref
print ref $v;             # ARRAY
print reftype $v;         # one FETCH
```

**8. A COPY OF A TIED SCALAR INTO AN AGGREGATE IS ITS VALUE, FETCHED ONCE**
(normative, s536a, tasks #1814 / #2601).  `[$t]`, `@a = ($t)`, `push` /
`unshift` / `splice` store what ONE FETCH returned; the element is not tied and
does not alias `$t` (the array construction arm `%p-array-store-scalar` reads a
tie proxy as the list assignment does, `(unbox (%p-tie-fetch ...))`).  An
operator that walks its arguments to classify them (flatten marker, raw
vector, raw hash) PEEKS at a box's value slot and never unboxes it, so the
store's read is the only one — `push @a, $t, 5` is one FETCH (s537a, #4664).

```perl
tie my $t, 'T'; $t = "one";
my @a = ($t); $t = "two";    # one FETCH; $a[0] is "one", not tied
$a[0] = "Z";                 # no STORE into $t
```

### 2.3 Arrays

A Perl array is an **adjustable vector with a fill pointer** (growable,
ordered, integer-indexed).

**An index whose slot array would wrap `size_t` is REFUSED, trappably, as
perl's `av_extend` does** (s538a): extending to an index of 2^61 or more dies
`Out of memory during array extend`, to 2^61-1 dies `panic: memory wrap`; a
smaller absurd index is an allocation failure in perl and in SBCL alike (both
fatal).  Every extending spelling (`$#a = N`, an element store, a `\$#a`
write) asks the one check in `%p-extend-to`.  Example: `my @a; eval
q($#a>>=1)` -- the shift reads a UV, so `$#a` would be 2^63-1 -- leaves
`$@` = `Out of memory during array extend at (eval 1) line 1.`

**Element storage: RAW by default, promoted to a box at an alias event**
(s457ai, `docs/boxed-aggregates-design-s455.md`).  A slot holds one of three
things:

| slot content | meaning |
|---|---|
| `nil` | a HOLE — deleted, or never assigned.  **`nil` is the existence test**; a box has nothing to do with whether an element exists. |
| a raw value (a number, or a string with no cached numeric half) | a live element nobody has taken an alias to |
| a `p-box` | a live element that carries IDENTITY — someone may write through it or observe writes to it |

The whole model rests on ONE **write rule**, obeyed by every store:

> *a slot that holds a BOX is written THROUGH it (`box-set`), never replaced;
> a slot that holds a raw value or a hole takes the new value raw when the
> value is raw-storable, and otherwise gets a fresh box.*

"Raw-storable" (`%p-storable-raw`) is a plain number, or a plain string with
no cached numeric half.  Everything else carries identity on the CONTAINER
rather than in the value — a bless class, the `is-ref` flag (`\$x`, `\*foo`),
a dualvar's two halves, a magic cell, a tie proxy, a box-in-box scalar ref —
and therefore keeps its box.  **The box a NEW slot gets for a SCALAR-REFERENCE
value is a CELL holding that value, never the value's own box** (normative,
s544b, tasks #5830 #5831): the is-ref box `\$x` makes is a reference VALUE that
a reader keeps as it is (`my $r = $a[0]` stores it box-in-box), so a slot that
WAS that box was shared by every copy taken out, and the next store into the
slot wrote through into them.  Every construction arm -- list assignment,
`push` / `unshift` / `splice`, a `map` result, `\(LIST)`, the hash's `%h = (...)`
/ `{...}` -- makes the cell the way an element store or `my $x = \$y` does
(`%p-ref-value-cell`: a fresh box written by `box-set`, the class carried on
the cell, where a compound operator's overload test looks).  Example: `my @q =
(\$x); my $r = $q[0]; $q[0] = undef; print $$r` prints `$x`'s value.  This is the same split the reading side already
makes, which is why **no read path changes**: `p-aref` (read) unboxes scalar
elements and returns reference elements still boxed (`p-aref-unbox-elem`), and
a raw slot passes through it unchanged.

**Promotion** (`%p-elem-cell`) turns a raw slot into a box IN PLACE at the
moment something needs the element's identity — an alias event.  The complete
list of alias events: `@_` aliasing of one element (`f($a[0])`) or of every
element (`f(@a)`), a `foreach`/`map`/`grep` loop variable, `\$a[0]`, `local
$a[0]`, `values`, a slice, `%h` or a hash-assignment result in list context.
Promotion is **monotone** — nothing ever demotes a slot — which is what keeps
an alias taken at any time live for as long as the element exists.  Copying a
container (`@b = @a`, `push`, `sort`, list assignment) reads VALUES and never
shares slots, so a copy breaks aliasing, exactly as in perl.

A port may store elements however it likes, but it must be able to answer
"give me a stable cell for element *i*" and it must not treat "has a cell" as
"exists".  `pcl:*p-raw-elems*` (the `PCL_RAW_ELEMS` environment variable) turns
raw storage off and restores an all-boxed world; both settings are correct and
may be mixed over one container, because a boxed slot is always legal.

**A subscript before the start of the array is an ERROR for every writer**
(normative, s555w, tasks #7817 #1306): `$a[-N-1] = X`, `local $a[-N-1]` with
or without a value, `\$a[-N-1]`, `push @{$a[-N-1]}`, a foreach / slice / map
alias of it and an ARGUMENT the callee writes die `Modification of
non-creatable array value attempted, subscript -N-1` and change nothing --
one answerer, `%p-writable-array-index`.  An argument that is only read is
undef: the die is at the first write (`%p-defelem-vivify`).

Negative indices count from the end. Reading past the end yields `undef`
without growing; **writing** past the end extends the vector, filling the gap
with holes.  Growing an array by **assigning to `$#a`** (`p-set-array-length`,
incl. the `$#a++` idiom) likewise fills the new slots with holes (`nil`),
never with fresh boxes — `exists $a[$i]` on the new slots must stay false
(s295; a port that models holes as "slot absent" gets this for free). An array
in numeric/scalar position coerces to its length.

**Read-only arrays (s337, task #159; storage corrected s473d, task #1248(c)):**
the ONE case where the storage has no fill pointer.  `Internals::SvREADONLY(@a,
1)` replaces the variable's storage with an **adjustable vector that has no
fill pointer** — same element boxes — because perl's read-only AV is precisely
a *fixed-size* array whose elements remain writable.

Two properties of the storage answer two different questions, and a port must
keep them apart:

| question | property | asked by |
|---|---|---|
| is this value an array variable's storage (rather than a string, a hash, a reference, or a list temporary)? | it is a non-string vector **that is adjustable** | every scalar-context collapse: `scalar(@a)`, `0+@a`, `my $n = @a`, `scalar(@$r)`, `@a x 3`, list-repeat flattening |
| … and is it WRITABLE? | it **has a fill pointer** (`%p-array-readonly-p` is the negation) | every size-changing entry point |

The read-only storage was a plain *simple* vector until s473d, which answered
NO to both, so a read-only array stopped being recognised as an array at all
and `scalar(@a)` yielded the vector itself.  A port that folds the two
questions into one representation test will reproduce that bug.

Every size-changing entry point (push/unshift/pop/shift/splice/delete,
whole-array assignment, `undef @a`, the out-of-bounds extend inside element
writes, and growth via `$#a`) checks the fill pointer and raises perl's
`Modification of a read-only value attempted`.  A port that has no equivalent
of "fixed-size vector" needs an explicit per-array flag consulted at those same
points; nothing else in this spec changes.

**The storage WINDOW (normative, s494p, task #2098).**  An array's elements
live in a data vector, and the array names a WINDOW of it: `shift`,
`splice(@a, 0, K)` with no replacement list, and `unshift` into room in
front move the window's START instead of moving the elements, so each is
amortized O(1) per element (perl keeps the same kind of offset; a drain of
200k elements was 166 s when shift copied every element down).  What a
consumer of the runtime may and may not assume:

* the array OBJECT never changes identity — every holder of the array (a
  reference, an `@_` alias, an `each` iterator) sees the shift;
* element *i* is element *i* of the array (`aref`, `length`, every
  sequence function), **never** slot *i* of its data vector: a shifted array
  is DISPLACED into its data vector, and the one accessor that hands out
  the data vector, `%p-vec-data`, answers NIL for it (its contract: NIL =
  "use the ordinary path", same answer) — a fast path that indexed the data
  vector directly would read from the wrong origin;
* growth (`push` past capacity, `adjust-array`) and a drain to empty put the
  window back at slot 0, and the fast paths return;
* an array of at most 16 elements that is not already displaced shifts and
  unshifts by COPYING through its data vector instead, so a short `@_`
  stays undisplaced (`my $self = shift; my %o = @_` keeps the bulk copy).
Example: `my @q = (1 .. 40); my $r = \@q; shift @q; shift @q;` leaves
`$r->[0] == 3` and `@$r == 38`, with `@q` displaced by 2 into the same data
vector.  The window is set with SBCL's `set-array-header`; a runtime that
finds it misbehaving at load (a self-test) falls back to the copying arm
and says so once on stderr — the answers are identical, only the
complexity class differs.  Guard: `Pl/t/array-window-01.t` (semantic rows vs
perl + one 4N/N ratio row per operation).

**Hole aliasing (defelem, s316e):** when a hole slot is *aliased* — by a
foreach/grep/map `$_` binding or by spreading the array into `@_` — the
alias is a **deferred-element box** (`%p-defelem-box`): a box whose value
is a `p-magic-cell` of `:kind :defelem`, getter → `undef`, setter →
de-magic the box, store it into the source slot, re-dispatch through
`box-set`.  Reads never vivify; the first write through the alias does,
exactly perl's defelem magic.  Consequences for a port: array slots
themselves never hold a still-magic defelem (the setter de-magics before
storing), but *flattened views* (`@_`, a foreach binding) can —
`p-exists-array` and `p-aref-unbox-elem` treat that state as a hole.  A
bare lexical `@array` as the sole foreach list is iterated **live** (no
copy): `push` during the loop extends the iteration, like perl.

### 2.3a Array facts — what the compiler proves about a `my @a`

Two compile-time facts per `my @name` declared in a region (task #1140,
`Pl/VarAnnotator.pm`; a translator needs them only to understand why two
different forms appear for the same source, and both forms mean the same
thing).  They are **not** part of the data model — they are the licence for
the two fast forms below.

- **`escapes`** — the container, or any of its elements, is reachable under
  some name other than this lexical: a reference is taken (`\@a`,
  `\$a[i]`), the array is passed WHOLE to a call or a method or a code ref,
  a nested sub (anonymous **or** named) in the region mentions it, it is
  `tie`d, it is blessed through a reference, a string `eval` sits in the
  region, the name is declared more than once, it is the list of a `foreach`
  whose loop variable is not itself proven read-only, or it appears in any
  position the analysis has not classified.  The default for an unclassified
  position is **escape**, so an unforeseen spelling costs an optimization and
  never a value.  A **symbolic** reference is deliberately not a channel:
  `no strict 'refs'; push @{"a"}, 5` reaches `@main::a`, never a lexical
  (probed) — the only way a symbolic name reaches one is a glob assignment
  `*a = \@a`, which takes a reference and is already an escape.
- **`written_in(R)`** — the array is directly written inside the PPI region
  `R` (the body block of a `for`/`foreach`): whole assignment,
  `push`/`pop`/`shift`/`unshift`/`splice`, element or slice assignment
  (compound and `++`/`--` included), `chomp @a`, `undef @a`, `$#a =`, an
  `s///` on an element.

What they license: `(%p-push1 @a X)` in place of `(p-push @a X)` — §7's
op table — and the exactness of `p-foreach-raw` (§6.2).  The builtins that
**do not** escape an array argument are a short list *by measurement*:
`print`/`say`/`printf`/`sprintf`/`join`/`scalar`/`defined`/`warn`/`die`,
plus `push`/`unshift`'s non-target arguments.  `reverse @a`, `sort @a` with
no block, `values @a`, `map` and `grep` all hand the caller ALIASES of the
elements — `$_++ for reverse @a` increments `@a` (probed, perl 5.40.3) — so
they escape.  `return @a` and a sub's tail value do **not**: the call
boundary copies.

### 2.4 Hashes

A Perl hash is a string-keyed equality hash table. **All keys are
stringified on the way in** (`(to-string key)`). A hash in numeric position
coerces to its key count.  `%ENV` is special-cased: the table holds a marker
and reads/writes go to the process environment.

**A BOX holding a hash table is a hash REFERENCE, and `scalar()` never
dereferences** (the same rule §2.3 states for arrays, and the same test —
array and hash references do NOT set the box's `is-ref` flag, because a box
wrapping a vector or a hash table is unambiguously a ref).  So `scalar(%h)`
and `scalar(%ENV)` are key counts while `scalar($href)`, `scalar({…})` and
`scalar($blessed_object)` are the reference itself, and a port must answer the
count only for the BARE table: returning the raw table for a boxed one drops
the reference silently — `ref()` still reads a raw table as `HASH`, so the
divergence shows up only in stringification (an overload handler is never
found) and in assignment, where the key count lands in the scalar (#1525).

**Values follow §2.3's element model exactly** — RAW by default, promoted to a
box in place (`%p-hash-elem-cell`) at an alias event, the same write rule, the
same monotone promotion.  The array's `nil` hole has no hash counterpart: an
absent KEY is the hash's hole, and its lazy alias is `%p-hash-defelem-box`,
whose reads look the key up live (staying non-`exists`) and whose first write
creates it.  `p-gethash` unboxes scalars and preserves reference boxes, exactly
like `p-aref`, so a raw value passes through unchanged.  KEYS are always copies
— perl's hash keys are read-only — so only the VALUE half of `values %h`,
`%h` in list context, `@h{…}`, `%h{…}` and a hash-assignment's list-context
result is an alias.

**BLESSING DOES NOT CHANGE ELEMENT ALIASING** (normative, s458ak, task #841).
A blessed container is an ordinary container with a stash attached, and its
ELEMENTS are ordinary lvalues: `w(@$obj{"k"})` and
`for my $v (@$obj{'a','b'}) { $v .= "!" }` write through, exactly as they do
for `{k=>…}`.  PCL records a hash's class in the reserved key `:__class__`,
which is a CL keyword — no Perl-level key can name it, because every key
arrives through `to-string` — so the class needs no guard at the aliasing
sites and must not get one.  (A blessed ARRAY carries its class on the
enclosing box rather than in the vector, so the array side never had the
question.)  A port that keeps the class inside the container must make the
same argument about its own class slot before aliasing elements.

### 2.4a Tied arrays and hashes — the empty shell and the side table (normative, s501t, task #155)

`tie @a, 'Class', …` / `tie %h, …` hand `p-tie` the CONTAINER itself, and the
container stays **the same object, EMPTIED**: its contents move into the tie
record (perl hides them while tied and `untie` restores them) and the tie
lives in a runtime side table — a weak `EQ` table container → record {object,
kind, saved contents, `each` iterator} — guarded by a global count of live
ties.  A port must keep both properties:

1. **Identity**: every alias of the container (`\@a` taken before the tie,
   `tie @$r`, `@_`, a symbolic or glob name) sees the tie, because nothing was
   rebound.
2. **Every container operation asks "is this tied?" before it trusts the
   storage**, and a tied container is answered by the METHOD perl calls:
   an element read that MISSES (always, on an empty shell) is `FETCH`; an
   element store is `STORE` (a raw aggregate value is first its count — a
   scalar assignment); size is `FETCHSIZE` / `STORESIZE`; `exists` / `delete`
   are `EXISTS` / `DELETE`; `push` / `pop` / `shift` / `unshift` / `splice`
   are the same-named methods; a whole-container assignment is `CLEAR`
   (`+ EXTEND(n)` for an array when `n > 0`) and a `STORE` per element — and
   it clears the hidden contents too; `keys` / `each` walk `FIRSTKEY` /
   `NEXTKEY`; `scalar(%h)` is `SCALAR`, or when the class has none, "an
   `each` is in progress, or `FIRSTKEY` finds a key" — and a tied hash in
   BOOLEAN context is the truth of that same answer.  A negative subscript is
   rebased on `FETCHSIZE` unless the class's `$NEGATIVE_INDICES` is true.  An
   operation with no tied form DIES naming itself; it never reads the empty
   shell as "no elements".  An operation only one KIND has (a hash
   element store, `exists`, `delete` through `$r->{k}`; the array twins)
   never consults a tie of the OTHER kind: `$tied_array_ref->{k}` stays
   perl's "Not a HASH reference".

An element handed out as an lvalue (foreach alias, `\$h{k}`, `@_`, `values`,
an element proxy's `++`) is a **fresh box holding a `:tielem` magic cell**:
getter `FETCH(key)` (kept until the next write, so one operator reading its
operand twice FETCHes once), setter `STORE(key, v)`.  When the FETCHed value
is a REFERENCE, the proxy IS that reference to every consumer of one: a
nested subscript (`$h{a}{b}`, `$a[0][1]`, also in argument and lvalue
position) goes on into the referenced container, `ref()` and a method
invocant read its class, and the proxy box carries the referent's blessing
until the next STORE.  A COPY of the proxy (`my $d = $_[0]`, `my ($d) = @_`,
`shift`, a list copy `my @c = @tied`, `reftype` / `refaddr`'s one FETCH) is
a copy of the VALUE FETCHed -- the reference itself, never a reference to it:
`reftype` of a tied element holding a blessed hash is `HASH` (#3852).
A LIST-context use reads
the container's **view**: its element proxies in index order, or for a hash
its keys (all `FIRSTKEY`/`NEXTKEY` first) each followed by its value proxy.
`tie` / `tied` / `untie` on a scalar dereference `${EXPR}` take the scalar's
BOX (`p-cast-$-box`): a symbolic name gives the vivified package scalar, a
hard reference its REFERENT box (`tied $x` sees `tie $$rx`), and an undef
operand is vivified into a SCALAR reference first.
`DESTROY` is never called.  The census of sites and perl's method-call table
are [`docs/tie-aggregates.md`](tie-aggregates.md).

Example — `my %h; tie %h, 'Tie::StdHash'; $h{a}++` calls `FETCH(a)` then
`STORE(a, 1)`, exactly perl's two calls; `%h` stays an empty hash-table
throughout.

### 2.4b Tied filehandles — the IO stream is the key (normative, s514d, task #2590)

`tie *FH, 'Class', …` (and `tie *STDOUT`, `tie *$fh`) calls
`Class->TIEHANDLE(…)` and, when it returns an OBJECT, records the tie in a
weak `EQ` side table keyed by the **stream the glob's IO slot holds**; a glob
with no IO gets a placeholder stream that is registered as its IO for the
life of the tie.  Every I/O builtin asks at its entry, behind one fixnum count
of tied handles (zero in a program that never ties one): a tied handle's
builtin is a method call — `print`/`say` → `PRINT(LIST)` (say with `$\`
localized to `"\n"`), `printf` → `PRINTF(FMT, LIST)`, readline → `READLINE`
in the caller's context, `read`/`sysread` → `READ(BUF, LEN[, OFF])` with
`$_[1]` aliasing the caller's buffer, `syswrite` → `WRITE(BUF, LEN[, OFF])`,
`getc` `eof` `close` `binmode` `fileno` `seek` `tell` `open` → `GETC`
`EOF(n)` `CLOSE` `BINMODE` `FILENO` `SEEK` `TELL` `OPEN`, where EOF's `n` is
1 for `eof(FH)`, 0 for a bare `eof`, 2 for `eof()`.  The builtin answers the
method's value.  A port must keep the key: any spelling that reaches the same
IO (`\*FH`, `*ALIAS = *FH`, `select(FH)`) reaches the same tie.  An fdopen (`>&=FH`) or a dup (`>&FH`) of a handle is a DISTINCT IO (s515a, #3185): it
shares the descriptor (and, for `>&=`, the buffer) but never the key -- a tie
on `*STDOUT` is not a tie on `open $self, ">&=STDOUT"`, and closing the
fdopen closes only itself (PCL: a synonym stream over the source, `%p-fdopen-alias`).  `DESTROY` is
never called.  The method table is [`docs/tie-aggregates.md`](tie-aggregates.md) §7.

**A bare `local *STDIN` / `*STDOUT` / `*STDERR` gives the scope a handle with
NO IO** (normative, s518d #3203): in the scope a print to it is perl's print
on an unopened handle (false, nothing written), `tied` is false, a tie made
there is dropped at the scope's end, and an outer tie is not reached (an
`open` there does not call its `OPEN`); the scope's end restores the IO the
glob held -- its streams, its tie and its descriptor.  `warn`/`die` still
reach the real stderr.  PCL keys a standard handle on its descriptor
(`%p-std-local-enter` / `-leave`): an `open` in the scope moves onto
descriptor 0/1/2 and the end `dup2`s the saved descriptor back, so a
`fileno` inside the scope reads 1 where perl's fresh open reads 3.

Example — `{ local *STDOUT; open STDOUT, ">", $f; print "in" } print "out"`
writes `in` to `$f` and `out` to the original stdout.

Example — `tie *FH, 'T'; print FH "a", "b"` calls `T::PRINT($obj, "a", "b")`
and nothing is written anywhere else.

### 2.4c A large constant literal is DATA -- `p-const-tree` (normative, s550c, task #6154 face 1)

An aggregate INITIALISER whose value is a constant literal tree -- strings,
numbers, `undef`, nested `[...]` / `{...}` of the same -- and whose printed
constant text weighs at least `$Pl::ExprToCL::CONST_TREE_MIN_CHARS` (16,000)
is emitted as

```lisp
(p-const-tree (quote SPEC))
```

where SPEC is the tree as data: a string or a number stands for itself,
`(:vec A ...)` is the flat item vector a list assignment takes (what
`(vector ...)` built), `(:aref A ...)` an array reference
(`(make-p-box (p-array-init ...))`), `(:href K V ...)` a hash reference,
`(:esc "...")` a string with backslash escapes (`p-esc`) and `(:undef)`.
`p-const-tree` builds the tree FRESH at every evaluation, exactly as the code
it replaces did: `my %h = (...)` run twice makes two hashes, and storing into
`$h{k}[0]` changes no later evaluation's copy.  ONE mechanism covers every
spelling that lowers through the aggregate-assignment path or the array /
hash initialiser: `my %h = (...)`, `my @a = (...)`, `our`, a plain
assignment, `use constant NAME => {...} / [...]`, `return {...}`.  Not taken:
a `foreach` list (its read-only literals already take
`%p-ro-literal-list-form`) and call arguments.

**The gate measures code.**  The run-form gate
(`Pl::Parser2::_gate_oversized_run_form`, `docs/not-supported.md` `ns-form-above-64k`) and the inlining cap subtract the
whitespace-collapsed text of every `(quote X)` (`Pl::CLForm::quoted_weight`),
and the gate alone also the text of every string literal beyond its quotes
(`Pl::CLForm::string_weight`): the SBCL compiler dumps a constant without
compiling it, so neither costs it anything -- and a file name printed into
each anonymous sub's `(p-file "...")` had made the refusal of
Text-Template-Compact depend on its install directory (63,310 chars from one,
69,993 from a deeper one).

Example -- a 30,000-pair `my %tld = (...)` loads in 0.04 s (it was 50 s of
SBCL compile as one form, and refused above the cap).


### 2.5 References

**`\` applied to a LIST is a LIST of references, one per element** (normative,
task #892). The distributing forms are `(p-refgen-list X)` — one ref per
element of the list value `X`, each aliasing the container's slot — and, for a
multi-term `\( … )`, a `(vector …)` of per-term refs with the spreading terms
looped in. What SPREADS is decided by the term, not by whether parens were
written: **a SLICE** (`\@A[0,1]`, `\@h{…}`, and the kv spellings `\%h{…}` /
`\%a[…]`) and **the range operator** (`\(1..3)`). What does NOT spread is an
array or hash VARIABLE: perl's special case spreads `\(@foo)` only when the
parenthesized list is exactly that one aggregate, so `\@A` and `\(@A,$x)` are
one ARRAY ref (plus, there, one scalar ref) — `Pl::ExprToCL::_is_refgen_spread_node`
is the single predicate for the first question and `_is_list_node_for_refgen`
for the second. In explicit scalar/void context a distributing form is the
comma operator: `my $s = \@A[0,1]` is `\$A[1]`.

**`\${EXPR}` is `(p-backslash-cast-$ EXPR [SITE])` — a reference to the PLACE
the deref names** (normative, s495f, task #2008): for a SYMBOLIC name, the
package CELL itself (vivified), so `\${"P::x"} == \$P::x` and a write through
it lands in `$P::x` -- perl's Exporter builds every scalar export as
`*{"caller::x"} = \${"P::x"}`, and a reference to a COPY made an imported
scalar a second variable; for a HARD scalar ref, its referent (`\${$r} == $r`).
Names with no ordinary cell (the read-only capture family, the computed
`$&`-family) keep `(p-backslash (p-cast-$ EXPR SITE))`, the reference to the
VALUE.  Every rvalue `${EXPR}` stays `(p-cast-$ …)`; only the backslash site
changes.

**`\($h{k} = V)` is a reference to the ELEMENT** (#3263, s517a): perl's
assignment returns its left side as an lvalue.  For an element place
(`p-gethash` / `p-gethash-deref` / `p-aref` / `p-aref-deref`) whose arguments
are all atoms, the emitter writes `(progn (setf PLACE V) (p-backslash
PLACE-box))` with the same `-box` twin `\$h{k}` uses; a non-atom key keeps the
reference to the value (it would be evaluated twice).  Example: `my $v =
\($h{a} = "x"); $$v .= "y"` leaves `$h{a}` = `xy`.

**An assignment to an ELEMENT is that element's LVALUE** (normative, s532c,
task #4303): as the target of `=~ s///` / `tr///` and of a compound
assignment (`OP=`), `($h{k} = V)` / `($a[i] = V)` -- parenthesised or not,
any assignment operator -- is generated in lvalue context, so its place is
the element's BOX and the edit lands in the element, as `chomp($h{k} = <FH>)`
already did.  Example: `($h{a} = "x") .= "y"` leaves `$h{a}` = `xy`, and
`($b->{$1} = $2) =~ s/^ +//` strips the stored value (YAML::Tiny's TestML).

`(p-backslash X)` — Perl `\X` — returns a **box with `is-ref` = t** whose
`value` is:
- for a scalar: the scalar's *box* (so writes through `$$r` hit the
  original — a box-in-box);
- for an array/hash/glob: the underlying vector/table/glob itself;
- for a raw value (`\42`) **and for a raw CODE value** (`\ sub {…}`,
  `\ \&f`): a fresh box wrapping it (so `$$r += 1` works, and so a reference
  TO a code ref is one level deeper than the code ref — normative, s483a /
  #1592).  A code ref itself is *not* made here: `\&NAME` is
  `p-backslash-sub` (the function) and `\&$cr` is `p-backslash-sub-ref`'s
  direct branch (that same function).  **`\&$x`, `defined &$x` and `exists
  &$x` of a NON-CODE operand** (normative, s550b, task #6302): an object
  whose class overloads `&{}` stands for what the handler returns (a chain
  is followed; a non-reference answer dies `Overloaded dereference did not
  return a reference`); any other reference dies `Not a subroutine
  reference`; a string is the late-bound sub of that name (#517) and undef
  the code ref of main:: (perl's own oddity).  ONE reading for every `&{}`
  site (`%p-code-overload-target`, which `&$x(...)` / `$x->(...)` use too).  Before #1592 `\` on a code value was
  idempotent, which made `ref(\\&f)` answer `CODE` where perl says `REF` and
  left `${$refref}` indistinguishable from the fatal `${$coderef}`.

Dereference ops unwrap one level. Reference identity = identity of the
referenced structure. Stringification of a reference yields
`"HASH(0x…)"`-style text; numification yields the object address.
**ONE address per referent, read three ways** (normative, s508a, task #2682):
`0+$ref`, the hex in `"$ref"` and `refaddr($ref)` are the same number —
`%p-ref-address` is the one reading for the number and for `builtin::refaddr`
(which `Scalar::Util::refaddr` calls, and which never runs a `0+` overload).
A FILEHANDLE (a lexical handle's stream or socket) is a GLOB ref and numifies
to its address, so two handles compare `!=`.  A TYPEGLOB's address is the
GLOB's (package + name), not the label object's: `\*STDIN == \*STDIN`.

**WHAT SPREADS IN A LIST IS DECIDED ON THE ITEM AS IT ARRIVES, NEVER ON
`(unbox item)` (normative, s492a, task #1991).**  A list operator flattens
`@array` and `%hash` and leaves every other value alone — and a REFERENCE to
an array or hash is one of the values it must leave alone.  The two arrive
differently and that difference IS the answer: an array being flattened is a
**raw** non-string vector (an array's live storage, what `@a`, `@$r`, `keys`,
a sub's list return and the emitter's own `(vector …)` all hand over), while
`(p-backslash @a)`, `[…]` and any container slot holding an array ref hand
over a vector **inside a p-box**.  A collector that unboxes first spreads the
referent, which is a silent wrong — `map { ref } \@a, \@b` answered two empty
strings (`@b`'s elements) where perl answers `ARRAY, ARRAY`.  The predicate is
`%p-spread-vector-p` and every collector reads it (`%p-collect-list`, hence
`p-map`/`p-grep`/`p-sort`/`p-reverse`; `%p-sort-collect-plain`; `p-join`);
`p-flatten-args`, the `@_` builder, has always read it this way, which is why
`f(\@a, \@b)` and `push @l, \@a, \@b` were never affected.

```lisp
(p-map FN (p-backslash @b))   ; ONE element: the array ref
(p-map FN @b)                 ; @b's elements
```

**The printed type and the address are properties of the REFERENT, never of
the wrapper** (normative, task #163). `\` allocates a fresh wrapper on every
evaluation, so any rule that reads the wrapper makes `\$x == \$x` false and
prints two addresses for one variable. `%p-ref-referent` is the one rule that
resolves the referent, and `is-ref` on the wrapper is its only discriminator:

- the value handed to a stringifier is **either the wrapper itself** — `\$x`
  reaching `print`, an array/hash element, or a raw (`p-raw-params`) parameter
  — **or a variable box holding one** (`my $r = \$x`).  `is-ref` says which;
  counting box levels cannot, and a level-counting box-sv is exactly why the
  same reference used to print `SCALAR` through a variable and `REF` straight
  into `print`.
- `p-ref`, `box-sv`, `stringify-value` and `box-nv` all read that one rule, so
  the word and the number agree no matter which path a reference took.
- **`SCALAR` vs `REF` is dynamic**: it is decided by what the referent holds
  *at that moment*, exactly as perl does. `my $r = \1; my $rr = \$r;` prints
  `REF`; after `$r = 5` the same `$rr` prints `SCALAR`. A reference's string is
  therefore **not cached** on the holding box — the referent is a different box
  and writing to it cannot invalidate a cache there. (`box-nv` refuses to cache
  address-based NVs for the same reason.)
- A reference **whose REFERENT IS A SCALAR is not a container**: `@$sref`,
  `%$sref`, `$sref->{k}`, `$sref->[0]`, `$$sref{k}`, `$$sref[0]`, the write
  side of each, and `exists`/`delete` through any of them are perl's fatal
  `Not a(n) HASH/ARRAY reference`. **What the referent scalar HOLDS is not the
  question** (normative, s484a / #1628): a `\$r` where `$r` holds a hashref is
  still a reference to a SCALAR, because perl reports SvTYPE of the referent
  and an SV holding an RV is still an SV. `%p-scalar-referent-p` is that one
  rule; the strictly narrower question — does the referent hold a plain value,
  i.e. is `reftype` SCALAR rather than REF (#1619) — is
  `%p-plain-scalar-referent-p`, its subset, and `reftype` is its only asker.
  What PCL still tolerates is one *representation* layer (a box left over after
  one unwrap, whose referent is the container itself); that leniency exists
  only because the parser drops the outer level of `$$refref->{k}` (task #211),
  and goes away when that is fixed.
- A **compiled regexp** (`qr//`) is a referent of no container kind: `@$qr`,
  `%$qr`, `$$qr[0]`, `$$qr{k}` and `&$qr` are all perl's fatal (normative,
  s484a / #1628; `%p-wrong-referent-p`). A **typeglob** is not in that
  predicate on purpose — a glob VALUE in container position IS perl's glob
  slot (`@{*main::gl}` is `@main::gl`), so only a glob REF is the fatal, and
  that discrimination needs the holding box's `is-ref` rather than the unboxed
  value (task #1638, not implemented).
- **The invocant of a postfix `->` is ONE scalar value, whatever the group
  around it looks like** (normative, s443h/#516 + s448p/#527). A
  parenthesised base — `($r//0)->[i]`, `(1,2,$r)->[1]`, `(1,2,$h)->{k}`,
  `(1,2,$cr)->(…)`, `(1,2,$o)->m` — lowers in SCALAR context, so a
  multi-element group is the comma operator: **every element is evaluated,
  the LAST one is the reference**. It emits a `progn`, never a `(vector …)`.
  The look-alike `(LIST)[i]` — and its `qw(a b c)[i]` spelling — is a
  different operator, a LIST SLICE; PExpr marks both `list_ctx_subscript`
  and the array emitter keeps their base a list. **The DEREF family is the
  same base** (normative, s451y/#612): a sigil cast, a `$#`, and a slice
  container take ONE scalar value too, and each has two spellings that mean
  the same op — the postfix `EXPR->@*` / `->%*` / `->$*` / `->&*` / `->**` /
  `->$#*` / `->@[…]` / `->@{…}` / `->%[…]` / `->%{…}` and the prefix
  `@{ EXPR }` / `%{ EXPR }` / `${ EXPR }` / `$#{ EXPR }` / `@{ EXPR }[…]` —
  because `Pl::PExpr` lowers the postfix form ONTO the prefix one. The one
  way it differs from the four `->` members: a deref base is kept in its
  emitter's LVALUE context, because `@{ ($h{k}) } = (7,8)` AUTOVIVIFIES
  `$h{k}`, where an arrow invocant is read as a value.
  **The scalar context reaches through TRANSPARENT paren layers**
  (normative, s451y/#611): `((0,$h))->{k}` is `(0,$h)->{k}`, and any depth
  of nesting is the same value. Contexts are annotated top-down before
  emission (`PExpr::annotate_contexts`), and a comma group's children are
  annotated LIST unconditionally, so an emitted-time scalar context — the
  one the arrow's base gets — has to be pushed down as the group lowers:
  the LAST child only, which is the comma operator's value; the earlier
  ones are still evaluated, for their effects.
- **`${ EXPR }` on an ARRAY, HASH or CODE referent is FATAL, reading AND
  writing** (normative, s473h / #1249(1), widened s483a / #1592): perl dies
  `Not a SCALAR reference`, and so does PCL.  The discriminator is the REFERENT
  (`%p-non-scalar-referent-p` over `%p-ref-referent`, the same rule `ref()` and
  the stringifiers use), never the unboxed value — after one unbox a `\@a` and
  a `\$aref` read back out of a container are the same shape, which is why the
  question is decidable at the referent and not at the value (#154).  That
  level is exactly what makes CODE decidable too: `\$x` where `$x` holds a code
  ref has the holding BOX for a referent (Sub::Quote's
  `my $t = ${$_[1]->{'$t'}}`), while `${$coderef}` has the raw function.  An
  UNBOXED operand is its own referent — `${\&named}`, `${sub{7}}` and a code
  ref read out of a hash element arrive bare.  Example: `my @a=(1,2); my
  $r=\@a; ${$r}` dies and so does `${$r} = 5`; `my $rr=\$r; ${$rr}` is the
  ARRAY ref and `${$rr} = 5` writes.
- **`eval EXPR` evaluates its operand in SCALAR CONTEXT** (normative, s473h /
  #1249(4)), like every other named unary — and it is a CONTEXT, not a
  coercion of the operand's value: a CALL there runs with wantarray FALSE, so
  `sub two { ("3+4","x") } eval two()` evaluates the string `"x"`, and
  `eval (1,2,3)` is the comma operator's `eval("3")`.  An ARRAY in scalar
  context IS its count, so `my @b = eval @a` is `eval("4")` for a four-element
  `@a` and `eval %h` the key count — never the aggregate's stringification.
  `eval BLOCK` is a different construct and keeps the CALLER's context
  (`my @r = eval { (1,2,3) }` is the three-element list).
- **BAREWORDS: "what is this word" has ONE answer (normative, s556s1, task
  #7073).**  `Pl::Bareword::kind(NAME, SLOT, SITE)`; every compile-time site
  that must know asks it, and nothing else under `Pl/` reads the sub, handle
  or package tables for that purpose (guard `Pl/t/bareword-one-answerer-01.t`).
  *Contract.*  SITE is where the word stands: the environment (current package,
  declared subs with positions, imports and constants from the parse clock,
  handles, packages) and the source token.  The answer is one of `call`
  (the sub or builtin of that name), `string` (its own text), `class`,
  `handle`, `label`, `not-known`.  `not-known` is an ABSENCE of knowledge and
  is never read as evidence: the site asks the image where the slot allows it,
  and otherwise keeps the call, which fails loudly.
  *The slots are data*, each an ordered list of questions; the first yes
  decides, and a guess from capitals stands behind every question of knowledge
  (checked when the table loads):

  | slot | the word stands | the order |
  |---|---|---|
  | `value` | as an operand, a list element | builtin, sub: call; declared BELOW, glob assigned at run time: string |
  | `alone` | as a whole statement or array subscript | any keyword: call; then as `value` |
  | `quoted` | left of `=>`, as a hash subscript | unqualified: string; builtin, sub: call; else string |
  | `print` | after print / printf / say | builtin, sub: call; handle, below, CAPITALS: handle; and a constant or `()` sub straight before a STRING is the handle (`print KON "a"`) |
  | `print_lone` | alone after print / printf / say: `print WORD;`, `print(WORD)` | keyword, builtin, sub: call; handle, below, glob assigned at run time: handle; else not-known (no guess from capitals) |
  | `star` | in a builtin's `*` slot | `W()`, builtin, sub: call; handle, below, CAPITALS: handle |
  | `block` | alone in `print {WORD}` | `W()`, builtin, sub: call; handle, below: handle; else not-known |
  | `user_star` | in a user sub's `*` slot | `W()`, builtin, sub: call; handle, below: string; else not-known |
  | `file` | after a filetest, in stat / lstat | `W()`, builtin, sub: call; in an eval string not-known; handle, below, CAPITALS: handle |
  | `dup` | as a dup open's source | `W()`, builtin, sub: call; else handle |
  | `class` | as the class of bless / tie | `W()`, builtin, sub: call; else class |
  | `invocant` | left of `->` | builtin, sub stated here: call; below: class; imported: not-known; handle |
  | `head`, `after`, `after_new` | WORD1, WORD2 of `WORD1 WORD2` | sub: call; a handle, or a package perl knows: a method's invocant; ... |
  | `sort` | after sort | keyword, builtin: call; else its text names the comparator |
  | `term` | before `/ % < x *` | a `()` sub, a constant, a FUNC0 keyword: call |
  | `label`, `gated`, `leaf` | goto's operand; a keyword only a feature makes one; a word a parse left alone | |

  "Sub" is a sub perl knows AT THE WORD: declared above it in the package the
  name resolves in, a `use constant`, an import.  A sub of ANOTHER package is
  none (#5124), and neither is one whose own body the word stands in, unless a
  forward declaration stands above (#7624).  Examples: `sub F { "STDERR" }
  fileno(F)` calls F; `package A; sub f {1} package B; print "x", f;` prints
  "xf"; `sort k;` is the string "k"; `bless {}, Kl` with `sub Kl {"Foo"}` above
  is a Foo.
  *The run-time arm* is the one place the question is asked again:
  `(p-bareword-value "NAME")`, "the sub if the image holds one, else the text",
  stands for `not-known` in a value slot, in the `block` and `user_star` slots, and in a `file` slot (where `%p-fh-arg`'s `:expr-slot` arm reads "else
  the handle").  An invocant's
  `not-known` is `(p-class-invocant "NAME")`.  In `print_lone` it is
  `(p-print-word "NAME" (p-print :fh 'NAME $_))` (#5701): a sub of that name in
  the image has its value printed, else the handle form runs (perl: `$_` to an
  unopened handle, nothing printed, false) -- never the word's own text.
  *A package perl knows* is one of a `package` statement of the unit, one a
  sub is declared in, the name of a `use` / `require`, and EVERY package a used
  file declares, the files it uses included (#8657: `use Error; throw
  Error::Simple("text")` is `Error::Simple->throw("text")`), from the `use` on.
- **A prototype record belongs to ONE package (normative, s556j, #8652).**  A
  bare name is looked up in the package the word stands in and nowhere else:
  where that package has no record, a record another package has under the name
  is no knowledge (perl: a prototype hangs on the glob).  `use Pa; package TE; exc
  PLAIN => 1`, where TE's own import installs `exc` out of the parse's sight,
  passes two arguments whatever Pa's `exc` declares.  Two kinds of record are no
  package's: a builtin's seed row, and a LEXICAL name (`my sub`, a `use builtin`
  import), seen in every package.  A `use M 'name';` without parentheses imports
  what `use M ('name');` imports and no more (#8666), unless M knows none of the
  words (`'no_plan'`).  A `()` sub a used module holds and the unit does not
  import is a term whose value is the image's answer, `(p-bareword-value
  "NAME")`, where `strict subs` is off (perl: the word's text).  Guard
  `Pl/t/module-prototype-scan-01.t`.
- **A BAREWORD standing alone as a whole STATEMENT is a STRING CONSTANT, not a
  call**, wherever the name is not callable at that point (normative, s473h /
  #1249(7)): perl decides at compile time under `no strict subs`, so `PERL;`
  as a file's last statement is a no-op and `sub f { FOO }` returns `"FOO"`.
  PCL's compile-time callable set is INCOMPLETE, so the emission asks the
  IMAGE — `(p-bareword-value "NAME")` calls the sub if one exists at that name
  and otherwise answers the string.  Both outcomes are perl's; a translator
  whose name knowledge IS complete may fold it at compile time.
- **The same `(p-bareword-value "NAME")` is emitted for a PACKAGE-QUALIFIED
  bareword used as a VALUE that the compiler could not place** (normative,
  s492a, task #1996).  A bareword in operator context — after `,`, after `=`,
  before a binary operator — reads as its own text under `no strict subs`
  when no sub of that name exists, and since s552c (task #6695) an UNQUALIFIED
  name the compiler does not know asks the image there too: a sub an import
  installs at BEGIN through a glob with a computed name (Types::Standard's
  `Bool`) is invisible to every table, and `(isa => Bool)` handed the string
  to Moo where perl calls `Bool` -- so EVERY value position (a list element,
  a hash or anon-constructor value, a call argument, `print`'s and `return`'s
  list, a binary operand) is `(p-bareword-value "NAME")`, the one emission the
  lone scalar position (#6148) already had (ONE place:
  `PExpr::_uncalled_word_token`, which both value sites of
  `handle_subcalls` pass).  A word no sub names still prints its text
  (`print "x=", nosuch;`, `@ISA = (Exporter)`); `use strict subs` units keep
  the call reading, byte-identical.  The image answers when the word RUNS and
  perl answered when it was COMPILED, so a name whose glob the unit itself
  assigns in a statement that provably runs at run time (`*rt = \&real2;`,
  `*{"${pkg}::rt"} = ...`, `*{$M.rt} = ...`, s553e; outside every BEGIN block and sub body: `Parser::run_time_glob_names`, one
  set per document) stays the string `"rt"` there, as perl gives it
  (`ns-bareword-run-time-sub` lists what this cannot see).  It is not
  right for a qualified one: no compile-time table crosses a `use`
  (`declared_subs` is this file's subs; the prototype table is keyed by the
  BARE name and carries only what the export scan could read -- though the
  record an IMPORT brings is the one the MODULE's own package declares,
  never a same-named sub of another package in that file, s514f #3143), so "unknown"
  there means "cannot see into that package", and reading the string made
  `my %h = (b => JSON::PP::true)` store the text.  Under `use strict` the call
  reading already wins, so this is the `no strict` regime only.  A word the
  operator to its right AUTOQUOTES (`=>`, `->`) stays a string, whatever the
  name means, and so does a name this file declares BELOW (positive knowledge
  that perl does not know it here either).  A CLASS-NAME ARGUMENT POSITION —
  `bless REF, CLASSNAME` and `tie VAR, CLASSNAME` — is also positive knowledge
  and keeps the string, so the bareword and the quoted spelling emit the same
  bytes and no per-call sub resolution is emitted there:
  `bless $r, Foo::Bar` is `(p-bless $r "Foo::Bar")`.  A sub of that name known
  at the site is CALLED there, as in any slot (#2015).
- **The SOLE argument of a parenthesised sub or method call is the third
  `(p-bareword-value "NAME")` site** (normative, s508a, task #2664): under `no
  strict subs`, `foo(n)` / `$o->m(n)` with nothing callable named `n` at that
  point passes the string `"n"` (an AUTOLOAD is not consulted for a
  bareword), and a name imported past the export scan is still called because
  the image answers.  A registered FILEHANDLE name as a whole element of such a
  call's argument list (`foo(STDERR)`, `foo(FH, 1)`) is its text.  A BUILTIN
  callee -- any perl keyword, `length(abc)` as much as `pipe(R, W)`, whose
  bareword operands are handles -- and a name only a run-time glob assignment creates
  keep the call reading.  Under `use strict` nothing changes.
- **`strict subs` is read by SOURCE POSITION (normative, s553e, #6621
  #6623).**  Every rule of this list that asks "is `strict subs` in force"
  asks it at the WORD: from an explicit `use strict` / `no strict` (bare, or
  naming `subs`) to the end of its enclosing block, the latest-starting region
  winning (`Parser::strict_subs_regions_of`, one builder with strict refs;
  `PExpr::_strict_subs_here`).  `@ISA = (Exporter); ... use strict;` is the
  string.  `use VERSION` keeps the non-strict reading, which asks the image.
  An INVOCANT whose sub the file declares only below the site is the class
  under strict as without it: `version->new(1)` above `sub version` is
  `(p-method-call "version" "new" 1)`.
- **Under `use strict` (strict subs) a bareword after a unary `+ ! ~ \ not`
  that the compiler cannot place is the fourth `(p-bareword-value "NAME")`
  site** (normative, s545b, #5881).  perl refuses such a bareword unless a sub
  of that name exists (only `-WORD` is its own string), so in a program that
  compiles it is a call; the compiler cannot see a sub an import installs
  through a glob, and an ALL-CAPS name was already guessed a call while any
  other spelling read as the string.  Example: Test2::Util::HashBase installs
  `_IS_CANON`, and `$self->{+_IS_CANON}` reads that sub's value, not the key
  `"_IS_CANON"`.  `-WORD`, a literal `{_FOO}` key and `+WORD` under `no
  strict` keep the string.
- **Under `no strict subs`, an UNQUALIFIED bareword the compiler cannot place
  that would otherwise have been built into a CALL is the fifth
  `(p-bareword-value "NAME")` site** (normative, s550a, #6148 #406).  Two
  absence-of-knowledge guesses kept such a word a call -- an ALL-CAPS word
  ("a constant or a handle") and a word with no operator before it -- and the
  call died "Undefined subroutine" where perl reads the word as its string:
  `use Class::Constant ZERO, ONE;`, `use Class::Role Pronk;`, `my @x = (FOO,
  BAR)`, `my $y = Foo;`, `class Foo;`.  It is ONE decision at the one place a
  bareword becomes a call (`Pl/PExpr.pm`
  `_uncalled_word_token`); it subsumes the sole-paren-argument site above
  for the no-previous-token case.  The image leaf takes the context wrap of
  the call it stands for (`(p-scalar-ctx (p-bareword-value "FOO"))`; none in
  an inherited slot or a tail).  Not this site: a word the operator to its
  right autoquotes (`=>`, `->`), a LABEL operand (`goto` / `last` / `next` /
  `redo` / `dump`), PPI's one-token `-WORD`, anything under `strict subs`.  A
  HANDLE slot reads the marked word as the handle (`%p-fh-arg` reads an
  unqualified `(p-bareword-value "NAME")` as it reads `(pl-NAME)`; in an
  expression slot only when no sub of that name exists).  In a `use` import
  list the image is exact: the list runs at compile time, when only the subs
  above it exist.  What the image cannot replay -- a sub that exists only at
  RUN time is called where perl compiled the word before it existed -- is
  listed (docs/not-supported.md `ns-bareword-run-time-sub`).

- **A TYPEGLOB is the one payload whose ref-ness lives on the box, not on the
  object** (normative, task #423). Perl distinguishes a glob *value*
  (`$g = *foo`, which turns the SV into a GV: `ref($g)` is `""`, `"$g"` is
  `*main::foo`, `0+$g` is 0, and `\$g` is a **GLOB** ref) from a glob
  *reference* (`$g = \*foo`: `ref($g)` is `GLOB`, `"$g"` is `GLOB(0x…)`,
  `0+$g` is the address, and `\$g` is **REF**). Both hold the same
  `p-typeglob` in the box, so **`is-ref` is the whole distinction** — every
  reader asks it (`box-sv`, `box-nv`, `p-ref`, `%p-ref-string`, via
  `%p-glob-value-box-p`), and every path that *copies* a scalar must carry it
  (`box-set`, `%p-flatten-list`, `%p-array-store-scalar`, `p-aref-unbox-elem`,
  `p-flatten-args`, `p-return-value`). A copy that drops the flag silently
  demotes a glob reference to a glob value; a copy that keeps the *source box*
  instead of a flag-carrying snapshot **aliases**, and `($g1,$g2) = ($g2,$g1)`
  collapses to one glob. A **raw** `p-typeglob` outside a box is a glob VALUE
  by the same convention `stringify-value` uses (#316).
- **That aliasing rule is not special to globs — it is the rule for EVERY
  payload that travels as a box** (normative, task #891). Perl evaluates the
  whole right-hand side of a list assignment before any store happens
  (`OPpASSIGN_COMMON`), so an RHS element that is a live box must be
  snapshotted: `%p-assign-snapshot` reduces a plain scalar to its inner VALUE
  (copy semantics), reads a magic cell or tie proxy *now*, and for anything
  whose facts live on the CONTAINER — a reference (inner is a box, a vector or
  a hash table), a blessed box, a typeglob, a dualvar — hands back a **fresh
  box with the same inner and the same container flags**
  (`%p-container-snapshot`: class, `is-ref`, the cached NV/SV). Handing over
  the live box instead makes `($x,$y) = ($y,$x)` read `$x` back *after* store 0
  overwrote it, so both names end up holding `$y`'s referent — silently, and
  only for references, which is why the plain-scalar swap looks correct. The
  REFERENT is untouched by the copy, so `==`, `refaddr` and the `TYPE(0x…)`
  string are unchanged: identity is the referent's, per the rule above. Both
  assignment families read this one rule — `p-list-=` through
  `%p-flatten-list`'s scalar arm, and `p-setf`'s array-slice / hash-slice arms
  through `%p-assign-snapshot-vector` (a slice hands out the container's own
  element boxes, #818).
- **An UNDEF read from a box is ONE element, `*p-undef*`** (normative, s548d,
  task #6155): a never-assigned `my` / `our` holds host NIL in its box, and a
  magic getter or a tie FETCH may answer NIL; in a list stream raw NIL is the
  EMPTY list, so `%p-assign-snapshot` answers `*p-undef*` for each.  Example:
  `sub f { my ($c, %h) = @_; join ",", map { "$_=" . ($h{$_} // "u") } sort keys
  %h } my $n; print f("C", a => $n, b => 2)` prints `a=u,b=2` (the pairs
  shifted and `a` vanished before), and `my ($x, @a) = (1, $never)` gives `@a`
  one element.
- **A slice store whose right side IS its target array copies it first**
  (normative, s543v, task #5469): the same COMMON rule asked of the whole
  container.  `@a[0,3,1,2] = @a` on (1,2,3,4) is 1 3 4 2 and the rotation
  `@a[1..$#a, 0] = @a` moves every element; a store is never seen by a later
  read.  The test is a run-time IDENTITY of the right-side array and the
  target container (the same array named, through a reference `@$p[...] =
  @$q` with `$q == $p`, through a glob alias), asked only when the snapshot
  is the right side itself (every element a plain value), so an unrelated
  array pays one comparison and no copy, and a literal list is never tested.
  A TIED array as the whole right side is its FETCHed values, never its
  empty shell.  Example: `my @a = (1,2,3); @a[2,1,0] = @a` leaves `3 2 1`.

**Ref identity is a monotonic id, deliberately NOT a machine address**
(`object-address`, `cl/pcl-runtime.lisp`). A translator must reproduce the
*invariants*, not the digits:

- **Stable for the object's lifetime.** SBCL's compacting GC relocates
  objects and PCL re-boxes refs on some paths, so the raw pointer is not an
  identity. The failure this was built for: a coderef threaded through
  Sub::Defer's coderef-keyed `%DEFERRED` presented two different
  `CODE(0x…)` strings for one logical sub, breaking Moo's lazy/subclass
  bootstrap.
- **Never reused.** Ids come from a monotonic counter, so two distinct
  objects can never share one — *stronger* than perl, which recycles freed
  addresses. Code that relies on address reuse is relying on a defect.
- **Non-leaking.** The object→id table is weak-on-key, so dead objects drop
  out.
- **Consistent between the two views.** `refaddr`, `==` on refs, and the
  `0x…` in stringification are the same number, which is what
  `t/op/bless.t`'s `expected()` checks (`hex($addr) == $ref+0`).

The numbers are therefore small and dense (`ARRAY(0x1)`), not
address-shaped, and that is correct rather than approximate. This is the
worked example of the general rule: **match Perl's shape and invariants, not
its bytes — and where Perl's bytes carry a defect, do better.** The
deliberate exception is a value a program can legitimately branch on, e.g.
the seeded `rand` sequence, where PCL reproduces perl's drand48 exactly
(`p-srand`/`p-rand`).

**The WEAK flag belongs to the variable, not the reference (normative,
s500a).**  `p-weaken` marks the VARIABLE box it is handed (a key of the
weak-key table `*p-weak-boxes*`; never an is-ref wrapper, which every copy
shares), `p-isweak` reads the mark, and `box-set`'s general path removes it on
every store — perl's sv_setsv clearing SvWEAKREF.  So a copy is strong and
`$w = $r` makes `$w` strong again, as in perl.  The referent's lifetime is NOT
modelled (no refcount; docs/not-supported.md).  Example: `my $w = $r;
weaken($w); isweak($w)` is 1, `my $c = $w; isweak($c)` is "".

### 2.6 Blessed objects, strings, numbers

`bless` records the class on the thing all aliases share, mirroring
perl's referent-attached stash: for a hash object the class rides in the
hash itself (`:__class__` key); for a **scalar ref** it is written to the
*referent box* (s314, `%p-scalar-ref-referent`), and `ref($x)` /
`p-get-class` consult the referent first (`%p-referent-class`) before any
class cached on a wrapper or variable box. Those cached `class` slots
still exist — `p-bless` writes them and `box-set` copies them — but only
as caches for fast is-object checks; the referent is the truth, which is
what makes a second `\$x` wrapper and a re-bless through one alias
behave, and what XS reads as `SvSTASH(SvRV(rv))`. **A re-bless of an
ARRAY or CODE referent belongs to the referent** (normative, s530a, task
#4000): those raw referents (the vector, the function) cannot carry a slot,
so each copy's box caches the class, and a bless into a DIFFERENT class
through any box whose cache already named a class records the new class on
the referent (the weak table `*p-rebless-stash*`, read before any box's
slot by `%p-target-class`, `p-get-class` and `p-ref`): `my $o = bless [],
"P"; my @l = ($o); bless $o, "Q"; ref $l[0]` is `Q`.  **The FIRST bless
belongs to the referent too** (normative, s532d, task #4061): every bless of
an ARRAY / CODE / qr referent writes the table, and a box whose cached class
is NIL -- after every slot a reader consults has missed (the UNBLESSED path:
`ref`, `blessed`, `reftype`, a method call's invocant, an overload lookup,
stringification) -- asks the table and caches a hit back into its slot; the
read is behind a flag set at the first such bless, never before a slot (a
weak-table read on every method call cost an array-object method row 69 %,
s530a): `my $u = []; my @l = ($u); bless $u, "Q"; ref $l[0]` is `Q`.  A
filehandle or GLOB referent keeps its class in
`*p-handle-stash*` (#2056, #3433). `box-set` copies a class only when the assigned *value* is itself
a reference: copying a plain value out of a blessed referent yields an
unblessed scalar, exactly as perl's SV-attached stash does not travel
with the value. The *identity* of an object is the underlying
hash/array/referent — two references to it share blessing.

**A copy of a reference into a NEW element is a new container, blessed or
not** (normative, s529a, task #3824).  The array construction arm
(`[$x]`, `@a = ($x)`, `push`/`unshift`/`splice`) and the hash construction
arm store a fresh box holding the SAME referent with the source box's class
slot and `is-ref` flag (`%p-ref-container-copy` = `%p-container-snapshot`),
never the variable's box itself: a later `$x = 8` does not reach the element
and `$a[0] = 3` does not reach `$x`.  A blessed PLAIN scalar (a `bless \$x`
referent) is not a reference and copies its value, unblessed, as `box-set`
does.  Example: `my $s = bless {}, "K"; my $t = [$s]; $s = 8; ref $t->[0]`
is `K`.  (The s529a residue -- a re-bless of an ARRAY / CODE referent through
one copy -- is closed by the re-bless stash above, s530a; the first bless, #4061, s532d.)

**A `map` block's result is a COPY, a reference included (normative, s532a,
#4084).**  `p-map` (and `p-map-flat`) copy every value the block returns
(perl's `pp_mapwhile` copies every non-TEMP result): a plain value into a raw
or fresh box, a REFERENCE into a fresh container by the same rule as above
(`%p-ref-container-copy`: the referent, the class and the `is-ref` flag), so
`map { $b = $src->{$_}; ($_ => $b) } KEYS` stores each iteration's reference,
never the variable `$b`.  `grep` and `sort` return the elements THEMSELVES
(aliases): `$_++ for grep { 1 } @a` writes `@a`.

**A SCALAR'S OWN STASH IS NOT THE CLASS OF WHAT IT HOLDS (normative,
s483b/#1619).**  `ref(R)` reports the blessing of R's *referent itself*,
so a scalar that merely HOLDS a blessed reference is not blessed: with
`my $o = bless {}, "H"`, `ref($o)` is `H` and `ref(\$o)` is `REF` — for
every payload kind, hash, array, code and scalar ref alike.  The two
facts therefore need two homes, because a box's `class` slot is already
the cache above: the stash `bless \$x, "C"` writes on the SV `$x` lives
in the weak table `*p-sv-stash*`, keyed by `$x`'s box, written only by
`p-bless`'s scalar-referent branch and read only by `%p-referent-class`.
Consequently `bless \$h, "S"` leaves what `$h` holds alone (`ref($h)` is
still `HASH`), and the class slot of a box reached *through* an is-ref
wrapper is never read as that wrapper's class.  `reftype` follows the
same rule: a reference to a scalar that holds a reference is `REF`, and
`SCALAR` only when the referent holds a plain scalar.

Strings are host Unicode strings (character, not byte, semantics — see
`docs/not-supported.md` §Unicode for divergences).

**`utf8::is_utf8` asks about a STRING, and answers FALSE for anything else
(normative, s492a, task #1995).**  PCL has no per-scalar UTF-8 flag (#1389),
and the ruling is that every PCL string is in perl's *upgraded* form, so `1` is
the honest answer *for a string*.  A value that is not a string — an integer, a
double, undef, a reference, a code ref, a glob, a v-string — has no character
form to be upgraded, and the predicate is therefore perl's false (a defined
empty string) for it, exactly as perl answers.  `(pcl::p-bool (stringp (unbox
v)))` is the whole rule; the *representation* decides, so a number that was
interpolated once is still a number and a numeric-looking string that was
added to once is still a string.  Consumers branch on this:
`JSON::PP::_looks_like_number` begins `return if utf8::is_utf8($value)`, so an
unconditional `1` encodes every number as a JSON string.

```lisp
(utf8::pl-is_utf8 5)       ; => ""   (perl's false)
(utf8::pl-is_utf8 "abc")   ; => 1
```

**Host libraries -- zlib (normative, s517b, task #3161; TEMPORARY until
pclxs provides Compress::Raw::Zlib, USER s516).**  The runtime calls a system
shared object through sb-alien in exactly two places, crypt(3) (libcrypt) and
zlib (libz), and both go through ONE loader, `%p-host-library-p KEY NAMES`:
the library is loaded at its FIRST USE, once per process, trying NAMES in
order (`libz.so.1`, `libz.dylib`, `libz.so`), with `:dont-save`, so a saved
core never records it -- a core saved where the library exists starts where
it does not, and only a program that calls into it notices.  An init hook
clears the decision in every new process.  The alien routines are defined at
load time and linked lazily (SBCL's linkage table); none is called before the
loader answered.  zlib absent: `use Compress::Raw::Zlib` dies in one line at
load, "Compress::Raw::Zlib: the system zlib (libz.so.1) is not available".
The zlib symbols used: `zlibVersion deflateInit2_ deflate deflateEnd
deflateReset deflateParams deflateTune deflateSetDictionary inflateInit2_
inflate inflateEnd inflateReset inflateSync inflateSetDictionary crc32
adler32 crc32_combine adler32_combine`, one `builtin::zlib_*` primitive per
function (`zlib_deflate(H, IN, FLUSH, OUTMAX) -> (STATUS, OUT, CONSUMED)`
and the like; statuses are zlib's ints).  A stream is a `z_stream` in FOREIGN
memory, zeroed (zalloc/zfree/opaque Z_NULL), with the platform's word sizes;
Perl holds its address as an integer HANDLE and a registry makes a stale or
foreign handle die.  Buffers are PINNED (`with-pinned-objects`) for ONE zlib
call: next_in/next_out are set before it and cleared after it, so no Lisp
address outlives the call (zlib copies what it keeps into its own window).
A character above 255 in an input dies "Wide character".  The `*End`
primitive frees the z_stream; lib/Compress/Raw/Zlib.pm calls it when a
stream ENDS (inflate's Z_STREAM_END, deflate's finishing flush) and in
DESTROY, and a reset of an ended stream initialises a fresh one.

**Host libraries -- the C math library (normative, s543z, task #5506).**
`builtin::libm(NAME, KIND, ARG...)` calls the C math function NAME of the
library the SBCL runtime is linked against (libm; no loader: the symbol is
looked up once per process with `find-foreign-symbol-address`, the cache
cleared by an init hook, a missing name dies "the C math library has no
function NAME").  KIND is the C signature, a closed set -- `d` `dd` `ddd`
(doubles -> double), `id` (int, double), `di` (double, int), `i` / `l` (an
int / long result), and `frexp` / `modf` / `remquo` (an out-parameter: the
two answers in list context, the LAST in scalar context, as perl's XS
returns them); another KIND dies naming it.  Arguments are flattened as `@_`
is, numified, a double argument coerced to double, an int one truncated (NaN
/ Inf -> 0, clamped to 32 bits).  A pole or an overflow is libm's VALUE
(`log10(0)` is -Inf, `fmod(1, 0)` NaN), never a Lisp condition.  The process
masks every float trap but divide-by-zero once at start-up, so the one trap a
libm call can meet is C99 Annex F's POLE error (divide-by-zero), and a KIND
ending in `!` marks a function that has one: that call runs with the
divide-by-zero trap masked, every other call runs bare (s543ae, #5664: the mask
costs ~175 ns, the call ~15).  The functions with a pole, measured on the edge
table (0, -0, +-1, -2, +-Inf, NaN, 1e308, the smallest subnormal, ...) and
equal to Annex F's list among POSIX's libm names: `log10 log2 log1p logb
lgamma tgamma atanh y0 y1 yn` -- the shim marks exactly these.  A call whose
NAME and KIND are literal strings, KIND a plain signature, and whose every
argument is ONE value (a number, a `$` variable, a `$_[N]`; never an array,
which is flattened) compiles to a direct typed call through SBCL's linkage
table (a compiler macro: no lookup, list or dispatch at run time; a `$_[N]`
argument is READ as a value, never made the alias box a user sub's argument
gets; the shim writes `$_[0], $_[1]`, never `@_`); any other call takes the run-time path
with the same answers.  The names live in the shim that wraps libm
(`lib/POSIX.pm`: rule 9a); the runtime knows only the signatures.

```perl
POSIX::nearbyint(2.5)    # 2: libm's round-half-even, not a Perl formula
POSIX::log10(1000) == 3  # true (log(1000)/log(10) was 2.9999999999999996)
```


**The glob engine (normative, s514e, task #3160).**  CORE::glob and `<PAT>`
are perl's csh_glob: the pattern is a whitespace-separated LIST, each word
expanded by bsd_glob(3) with the flags BRACE NOMAGIC QUOTE TILDE ALPHASORT --
`{a,b}` expands in brace order (a lone `{}` is literal; an unbalanced `{`
globs only the text before it), `\x` is the literal x, a leading `~`/`~user`
is a home directory, a word with no unprotected `* ? [` that matches nothing
is returned as itself, a name starting with `.` (including `.` and `..`) is
matched only by a literal leading dot, and each word's matches sort
case-insensitively (ties in plain order).  `builtin::bsd_glob(PATTERN,
"flag,flag")` is the same engine with explicit flags (brace nocase mark
nocheck nomagic quote tilde nosort alphasort err, plus `words` for the csh
word split) and returns `(STATUS, MATCH...)`, STATUS 0 or -2 (GLOB_ABEND,
`err` stopped at an unreadable directory); an unknown flag name dies.  NOCASE
applies only to a component holding a wildcard.  An IMPORTED `glob` overrides
both `glob(...)` and `<PAT>`.  Example: `glob("{b,a}.txt")` with both files
present → `("b.txt" "a.txt")`.  The pattern of an INTERPOLATING `<...>` is ONE
string, lowered as the double-quoted string of the same text (s543w, #1292):
`<$a$b$c>` is `(p-glob (p-string-concat $a $b $c))`, `< $s >` globs the words
of `" $s "`, an array piece is joined with spaces (`<@dirs>`: several
patterns); `<...>` that holds a simple scalar or a filehandle name is a
readline, not a glob.

**`glob`'s word split (normative, s556l, #490).**  The words are perl's
csh_glob words, separated by C's isSPACE.  A `'...'` or `"..."` run and a
backslashed character join a word; the quotes, and a backslash that protects a
quote, are removed; what stood between quotes still globs.  `""` is one empty
word.  A quote nothing closes ends the splitting: the last word is then the
WHOLE argument, trimmed, quotes kept.  `File::Glob::bsd_glob` does not split
and keeps quotes.  Example: `glob('"a b" c')` is `a b` and `c`;
`glob("don't x")` is `don't x`.  The one splitter: `%p-glob--split-words`.

**A restricted hash is a hidden tie (normative, s514e, task #3163).**  A tie
record carries a HIDDEN flag (`builtin::hide_tie(\%h)`); `tied` answers undef
for a hidden tie and `builtin::hidden_tie_object(\%h)` answers its object (undef
for every other container).  Hash::Util's restriction is such a tie of its own
class, so the element fast paths need no lock test: a tied hash is an empty
shell, and the tie is consulted only in their miss branch.  Example: after
`lock_keys(%h)`, `tied %h` is undef and `$h{nope} = 1` dies
`Attempt to access disallowed key 'nope' in a restricted hash`.

**A dereference fills a reference prototype slot (normative, s514e).**  Under a
`\@` / `\%` prototype slot, `f(@$r)` / `f(%{EXPR})` pass the reference
`\@$r` / `\%{EXPR}`, exactly as a named `@a` / `%h` passes `\@a` / `\%h`.
**So does every scalar place under a `\$` slot (normative, s553f, #6982):** a
reference slot (`\$ \@ \% \& \*`, or ONE slot of a set `\[$@%]`) passes `\ARG`,
lowered by the code `\EXPR` itself uses, whenever ARG's sigil is one the slot
names; an element, `$$r`, `${"name"}`, `my $x` and a ternary are scalar places.
The argument counts as `ref-taken` for the slot analysis, so a raw `my` slot is
boxed.  Example: `sub inc (\$) { ${$_[0]}++ } inc($h{n})` is `(pl-inc
(p-backslash (p-gethash-box %h "n")))`.
The slots are the CALLEE's: a call that lowers to a core builtin (`CORE::read(...)`,
or a bare `read(...)` beside a `sub read (*\$$;$)`) obeys the builtin alone.

**String <-> octets under a named encoding: Encode's codec primitives
(normative, s513i, task #2946).**  `builtin::decode_octets(NAME, OCTETS,
START)` and `builtin::encode_octets(NAME, STRING, START)` convert from index
START through the codec `%p-encoding-ef-lookup` names (the ONE table the
`:encoding(NAME)` layers use) and STOP at the first failure: each returns the
list `(RESULT, FAIL)` -- RESULT the converted part, FAIL the index of the first
malformed byte sequence's START (decode) or of the first character the codec
cannot map (encode), undef when the end was reached.  Decode's RESULT is
characters; encode's is the byte form (one character 0-255 per octet); a
character above 255 in OCTETS dies `Wide character`.  An unknown NAME answers
the empty list; `builtin::encoding_known(NAME)` is that table's membership
test.  Every CHECK policy -- substitution, escapes, croak, the in-place
remainder, strict-vs-lax UTF-8, byte-order marks -- is the Encode shim's.
SBCL's UTF-8 codec rejects surrogates, overlongs and > U+10FFFF and accepts
noncharacters; the shim adds strict `UTF-8`'s noncharacter rule and lax
`utf8`'s surrogates.

```perl
my ($s, $at) = builtin::decode_octets('UTF-8', "ab\xE9cd", 0);   # ("ab", 2)
```

**Digest, base64 and deep-copy primitives (normative, s540e, tasks #4988 #4990
#4989).**  PCL-only names on the `builtin::` seam, each consumed by one shim
and named for what it computes; none dies on its data -- every case its caller
must report or route elsewhere is an ANSWER:
- `builtin::md5_digest(BYTES)` -> the 16 raw MD5 bytes (RFC 1321, SBCL's
  `sb-md5`), or **undef** when BYTES holds a character above 255.
- `builtin::md5_update(H0, H1, H2, H3, PENDING, DATA)` -> `(H0, H1, H2, H3,
  REST)`: the four chaining words after PENDING . DATA is consumed in whole
  64-byte blocks, and the fewer than 64 bytes left; the **empty list**, nothing
  consumed, for a character above 255.  The arguments are a list (an array
  spreads).  Padding and the length block are the caller's.  A wrong argument
  count dies naming the builtin.
- `builtin::base64_encode(BYTES, EOL)` -> the RFC 4648 encoding with EOL after
  every 76 characters and after the last (nothing for empty input); **undef**
  for a character above 255.  `builtin::base64_decode(STRING)` -> the octets:
  characters outside the alphabet (a wide one too) are skipped, the first `=`
  ends the data, a 2- / 3-character tail is a 1- / 2-byte group, a lone
  character is dropped.
- `builtin::deep_copy(REF)` -> `(COPY, CLASS...)`: a structure equal to REF's
  referent that shares no container with it -- arrays, hashes, scalar
  referents, references to references; a referent reached twice or by a cycle
  copied ONCE (an EQ table); every blessing kept, then the distinct classes
  blessed into.  Scalars arrive CANONICAL, as a round trip through a
  serialised form gives them: an integer of the 64-bit range as itself, an
  integral double below 2**53 as an integer, any other double as itself, a
  string, undef, a boolean (the same interned value); an array keeps its holes
  and drops its trailing ones.  The walk is iterative.  It answers the **empty
  list**, nothing copied, for anything else -- a non-reference, CODE, a glob, a
  regexp, a handle, a tied container or element, a magic cell, a dualvar, a
  v-string, a NaN or infinity, an integer outside 64 bits, a structure nested
  deeper than 1,000 levels -- so a caller takes its general path and a kind the
  walk does not know is never copied shallow (rule 12).

```perl
my ($c, @classes) = builtin::deep_copy(bless { a => [1] }, 'K');   # a fresh K, ('K')
my @none = builtin::deep_copy({ code => sub { 1 } });              # ()
```

**The socket numbers (normative, s552d, #6701).**  `builtin::socket_constant(NAME)`
-> the OS's own number for a socket constant, from SBCL's
`sb-bsd-sockets-internal` (grovelled from the platform's headers when SBCL was
built).  NAME is one of a CLOSED table (`*p-socket-constant-names*`: the
families, `SOCK_STREAM DGRAM RAW`, `SOL_SOCKET`, the `SO_*` lib/Socket.pm
exports, `TCP_NODELAY`, `IPPROTO_IP TCP UDP ICMP IPV6`, `SHUT_RD WR RDWR`, and
the errnos the socket builtins set); a name outside it DIES naming it (rule
12); a name in it this platform's grovel lacks answers **undef**, and
lib/Socket.pm then dies at the CALL with perl's `Your vendor has not defined
Socket macro X, used`.  The socket builtins read the SAME table, never a
literal: `socket` makes a socket only of `AF_UNIX` / `AF_INET` and
`SOCK_STREAM` / `SOCK_DGRAM` (the type's low four bits; the bits above them,
Linux's `SOCK_NONBLOCK` / `SOCK_CLOEXEC`, are ignored) and otherwise FAILS with
`$!` = `EAFNOSUPPORT` / `ESOCKTNOSUPPORT`, never making another kind;
`bind` / `connect` / `send` take a packed sockaddr of family `AF_UNIX` or
`AF_INET` only (another family fails with `EAFNOSUPPORT`, one shorter than its
family field with `EINVAL`); `shutdown`'s HOW is one of the three `SHUT_*`
(another fails with `EINVAL`); the sockaddr PCL writes (`getsockname`,
`getpeername`, `accept`, `recv`'s) is packed for the SOCKET'S family, by one
function (`%p-pack-sockaddr`, s555l #7427 #7522): the table's `AF_INET` as a
native little-endian 16-bit family, port and address -- lib/Socket.pm's one
layout (#6701: BSD's `sin_len` byte is not written) -- or, for a local socket,
`AF_UNIX`, the path and one NUL, and the family ALONE (two bytes) for a socket
without a name, as the kernel answers; `recv` from a sender without a name
answers `''`.  `setsockopt` / `getsockopt` pass LEVEL and
OPTNAME to the system call as they are, so the shim's numbers ARE the OS's.

```perl
builtin::socket_constant('SOL_SOCKET');   # 1 on Linux, 0xffff on macOS: the platform's own
builtin::socket_constant('SO_NOSUCH');    # dies: not a socket constant PCL knows
```

**`builtin::dup2(OLD, NEW)` (normative, s552d, #6646)** -> NEW after dup2(2), or
**undef** with `$!` set (no die): lib/POSIX.pm's `dup2` adds perl's SysRet shape.
Nothing in the runtime is re-pointed: a handle on NEW keeps its stream, which
IS the descriptor, so it reads and writes the new open file from then on (its
buffered output included), as a perl handle does.  A handle at end of file reads
the descriptor again (perl's PerlIO keeps its EOF flag: #6705).

**Unicode normalization (normative, s552d, #6647).**  Three primitives carry
lib/Unicode/Normalize.pm, over SBCL's Unicode data (15.0, the version of perl
5.40.3's tables).  `builtin::unicode_normalize(FORM, STRING)` -> the string in
FORM, which is one of `NFC NFD NFKC NFKD`; any other name **dies** (rule 12: the
shim maps perl's form names `C D KC KD` itself).  A byte string is a string of
characters below 256, so `NFD("\xE9")` has two characters, as perl's upgrade
gives.  `builtin::unicode_combining_class(CP)` -> the canonical combining class,
0 outside Unicode's range.  `builtin::unicode_composite(CP1, CP2)` -> the
primary composite of the pair (Hangul LV / LVT included, the composition
exclusions **excluded**), or undef.  This is what perl's `compose` uses, NOT
perl's `getComposite`, which includes the exclusions (that name dies:
not-supported.md ns-unicode-normalize).

**Blocking mode and poll (normative, s552d, #2011).**  IO.xs's two system-call
halves are builtins under lib/IO.pm.  `builtin::blocking(FH [, BLK])` is perl's
io_blocking: the `O_NONBLOCK` flag of FH's descriptor (SBCL's grovelled
`sb-posix:o-nonblock`) is read, and set when BLK is given (true: blocking,
false: non-blocking); the answer is the state BEFORE, `1` or `0`, or undef
with `$!` (EBADF for a handle without a descriptor: closed, in-memory).
`sysread` on a non-blocking descriptor with nothing ready answers undef with
`$!` = EAGAIN; the flag is read on that would-block path only
(`%p-fail-if-nonblocking`), so a ready read costs nothing.  The other readers
still wait (not-supported.md ns-nonblocking-read).
`builtin::poll(TIMEOUT_MS, FD, EVENTS, ...)` is poll(2) through sb-alien with
`struct pollfd` laid out by hand (SBCL's `sb-unix:unix-poll` exists only under
`:os-provides-poll`, which macOS lacks).  It answers `(RET, FD1, REVENTS1,
...)`; on failure `(-1)` with `$!`.  IO::Poll's `_poll` writes the pairs back
into its arguments, as IO.xs does through `ST(i)`.
`builtin::poll_constant(NAME)` is SBCL's grovelled value of one of the ten
`POLL*` names, or undef where SBCL has none (lib/IO.pm's per-OS table
answers); any other name **dies**.

**The numeric model (normative, s473a).**  A number in the IR is either a
host **integer of arbitrary precision** or an IEEE **double**;
`*read-default-float-format*` is double-float, i.e. every float literal in
the output is a double.  There is **no IV/UV distinction and no 64-bit
boundary**: an integer operation whose result leaves perl's 64-bit range
stays an exact integer instead of promoting to a double, a `use integer`
region truncates division but never wraps, and `%u`/`%d` in `p-sprintf`
never clamp or reinterpret at UV_MAX/IV_MIN.  A consumer that must
reproduce perl's boundary has to add all three at once — promote at the
operator, wrap the region, clamp the conversion — and give PCL's own
exact-power callers (`cl/pack-impl.pl`, `lib/Math/BigInt/Calc.pm`) a
separate integer-power helper.  The divergence is deliberate, USER-ruled
2026-09-07: `docs/not-supported.md` §Integers are unbounded: PCL has no
64-bit boundary (revisit pointer, task #1513).

### 2.6b Strings from and to the system are BYTES (normative, s556e, tasks #8540 #2685)

**Sources.**  Every string the system hands over -- `@ARGV`, `%ENV` names and
values, `readdir`, `glob`, `readlink`, `getcwd`, `$0` / `__FILE__` of a path,
`getpw*`, `$!`'s text -- is a byte string, one character 0-255 per octet,
whatever the locale: `length $ARGV[0]` of `café` is 5, and `decode("UTF-8",
$ARGV[0])` is 4 characters.  There is no conversion per source: the C-string
format of the image is LATIN-1 (`%p-system-strings-are-bytes`, set when the
runtime loads and kept by a saved core).

**Sinks.**  perl writes a string's INTERNAL bytes, which depend on its UTF-8
flag.  PCL's strings carry no flag, so the sink reads the content, in one
helper, `%p-sys-bytes`:

| the string | is read as | what the system gets |
|---|---|---|
| all ASCII | -- | the string |
| high characters, all 128-255, that form valid UTF-8 (`%p-bytes-look-utf8-p`, the reading of ir-spec 3.2h) | undecoded bytes | one octet per character |
| anything else: a character above 255, or a high one that is no UTF-8 | text | the UTF-8 octets of the whole string |

It never dies and never writes `?`, and it is idempotent.  Its callers: `%p-path-string` (every
POSIX path operand), `%p-literal-path` (every CL pathname), the filetest operand,
glob's pattern, `do FILE` / `require FILE` and `%p-spawn`, the one starter of a child
process.  **`%ENV` is NOT one of them: it is its OWN sink
rule** (`%p-env-bytes`, #8569).  perl downgrades an environment key or value when it
can (characters below 256 -> one octet each) and writes UTF-8 only for a string with a
character above 255, so no flag is needed; the element reads back as those octets:

    use utf8; $ENV{X} = "café";    # the child gets 4 octets, 63 61 66 e9
    print $ENV{X} eq "café";       # 1  (the file-name rule would give 5 octets and "")

What the content cannot tell: `docs/not-supported.md`
ns-system-string-flag.  A string of a path in a form on an SBCL command line is
spelled in ASCII (`PCLSbcl::cl_literal`).

## 2b. Declarations, scoping, and the rename families

How a Perl declaration becomes CL is the one place where the transpiler
does real *surgery* on the program: some variables are silently renamed to
fresh unique names. A consumer will meet symbols like `$tick__file__0` and
`$x__shadow__1` in the output; this section explains why they exist, what
each family means, and the rules that keep the surgery sound.

### 2b.1 The fundamental tension

Perl file/block lexicals (`my`) and CL top-level forms don't line up:

- In Perl, a **named sub sees file lexicals declared above it**, and
  `BEGIN` blocks can run code that touches variables mid-file.
- In PCL's output, named subs are **hoisted** into the definitions bucket
  (so calls work regardless of definition order), and each top-level form
  is loaded independently — a CL lexical `let` cannot span top-level
  forms, and a hoisted `defun` cannot see a `let` in the runtime bucket.

The **v1 pipeline** resolved this with a hammer: every `my` became a
global `defvar`'d box (dynamically scoped). That makes hoisted subs and
BEGIN blocks work, but it breaks real lexical semantics — `defvar`
*proclaims the symbol special globally*, so **every** later `let` of the
same name in the file silently becomes a dynamic binding: closures
capture one shared cell instead of per-instance cells, and a `my $x`
inside a `map` block writes through to the outer `$x`
(`docs/closure-lexical-scoping.md`). v1 patched the worst of this by
renaming *closure-captured* block lexicals to fresh `$x__lex__N` names
(fresh ⇒ never `defvar`'d ⇒ the `let` stays truly lexical).

The **v2 pipeline** (the default) inverts the model: a `my` is a true CL
lexical — `(let (($x INIT)) …rest-of-block…)` — and the hard cases are
handled by *renaming the variable to a fresh package-level cell* instead
of poisoning the name. The prime invariant, worth memorizing:

> **A let-bound name is never `defvar`'d.** (`_forward_global_decls`
> excludes every name in the cumulative lexical set `_all_lex`.)
> When a lexical must be globally visible after all, it gets a **fresh
> unique name** first, so the `defvar` cannot poison any other `let`.

Since s382h (task #289, "direction D") the *poisoning* half of that
tension is gone at the root, because **an ordinary package global is no
longer a special variable at all**. It is a symbol macro over its own
global value cell:

    (p-defcell $x (make-p-box nil))     ; ≈ (define-symbol-macro $x <cell>)
                                        ;   + initialize the cell once

Two consequences a consumer must know:

- A `let` of such a name is legal CL and installs an ordinary **lexical**
  binding — it does *not* rebind the global. That is precisely what Perl's
  `my $x` shadowing a package `$x` means, so the shadow no longer leaks
  into called subs.
- `local` therefore cannot be a `let`: it lowers to `p-local-cell`, which
  saves the cell, installs the new value, and restores under
  `unwind-protect` (§7.2).
  A cell whose box is TIED keeps its box: `local` goes through the tie
  (normative, s507b / #2084 (2)) — FETCH the value, STORE undef, STORE the
  new value, STORE the saved value back at exit — as perl localizes a tied
  scalar.  Example: `lib/English.pm` ties `$LIST_SEPARATOR` to `$"`, so
  `{ local $LIST_SEPARATOR = "-"; "@l" }` joins with `-`.
- **The `local` statement is a nest of OPEN forms (normative, s533c).**  Each
  localizer (`p-local-cell`, `p-local-hash-elem(-init)`, `p-local-glob`, a
  `let` of the right side's temporaries, …) is a complete form whose `&body` is
  the REST OF THE ENCLOSING BLOCK, so the restore runs at the block's exit by
  any route (fall-through, `die`, `return`, `last` / `next`).  A list
  `local (TARGETS) = LIST` computes LIST first into a temporary, opens every
  target, then assigns through the targets' places; a GLOB in the list is
  localized by its own glob open, whose value is LIST's element at the glob's
  position (`(p-aref-deref TMP i)`; #4185).  When the statement is the LAST of a
  block whose value is used, that value is the localized target's (#4443) --
  for a bare `local $x` / `local ($x)` / `local @a` too (one undef, the empty
  array: #2742), a list `local ($x, $y)` its targets by context (the list, or
  the last in scalar), and a slice or parenthesised element ASSIGNMENT the list
  assignment's value (the slice's elements in list context, the right side's
  count in scalar: #5253) -- a form emitted ONLY at such a valued tail and
  read through the caller's context (s543j).
  Example: `sub f { local $x = 5 }` lowers to
  `(p-local-cell $x (p-box-for-local 5) $x)` and returns 5.  A static glob
  name is `(p-local-glob "PKG" "NAME" …)`; a STASH glob `*Pkg::` / `*A::B::` is
  the glob named `Pkg::` in main / `B::` in A, and a name the lowering cannot
  read is refused, never guessed.  (Localizing a stash glob does not alias the
  stash today: #4444.)
- **`local TERM OP= V` and `local TERM = LIST or TAIL` are two statements
  (normative, s553f / #6993).**  perl localizes first and applies OP to the
  fresh value (undef): `local $x += 1` is 1, `local $x ||= V` is V, and a V that
  reads `$x` reads the fresh one -- `local $x; $x += 1;`, for every compound
  assignment operator and a scalar, element or dereference target.  A low
  `and` / `or` / `xor` has the ASSIGNMENT as its left side, so the right side of
  the `=` is the list alone, in the context the target gives: `local ($k) = f()
  or die` is `local ($k); ($k) = f() or die;`.  An operand that cannot be named
  twice (`local $h{$i++} .= V`, `local our $x += 1`) is refused loudly.
- **`local` takes ONE term (normative, s543b / #5005).**  `local` binds
  tighter than the comma (perly.y `local term`): `local $a, $b` localizes `$a`
  alone and evaluates `$b`; `local $x = 1, $y = 2` localizes `$x` alone.  The
  comma's right operand is an ordinary expression run INSIDE the new scope,
  after the localization, and as a valued block's last statement it is the
  value by context: LIST = `TERM, TAIL`, scalar / void = TAIL in scalar
  context -- a sub's implicit return by the CALLER's context (`p-caller-ctx`
  under the body's :void regime, like every implicit-return leaf).  A
  parenthesised list `local ($a, $b)` is one term.  The split is
  the statement's own comma, never a parenless list operator's (`local $x =
  join ",", @a`); under a statement modifier, and before a second `local`,
  the whole list stays the operand (residue).  Example: `my $s = do { local
  $/, <$fh> }` is the whole file -- `(let (($/ (make-p-box nil))) (if (eq
  *wantarray* t) (p-flatten-args (list |$/| (p-list-ctx (p-readline $fh))))
  (p-scalar-ctx (p-readline $fh))))`.

**Exception set** — names that keep `defvar` and the dynamic `let`, decided
by name alone (`Pl::GlobalPartition`, the one authority both emitters ask):
everything not word-shaped (punctuation and caret magic — `$@`, `$1`, `$!`,
`|${^WARNING_BITS}|`, …) plus the runtime-owned word-shaped set
`$_ @_ %_ %_args @ARGV $ARGV @ARGVOUT @INC %INC %ENV %SIG` and the sort pair
`$a`/`$b` in every package (`%_` since s548a, #4843: perl forces `_` into
main in every sigil, so `%_` written under `package Foo` is main's hash and a
module's `local %_` is the one its caller's callback reads; an explicitly
qualified `%Foo::_` stays Foo's own, #685). For those a dynamic binding *is* the mechanism
(sort binds the pair; the magic vars are where `local` actually runs hot),
and mixing the two declarers on one symbol is a load-time error in SBCL —
loud, never silent.

**Punctuation names are `main::` everywhere** (perlvar: "forced to be in package
main").  The punctuation SCALARS and the regex arrays/hashes (`$_ $0 $! $, $\
@- @+ %+ %-` …) are runtime symbols exported from `:pcl`, so every user
package (which `(:use :pcl)`) reads the same symbol; since s440 (#498) the
punctuation ARRAYS `@? @! @. @/ @~ @^ @& @% @= @< @>` and the synthesized
`@#` are owned the same way — the compiler emits the bare name and declares
nothing, so `@?` written under `package A` and read under `package B` is one
array.  A per-package `(defvar @? …)` was the old emission and made them two.
Since s446j (#506) that ownership covers **every punctuation container perl
allows, hash and array alike** — measured character by character on 5.40.3,
which takes a punctuation name for every one of these:

```
" $ % & ' ( ) * + , - . / : ; < = > ? @ [ ] ^ _ ` | ~
```

(Only `$^[0]` is a syntax error, because `$^` wants a letter, and `#` starts a
comment.)  The CL-unsafe ones are pipe-quoted on both
sides (``|%;|``, ``|@\||``, ``|%\\|``).  A container the runtime does not own is not
a wrong value but a **dead file**: the read compiles to a bare CL symbol
nobody declared and the load dies before line 1 (a write auto-vivifies through
`p-setf`, so only the read-first spelling shows it).  Two related spellings are
still open: `$$ {EXPR}` — PID magic, a SPACE, then braces — is an element of
`%$` (without the space it is the double deref `${${EXPR}}`, perl's own
adjacency rule), and the WHOLE-container spellings (`keys %$`, `%? = (…)`)
still drop, because PPI lexes `%?` as two operators (task #550).

**A capture promotion is SIGIL-EXACT (normative, s522a, task #3061).**
`$x`, `@x` and `%x` are three variables, and each is promoted to its own
`__file__` cell on its own facts: the "sole declaration in its extent" test
counts declarations of the ONE canonical symbol, never every sigil of the bare
name, because every rewrite the promotion performs keys on the canonical
symbol (`$x[0]` is `@x`'s element).  Example: `my $e = 1; my @e = (5, 6);
sub rf { $e ? $e[1] : 0 }` emits `p-defcell $e__file__0` and
`p-defcell @e__file__1`, and `rf()` is 6 -- it was a whole-file refusal.  The
forced promotion of an oversized extent (F6) takes the same test.

### 2b.2 The declaration forms

| Perl | v2 emission |
|---|---|
| `my $x = INIT;` (boxed) | `(let (($x (make-p-box nil))) (p-my-= $x INIT) …rest…)` |
| `my $x = INIT;` (raw slot, §2.2) | `(let (($x INIT)) …rest…)` |
| `my $i = $i + 1;` (self-ref init) | `(let (($i (p-box-init $i))) …)` — CL `let` inits evaluate in the *outer* environment, matching Perl's "RHS sees the outer variable" rule |
| `my @a; my %h;` | `let` binding to a fresh vector / hash table |
| `my VAR, TAIL;` / `state VAR, TAIL;` (a COMMA after the declarator's operand — a name or a paren list) in VOID position, no modifier | exactly the two statements `my VAR; TAIL;` (normative, s543ab, #5505; `Parser2::_split_my_comma_tail`, before the state prepass and the binder): the declarator binds VAR alone (perl's `(my VAR), TAIL`), so VAR takes every path a plain `my VAR;` takes — a `let`, or the capture promotion when a named sub reads it.  `{ my $n, $s; sub inc { ++$n } }` compiles and `$s` is the package variable.  A valued or modified one keeps the `my-lead` lowering (`let` around the void tail; #5723).  VOID excludes the LAST statement of a unit whose value is used -- an eval text, a `do FILE`, a required file (`Parser2::_unit_value_stmt`: the last document statement past named subs, null statements and `__END__` / `__DATA__`), and the value-position statements inside it: perl answers the comma list there (`eval q{my $p, $x}` is (undef, $x) in list context), so that statement keeps the trailing-declaration refusal (RULED s543ab).  A PROGRAM file's last statement has no reader and is split |
| an expression-embedded `my` (`open(my $fh, …)`, `f(my $t)`) — in a plain statement OR in a declaration's initializer (`my $l = X->n(my $t)`, #3431) OR in the modifier condition of a `return` / `next` / `last` (`return X if (my $t = f())->[0] eq 'r'`, #4304 -- before it the name was ONE package global shared by every sub that spelled it) OR in a `local` statement (`local $H::r = \ my $s`, `local ($a, $b) = (\ my $x, ...)`), an `our` declaration's initializer (s556h, #8655, normative; before it one cell for every execution) | `(p-let (($t :box (make-p-box nil))) <the statement> …rest…)` — let-bound around the statement and the block remainder, so it is FRESH each time the block runs (each loop iteration).  A name the declaration mentions a second time keeps the older path (#3490).  A SCALAR declaration's CHAINED declarator (`my $c = my $d = EXPR`) is one of these (s536d, #4544): `$d` is fresh per execution, and a named sub capturing it is promoted like any other.  An embedded `my` whose name is a lexical of an ENCLOSING scope declares a NEW variable (normative, s536d, #4625 / #3493: `my $in = ""; { my $l = L->new(my $in) }` hands `L->new` an undef `$in`, the outer one stays `""`) -- and when the statement ALSO mentions the name (`chomp(my @env = grep {…} @env)`, `f(my $x = $x + 1)`, `push(my @a, $a[0])`), those mentions read the outer variable (a `my` is visible only after its statement): the declarator is renamed `NAME__shadow__N` (`:why :reread-shadow`) with exactly its binding's later uses, so the let shadows none of them (normative, s536e, #4642).  **The FILE-level veto** (the embedded `my` falls back to the package cell a named sub shares, #199) fires only when a named sub other than the statement's own uses THAT binding (`Pl::Binder::uses_of`; s536e #4641: a sub's own `@d`, another sigil, or a sub defined before the declaration does not veto) |
| a DECLARED REFERENCE `my \$x = REF;` / `my \($a, $b) = LIST;` / `my (\$a, $b) = ...` / `our \@o = REF;` | normative, s545a, task #332: perl DEFINES `my \X` as `\my X` (perlref "Declaring a Reference to a Variable"), so the declaration is lowered as that expression -- the token run handed to the ONE expression lowering in perl's order (the document unchanged), a `my`'s names let-bound as an expression-embedded `my`'s are; the binder reads a declarator's operand through its `\` (`Pl::PExpr::TokenUtils::declarator_operand`).  `\(LIST) = ...`, `\my (LIST) = ...` and `\(my $a, my $b) = ...` are LIST assignments, each element aliased to its referent.  `state \X` / `local \X` (perl's `\state X` / `\local X`, which work) are REFUSED at their statement (not-supported.md ns-declared-refs).  Example: `my \$x = \$p; $p = 4; print $x` prints 4 |
| `our $g = V;` | `(p-defcell $g (make-p-box nil))` hoisted to the section's declarations + `(p-scalar-= $g V)` in place (`defvar` instead for an exception-set name). `our` shadowing a `my` gates to v1 |
| `state $n = 0;` in a **named sub** | native since s277c: the variable is renamed to a per-sub package cell (§2b.3) — `(p-defcell $n__state__K (make-p-box nil))` + raw once-flag `(p-defcell $n__state__K__init nil)` hoisted to the declarations; the statement lowers to `(unless $n__state__K__init (box-set $n__state__K INIT) (setf $n__state__K__init t))` followed by the bare cell as the statement value. One cell per named sub = exactly Perl's named-sub `state` semantics. |
| `state` anywhere else — file level, a loop or bare block, a nested block of a named sub, a map/grep/sort block, an anon sub, expression position; a container `state @a [= LIST]` / `state %h`; a LIST `state ($x, @y);`; a refaliasing `\state @a = REF` | the SOURCE rewrite (normative, s296; containers, lists and `\` since s537b, #314 F-F / #1579): the declaration becomes `do { unless ($FLAG) { CELL = INIT; $FLAG = 1 } CELL }` (no init: the bare cell; a list: each name its own cell) over fresh cells `$x__state__N` / `@a__state__N` and a SCALAR once-flag named after the first cell; a refaliasing `\` moves INSIDE the guard (`\@CELL = REF` aliases once — it stored the reference before).  The nearest CV decides the cells' home: an ANON sub is wrapped `do { my CELL; my $FLAG; sub {…} }` (one cell per CLONE, perl's rule), anything else gets package globals of the declaring package (one cell per declaration site = per single-instance CV).  Example: `for (1 .. 3) { state @a = (1, 2); push @a, $_ }` leaves `@a` = `1 2 1 2 3`.  A string eval reaches these cells by the SOURCE name (s543h, #4821): every eval word whose pad sees the declaration (the prepass's binder of the document as written) carries the cell -- scalar or container -- and an anon sub's wrapper cells ride the alist (the key strips `__state__N`); `state $s = 5; print eval '$s'` prints 5 |
| undeclared globals | swept up at assembly time (`_forward_global_decls`, a text scan over the finished section): every referenced name gets `(p-defcell NAME <fresh container>)` — `(defvar …)` for the exception set — under "Forward declarations"; package-qualified refs get the declaration in *their* package |
| `state $n` cells, promoted lexicals (`__file__`/`__state__`) | the same `p-defcell`, since the renamed name is word-shaped and therefore ordinary |

**A name may be BOTH declared here and `let`-bound in the same section**, and
that is not a contradiction: a `p-defcell` is a symbol macro, which a `let` of
the same name lexically shadows.  So the scan declares a cell for every name it
sees and never asks which role the name plays — under `defvar` it had to ask
(a special proclamation would have turned the section's own `let`s into dynamic
rebinds), and the three approximate answers it used were the `__shadow__` /
`__cond__` / `__emb__` renames, deleted in #291.  The cost is an inert cell for
a name that is only ever lexical here; the benefit is that "is this a lexical
or a global?" stops being a question the compiler has to guess (see also §6.2's
`:my`, the one place the guess survives and is stated instead).

The rest-of-block nesting means scope is structural (review doc §2.3):
reading a `)` closes a scope. At file level the `let`s nest the remaining
*runtime* statements of the section — the hoisted definitions sit outside,
which is exactly why the rename families below exist.

Bookkeeping a consumer can ignore but a debugger should know: every `my`
registers in three sets (`_reg_lex`) — `_let_bound_vars` (scoped, drives
the seam's my-vs-package decisions and the string-eval capture alist),
`_live_lex` (scoped, drives capture *gates*), `_all_lex` (cumulative,
drives the never-defvar exclusion).

### 2b.2a The declaration form carries its CLASS — `p-let` (normative, s466, task #1035)

Since s466 every `my` binding in the table above is printed as

    (p-let ((NAME CLASS INIT . FACTS) …) BODY…)

and `p-let` expands to exactly the `let` the table shows — the class costs
nothing at run time and changes no behaviour; a consumer that ignores it still
reads a correct program, it just loses the information.  CLASS is the
compiler's verdict about what the binding IS, from a CLOSED set (an unknown
class is an error at macroexpansion, CLAUDE.md rule 12 — never a silently
untyped binding):

| class | the binding is | INIT shape |
|---|---|---|
| `:box` | a p-box cell — the general scalar (§2.2), incl. the self-referential init | `(make-p-box nil)`, `(p-box-init …)` |
| `:scalar` | a raw UNBOXED slot holding the scalar VALUE itself — the plain `unboxable` verdict: never aliased, no fixed value family | the lowered init expression |
| `:num` | a raw numeric slot — the B-regime `coerce => num` verdict | `(%pcl-to-number-strict …)` |
| `:str` | a raw simple-string slot — `coerce => str` | `(%pcl-to-string-strict …)` |
| `:str-buffer` | an adjustable fill-pointer string — the S1 append-only verdict | `(%pcl-str-buffer …)` |
| `:array` | a perl array, fresh or copied | `(make-array 0 :adjustable t :fill-pointer 0)`, `(p-copy-array …)` |
| `:hash` | a perl hash, fresh or copied | `(make-hash-table :test 'equal)`, `(p-copy-hash …)` |

FACTS are optional keyword pairs after INIT, from a CLOSED set (an unknown key
is an error at macroexpansion, exactly like an unknown class).  Since s469bg
three are emitted:

| key | value | meaning |
|---|---|---|
| `:perl` | the source spelling, sigil included (`"$x"`) | this NAME is a rename; the perl program called the variable that |
| `:why` | a family keyword (`:exception-global`, `:qualified-global`, `:seam-shadow`, `:reread-shadow`, `:state-cell`, `:spanning`, `:captured`) | *why* the compiler renamed it — the §2b.3 family |
| `:captured` | `t` | a nested anonymous sub's body names this binding: it must outlive the frame (heap, not stack, for a target without native closures) |
| `:lexical` | `t` | **`p-defcell` only** (normative, s548a / #3695): the forward declaration of a name the unit binds ONLY lexically in that package -- a `let`-bound `my` the section-scoped text scan also declares as a cell (#291's dead cell), a promoted lexical's cell (the identity promotion included), a string eval's capture of another package's lexical, or a `state` cell's once-flag -- so the cell is the compiler's, no glob perl makes.  Printed only where no `:why` is: a renamed cell's `:why` is the same mark.  **Run-time meaning:** a cell declared with `:lexical` or `:why` (a promoted lexical's rename) is recorded, when the declaration is the first, in the runtime's lexical-cell table, and the stash view (`keys %Pkg::`, `exists $Pkg::{x}`, `*Pkg::x{CODE}` lookups through the view) leaves it out; any declaration WITHOUT the pair un-marks it, so a name the program also uses as a package variable (`$Pkg::x`, `our $x`, an unqualified global use the Binder resolves to the package) keeps its glob.  The decision is the Binder's (`names_package_var`: the globals the WALK's references resolve to plus the `our` bindings -- never a global a compiler `resolve()` query minted; `declares_lexical`, which also answers for the names of a signature sub the v1 seam lowers whole, #6724), never a text scan.  Example: `package Foo; sub f { my ($ok) = @_ }` → `(p-defcell $ok (make-p-box nil) :lexical t)`, and `keys %Foo::` is `f` |

`:perl`/`:why` come from the compiler's own RENAME MANIFEST, recorded at the
moment the rename is minted — **never re-derived from the suffix text**, which
is what a consumer would otherwise have to do (and what §2b.3 used to leave it
to).  The manifest is complete for the families that bind a `let`: in the
perl-tests corpus 129 of 2 214 `p-let` entries are renames and every one
carries the pair (119 `:exception-global`, 7 `:seam-shadow`, 3 `:state-cell`).
The other two families promote to a package CELL (`p-defcell`), which is not an
entry and carries no facts — `:captured` reaches emission for those on `p-sub`
instead (§5.1).

`:captured` is the compiler's capture VERDICT and is conservative in the OVER
direction: it is a scan of the closure body's text, so a name a nested sub only
mentions in a string can carry it.  Over-reporting is the safe direction for
every consumer (heap-allocating a binding nothing captures is merely wasteful;
missing one is a dangling reference), and it is why the key is not narrowed to
the veto the compiler acts on.  That veto -- when a captured scalar's slot is a
BOX -- is the capture plus a write the closure body may do to the variable; an
ALIASING LIST that names it is one (normative, s555s, #7621): `for ($o) {...}`,
`EXPR for $o`, `map { ... } $o`, `grep { ... } $o`, and a `substr` / `vec` of it,
or a ternary's arm, as a call's argument.  Example: `my $o = ""; my $f = sub {
$_ .= "x" for $o }; $f->()` leaves `x` in `$o`.  `for my $i (0 .. $o)` reads it.

Reserved and not emitted: the provenance flag (`:proven` / `:declared`, task
#1034).  **An absent key means "not stated", never a default** — the compiler
omits what it did not prove, so a present key is a promise and a missing one is
silence.

No SBCL type declaration is derived from the class: the
runtime runs at `(speed 3)`, where a wrong declaration is undefined behaviour.
The compiler prints every `my` binding through ONE printer (`Pl::Parser2::_decl_entry`
/ `_decl_let`); `PCL_IR_PLAIN=1` prints the pre-s466 `let` spelling, a
verification switch whose only use is proving a change touched nothing but the
syntax.  **Its output is for COMPARISON, not for running**: the `p-sub` facts
plist is a POSITIONAL slot, so the plist-less form the switch prints does not
load on the runtime that expects it.  That is the price of an unambiguous
lambda list, and it costs nothing — the only consumer is a byte-diff against a
tree that predates the step.

**Sub PARAMETERS carry the same class.**  A parameter of the signature fast
path is a declaration too — the sub's own binding of the caller's value — so
since s469bg each `p-raw-params` entry is `(NAME CLASS)` with CLASS from the
same closed set and the same `_slot_class`:

```lisp
(p-raw-params (($a :scalar) ($b :scalar)) BODY…)
```

The class is ignored at run time; the binding is the raw incoming argument
either way.  Every parameter class in the perl-tests corpus is `:scalar` today
and that is a fact about the ANALYSIS, not a placeholder: the B-regime freeze
verdicts (`:num`/`:str`) exclude parameters by construction, because a
parameter's initial value is caller-bound and not a wrappable write.

**A `p-sub` carries a FACTS PLIST** — see §5.1.

### 2b.3 The rename families

All renames happen **at the PPI token level, before lowering**
(`set_content` on the parse tree), so the native path, the v1 fallback
seam, and every analysis pass see the new name with no further plumbing.
Numbering comes from per-file counters iterated in **sorted order** —
hash-order iteration once made the numbering nondeterministic per process,
churning the module cache. Every rename preserves one Perl visibility
rule: in `my $x = $x + 1`, the RHS reads the *outer* `$x`.

**A declaration's rename rewrites EXACTLY its binding's uses** (normative,
s539b, 1c port 4): the declarator token takes the new name and so does
every use `Pl::Binder::uses_of` records for that binding -- perl's pad,
positional (`Pl::Parser2::_rename_binding`; the state cells, the exception
partition, the re-read and the seam shadows).  So the declaring statement
reads the outer variable, a nested or a later same-name declaration keeps
its own uses (#296-B2), a loop or condition head's `my` covers its whole
compound and a foreach list runs outside it (#297), and a use is rewritten
as it is spelled: a Symbol keeps its access sigil, `$#x`, the name inside
a `${x}` brace, interpolated text (a scalar deref with a subscript,
`"$$x[0]"`, is the scalar's use, #4921; a whole hash in an interpolation's
CODE, `"@{[ %h ]}"`, is the hash's, #4822), a one-token signature's default.
A use the rewrite cannot reach, or a scope the binder does not hold whole,
is a compile-time die (rule 12) -- never a use left on the old name.  The
span pass and the capture promoter rename the DECLARATOR alone and rewrite
the uses themselves (qualified in a later section, §2b.4).  Example:
`my $a = [1, 2]; { my $a = 'x'; } print "$$a[1]"` prints `2` --
`$a__excl__0` in both of the outer binding's places, the inner block's own
`$a__excl__1`.

| symbol shape | family | meaning |
|---|---|---|
| `$x__file__N` | v2 file-cell promotion (W5/W10) | a file lexical that must be visible outside the `let`s — because a named sub captures it, because the arguments of a **`use` / `no` line** reference it (a `use` line IS a BEGIN block: `my $n; use M hook => sub { $n++ }`, normative, s556h, #8622), because a **BEGIN/END scheduled block references it** (their `p-BEGIN` forms live in the definitions stream, outside the runtime `let` chain — s295c, source-position interleaved since s300b: `my $x; BEGIN { $x = 5 }` / END-cleanup idioms), or because it spans a `package` boundary — promoted to a package-level CELL (the `our` shape: p-defcell + `p-scalar-=`, no `let`). The fresh name is the whole point: declaring `$x__file__0` cannot disturb an unrelated `let $x`. **WHEN THE NAME IS FRESH** (amended #470): the compiler keeps the ORIGINAL name — `p-defcell $x`, the *identity* promotion — exactly when the file both declares that variable once (`my`/`state`; counted PER CANON since #6041, s546b -- `$x`, `@x` and `%x` are three variables and three CL symbols (#3061), so another sub's `my ($tab)` does not make a file `my %tab` "declared twice"; the scalar SPAN path still counts the bare name over every sigil, a stricter reading that costs only the mangle) *and* never spells the package variable of the same canonical name (`$Pkg::x`, `$::x`, `our $x`, a qualified interpolation `"$Pkg::x"`, a `*Pkg::x` glob) *and* the name is not in the EXCEPTION partition (`$a` `$b` `@ARGV` `%ENV` …: the proclaimed special itself -- s536e, #4547, `Parser2::_own_name_cell_ok`, the one reading for the span and capture promotions). Then no `let $x` and no other spelling of the cell exists, and keeping the name is what makes interpolation, `${x}` and string eval resolve to it. Any of those spellings present, the name is mangled — a translator reading `p-defcell $x` may assume the lexical IS that package variable's only user; reading `$x__file__N` it must not. **PER UNIT** (normative, #2633): identity is a PROGRAM-unit privilege.  In every other compilation unit — an `eval STRING` or `do FILE` (eval mode), a `use`/`require`d file or a `--extension` artifact (module mode) — the unit shares its packages with the program and with other units, so the promotion takes the mangle even when the identity condition holds, and `N` counts from a UNIT BASE: `1000 * (1 + n)` with `n` = the first 52 bits of MD5(unit source text) (`Parser2::_unit_cell_base`; the program counts from 0).  The width is normative: a base collision between two units of one package that promote a same-named lexical is a SILENT shared cell, and generators mint thousands of eval texts with the same captured names — 52 bits makes that ~1e-8 at 10,000 units, where 30 bits gave ~5 %.  The arithmetic is exact (integer, < 2^62); a perl whose IV is narrower than 64 bits keeps the 30-bit base `(first 8 hex digits) mod 10^9`, exact in an NV.  The base is a function of the TEXT, never a path, so the eval and module caches stay keyed by text; all cells of a unit share it, so the `__file__N` ordering rules inside a unit hold.  Identity remains only as the FALLBACK where the mangle path refuses (a container with a later naming/dynamic string eval — task #2641; a container spanning a package boundary takes the mangle since s537b) — e.g. `eval q{ my $n = 1; sub ea { $n } }` emits `p-defcell $n__file__1996089668124423000` and two such evals with different text are two variables |
| `$Pkg::x__file__N` | v2 spanning refs (W10) | uses of the above from *later package segments* — package-qualified so their section's reader (sitting in its own package) reaches the declaring section's cell |
| `$x__shadow__N` | v2 seam-shadow rename (W8.5); the re-read rename (s536e, #4642) | `:seam-shadow`: a `my $x` *inside a block that lowers through the v1 seam* (`map { my $x = … }`, `do { my $x … }`) while an outer lexical `$x` is live.  An array or a hash too (`@a__shadow__N`, normative, s552b, #6643: `my ($self, @args) = @_` in an anonymous sub under a live `@args`; refused "non-scalar" before), through the container blocker the exception rename uses; a `${x}` / `$#{a}` CODE brace of the name in the block keeps the refusal (`brace-deref`, not-supported.md `ns-seam-shadow-brace`), and a refusal drops the STATEMENT being lowered (announced; a perl-shaped run-time die at the site), never the whole file. Unrenamed, the seam's defvar-based handling would write through the outer variable (the v1 bug); renamed, the inner block gets its own unique cell.  `:reread-shadow`: an expression-embedded `my` whose own statement mentions the name again (§2b.2) -- a `let`-bound lexical under the fresh name.  One counter numbers both; the eval capture alist strips the suffix |
| `$x__cond__N` | v2 poisoned-condition rename (W8.5) | `if (my $x = …)` / `for (my $x…)` where the *same bare name* is also used outside the construct as a package global. The construct's lexical takes the fresh name so the global keeps `$x` and gets its forward defvar |
| `$x__emb__N` | v2 embedded-`my` rename (W8.5, #265) | an *expression-embedded* `my` **inside a named sub** (`++my $x->{k}`, `open my $fh, …`, `… if my $x = …`) whose bare name is also mentioned by another named sub in the segment. Unrenamed, the let-hoist refuses the decl (it cannot tell that other sub apart from one sharing a file-level cell) and the `my` writes the package GLOBAL — persisting across calls. Renamed, the sub gets its per-call `let` AND the global keeps `$x` and its forward defvar |
| `$x__file__N` from an embedded `my` | v2 file-cell promotion (s501b, #2534) | an *expression-embedded* `my` at file or block level (`open(my $h, …)`, `read($fh, my $buf, N)`, `pipe(my $r, my $w)`) **captured by a named sub** is promoted exactly like a statement-level captured `my`: renamed `$h__file__N`, published as a package cell before its statement, and only its declarator is renamed inside that statement (perl introduces the name after the statement).  Every same-name embedded `my` in another block then keeps its own `p-let`.  Before this, the captured decl fell to the embedded-`my` veto — ONE forward-defvar'd global for the name — and every sibling `open(my $h …)` re-opened the sub's handle (perl `1 5 5`, PCL `1 0 5`).  The identity case and a decl with a later string eval naming it decline (they keep the veto path's single cell) |
| `$x__excl__N` | v2 exception / qualified-global rename (#296, #3080) | a `my`/`state` of an EXCEPTION-set name (`$a`/`$b`/…, a proclaimed special a `let` would rebind dynamically) -- or, since s514b, of a name the file ALSO spells package-QUALIFIED (`$Foo::x`, `@main::a`, `$#Foo::a`, interpolated too): in CL package Foo `$x` and `Foo::$x` are ONE symbol, and a `let` of it would shadow the global the qualified spelling must always reach (normative: **a package-qualified variable is never a lexical**).  `:why :exception-global` / `:qualified-global`. |
| `$x__lex__N` | v1 closure-capture rename | v1's fix for defvar-poisoned closures: a block `my` captured by a nested sub becomes a fresh, never-defvar'd name so its `let` stays truly lexical. Appears in v2 output too, inside seam-lowered map/grep bodies |
| `$x__state__N` (+ `…__init`) | v2 state cells (s277c) | a named sub's `state` variable promoted to a per-sub package cell + raw once-flag (see the declarations table above); same blockers as the other renames |
| `$state__<sub>__<name>__N` (+ `…__init`) | v1 state cells | same idea, v1's spelling — seen in v1-dialect files |
| `--anon-block-N--` | both | hoisted anonymous-block functions (block-form prototype args: `first { … }`, `sort` comparators via the seam) |
| `--pcl-if-ret--N`, `%_args`, `$state…` | both | compiler temporaries; never user-visible names |

For a translator the practical takeaway is reassuring: **renames need no
special handling**. By the time the tree reaches you, a renamed variable
is just an ordinary variable with an unusual name — read its kind off the
emitted shape exactly as for any other name (§2b.2): `__file__` cells are
defvar'd package vars; `__cond__`/`__emb__`/`__lex__` are `let`-bound lexicals;
`__shadow__` is whichever the lowering path produced (observed: the v1
seam emits it as a defvar'd cell — sound *because* the name is unique).
The suffixes matter only for mapping output back to source (strip
`__family__N` to recover the Perl name).

### 2b.3a The EXTENT of a promoted `my` — `p-my-cell` (normative, s543ab, task #2644)

A promoted `my` (`$x__file__N`, `:captured`) is ONE global cell per
declaration, while perl gives every EXECUTION of a `my` its own variable.
The two agree only where the declaration executes once with its helpers
created once (a program's file level, the static-variable block, a named
sub's "will not stay shared" first instance).  Where the helpers that read
the cell are themselves created per execution, the compiler marks the cell
FRESH (`Parser2::_fresh_cell_kind`, decided once in `_promote_captured` from
the capturers it already collected):

- **`block`** — a block-extent `my` whose EVERY capturer is a `my sub`
  (perl clones a lexical sub per execution of its scope).  The declaration's
  run position is `(p-my-cell ((CELL FRESH-CONTAINER) …) BODY…)` around its
  own assignment (with or without an initialiser) and the rest of its block:
  each execution installs a fresh container; on exit a NESTED execution (the
  same declaration live further up the stack: a recursion) restores the box
  it displaced, the OUTERMOST execution leaves its box in the cell (a
  reference to the `my sub` taken inside, called later, reads that
  execution's variable).  A named sub or a BEGIN / END block among the
  capturers keeps the define-once cell (docs/not-supported.md
  ns-will-not-stay-shared).
- **`unit`** — a top-level `my` with no initialiser in a NON-program unit
  (`do FILE`, eval STRING, module): the same text compiled again is a new pad.
  A bodiless `(p-my-cell ((CELL FRESH-CONTAINER)))` follows the cell's
  `p-defcell` at the section head, so each LOAD of the unit creates the
  variable before the unit's BEGIN blocks run in source order (a BEGIN that
  writes it, directly or through a sub, keeps what it stored).  The program
  unit runs once and is unchanged.

Example: `sub walk { my @acc; my sub put { push @acc, @_ } put($_[0]);
walk($_[0] - 1) if $_[0]; put(-$_[0]); "@acc" } print walk(2)` prints
`2 -2` (perl) — the body is `(p-my-cell ((@acc__file__1 (make-array 0
:adjustable t :fill-pointer 0))) …)`, and the inner calls' `@acc` are their
own.  What stays: two references to a `my sub` taken in two executions read
ONE variable (the last outermost execution's) — #5720.

### 2b.4 The guard rails (when renaming refuses)

Renaming by token rewrite is only sound when the rewrite can *reach
every use* (since 1c port 4 the binder names every use of the binding,
§2b.3; several blockers below date from the region walk and refuse shapes
it could not reach -- #4922 lists the ones the binder made unnecessary).
Each pass checks blockers (`_shadow_rename_blocker`,
`_scan_lex_facts` disqualifiers) and, on any hit, refuses the file with
a hard `Parser2 TODO:` error rather than renaming unsoundly (before the
E4.1 flip these conditions gated the file to the v1 pipeline; v1 is
gone, so a refusal is now terminal):

- **Interpolated uses** — `"$x"`, `/$x/`, heredocs: the name lives inside
  a quote token the Symbol walk can't rewrite.
- **Brace-deref** — `${x}`: same reason — for the passes that still walk
  Symbols only.  The *spanning* rename resolves and rewrites this shape
  since s363 (#264): one helper (`_brace_name_refs`) answers "which
  canonical variables does this node mention that way" for both its
  detector and its rewriter.
- **Shadowing / multiple declarations** of the bare name: a single
  positional rename would merge distinct scopes.
- **Array/hash family sharing the bare name** — `@x`, `%x`, `$#x`,
  `$x[i]`, `$x{k}` are *different variables* whose element-access tokens
  share the `$x…` spelling.
- **A self-referential chained `my`** -- `my @a = my @b = (... my ...)` refuses only when a declarator (`my` / `our` / `local` / `state`) sits at the initializer's OWN level; one inside a nested block of it (`do { }`, `map { }` / `grep { }` / `sort { }`, `eval { }`, `sub { }`) is scoped there and does not refuse (s520a, #3404, `_elems_declare_at_level`).  A `my` at the initializer's own level (`my @c = my @d = (3, my $q = 4)`) is an expression-embedded `my`: the #3431 let binds it around the declaration and the chain lowers inside it (s521d, #3452); what still refuses is a name the initializer READS (`my @a = my @b = (@a, 3)`: perl reads the OUTER @a), a vetoed name, and `our` / `local` / `state` there.  Example: `my @n = my @t = (1, do { my $x = 2; $x })` gives `@n` = `@t` = `(1, 2)`.
- **String `eval` in scope** — *narrowed (s294/295)*: a renamed cell is
  made reachable by its original source name (the alias rule + span
  pairs, §9.1), so string eval alone no longer refuses a rename. What
  still refuses: a **container** (`@x`/`%x`) promotion with a post-decl
  string eval (only scalar cells are aliased today), and a renamed decl
  **nested inside an outer `my` of the same bare name** (the site
  alist's let-bound pair precedes the global in resolution order, so
  the deeper cell could never win the by-name lookup). The `cond`
  family no longer refuses (s363, #254 B-i): `$x__cond__N` is
  let-bound, and `_eval_lexical_alist` strips `__cond__N` like the
  other let-bound suffixes. `state` keeps the blanket refusal — see the
  three-route rule below.
- **`state`** — its per-instance semantics run through the separate
  `state_var_renames` machinery; token-renaming would bypass it.

**The three-route eval-visibility rule (s363/s364, normative).** Which
mechanism makes a renamed cell reachable from a string eval under its
original source name decides whether a rename may waive the string-eval
refusal (`eval_ok`):

1. A **let-bound** rename (`__lex__`, `__shadow__`, `__cond__`) is
   carried by the eval-site alist; `_eval_lexical_alist` strips the
   suffix to recover the key, and the pair exists only while the
   binding is in scope — so an eval inside the construct sees the
   lexical and one outside sees the global, matching perl.
2. A **defvar'd package cell** (`__file__` span/capture promotions) is
   reached through the alias rule (`p-alias-eval-cell`) plus the
   cross-package span pairs (§9.1) -- whichever way the declaration is
   spelled: `my $x`, `my ($x)`, `my ($x) = LIST`, `my ($x, $y)` (s555m,
   #7425: the one-name list in a module was refused whole).
   IDENTITY promotions (one declaration file-wide, the cell keeps the
   source name) publish their pair as well (s501b, #2285): the eval
   compiler learns that a name is LEXICAL only from the capture list, and
   the package-switch requalifier answers "lexical" for any capture-list
   name — so `eval 'sub { package Other; $c->() }'` calls the caller's
   `my $c`, never `$Other::c`.  Since s543h (#2630) EVERY segment-extent
   capture-promoted scalar (identity, the #2633 mangle, the #470 mangle of a
   name the file also spells qualified) is published -- to exactly the eval
   words whose pad sees its declaration (`Parser2::_publish_eval_cell`, the
   binder's answer), and the program unit drops its alias.
   So is a segment-extent CONTAINER whose name is declared more than once in
   the file (normative, s556h, #8660: `my %seen` at file level, another sub's
   own `my %seen` and an `eval EXPR` refused the file); the pair is part of
   the eval's capture list, which is in the eval cache's key.
3. A cell reachable by **neither** mechanism keeps a hard refusal:
   BLOCK-extent container promotions with a post-decl eval that may name the
   variable.  (`state`'s source-rewrite cells are published per eval word
   since s543h, #4821.)

A new rename family must decide which of the three it is before it may
pass `eval_ok`.

Where no rename applies and the capture would misbehave, the same
conditions exist as hard *gates* (`_check_sub_captures`,
`_check_my_spanning`, the block-form-arg capture gate): the file is
refused with an error naming the condition. (Pre-E4.1 these routed the
file through v1's defvar model; that fallback no longer exists.)

**What "a sub captures a lexical" means (normative, s533d, 1c port 2).**
The capture gate, the promoter and the nested-sub hoist ask ONE question
(`Pl::Binder::captures_name`): does a use inside the sub -- body and
signature, positional like perl's pad -- resolve to a lexical declared
outside it?  A `my` is visible from the statement after its own, so a sub
written BEFORE a file `my $x` reads the global `$x` (no capture, no
refusal), and a `my` nested in a call's argument list shadows for the rest
of the sub.  The one conservative extension is the STRING-EVAL rule: a
literal text (a quote, a heredoc, qw) inside the sub that names a lexical L
counts as a use of L exactly when some string eval (`eval EXPR`, `s///ee`)
runs inside L's visible range -- the text may reach that eval, which can
see L.  Example: `my $w = 2; sub src { '$w + 1' } sub run { eval $_[0] }`
promotes `$w` (src mentions it, run's eval sees it), so `run(src())` is 3.

**What "a lexical spans a section" means (normative, s535a, 1c port 3).**
A `my` binding (any declarator position: a statement's lead, a chained `my
$S = my $F`, an expression-embedded `open my $fh`) declared in one top-level
section is promoted to a `__file__` cell (`:spanning`) exactly when a use of
THAT binding — perl's pad, positional, interpolation, heredoc bodies and
`${x}` included — lies in a later section, or when a literal text there names
it under the string-eval rule above (`Pl::Binder::spans`).  The rename then
rewrites exactly the binding's uses (`Pl::Binder::refers_to_decl`): a nested
shadow, a loop-head `for my $x`, a later same-scope `my $x`, an `our $x` and
a signature parameter keep their own names.  A container inside a LIST
declaration (`my ($u, @v)`) is promoted like a single-container `my @v`
(identity only, s536e #4543); a use inside the DEFAULT of a one-token
signature (a `Token::Prototype`, #455) is renamed in the token's text, each
part's default re-parsed, never a parameter name (s536e #4545 -- the capture
promoter and the `our` requalifier rewrite it the same way); an
EXCEPTION-partition name (`my $a`, `my $b`, `my %ENV` …) never keeps its own
name as the cell, because that symbol is the special sort and the runtime
bind (s536e #4547: `my $a = "y"; package Q; print $a` reads the lexical).
**A spanning CONTAINER is promoted binding by binding, like a scalar**
(normative, s537b, #4661 #4662): under its own name when its declaration is
the canon's only one file-wide, the name may be its own cell and the unit is
the program; otherwise the MANGLE `@x__file__N` / `%x__file__N` — the
declarator renamed alone, the declaring section's later uses bare, the later
sections' qualified (`@Pkg::x__file__N`, interpolated text included).  That
covers an exception-named container (`my %ENV`), a canon declared more than
once (a nested `my @a` keeps its own `let`), and a chained or embedded
container declarator (`my @c = my @d = …`, `push(my @e, …)`), whose
statement publishes the cell.  Example: `my @ARGV = (1); package Q; print
"@ARGV", scalar(@main::ARGV)` prints `10`.  A spanning binding the renamer
still does not promote (a `${x}`-braced spelling, a block-form section)
refuses the file (`_check_my_spanning`), and a use the rewrite did not reach
dies (rule 12).
Example: `my $S = my $F = 0; package T; sub g { ++$F }` promotes `$F` too
(#4425), so `T::g()` increments the file's `$F`.

**A `state` cell's home is the DECLARING package (normative, s536e, #4541).**
An unwrapped state cell (`$x__state__N`: the file CV or a named sub) is
defined where its declaration sits; a use the binder places in ANOTHER package
-- a later `package NAME;` section, a `package NAME { }` block, an in-block
`package` statement -- is spelled `$DeclPkg::x__state__N`.  Example: `state
$st = 1; package Foo; sub g { ++$st }` increments the file's `$st`.

## 3. Coercion — the heart of Perl semantics

Every op coerces its operands itself. The three canonical functions:

### 3.1 `to-number` (numification)

| input | result |
|---|---|
| number | itself |
| box | its value, numified (cached) |
| `undef`, `nil` | 0 |
| host boolean true | 1 |
| `+p-yes+` / `+p-no+` (a Perl boolean, #3242) | 1 / 0 (no parse) |
| string | leading-numeric-prefix parse, below |
| array | length |
| hash | key count |
| anything else | 0 |

**The number in a string has ONE reader, `%p-scan-number`** (normative,
s555w, tasks #7816 #7819).  It skips perl's isSPACE characters -- space, `\t`
`\n` `\v` `\f` `\r` (`+p-isspace-chars+`), never a Unicode space -- then takes
an optional sign and the longest prefix that reads as integer / float /
scientific notation (an `e` without digits is not part of it) / an Inf or NaN
spelling, any letter case.  It answers what kind of number, where it starts
and ends, and WHOLE: only isSPACE follows.  Digits are ASCII's.  Everything
that asks a string for its number asks it: `parse-perl-number` (`"3rd"` → 3,
no number → 0; perl warns on trailing garbage, PCL does not),
`looks-like-number` (WHOLE, or `"0 but true"`), a subscript, `++`, a range
bound, the operand kind of a bitwise operator, `Scalar::Util`'s and `POSIX`'s
shims through `builtin::looks_like_number` / `builtin::read_number` (PCL's
own names).  `hex` and `oct` read digits of their own radix: `oct` skips
isSPACE first, `hex` does not, neither takes a sign, one `_` may stand between
digits.  Unary minus of a string follows perl's order: a word gives `-word`,
`+x` gives `-x`, `-x` that is no number gives `+x`, all else is arithmetic.
A range of strings is numeric when both look like numbers and the START has
nothing behind a leading `0`.

### 3.2 `to-string` (stringification)

Strings pass through; boxes stringify their value (cached); `undef` → `""`;
integers print exactly; floats print in Perl's `%.15g`-equivalent shortest
form (`0.5` not `0.5d0`; integral floats print without `.0`); references →
`"TYPE(0xADDR)"`; blessed references → `"Class=TYPE(0xADDR)"`.

**A string VALUE is shared by every copy, so nothing writes into a string a
reader can hold** (normative, s507p, task #2111).  `to-string` answers a
string argument itself, and a scalar store, an array slot and a hash KEY keep
the object they are given.  A writer that grows text in place owns a PRIVATE
buffer that no scalar holds: an in-memory filehandle (`open $fh, '>', \$buf`,
every writable mode) appends to its own buffer and puts a magic cell of kind
`:memfh` in `$buf`'s box, whose getter answers a SIMPLE-STRING snapshot (taken
once after each write) and whose setter stores the assigned value plainly (the
handle's next write adopts the scalar's text again; `close` leaves the last
snapshot as a plain value).  A `<` handle reads the scalar's current text.
Example: `print $fh "a"; my $c = $buf; $k{$buf} = 1; print $fh "b"` leaves
`$c` and the key `"a"` and `$buf` `"ab"`, as in perl.

**An in-memory handle's scalar holds OCTETS and the handle has a LAYER**
(normative, s550b, task #6240).  The layer is a file's: open's mode suffix
(with the `use open` defaults; a layer no name answers to fails the open,
ENOENT), a later binmode, read by the same splitter (`%p-split-open-mode`,
`%p-layer-ef`).  A write puts the octets the layer gives: under no layer /
`:raw` / `:bytes` a character below 256 as itself -- the handle is a BYTE
handle to `%p-byte-stream-p`, so a perl print of a wide string writes the
whole string's UTF-8 and warns `Wide character in print` as on a file --,
under `:utf8` / `:encoding(UTF-8)` a character's UTF-8, under another codec
its encoding (PERLQQ `\x{HHHH}` for one it cannot map); a read decodes them;
tell / seek count octets; get_layers reports `scalar` plus the spelling;
sysread / syswrite there are undef with `$!` = EBADF (no descriptor).
Example: `open $fh, ">:encoding(UTF-8)", \$b; print $fh "\x{2665}"` leaves
`$b` the three octets e2 99 a5.  Not applied, as on a file: `:crlf` (#139);
perl's `:encoding()` layer buffers until close / flush, PCL writes at once.

**`.=` on a long string appends in place, behind the same kind of cell**
(normative, s507p, task #2115).  When `.=` on a scalar box, a hash or array
element or a deref element (`$h{k}`, `$a[i]`, `$r->{k}`, `$r->[i]`, `our $g`)
produces a string of at least 200 characters, the text moves into a PRIVATE
adjustable buffer that grows geometrically, and the box holds a magic cell of
kind `:strbuf`: reads answer a simple-string snapshot taken once after each
append, a write of the scalar stores plainly (the cell is gone), `length`
reads the live buffer of a `:strbuf` or `:memfh` cell without a snapshot — of a
scalar and of a hash / array element alike.  So do the readers that keep
nothing (normative, s513c, task #2881): `substr`'s extraction (2 or 3
arguments) and a single `m//` without `/g` read a `:strbuf` cell's buffer in
place — the match record keeps a DISPLACED view of the scanned text, which is
FROZEN by the write rule below; an element reaches them as its
slot box through `%p-peek-helem` / `%p-peek-aelem` (compiler macros on
`p-length`, `p-substr`, `p-=~`).  The readers that ask only WHAT the scalar
is answer without a snapshot too (normative, s532d, task #3830): `defined` is
true (a compiler macro on `p-defined` peeks an element), a reference to it is
SCALAR and never REF, and `scalar()` -- every `($)` prototype slot -- answers
the box itself, which aliases it as perl's `scalar` does (`sub f { $_[0] .=
"Z" } f(scalar $$r)` appends to `$$r`).  The readers that answer a number or a
truth value do so as well (normative, s553b, task #6789): the truth test, `!` /
`not`, `eq ne lt gt le ge cmp`, `index` and `rindex` read the buffer in place, of
a scalar and of an element (`$h{$k}`, `$a[$i]`, `$r->{k}`, `$r->[$i]`); an
overloaded or tied operand keeps its own path.  `$$r` of such a scalar answers its
BOX, as a variable read does.  `read` / `sysread` with OFFSET equal to the length
of the text is an APPEND to the buffer (task #6780).  A whole FRAME that leaves
with such a scalar (`sub add { $buf .= $_[0]
}`) answers a LAZY copy (task #6781): a fresh box whose own `:strbuf` cell is a view
of the text as it stands at the leave, so a later append does not show in it, a
write to it does not reach the buffer, and a value nobody reads copies nothing.  An
element of a returned list is copied at once.  Every other reader takes the snapshot.  A
shorter result is the plain concatenation.  perl's order holds: the place's
index / key operand is read FIRST (once — a variable as a value snapshot when the
right side could change it: `$a[$i] .= ++$i` appends to `$a[0]`), then the right
side runs, then the element's current value is read and appended.  ONE
divergence remains: when the right side DELETES the element or replaces the
whole container, perl appends to the detached element (the hash stays empty,
the array keeps its new contents) while PCL, whose raw elements have no
detachable cell, re-reads the slot and stores into the live container.  No runtime store is
trusted to copy: a raw lexical slot retains a value with a plain SETF, so a
buffer that a scalar held directly could be kept by one.  Every RETAINING
store still keeps a SIMPLE string (`make-p-box`, `box-set`,
`%p-storable-raw`, the hash-key helper `%p-hash-key`, `bless`): a non-simple
string reaching one is copied, and `PCL_STRBUF_AUDIT=<file>` logs each such
copy with its caller (a producer that hands out adjustable strings costs a
copy at every store -- readline did until s507p).  Example: `$h{k} .= "ab"
for 1 .. 200000` is linear; `my $c = $h{k}; $h{k} .= "x"` leaves `$c`
unchanged.

**A write into PART of a long string edits that buffer in place** (normative,
s555j, tasks #6780 #6591).  The writers are the 4-argument and the lvalue
`substr`, `chop`, `vec(...) = `, and `read` / `sysread` at any OFFSET; the target
is a scalar box holding a `:strbuf` cell, or a plain string of at least 200
characters whose LAST store was itself a partial write: it is ADOPTED as the buffer
without a copy.  The first partial write of a plain string, a shorter string, a
number and a tied, magic or blessed scalar take a new string through `box-set`, so
one edit costs no buffer and a tie counts one FETCH and one STORE.  The buffer is a WINDOW over a data vector:
a cut at the front or the end only moves the window; any other edit writes the
new characters and moves the shorter side.  A result under 200 characters is a
plain string again, and a window holding less than a quarter of its vector moves
to one of its own size, so a kept rest never pins more than four times its text.  THE ONE WRITE RULE: whoever keeps characters of the vector
without copying them (the match record, a lazy copy, the other holders of an
adopted string) FREEZES them, and a write to a frozen character moves the text to a
vector of its own first.  A plain simple string is therefore still a value that
nobody writes.  Example: `my $t = $s; substr($s, 0, 4, "") while length $s` is
linear and leaves `$t` whole; `$s =~ /(b)/; substr($s, 0, 1) = "Z"; print $&`
prints the old text.
`vec` and the byte readers of `use bytes` (`length`, `substr`) ask whether a
string holds a character above 255.  A buffer remembers how far it was found to be
bytes, and every writer keeps that mark right; for a plain string of 64 characters
or more the answer (its octets, when it is wide) is remembered for the last eight
strings asked about; for a str-buffer slot's text it is how many characters were found
to be bytes, which stays true because that text is only appended to.  So a loop of byte reads scans the text once.  In
`vec(S, OFFSET, BITS) = EXPR` the right side runs FIRST, as for `substr`.

**`%.15g`'s style switch is the exponent of the ROUNDED value, and it must be
computed exactly** (normative, s473d).  C uses the exponential style when the
decimal exponent X of the value *after rounding to 15 significant digits* is
`< -4` or `>= 15`.  Two traps, both of which cost PCL a divergence (#1012):

* deriving X from a logarithm is wrong AT the powers of ten — `log10(1e15)` in
  double is 14.999999999999998, so `1e15` printed `1000000000000000` where
  perl prints `1e+15`.  Correct the log's answer against exact powers of ten
  (one comparison), or compute the digits directly.
* the ROUNDING is part of the rule: `999999999999999.9` rounds to `1e15` and
  therefore prints `1e+15`, while `999999999999999.0` prints its own digits;
  at the other end `9.999999999999999e-5` rounds to `1e-4` and prints
  `0.0001`.  A host's `~E`-style formatter may not renormalise a mantissa that
  rounds up to 10 (SBCL's does not — it gave `10e+14`), so build the mantissa
  from the exponent you computed.

The same reading serves `sprintf "%g"` with its own precision.

**A float conversion keeps the SIGN OF ZERO, and `#` keeps the point**
(normative, s543z, task #1475): `%f %e %g %E %G %a` of a negative zero (a
double -0.0, as `0 * -1.5` or an underflow makes; an integer `0 * -1` is +0)
print `-` (`%g` -> `-0`, `%.1f` -> `-0.0`), while `%d`, `%s` and
stringification print `0`.  The `#` flag keeps a decimal point in the
mantissa of `%f`, `%e` and both forms of `%g` even with no digit after it
(`%#.0g` of 12345.6789 -> `1.e+04`, `%#g` of 233526.67 -> `233527.`).

**The 15th digit rounds HALF-TO-EVEN on the EXACT value of the double**
(normative, s500p #2510), as glibc's printf does: `26.72662353515625` (exact
in binary) prints `26.7266235351562`.  A host formatter that rounds a tie
half-away (SBCL's `~F`) prints `...563`.  PCL computes the digits as
`round(M * 2^E * 10^K)` over integers (`%p-scaled-round`).

**The residue a host without an IV/NV distinction keeps:** perl holds an
integral *arithmetic* result as an IV and prints its digits, while the same
value written as a float literal is an NV and goes through `%.15g` — `1e14*10`
is `1000000000000000` and `1e15` is `1e+15`.  PCL has one representation for
both and prints both as `1e+15`; its pure-integer arithmetic stays exact, so
`1000000*1000000000` still prints its digits.  Task #1369,
`not-supported.md` §"Integers are unbounded".

**`x` repeats the LIST where its left operand is parenthesised, through any
unary `+` (normative, s555g, #7401).**  perl's unary `+` is no operator, so
`+(1, 2) x 2` and `+ +(1, 2) x 2` are `(1, 2) x 2`: `p-list-x` in list
context, `p-str-x` in scalar context, `qw(...)` like the parentheses.  One
reader, `PExpr::paren_list_node`, says whether the operand is that list; any
other operator before the parentheses (`-(1) x 2`) leaves a string.

    print join ",", +(1, 2) x 2;    # 1,2,1,2 -- (p-join "," (p-list-x (vector 1 2) 2))

**A STRING OPERATOR's @array / %hash operand is its COUNT (normative, s543e, task #1039).**  String context is scalar context: a raw ARRAY value (an array variable, `@$r`, a sub's tail `@a`, keys / grep / map) reaching `.`, `eq`/`ne`/`lt`/`gt`/`le`/`ge`/`cmp`, `x` (its left operand), `.=`, lc/uc/fc/lcfirst/ucfirst, length, ord, quotemeta, index/rindex or substr stands for its element count, a raw hash for its key count -- the collapse a scalar assignment and every numeric operator already apply.  The operator reads its operand AS RECEIVED (`%p-str-operand`): a reference is a BOX there and keeps printing `ARRAY(0x...)`; `to-string` itself is not changed, because the runtime also stringifies unboxed referents.  Example: `my @a = (7,8,9); print "count: " . @a, " ", length(@a), " ", (@a eq "3" ? "EQ" : "NE")` prints `count: 3 1 EQ`, and `"$r"` / `$r . ""` for `$r = \@a` still print `ARRAY(0x...)`.

**A filename operand is stringified AS IT ARRIVED (normative, s520a, task #3413).**  The filename builtins (`stat` / `lstat`, `open`'s path, `unlink`, `chmod`, `chown`, `utime`, `rename`, `link`, `symlink`, `readlink`, `mkdir`, `rmdir`, `truncate`) take their path through ONE coercion, `%p-path-string` = `to-string` of the operand WITHOUT unboxing it first, so a `""` overload and a tie's FETCH run, exactly as the filetests do (#1031); a blessed SCALAR reference is a path to open, never an in-memory target.  Example: with `$p` a Path::Tiny object, `1 while unlink $p` removes the file `"$p"` names.

### 3.2a A dualvar is a FACT of the representation, never an inference (normative, s473d)

A **dualvar** is a scalar whose numeric and string halves were set
INDEPENDENTLY — `Scalar::Util::dualvar(N, S)` and `$!`.  Both halves survive
every copy: a sub-frame exit (§5.3), an array/hash store, an assignment — and
`scalar()`, which hands the dualvar itself back (s513d: its string half alone
made `isdual(dualvar(0, "abc"))` through a `($)` slot read 0).

In PCL's box that fact is CARRIED, not derived: `p-box`'s `nv-ok` slot is
three-valued — `nil` (no cached numeric), `t` (the numeric cache is DERIVED
from the box's own value), `:dual` (the numeric half is independent).  Only
the dualvar constructors and the two dualvar copiers write `:dual`, and
`%pcl-dualvar-p` is the one reading of it.  A backend needs the same
distinction under whatever name; **it must not reconstruct it by comparing
the two caches**, because that comparison is wrong in both directions:

* a warm float is not a dualvar, but perl's `%.15g` rendering of a double
  does not round-trip to the same double (`0.333333333333333` parses back to
  a value one ULP-family away from `1/3`), so every stringified float looks
  independent;
* `dualvar(0, "abc")` and `dualvar(5, "5abc")` ARE dualvars, and their halves
  agree numerically, so they look ordinary.

The companion invariant: **when a box's string cache is valid, it holds a
STRING.**  The one writer that could break it (the dualvar copier, which used
to copy the box's raw VALUE into the string slot) dies naming the value rather
than store one — the reader side, `to-string`, promises a string to every
consumer, and a double reaching `sprintf`'s width padding killed whole
programs (#1230/#1245).

**A store INTO `$!` reads the value's NUMBER, a dualvar's numeric half
included** (normative, s550e, task #6332): `(setf (p-errno-string) V)` takes
`(to-number V)` -- `box-nv`, which answers a dualvar's independent half --
never the number of its string.  `my $e = $!; ...; $! = $e` restores the
errno (core IO::Socket's `connect` saves and restores it around its cleanup:
reading the string half made the refused connect's `$!` empty).

### 3.2b Interpolation extent — which text belongs to a `$`/`@` reference inside a dq string, regex or heredoc (normative, s426)

ONE reader decides it — `Pl/InterpScan.pm` (`scan_one`), consumed by the
regex-pattern interpolator (s382f) and by `Pl/PExpr/StringInterpolation.pm`
(s426); the contract is `docs/interp-scan.md`.  A translator must reproduce
these rules (every one probed on perl 5.40.3):

- **A `$` before an identifier start, a digit, `$`, `{` or `::` is a
  dereference; `$$` before anything else is the process id (normative, s555m,
  #7570)** -- toke.c's rule, the one code follows, so a string and an
  expression read the same characters alike.  Example: `my $r = \\5;
  print "$$$r"` is `5`; `"@$$a"`, `"$#$$a"`, `"$${s}[0]"` (= `$$s . "[0]"`),
  `/a$$$q/` go the same way; `"$$."`, `"pid $$\n"` are the pid.  `"@::x"` is
  the array `@main::x`, as `"$::x"` is the scalar.
- **White space behind the `$` is not there (normative, s556a, #7402)**:
  `"$ {x}"`, `"$ x"`, `"$ $r"`, `"$ x[0]"`, `"$ 1"` are `"${x}"`, `"$x"`,
  `"$$r"`, `"$x[0]"`, `"$1"`; blanks, tabs, newlines and a `#` comment to the
  end of its line go (toke.c S_scan_ident's skipspace).  In every double-quoted
  text: a string, a here-doc, a command, an s/// replacement.  Not after `@`
  (`"@ {a}"` is text), not inside `$$` / `$#`, and not in a PATTERN, where a
  `$` before a blank is the anchor (`/x$ {s}/` holds no reference).  Example:
  `*{"$ {dest}::$name"}` (Text::Template) names the glob `*{"${dest}::$name"}`.
- `$name` / `@name` continue into a subscript CHAIN — `"$x[1]"`,
  `"$h{k}[0]"`, `"$r->[0]{k}"`, `"@x[0,1]"`, `"@h{'a','b'}"`; an arrow is
  taken only when `[` or `{` follows it (`->@*` only under `postderef_qq`).
  **`postderef_qq` is read at the SITE's token (normative, s543k, #5252)** --
  one reader, `StringInterpolation::postderef_qq_active_for`: a dq string's
  own token, an s/// REPLACEMENT's s/// token (its manufactured `"…"` has no
  position), VarAnnotator's quote-leaf use scan (`$r->@*` is a dereference
  of `$r`, never a `str` use), and a string eval's site, which sends it as the
  pseudo-feature `postderef_qq` -- the eval text's document level answers it,
  its own `use` / `no feature` still decide from where they stand.  Example:
  `use v5.24; my $r = [1,2]; (my $x = "mAn") =~ s/A/$r->@*/` gives `m1 2n`
  (was `mARRAY(0x…)->@*n`).  **A PATTERN interpolates a postfix deref under
  the same feature (normative, s543m, #5351)**: one scan for both pattern
  lowerings (`ExprToCL::_pattern_events`, the plain and the `\Q` one) asks
  the reader at the m// / s/// / qr// token; a `->@` form is a list joined
  with `$"`.  Example: `use v5.24; my $r = \"b"; (my $y = "abc") =~
  s/$r->$*/X/` gives `aXc`; without the feature the arrow stays pattern text.
- **Which punctuation character names a variable in a literal (normative,
  s557u, #7650 #8400 #2741 #5232)**: behind `$` every graphic ASCII character
  but `{`, in a pattern also not `(`, `)` or the bar; behind `@` the characters
  `: $ ' + -`, in a pattern `: $ '`.  A subscript behind one is an element:
  `"$,[1]"` of `@,`, `"$^{k}"` of `%^`.  Examples: `"[$}]"` is `[]`, `"x@$ y"`
  is `x y`, `/a$|b/` has an anchor.  The code of a block ends at its own
  bracket, not at one in a quote or a comment: `"@{[ join '}', 1, 2 ]}"` is
  `1}2` (#9084), and has its own contexts in a pattern as in a string (#6639).
- A DEREF base continues the same way: `"$$r[1]"` is `$r->[1]`, `"@$r[0,1]"`
  is a slice, `"$$h{k}"` an element, `"${$r}[1]"` is `$r->[1]`.
- **In CODE the brace spelling of a NAME is the variable, an all-digit name
  included (normative, s543k, #5370)**: `${1}`, `${ 1 }`, `${10}`, `${0}`,
  `@{1}`, `$#{1}`, `%{12}` are `$1` / `@1` / `$#1` / `%12` (never a block
  yielding the number), and a subscript after one names the container:
  `${1}[0]` is an element of `@1`, `${12}{k}` of `%12` (as `$1[0]`, #1679).
  `${ +1 }`, `${ \ 1 }` and `${ 1; }` are blocks.  One reading: PExpr's
  collapse (`_block_sole_digits`) and Parser2's `_brace_name_refs`.  Example:
  `"abc" =~ /(b)/; print ${1}` prints `b` (was 1).
- A braced NAME **closes** the reference — `"${x}[0]"` is `$x` followed by a
  literal `[0]`, and so is `"${x}->{k}"`; so do the braced magic spellings
  `${^NAME}`, `@{^NAME}`, `${+}`, `@{+}` (the magic arrays `@-`, `@+`,
  `@{^CAPTURE}` join with `$"`).
- **The ARROW set is not the SUBSCRIPT set (normative, s491a, task #1846).**
  A BARE `[`/`{` after a magic name continues only when the punctuation
  ARRAY/HASH exists (`"$-[0]"`, `"$+{k}"`, `"$?[1]"`); an EXPLICIT `->`
  continues after **every** scalar the string interpolates, because by then
  perl is dereferencing the scalar's VALUE and no punctuation array is
  involved. Measured character by character: every single-punctuation magic
  name, `$^W`, `$$`, `$0`, `$1` and `$_` take `->{k}` and `->[0]`. No name
  takes `->meth` — a method is never called inside a string — and a blank
  before the arrow ends the reference. So `$@ = { code => 5 }; "$@->{code}"`
  is `5`, the everyday exception-object idiom; before this it was the literal
  `HASH(0x…)->{code}`. The braced forms above are unaffected.
- A braced EXPRESSION does **not** close it: `"${$r}[1]"` is 20,
  `"@{$hr}{'a','b'}"` is a hash slice, `"@{[1,2]}[0]"` is 1, and
  `"${\ $x}[0]"` dies "Not an ARRAY reference" — perl TOOK the group.
- The `$#` family — `$#name`, `$#{name}`, `$#$r`, `$#{EXPR}`, `$#-`, `$#+` —
  never chains (a following `[` is literal text; in code it is a syntax
  error).  An explicit ARROW after `$#name` DOES continue in perl — it
  dereferences the index as a symbolic name — and PCL leaves it literal
  (divergence #1971; `"$#ar->[0]"` is `""` in perl, `"2->[0]"` here).
- The VALUE of a reference is what the equivalent CODE gives: a deref base,
  a braced expression, a second subscript group or an explicit arrow is
  compiled from the reference's own source text through the ordinary
  expression pipeline, so a string and the code it abbreviates cannot
  disagree (the #443 wrong-kind-deref leniency is therefore shared with
  code, not an interpolation bug).  Residue: the `@{ EXPR }` arm unescapes
  the block text and the `${ EXPR }` arm does not (#444).

### 3.2c Autovivification — which levels of a subscript chain get created (normative, s473b)

**perl vivifies whenever an undefined value is DEREFERENCED, on a READ as on
a write.**  It is not a property of assignment; the CPAN `autovivification`
pragma exists precisely because a pure read creates structure.  The rule in
one sentence: *every level of a subscript chain except the LAST is a
dereference and vivifies; the last level creates nothing unless it is itself
an lvalue.*

    my %h; my $v = $h{a}{b};        # perl: keys %h == 1, ref($h{a}) eq "HASH"
    my %h; my $e = exists $h{a}{b}; # the same — exists does not exempt it
    my %h; my $v = $h{a};           # creates NOTHING
    my $r; my $v = $r->{p}{q};      # $r becomes a HASH ref

The kind of the created aggregate is decided by the NEXT subscript's sigil:
`$h{a}{b}` makes `$h{a}` a HASH ref, `$h{a}[0]` an ARRAY ref.  A level whose
slot already holds something DEFINED is *not* a vivification site: a
reference is used, a STRING is a symbolic reference to the package variable
it names (outside `strict refs` — §3.2f), and a referent of the wrong kind is
perl's fatal.  **A NUMBER in HASH or ARRAY
container position is a symbolic reference too** (normative, s491a, task
#1846): perl stringifies it first, so `no strict; my $n = 7; $n->{k}` reads
`%main::7` and answers undef, and so does `$$->{k}` with the pid.  The SCALAR
deref `${…}` is the exception — a number there is ambiguous with a collapsed
hard reference in the box model and is not treated as symbolic (tasks
#505/#551).

**How the IR says it.**  The runtime cannot decide this — `$h{a}` and
`$h{a}{b}` lower the inner access identically, and what differs is that the
result is dereferenced, a fact only the compiler has.  So the emitter MARKS
the container:

    $h{a}{b}   ->  (p-gethash (p-viv-container       (p-gethash %h "a")) "b")
    $h{a}[0]   ->  (p-aref    (p-viv-array-container (p-gethash %h "a")) 0)

`p-viv-container` / `p-viv-array-container` read as *"this form's value is
about to be used as a HASH (resp. ARRAY) container; if the place it names
holds undef, create the aggregate there first"*.  They are compile-time
markers with **no run-time cost**: PCL expands them through the same chain
walker `p-setf` uses, into the `p-autoviv-*` accessor family.  A translator
may implement them as one vivifying accessor instead.  They appear on lvalue
chains too, where they are redundant but harmless — one shape for reads and
writes.

The ROOT of a chain rooted in a scalar (`$r->{p}{q}`) vivifies through its
PLACE, so a backend that unboxes read-only locals must still be able to
assign to one.  A SINGLE-level read (`$r->{b}`, `$$r[0]`, `$#$r`)
vivifies `$r` too (s497b, #2341).

**THE BIND RULE: a raw slot the region DEREFERENCES never holds a bare undef
(normative, s557e, #8871, #8872; it replaces #8690's rule for six accessors).**
Perl vivifies a dereferenced undef through the variable, and a raw slot handed
to an accessor is a value with nowhere to vivify into.  So undef is made a fresh
BOX holding undef where it ENTERS the slot, and every accessor, cast and
closure then vivifies that box as it does a boxed variable's:

| undef enters by | spelling |
|---|---|
| the call | `(p-raw-params (($o :scalar :deref t)) …)` |
| a callee's write, copied back | `(p-copy-back ((--pcl-cb--0 $o :deref t)) …)` |
| a declaration or a store | `(p-let (($o :scalar (%p-viv-ready (p-undef)))) …)`, `(setf $o (%p-viv-ready V))` |
| the element a read-only `foreach` binds | `(p-foreach-raw ($o @l) :deref t :my t …)`: that one slot is bound as `p-foreach` binds it |

Example: after `sub f { my ($o) = @_; push @$o, 1; $o->{…} … }` called without
an argument `$o` is a reference, strict or not, in every spelling of the
dereference (`@$o`, `$o->[0]`, `"@{$o}"`, `@{$c ? $o : $p}`, in a closure).  The
fact is VarAnnotator's `deref`; a name without it is bound bare, and a
parameter, a lexical or a loop variable stays raw with it: the cost is one undef
test per entry, and a box only for undef.  The box is never seen as a value:
to every reader it is undef, and a copy, a return or an argument passes undef
on (it is the box `f($undef)` has always bound).

### 3.2d A SLICE vivifies when its consumer ALIASES its elements (normative, s473b)

A slice is a list of **lvalues**, and perl creates a missing element at the
moment an alias to one is taken — never when the values are merely copied.
The discriminator is therefore the CONSUMER, not the slice:

    sub f {}
    my %h=(a=>1); f(@h{'a','zz'});       # perl: exists $h{zz} — created
    my %h=(a=>1); for (@h{'a','zz'}){}   # created (so does `for my $v (…)`)
    my %h=(a=>1); map {…} @h{'a','zz'};  # created (map/grep alias $_)
    my %h=(a=>1); my @r = \(@h{'a','zz'});  # created
    my @a=(1);    f(@a[0,3]);            # the ARRAY grows to 4 elements
    my %h=(a=>1); my @v = @h{'a','zz'};  # creates NOTHING (a copy)
    my %h=(a=>1); join(",", @h{'a','zz'});  # nothing; so do sort, push,
                                            # "@h{…}", %h{…}, `my $n = @h{…}`

A `($)` prototype does not change the answer: the argument is still aliased
into `@_`, and perl vivifies EVERY key of the slice there, not only the one
the scalar read keeps.  The single-ELEMENT spellings answer differently and
that asymmetry is perl's: `for ($h{zz}){}`, `\$h{zz}` and `map {…} $h{zz}`
vivify, while `f($h{zz})` does NOT — a sub argument that is one element is
perl's lazy *defelem*, created only if the callee writes to it.

**How the IR says it (s557s, #7072 step 2).**  The COMPILER says it, in every
aliasing consumer alike -- a user call's argument, a `foreach`, `map`, `grep`
list, a `sort` list whose comparator walks it, `\(...)`: the slice carries a
marker,

    f(@h{'a','zz'})          ->  (pl-f (p-viv-slice (p-hslice %h "a" "zz")))
    for (@h{'a','zz'}) { }   ->  (p-foreach ($_ (p-viv-slice (p-hslice %h "a" "zz"))))

`p-viv-slice` reads as *"the elements of this slice are about to be ALIASED;
create the ones that are missing"*.  It takes a SLICE (`p-aslice`, `p-hslice`, a
list slice, or one of them under a context wrapper) and any other form is a
compile error (rule 12).  It is a compile-time rewrite with no run-time cost; a
backend may implement it as one vivifying slice reader.  No runtime macro looks
at the list of `p-foreach`, `p-map`, `p-grep` or `p-refgen-list` any more: what
stands there is what runs, and the last three are functions.

**The items of an aliasing list (normative, s557s, #7072 step 2).**  Each item of
a `foreach`, `map`, `grep` or `sort` list and each term of `\(E1, E2, …)` is the
PLACE its operand is ("The place record" below), rendered by the need `item`:

| the item | the form |
|---|---|
| a scalar variable, `$$r`, `${ f() }` | its box |
| an element | its EAGER box (`p-gethash-box`, `p-aref-box`, `-deref-box`): a missing one is created, as perl does |
| an array, a hash | itself; the consumer walks its cells |
| a slice | `(p-viv-slice S)`: missing ones are created |
| a list slice `(LIST)[I]` | `(p-viv-slice (p-aref-deref L I))`: the selected cells; an index past either end is a read-only undef, nothing grows (#4682) |
| `substr` (two or three arguments), `pos`, `vec` | the `-lvalue-cell` |
| `(A, B)`, `(X) x N` | each member is an item, at any depth |
| `C ? A : B` | the chosen arm is an item; the other is neither evaluated nor created (#7875) |
| `X = V`, `X OP= V` | X |
| `A \|\| B`, `A && B`, `A // B`, `do { X }` of one statement | the operand it hands on, by the need `alias_fixed`: a missing element is a read-only undef |
| `sort LIST`, `reverse LIST` | the operands they hand on, by `alias_fixed`; a slice creates nothing there and an LV (`substr`, `pos`) is read |
| `scalar(E)` of an element | the LAZY `-argbox` cell (#4685) |
| anything else | its value |

Example: `map { $_ .= "x" } ($h{a} || $r->{k}), (sort { $a cmp $b } $x, $y)[0]`
writes the element and the variable.  The need `item_ro` is `item` where the body
provably writes no item (no write of the loop variable, no call of a sub): only an
`@_` element differs, it stays a read and is no write through `@_` (#189).
**`sort`** asks the same table only when perl walks its operands: a comparator that
perl turns into an operator (`$a <=> $b`, `$b cmp $a`, none) reads them and
creates nothing; any other (`sort { lc $a cmp lc $b } $h{zz}`) creates `$h{zz}`,
as perl does (#1353).  Either way a plain `my @l = sort ...` of variables boxes no
element.
The `-deref-box` accessors check what the read checks: a string at a strict site
dies, and so does, at any strictness, an undef that is a VALUE and no place to
vivify into (`for (none()->{k}) {}`: `Can't use an undefined value as a HASH
reference`).
The variables an item reaches are boxed by VarAnnotator, which reads the same
record (`Pl::Place::handed_on`; `_ev_foreach_alias_list`, `_tw_alias_list_operands`,
`_ev_do_tails`).  Guards: `Pl/t/place-list-01.t`, `Pl/t/place-one-answerer-01.t`.
Residue: `$#a` as an item (#1480); a literal that `map` or `sort` hands on can be
written (#9220); a slice below `sort` or `reverse` (#9221); a package variable at
the end of a `do` block of several statements, which perl copies (#9222).

**A slice that is a `map` block's VALUE reads values (normative, s501q,
#2515).**  `p-map` copies every value its block returns (perl's
`pp_mapwhile` copy: `$_++ for map { @a[0,1] } 1` leaves `@a` alone and `map {
@b[0,5] } 1` does not grow `@b`, probed 5.40.3), so the `p-map` compiler
macro rewrites a block whose value form — its last form, looking through
`progn` / `let` / `let*` / `block` — IS `p-aslice` / `p-hslice` into the
COPYING read `%p-aslice-copy` / `%p-hslice-copy` (#1205's rule, with `p-map`
as the copying consumer): no element cell is promoted.  NOT modelled: a deref-rooted slice
whose root is an unboxed read-only local (`my $r; for (@$r{'a'})`) does not
vivify the ROOT (task #1352, the §3.2c root question over again).

### 3.2e EVERY slice, kv-slices included, is its LAST element in scalar context (normative, s473t6c)

A slice is a LIST, and perl's scalar-context rule for a list is its last
element — never its length.  That covers the key/value slices too, whose
flattened list is `(k1 v1 k2 v2 …)`, so the scalar answer is the VALUE of the
last key:

    my %kv = (a=>1, b=>2, c=>3);   my @arr = (10,20,30);
    my $x = @kv{'a','b'};   # 2   (the plain slice: its last element)
    my $y = %kv{'a','b'};   # 2   (the kv slice: v2, not 4)
    my $z = %arr[0,1];      # 20  (not 4)
    my $w = %kv{'a'};       # 1   (not 2)

**How the IR says it.**  The four slice emitters all wrap in the same context
form — `(p-list-scalar (p-kv-hslice …))` in scalar context, `(p-slice-result
…)` when the context is inherited — so a backend needs ONE rule, not one per
slice kind (task #1923: the two kv emitters were the pair that did not, and
answered the pair COUNT).  List context is unaffected: a kv-slice is its
key/value pairs.

**A `delete` OF A SLICE IS STILL A SLICE** (normative, s492a, task #1990), so
all four `p-delete-*-slice` forms take the same wrapper — `delete %h{'a'}` is
the VALUE 1, `delete @h{'c','d'}` the last value, `delete %arr[0]` the
element, `delete @arr[2,3]` the last one.  The count reading is not merely a
wrong number: a count is always true, so `delete %j{'q'}` on a ZERO value read
as TRUE.  The ELEMENT deletes (`delete $h{k}`, `delete $a[i]`) return ONE
value and are not wrapped.

### 3.2e2 A list slice of an EMPTY list is an EMPTY list (normative, s514b, task #2953)

perlop: "A slice of an empty list is still an empty list."  `(@e)[0,1,2]`, `()[0,1]` and `(lstat $missing)[0,1,2]` are (), so `my ($a,$b) = (@e)[0,1] or next` takes the `next`; only a NON-empty list yields one undef per out-of-range index (`(1)[1,0]` has 2 elements), and an ARRAY slice is not a list slice (`@e[0,1,2]` is three undefs).  The IR: a list slice is `(p-aref-deref SRC (vector I …))` -- a vector index arrives only from a LIST subscript -- and an empty SRC (an empty vector, or a built-in's NIL) answers ().

**ONE index is the same rule (normative, s543e, task #3100).**  A one-index list slice in LIST or INHERITED context is `(p-lslice-1 SRC I)`: () when SRC is empty, the one selected value (undef past the end of a non-empty list) otherwise -- one emptiness test, no index or result vector.  Scalar context keeps the element read.  Example: `my @x = (stat "/no/such")[7]` has 0 elements, `my @y = (1)[5]` has 1, `push @p, (@e)[0]` pushes nothing.

**A list slice takes the slice CONTEXT RULE like every slice (normative, s543e, task #2766).**  `(p-list-scalar F)` in scalar context, `(p-slice-result F)` when the context is inherited (a sub's tail, a `return`), bare in list context -- so a list slice that is a sub's value is its LAST element when the sub is called in scalar context, never its count.  Example: `sub g { (@_)[0,1] } my $s = g(7,8,9)` is 8; `sub st { return (localtime(0))[5,4] }` in scalar context is the month.

**A list slice indexes the FLAT list (normative, s536f, task #4341).**  perl's list is always flat, so the SRC of `(p-aref-deref SRC I)` is the list as it lies on the stack: a nested paren group contributes its elements, an array its elements, a hash its key / value pairs and a built-in's empty list (raw NIL) nothing -- each element as the argument walk spreads it (an array element and a hash value are their slots' cells).  `((1,2),3)[1]` is 2, `(%h)[0]` a key, `((), 1, ())[0]` is 1.  A VECTOR index to the lvalue accessor `p-aref-deref-box` (a list slice in an lvalue slot: `[ (1,2,3)[0,1] ]`) is the same slice.  In an ALIASING consumer the selected elements are the list's own cells (§3.2d, s536i, #4682).

**A LIST builtin that finds nothing is the EMPTY LIST in list context (normative, s520a, task #3412).**  `stat` / `lstat` on a missing path, `caller` past the outermost frame and a `getpw*` / `getgr*` lookup that misses answer the zero-length vector in list context (undef in scalar context), never raw NIL or `*p-undef*` -- those are ONE element in an argument list.  Example: `sub n { scalar @_ } n(stat "/no/such")` is `0`, so core `File::stat::stat($missing)` (`populate(CORE::stat $arg)`) returns undef.

### 3.2e3 A slice under a MODIFYING scalar operator is its LAST element, every element vivified (normative, s543v, task #5466)

The operand of `++` / `--` (either fixity), of every `OP=` (`||=` `&&=` `//=`
`.=` included) and of `undef` may be an array or hash slice, through a
reference, nested, of `@_`: perl's slice there is an LVALUE list -- every
element is created (an absent key holds undef, an array grows) -- and the
operator acts on its LAST element, whose result is the expression's value.
A tied container is asked only the last element's FETCH / STORE; an EMPTY
slice dies `Modification of a read-only value attempted` (its last element is
the read-only undef).  The key / value slice `%h{...}` and the list slice
`(LIST)[I]` are not modifiable (perl refuses at compile time; rule 9).  The
emitter hands the operator the slice FORM, bare or in its scalar-context wrap
(`p-list-scalar`, `p-slice-result`); the operator's macro (and `p-undef`'s
compiler macro) rewrites it ONCE into the LAST element's own place -- the
container and the subscript list evaluated once -- so `@h{K}++` and
`$h{K}++` are the same operation.  Example: `@seen{@list}++` leaves every key
of `@list` in `%seen` (undef but the last, which is 1) and is the value 0;
`(p-post++ (p-hslice %seen @list))` reads as `(let* ((C %seen) (K
(%p-hslice-lvalue-last C @list))) (p-post++ (p-gethash-box C K)))`.

### 3.2f `strict refs` is a LEXICAL fact the dereference SITE carries (normative, s497b, task #2103)

`use strict 'refs'` is a compile-time, lexically scoped hint, so the compiler
decides it per SITE and the site says so: the deref ops take a KEYWORD in
their optional site slot.

| marker | where | undef | a string / a number |
|---|---|---|---|
| `:strict` | an RVALUE `@$x` / `%$x` / `$$x` / `"@$x"` under strict refs | dies `Can't use an undefined value as an ARRAY reference` | dies `Can't use string ("x") as an ARRAY ref while "strict refs" in use` |
| `:strict-lv` | any other cast under strict refs (push, foreach, keys, `\@$x`, an assignment target, a sub argument) | vivifies (a box) | dies, the same text |
| `:rvalue` | an RVALUE cast OUTSIDE strict refs | the EMPTY symbolic `@{""}`; vivifies NOTHING | the symbolic name |
| (none) | a vivifying cast outside strict refs | vivifies | the symbolic name |

    use strict;  my @a = @$u;   ->  (p-array-= @a (p-cast-@ $u :strict))
    use strict;  push @$u, 1;   ->  (p-push (p-cast-@ $u :strict-lv) 1)
    use strict;  f()->[0]       ->  (p-aref-deref (p-scalar-ctx (pl-f)) 0 :strict)
    use strict;  $s->[0]        ->  (p-aref-deref $s 0 :strict-lv)    ; a plain variable base, #3858

The element READS `p-aref-deref` / `p-gethash-deref` take `:strict` too: a
string or a number dies, an undef BOX vivifies (an element read vivifies its
container in perl, strict or not), a RAW undef dies -- EXCEPT when the base is a plain VARIABLE (`$t->{k}`, `$$t[0]`): perl never dies there, and a written lexical may be a raw slot, so that site is marked `:strict-lv` (undef reads undef, a string dies; task #3858).  `exists` / `delete` of an element
through a reference take the strict CAST as their container under strict refs
(`(p-exists (p-cast-% $r :strict-lv) "k")`), `p-ensure-hashref` / `-arrayref`
outside it — both vivify an undef box.  **The PLACE is
normative; the message text is not** (USER s494).

**What is an RVALUE site** (`Pl::ExprToCL::_deref_is_rvalue`, perl-probed):
the operand of an operator other than an assignment's target or that of
`s///` / `tr///`, of `!`/`not`/unary `-`/a filetest, a SUBSCRIPT, an
interpolation, an anonymous `[…]`/`{…}` constructor, a ternary's condition, and
an operand of a core BUILTIN (s557e; every builtin x operand position asked of
perl) -- except one the builtin writes (`push @$o, …`, `chomp`, `read`'s
buffer: VarAnnotator's tables, by position, so `push @x, @$o` reads `$o`) and
those of `defined exists delete each keys values lock sprintf tied` and the list
of `map` / `grep`.  A user sub's argument is an alias and never one.
Parentheses, comma lists, a ternary's branches, `scalar(…)`, the first operand
of `substr` / `vec`, the right side of `&&` `||` `//` and the list of
`(…) x N` pass the question up:
`f(scalar(@$u))` vivifies and lives, `my $n = scalar(@$u)` dies under strict.
At the expression root the statement decides: a scalar initialiser / assignment
RHS, an `if`/`while`/`for(;;)` condition, `return`, and the value of ANY
statement -- void, a sub's or a closure's tail, a `do` / `eval` / `map` block's
-- outside a `sub … :lvalue`.

**Where strict refs is in force** (`Pl::Parser::strict_refs_regions_of`): from
`use strict` (bare or naming `refs`) / `no strict` (bare or naming `refs`) /
`use VERSION` >= 5.011 to the end of the enclosing block (or file).  An
EXPLICIT statement beats a `use VERSION` whichever comes first (perlfunc).  A
string eval inherits its site's answer.  NOT modelled: a module that imports
strict into its caller (`use Moo`, …) — task #2406.  The write path through a
string (`$str->{k} = 1`, a vivifying chain `exists $h->{k}{j}` over a string,
`&$str()`) is not strict-checked — task #2403.

### 3.2g The case/quote modifiers of a dq string are read from its SOURCE (normative, s499h, task #2441)

In a double-quoted string (`"…"`, `qq{}`, `<<"EOT"`, an s/// replacement, a
string-eval'd string) the modifiers `\U \L \F \Q \E \u \l` are commands in
the ONE scan of the source that also decodes every other escape, and each
`\X` is one unit: an escaped backslash is the text `\`, and the character
after it is a plain letter, never a modifier (`"C:\\Users"` is `C:\Users`).
The applied text is the DECODED text (`"\Q\x41.\E"` is `A\.`).  The modifier
stack follows perl's toke.c: `\U` `\L` `\F` while a U/L/F is open first close
modes from the top until none is left (a `\Q` above it goes too); `\Q` just
pushes; `\E` pops one; the end of the string closes everything; `\u`/`\l`
change the first character of what follows (of a group's OUTPUT when it
opens one: `"\u\LAB\E"` is `Ab`).  Example: `"\LAB\LCD\EEF"` is `abcdEF`, and
`"\Uab\Qc.\Ld.e\Ef.g"` is `ABC\.d.ef.g`.  An UNKNOWN escape is its character
without the backslash, and backslash-NEWLINE is one of them: `"a\<newline>b"`
is `a<newline>b` (s499k, task #2470; a single-quoted string keeps the
backslash).

**3.2g4 The text of a delimited literal (normative, s557a, #8810).**  The
backslash before a literal's OWN delimiter is dropped while the literal is
READ: before interpolation, before any escape, before the pattern is a pattern
or `/e` code is code.  It holds for `m` `qr` `s` (both halves, `/e` too) `tr`
`y` `q` `qq` `qw` `qx`, `"..."`, `'...'`, backticks.  Of a bracketed literal
both brackets lose it, except in a PATTERN, which keeps it.  A backslash pair is
never split.  Example: `m|a\|b|` is the alternation `a|b`, `s/(\d+)/$1\/2/e`
divides, `qr/a\/b/` prints `(?^:a/b)`, `qr{a\|b}` keeps its literal bar.  The one
reader is `Pl::InterpScan::undelimit` (a token's section:
`Pl::PExpr::TokenUtils::literal_section`); a here-doc has no delimiter.

**3.2g3 A single-quoted body (normative, s556k, #8620).**  In `'...'`, `q`, the
words of `qw`, `qx'...'` and an `s'''` replacement a backslash is dropped
before the construct's OWN opening and closing delimiter and before a
backslash; every other backslash stays, and an unescaped nested bracket pair
is text.  Example: `q{a\}b\)c\\d}` is `a}b\)c\d`.  A here-doc `<<'EOT'` has no
escapes at all.  The one reader is `Pl::InterpScan::single_quoted_value`.

A REGEX literal runs the same modifier machine (Pl::CaseMods, s521b, task
#3510) where the literal is compiled, never at run time: a group covers the
pattern's text as read (3.2g4; `\n` `\.` stay escapes, which `\Q` then
quotes), plus the run-time VALUE of each
interpolated reference; a `'` delimiter turns the modifiers off, and a
backslash-Q in pattern TEXT built at run time is the letter Q.  Example:
`/\Q$e\E/` with `$e = "a.b\n"` is `(p-quotemeta $e)`, and `/\Qa.b/` is the native
literal `a\.b`.

**`\N{NAME}`** (s543y, task #1494) is one of those escapes, in every
double-quotish place -- a string, a here-doc, `qq`, an s/// replacement, a
tr/// list, a string eval's text -- and is resolved by THE SAME decoder, at
transpile time, through perl's own core `charnames` (the transpiler is a perl
program): a full name, a name alias (`LINE FEED`, `NBSP`), a named sequence
(several characters; in tr/// perl's compile error), `:short`'s
`script:name`, and the short names of a `use charnames LIST` script list, a
`:loose` match, a literal `:alias` pair.  The names in force are the unit's:
`:full :short` (what perl loads for any `\N{}`), widened by the union of the
unit's `use charnames` statements -- exact for a valid program, since a name
one scope does not know is perl's own compile error there.  An unknown name
is perl's compile error "Unknown charname"; the statement dies.  At run time
`use charnames` only records its options, per file, for `charnames::viacode`,
`vianame` and `string_vianame` (lib/charnames.pm over perl's own
`unicore/Name.pl`, s556l, #5643).  Example: `"\N{GREEK SMALL LETTER BETA}"`
is the one character U+03B2, `"\N{LATIN CAPITAL LETTER A WITH MACRON AND GRAVE}"` two.

**An interpolated NAME ends where perl's does** (s543y, task #5470): its
characters are ASCII `\w` in a unit without `use utf8` (a byte >= 0x80 ends
it) and perl's identifier characters (XID_Continue within `\w`) in one with
it -- one predicate (`Pl::InterpScan` `ident_char_rx`) asked by every scan of
interpolating text and by the rename fixer.  Example: in a UTF-8 file without
the pragma `"$x²"` is `$x` followed by the bytes C2 B2.  A string-eval unit is under
`use utf8` when its text says so OR its SITE does (s543y, task #5645): perl
compiles the text with the site's hints, so the site sends the pseudo-feature
`utf8` and the ONE answer decides both the name regime and the decode (a text
of octets is read as UTF-8); `evalbytes` does not hand it over (perl ignores
the site's pragma there).  Example: at a `use utf8` site
`eval q{ my $ü = 7; "u=$ü" }` is `u=7`, and `eval "my \$\xC3\xBC = 8; \$\xC3\xBC"` is 8.
The site's `utf8` is its LEXICAL state (s545a, task #5860): the `use utf8` /
`no utf8` region holding the eval word (`Pl::Parser::pragma_regions_of`), so a
`no utf8` block of a use-utf8 file sends none.  Under the site's feature
`unicode_eval` (every `use v5.16`+ bundle; the pseudo-feature `unicode_eval`
rides beside `utf8`) perl reads the text as CHARACTERS and ignores the utf8
hint, the site's and the text's own (LEX_IGNORE_UTF8_HINTS): the DECODE of a
text of octets is off, the name regime stays the unit's (a character text --
a literal of a use-utf8 file -- has Unicode names whatever the hints;
`evalbytes` hands over neither name).  Every region pseudo-feature (`utf8`,
`unicode_eval`, `strict_refs`, `unicode_strings`, `current_sub`,
`use_integer`, `use_bytes`) starts a NESTED eval's text from the unit's own
site state.  Example: `use v5.36; use utf8;` + `eval Dumper($octets)` gives
back the same octets, and `use utf8; { no utf8; length eval "q!\303\251!" }` is 2.
The per-statement publication of the site features is `local`, so a block
lowered inside the statement (`map { ... } eval $t`) cannot overwrite them.

**A module's import can turn `use utf8` on for its caller (normative, s552b,
task #6638):** a `use MODULE` whose `import` sub calls `utf8->import` (or
`'utf8'->import`, `utf8::import()`) in a module that loads utf8.pm itself
(`require utf8` / `use utf8` in its file: without it the call is perl's silent
no-op), or loops `$_->import for qw(... utf8 ...)` (Mojo::Base), or calls a
no-argument delegate `Other->import()` whose own import does so (Test2::V0 ->
Test2::Plugin::UTF8), is read as the import effect `utf8`
(`Pl::Parser::module_import_effects`, the pseudo-feature of the eval site's
name).  The unit's source is then UTF-8 exactly as under a `use utf8` at that
line: decoded WHOLE-FILE (not-supported.md, "use utf8 is whole-file"), its
names Unicode identifiers.  The decode precedes the parse, so `Parser2::parse`
reads a source that has a byte >= 0x80 and no `use utf8` of its own, asks its
`use` statements (`_feature_import_sites`, after the `use lib` seeding), and
reads it AGAIN decoded when one turns utf8 on (`_utf8_import_reread`; when PPI
cannot tokenize the octets -- `my $café` -- the decoded read is the one
asked).  A string eval's site counts the same `use` as a region from the
statement to the end of its block (`_utf8_import_regions`).  A computed `$^H`,
an `import::into` of utf8 and a condition around the call are not read
(not-supported.md `ns-import-effect-conditions`).  The loop spelling is a TEXT
rewrite inside the reader (`_import_loops_unrolled`: `$_->import` over a
literal `qw(...)`, as a statement modifier or a one-statement `for` block),
and by construction it does not see a loop variable other than `$_`, a list
held in an array, or `->import` called with arguments in the loop; the next
spelling that is needed is the signal to read the import sub through the
parser instead of extending the rewrite.
Example: `use WithUtf8; my $s = "a — b"; print length $s` is 5 (it was 7).

### 3.2g2 A CR in the source is a character -- its reading depends on the UNIT (normative, s539c, task #4761)

A literal's text, a here-doc body and the `__DATA__` / `__END__` section are
the bytes perl's lexer reads, and perl reads them differently by unit.  A
source FILE (a program, a `use` / `require` / `do` file, a module, an
extension) goes through perl's line reader: before the data section every
CR LF reads as LF -- in code, comments, multi-line literals and here-doc
bodies alike -- and a lone CR stays a character (it ends no line and no
comment); the data section is raw.  An eval STRING is one buffer: every CR of
a literal stays, and only a here-doc body reads CR LF and a lone CR as LF.
Line numbers count LF only.  PCL's PPI tokenizes every document as it is
(`keep_line_endings`); the file reading is applied once to a FILE's text
before the parse (`Pl::Parser::_file_line_endings`), the eval here-doc
reading on the parsed here-doc lines (`_eval_heredoc_line_endings`).
Example: `my $a = q{a<CR><LF>b}; my $b = "c<CR>d";` in a file gives
`length $a == 3` and `length $b == 3`; the same text in `eval` gives 4 and 3.

### 3.2g3 The DATA handle is the SOURCE FILE (normative, s543z, task #1716)

`(p-install-data-handle 'DATA TEXT PATH [END-P])` -- TEXT the section's raw
bytes, PATH the unit's source file (`nil` in eval mode), END-P for `__END__`.
DATA is the file PATH opened for reading (as `open(DATA, "<", PATH)`) and
positioned at the section's first byte, when PATH is a readable file whose
tail is TEXT (or TEXT's UTF-8 reading, under `use utf8`: the handle then
carries `:utf8`, as perl's does): `tell(DATA)` is a byte offset in the file,
`seek(DATA, 0, 0)` rewinds to the program's first byte, `binmode`, `eof`,
`-s`, `fileno` and `close` are the file's.  A required file's `__END__`
installs no DATA (perl's rule: `__END__` is `__DATA__` only in the program);
its `__DATA__` is its file the same way.  Otherwise -- `-e`, a program from
STDIN, a file that no longer ends in TEXT -- DATA reads TEXT from memory and
its positions are the section's.

```perl
my $first = <DATA>; seek(DATA, 0, 0); print scalar <DATA>;  # the program's line 1
__DATA__
row
```

### 3.2h Case mapping of chars 128-255 follows the SITE's REGIME (normative, s494u, task #2092)

`p-lc` `p-uc` `p-fc` `p-lcfirst` `p-ucfirst` — and the `\L \U \F \l \u`
escapes, which lower to the same calls (a constant literal folds at compile
time by the same rule) — take an optional second operand, the REGIME.
`:u` = the call sits under `unicode_strings` (`use v5.12`+, `use feature
'unicode_strings'`, a `:5.12`+ / `:all` bundle; lexical, found by source
region like §3.2f, inherited by a string eval compiled there): every char
maps by Unicode rules.  Absent = perl's /d: a char 128-255 maps by Unicode
rules only if the STRING is decoded text.  PCL keeps no UTF-8 flag (#1389),
so /d decides from the data: a string whose chars >= 128 ALL sit in
well-formed UTF-8 byte sequences (shortest form, no surrogate, <= U+10FFFF,
no truncated tail; no char > 255) is undecoded bytes and maps by ASCII rules
(its high chars are left alone); any other string maps by Unicode rules.
The two known errors are not-supported.md "The per-scalar UTF-8 flag".
Example: with no pragma, `lc "\xC3\x80B"` is `"\xC3\x80b"` (raw UTF-8 of
"ÀB" stays valid UTF-8, as in perl) and `lc` of the decoded "ÀB" is "àb";
under `use v5.12` the first is `"\xE3\x80b"` (perl corrupts it too).

The regex `/a` modifier (and `/aa`, and inline `(?a)` `(?a:…)`, and a
`qr//a` interpolated) makes `\d \D \w \W \s \S \b \B` and the POSIX classes
ASCII-only (`\s` = `[\t\n\x0B\f\r ]`).  Regex classes at a /d site are NOT
regime-dependent yet (#2092 phase 2): they match by Unicode rules for every
string -- since s543y (task #2440) that is true of `\d`, `\s`, `\w`, `\b` and
every `[[:NAME:]]` too (§10-uni), where perl, for an UN-decoded byte string at
a /d site, uses ASCII rules for chars 128-255 (not-supported.md "The
per-scalar UTF-8 flag").

### 3.2h2 `use bytes`: `length` and `substr` count OCTETS (normative, s545a, task #5642)

`use bytes` is a LEXICAL region, the `use integer` shape (§3.4's operator table):
from the statement to the end of its enclosing block, `no bytes` likewise,
the latest-starting region wins; a sub DEFINED inside it is under it, one
only CALLED from it is not; a string eval compiled there inherits it (the
pseudo-feature `use_bytes`); `use bytes ()` / `qw()` calls no import and is
no region (the documented way to get `bytes::length` alone).  Inside it the
two builtins name their BYTE TWINS at emission: `length` is
`(bytes::pl-length X)` -- perl's own `bytes::length`, one definition --, and
`substr` is `(p-substr-bytes S P [L] [R])`.  A string holding a character
above 255 is measured / cut on its UTF-8 octets and a piece comes back as
characters 0-255; any other string IS its octets (PCL keeps no UTF-8 flag,
#1389: a string of characters below 256 answers as NOT upgraded -- listed).
The 4-argument form and the lvalue writes (`substr(...) = V`, `OP=`) edit the
octets: a byte target takes a wide replacement's octets as they are; a wide
target is read back as UTF-8, and a cut that leaves it malformed keeps the
edited OCTETS -- perl's buffer as its pragma sees it (PCL cannot hold a
malformed string).  A write through a substr WINDOW (a foreach alias, a sub
argument, `\substr`) of a wide string under the pragma DIES (rule 12: the
window re-anchors by characters).
Every other operator under the pragma keeps its character meaning
(not-supported.md ns-use-bytes).  The CALLABLE functions `bytes::substr` /
`ord` / `chr` / `index` / `rindex` (s553i, #6984) are `lib/bytes.pm` over the
same rule: the `use bytes` line loads nothing, a self-loading stub requires the
file on the first call (`%pcl-def-ext-stub`, whatever %INC notes); `chr` takes
its number modulo 256 (`bytes::chr(300)` is `","`).  Outside the region the emission is the
unchanged `p-length` / `p-substr`.  Example: `{ use bytes; length("a\x{2022}b") }`
is 5 and `substr("a\x{2022}b", 1, 2)` is `"\xE2\x80"`; `length undef` stays undef.

### 3.3 `p-true-p` (truthiness)

False: the number 0 (but **NaN is true**), the strings `""` and `"0"`,
`undef`, `nil`, empty array, empty hash. Everything else is true —
including `"0.0"`, `"00"`, `" "`, and all references. Boxes test their
value. Blessed objects consult `use overload 'bool'` first — **or the
handler perl derives it from** (`0+`, then `""`; see §3.4's conversion
table), so an overloading object can be false where a plain reference
never is.

### 3.4 What ops return

- **Numeric/string operators** (`p-+`, `p-.`, …) return **raw** host
  numbers/strings — never boxes. This is what makes raw slots sound.
- **Comparison operators** return Perl booleans — *not* host booleans:
  the interned `+p-yes+` / `+p-no+` (#3242, perl 5.36's stable booleans),
  whose string value is `"1"` / `""` and whose number value is 1 / 0.
  IDENTITY is the boolean flag: `builtin::is_bool` is `eq` against the two
  (after one unboxing), every copy that stores the object keeps it, and any
  new value (`+0`, `. ""`, `.=`, `++`, `sprintf`, interpolation) drops it.
  The ONE producer is `p-bool`: `!`/`not`, the comparisons, `defined`,
  `exists`, `isa`, `xor`, `!~`, `builtin::true`/`false`/`is_bool`/
  `is_weak`, `re::is_regexp`, scalar `stat`.  Example: `is_bool(1 == 1)`
  is true, `is_bool((1 == 1) + 0)` false.  `p-<=>`/`p-cmp` return -1/0/1.
  **`warn` returns `+p-yes+`** whatever happens to its text -- a handler, an
  IGNORE, a closed STDERR (pp_warn returns PL_sv_yes; normative, s536a, task
  #4181) -- so `sub f { ... warn "x\n" }` returns 1.
- **Logical operators** `p-&&`, `p-||`, `p-//` return the deciding
  *operand's value* (Perl's `$a || $default` idiom): `p-&&` returns the
  first operand if false, else the second; `p-||` symmetrically; `p-//`
  keys on definedness. They are macros — the second operand is not
  evaluated unless needed.  **The LEFT operand is ONE scalar** (normative,
  s546a, task #5757; perlop: "the left operand is always evaluated in scalar
  context"): where the operator's value is read as a LIST (a list
  assignment, `print`, `push`, `return`, a hash-list slot, a valued sub
  tail called in list context), a deciding left operand hands on its SCALAR
  value -- an aggregate its count (`(@a || 9)` is `(3)`, `(%h || 9)` the
  pair count), a list builtin its scalar answer (`(keys %h || 9)` is `(2)`,
  `((grep {...} LIST) // 0)` the count), and for `&&` / `and` a sub call's
  scalar value, ONE undef when it returns `()` (`(k => (f() && 9), end =>
  1)` keeps its slot).  `ExprToCL::_short_circuit_left_form`, one call in
  `gen_binary_op_form`: `(p-|| (p-scalar (p-keys-count %h)) 9)`.  In a SCALAR or
  VOID context nothing is added (the consumer converts).  The RIGHT operand
  takes the operator's context.  `times` in scalar context is the user time
  (in `%WANTARRAY_SENSITIVE`).  `sort` in scalar context is LISTED, not
  ported (`docs/not-supported.md` ns-sort-scalar-context).
- **`keys` / `values` in a SCALAR slot is a COUNT: `(p-keys-count C)`
  (normative, s553c, task #6785).**  Where the annotated context of a `keys`
  or `values` call is scalar (an assignment to a scalar, an operator's
  operand, a condition, `scalar(...)`, a scalar argument slot, a subscript)
  the emission is `(p-keys-count C)`: it resets C's `each` iterator, as perl's
  `keys` does in every context, and answers the number of pairs (an array: its
  length) without building the list.  A VOID statement `keys %h;` (the
  iterator's reset) is the same form.  A LIST slot keeps `(p-keys C)` /
  `(p-values C)`; a sub's tail or `return` is `(p-keys-tail C)` /
  `(p-values-tail C)`: the list when the sub was called in LIST context, else
  the count (s555v, #6951).  A tied hash is walked by
  FIRSTKEY / NEXTKEY, a tied array asked FETCHSIZE, and a hash with a walk of
  its own (`%ENV`, `%INC`, a stash) counts what `p-keys` lists.  A backend may
  implement it as the length of `p-keys`.  Guard
  `Pl/t/list-scalar-context-01.t`.
- **A DISCARDED LIST IS NOT BUILT (normative, s555v, task #8114).**  A list
  builder's head is chosen by its node's annotated context, at one place
  (`ExprToCL::_list_builder_in_ctx`, table `%LIST_BUILDER_IN`):

  | context | `map` | `grep` | `sort` |
  |---|---|---|---|
  | LIST | `p-map` | `p-grep` | `p-sort` |
  | SCALAR (`my $n = grep {...} @l;`, a condition, `scalar(...)`) | `p-map-count` | `p-grep-count` | `p-sort-void` (undef, #5706) |
  | VOID (`map {...} @l;`, a modifier's or a void `and` / `?:` arm, a loop body) | `p-map-void` | `p-grep-void` | `p-sort-void` |
  | the CALLER's (a sub's value, `return`, the value of a `do` / `eval` block) | `p-map-tail` | `p-grep-tail` | `p-sort` |

  The -void and -count forms run the block once per element, in order, `$_` aliased to a
  snapshot of the elements exactly as the builder does, and in the SAME
  context (LIST for map, SCALAR for grep, whose value's truth is still
  asked: an overloaded `bool` runs); they keep nothing; -void answers
  the empty list, -count the NUMBER of elements the builder would hold.  `p-sort-void` evaluates its list and calls no comparator (perl's
  pp_sort).  The -tail forms read `*wantarray*` ONCE, on entry: `t` is the
  builder, NIL the count, `:void` nothing.  A backend may implement a -void
  form as the builder and a -count form as the builder's length (only time and
  memory differ), except that a void `sort` runs no comparator.  What makes the annotation safe: the list
  arguments of map / grep / sort, `map EXPR`'s EXPR and the SUBSCRIPT LIST of
  a slice (`delete @h{map {...} @l};`) are LIST whatever context the
  statement has, `grep EXPR`'s EXPR is SCALAR (`Pl::PExpr::child_context`).
  Guard `Pl/t/list-scalar-context-01.t`.
- **Overload dispatch: ONE function, perl's `Perl_amagic_call` (normative,
  s543af; tasks #960 #1915 #3880 #1001 #5761 #961 #5762).**  Every
  overloadable operator -- arithmetic, string, bitwise, comparison, the
  conversions `""` `0+` `bool`, `!` `neg` `abs` `int` `-X`, the assignment
  variants, `++` / `--` -- asks the operand's OWN handler for its key inline
  (the fast hit: one `p-find-overload`, one `p-call-overload`;
  `%p-no-overload-possible-p` settles a plain-data operand before that) and,
  on a miss, calls `%p-amagic-call KEY A B`, which walks perl's order and
  answers the operator's value, or "no overload applies: run the ordinary
  operation" (perl's NULL), or perl's die.  The order, gv.c's:

  1. an ASSIGNMENT variant (`+=` .. `^.=`): the left's own VARIANT (asked
     inline by `%p-assign-op`), else the left's BASE key when its fallback
     allows autogeneration (`fallback` undef or 1), called as a mutator;
  2. a UNARY key under a fallback that allows it: the FIRST switch -- the
     conversions from one another (`""` <- `0+` <- `bool`, `0+` <- `""` <-
     `bool`, `bool` <- `0+` <- `""`), `!` from `bool` / `0+` / `""`
     negated, `neg` from `-` as `0 - $o` (handler($o, 0, 1)), `abs` from `<`
     or `<=>` against 0 then `neg` or `-` swapped (the object itself when it
     is not negative), `++` / `--` from `+=` / `-=` (a mutator: its answer is
     discarded) else from `+` / `-` (its answer replaces the place); `int`
     `-X` `qr` `<>` delegate to the ordinary operation (which then converts);
  3. a BINARY key: the RIGHT operand's own handler for the BASE key, swapped
     -- an assignment variant on the right is never a handler for `OP=`;
  4. a binary key under a fallback that allows it (either table): `.` `x`
     `.=` `x=` delegate to the string conversion; `< <= > >= == !=` from
     `<=>`, `lt le gt ge eq ne` from `cmp` (the left table's, then the
     right's swapped), whose answer's INTEGER part is compared with 0;
  5. `not_found`: a dereference key delegates (always); `nomethod` -- the
     left table's, else the right's swapped -- with the operator's name as a
     FOURTH argument (an assignment variant's own name, `+=`); else the
     ordinary operation when every overloaded operand says `fallback => 1`;
     else perl's die, raised in ONE place (`%p-amagic-croak`), trappable, at
     the operator's file and line: `Operation "KEY": no method found,
     argument in overloaded package P` for a unary key, `Operation "KEY": no
     method found,` / `\tleft argument in overloaded package P,` (or `has no
     overloaded magic`) / `\tright argument ...` for a binary one.

  The TABLE is data (`*p-amagic-table*`, one row per key of perl's
  `%overload::ops` but `nomethod` `fallback` and the OUT `~~`: arity,
  assignment variant / base, first-switch substitutes and how they are
  called, the three-way key and its test, the string delegation); a key not
  in it is an error naming it.  `fallback` is read in ONE place
  (`%p-amagic-fallback`: NIL for a value that is not an object of an
  overloading class -- perl's "no table" -- else T / :NO / :UNDEF, inherited
  through `@ISA` like a handler); `fallback => 0` forbids every substitution
  and every delegation.  Example: with `package P; use overload '""' => sub
  { "p" };` (no fallback), `"$p"`, `$p . "x"`, `$p x 2` and `!$p` work and
  `$p + 1`, `$p eq "p"`, `-$p` die `Operation "+": no method found` (perl
  5.40.3 the same); with `fallback => 1` all of them compute on the string.
  A runtime helper that reads an argument's NUMBER the way an XS function
  does (pack's arguments, List::Util's `uniqnum`) uses the numeric
  CONVERSION (`builtin::numify`, PCL's own builtin: perl's SvNV), never
  `$v + 0`, which is the `+` operator and dies for a class with only `0+`.
  NOT ported (tasks): the copy constructor's SHARED test (perl copies only a
  referent with two holders; PCL has no reference counts and copies whenever
  perl would copy a shared object, never dying for a missing `=`: "The copy
  step" below, docs/not-supported.md ns-overload-copy-constructor), `<>` and
  `qr` (#5762), `no overload` (#5790).

  **The overload table is the STASH, in both directions** (normative, s518e
  #3396 + s536a #135): a glob write under an overload name (`*{"P::(OP"} =
  CODE`, `${"P::()"}` the fallback, `\&overload::nil` + the method NAME in
  `${"P::(OP"}`, in either order, or a whole-glob copy of such an entry)
  registers the handler, and `use overload` / `overload::import` WRITE those
  entries as overload.pm does (`P::((`, `P::(OP`, `P::()` + `$P::()`), so
  `keys %P::` lists them and code that copies a class's `(`-entries (Role::Tiny
  composing a role) copies its overloading.  Dispatch reads
  `*p-overload-table*`; the entries are the stash fact beside it.  Example:
  `package R; use overload '0+' => 'as_num';` makes `\&{"R::(0+"} ==
  \&overload::nil` and `${"R::(0+"} eq "as_num"`.

  The **third** argument is three-valued and every state is observable:
  `""` (defined, false) for an ordinary call, `1` when the operands were
  swapped, `undef` when the handler is invoked as a *mutator*: an
  assignment variant's own key, the base key autogenerating it on the LEFT,
  `nomethod` for it on the left, and `+` / `+=` autogenerating `++` (called
  `($o, 1, undef)`; s543af, #1001).  Never pass `undef` for "not swapped".

  A **comparison handler's return value is the operator's value** and is
  *not* truthified; only the `<=>`/`cmp` derivation produces a Perl boolean,
  because there the language itself is comparing -1/0/1 against 0.

  **A handler runs in SCALAR context (normative, s543t, task #5465).**  Every
  handler call -- `p-call-overload`, the one function the runtime calls a
  handler through -- binds scalar context, whatever the operator's
  surroundings: perl's amagic_call is G_SCALAR for every key PCL dispatches
  (probed one `wantarray`-printing handler per key).  The operator's value is
  the handler's SCALAR value: a handler whose last statement is an array or a
  hash answers its count, as a scalar-context call site counts it.  perl's
  one exception, `<>` in list context, has no dispatch in PCL (#5541).
  Example: Math::BigInt's `/` (bdiv) answers (quotient, remainder) in list
  context, so `my @q = (Math::BigInt->new(7) / 2)` is ONE element, 3.

  **The other operand is its SCALAR value (normative, s543t, task #5468).**  A
  bare array or hash operand beside an overloaded one reaches the handler as
  its count -- the coercion the plain arm makes in `to-number` -- coerced once
  in `p-call-overload` for every key, either side, the comparisons, `x`, `.`
  and the compound forms; a REFERENCE stays the reference.  Example: under
  `use bigint`, `@i - 1` is `scalar(@i) - 1`, and `@rows == 2` over array
  references compares the count.

  **The function-like keys (normative, s543t, task #5467).**  `abs` `int`
  `sqrt` `sin` `cos` `exp` `log` `atan2` `neg` `!` `~` `x` `.` `bool` `""`
  `0+` `-X` reach the class's own handler; without one the dispatcher's
  first switch decides: `int` and `-X` delegate to the conversion (never
  `nomethod`, unless `fallback => 0` forbids the delegation), `abs` has its
  own derivation; a `-X` handler's answer is truth-tested as perl's
  filetest does (its `bool` runs, #5792); `qr` (#5542) and `<>` (#5541) are
  not dispatched.
  Example: `int(Math::BigInt->new("12345678901234567890123"))` is a
  Math::BigInt, so `int($n / 7)` in a base-conversion loop stays exact.

  **The assignment keys and the copy constructor (normative, s543t, tasks
  #5501 #5544).**  `$a OP= $b` with a blessed `$a` asks the class's OWN `OP=`
  handler first (`+=` `-=` `*=` `/=` `%=` `**=` `x=` `.=` `<<=` `>>=` `&=` `|=`
  `^=` and, since s543af, `&.=` `|.=` `^.=`; the LEFT operand only), calls it
  as a MUTATOR -- the third argument UNDEF -- and assigns what it returns;
  without one the dispatcher's assignment path decides (the left's `OP`
  under a fallback that allows autogeneration, also a mutator call; the
  right's `OP` swapped; `nomethod` and the die named `OP=`), else the
  base operator's ordinary operation.  ONE place, `%p-assign-op`.
  Example: `use bigint; for (my $i = 0; $i < 5; $i++) { push @a, $i }`
  keeps `0 1 2 3 4` (Math::BigInt's `++` is `binc` in place, run on a copy).

  **The copy step (normative, s543t #5501 #5544; s544a #1006).**  Before a
  MUTATOR handler runs, the object goes through ONE copy step,
  `%p-mutator-operand`, at every site perl copies at (gv.c's `force_cpy`
  list): the class's own `OP=` or `++` / `--`; `++` / `--` through `+=` /
  `-=`; `nomethod` for an assignment variant; `nomethod` for `++` / `--` under
  a fallback that allows autogeneration.  The copy is made through the
  class's `=` handler (inherited too) when it has one; else, for a
  PLAIN-SCALAR object -- `bless \$n` whose referent holds a number, a string
  or undef, not a reference, a filehandle, a glob or an lvalue -- under
  `fallback` undef or 1, through perl's OWN copy: a new scalar with the same
  value, blessed into the same class (gv.c `case copy_amg`; the dispatcher's
  `=` row, `%p-amagic-copy`); else there is no copy and the mutator runs on
  the object itself.  The copy is what the place holds afterwards: an `OP=`
  handler's answer is assigned, a `++` handler's answer is discarded and the
  copy is the new value.  NOT copied, as in perl: `OP=` autogenerated from
  `OP`, `++` from `+` (their answer replaces the place), a RIGHT operand's
  handler.  What PCL cannot know, having no reference counts: (1) whether the
  object is SHARED -- perl copies only an object held by two places, PCL
  whenever perl would copy a shared one, so an object held by ONE variable
  gets a new address (a `=` handler one extra call; an inside-out object,
  whose data sits in a table keyed on the address, loses it unless its class
  has `=`); (2) the refusal for a shared object perl cannot copy (a hash or
  array object, a scalar holding a reference, `fallback => 0`): perl calls
  `nomethod("=")`, mutates in place under fallback 1, or dies `Operation
  "="`; PCL mutates in place.  Both are listed (docs/not-supported.md
  ns-overload-copy-constructor).  Example: with `package Num; use overload
  '++' => sub { ${$_[0]}++; $_[0] }, '""' => sub { ${$_[0]} };` and `sub new
  { my $n = $_[1]; bless \$n, $_[0] }`, `my $o = Num->new(5); my $c = $o;
  $c++;` leaves `$o` at 5 and `$c` at 6, as in perl.

- **Conversion derivation.** The three conversion operators derive from one
  another when a class does not declare the one being asked for, in a fixed
  preference order (perl's `Perl_amagic_call`):

  | asked for | first fallback | second |
  |---|---|---|
  | `""`   | `0+`  | `bool` |
  | `0+`   | `""`  | `bool` |
  | `bool` | `0+`  | `""`   |

  so a class with only `0+` stringifies through it, and an object whose
  `0+` returns 0 (or whose `""` returns `""`/`"0"`) is **false** — a
  blessed reference is not unconditionally true once its class overloads a
  conversion. `fallback => 0` forbids the derivation outright (perl dies
  `Operation """": no method found`, and so does PCL since s543af), and a
  class with NO conversion and no fallback dies too (`"$o"` on a class with
  only `+`).  `nomethod` answers a conversion too, with the conversion's own
  name as the fourth argument. One reading: `%p-conversion-value` (the own
  handler inline) and the dispatcher's three conversion rows.
  **A conversion that answers the object ITSELF** (normative, s551a, task
  #6156) -- a reference to the same referent, `return $self` from a `bool`,
  `""` or `0+` handler, own or derived -- is not converted again (that is the
  same call forever): the ORDINARY conversion of the reference runs, as perl's
  sv.c does when `SvRV(tmpsv) == SvRV(sv)` -- true, `CLASS=HASH(0x..)`, the
  address.  An answer that is ANOTHER overloaded object is converted through
  its own class (`bool` answering an object whose `bool` is 0 is false).  The
  test is `%p-conversion-self-p`, inside `%p-conversion-value`, so the three
  conversion sites share it.  And the modifying string operators `chomp` /
  `chop` read their scalar as perl does -- its stringification, overloading
  included -- so `chomp $obj` of an object whose `""` ends in a newline
  leaves the plain string without it (`%p-box-string-for-write`).

- **The dereference overloads `@{}` / `%{}` (normative, s536b, task #4305).**
  EVERY array dereference of an object whose class (or an ancestor)
  overloads `@{}` -- and every hash dereference under `%{}` -- dereferences
  what the handler answers, whatever the object's referent is: a blessed
  scalar ref, a hash object overloading `@{}`, and an ARRAY object
  overloading `@{}` too.  perl's `amagic_deref_call` loop: call
  `handler($obj, undef, "")` in scalar context; a non-reference answer dies
  `Overloaded dereference did not return a reference`; an answer pointing at
  the SAME referent stops (the native dereference -- the recursion-safe
  handler that returns its own object); a new overloaded object is asked
  again.  One resolver, `%p-deref-overload`, asked at every container entry
  (element read / write, `@$x` / `%$x`, `$#$x`, slices through those,
  exists / delete, the deref assignments, a subscript chain's intermediate
  levels); while no class in the image has registered either handler it is
  one fixnum test (`**p-deref-overloads**`).  Example: Mojo::DOM58 (a blessed
  SCALAR ref) overloads `@{}` to its child nodes, so `$dom->[0]` is the
  first child.  `&{}` is p-funcall-ref's (#3395); `${}` (`$$o`, `${$o} =
  ...`) and `*{}` (`*{$o}{NAME}`) go through the same resolver since s543af
  (#5762), behind the same one-fixnum test.

### 3.5 `%` has TWO regimes, and the RIGHT operand picks one (normative, s473d)

perl's `pp_modulo` is not "truncate both, then take the remainder"; the
truncation is only one of its two regimes, and a backend that implements the
other one wrongly is wrong on ordinary programs (`5 % $inf` is 5).  The rule,
on the two MAGNITUDES with the signs put back at the end:

* **UV regime** — `|right| < 2**64`.  Both operands truncate toward zero to
  integers, and the answer is an integer carrying the RIGHT operand's sign.
  So `5 % 3.7` is 2, `-5 % 3` is 1, `5 % -3` is -1, and `5 % 0.5` **dies**
  "Illegal modulus zero" — the fatal is on the TRUNCATED right operand.
* **NV regime** — `|right|` is an infinity, a NaN, or at least `2**64`.
  Nothing truncates: `dans = fmod(|left|, |right|)`, then
  `dans = |right| - dans` when the operand signs DIFFER and `dans` is
  non-zero, then negate when the right is negative.  **The answer is a
  float.**  So `5 % inf` is 5, `-5 % inf` is `Inf`, `5 % -inf` is `-Inf`,
  `-5 % -inf` is -5, `5.7 % inf` is 5.7 (not 5), and `-5 % 1e20` prints
  `1e+20` rather than the exact integer 99999999999999999995.  Only an
  infinite or NaN LEFT operand — or a NaN right one — gives NaN.
* **The promotion, with its rounding.**  When `|right|` fits but `|left|`
  does not, perl promotes to the NV regime and **rounds BOTH magnitudes to
  nearest** (`floor(x + 0.5)`) first.  That is a real quirk with visible
  answers: `1e30 % 3.7` is 0 (the modulus becomes 4), `1e30 % 0.5` is 0 (it
  becomes 1), `1e30 % 0.25` **dies** (it becomes 0), and `inf % 0.5` is NaN.
  An exact integer right operand keeps no float for the rounding to see, so
  `1e30 % 3` is 1 while `1e30 % 3.7` is 0 — in this op an IV and an NV of
  the same value are NOT interchangeable.

`fmod` here is C's, i.e. exact: `x - trunc(x/y)*y` with no rounding of the
result.  A host whose remainder rounds the quotient into a float first (CL's
`REM` does) computes something else — `1e30 % 1e20` is 19884624838656, not 0.

### 3.6 `**` returns a FLOAT unless perl is sure of an integer (normative, s473d)

`pp_pow` uses integer arithmetic only where the result provably fits, and
which branch fired is **visible in the answer's spelling** (§3.2's `%.15g`):

* both operands integers and the exponent non-negative, and the base's
  magnitude is a **power of 2** (0 and 1 count): repeated squaring in
  **doubles** — perl does this deliberately, because powers of two are exact
  in a double and `2**N` is the shape programmers watch.  So `2**10` is the
  float 1024, and `2**52` prints `4.5035996273705e+15`, `2**63`
  `9.22337203685478e+18`, `2**64` `1.84467440737096e+19`.
* both integers, exponent non-negative, any other base: **integer**
  arithmetic while `exponent * bitlength(|base|) <= 64`.  `7**19` (57) is the
  exact 11398895185373143; `3**40` (80) and `4**31` (93) are floats.
* everything else — a negative exponent, a non-integer operand, an infinity,
  a NaN: C's `pow`.

**"Integer" means SvIV_please, not the representation** (normative, s500p
#2450): an operand that is a double whose value is an integer of magnitude
below 2^53 counts as that integer for the branch choice above (sv_2iv sets IOK
only below NV_PRESERVES_UV_BITS; at or past 2^53 it stays an NV).  So
`1e3 ** 5`, `"1e3" ** 5` and `1000.0 ** 5` all print `1000000000000000`,
`7.0 ** 19` is the exact 11398895185373143, `1e16 ** 1` stays `1e+16`, and
`-0.0 ** 3` is the integer branch's `0`.

`pow`'s edges are C's, and a host must not substitute its own: a **finite
negative** base with a **finite non-integer** exponent is **NaN** (CL's `expt`
answers a complex number, which is not a Perl value), a **zero** base with a
negative exponent is `+Inf` (not a division-by-zero error), and an **infinite**
base keeps C's answers — `(-Inf)**2.5` is `Inf`, not NaN.

**Consequence for a host with exact bignums:** an exact `2**64` is not perl.
PCL's own `pack` implementation depended on the exact value and had to build
it by repeated multiplication instead (`unpack("q", pack("q", -1))` answered 0
once `**` became faithful).

### 3.6a A too-wide integer LITERAL is a double (normative, s523b, task #2016)

perl's tokenizer holds a decimal integer literal as an IV / UV when it fits and
as an NV otherwise -- at compile time, before any arithmetic.  So a decimal
literal whose MAGNITUDE is above 18446744073709551615, and a hex / octal / binary
literal above 64 bits, IS the double perl would hold, and prints through `%.15g`.  ARITHMETIC that
crosses the 64-bit range stays exact (§3.6, `not-supported.md` "Integers are
unbounded") -- and a NEGATIVE literal is perl's negation of a UV, i.e.
arithmetic: `-9223372036854775809` stays exact (op/64bitint.t compares such
results exactly) -- and an `overload::constant` handler (`use bigint`) still receives
the literal's source text before this rule applies.

```perl
print 18446744073709551615;    # 18446744073709551615 (a UV)
print 111111111111111111111;   # 1.11111111111111e+20
print 18446744073709551615 + 1;  # 18446744073709551616 under PCL (#1513)
```

## 4. Context (scalar / list / void)

The dynamic variable `*wantarray*` carries the calling context:

| value | meaning |
|---|---|
| `t` | list context |
| `nil` | scalar context |
| `:void` | void context |

**Call sites bind it** where the callee is context-sensitive, and the bind
is **named** (s414, #281 item 1) — these four macros are the emitted
spelling:

| emitted form | expands to | meaning |
|---|---|---|
| `(p-list-ctx BODY…)` | `(let ((*wantarray* t)) BODY…)` | list context |
| `(p-scalar-ctx BODY…)` | `(let ((*wantarray* nil)) BODY…)` | scalar context |
| `(p-void-ctx BODY…)` | `(let ((*wantarray* :void)) BODY…)` | void context |
| `(p-caller-ctx BODY…)` | `(let ((*wantarray* *pcl-caller-wantarray*)) BODY…)` | propagate the caller's context (`goto &sub`, tail call) |

**A built-in call is bound only when the built-in is in
`%WANTARRAY_SENSITIVE`** (`Pl/ExprToCL.pm`, s510c, #2775), which must
therefore list every runtime built-in that reads `*wantarray*`; any other
built-in is emitted bare in every slot (`print lc $x` is
`(p-print (p-lc $x))`).  A user sub call is always bound (unless the
`insensitive-call` pass licenses its bare form), and an aggregate assignment
whose value reads the context (`p-list-=`, `p-hash-=`) is bound to the `=`
node's own context, whatever its right-hand side.

**An insensitive-call site** (normative, s551d, task #6560).  A call of a sub
its own unit proved `:wantarray-insensitive` (§5.1's p-sub fact: no `wantarray`,
every return scalar-shaped) is emitted `(p-insensitive-call CTX CALL)`, CTX
the site's static context (`t` / `nil` / `:void`).  It is not a fifth context:
it expands to ONE copy of CALL (a `dynamic-extent` local function) run
**without** the bind while the defglobal `*p-insensitive-intact*` is true, and
inside `(let ((*wantarray* CTX)) …)` once it is false.  The proof is about ONE
BODY, the site spends it on the NAME, and a run-time replacement (Memoize's
wrapper, a mock `*f = sub {…}`, `local *f = …`, an `eval "sub f {…}"` that
reads `wantarray`, an import over the local sub) gives the name another body
that may read its context.  The guard flips ONE WAY, to false, when a name a
p-sub install marked proven (the `:wantarray-insensitive` fact on `p-sub`) is
left holding anything but a body some unit proved: every code-slot write asks
`%p-insensitive-guard` after it -- the three install writers through
`%p-note-sub-install` (p-sub, the glob assignment's CODE arm, the glob copy),
the rest directly (the import's function arm, `use builtin`, `\&f = \&g`,
`undef &f`, `undef *f`, `local *f` and its restore).  An unbound proven name
flips it too: a call then reaches AUTOLOAD, which may read its context.  A name
nobody proved never flips it (an import into a fresh name, AUTOLOAD installing
one, a module's own subs), nor does a proven body replaced by another proven
body (`eval "sub f { 7 }"`): no site can tell.  The fact does not cross units
(`sub_info` is built per file and per eval text from its own subs), so no eval
cache key depends on it.  A void site in a statement whose ambient is already
`:void` binds nothing either way and stays bare.  `PCL_OPT=-insensitive-call`
emits the ordinary bind.  **The residue** (listed, `docs/not-supported.md`
ns-insensitive-begin-window): a site that runs BEFORE its own unit's proven
`sub f` is installed -- a BEGIN block between an import of `f` and the file's
own `sub f` (perl warns "Subroutine f redefined") -- calls the imported body
without the bind.

The expansion is exactly the `let` it replaces — same binding, same body,
identical code after macroexpansion, no runtime cost. There is no fifth
context: the compiler-side builder (`Pl::CLForm::ctx_bind`) dies on an
unknown one.

**A consumer must accept both spellings.** The bare
`(let ((*wantarray* V)) …)` still appears wherever the context bind rides
along with a second binding — the `sort $var LIST` comparator binds
`*package*` alongside it — and in statement classes still emitted as v1
text. Anything that pattern-matches through a context wrap must peel
either form; the runtime does it with one `%p-strip-ctx` (used by
`%p-fh-arg`'s bareword-filehandle recovery and `p-list-=`'s
undef-placeholder test — a wrap those cannot see past silently changes
behaviour).

`return EXPR` and sub-tail positions inherit the frame's context. `p-sub`
snapshots the value at entry into `*pcl-caller-wantarray*` so nested binds
inside the body don't lie to `(p-wantarray)`, which maps t→`1`, nil→`""`,
:void→`undef`.

**A REQUIRED file's top level runs in SCALAR context, whatever the caller's**
(normative, s529a, task #3524).  perl's `require` forces scalar context on
the file, so `wantarray` there is `""` for every spelling — `@a = require M`,
a void `require M`, `eval { require M }`, `require "x.pl"`.
`p-load-module-cached`, the one loader both require entries (`p-use` and
`p-require-file`) reach, binds `*wantarray*` and `*pcl-caller-wantarray*` to
nil around the module body, for the fasl load and the text run alike.
`do FILE` is not a require and keeps the caller's context (`p-do`).

**Statement (void) position — the sub-body regime.** A sub body with more
than one statement (or a single compound) is wrapped ONCE in
`(p-void-ctx …)`; every non-tail statement inside then
trusts that ambient and emits no bind of its own.  The tail (implicit
return) statement restores the caller's context at the innermost
expression-statement level: `(p-caller-ctx TAIL-FORM)` — a compound tail
(if/elsif chain) carries the restore on each
branch's leaf value statement, never around the whole compound (its
non-tail inner statements stay in the :void ambient).  Explicit `return`
needs no restore: the `p-return` macro evaluates its values under
`*pcl-caller-wantarray*` itself.  A body that is a single non-compound
statement skips the regime entirely (no binds at all — the tail already
inherits the caller's dynamic context).  `do{}`/`eval{}` blocks and
map/grep/sort bodies are regime *boundaries*: they run in their own
caller's context, so void statements inside them carry per-statement
`(p-void-ctx …)` wraps.  Toplevel (non-sub) statement
position emits per-statement binds only where the form is
context-sensitive (user funcalls, g-modifier matches).

**The comma OPERATOR's operands (normative, s543aa, task #5460).**  In LIST
context a comma is a list and every operand is LIST.  In any other context it
is perlop's comma operator: the LAST operand has the operator's own context,
and every other one is evaluated for its effects only -- VOID where the
context is known (a void statement `f(), $x = 1;`, a scalar `my $y = (f(),
g())`: f in void), the CALLER's where it is a valued tail (inherit: perl runs
`a()` of `sub t { a(), b() }` in the context t was called in, scalar
included); a VOID comma's last operand is void too.  One rule for the bare
comma (`progn`) and the parenthesised one (a multi-child `tree_val`),
`PExpr::_comma_operand_context`; a scalar comma's void operands at a nested
position carry an EXPLICIT `(p-void-ctx …)` (an enclosing call's
argument-list binding is the ambient there, never the regime's :void).  A
VOID comma is `(progn …)`; a valued tail is `(p-comma KIND A B … Z)`
(normative, s555k, #6883): every operand is evaluated ONCE, in order; the
value is the list of them when `*wantarray*` is `t` -- the list value only
when the caller asks for a list -- and Z's otherwise.  KIND says how the list
is built: `:scalars` (each operand is provably one scalar: `(vector A … Z)`)
or `:flatten` (`p-flatten-args`: aggregates and call results spread); any
other KIND is an error at expansion.  Each operand stands in the text ONCE:
the two arms written out held it twice, 2^depth copies of the innermost
operand of a nest (Moo's constructor for 8 attributes was one 756,414-char
form).  Example: `sub f { $_[0], @x }` ends in `(p-comma :flatten (p-aref @_
0) @x)`.  `return A, B` in scalar or void context evaluates A (it was skipped).
Example: `my $s = "aaa"; $s =~ /a/g, $x = 1;` leaves `pos($s)` 1 (the match
ran in void, a scalar //g), where the LIST operand reset it to undef.
"The caller's" is perl's rule for a tail whose context perl decides at RUN
time: a sub's own tail, and the if / else arms, bare blocks and do / eval
blocks that ARE that tail.  Where perl knows the tail's context when it
compiles it -- a do / eval block in a known scalar context (`my $x = do {
a(), b() }`), a grep / sort block, the last statement of a do-FILE / require
/ eval-STRING unit evaluated in scalar context -- perl runs the non-last
operands in VOID; PCL lowers those tails as inherit too and runs them in the
dynamic (scalar) context: an open divergence, task #5704 (visible only
through `defined wantarray`).  The parenthesised LEFT operand of `x` is
reached by the void rule as well (`my $w = (ctx(), ctx()) x 2` runs the
first `ctx` in void; perl: scalar): an open divergence, task #5707.  A
signatured sub that v1 lowers whole
(`Parser2::_fallback_stmt` -> `Pl::Parser::_process_sub_statement`: a
signature `_normalize_signature_subs` leaves, every signature under
`PCL_OPT=none`) lowers its valued tail statement inherit as well, never void
(s543aa WIP 9).

For a translator: this is a hidden argument threaded through every call,
defaulting to "inherit". Context-sensitivity is *observable* — `wantarray`,
list-vs-scalar returns, `=~` in list context returning captures — so it
cannot be erased statically in general.

### 4.1 A call's ARGUMENT context is a fact of the callee's SIGNATURE (normative, s492b, task #2004)

The context a call evaluates its arguments in is decided by the callee, never
inherited from the context the call itself sits in.  For a core builtin the
signature IS its prototype, read from the running perl
(`prototype("CORE::NAME")` — the authority the runtime's `%pcl-core-prototypes`
is built from): every argument at and after the first slurpy slot (`@`/`%`) is
LIST context, a `$` / `_` / `+` / `*` slot is SCALAR, a reference slot (`\@`,
`\%`, `&`) inherits.  The builtins perl gives no prototype (`print say printf
system exec chop chomp split eval defined`) are ONE explicit table beside it.
The `map`/`grep`/`sort` arm stays, because it answers a STRUCTURAL question
(which child is the list), not a context one.

    my @t = localtime;
    my $s = sprintf("%02d:%02d", @t[2,1]);   # "14:35" — the slice is a LIST
    my $k = pack("ss", @_[4,5]);             # two shorts, not one element

**An `&NAME(LIST)` call has no signature** (perlsub: the & form ignores the
prototype; task #3859): LIST is passed in LIST context as the flat `@_` it
is -- no `$` slot, no reference slot.  The one reading is
`Pl::PExpr::call_prototype` (undef for a `force_user_sub` call), asked by the
argument context and by the emitter alike.  Because an argument may then be an
array or a list-context call's vector, the call is emitted as
`(p-amp-spread (NAME ARGS...))`, which spreads such arguments at the call: a
Perl-defined sub would flatten them itself, a sub the runtime defines natively
with a fixed lambda list (the TAP entries) cannot.

    sub g ($) { print "[@_]" }  sub L { (7, 8) }
    &g(L());          # [7 8] -- (p-amp-spread (pl-g (pl-L))), L in list context

**Never for a `CORE::`-qualified name (normative, s532a, #4362).**
`&CORE::NAME(LIST)` is the BUILTIN called with its own arity (perl's
pp_coreargs: `&CORE::ucfirst(1,2)` dies "Too many arguments"), so it lowers
as the builtin call, never `p-amp-spread` -- the one predicate is
`Pl::PExpr::amp_ignores_prototype` (force_user_sub and not `amp_core`).  A
runtime MACRO head (`p-binmode`, `p-push`, `p-open`) cannot be applied, and
`p-amp-spread` refuses one at expansion time.  `&CORE::binmode(\*STDOUT)` ->
`(p-binmode ...)`.  NOT modelled: the coreargs arity CHECK itself (#1577):
`&CORE::exit((1)x2)` exits with 2 where perl dies "Too many arguments".

**A runtime SUB whose plain call is a MACRO has a function TWIN (normative,
s553e, #6624).**  Its prototype hands it a variable, so the plain call needs
the variable's place; `&NAME(LIST)`, `&NAME;` and the code ref `\&NAME` ask
no prototype and reach the twin (`p-def-amp-twin NAME TWIN`), which takes the
references perl passes there.  Today the one such sub is
`Internals::SvREADONLY` (prototype `\[$%@];$`):

    Internals::SvREADONLY(@a, 1);       # the macro: the variable @a
    &Internals::SvREADONLY(\@a, 1);     # the twin: a reference to it

Three sites read that same rule, and each was a silent wrong before it:

* **A LIST SLICE's list and its INDEX list are always LIST context.**
  `(localtime)[5,4,3]` inside a scalar-context `sprintf` is three values, not
  `(progn 5 4)`.  The slice's own RESULT still obeys §3.2e — its LAST selected
  element in scalar context, which is perl's comma-operator rule, not the
  index.
* **The RHS of a LIST assignment is LIST context whatever shape the LHS has**
  (task #2090): `my ($first, @rest) = <$fh>` reads the whole handle and
  `my $n = () = <$fh>` counts its lines.  There is no second variable beside
  `*wantarray*` for this: a ternary lvalue (`($seen ? $d : $n) = <FH>`) is not
  a list assignment in perl either, and is lowered as the scalar assignment it
  is.  The LHS is read THROUGH a unary `+` (normative, #1956;
  `Pl::PExpr::thru_unary_plus`, the node the `+` arm emits): `+() = LIST` is
  `() = LIST` -- the spelling `is +()=eval '++', 0` needs, since `is ()`
  would be a call -- so the VALUE of an empty-LHS list assignment is perl's:
  NOTHING in list context (`show(+() = (7,8))` passes no argument) and the
  RHS COUNT in scalar context (`my $n = +() = (7,8)` is 2).  Before, the `+`
  made the LHS a scalar lvalue, the RHS took scalar context and the
  assignment answered the RHS's last element.
* **The bound operand of `=~` / `!~` is SCALAR context** (task #2102), whatever
  context the match sits in — `` print "[", `cmd` =~ s/\n//r, "]" `` binds the
  captured string, not an array.  The pattern / replacement child keeps the
  match's own context, so a list-context `m//g` still collects every match.
* **The REFERENCE operand of a deref is SCALAR context** (task #3435) — the
  base of `->{…}` / `->[…]` (and `$$r[i]`, `${ E }{k}`), and the operand of a
  sigil cast `@{ E }` `%{ E }` `${ E }` `$#{ E }` `&{ E }` — whatever context
  the deref sits in: `print f()->{k}` calls `f` in scalar context
  (`(p-gethash-deref (p-scalar-ctx (pl-f)) "k")`).  A LIST SLICE base
  (`(f())[0]->{k}`) is the exception above and stays LIST.
* **An ELEMENT's subscript is SCALAR context** (tasks #3863, #3865, #4062): a
  bare array as the whole key keys on its COUNT (`$h{@a}` is `$h{scalar
  @a}`), through ONE emitter rule (`_hash_key_form`, wrapping it in
  `p-scalar`) that the read, the store, `exists`, `delete` AND the `local`
  element forms (`local $h{@a} = V`, `local $r->{@a}`, `local ($h{@a}, ...)`,
  via `ExprToCL::generate_hash_key` from the v1 seam) all take.  A SLICE's
  key list stays LIST (`local @h{@a}` localizes each key).  The bare
  aggregate is the ONE aggregate-leaf rule's (`_aggregate_leaf_count_form`,
  s545c task #5888): a Symbol or a Magic token, `@` or `%`, or a cast of one
  -- `$h{@_}` in a sub is `$h{scalar @_}`, `$h{%k}` keys on the key count.
  A MULTI-key subscript joins its parts with `$;` as `join($;, LIST)` does,
  each part a join operand of its own, so an array part SPREADS: `$h{@a, 1}`
  is `(p-join |$;| @a 1)`.
* **A top-level `and` / `or` / `xor` ends `return`'s operand** (normative,
  s556e, task #8527): `return X or Y` is `(return X) or Y`, emitted as
  `(p-or (p-return X) Y)` -- X is returned in the caller's context (`return @a
  or die` hands the list over), Y is lowered (a syntax error in it is one) and
  never run.  The ceiling is every paren-less list operator's
  (`Pl::PExpr::_listop_arg_ceiling`): `Pl::Stmt::break_shape` only reports the
  word (`low_word`) and the statement goes to the expression parser whole.
  `||`, `//`, `&&`, `?:` bind tighter and stay in the operand.
* **`return`'s parentheses are a TERM of its list, never call parens**
  (normative, s543j, task #5373): `return` is a list operator that is never
  a function, so `return (1, 2), 3` returns 1, 2, 3 and `return (1, 2) x 2,
  3` returns 1, 2, 1, 2, 3; an operator after the parens is read as always
  (`return (1) + 2` is 3).  Every other list operator keeps perl's "looks
  like a function" reading (`print((1, 2), 3)`, `die ("A"), "B"`).  Without a
  comma after the parens both readings are one list, and `return (A, B);`
  lowers to `(p-return A B)` as before.
* **An AGGREGATE LEAF in a core builtin's `$` slot, and as the bound operand
  of a match, is its COUNT** (normative, s543j, task #2030): a bare `@a` /
  `%h` (`@_` and the punctuation aggregates too) or a cast `@$r` `@{E}` `%$h`
  `%{E}` there is emitted `(p-scalar X)` -- `sprintf(@arr)` formats with the
  element count, `join(@s, "p", "q")` joins with it, `@a =~ /3/` matches
  `scalar(@a)`.  The slot is the prototype's (`core_arg_context`, the reading
  the argument's SCALAR annotation came from), so a reference slot (`\@`:
  `push`, `splice`) keeps the container and a slurpy slot the list; a
  consumer that counts by itself (`$n = @a`, `@a + 0`, `scalar(@a)`) keeps its
  own form.  Example: `my $s = sprintf(@arr)` lowers to `(p-sprintf (p-scalar
  @arr))`.
* **A context an emitter imposes after annotation reaches an INHERITING
  child** (normative, s543j, tasks #5125 #5230; the #611 push-down's rule
  carried through the two value-passing operators).  (a) An INHERIT comma
  list -- a valued tail: a sub, `do` or `eval` block's last statement -- is
  its LAST element in the context the value is read in: that element
  INHERITS `*wantarray*`, so the list arm reads it in list context and the
  scalar arm in scalar (`my $r = do { 1, <$h> }` reads ONE line; `sub f { 1,
  g() }` called in scalar context calls `g` in scalar); a ONE-element layer
  passes the context on as well (`sub t { $_[0] and 3, 4 }` is 4 in scalar
  context).  (b) A short-circuit
  operator (`&&` `||` `//` `and` `or`) is its RIGHT operand's value in the
  operator's own context, re-derived at emission from the operator's context
  as a ternary's branches are: `my $x = (1 and 2, 0)` is 0 (the comma list
  in scalar context), `((1 and 2, 0) or (3, 4))` is `3 4`.  Example: `sub f {
  1, g() }` lowers to `(if *wantarray* (p-flatten-args (list 1 (pl-g)))
  (progn 1 (pl-g)))`.
* **The RIGHT operand of a compound assignment is SCALAR context, whatever
  the target** (normative, s543v, task #5464).  Every `OP=` -- `+=` `-=`
  `*=` `/=` `%=` `**=` `x=` `<<=` `>>=` `&=` `|=` `^=` the string-bitwise
  three, `||=` `&&=` `//=` and `.=` -- evaluates its right side in scalar
  context, for a scalar target and an element target, in a statement or in a
  value position: a slice there is its LAST element, an array its count, a
  call sees `wantarray` false.  The context is the operator node's own fact
  (`PExpr::child_context`), never the statement's, so `$C[0] += @v[1]` and
  `$s += @v[1]` cannot disagree.  Example: `$C[0] += @v[1]` lowers to `(p-incf
  (p-aref @C 0) (p-list-scalar (p-aslice @v 1)))`, and `$h{k} ||= f()` with
  a context-sensitive `f` to `(p-or-assign (p-gethash %h "k") (p-scalar-ctx
  (pl-f)))`.
* **THE PLACE OF A LOGICAL OR COMPOUND ASSIGN IS EVALUATED EXACTLY ONCE**
  (normative, s555ab, tasks #7740 #1351).  In `PLACE OP= VALUE` -- `||=`
  `&&=` `//=`, the arithmetic, string and bitwise family, `.=` -- and in `++`
  / `--`, every subexpression of PLACE (the container, the reference, the key,
  the index) runs ONE time, for the read and the store together; a logical
  assign that short-cuts stores nothing and does not run VALUE.  This holds
  for every kind of place: `$h{K}`, `EXPR->{K}`, `EXPR->[I]`, `${ EXPR }`, a
  slice, an lvalue builtin, a box accessor (`@{ EXPR->{k} ||= [] }`), an
  assignment (`(my $x = f()) ||= V`) and a ternary, which is the operator on
  the CHOSEN arm.  The macros take the place from ONE function,
  `%p-elem-place-form`; none writes a place form twice into its expansion.
  Example: `sub name { shift->{name} ||= "x" }` is `(p-or-assign
  (p-gethash-deref (p-shift @_) "name") "x")`, which reads as `(let* ((R
  (p-shift @_))) (let ((CUR (p-gethash-deref R "name"))) (if (p-true-p CUR)
  CUR (p-setf (p-gethash-deref R "name") "x"))))`.
* **A SLICE ASSIGNMENT evaluates its container ONCE, after the right side**
  (normative, s555ab): `@{ EXPR }{LIST} = V` / `@{ EXPR }[LIST] = V` run EXPR
  one time however many elements are stored.  **The value of postfix `$$r++` /
  `$$r--` is the referent's OLD value** by the same rule as a plain scalar's:
  undef is 0 for `++` and undef for `--`, a string is handed back unchanged,
  a tied referent is asked one FETCH and one STORE.
* **`&&=` CREATES a missing element although it stores nothing** (normative,
  s555ab, #1542): the element is fetched as an lvalue, so after `$h{x} &&= 1`
  the key exists (undef), `$a[2] &&= 1` grows the array to 3, and
  `$r->{k} &&= 1` vivifies `$r` and the key.  The value answered is the
  element's old one.  A tied container is asked one FETCH and no STORE.

## 5. Calling convention

### 5.1 Definition

```lisp
(p-sub pl-NAME LAMBDA-LIST FACTS body…)
```

registers the function (visible to compile-time `BEGIN` code — the whole
| `:attributes` | a list of strings (`("lvalue" "method")`) | every attribute on a named sub's definition except a prototype (normative, s514e / #3162).  **Run-time meaning:** the `p-sub` expansion calls `(%p-apply-sub-attributes FN PKG ATTRS)` after installing the function: the built-in ones (`lvalue` `method` `const`) are recorded in the sub-attribute registry beside the prototype registry (what `attributes::get` reads, never the prototype); any other is handed, as perl does, to `attributes->import(PKG, \&f, LIST)` -- PKG's `MODIFY_CODE_ATTRIBUTES`, else `Invalid CODE attribute: NAME`.  An anonymous `sub :lvalue {…}` reaches the same function through a `__pcl_set_attributes(sub {…}, 'lvalue')` call around its lambda.  Recording `lvalue` changes nothing about the lowering: lvalue-ness is a compile-time fact.  Example: `sub lv :lvalue { $x }` → `(p-sub pl-lv (&rest %_args) (… :attributes ("lvalue") …) …)` |
form is inside `eval-when`) and wraps the body so that at **every call**:
1. the call FRAME is recorded -- the caller's package, the sub, the call site's location registers and the context (for
   `caller()`; §7.3c),
2. `*pcl-current-package*` becomes the package the sub's CODE was compiled
   in: the `:package` fact when present (a qualified name defined from
   another package, below), else the package of the sub's name,
3. `*pcl-caller-wantarray*` snapshots `*wantarray*`,
4. the body runs inside `(p-sub-frame …)` — the sub's return frame:
   a `(catch :p-return …)` whose value then goes through perl's LEAVE
   rule, `%p-leavesub` (§5.3).

**A sub's name is its OWN package's symbol (normative, s519b, task #3405).**
The runtime's built-ins that stand for a perl sub (`pl-NAME`) are exported
from `:pcl` and inherited by every user package, so a `(p-sub pl-NAME ...)`
of such a name in package `E` READS as that inherited symbol; the install reserves the name in `E` instead (a shadow in
the package in effect), defines `E::pl-explain`, and leaves the inherited
function untouched -- perl's `sub NAME` in package `E` is `E::NAME`,
a method of `E`, and never redefines another package's sub.  (The TAP layer's
names left `:pcl` in s555ae: they are subs of `Test::More`, #7671.)

```perl
use Test::More; package E; sub explain { "ex" } package main;
print E->explain;   # ex -- and Test::More's explain still works
```

`(p-declare-sub pl-NAME)` is a forward stub so earlier code can reference
the name; it is normally overwritten by the real `p-sub` before anything
calls it.  **A sub the file DEFINES is declared `(p-declare-sub pl-NAME
:body)`, which RESERVES the name at the head of its section (normative,
s519b, #3405)**: every form read after it -- a call written ABOVE the
definition among them -- reads the package's own symbol, never the inherited
`:pcl` one.  A qualified definition written in another package's section
carries its qualifier, `(p-declare-sub E::pl-explain :body :E)`, and is
reserved in `E`.  A bodyless `sub ok ($@);` reserves nothing (a declaration
of an inherited name keeps reading it).  A definition made by a STRING EVAL
is reserved only when the eval runs, so code read before it keeps the
inherited symbol (#3430).

```perl
package E; sub a { explain() } sub explain { "E" }   # E::a() is "E"
```

**The file's own bodyless `sub NAME;` is `(p-declare-sub pl-NAME
:forward)` (normative, s536b, #4561):** perl's forward declaration IS a stash
entry -- a CV with no body -- so `keys %Pkg::` lists it, `exists &NAME` is
true and `defined &NAME` false; the bare `(p-declare-sub pl-NAME)` (the
section-head stub every forward declaration also gets, and the cross-section
call stub) and the `:body` pre-declaration of a later-defined sub stay HIDDEN
from the stash view, as perl has no entry for them yet -- and are no CODE slot
(`*NAME{CODE}` is undef, one rule with the view: `%p-stash-sub-p`; s553e,
#6724: namespace::clean's snapshot).  The `:forward` form
sits at the declaration's POSITION in the source-ordered compile stream, so a
BEGIN / `use` written above it does not list it (#4583; the name still
resolves from the section head).  `\&stub == \&stub`: one late-bound ref per
name.  A
glob given a late-bound reference to a stub (`*X = \&stub`) holds that stub:
`exists &X` true, `defined &X` false until the target gets a body
(`%p-lazy-stub-p`, the reading `defined &$code` shares).

```perl
package CW; sub stubsub; package main;
print join " ", keys %CW::;                      # stubsub
*D::copy = \&CW::stubsub; print defined &D::copy ? 1 : 0;   # 0
```

**`defined &NAME` asks what a CALL of the name finds (normative, s548a /
#3101): ONE predicate, `%p-sub-defined-p`, for the literal spelling
(`defined &f`, `defined &Pkg::f`) and the symbolic one (`defined
&{"Pkg::f"}`, `defined &$name`):** a function that is not a forward
declaration's stub and not a late-bound reference to one -- whoever installed
it.  `sub NAME {…}` and a glob assignment record the sub as defined; an import
that COPIES the function (the `@EXPORT` convenience a shim without `import`
gets, `p-import-perl-symbol`) records nothing, and the literal spelling used to
demand the record, so `use File::Spec::Functions; defined &catfile` was false
while `catfile(...)` ran.  Two refinements, both perl's: a literal site loaded
before a stash delete keeps the glob it saw (#3696), a run-time spelling
does not; and a name a package only INHERITS from the runtime is no stash
entry.  `ok`, `note` ... are ordinary subs of `Test::More` (s555ae):

```perl
use Test::More; package R; print defined &{"R::note"} ? 1 : 0;   # 0
```

**FACTS (normative, s469bg, task #1035 step 3)** is a plist at a FIXED
position after the lambda list — **always present, possibly `()`** — holding
what the compiler PROVED about this sub and used to throw away at emission.  A
consumer reads the slot by POSITION, never by shape, and may drop it entirely:
it changes no behaviour and the macro ignores it — except the DECLARED facts
perl exposes at run time, which the macro acts on (below): `:prototype`,
`:attributes` and `:package` (s548a; a consumer that drops the slot must
still honour these three).  The key set is CLOSED at
both ends (an unknown key is an error at macroexpansion):

| key | value | meaning |
|---|---|---|
| `:returns` | `:num` / `:str` | every `return` and the implicit tail value proved the SAME raw family (#77), so a call-site write `my $x = f()` needs no coercion wrapper |
| `:wantarray-insensitive` | `t` | the caller's context provably cannot be observed: no `wantarray` in the body and every returned value is scalar-shaped (§4).  **True-only**: the walk answers 0 on any doubt, so an absent key already says "not proven".  **Read at run time** (s551d, #6560): the install marks the body and the name proven for the insensitive-call guard (§4, `p-insensitive-call`) |
| `:writes-args` | `t` / `nil` | does the sub write through `@_` into its caller's variables (#189, §5.2)?  **Both directions**: the scan answers 1 on any doubt, so `nil` is a real proof that the arguments may be passed by value |
| `:string-eval` | `t` | the body contains a string `eval`.  True-only, and conservative: `->eval`, `eval =>` and a hash key spelled `eval` over-fire harmlessly |
| `:captures` | a list of cell names | the promoted package cells this hoisted sub closes over, recorded by the promotion that PROVED the capture (§2b.3's `:captured` / `:spanning` families) |
| `:prototype` | the text (`"$$"`) | the sub's PROTOTYPE as perl's `prototype(\&f)` reports it: the characters between the parens, whitespace kept — a classic `sub f ($$)`, `sub f ()` (`""`), a `:prototype(…)` attribute (which wins over a signature beside it), and every `use constant` sub (`""`).  A signature — any paren list where the feature is in force — is not a prototype and prints nothing.  **The one fact with run-time meaning (normative, s500a / #2533):** the `p-sub` expansion calls `(p-__pcl_set_prototype FN TEXT)` right after installing the function, so the registry `prototype()` reads holds it from the definition on (an anonymous `sub ($) {…}` reaches the same registrar through a `__pcl_set_prototype` call around its lambda).  Example: `use constant K => 1` → `(p-sub pl-K (&rest %_args) (:prototype "") (progn %_args 1))`, and `prototype(\&K)` is `''`.  This is the SUB's prototype; `prototype("CORE::NAME")` is a different question, answered by the runtime's generated `%pcl-core-prototypes` table (perl's own strings, `tools/gen-core-protos.pl`) — a keyword's string, NIL for the ~70 control-flow words, and the fatal `Can't find an opnumber for "NAME"` for a non-keyword, with the empty name `CORE::` undef rather than fatal (normative, s484a / #1586) |
| `:needs` | a list of class keywords | the OBLIGATION classes this sub's BODY exercises, in §10b's own class names (`:nonlocal_exit.die`, `:dynamic_scope.local`, `:io`, `:regex.native` …) — task #1214.  **The one key here that is a COMPLETE answer rather than a proof-if-present**, so it is always printed and `()` is a real fact: nothing in this sub can throw, so a target needs no frame; nothing localizes, so it needs no save/restore stack (`docs/plan-speed-and-ir-s470.md` §B.3).  It also lets a backend compile a program PARTIALLY — every sub whose classes it implements — and refuse the rest with §9.3b's shape.  Computed by the same walk `pl2cl --manifest` uses, scoped to the body, so the two answers cannot drift |
| `:package` | a package name (`"main"`) | the package the sub's CODE was compiled in, printed only when it is NOT the package of the sub's name: `sub K::m {…}` written under `package main` (normative, s548a / #4941).  **Run-time meaning:** the `p-sub` expansion binds `*pcl-current-package*` to it for the body, so the body's `caller` frames, a symbolic name, a string `eval` and a TAP pattern read by the caller's package (`like($@, '/RE\s+at /')`) see the package perl compiled the body in -- the name's package only decides where the sub LIVES.  A forced-main name (`sub STDOUT {…}` in package Q) lives in main and is compiled in Q the same way.  One reading, `Pl::Parser::sub_code_package`, serves both printers.  Example: `package main; sub K::m { my $n = "f"; &$n() }` → `(p-sub K::pl-m (&rest %_args) (… :package "main") …)`, and the call reaches `main::f`, as in perl |
| `:outline-exits` | `t` | the body holds more `eval { }` / `local` scopes than the compiler can take in one function ("A body of many exits" below, #6642).  A COMPILE matter only: `p-sub` marks the body, and the two forms compile their bodies out of line; the meaning is unchanged |

`()` is common and means exactly "nothing proven" (a `use constant`
definition, lowered by a path that proves none of these facts, prints
`(:prototype "")` since s500a — the declared text, not a proof).

**A list-valued `use constant` (normative, s502e / #2537)** is perl's
`sub () { @list }`: a value that is a comma list of two or more elements
(`=> (1, 2)`, `=> qw(a b)`) is compiled in LIST context and its body returns
that vector when `*wantarray*` is true and its LENGTH otherwise — never the
comma operator's last element.  A single value (`=> (1 + 2)`, `=> qw(z)`) and
the empty `=> ()` keep the scalar body.  Example: `use constant L => (1, 2)` →
`(progn %_args (let ((%const-list (vector 1 2))) (if *wantarray* %const-list
(length %const-list))))`; `my @f = L` is `(1, 2)`, `scalar(L)` is 2.

**A `use constant` value is evaluated ONCE, at the `use`, in LIST context
(normative, s508a / #2681).**  Only a LITERAL value — a number (optionally
negated), a non-interpolating quote, `qw()`, `undef`, `()`, or a paren list of
those — keeps the plain `(p-sub NAME … (progn %_args VALUE))` body above,
because it is its own value.  Every other value is `(p-use-constant NAME
VALUE [t])`: VALUE runs once, in list context, in the situations of a sub
INSTALL (so a following BEGIN block or `use constant` sees it, and a cached
fasl computes it when it is LOADED), its list is copied as `@list = VALUE`
copies, and the sub answers from that cell by COUNT — one element in both
contexts, none = a bare `return;`'s value, two or more = a fresh copy of the
list / its count.  The trailing `t` is the hash form `use constant { A => EXPR
}`, whose constant is ONE scalar (EXPR's first list element).  Example: `use
constant T => [1, 2]` → `(p-use-constant pl-T (make-p-box (p-array-init 1
2)))`; `T == T` is true and `push @{+T}, 3` is kept.

**A COMPUTED `use constant` list runs `constant->import` at the `use`
(normative, s548d / #6147).**  When the statement's NAMES are not written as
`NAME => VALUE` pairs -- `use constant \%c`, `use constant { map {...} LIST }`,
`use constant { reverse %h }`, `use constant f()` -- it is the general `use
MODULE LIST`: `(p-eval-always (p-use "constant" :import-args LIST))`, the
shipped `constant` module's `import` run in BEGIN with the evaluated list, so
the subs exist for every later BEGIN block and at run time.  Never dropped.
The parse knows the names only where the list SPELLS them
(`Pl::Parser::use_constant_read`, the one reading): `+{ A => 1 }` and `(A =>
f())` are ordinary pairs, and the keys of `{ map { ($_ => ...) } qw(A B) }`
get the zero-argument record without a fold; a name built from data is a
call only with parentheses or `&` in the positions
`docs/not-supported.md` ns-computed-constant-names lists.  A NAME may carry a
package part, `::` or the old `'`, quoted or bare (`"rua::rua" => 2`): it is
that package's constant, in the compiler's static path and in the shipped
module's `import` alike (perl's split, `(.*)(?:::|')(?=.)`), and a literal's
fold belongs to that package (a bare `rua` folds inside package `rua`, never in
the declaring one).  Example: `my %c;
BEGIN { %c = (KA => 6) } use constant \%c;` → `(p-use "constant" :import-args
(p-backslash %c))`, and `KA()` is 6.

**A use of a LITERAL `use constant` IS the literal (normative, s540d / #4982;
Kind-A `const-fold`).**  A bare `NAME` or `NAME()` compiled after the
statement that declared it (the positional rule below), in the declaring
package, naming a `use constant` of THIS unit whose value is ONE literal
scalar -- a number, `-` and a number, or a non-interpolating string -- is
emitted as that literal, the IR the literal written there gets, instead of
`(p-scalar-ctx (pl-NAME))`: perl inlines such a constant at every use it
compiles after the declaration.  `&NAME`, `->NAME`, a qualified spelling, a
list, `qw()`, `undef` or non-literal value, and an IMPORTED constant (its value
is not in this unit's text) stay calls.  Nothing is built for code that
modifies a constant (the USER, s540; principle 9): the folded value is the
literal at that position and behaves as one.  So a later `*NAME = sub {...}`
is seen by `&NAME` and the method call and never by a folded use -- perl's
answer.  `PCL_OPT=-const-fold` restores the call, which runs identically
except for that redefinition.  Example: `use constant PI => 3.14; my $area =
PI * $r * $r;` → `(p-let (($area :scalar (p-* (p-* 3.14 $r) $r))))`.

**`defined NAME` of a name CALLABLE there is the definedness of the call
(normative, s543b / #4792).**  `defined NAME`, `defined(NAME)` and `defined
NAME()` read the word as any other value (slot `value`): a `use constant`, a sub
declared above or an import is CALLED (and folded like any use), so `use
constant U => undef; defined U` is false and `defined ON` true.  A name nothing
declares is its own text and therefore defined (`defined STDIN`, `defined
NEVER` are 1 without strict; perl has no handle test here, #398).  Example:
`use constant ON => 1; print defined ON` →
`(p-print (p-defined 1))`.

The plist is what the compiler proved **under the configuration that emitted
the file**: `PCL_OPT` switches off Kind-A rules, and a fact whose analysis a
switched-off rule pays for (`:returns`, the #77 family) is then simply absent.
That is the same contract as everywhere else here — absent means not stated —
and it is why a consumer must never read an absent key as a negative.

**A plain call that reaches no body is never a value (normative, s432 +
s441c).** Whether the sub was forward-declared and never defined, or never
mentioned at all, the answer is perl's, in perl's order:

1. if the *sub's own package* defines `AUTOLOAD` — that package's own symbol,
   with a body, **no `@ISA` walk** (inheritance is the METHOD rule, §7) —
   call it, with `$AUTOLOAD` set to the fully-qualified name and the original
   arguments;
   the `$AUTOLOAD` written is the one in the package the AUTOLOAD sub was
   DEFINED in (its own glob's package; an anonymous sub's compile package),
   not the package whose glob it was found in -- the method rule (§7) and
   `SUPER::` write the same variable (s532c, task #1486: a `sub { ...
   $AUTOLOAD ... }` compiled in Template::Plugin::Procedural and assigned to
   `*{"${proxy}::AUTOLOAD"}` reads Procedural's `our $AUTOLOAD`);
2. otherwise die `Undefined subroutine &Pkg::name called` (trappable by
   `eval {}` like any other die; the message carries no location of its own —
   the emitted call has none — so a CAUGHT one reads `… called at FILE line
   N.` from the location registers (§6.3b; the placeholder `(eval 0) line 0.`
   only under `PCL_OPT=-line-track`), and an uncaught one prints `… called` —
   s440).

One runtime entry point implements it (`%p-call-of-undefined-sub`; its two
questions — "does this symbol have a body" and "does its package have an
AUTOLOAD" — are the single readings `%p-sub-has-body-p` and
`%p-autoload-symbol`, which `\&NAME` and `sort NAME` §5.4 ask too) and four
paths reach it: the forward stub's body, the trampoline `p-backslash-sub`
returns for `\&NAME` **and for `\&$name` / `\&{EXPR}`, which are the same
late-bound thing** (s446j, task #517: a code ref taken on a body-less name is
`CODE`, its call reaches that package's `AUTOLOAD` with the FULL name, and a
body defined *after* the ref was taken is the one that runs; a name whose
package does not exist is still `CODE` and dies only when called), a SYMBOLIC
call whose name resolves to no body (`&$name(…)` / `$name->(…)` /
`&{"name"}(…)`, in the package §7.1's rule picks — perl reaches AUTOLOAD
through those too, probed s442d), and — for a name the file
never declared, whose call the codegen emits as a direct `(pl-NAME …)` — an
`undefined-function` handler that resumes through CL's `use-value` restart.
A translator to another host needs the same four, or the equivalent of a
per-package "no such function" hook: the decision belongs at the CALL, which
is where perl makes it, and not at an error boundary, because `eval {}` must
be able to see the AUTOLOAD *value*.

**A body too large to compile at the default policy (normative, s550c, task
#6154 face 2).**  A named sub is one SBCL function; past the run-form cap
(64,000 collapsed chars, data and string text not counted, §2.4c) the default
policy's compile of a long straight-line body -- a fully unrolled hash round
-- exhausts the 1 GB compiler heap (180 rounds: out of heap).  Such a body's
`p-sub` carries a leading `(declare (optimize (speed 0) (debug 0) (safety 1)
(compilation-speed 3)))` (`Pl::Parser2::_gate_oversized_sub`, lifted into the
lambda by `p-sub` like any leading declaration): 160 rounds compile in 1.5 s
and 229 MB, 640 rounds (538k chars) in 755 MB.  `(safety 1)` keeps every type
check of the default; the cost is the body's own speed.  Past
`$SUB_BODY_MAX` (600,000 chars) the sub is refused at transpile time, one
tidy line (`docs/not-supported.md` `ns-form-above-64k`).

**A body of many exits (normative, s555k, task #6642).**  Each `eval { }` and
each `local` of an ordinary global in a sub is a scope with non-local-exit
entries (the handler's, the return catch's, the restore's), and SBCL pays for
the entries of ONE function by the square: a string-eval'd constructor of 30
checked attributes, an eval and a local each, exhausted the 1 GB heap at 48k
chars, under every text limit.  So a named sub whose body holds more than
`$Pl::Parser2::OUTLINE_EXITS_MIN` (16) of the two forms carries the fact
`:outline-exits t`, and inside it `p-eval-block` and `p-local-cell` compile
their bodies as local functions CALLED by one runtime frame
(`%p-eval-block-call`, `%p-local-cell-call`): 45 such attributes take 48 MB.
The MEANING is the same in every respect -- the body still sees the sub's
lexicals, and `next` / `last` / `return` leave it as before; a target whose
compiler does not mind the exits ignores the fact.  A sub at or under the
threshold is emitted and expanded as it always was.  Example: `sub new {
(exists $a->{x1} and ... eval {...}), ... }` over 20 attributes prints `(p-sub
pl-new (&rest %_args) (:wantarray-insensitive t … :outline-exits t) …)`.
A RUN form past the same threshold -- an anonymous sub is a lambda inside one,
and a file's top level under a `my` is one -- has no facts to carry the word,
so the whole form is wrapped: `(p-outline-exits FORM)`, the macro p-sub itself
writes round a marked body (it keeps FORM a top-level form).  The threshold
counts the whole form, so many small anonymous subs in one form are lifted too.
The 64,000-character cap on a run form stays, and is asked of FORM.
**The switch: Kind-A `outline-exits`** -- a workaround for SBCL's compile cost on
many exits in one function; `PCL_OPT=-outline-exits` turns the mechanism off whole
(no fact, no wrapper: the text is what a form under the threshold gets), to
measure a newer SBCL.  `PCL_OPT=none` keeps it (`%NOT_OFF_BY_NONE`): without it a
program the default runs can exhaust the heap while it compiles.

**What bounds a file scope's compile is its non-local exits, not its text
(normative, s550c, task #6154 face 3).**  A file-level `my` nests the rest of
its scope in one `let`, i.e. ONE function.  SBCL makes every variable live at
a non-local-exit entry an ENVIRONMENT TN, live in every block of the function,
so the register allocator's memory grows with the square of the exits: 60
`eval { (8 lexicals) = f() }` in a 4,673-char file exhausted the heap where
180 plain statements took 186 MB.  So the remainder's `eval` BLOCKS are
counted beside its text, and more than `$Pl::Parser2::NLX_MAX` (40) of them
promote the `my` to a cell, each statement then a top-level form of its own
(`_oversized_top_decls`).  `local` and loops are not counted (the corpus
compiles files with 41 loops / 21 `local`s after one `my` and counting them
moved eight files' emission); a scope with ~100 of those is the EXHAUSTED face
`ns-form-above-64k` lists.

**A bare block the gate refuses is split on a second attempt (normative,
s550c, task #6154 face 1b).**  When a top-level form is over the cap and the
unit holds a bare block that could be split, the gate throws
`Pl::Parser2::SplitRetry` and the unit is compiled once more from its text
with `split_oversized_blocks` set (`_parse_split_retry`): a top-level bare
block (also one inside a flattened `{ package X; ... }` block) whose own level
holds no label target, no `local` / `package`, no match-variable writer (a
match or substitution token, a `=~` / `!~`, outside a sub body or a nested
compound's own block: the block is a match scope, "Match variables" -- a split
would let its capture outlive it; `_block_writes_match`), and only plain `my`
statements is spliced into the statement stream, its `my`s promoted to cells renamed
within the block (a segment `my` before it as well).  A unit that compiles
today is never re-attempted, so its emission is unchanged; a second attempt
that is still over the cap refuses as before.  The second attempt reads loop
control PRECISELY: a labeled `last` / `next` / `redo` never lands on an
unlabeled block, and `next if COND` is not a label.

### 5.2 Arguments — two body shapes

**General shape** (body may use `@_`):

```lisp
(p-sub pl-f (&rest %_args)
  (p-args-body            ; binds @_ = (p-flatten-args %_args)
    …body…))
```

**Fast path** (body provably never touches `@_`; emitted for
`my ($a,$b) = @_;` prologues and coalesced leading `my $x = shift;` runs):

```lisp
(p-sub pl-f (&rest %_args) FACTS
  (p-raw-params (($a :scalar) ($b :scalar))
    …body…))
```

`p-raw-params` binds the parameters raw — unboxed, positionally, missing
arguments `undef` — from the enclosing `p-sub`'s `&rest %_args`, and it does
the callee-side flattening the uniform calling convention requires (a plain
`&optional` lambda list would misbind every `f(@args)` / `f(@_)` delegation).
Extra arguments are silently ignored.  Each entry's CLASS is the declaration
class of §2b.2a, carried for a reader and ignored at run time — except
`:str-buffer`, whose slot starts as a fresh buffer of the argument's string
(`%pcl-str-buffer`, the declaration's own store discipline; #2571).  The fact
`:deref t` IS read: an undefined argument is bound as a fresh box (§3.2c).  The two
body shapes are call-compatible — every call site just applies the function
to the flattened values.

**A sub's DEFINING name is a run-time fact (normative, s518e, #3281).**  `p-sub` records at install the function -> 'Pkg::name' it was defined under (`%pcl-sub-names`, read by `builtin::sub_name`); an alias (`*a = \&f`, an Exporter import) installs the same function and does not change it; a function with no record was not defined by `sub NAME` and is anonymous (`__ANON__`).  Example: `package Foo; sub bar {} package main; BEGIN { *al = \&Foo::bar } use B; B::svref_2object(\&al)->GV->NAME` is `bar`, `->GV->STASH->NAME` is `Foo`.

**A raw slot holds a raw value or a CONTAINER box (normative, s514b, #3081).**  A box found in a raw slot is read as a VARIABLE (`p-cast-$` unboxes it once), so a reference VALUE (an is-ref wrapper from `p-backslash`) whose referent is itself a box binds in a fresh container, never bare: `sub t { my ($v) = @_; ref $$v } t(\\$x)` is `SCALAR`, and `d($$v)` recursing down `\\\\[2]` sees every level.  **The ELEMENT read keeps the container too (s520a, #3390):** a hash value or array element whose slot holds a box (a scalar ref, a ref to a ref) is handed out as that box, never its inner ref value, so `my $w = ${ $h{k} }` with `$h{k} = \$r`, `$r = [1]` makes `$w` the array reference.  **The same holds for a reference VALUE (s531d, #3551, #3827):** `(p-cast-$ R)` where R's referent box holds a hash / array / code reference answers that referent BOX (the box IS the reference), never its bare payload -- the symbolic arm's #3394 rule -- so `print ${ \$x }` with `$x = [7,8]` prints `ARRAY(0x..)`, and a method called on `${ f() }` gets the object.

**An lvalue BUILT-IN in an argument slot passes its write-through cell
(normative, s514f, #3141).**  `@_` aliases what the caller wrote, and for
`substr(EXPR, OFF[, LEN])`, `vec`, `pos` and `$#array` that is an lvalue: the
argument is the same cell `\substr(...)` builds (`p-substr-lvalue-cell`,
`p-vec-lvalue-cell`, `p-pos-lvalue-cell`, `p-arylen-lvalue-cell`), so a write
through `$_[0]` lands in the caller's string.  A `$`-prototype slot keeps the
cell; reading it gives the value.

```perl
sub w { $_[0] = "XY" } my $s = "abcdef"; w(substr($s, 1, 2)); # $s is "aXYdef"
```

**`scalar(SCALAR)` in an argument slot is the scalar itself (normative,
s536f, #4323).**  perl's `scalar()` imposes scalar context and returns the
operand's SV, so in a user-sub, method or coderef argument slot `scalar(E)` of
a `$` variable, an element or a scalar deref lowers exactly as E does there
(an element's lazy argbox, a raw-slot variable's copy-back); a `$`-prototype
slot passes a scalar deref `$$r` as itself, as it passes a variable (#2860).
A foreach / map / grep list and `\` take the same operand (§3.2d, s536i,
#4685); every value slot keeps the `(p-scalar E)` read.

```perl
sub app { $_[0] .= "Z" } my $x = "a"; app(scalar($x));   # $x is "aZ"
```

**The value of an assignment to a BOX place is the box (normative, s536f,
#4644).**  perl's assignment returns its left side as an lvalue; `p-setf`'s
box fallback, the compound assignments' store-back and `p-.=` on a box place
answer that BOX (as `p-scalar-=` / `p-my-=` answer theirs), never `box-set`'s
own answer -- which for a magic cell (a TIED element, a defelem) is the
stored copy.  So `f($t{k} = V)` with a tied `%t` hands `@_` the element, and
`($t{k} = V) =~ s///` edits it.  The four `++` / `--` macros evaluate such an
operand ONCE and increment the box it answers (`%p-incdec-once-form`, s536i,
#4681): `($x += f())++` calls `f()` once, and a tied element's FETCH / STORE
run 3 / 2 times as in perl.

**The value of a SLICE assignment is a list assignment's (normative, s557aa,
#1206).**  `(p-setf (p-aslice A I…) V)` / `(p-setf (p-hslice H K…) V)` reads
`*wantarray*` after its stores, as `p-list-=` and `p-hash-=` do: in SCALAR (and
void) context it is the number of elements of the RIGHT side -- not of the
slice: `my $n = (@a[1,2] = (7,8,9))` is 3, `if ((@h{qw(a b)} = f()))` asks
whether f returned anything -- and in LIST context the assigned LVALUES, as many
as the slice has (`my @r = (@h{qw(a b)} = (1,2,3))` is 2 elements, `(@a[0,1] =
(1))` is `(1, undef)`), which `foreach`, an argument and an outer list
assignment write through.  The emitter binds the `=` node's static context
(`ExprToCL::_aggregate_assign_value`); a sub's last statement is under
`p-caller-ctx`, a void statement under `p-void-ctx` and builds no list.  The
right side is evaluated in LIST context whatever the assignment's own is.

```perl
sub fill { my $s = shift; @{$s}{qw(a b c)} = (5,6,7) }
my $n = fill({});                       # 3
```

**An element CHAIN in a lazy slot vivifies every level above the last
(normative, s536i, #4283).**  Under the argument's defelem (`-argbox`) or a
//g match target's cell, only the LAST level is deferred: its container is
generated as an eager place (the `-box` accessors, `ExprToCL::_elem_container_form`),
never as another lazy cell, and the lazy accessor (`p-gethash-argbox` /
`p-aref-argbox`) vivifies the undef box it is handed, as `p-gethash-box` /
`p-aref-box` do: `my $d; f($d->[0]{a}{b})` leaves `$d` as `[{a => {}}]` and
passes one undef.  (Not the rvalue chain's `p-viv-container` marks: they
expand inline at every site, and one large sub with 36 of them exhausted
SBCL's heap at compile time.)

**An element's SUBSCRIPT is a read (normative, s536i, #4741).**  The index /
key of an element is lowered in rvalue context whatever context the element
itself is in -- a place under `\`, `++` / `--`, an argument or foreach slot,
the container of `push @{…}` (`ExprToCL::_subscript_form` in the four
element generators): perl never vivifies a subscript, so `\$r->[$j{zz}]`,
`$n{$m{y}}++` and `f($d->[$j{zz}]{a})` create no `$j{zz}` / `$m{y}`.  A
subscript that is itself a modifying or `\` expression keeps its own context
(`$a[$i++]`, `$h{$k .= "x"}`, `$h{\$k{a}}` creates `$k{a}`), and a
multi-level read subscript vivifies its intermediate levels as any rvalue
chain does (`$x{$y{a}{b}}` creates `$y{a}`).

**A short-circuit operand and a ternary's condition are reads too**
(normative, s543z, #5511; the same `_rvalue_form`): the operands of `&&`
`||` `//` `and` `or` and the condition of `?:` are lowered in rvalue context
whatever context the whole expression is in -- the block of a MODIFYING
dereference (`pop @{ $h{k} || [] }` creates no `$h{k}`; `shift @{ $a[-1] //
[] }` on an empty array is undef, no death), a `\` operand (`\($h{c} ? $x :
$y)` creates no `$h{c}`).  The plain `push @{ $h{k} }, 1` and the assignment
`push @{ $h{k} ||= [] }, 1` vivify as before; a ternary's BRANCHES keep the
context.

**A dereferenced BLESSED hash spreads like any hash (normative, s536i,
#4683).**  In every list builder -- `p-flatten-args` / `p-map-flat`
(`%p-flatten-arg-into`), the copying parameter flattener, push, unshift -- a
raw hash table is a `%HASH` in list position and spreads to its key / value
pairs whether or not it carries the blessing key (never listed); an object
travels as its reference BOX, which never spreads.  `c(%$obj)` passes 2N
arguments.

**`&CORE::NAME(REF, ...)` takes an aggregate first slot as a REFERENCE
(normative, s536f, #4383).**  perldoc CORE: the `&` form follows the
builtin's prototype, so when its first slot is `\@` (push, unshift, splice,
pop, shift) or `\[%@]` (keys, values, each) the argument is wrapped
`(p-core-amp-aggr ARG "NAME" :array|:aggr)`, which answers the container the
reference names and dies perl's `Type of arg 1 to &CORE::NAME must be array
reference` (`hash or array reference`) for anything else -- an aggregate
spread into the list included.  The arity half is #1577's.

```perl
my @st = (1, 2); &CORE::push(\@st, 3);   # 3, @st is (1, 2, 3)
```

**A parameter never shares a cell with its argument (normative, s501q #2570,
s555ad #7741 #2575).**  `p-raw-params` binds each parameter to the argument's
VALUE (`%p-param-copy`): a plain number or string raw; everything else as a
FRESH box -- undef, a dualvar (BOTH halves, so `$!` passed in still numifies to
its errno), a magic scalar (`$1`), and a REFERENCE, an object or code, whose
new box holds the same referent.  So a later write to the caller's variable or
element is not seen through the parameter: `my $g = 7; sub h { my ($x) = @_;
$g = 8; $x } h($g)` is 7, and after `$h{a} = wrap($h{a})` the closure that
`wrap` made still calls the old sub.  Only `@_` itself aliases (`$_[N]`,
below).  The argument list
is built from VALUES too (`%p-flatten-arg-values`): no element slot of an
array passed whole is promoted to a cell, since the body cannot observe `@_`.
A TIED container passed whole spreads through its view (§2.4a) on this path
exactly as on `p-flatten-args`' — never as the empty shell.

**The licence for both body shapes' @_-free forms is ONE predicate**
(`_body_observes_args`), read from the body's TOKENS (#7820): after the
leading copy, none of
the argument array under any spelling (`@_`, `$_[N]`, `$#_`, `@{_}`, `$#{_}`,
`*_`; also inside an interpolation or a pattern), a `shift` or `pop` without
its array (both default to `@_` in a sub; `pop @$x` names its own), `goto`,
`&name` / `&$code` without a list, wherever it stands (passes the current
`@_`; `\&name` and `defined &name` do not, `defined &$code->()` and
`defined(&name || 0)` do: they call), or a string `eval` (`s///ee` is
one).  A sub INSIDE the body, named or anonymous, has its own `@_` and does
not count.

**`(p-args-body :copy …)` (normative, s501q, Kind-A `args-copy`, #2515).**  A
body whose only reading of `@_` is a leading `my (LIST) = @_;` (and a
signature's arity check) gets the `:copy` marker: `@_` is built from the
argument values (`%p-flatten-arg-values`) instead of the caller's element
cells (`p-flatten-args`).  Same list, same order, a hole reads undef; nothing
of the caller is promoted.  Without the marker `@_` aliases as below.

```lisp
(p-sub pl-shuffle (&rest %_args) FACTS
  (p-args-body :copy
    (block nil (p-let ((@deck :array …)) (p-array-= @deck @_) …))))
```

**A SIGNATURE is the classic spelling plus its arity check (normative,
s501q, Kind-A `sig-classic`, #2514).**  A named sub whose signature is only
plain named parameters — scalars, then at most one slurpy `@`/`%` — with no
default and no placeholder, on one line, whose body does not observe `@_`
(the predicate above) and is not EMPTY (an empty body returns nothing in
perl; the inserted copy would be its value), is lowered exactly as the same
sub written `{ my (PARAMS) = @_; … }`, plus perl's arity check before any
binding: `(p-check-arity "PKG::NAME" (length @_) MIN MAX FLEX HASH-START)` as
the first form of `p-args-body`, or — on the raw path, where there is no
`@_` — the clause `(:arity "PKG::NAME" MIN MAX FLEX HASH-START)` as the first
body form of `p-raw-params`, which runs `p-check-arity` on the flattened
argument count.  The messages are v1's (perl's `Too few/Too many arguments
for subroutine 'PKG::NAME' (got N; expected M)`, `Odd name/value argument
…`).  The call sites keep the prototype RECORD the signature makes (a
`:prototype(…)` attribute's record wins, as on the v1 route), so no call
parses differently.  A body that declares a `state` variable takes this
spelling under EVERY `PCL_OPT` (s543ab, #5507; `Parser2::_sig_classic_plan`,
the one decision the normaliser and the state prepass's router read): the
classic state rename then names the variable for the sub's own statements
AND for a named sub nested in it, as perl's one pad entry — v1's signature
path named its cell for the sub's statements only, and the nested sub read
the package variable.

**A signature with a parameter that a nested NAMED sub reads is written out
as its binding statements (normative, s555g, #7403;
`Parser2::_signature_capture_plan`, under every `PCL_OPT`).**  Defaults and
placeholders included: `sub f ($s, $d = 3) { my sub t { "$s$d" } t() }` is
lowered as `{ my ($s, $d) = @_; $d = (3) if @_ <= 1; my sub t {...} t() }`
plus the arity check, by the generator an anonymous sub's signature uses; a
slurpy parameter after a default is bound after it (`my @r = @_[2 .. $#_];`).  The
parameter is then a DECLARATION like any other, and the lexical sub and the
body resolve it by the same table (the binder) to one cell; v1's binding is
no declaration, and the nested sub read the package variable.  Not taken,
and lowered as before: a default that declares a variable outside a block of
its own; one that observes `@_` before another default; a sub with a nested
named sub that reads a variable of a compound statement's HEAD (`for my $i`,
#7541: the promoter has no cell for it).

**Where a default ends (normative, s555r, #7540;
`Pl::Parser::signature_parts`, the one split).**  The comma that ends a
parameter's default is a comma OPERATOR outside every bracket, as the
tokenizer reads it: a comma or a bracket inside a quote, a `q(...)`, a pattern
or a comment is not one.  `sub j ($l, $sep = ', ', $o = '(') {...}` has three
parameters.

Every other signature (defaults, placeholders, the
empty `()`, a body using `@_`) keeps the v1 binding: `p-args-body` +
`p-check-arity` + a `let*` of `p-copy-scalar-arg` / `p-sig-rest-array` /
`p-sig-rest-hash`.

```lisp
;; sub height ($a, $z, $d) { … }
(p-raw-params (($a__excl__1 :scalar …) ($z :scalar) ($d :scalar))
  (:arity "main::height" 3 3 nil nil)
  (block nil …))
```

**A signature's slurpy parameter is a COPY (normative, s501q, #2536).**
`p-sig-rest-array` / `p-sig-rest-hash` build the array/hash through the list
assignment's construction arm (`%p-array-store-scalar` /
`%p-make-hash-entry`), exactly as `my (@r) = @_` does: `sub f ($x, @r) {
$r[0] = 1 } f(@a)` leaves `@a` alone, as in perl.

**A scalar parameter's DEFAULT is the RHS of a scalar assignment (normative,
s537a, #4782).**  perl compiles `$n = DEFAULT` for it: the default
expression is evaluated in SCALAR context (a call sees `wantarray` false, `()
= LIST` answers its count) and a TAKEN default is stored by `p-box-init` —
`box-set` into a fresh box, the store `my $n = DEFAULT` makes — while a
supplied argument is copied by `p-copy-scalar-arg`.  So an array default binds
its count: `sub f ($n = @d) {…}` →
`($n (if (p-arg-supplied-p @_ 0) (p-copy-scalar-arg (aref @_ 0)) (p-box-init @d)))`.

**Flattening:** Perl has no argument structure — at every call, array and
hash arguments splice into one flat value list (`p-flatten-args`). A hash
flattens to key, value, key, value…

**Aliasing (perl's defelem, task #131):** `@_` slots hold the caller's
LIVE boxes for most argument shapes — globals/`our`/`$_`, array/hash
spreads (holes as lazy `%p-defelem-box` cells), and named-container
elements: `f($h{k})` / `f($a[i])` emit `p-gethash-argbox` /
`p-aref-argbox` in argument position (all user-call shapes: named,
coderef, method), which return the slot box when the element exists and
a lazy defelem magic cell when it does not — reads see undef and never
vivify; the first write through `$_[N]` creates the key / extends the
array.  **Copying OUT of `@_` is by VALUE**: `my ($x) = @_` / `my $x =
shift` snapshot the getter's value (`%p-flatten-list`, `box-set`), never the
magic cell — a later `$x = 0` must not write through the alias (s411; the
raw-params fast path had hidden the general path's aliasing).  A plain `my` lexical scalar is boxed **when the callee is known
to write through `@_`** (task #189): the callee's body is scanned once,
the fact rides `sub_info` as `writes_args`, and the VarAnnotator's
`arg-to-writer` event boxes that call site's arguments — so
`sub setit { $_[0] = "x" } setit($lex)` writes the caller's variable
while a read-only callee's arguments stay raw slots.  What still COPIES:
a lexical handed to a callee the scan cannot identify (coderef call,
method dispatch, cross-file sub — the runtime's "Cannot modify non-boxed
value" warning is the backstop there).  See `docs/not-supported.md`
§`@_` argument aliasing.

**An element reached through a REFERENCE aliases the same way (normative,
s553g, #860):** `f($r->{k})`, `f($$r[0])`, `f($r->{a}[1]{b})` emit
`p-gethash-deref-argbox` / `p-aref-deref-argbox` (the `//g` target's
accessors, §10-pos-elem) in every user-call shape: the live slot box, or the
lazy cell of a missing element.  The call itself vivifies what perl vivifies,
the CONTAINER (`f($u->{k})` makes an undef `$u` a hash, `f($r->{a}{b})` creates
`$r->{a}`), never the element.  A named callee this file DEFINES and whose
`writes_args` fact says it only reads gets the element's VALUE (the plain
accessor): no cell enters the container for it.  Example:
`sub up { $_[0]++ }  up($r->{n})` emits `(pl-up (p-gethash-deref-argbox $r "n"))`
and `$r->{n}` is incremented.

**A VIVIFYING dereference of `$_[N]` is a write (normative, s553g, task #7090):**
in perl `push @{ $_[0] }, 7`, `$_[0]{x} = 7` and even a read `$_[0]{a}{b}` or
`$_[0]{k}` create the container in the argument itself when it is undefined.  So
`_sub_writes_args` counts such a dereference (the way `vivify` of
`TokenUtils::written_by`, below), and the caller's variable is boxed;
`$_[0]->(...)` and a copy (`my ($h) = @_`) do not count, `$_[0]->m` does (the
method gets the argument as its own `$_[0]`).  The four autovivification primitives (`p-autoviv-gethash`, `-aref-for-hash`
and their array twins) store the new container THROUGH a live slot box that
holds undef (a defelem, an argbox), and a reference stored through a magic cell
stays that reference (`%p-magic-store-value`; `$_[0] = [1,2]` on an absent
element stored the count 2).  Example: `sub i { push @{ $_[0] }, 7 } my %h;
i($h{a})` leaves `$h{a}` = `[7]`.  Residue: #7170.

**"Is this occurrence written" has ONE answerer (normative, s555y, #7810 #7303
#7812):** `Pl::PExpr::TokenUtils::written_by(SYMBOL, LAST)` answers the WAY an
occurrence of a variable, an array or `$_[N]` is written, or '' for a read; the
ways are listed at its head.  An unsure answer is a way: a needless one costs a
slower slot, a missing one loses a store.  It is asked by the callee's
`writes_args` fact, a captured variable's raw slot, a closure body and the raw
topic; a new write form is added there, once.  `writes_args` is also true for a
body with a string eval and for a sub whose name a glob assignment of the file
may replace.  A COMPUTED name is bounded by its literal end
(`TokenUtils::_literal_end`): `*{$p . '::f'}` and `*{"${p}::f"}` name the sub
`f`, `*{"${n}_hex"}` every sub whose name ends in `_hex`; without one
(`*{$n}`, `*{"P::$n"}`, a case escape, any operator but `.`) it is every sub of
the file.  A replacement made by ANOTHER file is not seen.

**A loop over the global topic whose body CALLS code writes its list (normative,
s555y, #7876):** a callee sees `$_`, which is the caller's element, so
`for (@_) { $c->() }`, the modifier `for`, `map` and `grep` answer "written" for
any call in the body: a sub by name or `&`, a code reference, a method, a string
eval, `do FILE`, `require`, sort's comparator; a package loop variable the same.
No name is taken for pure, only perl's builtins.  A LEXICAL loop variable is not
visible to a callee.  Not seen, because no token shows the call: a tied
variable's or handle's method, an overload handler, a signal hook (#7879,
not-supported.md "`@_` argument aliasing").

**An operator that hands its operand on hands on the ELEMENT (normative, s555y):**
perl's `||`, `&&`, `//`, `?:`, a unary `+` and parentheses answer the chosen
operand itself, and so do `reverse` and `sort` in a foreach list.  In an argument
slot and in a foreach list whose body writes its variable, an element in such a
place is its cell.  Example: `f($h{k} || 0)` emits
`(pl-f (p-|| (p-fixed-cell (p-gethash-argbox %h "k")) 0))`, and `$_ .= "x" for reverse $a[0]`
writes `$a[0]`.  A callee known to read only gets the value.  In a foreach list:
residue #7873 (`(X) x N`), #7875 (a missing element); #7874 (a class name as the
invocant).

**The place record (normative, s557d, #7072):** `Pl::Place::of(NODE)` is the one
answer to "what place is this expression", read from the tree and never from a
generated form or from the text.  It gives a KIND (the list at the head of
`Pl/Place.pm`), the operands that kind hands on, `many` (any number of scalars,
or one) and the no-ops it looked through (`(X)`, `+X`, `scalar(X)` of one scalar).
An unknown node type or operator DIES; "no place" is the kind `value`, a written
list.  How a place is handed on is `%PLACE_FORM` of `Pl::ExprToCL`, a kind x a
need; a cell that is known to differ from perl names its open task in the table.
The needs of a call's argument, and what each means for an element that is not
there:

| need | where | a missing element |
|---|---|---|
| `alias` | the argument itself; an item of a list, of `(X) x N`; an arm of `?:` | LAZY: reads undef, the first write creates it (`p-gethash-argbox`, `p-aref-argbox`) |
| `alias_fixed` | below an operator that CHOSE it: `\|\|` `&&` `//`, `do { X }`, `(LIST)[I]` | FIXED: perl's read-only undef; a write dies, nothing is created |
| `alias_ro` | as `alias`, the callee known to write no argument | a read; no cell |
| `item`, `item_ro` | an item of an aliasing list ("The items of an aliasing list", 3.2d) | EAGER: created |

`(p-fixed-cell CELL)` is the FIXED head: CELL is what an `-argbox` accessor
answered; an element that is there is its own cell, a missing one is a read-only
undef.  Contract: ctx=insensitive coerce=none magic=none dies=no dynamic=no
phase=no host=none.  In a `$` prototype slot the same place stands without
`p-scalar` when it is one scalar: `g(($x, $h{a}))` passes `$h{a}`, `g(@a[0, 1])`
passes `$a[1]`.  A list operator's members are handed on one by one, so
`f(($h{a}, $x))` is `(pl-f (p-flatten-args (list (p-gethash-argbox %h "a") $x)))`.
A `do` block hands on its value when it is ONE expression.  A raw-slot variable
handed to an unseen callee, at any depth of a list, is one `p-copy-back` box,
however often it is named.  Guards: `Pl/t/place-one-answerer-01.t`,
`Pl/t/place-arg-01.t`.  Residue: a raw variable below `||` or `do`
as an ARGUMENT (#8981), an assignment as the target of
another (#8421), a list assignment (#7850).

**A block in term position (s557r, #1952).**  The block of a cast, of print's handle and of the program of
`system` / `exec` is `do BLOCK` when it is not one expression: `${ S; \$x }` is
`(p-cast-$ (p-scalar-ctx (funcall (lambda () (progn ...)))))`, run ONCE, its `my` and pragmas ending with it.
Where the cast creates its target (an lvalue, `push`, a subscript), the block's LAST expression is written as
the place it is, as without the block: `push @{ S; $h{k} }, 1` creates `$h{k}`.

**`keys`, `values` and `each` create the hash they walk (normative, s555y,
#3720):** the operand of `%{ELEM}` directly under one of them carries the
`p-viv-container` marker (§3.2c): `keys %{ $r->{x} }` emits
`(p-keys (p-cast-% (p-viv-container (p-gethash-deref $r "x"))))`, a missing
`$r->{x}` becomes `{}`, an existing one gets no cell.  Any other read of
`%{ $r->{x} }` creates nothing.

**An ASSIGNMENT to an element in an argument slot passes the ELEMENT (normative,
s536d, task #4622):** perl's assignment returns its left side as an lvalue, so
`f($h{k} = V)` / `f($a[i] .= V)` / `f($r->{k} = V)` -- any assignment operator,
parenthesised or not, to a user sub by name, method or coderef -- hands `@_`
the element itself: the argument is generated in lvalue context, its place is
the element's box (`(p-setf (p-gethash-box %h "k") V)` answers that box), the
same fact #4303 gives `=~ s///` and `OP=`.  ONE table,
`%PLACE_FORM` of `Pl::ExprToCL` over `Pl::Place`s record ("The place record" below),
answers for the three call shapes (an element: its argbox; an element
assignment: the box).  Example: `sub s { $_[0]
= "a" } my %h; s($h{k} = "o")` leaves `$h{k}` = `a`.  Residue: a TIED hash
element (#4644).

**A `$` prototype slot does not copy (normative, s513a, task #2860):** a `$`
prototype slot imposes scalar context on the argument EXPRESSION; a scalar
lvalue argument (a scalar variable, an element of a named container, `$_[N]`,
a scalar assignment) is passed as its box and aliases in the callee exactly as
it does without a prototype — a prototyped sub carries the same `writes_args`
fact, and its element arguments are the same argbox accessors, never wrapped in
`p-scalar`.  Example: `sub g ($) { $_[0] .= "!" } my @a = ("q"); g($a[0])`
emits `(pl-g (p-aref-argbox @a 0))` and `$a[0]` is `q!`.

**A prototype is POSITIONAL (normative, s513b, task #2871):** a prototype
shapes only the calls compiled AFTER the statement that introduced it — a
definition, a forward declaration `sub f ($);`, a `:prototype(…)` attribute,
a `use constant`, a module's import at its `use`.  A call above it is a plain
list-operator call: above a sub of the same file it gets the prototype-less
record (the name is still a sub — existence stays whole-file), above a
`use constant` / an import the name is not known yet (a bareword is a string,
#266's `not-yet`), and above an import of a BUILTIN's name the builtin's own
`*`-slot row answers.  A forward declaration and a later definition with the
SAME prototype are in force from the first; a different prototype from its
own statement.  The compiler compares the record's site with the statement
being lowered (`Pl::Environment` `parse_site` / `reg_site`); sites of two
documents never compare, so a fragment re-parse sees the record.  A string
eval's calls are compiled at run time, when every definition exists; today an
eval is compiled with no sub table at all (#2870).  `prototype()` at run time
is unaffected (whole program).  Example: `print f(@a); sub f ($) { $_[0] }`
with `@a = (10, 20, 30)` prints 10, not 3.  "The statement being lowered" is
the INNERMOST one: inside a block the compiler lowers whole (a BEGIN body),
each statement is its own site, so `BEGIN { use constant K => 4; print K }`
prints 4 (s536b, #4562 -- the BEGIN's own site made K a string).  **Every
fact of one name in one document is positional TOGETHER (s551a)**: a named
definition, a forward declaration, a BEGIN-time glob alias (`*V = sub () {
5 }`, ir-spec 9.3c), a `use constant`, an import -- the one LATER in source
order decides a call below both, whatever order the compiler registers them in
(`Pl::Environment::_sited_record` keeps them as a source-order chain;
`_proto_at_site` walks it back for a call between two).  So `BEGIN { *V =
sub () { 5 } } sub V { "v(@_)" } print V + 1, "x"` calls V with the list (perl
compiles the named definition after the BEGIN: it REDEFINES the sub,
prototype included, whether or not the assignment ran), and the reverse order
makes V the `()` term; a later BODILESS `sub V;` never displaces a sub that has
a body (perl warns "Prototype mismatch" and keeps it), and a FILE-SCOPE `*V =
sub () {...}` -- a RUN-time assignment, PCL's arity hint for a name nothing
else declares -- never displaces an earlier fact (`use constant PI => 3; *PI =
sub () { 9 }; print PI` folds 3, as perl inlined it).  One difference stays
(rare, ns-begin-installed-parse): a call BETWEEN the alias and the named
definition is parsed as the `()` term, as perl parses it, but perl has already
INLINED the constant there and PCL calls the sub, redefined by then.

**What a `use` imports, asked of perl (normative, s552a, task #2610; OPT-IN).**
Under `PCL_ASK_PERL_ABOUT_IMPORTS` (`pcl --ask-perl-about-imports`; unset, the
transpiler executes no user code) a `use` line the static reading leaves
unresolved -- `Pl::Parser::use_unresolved_reason`: the module's file not found
(and its package not one the unit defines itself); the module's own
package defines `import`; a word the line imports that the module's facts
hold no record of -- a name, `:tag`, `!name`, `/pattern/` or an argument only
its import reads (`'*'`), never a variable (the words
`_merge_module_prototypes` gives up on); never `use M ()`, a module the skip
list answers, PCL's own shim, a module with a facts overlay, the compiler's
own pragmas `use vars` / `use subs` -- is asked of
a child of `$^X` (Pl/AskPerl.pm): `package <scratch>; <the line as written>`
with the program's library directories, never PCL's shim `lib/`.  Every CODE
slot the line leaves in the scratch package is an import of that name, with
the prototype `prototype()` reports, registered AS IF `sub NAME (PROTO)` were
seen in the module (no prototype: a plain known sub) and merged AFTER the
static facts of the line, sited just BELOW the line (`use_reg_site_below`: the
end of the statement -- perl compiles the whole `use` before its import runs,
so a bareword in the line's own list is still a string: `use Class::Constant
ZERO, ONE;`), so it is the newest fact for every call below it: where perl and
the static reading disagree on a name, perl's answer decides those calls.  (The
static imports are still sited AT the line: not-supported.md
ns-use-list-barewords.)  A line perl cannot answer (absent, dies at load, over
`$Pl::AskPerl::TIMEOUT` = 10 s) keeps the static reading and prints ONE
stderr line naming it.  A facts walk of a module for its importers
(`collect_prototypes_only`) never asks: a module's facts stay the static
reading's, and the prototype memo never holds an answer.

**A bare name the CURRENT package records is resolved against that record
(normative, s543b / #4795).**  When the package a bare `NAME` is compiled in
has its own record of NAME (a `use constant`, its own `sub`, an import into
it), the callable question (`Pl::Bareword`) reads that
record alone: another package's `sub NAME` -- above or below -- neither makes
NAME callable there nor makes it "declared below".  Example: `package Foo; use
constant X => 2 + 3; sub get { X } package Bar; sub X { "b" }` -- `Foo::get()`
is 5 (it was the string "X").  A package with NO record of the name knows
no such sub: another package's is not callable by its bare name (#5124, s556s1).

**A sub head under the `signatures` feature is a SIGNATURE, whatever its shape
(normative, s513f, task #2872):** where the feature is in force at the sub's
position, every parenthesised list after the sub name — `($)`, `($, $)`,
`(@)`, `()` included — is a signature (unnamed parameters with an arity
check); a prototype is spelled only `:prototype(…)`.  PPI answers the feature
for every line after a `use feature` / `use vN` / `use experimental` pragma
(a `Structure::Signature`); the two positions it cannot see are the pragma's
OWN line and a module whose `import` calls `feature->import('signatures')`
(read off its source as an import effect, `Pl::Parser::module_import_effects`,
lexical from the `use` to the end of its enclosing block; the same reading
serves every feature of `%FEATURE_SINCE`, which holds every name of perl's
feature bundles and dies on another.  A feature that changes how the text is
TOKENIZED -- `try`, `defer`, `class` -- makes the unit be read a second time
with that `use` line known to turn it on, s555g, #7444:
`Parser2::_lexer_features_reread`; the module is found on the search list the
compiler has, so not behind a `use lib` it cannot evaluate, 9.0e).  ONE predicate,
`Pl::Parser::head_is_signature`, answers for every classifier.  Elsewhere a
`Token::Prototype` head with NAMED parameters is a signature after an enabling
pragma (#455), and in a unit that holds no enabling site at all (s553g, #6848:
an import PCL cannot read turned the feature on); a named sub's head above the
unit's first enabling site is a prototype and binds nothing.  Example: `use feature 'signatures'; sub f ($) { 42 }
f(1, 2)` dies "Too many arguments for subroutine 'main::f' (got 2; expected
1)".

**A module's CONSTANT HANDLERS rewrite numeric literals (normative, s513f,
task #2874):** a `use MODULE` whose `import` sub calls `overload::constant
KIND => \&NAME` (KIND `integer` / `float` / `binary`, NAME a named sub) makes
every numeric literal of that KIND after the statement, inside its enclosing
node and up to a `no MODULE`, the call `NAME('TEXT')` — the handler called
with the literal's SOURCE text, as perl calls it, so no literal passes through
a double first.  The rewrite is a token pass before every other pass
(`Parser2::_apply_constant_handlers`), so a numeric fast path never sees such
a literal.  A literal inside `use` / `no` / `package`, a version literal and a
literal inside a string eval are not rewritten; an anonymous handler is not a
fact (it is code that would have to run while parsing: #2610's family).  The
shims `lib/bigint.pm` and `lib/bignum.pm` are written in this shape; `use
bigrat` is announced (Math::BigRat does not run yet).  Example: `use bigint;
print 2**100` prints 1267650600228229401496703205376.

**Element targets of `s///` / `tr///`** are the element's BOX:
`$a[0] =~ s/…/…/` emits `(p-=~ (p-aref-box @a 0) (p-subst …))`, not
`p-aref`.  A plain match is a read and keeps `p-aref`.

**An `s///` REPLACEMENT is one of three things**, and which one is a
compile-time decision:

* a plain STRING, when the text is literal or names only numbered backrefs
  (`$1`…`$N`) — the runtime rewrites those for the regex engine, with no
  per-match call;
* a `(lambda () …)`, when the text interpolates ANYTHING ELSE — a variable, a
  punctuation magic (`$&`, `` $` ``, `$'`, `$+`, `$^N`, `@-`, …), or a
  dq case-shift escape (`\U` `\L` `\u` `\l` `\Q` `\E`).  The replacement is
  compiled by the ORDINARY double-quoted-string compiler, so it has exactly dq
  semantics; `/e` produces the same shape from Perl code.  **Inside that lambda
  the full match state is live** — the runtime sets it with the same pair of
  calls a plain `m//` makes, so every §8 magic reads the CURRENT match;
* a `(lambda () "…")` over a CONSTANT, when the replacement is SINGLE-QUOTED
  (`s'A'$1'`).  A single-quoted half interpolates nothing at all — not a
  variable, not a magic, not a case shift, and not a backref — and the constant
  goes through a lambda precisely so the engine's own `$N`/`\N` rewrite cannot
  see it.  Whether a half interpolates is the DELIMITER's answer, taken
  separately for the two halves: `s{A}'[$x]'` has a dq-like pattern and a
  literal replacement.

In all but the single-quoted form a back-reference may be written `\1`…`\9`,
and it is one only when NO digit follows: `\12`, `\134` and `\1000` are the
octal escapes of any double-quoted string (toke.c; #8080, s555p), so
`s/\134\134/\134/g` writes one backslash and `s/(\d)/\1000/` writes `@0`.

**Where a numbered backref ends, and whether a `$` starts one, is read off the
replacement AS WRITTEN (normative, s556a, #8331)**, never off the text its
escapes make: `s/(a)(b)/$2\x{31}/` is `$2` and the character 1, `s/X/US\$10/`
writes `US$10`.  The plain STRING above therefore serves a replacement only when
the runtime's rewrite finds in it the references the scanner finds in the source
(`_template_reads_right`); any other text takes the lambda.

**`&`-sigil calls without an argument list** re-use the caller's `@_` --
the SAME array, so the callee's `shift` / `push @_` / `@_ = ()` change the
caller's (Perl's `&foo;` rule; normative, s508a / #2632).  Named form: `&foo;`
→ `(p-amp-call (pl-foo @_))`.  Deref forms: `&$ref;` / `&{expr};` /
`&{"name"};` → `(p-amp-call (p-funcall-ref EXPR @_))`.  `p-amp-call` binds
`*p-shared-args*` to the caller's vector and the callee's `p-flatten-args`
adopts it as its `@_` instead of spreading it; a callee whose leading `my $x
= shift;` run was coalesced into parameters carries `(:shifts N)` in its
`p-raw-params` / `p-args-body` and shifts the shared vector N times
(`%p-shared-shift`); a `goto &g` from a frame whose `@_` is shared hands that
vector on.  Like any sub call, a `p-amp-call` is bound by its node's static
context (s510c / #2861): `join(":", &foo)` → `(p-join ":" (p-list-ctx
(p-amp-call (pl-foo @_))))`.  `&foo()` passes an EMPTY list as before;
`p-funcall-ref` accepts a code ref OR a symbolic sub-name string
(no-strict-refs, `'` = `::`).  The closed set of parents that want the
coderef *mention* rather than a call — `\`, `defined`, `exists`, `undef`,
`goto` — lower it themselves (`(p-backslash (p-get-coderef EXPR))`,
`(p-coderef-defined-p EXPR)`, …), so `(p-get-coderef EXPR)` in emitted
code always means "the coderef itself", never a suppressed call.

**`defined *{EXPR}` / `defined *$x` asks whether the glob EXISTS** (normative,
s532c, task #4301): `(p-glob-defined EXPR)` creates nothing (perl's rv2gv
under `defined` does not vivify the glob, nor its package).  A glob value, a
glob reference or an open handle is defined; a NAME is defined when its
package's stash holds the entry (the per-symbol rule of `p-stash`: a sub with
a body, a variable, a handle), or when it is one perl's `main::` holds from
the outset (a decimal number, punctuation other than `# * { }`, most control
characters, the caret words, `SIG ENV INC ARGV STDIN STDOUT STDERR`; `ISA` in
any existing package).  Example: `defined *{"Nope::new"}` is false and leaves
no `Nope::` package behind -- Template::Plugin::Procedural installs its proxy
`new` only `unless defined *{"${proxy}::new"}`.

**Copy-in / copy-out for an UNSEEN callee (normative, s517b, task #2636).**
A raw-slot `my` scalar (VarAnnotator's `unboxable` verdict) handed as a
whole argument to a callee the compiler cannot see -- a METHOD call, a
CODEREF call (`$c->(...)`), a qualified or imported or not-yet-declared sub
with no same-file record -- rides a fresh box the CALLER makes, and the
caller stores that box's value back when the call returns, so a write
through `$_[N]` reaches the variable as perl's aliasing does.  The variable
itself stays raw (#189: no boxing of call arguments).  A callee WITH a
same-file record is #189's `writes_args` fact (the variable is boxed at
VarAnnotator), never this -- except inside an ANONYMOUS SUB, whose body that
walk does not enter: a raw slot met at the call of a known writer there is
copied back too.  WHERE the call stands does not matter (normative, s555k,
#7420): inside an `eval`, `do`, `map`, `grep`, `sort` block or an anonymous sub
the variable's own region answers, however far out it is
(`Pl::Parser2::raw_slot_fact`, the one resolver).  The boxes are compiler temporaries named
`--pcl-cb--N` (never a sigiled name), held by name, not by vector index:

    my $out; $z->deflate($in, $out);
    → (p-copy-back ((--pcl-cb--0 $out))
        (p-method-call $z "deflate" $in --pcl-cb--0))

`p-copy-back` binds each box with `%p-copy-in` (a fresh box for a plain
value; a value that is ALREADY a box -- a reference, a blessed or dualvar
value -- goes as itself, as before the copy-back, and the slot keeps it) and reads it back
with `%p-copy-back-value` (perl's one-scalar copy: a plain value, or a fresh
box for a ref / blessed value); FORM's values pass through.  Licensed by
construction: a call argument is an OPAQUE use, so the variable can carry
neither a B-regime `coerce` verdict nor a str-buffer (a name an anonymous sub
captures gets neither: its uses there are not classified) -- a value written back
lands in an untyped slot; either fact present at a copy-back site is a
compile-time die.  `PCL_OPT=none` has no raw slots and emits no copy-back.
A callee in perl's runtime-owned core namespaces -- `builtin::`, `utf8::`,
`Internals::`, `CORE::` -- is SEEN (the runtime defines it and a program
cannot) and takes no copy-back, unless it is one of the builtins that write
their argument (normative, s519a task #3348); a MODULE namespace
(`Scalar::Util::`, `B::`) stays unseen, since a program may redefine it.
What it does not give (docs/not-supported.md "@_ argument aliasing"): a
callee that keeps `\$_[N]` and writes after returning, a closure reading the caller's variable while the callee
writes, and a die after a partial write (the read-back is skipped; the caller
keeps the pre-call value).  The same variable passed twice is one box (s557d).


### 5.3 Return

Two rules, in this order: how a `return` **reaches** the frame, and what the
frame does to the value on the way **out**.

**Reaching the frame.**  `(p-return V…)` throws to the nearest `:p-return`
catch — normally the sub frame, but `eval { }` installs its own (§6.3),
matching Perl.  **An `eval { }` is a frame with a context of its own
(normative, s555v, #5750 #5798)**: `p-eval-block` binds
`*pcl-caller-wantarray*` to the `*wantarray*` of its SITE, as a sub's entry
does, so a `return`, `wantarray` and a valued tail inside the block read the
context the EVAL's value is used in (`my @r = eval { return map {...} @l };`
is the list in every sub, whatever context the sub was called in).  `do { }`
is no frame and binds nothing.  On the way out `p-return-value` adjusts the value:
- scalar box → unboxed value (blessed boxes stay boxed to keep the class),
  **except that a box holding `nil` yields `*p-undef*`, never raw `nil`** — a
  box is a SCALAR and a scalar contributes exactly one element to the returned
  list, while raw `nil` is the runtime's *empty-list* marker that
  `%p-flatten-list` drops by design.  Without the normalisation the scalar
  vanished from the caller's list and every later element shifted left
  (an array ELEMENT read answers the same way, `p-aref-unbox-elem`: a box
  that holds nil is `*p-undef*`, s553h, #7265; #790: `my $ok = eval { die }; return ($ok, "w")` assigned `"w"` to the
  caller's FIRST target).  The two producers of a `nil`-holding scalar are
  `eval { }` after a die and a bare `return` read in scalar context;
- a box holding a hash-table, a function, or a NON-STRING vector is a
  reference and stays boxed.  A CL string IS a vector, so a string-holding
  box used to stay boxed here too and `return $s` handed the caller its own
  box (task #964).  That accident was load-bearing for one shape: a genuine
  dualvar holds a STRING and carries its numeric half on the BOX, so it now
  has an arm of its own (`%pcl-dualvar-p`) instead of riding on `vectorp`;
- array value in **scalar** context → its element count;
- a **raw** (unboxed) `nil`/empty in **list** context → empty list — this is
  the bare-`return`/`return ()`/empty-array arm, and it is the one place the
  marker still means "no elements";
- multiple values `return (5,3,1)` → the list in list context, the *last*
  element in scalar context.

A sub body falling off the end returns its last evaluated form (the `catch`'s
value), so the tail expression and `return` arrive at the frame the same way.

**A bare tail COMMA LIST is the FLATTENED list (normative, s518e, task
#3402).**  A body whose last statement is `LIST` with no `return` yields, in
list context, exactly what `return (LIST)` yields: when any element is not
provably one scalar (an array, `@_`, a call, a nested expression) the value is
`(p-flatten-args (list list …))`, never a vector holding that element as ONE
element -- a vector element that is itself a list stays one element when the
value is passed on as arguments (`sub as (@) { parent => @_ }`, then
`f(as "S", …)`, read ARRAY(0x..)):

```lisp
(if *wantarray* (p-flatten-args (list list "parent" @_)) (progn "parent" @_))
```

**A ternary ARM and a short-circuit RIGHT operand in LIST context are FLAT
lists (normative, s552c, task #6680).**  The same rule for the two
value-transparent wrappers: `$c ? (LIST) : (LIST)` and `X && (LIST)` / `X
|| (LIST)` / `X // (LIST)` hand their operand on unchanged to whatever
consumes it -- a call's arguments, `join`, `map`, `push`, `print` -- and
those spread ONE level.  So a parenthesised operand whose elements are not
all provably one scalar is `(p-flatten-args (list list …))` (gen_comma_form's
rule, through ONE helper, `_flat_list_operand_form`), never the `(vector @a
@b)` list temp the paren list lowers to elsewhere (right only where the
consumer flattens deeply, as a list assignment does): `join " ", $c ? (@a,
@b) : ()` joined `ARRAY(0x..)`s, and `for ($c ? (@a, @b) : ())` never
reached `@b`'s elements.  An operand of provable scalars stays a vector --
"provably one scalar" is `_push_item_is_scalar` (a literal, a string, a `$` variable or
element, a constructor, a scalar operator, `(ONE such)`) or a ternary of two
such, so `f($a ? 1 : ($b ? 2 : 3))` and `("$_<", "$_>")` pay nothing; SCALAR
and INHERIT contexts are untouched (the comma operator's last element; the tail's own
`*wantarray*` dispatch):

```lisp
(p-join " " (p-if $c (p-flatten-args (list list @a @b)) (vector)))
```

**A `vector` of such an operand never holds a list temp (normative, s557q, task
#9100).**  "Provably one scalar" is read from the NODE, and a ternary of two
scalars is one -- but its arm `(3)` is itself lowered to `(vector 3)`.  So the
elements' FORMS are asked too (`_form_hands_on_list_temp`: a `vector`, a
`p-flatten-args`, a `p-if` with such an arm): a lone one stands without a vector
around it (it is a flat list already), several go through `p-flatten-args`.
`f($x ? 1 : ($y ? 2 : (3)))`:

```lisp
(pl-f (p-if $x 1 (p-if $y 2 (vector 3))))      ; not (vector (p-if $y 2 (vector 3)))
```

**A CORE BUILTIN before `->` is a CALL (normative, s518e, task #3401).**
`caller->isa("X")`, `time->m`: perl's keyword wins over a class name, so the
invocant is the builtin's SCALAR value, `(p-scalar-ctx (p-caller))`; a
declared package of that name still wins (checked first).

**A `return` in TAIL POSITION does not throw (normative, s465bb, task #994).**
When a `return EXPR` (no statement modifier, single expression) IS a sub
body's LAST statement, nothing stands between it and the frame's catch, so the
emitter writes the value where the implicit tail would go:

```lisp
(p-tail-value EXPR)                      ; single-statement body
(p-caller-ctx (p-tail-value EXPR))       ; multi-statement body (:void regime)
(p-return-empty)                         ; a bare `return;` in tail position
```

`p-tail-value` is `p-return-value` with its IDENTITY fast path inlined: a
value that is neither raw `nil` nor a raw non-string vector comes back
unchanged, so the ordinary scalar return costs two type tests and no call.
The two arms that do fire are the ones the frame exit does NOT repeat — an
ARRAY in scalar context is its element COUNT, and raw `nil` in list context is
the empty list; every BOX arm of `p-return-value` is applied again by
`%p-leavesub` below, which is why a box may pass through here untouched.  The
`p-caller-ctx` wrap is the same restore an implicit tail statement gets (§4):
a multi-statement body binds `*wantarray*` to `:void` once, and the tail value
must be computed in the CALLER's context — which is what `p-return`'s own
`*pcl-caller-wantarray*` rebind used to supply.  A single-statement body never
rebinds `*wantarray*`, so it needs no wrap.

**A body whose value is "nothing" is the empty list (normative, s507b, task
#2680).**  An EMPTY sub body, `do { }` / `eval { }` block, taken if/unless
branch or tail bare block, a body whose last statement is `()`, and
`use constant E => ()` all end in `(p-return-empty)` — the empty list in list
context, undef in scalar — never raw `nil`, which a list site keeps as ONE
undef element.  A signature's parameter binding is not the body's value
(`sub f ($x) { }` returns the empty list too, #752).  `p-return-empty` does not
throw, so it carries no `:nonlocal_exit.return` obligation.  **An eval-mode
unit -- the text of an `eval STRING`, a `do FILE` -- with NO run-time
statement is the same value** (s550e, task #6403): blank, comments only, `;`,
POD, `__END__`, `use strict;` alone lower their last section's run-time part
as `(p-return-empty)` (`Parser2` section loop), never the unit's head forms,
whose last value (a `defvar`'s symbol) used to be the eval's answer.  A text
whose compile-time-only LAST statement follows a run-time one is listed
(not-supported ns-eval-tail-compile-time).

```lisp
(p-sub pl-hook (&rest %_args) (:writes-args nil :needs ())
  (p-args-body (block nil (p-return-empty))))     ; sub hook { }  →  (hook(), 1) has 1 element
```

**`()` INSIDE a valued tail is the same value (normative, s545c, task
#5884).**  The empty list as an expression lowered in INHERIT context -- a
`?:` arm, a `||` / `//` / `or` operand, the last kid of a comma list, any of
them as a sub's / `do`'s / `eval`'s last statement -- is `(p-return-empty)`
(`ExprToCL::_empty_list_form`, the one answer for both empty-list nodes); in
LIST context it is `(vector)`, in scalar or void context `(progn)` (undef).
`sub f { $_[0] ? "y" : () }` gives `(f(0), "z")` ONE element and `push @a,
f(0)` none; `my $x = f(0)` is undef.

```lisp
(p-sub pl-f (&rest %_args) (:writes-args nil :needs ())
  (p-args-body (block nil (p-if (p-aref @_ 0) "y" (p-return-empty)))))
```

**A body that is ONLY its argument unpack is that list assignment's value
(normative, s507c, tasks #2700 #2701).**  `sub f { my ($x) = @_ }` returns
`($x)` in list context and the `@_` COUNT in scalar context, like any list
assignment in tail position, so it takes the general lowering, never the
binding fast path (whose unpack leaves no tail).  A signature sub stays the
empty list (#752); a shift run keeps its last parameter as the tail.  `{;` is
always a BLOCK: `sub f { {;} }` returns the empty list (the parse rewrites a
sole `;` to `();`), and `{; LIST }` starting a statement is a block too (`sub f { {; a => 1 } }` returns `(a, 1)`), while `{ }` and `{ a => 1 }` stay anon hashes.

```perl
sub la { my ($x) = @_ }   my @l = la(5, 6);   # @l = (5); scalar(la(5, 6)) is 2
```

Everything else still throws: a `return` under a statement modifier, a
multi-element `return (A, B)`, a `return` nested in a compound or a loop, and a
`return` inside `eval { }` or a sort comparator (whose frame is a different
`catch` — §5.4 and §6.3).  The transform is the Kind-A emission `tail-return`,
so `PCL_OPT=none` / `PCL_OPT=-tail-return` restore `(p-return EXPR)` and run
identically.

**Leaving the frame — the copy (normative, s464a, task #964).**  A non-lvalue
Perl sub returns a *mortal copy* of every value it returns (perl's
`pp_leavesub`); only a `:lvalue` sub returns the variable itself.  PCL applies
that rule ONCE, at the frame exit, in `%p-leavesub`, reached through the
`p-sub-frame` macro:

```lisp
(p-sub-frame BODY…)  ≡  (%p-leavesub (catch :p-return BODY…))
```

`p-sub` expands to it, and the emitter writes it for an anonymous sub's
wrapper (`Pl/Parser2.pm` `_lower_embedded_anon`, `Pl/Parser.pm`'s v1 seam).
The rule reads `*wantarray*`, which at that point is still the **caller's**
binding — `p-sub` never rebinds it, it only snapshots it into
`*pcl-caller-wantarray*` — so the copy is context-correct.

| value at the frame exit | list context | scalar (and `:void`) |
|---|---|---|
| genuine dualvar box (`$!`, `Scalar::Util::dualvar`) | a FRESH box keeping BOTH halves (`%p-dualvar-copy`) | same |
| ref / blessed / container box (value is a hash-table, a function, or a non-string vector) | a FRESH box with the same value, is-ref and class (`p-copy-scalar-arg`) | same |
| any other box | its unboxed value; `nil` → `*p-undef*` | same |
| raw non-string vector | a FRESH vector **of the same shape**, the ELEMENT rule per element | unchanged — the consumer counts it |
| raw non-blessed hash-table | a FRESH hash-table, scalar rule per real-key value | unchanged |
| deferred-flatten marker (`(p-flatten @a)`, the emitter's `@array` element of a comma list) | a FRESH marker around the copied aggregate | unchanged |
| anything else raw | unchanged | unchanged |

The **element rule** for a vector's slots is not the scalar rule: a box is one
scalar, and *a raw aggregate is copied same-shape as well*.  Without that,
a nested aggregate rode out of the frame as the callee's own storage —
`my @a=(1,2,3); sub nest_a { (0, @a) }; for (nest_a()) { $_ = 'W' }` wrote into
`@a`, and so did `sub two_arr { (@a, @b) }` — because the consumer's flatten
walk then aliases what it finds.  `return (@a, 9)` was already right: `p-return`
flattens before the frame sees it.

Notes a translator needs:
- **A plain box costs nothing** — the unboxed raw value *is* the copy.  Only a
  reference/blessed/dualvar box allocates, which is exactly `pp_leavesub`'s
  own per-SV `mortalcopy`.  **"A reference box" includes a FILEHANDLE's
  (normative, s543m, #5350)**: a payload only its box makes a reference -- a
  hash, an array vector, a function, a stream / socket / dirhandle (#1308)
  -- leaves either frame exit (`p-return-value`, `%p-leavesub-scalar`: ONE
  predicate, `%p-ref-payload-p`) as a box, and `scalar()` keeps it; the raw
  stream is the glob VALUE.  Example: `open my $fh, ...; sub f { $fh }
  ref(f())` and `ref(eval q{$fh})` are `GLOB` (were `""`).
- **A vector's SHAPE is semantic and the copy preserves it.**  An *array* is
  adjustable with a fill pointer and its slots are the values; a *list temp*
  is the simple vector the emitter builds for a comma list, and its aggregate
  elements are still UNFLATTENED — the consumer's `%p-flatten-list` walk
  expands them.  Copying a list temp into an adjustable vector tells every
  consumer it is an array, and a nested aggregate then becomes ONE element:
  `sub steps { qw(x), $_[0]->SUPER::steps }` yields `ARRAY(0x1)`.  A nested
  aggregate is therefore never FLATTENED here — that stays the consumer's job —
  but it *is* COPIED, same-shape, which leaves it one element and changes only
  whose storage it is.  (That the ARGUMENT flattener spreads only one level
  where the list-assignment one recurses is a separate, pre-existing bug —
  #988.)
- **The copy is of the REFERENCE, never the referent.**  `sub f { $obj }`
  returns a fresh box over the same blessed hash-table, so the object still
  `==` and method calls still reach it; only `\f()` and `$_[0] = …` stop
  writing through.
- **Never in place.**  `&f;` and `goto &f` share `@_` with the caller, so a
  vector reaching the frame exit may be the caller's storage.
- **`:void` does NOT skip the copy.**  PCL's void regime binds `*wantarray*`
  to `:void` around a whole discarded STATEMENT, so an inner call whose value
  *is* consumed sees `:void` too — `my $r = \f(); $$r = 10` and
  `sub mod { $_[0] = 12 } mod(f())` both leak if `:void` returns the value
  untouched.  `:void` therefore takes the scalar rule.
- **An EVAL is a frame too** (task #987).  perl's `pp_leaveeval` mortal-copies
  the value an `eval { }` or a string `eval` leaves with, exactly as
  `pp_leavesub` does at a sub's exit, so `for (eval { $x }) { $_ = 5 }` leaves
  `$x` alone and `\eval { $x }` is not `\$x`.  The same rule, applied at
  `p-eval-block`'s and the string-eval's `catch :p-return` — in the `prog1`'s
  *value* position, so `$@` is still set after the body and the error path
  still yields a bare `nil`.
- **`do { }` is NOT a frame**, and that is the boundary: `\do { $x }` *is*
  `\$x` in perl, so a `do` block must not copy.
- **Not frames:** `p-sort-cmp` (§5.4 — the value is numified), `do { }` above,
  and `p-goto-sub` (the target sub runs its own frame, which copies).
- **`:lvalue` (task #930) is the switch on this macro**: an lvalue sub is to be
  emitted with a frame that omits the copy, since the bare `catch` value is
  already the place.  Not implemented.

### 5.4 Comparator frames — `p-sort-cmp`

A `sort` comparator is the one *block* that gets a return frame of its
own, and since s414 (#281 item 6) it is named:

```lisp
(p-sort-cmp (PAIR…) [(declare …)…] BODY…)
  ≡ (lambda (PAIR…) [(declare …)…] (catch :p-return (block nil BODY…)))
```

**Why the frame exists:** `return` inside a `sort` block exits the
*comparator*, not the enclosing sub, so the comparator installs the same
`:p-return` catch a `p-sub` does (§5.1). `block nil` is the ordinary CL
exit target. Leading `(declare …)` forms stay at the lambda head, where CL
requires them: a comparator inside a block-level `package X;` region binds
the region's *qualified* pair (`X::$a` / `X::$b`, §1), whose `defvar`s have
not yet been evaluated when the lambda is compiled, so without
`(declare (special …))` the parameters would bind lexically and a
comparator reading the global would see nothing.

The body is emitted in scalar context, i.e. the full shape is
`(p-sort-cmp ($a $b) … (p-scalar-ctx BODY…))`. All three comparator
spellings share it: a literal block, `sort NAME LIST` — whose body is
**just the call**, wrapped since s446j (#514) in the name-carrying
`(p-sort-named 'pl-NAME (p-sort-cmp ($a $b) (p-scalar-ctx (pl-NAME))))`, with
the pair passed as arguments as well when NAME has a `($$)` prototype — and
`sort $var LIST` (resolved at runtime by `p-sort-get-fn`, and the only one
that still wraps the lambda in a `let` capturing `*package*` at creation
time, so a *string* comparator name resolves in the user's package rather
than in `:pcl`).

**A comparator sort is perl's MERGE SORT, comparison for comparison (normative, s545c, task #5885).**  `p-sort`
with a comparator runs `%p-perl-mergesort`, a port of pp_sort.c (5.40) -- `dynprep`'s run detection (pairs, runs of
at least 2 x PTHRESH = 16 in one sense, a descending run reversed) and `S_sortsv_flags_impl`'s level walk and
galloping merge (RTHRESH = 6), a run's end linked in a free slot of the other area as perl's `NEXT(p)` -- so a
comparator that is not a consistent ordering (`{ $a <= $b }`, `{ $a gt $b }`) gives perl's order, and the
comparator is called exactly as often, with the same pairs in the same order.  Its value is read as perl's
`I32 result = SvIV(sv)` (`%p-sort-cmp-sign`): truncated toward zero and to 32 bits -- `0.5` and `2**32` are
"equal", `2**31` and `1e30` are negative, NaN is 0.  A consistent comparator gives the same stable
order as before.  The builtin comparators (`$a <=> $b`, `$b cmp $a`, ...) keep the classic path
(`%p-sort-classic`), and `sort LIST` without a comparator keeps its stable string order.  Example: `sort { $a <= $b
} 11, 2, 34, 65, 15, 3, 0` is `65 34 11 2 15 3 0`.

**After `sort`, a WORD followed by `->` starts the LIST (normative, s520a, task #3403).**  It is a class name (`sort K->new->names` sorts what `K->new->names` returns), never `SUBNAME`; one predicate (`_sort_word_role`) answers for the bare and the parenthesised form.  With nothing or an infix operator behind it the word is the first ELEMENT, its own text: `sort k;`, `sort(k, @l)` with k known (#8537).  Example: `sort(K->new->names)` with `names` returning `("b", "a")` is `("a", "b")`.

**After `sort`, a SCALAR is the comparator only when a TERM follows it (normative, s543x, task #5510).**  perl's `sort SUBREF LIST` is `LSTOP indirob listexpr`, and the scalar is the indirob exactly where print's would be the filehandle (§10-listop): `sort $by @l`, `sort $by 3, 1`, `sort $by (3, 1)`, `sort($by @l)`, `sort $by -1, 0` sort by `$by`; `sort $text =~ /re/g`, `sort $n > 0 ? A : B`, `sort $p, $q`, `sort $x;`, `sort $x->@*` sort a LIST that starts with the scalar.  One reader (`Pl::PExpr::_indirob`) for the bare and the parenthesised form; `$$by` and `${ E }` are scalars too, but behind them a glued sign is binary (`sort $$x -1, 2` sorts a difference; s557r, #5622).  A comparator value that names no sub dies as perl's sort does -- "Not a subroutine reference" for a reference to anything but code, "Undefined sort subroutine \"PKG::NAME\" called" for a name (`p-sort-get-fn`) -- at the first comparison (perl checks at sort ENTRY: a list of fewer than two elements is sorted unchecked).  Example: `sort $n > 0 ? (3, 1, 2) : (9)` is `(p-sort (p-if …))`, `(1 2 3)`.

**`sort NAME LIST` has no comparator-specific undefined-sub handling, and a
translator must not add any** (s442d, task #501). Until then the named form
wrapped its call in an `undefined-function` handler that dispatched to
`AUTOLOAD` for perl bug #30661; it was a third copy of §5.1's rule, its
no-`AUTOLOAD` arm returned `nil` — so `sort nonexistent LIST` quietly
compared everything equal where perl dies — and it could never fire (it
interned `"PL-AUTOLOAD"`, not the symbol `%pcl-cl-sub-name` produces).
§5.1's rule at the CALL covers every case, and matches perl measurably: a
sort comparator name **does** reach the package's `AUTOLOAD` (probed on
5.40.3), and with no `AUTOLOAD` it dies.

**Entry resolution (s446j, task #514).** perl resolves the sort sub when the
sort *starts*, not at the first comparison: `sort nonexistent (7)` and even
`sort nonexistent ()` die `Undefined sort subroutine "main::nonexistent"
called` although no pair is ever compared — and they die **after** the LIST
has been evaluated (probed with `$|=1`: the list's own output comes first).
That ordering is what puts the check inside `p-sort` rather than in the
comparator form, which is an *argument* and therefore evaluated before the
list: `p-sort-named` builds a `p-named-cmp` struct carrying the symbol, and
`p-sort` resolves it on entry (`%p-sort-resolve-comparator`).  The check asks
**"a body, or the package's own `AUTOLOAD`"** — never `fboundp` alone, because
a forward declaration with no body IS `fboundp` and perl dies for it, while an
`AUTOLOAD`-only name works at every list size.  A translator that keeps the
resolution lazy is wrong only in *when* it dies; one that keys it on `fboundp`
is wrong about *whether*.


**The comparator may be GONE: `%p-sort-classic` (s470a5, task #996 half A5).**
When the comparator is one of the five *classic* shapes — no block at all, or
exactly `{ $a <=> $b }` / `{ $b <=> $a }` / `{ $a cmp $b }` / `{ $b cmp $a }`
on the current package's pair — and the sort's ALIASES are unobservable, the
optimization registry's `classic-sort` pass replaces the whole call with

```lisp
(%p-sort-classic MODE ARGS…)
  MODE ∈ { :default :num-asc :num-desc :str-asc :str-desc }
```

and there is no comparator frame left in the IR.  `:default` is the no-block
form and is NOT the same as `:str-asc`: their fast paths agree, but their
FALLBACKS do not — `p-sort`'s no-comparator arm stringifies (`string<` on
`to-string`) while `{ $a cmp $b }` dispatches a `cmp` overload.  An unknown
MODE is a compiler/runtime disagreement and dies naming the value.

**A translator may treat this form as sugar and expand it back** to the
`(p-sort (p-sort-cmp …) ARGS…)` of this section — the emission under
`PCL_OPT=none` is exactly that, byte for byte, and the runtime itself falls
back to it whenever any element is not a plain scalar.  What the fast form
buys is that a *plain* element (a number, a string or undef — no bless class,
no is-ref flag, no dualvar halves, no tie proxy, no magic) has pure numeric
and string readings, so the key may be taken ONCE and the source array's raw
slots need not be promoted to boxes (§3.2).

**When it may NOT be emitted, and why it is a property of the CONSUMER.**
`sort` yields ALIASES: `$_++ for sort { $a <=> $b } @a` writes back into `@a`,
and `map { \$_ } sort @c` hands out the very scalar `\$c[i]` denotes.  The
pass therefore emits the fast form only where either (A) the value is copied
before anything can write through it — an array/hash/list assignment, an
anon-array constructor, `push`/`unshift`, `join`/`print`/`say`/`printf`,
`return`, or a `p-foreach-raw` list (§6.2's read-only loop verdict) — or (B)
every top-level argument produces temporaries: a literal, `p-keys`, `p-map`,
`p-split`, `p-readdir`, `p-glob`, a range, or a user sub call.  `p-values`,
`p-grep`, `p-reverse` and a nested `p-sort` all hand aliases through and are
NOT sources under (B); `p-reverse` *is* transparent to (A).  A `do { … }`
tail is **not** a copying consumer — perl hands its aliases through
(`$_++ for do { sort @d }` writes back) — while `eval { … }` and a sub tail
are.

**The `p-foreach-raw` member of (A) inherits `foreach-raw`'s own condition,
no more and no less — and since s470bj (task #1140) that condition is
EXACT.** The read-only verdict says the loop variable is only ever READ, which
covers writes *through* the loop variable; it does not by itself cover a write
to the ARRAY by another path during the loop. The array facts (§2.3a) supply
that missing half: `foreach-raw` is now emitted only when every array NAMED in
the loop's list is a non-escaping `my @a` that the loop's own body does not
write. So `for my $x (@fa) { $fa[0] = 99; print $x; last }` and its
`sort`-fed twin both print perl's `99`, and this pass inherits the fix by
construction because it reads the `p-foreach-raw` head. A translator
implementing `p-foreach-raw` faithfully inherits the same guarantee.

`grep`/`map`/`eval` block bodies are plain `(lambda …)` with **neither**
the catch nor the context bind — `return` inside them must propagate to the
enclosing sub's frame.

## 6. Control flow

### 6.1 Conditionals

`(p-if COND THEN [ELSE])`, `(p-unless COND THEN [ELSE])` — plain
conditionals over `p-true-p` (§3.3). Ternary `?:` is also `p-if`.

**A ternary as an assignment target selects the PLACE (normative, s553f,
#6973).**  `(p-setf (p-if C A B) V)` evaluates V, then C, then stores through
the chosen arm's own place form; the other arm is neither evaluated nor
vivified.  As in perl the ARMS decide the assignment's kind: scalar arms give V
scalar context, list arms (an array, a hash, a slice, `@$r`, a parenthesised
list) make it a list assignment.  A compound assignment, `=~` with a
substitution, `\` and `++` take the arms as element boxes.  Example:
`(p-setf (p-if $f (p-aref @a 0) (p-gethash %h "k")) 5)` for `($f ? $a[0] :
$h{k}) = 5`.
As the TARGET of `substr` / `vec` / `pos` (an assignment, OP=, `=~`, the
4-argument call) each element arm is its `-box` accessor.

**An ASSIGNMENT to an element is a place too (normative, s556b, #7742).**
perl parses `C ? $h{a} = 1 : $h{b} = 2` as `(C ? ($h{a} = 1) : $h{b}) = 2`: the
chosen arm runs its assignment and the element it assigned receives the outer
value.  Where a form stands as a place -- the arm of a ternary target, an
element of a list assignment's left side (`($h{a} = 1) = 2`), a foreach / map /
grep item (§3.2d) -- `(OP ELEM V)`, OP any assignment operator, is the
assignment run once and then ELEM's BOX; its container and key are evaluated
once, V before them for a plain `=`.  One rewrite, `%p-assigned-element-form`;
elsewhere the assignment keeps its value.  Example:
`(p-setf (p-if $c (p-setf (p-gethash %h "a") 1) (p-gethash %h "b")) 2)` leaves
`$h{a}` = 2 when `$c` is true.

**A statement MODIFIER's condition is an ordinary expression (normative,
s548d, task #6152).**  A paren group that opens it is a list like any other
(PPI calls it a Structure::Condition; PExpr's paren replacement reads it as
a List, the W8 equivalence), so `last if ($k) = f();` is the LIST assignment
-- true when `f()` returned any element, `$k` its first -- exactly as in the
block form `if (($k) = f()) {...}`.  Example: `sub two { (undef, 7) } for (1)
{ last if ($k) = two(); }` leaves the loop with `$k` undef.

### 6.2 Loops and loop control

`p-while`, `p-until`, `p-for` (C-style: `(p-for (INIT) (COND) (STEP)
body…)`), `p-foreach ((VAR LIST) body…)` and its read-only twin
`p-foreach-raw`. All accept trailing keys
`:label NAME` (must be first key) and `:continue (progn …)`.  The foreach
family additionally accepts `:my t` (after `:label`, before the body) —
see "Loop variable: lexical or localized" below.

**THE VALUE OF A LOOP (normative, s537a, task #4281).**  A `p-while` /
`p-until` / `p-for` that ends by its TEST has the value of that test's last
evaluation — what a sub (or a required file) whose last statement is the
loop returns.  `p-until COND` is its own head, never `(p-while (p-! COND))`:
perl's `until` leaves the RAW condition (its true value), `while` the false
one; an aggregate condition (`while (@a)`) leaves its count.  `p-do-while` /
`p-do-until` (`do {} while/until`) the same.  A `foreach` leaves `""`.  A loop
left by `last` answers undef (perl: the empty list in list context — #4801).
Example: `sub f { my $s = ""; until ($s) { $s .= "ab" } }` returns `"ab"`;
`sub g { my $i = 3; while ($i) { $i-- } }` returns `0`.

**THE VALUE OF AN `if` WITHOUT A TAKEN BRANCH (normative, s555k, task #7421).**
An `if` / `unless` (block or modifier) that runs no branch has the value of its
last condition, as it is: undef, `0`, or for `unless` the reference tested.  So
where the statement ends its block and the block's value can be read (a sub, a
do / eval / map body, a file; not a loop's body), the condition is a VALUE read
for the raw-string verdict, never only a truth test.  Example: `sub f { my $e =
g(); return "bad: $e" if $e }` answers undef when `$e` is undef.  By the same
rule the left side of a LIST repetition `(LIST) x N` is copied as it is: `my @a
= ($h) x 2` holds the reference `$h` twice.

**A foreach over `$\` or `$/` (normative, s523d, task #3612).**  The loop
variable aliases each element as for any package variable, but `print`,
`readline` and `chomp` keep using the separator value from BEFORE the loop
for the loop's whole dynamic extent -- an assignment or `local` to the
variable inside the body changes only the element (perl's separators are
internal copies that only set-magic updates).  A nested loop keeps the
outermost value.  `my @e = ("A"); $\ = "Q"; for $\ (@e) { $\ = "!"; print "z" }`
prints `zQ`.

**A `my` declaration with a LOOP modifier (normative, s522a, task #3375).**
`my DECL = EXPR for LIST;` (and `foreach` / `while` / `until`, any
declaration shape) is the block loop `for (LIST) { my DECL = EXPR }` followed
by the declaration WITHOUT its init: EXPR runs once per iteration and names
the binding OUTSIDE the statement (a `my` is visible only after it), and the
declared variable is fresh afterwards -- perl clears the pad entry at each
iteration's scope exit.  Example: `my $n = 0; my $w = $n++ while $n < 3;`
leaves `$n` 3 and `$w` undef; `my @a = ($_) for 1..2;` leaves `@a` empty.  The
compiler re-parses the statement's own text as that loop, line-aligned, so a
heredoc inside such a statement is refused.

**A loop statement MODIFIER is its block loop (normative, s494p, task
#2098).**  `EXPR for LIST;` / `EXPR foreach LIST;` compile exactly as
`for (LIST) { EXPR; }`, and `EXPR while COND;` / `EXPR until COND;` as
`while (COND) { EXPR; }` / `until (COND) { EXPR; }` — the same `$_`
aliasing, `last`/`next`, statement value and licences (counted range, raw
slot, str-buffer) as the block spelling; a modifier's `local` is restored
once per iteration, which is the block's scope and perl's rule.  Kept on
the older per-statement route: a statement containing `my`/`our`/`state`
(the block would scope the declaration), `do BLOCK while COND` (the body
runs first), a heredoc, a leading label, and a LIST/COND that spans lines
(reordering would move EXPR's line numbers).  An EMPTY list or condition
is the block spelling's `(())`, never `()` (s499i, #2465): `EXPR for ();`
runs EXPR never, `EXPR while ();` never, `EXPR until ();` forever — e.g.
`$n++ for ();` ≡ `for (()) { $n++; }` → `(p-foreach ($_ (vector)) …)`.
The TOPIC loop binds the
global `$_` dynamically; it is not a lexical, so a string eval in its body
does not capture it.  Guard: `Pl/t/loop-modifier-01.t`.

The compiled shape per iteration: an outer named block (the loop's exit
target), a `tagbody` with a `:next` label (the continue target). Loop
control:

| Perl | unlabeled | labeled |
|---|---|---|
| `last` | exit the innermost loop block (LEXICALLY; a bare exit whose loop is not lexically here becomes %p-dyn-loop-exit, below) | throw to tag `LAST-<label>` |
| `next` | jump to `:next` (runs `:continue` form) | throw to `NEXT-<label>` |
| `redo` | jump to `:redo` (body restart, no cond/step) | throw to `REDO-<label>` |

Labeled control uses dynamic tags (catch/throw), so `last LABEL` works
across function boundaries (Test::More's `skip` relies on this). When no
loop of that label is written in the file, the exit is `(p-last-dynamic
"LABEL" [KIND])` (s555ae): the same throw, after it sets the run-time location
back, so a die or `caller` in the file that owns the block names that file. A bare
block `{ … }` is a loop-that-runs-once: same shape, so `last` inside it
exits the block.

`p-foreach` evaluates its list in list context, flattens it, and binds VAR
to **each element's cell** (`%p-foreach-elt`) — so mutating the loop
variable writes through to the array, matching Perl's foreach aliasing.
Under raw element storage (§2.3) a slot holding a raw value is **promoted
in place** to a box at that moment, which is what makes the alias real; a
hole binds a deferred-element box that vivifies on first write.

**A foreach list VALUE that is a BOX is ONE element (normative, s543e, task #1955).**  The list is evaluated in list context and every aggregate value it can produce is raw (an array variable is never boxed), so a box holding a vector or a table is a REFERENCE: `for (mk())` with `sub mk { [1,2] }` -- and a method call, `&$c()`, `scalar(...)`, a `do` block or a ternary arm returning one reference -- runs once with VAR the reference, never over the referent.  Example: `sub mk { [1,2] } for (mk()) { print ref }` prints `ARRAY` once; `for (@{ mk() })` iterates 1, 2.

A foreach list whose sole element is a magic-lvalue call -- `substr`, `pos`
or `vec`, with or without parens -- binds VAR to that call's write-through
cell (`p-substr-lvalue-cell` / `p-pos-lvalue-cell` / `p-vec-lvalue-cell`):
`for (substr $s, 0, 1) { $_ = "x" }` writes `$s` exactly like
`for (substr($s, 0, 1))` (#4308).  The same call is ONE element of a list of
several (s536f, #4581): `for (substr($s,0,1), substr($t,1), $x)` keeps the
`(vector …)` shape, each call its cell, so both windows are written.  A
paren-less `substr` / `vec` among several elements, or a list that also holds
an array, goes through the flattener, where the runtime's aliasing rewrite
gives the call its cell (§3.2d, s536i, #4684).

**`p-foreach-raw` is the read-only twin** (normative, s459am): identical in
every respect except that VAR is bound to the slot **as it stands**
(`%p-foreach-elt-raw`) — a raw value directly, an existing box unchanged, a
hole as undef — with no promotion and no allocation.  `:deref t` (the body
dereferences VAR, §3.2c) makes one exception: an UNDEFINED element is bound as
`p-foreach` binds it, so `for my $r (@l) { push @$r, 1 }` fills `@l`.  A translator may treat
the two as the same construct; the `-raw` spelling is a *promise by the
compiler*, not a different loop.  The promise is that the loop variable is
read only: VarAnnotator emits it only when the region's every use of the name
is a pure read (no write of any kind — including the statement-root `=`,
coercing-compound and `++` writes that leave no boxing event — no `\$v`, no
`local`, no regex target, no mutating builtin, no `@_`-writing callee, no
capture with an event, no string eval, and the name is never handed as ITSELF to
a callee the compiler cannot see -- a method, a code reference, a qualified,
imported or not yet declared sub -- which may write the element through `$_[N]`:
normative, s555s, #7620; a method's INVOCANT does not count, §5.2).  Example: `for
my $v (@l) { $o->trim($v) }` is a `p-foreach`, `for my $v (@l) { $v->run }` stays
raw.  It is worth having because promotion
is **monotone**: a read-only walk over an array would otherwise box every slot
permanently, taxing every later read of that array.  Emitted only with `:my`;
the package-cell arm is refused (a raw value in a global a callee can write
through would lose the write).  Switchable as the Kind-A gate `foreach-raw`.

**Since s470bj (task #1140) the promise covers the CONTAINER too**, and it had
to: the read-only verdict is about the loop VARIABLE, so a write to the array
by another path during the loop was invisible to it and
`for my $x (@fa) { $fa[0] = 99; print $x; last }` printed `1` where perl
prints `99` (the slot's value was bound before the write).  The compiler now
also requires, for every array NAMED in the loop's list, that the array-fact
family (§2.3a) says it does not ESCAPE and is not WRITTEN in this loop's body
block.  "Every array named in the list", not just a bare `@a`: `sort`,
`reverse`, `values` and a plain comma list all hand the SOURCE array's
elements through, so `for my $x (sort { $a <=> $b } @fs) { $fs[1] = 99 … }` is
perl `99` as well (probed).  An array with no verdict — a package array, `@_`,
a lexical declared in an enclosing region — does not constrain the loop, which
is the family's stated boundary, not a claim about it.

**`:arrays t` — the RUN (tasks #1184, #1409).**  A `p-foreach-raw` whose list
is a `(vector @a …)` of nothing but bare named arrays may carry `:arrays t`,
which says: iterate the named arrays IN TURN, taking each source's element
storage as it stands at loop entry, with **no flattened temporary and no
re-reading of any source's length**.  One array counts (#1409); the list is a
`vector` form either way, so a translator reads the key, not the arity.

The snapshot is the only observable difference from the general form, and it
is licensed rather than assumed: PCL emits the key only when `foreach-raw`'s
own two conjuncts hold for every array in the list (above), i.e. none of them
escapes and none is written in the loop body — so nothing can change a
source's length or contents while the loop runs.  Without that licence the
general path re-reads the live array's length per iteration, which is what
makes `for (@a) { push @a, … }` iterate the new elements as perl's does.  A
translator that cannot snapshot may ignore the key and iterate the sources
live: the licence guarantees the two agree.  Switchable as the Kind-A gate
`foreach-arrays`.

**Loop variable: lexical or localized.**  Perl's `foreach $pkgvar (…)`
implicitly *localizes* the package variable — the loop variable is aliased to
each element for the body's dynamic extent, so a sub called from the body sees
the current element, and the old value is restored on exit (including on
`die`).  `foreach my $x (…)` declares a fresh *lexical* instead, which no
called sub can see.  Since the direction-D flip (§2) an ordinary global and a
lexical are spelled the SAME symbol, so the two cases are told apart like this:

- `:my t` present → **lexical binding**, always.  The compiler emits this key
  for `foreach my $x`, whose declaration the macro cannot otherwise see.
- no `:my` key → the macro asks whether VAR names a global cell (a
  `p-defcell` symbol macro) *in its macroexpansion environment*.  Yes →
  save/set/restore over the cell.  No (a plain lexical is in scope, or the
  name is exception-partition, or there is no such global) → lexical binding.

A consumer that lowers this IR must reproduce the same split; treating `:my`
as decoration silently leaks the loop value into every sub the body calls.

**A head's `my` is not visible in its own expression** (normative, s556h,
#8651): `while (my $n = $n->{next})`, `if ((my $x = $x + 1) > 3)`, a C-style
`for`'s init, a foreach list, and an EARLIER clause of the construct (`if ($x >
9) { $x } elsif (my $x = 1) {}`) read the OUTER variable.  The construct's let
opens around all of it, so a declarator whose name is read that way takes the
re-read rename of an embedded `my` (`NAME__shadow__N`, `:why :reread-shadow`,
§2b.2); every other head `my` keeps its name.  A `my` in a foreach LIST is
bound around the loop, fresh per execution (#8655).

**Declarations in a loop/condition HEAD.**  A `my` anywhere in an `if`/`while`
condition, or in ANY of a C-style `for`'s three head sections, scopes to the
whole construct — head *and* body — and to nothing after it.  The IR states
that structurally: the construct is wrapped in a `let` binding a fresh cell per
declared name, and the section itself lowers to the per-iteration assignment
into it (`(let (($k (make-p-box nil))) (p-for () ((p-< (p-my-= $k $i) $j)) …))`).
The C-for INIT counter is the one exception in *spelling* only — it gets its own
`let` one level in, because it may also take an unboxed raw slot.  There is no
"declare it in the enclosing scope" fallback: a head `my` that reached the
package cell would stay defined after the loop and collide with a same-named
global (#297).  **A `my` in a `while`/`until` condition is a fresh variable each
iteration, whatever its sigil** (normative, #3374, widened to every sigil and
every way of keeping it s553f #6970; perl's own rule): each test first stores a
new container into the construct's binding, and the body and the continue block
rebind the name to it, so a reference or a closure keeps its own iteration's --
`while (my $x = shift @l) { push @c, sub { $x } }` lowers its test as
`(progn (setf $x (make-p-box nil)) (p-my-= $x (p-shift @l)))` and its body as
`(p-let (($x :box $x)) …)`.  One container is reused only where that
cannot be observed: the condition's first act assigns the name, and the
region's verdict says nothing keeps the variable (VarAnnotator `kept` for a
scalar: no reference, closure, string eval, alias or argument of a call the
compiler cannot see into; `escapes` for an array); a hash is always fresh.  A
C-style `for`'s INIT `my` is ONE variable across iterations in perl too, and
stays so (its CONDITION `my`: ns-cfor-cond-my).

**A C-style `for`'s CONDITION is an expression whose value is read
(normative, s548d, task #6149).**  PPI builds the three head sections as
statements, but COND lowers through the expression path, so it is never a
statement root for the raw verdict: an assignment or a compound assignment
there (`$k >>= 1`, `$m -= 2`, `$x = f()`) stores through the variable's box
and its value is the loop's test.  The one root licence it keeps is a `++` /
`--` that IS the condition (`for (my $i = N; $i--; )`): the value-consuming
increment family stores back into a raw place (#1105's ruling).  INIT and STEP
stay statement roots (`$i += 2` as the STEP keeps the counter raw).  Example:
`for (my $k = 1024; $k >>= 1; ) { $n++ }` runs 10 times (it never ended).
**A `foreach` LIST is the same (s555w, #7855)**, in the block and the modifier
spelling: `for ($n += 6) { }` and `print for $n = 6` leave 7 and 6 in `$n` (the
store was lost: the variable had a raw slot).

**Counting-loop range foreach** (s286b): a foreach whose list is a **sole
range** `A..B` lowers to `(p-foreach-range ((VAR A B)) body…)` or its
`-raw` variant instead of materializing the range vector.  Semantics:

- **Endpoints are evaluated exactly once, before the first iteration** —
  this is Perl's own behavior (perl builds the foreach list first;
  assigning to `$w` inside `for my $i ($q..$w)` never changes the trip
  count), verified against perl.  Numeric ranges allocate no list at all;
  a magical *string* range (classified by `%p-range-classify`, the same
  oracle `p-..` uses) falls back to iterating a materialized vector inside
  the same skeleton.
- Same `:label`/`:continue`/`next`/`redo` protocol as `p-foreach`.
- `p-foreach-range-raw` binds VAR as a **raw host value** (no box).  This
  is sound without any overload/dualvar analysis because range elements
  are **fresh plain scalars by construction** (perl numifies/stringifies
  the endpoints when building the range — even an overloaded endpoint is
  coerced once, at construction), every body write to VAR must be
  arith-shaped (VarAnnotator), and any `eval` word in the region vetoes
  the raw variant entirely (`eval-in-region`).  Contrast with the
  *planned* raw-numeric verdict for arbitrary-source variables, which DOES
  need a no-overload scan plus a strict checked write —
  `docs/raw-numeric-verdict.md` §"Scope boundary".
- Known divergence: perl's range elements are read-only (`$i = 9` in the
  body dies in perl); PCL permits the write (next iteration rebinds) —
  same family as the `!0`/`!1` read-only non-emulation in
  `docs/not-supported.md`.
- **EVERY foreach over exactly one range counts (normative, s543aa, task
  #5517)**, in the block form and the statement-modifier form, whatever
  the endpoints are spelled as (a literal, a variable, a constant, an
  expression, a call).  The compiler emits `p-foreach-range` for the shapes
  its token split proves (and takes the raw-slot verdicts there); any other
  `(p-foreach (VAR (p-.. A B)) …)` / `p-foreach-raw` -- the modifier `EXPR
  for 1 .. BIG`, a `use constant` end -- is expanded by the SAME counting
  skeleton (`%expand-foreach` hands a list that is exactly `(p-.. A B)` to
  `%expand-foreach-range`, keeping the caller's binding kind).  Example:
  `do { last if $_ > 3; print } for 1 .. 1e10` prints 123 and allocates no
  list.  A range that IS materialized and too large is refused perl-shaped
  (`panic: memory wrap` / `Out of memory during list extend`, a trappable
  die at the statement, `%p-range-size-check`).

**Bare-block `continue`** (s287): `{ … } continue { … }` places the
lowered continue block **after the tagbody, inside the loop-once block**
(labeled shape: after the NEXT catch, inside the LAST catch).  Effect:
`last` skips the continue, `next` (and normal completion) reaches it,
`redo` re-runs the body without it — Perl's semantics.  The continue
block is its own lexical scope.


**The DYNAMIC loop exit: `:dyn t` and the frame** (task #1022 half (b), s470bl;
Kind-A gate `dyn-loop-exit`).  Perl's unlabelled `last`/`next`/`redo` acts on
the innermost **dynamically** enclosing loop, so a sub called from a loop body
can exit its CALLER's loop.  A CL `go`/`return` is lexical and cannot: inside a
sub compiled on its own there is no such tag.  Two emissions state it:

- the EXIT SITE — a bare `last`/`next`/`redo` whose walk out to the enclosing
  sub or to file level met no loop — is `(%p-dyn-loop-exit :last)` (`:next`,
  `:redo`), never the lexical exit.  The runtime throws the keyword to the
  shared tag `p-loop-dyn` when a frame is active, and otherwise dies with
  perl's own text, `Can't "last" outside a loop block`, trappably.  `catch`
  picks the innermost active frame, which IS perl's "innermost dynamically
  enclosing loop";
- the LOOP carries `:dyn t` when its body can reach user code, and that
  licenses the frame: **one `catch` of `p-loop-dyn` plus one binding of
  `*p-dyn-loop-frames*` per loop ENTRY, never per iteration**.  The loop's
  STATE (the foreach index, the C-for counter, the while condition's side
  effects) lives OUTSIDE the catch, and a caught throw re-enters the iteration
  tagbody where the corresponding LEXICAL exit would have arrived — `:next` at
  the post-body forms (the `continue` block, the C-for step), `:redo` at the
  body with the foreach index backed up, `:last` by returning from the loop's
  own `(block nil …)`.  The catch is re-established only after a throw.

A consumer that lowers this IR must reproduce both halves or neither: with no
frame there is nothing to throw to, which is exactly what `PCL_OPT=none` /
`-dyn-loop-exit` emits (frame-less loops, and a trappable
`PCL: unsupported: "last" exiting subroutine NAME` at the site).

**The licence is REACHABILITY within one compilation unit**
(`Pl::PExpr::TokenUtils::may_dyn_exit` over the loop statement's tokens, against
the unit's MAY-DYN-EXIT set — `Environment::dyn_exit_subs`, the fixpoint
`Pl::Parser2::_may_dyn_exit_set` takes over the call graph from the subs that
contain a marked exit, or a STRING EVAL).  A loop is framed when its body

- NAMES one of those subs, or lexically contains a nested `sub {…}` carrying an
  exit;
- contains a STRING EVAL (`eval EXPR`, not `eval BLOCK`) — its text is another
  compilation unit and perl lets a `last` in it out (#1244 (b));
- contains an INDIRECT CALL — `$c->(…)`, `&$c`, `&{$c}`, `$o->$m` — whose
  callee is a value this walk cannot follow (#1244 (c)).  `$o->NAME` is read by
  the name test; `->[…]` / `->{…}` are subscripts, not calls.

Everything else is emitted BYTE-IDENTICALLY to the pre-#1022(b) shape, which is
what keeps the frame off ordinary code.

That boundary is a MEASUREMENT, not a taste (task #1162): the frame's `catch`
costs about 4.8 MB of SBCL compile IR, and framing every loop with a call took
`t/op/loopctl.t` (89 loops in one 64 KB top-level form) from 244.6 MB to
691.2 MB of compile-time consing and past SBCL's default 1 GB heap — the file
produced no rows at all.  Under reachability that file carries ONE frame, and
the whole `perl-tests` corpus carries one.

A consumer must therefore accept the one ruled residue that is left: an exit
reached by a DIRECT NAMED call into ANOTHER compilation unit (a `use`d module's
`M::f()` where `f` does a bare `last`) meets no frame and takes the perl-shaped
die — LOUD, and `docs/not-supported.md` names it.  The same sub reached through
a CODEREF does work, because the frame is in the calling unit.  The name test is
textual, so a word that merely collides with a MAY-DYN-EXIT name costs a frame,
never a missing one.

**A `sort` COMPARATOR is a boundary the exit does not cross** (task #1164): the
runtime binds `*p-dyn-loop-frames*` to 0 for the whole `p-sort` call, so a
`last` inside a comparator — block, `SUBNAME` or `$cmp` — takes perl's own die
at its site rather than throwing past the sort.  A `map`/`grep` block is
transparent in both languages, and so is a string eval (above).  A consumer
that gives `sort` its own frame-free scope reproduces this; one that does not
is more permissive than perl.

**Key order**: `:label NAME` must come first (its value is a symbol); `:my` and
`:dyn` follow in any order; then the body; then `:continue (progn …)` last.
A `continue` block does NOT decline the licence (#1161).  A `while`/`until`
continue block is already a driver post-form; a `foreach`'s reads the loop
variable, so on a framed loop it becomes a per-iteration CLOSURE created inside
the binding and CALLED from the driver's re-entry point, and a bare block's
becomes `p-dyn-once`'s second argument.  A CLOSURE and not a saved value: the
body may write the loop variable, and where the compiler proved that variable
unboxable the write is an ordinary `setf` of the binding, which only a closure
over it can see (`for my $i (1..3) { $i = 99 } continue { print $i }` prints 99
three times).

**A LITERAL in a foreach list is READ-ONLY** (normative, s497b, tasks #1391 /
#2103): `for my $x (1) { $x = 2 }`, `$_++ for (1, 2)` and `for ("abc") { chop }`
die `Modification of a read-only value attempted`, as in perl.  The promoting
loop (`p-foreach`, never `p-foreach-raw`, whose variable provably never
writes) wraps each literal of its list form — a lone literal, `(vector …)`,
`(p-flatten-args (list …))` — in a read-only box at MACROEXPANSION (a magic
cell whose setter is the fatal), so the emission does not change and only a
literal element pays.  A range, an array, a variable and a `map` result stay
writable.  NOT modelled: the mark does not propagate through `sort` /
`reverse` / `grep` (the rest of #1391).

**The read-only check comes BEFORE the operator reads** (normative, s537a,
#4264).  `s///` on a read-only target dies before it matches — a miss still
dies, and an `/e` replacement never runs — as perl's `pp_subst` does; `s///r`
copies and never dies.  `tr///` dies on a read-only target only when it
WRITES, and an IDENTICAL `tr` (perl's `OPpTRANS_IDENTICAL`: no `/d`, no `/s`,
an empty replacement or one equal to the search list — a count) never writes
any target, so `for ("lit") { $n = tr/a-z// }` lives; any other `tr` writes,
matched or not, so `for ("lit") { tr/x/z/ }` dies.  The read-only box carries
the magic kind `:readonly` (`%p-readonly-box-p`); a capture variable is not
one (`$1 =~ s/zzz/q/` lives, as in perl).
### 6.3 Exceptions: `die` / `eval { }` / `$@`

`die` signals a `p-exception` carrying either a string or an arbitrary
Perl value (object exceptions).  A string message that does not already end in
a newline gets perl's `" at FILE line N."` tail; where that FILE and N come
from is §6.3b.

`eval { body }` compiles to `p-eval-block`:
1. installs its own `:p-return` catch (Perl: `return` inside `eval{}`
   exits the eval, not the enclosing sub);
2. **sets `$@` to `""` BEFORE running the body** (normative, s473t6b) —
   perl's `CLEAR_ERRSV` in `pp_entertry`/`pp_entereval`, so the body, and
   anything it calls, can never see the *previous* eval's error;
3. runs the body; on success sets `$@` to `""` and yields the body value
   **after applying the frame leave rule to it** — an eval is a frame
   (`pp_leaveeval`), so the value is a copy, exactly as at a sub's exit;
   see §5.3;
4. on `p-exception` sets `$@` to the payload (string or object) and
   yields the EMPTY LIST in list context (`(1, eval { die })` is one element),
   undef (`nil`) otherwise -- `p-return-empty`, normative s553e, #6920; the
   string form answers the same, `eval ""` and `eval undef` too; any other host
   error is stringified into `$@`.

**An `eval { }` that IS a whole void statement copies nothing** (normative,
s537a, #4325): `(p-void-ctx (p-eval-block BODY))` — the eval the sole form —
expands to `p-eval-block-discarded`, which omits step 3's leave copy, because
perl copies nothing out of a frame left in void context.  The copy was a FETCH
of a tied last value perl never makes: `eval { bless $tied, 'Q' };` FETCHes
once, `eval { $tied };` never.  Only the sole form qualifies — an eval deeper
inside a void statement (`my $r = \eval { $x };`) sees `:void` too and IS
consumed; the same holds for a sub frame, whose void-call half is #4804.

A string `eval` is a frame on the same terms, and clears `$@` on the way in
too.  A `do { }` block is **not** a frame: it has no return frame and no copy,
so `\do { $x }` *is* `\$x`.

`$@` is an ordinary global box.

**`die` WITH NO ARGUMENTS — or one that makes an empty string — REUSES `$@`**
(normative, s473t6b; perldoc -f die), and the entry clear above is what makes
that well-defined:

| `$@` | what is thrown |
|---|---|
| a reference whose class has `PROPAGATE` | `$@->PROPAGATE(__FILE__, __LINE__)` **replaces** it, and that is thrown |
| any other reference | the reference, **unchanged**, with no location tail |
| a non-empty string | `$@` . `"\t...propagated at FILE line N.\n"` (the string's own newline is kept, the tail follows it) |
| empty | the string `"Died"`, which then takes the ordinary location tail |

`warn` with no arguments is the same rule with `"\t...caught at"` and a
default of `"Warning: something's wrong"`.

`$SIG{__WARN__}` fires on `warn`; `$SIG{__DIE__}` does **not** fire
(documented divergence).

`try BLOCK catch (VAR) BLOCK [finally BLOCK]` (perl 5.34's `use feature
'try'`) compiles to `p-try`, and it is **deliberately not** `p-eval-block`:

```lisp
(p-try (progn TRY…) ($e (progn CATCH…)) (progn FINALLY…))   ; finally optional
```

1. **no `:p-return` catch and no loop-tag catch** — `return`, `last`, `next`,
   `redo` and `goto` inside the try block belong to the ENCLOSING sub or loop,
   which is the sharpest difference from `eval {}`;
2. `$@` is **localized to the construct**: set to `""` around the try body and
   again around the catch body, and restored to its pre-`try` value in an
   `unwind-protect` cleanup — so a `finally` block, and everything after the
   construct, reads the OLD `$@`.  The caught value reaches the program only
   through VAR;
3. the catch body runs whenever an exception was signalled — never on a test of
   `$@`'s truth, so `die 0` and a bool-overloading object are caught;
4. the construct's VALUE is the executed block's last form, evaluated in the
   caller's context (`*wantarray*` is not rebound), and `finally`'s value is
   discarded.  No new frame is pushed, so `caller()` does not see the block;
5. `finally` is an `unwind-protect` cleanup: it runs on every exit path,
   including a `return` out of the try block.

The Perl value of a caught condition (object payload, or message text with
perl's " at … line …" tail) is `%p-caught-perl-value`, shared by `p-eval-block`
and `p-try` — the two places a program can see a caught error.

### 6.3b Where a die's `at FILE line N` comes from (normative, s473c, task #1240)

Two kinds of die, two sources, and a backend needs both.

**An EXPLICIT `die`/`warn` carries its location as a constant.**  The emitter
knows the statement's file and line, so it puts them in the call:

```lisp
(p-die :loc "prog.pl line 12" "boom")
```

The line is the STATEMENT's, not the one the word stands on (s558a, #9343):
`open(…)\n  or die "x"` names the line of the `open`, as perl does; in a
condition it is the line of the `if` / `elsif` keyword.
The `:loc` keyword is the marker (a user argument is never the keyword `:loc`),
and the value is already-formatted text.  A message ending in a newline
suppresses the tail, exactly as perl does.  In the text of a string eval or a
`do FILE` the file is not known when the text is compiled (one transpile
serves every evaluation of it), so there the value is `(p-loc-text LINE)` and
`__FILE__` is `(p-file-name)`: both read the file REGISTER below (s555aa,
#1360 #4942).

**A die raised BY THE RUNTIME has no such constant** — `Illegal division by
zero` is signalled inside the division, `Can't "last" outside a loop block`
inside the loop-control raiser, `Undefined subroutine &main::f called` inside
the call path — and perl answers it from `PL_curcop`, the *currently executing
statement*.  PCL's equivalent is two REGISTERS that the emission writes:

| form | writes | emitted at |
|---|---|---|
| `(p-line N)` | the current LINE | the head of **every** lowered statement |
| `(p-file "PATH")` | the current FILE | the head of a file's run bucket and of **every sub body** |
| `(p-file nil)` | the FILE that was current when the enclosing form was COMPILED | the head of a sub body in the text of a string eval or a `do FILE`: the sub outlives the evaluation that names it (s555aa) |
| `(p-loc "PATH" N)` | both | before a statement that runs in the COMPILE phase (s555aa, #5101) |

and one operator that scopes them:

```lisp
(p-loc-save FORM…)      ; restore the pair iff FORM… returns NORMALLY
```

**The restore is on the normal exit only, and that is the contract**: a die
must leave the registers AT THE DIE SITE, because the catcher is what reports
them; the catcher restores once it has read them.  Five constructs are
location scopes, and they are exactly the places execution can enter another
file or another statement's frame: a sub frame (`p-sub-frame` — so `my $z =
f() / 0;` reports the *caller's* line, not f's last one), `eval {}`
(`p-eval-block`), `try` (`p-try`), a string `eval` (`p-eval`), and a module
load (`p-load-module-cached`).

**The compile phase (normative, s555aa, #5101).**  A definition, a `use` line
and a phase block run before the file's run bucket, so the bucket's
`(p-file …)` has not been written when they do; each writes its own location
first.  Perl numbers them unlike a run-time statement:

| statement | the line `caller` / a die reads |
|---|---|
| `use M LIST` / `no M LIST` | the import call: the SMALLEST line of a term in LIST -- a term is a literal, variable or word; an operator, a comma, `undef`, a here-doc or a cast is none; a `{` of a block or subscript starts the count again (perl's `PL_copline` / CLINE) |
| the loading of M's file by that line | the line of the statement's LAST token (`:end-line N`, written only when the two differ) |
| `use VERSION`, `use lib LIST` | as `use M LIST` |
| a `use constant` value, a `use overload` table | the statement's own line |
| `(caller(0))[2]` in a BEGIN body: where the block was called | the block's LAST line |
| the same in UNITCHECK / CHECK / INIT / END | 0 |
| a statement inside any of them | its own line, by `(p-line N)` |

`(p-loc …)` is not restored: the next compile-phase statement writes its own
and the run bucket begins with `(p-file …)` and a `(p-line N)`.

**A statement inside a literal (normative, s557x, #9200).**  The code in a
string, a here-doc, a pattern or a replacement is compiled from a fragment of
its text; its `(p-line N)` is the line in the FILE, as everywhere else, and a
here-doc's body counts from the line after its tag (below the bodies of the
here-docs opened before it on that line).  One expression that stands on a
later line of the literal than its statement (`@{[ f() ]}`, `${\ f() }`) has
its line written in front of it (s558a, #9290): perl runs such a block at the
line of its first term.  A subscript (`$h{f()}`) and a plain `@{$r}` are at the
statement's line, and so is a literal that is the one statement of an `s///e`,
or a plain replacement.  A part of a literal whose code writes ANOTHER line
than the register holds stands in `(p-loc-save …)`, and so does the body of
such an `s///e`: what follows it in the statement is at the statement's own
line.  Code on the statement's own line is not wrapped.
Several statements in an `s///e` replacement each write their line.

    $x = "a
    @{[ map { f(); g() } 1 ]}" . h();   # f and g are called at line 2, h at line 1
    ;; (p-. (p-string-concat "a\n" (p-loc-save (p-join … (p-line 2) … (p-line 2) …))) (pl-h))

**A block in argument position (normative, s558a, #9291)** -- of `map`,
`grep`, `sort`, `do`, of a `(&@)` call's first argument when it is inlined --
that writes another line than its statement's has its body in
`(p-loc-save …)`: perl's LEAVE puts PL_curcop back, so what runs after the
block in the same statement is at the statement's line.  A block whose
statements all stand on the statement's line is not wrapped.  A backend may
put the save round the whole loop instead of round each pass.

    $x = join("", map { f();
      g() } 1, 2) . h();        # f line 1, g line 2, h line 1

**Which line a statement is at (normative, s558a, #9340).**  One that spans
lines is at the smallest line of a TERM in it, and a `{` of a block or a hash
subscript starts the count again -- the same reading as the import call's in
the table above (`Pl::Parser::_terms_line`).  A term is a literal, a variable,
a list operator, a sub's name, a `]`, an empty `()`; an operator, a named unary
operator, `my`, `return`, a method's name are none.  A code block counts as a
term at its first token (`do` / `eval`: at its brace), an anonymous sub as
none.  With no term left it is the line of the statement's `;`.

    $x = join("", map {
      f($_) } 1, 2) . h();      # both f and h are called at line 2
    f($h{a},
      g());                     # both at line 2
    f($h[0],
      g());                     # both at line 1
    return
      f();                      # at line 2

**A signature default (s558a, #9293 #9341)** that calls something runs at the
line of its own terms in the file, a block's statements in it each at theirs.
A sub whose parameters have defaults writes `(p-file …)` and its lines as any
sub does.

A string eval has no file: perl calls it `(eval N)` and numbers lines within
the eval'd text.  `p-eval` sets the file register to that on the way in and the
emitted text's own `(p-line …)` forms supply the line.  The line register
starts at 0, "not recorded" (s543a): an error raised before the eval's first
statement runs -- a transpile refusal or drop, which becomes `$@` -- must not
read the CALLER's line under the eval's name; it reads `(eval N) line 1`, the
guess for an eval PCL could not compile (perl: the line of the syntax error).

**A backend implementing this IR needs a per-statement line write, a
per-file/per-sub-body file write, and a save/restore at those five scopes.**
The registers are diagnostic state, never a value; besides a runtime die, the
one reader is a call FRAME, which records them at the call for `caller` (§7.3c,
s539d).

**A `# line N "FILE"` directive moves every location after it (s539d, task
#233 item 4):** the line and file PPI computes under perlsyn's rule
(`Pl::Environment::src_location`) are the ones `__LINE__`, `__FILE__`, an
explicit die's `:loc` and the `(p-line N)` constants carry, and a statement
whose file differs from the unit's (or that returns to it) is preceded by its
own `(p-file …)`.  Constants only: no run-time cost.

    # line 100 "foo.pl"
    die "x";             # x at foo.pl line 100.
The store must be cheap — PCL's is a write to a global (not a dynamically
bound variable) and the file is an interned index rather than a string, both
for measured reasons recorded in `cl/pcl-runtime.lisp`'s register header.
**The registers are always written** (normative, s543a, the USER's ruling of
s543): `line-track` is part of the general form, so the default build and
`PCL_OPT=none` emit both forms.  `PCL_OPT=-line-track` is an A/B switch that
measures their cost, nothing more: with it, no location is recorded, a caught
runtime die reports the placeholder `at (eval 0) line 0.` and a frame answers
file `-` line 0 (§7.3c) — what every PCL before s543a said by default.  File
id 0 is RESERVED for `-`: a register that was never written names no file
(before s543a the first path interned took id 0, so a `caller` in a BEGIN
block named whichever module had loaded first).

A pass that matches a block body's shape must see through the location forms
heading it: `sort { $a <=> $b }` lowers its comparator body to
`(p-scalar-ctx (p-line N) (p-<=> $a $b))`, and the classic-sort pass
(`Pl/ClassicSort.pm`) drops the store with the block it replaces.

    perl -e 'my @a = (2, 1); my @s = sort { $a <=> $b } @a'
    ;; default build: (p-array-= @s (%p-sort-classic :num-asc @a)) -- no (p-line) per comparison

### 6.3c `$SIG{__DIE__}` runs INSIDE the die (normative, s497b, task #1554)

Every perl-level die — `die LIST`, and every run-time fatal the runtime raises
(`Illegal division by zero`, `Can't call method … on an undefined value`, the
strict-refs fatals) — calls the `$SIG{__DIE__}` handler at the RAISE site,
before anything unwinds, for a die inside `eval {}` too.  `$_[0]` is the value
the die will carry: the message WITH its ` at FILE line N.` tail (the same
text `$@` receives), or the reference itself for `die $ref`.  A handler that
returns lets the die proceed unchanged; a handler that dies REPLACES the
exception; a die inside the handler does not re-enter it.  A code ref or a sub
NAME is called; `DEFAULT`, `IGNORE`, `""` and undef mean no handler.

    $SIG{__DIE__} = sub { print "H: $_[0]" };
    eval { my $u; $u->m };   # prints "H: Can't call method "m" on an undefined value at … line N."
                             # then $@ holds the same text

The two raise sites are `%p-die-error` (every string die) and `p-die`'s object
branch; a host condition that is not a perl die (an internal error) does not
call it.  Nothing on the non-die path pays.

### 6.3d A stack that runs out DIES in one line, exit 1, untrappable (normative, s551d, task #2556)

perl has no recursion limit; a runaway recursion ends when memory does --
`Out of memory!`, exit status 1 after the END phase, and neither `eval {}` nor
`$SIG{__DIE__}` sees it.  A host whose stacks are fixed (PCL: SBCL's 1 MB
binding stack, docs/not-supported.md ns-deep-recursion) dies in the SAME PLACE
and the same way: the program ends with status 1 through the END phase (the END
blocks read `$?` = 1, every handle is flushed), `eval {}` and a string eval do
not trap it, `$SIG{__DIE__}` is not called, and STDERR carries ONE line naming
the stack and perl's FILE and line of the statement that was running (the
location registers, 6.3b; `(eval 0) line 0` without them) -- never the host's
condition report or a backtrace:

    sub down { my $n = shift; $n ? 1 + down($n - 1) : 0 }
    END { print "END $?\n" }
    my $r = eval { down(100000) };   # STDERR: PCL: recursion too deep (the binding stack is exhausted) at prog.pl line 1.
                                     # STDOUT: END 1        exit status 1

The text deliberately does not say "Out of memory" (perl's `t/op/recurse.t`
SKIPS a deep-recursion row on that text).  SBCL's C runtime prints one note of
its own first (`INFO: Binding stack guard page unprotected`, from its signal
handler, before any Lisp runs); a host may keep such a note when removing it
would cost something else (here: holding back the C runtime's live GC lines).
The mechanism (cl/pcl-runtime.lisp, beside `%p-uncaught-die-hook`): SBCL's
three stack-exhaustion entries are encapsulated to arm the uncaught-die hook
and to silence their own caution line; the hook reports a stack-exhaustion
condition and exits.  Nothing on the non-exhaustion path pays.

### 6.4 goto

Four source forms, four fates:

- `goto &sub` (tail call) — supported; re-dispatches with the current `@_`.
- `goto EXPR` **where EXPR evaluates to a code ref** (`goto \&NAME`,
  `goto $coderef`, `goto $h->{cb}`) — Perl treats this as the *same* tail
  call, and so does PCL: it lowers to `(p-goto-computed EXPR)`, a macro over
  `(p-goto-sub (%p-goto-target EXPR))`, so the frame-replacement semantics
  (caller package/`@_` handling) are the ones §6.4's `goto &sub` describes.
  Before s328 this lowered to a runtime no-op that returned undef silently.
- `goto LABEL` to a **standalone label** in the same statement list —
  fully lowered (backward and forward; details below).
- `goto LABEL` to a label PPI glues onto the statement it marks — a **loop**
  (`LBL: while (…) {…}`) or a **bare block** (`LBL: { … }`), the only two
  shapes that swallow their label (s316) — same lowering, with the tagbody
  opening *at* that statement so the jump re-runs it from the top, as in
  Perl.  A FORWARD goto to it (from a statement before the loop) takes the
  forward regime below like a standalone label, the loop statement opening
  the segment after the catch (#2013, s550f; before, a bare `(go)`).  In value position the run is bracketed in `(setf RET (progn …))`
  and RET read after the tagbody (the §6.2 bare-block tail regime), since a
  `tagbody` yields nil.  The label's own loop-control `block`/`catch` tags
  are a separate namespace — `last LBL` inside is unaffected.
- **goto into a nested block** (#1747, s517a) — a `goto LABEL` whose label
  sits BELOW the lowest block holding both, inside an `if`/`elsif`/`else`/
  `unless` branch or a bare block (perl finds it dynamically).  At that common
  list the compiler binds a fresh entry flag F and the label's catch tag T:
  forward gotos end the prefix through `(setf F (catch T PREFIX… nil))`;
  gotos inside the label's statement or after it re-run that statement under
  `(p-goto-region (F T) S_k REST…)`, which on `(throw T 1)` sets F and runs
  the body again.  With F set, each `if` chain on the path takes the branch
  holding the label (`(p-if F 1 TEST)`, earlier tests `(p-if F nil TEST)`),
  each earlier sibling on the path is skipped (`(p-if F nil (progn …))`),
  and F is cleared at the label statement.  Lexicals of the common list keep
  their values.  Example: `{ goto HERE; if (undef) { HERE: { print "x" } } }`
  prints `x`.  **What dies instead, at the goto, at run time:** a label only inside
  a SUB body -- perl's `Can't find label L`; a target in a `foreach` body — perl's own `Can't "goto" into the middle of a foreach
  loop`; a target in a `while`/`until`/C-style `for` body, a `do`/`eval`/
  `map` block, or reached past a declaration (`my`/`local`, the goto's own
  statement included) — `PCL: unsupported goto into …` (`not-supported.md`
  §goto into a nested block).  Never a CL compile error.
- **Computed** `goto EXPR` where EXPR is a **label name string** — a CL
  tagbody tag is not a first-class value, so this cannot be expressed.
  `%p-goto-target` ANNOUNCES the operand on stderr and execution falls
  through past the goto (announced-not-silent; a die measurably aborts
  whole files — the rule-12 boundary ruling, `fable-answers-s328.md` §1);
  documented divergence in `docs/not-supported.md`.

Context: every goto tail call restores `*wantarray*` to the goto-ing sub's
`*pcl-caller-wantarray*` around the apply (s329) — the target inherits the
ORIGINAL caller's context, exactly as `p-return` restores context for its
argument.  The frame replacement is throw-based, so a goto CHAIN still
nests dynamic bindings: bounded at ~10^5 in practice where perl is
constant-depth (`not-supported.md` §goto depth note).

**Not a gap: `goto` INTO a construct.**  Jumping to a label that sits
*inside* a loop/block body from outside it ("Use of `goto` to jump into a
construct") has been deprecated since perl 5.12 and is a **fatal error as
of perl 5.44**.  PCL does not implement it and must not grow support for
it.  This is a different shape from the labeled-loop case above, where the
label marks the *statement*: perl's own `lib/sigtrap.pm` still uses that
one in blead (`Arg_loop:` + `goto Arg_loop;`), which is what motivated the
s316 lowering.

**The lowering has two regimes, chosen by the label's position relative to
the goto.**  Both start from the same label lowering: a goto-target label
statement (`again:`) turns the *remainder of its enclosing statement list*
into `(tagbody :again <remainder>)`.

**Backward goto — a lexical jump.**  A `goto again` textually *after* the
label sits inside that tagbody and lowers to the lexical `(go :again)`:
the loop-retry idiom is a plain local branch.  A `my` jumped back over
re-binds fresh (its `let` sits inside the tagbody), matching Perl.
*Porter mapping:* any local jump/loop construct — a `while(true)` +
`continue`, a real label if the target has one.

**Forward goto — a dynamic escape (s295, #63).**  A `goto fwd` textually
*before* the label cannot be a lexical jump (the jump target does not
exist yet at that point in the form), and Perl also allows the goto to
fire from *inside a lambda run during the prefix* — e.g. out of a `map`
block — unwinding whatever frames are between.  So the prefix statements
(everything before the label) are wrapped in a **catch** whose tag names
the label, and the goto lowers to a **throw** to that tag:

```lisp
;; goto fwd; print 1; fwd: print 2;
(catch :pcl-goto-fwd
  (throw :pcl-goto-fwd nil)      ; the goto site — may be nested arbitrarily
  (p-print 1))                   ; skipped statements
(tagbody :fwd (p-print 2))       ; the label and everything after it
```

Semantics of the pair: the throw **unwinds all frames up to the enclosing
catch** (including any lambda/sub invocations entered during the prefix)
and control falls out of the catch's end, straight into the tagbody — i.e.
to the label.  The tag is the keyword `:pcl-goto-<label>`, one per label
name.  *Porter mapping:* any exception/non-local-unwind mechanism — wrap
the prefix in `try { … } catch (GotoFwd) {}` and compile the goto as
`raise GotoFwd`; the fall-through after the handler IS the label.  The
throw's value is irrelevant (always `nil`): the wrap is only applied in
statement position, so nothing consumes the catch's value.

Composition rules (what a port must reproduce):

- **Multiple labels**: the wrap applies to the first standalone label of
  the list and the lowering recurses on `[label..end]` — a second forward
  label produces its own catch *inside the first label's tagbody*, so
  sequential forward gotos nest naturally.
- **Backward gotos are unaffected** by the catch machinery: only gotos
  lowered *inside a wrapped prefix* consult the label→tag map and become
  throws; a goto inside the tagbody remainder stays a lexical `(go)`.
- **Scope guard and the decl-hoist**: a declaration in the prefix would have
  its `let` cut short by the catch (which closes before the label), so the
  prefix's `my` declarations are HOISTED: ONE `p-let` binding every declared
  name to a fresh container opens around the catch and the label point, and
  each declaration lowers in place as its assignment only (#126; every `my`
  shape since #2013 — a scalar, a name list `my ($a, @r) = …`, a container
  `my @l = (1, 2)` / `my %h;`).  A declaration the goto jumps over leaves its
  names fresh (undef / empty), perl's behaviour; the let is opened at each
  entry of the statement list, so a hoisted name is fresh per entry (a loop
  body) as `my` is.  NOT hoisted, and then the wrap declines at that level:
  a `local`, `our`, `state`, a promoted file lexical, a statement modifier on
  the declaration, an initializer that reads one of its own names or holds a
  declarator, a name an EARLIER statement of the list reads (that read is the
  OUTER variable).
  The wraps also decline when a label between a forward goto and its target
  is reached by a goto from AFTER it (`goto M; B: ... M: ... goto B`): the
  forward catch would cut B's tagbody.  And no wrap reaches a label of
  ANOTHER package section (each section is its own top-level form): the
  section loop registers the other sections' labels as not open while a
  section is lowered, and a list registers its labels BEFORE the #1747
  nested-block hooks, whose prefix list does not hold them (s550f).
- **Decided once (#2013, s550f)**: every goto site is lowered by ONE rule in
  ExprToCL, from two facts the statement lowering publishes: a catch tag
  registered for the label (`_catch_labels`) → `(throw TAG nil)`; else the
  label still AHEAD of the goto — registered by the statement list that holds
  it until the label's own tagbody opens (`_goto_fwd`) → the announced
  fall-through `(p-goto-unlowered "LABEL")`: it names itself on stderr and
  execution continues past the goto (rule 12's effect-only boundary, as the
  computed-label goto; `not-supported.md` ns-goto-forward-unlowered); else
  → the lexical `(go :LABEL)`, which is then inside the label's tagbody.  A
  forward goto is never a `(go)`: before, a level that declined the wrap
  left its gotos as a bare `(go)` beside the catch / throw of the gotos a
  deeper level wrapped (SBCL "attempt to GO to nonexistent tag" when the
  first was taken), and a goto no level wrapped refused the WHOLE file
  ("Parser2 TODO: forward goto to a standalone label").  Example: `sub f {
  if ($_[0]) { goto OUT } local $h = 1; OUT: return 1 }` — the goto
  announces itself and falls through.
- A label in **value position**: the tagbody yields `nil`, so the remainder
  is bracketed in `(setf RET (progn …))` and RET read after it.

Perl's own restrictions (may not jump *into* a construct, nor into a
different sub) are assumed, not checked — PCL compiles valid Perl (§design
rule 9).

### 6.5 A non-escaping lexical handle is closed when its block exits (normative, s494h, task #2006 (b))

`(p-scope-close (H …) BODY…)` evaluates BODY and, however control leaves it —
falling off the end, `return`, `next`/`last`/`redo`, a `die` unwinding
through it — calls `(%p-scope-close H)` for each H.  It is `unwind-protect`,
so its value is BODY's (a sub's implicit return included) and a `return`
expression is computed BEFORE the close, which is perl's order.
`%p-scope-close` closes H only when H is a box holding an OPEN stream or
socket, through the implicit close of §7.5a (a pipe's child is still waited
for); it leaves `$?` AND `$!` as they were — an implicit close is invisible
(perl, probed: an implicit pipe close does not publish the child's status).
A never-opened or already-closed handle costs nothing.

The compiler emits it (Kind-A `fh-scope-close`, which `PCL_OPT=none` KEEPS —
it is semantics, not an optimisation) only for a `my $fh` whose every
declaration in the region is `open(my $fh, …)` and whose every use is the
handle slot of a core I/O builtin, a truth / `defined` test, or the whole
statement `undef $fh;` / `$fh = undef;` (which drops the only reference, so
the close is emitted AHEAD of that statement).  Anything else — returned,
assigned, referenced, passed to any other callee (a method call on it
included), `select`ed, interpolated, named in a nested sub, a string eval or
`goto &sub` in the region — is an ESCAPE and keeps the handle open until exit
(`docs/not-supported.md`).  A file-level handle is never wrapped.  The wrap
sits directly inside the `p-let` that binds H; a handle declared in an
`if`/`unless`/`while`/`until` CONDITION is closed at the exit of the
ENCLOSING block (perl's answer, probed), through a hidden cell the enclosing
block binds and the construct's own `let` stores into:

```lisp
;; { open(my $o, ">", $f) or die; print $o "x"; }
(p-let (($o :box (make-p-box nil)))
  (p-scope-close ($o)
    (p-or (p-open $o ">" $f) (p-die))
    (p-print :fh $o "x")))
```

### 6.5b An ESCAPING handle: closed at a trigger or at exit, once nothing reaches it (normative, s540c, task #2006 PART 2)

A handle that escapes its block (returned, passed to a callee, stored, captured)
is not closed by §6.5.  Every descriptor stream an opener installs (`open`,
`sysopen`, a `&` dup, both ends of `pipe`, a binmode rebuild — the one
registration is `%p-install-fh`) carries a finalizer; when the garbage
collector finds the stream unreachable, the finalizer only RECORDS it (its
descriptor, an OUTPUT-ONLY stream's buffer, the opening process).  The record
is acted on in the program's thread, never on SBCL's finalizer thread:

* a `PerlIO_flush(NULL)` site (before `fork`, `system`, `exec`, backticks, a
  pipe open) writes every recorded buffer, so the bytes reach the file before
  a child starts and are written once (a fork child inherits the records, not
  the duty);
* a `flock` lock request is tried with `LOCK_NB` first; on EWOULDBLOCK, when
  this process has locked the same file (device and inode) before or
  finalizers are queued, a full collection runs and the recorded descriptors
  OF THAT FILE are closed — which releases a lock held through them — and the
  program's own call follows (blocking or not, as written).  A file only
  another process locks costs one `fstat`, never a collection;
* an opener (`open`, `sysopen`, a dup, `pipe`, `opendir`, `socket`,
  `socketpair` (s552 review of #6522), `accept`) failing with EMFILE or ENFILE
  collects, closes every recorded descriptor and retries once (a failed
  `socketpair` attempt first closes the sockets it made: its emulation's
  listener and a half-made pair);
* the exit hook, after the `END` blocks, writes and closes every record.

**Why not close at the collection.**  SBCL keeps no dead variable alive, so a
lexical still IN SCOPE but never used again — a lock guard, `my $guard =
lock_it(); work();` — is as unreachable as a dropped handle; closing at the
collection released such a guard's lock at a random moment (Path-Tiny
`locking.t`, s541).  Closing only at the triggers keeps that divergence where
perl itself would block on its own lock or fail for want of a descriptor.

The trigger's collection runs with SBCL's finalizer thread STOPPED (its own
conservatively scanned stack held a dropped stream alive), with the three
runtime tables that hold a read stream (`$.`'s last-read handle, the line
counters, the end-of-file marks) weakened for its length — so after a trigger
`$.` of a dropped last-read handle reads undef, as in perl.  Nothing here
touches perl state (`$!`, `$?`) or runs perl code; a failed write-out or close
is one `PCL:` line on stderr.  Never registered: the standard handles, an
fdopen (`<&=N`, `>&=FH`: another opener's descriptor), a fork-pipe's parent end
(its child is reaped by `close`), a socket object, an in-memory handle.  An
explicit `close` cancels the finalizer, so nothing is closed twice.  SBCL's own
`open` finalizer — which closed a collected stream at once and WITHOUT
writing its buffer — is cancelled.

**A socket and a glob handle** (s551c, #6522 #6521).  A SOCKET's stream (made
at its first read or write; unbuffered, so nothing waits in it) closes its
descriptor when collected (`:auto-close`: making it cancels the socket
object's own finalizer), and the stream cache is weak in the socket, so a
socket dropped unclosed gives its descriptor back at a trigger like a file
handle.  A GLOB handle made by `Symbol::gensym` (IO::File, IO::Handle,
IO::Socket objects) files its IO under the glob's private name (the detach
of "A stash element operation asks its ONE key"); the trigger's collection
releases the private names of globs it found dead and, when it released one,
collects once more — after the finalizer table's rehash, which until then
holds every finalizable object the first collection moved — so their IO is
closed by the same trigger.  The line counters and end-of-file marks drop a
CLOSED stream (every new entry prunes them once the table doubled; a
socket's explicit close at once), so only an open dropped stream waits for
a trigger there.

**When a dropped write handle's bytes reach the file** — the first of: a
trigger; the next `PerlIO_flush(NULL)` site (which flushes every open handle,
dropped or not); exit, after the `END` blocks.  Never at the drop, which is
perl's moment: a read of the file right after the drop, or an `END` block,
sees it short.  No byte of an output-only handle is lost; a READ-WRITE
handle's unflushed writes are (task #5003).  A `fork` copies a dropped handle
whose descriptor is not closed yet into the child, with any `flock` it holds
(task #5004).

```perl
sub fh { open my $fh, "<", $f or die; flock($fh, LOCK_SH) or die; return $fh }
sub slurp { my $fh = fh(); local $/; return scalar <$fh> }
slurp();
open my $o, ">>", $f or die;
flock($o, LOCK_EX);        # perl: the slurp handle is gone; PCL: closed here
```

**`undef $x;` / `undef($x);` / `$x = undef;` FLUSH an escaped handle the
variable held (normative, s543b / #4794).**  On a lexical scalar the §6.5
licence does not cover (at file level too), the whole statement is preceded by
`(p-flush-dropped-handle $x)`: when the variable's OLD value is an open output
descriptor stream above fd 2, its buffer is written now -- the program has said
it is done with the handle.  Never a close (PCL cannot know the variable held
the LAST reference; a flush is invisible to any other holder), so the
descriptor, a `flock` held through it and a pipe's child stay as §6.5b says;
`$!` is untouched; a non-handle value costs one type test.  The statement
composes with the location forms: the flush follows the statement's
`(p-line N)`.  "A lexical scalar" is the BINDER's answer at the statement
(s543g, #5128): a `my` / `state` declared in the unit, or one a sub or closure
CAPTURES from an enclosing scope (`my $g = mk(); sub drop { undef $g }`), a
signature parameter, and -- inside a string eval -- the eval SITE's lexical
(s543k, #5255: the binder's kind `outer`, the thunk parameter bound to the
caller's own container; `my $g = mk(); print $g "x"; eval q{ undef $g; };
print -s $f` prints 1, was 0).  A PACKAGE variable is flushed too (s543j,
#5254): an `our` alias, a qualified `$Foo::fh`, a `use vars` or `local`ized
global, through its STORAGE form (the one `local` saves; a foreign runtime
global's resolver form is no variable and is not flushed).  Not flushed: the
core's special variables (the global partition's exception set -- `$@` `$_`
`$/` `$!` `$0`, the sort pair: no user's handle holder; their emission is
unchanged) and, in a string eval, an unqualified free name that is no site
lexical (a package variable named in eval text: #5254's eval half, not
taken).  The binding-kind set is closed: an unknown kind dies naming it.  A
localized global dropped by the SCOPE's exit is no statement and is not
covered.  Example: `undef $Foo::fh;` emits `(p-flush-dropped-handle
Foo::$fh) (p-undef Foo::$fh)`.  WHAT is flushed (s543g, #5160 #4794): the
dropped value as
stored, never FETCHed -- a descriptor stream; a GLOB handle's stream, read
from the handle table (no method runs: a tied handle's placeholder is no
descriptor stream); the stream an fdopen alias forwards to; and when the
value is a HASH or an ARRAY (the referent of a dropped reference: an object
holding its handle), each of its first 64 DIRECT elements as one of those --
never deeper, never through a tie.  `delete $h{K};` / `delete $r->{K};` as a
whole void statement is the same flush on the delete's own value,
`(p-flush-dropped-value (p-delete %h "K"))`, read once -- in eval text also
as the text's LAST statement (lowered `inherit`, the eval site's context
being a run-time fact; the wrap returns the value it flushed: s543k, #5255).
**A container cleared or shrunk is a drop too (normative, s543m, #5354)**:
`%h = ();` / `@a = ();` / `undef %h;` / `undef @a;` flush the OLD contents
before the store, `(p-flush-dropped-handle %h)` (the same one-level, 64-element
walk), and a void `pop @a;` / `shift;` / `splice(@a, ...);` takes the wrap on
its own value (`Pl::Stmt::drop_value_shape`; a void splice is lowered in list
context so its value is every removed element).  **A container cleared
THROUGH A REFERENCE (normative, s548b, #5407)**: `%$r = ();` / `@$r = ();` /
`undef %$r;` / `undef @$r;` and the block spellings `%{$r} = ();` / `@{
$self->{l} } = ();` / `@{ $h{l} } = ();` drop the REFERENT's contents.  The
flush reads the reference and never dereferences it (nothing vivified, no
strict-refs death, no FETCH, no `%{}` overload): a SCALAR holding the
reference is `(p-flush-dropped-handle $r)` (the holder question of `undef
$x;`, `Parser2::_fh_drop_flush_var`), and ONE element holding it -- an
element of a plain variable with an atom key (`Pl::Stmt::one_level_elem`) --
is `(p-flush-dropped-slot (p-gethash-deref $self "l"))`, which expands to
`%p-flush-dropped-elem` (the slot as stored, a tied container not looked
into).  The statement itself is lowered as before, so the element's key is
read twice and only a literal or a variable is taken.  Any other operand -- a
call (`%{ f() } = ();`: still called once), a deeper chain, a glob -- and
the expression or modifier spellings (`my $c = (%$h = ());`, `%$h = () if
C;`, #5412) flush nothing.  Example: `sub close { my $s = shift; %$s = () }`
writes the logger's buffered bytes out.  **An element overwritten
with `undef` and a TAIL drop (normative, s543m, #5405)**: `$h{K} = undef;` /
`$r->{K} = undef;` / `$a[I] = undef;` (a statement or a sub's tail) is
`(p-flush-dropped-store (setf (p-gethash %h K) (p-undef)))` -- the key
evaluated once, the OLD slot peeked (no FETCH, a tied container skipped,
nothing vivified) and flushed before the store; a sub's / block's TAIL
`delete` / `pop` / `shift` (its value goes to the caller) takes
`(p-flush-dropped-value FORM :tail)`, flushed only when the caller's context
is VOID -- `my $fh = $o->take_fh` keeps the handle, `$o->drop;` drops it.
Example: `sub close_it { $_[0]{fh} = undef }` writes the logger's buffered
bytes out.  **Which holder (normative, s543m, the review's F1)**: the
element store asks the holder question the clear asks
(`Parser2::_drop_holder_cl_p`: a plain variable that is no core special of
the partition's exception set -- `%ENV` `%SIG` `%INC` `@ARGV` `@_` keep
their emission), whatever store operator the lowering chose: an `our`
aggregate, a file-level `my` a named sub uses (a promoted cell) and a
qualified global take `p-setf` and are flushed like a let-bound one; a
`-deref` store's container is the scalar holding the reference (`$_->{fh} =
undef;` is flushed).  An `if` / `unless` modifier wraps the flushing form of
the element store and of the void `delete` / `pop` / `shift` / `splice`
(`(p-if C (p-flush-dropped-store ...))`): the flush runs exactly when the
statement does.  The variable shapes (`undef $x;` `$x = undef;` `%h = ();`
`undef %h;`) take their flush as a separate form BEFORE the statement and are
not flushed under a modifier (#5412).  Example: `our %g;
... $g{fh} = undef if $done;` writes the handle's bytes when `$done` is true.
Every drop flush is a FLUSH, never a close: a handle another holder still
has (`my $dup = $x[0]; shift @x;`) is written EARLY when one holder drops it
(perl keeps the bytes buffered while a reference lives) -- never lost, never
reordered within the handle.  The inline gate costs
one `typep` of five types at an `undef` statement; a 10-key object 0.1 µs, a
10,000-key one is bounded by the 64.
Example: `my $fh = mk(); print $fh "hello"; undef $fh; print -s $f` prints 5
(was 0) -- `(p-flush-dropped-handle $fh) (p-undef $fh)`.

## 7. Packages, variables, and OO

### 7.1 Namespaces and case

Each Perl package is a host namespace. Because CL uppercases unquoted
symbols, PCL uses the reader's `:invert` convention: single-segment
package names are stored upcased, and the original spelling is registered
via `(p-register-pkg-name :Animal "Animal")` — string-level lookups
(method dispatch, `ref`) go through that registry. Multi-segment names
(`File::Basename`) keep their exact spelling as `|File::Basename|`.
A qualified Perl variable `$Foo::x` is the symbol `$x` in namespace `FOO`.
**A namespace the registry does not know reads back by the exact inverse of
the case rule (normative, s548a / #4941's second face, #3671):** a
single-segment package only ever NAMED by a qualified sub or variable (`sub
K::m {…}` with no `package K;` anywhere) is `K` to `caller`, `ref`, a stash
walk and a sub's home, never `k`; no Perl package name answers in the
host's case.

**One spelling per name, at every site (normative, s543y, task #5514):** a
name carrying a non-ASCII character is emitted pipe-quoted (`|$é|`) -- bare,
the reader would NFKC-fold and case-invert it into ANOTHER symbol -- and every
token that names a variable is `Pl::CLForm::cl_sym`'s spelling: its binding,
each read, and each WRITE form alike (the raw-slot `p-incf-raw` / `p-decf-raw` /
`OP=-raw` / `setf` / `%pcl-str-append`, a promoted cell's `p-defcell`, a decl
tail, a self-referencing declaration's copy).  An ASCII name stays bare.
Example: `use utf8; my $é = 5; $é += 2` is `(p-let ((|$é| :scalar 5)) (p-incf-raw |$é| 2 :numeric) …)`.

**Two "current packages", and a translator must not confuse them
(normative, s442d):** the host's own reader package (`*package*` in CL) is
set by the emitted `(in-package …)` forms *as the file is read*, so once
loading is past a file's last one it is `MAIN` for the rest of the run —
it says nothing about which Perl package a running form was written in.
The Perl-level current package is `*pcl-current-package*`: codegen sets it
at every `package` statement, `p-sub` rebinds it per call to the sub's home
package, `p-require`/`p-use`/`p-eval` rebind it around a load, and
`p-eval-thunk` binds it (with `*package*`) to a string eval's `package X;`
region. **Every "unqualified name → current package" rule that runs at
RUN time reads that one** — notably the symbolic sub-name resolver
(`&$name(…)`, `$name->(…)`, `&{"name"}(…)`, `\&$name`, `goto &$name`,
`sort $name LIST`, `defined`/`exists &{…}`, all through
`%p-resolve-sub-symbol`), which is perlmod's "if the string is unqualified
it is looked up in the current package". Reading `*package*` there resolved
`package NA; sub p { my $s = "nafun"; &$s(3) }` in `main` (task #503). The
*compile-time* symbolic paths (a name the emitter itself qualifies) are
unaffected, and a string containing `::` always names its own package.
An **anonymous** sub has no name to read a home package off, so its wrapper
carries the package in force at the `sub {` as a compile-time constant —
`(let ((@_ …) (*pcl-current-package* "X") …) …)`, the same binding `p-sub`
makes and not a second mechanism (task #515). A closure built in `X` and
invoked from `main` therefore resolves in `X`, and one built in `main` and
invoked from inside `X` resolves in `main` — perl's rule is the *defining*
package in both directions, so inheriting the caller's binding was wrong
both ways. The same package also NAMES the function (task #3492): every
`sub {…}` lambda is wrapped `(p-anon-sub "X" (lambda …))`, a macro that
makes it an `sb-int:named-lambda` named `"X::__ANON__"` — so the function
carries perl's CvSTASH at no run-time cost (a closure shares its code
object's name), and `builtin::sub_stash` / B's `GV->STASH->NAME` answer `X`.
Example: `package Foo; my $f = sub { 1 };` → `(p-anon-sub "Foo" (lambda (&rest %_args) …))`. A `package Y;` statement inside the body still switches for the
rest of that body (it emits its own binding). A `map`/`grep`/`sort` **block**
is not a sub in perl and gets no such wrapper: it keeps resolving in the
package current where it runs.

**The rule is now without exception (s446l, task #525).** `%p-symref-symbol`
— the name resolver behind the symbolic **variable** refs `${"n"}`, `@{"n"}`,
`%{"n"}` and their assignment forms — used to read `*package*`, so an
unqualified symbolic variable name resolved in `main` rather than the current
package, in a named sub as much as in an anonymous one, while the typeglob
paths (`*{"n"}`, `p-dynamic-typeglob`) and the sub resolver already read
`*pcl-current-package*`: `*{"n"}` and `${"n"}` disagreed about which stash `n`
was in. It reads `*pcl-current-package*` too now, so every run-time
"unqualified name → current package" resolution in the IR asks one question of
one variable. A **leading `::`** on a symbolic name is perl's ROOT stash —
`${"::v"}` IS `$main::v` — and resolves in `main` whatever the current package
is.

**And a FOREIGN-qualified name never reaches the magic (s451w, task #685).**
The host namespaces PCL makes for Perl packages `:use` the runtime package, so
every sigil-named symbol the runtime exports — the punctuation/caret/magic set
(`|$!|`, `|%!|`, `|$<|`, `|@+|`, …) plus the word-named specials `%SIG`,
`%ENV`, `@INC`, `%INC`, `@ARGV`, `$_` — is *inherited* into each of them, and
inheritance is exactly what makes the UNQUALIFIED spelling right (perl forces
an unqualified special into `main`). It is wrong for an explicitly qualified
one: `%{"foo::!"}` is a distinct, empty hash in perl, and PCL answered main's
errno table (`t/op/leaky-magic.t` rows 4, 48, 67–70), while the array/hash
writers *replaced* the inherited binding, so `%{"foo::ENV"}` destroyed the
process environment. So: **a name explicitly qualified into a package other
than `main` treats an inherited answer as NOT FOUND**, and the create path
shadows before interning, so a write lands in the named package. Twelve
specials probed vs perl: every `foo::`-qualified spelling is separate, every
`main::`-qualified one shared. A translator whose host has no
namespace-inheritance has nothing to do here; one that does must reproduce the
asymmetry, not the inheritance.

Residual gaps in the same area, filed and not fixed: `local ${"n"} = …` does
not localise the cell an unqualified symbolic read then sees (task #574); the
LITERAL spelling `%foo::SIG` reaches the inherited symbol through the host
READER rather than through this resolver, so it still leaks (task #700); and
`%{"main::ENV"}` / `%{"ENV"}` overwrite the `%ENV` marker binding with a plain
empty hash (task #701).

### 7.1a A WEAK KEYWORD is displaced by a sub the package HAS at compile time (normative, s492c, task #1870/#1992)

Perl's builtins split in two.  A **strong** keyword (`if`, `my`, `print`, …)
can never be displaced.  A **weak** one — the set `prototype("CORE::NAME")`
answers a string for: `time`, `sleep`, `stat`, `readpipe`, `require`, `glob`,
`getppid`, … — is displaced by a sub of that name *in the calling package*,
and the decision is made **at compile time, by how the sub got there**:

| spelling | displaces the builtin? |
|---|---|
| `use subs "time"; sub time {…}` | **yes** — the pragma is the declaration |
| `use Time::HiRes qw(time);` | **yes** — an import installs a CV from ANOTHER package |
| `BEGIN { *CORE::GLOBAL::time = sub {…} }` | **yes**, for every package |
| `BEGIN { *Other::time = sub {…} }` | **yes**, in `Other` only |
| `sub time {…}` alone | **no** — a sub merely DEFINED in its own package does not |
| `*time = sub {…}` at RUN time | **no** — it is not there when the call is compiled |
| `use M;` (no list) | the names in M's `@EXPORT` (s513b, #2873) |
| `use M qw(:tag)` | the names in M's `%EXPORT_TAGS{tag}` (s513b) |
| `no M …` where M defines `unimport` | ENDS the override at the `no` (s513b; e.g. `no autodie`) |

The `@EXPORT` / `%EXPORT_TAGS` lists are read as LITERAL lists at
transpile time (`Parser::module_import_sets`).  A tag member that is one of
the module's own literal arrays (`all => [ @EXPORT, @EXPORT_OK ]`, `\@ARRAY`,
`@{$EXPORT_TAGS{T}}`) resolves to that array's names, recursively and bounded;
a tag set inside a `BEGIN` block counts; a leading `&` sigil is stripped from
every name (s515a, #3184).  A literal `use M LIST` that is the whole body of
`BEGIN { eval q{...} }` (q{} q() '...' "...") IS an import at the BEGIN's package
and site -- the eval only guards a missing module (s515a).  A list computed at
run time, and any other eval body, is not seen (#3200).  A call to a displaced builtin is a USER sub call and binds its
context like one (`my $r = kill(0, $pid)` under `use autodie` is scalar).
`use autodie` is this mechanism plus `lib/autodie.pm`: from the `use` to the
end of the FILE (or a `no autodie`) — not lexical, see `docs/not-supported.md`
"autodie".

The rule behind rows 2 and 5 is one rule: the CV must come from a *different*
package (perl's `IMPORTED_CV`).  That is why `package P; BEGIN { *P::getppid
= … }` keeps the builtin while the same glob assignment from `main` does not.

For a translator: this is a **compile-time name-resolution fact**, not a
runtime dispatch — the call site emits either the builtin op or a call to the
overriding package's sub, and a `CORE::GLOBAL` override is emitted QUALIFIED
because its sub lives in that package, not in the caller's.  `CORE::NAME`
always reaches the builtin whatever is in scope.

### 7.2 Package variables and `local`

Package vars are globally-registered boxes. **How** the box is registered
depends on the partition (§2b.1): an ordinary variable lives in a global
value cell reached through a symbol macro (`p-defcell`); the exception set
keeps `defvar`. Name-based access — `symbol-value`, `boundp`,
`makunbound`, the glob and symbolic-ref helpers — reaches the same storage
either way, so nothing in the runtime has to know which side a name is on.

**A cell takes no host thread-local slot** (normative, s552e, task #6704).
The macros that ensure a cell's storage (`p-defcell`'s define-once guard, the
`p-scalar-=` / `p-array-=` / `p-hash-=` / `p-list-=` / `p-setf` / `p-push` /
`p-splice` / `p-local-cell` first-store guards) ask ONE question,
`%p-cell-bound-p`: for a name that is not special it reads the GLOBAL value
(`symbol-global-value` against the unbound marker), for a special it keeps
`boundp`.  The reason is the host's: SBCL gives a symbol one thread-local
slot, for good, when compiled code BINDS it or tests `boundp` of it as a
constant -- the slot is taken when the code LOADS, whether or not the test
runs -- and its table is fixed (`--tls-limit`, 8,192 in PCL's runners; SBCL's
default 4,096); a full table halts the image.  A cell is never dynamically
bound, so its global value IS its value: the answer is the same, and only
really-bound names (the runtime's specials, `$a` / `$b` of a package with a
general sort block) hold slots.  The three code loaders (a module's fasl or
text, a string eval) read the slot counter first (`p-tls-slots`) and die
perl-shaped -- `PCL: too many package variables (N thread-local slots of M
used) at F line L.`, trappable like any die at a `require` or an eval -- once
the image is within a sixteenth of its limit; docs/not-supported.md
ns-tls-slots has the hole (one load that alone takes more than that).
A translator to a host with per-thread binding slots must not spend one per
package variable.

`local` saves the current **value** and restores it on scope exit
(dynamic, not lexical): `p-local-cell` for a cell, a dynamic `let` for an
exception name, plus the dedicated `p-local-*` macros for hash/array
elements, typeglobs and the magic cells (`$.`, `$|`, `$!`). Every flavor
restores through a non-local exit as well as a normal one. Restore also
invalidates the box caches.

**`local (TARGET, …) = LIST` is two independent halves** (task #509), and a
translator must keep them apart: every target is SAVED and RESTORED by the
mechanism its storage kind dictates (a binding for a variable, the element
macros for a subscripted slot), and then the values are written by an
ORDINARY LIST ASSIGNMENT over the targets' *places* — the same forms
`($p, $h{a}, $!) = …` would produce. The two halves ask different questions
of the same target and get different answers for two kinds of name: a
subscripted target's storage is its CONTAINER plus keys while its place is
the element accessor, and a magic name can have a storage cell that is not
its place (`$!` is stored in `*p-stored-errno*` and written through
`(p-errno-string)`). Building the assignment out of the STORAGE names is
what made `local($p,$h{a}) = (5,6)` write a phantom scalar `$h`. The RHS is
evaluated BEFORE any target is localized, so it reads the old values. A
SCALAR DEREF target in the list (`$$r`, `${EXPR}`) is a third storage kind
(task #3470): its storage is `(p-local-deref-scalar VALUE)` over the deref's
value -- symbolic or hard decided at run time, a hard ref dying "Can't
localize through a reference" as perl does -- and its place is the deref
expression itself. Example: `local($$r, $y) = (7, 8)` with `$r = "g"` gives
`$g` = 7 and `$y` = 8 inside the block, both restored after.

**A `local` element target is its LAST subscript (normative, s543g / #540
#1190 #3415).**  The element is the target's final subscript; the container
is the whole run before it (a `->` between them dropped), evaluated ONCE as
the ordinary expression it is, after the right side and before the
localization.  An ELEMENT container (`$h{a}{b}`, `$o->{l}[2]`) is marked as a
plain read of the chain marks it (`p-viv-container` / `-array-`: perl
vivifies `$y[0]` for `local $y[0][0]`); any other container is a reference
value dereferenced through the cast form (`f()->{k}`, `$o->m->{k}`, the
postfix slice `$r->@{…}` / `$r->@[…]`, whose elements are localized one by
one).  The restore puts back the old element or REMOVES a key that did not
exist; a tied OUTER aggregate is only FETCHed.  The same reading serves a
target in a `local (…)` list and `delete local`; a punctuation aggregate's
element (`$_[0]`, `$^H{x}`, `$+{n}`) is a named container's.  The one-level
spellings (`$h{k}`, `$r->{k}`, `${$r}{k}`) emit as before.  Example: `local
$h{a}{b} = 6` lowers to `(let ((pcl-local-init-0 6)) (let ((pcl-local-base-1
(p-viv-container (p-gethash %h "a")))) (p-local-hash-elem-init
pcl-local-base-1 "b" pcl-local-init-0 …)))`.

**A brace-named `local` target is its NAME (normative, s543l / #5372 #5371).**  `${h}{k}`, `${a}[0]`,
`@{h}{…}`, `${s}`, `@{a}`, `%{h}`, `$#{a}` and `${1}` under `local` (and `delete local`, a `local (…)` list, the
#3370 hoist's operand) are the plain spellings `$h{k}` … `$1` -- toke.c reads `${ident}` as the identifier -- so the
target is resolved exactly as the plain spelling's: a lexical, a renamed lexical, an eval site's `our` alias.  The
reader is the one brace-name reader (`Parser2::brace_name_of`, which the binder, the span renamer and the region
requalifier share); a block holding anything else (`${ $r }`, `${ f() }`, `${ \ $x }`, a qualified `${Pkg::h}`) stays
a dereference.  Example: in eval text behind `package Bar;` at a site with `our $v`, `local ${v} = 1` lowers to
`(p-local-cell $v …)` -- main's `$v`, as `${v}` reads -- where it was `(p-local-deref-scalar "v" …)`, Bar's.

**A localized element is perl's undef, ONE element (normative, s543l / #5331).**  `local $h{k}` / `local $a[i]` /
a slice installs a fresh box holding `*p-undef*`, never raw NIL (the runtime's empty-list marker), so the element
read, a `delete`, a slice and a sub's list return see one undef; `local $a[N]` past the end EXTENDS the array to
N+1 (the holes before N do not exist), and the restore trims it back.  A bare `local ELEM` / `local SLICE` ending a
valued block is that element (the slice's elements by context: the list, else the last).  Example: `sub g { local
$h{k}; $h{k} }` returns one undef in list context.

**A modified `local` ending a valued block has perl's value in both arms (normative, s543l / #5334).**  The
untaken `if` / `unless` modifier makes the statement's value the CONDITION's own value (the expression
statement's rule, #920); only at a valued tail is the condition kept in a temporary of its own, the test reading
it.  Example: `sub f { local $g = 5 if $c }` is `(let* ((pcl-local-cval-0 $c) (pcl-local-cond-0 (p-true-p
pcl-local-cval-0))) (p-local-cell-if pcl-local-cond-0 $g (p-box-for-local 5) (if pcl-local-cond-0 $g
pcl-local-cval-0)))`.

**A PARENTHESISED element target is a LIST assignment (normative, s543g /
#1339)**, as a parenthesised variable is (#1243 (a)): `local($a[1]) = (7,8)`
stores 7, and the right side runs in LIST context (`= @l` stores `$l[0]`, a
call sees `wantarray` true); the statement's value is the list assignment's (the
element in list context, the right side's count in scalar).  When the right
side is provably ONE scalar (ExprToCL's `_push_item_is_scalar`: a literal, a
`$` variable or element, a string, an anonymous constructor or sub, a scalar
operator) the two readings store the same value, and the statement keeps the
scalar `p-local-*-elem-init` form.  Example: `local($h{k}) = f($v)` lowers to
`(let ((pcl-local-init-0 (let ((*wantarray* t)) (p-list-ctx (pl-f $v))))) (p-local-hash-elem
%h "k" (p-list-= (vector (p-gethash %h "k")) pcl-local-init-0) …))`, while
`local($h{k}) = $_[0]` stays `(p-local-hash-elem-init %h "k" (p-aref @_ 0) …)`.

**`delete local ELEM` is ONE reading wherever it stands (normative, s543j /
#5001 #5250).**  As a whole void statement it is the element open whose first
body form deletes the slot; an if / unless modifier gates the save, the delete
and the restore (`p-local-maybe`, below).  As a TERM of an expression (`$v =
delete local $h{k}`, `f(delete local $h{k})`, `return delete local …`) or a
valued block's last statement, it is the #3370 hoist (below) with the element's
value kept: the old element is COPIED into a temporary and `local ELEM = TMP;`
moves before the statement -- the restore is the enclosing block's end,
perl's -- and the term left behind is `delete ELEM`, whose value is the OLD
element (a slice: the old elements; scalar context: the last).  The copy comes
first because a TIED element read in the local's own right side is FETCHed
only after the local stored undef; under a modifier it is taken only when the
condition holds.  The operand is side-effect free (the hoist's operand rule),
so it is read again.  A term the hoist's precondition refuses is its refusal
(#5330), never the plain delete -- a ternary arm, an `&&` / `||` / `//`
operand (a hash-constructor value, a list element and the right operand of a
value operator are hoisted since s543l); only a `delete local` that IS a
declaration's direct operand keeps the old lowering when its operand cannot
be hoisted.  Example: `my $v = delete local $h{d};` is
`my $__pcl_ldel_1 = $h{d}; local $h{d} = $__pcl_ldel_1; my $v = delete
$h{d};`.

**`local %ENV`, `local %INC` and `local %SIG` keep their magic (normative, s543j / #5210; s543l / #5332
#5333).**  None is a `let` of a plain table: `(p-local-store STORE INIT …)` (STORE `:env` / `:inc` / `:sig`)
evaluates the right side FIRST (it may read the old hash), saves the store, fills it THROUGH its own writer and
puts it back on every exit.  `:env` saves the whole process environment (its pairs, the #1030 undef marks, the
synthetic entry's flag) and replaces it through the `%ENV = LIST` arm (a bare `local %ENV`: an EMPTY environment): a
child started inside sees the localized one.  `:inc` installs a fresh `*p-inc-table*` filled by the `%INC = LIST`
arm: a `require` / `do FILE` in the scope records there, and a file required in the scope runs again at the next
`require` after it (the caller's %INC never had it); `local $INC{K}` / `delete local $INC{K}` save and restore the
entry of that store.  `:sig` makes the scope's %SIG perl's EMPTY hash (keys 0, an element undef) and keeps the caller's view on
`*p-sig-outer-views*`; what the runtime ACTS on for a key -- a delivery, the `__WARN__` / `__DIE__` hooks -- is the
current view's entry, else the innermost caller view's (`%p-sig-entry`), so the caller's dispositions, handlers and
hooks stay in force until the scope stores one (perl's handlers change only by a store).  A store to an absent
signal key of the scope's view makes that key's signal cell first (`%p-sig-view-cell`: the element store, the
lvalue cell, `local $SIG{K}`), so it installs at once; a `local $SIG{K}` that made the key removes it again and
leaves the signal at its default until the scope ends, and `delete` removes the key -- perl's clear magic.  The
exit puts the view back and re-applies every signal whose stored value the scope changed.  The three names are core variables, selected by storage name.  Example: `{ local
%SIG = (USR1 => sub {…}); kill USR1 => $$ }` lowers to `(p-local-store :sig (let ((*wantarray* t)) (p-flatten-args
(list "USR1" (p-anon-sub …)))) … (p-kill …))`.

**`local TARGET if COND` gates the SAVE AND RESTORE, never the value** (task
#541). Perl does not execute the statement at all when the condition is
false, so nothing is saved and nothing is restored — and a WRITE to the slot
inside the scope therefore SURVIVES the block. "Localize to the slot's
current value" (what PCL emitted before) is observationally identical only
while nothing writes it: a save and restore of an unchanged slot is
invisible, a save and restore *around a write* is not.

Two conditional forms carry it, and the split between them is **lexical
binding**: `p-local-cell-if` is the ordinary-global twin of `p-local-cell`
and keeps the body IN PLACE, because `p-local-cell` rebinds its name
lexically around the body; `p-local-maybe COND (LOCALIZER…) BODY` carries
every other shape (element, slice, `$.`, `$|`, symbolic deref, and the
exception set's dynamic `let`) by writing BODY once into a local function
called from both arms — a dynamic binding is visible through that call, a
lexical one would not be. The condition is evaluated FIRST and exactly once
(in a temporary when more than one form reads it); the localizer's init form,
and a list assignment's RHS, run only in the true arm — perl evaluates
neither when the condition fails. *Porter mapping:* any host can spell this
as "if COND then (save; install; unwind-protect BODY (restore)) else BODY",
with BODY emitted once.  A GLOB is no exception (normative, s555s, #7528):
`p-local-glob-if` and a conditional `p-local-glob-dynamic` ARE `p-local-maybe`
over the unconditional localizer, so a false condition saves nothing and
evaluates neither the glob's name nor its value.  Example: `sub f { local *g if
$_[0]; *g = sub { "g" } }  f(0)` leaves `&g` defined.

**A `local` TERM that is not the first term of its statement** (normative,
s519a task #3370) is lowered by a source-level rewrite before every other
pass: a VOID comma list holding a `local` term becomes one statement per term,
each guarded by the statement modifier's condition evaluated ONCE, first, into
a fresh lexical (the local may change what the condition reads) -- only when
the list is the statement's OWN: no loose `and` / `or` / `xor` / `not` at its
top level and no paren-less list operator (`print`, `return`, `push`, a
declared `foo LIST`) in any term but the last (#3363; `print "a", local $x =
5` is one call, and hoists); a `local` that is the FIRST thing its statement
evaluates becomes `local OPERAND;` before the statement -- behaviour-preserving
(RULED s519 #1) because the precondition is CHECKED (#3363): every word before
the term is a declarator / keyword / hash key / class name, or a call whose
ARGUMENTS hold the term (it runs after it); a comma there separates such a
call's arguments; every other token before it is a literal, a variable other
than the operand, a cast, `=` `->` `\` `!`; outside a deref block also (s543l,
#5330) a VALUE operator, which applies after both its operands (`+ - * / % **
x . & | ^ << >>`, the comparisons -- never `&&` `||` `//` `?:` `..` or an
assignment operator), a comma / `=>` nested in a parenthesised list or a
constructor (an element separator: `($x, $y) = (delete local $h{b}, 5)`, `{ k
=> delete local $h{b} }`), and a `delete` of ANOTHER literal key of the term's
own aggregate (`(delete local $h{a}, delete local $h{b})`); a method INVOCANT that runs calls
is first bound to a temporary (`cfg()->apply(local $X = 1)` is `my $t =
cfg(); local $X; $t->apply($X = 1);`); and when the term is in an
assignment's LEFT operand the right side (which perl runs first) passes the
same test.  **A CHAIN of locals** (normative, s544b, task #5796): the LEFT
side of a plain `=` chain whose right side holds the term (`local $SIG{INT} =`
before `local $SIG{TERM} = sub {...}`, `$h{a} =`, `my $v =`) runs AFTER the
term in perl, as it does once the term is hoisted, so it is not asked -- the
same aggregate on both sides included; the term's OWN right side runs BEFORE
its localization in perl and after it once hoisted (next paragraph); an inner `local` of the
SAME operand as the leading one is a link like any other (`local $x = local
$x = 5` restores the old value).  Example: `local $SIG{INT} = local
$SIG{TERM} = sub {...};` is `local $SIG{TERM}; local $SIG{INT} = $SIG{TERM}
= sub {...};`, both restored at the block's end.  The restore point is the enclosing block's end in both readings
-- for an `if` / `unless` condition (RT #7615) and for the INIT of a C-style
`for (INIT; COND; STEP)` (s545c, task #5890: the init is the first thing the
statement evaluates; perl leaves the localized value in force after the loop
and restores it at the enclosing block's end -- `for (local $_ = 1; $_ < 4;
$_++) {…}` is `local $_; for ($_ = 1; $_ < 4; $_++) {…}`; a term in COND or
STEP, or one after another init item, is not first and stays the refusal);
a `while` / `until`
condition's local is restored when the LOOP ends, so the loop is wrapped in a
bare block (`{ local $_; while ($_ = shift @a) {…} }`), unless the condition
reads the variable again (#3368) -- and the term's value is the localized
variable's new value in both (`f(local $x = 1)` passes 1; in `(local $x = 2)
+ g()` g reads 2).  **THE RIGHT SIDE OF A VALUE-POSITION `local` RUNS FIRST**
(normative, s552i, task #6706, with #5842): perl evaluates `RHS`, then
localizes, then assigns.  So when RHS can read what the term localizes -- it
NAMES it (the variable, or the same element; another constant key is not it,
an anonymous sub's body does not run), or it runs something that may (a call,
a builtin or a match on the default `$_`) -- RHS goes to a fresh lexical
BEFORE the hoisted `local`: `f(local $D = $D + 1)` is `my $t = $D + 1; local
$D; f($D = $t);` (a list operand takes an array, a statement modifier guards
both).  A `local` inside the CONDITION of an `if` / `unless` modifier is the
same rewrite after `my $c = !!(COND); STMT if $c;`.  Still refused, loudly: a
term one arm of `?:` / `&&` / `||` / `//` decides on, one after another effect
of the same statement, and a `while` / `until` condition whose right side
names the operand (it runs every iteration).  Example: `our $D = 1; sub f {
"@_$D" } print f(local $D = $D + 1), $D` prints `222`.
A rewrite keeps the statement's number of lines, so every
later `at FILE line N` is perl's (#3364).  A HERE-DOC in the statement keeps its
`<<TAG` in the rewritten text and its body follows it (#3512, s521c: perl's
t/io/open.t `ok(open(local $f, '-|', <<EOC), …)`); a here-doc whose body
names no variable is a literal before the term.  Not lowered (the refusal
stays): a here-doc in a compound statement, or one followed by a newline inside
the statement.  The logical spellings `COND and
(LIST);` / `COND && (LIST);` and `COND and/or … local …;` ARE the modifier shape
`(LIST) if COND;` (`or` / `||`: `unless`; RULED s519 #3, Role::Tiny 307) and
take the same split.  So does the VOID TERNARY with a `local` in an arm
(s543ab, #5512; `Parser2::_void_ternary_stmts`): `COND ? A : B;` is `my $c =
!!(COND); A if $c; B if !$c;` — an arm that is one parenthesised expression is
that expression, an arm that is itself a ternary splits again under its guard
(`(G) && !!(C2)`), and COND or the else arm holding an operator looser than
`?:` (an assignment, a comma, and/or/xor/not) is not this shape.
`$#_ > 0 ? @p = @_ : (local *p = shift);` aliases `@p` for the rest of the
enclosing sub.  A VALUED ternary (`my $v = C ? (local $g = 2) : 0`) stays the
refusal, and so does the void ternary that is the LAST statement of a unit
whose value is used (an eval text, a `do FILE`, a required file:
`Parser2::_unit_value_stmt`, RULED s543ab) -- its value is the unit's.  Either way the localisation opens the enclosing block's
restore, exactly as a leading `local` does.  A `local` term no lowering
reaches is a missing case on rule 12's s329 boundary (RULED s519 #4): in a
VALUE position the statement consumes it is a ruled refusal at its statement
(perl-shaped, trappable); in a VOID position (a whole item of a void comma
list, or a list-assignment lvalue `(my $x, local $_) = @_;`) it keeps the
plain read, NOT localized, and the transpile announces `PCL: local in an
unsupported expression position at F line N -- not localized`.  Example:
`$l{o}++, local(*STDOUT), open(STDOUT, ">&=1") if tied *STDOUT;` lowers as
`my $c = !!(tied *STDOUT); $l{o}++ if $c; local(*STDOUT) if $c;
open(STDOUT, ">&=1") if $c;`.  An unqualified standard handle (`STDIN`,
`STDOUT`, `STDERR`, `ARGV`, …) in `local *NAME` is `main::`'s from every
package (#3411).

**A typeglob value as code, and the value of a glob assignment (normative,
s555f, #7440 #7004).**  Where a code reference is wanted, a typeglob VALUE
(`my $g = *f`, `*f`, `*{"P::f"}`, `$$globref`) stands for its CODE slot, looked
up at the call: `$g->(1)`, `&$g(1)`, `&{*f}(1)`, `goto &$g`, `defined &$g`,
`exists &$g`, `\&$g`; with an empty slot the call goes to the package's
AUTOLOAD or dies `Undefined subroutine &P::f called`.  A glob REFERENCE
(`\*f`) is no code: `Not a CODE reference`.  `*f = RHS` and `*{EXPR} = RHS`
answer the glob, whatever RHS is (an undef RHS too), so `*f = sub {...} or die`
lives and a sub that ends in a glob assignment returns something callable.  The
one resolver of symbolic subs (`%p-resolve-sub-symbol`) takes the glob itself,
never its text.  Example: `sub mk { *{"main::y"} = sub { "y(@_)" } }  mk()->(1)`
is `y(1)`.  Before `->(LIST)` a `*` cast is a level of the TARGET, as before a
subscript (normative, s555s, #7520): `*{"n"}->(1)` and `*$g->(1)` lower to
`(p-funcall-ref (p-dynamic-typeglob …) 1)`, never to a glob named by the answer.

**An aggregate slot cleared by `undef *G`, by `*A = *B`, or by `local *G`
reads as ABSENT from `*G{ARRAY}` / `*G{HASH}` until a write makes it
non-empty; reads do not re-vivify it** (normative, s484b task #1117, extended
to `local` s484c task #1727). Perl *deletes* the slot and re-creates it on
the next read of `@G`; a host whose globals are value cells cannot delete one
without a vivify-on-read guard at every cell expansion, which costs 3–5 % on
element access (measured), so PCL keeps the emptied container and remembers
it: all three clear paths register the fresh empty container, and the two
introspection slots answer undef while a registered container is still empty.
`local *G` is the same statement scoped: the slot is absent for the extent of
the block and the outer container comes back on exit.

```lisp
(p-glob-undef (find-package "MAIN") "a")   ; installs + registers the empty
(p-glob-slot (make-p-typeglob …"a") "ARRAY")  ; => *p-undef*, as perl says
```

Emptiness is the whole test, so an aggregate that merely *is* empty
(`our @o = ()`) still HAS its slot, and a foreign container assigned in
(`*a = \@other`) is present and identical to `\@other`. The two residue
halves — a read does not re-vivify, and a write undone before the next read
of the slot is not seen — are `docs/not-supported.md` "`undef *GLOB` leaves an
EMPTY aggregate slot where perl REMOVES it".

**A glob VALUE in element position is that glob's slot; a glob REFERENCE is
perl's fatal** (normative, s484c, task #1726). `$$g{k}` and `$$g[i]` where
`$g` holds a glob read the glob's HASH / ARRAY slot — the same slot
`%{$g}` / `@{$g}` already resolve, and the same one `*$g{HASH}` names — so
Carp's `ref \$_ eq 'GLOB' && *$_{HASH} && exists $$_{$sub}` guard answers.
A REF to a glob (`\*FH`) is not a container at all: every spelling of it
dies `Not a HASH reference` / `Not an ARRAY reference`, exactly as perl
does, so a host that represents a glob value and a glob ref with the same
datum must carry the is-a-reference bit that `ref()` already reads.

```lisp
;; $_ holds *Foo::bar out of a stash — the emitted forms for
;;   my $v = $$_{baz};  my $e = exists $$_{baz};
(p-gethash-deref $_ "baz")     ; the glob's HASH slot, not undef
(p-exists (unbox $_) "baz")    ; 1, not a quiet 0
```

**`local *name = REF` localizes ONLY the slot the reference names** (normative,
s492b, task #2080).  Perl saves and replaces the one slot the assignment
writes and leaves the rest of the glob alone; bare `local *name` and
`local *name = *other` take the WHOLE glob, and still do.  The classification
that decides where a glob assignment stores (`%p-glob-rhs-slot-kind`) is the
same one `local` asks BEFORE it clears, so the two can never disagree:

    sub f { local *_ = \my $x;  scalar(@_) }   f(1,2)   # 2 — @_ untouched
    { local *Pkg::m = sub { 42 };  Pkg::m() }            # $Pkg::m, @Pkg::m intact

**A glob alias shares the glob's BODY** (normative, s555ac, #7993).  After
`*A = *y` the two names are ONE glob: a slot REPLACED through either
(`*A = \$v`, `= \@v`, `= \%v`, `= \&f`) and a handle opened through either is
the other's too, whatever its slot held before and also when it held nothing.
A name leaves the body when a whole glob is assigned to it, at `undef *A`, at a
stash delete of the name and for the time of a whole-glob `local *A`; the
restore puts it back with the slots the other names hold THEN.  `local *A =
\$v` localizes that slot of the body, for every name of it.  One slot assigned
(`*{"P::f"} = \&f`, an import) aliases nothing.  In PCL the names of a body are
listed in `**p-glob-bodies**` and every glob-assignment store puts the replaced
slot under each (`%p-glob-share`); the table is empty while nothing is aliased.
The glob values that ended scopes of `local *S = *y` leave behind share ONE hidden
name of the body (`%p-gb-kept`), so a body does not grow with the rounds of a loop.

    { local *SYM = *{"P::name"}; *SYM = \$val }   # $P::name is $val afterwards

**The RHS is read ONE way, whatever spells it** (normative, s536a, #135;
`%p-glob-rhs-inner`): a variable holding `\$s` names the referent `$s`, as the
bare `\$s` does (`my $r = \$s; *y = $r` ALIASES `$y` to `$s`), and a reference
to a scalar HOLDING a glob is that GLOB (`$g = *x; *y = \$g` is `*y = \*x`).

This is what makes core `File::Find`'s `find()` work at all (`_find_opt`
opens with `local *_ = \my $a;` and then loops over `@_`) and what makes the
everyday test mock `local *Pkg::f = sub {…}` safe.  Clearing a CODE slot also
drops its `*p-declared-subs*` entry, so `defined &X` is false inside the
scope rather than true-with-nothing-to-call.

**A whole-glob `local *NAME` localizes the IO slot too, and a glob VALUE taken
in the scope keeps the scope's glob** (normative, s529a, task #3868).  A
PCL typeglob is a NAME, so the scope's glob is handed over at the restore:
every glob value `p-make-typeglob` made from the localized name while the
scope was open is re-pointed at a fresh hidden name (`NAME__PCL_LOCAL_n`,
still printed `*PKG::NAME`) that receives the scope's four slots and its IO;
then the old slots, IO and glob alias come back.  A REFERENCE `\*NAME` taken
in the scope is a ref to the GV and keeps following the name (`p-backslash`
drops it from the scope).  With no glob value taken, a handle an `open` in
the scope gave the glob is closed at the scope's end, as perl frees the GP --
the IMPLICIT close of §7.5a (task #4361): a pipe's child is reaped and `$?`
keeps its value;
an aliased handle (`local *FH = *STDOUT`, `= $fh`) is never closed.  The
standard handles and ARGV / ARGVOUT keep their own IO localization.

    sub mk { my $fh = do { local *FH; *FH }; $fh }   # two calls, two handles
    sub openit { local *FH; open FH, "<", $_[0]; return *FH }   # the GP survives

**A valued `local *NAME = VALUE` whose VALUE designates NAME's OWN glob keeps
the glob** (normative, s550e, task #6402).  perl saves the GP and then installs
VALUE's GP -- the SAME one -- so FH's slots and open handle stay, and what the
scope does to them persists past it.  `*FH`, `\*FH`, the string `"FH"` and a
copy `my $g = *FH` all designate it (`%p-glob-rhs-self-p`); the three valued
forms (`p-local-glob`, `p-local-glob-if`, `p-local-glob-dynamic`) ask
`%p-local-glob-rhs-kind`, which answers `:none` for that case -- nothing is
cleared, nothing assigned.  The two-statement spelling `local *FH; *FH =
shift` gives the localized EMPTY glob in perl too (`@_` aliases the GV that
`local` emptied), and PCL agrees.

    sub rd { local *FH = shift; scalar <FH> }   open FH, "<", $f;  rd(*FH)   # reads FH's next line

**`local` of ONE variable of an aliased glob localizes the shared slot**
(normative, s555ac, #8230).  After `*A = *y`, `local $A` / `@A` / `%A` gives
every name of the body the new slot and puts the old one back under every name
at the scope's end (`p-local-cell`, `p-local-cell-if`: `%p-local-share`).  A
punctuation scalar is a dynamic binding an alias cell cannot see, so inside its
`let` the emitter writes `p-local-aliases`, which lends the bound slot to the
alias names; `$_ $a $b` are left out (their `local` is hot).  With no alias
alive each costs one load (`**p-glob-aliased**`).  A one-slot alias
(`*S = \$t`) is not shared by `local`, as in perl.

    local $@;    ->  (let (($@ (p-box-for-local …))) (p-local-aliases ($@) BODY))

`foreach $pkgvar (LIST)` is an *implicit* `local` of the loop variable —
the body and everything it calls see the current element, and the old
value is restored on exit, including via `last`/`die`. The loop macros
decide which mechanism to use from the expansion environment (a symbol
macro ⇒ localize the cell; a special ⇒ dynamic `let`; a lexical `my` loop
var ⇒ plain lexical binding, no localization at all).

### 7.3 Method dispatch

- **A value with no class of its own may still HAVE one** (normative,
  s495f, task #2051): a filehandle dispatches against the handle class
  (§7.5a) and a **`qr//` object against `Regexp`** -- perl blesses every
  compiled pattern, so `blessed(qr/x/)` is `"Regexp"`, `->isa("Regexp")` /
  `->can` / UNIVERSAL methods and a program's own `sub Regexp::m` work, and
  `bless qr/x/, "Foo"` STAYS a pattern (it matches, `reftype` is `REGEXP`,
  it stringifies as `(?^:x)` without the class).  `re::is_regexp` and
  `re::regexp_pattern` are core (no `use re`).  A method call on an
  UNBLESSED reference or undef is a perl die (trappable, one line).
- Method names travel as **strings**. `(p-method-call OBJ "name" ARGS…)`:
  flatten args; find the invocant's class (the box `class` field for an
  object, the package-name string for `Class->method`); walk the class's
  **C3 linearization** (backed by CLOS proxy classes `plc-*`, one per
  package, whose superclass edges mirror `@ISA`); the first package
  defining the method wins. Method-name string → function mapping goes
  through the `%pcl-cl-sub-name` registry (case-preserving).
- **The proxy class is emitted as `(p-defclass plc-NAME (PARENTS) ())`**
  (s473s, task #1518), which defines the class only when it is not already
  there with exactly those direct superclasses. A backend implements it as
  "define this class unless it is already this class". Parents are compared
  by NAME, so a not-yet-defined parent gives the same answer before and after
  it arrives; an empty parent list compares against the host's root object
  class; SLOTS must be empty — a form carrying them is a shape the readiness
  test cannot answer, and dies (CLAUDE.md rule 12). The guard is cheap
  insurance, not a measured win: the preamble a string `eval`'s program
  carries declares its PACKAGE and not its class, so on both measured
  populations the test never hits (`moo-objs`: 20 class forms, N-independent,
  zero hits, against 12 PACKAGE hits per iteration).

  ```lisp
  (p-defclass plc-dog (plc-animal) ())   ; a no-op when plc-dog already has
                                         ; exactly (plc-animal) as parents
  ```
- **A parent is written as its perl package NAME, a string (normative, s522b,
  task #1570):** `(p-defclass Cfg::plc-cfg ("Exporter") ())`; the class symbol
  is made from the name when the form RUNS, creating the package if the
  program has not named it.  A qualified parent symbol could be READ only once
  its package existed, and an `@ISA` set inside a BEGIN that requires its
  parent is one top-level form read whole before the require runs.  A symbol
  parent is still accepted (the class itself).

  ```perl
  BEGIN { package Cfg; our @ISA = ("Exporter"); require Exporter; }   # reads, runs
  ```
- **The stash as a hash and the stash alias (normative, s522b, tasks #1510
  #3511 #3321).**  `(p-stash "P")` is a snapshot whose KEYS are every symbol
  PCL records for P (subs, variables with a cell, filehandles); every value
  is the name's typeglob `*P::name`, a sub's too (#8628) -- except a sub that
  package main defines by name, with nothing else under the name: its CODE
  reference, perl's value there as well; `delete` takes the WHOLE glob, sub and
  variables, and answers it with its slots; DELETING a non-sub symbol removes its glob from the package
  (#3691): its `$x` / `@x` / `%x` symbols are MARKED deleted (never
  uninterned), so code naming them keeps the old cells while every run-time
  lookup by name (the view, `exists`, a symbolic read, the `@ISA` readers)
  misses -- `our $x = 1; delete $::{x}; print exists $::{x} ? 1 : 0, $x`
  prints `01`; `delete` returns the glob.  A symbolic WRITE after the delete
  un-marks the name and shares the old cell (perl: a new variable;
  not-supported.md).  A glob install of a REFERENCE after the delete
  (`*{"P::x"} = \@new`, `\%h`, `\$s`) un-marks the slot it writes and puts
  the new container there (`%p-glob-var-slot-symbol`, s552c) -- the name is
  back in the stash, as after a CODE install; the other two slots stay
  marked.  Every delete spelling
  reaches `p-delete`; deleting a SUB marks `pl-n` the same way (s531a,
  #3831), never unbinding it: a call COMPILED before the delete keeps reaching
  the sub (perl's op holds the glob -- YAML::Tiny deletes its imported
  `refaddr` at the end of the file and calls it later), while every RUN-TIME
  lookup by name (`%p-live-sub-p`: method resolution, `can`, a symbolic call,
  symbolic `defined` / `exists`, `*{"P::n"}{CODE}`, the view) misses, and a
  sub installed again under the name un-marks it.  A LITERAL `defined &P::n`
  / `exists &P::n` binds its glob when its top-level form LOADS
  (`load-time-value`, #3696): loaded before the delete it still answers true,
  loaded after it reads the mark -- `use Scalar::Util qw(reftype); sub r {
  reftype($_[0]) } BEGIN { delete $main::{reftype} } print r([]), defined
  &main::reftype ? 1 : 0` prints `ARRAY0`.  `*A:: = *B::` lowers to
  `(p-stash-assign "A" (p-stash "B"))`, which records A as an alias of B's
  stash once: run-time name resolution (bless, method calls, `isa`, `can`,
  symbolic refs) answers B for A, `ref` of an object blessed into A is B, and
  names bound at compile time stay with A -- `SUPER::` among them: it walks
  the @ISA of the package the code was COMPILED in, A's own, never B's
  (`p-super-call` resolves its current package past the alias).  Any other
  `*A:: = VALUE` or `%A:: = LIST` announces on stderr and is ignored.

  ```perl
  package B0; sub hi {"hi"} package main; *A0:: = *B0::;
  print ref(bless {}, "A0"), " ", A0->hi;   # B0 hi
  ```
  **`BEGIN` is a key** (normative, s557h, #8691 #6694): the first BEGIN block,
  `use` or `no` a package compiles -- a pragma's too -- makes the glob
  `*PKG::BEGIN`, with no sub, BEFORE its body runs (`%p-note-begin-glob`, from
  `p-begin-enter`, `p-use` / `p-unimport` and `p-note-inc`), so the stash of a
  package whose file is still loading is not empty; `package X;` alone leaves
  it empty.  `package K; BEGIN { print keys %{"K::"} }` prints `BEGIN`.
- **A stash element operation asks its ONE key; a deleted glob stays with
  its values (normative, s551c, task #6521).**  The emitted text is
  unchanged: `$P::{k}`, `exists $P::{k}`, `delete $P::{k}` over `(p-stash
  "P")`, and a no-strict `$$p{k}` / `exists` / `delete` over a symbolic name
  ending in `::` (`$p = "Symbol::"`, `${"P::"}{k}`), are answered for the key
  alone by the view's own per-symbol rule (`%p-stash-entry-symbol`; compiler
  macros on `p-gethash` / `p-exists` / `p-delete`, `p-gethash-deref`'s
  symbolic arm) -- never by building the view: the answer is what `(gethash k
  (p-stash "P"))` would hold (a child namespace key `C::` alone still reads
  the view).  A held view (`$st = \%P::; delete $st->{k}`) and a slice take
  the same delete, `%p-stash-delete-entry`.  **The detach:** a stash delete
  of NAME first hands the typeglob values made from that name just before it
  (the last 16 a glob literal / `*{"..."}` made: the ring) a PRIVATE name --
  NAME, a NUL, a number -- that shares the slots the glob has and keeps every
  slot they use later, their perl-visible name kept for `*g{NAME}`, `"" .
  *g` and messages; the glob identity of the name (`refaddr`) goes with them.
  That is Symbol::gensym's idiom (`\*{"Symbol::GENn"}`, then `delete
  $Symbol::{GENn}`), so an IO::Handle / IO::Socket object's slots live under
  the private name, never in package Symbol: `keys %Symbol::` and a by-name
  lookup do not see them, and once no value of the glob is alive the private
  name's symbols are uninterned and leave the handle and sub tables (a sweep
  amortized over the detaches, run sooner after a collection; an IO still
  open is left to the collector, as a dropped lexical handle's is).  A
  private name holds a NUL, which no perl identifier and no symbolic path
  spells, so the view skips it and form-at-a-time loading never meets it (the
  #3691 rule is about names a later form may read).  A glob value made longer
  ago than the ring keeps sharing the name's symbols (not-supported.md "Live
  symbol-table hashes").

  ```perl
  use Symbol (); my $r = Symbol::gensym(); ${*$r}{t} = 1;
  print scalar(grep /^GEN/, keys %Symbol::), " ${*$r}{t} ", *$r{NAME};   # 0 1 GEN0
  ```
- **The HASH slot of a stash glob is the stash (normative, s531c, task
  #4020).**  `(p-glob-slot G "HASH")` where G is a stash glob -- the
  `(p-stash "P")` view the spelling `*P::` evaluates to, or the empty-named
  typeglob a dynamic `*{"P::"}` makes -- is a reference to that same view, so
  reads through it (`keys`, `exists`, an element value) answer as `%P::`
  does; a write through it is the deferred live-stash model (lost, as
  `$P::{x} = V` is).  NAME / PACKAGE are the glob's own: `*Foo::Bar::` is the
  glob `Bar::` in package `Foo`, the main stash is `main::` in `main`; every
  other slot is the ordinary slot of that glob.  **The same holds for every
  hash read of a stash glob** (s550a, #6311): `%{G}`, `G->{k}`, `exists
  G->{k}` reach the glob's `%` slot through `%p-glob-slot-place`, which
  answers a stash glob with `(p-stash "P")`.  **A child package's key** in a
  stash (`Foo::` in `%main::`, `Bar::` in `%Foo::`) holds the child's stash
  glob (the empty-named typeglob `*{"P::C::"}` makes), so `ref
  \$main::{"Foo::"}` is GLOB and the walk `$t = $t->{"A::"}` per segment
  reads down the tree as perl's does.

  ```perl
  package Foo; sub bar {} package main;
  print exists *Foo::{HASH}->{bar} ? 1 : 0, " ", *Foo::{NAME};   # 1 Foo::
  ```
- **A named sub inside a BEGIN is defined before the BEGIN's body runs
  (normative, s522b, task #1572):** perl compiles the whole block first, so
  each sub moves up past ordinary statements -- never above a `package`, a
  `use`/`no`, a `my`/`our`/`state`/`local` declaration or another scheduled
  block.

  ```perl
  BEGIN { package P; print P->can("orig") ? "can" : "cannot"; sub orig {1} }   # can
  ```
- **A parent list the HOST cannot order (normative, s556k, #8630).**  The proxy
  class's edges are read by nothing: method lookup walks `@ISA` itself, depth
  first (C3 only under `use mro 'c3'`).  So a list with no C3 order, or a cycle,
  leaves the class with NO parents and never dies in `p-defclass`; what perl
  says of it is said by the lookup.

  ```perl
  package Q1; use parent -norequire, 'A', 'B'; package Q2; use parent -norequire, 'B', 'Q1';   # loads
  ```
- **A parent named in `@ISA` before it has a class gets one (normative, s519b,
  task #3373).**  `p-defclass` first gives every parent with no class (or a
  host-side forward reference only) a class with no parents of its own, so a
  method call on that parent itself dispatches instead of failing to
  finalize; its own parents arrive later through the forms that set its
  `@ISA`.

  ```perl
  do { package P; sub foo { "P" } package C; our @ISA = "P" };
  print P->can("foo") ? "can" : "cannot";   # can
  ```
- **A QUALIFIED bareword invocant that names a package the unit knows is a
  CALL when a sub of that name existed when perl compiled the call site
  (normative, s520a, task #3397).**  `Pkg::Name->m` emits
  `(p-class-invocant "Pkg::Name")`: a run-phase site takes the answer the
  unit recorded at its compile->run boundary
  (`(p-class-invocant-snapshot "Pkg::Name" ...)`, emitted just before
  `(p-run-compile-phase-blocks)`), a compile-phase site (a sub body, a BEGIN)
  takes the state when its form loads; the decision is made once per site
  (load time), so the class case costs a constant test.  A sub installed at
  RUN time in the same unit does not turn the site into a call; `Pkg::Name::`
  stays a class; `Pkg::Name()->m` with PARENTHESES is always a call
  (scalar context), whatever packages exist.  A SINGLE-segment name `K`
  asks the same of the sub `CUR::K` in the site's package (s521d, task
  #3369): this file's own `sub K` decides by POSITION (defined above the
  site: a direct call `(p-scalar-ctx (pl-K))`; only below it: the class
  string), and with none the two-argument `(p-class-invocant "K" "CUR::K")`
  takes the load-time answer (a BEGIN-installed glob, an import) -- the same
  one constant test per call.  A name the unit knows as no package is asked
  the same way (s555k, task #7423): the sub that counts is the one of the
  package the SITE is compiled in, by the per-package record or the load-time
  answer -- never another package's import, and never the run-time
  `*package*`, which is the loading file's.  `K::->m` and `'K'->m` are always the class.
  Example: `sub K { bless {}, 'Obj' } print K->m` → `(p-method-call
  (p-scalar-ctx (pl-K)) "m")`.  A qualified name the unit does not know as a
  package but has a prototype record for ONLY BY ITS LAST COMPONENT (another
  package's sub: `X::Y->m` where the used module X::Y has its own `use constant
  Y`, s552i, task #6707) is asked the same way, never read as a call
  (`Environment::prototype_is_by_last_name`).  A sub that a module only
  OVER-IMPORTS keeps that mark (`over_import`) through every merge of prototype
  records, and a marked record never displaces an unmarked one (s555j, #7191):
  it still parses a qualified block-form call (`List::MoreUtils::part { … } @l`,
  whose subs a twin package installs at run time) and it is still no sub of the
  package that a class-name test may read (#6850).

  ```lisp
  ;; package Lib::Thing; sub go { Lib::Thing->hi }  -- with sub Lib::Thing
  ;; installed by an earlier unit, go() calls it and dispatches on its value
  (p-method-call (p-class-invocant "Lib::Thing") "hi")
  ```
- **A RUN-TIME `package X;` switch never sets parents (normative, s514f,
  task #3140).**  A switch the compiler cannot give its own section (inside a
  block that also holds a `local`, inside a sub body) emits
  `(p-ensure-class X::plc-x)`: the class is created when absent and an
  existing class is left exactly as it is, because perl's `package X;` never
  changes `@ISA` -- the parents belong to the forms that set `@ISA`.  A `use
  base` / `use parent` after such a switch names X's class and X's `@ISA`
  QUALIFIED (its forms are read in the enclosing section's package).

  ```perl
  { package Bar; use base 'Implement'; local $\ = ""; Bar->hi }   # Implement::hi; @main::ISA stays empty
  ```
- **`use base` / `use parent` load each parent (unless `-norequire`) and set
  `@ISA` at BEGIN time, at the statement's own source position (normative,
  s529b, task #3860).**  The pushes are one
  `(p-BEGIN (p-push @ISA "P") ...)` in the definitions stream -- exactly the
  form a user-written `BEGIN { push @ISA, "P" }` in its place gets -- so code
  that runs before the package section, and a BEGIN after the `use`, see the
  parents; a cached program sees them because its fasl is built under
  `*pcl-fasl-build*`, where `p-BEGIN` fires at the fasl's load (§9).  The
  parent's `p-require-parent` stands right before that form (s553h, #6972:
  `use lib "lib"; use parent "M"` finds M through the `use lib` above it);
  `p-defpackage` and `p-defclass` stay in the preamble.  Inside
  `BEGIN { package X; ... }` the push names X's `@ISA` qualified (the BEGIN form
  is read in the enclosing section's package).

  ```perl
  my $p = Blurb->new;  package Blurb; use base 'Pod::Simple::Methody';   # Blurb->new resolves through @ISA
  ```

  That lowering needs every argument to be a LITERAL (a readable string, a
  `qw`, `-word`, a paren list of these).  **A COMPUTED list** (normative,
  s555o, #7442 #6625) -- a variable, a constant, a call, a slice, a bareword --
  takes the general `use MODULE LIST` road, as a computed `use constant` does:
  `(p-eval-always (p-use "base" :import-args LIST))` runs perl's own
  `base.pm` / `parent.pm` import on the list evaluated at the `use`, with its
  failures (a parent that cannot be loaded dies there).

  ```perl
  use constant OS => grep { eval "require $_" } @classes;  use base (OS)[0];   # @ISA = the first that loads
  ```
  **A bare word is no literal here** (s557h, #8691): what the word IS is asked
  once, by the expression compiler (`Pl::Bareword::kind`), and the class it
  names goes through the module's own import -- perl's deaths for an empty or a
  missing class, which the static lowering does not have (#6633), included.
  Two classes that load each other in a circle pass base.pm's "is empty" test
  because a loading package's stash holds `BEGIN` (the stash as a hash, above).
- `SUPER::name` dispatches starting *after* the current sub's home
  package in the linearization, and **finishes the lookup exactly like an
  ordinary method call** (s446m, #533): UNIVERSAL and UNIVERSAL's own
  `@ISA`, then the `isa`/`can`/`DOES` built-ins, then `import`/`unimport`
  as no-ops, then `AUTOLOAD` searched **from the parents** (never the
  current class's own) with `$AUTOLOAD` set to `Current::SUPER::method`,
  and only then a trappable `Can't locate object method … via package
  "CURRENT"` — perl names the current class there, not the parent.
  **A QUALIFIED SUPER call** (normative, s550b, task #6305; perl's
  `gv_fetchmethod` rule): the method name splits at its LAST `::`; a class
  part `SUPER` searches the CALLER package's parents, a class part ending in
  `::SUPER` (`$o->A::B::SUPER::m`) the parents of the class before it --
  from ANY package, three name parts or more, the string form `my $m =
  "A::B::SUPER::m"; $o->$m` alike -- and any other class part is that
  class's method WITH inheritance (`$o->Kid::m` finds `Base::m`).  A
  missing prefix class dies `Can't locate object method "m" via package
  "A::B" (perhaps you forgot to load "A::B"?)`.
  **Found nowhere, a qualified name takes the unqualified lookup's last
  steps FROM ITS CLASS** (normative, s550e, task #6331; perl's
  `gv_fetchmethod_autoload`): `import` / `unimport` answer nothing, else the
  class's AUTOLOAD -- inherited through ITS `@ISA` -- runs with `$AUTOLOAD`
  (of the package where that AUTOLOAD was found) = `PKG::m`, through the ONE
  step the unqualified path uses (`%pcl-dispatch-autoload`, called from
  `%p-qualified-method-missing`); with no AUTOLOAD the die is `Can't locate
  object method "m" via package "PKG"` -- never the invocant's class, never
  `"PKG::m"`.  `$o->P::zed(1)` with only `sub P::AUTOLOAD` calls it with
  `$P::AUTOLOAD = "P::zed"`; core `NEXT.pm`'s `$self->NEXT::m()` and
  `EVERY::` reach their AUTOLOAD this way.  An explicit `->DESTROY` is not
  autoloaded on either path (a listed difference).
  `$obj->$coderef(@a)` calls the code ref directly with the invocant
  prepended.
- **A no-op `import`/`unimport` returns the EMPTY LIST in list context and
  `undef` otherwise** (s448p, #534) — one helper, `%pcl-no-op-import-result`,
  asked by the one tail of a failed lookup, `%pcl-method-missing`.
  `Import` is an ordinary name (#7822). The empty list is an empty
  **vector**, the value `sub { return () }` yields; it must NOT be a
  `p-flatten-marker`, which only the argument-spreading walkers recognise —
  a bare one reaching a list-assign, a `foreach` list, a hash init or a
  `print` is stored as ONE element and stringifies as the struct.
  Since s463au that vector comes from **`(%p-empty-list)`**, the ONE producer
  of Perl's empty list as a runtime value (`%pcl-no-op-import-result`,
  `p-return-value`'s list-context `nil` arm and `do-regex-match`'s no-match
  arm all call it). Raw `nil` is the empty list only where `%p-flatten-list`
  reads it; a translator that emits raw `nil` anywhere else gets an array
  hole or a phantom argument instead.
- **Every redefinition is visible on the very next call.** A method
  glob-assigned, redefined, `undef`-ed or `local`-ised after an object has
  already dispatched, and a runtime `@ISA` rewrite, all take effect
  immediately; there is no per-call-site inline cache (the USER's ruling,
  s444). What may be memoized is only what a redefinition writes THROUGH:
  name→package (the stash table, perl's `gv_stashpv` shape),
  name→`pl-NAME`, and a RESOLUTION (class name, method name) → **the SYMBOLS**
  naming the sub in each class up to the hit, kept with the class's ancestor
  list (next item).  The symbol is the indirection perl's glob is: every
  definer stores into its `symbol-function`, so a kept answer has the new
  definition, and a removal (`fmakunbound`, a stash delete) or a sub defined
  in a nearer class is seen by asking each symbol again whether it names a
  live sub.  Guards: `Pl/t/method-dispatch-01.t`, `Pl/t/method-cache-01.t`.
- **The ancestors of a class are ONE list, asked by every lookup that
  inherits** (normative, s555w, tasks #4522 #3631 #581): the class and its
  `@ISA` chain depth-first -- perl's default -- or in C3 order for a class
  that said `use mro 'c3'` / `mro::set_mro`; each class once; then UNIVERSAL
  and its own chain.  `%p-ancestor-search` walks it for the method call, a
  qualified name, `can`, AUTOLOAD, DESTROY, `SUPER::` (it starts behind the
  class), an overload handler and its `fallback`; `%p-linear-isa` hands out
  the names for `isa` and `mro::get_linear_isa`.  Class names compare in their
  own letter case, and so do the reserved method names (#7822).  In a diamond
  D → (B, C) → A the depth-first order is D B A C, the C3 order D B C A; the
  handler for `""` follows the same order as a method.
  The list is KEPT per class and trusted never: an `@ISA` is a bare vector
  that many paths write, so each step holds the parent names it read, and a
  walk compares them with the `@ISA` as it passes the step (a C3 list: all
  steps first).  The first difference reads the list again.  A method of the
  class ITSELF is answered before any `@ISA` is looked at.  A cycle in `@ISA` dies
  `Recursive inheritance detected in package 'NAME'` when a list is read.  Not kept: a list
  with a class that has no package yet.  `p-stash-assign` drops all lists.
- **Every class lookup ends with UNIVERSAL AND UNIVERSAL's own `@ISA`**
  (normative, s553i, task #6974; perl's `gv_fetchmeth`): the method call, `can`,
  `isa`, `DOES`, `Kid->can("X::m")`, the attribute protocol
  (`MODIFY_*_ATTRIBUTES` / `FETCH_*_ATTRIBUTES`, asked through
  `UNIVERSAL::can`), `SUPER::` and AUTOLOAD.  `%p-linear-isa` is the
  list they read; `next::method` and `mro::get_linear_isa` stop at the
  class's own chain, as perl's do.  After `push @UNIVERSAL::ISA, 'AAA'` a class
  no one declared answers too: `Zork->hi` runs `AAA::hi`, `Zork->isa('AAA')` is
  1.  Core `Attribute::Handlers` installs itself this way.
- `AUTOLOAD` is honored (found as a method is; skips `DESTROY`). `can`/`isa` work.
  `DESTROY` is **never called by GC** (documented divergence).
- **`p-isa` is BOOLEAN-VALUED: `1` or `""`, never NIL** (#1737).  perl's `isa`
  and `DOES` are `boolSV(sv_derived_from(…))`, so a FALSE answer is PL_sv_no —
  the empty string, which is **defined** — and `is $obj->isa("Nope"), ''`
  must hold.  A caller in the runtime therefore asks `p-true-p`, never a bare
  CL `if`: perl's false is CL's true.  `p-can`, by contrast, really does
  answer NIL for false, as perl's `can` answers undef.
  The UNDEF answers perl gives belong to the FUNCTION spelling
  `UNIVERSAL::isa(X, Y)`, whose own guard is
  `!SvOK(X) || !(SvROK(X) || (SvPOKp(X) && SvCUR(X)))` — so `isa(undef,Y)`,
  `isa(42,Y)` and `isa("",Y)` are undef while `isa("str",Y)` and `isa([],Y)`
  are `""`.  Guard `Pl/t/census-bugs-01.t`.
- **`UNIVERSAL::isa` NEVER calls an overriding `isa` method; the infix `isa`
  operator and `DOES` DO** (normative, s501b, task #2083).  An override is
  written in terms of the base (`sub isa { … UNIVERSAL::isa(@_) }`, as
  Math::BigFloat does), so the function spelling, `->isa` resolving to
  UNIVERSAL, and every dispatch fallback answer from the linearized @ISA
  (`%p-isa-mro`); only `$x isa C` (perl's `sv_isa_sv`) and `->DOES`
  (`sv_does_sv`) delegate to the class's own-or-INHERITED `isa` method
  (`%p-isa-override`).  Delegating from the base recursed forever.
- **A CL function that stands for a perl sub flattens its argument LIST**
  (normative, s516b, task #3280).  The call site passes an array argument as
  the raw vector (the CALLEE spreads, as a p-sub's body builds `@_`), so
  `UNIVERSAL::isa/can/DOES` and the SUPER:: built-in arms read
  `%p-builtin-arg-list`:
  `$self->SUPER::isa(@_)` is `isa($self, 'Foo')`, and fewer than two
  arguments is perl's `Usage: UNIVERSAL::isa(reference, kind)` die.
  **The call THROUGH A CODE REFERENCE spreads for such a function**
  (normative, s552h, task #6708): `$f->(LIST)` / `&$f(LIST)` / `&$f;` whose
  function the RUNTIME defines -- a Lisp lambda list, no p-sub prologue:
  `builtin::`, `utf8::`, a built-in taken as `\&CORE::lc` -- gets perl's flat list: `p-funcall-ref` (`%p-call-code`)
  spreads an array or hash argument with `p-flatten-args` (each element's own
  cell; `&$f;` adopts the caller's @_) when the function is no closure (a
  perl NAMED sub always is) and no perl ANONYMOUS sub (p-anon-sub's name: the
  string `PKG::__ANON__`, or `(LABELS #:|PKG::__ANON__| ...)`); a reference
  stays one argument.  A count its lambda list -- for a built-in, perl's
  prototype -- cannot take dies `Too many arguments for lc` / `Not enough
  arguments ...`, trappable.  Test::More's functions were
  the ones met on other routes (#6843); they are Perl subs since s555ae.
- **A method call LOADS NOTHING** (normative, s552h, task #6485).  perl's
  method call never requires a file: `Getopt::Long->VERSION` with
  Getopt::Long not loaded is undef, `Cwd->VERSION(3)` dies `Cwd defines
  neither package nor VERSION--version check failed`, `ModX->can('new')` is
  false although a ModX.pm is findable, `Foo->bar` dies `Can't locate object
  method "bar" via package "Foo" (perhaps you forgot to load "Foo"?)`.
  `p-method-call` used to `require` an unloaded class and retry.  What perl's
  INTERPRETER defines at start-up exists from the start: `version`'s methods
  (self-loading stubs over `lib/version.pm`, `%pcl-def-ext-stub` with a
  `(:require MODULE)` loader; `$INC{"version.pm"}` is then set at the first
  call: docs/not-supported.md ns-version-core-inc) and `PerlIO::Layer::find`
  (native: a blessed SCALAR ref for a registered layer, undef otherwise;
  `find(NAME, 1)` loads `PerlIO/NAME.pm` first; no `PerlIO/Layer.pm` exists,
  `require PerlIO::Layer` dies as in perl).  The rest of perl's start-up sub
  table is #6840.  A module the program DID `use`, whose `use` line the
  compiler lowers without loading the file (`base`, `parent`, `vars`,
  `constant`), is loaded at the first method call that names it: the unit
  emits `(p-note-lowered-use "constant" ...)` once, so `use constant A => 1;
  constant->import(B => 2)` installs B; without the `use` line the call loads
  nothing and does nothing, as in perl.
- **`can` reads a QUALIFIED name the way the method call does** (normative,
  s552h, task #334): `can("Pkg::name")`, `can("SUPER::name")`,
  `can("X::SUPER::name")` and `can("CORE::lc")` split with the method call's
  own reader `%p-split-method-name` and search the SAME order
  (`%p-find-method`): `Pkg::name` that class WITH inheritance,
  `SUPER::` the caller package's parents, `X::SUPER::` X's parents, `CORE::`
  the built-in (`%p-core-builtin-fn`).  Mojo::DynamicMethods asks
  `$caller->can('SUPER::can')`.
- **`next::method` / `next::can` / `maybe::next::method` are perl's mro.pm
  read in Perl** (normative, s552h, task #6709; `lib/mro.pm` `_nextcan`,
  generated into `cl/pcl-mro.lisp`): the frames are walked with `caller`,
  skipping a frame with no sub, `(eval)`, `DB::sub` and any `::__ANON__`
  name; the SECOND named frame is the running method (the first is the
  wrapper); its name is looked up in the invocant's C3 linearization AFTER the
  method's own package.  None found: `next::method` dies `No next::method
  'NAME' found for CLASS`, `next::can` answers undef, `maybe::next::method`
  returns the empty list; no frame: `next::method/next::can/maybe::next::method
  must be used in method context`.  Both dies are located as perl's XS croak
  is, at the wrapper's statement in mro.pm (perl names ITS mro.pm line 30;
  PCL lib/mro.pm).  The linearization is the runtime's
  (`builtin::linear_isa(CLASS, 'c3')`, PCL's own name).  An anonymous sub that a program renames
  (`Sub::Util::set_subname`) is the running method only if it is a FRAME
  (§7.3c); one that reaches `next::method` only through a NAMED sub doing
  `goto &next::method` finds the enclosing named method instead (#6845,
  docs/not-supported.md ns-mro).  The cost is a flag: ~5.4 us a call against
  perl's 0.5 us (task #6844, a native `_nextcan`).

### 7.3a `->VERSION` compares VERSION OBJECTS, not numbers (normative, s492c, task #1743)

`CLASS->VERSION` reads `$CLASS::VERSION` of the INVOCANT ITSELF (never an
inherited one) and answers it unchanged.  `CLASS->VERSION(WANT)` compares and
raises perl's own diagnostic when it is not satisfied
(`CLASS version WANT required--this is only version HAVE`), or
`CLASS does not define $CLASS::VERSION--version check failed` when there is
none.  The comparison is the pair a NUMERIC one gets backwards: a plain
decimal splits its fraction into right-padded three-digit groups (`1.02` is
`v1.20.0`), a dotted or v-string version is its parts, and the compare is
element-wise — so `$VERSION = "2.7.18"` FAILS a `VERSION(2.719)` check while
`$VERSION = 2.718` SATISFIES `VERSION("2.7.19")`.  `use Module VERSION` is the
same call (and is not made yet: #1689).

**A version OBJECT is read as it is (normative, s550e, task #6330; perl's
`universal_version`).**  When `$VERSION` or WANT is a reference whose class
is-a `version` (`version->new`, `parse`, `declare`, `qv`, a subclass) its
text is its `""` overload's answer; a v-string literal reads as its dotted
spelling; anything else is its plain string, so any OTHER reference -- an
object with its own `""` overload included -- dies `Invalid version format
(non-numeric data)` as in perl.  A leading `v` is dotted whatever the dot
count (`qv("2.3")` is `"v2.3"`, which is v2.3.0 and FAILS `VERSION(2.2)`), and
an alpha `_` is removed before either reading (`"1.02_03"` is v1.20.300).
The VALUE of `->VERSION` for a version object is its TEXT, a plain string
(`ref(Foo->VERSION)` is empty).  The message prints both versions NORMALISED
(`v2.4.0 required--this is only version v2.3.0`) when WANT is dotted-decimal,
else both as written -- the requirement decides, as perl's VNORMAL /
VSTRINGIFY choice does.

### 7.3c `caller()` reads the call-frame stack (normative, s539d, task #233)

Every NAMED sub, and every anonymous sub emitted `(p-anon-sub "PKG" :frame
(lambda …))`, is a CALL FRAME: it binds `*pcl-sub-call-depth*` one higher and
records five facts in that frame (`p-frame-bind`) — the CALLER's package
(`*pcl-current-package*` at the call), the sub (a named sub's qualified name;
an anonymous sub's function), named when `caller` asks: a
`Sub::Util::set_subname` name, of either kind of sub (#8653: `set_subname
"Pk::f", \&f` makes `caller` in f answer `Pk::f`), else the sub's own name or `PKG::__ANON__`, the two location
registers of §6.3b as they stood at the call, and the context (`*wantarray*`
at the call).  `caller(N)` answers frame `depth - N`:

| form | answer |
|---|---|
| scalar context | the calling package |
| `caller` (no EXPR) | `(PACKAGE FILE LINE)` |
| `caller(N)` | eleven fields: package, file, line, subname, hasargs (1; `""` for a frame `&name;` made, which p-amp-call records), wantarray (1 / `""` / undef), then evaltext, is_require, hints, bitmask, hinthash (all undef for a sub frame) |
| `caller(N)` naming a FILE frame | package, file, line of the `require` / `use` / `do FILE`, subname `(eval)`, hasargs 0, wantarray (a require's `""`, a do's own context), evaltext = the file's name as written (`R1.pm`, `./lib/x.pl`), is_require 1, the hints undef |
| past the outermost frame, a negative N | the empty list / undef |

FILE and LINE are the location registers, written in every build since
s543a (§6.3b), so they are perl's: the call site, after any `# line`
directive, `(eval N)` and the line within the eval's text for a call made
from a string eval's code.  Under the A/B switch `PCL_OPT=-line-track` a
frame answers file `-` (or `(eval N)`) and line 0, which is never a real
line.  A call from the compile phase (a phase block, an `import` reached by
`use`) and from a sub a string eval defines is perl's too since s555aa
(§6.3b).  The compiler marks an anonymous sub
`:frame` iff its body calls the `caller` builtin, has a `goto` or compiles
perl at run time
(`Pl::Parser2::anon_reads_frames`) -- and, since s552h (#6709), iff it can
reach `next::method` / `next::can` / `maybe::next::method`, which read the
running method off the frames: the name in any spelling (a method call, the
function call, `&` / `\&`, a string naming it) or ANY dynamic method call
`->$m` / `->${...}`, or ANY call through a code reference (`$c->(...)`,
`$h{c}(...)`, `&$c`, `&{...}`: the reference may be `\&next::method`, made
anywhere).  A sub that compiles perl at run time is cloned per
evaluation (`p-cloned-sub`), and the CLONE is its frame, so
`Sub::Util::set_subname` names the frame (`*p-clone-of*` gives the clone's
home package).  Any other anonymous sub, an `eval`, a sort / map / grep
block is not a frame; what is left for next::method is a renamed anonymous sub
that reaches it only through a NAMED sub doing `goto &next::method` (#6845,
docs/not-supported.md ns-mro).

**A phase block is TWO frames (normative, s555aa, #7700).**  Perl calls
BEGIN / UNITCHECK / CHECK / INIT / END as a sub from an `eval`: frame 0 is
`PKG::BEGIN` (hasargs 1, void context), frame 1 is `(eval)` (hasargs 0).  An
`import` reached by `use` runs in `PKG::BEGIN` of the using package, its own
frame inside both.  BEGIN's body stays top-level forms (§7), so it is
bracketed by `(p-begin-enter)` / `(p-begin-leave)`, which SET the depth; every
scope that evaluates such forms (a file load, a string eval) binds
`*pcl-sub-call-depth*`, so a die in the body cannot leave it raised.  The
other four are `(push (p-phase-block ("TYPE" "PKG" "FILE") FORM…) *end-blocks*)`,
a closure run under the frames.

**A loaded file is a FILE frame (normative, s550f, task #2266).**  The load
behind `require`, `use` (both through `%p-require-run`, @INC hooks included)
and `do FILE` (`p-do`) runs under `p-frame-bind` with the sub slot
`(:file . NAME)` -- the same frame, no second stack, and a sub call's
prologue is unchanged.  So `caller` at a loaded file's TOP LEVEL is the
loading statement's package, file and line (the `unless caller` "run as a
script" idiom, `t/lib/common.pl`'s `my (undef, $file) = caller`), `caller(1)`
there is the sub that called `require`, a nested require names the requiring
file, and Carp from a module's top level reports the require's site.  A
`BEGIN` body in the loaded file sees the BEGIN frame as caller(0), and a
`use`-time site is the `use` line (6.3b, s555aa).  Not perl's: the frames of
`eval {}` blocks between are absent.

    # R.pm:  my @c = caller(0); print "@c[0..3] $c[6] $c[7]";
    sub loader { require R } loader();   # "main c.pl 1 (eval) R.pm 1"  `goto &sub` replaces the
current frame: the target's frame records the ORIGINAL call.

    sub f { my @c = caller(0); "@c[0,3]" }  my $g = sub { (caller(0))[3] };
    f();     # "main main::f"            $g->();   # "main::__ANON__"

### 7.4 Scheduled blocks

`BEGIN`/`CHECK`/`INIT`/`END` compile to definitions-stream forms that run
at their Perl-mandated points relative to the *file's* load: `BEGIN`
bodies execute as soon as their form loads (before later statements),
`END` blocks run at program exit in LIFO order. Since s300b (#55) the
scheduled forms sit **at their source position among the `p-sub` defs**
(see §1 file layout), so a `BEGIN` observes exactly the subs defined
above it — `defined &f`/`->can` snapshots at compile time match Perl.
In a **fork child**, `END` blocks inherited from the parent still run at
the child's exit (as in Perl); test-harness plan-checking is pid-guarded
separately and is not an IR concern.

### 7.4a Global destruction: `DESTROY` at program exit (normative, s538b, task #2371)

**What runs, and when.**  The exit hook (`%p-run-end-phase`, the one exit
path: `exit`, falling off the end, an uncaught top-level `die`, `exit` in an
END block, a fork child's exit) runs, in order: the END blocks
(`${^GLOBAL_PHASE}` = `END`), then **global destruction** with
`${^GLOBAL_PHASE}` = `DESTRUCT`, then the handle flushes, then the exit with
`$? & 255`.  `exec` and `POSIX::_exit` run none of it.  There is no other
moment at which PCL calls `DESTROY`: not at scope exit, not at the last
reference, not at `undef $obj` (Stage 2 = #2370, parked).  perl's order
differs in one respect: it destroys an object held by a FILE-LEVEL lexical
when the main program's scope ends (phase `RUN`, BEFORE the END blocks) and
only what package globals hold at `DESTRUCT`; PCL destroys all of them after
the END blocks, so an END block still sees every object alive.

**The registry.**  `p-bless` registers the REFERENT it stamps (the hash
table, the array vector, the function, the scalar's box, the glob, the
handle) in ONE weak vector — but only once the program has a non-empty sub
named `DESTROY` or `AUTOLOAD` (the gate `*p-destroy-live*`, opened by
`%p-note-sub-install`, the one place every named-sub install passes; it never
closes).  An EMPTY `sub DESTROY {}` / `sub AUTOLOAD {}` (the AUTOLOAD-guard
idiom; the p-sub macro recognises the body `(p-args-body (block nil
LOC... (p-return-empty)))`, LOC only the LEADING location stores `(p-file
...)` / `(p-line N)` that line tracking writes, §6.3b, #5107) opens
nothing.  The registry is WEAK: an object the
garbage collector has reclaimed is gone and gets no `DESTROY` (that includes
an object whose only holder is a variable the program never reads again —
SBCL keeps no dead variable's value alive).  At the hook's first step the
entries still alive are PINNED (held strongly) so that nothing the END blocks
do can lose them.

**The destruction.**  Objects are visited NEWEST FIRST (perl's order is
unspecified; never assert one), each at most once (a per-run `seen` table is
the destroyed mark; an explicit `$obj->DESTROY` earlier does not set it, and
perl calls it again too).  For each: a fresh reference to the referent is
built, its CURRENT class read (`p-get-class`), and the destructor resolved at
that moment — `DESTROY` through `@ISA` then UNIVERSAL, else `AUTOLOAD` (with
`$AUTOLOAD` = `CLASS::DESTROY`, as perl does); an empty one is skipped (and
suppresses AUTOLOAD).  So a re-bless either way, an `@ISA` change and a
`DESTROY` installed after the bless are all decided by what is true at exit.
The call is in void context.  Objects blessed during a round are the next
round's (at most 100 rounds, then a `PCL:` line on stderr).

**What is not saved.**  perl localizes none of `$@`, `$!`, `$?` around a
destructor at global destruction (probed 5.40.3), and neither does PCL: a
later destructor sees an earlier one's values, and a `$?` a destructor sets
IS the process's exit status (it is read after destruction).  A `die` inside
a destructor is caught: it never changes the exit status, `$SIG{__DIE__}`
runs at the die, and perl's `\t(in cleanup) MSG` report is a default-off
warning (W misc), so it is absent (#221).  `exit N` inside a destructor ends
the whole destruction with status N (perl, probed).  A non-perl condition
(a PCL bug) is announced on stderr and the next object goes on.

Example: `package G; sub DESTROY { print "bye\n" } package main; our $o =
bless {}, "G"; END { print "end\n" } print "main\n";` prints `main`, `end`,
`bye`; with `$? = 9` in the `DESTROY` and `exit 3` in the program, the
process exits 9.

### 7.5 Bareword filehandle NAMES (normative, s443f)

A bareword handle is a **name**, and the emitted CL carries it as a symbol
(`(p-open FH …)`, `(p-close FH)`, `(p-readline 'FH)`, `(p-print :fh 'FH …)`;
the `%p-fh-arg` family quotes an unquoted bareword itself, the other two
quote it in the emission). Perl names the handle by its *glob*, so one
handle has more than one spelling, and **the emitter canonicalises the name
so that one handle is one symbol** — a translator that keys handles by the
spelling as written will make two handles out of one:

* the eight handles perl forces into `main::` from every package — `STDIN`
  `STDOUT` `STDERR` `ARGV` `ARGVOUT` `ENV` `INC` `_` — resolve in `main`
  wherever they are named **unqualified**, so `main::STDOUT` ≡ `STDOUT`;
* every other bareword handle belongs to the package that names it, so
  `main::FH` ≡ `FH` in `main`, and `package P; open(P::FH,…)` ≡
  `open(FH,…)`;
* **but an explicit qualifier always names that package's own glob.**
  `Foo::STDOUT` is NOT `STDOUT` — inside `package Foo`, `print STDOUT "x"`
  writes and `print Foo::STDOUT "x"` writes nothing and returns undef. The
  collapse in the second bullet therefore does not apply to the eight names
  in the first.

**One rule names the glob, whatever the spelling** (normative, s543n, tasks
#1423 #4844 #5081; gv.c): a QUALIFIED name is its own package's glob, a
LEADING `::` is main's (`<::H>`, `print ::H`, `readline(::H)` read main's H
from any package), an UNQUALIFIED name is the package in effect's -- except
the names forced into main (`STDIN STDOUT STDERR ARGV ARGVOUT ENV INC SIG _`,
`+p-forced-main-names+`) -- and a `main::NAME` written in another package
stays main's.  A bareword, a NAME string (`$fh = "Foo::FH"; open($fh, ...)`,
`print {"FH"} ...`, a dup source) and a glob all reach ONE key per glob; a
name is never matched by its short name in another package (`open FH` in
main, `<FH>` or `\*FH` in package Q reads nothing).  A handle opened or
`select`ed through a NAME string CREATES that glob in its stash, so
`defined *{$name}` is then true, and `select` keeps the glob's FULL name.  A
bareword handle NAME used as a method invocant (`FH->print`) passes the
glob's REFERENCE, as perl does.  Example: `open(*Foo::STDOUT, '>', $f); print
"x"; print {*Foo::STDOUT} "y"` writes `x` to the program's STDOUT and `y` to
$f -- the real STDOUT is never closed.

A qualifier PCL cannot collapse stays in the name. Since a host symbol
`Foo::H1` needs the namespace `Foo` to exist at read time, the emitter
registers that namespace (the same `p-defpackage` a qualified call emits)
and quotes the designator so the reader's namespace choice survives
`%p-fh-arg`; a qualified spelling of one of the eight is emitted as a single
`|Foo::STDOUT|` symbol instead (the symbol `STDOUT` read in package Foo is the
UNQUALIFIED name, main's), which the runtime splits back into Foo's own glob
(s543n: there is no resolve-by-short-name fallback any more). Perl's stash autovivifies, so `Foo::H1` is a
usable handle whether or not the program contains `package Foo`.

**After `print` / `printf` / `say`, `WORD (LIST)` -- whitespace before the
paren -- names the HANDLE `WORD` unless a sub of that name is already known
at that point; `WORD(LIST)` with no gap is always a CALL** (normative, s519a
task #2193, perl's lexer rule): `print STDERR ("x")` writes to STDERR,
`print STDOUT("x")` dies "Undefined subroutine &main::STDOUT".

**In an argument slot, a bareword handle is its NAME as a plain string.**
A `*`-prototype slot of a *user* sub receives `"FOO"` — and `"G"` even when
`G` is an open handle, never a glob — while a name that is *callable* at
that point is called instead.

**In a BUILTIN's handle slot a sub known at that point is CALLED, and its value
names the handle** (re-measured s556s1, perl 5.40.3, with a sub that prints when
it runs): `sub SP { "FH" } tell SP`, `eof SP`, `fileno(SP)`, `seek SP, 0, 0`,
`close SP`, `binmode SP`, `open(SP, ...)`, `readline(SP)` each run SP and act on
FH, even when a handle SP is open (#1291 #5400).  The s465ba claim that the glob
slots keep the bareword was wrong; it read -1 from an unopened handle.  A
`()` sub and a constant are the same rule (`use constant CPATH => "YYPATH"; tell
CPATH` asks for YYPATH).  The filetests, `stat` and `lstat` call it too, and take
the value as a path.  `(pl-NAME)` in a handle macro is the spelling of a
bareword NAME, so a call there is emitted wrapped: `(p-tell (progn
(p-scalar-ctx (pl-SP))))`.

**A dup-open's SOURCE is a handle DESIGNATOR, not a string** (task #513).
`open FH, ">&", SRC` accepts every spelling the resolver accepts — a
bareword or string NAME, a typeglob or a ref to one, a lexical handle, a
stream, or a raw fd NUMBER — so a translator must hand the dup path the
*value*, not its stringification (a glob ref stringifies to `GLOB(0x…)`,
which names no handle, and that is the whole bug the task recorded). The two
FAILURE shapes are different, and the FIRST discriminator is the ARGUMENT
FORM (task #621).  In the **three-argument** spelling perl then distinguishes
by what the designator IS, not by whether it resolved: a NAME that names no
open handle is FATAL (`Bad filehandle: NOSUCH`), a literal `undef` is fatal
(`Can't use an undefined value as filehandle reference`), while a CLOSED
lexical handle or a bad fd number is a plain false with `$!` set.  The
**two-argument** spelling `open FH, "<&SRC"` never dies: every source it
cannot find — unknown name, empty name, qualified name, a lexical handle that
stringified to `GLOB(0x…)` — is a plain false with `$!` = EINVAL, and a bad fd
NUMBER is EBADF there too.

**A dup's DIRECTION is the descriptor's, not the mode letter's** (task #590,
probed 5.40.3): the handle READS iff the descriptor is readable — `open $d,
'>&', $readonly` then `<$d>` reads the file — and WRITES iff the mode asks for
a write AND the descriptor allows one.  Before the dup, the source handle is
FLUSHED (task #591): a buffered read handle has pulled the file past the
program's logical position and a buffered write handle has not yet reached the
descriptor, so without the flush the dup starts at EOF, or its writes overtake
the source's.  A flush of a read handle also discards its buffer, which is why
perl's source handle reads undef after the dup consumed the rest.

**A write the OS refuses is a FALSE `print`, never an exception** (task #590),
and a `close` whose final flush failed returns false while still freeing the
descriptor.  Buffering decides only WHEN the failure is noticed, never
whether: a translator on a host that signals (SBCL does) must convert the
signal at both the write and the close.  A handle that cannot be written at
all — a read-only file handle, an in-memory `<` handle, a dup of a read-only
descriptor — answers false with `$!` = EBADF without attempting the write, and
goes on READING normally.

**An OPEN the OS refuses is a FALSE `open`, never an exception** (task #1699,
probed 5.40.3 over nine shapes).  This is the same sentence one step earlier,
and a host whose `open` signals (SBCL's does for everything but ENOENT) must
convert at the open too: a `>` into a mode-0500 directory, a `<` of a
mode-000 file, a `>` onto a DIRECTORY, and a path leading through a
non-directory are all `undef` with `$!` set, and the program runs on.  (A `<`
of a directory SUCCEEDS in perl; it is the READ that fails.)  What must NOT be
converted is a host error that is not an OS refusal — that is a translator bug
and has to stay loud (rule 12).

**The open MODE SET is closed, and `+>>` is in it** (task #1696).  The base
modes are `<` `>` `>>` `+<` `+>` `+>>` `-|` `|-` and the eight dup spellings
(`<&` `>&` `+<&` `+>&` and their `=` forms); a mode is matched LONGEST FIRST,
or `+>>` reads as `+>` with a `>` left on the filename.  `+>>` is read/APPEND:
the file is not truncated, the handle opens positioned at the end, reads see
the existing contents after a seek, and every write goes to the END whatever
the position says (perl's O_APPEND) — which also holds for `>>` and `+>>` on
the ANONYMOUS TEMPORARY (`open $fh, MODE, undef`; which undefined name is one:
"WHICH undefined file name" below), where a host that merely
seeks to the end instead of setting the flag diverges the moment the program
seeks back.

**WHICH undefined file name is the anonymous temporary file (normative, s556f,
#8587).**  Only perl's OWN undef is (perlio.c: `*args == &PL_sv_undef`), in
the three-argument open of a file mode; every other undefined name -- a variable,
an element that EXISTS and holds undef, a sub's value, a constant, a tied
FETCH -- is the file name `""`: the open fails, `$!` = ENOENT, and the program's
`or die` runs.  A PCL value cannot tell the two; the operand's FORM does
(`p-open` -> `%p-open-name-form`, at macro expansion): the literal `(p-undef)`, an
element read that finds NO element (`$opt{file}`, `$ARGV[0]`, `$_[0]`; a missing
element passed to a sub is no longer one), `shift` / `pop` of an EMPTY array,
and `?:` / `||` / `//` handing one of these on.  A caller of `%p-open-impl` that
means the anonymous file says so (ANON-P).

```perl
my ($f, %o); print open(my $h, "<", $f) ? 1 : 0, open(my $i, "<", $o{f}) ? 1 : 0;   # 01
```

**The LIST form of a pipe open takes no shell** (task #1697):
`open FH, "-|", PROG, ARG…` / `"|-"` execs PROG directly, so a shell
metacharacter in an argument survives literally, exactly as `exec LIST` with
more than one element does.  Every OTHER mode takes exactly one target and a
second one is perl's FATAL `More than one argument to open`.

**A pipe open with NO COMMAND fails before it forks** (normative, s532c, task
#4502): `open(P, "|    ")`, `open(P, "     |")` (two arguments, the command
empty once the white space is dropped) and `open(P, "-|", "")` answer undef
with `$!` = EPIPE and create no process, as perl's "Missing command in piped
open".  Only the exact two-argument spellings `"|-"` / `"-|"` are the bare
fork-open.  Example: `open(P, "|    ") or print $!+0` prints 32, once.

### 7.5a What a handle IS, and where it LIVES (normative, s473f)

**A scalar that holds a filehandle holds a GLOB REF.**  In the emitted CL that
is a **box whose value is the host stream** (or a socket object); there is no
separate glob object for a lexical handle.  Everything a program can ask
follows from that one sentence, and a translator must make all of it agree:

| asked of `$fh` after `open my $fh, …` | answer |
|---|---|
| `ref($fh)` / `reftype($fh)` | `GLOB` |
| `"$fh"` | `GLOB(0x…)` |
| `defined($fh)`, truthiness | 1, true |
| `ref(\$fh)` | `REF` (a ref to a scalar that holds a ref) |
| `my $b = $fh` | the SAME handle — a copy of the box's value |
| `bless $fh, "C"` (normative, s502e / #2056) | marks the HANDLE (the stream), not the variable: every copy — `my $b = $fh`, `return $fh` — answers `ref` C, `blessed` C, `reftype` GLOB |
| `bless $g, "C"` on a GLOB ref (`Symbol::gensym`, `\do { local *FH }`; normative, #3433) | marks the GLOB (the p-typeglob struct), the same table as a handle: a re-bless through a COPY (`my $p = $o; bless $p, "C"`) is seen by `ref($o)` and dispatch.  A second mention of a NAMED glob (`\*FOO`) is a different struct today (#3491).  The class is read only through a REFERENCE (a box with is-ref set): the glob VALUE (`*$g`, an @_ slot, `${\$_[0]}`) stringifies as `*PKG::NAME` and `ref` of it is empty, whatever class its glob carries (#3516) |
| `${*$fh}{K}`, `@{*$fh}`, `${*$fh}` (s502e / #2056) | the slots of ONE anonymous glob made for that stream on its first `*` dereference — the glob-as-object idiom of core File::Temp / IO::Socket; print and readline never reach it |
| `$$globref` vs `${*glob}` (normative, s507b / #2688) | `$` on a REFERENCE to a glob (`$gr = \*foo`) yields the GLOB itself; only a glob VALUE (`${*foo}`, `${*$gr}`, `my $g = *foo; $$g`) reads its SCALAR slot.  Example: `our $foo = "sv"; my $gr = \*foo; print $$gr, ${*$gr}` prints `*main::foosv` |
| a plain store over a glob REF; `$$g = X` (normative, #3519) | the is-ref flag belongs to the glob VALUE the box holds: a store of anything else into a scalar / element / @_ slot that held a glob ref (gensym, IO::File, `\*FH`, blessed or not) REPLACES it whole -- the flag and the class go with it.  `$$g = X` through a glob REF is perl's GLOB assignment `*$g = X` (rv2sv of a GV is the GV): it writes the glob's slots and `$g` keeps the glob.  Example: `my $c = bless gensym, 'Foo'; $c = \$s; print ref $c` prints `SCALAR`; `my $e = gensym; $$e = \$s; print ref($e), ${*$e}` prints `GLOB1` ($s = 1) |
| readdir's order (normative, s523a, #3527) | `readdir` hands out the names in readdir(3)'s own order -- the kernel's (ext4's hash order), `.` and `..` wherever the filesystem puts them; nothing is added, sorted or reordered (the listing is read once at `opendir`, and `telldir`/`seekdir`/`rewinddir` index into it).  A program that wants an order sorts.  Example: on ext4 `opendir my $d, $dir; print join '|', readdir $d` can print `n44|n28|.|n32|...|..|n16`, exactly as perl does |
| the glob an opener vivifies (normative, #3517) | an opener (open, sysopen, opendir, pipe, socket, socketpair, accept) handed a SCALAR VARIABLE names the glob it vivifies after that variable, in the package in effect: `*$fh`, `$$fh` and the glob value through `@_` stringify `*PKG::$fh`, `*$fh{NAME}` is `$fh`, `*$fh{PACKAGE}` is PKG.  The name is a DISPLAY name: handle resolution keeps the glob's unique internal name.  A dirhandle's glob is named the same way and `readdir *$dh` reads it.  An element target (`open($h{x}, ...)`; perl `*main::$h{...}`) keeps the anonymous name.  Example: `open(my $fh, '<', $0); print "" . *$fh` prints `*main::$fh` |
| a DIRHANDLE in a variable (normative, s543b / #5082) | `opendir my $dh` leaves the same glob REF as `open my $fh`: every row of this table holds for it (`ref` GLOB, `"$dh"` GLOB(0x…), `ref(\$dh)` REF, `$$dh` the glob), OPEN OR CLOSED -- a closed dirhandle is still a handle, so the next opener (`opendir $dh` / `open $dh` / `socket $dh` …) re-uses the variable, its stat / filetest is EBADF and `readdir` reads nothing.  PCL's spelling is a record of its own (`p-dirhandle`), never a list.  Example: `opendir my $d, "."; closedir $d; opendir $d, "." or die; print ref(\$d), " ", ref($d)` prints `REF GLOB` |

`open` in perl **creates the handle before it attempts to open it**, so the
place is written whether the open succeeds or fails:

```perl
my @a;  open($a[3], "<", "/nonexistent") or warn;
#  scalar(@a) == 4, exists $a[3], defined $a[3], ref($a[3]) eq "GLOB"
```

**The first argument of an opener is a PLACE, not a value** — `open`,
`sysopen`, `opendir`, `pipe` (both), `socket`, `socketpair`, `accept`'s new
handle.  A translator whose element accessor returns the slot's VALUE must use
the lvalue accessor here, or an empty slot yields the host's shared
undef object and the handle is installed on *that* — one entry for every such
open in the image (PCL's own bug, #1309: an unrelated read then found another
file's stream).  `undef` is not a designator: perl dies `Can't use an undefined
value as filehandle reference`.

**An opener CLOSES what the handle already holds, before it opens** (normative,
s492b, task #2006): `open`, `opendir`, `socket`, `accept`, `pipe` and the
fork-pipe forms all reach one helper that closes — and therefore FLUSHES — an
open stream found in the target place first.  The order is perl's: the close
happens before the new open is attempted, so a reopen that FAILS has still
flushed the old stream.

```perl
open(FH, ">", $f);  print FH "text";   # not flushed yet
open(FH, "<", $f);  my $got = <FH>;    # "text" — the write open was closed first
```

`$?` is saved and restored across that implicit close, which is perl's answer
and not the obvious one: an EXPLICIT `close` of a fork-pipe publishes the
child's status, an implicit one leaves `$?` as it was (the child is still
reaped).  A half-(b) rule — closing a non-escaping lexical handle at scope
exit — is NOT part of this: a handle still lives until the program exits or
the collector reclaims it.

**A handle slot given a REFERENCE that is not a handle refuses** (normative,
s543n, tasks #4842 #5122 #3451).  An opener's place (#3618) and every USE
slot -- print, printf, say, close, readline, eof, binmode, fileno, seek, tell,
flock, read, sysread, syswrite, getc, select -- die `Not a GLOB reference`
for a `\$x`, `[...]`, `{...}`, a code ref or an object, unless the object's
class overloads `*{}`, whose glob is then the handle; truncate, stat and the
filetests read such a value as a PATH (false, no death).  `opendir` on a
handle open as a FILE and `open` on one open as a DIRECTORY die `Cannot open
NAME as a dirhandle: it is already open as a filehandle` (and its twin)
before anything is closed; a closed handle of the other kind, sysopen, pipe
and socket do not ask.  A filehandle in `utime`'s LIST is its descriptor's
file (perl's futimes; PCL sets it through the path it was opened on while
that path is the same file -- `docs/not-supported.md` ns-utime-handle-path).

**What `utime` answers, and which undefined time is "now" (normative, s556o,
#5760).**  `utime`, `chmod`, `chown`, `unlink` and `kill` answer the number of
targets the system call SUCCEEDED for, and `$!` is the last failure's.  `utime`
sets the present time only when BOTH times are perl's OWN undef (doio.c apply:
`accessed == &PL_sv_undef && modified == &PL_sv_undef`); every other undefined
time -- a variable, an element holding undef, a sub's value, one literal beside
a number -- is 0, the epoch.  The operand's FORM says which it is, by `open`'s
rule (`%p-open-name-form`, "WHICH undefined file name"); and in a sub, where the
operand is `@_` or an element of it, a literal `undef` of the CALL is still
perl's own (`%p-arg-own-undef`: a variable arrives as its cell, a literal bare),
which is how the wrappers of `autodie` and `Time::HiRes` hand it on.  `p-utime`
is a macro for this; its function twin (`p-def-amp-twin`) is `\&CORE::utime`.

```perl
my $t; utime($t, $t, $f); utime(undef, undef, $f);   # 1970, then now
```
Example: `my $o = \my $x; print $o "hi"` dies `Not a GLOB reference`.

**`close` does NOT empty the scalar.**  perl closes the handle; the glob stays.
So after `close $fh`:

| asked | answer |
|---|---|
| `defined($fh)`, `ref($fh)`, `"$fh"` | unchanged — 1, `GLOB`, `GLOB(0x…)` |
| `fileno($fh)` | undef (§7 / task #529 — *not open*, never −1) |
| `-e $fh`, `stat($fh)` | false, `$!` = EBADF — **not** ENOENT |
| `eof($fh)` | 1 |
| `readline($fh)`, `print {$fh}`, `binmode($fh)`, `getc` | undef (`print` also sets EBADF) |
| `tell($fh)` | −1 |
| `close($fh)` again | `""` — see below |

The EBADF row is why the scalar must keep something: a translator that writes
undef there cannot tell a closed handle from an empty variable, and perl's
`-e undef` IS ENOENT (the empty path).  A **named** handle is different — its
name-to-stream binding is dropped — but the scalar spelling has no name to
drop.

**`close`'s two answers are 1 and a DEFINED EMPTY STRING**, so
`defined(close $fh)` is TRUE while `if (close $fh)` is false.  Every failure
answers `""`: never opened, open failed, already closed, fork-pipe child exited
non-zero, final flush refused.  `$!` is EBADF when there was **no open handle**
and is left alone when the close failed for another reason.  **`closedir` is
not the same fact**: its failure answer is `undef`, with EBADF.

**Reopening a STANDARD handle re-points the DESCRIPTOR** (`dup2`), so the
program's children follow it — `open(*STDOUT,'>',$f); system("echo x")` puts
`x` in the file.  Every spelling that NAMES one does this: the bareword, a
typeglob, a ref to one, a glob in a scalar, and a name string.  A qualifier
other than `main::` does **not**: `Foo::STDOUT` is that package's own glob and
descriptor 1 is untouched.

**A GLOB ASSIGNMENT to a standard handle carries its IO slot, and is NOT a
reopen** (normative, s544b, task #5797).  `*STDOUT = $fh`, `local *STDOUT =
$fh`, `*STDOUT = *OUT` / `\*OUT` (and STDERR's twins) alias the whole glob in
perl: a bare `print` / `printf` / `say` (the default output is the GV
`*STDOUT`), every spelling of STDOUT (bareword, `*STDOUT`, `\*STDOUT`,
`STDOUT->print`, a name string) and `warn` / an uncaught die's message (for
STDERR: Perl_error_log is STDERR's IO while it is OPEN, else descriptor 2)
reach the new handle, and a `local`'s scope end -- a die through it included
-- gives the old one back.  The descriptors are NOT touched: a child process
still writes to descriptor 1 / 2 as it was, `fileno(STDOUT)` is the new
handle's (-1 for an in-memory one), and what was printed before the alias
still comes out.  The IO lives where every spelling looks (the runtime's
handle key for the standard handles); the default output stream and warn's
stream follow it while they ARE the old IO -- an in-place edit (perl's -i
selects ARGVOUT, which an alias of STDOUT does not move) keeps its own.
STDIN's alias is read by every STDIN spelling but not by `<>`, which opens "-"
on descriptor 0.  Example: `open my $fh, '>', \my $buf; { local *STDOUT =
$fh; print "x" } print "[$buf]"` prints `[x]`.

**A glob designator names its OWN package's handle** (normative, s532c, task
#1423 read half): `\*DATA`, `*FH` and a glob in a scalar resolve to the handle
of the package the glob names before any other; a module's `__END__` section
(PCL gives each package its own `DATA`) never answers for `\*DATA` in `main`.
Example: a program that loads a module with an `__END__` section and calls
`test_expect(\*DATA)` reads its OWN data section (Template-Toolkit t/filter.t).
The rule does not apply to main's standard handles (STDIN STDOUT STDERR ARGV
ARGVOUT, names perl forces into `main::`; s532c, task #4623): their IO is the
runtime's own standard-handle state, which `local *STDIN` saves and restores,
so a glob assignment's copy under main's same-named symbol never answers for
them.  Example: `*STDIN = *STDIN; { local *STDIN; fileno(\*STDIN) }` is undef,
as in perl (Capture::Tiny's tied-STDIN captures).

**A filehandle is an object of the handle class with no `use`.**
`STDOUT->autoflush(1)`, `$fh->print(…)`, `$fh->getline`, `$fh->close` all work
in a bare script.  The class is `IO::File`, as in perl (#7407): it ISA
`IO::Handle` AND `IO::Seekable`, so `$fh->seek(0, 0)`, `$fh->tell`,
`$fh->getpos` and `$fh->open(...)` are found the same way; `IO/File.pm` is
loaded at the first method call on a handle.  The rule is about the INVOCANT,
not the method list: a
handle designator with no class of its own dispatches against the handle class,
and a blessed object with a method of its own keeps it.  The methods themselves
are ordinary Perl (core's `IO/File.pm` and `IO/Seekable.pm`, PCL's
`lib/IO/Handle.pm`), so a translator supplies the *class*,
not the *implementations* — but note that core's IO::Handle dereferences
(`$$fh`) wherever it wants the glob out of its blessed glob ref, which names
nothing in a model like this one.  Two rules come with it:

* **A RAW TYPEGLOB invocant is auto-referenced**: `*glob->method` IS
  `(\*glob)->method`, so the callee's `$_[0]` is the glob REF.  It does *not*
  dispatch against the package the glob names — `sub myclass::squeak {…};
  *myclass->squeak` is an error in perl.
* **Loading the handle class cannot be gated on "does its package exist"**: a
  program may write a sub into that stash (`sub IO::Handle::self { $_[0] }`)
  without loading the module, and perl still autoloads its own handle class.

**An UNCAUGHT die exits `$! || ($? >> 8) || 255`** and prints one line
(perlfunc `die`).  A host whose default is "unhandled condition, exit 1" must
convert at the top level, and must be able to tell a *perl* die from an
internal error of its own — PCL gives the two the condition classes
`p-exception` (a die with an object) and `p-die-error` (a die with a string).

**What an uncaught die PRINTS** (normative, s494g, task #2108).  A STRING
payload prints as itself.  A REFERENCE or OBJECT payload prints its ordinary
perl STRINGIFICATION -- `HASH(0x…)`, `Class=HASH(0x…)`, or the class's `""`
overload -- with NOTHING appended (no ` at FILE line N.`, no newline); if that
overload itself dies, its die text is printed instead.  A host's own printer
(`#S(p-box …)`) is never an answer.  **Perl's own RUN-TIME FATALS that the
runtime raises** (`Not a HASH reference`, `Modification of a read-only value
attempted`, `Can't take log of 0`, `Too few arguments for subroutine …`, …)
are perl dies too: catchable by `eval`, and uncaught they are one line and
status 255 -- never the host's "unhandled condition, exit 1".  So is a run-time
REFUSAL of valid Perl (docs/not-supported.md).  Such a fatal prints with the
` at FILE line N.` that `$@` would hold, whichever way it was raised (s557y,
task #1427).  An internal invariant of the host stays loud.  Which raise of
PCL's runtime is which kind: `docs/uncaught-errors.md`.

**Where perl dies, a warning and a false answer is wrong** (s557y): an `open`
mode nobody has (`Unknown open() mode 'zz'`, for a file and for a scalar), a
`tie` whose constructor is missing or dies, a write through what is no
reference (`${ f() } = 5`, `$#{$hashref} = 3`, `local $aref->{k}`), a value
that is no overload handler, `require` of undef or `""`, and `require` of a
file that does not compile are perl dies.  `sysopen`'s access mode 3 is NOT
one: the system's open(2) answers it.

```perl
package E; use overload q{""} => sub { "E: custom failure" };
package main; die bless {}, "E";      # stderr: E: custom failure   (no newline), exit 255
```

### 7.5b Spawning a child NEVER raises: a child that cannot start is a VALUE (normative, s473t6c)

perl's `system` and `exec` report a failed spawn through their return value
and `$!`; neither dies, and a program that checks the return value keeps
running.  A host whose spawn primitive SIGNALS (SBCL's `run-program` with
`:search t` does, when the program is not found) must catch it:

| form | answer when the child cannot be started |
|---|---|
| `system PROG, LIST` / `system BLOCK LIST` | returns **−1**, `$?` is **−1**, `$!` from the failed exec (ENOENT) |
| `system EXPR` (one string) | the same −1/−1/ENOENT when perl execs directly; a string with shell metacharacters goes through `/bin/sh`, whose own exit status (`127 << 8`) is the answer |
| `exec` | returns **0** with `$!` set (`XPUSHi`; #5810) — the call that "never returns" does return here |
| backticks / `qx` / `readpipe` | **undef** in scalar context, the empty list in list context, `$?` is **−1**, `$!` from the failed exec (#7909); a command with shell metacharacters goes through `/bin/sh` and has the shell's status |
| a piped `open` (`"PROG |"`, `"| PROG"`, `"-|"` / `"|-"` with a command) | returns **undef** with `$!` the child's exec errno (ENOENT), the child reaped, no handle installed — perl's my_popen exec-status pipe (close-on-exec; EOF = the exec happened); a shell command execs `/bin/sh`, which succeeds, so it answers a pid and its close reports 127 (s536b, #4306) |

The consequence is bigger than the value: PCL's whole top-level form died on
the signal, so **every statement after the failed `system` was lost** —
`t/op/exec.t` produced 16 fewer rows than perl for that one reason (#1920).
A translator that maps `system` onto a signalling primitive owes the same
conversion.

**Which program runs, and with which argv (normative, s501b, task #2082).**
`system`, `exec` and backticks share ONE reading of their arguments (`%p-command-words`):
the argument list is FLATTENED first (`exec @_` is a LIST), and each word is
the STRING of its value -- an object's `""` overload runs (perl's SvPV; s531d
#3556), as it does for a pipe open's LIST form; a LIST of more
than one element NEVER goes through a shell and its first element is execvp'd
with PATH search; ONE string goes to `/bin/sh -c` only when perl's `do_exec3`
rule says so (a leading `. ` or `exec `, an `=` in the first word, or one of
`$&*(){}[]'";\|?<>~` and backquote or newline), otherwise it is split on
whitespace and execvp'd directly.  The indirect-object form
`exec { PROG } LIST` / `system { PROG } LIST` is emitted `(p-exec :program PROG
LIST…)`: PROG is the program, never the shell, and LIST[0] is perl's argv[0]
— which the host spawn cannot set (argv[0] is always PROG; divergence in
`docs/not-supported.md`), so LIST[1..] are the arguments.  The LIST ends
before a same-level `or`/`and` like every paren-less list operator's:
`exec { "sh" } "sh", "-c", $cmd or die` is `(exec …) or die`.

An EMULATED `exec` (SBCL cannot replace its image) runs the program as a child
and must then HOLD NOTHING: every descriptor of the PCL process is closed before
it waits, so a parent waiting for EOF on a pipe (IPC::Open3's exec-status pipe,
the child's stdin) sees it exactly when the program lets go; descriptors
WITHOUT `FD_CLOEXEC` are handed to the program (`:preserve-fds`).  `pipe` installs both
ends through the one installer, so they are `FD_CLOEXEC` above `$^F` as in perl.
`open FH, MODE, LIST` flattens its LIST (`open $_[0], $_[1], @_[2..$#_]`) and
counts the arguments AFTER the flattening, at run time, as perl does (s550f,
#6262): a LIST that holds nothing makes the TWO-argument open of MODE's text
(`%p-open-list` → `%p-open-2arg`, the one entry the two-argument spelling
also takes), so `open(FH, ">&STDOUT", @empty)` dups, `open(FH, "<", @empty)`
fails ENOENT, `open(FH, "-|", @empty)` is the bare fork-open, while
`open(FH, "+>", undef)` -- an argument that IS there -- stays the anonymous
temporary file.  The arguments are evaluated in perl's order, FH MODE LIST.  And
`\*STDIN`/`*STDOUT`/`*STDERR` (perl's forced-main names) are `*main::…` in
every package.  So is a bare `local *STDOUT` (s519b, #3376): in package P
it localizes `*main::STDOUT`, never `*P::STDOUT`.  `*A = *STDOUT` and
`local *A = *STDOUT` alias the standard handle itself -- `print A` writes
to it and reaches its tie.

```perl
package Cap; sub grab { local *STDOUT; open STDOUT, ">&=1"; tied(*STDOUT) }  # false
```

```perl
package Foo; exec { "/bin/echo" } "ignored-argv0", "a b";   # prints: a b
system(q{echo $HOME});     # has `$` -> /bin/sh -c
system("echo", q{$HOME});  # LIST -> echo prints the literal $HOME
```

**But the conversion is for HOST errors only — a PERL DEATH raised while the
child runs propagates (normative, s495, task #2062).**  A signal handler is
the everyday way to put a deadline on a child, and its `die` must unwind the
caller's `eval` exactly as perl's does:

```perl
local $SIG{ALRM} = sub { die "timeout\n" };
eval { alarm 5; system("slow"); alarm 0 };   # $@ is "timeout\n"
```

The same holds for `` `cmd` ``, `waitpid` and `wait`.  A blanket
"any error here is a failed spawn" guard swallows that death and the program
reads an empty `$@` — silent, and exactly wrong for the idiom the guard is
most likely to sit under.  The host wrapper must therefore distinguish *its
own* error from a perl-level exception raised inside it (PCL: one macro,
`%p-child-host-error`, over the one predicate `%p-perl-die-p`).

**A child inherits the program's standard DESCRIPTORS (normative, s543e, task
#2555).**  `system` gives its child descriptors 0, 1 and 2; `qx//` / readpipe
redirects only 1 (the capture) and the child inherits 0 and 2 -- so a child
reads the program's STDIN (`echo hi | prog` with `system("cat")` prints hi)
and a command's error text reaches the program's STDERR, a file when STDERR
was re-opened, nowhere when it was closed.  A re-opened standard handle is
dup2'd onto its descriptor, so the child follows it.  Before any child runs
(and at exit), a STDIN that is a SEEKABLE file gives back what the program
read ahead (perl's PerlIOBuf_flush: the descriptor is moved to the handle's
logical position), so `my $l = <STDIN>; system("cat")` hands the child the
REST of the file; from a pipe or a terminal the read-ahead is lost to the
child in perl too.  Example: with STDIN a file of three lines, `<STDIN>;
print qx(cat)` prints lines 2 and 3.

**`print({BLOCK} LIST)` is the block-filehandle form** (normative, s516a,
task #3244): with parens around it, `print`/`say`/`printf` read a leading
`{BLOCK}` followed by a term as the filehandle, exactly as `print {BLOCK}
LIST` does; it lowers to the same `(p-print :fh EXPR …)` call.  A leading
`{…}` followed by a comma or the closing paren is an argument (`print({a=>1})`
prints the HASH reference).  Example: `print({$fh} "a", "b") || die` writes
`ab` to `$fh`; the `||` is outside the call.

### 7.6 stdio buffering (normative, s451)

Buffering is not an implementation detail once a program can observe it, and
it can: two handles on one descriptor, a child process, or an abort all make
the mode visible.  perl's policy, probed 5.40.3 and implemented by
`%p-output-buffering` / `%p-std-buffering`:

* an **output handle is LINE-buffered iff its descriptor is a terminal**, and
  BLOCK-buffered otherwise.  The rule is per DESCRIPTOR and is not inherited:
  a dup of STDERR onto a pipe is block-buffered, not unbuffered;
* **STDERR is UNBUFFERED**, on a terminal and off it alike — the one
  exception, and it survives a reopen of the handle;
* **`$|` is the HANDLE's flag and overrides the policy**, per handle, and it
  **survives a reopen of that handle** (`$|=1; open(STDOUT,'>&',DUP)` still
  flushes every write);
* a **dup gets its OWN buffer** (its writes and the source's interleave by
  flush, not by program order) but its own descriptor's MODE;
* a **fork-pipe child keeps the PARENT's mode**: `open(FH,'-|')` dup2s at the
  descriptor level under the same handle, so a child of a terminal-attached
  parent line-buffers onto the pipe.

The decision is **per process**, never per build: a host that saves an image
(PCL's cached core) must re-ask `isatty` when the image boots.

Two consequences a translator must implement or lose output:

* **every child path flushes every handle first** — perl's
  `PERL_FLUSHALL_FOR_CHILD`, at `fork`, `system`, `exec`, backticks and a pipe
  open.  Without it `print "a\n"; system("echo MARK")` prints MARK first;
* **every exit path flushes, INCLUDING the die path.**  perl flushes at exit
  even on an uncaught die, so `print "row\n"; die` still shows the row; a host
  whose abort path skips its exit hooks turns a mid-file abort into silent row
  loss, which for a test file is every row it had produced.

### 7.6a `sysread` and 4-arg `select` are the system calls (normative, s502e, task #2559)

* **`sysread` is ONE read(2)**: it returns what is available — at least one
  character, a partial count on a pipe, socket or tty, 0 at EOF, undef with
  `$!` on a closed handle — never waits for LEN as `read` does.  A regular file
  is always ready, so it fills LEN (or to EOF).  Example: after
  `syswrite($w, "ping\n")`, `sysread($r, $b, 100)` is 5 at once.
* **4-arg `select` hands the kernel real fd_sets**: perl's `vec()` layout (fd N
  in byte N>>3, bit N&7) IS the fd_set layout on a little-endian host; nfds is
  8 × the longest mask; every DEFINED mask is written back whatever the count
  (cleared bits included); undef timeout blocks; list context is
  `(NFOUND, TIMELEFT)` (`select` is wantarray-sensitive); a failing select(2)
  is -1 with `$!` set — never a silent 0.

### 7.6b Handle identity of `-`, and the STATUS VARIABLES after I/O and wait (normative, s536h)

* **The two-argument `-` is a NEW handle on a standard stream** (tasks #4263,
  #4262): `-`, `<-`, `+<-` give STDIN's stream, `>-`, `>>-`, `+>-` STDOUT's.
  The handle shares the standard stream's buffer (program order holds), and its
  `close` only DETACHES it: true, no flush, `$!` unchanged, and the standard
  handle stays open (perl's IoTYPE_STD).  The THREE-argument form never does
  this: `open($f, ">", "-")` opens a file named `-`.  An EMPTY file name fails
  with ENOENT in every mode.  Example: `open(O, ">-"); print O "a\n"; close O;
  print "b\n"` prints both lines.
* **`wait` / `waitpid` always write `$?`** (#4224): the reaped child's status,
  or -1 when nothing was reaped — no child at all (the result is -1, `$!` is
  ECHILD) and a WNOHANG poll of a child that is still running (the result is
  0) alike.
* **`$!` after I/O** (#4284, perl's PerlIO and pp_sys.c):
  - a read that REACHES END OF FILE on a descriptor handle clears `$!` — a
    readline returning undef, a last record without its separator, a list
    readline, a slurp.  The end-of-file state is STICKY until a `seek` (or the close): a
    second read at the end does not clear it again.  An in-memory handle never
    clears it;
  - `read`, `sysread`, `syswrite` and `truncate` clear `$!` before they run,
    so a successful call leaves 0;
  - `getc` at end of file sets EBADF; `eof` keeps `$!` (it does enter the
    end-of-file state, so a readline after it keeps `$!` too);
  - a read that FAILS sets `$!` to the system call's errno (s550f, #6146):
    `sysread` / `read` / readline on a socket whose non-blocking connect was
    refused answer undef with ECONNREFUSED, and the next `sysread` is 0 (the
    error is consumed); a directory handle is EISDIR.  The errno comes from
    the stream error itself, never from re-reading C's errno after the
    failure (an allocation in between may have overwritten it, #1237).
    `getc` on any failing read is EBADF (perl's do_eof exit);
  - `setsockopt` / `getsockopt` are setsockopt(2) / getsockopt(2) with LEVEL
    and OPTNAME as given (s550f, #6146): a STRING OPTVAL is passed as its
    bytes (a dualvar's string half -- perl's `SvPOK(sv) && !SvIsBOOL(sv)`),
    anything else (a number -- a stringified one too, GH #18642 --, a
    boolean `!1` / `!0`, undef) as a native int; `getsockopt` answers the bytes the call wrote
    (`unpack("i", ...)` reads an int option); a failure is undef with `$!`.
    Example: after `setsockopt($s, IPPROTO_IP, IP_TTL, 7)`, `unpack("i",
    getsockopt($s, IPPROTO_IP, IP_TTL))` is 7;
  - the main program's RUN phase starts with `$! = 0` when the program came
    from a FILE that does not stop at `__END__` / `__DATA__` (perl's lexer
    read it to its end); a `-e` program keeps what its BEGIN blocks left;
  - `do FILE` that finds and opens its file clears `$!`, as `require` does.

  Example: `BEGIN { -d "/nope" } print 0+$!` prints 0; `open my $h, "<", $f;
  -d "/nope"; my @l = <$h>; print 0+$!` prints 0.
* **Slurp mode at end of file answers "" ONCE per handle** (s538a, #660, perl's
  IOf_NOLINE): a SCALAR-context readline with `$/` undef on a handle that has
  answered no record since its OPEN is the defined empty string; a repeat read,
  a handle that answered a line or a slurp, a LIST-context read (the empty
  list) and a read FAILURE answer undef.  A `seek` does not reset it; an open,
  a dup and each file `<>` moves to do.  `$.` counts the "" as a record.
  Every kind of handle follows it: a file, a pipe (an exited or a running
  child, `pipe()`), an in-memory string, a `read` / `getc` / `eof` before
  it changes nothing.
  Example: on an empty file `local $/; my $x = <$h>; my $y = <$h>` leaves $x
  "" and $y undef, and `while (<$h>)` runs once.
* **A SYMBOLIC glob name resolves like a static one** (#4310): an unqualified
  `*{"NAME"}` is main's glob when NAME is a forced-main name (`_ INC ENV SIG
  ARGV STDIN STDOUT STDERR ARGVOUT`) or does not begin like an identifier
  (punctuation, a digit, a caret name), and the current package's otherwise.
  Example: `package Foo; print *{"STDIN"}{PACKAGE}` prints `main`.
* **A LEADING `::` names main's stash** (s537a): `::foo` is `main::foo` and
  `::Foo::bar` is `Foo::bar` for every SYMBOLIC name -- a glob `*{"::x"}`, a
  call `&{"::f"}`, `defined &{"::f"}`, and the run-time bareword
  `p-bareword-value "::f"` -- never the current package and never a package
  named `""`; ONE splitter `%p-split-symbolic-name` reads it for the sub
  resolver and the dynamic glob.  Example: `package Other; *{"::m"} = sub
  { 1 }; print main::m()` prints 1.

### 7.6c The FAILURE VALUE of a builtin, and what `kill` accepts (normative, s555b, tasks #7902 #5810 #7903 #7904 #7901)

A builtin that fails answers ONE value, of the kind its pp_ function pushes, in
scalar and in list context alike; the host's own "nothing" is never that value,
because a list consumer reads it as the empty list.  `%p-fail KIND [ERRNO]` is
the one spelling; the kinds are data in `tools/closed-set/builtins-returns.tsv`
(column `fail`):

- `:zero`, the integer 0: mkdir rmdir rename chdir link symlink flock exec, a
  refused `sleep`, `shutdown` whose system call fails;
- `:undef`: open sysopen opendir binmode truncate getc read sysread syswrite
  sysseek, the directory-handle family, a refused `alarm`, every socket builtin
  (`shutdown` on a closed handle too) -- `recv`'s `""` is a SUCCESS;
- `:no`, perl's false: seek (and close, which has its own constant);
- the empty list in list context, undef in scalar: `gmtime` / `localtime` of a
  time out of range (`%p-time-fail`), `readdir`.

`$!` says why: EBADF for a handle that is not open or not open in that
direction, ENOTSOCK for a file given to a socket builtin, ESPIPE for a seek on
a pipe, EINVAL for a target before the start or an illegal WHENCE, and write(2)'s
own errno for `syswrite`.  Example: `my %h = (ok => rename("/no", "x"), k => 1)`
has the keys `ok` (0) and `k`.

"Is this handle open" is ONE test, `%p-open-stream`: it asks the stream the
handle STANDS FOR.  A host whose standard streams are synonyms that stay open
(SBCL) must not ask the synonym: `close STDIN; seek STDIN, 0, 0` is false with
EBADF and the program goes on, as for any closed handle.

`mkdir` without a MODE asks for 0777; the umask applies to that as to an
explicit mode (#7900).

`kill LIST`: the flattened LIST's first element is the signal.  A text that
begins with a letter, after one optional `-`, is a NAME (`SIG` in front
optional, upper case only); an unknown one DIES (`Unrecognized signal name`) and
nothing is sent.  Anything else is a number.  A `-` name or a negative number
signals the process GROUP of each target.  A target that is no number DIES
(`Can't kill a non-numeric process ID`): read as 0 it is the caller's own group.

### 7.7 I/O layers: a handle carries OCTETS unless told otherwise (normative, s470br, task #1115)

perl's default I/O discipline is BYTES, and it is observable in every
byte-oriented use of what was read: `length`, `tell`/`seek` arithmetic, a
checksum, `read`/`getc` counts, and a re-write of the file.  Probed 5.40.3 on a
15-octet file holding U+00E9 and U+2019:

| how the handle was opened | `length` of the slurp | `ord` of the 4th char |
|---|---|---|
| `open $fh,'<',$f`                      | 15 | 195 |
| `open $fh,'<:raw',$f`                  | 15 | 195 |
| `open $fh,'<:utf8',$f`                 | 12 | 233 |
| `open $fh,'<:encoding(UTF-8)',$f`      | 12 | 233 |
| default open + `binmode($fh,':utf8')`   | 12 | 233 |
| `:encoding(UTF-8)` open + `binmode($fh)` | 15 | 195 |

A translator whose strings are Unicode expresses "octets" as **characters
0–255**; PCL opens such a handle with the LATIN-1 external format, which is the
same reading `p-do`/`p-require` use for SOURCE (§9).  Four things decide a
handle's discipline, in this order: the layers in its own open MODE, a later
`binmode`, the `use open` defaults, and failing all three, octets.  The layers
are read LEFT TO RIGHT and the last one that names a discipline wins
(`<:raw:encoding(UTF-8)` decodes, `<:encoding(UTF-8):raw` does not).  The three
standard handles follow the same rule, and `use open qw(:std …)` is what moves
them.

**A SOCKET is a byte handle too (normative, s555f, #7400).**  Until a `binmode`
names a layer, `print`, `syswrite`, `send`, `<$sock>`, `read`, `sysread` and
`recv` carry octets, one character 0-255 each: `print $sock "A\xf8"` puts
`41 f8` on the wire, and the peer's `41 f8` reads back as two characters.
`print` of a wide character writes the string's UTF-8 and warns, as on a file;
`send` and `syswrite` die `Wide character in send` / `in syswrite`.  `send` and
`recv` go past the handle's stream: `send` encodes nothing, `recv` decodes
nothing.  A translator must name the byte format when it makes the socket's
stream; the host's default (UTF-8 here) wrote `c3 b8`, and two programs of the
same host hid it from each other.

**A `binmode` changes the discipline of the ONE handle, never which object the
handle is (normative, s510b, task #2777).**  perl's handle is one IO object
behind every copy, so a binmode through ANY name — a sub's copy of its
argument, `my $g = $fh`, a hash or array element, a closure's capture, an
object's slot, `\*FH`, `*FH{IO}` — is seen by every other name, and the
handle's `$|`, `$.`, `tell` position and a pipe's child stay with it.  A
translator must change the format of the existing stream in place, not open a
replacement and re-point one variable (that leaves every other name on a closed
stream: `sub w { my ($h) = @_; binmode($h, ":utf8"); print $h "caf\x{e9}\n" }
w($fh); close $fh` wrote NOTHING).  An input handle keeps its logical position:
the read-ahead decoded the old way is re-read in the new format.  Only
`open(my $dup, ">&", $fh)` makes a second handle (a new descriptor) whose
binmode is its own.  PCL: `%p-rebuild-fd-stream` re-installs the stream's
routines with SBCL's internal `set-fd-stream-routines`; on an SBCL whose routine
it does not recognise it keeps the old rebuild, which has the hole.

**THE LAYER-STRING GRAMMAR (normative, s470bv, task #1224) — one reading,
everywhere a layer list appears.**  perl's `PerlIO_parse_layers` separates
layers on a RUN of `:` **and whitespace**, and that run may also LEAD the
string, so **the leading colon is OPTIONAL**; a name runs to the next
separator, and a `(...)` argument belongs to the name (a `:` or a space inside
the parentheses does not split it).  Probed 5.40.3: `"utf8"`, `":utf8"`,
`"::utf8"`, `" :utf8"` and `"utf8 "` are the same one layer; `"raw:utf8"` and
`":raw :utf8"` the same two; `"utf8:crlf"` decodes (crlf is transport).  The
SAME grammar serves `binmode FH, LIST`, an open MODE's suffix (where the base
mode is the leading run of the sigils `< > + & = | -` and the whitespace perl
skips there — `"<utf8"`, `"<:utf8"` and `"< :utf8"` are one open), `use open`
(open.pm treats any word that is not `IN`/`OUT`/`IO`/`:std` as a layer
descriptor) and the per-site defaults.  A translator that reads only `:` as a
separator gets two silent wrongs at once: a colon-less list names NO layer, and
a colon-less FIRST layer is dropped — which is how t/op/read.t went 2116/0 →
1852/264 the moment `binmode` became real.
A layer name that answers to no layer is **rejected**, not ignored: perl parses
the whole list before applying any of it, so `binmode` returns false with
`$! = ENOENT` and the handle keeps the layers it had (`":utf8:nosuch"` on a
byte handle stays bytes, `":nosuch:utf8"` does not decode), and an unknown
layer in an open MODE fails the open with the same `$!`.

**The `open` pragma is LEXICAL, so its layers are a COMPILE-TIME fact carried to
each site — never a global the pragma sets when it runs** (task #1222).  A
translator that makes it global gets two silent wrongs the moment bytes are the
default: a module whose own top carries `use open qw(:utf8)` changes its
CALLER's plain `open`, and a pragma inside a block keeps acting after the block
ends (both measured against perl).  Emission is therefore split in two.  The
layers a `use open` puts on ORDINARY opens wrap the site:
`(p-default-layers (IN-LAYERS OUT-LAYERS) (p-open …))`, where the two are layer
suffix strings (`":utf8"`, `":encoding(cp1252)"`, `""` for none) parsed by the
same left-to-right rule as a mode's own suffix, so the mode still wins.  The
wrapped ops are perldoc open's own list — `open` and `readpipe`, hence `qx//`
and backticks — and NOT `sysopen`, `opendir` or `pipe`.  The `:std` half is the
other clock: perl applies it to the three standard handles ONCE, where the
pragma sits, so a list containing `:std` also lowers to `(p-use-open LIST)` in
the compile phase — the only never-loaded pragma with a runtime effect.  `no
open` is a no-op in perl itself (`open.pm` has `import` and no `unimport`).

**Writing a character a byte handle cannot hold is NOT an error.**  perl decides
per STRING, not per character: an SV whose UTF8 flag is on prints as its WHOLE
UTF-8 encoding, so `print $fh "\x{e9}\x{2019}"` on a byte handle emits
`c3 a9 e2 80 99` — the é becomes two octets although one would hold it — with
one `Wide character in print` warning PER ARGUMENT, on by default and
independent of `use warnings`.  A string that fits in octets is written as
octets and does not warn.  A host without an SV flag reads that rule as **"does
any character exceed 255"**, which agrees with perl on every probed shape.
`syswrite` is the exception: perl makes it FATAL (`Wide character in syswrite`,
trappable) because an unbuffered write has nowhere to put the upgrade.

**A MALFORMED input sequence is answered, never a lost read (normative, s536d,
task #4624).**  Every reader of a decoding handle -- readline (each `$/` mode,
list context, slurp), `read`, `getc`, `eof` -- runs inside
`%p-with-input-decoding`: SBCL's stream-decoding-error is answered one BYTE at
a time (its `use-value` restart; `input-replacement` would resync and drop the
stray continuation bytes).  Under an `:encoding(...)` layer the byte becomes
perl's PERLQQ text `\xHH` and a character cut off by END OF FILE is dropped
(perl's STOP_AT_PARTIAL) -- PCL's text is perl's (the warning is
warnings-gated, #221); under the lax `:utf8` layer the byte is its own
character.  perl's lax read keeps the octets in a MALFORMED buffer (`length`
counts by the lead byte's skip, `utf8::valid` is false); a PCL string cannot
be malformed (#1389), so that buffer is approximated, never lost.  Example:
`"a\xE9b\n"` through `:encoding(UTF-8)` reads `a\xE9b\n` (7 characters).

**`PerlIO::get_layers FH` answers the layers PCL APPLIES, and nothing it does
not** (s521b, task #3326 = #139 part (b), ruled s521): bottom first, the base
`unix perlio` of every open descriptor handle, plus `utf8` when its discipline
is UTF-8, or `encoding(NAME) utf8` for another codec; `scalar` for an
in-memory handle, plus its layer spelling (s550b, #6240); the empty list for a closed or unopened handle and for a
value that is not a handle; in scalar context the top entry.  Above the base
the list is the layer SPELLING binmode / an open's suffix applied (normative,
s521e #3515), never one derived from the discipline alone: `:utf8` is `utf8`
(a flag on the top layer), `:encoding(NAME)` is `encoding(CANON) utf8` with
Encode's canonical name (`UTF-8` -> `utf-8-strict`, `utf8` -> `utf8`,
`latin1` -> `iso-8859-1`), `:bytes` drops the top `utf8` flag, `:raw` every
encoding layer and the flag; a handle with no recorded spelling reports what
its format implies.  `:pop` takes
off the TOP layer: an `:encoding(...)` (its flag with it) when there is one,
else the perlio layer (a `:utf8` flag goes WITH it: the handle becomes octets,
the list `unix`), and a base layer comes off the list only -- PCL has no unbuffered
mode, so the handle reads and writes as before; `:perlio` puts the base back.
`crlf` is never reported (PCL does not apply it, #139 part (a)).  Example:
`binmode $fh, ':utf8'` then `get_layers($fh)` is `unix perlio utf8`; one
`:pop` later it is `unix` and the handle writes octets.

**`seek FH, N, 2` (SEEK_END) measures the handle as it stands** (s521b, task
#3023): a descriptor handle's buffered output is written first and its size is
the descriptor's `fstat`, never the size the file had on disk before the
flush; an in-memory handle's size is its text.  Example: `open $o, "+>", $f;
print $o "xyz12"; seek $o, 0, 2; tell $o` is 5.

## 8. Magic globals

All are dynamically-scoped boxes exported from the runtime namespace:

| var | semantics |
|---|---|
| `$_` | default topic. **The transpiler materializes it explicitly at parse time** (`add_implicit_default_param` / `_default_filetest_operand` in `Pl/PExpr.pm`, and the print family in `ExprToCL` `gen_funcall`): Perl's omitted-operand forms — `uc;`, `chomp;`, `length;`, bare `-e`, a bare `/re/` match, and bare `print;`/`say;`/`printf;` — arrive in the tree as `(p-uc $_)`, `(p-=~ $_ …)`, `(p-print $_)`, etc.  **A declared sub's `_` prototype slot takes the same default** (normative, s546a, task #260; `add_implicit_default_param` asks the sub's own record first): perl's `ck_entersub_args_proto` walk -- each supplied argument takes one slot past the `;`s, and when the arguments are used up and the NEXT prototype character is `_`, `$_` is passed (aliased: `sub inc (_) { $_[0]++ }` increments `$_`).  `(_)` defaults with no argument, `($_)` with one, `($;$_)` with two, `($;_)` never; `&f` / `&f(...)` bypass the prototype.  A lone `_` after a sigil is a prototype slot, never a signature parameter (`proto_text_has_named_params`).  **A translator implements no per-op defaulting** — there is no longer any runtime-side `$_` default. |
| `@_` | current sub's args (lexical per `p-args-body`, §5.2) |
| `$@` | last eval error (§6.3) |
| `$1`…`$N`, `%+` | capture groups; set by the most recent successful match (`p-=~` family).  **A SUB FRAME is their scope (normative, s543t, #932's sub half / #2560):** a called sub's matches leave the caller's `$1`..`$N`, `$&`, ``, `%+` as they were once it returns normally (`p-sub-frame` -> `%p-match-scope`: the frame's first successful match snapshots the state it overwrites, the normal exit restores it; the return value is copied first, so `return $1` is the callee's) -- e.g. `if ("49/4" =~ m|(\S+)/(\S+)|) { f($1); f($2) }` reads the caller's `$2` although `f` matched.  **EVERY BLOCK PERL LEAVES IS A SCOPE (normative, s550b, task #684):** an if / elsif / else / unless block, a bare block, a do BLOCK, an eval BLOCK, an eval STRING, a required / used / do FILE's file scope; a while / until / foreach / C-for LOOP -- ONCE, around the whole loop: the body is NOT restored between iterations (probed: `for (qw(a1 b c3)) { print $1; /(\d)/ }` prints the previous iteration's capture); a C-for BODY per iteration; a map / grep / sort block or map / grep EXPR per element; a `for` statement modifier (like its block).  TWO SHAPES, one meaning: `(p-match-scope :exits FORMS...)` for a block a `next` / `last` / `redo` / `goto` can jump out of (`Pl::Manifest::match_scope_facts` finds one of those heads anywhere in FORMS) restores in an unwind-protect cleanup, with the lazy snapshot of a sub frame; `(p-match-scope FORMS...)` for every other block takes a snapshot at entry into a lexical and restores at the normal exit -- only a die leaves such a block early, and the eval that catches it (`p-eval-block`, an unwind-protect) restores last, which is what perl's scope-by-scope unwinding leaves too (s550b: the unwind-protect plus the special in every block cost re/pat.t's compile 57 % more memory).  So a die caught further out, `last` / `next` / `return` out of an inner block all leave the state the scope found.  NOT scopes: an `if` / `unless` / `while` / `until` statement modifier (`Pl::Parser::_desugar_loop_modifiers` makes a while / until modifier a block loop and records it, `Parser2::_from_loop_modifier`), an if / while CONDITION (it belongs to the enclosing scope; a while condition is inside its loop's), a foreach LIST and a C-for INIT (perl evaluates them before it enters the loop: the loop is then not wrapped, `Parser2::_loop_head_writes`).  The runtime takes the scopes it runs (`p-eval-block`, `p-eval`, `p-eval-thunk`, `p-do`, the require loader); the compiler wraps a block in `(p-match-scope FORMS...)` only when the walk below finds a writer in it (`Parser2::_match_scoped`, ExprToCL's map / grep EXPR).  A repeated scope over the same outer state reuses the snapshot that state was restored from (`*p-match-snap-current*`) and a scope whose state is still that snapshot restores nothing.  Perl restores which OP is current while PCL restores the STATE, so a recursive call through the SAME op differs (#5543).  **Only a body that can write the match state carries the scope (normative, s543t2, #5545):** the compiler's walk (`Pl::Manifest::%MATCH_STATE_HEAD`, one registry by name: `p-=~` `p-!~` -- every m// and s///, also inside a map / grep / sort block, an eval BLOCK, an s///e replacement --, a string eval, a file's top level through `require` / `do FILE` / `use`, a format's `write`) adds `:match` to the sub's `:needs`, and a frame whose `:needs` is present without it -- or an anonymous sub's `(p-sub-frame :no-match ...)` -- has no scope; a call is not a writer (the callee has its own frame), and an unproven body (no `:needs`, the v1 seam, a form whose head is a form) keeps the scope -- e.g. `sub gcd { my ($a, $b) = @_; $b ? gcd($b, $a % $b) : $a }` carries none and `sub f { $_[0] =~ /(\d)/; $1 }` carries it.  **TWO SPELLINGS, one meaning (task #851):** `$1`…`$20` are emitted as bare symbols (one runtime special per group — that is what makes a capture read a variable read), and `$21` and up as `(p-high-capture N)`, which reads element N−1 of `@{^CAPTURE}`.  The two agree — `@{^CAPTURE}` is built from the same match RECORD that writes the specials, and it is complete — so **20 is a SPEED boundary, not a semantic one** and a translator may implement either spelling as the same accessor.  What PCL does NOT model is that a capture variable is READ-ONLY in perl (`$1 = 5`, `chop $1`, and `open $99` — which autovivifies into an undef scalar — are all `Modification of a read-only value attempted`); under PCL such a write is a silent no-op (task #873) |
| `$0`, `@ARGV`, `%ENV` | program name, args, environment (`%ENV` writes through to the process).  **An `%ENV` element keeps perl's VALUE while the process sees its export (normative, s543e, task #1030):** a store stringifies a defined value in place (a stored reference reads back as its string, `ref` ''), and an UNDEF store exports `""` while the element stays undef -- `defined` 0, `exists` 1, a child sees an empty variable; `local $ENV{K}` is such an undef element for its extent and the old value (or absence) comes back.  Every `%ENV` reader and writer goes through one value layer (`%p-env-read` / `%p-env-store` / `%p-env-remove`), and an lvalue use of an element (`undef $ENV{K}`, `$ENV{K} =~ s///`, `chop`, `++`, `\$ENV{K}`, a foreach / `@_` alias) gets an element CELL that writes the environment.  Example: `$ENV{X} = undef; print defined $ENV{X} ? 1 : 0, exists $ENV{X} ? 1 : 0` prints `01`.  **As an operand of a list operator `%ENV` / `%INC` spreads to its pairs like any raw `%h` (normative, s553f, #6994):** `{ %ENV }`, push / unshift / splice, join, foreach, map / grep / sort, sprintf, a sub's arguments; the one test is `%p-raw-hash-p` and the one walk `%p-hash-keyval-list`; an emptied `%ENV` is false.  **Every WRITER asks the marker too (normative, s553i, #6995):** `delete @ENV{LIST}` / `delete %ENV{LIST}` (also through a reference, also `delete local`) go key by key through `p-delete` (`%p-delete-slice`, the one slice delete of every hash), and an element of `%INC` as an lvalue is a write-through cell as `%ENV`'s is (`%p-marker-cell-box`): `s/^/x/ for @INC{"A.pm"}` changes the entry.  (Residue: a bare `local @ENV{NEW}` exports `NEW=""`, where perl exports a localized NEW element only once it is assigned; `\$ENV{NEW}` without a write leaves NEW absent, where perl's hash has the key unexported.)  **`$0` is an ORDINARY WRITABLE box** (task #512), initialised by the program preamble to the script the compiler was given — not to `argv[0]`, which under a CL host is the lisp binary and is what no Perl program means by `$0`.  A translator must make it assignable: `$0 = "X"` is a plain scalar store whose value every later read sees, `local $0` saves and restores it, and because a SCALAR in the filehandle slot naming a handle IS that handle (§7.5), `$0 = "H"; print $0 LIST` writes through the handle named `H`.  What PCL does not do — and a host without argv-area access cannot — is the OS-level process rename `ps` reports; see `not-supported.md`. |
| `$ENV{_PCL_RUNTIME_}` | **SYNTHETIC, set by the runtime — the host's own "am I here?" signal** (task #1529).  One key, a closed set of one.  Its value is the host's VERSION string (PCL's is what `pcl --version` prints).  It is present in `$ENV{…}`, `exists`, `keys`, `values`, `each` and every `%ENV` copy, and ABSENT from the real process environment, so **a child process does not inherit it** — that is the contract, not an implementation detail: `$^X` names real perl (§9), so a perl child that saw the key would conclude it runs under the host.  A host child sets its own.  A REAL environment variable of that name always WINS over the synthetic entry, which is what makes writing to it an ordinary `%ENV` write (it exports, as `%ENV` always does); `delete` (and a wholesale `%ENV = LIST`, and `local $ENV{_PCL_RUNTIME_}` for its extent) removes it for the rest of the process.  **A translator that emits for a different host MUST rename it** — the key asserts which runtime is executing. |
| `$!` | last OS error (dualvar: numifies to errno, stringifies to message).  **Also a CANONICAL MAGIC BOX** — see the rule below. |
| `%!` | the errno hash: one key per platform errno NAME, each value magic.  `$!{NAME}` is the errno NUMBER when `$!` holds that errno and `0` otherwise — never `1`, and always defined; a STORE is fatal (`ERRNO hash is read only!`), as Errno's tied hash is.  `keys`/`values`/`each`/`exists` are ordinary hash reads of a REAL table. |
| `%SIG` | signal handlers. **A `__WARN__` handler is NOT RE-ENTERED** (task #1223): perl calls it once and a `warn` raised INSIDE it takes the default action — without that rule the commonest handler idiom in perl's own suite, `… else { warn $_[0] }`, is an infinite loop. **Pre-populated at load with every platform signal name, values undef** (`*p-signal-numbers*`, Config's sig_name order; 67 keys on Linux, `ZERO` excluded exactly as perl does), so `exists $SIG{HUP}` is true before any handler is installed — pragmas like `sigtrap` probe it that way. `__WARN__`/`__DIE__` are *not* keys until assigned. The same table resolves `kill`'s name designators, and its NUMBERS are the platform's (sb-unix constants by name).  **A signal key's value is MAGIC: storing into it installs the OS disposition** — the contract is "The %SIG contract" below. |
| `$.` | line number of the last-read filehandle (per-handle).  Under `<>` it runs ON across the @ARGV files; an explicit `close ARGV` resets it, and a later pass of `<>` over a refilled @ARGV counts from 1 again (normative, s507b / #2684): `while (<>) { print "$.\n"; close ARGV if eof }` numbers each file from 1.  With NO handle current `$.` is its own value: `$. = N` keeps N and a read returns it (s521d, #3518): `$. = 7; print $.` prints 7 before any read.  **An EXPLICIT `close` resets THAT handle's count; a reopen does not** (normative, s543n, task #683; doio.c do_close): after `close $fh` the handle's count is 0, open or already closed, so `$.` reads 0 when `$fh` was the last read and another handle's close leaves `$.` alone; an `open` into a handle that is still open closes it IMPLICITLY and the new file keeps counting from the old count.  Example: `open FH, $a; <FH>; <FH>; open FH, $b; <FH>; print $.; close FH; print $.` prints `30` |
| `<>` with @ARGV empty | (normative, s543n, task #4846) a PASS of `<>` ends when it has consumed @ARGV (perl's nextargv sets IOf_START again): the NEXT `<>` or `eof()` with @ARGV still empty opens `-` (STDIN), once per pass, with `$.` from 0 and `$ARGV` `-`; a refilled @ARGV is read after the rest of that STDIN.  Example: `@ARGV = ($f); my @a = <>; open STDIN, "<", $g; @ARGV = (); print scalar <>` prints $g's first line |
| `eof()`, `*ARGV`, `local *ARGV` | (normative, s507c, tasks #2703 #2666 #2669) `eof()` WITH EMPTY PARENS is `(p-eof-argv)`: the end of the pseudo-file of every `<>` file, true only at the end of the LAST one -- it opens the next file to look, as perl's nextargv does (so `$ARGV` moves), and bare `eof`, `eof(ARGV)` and `eof ARGV` test the current `<>` file.  The ARGV GLOB is what `<>` reads first: `*ARGV = *DATA` (in a BEGIN block too, where DATA opens later -- a glob alias to a handle not yet open follows it when it opens) makes `<>` read DATA and only DATA, and so does `*ARGV = $fh` with a lexical handle; an explicit `open(ARGV, ...)` is read first and then `@ARGV`.  `local *ARGV` / `local *ARGVOUT` localize the `<>` state and the in-place edit with the glob, so an inner `while (<>)` under them leaves the outer in-place edit running.  Example: `BEGIN { *ARGV = *DATA } print while <>;` prints the DATA section. |
| `$?` | the RAW WAIT STATUS of the last child: `exit << 8`, or the signal number in the low byte when it was killed -- perl's own encoding, never a bare exit code (normative, s492c, task #2101).  **Every path that reaps a child writes it**: `system`, a pipe-handle `close`, `wait`/`waitpid` AND ``` `cmd` ``` / `qx` / `readpipe` in BOTH contexts.  A host that leaves it untouched after a command capture is SILENT-WRONG in the commonest failure check a script has (`my $out = `cmd`; die if $?;`) -- the value then belongs to some earlier `system`, or to nothing.  A shell that cannot be STARTED gives perl's `-1` with `$!` set (see 7.5b).  **A program run by an EMULATED exec passes its wait status on whole** (normative, s543n, task #2594): a host that cannot replace its own image (SBCL) runs the exec'd program as a child and waits -- the child of a LIST or command pipe open, of `fork` + `exec`, and `exec` itself; when the program is killed by a signal, the waiting process must die by the SAME signal (its default action), never exit with the signal number as a code, or the parent's `$?` reads `SIG << 8`.  Example: `open(my $f, "-|", "sh", "-c", 'kill -TERM $$'); my @x = <$f>; close $f; print $? & 127` prints 15.  **`$?` is a WRITABLE INTEGER variable** (normative, s495f, tasks #2009/#2031): `$? = N`, compound and list assignment and a write through `\$?` all store, and a store keeps perl's integer (`$? = "7abc"` reads 7, `$? = 3.7` reads 3).  The runtime's own writers store into whatever `$?` is BOUND to, so inside `local $?` a child's status lands in the local value and the outer one returns at scope exit.  **The END phase reads and sets it**: END blocks see the status the program is leaving with (`exit N`'s N, an uncaught die's status, 0 at the natural end even after a failed `system`), each (LIFO) sees the previous block's assignment, and the process then exits with `$? & 255` -- `END { $? = 5 } exit 3` exits 5. |
| `$$` | the CURRENT process id, REFRESHED in a forked child (normative, s492c, task #2094).  A host that copies it at image start leaves the parent's pid in the child, where `kill SIG, $$` then signals the PARENT and `"/tmp/x.$$"` collides between the two -- silent, and the sort of bug a program only meets in production.  Both fork paths (the bare `fork` and the pipe-open fork) write it. |
| `${^GLOBAL_PHASE}` | (normative, s507c, task #2761) `START` while the main program compiles (its BEGIN blocks, UNITCHECK, a `use`d module), `CHECK`, `INIT`, `RUN`, `END` while END blocks run, `DESTRUCT` after them; set at the two boundaries the runtime owns (`p-run-compile-phase-blocks`, `%p-run-end-phase`).  A module required at run time, and a BEGIN inside a run-time eval, sees `RUN`. |
| `$^X` | the perl a child process should run: `$PERL`, else the first executable `perl` on `$PATH`, else `perl` — read when the process STARTS (normative, s507c, task #2689), never a value baked into a saved core.  Example: `PERL=/opt/perl pcl -e 'print $^X'` prints `/opt/perl`. |
| `$a`, `$b` | sort comparator operands (per-package defvars) |
| `$^W` | the program's warnings flag: a WRITABLE box, 0 unless the program (or `-w` / a `#!perl -w` line, which compile to a leading `BEGIN { $^W = 1; }`) sets it (normative, s506f).  Nothing in the runtime gates a diagnostic on it.  **`local` of any caret variable (`$^W`, `$^I`, `$^A`, …) binds the RUNTIME's symbol** -- the binding place is spelled exactly as a read is (`|$^W|`): under `:invert` a bare `$^W` token names a different, down-cased symbol, and the `local` silently did nothing.  Not modelled: perl's set-magic (`$^W = 5` reads 1, `undef` reads 0; task #2668). |
| `$\`, `$,` | output record / field separator. **Both are UNDEF until the program sets one** (task #465) — the separator defaults are asymmetric and a translator must copy the asymmetry, not normalize it: `$/` is `"\n"`, `$;` is `"\034"`, `$"` is `" "`, `$!` is the errno dualvar, all DEFINED. An empty string here is invisible on the write side and wrong on the read side (`defined($,)`, `$\ // ","`, `length($\)`), which is what made it silent. `print` treats undef as "print nothing between/after", and a DEFINED separator is stringified and used — a NUMBER included: `local $, = 0; print "A","B"` prints `A0B`, `local $\ = 0` ends with `0`, and an object's `""` overload is its text (task #2778, s510b: the readers had tested *string-ness*, so every number was unset). **`say` appends `"\n"` INSTEAD of `$\`, never as well as it** (task #500), while `$,` still separates its arguments; `printf` appends neither. perl does not *localize* `$\` over the call — an overload or tie handler that runs while an argument stringifies still reads the program's value (probed s442d) — so the terminator is passed to the one writer (`%p-write-list`), not bound over it. |

**The %SIG contract** (normative, s494g, task #2107).  A host that treats
`%SIG` as a plain hash runs no handler but ALRM's, lets `^C` print its own
backtrace, and EXITS 0 on SIGTERM — a supervisor then reads success.

- **A store into a signal key installs the disposition at once.**  A code ref
  or a sub NAME installs one dispatcher; `"IGNORE"` ignores; `undef`, `""`,
  `"DEFAULT"`, `delete $SIG{NAME}` and the end of `local $SIG{NAME}` restore
  the DEFAULT.  A delete (a slice delete too) also removes the KEY,
  and the next store to it installs again (#7101).  An unqualified name is stored as `main::NAME` (always `main`,
  whatever the current package); `IGNORE`, `DEFAULT`, `""` and a name holding
  `::` or `'` are stored as given.  The dispatcher reads the handler AT
  DELIVERY, so reassigning needs no re-install, and calls it with the signal
  NAME as `$_[0]` (the canonical name: `CHLD`, not `CLD`).  A name that
  denotes no defined sub does nothing.
- **Perl's defaults, not the host's.**  With no handler, INT, TERM, ALRM and
  the rest end the process BY THE SIGNAL (the parent sees `$? & 127`), with no
  END blocks and no buffer flush, as perl; PIPE's default is also death, so a
  producer writing into a closed pipe (`prog | head -1`) stops.  With
  `$SIG{PIPE} = "IGNORE"` the write returns false and `$!` is EPIPE.  An
  INHERITED ignore (`nohup`'s HUP, a background job's INT, a parent's
  `trap "" PIPE`) reads back as `"IGNORE"` and stays in force until the program
  stores into the slot — on every signal, including the ones the host resets
  at start-up (the dispositions are read BEFORE the host installs its own) —
  except CHLD, which perl itself resets to the default.  A write that fails
  (EPIPE with PIPE ignored) returns false and DISCARDS its unwritten buffer; the
  handle keeps an error flag, so its `close` answers false;
  when the final flush of STDOUT at exit fails, `Unable to flush stdout:
  <strerror>` goes to STDERR and an exit status of 0 becomes 1.
- **Delivery (s554f, #6903).**  An arriving signal is only MARKED; its handler
  runs at the next SAFE POINT, or at once inside a REGION ("Safe points and
  regions" below) -- never inside a runtime operation, as perl never runs one
  inside an op.  Handlers run in the PROGRAM's thread.
  - A signal a process sends ITSELF (`kill USR1 => $$`) is handled before
    `kill` returns.
  - Signals that wait together run in SIGNAL-NUMBER order, each once however
    often it came.
  - While a handler runs, the SAME signal waits until it is over; ANOTHER one
    nests, at the handler's own safe points.
  - A handler that DIES unwinds from the safe point or region it runs at to the
    nearest `eval`: also out of the primitive the signal interrupted (every
    wait below, and `kill` itself).  A primitive's own failure handler never
    takes the handler's die for its failure (s543l, #5380 #2260, the #2062
    rule; the target of a `$x = <FH>` the die interrupted keeps its value,
    where perl's is "": #5383).  The signals that waited behind a dying handler
    stay marked and run when the NEXT signal arrives, not before (perl's
    `PL_sig_pending` is cleared first; probed 5.40.3).
  - `$!` and `$@` are the program's again after a handler that RETURNS (#7350).
  - A handler that returns ends the calls perl lets fail with EINTR: `sleep`
    (it answers the seconds slept), 4-arg `select` (-1), `accept`, `connect`,
    `recv`, `send`, `sysread`, `syswrite`, a waiting `flock`, the open of a
    FIFO -- false, `$!` = EINTR (#7351).  The others go ON after it: `readline`, `read`,
    `getc`, `eof`, `print`, `wait` / `waitpid`, `system`, qx, a pipe's `close`.
    A signal the PROGRAM has no handler for interrupts neither: `select`
    restarts with the time left when the host's own signal machinery (SBCL's
    SIGCHLD bookkeeping when a child exits, the collector, a thread
    interruption) breaks it with EINTR (s543ae, #5384).
  Handlers survive `fork` in both processes; a program started by `system`,
  qx or `exec` starts with default dispositions.
- **CHLD** is also the host's own (child bookkeeping): the Perl handler runs
  AFTER the host's, and is held back while `system` / qx wait for their
  child, so a reaping handler (`waitpid(-1, WNOHANG)`) never takes their
  status.  **`"IGNORE"` reaps the program's `fork` children** (s550a, #6310):
  the host's handler stays and a reaper chained after it asks, BY PID, only
  the children `fork` made (the runtime records them; a pipe open's child is
  its handle's, a `system` / qx child the host's, and `waitpid(-1)` is never
  called).  So an exited child is gone (`kill 0, $pid` answers 0), and a
  `wait` / `waitpid` for one blocks until it has exited and then answers -1
  with `$!` = ECHILD and `$?` = -1 (WNOHANG: 0 while it runs) -- the kernel's
  SIG_IGN, as perl has it.  A child that was already a zombie when `"IGNORE"`
  was stored is waited for with its status (Linux reaps no zombie at the
  store).  Not followed (docs/not-supported.md `ns-sig`): `system`, qx and a
  pipe open's `close` keep the child's status where perl's answer -1.
- **Runtime-owned signals.**  The signals the host itself catches at start-up
  (derived from the running image, never listed: on SBCL 2.6 / Linux ILL TRAP
  ABRT BUS FPE SEGV USR2 URG — USR2 is the garbage collector's stop signal)
  cannot take a Perl handler: the store is kept and readable, the handler is
  NOT installed, and one `PCL: %SIG: …` line says so (docs/not-supported.md
  "%SIG").

```perl
$SIG{TERM} = sub { unlink $lock; exit 0 };   # (p-setf (p-gethash %SIG "TERM") (lambda …))
$SIG{HUP}  = "reload";                        # reads back "main::reload"
{ local $SIG{ALRM} = sub { die "timeout\n" }; alarm 5; ...; alarm 0 }
```

**Safe points and regions** (normative, s554f, #6903).  Two CLOSED sets; a new
runtime loop over Perl code, or a new call that can wait, joins one of them.

SAFE POINTS (`%p-sig-poll`: read one global flag, compare, branch; the handlers
run out of line):

1. the end of each round of a loop: the two drivers every loop form expands
   through (`%p-loop-driver`, `%p-do-loop`);
2. the entry of a sub, after `@_` is bound and before the first statement:
   `p-sub-frame`, the one frame of a named, anonymous and method call;
3. `redo` (`p-redo`, lexical or labelled; the dynamic one in
   `%p-dyn-loop-exit`) and each round of `p-goto-region`;
4. `goto LABEL`: the compiler emits `(progn (p-signal-point) (go :LABEL))`, in
   every direction;
5. each element of a `map` / `grep` block, each comparison of a `sort` block or
   sub, each round of an `s///g` (`first`, `any`, ... are Perl loops);
6. BEFORE a store into a signal's %SIG slot and before `local $SIG{X}` /
   `local %SIG` is undone: a signal that came earlier runs the handler that was
   in force;
7. BEFORE `fork`, `exec`, `exit`, `system` and qx start;
8. the end of a region, of a held write, of an `eval` (inside it: that eval
   catches the handler's die), and of `kill`.

A straight run of statements with no loop and no call has none
(docs/not-supported.md `ns-signal-safe-points`).

REGIONS (`%p-blocking`, `%p-with-signals-held`; without a handler installed: one
test).  A region holds the WAIT and nothing that runs Perl code or stores a
result; its flag is off while a handler runs.

- `:restart`, the handler runs there and the operation goes on: the record read
  of `readline`, the read of `read`, `getc` and `eof`, `wait`, `waitpid`, the child of
  `system` / qx / the emulated `exec`, a pipe close's wait, and every REGEX MATCH
  (at the scanner, the engine's one entry; the code of an `s///e` is outside);
- `:eintr`, the call is left and its safe point runs the handler: `sleep`,
  `select`, `poll`, `connect`, a waiting `flock`, the open of a FIFO, and the wait
  for readiness before `accept` / `recv` / `sysread` / `send` / `syswrite`
  (`%p-wait-fd`: apart from the call, so nothing the kernel handed over is lost;
  a socket's own SO_RCVTIMEO / SO_SNDTIMEO -- the kernel is asked, per
  descriptor -- ends the wait with EAGAIN).
  Only a due HANDLER leaves the call: a slot that went to IGNORE or DEFAULT
  after the signal came is acted on in place;
- a STREAM: one operation on that stream's buffer (`print` / `printf` / `say` /
  `syswrite`, `close`, and every flush: `$| = 1`, before a child starts, a
  re-open, `binmode`, at exit): the signal waits for its end -- unless the write
  is BLOCKED (the descriptor takes no byte), where the handler runs at once, so
  `alarm` + `die` leaves a print into a stalled pipe.  (Without the hold a
  handler that printed wrote the interrupted line twice, #2375.)

Regex match state is *global-with-dynamic-save*, exactly Perl: a failed
match leaves `$1` from the previous successful match intact.

**`$&`, `` $` `` and `$'` are DERIVED, not stored** (normative, s450u / task
#477).  A successful match records the subject string and two offsets; the
three variables are cut from them the first time a program reads one, and the
cut is memoised until the next successful match.  This is perl's own rule and
it is not an optimisation a translator may skip: building them eagerly makes
every scalar-context `m//g` loop QUADRATIC, because each of the N matches
copies the whole subject twice (measured before the change: `while ($x =~
/./g) {}` over 100 000 chars 3.4 s, 200 000 chars 12.8 s, where perl does
1 000 000 in 0.09 s).  Two consequences for a translator: a deferred cut is
only correct in a runtime whose string writers COPY (PCL's do — lvalue and
4-arg `substr`, `tr///`, `chop`, `vec`, the magic increment all build a new
string, so `$x =~ /cd/; substr($x,0,1) = "Z"` still answers from the subject
as it was at match time); and the three names then hold no value in their
symbol at all, so the symbolic-reference rule below has to reach them through
their getter rather than through storage.

**SO ARE `$+`, `$^N`, `%+`, `%-`, `@-`, `@+` and `@{^CAPTURE}`** (normative,
s473v / task #1804) — the same rule as `$&`, one step further.  A successful
match records the subject, the whole-match offsets and the register offsets
(copied out of the engine's vectors, so a later FAILED attempt cannot corrupt
what the program is still entitled to read), and those seven are built from
the record the first time one of them is read.  `$1`…`$20` stay EAGER, because
they are the ones programs actually read.  **WHEN a derived match variable's
value is fixed is the MATCH, not the read** — a read after a later match sees
the later match, and a read after a FAILED match sees the last successful one,
exactly as `$1` does.  Two consequences a translator must keep:

* `%+` and `%-` PERSIST across a failed match.  perl does not clear them per
  ATTEMPT (probed 5.40.3: `"ab" =~ /(?<f>a)(?<s>b)/; "zz" =~ /(q)/` leaves
  both keys), and a runtime that clears them there is wrong twice over — the
  answer and the cost.
* **`@-`/`@+` ELEMENTS ARE MAGIC SCALARS**, as perl's are: `\$-[0]` saved
  before a later match reads the LATER match through the ref (probed).  So the
  elements cannot be materialised as plain values on read — they are permanent
  cells that compute from the record — while a COPY (`my @c = @-`, `push @a,
  $-[0]`) copies the VALUE at the copy, and a WRITE through one is perl's
  `Modification of a read-only value attempted`.  That copy rule is general:
  **an array store of any computed-magic scalar stores its value** (`push
  @lines, $.` records each line number, task #683).

**A SYMBOLIC scalar reference reaches the magic globals** (normative, s446j /
task #505).  `${"1"}` is `$1`, `${"10"}` is `$10`, `${"&"}` is `$&` — perl
names them like any other package variable, and the value is undef only when
the variable is.  This is a rule about *storage*, which is why it was missed:
a runtime that keeps its magic scalars RAW in their symbol (as PCL does — the
capture groups are not boxes) must not answer a symbolic-ref read from the
box table alone.  **Writing one dies** `Modification of a read-only value
attempted` for the regex-result family — a name that is all digits with no
leading zero, plus `&`, `` ` ``, `'`, `+` — *even for a group the last match
never had* (`${"7"} = 1` dies with no match at all, probed); `${"0"}` (the
program name) and `${"007"}` (an ordinary variable — a capture name has no
leading zero) are writable.  A NUMERIC-valued name (`my $n = 5; ${$n}`) is
perl's same rule.  **A RAW number is a symbolic name (normative, s543m,
#5353)**: a hard reference never reaches `p-cast-$` unboxed, so a raw number
(a literal, an arithmetic result, a sub's value, a raw-slot lexical) reads and
writes the variable its STRING names -- `${ +1 }` is `$1`, `${ +1 } = 5` dies
read-only.  A BOXED number stays the value: the box model drops the reference
wrapper on a container read, so it is indistinguishable from a referent box
-- task #551 has the measurement.

**A COMPUTED MAGIC GETS A CANONICAL BOX** (normative, s450t / task #561).  A
magic scalar whose *emission* is an ACCESSOR CALL rather than a variable
reference — today `$!` and `$^E`, both `(p-errno-string)` — must ALSO exist as
the variable its glob slot names (`|$!|`, `|$^E|`), holding a magic cell whose
getter and setter ARE that accessor and its `setf`.  The reason is structural:
**a glob slot IS a variable, and a scalar slot's value IS the p-box**, so
`*Y = *!` is box aliasing and needs no per-name case in the glob path — but a
slot with no variable behind it copies nothing, and `$Y` then reads `""` where
perl reads the strerror text.  One state, two doors: the box and the accessor
read the same place and cannot disagree.  The same rule gives `${"!"}` and
`\$!`-through-an-alias their values.

**A GLOB'S SCALAR SLOT ALWAYS EXISTS** (normative, s536g / task #4604).
`*x{SCALAR}` is a reference to the package scalar of that glob, which the
read CREATES (undef) when nothing used it -- gv_fetchpv's GV_ADD makes the SV
slot of every glob -- for a name nothing mentioned, a `Symbol::gensym` glob
and a lexical handle's glob alike; `*x{ARRAY}` / `*x{HASH}` / `*x{CODE}`
answer undef until used, as in perl.  Example: `ref(*main::never{SCALAR})`
is `SCALAR`, and `${ *{gensym()}{SCALAR} }` is undef rather than a dereference
of undef (YAML::PP's represent_glob reads every slot that way).  The reference is
made by `p-backslash` (s552c), so it is a reference wherever it goes: returned
from a sub (`sub s { *{"P::x"}{SCALAR} }`) it stays one -- it was unboxed to
the VALUE on its way out, and Package::Stash's `get_symbol('$x')` read a string.

*Boundary (accepted, probed):* perl's `*! = *src` REPLACES the glob, so
afterwards `$!` is `src`'s plain scalar and the magic is gone; PCL's plain
`$!` keeps computing, because its emission never reads the slot.

**Element access names the AGGREGATE, so the sigil swap precedes the magic
table.**  `$!{ENOENT}` is an element of `%!`, not a subscript on the errno
accessor; a container whose scalar spelling renders as a compound FORM is
re-rendered from its `%`/`@` spelling instead (`Pl::ExprToCL::_bare_container_sym`).

## 9. The load model and string eval

Generated files are loaded form-by-form; a `use`/`require` triggers
transpilation (or cache lookup) of the target module and loads it inline,
recursively.

**`@INC` at program start is perl's, in perl's ORDER: the `-I` entries
(command-line order), then `PERL5LIB`, then PCL's shim `lib/`, then perl's own
directories — and never `"."`, the script's directory, nor the PCL tree
(normative; s499g task #2442, s499j task #2462).** ONE derivation,
`PCLPaths::program_inc`, builds it for the preamble, for the transpiler's
module resolver and for `pcl`'s script-cache seed: the transpiling perl's
`@INC` with the shim inserted in front of the first `%Config` library
directory and every ABSOLUTE entry naming the PCL root or its `tools/lib`
removed (so `require Pl::Parser` from a program dies "Can't locate", as in
perl).  perl 5.26+ has no `"."` and never had the script's directory; a
program asks for them the perl way — `use lib`, `FindBin`, `-I`, `PERL5LIB`.

**A shim that wins by NAME (normative, s499j, task #2462).** A `lib/` shim
whose first 60 lines hold `# pcl-shim: must-win` is found BEFORE `@INC` is
searched (runtime `%p-must-win-shim`, transpiler `Pl::Parser::must_win_shim`
— both read the marker, so a module is parsed from the file it is loaded
from).  The marker is DATA in `lib/` (rule 9a) and belongs on a shim whose
real module cannot run under PCL: the XS modules (`List::Util`,
`Scalar::Util`, `Sub::Util`, `POSIX`, `Fcntl`, `Socket`, `Cwd`,
`Time::HiRes`, `MIME::Base64`, `IO`, `mro`, `version`), `Test::More` and
its family (Perl over PCL's TAP kernel, s555ae), and two pure-Perl
modules MEASURED to fail when perl's own copy is on `PERL5LIB` — `Carp`
(croak undefined, #2491) and `Math::BigInt::Calc` (hangs).  Every other shim
follows the order above, so a user's `-I` copy of it wins, as in perl.

```perl
# PERL5LIB=<dir holding perl's real List/Util.pm>:
use List::Util qw(sum); print sum(1,2);   # 3 -- the shim, not the XS module
# pcl -I mine prog.pl, mine/File/Spec/Functions.pm exists: that copy loads
```

**`use lib LIST` is `lib->import(LIST)` with perl's own `lib.pm`
(normative, s499j, task #2464)** — the LIST is evaluated as an ordinary
expression at compile time; the import unshifts it in one step (source order
kept), puts an existing `$dir/$archname` etc. in front, and removes later
DUPLICATES (a directory already on `@INC` moves to the front).  `no lib
LIST` is `lib->unimport(LIST)` (`p-unimport`): every instance leaves `@INC`.

**`no MODULE [VERSION] [LIST];` is `BEGIN { require MODULE;
MODULE->VERSION(VERSION); MODULE->unimport(LIST) }`** (normative, s552i, task
#6842): `(p-eval-always (p-unimport "MODULE" LIST …))` where a `use` line's
`p-use` stands, for every module but the pragmas the compiler owns (strict,
warnings, feature, utf8, … -- those are compile-time regions plus their %INC
entry).  An explicit empty list loads without the call; a module without an
`unimport` is a no-op (an AUTOLOAD is not asked); `caller` inside it is the
package of the statement; a module that is not in `@INC` dies there, as in
perl.  Example: `use namespace::clean; sub keep {5} no namespace::clean;`
ends the cleaning region, so a later `use namespace::clean` leaves `keep`.

A `require`/`do` of a FILE path is used as
given when it is absolute or starts with `./` or `../`
(`%p-explicit-path-p`, perl's `path_is_searchable`); any other name is
searched in `@INC` only — the cwd is not consulted.
The rule is about the PATH, not the suffix (normative, s507b / #2687): `require
"./M.pm"` loads that file as given, keyed in `%INC` as `./M.pm`; only a
non-explicit `Foo/Bar.pm` is a module name.
A `require` of a FILE is a RUN-time statement (normative, s507b / #2686): a literal
path lowers to `(p-require-file "PATH")` in place, never wrapped for the compile
phase, so the file's top level runs after the program's earlier statements on
every run, the script cache's fasl-building first run included (its prototypes
are read statically at transpile time).

```perl
# prog.pl beside Foo.pm, run from that directory:
eval { require Foo; 1 }                     # false under perl and PCL alike
use FindBin; use lib $FindBin::Bin; use Foo; # found
```

**`%INC` records every successful `use`/`require`, including the ones PCL
does not actually load (normative, s443h/task #511).** Perl's key is the
relative path (`strict.pm`, `File/Basename.pm`) and its value is the file
that was opened; programs read both (`require Foo unless $INC{"Foo.pm"}`,
`if.pm`'s string require, `IO/Handle.pm`'s `!$INC{"IO/File.pm"}`). PCL
deliberately loads no `.pm` for two classes -- a lexical pragma (there is no
`$^H` bitmask to set) and an XS-only module -- and each still gets its
`%INC` entry, whose value is the file that *would* have been loaded,
resolved through `@INC` (falling back to the relative path when `@INC` does
not hold it). Codegen emits `(p-note-inc "strict")` for a pragma `use`/`no`
(compile phase, since perl's is a `BEGIN`) or `require` (in place); `p-use`
records the other one on its own no-load exit. `p-note-inc` **loads
nothing**, so it must never be emitted for a module that might still have to
arrive — an entry satisfies `p-use`'s already-loaded guard, and `no Moose`
(which perl requires) is deliberately not routed through it. Not yet
recorded: `use constant` / `vars` / `lib` / `base` / `parent` / `overload`,
which PCL also handles without a load.

**An XS module with no built artifact is NOT INSTALLED (normative, s491a, task
#1917).** A `.pm` whose body bootstraps a loadable object (`XSLoader::load`)
is found in `@INC` on any host where perl has the module installed, so PCL
transpiles and runs it and the bootstrap fails. That failure signals a MARKER
class (`p-xs-no-artifact`): an ordinary perl string die — same text
(`Can't locate loadable object for module M in @INC`), same trappability, same
uncaught exit — plus a class. Where it escapes on its own (a direct
`XSLoader::load`, an inner `eval` that catches it) nothing changes. When it
escapes a module's **own top-level load**, the `require`/`use` frame that owns
that load converts it into perl's module-not-found die,
`Can't locate M/Path.pm in @INC (the module is XS and has no PCL build -- …)`,
which is what the ecosystem's `/\ACan't locate \Q$file\E /` wrappers read as
"not installed"; no `%INC` entry is written, and the negative answer is
remembered for the process. The innermost require frame wins (CL searches
handler clusters innermost-first), so a nested require of a *different* XS file
names that file, as perl does when it is genuinely absent.

```perl
# on a host where perl has Class::XSAccessor installed, PCL has no build:
eval { require Class::XSAccessor; 1 }    # $@ = "Can't locate Class/XSAccessor.pm in @INC (…"
```

**`do FILE` records its own entry, and the moment matters (normative, s470br,
task #1116).**  Perl writes `$INC{FILE}` as soon as it has OPENED the file,
keyed by THE STRING THE CALLER WROTE (`"./t.pl"`, `"inc.pl"` — not the resolved
path) and valued at the path opened.  Probed 5.40.3: a file that compiles and
then DIES still leaves the entry (`$@` is set and the entry is there), so does
one that returns FALSE, and one that could not be OPENED leaves none — so the
write belongs after the read and before the compile.  `do` itself never
CONSULTS `%INC` (two `do`s of one file run it twice); only `require` does, which
is why the missing write made `do FILE; require FILE` run every side effect
twice.  PCL's value is an absolute native path rather than perl's literal
spelling, the same divergence `require "./file.pl"` already has.

**The COMPILE PHASE of the whole file precedes the RUN PHASE of any of it
(normative, s436).** Perl compiles a file before it runs a line of it: every
named sub is defined and every `BEGIN` has run before the first run-time
statement, no matter where in the file they sit. A generated file reproduces
that with two groups of top-level forms, in this order:

1. **compile phase**, one group per package section in source order — the
   section's package preamble and `(in-package …)`, its declarations, a
   `package NAME VERSION` section's `$VERSION` assignment (perl sets it as
   the `package` statement is COMPILED, so it precedes every `BEGIN`, `use`
   and sub of the section — s437; **inside a string eval the same assignment
   goes at the head of the eval's compile group and is spelled for the REGION
   package, not for the eval's root** — s484a / #1587), its
   captured `use`/`require`/`BEGIN` declarations, and its sub definitions,
   scheduled blocks and **`use overload` registrations** interleaved by SOURCE
   POSITION (so a `BEGIN` sees exactly the subs written above it and none
   below).  `(p-register-overloads "Pkg" …)` is a compile-phase member because
   perl's `use` is a `BEGIN`: the handler table is installed while the file
   compiles and is therefore in force for every run-time statement of the file,
   wherever the pragma sits (#1507).  A translator that emits the registration
   at the statement's run position gives a class written at the END of a file
   its `sub new` (correct — subs are compile-phase) and not its `""` handler;
2. `(p-run-compile-phase-blocks)` — UNITCHECK and CHECK in reverse
   registration order, then INIT in source order (§the phase boundary);
3. **run phase**, one group per section in source order — an `(in-package …)`
   to put the READER back where that section's symbols resolve, a
   `(p-set-current-package …)` for `caller()`/`__PACKAGE__`, then the
   section's run-time forms.

A section is a top-level `package` switch, so a single-package file has one of
each group and the split is invisible. The rule is load-bearing exactly when a
file has more than one: emitting a whole section at a time — its run phase
included — puts a LATER section's compile phase after an EARLIER section's
run-time code, which perl never does (tasks #456, #469; the two shapes are a
cross-section forward call and a `BEGIN` that could see a run-time
assignment). A translator that emits sections whole reproduces the bug.

Note what may NOT be done instead: hoisting a definition on its own, above its
own section's declarations, compiles that section's `p-defcell` symbol-macro
as a plain free variable. The unit is the whole compile phase.

**Declarations are define-once.** Both declarers initialize a variable only
when it is not already bound — `defvar` by definition, `p-defcell` by an
explicit guard (`%p-cell-bound-p`: "does the GLOBAL value exist", 7.2). This is load-bearing, not tidiness: the same name
can be declared by more than one section of a file *and* by more than one
file, and a module can be loaded twice; an unconditional initialization
would wipe a value an earlier declaration's code had already assigned. A
translator that lowers these declarations to plain assignment introduces a
silent wrong. `eval "string"` calls the transpiler *at runtime* on the
string (`docs/eval-lexical-capture.md` is the original design note;
§9.1 below is normative). Calling context does not propagate into
string eval (documented divergence). Translators targeting environments
without a runtime compiler must either bundle one or reject `eval EXPR`
programs — there is no static escape.

**A module loaded from its TEXT is read from a plain stream** (normative,
s508a, task #2764): a die during the load — caught by the caller's `eval {
require M }` or not — writes nothing but the program's own output.  (SBCL's
source loader prints a "While evaluating the form starting at line N" herald
for every serious condition, but only on the form-tracking stream LOAD opens
for a pathname.)  A fasl load prints none either; neither path changes which
modules load compiled.

**A phase block is a sub: `return` leaves the BLOCK (normative, s555r,
#7564).**  A BEGIN / UNITCHECK / CHECK / INIT / END body that holds a `return`
of its own (none that a sub nested in it takes) is lowered inside
`p-sub-frame`, the frame every sub body has; the value goes nowhere, and what
the block switched (`package X;`, a `local`) comes back on that exit too.  A
block without one keeps its statements bare, so that in a `p-BEGIN` each stays
a top-level form.  Example: `END { print "a\n" } END { return if $ok; ... }`
runs both blocks.  A translator that emits only the phase wrapper has no frame
for the `return` to leave.

### 9.0a A required file is a UNIT, not a program (normative, s507c, task #2690)

Every generated file, a module's included, ends its compile phase with
`(p-run-compile-phase-blocks)`.  Only the MAIN program's is the program's
compile->run boundary.  The loader of a required file (a `use`, a `require`,
an extension) runs it with fresh UNITCHECK / CHECK / INIT queues
(`%p-load-unit`), and the file's boundary runs ITS UNITCHECK blocks only.  However
the load is left (a normal return, or a die part-way that an `eval` catches)
the CHECK and INIT blocks the file compiled are placed on top of the
caller's queues as if pushed there — while the main program is still
compiling (a `use`, a `BEGIN`-time `require`) they therefore run at the main
boundary, CHECK newest first, INIT in compile order — and once the main
boundary has passed they are dropped (perl's "too late to run"; the warning
itself is warnings-gated and absent).  Example, probed:
`BEGIN {print "b1\n"} CHECK {print "c1\n"} use M; CHECK {print "c2\n"}` with
`M` holding `UNITCHECK {print "mu\n"} CHECK {print "mc\n"}` prints
`b1 mu c2 mc c1`.  A translator that drains the global queues at every file's
boundary runs the program's CHECK blocks at its first module's boundary, which
is how `pcl -c` said `syntax OK` before a later `use` could fail.

**The end-of-compile queue** (normative, s552c, task #6634).  Beside the
UNITCHECK queue every unit has a queue of code to run when it has compiled:
`builtin::queue_end_of_compile(CODE)` (`%p-queue-end-of-compile`) puts CODE
on the queue of the unit COMPILING NOW and answers 1, or answers undef when
no unit is compiling, and CODE then never runs.  The unit's boundary
(`p-run-compile-phase-blocks`, `%p-run-end-of-compile-hooks`) runs its queue
OLDEST FIRST, in void context, before its UNITCHECK blocks; code queued by
that code runs too.  "Compiling now" is dynamic, as perl's `%^H` is: a
module's `import` reached by `use`, and a used module's own run phase, run
while the IMPORTING file compiles, so what they queue is that file's.  Each
queue therefore knows the queue it was opened inside (`%p-load-unit` opens
it, `(HOOKS . OUTER)`), and its boundary hands the rest of the unit's load
to OUTER; the main program's outer is `:closed`, so code queued at run time
-- a module required at run time, after its own boundary, included -- never
runs.  A module fasl build's compile pass, whose `use` imports run again
when the fasl loads, queues into a discarded queue.  A string eval is no
unit: what it queues goes to the unit compiling around it, or nowhere.
Probed against the real B::Hooks::EndOfScope 0.28 in its pure-Perl mode
(perl 5.40.3): `BEGIN { on_scope_end {A}; on_scope_end {B} } UNITCHECK {U}`
runs A B U; a run-time `on_scope_end` in a `use`d module's body runs at the
end of the file holding the `use` line, in registration order with that
file's own hooks and the one its `import` queues.  perl runs such code when the
innermost LEXICAL scope being compiled ends, PCL when the unit ends
(not-supported ns-scope-end-is-unit-end); `lib/B/Hooks/EndOfScope.pm` is
written on this queue.

### 9.0b An @INC element that is a reference is a HOOK (normative, s531a, task #1815)

`require` (`p-use`, `p-require-file`) and `do FILE` (`p-do`) walk @INC in
order and CALL a hook in its place (`%p-require-locate`, `%p-do-locate`): a
CODE ref with (the element, NAME); an unblessed ARRAY ref through its `[0]`
with the array as the first argument; a blessed object through `INC` (an
`AUTOLOAD` answers for it) with the object as invocant, else `INCDIR` (its
list is searched as directories), else a blessed CODE ref is called as code
and a `""`-overloaded object is a directory, else perl's die
`Can't locate object method "INC", nor "INCDIR" ...`.  The answer is read
in order -- an optional ref to the initial source, an optional filehandle,
an optional CODE ref (a generator with no handle, a line filter over one:
`$_` holds the line, a defined return is the new status, 0 ends it and that
call's text still counts) and its state; nothing usable means "next
element".  %INC then holds the hook element itself unless the hook stored
an entry; an explicit path that does not open is offered to the hooks only.
The text is spooled to a private temporary file and loaded on the uncached
path.  The DIRECTORY resolver `p-find-module-in-inc` (the cache's
dependency check, PCL's own lookups) skips hooks and never calls one.
Example, probed: `unshift @INC, sub { return unless $_[1] eq 'A.pm'; open
my $fh, '<', \"package A; sub v {7} 1;"; $fh }; require A; print A::v(),
ref $INC{'A.pm'}` prints `7CODE`.

### 9.0c A required file has a VALUE (normative, s531a, task #1688)

`require` answers the value of the file's last run-time statement the first
time it loads the file (1 afterwards) and dies `NAME did not return a true
value` when that value is false -- `%INC` then stays without the entry.  The
emitter states the value: a module unit's last run statement is wrapped
`(p-unit-value FORM)`; a statement whose CL value is not perl's (a
statement-modifier `if`/`unless`, a bare or `do` block, a multi-form `progn`)
is followed by `(p-unit-value-assumed)`, which the loader reads as true; a
unit under `module_true` (perl 5.37+, `use v5.38`) starts its run phase with
`(p-unit-module-true)` and answers 1.  A top-level `return EXPR` ends the
file with EXPR as its value (`p-load-module-cached` catches `p-return`'s
throw; it used to return from the require's CALLER).  The value rides the
emitted text, so the fasl-cached load answers exactly what the text run
does.  Example, probed: `M.pm` = `package M; sub f {} 0;` makes `eval {
require M }` die `M.pm did not return a true value`; `package M; +{ k => 1
};` makes `(require M)->{k}` 1.

A top-level `return` answers by the `module_true` state AT THE RETURN (perl
marks the op where it is compiled): the emitter wraps it `(p-unit-return
T-OR-NIL FORM)`, and only falling off the end reads the end-of-file state
(task #4168).  A module unit's LAST segment is lowered in tail position, so a
statement modifier, a bare block or an `if`/`unless` there carries perl's
value -- the tail machinery a sub's implicit return uses -- and is wrapped
`(p-unit-value …)` whatever its head.  A file that DIES while it loads leaves
`$INC{NAME}` = undef (`exists`, not `defined`) and the die is raised again as
MSG . `Compilation failed in require` at the require's own location; a
require that finds an undef entry dies `Attempt to reload NAME aborted.`
instead of running the file again; a FALSE file leaves the entry absent
(%p-require-run, task #4162).  A require that FINDS its file clears `$!`, so
a die while it loads exits 255 unless the file itself left an errno (task
#4166).  Example, probed: with `D.pm` = `package D; die "dm\n";`, `eval {
require D }` twice gives `dm\nCompilation failed in require…` then `Attempt to
reload D.pm aborted.\nCompilation failed in require…`, and D's body ran once.

### 9.0d A version requirement is CHECKED (normative, s550f, task #1689)

**The perl PCL answers as** is ONE triple, `*p-perl-version*` (5.40.3, the
version whose features and `Config` PCL carries): `$^V` (a v-string), `$]`
(5.040003), the checks below and `lib/Config.pm`'s `version` /
`subversion` all read it -- there is no second copy (it was 5.30.0 in
`$]`/`$^V` beside a 5.40 Config, #871).

`use VERSION` / `require VERSION` lower to `(p-eval-always (p-require-version
"LIT"))` (a `require` where it stands): the literal is parsed as perl reads
it (`5.006`, `5.6.1`, `v5.10`, `5.010_001`) and compared against the triple;
an older running perl dies `Perl vX required--this is only vY, stopped`,
with perl's `(did you mean vM.N.0?)` hint for a decimal like `5.10`.  `no
VERSION` lowers to `(p-no-version "LIT")`, which dies `Perls since vX too
modern--this is vY, stopped` when the running perl is that version or newer.
The feature-bundle half of `use VERSION` is unchanged (§3.2h, #455).

`use Module VERSION [LIST]` passes the version literal's VALUE to `p-use` as
`:version` (a number, a string, or `(p-version-string …)` for a v-string);
after the load and BEFORE the import -- also when the import list is `()` --
`p-use` calls `Module->VERSION(VERSION)` as a METHOD (`UNIVERSAL::VERSION` or
the module's own override, perl's order), whose die propagates out of the
`use`.  The version token is read by ONE function
(`Pl::Parser::use_module_version_token`) for both the check and the import
list (which skips it).  Every shipped shim (`lib/**/*.pm`)
of a module perl 5.40.3 ships carries that perl's `$VERSION` of the module
(the s550f review ruling; the table and its exceptions are
`Pl/t/core-deps-01.t` section 4).  Not checked: the version of a pragma PCL
lowers itself (`use strict 1.0`; the handler-list reader of `use overload
1.0 LIST` skips the same token `use_module_version_token` names), of an
XS-only module, `use_ok` / `require_ok`'s version argument
(`not-supported.md` ns-version-check-gaps).  Example, probed:
`use List::Util 99;` dies `List::Util version 99 required--this is only
version 1.63`; `eval "use 7; 1"` is false with `$@` = `Perl v7.0.0
required--this is only v5.40.3, stopped …`; `no 5.006;` dies and `no 7;`
passes.

**A must-win shim answers for the copy it displaces (normative, s554v, task
#6711).**  A must-win shim (section 9) is loaded in place of whatever copy
`@INC` holds, and a dual-life module is routinely installed newer than perl's
core copy.  So when a requirement FAILS against the `$VERSION` of a class
whose `%INC` entry is its must-win shim, by any door (`use M V [LIST]`,
`M->VERSION(V)`, `UNIVERSAL::VERSION`), the check looks for the first file of
that module name on `@INC`, in perl's order, that is not the shim (an `@INC`
hook is skipped, never called) and reads its version STATICALLY: the first
statement that gives the module a version -- `$VERSION = LIT;`, with `our`,
as `$M::VERSION`, inside `BEGIN {`, or `package M LIT` -- when `LIT` is a
quoted string, a decimal or a v-string.  Nothing of the file is run; any
other version statement (computed, a list assignment, `my`, under an `if`)
gives no answer.  When that version meets the requirement, `$M::VERSION`
becomes it and the check passes; else the die stands.  A check that passes
asks none of this.  Example, probed: with a built Compress::Raw::Zlib 2.214
on `-I`, `use Compress::Raw::Zlib 2.214;` passes and `$VERSION` is 2.214;
without it the line dies `... required--this is only version 2.212`.

`UNIVERSAL::VERSION` (`pl-VERSION`) takes its arguments as a LIST and
flattens it, like `isa` / `can` / `DOES` (#3280): a class's own `VERSION`
that ends in `shift->SUPER::VERSION(@_)` or `UNIVERSAL::VERSION($c, @_)`
hands its `@_` on as the raw vector, and that vector -- an empty one too --
is not the requirement.  The requirement is the second flattened argument
when there is one; none is perl's usage die `Usage: UNIVERSAL::VERSION(sv,
...)`.  A version text that is not one dies with perl's exact text, `Invalid
version format (non-numeric data)` (the perl-oracle rows compare it); a
raw `@_` vector cannot be told from an array REFERENCE at the reader (both
are the CL vector), so the flattening at entry is the guard, not a test
there.

### 9.0e What is true WHILE a file loads (normative, s556g, #8621 #8654 #8659 #3201)

**Its `%INC` entry is there.**  `$INC{NAME}` is written when the file is FOUND
and before it is compiled (`%p-require-run`), so its BEGIN blocks and its body
read it, and what the file does to the entry (deletes it, stores its own)
stands.  The entry is the recursion guard; there is no other: a `require` of
the same file from inside it answers 1, a `use` calls the import on what is
defined so far.  A failure ends as 9.0c says: undef after a die, no entry after
a false value, none for an XS module with no build.

**Its package is the LOADER's until its first `package` statement.**  perl
compiles a required file in the package of the `require` / `use` that loads it.
A file with code in front of its first `package NAME;` -- anything but `use
strict` / `warnings` / `feature` / `utf8` / `integer` / `bytes`, a version, a
`package NAME {...}` block or a lone literal
(`Pl::Parser::unit_in_callers_package`) -- is compiled with `package LOADER;`
in front of its text (`pl2cl --module --package LOADER`).  Its manifest says
`package<TAB>caller`, and the runtime keeps ONE CACHE ENTRY PER LOADING PACKAGE
for such a file (`*p-unit-package*`, part of the entry's key); every other file
has one entry whoever loads it.  Loaded from main it is the plain entry.  The
first loader wins within one run: `%INC` has the file.  Example: `package Zz;
require "./part.pl";` with `part.pl` = `sub f { __PACKAGE__ } 1;` defines
`Zz::f`, not `main::f`, and it answers `Zz`.

**A `use` line's place in the compile phase is its END.**  perl runs a `use` or
a phase block when it has parsed the whole statement, so one inside its argument
or its body runs first: `use constant K => do { package P; use List::Util
'sum'; sum(1, 2) };` is 3.  (The LIST itself is evaluated before the module is
loaded, where perl loads first: NS:ns-use-list-before-load.)

**The compiler's search list has the `use lib` paths it can compute.**  A LIST
of literals, `.`, `__FILE__`, `$0`, a variable whose module's facts overlay
calls it the script's directory (`$FindBin::Bin`) and calls the overlay says
the compiler may run (`dirname`, `File::Spec->catdir`) is evaluated at
transpile time (`Pl::IncDirs`); so is the LIST of `BEGIN { unshift @INC, LIST
}` / `push`.  Any other makes that statement unread and the run-time `@INC` is
right all the same; only the facts of a module found through it alone (its
prototypes) are missing.  A MODULE's own unit has no script directory: its text
is compiled once for every program.

### 9.1 The string-eval protocol (normative, s295)

String eval must let the eval'd code *read and write* the enclosing
scope's `my` variables by their **source names**, even though the
compiler may have let-bound, renamed, or package-promoted those
variables. Perl's own mechanism is pad lookup at the eval site; PCL
reproduces it with three cooperating pieces. An implementer in another
language needs exactly these three; each is described by its observable
contract.

**Piece 1 — the eval site: `(p-eval STRING ALIST)`.** At every `eval
EXPR` call site (literal or dark/dynamic string — the two are handled
identically), codegen passes an alist literal of the **let-bound**
lexicals in scope:

```lisp
(p-eval $code
  (list (cons "$x" $x__shadow__2) (cons "$x" $x) (cons "$y" $y__lex__0)))
```

Each key is the variable's *original Perl source name* (the string the
eval'd code will use); each value is the live container — a scalar box,
array, or hash — that the compiled code binds under its (possibly
renamed) symbol. Keys may repeat: resolution is first-match, so the
alist is ordered **innermost binding first**. Concretely,
`_eval_lexical_alist` strips the `__lex__N`/`__shadow__N`/`__file__N`/
`__cond__N` rename suffixes to recover the key and, within one key, orders shadow renames
by descending `N` (deeper shadows have higher counters) with the plain
unrenamed name last. After the let-bound pairs it appends the
**cross-package span pairs** (see piece 3). The alist is rebuilt at each
call — it snapshots which bindings are live at that site, not their
values (values live in the shared containers).

**Piece 2 — the eval body: free variables become parameters.** The
runtime transpiles the string in the caller's Perl package (result
cached under `(string . package)`), then reads and evaluates the
generated forms one at a time (so an `(in-package …)` inside the eval
text takes effect before later forms are read). Variables that are
*free* in the eval'd code — used but not declared by it — are compiled
to parameters of a wrapper lambda:

```lisp
(p-eval-thunk '("$x" "$y") (lambda ($x $y) …body…))
```

`p-eval-thunk` resolves each name via `p-eval-lex-lookup` (piece 3) and
applies the lambda to the resulting containers.  The parameter is the name's CL spelling and the
LOOKUP name its PERL spelling, the site alist's key, also for a name only an
interpolation spells (normative, s543y, task #5645): `"$é"` leaves no AST
symbol, only the emitted `|$é|`, and the thunk asks for `"$é"` --
`(p-eval-thunk (list "$é") (lambda (|$é|) …))`.

**A capture the text re-declares (normative, s543b, task #4796).** When the
eval text DECLARES a name the site alist carries (`my`, `state`, `our` or a
parameter, anywhere in the text) AND reads or writes the caller's variable of
that name somewhere -- a use the binder resolves to the outermost pad: an
initializer (a declaration is visible from the next statement only), a use
before the declaration, a use outside the declaring block -- exactly those
uses (`Binder::uses_of` of the capture, each as spelled) take a fresh body
symbol `NAME__evalcap__N`, and the thunk keeps `"NAME"` as the LOOKUP name;
the text's own declaration and its uses keep `NAME`.  One spelling never names
two variables inside the lambda, so neither the free-name set nor a raw-scalar
verdict of the text's own `my` can claim the caller's.  Example: `my $x = 7;
print eval 'my $x = $x + 1; $x'` prints 8 (was 1), compiled as
`(pcl:p-eval-thunk (list "$x") (lambda ($x__evalcap__0) (p-let (($x :scalar
(p-+ $x__evalcap__0 1))) $x)))`; `eval '$x = 5; { my $x = 3 } 1'` writes the
caller's `$x`.  The rename depends on the capture NAMES, which already key the
eval cache (#296-B1).

**What a bare name in eval text denotes (normative, s543h; #2630 #2557 #2091
#4821).**  The text is compiled in the SITE's pad, so a bare `$x` / `@x` / `%x`
in it is, in this order: (1) a lexical the text itself declares; (2) a
LEXICAL of the site -- a key of the site alist, which is EXACTLY the caller's
lexicals the eval word's pad sees (below); (3) an `our` ALIAS the site's pad
sees, or one the text declares -- its DECLARING package's variable; (4)
otherwise the package variable of the positional package (a leading `package
X;` region's X, else the eval's package).  Only (2) is a `p-eval-thunk`
parameter.  (3) and (4) are package CELLS, declared in the eval unit's head
like a file's globals and read through the cell at every use -- a parameter
bound once at eval entry was a snapshot that `local` (which installs a fresh
box in the cell, `p-local-cell`) and a glob assignment never reached; a name
homed outside the eval's package takes the qualified spelling
(`Parser2::_requalify_eval_text`, the binder's `requalify_home`) in EVERY
spelling the name has -- `$x`, `${x}`, `$#x`, `$#{x}`, `${x}[0]`, `${x}{k}`,
interpolated text: `eval q{package Bar; ${s}}` reads `$Bar::s` (a name spelled
only in braces is a requalifier candidate, `_brace_name_refs`; so is it under
a `package` statement in a sub body).  What the
SITE hands over: the alist (per eval WORD: the let-bound pairs; the PROMOTED
file cells and the source-rewritten `state` cells whose declaration the
binder says the word's pad sees -- `_publish_eval_cell`,
`_state_eval_visibility` -- qualified with the declaring package from another
one; a named sub's state cells, `_eval_state_captures`; the span pairs) and,
on the feature list, one pseudo-feature `our:CANON=PKG` per `our` alias the
word sees (`Binder::ours_visible_at`; a LITERAL operand that never spells the
name leaves it out).  Both join the cache key (capture names, features);
the wire is unchanged.  Examples, one per kind: `my $d = 1; $Other::d = 2;
sub f { $d } eval q{package Other; $d}` is 1 (the lexical: the #470 mangle's
pair); `our $o = "m"; eval 'package Foo; $o'` is "m" (`$main::o`); `state
$s = 5; print eval '$s'` prints 5 (the cell); `eval q{our $x = 1; sub s {
$x } sub t { local $x = 2; s() }}; print t()` prints 2 (the cell, not a
snapshot).  An eval BEFORE a declaration, or in a sub defined above it, sees
the package variable.

**The text's own declaration shadows a site lexical (normative, s543k,
#5126).**  Kind (1) includes an `our` of the text: `our NAME` in eval text is
a new pad entry, so from the declaration on (in its block) NAME is that
package's variable although the site alist carries a lexical NAME -- a
capture the text DECLARES (`Binder::text_declares`: a `my` / `state` /
`our` / parameter of the text) is no thunk parameter, and a use of the
caller's lexical (before the declaration, outside its block) took
`NAME__evalcap__N` (#4796).  Example: `{ my $o = 2; eval 'our $o; $o = 9;';
print "$o $main::o" }` prints `2 9` (was `9` and undef).

**`evalbytes` is a string eval (normative, s543k, #5271).**  `evalbytes EXPR`
(the keyword: the feature in force, or `CORE::evalbytes`) takes the SAME site
inputs as `eval EXPR` -- the alist, the features, the `our:` aliases, the
context bind -- `(p-evalbytes STRING ALIST FEATURES)`; the runtime refuses a
character above 0xFF at the call (perl's croak, catchable by an outer `eval
{}`), then compiles exactly as `p-eval` (one cache key: PCL reads every eval
text as octets).  Every "a string eval is here" test of the compiler asks
ONE word list, `Pl::PExpr::TokenUtils::eval_word` (`eval`, `CORE::eval`,
`evalbytes`, `CORE::evalbytes`), so no lexical is promoted, frozen in a raw
slot or licensed for a handle close because "no eval names it" beside an
`evalbytes`.  Example: `use feature "evalbytes"; sub f { my $y = 7;
evalbytes q{$y + 1} }` returns 8 (was 1).

An eval whose whole body is one `package X; …` region takes a third
argument — the region's CL package designator:

```lisp
(p-eval-thunk (list "$Z") (lambda ($Z) …body…) :|Foo::Bar|)
```

With it, `p-eval-thunk` binds `*package*` to X's CL package (find-or-
create, `:use '(:cl :pcl)`) around **both** the free-name resolution and
the body. Perl says the current package inside such a region *is* X, and
every unqualified-name resolution in the runtime asks `*package*` that
question: `p-eval-lex-lookup`'s stop 2/3 below, `%p-symref-box` and its
array/hash siblings, `p-use`'s default import target, `p-bless`'s empty
class, the symbolic funcall/coderef resolvers. Without the argument
(any eval that is not a single region) `*package*` stays the caller's,
which is equally what Perl says. The thunk is emitted whenever a region
package is present, even with an empty free-name list — the binding's
main effect is on the body. The eval TEXT was read in the caller's
package before the thunk runs, so the lambda's own symbols are
unaffected by the binding.

**An eval text with several package sections is ONE region of its own
package, every `package` statement lowered IN PLACE (normative, s551e,
#6306; it was refused, "multiple package sections").**  A text the three
collapses above do not take -- two statement-form switches, two block
forms, a bare block whose packages cannot be flattened, a single switch
after leading statements the M1 whitelist declines -- and therefore every
`do FILE` of a file with two `package` statements, is compiled from the
document's top-level statements AS WRITTEN: no section is opened, no bare
block is flattened (it keeps its scope), and each `package NAME;` /
`package NAME { }` takes the in-place arm a switch inside a block or sub
body of a FILE takes (`Parser2::_lower_package_stmt`): sub names,
`__PACKAGE__`, a one-argument `bless` and `use ... :into` from the
Environment's package stack, globals homed by the binder's positional
package, `p-set-current-package` at run time (restored when the eval
returns).  There is no region argument, so `*package*` stays the caller's,
as it does under the in-place arm in a file (a symbolic reference, a BEGIN
block's symbolic reference and a one-argument `bless` in a later section
were probed right: they read the Environment or `*pcl-current-package*`).
Every `package NAME VERSION` statement of the text sets its
`$VERSION` at the head of the compile phase.  Example: `eval q{ package A;
sub f { 1 } package B; sub g { 2 } A::f() + B::g() }` is 3, and a `do FILE`
of `{ package D1; sub f {} package D2; sub g {} }` defines `D1::f` and
`D2::g`.

**The method-name operand, and `not` (normative, s553h, #6977 #6999 #7260).**
After `->` a method name is a word or a SCALAR operand: `$m`, `$$m` (any
number of `$`), `${ EXPR }`; all lower to `(p-method-call OBJ NAME-FORM
ARGS...)`, a trailing `(LIST)` being the arguments.  `not` is loose, but it
opens a term wherever a term may start, a ternary's ELSE arm included, and
its operand ends with that arm: `C ? A : not B` is `(p-if C A (p-not B))`.
`not` directly followed by a parenthesised list is a CALL, so a term:
`not(0) + 5` is `(p-+ (p-not 0) 5)`.

**`package main;` lowered in place is a package like any other (normative,
s553h, #7243).**  A unit starts in ITS package -- a file and a `do FILE` in
main, a string eval in its CALLER's -- and is read there; after a
`package main;` in the text, or in a sub body / `if` block / `do` block of
another package in a file, a name of main is spelled `main::pl-f`,
`main::$x` whenever the reader's package is not main
(`Pl::Environment::must_spell_package`, the one predicate for the call, the
sub and constant definition and the `our` alias; it was "main is always
bare").  Example: `sub mm { "m" } package AH; eval q{package main; \&mm}` is
`\&main::mm` (was `\&AH::mm`).  A bare name where main IS the reader is
unchanged.

Because the containers
are bound as ordinary lexical parameters, everything inside the body —
including closures and **named subs the eval defines**, which outlive
the eval — captures the *containers themselves*. Writes (`$x = 84`
box-sets the scalar box) are visible to the enclosing compiled code and
vice versa, with no copy-back step.

**The pad-chain continuation (`%p-eval-env%`, s383/#295).** Perl
compiles eval'd text *in the pad chain of the eval site*: an eval site
**inside** the eval'd text sees the text's own lexicals and then the
enclosing scope at the outer site — and a named sub the eval defines
keeps that chain when called after the eval has returned. The site
alist reifies the outer link, but `*p-eval-lex-alist*`'s dynamic
binding dies with the eval, so the compiled body lexicalizes it: when
any eval site occurs in the compiled text, the body (inside the thunk
lambda when one is emitted, as the single body form otherwise) is
wrapped in

```lisp
(let ((%p-eval-env% pcl:*p-eval-lex-alist*)) …body…)
```

and every eval site *emitted in eval mode* appends `%p-eval-env%` to
its site alist — `(p-eval $code %p-eval-env%)`, or
`(p-eval $code (append (list own-pairs…) %p-eval-env%))` when the site
has let-bound pairs of its own (own pairs first: they are inner scope).
Named subs close over `%p-eval-env%` like any lexical, which is what
makes the chain survive the eval's extent; nested evals thread it (each
nesting level's `%p-eval-env%` binds to the alist its own `p-eval`
received, which already carries every outer level). This is **not** a
fourth resolution stop — it rides the site alist, stop 1 below.
Implementers must not substitute an ambient/dynamic hand-off: a sub
merely *called* from eval'd code must not see the eval's lexicals, and
only lexical capture makes that distinction.

**Piece 3 — name resolution: `(p-eval-lex-lookup NAME)`.** Exactly
three stops, in order:

1. **The site alist** (`*p-eval-lex-alist*`, dynamically bound by
   `p-eval` for the extent of the eval): first `string=` match wins.
   This is how let-bound lexicals — including seam shadows — are found,
   and why alist order encodes shadowing depth.
2. **The named global of the current package**: intern NAME (through the
   same case transform the reader applies to generated code) in the
   package current at the eval site; if that symbol is bound, its value
   is the container. This is how file-scope lexicals are found — see
   the alias rule below.
3. **Autovivify**: an unbound name yields a fresh container chosen by
   sigil (`$` → undef box, `@` → empty array, `%` → empty hash),
   matching Perl's global autovivification inside eval. The fresh
   container is **installed** as the symbol's global value (s304), so a
   later eval of the same name finds it at stop 2 — a package global
   used *only* inside eval strings persists across evals, exactly like
   Perl's autovivified global. (Before s304 this accidentally worked
   via a phantom `defvar` the enclosing file emitted from scanning the
   eval string literal's innards; that scan bug is fixed, so the
   install is now load-bearing.)

**The alias rule (v2 renamed cells).** v1 `defvar`s every file-scope
lexical under its *original* name, so stop 2 finds it for free. v2
renames such cells (`$x__file__N`, §2b.3) precisely so they cannot
poison unrelated `let`s — which would make them invisible to stop 2.
The fix is one runtime primitive:

```lisp
(p-alias-eval-cell '$x $x__file__0)   ; (setf (symbol-value '$x) cell)
```

emitted by codegen **at the renamed declaration's run position,
immediately after its initializing assignment** (after, so the decl's
own RHS — including an eval in it — still resolves the name to the
*outer* variable). It stores the cell's container as the value of the
original-name symbol in the declaring section's package (the quoted
symbol is unqualified: the reader interns it under the section's
`in-package`, which is by construction the declaring package). Both
rename families that produce file cells flow through it: span promotion
(W10) and capture promotion (M-C/M-F) of a SEGMENT-extent lexical -- in the
PROGRAM unit neither takes an alias any more: the capture promotion's cell
since s543h (#2630), the SPAN promotion's since s543k (#5270, normative):
every eval word whose pad the binder says sees the declaration carries its
pair (`_publish_eval_words`, the span pass's `_publish_span_cell`), and the
alias wrote the lexical's box into the package variable of its name (`my
$d; $main::d = 2; sub f { $d }` made f read 2; `my $x = "lex"; package Foo;
sub g { $x } package main; $main::x = "pkg"` made g read "pkg").  An eval
before the declaration, or in a sub defined above it, reads the package
variable (`$main::y = "glob"; print eval q{$y}; my $y = 1; package Bar; sub
h { $y }` prints `glob`, was empty).  **A
BLOCK-extent capture promotion never takes the alias** (normative, s537b,
#4461): whatever declares it -- a single `my $x` or a multi-name
`my ($r, $x)` -- its cell joins the eval-site alists under the original name for the
block's extent only (the per-site pair, M5), because the alias would outlive
the block — `{ my $got; sub rec { … $got … } eval '…' } print $got` printed
the cell where perl prints the package variable.

Consequences an implementer must preserve:

- **One storage location per name.** The alias target is the *same*
  global slot a plain un-renamed file lexical or package global uses.
  There is deliberately no side registry: two storage locations with a
  fixed precedence would let a stale entry in one permanently shadow a
  live binding in the other (the s294 registry bug). Any later
  declaration of the same name — renamed (re-alias) or plain (defvar +
  assign on the same symbol) — takes the slot over from the moment it
  *executes*, giving v1's time-ordered last-declaration-wins model.
- **Emission is gated per file** (`_file_has_str_eval`): the alias call
  is emitted only when the file contains at least one non-block `eval`.
  A file without string eval is **byte-identical** to before and pays
  zero runtime cost; the gate may over-fire on non-eval uses of the
  word (`->eval`, `eval =>` …), which adds only an inert one-write
  call. Dark strings cost nothing beyond literal ones — the mechanism
  never inspects the eval'd text at compile time.
- **In a non-program unit the alias is the known residue** (#2633,
  task #2640).  Since #2633 such a unit's cells are unit-unique
  (§2b.3 "PER UNIT"), and a cell that would have been an identity cell
  is also published as a site pair (the #2285 `eval_span_captures`
  pair, value = the mangled cell), so the unit's own eval sites need no
  alias.  The alias is still emitted there, because a NAMED sub defined
  inside an eval string whose own runtime eval names the unit's lexical
  (`eval q{ my $yyy = 9; sub fred3 { eval '$yyy' } }`, perl's
  t/op/eval.t 56–63) is reachable no other way — measured: suppressing
  it for non-program units loses exactly those 8 rows.  While it
  stands, it replaces the declaring package's same-named global for
  every other unit (a caller's `$c` reads the unit's cell after the
  `do`).
- **Nested/late evals work with an empty alist.** A sub defined inside
  an eval string, called later, whose body does `eval '$x'`: the site
  alist is empty by then, and stop 2 finds the aliased cell — the same
  path v1 takes. Nothing from any site alist is ever persisted.
- **Cross-package spans still need site pairs.** Stop 2 interns in the
  *eval site's* package, so a cell aliased in the declaring package is
  invisible to an eval in a later `package` segment. For those, the
  span pass publishes the original-name → package-qualified-cell pair to
  the eval WORDS that see the declaration (s543k, #5270) and, for a
  word-less site only (an eval inside interpolated text, `s///ee`), per
  extent segment; piece 1 appends them after the let-bound pairs
  (`(cons "$x" MAIN::$x__file__0)`). They are position-static and carry
  no lifetime hazard.

**Piece 4 — the eval site's SUB TABLE (normative, s513d, task #2870).**
perl compiles an eval's text against the LIVE stash, so every prototype the
program has at the eval site governs how the text parses.  The request
therefore carries, besides the text, the package, the capture names and the
features, the `NAME=PROTO` pairs of the PROTOTYPED subs visible there
(`%p-eval-visible-protos`): every prototyped sub of the eval's own package by
its bare name, a prototyped sub of ANOTHER package by the qualified name
the text spells (`Other::f 1, 2`), and, qualified too, every prototyped sub of a
package the text names in a `package` statement (`eval 'package T; mk { 3 }'`:
perl reads the rest in T's stash, #8623; a scan of the text, so a word `package
T` in a string only adds pairs).  However the sub got its name — declared in
the file, glob-assigned, imported, made by an earlier eval or by
`set_prototype` — the registry `prototype()` reads is the source, so a
RUN-TIME install before the eval counts (perl: the eval's compile sees the
table as it is at run time).  The compiler registers the pairs as prototypes
in force from the text's first statement (site-less `from_module` records:
a definition or a `use` inside the text replaces them), never under a
built-in's name (displacing a built-in is the override registry's question).
A sub WITHOUT a prototype is not sent: an unknown word followed by a term is
already a list call.  The pairs JOIN THE EVAL CACHE KEY and the disk stem,
sorted — the same text under two different visible prototypes compiles twice.
Example: `sub un ($) { "u:$_[0]" }  print eval q{join "|", un 1, 2}` prints
`u:1|2` (was `u:1`).  Guard `Pl/t/eval-proto-01.t`.

**Deliberate divergences** (all shared with v1, listed in
`docs/not-supported.md` where user-visible): after the alias executes
(a cell of a non-program unit -- #2640; a span cell of the program unit no
longer takes one, s543k #5270),
an explicit fully-qualified `$Pkg::x` names the lexical's cell rather
than a distinct package global — exactly v1's defvar-under-original-name
behaviour. Calling context (`wantarray`) does not propagate into the
eval. Only scalar cells are aliased today; a file needing
container-capture-by-eval, or a renamed cell nested inside an outer
`my` of the same name (whose alist pair would always win stop 1), gates
to v1 (§2b.4).

### 9.2 The generation stamp is a promise (normative, s402)

**Line 1 of every file PCL emits is `;;; pcl: pipeline=v2 gen=<generation>`,
where `<generation>` is the value of `cl/pcl-runtime.lisp`'s
`*pcl-cache-generation*` at the moment of emission.** It is a comment, so it
carries no semantics for a translator — but it is a *stable interface*, and
tooling is entitled to key on it. Two consequences, both already relied on:

- **Staleness is checkable without re-running the compiler.** The three
  transpiled artifacts checked into the tree (`cl/pcl-pack.lisp`,
  `cl/pcl-mro.lisp`, `cl/pcl-warnings.lisp`) are just emitted files, so their
  line-1 stamp says which compiler built them. `Pl/t/artifact-staleness-01.t`
  compares each stamp against the live generation, which is why an
  emission-changing commit that forgets `tools/rebuild-pack` fails a row the
  same session instead of drifting for forty generations (#331). The
  artifacts are *discovered by the stamp*, not by a list — anything under
  `cl/` whose first line carries it is an artifact and is checked.
- **The module cache keys on it.** A cached module transpile is only reused
  when its generation matches, so bumping the generation string is what makes
  an emission change take effect for already-cached modules.

Two obligations follow, and both are gated: an emission-changing commit
**bumps** the generation (or stale cache entries are silently reused), and it
**regenerates the artifacts** in the same commit. The stamp's *format* is
part of the promise: a single line, first line of the file, matching
`^;;; pcl: pipeline=\S+ gen=(\S+)`. `Pl/t/no-hardcoded-paths-01.t` cites it
too — it is the marker that tells a generated artifact apart from a
hand-written source file, which is the difference between "this path is a
bug" and "this path is a build-machine artifact of the emitter".

### 9.2b A cached module entry, and what makes it valid (normative, s470bw)

**A cache entry is three files under `~/.pcl-cache/modules/`, named by one
key: `sxhash(<the module's absolute path> | <generation> | "v2" |
<compiler fingerprint>)`.**

**The compiler fingerprint** (`p-compiler-stamp`; task #1119, extended by
#1843) is what identifies *which compiler* wrote the entry, because the
generation string says only what a session intended. It hashes, by path plus
mtime and size:

1. the PCL tree's own root path, every `Pl/**.pm` one directory deep, and
   `pl2cl`;
2. the **perl binary** a transpile will run — the first `perl` on `$PATH`,
   which is what `run-program … :search t` execs;
3. **PPI's own sources** — the `PPI.pm` this program's `@INC` resolves plus
   every `PPI/**/*.pm` beside it;
4. the **environment that SELECTS an emission** — `PCL_OPT`,
   `PCL_NO_RAW_VERDICT`, `PCL_FACTS` and `PCL_IR_PLAIN` (task #1861), with
   unset and empty collapsing to one answer because the compiler reads both
   as off.

2 and 3 are normative because **the emission is a function of PPI's token
stream**: PCL's tokenizer repairs are keyed on one PPI's output, so an
in-place PPI upgrade (or a same-version perl rebuild) changes what a
transpile produces while leaving every module path, every module's content
and every PCL file untouched — the one case where nothing else in the key
moves. It is mtime+size and never a version string: `$PPI::VERSION` does not
move for a patched PPI, `$]` does not move for a rebuilt perl. An input that
cannot be located is recorded as a count of zero, so "PPI was not findable"
hashes differently from "PPI was found" rather than both collapsing to an
empty run. **4 is the same rule from the other side**: those four
variables choose *which compiler runs*, so an entry written under one
setting must be unreachable from a run under another — before #1861 a
`PCL_OPT=none` run silently reused the entry an optimized run had written,
which made the registry's own promise ("`PCL_OPT=none` is the general-form
compiler") false on a warm cache.

The transpiler's own prototype memo (`Pl::ProtoCache::_key`) and
the string-eval cache stem (`%p-eval-cache-stem`) carry the same fingerprint;
the three move together by construction.

| file | what it is |
|---|---|
| `<key>.lisp` | the module transpiled — `pl2cl --module`'s output |
| `<key>.deps` | its **dependency manifest**: what that transpile READ |
| `<key>-<runtime-identity>.fasl` | that text compiled, for one runtime + one SBCL (§#1188; the identity is a content hash of `cl/pcl-runtime.lisp` plus the SBCL identity, so a fasl built by another runtime is *unreachable*, not merely stale) |

**Validity is ONE predicate** (`p-cache-valid-p`), and both the `.lisp` and
the fasl go through it. An entry is valid when, and only when:

1. the file exists and is newer than the module's own source, **and the
   source's byte size is the one the manifest's `size` line recorded** (s532d,
   task #4165; one stat gives both, and a manifest with no `size` line is
   invalid) -- a rewrite that restores the old mtime with `utime` and changes
   the length is caught, a same-size one is not
   (`docs/not-supported.md` `ns-cache-same-size-rewrite`); **and**
2. its manifest exists, parses, **every dependency it names still hashes to
   what the transpile read**, and **no name it recorded as unresolved
   resolves now** (s473i, task #1284); **and**
3. **every `mod` dependency still RESOLVES as it did** (s490a, task #1860) —
   the two clauses R1 and R2 below.

Nothing else. In particular there is **no age limit**: an age clause was a
stand-in for the staleness rule 2 now states directly, and keeping it would
re-transpile a correct cache once a week. (`p-cleanup-old-cache` still prunes
by write date — disk hygiene, not validity.)

**Why a dependency belongs in the key at all.** A module A's *parse* consumes
facts about the modules it `use`s: a `(&@)` prototype makes a trailing block a
code ref, an empty prototype makes a bareword a TERM, and a bareword is a CALL
only for a known exported sub. So A's emitted CL encodes B's prototypes and
exports, and editing B must re-transpile A — as perl, which re-parses A on
every run, does for free. Transitivity is free here too: B is validated when B
itself loads.

**The manifest's form** — one record per line, TAB-separated, PATH LAST
(a path may contain anything but a newline, a tab included):

```
# pcl-deps 1
gen<TAB>v2-830
source<TAB>installed|local<TAB>/abs/path/A.pm
size<TAB>BYTES
dep<TAB>mod|file<TAB>NAME<TAB>installed|local<TAB><md5-hex><TAB>/abs/path/B.pm
resolve<TAB>mod<TAB>NAME<TAB>head|base
tried<TAB>mod<TAB>NAME<TAB>/abs/dir
missing<TAB>mod<TAB>NAME
```

The hash is **content** (MD5), never an mtime: a `git checkout` restores an
old mtime, and a stale dependent is the silent-wrong class this project
refuses. A `missing` line records a name the transpile could *not* resolve.
**That is a fact the emission encodes** — with `B` unresolved, `B`'s `(&)`
prototype is unknown, so `blk { 42 }` passes the block by VALUE where perl
passes a code ref — and since s473i it is **re-checked at load**: if the name
resolves now, the entry is INVALID. **An entry with no manifest, or one that
does not parse, is INVALID** (re-transpiled once) — never trusted; that is
also what every entry written before this section looked like.

**The module transpile searches THIS program's `@INC`** (s473i, task #1284):
the runtime passes its own `@INC` entries to the child as `-I`, minus PCL's
shim `lib/` — that directory holds `Errno.pm`, `Config.pm`, `POSIX.pm` and
friends, which PCL transpiles but real perl cannot load, so putting it on a
child perl's search path kills `pl2cl` outright. `Pl::Parser`'s `inc_paths`
already begins with the shim `lib/`, so a shim still wins resolution. Before
this, the child saw only its ambient `@INC`, and `pcl -I DIR prog.pl` reached
the program's transpile but not a module's — every parse fact a dependency in
`DIR` carries was silently missing.

**That list is the RESOLVER's list, and one builder makes it** (normative,
s490a, task #1844): `@INC` **then the fallback** — `*p-core-inc-dirs*`, the
built-in paths the preamble records, standing in for perl's compiled-in default
`@INC`. The resolver had the fallback and the `-I` derivation did not, and
there is a moment when that is the whole search path: a script-cache MISS
compile-files the program, so its `use` statements run **before** the entry's
own preamble sets `@INC`. A module loaded there was transpiled with no `-I` at
all and every one of its own dependencies was recorded `missing` — the first
run of such a program answered with parse facts that were silently absent, and
healed only from the second run on, via the `missing` re-check. In ordinary
operation the fallback only repeats directories already on `@INC`, so a first
match does not move.

**A dependency that MOVES — the `resolve`/`tried` lines** (normative, s490a,
task #1860). A name that starts resolving to a *different file* changes the
emission exactly as an edit does, and neither the content hashes nor the
`missing` re-check can see it: the recorded file still exists and still hashes
as read. This side cannot simply re-resolve the name, because **the
transpiler's search list is not `@INC`** — it is [a must-win shim; else the
file's own `use lib` directories, then the child perl's `@INC` in
`program_inc` order with PCL's shim `lib/` placed before perl's own
directories], and emulating
that order from the runtime is the endless-re-transpile trap (every shim
dependency would read stale for ever). So the manifest is **self-describing**:
`pl2cl --deps` records, per resolved `mod` dependency, one `tried` line per
directory its resolver probed **before** the hit (absolute; a relative
`use lib 't/lib'` is `rel2abs`'d at record time) and one `resolve` line saying
whether the hit was in the **head** of that list (a `use lib` directory, the
shim `lib/`, or a must-win shim — recorded with no `tried` lines) or in the
**base** (the child's `@INC` part, whatever its position; s499j). The runtime then
checks facts rather than re-deriving them:

- **R1** — no recorded `tried` directory holds the dependency's file now. The
  transpiler's own question, re-asked over the list it used; the shim and a
  `use lib` directory are just directories in it.
- **R2** — for a **base** hit only, the first directory the child transpile
  would search *now* that holds the file must be the recorded file (truenames).
  A **head** hit never runs R2: that is what keeps a shim dependency and a
  `use lib` dependency from reading stale for ever. Nothing found is *not*
  evidence of a move (the child also searches `PERL5LIB` and perl's own
  directories), so it passes.

**R2 is a MODULE clause.** The script and string-eval layers ask for validity
with it off, and each says so rather than taking a default: a script's key
already carries the `-I` list, the cwd and `PERL5LIB` (below), and the search
path in force while a script's own entry is validated is the seed `pcl` hands
over, not the one its child was given; an eval's transpile runs through the
`pl2cl --server`, which is spawned with no `-I` list at all. R1 runs for all
three layers.  Every transpile (a run-time module load, the eval server) runs
the `perl` that was first on the PATH when the PROCESS started
(`*p-transpiler-perl*`, re-read at each image boot), never a PATH search at
spawn time: a program's `$ENV{PATH} = ...` is a real setenv and must not
choose the compiler's perl (s531d, #3822).

**A `dep mod` line with no `resolve` line makes the manifest INVALID** — a
recording path the transpile side missed costs a re-transpile, never a stale
parse (rule 12). A `dep file` line carries neither: a path-required file is
resolved relative to the requiring file, not by a name walk.

Example — `A.pm` does `use B;` under `pcl -I d1 -I d2` with only `d2/B.pm`
present:

```
dep<TAB>mod<TAB>B<TAB>local<TAB>e8f0…<TAB>/abs/d2/B.pm
resolve<TAB>mod<TAB>B<TAB>base
tried<TAB>mod<TAB>B<TAB>/abs/pcl/lib
tried<TAB>mod<TAB>B<TAB>/abs/d1
```

Create `/abs/d1/B.pm` and R1 fires on the last line: `A`'s entry is invalid and
`A` is re-transpiled, which is what perl does for free by re-parsing.

**Which entries get a fasl** is a separate, purely-performance question —
two directory lists in `PERL5LIB` syntax, read at run time:

| variable | meaning |
|---|---|
| `PCL_COMPILE_DIRS` | modules under these directories are compiled to native code and cached; `*` = all; set, the list REPLACES the default. **Unset** = every module (s540d, #4986; until then perl's installed library directories -- %Config's six `*libexp` keys -- plus PCL's own `lib/`, the `source` line's trust class, which is still recorded) |
| `PCL_NO_COMPILE_DIRS` | modules under these are NEVER compiled; **wins** on any match; `*` = compile nothing |
| `PCL_NO_FASL_CACHE=1` | the kept alias of `PCL_NO_COMPILE_DIRS='*'` |

A module that is not compiled still gets the `.lisp` cache and the manifest
check; it loads from the cached text.  Correctness is rule 2 above, for both
cache layers alike, which is why every module is compiled by default (the
USER, s540, #4986: a module under `use lib`/`-I`/`PERL5LIB`/`.` is compiled
ONCE like an installed one; the s471 default left it as text, recompiled by
SBCL on every run).

**A NESTED LOAD DEFERS ITS BUILD, IT DOES NOT SKIP IT** (normative, s540d,
task #4963).  While a module's fasl is being built (`*pcl-fasl-build*`), a
`use` its compile pass reaches LOADS that module's valid fasl if it has one,
and otherwise runs its text and queues its build; the OUTERMOST build, when it
returns, builds every queued fasl (for the next run; this run already ran the
text).  compile-file never nests.  Example: `A` uses `B` uses `C`, an empty
cache: the first run builds A's fasl, then C's and B's; the second run loads
all three from their fasls (until s540d: B on the second run, C on the
third).

**THE MAIN SCRIPT IS AN ENTRY TOO** (normative, s488b, task #1841). `pcl
FILE` caches the program exactly as a `use`d module is cached: three files
under `~/.pcl-cache/scripts/`, the same stem rule, the same manifest, the
same ONE validity predicate, the same fasl identity, the same prune. The
transpile is `pl2cl --deps FILE` in **PROGRAM** mode — not `--module`, so the
file gets its preamble *and* the #339 drop announcement stays on, because a
dropped statement in the program the user is running is a diagnostic they
must see. Three rules are the script's own:

1. **The key carries the include path** — the `-I` list, the cwd and
   `PERL5LIB` — because a different search path can resolve the same `use`d
   name to a *different file*, and which file that was is a parse fact the
   emission encodes. (The module key does **not** carry this; that is what
   R2 above is for, and why R2 is a module's clause and not a script's.)
   The other half — a name that starts resolving to a different file while
   the search path is UNCHANGED — moves nothing in any key, and is R1's,
   which runs here too.
2. **The key carries the path AS GIVEN**, because `$0` is that string
   verbatim; `__FILE__`, `caller`'s file and the `__END__`/DATA section are
   functions of the path and the content, so the key covers them too.
3. **The compile policy's positive list exempts it**: a main script is
   always under `.`/`-I`/`PERL5LIB`, so a `PCL_COMPILE_DIRS` list that leaves
   those out would never compile it (unset, every module is compiled anyway,
   s540d). The *off*
   switches (`PCL_NO_FASL_CACHE`, a `PCL_NO_COMPILE_DIRS` match,
   `--no-cache`) still apply.

**THE BUILDING RUN RUNS THE TEXT** (normative, s510f, task #2702; design
`docs/first-run-from-text-design-s510.md`). A run that finds no valid fasl for
the script transpiles it if needed, then LOADS ITS TEXT (the one text loader,
`%p-load-text-stream`, from a stream: a die prints no SBCL herald) — so every
module body, BEGIN block and line of the program runs once, in perl's order.
The fasl is compiled from that text AFTER the program, in the same image, as
the last act of the END phase (`%p-run-exit-build`, called from the tail of
`%p-run-end-phase` — not a separate exit hook, because a nested `sb-ext:exit`
inside an exit hook skips every later hook, and the END phase exits that way
whenever an END block changed `$?`). The build happens only when the exit is
ordinary (end of program, `exit N`, an uncaught run-time die — a signal,
`POSIX::_exit` and `exec` run no exit hook), in the process that started the
program (not a fork child), after the main program's compile phase completed
(`BEGIN { exit }` never loads what perl never loads), and with less than half
the dynamic space live after a full GC. Before it, every handle is flushed
and fds 1 and 2 point at `/dev/null` (fd 2 is kept under `PCL_FASL_DEBUG`), so
a reader on a pipe sees end-of-file when the program is done. It can never
change the outcome: every serious condition is handled, an `exit` an import
calls during the compile ends the build only, and the process leaves with
the program's status.

**The exit build runs in a FORKED WORKER** (normative, s552e, task #6704).
SBCL ends a process with no condition to handle when its heap runs out
inside a collection ("Heap exhausted, game over.") or its thread-local slots
run out; in the program's own process that turned a finished program's
status into 1, silently. So `%p-run-exit-build` forks (`sb-posix:fork`; the
signal relay thread is stopped first and not restarted -- the program is
over) and the PARENT WAITS, so the next run finds the fasl exactly as
before. The worker (`%p-exit-build-worker`) is a compile and nothing else:
stdin `/dev/null`, stderr an error file beside the fasl (kept under
`PCL_FASL_DEBUG`), the build as described above, then `_exit` -- no END
block, no DESTROY, no flush of an inherited handle, no exit hook. On Linux
it dies with its parent (`PR_SET_PDEATHSIG`) and is the out-of-memory
killer's first choice (`oom_score_adj` 1000). The parent
(`%p-exit-build-wait`) waits for that pid only (never `-1`); SIGINT,
SIGTERM and SIGHUP while it waits kill and reap the worker and leave AT ONCE
with the program's status; every other signal the program relayed stays
blocked, so no perl handler runs. PLATFORMS: `PR_SET_PDEATHSIG` and
`oom_score_adj` are read only under `#+linux` (a reader conditional: on any
other system the runtime never names `prctl` or `/proc`) and fail soft (a
failure is ignored); elsewhere an orphaned worker finishes and writes a valid
fasl, which is harmless. `fork`, `waitpid`, `kill` and the wait-status calls
are sb-posix's on every system but Windows (read from sb-posix 2.5.2's
source: `#-win32`; the wait-status calls are C wrappers in the runtime's
`wrap.c`), and the runtime used `sb-posix:fork` before (`%p-fork-process`).
CI has no macOS leg, so the Darwin half is unproven (#6701). A worker that does not end normally, and a
fork that fails, change nothing the program can see: the cache is not
written, which is silent like a module build's failure, and the `.failed`
marker records the cause (SBCL's last words from the error file, else
`killed by signal N` / `exit N` / `fork failed: ...`); the error file and the
worker's half-written fasl are removed. Module builds DURING the run stay in
the program's process (their failure is an ordinary condition). Example: a
program that prints `done` and whose compile exhausts the heap prints
`done` and exits 0 on its first run; its marker reads `exit 1: Heap
exhausted, game over.` Example: `BEGIN { print "b\n" } use M;` where `M`'s
body prints `m` prints `b`, `m` on its first run as on every later one.

**A build of a text that has already run evaluates nothing of it at compile
time** (normative, s545b, task #4282). Two builds compile a text the image
has already run: the exit-time build of the script and the DEFERRED build of a
module a nested load ran from its text (#4963). Both bind
`*p-build-after-run*`, under which `p-eval-always` takes the situations
`(:load-toplevel :execute)` (`%p-eval-always-situations`) -- as `p-BEGIN` and
a sub install already do in any fasl build (`*pcl-fasl-build*`). So the build
needs nothing from re-evaluation (every package, declaration and import of the
text is in force in the image) and repeats none of its effects: no `import`
runs a second time -- not to STDOUT, STDERR, the TAP layer's own descriptor,
a file or `%ENV` -- and no import re-installs a sub a later BEGIN block of the
module replaced. The fasl is the same (every form keeps `:load-toplevel`).
Example: `use Test::More tests => 2; ok(1); ok(1);` prints `1..2` once on its
first run (it printed it again after the program, through the TAP layer's dup
of fd 1, #3530); a module that wraps at BEGIN a sub its `use` imported keeps
the wrap on the run that defers its build. A module's OWN first build (its
text has not run yet) still evaluates its `use`s at compile time -- the
reader needs their packages -- so an import with an external effect runs
twice on that one run (`docs/not-supported.md` ns-first-run).

**A phase block runs in its own package** (normative, s545b): the thunk a
CHECK / UNITCHECK / INIT / END block becomes binds `*pcl-current-package*` to
the package the block stands in, as a sub body binds its home package. A
string eval, a symbolic name or `caller` inside it answers that package, also
for a MODULE's block, which runs from the phase queues long after its unit's
text. Example: `package M; INIT { eval 'print __PACKAGE__' }` in a `use`d
module prints `M`, not `main`. And a string eval reads its transpiled text in
`:pcl` whenever the caller's `*package*` is not a Perl package (the END phase
runs after the text load restored CL-USER): `END { eval 'print 1' }` works.
`pcl --no-cache`, `-e`, a script from STDIN and `-n`/`-p` run their temporary
text through the same loader (`%p-load-script-text`).

`pcl -e`, a file run with `-M` prefixes and `pcl -c` are not cached: the
first two have a fresh temp path per run (content-keying them is task
#1862), and `-c` must transpile and not run.

**Where the cache is, is a fact about the PROCESS, not about the build**
(task #1303). `PCL_CACHE_DIR` names the root of every per-user cache —
`modules/`, `proto/`, `core/`, `xs/` — and defaults to `<home>/.pcl-cache`.
It is read **at process start** (an `sb-ext:*init-hooks*` entry, joining `$$`,
the FP modes, the standard handles and `PCL_RAW_ELEMS`), and every cache path
is derived from it *at call time*. It must never be resolved while the runtime
loads: that is when a saved core is *built*, so the answer would be the core
builder's, and a system-wide `pcl.core` built by one user would send every
other user's modules into the builder's home. The Perl side spells the same
rule once, in `PCLPaths::cache_root`, which `pcl`, `tools/lib/PCLSbcl.pm` and
`Pl/ProtoCache.pm` all call.

**An entry is kept while it is USED, not while it is young.** Validity is rule
2 above and nothing else; the age rule is disk hygiene. A cache entry that is
*used* — a fasl hit, or a `.lisp` taken as it stands — is re-stamped
(`utime(2)`, at most once a day per entry, and the `.lisp`, the `.deps` and
this runtime's `.fasl` **together**, because the prune reads each file's own
mtime and half an entry is not an entry). Entries nothing has reached for
`*pcl-cache-max-age*` (30 days) are deleted, in `<cache>/modules/` **and** in
`<cache>/proto/` — the transpiler's prototype memo, whose entries become
unreachable the moment the compiler stamp changes. The scan is claimed once a
day through a `.last-prune` marker in the cache root, because it is invoked on
every cache *miss* and a cold run has one miss per module. Pruning is safe
against readers: unlinking a file an open reader holds is harmless on Linux,
and every entry is published temp-file + `rename(2)`. A writer's in-flight
temp is named `<entry-name>-tmp<pid>`; it is never a cache entry and never
pruned — the prune passes over a temp-shaped name without so much as stating
it, because that file belongs to the process writing it. The cost of that
rule, stated rather than discovered later: a temp whose writer crashed is
never removed. The directory is also SHARED — two checkouts, two CI jobs and
the eight workers of one `prove -j8` all write it — so every read of it
tolerates a file that has gone since it was listed: a missing mtime means SKIP
on the hygiene side and MISS on the validity side, and never an error.

**The cache directory is created `0700`, and an unsafe one is refused.** A
cached module is a fasl — compiled code the process loads and runs — so a
directory owned by another uid, or writable by group or other, is refused with
a perl-shaped, `eval`-trappable error naming the directory, the mode found and
the fix (`chmod 700 DIR`), rather than used. Only the *root* is checked: at
`0700` no other user can traverse into it, whatever the modes inside say.
What a mode check cannot see, said plainly: a cache root inside a
world-writable directory **without** the sticky bit can be renamed away by
another user, and no permission on the root itself prevents that.

### 9.2c A cached EXTENSION entry (normative, s1202, task #1202)

An **extension** is a `.lisp` file in PCL's own tree that `p-load-extension`
pulls in at the first call that needs it — `cl/pcl-pack.lisp`,
`cl/pcl-mro.lisp`, `cl/pcl-warnings.lisp`, `cl/pcl-xs.lisp`. It is compiled
and cached with the *same* machinery as a module (`%p-build-module-fasl`
under `*pcl-fasl-build*`, `%p-load-module-fasl`, temp + `rename(2)`, the
`.failed` marker, the one prune), and **one file, not three**:

| file | what it is |
|---|---|
| `<cache>/ext/<name>-<stem>-<runtime-identity>.fasl` | the extension compiled, for one runtime + one SBCL |

where `<stem>` is `sxhash(<name> NUL <the extension file's bytes>)`.

**The key is the file's CONTENT, and there is no separate validity predicate.**
A module entry is keyed by its *path* and validated against its source's mtime
and a dependency manifest; an extension has no separate source to fall out of
date with and reads no dependency at transpile time — it *is* the emitted
file. So a name that exists was built from exactly those bytes by exactly this
runtime, and **a stale extension entry is not unlikely, it is unreachable**:
regenerating an artifact (`tools/rebuild-pack`) computes a different name.
On a successful build the loader deletes the other entries *for the same name
and the same runtime identity* — never another identity's, which belongs to a
different tree and ages out by the prune.

Two consequences that follow from this and are normative:

- **The generation stamp is not in the key.** §9.2's stamp still says which
  compiler emitted an artifact, and `Pl/t/artifact-staleness-01.t` still gates
  it; but since the stamp is line 1 of the file, a generation bump that
  regenerates the artifact changes its bytes and therefore its key anyway.
- **`*pcl-skip-cache*` (`--no-cache`) does not reach this layer**, by the same
  reasoning that exempts the saved core: neither is a transpile of the user's
  program. `PCL_NO_FASL_CACHE=1` turns it off with every other fasl.

### 9.3 The drop form: a statement the compiler could not lower (normative, s435)

Where a statement of the source program could not be lowered, the emitter puts
this in its place:

```lisp
(progn ;; PARSE ERROR: <reason>
  (p-die "PCL: statement not supported at FILE line N: <source text> -- <reason>
"))
```

**What it means at run time.** Reaching the form signals a Perl `die` carrying
that message. Every statement before it has already run; every statement after
it *in the same top-level form* does not. It is trappable exactly like any
other `die` — `eval { … }; $@` sees it — because it is one. FILE and N name the
**Perl** source, not the generated file; no `(:loc …)` marker is emitted, and
the message ends in a newline, so no ` at FILE line N.` suffix is appended
(§the `p-die` contract, and perl's own rule for newline-terminated messages).

**The unit of the decision is the statement; the unit of the LOSS is the
enclosing top-level form.** The compiler decides per statement, but a signalled
condition unwinds to whatever handler the loader established, and that is one
top-level form. A file-level `my` compiles to a `let` around the whole
remainder of the file, so a drop under it costs every row after it in that
form. This is not a regression against Perl: an untrapped run-time `die` at
file scope costs perl the whole remaining program, so a translator that loads
form-by-form with per-form recovery (as PCL's measurement runners do) loses
strictly less. A translator that loads a generated file as ONE unit will lose
the remainder, exactly as perl does.

**What a translator must do: reproduce the die.** Do not lower it to a no-op.
A silently discarded statement is the #138 family — the worst failure mode in
this codebase — and this form exists to end it: the statement takes a test row
or a side effect with it while every count still looks healthy.

**One shape, every drop, every mode.** There is no classifier in the emitter
that makes some drops die and others continue. The distinction between "a gap
PCL intends to close" and "a feature PCL deliberately refuses" lives in
`baselines/parse-error-drop-census-s399.tsv` and `docs/not-supported.md`, never in
the emission — a classifier here would be asymmetric in the dangerous
direction, since one miss would kill a whole file. Module mode is covered by
construction: the die is *in* the emission, so it survives the module cache
(the transpile-time stderr announcement is suppressed there, ruled s403 —
the statement now says so itself, when it is reached).  A module whose drop sits
in a sub BODY loads; its load-time code is a run phase like any other, so a
load-time CALL into that sub dies at `require` time — trappable by the `use`'s
own `eval`, as perl's compile error would be (measured s436: Text::Balanced's
`gen_delimited_pat`, called from the module's top level, took all 958 board
rows until #457 closed the drop; ruled s437).

**The comment is load-bearing to tooling, not to semantics.** PCL's census,
`tools/corpus-diff.pl`'s SILENT-DROP counter and both measurement runners'
`drops` column all find drops by the exact text `;; PARSE ERROR:`. A
translator may discard the comment; PCL's emitter may not reword it.

### 9.3b The refusal form: a statement PCL deliberately declines (normative, s466)

A **ruled refusal** — a construct PCL recognises and will not translate, each
one carrying an entry in `docs/not-supported.md` — takes the same shape, with a
different marker and message:

```lisp
(progn ;; RULED REFUSAL: <reason>
  (p-die "PCL: <reason>, at FILE line N
"))
```

Everything §9.3 says about the drop form's run-time meaning holds verbatim:
reaching it signals a Perl `die`, trappable in `eval { … }`; the unit of the
decision is the statement and the unit of the loss is the enclosing top-level
form; a translator must reproduce the die and never lower it to a no-op.

Two things differ, both deliberate:

* **The marker is `;; RULED REFUSAL:`, never `;; PARSE ERROR:`.** The second
  string is the drop census's key, and the census exists to be *shrunk* — it
  counts compiler gaps PCL intends to close. A refusal is not a gap: no fix to
  the term grammar will ever close it. A translator may discard both comments;
  PCL's emitter may not merge them.
* **The message is the feature's own wording**, `PCL: <reason>, at FILE line N`
  — byte-identical to the text the refusal used to raise at transpile time and
  to the text `docs/not-supported.md` documents — rather than the drop form's
  `statement not supported at F line N: <text> -- <reason>`.

**In `eval STRING` a refusal still arrives at transpile time**, landing in
`$@`, because the emission is discarded on error and there is nothing to carry
a run-time form; that is also what perl does with code that does not compile.
The same is true of a drop (§9.3, task #363).

Before s466 a refusal aborted the whole transpile. That was a bug in the
refusal, not a property of the feature: `perl-tests/state.t` and perl's own
`t/op/state.t` each contain one `given` block in an otherwise supported file
and each lost every one of its ~160 rows to it (USER ruling, s465; task #1037).
The three refusals that are *not* statement-level — the `our`-alias region, the
oversized generated form, and the two string-eval refusals — each say why in
their `not-supported.md` entry.

### 9.3c The detector table and its FLAG (normative, s514d, task #2610)

Every program and module unit — never a string eval's — carries, right after
its leading `(in-package :pcl)`, one form `(p-eval-always (pcl::p-detect-table
UNIT CALLS DEFS))`: CALLS is how the compiler read each bareword call name,
`(PKG NAME STATEMENT-LINE KIND)` with KIND in `builtin` / `unknown` /
`unknown-args` / `list-call` / `proto:<text>`, and DEFS what the unit itself
defines, `(PKG NAME PROTO LINE)`.  KIND says what the PARSE DID (s551a, task
#4793): `unknown` is a word the compiler did not know and read as a TERM (no
argument), `unknown-args` one it did not know and then GAVE arguments -- the
paren-less list call `Y + 1` = `Y(+1)`; a parenthesised `Y(...)` stays
`unknown` (perl itself refuses arguments in parentheses to a `()` sub).  Each BEGIN block and `use` is marked `(pcl::p-detect-at LINE)`
and the table is retired by `(pcl::p-detect-end UNIT)` before the unit's
`(p-run-compile-phase-blocks)`.  While a unit's table is active, a sub
installed under a name (p-sub, a glob assignment's CODE slot, a glob copy,
`set_prototype`, a forward declaration) whose prototype contradicts the KIND
the compiler assumed at a call site BELOW the install is a DISAGREEMENT, and
the run-time mode `PCL_DETECT` decides what it does:

| `PCL_DETECT` | a disagreement |
|---|---|
| unset / `announce` | THE DEFAULT (again since s516a; USER ruling s516).  ONE stderr line per call site per process, the run continues: `PCL: FILE line N: 'PKG::NAME' was parsed as <how> but code that ran at line L installed a sub with prototype (P); set PCL_DETECT=die to stop here` |
| `die` | a perl-shaped, trappable die at the install: `'PKG::NAME' was parsed as <how> but … at FILE line N.` |
| `off` | nothing; the table is not even registered.  It was THE DEFAULT from the USER ruling of 2026-10-11 (s515) until #3184 and #3206 / #2879 closed (s516a) |
| `log` (or `PCL_DETECT_LOG` alone) | the s513d measurement line appended to the file `PCL_DETECT_LOG` names |

Any other value dies naming it.  The KNOWN-HARMLESS disagreements are never
announced nor died on (they are logged): a nullary `()` sub where the
compiler read an unknown bareword TERM -- kind `unknown`, never
`unknown-args` (the term takes no argument either way;
docs/detector-measurement-s513d.md shape 1; a word given arguments is a real
mis-parse and is reported, its line ending `(the parse gave that call
arguments; perl reads it without)`), and a call parsed against the
unit's OWN definition's prototype where the runtime registry has lost it
(shape 5).  A call BELOW the unit's own definition that stands AFTER the
install is never compared (s551a): perl compiles that definition later, so it
decides the call (5.2's facts in source order) -- DEFS carries, for each
declared sub, the LAST line the unit declares it on.  The table's
lists are constant data; the runtime turns them into lookup tables on the
unit's first comparison.

Example — `BEGIN { *{"do_it"} = sub ($) {…} } print do_it 'a', 'b';` reads
`do_it 'a', 'b'` as a call of an unknown sub with two arguments (perl: one,
then `'b'`), and the run prints, once, `PCL: prog.pl line 2: 'main::do_it' was
parsed as a call of a sub it did not know but code that ran at line 1
installed a sub with prototype ($); set PCL_DETECT=die to stop here`.

**An IMPORTED sub names `--ask-perl-about-imports` (normative, s552a, #2610).**
A unit compiled under `PCL_ASK_PERL_ABOUT_IMPORTS` (Pl/AskPerl.pm: the `use`
lines the static reading leaves unresolved are asked of the host perl) carries
a fourth argument, `(pcl::p-detect-table UNIT CALLS DEFS ASKED)`: `t`, or the
list of module names the setting's `=LIST` named; a unit compiled without it
carries the three-argument form, unchanged.  When the disagreeing install is
of a sub COMPILED in another package than the one it is installed in (its
`sub NAME` record or an anonymous sub's home package: %p-detect-imported-from)
and ASKED is neither `t` nor a list holding that package, the report's words
(announce and die alike) end, before the mode's tail, with ` (imported from
PKG: pcl --ask-perl-about-imports may read that import as perl does)`.

What the compiler reads STATICALLY before the table is needed at all (s551a):
a `*NAME`, `*PKG::NAME` or literal braced `*{"PKG::NAME"}` / `*{'NAME'}`
glob assigned code in a BEGIN body declares the assigned sub's prototype
(Pl::Parser::glob_sub_alias_fact), and a `use` inside a literal eval text in
a BEGIN body imports like a file-level `use` (Pl::Parser::use_statements_of;
the eval alone, the first operand of `or` / `||` / `and` / `&&`, an
assignment's value, or an `if` / `unless` condition -- where the eval's VALUE
is read, only a text ending in a true `1`, because `eval "use M" or <fallback>`
answers false on success and perl runs the fallback too); a `use constant` in
that text declares its names as a file-level one does
(Parser2::_premerge_use_constant_prototypes walks the same collection).
**A literal eval text of sub definitions in a BEGIN body declares them
(normative, s551e, #6503)**: perl defines a text's named subs when it
compiles the text, so at the same positions the text's `sub NAME (PROTO)
{...}` (and a bodiless `sub NAME (PROTO);`, a forward declaration) is the
glob alias's fact -- `BEGIN { eval "sub HAS () { 1 }" }  my $h = HAS + 1;` is
2 (Pl::Parser::eval_text_sub_facts, one more reading of the same literal
reader, registered by glob_sub_alias_stmts' walk: also inside a compound's
arms, where two arms of one name and prototype agree and two that differ
leave the LATER arm's fact, the detector comparing what ran).  The text may
also hold `use` / `no` lines and a bare-number tail; it may interpolate when
every sub's NAME and PROTOTYPE are literal (`eval "sub X () { $v }"`: the body
is the run time's; `(\$)` in a `""` text is `($)`).  A guarded `eval LIT
unless defined &NAME` (or `if !defined &NAME`) declares NAME as a fact that
never displaces an earlier one (the text runs only where nothing defined NAME
above it).  The reader takes a `<<'T'` here-document as it takes a quote, for
`use` texts too.  A BEGIN body's fact -- an eval text's or a glob alias's --
belongs to the package its statement compiles in: a `package P;` inside the
BEGIN body governs it (`BEGIN { package R; eval q{ sub RK ($) {...} } }`
declares R::RK).  What stays for the detector is the COMPUTED: a glob name
built at run time, a constant a module generates through a helper, an eval
text whose sub NAME is interpolated, two arms that disagree
(ns-begin-installed-parse).

## 10. Op inventory — family rules

The full inventory is the export list of the runtime namespace (~500
symbols; `grep '#:p-' cl/pcl-runtime.lisp`). You do not need each one
individually: every op follows its family's rule, and each `p-*`
function's docstring states its Perl contract. The families:

| family | members (representative) | rule |
|---|---|---|
| numeric ops | `p-+ p-- p-* p-/ p-% p-** p-<< p->>` | numify operands (§3.1), return raw number; overload hook first; `/` yields a double when inexact; `%` follows Perl sign rules and the two regimes of §3.5; the shifts read the LEFT operand as a UV (perl's `SvUV`, s525u, #3760: a negative operand is its 64-bit two's complement, NaN 0, +Inf and anything ≥ 2**64 UV_MAX, -Inf and anything below IV_MIN IV_MIN; `-1 >> 1` is 9223372036854775807), keep a left shift to 64 bits (`3 << 63` is 2**63), answer 0 for a count ≥ 64 either way and reverse direction for a negative count; `use integer` emits `p-<<-int` / `p->>-int` (signed IVs) for a BINARY shift and `p-op=` over them for the compound one; outside the pragma the compound `<<=` / `>>=` read a UV like the binary pair (s538a, #3781).  **`use integer` is a lexical REGION** (normative, s538a, #3781): it runs from the statement to the end of its enclosing block, `no integer` likewise; the integer family (`+ - * / % & | ^ << >>` and `~`, the compound `OP=` of each) applies at a site inside a region -- a file's or block's pragma reaches a named sub body defined in it, a sub body's own pragma reaches nothing outside the sub, and a string eval compiled inside a region inherits it.  `**` and `++`/`--` have no integer form (perl's i_preinc is preinc): `use integer; my $y = 2.5; $y++` is 3.5 |
| bitwise (**mode-dispatched**) | `p-bit-and p-bit-or p-bit-xor p-bit-not` (perl's `& \| ^ ~`; the runtime has no `p-&`-style names — verified emitted, s470bm) · always-string twins `p-str-bit-and p-str-bit-or p-str-bit-xor p-str-bit-not` (`&. \|. ^. ~.`) | overload hook first; then ONE mode decision (`%p-bitwise-operand-kind`): the op is NUMERIC iff an operand carries a number, else it STRINGIFIES both operands and operates byte by byte (`&` truncates to the shorter, `\|`/`^` pad with NUL). A reference, glob, `qr//`, blessed object or undef carries neither a number nor a string body and therefore goes to the STRING side — `undef \| "abc"` is `"abc"`, `[1] \| ("\0" x 13)` is `"ARRAY(0x…)"`. **Unary `~` differs on one state and only one**: a REFERENCE goes to its numeric side (the complemented address), because perl's `pp_complement` takes the string branch only for an SV that has a PV. A bit-STRING op whose operands hold a code point above 0xFF is FATAL, with perl's wording. The "carries a number" test is perl's SvNIOKp: a number, or a BOX holding a string whose `nv-ok` is set (§2.2 — it was numified; s525u).  A string with no numification history still falls back to `looks-like-number`, so a numeric-LOOKING literal still takes the numeric side (`"12" & "10"` is `"10"` in perl, `8` here) until `use feature 'bitwise'` is an emitted fact (task #1040) |
| numeric compare | `p-== p-!= p-< p-> p-<= p->= p-<=>` | numify; return `1`/`""` (`<=>` −1/0/1; NaN comparisons → `""`/undef) |
| string ops | `p-. p-string-concat p-str-x p-lc p-uc p-lcfirst p-ucfirst p-length p-substr p-index p-rindex p-reverse p-sprintf p-join` | stringify operands (§3.2), return raw string; Perl's `$_`-default forms arrive with `$_` already explicit in the tree (§8).  Perl's `x` is TWO ops, by what it repeats: `p-str-x` for a string, `p-list-x` for a parenthesised list (which belongs to the array/hash builtins) |
| string compare | `p-str-eq p-str-ne p-str-lt p-str-gt p-str-le p-str-ge p-str-cmp` (perl's `eq ne lt gt le ge cmp`; the `str-` prefix is what tells them from the numeric row — there are no `p-eq`-style names) | stringify; return `1`/`""` |
| logical | `p-&& p-\|\| p-//` · negation `p-! p-not` | `p-&&`/`p-\|\|`/`p-//` are short-circuit MACROS returning operand values (§3.4).  The two negations are FUNCTIONS returning `1`/`""` — not operand values — and **`p-not` is `p-!`'s low-precedence spelling, with one implementation**: perl's `not` is `!` at a different precedence and shares its overload key, so a translator implements ONE operation and both emitted symbols reach it (both ARE emitted: `unless` lowers to `p-!`, the `not` operator to `p-not`).  Negation consults the class's own `!` handler first and is `:autogenerated` from `bool` — perl DERIVES `!` from `bool`, so a class with no `!` key gets the truthiness answer and `nomethod` is NOT asked (task #1005) |
| assignment | `p-my-=` (boxed lexical) `p-scalar-=` (package) `setf` (raw slot) `p-array-= p-hash-= p-list-=` | store per §2.2; **a list assignment used as a VALUE is two-faced (task #721; a slice store too, #1206): scalar/void yields the number of elements the RHS produced, LIST context yields the LHS *lvalues* after the assignment** — every slot the LHS consumed, including the ones an `undef` placeholder or an element/`x`-repeat target took, and `()` therefore yields nothing while `(undef) = (10,20,30)` yields `10`. A named scalar target contributes its BOX (writable: `$_++ foreach ($x,$y) = (…)`); a slot with no nameable box contributes the value that landed in it.  **A DEREFERENCED array / hash target is an aggregate exactly like a named one (normative, s543e, task #750):** `@$r`, `@{EXPR}`, `$r->@*` (`(p-cast-@ X)`) and `%$h`, `%{EXPR}`, `$h->%*` (`(p-cast-% X)`) absorb the rest of the RHS and starve every target after them; the container is evaluated once, after the RHS, vivifying an undef reference -- `my $r; ($x, @$r) = (1,2,3)` leaves `$x` 1 and `@$r` (2,3), and `($x, @$r, $z) = (1,2,3)` leaves `$z` undef.  A scalar deref `$$r` and an element `$r->[0]` stay one slot.  **Every piece of the right side is read before the target is emptied, a range's bounds included (normative, s554v, #7320):** a bare array as a bound is its COUNT at that moment, so `@a = (5,6,7); @a = (0 .. @a)` is `0 1 2 3`.  **The place vector is FLAT (normative, s543aa, task #5503):** perl flattens every paren level of the left side before it assigns, so `(($p, $q), ($r, $s)) = LIST` and `my ($u, ($v, $w)) = LIST` emit `(vector $p $q $r $s)` / `(vector $u $v $w)` and an inner array still slurps (`(($a, @r), $z) = (1,2,3)` leaves `$z` undef); a nested group is never ONE slot (ExprToCL::_flat_place_vector splices it out where the vector is built; a nested group inside a `local (…)` list is still refused, #5702). Because the answer is context-dependent, a DECLARATION whose assignment is a block's tail value must be lowered in the caller's context, never frozen to scalar. All forms return the assigned target/value per Perl |
| compound assignment | `p-incf p-decf p-*= p-/= p-%= p-**= p-.= p-str-x= p-bit-and= p-bit-or= p-bit-xor= p-<<= p->>= p-str-bit-and= p-str-bit-or= p-str-bit-xor=` (any place) · `-raw` twins of each (raw slot, §2.2) · `p-and-assign p-or-assign p-//=` (no raw twin) · `p-op=` / `p-op=-raw` (a compound whose NEW the COMPILER spelled: `(p-op= PLACE VALUE (CUR VAL) NEW SLOW)`, VALUE evaluated before PLACE is read, a blessed operand reaches SLOW -- emitted for `+= -= *= /= %= &= |= ^= <<= >>=` under `use integer`, task #3781; outside the pragma `p-<<=` / `p->>=` read a UV as the binary pair does) | read-modify-write; boxed macros store back via box-set/setf per place shape, `-raw` twins are `(setf slot NEW)` with the identical NEW form; `&&=`/`||=`/`//=` short-circuit and store the RHS unchanged.  **`(p-self-append STORE)` IS STORE** (normative, s555j, task #6950): it marks an ordinary store of PLACE's own value with more text behind it, `(p-self-append (p-scalar-= $s (p-string-concat $s "ab")))`, whose value nobody reads (a statement root only).  A translator may emit STORE and nothing else; the PCL runtime appends in place when the target holds plain text and every piece is a plain value, and otherwise runs STORE with the pieces already read, so an overloaded operand sees `.` and then an assignment, never `.=`, and a tie its one FETCH per mention and one STORE.  Not emitted for an element whose container or subscript is not a plain variable or a constant (perl evaluates it twice), nor for an element with a piece that can run code.  Pass `self-append` -- e.g. `$o{buf} = "$o{buf}$x\n"`.  **An LVALUE BUILTIN is a place like an element** (normative, s523a, task #1568) -- `(p-pos V)`, `(p-vec S O B)`, `(p-substr S P [L])`, `(p-array-last-index A)` under any compound operator or `++`/`--` store through the builtin's writer: `pos($s) = 3; pos($s)--` leaves pos 2, `vec($v,0,8) += 2` and `$#a -= 2` write.  **The VALUE of such an update is the lvalue READ BACK** (normative, s543z, task #5516): `=`, every `OP=` and prefix `++` / `--` of `vec` answer the field as stored, masked to its width (`++vec($s,0,8)` on 255 is 0, `(vec($s,0,8) = 300)` is 44), and of `substr` the new window text, never the replaced text the 4-arg call returns (`(substr($s,0,2) = "XYZ")` is XYZ); postfix `++` / `--` answer the old value |
| increment | `p-pre++ p-pre-- p-post++ p-post--` (the name says the FIXITY, not the operator's own spelling — there are no `p-++`-style names; verified emitted, s470bm) · on raw slots `p-incf-raw`/`p-decf-raw` (statement-root only; tail postfix wraps in `prog1` for the old value) | numeric ±1 on the box/slot; `p-pre++` on a pure-alpha string does Perl string increment (`"az"→"ba"`) — a raw slot only takes root incdec when every write is numeric-valued (A-num), so the raw twins are never asked to do the magical form |
| elements | `p-aref p-gethash` (read) `(setf p-aref/p-gethash)` / `p-setf` (write) `p-exists p-delete p-aslice p-hslice`, `p-viv-container p-viv-array-container` (the intermediate-level markers) `p-viv-slice` (the aliased-slice marker) | reads unbox scalars, keep reference boxes (§2.3–2.4); **every level of a chain but the last vivifies, on a READ as on a write** — §3.2c, and the marker is how the emitter says which levels those are; **a slice vivifies its missing slots when its consumer ALIASES them** — §3.2d; `p-delete` returns the removed value |
| slice delete | `p-delete-hash-slice p-delete-array-slice p-delete-kv-hash-slice p-delete-kv-array-slice` | every one flattens its key/index arguments alike (`%p-flatten-slice-args`: a range or interpolated list contributes its elements, a STRING is one key — task #394), and every one answers **nil for an EMPTY slice** — undef in scalar context, the empty list in list context, per [perl #29127].  The emptiness test comes BEFORE the read-only check: perl allows `delete @ro[()]` on a read-only array and dies only on a real index (probed, s414) |
| array/hash builtins | `p-push p-pop p-shift p-unshift p-splice p-keys p-values p-each p-sort p-map p-grep p-wantarray p-scalar p-defined` | Perl signatures; `p-sort` default is string order, comparator lambda gets `$a`/`$b`; `p-defined` returns `1`/`""`.  `p-sort` also has a *sugar* form with no comparator, `(%p-sort-classic MODE ARGS…)` — §5.4; expand it back to `p-sort` and nothing is lost.  `(%p-push1 @a X)` is the same sugar for `push`: exactly `(p-push @a X)` for a single SCALAR X on a non-escaping `my @a` (§2.3a), value = the new length; rewrite it back to `p-push` and nothing is lost |
| regex | `p-=~ p-!~` with `(p-regex :pat "…" :flags "…" :tier T)`, `(p-subst :pat … :rep … :flags … :tier T)`, `(p-tr :from … :to … :flags …)` — the STRUCTURED literal (task #1211; the pre-s470bq spelling was one string with perl delimiters inside, `(p-regex "/pat/flags")`) | match/substitute/transliterate against a box (writes back for s///, tr///); sets §8 match state; list context returns captures; `p-split`.  **A FAILED `m//` answers by context and by NOTHING else (tasks #962/#459):** scalar/void gives perl's defined-false `""` (never `undef`, never `0` — the `$&`-family rule of #416), and LIST context gives **the EMPTY LIST**, whatever the pattern — a capture-less miss is not a one-element false value.  The empty list is a zero-length VECTOR, never raw `nil`: only `%p-flatten-list` reads raw `nil` as "no elements", while `p-array-fill` keeps it as an array HOLE and `p-flatten-args` spreads it as ONE argument, so `f(/nomatch/, "d")` handed the callee two arguments where perl hands one and every later argument shifted.  (The runtime builds that vector with `%p-empty-list`, which is INTERNAL and is never emitted — measured s470bm over 111 + 592 files, so a translator sees the value and never the form) |
| `p-tr` list text (normative, s543b / #5021) | `:from` / `:to` carry the list with its escapes DECODED, a backslash marking the next character LITERAL: a RANGE is two list characters around an UNESCAPED `-` (perl's toke.c: the range operator is the source's own `-`), so `\-`, `\x2d`, `\055`, `\N{U+2D}` are a literal dash, an unknown escape `\X` is the character X, and either range end may be escaped (`\x41-\x43`, `a-\z`, `\\-c`).  Example: `$t = "a-b-c"; $t =~ tr/a\-c/Z/` counts 4 and leaves `ZZbZZ` (`:from "a\\-c"`) |
| `p-split` pattern (normative, s507b / #2661) | a pattern operand that is not a regex object is COMPILED as a regex, as perl's `pp_split` does — `split('\.', $s)`, `split($p, $s)` — except the single-space string (awk mode); a string with no regex metacharacter keeps the literal-search fast path (same answer).  Example: `split('|', "abc")` is `(a, b, c)` |
| compiled regex (qr) | `(pcl::p-qr :pat "…" :flags "…" :tier T)` literal · `(pcl::p-qr-from-parts :pat FORM :flags "…" :tier :dynamic)` interpolated | A **Regexp object**, not a string: it carries its own flags and identity. **Every evaluation is a NEW object** (task #4060): `qr/$s/` twice, and `qr/$re/` with `$re` a qr, are distinct references (the interpolated form copies the cached compiled op), so a bless or re-bless reaches only the copies of ONE object (its class lives on the referent, ir-spec §2 #4000). It stringifies as perl's `(?^flags:SOURCE)` wrapper — from the SOURCE text as written, never from any backend-rewritten form, and `/xx` prints both x's (a one-x wrapper silently demotes an interpolated pattern to `/x`). Two rules a translator must implement, both about the wrapper (s322, task #181): **(1)** a pattern that is exactly ONE interpolated qr *is* that qr — `qr/$re/` and `/$re/` keep `$re`'s own flags and **ignore the outer modifiers** (`qr/$re/i` on `qr/abc/` does not match `"ABC"`), so the check must happen where the operand is still the object; **(2)** a qr used as PART of a larger pattern embeds its wrapper verbatim (`qr/x$re/` → `(?^:x(?^:abcdef))`), which is what keeps the inner flags scoped.  **(3)** the wrapper's caret RESETS every flag before it applies its own (normative, s548b, #2500): the backend reads `(?^FLAGS:` as `(?FLAGS-OFF:` with OFF the rest of `imsx` (`(?^:` is `(?-imsx:`, `(?^i:` is `(?i-msx:`; `%pcl-caret-groups`), so an outer `/x` `/i` `/m` does not reach inside -- `qr/a b/` in `/x|$r/x` matches `"a b"` and not `"ab"`, and `(?^:^a ++b)` under `/x` keeps its blank (the base dropped the caret and the outer flags leaked in). Consequently a variable holding a qr must NOT be frozen to its string form by any raw-slot/unboxing optimization (`write-object` in `Pl/VarAnnotator.pm`): the stringification is lossy and is re-parsed by the next regex that interpolates it |
| I/O | `p-print p-say p-printf` (`:fh HANDLE` key) `p-open p-close p-readline p-eof p-binmode …` | Perl builtins; bareword handles are symbols; `p-open` boxes its handle argument. 2-arg `p-open` parses pipe/dup modes (s301, #70): `"|-"`/`"-|"` **fork** (returns child pid to the parent / `0` in the child, whose STDIN/STDOUT is rewired to the pipe; with command text the child execs it — `"| cmd"`/`"cmd |"` are the classic spellings); `p-close` on a pipe handle **reaps the child, sets `$?`**, and is true iff exit 0. Dup modes: `">&FH"`/`"<&FH"` dup the fd (fresh descriptor; onto the well-known fd for STD handles), `">&=FH"`/`">&=N"` are fdopen-style — same fd or stream alias, no dup.  A LIST-form pipe open `(p-open FH "-|" PROG ARG…)` execs PROG with NO shell (#1697); the mode set is closed and matched longest-first, `+>>` included (#1696); an open the OS refuses is FALSE with `$!`, never a signal (#1699) — §7.5 |
| command capture | `p-backtick` (`` `CMD` ``, every `qx` delimiter, `` <<`TAG` `` and the NAMED `readpipe EXPR` — ONE runtime function, four surface syntaxes) | **wantarray-sensitive, exactly like `p-readline`** (task #731): scalar/void yields the whole captured stdout as one string, LIST context yields it SPLIT INTO `$/` RECORDS, each keeping its separator — so empty output is the empty list in list context and `""` in scalar.  The split uses `%p-read-record`, the same `$/` reader `p-readline` uses, so slurp (`$/ = undef`), paragraph mode (`$/ = ""`) and a custom separator cannot drift apart between the two.  A package that displaced the builtin with `use subs "readpipe"` is called instead, for every one of the four syntaxes (#703/#734) |
| introspection | `p-ref p-bless p-caller p-can p-isa` | §7; `p-caller` reads the call-frame stack (§7.3c): file/line are the location registers, written in every build since s543a (`-line-track` is the A/B switch) |
| context & frames | `p-list-ctx p-scalar-ctx p-void-ctx p-caller-ctx` (§4) · `p-sort-cmp` (§5.4) | **names, not operations**: each expands to exactly the `let`/`lambda` shape it replaced, so a translator implements the expansion and nothing else. They mark where the IR says "this runs in context C" / "this is a comparator frame" |
| declarations | `p-let` (§2b.2a) · `p-raw-params` (§5.2) · `p-sub` (§5.1) | **names carrying the compiler's own VERDICTS**: a binding's class, a parameter's class, a sub's proven facts.  Every one expands to exactly the form it replaced — the information is free at run time — and every set (classes, `p-let` fact keys, `p-sub` fact keys) is CLOSED: a member outside it is an error at macroexpansion, never a silent pass.  A translator may drop all three vocabularies and still produce a correct program; what it loses is the ability to choose a representation (raw slot vs box, stack vs heap, by-value vs by-reference arguments) without re-deriving the analysis |

Anything not covered: read the `p-NAME` docstring in
`cl/pcl-runtime.lisp` — by project rule the runtime implements *real Perl
semantics only*, so the function *is* the spec, and
`docs/not-supported.md` is the closed list of deliberate divergences.

### 10-map. `map` COPIES what its block returns; `grep` and `sort` ALIAS (normative, s492b, task #2005)

`map` copies each value its block yields, once per iteration and at EVERY
result arity — perl's `pp_mapwhile` copies the values unless they are TEMPs,
so a variable's container never survives the iteration it was yielded in:

    my $i = 0;  my %m = map { $_ => ++$i } qw(a b c);   # a=1 b=2 c=3

A host with ONE collector for the one-element and the multi-element result
cannot get this half right and half wrong; PCL's was two paths, and the
multi-element one pushed the block's own boxes, so every key read the final
`$i` (a=3 b=3 c=3 — silent).  `grep` and `sort` return ALIASES and must keep
doing so (`$_++ for grep { 1 } @a` writes through to `@a`), and `map` still
aliases `$_` to the element it reads (`map { $_ *= 2 } @d` modifies `@d`).
The copy is a real per-element cost (+20 % on a map-only hot loop, measured
s492b) and it is inherent: perl pays it too.

### 10-class. A named operator's OPERAND EXTENT is its keyword CLASS (normative, s543ag, tasks #5751 #5752 #5753)

A paren-less call word's operand is decided by ONE rule per CLASS, and the
class is perl's: toke.c's `yyl_word_or_keyword` macro for a keyword (the
`toke` column of `tools/closed-set/opcodes-5.40.3.tsv`, held as
`Pl::PExpr::Config::%KEYWORD_TOKE` and guarded row for row against it), a
declared sub's PROTOTYPE class for a user sub (`_proto_parse_spec`), a list
operator for any other word.  A keyword whose feature is off here, or that an
import / `use subs` / CORE::GLOBAL override displaces at this site, is the
user's word (`Pl::PExpr::word_class`).  The rule per class
(`Pl::PExpr::_operand_extent`, perly.y's productions and precedence lines):

* **UNIOP** (UNI / UNIDOR / UNIBRACK, and `do` / `require`): ONE term,
  extended through every operator that binds tighter than a named unary
  (shift, additive, multiplicative, `=~`, the prefix operators, `**`, `->`)
  and ended by every looser one (relational, equality, bitwise, `&&` `||`
  `//`, `..`, `?:`, assignment, the comma, `and` `or` `xor` `not`).
* **LSTOP** (LOP, OLDLOP): the whole argument run up to the same-level
  `and` / `or` / `xor` or an enclosing ternary's `:`.
* **FUNC0** (FUN0, FUN0OP): no operand.

The prototype does not give the class (`glob` `(_;)` is a list operator,
`chomp` has no prototype and is a named unary).  The arity table
`known_no_of_params` answers ARITY only: whether the operand may be absent
(`$_` / `@_` defaults, a zero-argument call before an infix operator).
Example: `my @t = (gmtime 0 + 86400)` assigns `(p-gmtime (p-+ 0 86400))` --
nine elements, as in perl -- and `my @c = (chomp $s, 2)` assigns `(vector
(p-chomp $s) 2)`.

**A `my (LIST)` that is the WHOLE run of a builtin list operator is its argument
list** (s555j, task #271; `my` `our` `state` `local`): `pipe my ($r, $w)` is
`(p-pipe $r $w)`, with parentheses or without, as `pipe(($r, $w))` is in perl.
Beside another argument it is ONE operand (`push @a, my ($x, $y)` keeps its
`(vector $x $y)`), an assignment to it is one operand, and a named unary or a
declared sub never spreads it.  One place: `Pl::PExpr::_argument_run_ids`, where
both spellings of a call hand in their run.

### 10-callee. An assignment whose TARGET IS A CALL (normative, s555j, task #6979)

PCL has no user `:lvalue` subs (`docs/not-supported.md` ns-lvalue-subs), so a call
is never a place.  A target the compiler can refuse by name (`f() = V`, `$r->() =
V`) is refused at compile time.  Every other one lowers to `(p-call-target KIND
TARGET [METHOD])` in the PLACE position of the assigning form -- `=`, `op=`,
`++` / `--`, a list assignment's element, a ternary target's arm, the string of a
`substr` / `pos` / `vec` window -- and evaluating it dies "Can't modify
non-lvalue subroutine call of &Pkg::name" without calling the sub.  `p-setf`
evaluates the VALUE first and the place second, which is perl's order.  One
resolver says whether a target is a call (`Pl::ExprToCL::_call_target_kind`).
Example: `$o->m = f()` runs f, then dies; m does not run.

### 10-listop. A list operator's FIRST OPERAND: the indirect-object slot, map's EXPR, split's defaults, the fat comma (normative, s543x, tasks #5510 #5504 #5513 #5515)

* **`WORD1 WORD2 LIST` is `WORD2->WORD1(LIST)`** (normative, s555y / s555o,
  #7527 #6636; toke.c `S_intuit_method`) when WORD2 is no keyword and no sub in
  scope and is a class perl knows there: a `package`, a `sub X::f`, a `use X` /
  `require X` line above (run or not), or any `X::`.  Not when WORD1 is a
  filehandle or a sub whose prototype starts with `*`, nor before `=>`.  One
  answerer, `PExpr::_head_word_calls_sub`.  `PRELOAD IO::WrapTie::Master 'x'`
  is `IO::WrapTie::Master->PRELOAD('x')`.  An all-caps WORD1 that is no sub
  also takes a QUALIFIED WORD2 nothing is known of (`PRELOAD My::Base 1`, the
  class loaded by a computed name, #8056) when its last part starts with a
  capital and no paren follows; perl asks only that WORD2 is no sub.  PCL
  asks more because it can miss both a handle opened out of its sight and a
  sub defined out of its sight: `print EXT Helper "x"` prints to EXT, and
  perl, which sees both, reads it so.
* **The indirect-object slot.**  After `print` / `printf` / `say` / `sort`, a
  simple scalar is the filehandle (the comparator, for `sort`: §5.4) only
  when what follows it STARTS A TERM; an infix operator, a comma, `->`, a
  subscript or nothing makes it the first element of the LIST.  That is
  toke.c's one rule for the slot (case '$'), and PCL asks one function
  for it (`Pl::PExpr::_indirob`, with `_is_print_term_start`): a `+`
  / `-` with whitespace before it and none after it starts a term, a spaced
  one is binary; PCL's PPI lexes `-1`, `.5`, `%h`, `*FH`, `/re/` in the slot
  as terms (§80 of `docs/ppi-upstream-bugs.md`).  Example: `print $fh
  +(LIST)[0]` writes to `$fh`; `print $x + 1` prints `$x + 1`; `sort $n > 0 ?
  (3, 1, 2) : (9)` sorts the ternary's list.
* **map / grep EXPR.**  Only the BLOCK (`{` right after `map` / `grep`, the
  parser's inline lambda) runs per element; an anonymous `sub { }` in the
  first slot is an EXPRESSION like any other.  Example: `map(sub { $_ + 1 },
  1, 2)` is `(p-map (lambda ($_) (p-anon-sub …)) 1 2)` -- two code refs.
* **split's defaults.**  A bare `split` is `split ' ', $_` and `split /PAT/`
  is `split /PAT/, $_` in every position, from ONE owner
  (`PExpr::add_implicit_default_param`).  Example: `map split, LIST` is
  `(p-map (lambda ($_) (p-split " " $_)) LIST)`.
* **The fat comma quotes the identifier on its left, whatever it spells.**
  A declarator (`state` `my` `our` `local`), a statement keyword, a
  quote-like operator's name before `=>` is a string, never read as its
  keyword first, in every list, parenthesised or not; one predicate
  (`PExpr::_fat_comma_quotes_word`) for the fat-comma rewrite and every
  declarator strip.  Example: `f 1, state => 5` is `(pl-f 1 "state" 5)`.

### 10-name. The `p-` vocabulary is NOT reachable from a Perl identifier (normative, s492b, task #2100)

The `p-*` / `%p-*` names are the IR's own vocabulary.  A call the PROGRAM
spells -- `NAME(...)`, `NAME LIST`, `sort NAME LIST` -- lowers to the
runtime's `p-NAME` only when NAME is a perl KEYWORD; any other word is a SUB
CALL `pl-NAME`, resolved in the package like every sub call, whether or not
the compiler saw the sub declared (s536c, task #1611).  That is perl's rule
for a non-keyword word followed by `(` or used as a list operator: a sub that
a computed glob write installs at BEGIN time is as reachable as a declared
one, so `BEGIN { *{"main::hash"} = sub {…} } hash(1)` is `(pl-hash 1)`, never
`(p-hash 1)` (Test::Deep installs its `hash` that way), and `sub flatten {…};
flatten(1,2)` is `(pl-flatten …)` (#2100).  "Is it a keyword" is MEASURED
rather than listed: `prototype("CORE::NAME")` dies for a non-keyword, so the
die is the discriminator (`Pl::ExprToCL::source_call_is_builtin`, the one
reading of the name table).  Three spellings name the runtime's operator
unconditionally: an OPERATOR (`+`, `!`, `x`, …); `CORE::NAME`, which travels
as its own flag (so a shim's `sub cwd { CORE::cwd() }` does not call itself)
and is how PCL's own Perl text reaches a non-keyword operator
(`CORE::__pcl_set_prototype` in the shims and the `:prototype` desugar); and
a call the COMPILER builds, whose head carries the same `CORE::` marker.  A
keyword keeps the builtin even with a user sub of its name (`sub length {…};
length($x)`), unless a `use subs` / import / `CORE::GLOBAL::` override
displaces it (#732).  A host adding an operator therefore adds no hazard: the
rule is keyed on the perl side of the name, not on the runtime's symbol list.

A FEATURE-GATED keyword -- a keyword whose name is a feature of feature.pm:
`say` `fc` `isa` `evalbytes` (measured, `Pl::PExpr::Config::keyword_feature`)
-- is a keyword only where its feature is in force (s536g, task #4603):
where a `use feature` / `use VERSION` region turns it on it is the builtin;
where `no feature` turned it off it is an ordinary identifier, the sub call
declared or not (`no feature 'fc'; fc("x")` dies "Undefined subroutine
&main::fc" as in perl); where the file's own pragmas say nothing the builtin
stands unless a sub of that name is known (declared in the package, or
imported) -- an import or a BEGIN-time `feature->import` the compiler cannot
read may have enabled it.  `CORE::NAME` is the builtin always.  The one
answer is `Pl::Parser::gated_keyword_at`, read by the call-site naming and by
the parse's implicit-`$_` operand.  Example: `sub say { "U(@_)" } say("x")`
is `(pl-say "x")`; under `use feature 'say'` it is `(p-say "x")`.
`isa` is a keyword only as the INFIX operator, so as a call head it is the sub
of that name wherever it stands (s555m, #7426): `isa("Q")` is `(pl-isa "Q")`,
which reaches a sub that `push @EXPORT` or a glob write installed at run time
and dies "Undefined subroutine &main::isa" when there is none; `$o isa Q` is
`(p-isa $o "Q")`.

`-NAME` where NAME is callable at the site -- a sub declared ABOVE it, an
imported or prototyped name, a builtin, or any NAME followed by `(` -- is the
NEGATION OF A CALL of NAME, and its arguments and prototype are NAME's own
(s536g, tasks #4222 #4602; perl's lexer reads `-` and the identifier as two
tokens, PPI hands one Word, `PExpr::_split_negated_call_words` restores the
two).  Anywhere else it is the bareword string `"-NAME"`, and a fat comma
after it always quotes it.  Example: with `sub U ($) {...}`, `(-U 3, 2)` is the
two elements `(p-- (p-scalar-ctx (pl-U 3)))` and `2`; `-K` above `sub K` is `"-K"`.

**`NAME CLASS LIST` is `CLASS->NAME(LIST)` (normative, s555m, tasks #7428 #381
#1479)** when CLASS is a bareword that names a package perl knows at the site
(a `package` statement above, a loaded module's package, a `sub CLASS::name`
above), is no sub there and no keyword -- whether or not NAME is a sub of the
file; toke.c S_intuit_method.  It stays the call of NAME when CLASS is a sub or
unknown, when `=>` follows CLASS, or when NAME's prototype starts with `*`.
With parentheses the arguments are exactly theirs: `f K ("z") . "t"` is
`K->f("z") . "t"`.  Readers: `PExpr::_is_known_class_word`,
`_sub_yields_to_class`.  Example: `package K; sub P { "@_" } print P K 1;`
prints `K 1`, `(p-method-call "K" "P" 1)`.  (`f K->m`, which perl reads as
`K->f->m`, stays `f(K->m)`.)

**`- NAME` is the string "-NAME" (normative, s555m, task #7431)** when NAME is
a lone word that is no sub known at the site, under `strict subs` as well (op.c
clears OPpCONST_STRICT under OP_NEGATE), whether the minus is written against
the word or is a token of its own (PPI lexes `use M 1.0 -base, ...` so).  A name
the compiler cannot place is asked of the image, `(p-- (p-bareword-value
"NAME"))`: a sub installed through a glob is called.  Reader:
`PExpr::_uncalled_word_token`.

### 10-db. The system-database builtins answer in perl's two SHAPES (normative, s495f, task #2093)

`p-gethostby{name,addr}` / `p-gethostent`, `p-getservby{name,port}` /
`p-getservent`, `p-getprotoby{name,number}` / `p-getprotoent` and
`p-getnetby{name,addr}` / `p-getnetent` read `*wantarray*`: LIST context is
the whole record (host: name, aliases, addrtype, length, @packed-addrs;
service: name, aliases, PORT in host order, proto; protocol: name, aliases,
number; network: name, aliases, addrtype, net), SCALAR context is ONE field
-- the "other thing" for a lookup by name (the packed address, the port, the
number, the net) and the NAME otherwise; a miss is `()` / undef.  The
`set*ent` / `end*ent` forms answer 1.  A character above 0xFF in a name or
address dies `Wide character in NAME`.  `p-telldir` answers a position that
is meaningful ONLY to `p-seekdir` on the same handle (PCL's is an index into
the handle's entry list; perl's is an opaque cookie).  `p-formline` DIES
(ruled with `format`, not-supported.md).

### 10-gmatch. What a global match attempts after a ZERO-LENGTH match (normative, s484c, task #1719)

Perl's regex engine takes a **minend** — the match must end at least that
many characters past the start position — and every global match passes 1
exactly when the match that set the current position was zero-length
(`pp_hot.c`'s `was_zero_len`; `pp_split` passes 1 unconditionally). That one
number is the whole rule, and it is not "advance one character": at the same
position the engine first REPEATS the attempt with the empty match
forbidden, which lets a longer alternative there win, and only a failure
there moves on. So `s/\d*|x/<$&>/g` on `'x' x 4` is
`<><x><><x><><x><><x><>`, not `<>x<>x<>x<>x<>`, and `while ($s =~ /(\w*)/g)`
TERMINATES.

Five loops obey it — the scalar `m//g` iterator, list-context `m//g`, a
`\G`-anchored list match, `s///g` and `split` — through one runtime reading
(`%p-global-scan`). A host whose engine has no minend can spell it as a
zero-width filter appended to the pattern that rejects a match ending at or
before the floor, which is what PCL does; what it may NOT do is bump the
position by a character instead, because that loses every non-empty
alternative available at that position.

**A match that starts at a position past 0 still sees the WHOLE subject**
(normative, s523a, task #2900): every attempt from `pos` — a `//g` step in
either context, a `\G` anchor, an `s///g` step — evaluates `^` and `\A` as
offset 0 and `\b`, `\B` and lookbehind against the characters BEFORE the
position.  An engine whose scan treats its start argument as the string's
beginning must be told the real start (cl-ppcre: `*real-start-pos*` 0, bound
by `%p-with-real-start` around every PCL scan whose start is past 0):

    my $t = "my \$p";  pos($t) = 1;
    $t =~ /\G\b(y)/gc;               # false: "m" before pos is a word char
    my $n = 0; $n++ while "aaa" =~ /^a/g;   # 1, not 3

The iterator's state is therefore `pos` PLUS one bit ("the match that set it
was empty"), perl's `MGf_MINMATCH`. `pos($x) = N` normalises the way perl's
`magic_setpos` does: undef REMOVES the position, a negative counts back from
the end and clamps at 0, a value past the end clamps to the length.

**A LIST-context `//g` reads and writes that same `pos`** (normative, s492b,
task #2001): it starts its scan AT the target's current position — so a
preceding scalar `//g` or a `pos() =` assignment positions it — and on
completion clears it, unless `/c` keeps it at the end of the last match.  The
list arm is not a separate iterator from the scalar one:

    my $t = "k1=v1;k2=v2";  $t =~ /;/g;
    my %h = $t =~ /(\w+)=(\w+)/g;   # k2 only — the scan resumes at pos, not at 0
    # pos($t) is undef afterwards (with /gc it is the end of the last match)

### 10-esc. `\h \H \v \V \R` are CHARACTER CLASSES, expanded before the engine sees them (normative, s484c, task #1713)

perl's horizontal- and vertical-whitespace escapes are Unicode sets, not
ASCII ones, and `\h`/`\H` and `\v`/`\V` are exact complements at every code
point (probed 0..0x11000):

| escape | set |
|---|---|
| `\h` | `09 20 A0 1680 2000-200A 202F 205F 3000` |
| `\v` | `0A-0D 85 2028-2029` |
| `\R`  | `(?:\r\n\|[\n\x0B\f\r\x{85}\x{2028}\x{2029}])` — a linebreak ATOM, one match on `"\r\n"` |

PCL expands them into the engine's own bracket syntax in one forward scan
over the pattern, and the expansion is POSITION-SENSITIVE: outside a
bracketed class `\h` becomes a class of its own and `\H` its negated twin;
INSIDE one it contributes its bare ranges, and `\H` inside a class
contributes the COMPLEMENT ranges (a class's own leading `^` applies to the
whole class, so the complement cannot be spelled with `^` there). `\R` is a
group, so it is expanded only OUTSIDE a class: inside one perl treats it as an
unrecognised escape and passes it through as the literal letter R (a warning,
not an error), so leaving it alone IS perl's answer — probed, `[\R]` matches
"R" and not "\r" in both. Their `:tier` stays `:pcre` (§10-tier): the tier
describes the CONSTRUCT a target may meet in the source pattern, and a
target that cannot expand them locally still needs the bigger engine.

### 10-pos-elem. A //g match on an ELEMENT keeps `pos` on the element (normative, s515a, tasks #3063 #1567)

perl keeps `pos` on the SV a match targets, and an array or hash ELEMENT is
its own SV: `$h{k} =~ /\Gx/gc` advances `pos($h{k})`, and `pos($r->{k}) = N`
positions the next `\G` match on that element.  The target of an `m//g` (in
any context) or `\G` match that is an element is therefore passed as its CELL
(`lvalue_context 'matchcell'`: the `-argbox` accessors, `p-gethash-deref-argbox`
/ `p-aref-deref-argbox` for a deref) -- never a copy of its value, which would
keep `pos` on a temporary and spin a `while ($h{k} =~ /\G.../gc)` loop forever.
A MISSING element is a lazy alias: the match does not vivify it.
A WRITE resets `pos` -- a successful `s///` (also `/g`), EVERY `tr///` that writes its target
(matched or not: `tr/W/V/` with no `W`, a no-op `tr/a//s` or `tr/a-z//d` all clear), an
assignment, `.=` -- on a scalar and an element alike; a no-match `s///`, an IDENTICAL `tr///`
(no /d, no /s, and an empty replacement or -- without /c -- one equal to the expanded search
list: perl's OPpTRANS_IDENTICAL, a count) and `tr///r` keep it (`%p-write-match-target`,
`%tr-identical-p`).

Example -- `my %h = (k => "aab"); $h{k} =~ /a/g; print pos($h{k})` prints `1`.

**The written-through target `${EXPR}` is the REFERENT BOX** (normative, s516a,
task #3211): an `s///` / `tr///` target (and a 4-argument `substr`'s) that is a
scalar dereference is passed as `p-cast-$-box` -- the referent's box for a hard
reference, the package scalar's box for a symbolic name -- never `p-cast-$`'s
value, whatever EXPR is (`${$_[0]}`, `${$a[0]}`, `${$h{k}}`).  The pos rule
above applies to that box.  Example -- `my $t = "abc"; sub { ${$_[0]} =~
s/a/b/ }->(\$t); print $t` prints `bbc`.

**`${^MATCH}`, `${^PREMATCH}`, `${^POSTMATCH}`** (normative, s552i, task
#1718) are `$&`, `` $` `` and `$'` when the LAST successful match was of a
regex compiled with `/p`, and undef when it was not -- not aliases.  The `p` is
the operation's (`m//p`, `s///p`), the qr's it applies, or an inline group's
(`(?p)`, `(?p:X)`, an interpolated qr's `(?^p:X)`); it is part of a qr's text,
after the charset letters (`qr/a/pi` is `(?^pi:a)`).  Scope, frames and a
failed match are `$&`'s.  Example: `"012-345-6789" =~ /345/p; print
"${^PREMATCH}|${^MATCH}|${^POSTMATCH}"` prints `012-|345|-6789`; after
`"abc" =~ /b/` the three are undef.

### 10-esc2. `\N` and `\X` are the same family, and an UNTRANSLATED escape must not silently never match (normative, s492c, task #2050)

Two more escapes ride the same forward scan, with the same position rule
(inside a bracketed class they are the literal letters `N` and `X`, exactly as
perl says):

| escape | meaning | PCL |
|---|---|---|
| `\N` | any character but a newline — perl's own definition | EXACT (`[^\n]`).  `\N{NAME}` is a different construct, the named character (§10-uni) — EXCEPT when the `{` opens a VALID counted quantifier (§10-count's grammar): `\N{3,4}` `\N{ 3 , 4 }` `\N{,2}` are `\N` QUANTIFIED, never a name (s499k, task #2471) |
| `\X` | an extended grapheme cluster (UAX #29) | EXACT since s543y (§10-uni): Unicode 15.0's rules GB3-GB13 over perl's own tables; it was the legacy approximation `(?>\r\n\|\P{M}\p{M}*\|\p{M}+)` (s496a-s543u, task #2381) |

The rule the family exists for is rule 12's: **a regex escape the translator
does not implement must not be passed to the engine as a literal letter.**
`\X` was, so every `\X` match silently never matched — the worst failure mode,
because nothing says so.  The audit of the dispatch against perl 5.40.3 found
seven escapes in that state; two are answered here, the properties
(`\p{...}`, `\pM`) by §10-prop since s496a, and the remaining three (`\K`,
`\g{-1}`, `\b{wb}`) by §10-keep, §10-gpos and §10-bound since s543u.  Since
s543u the rule covers perl's WHOLE escape list (perlre, perlrebackslash): each
escape and `(?...)` construct is passed through (cl-ppcre has it with perl's
meaning), translated, or refused loud with a `not-supported.md` id; the table
is in `not-supported.md` ns-regex-escapes.

### 10-uni. Unicode in patterns: `\N{NAME}`, the classes, `\X` (normative, s543y, tasks #1494 #2440 #2381)

* **`\N{NAME}`** in a pattern LITERAL is resolved when the literal is
  compiled, by perl's own `charnames` (§3.2g: the same resolver as a string's),
  and reaches the run-time rewriter as `\x{HEX}` -- a named sequence as
  `(?:\x{A}\x{B})` -- never as the character itself (`\N{FULL STOP}` must not
  be a dot).  A name inside a pattern COMMENT is not resolved.  In a pattern
  assembled at RUN time (`my $n = "\\N{DIGIT ONE}"; /$n/`) the rewriter
  resolves `\N{U+HEX}` and a full Unicode name from SBCL's name table (equal
  to perl 5.40's for every name both hold); the aliases, named sequences,
  algorithmic CJK / Hangul names and the `charnames` options are not known
  there (not-supported.md ns-regex-escapes).  An unknown name dies.  The last
  pass writes a `\x{HEX}` as its LITERAL character: an ASCII one that is not a
  letter or digit becomes cl-ppcre's `\xHH`, so `/a\x{2E}b/` does not match
  "axb" and `\x{20}` survives /x.
* **`\d \s \w \b` and the POSIX bracket names** match by perl's Unicode rules
  for every string (§3.2h): `\d` = `\p{XPosixDigit}`, `\s` = `\p{XPosixSpace}`
  (VT included), `\w` and `\b`'s word side = `\p{XPosixWord}` (marks, Pc,
  ZWJ / ZWNJ), `[[:NAME:]]` = `\p{XPosixNAME}` (`[[:ascii:]]` stays ASCII;
  under /i `[[:lower:]]` and `[[:upper:]]` are `\p{Cased}`); `/a` (and `(?a)`)
  keeps every one of them ASCII.  One test per name: an ASCII bit table below
  128, perl's inversion list at or above (loaded at the first non-ASCII
  character).  Example: `"a\x{663}b" =~ /\d/` matches and `split /\d/` gives
  two fields; `"\x{E0}" =~ /[[:lower:]]/` matches.
* **`\X`** is the extended grapheme cluster of UAX #29 as Unicode 15.0 states
  it (GB9c is 15.1's, not perl 5.40's): the cluster that STARTS where the match
  stands, ATOMIC; classes from perl's gcb= and Extended_Pictographic tables (a
  code point perl 5.40 does not know is Other); `\b{gcb}` is the boundaries of
  these clusters from the string's start.  Example: `() = "\x{1F1EC}\x{1F1E7}\x{1F1FA}\x{1F1F8}" =~ /\X/g` is 2.

### 10-keep. `\K` moves the match's reported START; nothing else moves (normative, s543u, task #5560)

After a match of a pattern holding `\K`, the match START every consumer reads
-- `$&`, `` $` ``, `$-[0]`, `${^PREMATCH}`'s boundary, the span `s///`
replaces, the string a list-context `//g` without groups returns, the
separator `split` removes, and the zero-length test of the global advance rule
(§10-gmatch: perl's `RXp_ZERO_LEN` reads the kept start) -- is the position of
the LAST `\K` executed on the successful path; without one executed (a `\K` in
an alternative or optional group that did not participate) it is the real
start.  The groups, their NUMBERS and NAMES (`$1`, `\1`, `@-[1]`, `%+`, `$+`,
`@{^CAPTURE}`, the count a list match returns), the match END, and `pos` do
not move.  A `\K` inside a lookaround DIES at the compile, as in perl 5.32+.
Mechanism: the rewrite scan spells `\K` as a mark; in cl-ppcre's parse tree it
is an EMPTY REGISTER the engine restores on backtracking; every numeric
back-reference and conditional test is renumbered past those registers, and
the scanner %pcl-create-scanner hands out reports the rightmost keep register
inside the match as its start and the program's registers only.  A pattern without `\K`
is never parsed for it.  Example: `"foo=bar" =~ /foo=\Kbar/` gives `$&` = `bar`,
`$-[0]` = 4; `"aaa" =~ s/a\K/-/gr` is `a-a-a-`.

### 10-reset. `(?|A|B)` numbers every alternative's groups from the same number (normative, s555p, task #5564)

The groups of each alternative count from the number the branch reset opened
at; the groups after it count on from the alternative with the MOST.  What
answers by NUMBER -- `$1`, `@-`, `@+`, `$+`, `@{^CAPTURE}`, a list match --
sees one group per number, undef when the alternative that matched has no such
group.  What names a PARENTHESIS -- `%+`, `%-`, `\k<n>`, `$^N`, the test
`(?(N)…)` (the N-th parenthesis), the fields `split` adds (one per
parenthesis) -- keeps the alternatives apart, as perl 5.40.3 does (perlre says otherwise):
after `"b" =~ /(?|(?<x>a)|(?<y>b))/` only `$+{y}` is set.  A branch reset inside
a repetition unsets its groups each time it is entered.  Of several groups
with one NAME, `%+` holds the leftmost that is set (#1848).
A numeric back-reference is perl 5.40.3's (regcomp.c / regexec.c), which reads a
parenthesis's index as a number: `\N` is the group whose number is the index
of the FIRST parenthesis numbered N, `\g{-N}` the group whose number is the
index of the N-th parenthesis back; no such number = it never matches.  So
`\1` works in `/^(?|(a)|(b))\1$/`, and `\2` for the group after that reset
(the third parenthesis) never matches.
Mechanism: the rewrite scan spells `(?|` as a plain group that opens with a
mark; the engine keeps one register per parenthesis; %pcl-mark-walk maps each
number to the registers that carry it, a numeric back-reference tries each of
its group's (%pcl-renumber-backrefs), and the scanner reports the one that is set.  Example:
`"cz" =~ /(?|(a)(b)|(c))(z)/` gives `$1` = `c`, `$2` undef, `$3` = `z`.

### 10-gpos. `\G` is the TARGET's `pos()`, wherever it stands, in m// and s/// alike (normative, s543u, tasks #5461 #5462)

`\G` asserts that the position is the target's `pos()` (0 when it has none)
for a single match, a substitution and the first step of a `//g` / `s///g`;
for every later step, that step's start (the previous match's end; perl's
REXEC_IGNOREPOS).  The rewrite scan spells it as a mark that the parse tree
makes a zero-width filter on `*p-gpos*`, which the op binds.  Three kinds,
by where the `\G`s stand:
* **anchored** -- every match begins with `\G` (the m// lexer idiom
  `/\G.../gc`): ONE ATTEMPT, at `pos()`, and no later start is tried (perl's
  PREGf_ANCH_GPOS; #6787): a miss costs the attempt, never a walk over the
  rest of the string, so a lexer whose first branches fail is linear.
  Mechanism: the m// compile makes that `\G` the parse-tree atom
  `:pcl-scan-start` in front of the pattern, a cl-ppcre start anchor that
  asserts the scan's own start; every arm of m// (single, scalar `//g`, list
  `//g`) runs that scanner as it runs any other;
* **leading** -- each `\G` stands at the match's start but an alternative
  bypasses it (`m{(?:\A|\G/)...}g`, `/\Ga|b/`): perl's gofs is 0, a `//g` step
  scans from `pos()` as usual, `\G` a filter at the step's start;
* **floating** -- a `\G` at an offset (`/-\G/`, `s/.\G/!/`): a `//g` step scans
  from 0 with the match's end at or past `pos()` (past it after a zero-length
  match), and a match ending at its `\G` counts as zero-length (perl's
  `start + gofs == end`).  A floating `\G` that a match can BYPASS
  (`/X\G|b/g`) is REFUSED under `//g` (perl advances it by an offset it
  computes for the whole pattern); without `/g` it runs, and under `s///g` a
  later step whose leftmost match (from 0, ending at or past the step's start)
  would START before the step's start ends the loop -- perl's
  REXEC_FAIL_ON_UNDERFLOW (`s/bc|(.)\G(.)/../ge` on "abcdef" is `aXXdef`).
  A `\G` inside a lookahead on every path is floating (`s/\d\d(?=\d\G)/7/g`).
A list-context `\G//gc` keeps `pos` at the last match's end, or where it was
on a miss (#5462, §10-gmatch's `/c` rule).  Example: `$_ = "q00r00";
/r(?=00)/g and print s/\G00/X/r` prints `q00rX`.

### 10-subst-pos. While an s/// replacement runs, `pos()` of the target is the START of the current match (normative, s556l, task #1457)

perl's pp_substcont sets it before every run of the replacement, with or
without `/g`; the write that ends a successful s/// resets it (10-pos-elem).
Under `/r` it is on the copy, so the original's `pos()` does not move.  A jump
out of the replacement (`die`, `last`) leaves the target unchanged and `pos()`
at that match.  A constant replacement runs nothing and sets nothing.
Assigning `pos()` inside the replacement does not move the substitution.
Example: `$x = "aXbX"; $x =~ s/X/pos($x)/ge` gives `a1b3`.
Mechanism: `%p-subst-apply`'s POS-BOX.

### 10-side. `pos()` and an `each` iterator live as long as their scalar or container (normative, s553a, task #6786)

perl keeps `pos()` ON the scalar and the iterator IN the hash or array: both
survive everything the variable survives (a call, a closure, a collection)
and are freed with it.  An entry whose key the program no longer holds is
never observable, and it must not keep the key alive without bound: a loop
over fresh lexicals that leaves a `//g` match, a `/gc` lexer or an `each`
unfinished runs in bounded memory.  Here the state is in three `eq` side
tables (`*p-match-pos*`, `*hash-iterators*`, `*array-iterators*`), strong,
because a weak table's mutex is 1.6x - 4.6x on the loops that use them; where
an entry is CREATED (`%p-side-entry-due`) past a limit of entries or of heap in
use, `%p-side-scrub` drops the entries of dead keys (weak copies, a collection
of the young generations, the survivors back; one full collection when more than
twice the entries the last full one left + 8,192 survive, or when the heap in
use has passed twice what the last full one left + 200 MB, never past half way
to the ceiling).  THE TWO LIMITS: a scrub is due when the tables hold more entries
than survived the last scrub + the larger of that number and 4,096
(`*p-side-min*`), or when the heap in use passes what it was after the last
scrub + the larger of half of that and 107 MB (200 MB before the first one).
The limits are asked at every 16th entry created (one decrement otherwise).
So counts are BOUNDED, not back to 0 after a full collection.  No scrub starts
while a `%SIG` handler runs (it may have interrupted a table operation): it
waits for the next entry made outside one.
Example: `for (1 .. 1e6) { my $s = <$fh>; $n++ if $s =~ /x/g }`.
A port whose scalars and containers can carry the state themselves does that.

### 10-memo. The regex memos are bounded (s553a, task #6791)

The two memos of the regex path (pattern text -> match op, translated pattern
-> scanner) hold at most two generations of `*p-regex-memo-cap*` entries: a new
entry goes into the young table, a full young table becomes the old one and the
old one is dropped, an entry found in the old one moves back.  No observable
effect: a pattern asked for again after its eviction is compiled again.  A
literal's op is held by its site and a qr object holds its scanner.

### 10-bound. `\b{wb}` is perl's word boundary; `\b{gcb}` is `\X`'s; `\b{sb}` `\b{lb}` DIE (normative, s543u, task #5561)

`\b{wb}` / `\B{wb}`: UAX #29's word boundaries (SBCL's `sb-unicode:words`)
with perl's tailoring -- no boundary inside a span of white space (`\s`),
except before the last of two or more horizontal spaces that an Extend or
Format character follows -- and the regional indicators paired from the start
of each run; none in an empty string (so `\B{wb}` matches there).  `\b{gcb}` /
`\b{g}` / `\B{gcb}`: the boundaries of `\X`'s clusters as PCL's `\X` scanner
finds them from 0 (ONE rule with `\X`; #2381 is the UAX #29 gap of both).
Each is a zero-width filter reading the subject's boundary bits, computed
once per subject.  `\b{sb}` and `\b{lb}` (and `\B{...}`) DIE when the pattern
compiles, naming the escape; an unknown type dies with perl's words.  Measured
on 17,514 random strings of break-relevant characters (s543u): 17,511
identical to perl 5.40.3; the three others are perl's own WB6 look-ahead not
skipping a ZWJ.  Example: `"don't stop" =~ /\b{wb}(\S+?)\b{wb}/g` is
`(don't, stop)`.

`\g` is a back-reference in every spelling: `\gN` `\g{N}` absolute, `\g-N`
`\g{-N}` the N-th group opened before it (the scan counts them), `\g{name}`
= `\k<name>`; `\g0` and a reference before the first group die with perl's
words (task #5562).

### 10-poss. A POSSESSIVE quantifier is perl's own ATOMIC GROUP (normative, s499e, task #2380)

perl DEFINES `X*+` `X++` `X?+` `X{n}+` `X{n,}+` `X{n,m}+` as `(?>X*)`
`(?>X+)` `(?>X?)` `(?>X{n})` `(?>X{n,})` `(?>X{n,m})` (perlre "Possessive
quantifiers"), and PCL rewrites them into exactly that, in the same one
forward scan as §10-esc, before the engine sees the pattern.  X is the ATOM
as perl's lexer reads it: one character; one escape through its full extent
(`\x{100}`, `\x41`, `\cX`, `\12`, `\k<n>`, `\p{L}`, `\N{U+41}`); a bracketed
class (a leading `]` or `^]`, `\]` and `[:name:]` inside it included); or a
group, balanced, whose `)` makes the whole group the atom.  A `+` is NOT
possessive inside a class (`[a++]` is three literals), after an escaped plus
(`\++` is `\+` quantified), inside `\Q…\E` text or a `(?#…)` comment, after
something that is no atom (`^+`, `(?+1)`, a lazy `a+?+`), or when another
quantifier follows (`a++*`): those are copied, and a spelling perl refuses as
"Nested quantifiers" dies from the engine as it does in perl.  Example:
`"aaa" =~ /a++a/` is false (the atom gives nothing back) where `/a+a/` is
true.  Under `/x` (and `/xx`, and inside an inline `(?x)` / `(?x:…)` scope —
not inside `(?-x:…)`) an unescaped blank or a `#…` comment is NO atom: a
quantifier after it applies to the atom before it, and a `+` after blanks is
still possessive (`/a ++b/x` and `/a+ +b/x` are both `a++b`; s499k, task
#2443); an escaped blank and a class stay atoms.  The `:tier` stays `:pcre`
(§10-tier).

### 10-verb. `(*FAIL)` and `(*F)` are `(?!)`; every other control verb DIES (normative, s499k, task #2386)

perlre defines the bare `(*FAIL)` / `(*F)` as `(?!)`, and the same forward
scan (§10-esc) writes exactly that; inside a class or after a backslash it is
literal text.  Every other control verb — `(*SKIP)` `(*PRUNE)` `(*COMMIT)`
`(*THEN)` `(*ACCEPT)` `(*MARK:NAME)` `(*:NAME)` `(*FAIL:NAME)` — reaches the
engine unchanged and the pattern DIES trappably at its first compile (#2372),
announced at transpile time (`not-supported.md` "Regex control verbs").
Example: `"b" =~ /a(*FAIL)|b/` is true, and `"ab" =~ /a(*SKIP)b/` dies.

### 10-count. A COUNTED quantifier is perl 5.34+'s grammar: `{,n}` is `{0,n}`, blanks allowed (normative, s499h, task #2444)

Outside a class and not after a backslash, `{` MIN? (`,` MAX?)? `}` with
blanks (space, tab) around each number and the comma, and at least one
number, is a quantifier: `{n}` `{n,}` `{n,m}` `{ 2 , 3 }` `{ 2}` and `{,n}`,
which means `{0,n}`.  `{,}` `{}` `{a}` `\{,2}` and `[{,2}]` are literal text.
The same one forward scan (§10-esc) writes a counted quantifier blank-free
with `0` for an absent minimum before the engine sees it, so `{,n}?` is lazy
and `{,n}+` possessive (§10-poss) like any other.  Example: `"xx" =~
/^x{,2}$/` is true and `"x{,2}" =~ /^x{,2}$/` is false.  The rewrite is
local, so a `{,n}` does not change a literal's `:tier` (§10-tier).

### 10-reflags. `use re '/FLAGS'` is a COMPILE-TIME fact merged into each pattern's `:flags` (normative, s530c, task #4042)

The default modifiers `use re '/FLAGS'` sets are lexically scoped (re.pm's
`bits()`: a letter turns on with `use`, off with `no`; a second `x` is `/xx`,
a second `a` is `/aa`; the charset letters are exclusive; `no re` with no
argument turns everything off).  The compiler reads them with ONE scope walk
(`Pl::Parser2::re_pragma_at`, the walk `use re 'eval'` uses) and ORs them into
the `:flags` of every m// / qr// / s/// literal in the scope -- an explicit
charset on the literal replaces the default charset -- and into a RUN-TIME
pattern operand of `=~` / `!~`, which is emitted as `p-regex-from-parts`
carrying them (a qr object operand keeps its own flags there, as in perl).
The interpolation scanner's `x` option (§3.2b, task #3856) reads the merged
flags, so a pragma `/x` comment is not interpolated either.  The flags are
never a run-time state: a sub DEFINED outside the scope keeps its own.

    { use re '/i'; print "Q" =~ /q/ ? "ok" : "no" }   # ok -- (p-regex :pat "q" :flags "i" ...)

The other words of the list are IMPORTS (s555g, #7412): a name of re.pm's
`@EXPORT_OK` is aliased into the package at compile time,
`(p-import-re-functions "regexp_pattern" ...)`, with re's prototype for the
calls below it.  `is_regexp` and `regexp_pattern` are implemented; the others
die when CALLED (not-supported's `ns-re-functions`).

**The `unicode_strings` feature is a qr's default charset `u` (normative,
s543m, #5402):** where no charset letter is written or defaulted by `use re`,
a qr// at a site under the feature (a `use v5.12`+ bundle, `use feature
'unicode_strings'`, a string eval inheriting it) carries `u` in its `:flags`,
so its string is perl's `(?^u:...)`; m// and s/// are unchanged (PCL matches
with Unicode rules at every site; the /d regime of a match is not-supported's
"Regex classes are NOT regime-dependent yet").

    { use v5.12; print qr/b/ }   # (?^u:b) -- (pcl::p-qr :pat "b" :flags "u" ...)

**A STRING eval inherits them (normative, s531c, task #4101):** perl compiles
the eval text with its site's hints, so the defaults (and `use re 'eval'`) in
force at the eval SITE are in force from the text's first statement, and the
text's own `use re` / `no re` statements apply on top.  The site hands them to
the eval's transpile as pseudo-features of the #364 list -- `re-flags:LETTERS`
and `re-eval`, read off the same scope walk -- so they are part of the eval
cache key like the features; the eval's compile starts `re_pragma_at` from
them.  A sub defined outside the scope that calls `eval` gets nothing.

    { use re '/i'; print eval q{"Q" =~ /q/} ? "ok" : "no" }   # ok -- (p-eval "..." nil '("re-flags:i"))

### 10-prop. Unicode properties are answered from PERL'S OWN tables; an unknown one DIES at compile (normative, s496a, tasks #2060 #2372)

`\p{NAME}` `\pX` `\P{NAME}` `\PX` in a pattern match exactly the code points
perl's own `Unicode::UCD::prop_invlist(NAME)` lists for the Unicode version the
artifact is stamped with (`cl/pcl-uniprops.lisp` line 1, `unicode=15.0.0`,
generated by `tools/rebuild-uniprops`; no `gen=` — it is data, not compiler
output).  NAME is matched loosely, as perl does (case, whitespace, `-` and `_`
ignored; `:` ≡ `=`; `Is` and `In` prefixes; numeric values canonical), and
`\p{^NAME}` ≡ `\P{NAME}`.  The generated set is every General_Category,
Script, Script_Extensions, Block, Age and Present_In value and every binary and
POSIX/perl class; any other name is a **pattern compile error**.

* **Unknown name → DIE, never a no-match.**  A pattern that cannot compile —
  an unknown property, `\p{}`, an unbalanced paren, any cl-ppcre rejection —
  dies trappably at the match / split / substitution that first compiles it
  (task #2372): `Can't find Unicode property definition "X" in regex; marked
  by <-- HERE in m/… <-- HERE /`.  (perl dies earlier for a LITERAL pattern,
  at program compile; PCL compiles every pattern at first use.)  **A `qr//`
  compiles AT THE `qr`** (s496a member 7): `my $q = eval { qr/$bad/ }` answers
  undef with `$@` set and the program goes on — never an object that dies
  later at a match outside the eval — and a user-defined property named in a
  `qr` is resolved in the package current at the `qr`.
* **/i: fold FIRST, complement AFTER.**  Outside a bracket class a property is
  rewritten to a class of its own — `\p{X}` → `[\p{X}]`, `\P{X}` → `[^\p{X}]`
  — so the fold applies to the property and the complement to the folded
  answer: `"a" =~ /\P{Lu}/i` is false.  And under /i perl answers a few
  properties from a CASELESS EQUIVALENT (`\p{Lu}`/`\p{Ll}` → `\p{LC}`,
  `\p{Upper}`/`\p{Lower}`/`\p{Lt}` → `\p{Cased}`, `\p{PosixUpper}` →
  `\p{PosixAlpha}`), measured per spelling against perl by the generator.
* **User-defined properties.**  A name whose last component starts with `In`
  or `Is` is first looked up as a SUB (current package unless qualified),
  called ONCE per name and /i-ness for the program (its answer is cached),
  with one argument (true under /i) — a sub not defined yet when a `qr`
  compiles is looked up again at the first match, as perl does; its
  returned lines (`hhhh`, `hhhh<ws>hhhh`, `+`/`!`/`-`/`&NAME`, `#` comments)
  define the set, and it wins over a perl property of the same spelling.  No
  such sub and no such property: `Unknown user-defined property name
  \p{PKG::NAME}`.

Example:

    "\x{301}" =~ /\pM/      # true  (U+0301 is a Mark)
    "a" =~ /\P{Lu}/i        # false (fold, then complement)
    my $p = "\\p{ea=W}";
    eval { "a" =~ /$p/ };   # dies: Can't find Unicode property definition "ea=W" …
    my $bad = "(";
    my $q = eval { qr/$bad/ };  # undef, $@ set: it dies AT THE qr

### 10-tier. The regex literal's `:tier` — which ENGINE a target needs (normative, s470bq, task #1211)

Every regex literal carries `:tier`, a fact about the CONSTRUCTS in its
pattern.  It is computed by one pure function over the pattern text and the
modifier letters (`Pl/RegexTier.pm`), and **PCL's own CL target ignores it** —
cl-ppcre runs everything cl-ppcre runs, and the keyword is never read at run
time.  It is there so a backend can pick its engine per literal without
re-parsing Perl source (`docs/js-target-plan.md` §II.8 item 3).

| tier | means | a JavaScript target |
|---|---|---|
| `:native` | a local rewrite expresses it in the host's own engine | `RegExp` (ES2018: named captures, lookbehind, `\p{…}` under `u`, dotall, sticky) |
| `:pcre` | the construct exists in perl and PCRE2 but not in a plain host engine | PCRE2 (WASM or a native binding) |
| `:refused` | perl CODE inside the pattern — `(?{…})`, `(??{…})` | no engine runs it; refuse with §9.3b's shape, as the CL target already does |
| `:dynamic` | the pattern INTERPOLATES, so it is not known at compile time | classify at run time — a declared absence, never a guess |

The constructs, by tier.  Anything not listed is `:native`:

| tier | constructs |
|---|---|
| `:refused` | `(?{…}` · `(??{…}` |
| `:pcre` | atomic group `(?>` · conditional `(?(` · branch reset `(?\|` · recursion / subroutine call `(?R)` `(?N)` `(?-N)` `(?+N)` `(?&name)` `(?P>name)` · backtracking verbs `(*VERB)` · possessive quantifiers `X*+` `X++` `X?+` `X{n,m}+` · `\K` · `\R` `\h` `\H` `\v` `\V` · `\N` (NOT `\N{…}`, a named character) · `\C` `\X` · `\g1` `\g{…}` · a POSIX class `[[:alpha:]]` inside a bracketed class · the `/l` (locale) modifier |
| `:native` | everything else: `(?:` `(?=` `(?!` `(?<=` `(?<!` `(?<name>…)` `\k<name>` `\p{…}` `\P{…}` `(?#…)` `\A` `\z` `\Z` `\G` `\b` the ordinary quantifiers, alternation and backreferences, and the modifiers `m i s x xx p o g c e d u a n r` |

Two boundaries are stated rather than hidden.  **`\p{…}` is native for the
Unicode *standard* property names**, which is what ES2018's `u` mode
implements; a perl-only spelling (`\p{IsAlpha}`, a user-defined `\p{In…}`) is
not, and the classifier does not carry a property-name table.  **An
unrecognised modifier letter answers `:pcre`**, not an error: the tier is
advisory (nothing here reaches the program), so rule 12's die boundary
(DECIDED s329) does not apply and the conservative answer — "this target needs
the bigger engine" — is the right one.

`p-tr` has no `:tier`: a transliteration needs no regex engine.

**What the tier actually costs a target, MEASURED over the four populations
(s470bq, the batch's own flag-day A/B).**  A target that implements only the
`:native` tier already runs four fifths of every regex literal PCL emits, and
`:refused` — the constructs no other engine can have, `(?{…})`/`(??{…})` and
the recursion/`\G` family — is one percent:

| population | files | regex literals | native | dynamic | pcre | refused |
|---|---:|---:|---:|---:|---:|---:|
| `perl-tests/` | 111 | 916 | 853 | 57 | 1 | 5 |
| `lib/` + the `Pl/t/shapes` corpus | 28 | 49 | 48 | 1 | 0 | 0 |
| perl's own `t/` | 598 | 4998 | 3842 | 986 | 111 | 59 |
| `cpan-tests/modules/**/t/` | 293 | 328 | 287 | 41 | 0 | 0 |
| **all four** | **1030** | **6291** | **5030** (80.0 %) | **1085** (17.2 %) | **112** (1.8 %) | **64** (1.0 %) |

`:dynamic` is not a construct verdict at all — it is "the pattern is built at
run time", so the classifier cannot see the text and the target must carry
whatever its own `p-regex-from-parts` path can compile.  It is the second
biggest bucket and it is the one a translator should size first.

### 10a. The inventory is GENERATED, and each op's contract is a docstring tail (normative, s470bm, task #1170)

The full inventory is data, not prose: **`docs/ir-op-inventory.tsv`** (one row
per name the `:pcl` runtime package exports — the IR's whole vocabulary) and
**`docs/ir-op-inventory.md`** (the same, grouped by family with the rule above
quoted per family), both written by `tools/ir-inventory.pl` and gated by
`Pl/t/ir-inventory-01.t`.  Read those to get the PORT LIST; read this section
for what the columns mean.

The generator reads the **loaded** runtime (`do-external-symbols` in an SBCL
with `cl/pcl-runtime.lisp` in it), not the source text, and that is not an
implementation detail: `p-+`, `p-*`, the six numeric compares, the six string
compares and the compound-assignment family have **no textual `defun`** — they
are expansions of `%def-overloaded-arith` / `%def-overloaded-cmp` /
`%def-overloaded-str-cmp`.  A text scan of the runtime silently misses the
most-used ops in the IR.

**The machine-readable contract is a final paragraph of the op's own
docstring**, because the runtime is the spec and the prose already lives there:

    Contract: ctx=insensitive coerce=num magic=none dies=no dynamic=no phase=no host=none

Keys are a CLOSED set and so is each key's value set; an unknown key or value
is an ERROR in the generator, never data nobody can read (rule 12).  All seven
keys must be present — a partial tail would read as defaults, and *absent means
"not stated"* everywhere else in this document.

| key | values | means |
|---|---|---|
| `ctx` | `sensitive` / `insensitive` | does the op observe `*wantarray*` (§4)? |
| `coerce` | comma list of `num` `str` `bool`, or `none` | which Perl coercion (§3) it applies to its operands |
| `magic` | comma list of magic-global names (`$_`, `$@`, `@-` …), or `none` | which §8 globals it reads or writes IMPLICITLY.  `none` is the common answer and is a real fact: the `$_`-default forms arrive with `$_` already explicit in the tree |
| `dies` | `yes` / `no` | can the op itself raise a Perl exception?  A die from a user `use overload` handler or a tie method reached *through* it does not count — that is the handler's contract |
| `dynamic` | `yes` / `no` | does implementing it need a dynamic (save/restore) binding? |
| `phase` | `yes` / `no` | does it participate in the compile/load phase model (§9)? |
| `host` | comma list of `sbcl` `posix` `ppcre` `ffi` `subprocess`, or `none` | what it needs from its host beyond plain computation |

**The tail states the op's PERL contract — what a backend must implement.**
Where PCL's current implementation diverges from it, the divergence is a filed
bug, not a weaker contract: `p-%` carries `dies=yes` because perl dies
"Illegal modulus zero" (it does now — that it once answered NaN was task
#1173, and the sibling divergence for an infinite operand was #1191/#1248(a),
both closed; see §3.5).

An op with no tail prints `UNCLASSIFIED` in every contract column.  That is the
campaign's remaining work and the generator counts it per run (55 of 682 at
s470bm: the numeric, numeric-compare, string, string-compare and element
families).

### 10b. The per-program MANIFEST — `pl2cl --manifest` (normative, s470bm, task #1171)

§10a says what the ops ARE.  This says what a given PROGRAM asks of a target,
so a backend author can answer "can I run this?" before writing a line:

    pl2cl --manifest prog.pl          # JSON on stdout, INSTEAD of the CL
    pl2cl --manifest --module Foo.pm  # the same for a module

The counts come from ONE walk of the lowered CLForm tree, at the one place a
lowered tree becomes text (`Pl::Passes::run`'s observer hook), so the flag adds
no second representation and, being absent by default, cannot move the
emission.  Four top-level keys plus provenance:

| key | meaning |
|---|---|
| `uses` | every runtime op (`p-*` / `%p-*` / `%pcl-*`) with its count |
| `uses_other` | every OTHER head symbol with its count — the CL kernel forms and the program's own `pl-*` subs.  Present so that no head is silently dropped; §11b says which of these a backend must implement |
| `needs` | the OBLIGATION classes (below).  Every class is PRESENT, with a zero where the program does not need it — "absent" would make a consumer guess |
| `facts` | which Kind-A/Kind-B licences fired, as `fired`/`candidates` wherever the tree can say both, plus the raw #1035 verdict census (`declaration_classes`, `declaration_facts`, `parameter_classes`, `sub_facts`) |
| `file`, `mode`, `generation`, `manifest_version` | provenance; `generation` is §9.2's stamp |
| `text_scanned` | how many v1-TEXT chunks the walk could only REGEX rather than walk (Parser2's `captured` and `sched` buckets never become trees).  Nonzero means `uses` is approximate for those chunks — stated, not hidden |

The obligation classes, each keyed to the machinery a target must have:

| class | sub-counts | what it obliges |
|---|---|---|
| `dynamic_scope` | `local`, `magic_global_write` | a save/restore stack (§7.2, §8) |
| `nonlocal_exit` | `return`, `loop_control`, `goto`, `die`, `eval_block` | exceptions / `longjmp` / labelled break (§5.3, §6) |
| `string_eval` | `eval`, `thunk` | a compiler reachable at run time (§9.1) |
| `regex` | `literal`, `interpolated`, `qr`, `subst`, `tr`, `split`, `tier` | a regex engine.  `tier` is a HISTOGRAM over the four engine classes (`native`, `pcre`, `refused`, `dynamic`, §10-tier), each present with a zero — since task #1211 it is a measurement, not the declared absence it printed before |
| `phase` | `begin`, `check`, `eval_when`, `run_blocks` | the phase model (§9), or form order (§11) |
| `tie`, `overload`, `formats`, `xs`, `io`, `process` | (plain counts) | the hooks, the extension bridge, filehandles, subprocesses |

`facts` is the material a FAST backend needs
(`docs/plan-speed-and-ir-s470.md` §B.3): `raw-slot`, `raw-numeric`,
`str-buffer`, `foreach-range`, `foreach-raw`, `local-push`, `classic-sort`,
`tail-return`, `elem-setf` and `insensitive-call` each report `fired` out of
`candidates`, so a target can see how much of the program PCL could prove
something about — and `fired <= candidates` always holds.


### 10c. The stat / filetest family: ONE operand resolution, and what `_` remembers (normative, s470bs, tasks #1031 #1033 #1047 #1048 #1049)

`stat`, `lstat` and the 26 filetests `-X` are ONE family with ONE reading of
their operand.  A backend that gives each op its own reading will reproduce
PCL's own drift, where `-e STDOUT` answered false while `stat STDOUT`
answered thirteen elements.  The reading takes the operator's NAME as well as
the operand, because three of perl's rules depend on it, and it answers a
KIND:

| kind | operand shapes | what the op then does |
|---|---|---|
| overload | a blessed operand whose class has a `-X` handler | the handler ANSWERS; it is passed the operator's LETTER, runs ONCE, does no stat and leaves `_` untouched.  `stat`/`lstat` never ask it — only a filetest does |
| descriptor | a glob VALUE (`*FH`), a glob REF (`\*FH`), an IO ref (`*$fh{IO}`), a lexical handle, a bareword naming an OPEN handle, a standard stream, an open DIRHANDLE | `fstat(2)` the descriptor |
| path | a STRING — always, whatever handle of that name is open — an unblessed value's stringification, a blessed operand with only a `""` overload, and `undef` (the empty path) | `stat(2)`/`lstat(2)` the name |
| bad | a bareword or handle that is not open, a closed handle, a closed dirhandle | no syscall: `$!` = EBADF |

Three operator-dependent exceptions, all measured against perl 5.40.3:
`-l` NEVER takes a handle (it stringifies, so a glob is a nonexistent FILE
NAME and a bareword is EBADF); `-t` keeps the handle-NAME reading of a string
(`-t "STDIN"` finds the handle and answers ENOTTY, `-t "/etc/passwd"` is
EBADF); and a `()`-prototype sub or declared sub in the slot is CALLED,
because these are EXPR slots, not glob slots (§7.5).

**A BAREWORD is a handle NAME unless a sub of that name is declared** (tasks
#1231, #1044).  That is the whole of perl's rule for these slots, and it is
decided at COMPILE time: `sub SPATH {…} -e SPATH` and `stat SPATH` call the
sub, `use constant CPATH => …` is read, and any other bareword — `-e NOPE`
with nothing of that name anywhere — is the unopened handle NOPE, EBADF.  It
does not matter whether some other statement in the program opened a handle
of that name; perl asks about the *sub*, not about a handle registry.  The
glob slots ask the same question (§7.5).  A backend compiling a STRING EVAL cannot ask the compile-time
question — the fragment has no sub table — and must defer it to whatever
stands in for "is this name a sub here" at eval time; PCL emits
`(p-bareword-value "NAME")` and `%p-fh-arg` asks the image.

**`stat` and `lstat` answer their CONTEXT** (task #1043).  In LIST context the
13-element list (empty on failure); in scalar and void context perl's
`&PL_sv_yes` / `&PL_sv_no` — 1 on success and the **empty string**, not undef,
on failure, so `defined(scalar stat "/no/such")` is TRUE.  The filetests are
not in this rule: each answers its own scalar value (`-s` a size, `-M`/`-A`/`-C`
an age in days, the rest a boolean).

**A FILETEST'S FALSE IS A VALUE, and which false it is carries information**
(normative, s473t6b, task #403).  A `-X` answers

| the operation that would fill `_` | the test | the answer |
|---|---|---|
| SUCCEEDED | holds | `1` (or the value: a size, an age) |
| SUCCEEDED | does not hold | the **empty string** — DEFINED |
| FAILED (ENOENT, EBADF, a NUL in the path) | — | **undef** |

so `-f "/tmp"` is defined and `-f "/nope"` is not, and a program can tell "not
a plain file" from "no such file".  `-e` is the one member with no middle row:
its test *is* the stat, so it is `1` or undef and never `""`.  `-t`, which
fills no `_`, answers the same two falses from its own errno: `""` for ENOTTY
(the handle is open and is not a tty) and undef for EBADF.

**Either false is ONE value**, so a filetest in LIST context contributes
exactly one element: `() = -d $f` counts 1, true or false.  A target that
answers a false filetest with its host's "no value" (CL `NIL`, an empty list)
is wrong in both readings — that was PCL's own bug until s473t6b, and
`t/op/filetest_stack_ok.t` is 135 rows of nothing but this rule.

**`$!` is part of the answer.** EBADF and ENOENT are different facts and every
member of the family sets one of them: EBADF for a handle that is not open,
ENOENT for a missing path — *including a path containing a NUL byte*, which
perl fails ([perl #131895]) where the C layer would truncate it.

**`_` is the previous operand, and it carries two things the operand cannot
say by itself.**  (1) the FLAVOUR of the stat that filled it — reading `_`
with `-l` or `lstat` after a plain `stat` is FATAL, in perl's own two
wordings (`The stat preceding -l _ wasn't an lstat` /
`The stat preceding lstat() wasn't an lstat`).  (2) whether that stat
SUCCEEDED — after a failure `_` is an INVALID buffer, so every filetest but
`-T`/`-B` answers EBADF from it, while `-T`/`-B` go on to open the remembered
NAME and so answer ENOENT.

**Reading `_` performs no stat, and therefore does not change the flavour.**
`lstat $f; -e _; -l _` is legal, and so is a plain `stat _` in the middle of
the chain — perl re-uses the buffer without a syscall and without touching
`PL_laststype`.  The ONE exception is `-T`/`-B`, which OPEN the file and stat
the descriptor, so they DO set the flavour to `stat` — but only when there was
a valid buffer to work from: a `-T` that can open nothing performs no stat at
all, so `lstat "/nope"; -T _; -l _` is legal while `lstat $f; -T _; -l _`
dies.  The same rule read through the stacked spelling: `-l -e _` reads the
BUFFER the inner test left, never the inner test's return VALUE
(`t/op/filetest.t:125`).

PCL implements the buffer as the remembered OPERAND and stats again, rather
than caching perl's `struct stat`; outside a race the answers agree, and each
test keeps its own logic (access(2) for `-r`/`-w`/`-x`, `lstat` for `-l`, the
first-block scan for `-T`/`-B`).  **Reading `_` re-reads with the flavour that FILLED
it** (normative, s538a, #3554): after `lstat $link` the buffer is the link's own
record, so `-d _` / `-f _` / `-s _` / `stat _` answer for the LINK, and `-e _`
after an lstat of a dangling link is true.  Example: `lstat $link_to_dir; -d _`
is false, `stat $link_to_dir; -d _` is true.  A backend may cache the buffer instead —
what it may not do is drop the flavour and the success flag, which are
observable.

### 10d. The shape-dispatching macros are the IR's ASSEMBLER (normative, s525u, R4 of `docs/runtime-review-s525.md`)

Twelve runtime macros inspect the CODE SHAPE of their place argument at
macro-expansion time and pick the store form the compiler already knew:
`p-setf`, `p-list-=`, `p-.=`, `p-pre++`, `p-post++`, `p-pre--`, `p-post--`,
`p-scalar-=`, `%p-viv-root` (behind `p-viv-ensure-hashref` /
`p-viv-ensure-arrayref`), `p-viv-ensure-arrayref`, `p-sort-cmp` and
`%define-compound-pair` (through `%store-back-form`).  The compiler emits ONE
generic spelling (`(p-setf PLACE V)` for every `=`); the macro is the second
lowering step that turns it into a specific store.  **That layer is the IR's
assembler**: a backend that implements these twelve by the arms below
implements every store the emitter can produce.  It shrinks when the parser
program rebuilds lowering (`docs/parser-review-s525.md` §8): the compiler
then names the store op, as perl's optree names `sassign` / `aassign` /
`helem` / `aelem`, and `p-setf` ends with one arm.

`p-setf PLACE V` -- the arms, in dispatch order:

| place shape | expands to | the store op the compiler could name |
|---|---|---|
| a `\`-cast (refaliasing) | `%p-alias-expansion` | alias-store |
| `@sym` / `%sym` | `p-array-=` / `p-hash-=` | aassign to an aggregate |
| `$sym` | `p-scalar-=` | sassign |
| `(p-gethash SYM K)` / `(p-aref SYM I)` | declare SYM if unbound, then the CL `setf` writer | helem / aelem store |
| `(p-gethash (p-gethash\|p-aref …) K)`, `(p-gethash (p-gethash-deref\|p-aref-deref …) K)` | `p-autoviv-set` | vivifying helem store |
| `(p-aref (p-gethash\|p-gethash-deref\|p-aref-deref\|p-aref …) I)` | `p-autoviv-aref-set` | vivifying aelem store |
| `(p-aref-deref …)` `(p-gethash-deref …)` `(p-$ …)` `(p-cast-$ …)`, any other `(p-aref …)` / `(p-gethash …)` | the CL `setf` writer | deref store |
| `(p-if C A B)` | V bound first, then `p-setf` of the chosen arm (#6973) | the arm's own store |
| `(OP ELEM V)`, an assignment to an element (s556b, #7742) | the assignment through ELEM's box, then `box-set` of that box | the element store twice |
| `(p-array-last-index A)` | `p-set-array-length` | `$#a` store |
| `(p-cast-@ …)` / `(p-cast-% …)` | `p-array-deref-=` / `p-hash-deref-=` | aassign through a reference |
| `(vector …)` | `p-list-=` | aassign |
| `(p-aslice A I…)` / `(p-hslice H K…)` | the slice loop (constant subscripts unrolled); an array slice whose right side IS the target array reads a copy (§2.5, #5469); the value by context: the right side's count, or the slice's lvalues (#1206) | slice store |
| `(p-errno-string)` | `(setf (p-errno-string) V)` | `$!` store |
| `(p-pos V)` / `(p-vec S O B)` / `(p-substr S P [L])` | `p-pos` / `p-vec-set` / 4-arg `p-substr` | lvalue builtins |
| `(p-stash …)` | `p-stash-assign` | stash alias |
| anything else | `box-set` | sassign through a box |

The other eleven:

| macro | dispatches on | arms |
|---|---|---|
| `p-list-=` | the LHS list | all plain `$` scalars, at most 8 (the #910 fast path); undef skip placeholders (context wraps peeled); a greedy array / hash; `(p-list-x (vector …) N)` (static or dynamic count); slices and element lvalues; `(p-backslash-list …)` / `(p-backslash-sub …)` refaliasing |
| `p-.=` | the place | a slice (bare / `p-list-scalar` / `p-slice-result`) -> its last element's place (§3.2e3); element `(p-gethash\|p-aref …)` -> append in place through the vivified temps; deref element -> append; `(p-cast-$ …)` -> `%p-deref-append`; other element / accessor place -> store-back; scalar box or raw slot |
| `p-pre++` `p-post++` `p-pre--` `p-post--` | the place | a one-element `(vector X)` unwrapped; a slice -> its last element's box place (§3.2e3); box-returning `(p-aref-box\|p-gethash-box …)`; `(p-cast-$ …)` (the old value captured first); element / accessor places -> store-back; a variable |
| `p-scalar-=` | the VALUE form | `(p-backslash …)` -> store the reference box itself (box-in-box, through STORE when tied); anything else -> a value store |
| `%p-viv-root` | the place | a variable -> vivify a fresh aggregate INTO it; an expression -> the ensure function.  Only the warm test (a box root) is inline; the raw-slot vivification is the out-of-line `%p-viv-root-slow`, which answers the aggregate and the new box the caller stores (s550c, #6153: inline, 80 stores through one root cost SBCL 620 MB of constraint propagation) |
| `p-viv-ensure-arrayref` | (via `%p-viv-root`) | as above, with an array |
| `p-sort-cmp` | the body | leading `declare` forms hoisted above the `return` catch |
| `%define-compound-pair` / `%store-back-form` | the place | element place -> container and key bound once, container vivified; a slice -> its last element's place (§3.2e3; the short-circuit assigns through `%p-elem-place-form` too); every other ACCESSOR place -- a deref (`p-gethash-deref p-aref-deref p-$ p-cast-$`) or an LVALUE BUILTIN (`p-pos p-vec p-substr p-substr-bytes p-array-last-index`) -> every argument bound ONCE (`%p-once-args-form`), then read-modify-write through its writer; all of them through `%p-elem-place-form`, as `\|\|=` `&&=` `//=` and `++` / `--` are (section 4, "evaluated exactly once"); a raw slot (the `-raw` twin) -> plain `setf`; else the generic store.  **The lvalue builtin's TARGET (normative, #971):** when it is an element, the compiler hands the element's BOX -- `substr($a[0],0,2) .= "Q"` is `(p-.= (p-substr (p-aref-box @a 0) 0 2) "Q")` -- for `=` (#960) and for EVERY compound operator alike (`_lvalue_target_form`); the element's VALUE there wrote the result nowhere |

A place shape not in these tables is not emitted; the macros that end in a
fallback arm (`p-setf`'s `box-set`) treat it as a scalar store.

## 11. What a translator may ignore

- Comments; `(declare …)`; `(dynamic-extent …)`.
- The box nv/sv caches (pure optimization).
- The preamble's `@INC`/path setup (environment bootstrap, not program).
- `eval-when` wrappers *if* the target has no phase split — execute in
  order; `BEGIN` ordering is preserved by form order alone.
- The per-section `$a`/`$b` defvars and duplicate `defvar`s (idempotent).
- `p-double-inf` — the single SBCL-specific symbol, meaning IEEE ±Inf.

## 11b. The CL kernel a backend must implement (normative, s470bm, task #1172)

§11 says what a translator may DROP.  This says what it must KEEP: the
non-`p-*` vocabulary a PCL-emitted file actually contains.  It is MEASURED, not
enumerated from the standard — `tools/ir-host-leak.pl` scans the emitted CL of
a whole population, classifies every token as a runtime export, a kernel form,
a literal or one of the program's own identifiers, and prints everything else.
The list below is what the corpus uses; the tool's `%KERNEL` is the same set
in machine form, and the two must agree.

**The whole kernel is 100 names.**  That is the size of the job: a backend
implements 68 host constructs plus the `p-*` inventory (§10a) and it can run
any PCL output.

### Sequencing, binding, and places

| form | JavaScript | C |
|---|---|---|
| `progn` `prog1` `prog2` | a statement block; `prog1` needs a temp | a block; `prog1` needs a temp |
| `let` `let*` | `let` in a block scope; `let*` is sequential `let`s | nested C blocks with locals |
| `lambda` `function` `funcall` `apply` | a closure; `funcall` is a call, `apply` is `f(...args)` | a function pointer plus its captured environment; `apply` unpacks an argv |
| `multiple-value-bind` `values` `multiple-value-list` `nth-value` | return a small array and destructure it | an out-parameter struct, or a pair returned by value |
| `setq` `setf` `psetf` | assignment; `setf` of a call form is that place's setter — the emitter only ever uses `setf` on `aref`, `gethash`, `p-aref`, `p-gethash` and a variable | the same four setters |
| `incf` `decf` `push` `pop` | `+=`, `-=`, `arr.unshift`, `arr.shift` — note CL `push`/`pop` are at the FRONT of a list | the same, on the list representation |
| `the` | drop it (a type assertion, no semantics here) | drop it |

### Conditionals

| form | JavaScript | C |
|---|---|---|
| `if` `when` `unless` | `if` / `if (!…)`; every one of them is an EXPRESSION in CL, so a statement target needs a temp or a ternary | the same |
| `cond` `case` `ecase` `typecase` | `if`/`else if` chains; `case` compares with `eql`, so a `switch` works for numbers and characters only.  `otherwise` is the default arm; `ecase` has none and must throw | the same; `ecase`'s missing arm is an `abort()` |
| `and` `or` | `&&` / `||` — they return the OPERAND, not a boolean, exactly as JS does | a temp plus a branch; they do NOT return int |
| `not` `null` | `!x` where the false value is CL `nil` — **`nil` is not perl's false** (§2.1) | the same |

### Non-local control (§5.3, §6)

| form | JavaScript | C |
|---|---|---|
| `block` `return-from` | a labelled block with `break LABEL`, when the exit is lexical; otherwise a throw of a tagged object caught by that block | a label plus `goto` when lexical, `longjmp` when not |
| `catch` `throw` | a tagged exception: `throw {tag, value}`, caught and re-thrown if the tag does not match.  The tag is a VALUE compared with `eq`, not a static label | `setjmp`/`longjmp` with the tag in the jump buffer |
| `tagbody` `go` | a `while (true) switch (pc)` state machine — `go` can jump BACKWARD, which a labelled `continue` cannot express | labels and `goto`, directly |
| `unwind-protect` | `try { … } finally { … }` | a cleanup label the unwinder runs |

### Definitions, classes, and the phase model (§9)

| form | JavaScript | C |
|---|---|---|
| `defun` `defmacro` | a top-level function.  A `defmacro` is expanded by the CL compiler and never reaches a backend that reads the EMITTED file — the emitted file only CALLS the `p-*` macros, so a backend implements them as functions or inlines them | the same |
| `defvar` `defparameter` `defconstant` | a module-level `let` (`defvar` only initialises when unbound; `defparameter` always) | a global; `defvar`'s once-only rule needs an initialised flag |
| `define-symbol-macro` | a getter/setter pair the emitter's reads and writes go through | an accessor macro |
| `p-defclass` (expanding to `defclass`) `defmethod` `defgeneric` `make-instance` `find-class` | a class per perl package, for the CLOS-backed `@ISA`/C3 machinery (§7.3).  The EMITTED file writes `p-defclass`, never a bare `defclass` — see §7.3 for its readiness rule | a vtable per package |
| `eval-when` | run in form order (§11) | run in form order |
| `in-package` `*package*` | the CURRENT PACKAGE is a real run-time value here, not only a reader concept: a section switch binds `*package*` and the runtime resolves unqualified names against it (§7.1, §9.1).  A backend needs a module-level `currentPackage` with save/restore | the same, as a global with a save/restore stack |

### Data

| form | JavaScript | C |
|---|---|---|
| `list` `list*` `cons` `car` `cdr` `first` `rest` `append` | cons cells.  They appear for the runtime's own list arguments (a capture alist, a facts plist), never for a perl array — that is `vector` | a cons struct, or arrays where the emitter's use is flat |
| `vector` `make-array` `vector-push-extend` `aref` `elt` `svref` `length` | `Array`; `make-array … :adjustable t :fill-pointer 0` is `[]` and `vector-push-extend` is `push` | a growable array |
| `make-hash-table` `gethash` | `Map` (the test is `equal`, i.e. structural string equality) | a string-keyed hash table |
| `equal` `eql` `equalp` | hash-table TEST designators, quoted: `'equal` means "compare strings by content" | the same choice, at table construction |

### Ignorable (see §11) and syntax

`declare` `declaim` `locally` and their bodies — `ignore` `ignorable`
`dynamic-extent` `notinline` `inline` `optimize` `special` `ftype` `type`
`speed` `safety` `debug` `space` `compilation-speed` — are compiler hints and
carry no semantics for a backend.  The lambda-list markers `&optional` `&rest`
`&body` `&key` `&aux` `&allow-other-keys` are parameter syntax (§5.2).  `t`,
`nil` and `otherwise` are the true/false/default constants — and `nil` is
**not** perl's false (§2.1).

### The reader rules a TEXT-parsing backend must implement

The emitted file is CL source, so a consumer that parses it (rather than
consuming B5's data form, when that exists) has to get five reader rules
right.  Each is measured, not theoretical:

1. **`|…|` is verbatim.**  Inside the bars the characters are the symbol's
   name, unmodified — that is how `|$"|`, `|@,|` and every non-ASCII name are
   spelled (§7.1, task #418).  Outside them the token is NFKC-normalised and
   case-INVERTED, which is why an ASCII name must stay bare.
2. **An EMPTY `||` contributes nothing**, so `p-||` and `p-` are the SAME
   symbol — its name is `P-`, and it is perl's `||` (measured s470bm).  A
   backend that matches operator names textually must fold them, or it will
   not find the operator at all.
3. **`#\c` is a character**, and `#\Newline`-style names run to the next
   delimiter.
4. **`#x` / `#o` / `#b` / `#NNr` are NUMBERS**, not symbols — the emitter
   writes character codes and bit masks that way (400+ in `perl-tests/pack.t`).
5. ~~**A string literal may contain a raw newline, a raw tab and a NUL
   byte**~~ — **CLOSED at s470bq (task #1212).**  CL string syntax still has
   no `\n` escape, so the emitter no longer writes such a literal at all: a
   string holding a character below 0x20 is `(p-esc "…")` with the §12b escape
   alphabet in its payload, decoded at macroexpansion.  A line-oriented
   consumer is therefore correct, and a backend implements `p-esc` as its own
   string-unescape — the SAME routine §12b's reader needs.  (The two
   non-evaluated plist slots, `p-let`'s `:perl` and `p-sub`'s `:prototype`,
   keep the plain literal by design: a form there would be read as data.)

### What is NOT in the kernel yet — the measured leaks

A PCL-emitted file today also contains a handful of bare CL functions that
reached the output through a v1 seam.  They are FILED, not fixed
(`tools/ir-host-leak.pl` prints them; the corpus census is 31 distinct
symbols after s470bo — see the closing list below the table):

| family | symbols | where | task |
|---|---|---|---|
| CL arithmetic through a seam | `-` `+` `*` `1+` `1-` `rem` `truncate` `eq` | negative literals, array-length arithmetic, and `use integer`.  `>` LEFT this row at s470bo: the signature-default arity test is `p-arg-supplied-p` now | #1175 |
| CL bitwise | `logior` `logand` `logxor` `lognot` | `use integer`'s `& \| ^ ~` — `perl-tests/bop.t`, `lib/Math/BigInt/Calc.pm` | #1175 |
| CL string building | `format` `intern` | `yadayada`'s message, and `lc`'s symbol lookup.  `concatenate` `'string` `string` `code-char` LEFT this row at s470bo: a `\x{…}` escape and a `tr///` range are one `p-literal-string` with the bad code points as INTEGER arguments | #1175 |
| ~~CL streams~~ | ~~`make-string-input-stream`~~ | **CLOSED s470bo**: the `__DATA__` handle's registration is `p-install-data-handle` (measured: `open $fh, '<', \$s` never reached this).  The quoted handle NAME stays an ARGUMENT of that op and MUST: `DATA` is per-package in perl and `*p-filehandles*` keys on the symbol, so it has to be interned in the emitting file's package.  Interning it in the runtime instead gave the program and every module it loads ONE key, and perl's own `Exporter.pm` `__END__` POD replaced sprintf.t's 566-row table (559 tests -> 1) | — |
| ~~the `loop` macro~~ | ~~`loop`, with its `for` / `across` / `do` keywords~~ | **CLOSED s470bo**: a `\(LIST)` refgen's spread is `p-vector-append` | — |
| a quoted symbol is TWO things (was three) | `'>` `'==` (operator selectors) vs `'start` `'label1` `'undef` `'of` (perl labels and bareword filehandles) — indistinguishable from the token | `p-chain-cmp`, `%p-loop-tag`, `p-readline`, `p-open`, `p-install-data-handle`.  The third meaning, the host TYPE designator `'string`, is gone with `p-literal-string` (s470bo) | #1176 |
| ~~runtime INTERNALS the emitter writes package-qualified~~ | ~~`pcl::%pcl-to-integer` `pcl::%pcl-super-indirect` `pcl::%pcl-local-errno-init` `pcl::%pcl-loop-tag` `pcl::p-qr`~~ | **CLOSED s470bo (#1177)**: all five are EXPORTS now, so §10a's generated inventory has a row for each and `tools/ir-host-leak.pl` needs no per-name exception.  The emitter still writes them qualified — nothing about the emission changed; what changed is that the port list is complete by construction | — |

Until they are closed, a backend either implements those host functions or
refuses the files that contain them; the census says which files those are.
The corpus measurement at s470bm: **38 distinct leaked symbols over 111
files**, and `lib/**` adds none (its only leaks are `use integer`'s, in
`lib/Math/BigInt/Calc.pm`).  Re-measured at s470bo on the MERGED tree, which
is the number to compare against from now on: **41 distinct before, 31 after**.
The ten that left, in the order they were closed:

* #1177 — `pcl::%pcl-to-integer`, `pcl::%pcl-super-indirect`,
  `pcl::%pcl-local-errno-init` (the other two of that five, `%pcl-loop-tag`
  and `p-qr`, were never counted: the tool carried a hard-coded exception for
  them, gone with them);
* #1175 family 2 — `>`;
* #1175 family 3 — `concatenate`, `'string`, `string`, `code-char`;
* #1175 family 4 — `make-string-input-stream`;
* #1175 family 5 — `loop`.

#1179 removed an eleventh, `op:-norequire::plc--norequire`, which the
perl-suite population showed and this one does not.  `Pl/t/ir-host-leak-01.t`
keeps a row per closed family with an EMPTY expected set, so a re-opened
family fails a gate row rather than going unnoticed.

## 12. Worked example

Perl:

```perl
sub greet { my ($name) = @_; return "hi " . $name; }
my @who = ("ann", "bob");
foreach my $w (@who) { print greet($w), "\n"; }
```

Generated CL (abridged):

```lisp
(p-sub pl-greet (&optional ($name (p-undef)) &rest %_args)
  (declare (ignore %_args) (dynamic-extent %_args))
  (block nil (p-return (p-. "hi " $name))))

(let ((@who (make-array 0 :adjustable t :fill-pointer 0)))
  (p-array-= @who (vector "ann" "bob"))
  (p-foreach ($w @who) :my t
    (p-print (p-insensitive-call t (pl-greet $w)) "
")))
```

The call carries **no** context bind while no proven sub has been replaced:
`greet`'s body never observes `wantarray`, so the `insensitive-call` emission
rule (`Pl/Passes.pm`) emits the guarded site, which binds `t` only once the
runtime's guard says a proven sub was given another body (§4, #6560). The general shape — what you see whenever the callee might look — is
`(p-list-ctx (pl-greet $w))`, §4.

Faithful JavaScript-flavored translation, applying this manual:

```js
// §5.2 fast path: params pre-bound, missing → undef; §5.3 catch frame
function pl_greet(ctx, $name = UNDEF) {          // ctx = *wantarray* (§4)
  try { throw new PReturn(p_concat("hi ", $name)); }   // p-. → §3.2 stringify
  catch (e) { if (e instanceof PReturn) return e.value; throw e; }
}
let who = new PArray(["ann", "bob"]);            // §2.3
for (const w of who.elementBoxes()) {            // §6.2 foreach binds boxes
  p_print(pl_greet(LIST_CTX, w.get()), "\n");    // call site binds context
}
```

(A real translator would elide the `PReturn` frame when the body has one
tail return — the same optimization PCL itself applies in reverse.)

## 12b. The DATA form — `pl2cl --emit-sexp` (normative, s470bq, task #1215)

§11b's last block lists the five CL reader rules a text-parsing backend must
implement.  This section removes the need for them: **`pl2cl --emit-sexp`
prints the same lowered tree in a form a ~50-line reader parses in any
language.**  It is a SECOND PRINTER over the CLForm tree (`Pl/DataForm.pm`),
never a transform of the CL text, and the default emission is unchanged — the
flag is absent by default and prints INSTEAD of the CL.

### The grammar

    file    := line+
    line    := form NEWLINE                  -- exactly one top-level form
    form    := "(" ( form | atom )* ")"      -- space-separated
    atom    := symbol | string | number
    symbol  := "|" ( char-not-bar-or-backslash | "\\" char )* "|"
    string  := '"' ( char | escape )* '"'
    escape  := "\\\\" | "\\\"" | "\\n" | "\\t" | "\\r" | "\\u" HEX4
    number  := "-"? DIGIT+ ( "." DIGIT+ )? ( [eE] [-+]? DIGIT+ )?

Five rules, and they are the whole contract:

1. **Every symbol is pipe-quoted, always** — `|p-+|`, `|$x|`, `|:class|`,
   `|nil|`, `|&rest|`.  A KEYWORD's colon is INSIDE the bars, so a reader
   never needs CL's keyword or package syntax; a package-qualified name keeps
   its `::` inside the bars too (`|Foo::pl-bar|`, `|pcl::p-qr|`), which is
   where the symbol's package is stated.  Only `|` and `\` are escaped inside.
2. **Strings carry exactly the six escapes above and nothing else.**  Every
   character below 0x20 and every non-ASCII code point is `\uXXXX`, so the
   file is 7-bit and LINE-ORIENTED: a form never spans a line and a line
   break is never data.  A code point above the BMP is a SURROGATE PAIR, as
   in JSON — a JavaScript consumer's own string parser is already correct.
3. **Numbers are decimal.**  §11b rule 4's `#x41` / `#o777` / `#b1010` radix
   literals are converted; there is no `#` syntax in the data form at all.
4. **A quoted symbol is `(|quote| |X|)` and a character literal is
   `(|char| CODE)`** (or `(|char-name| "…")` for a name this printer does not
   know) — §11b rules 3 and the three meanings of a quoted symbol become
   ordinary forms.
5. **There are no comments.**  The provenance the first line of a CL file
   carries as `;;; pcl:` is the first FORM here (below).

`(p-esc "…")` does not appear: the data form has its own string escapes, so
the wrapper is collapsed to the plain string it denotes.

### The frame forms

    (|p-data-form| 1 "FILE" "MODE" "GENERATION")   -- first line: provenance
    (|p-bucket| SECTION |:BUCKET| |:PHASE|)        -- before each run of forms
    (|p-data-form-end| FORMS ISLANDS)              -- last line: the census

`p-bucket`'s SECTION is a 0-based index over the file's package sections,
BUCKET is `:decls` / `:pkg_enter` / `:defs` / `:run`, PHASE is `:compile` or
`:run`.  The forms are printed in the order the file executes them — every
section's compile-phase buckets first, then every section's run bucket, which
is §9's phase model (a later section's `BEGIN` runs before an earlier
section's run-time code).

### What the data form does NOT carry — and what a consumer supplies

Two things, both DECLARED rather than dropped in silence:

* **v1-seam text.**  A chunk of CL the old text generator produced and that
  never became a tree is `(|p-cl-text| "…")`; one that OPENS forms the tree's
  own body then nests inside is `(|p-cl-text-wrap| "…" CLOSERS form…)`.  A
  pre-spelled CL atom (`(make-p-box nil)` as a `p-let` init) is an island too.
  `p-data-form-end`'s ISLANDS count is how many there were, so "how much of
  this program is structured?" is a number and not an impression.  At s470bq
  the corpus's islands are the `p-let` init spellings and the `local` family's
  open text.
* **The file's environment preamble and the CL-reader bookkeeping the
  assembly writes as text** — `in-package`, `p-defpackage`, `p-defclass`, the
  per-package `$a`/`$b` defvars, the forward-global `defvar`s,
  `p-run-compile-phase-blocks`, `p-set-current-package`.  §11 already says the
  preamble is environment bootstrap; the rest a consumer derives from the
  `p-bucket` markers (a section's package, and the compile→run boundary at
  the first `:run` bucket).  Closing this gap — expressing the assembly's own
  lines as trees — is the data form's remaining work.

### The reader, in Perl

```perl
sub node {                       # returns (node, rest-of-string)
  my ($s) = @_;  $s =~ s/\A\s+//;
  if ($s =~ s/\A\(//) {          # a list
    my @k;
    while (1) { $s =~ s/\A\s+//; last if $s =~ s/\A\)//;
                my ($n, $r) = node($s); push @k, $n; $s = $r }
    return (['list', \@k], $s);
  }
  if ($s =~ s/\A\|//) {          # a symbol: verbatim until the closing bar
    my $n = '';
    while (length $s) { my $c = substr($s,0,1,'');
      if ($c eq "\\") { $n .= substr($s,0,1,''); next }
      last if $c eq '|';  $n .= $c }
    return (['sym', $n], $s);
  }
  if ($s =~ s/\A"//) {           # a string: six escapes, surrogate pairs
    my $v = '';
    while (length $s) { my $c = substr($s,0,1,'');
      last if $c eq '"';
      if ($c ne "\\") { $v .= $c; next }
      my $d = substr($s,0,1,'');
      if    ($d eq 'n') { $v .= "\n" } elsif ($d eq 't') { $v .= "\t" }
      elsif ($d eq 'r') { $v .= "\r" }
      elsif ($d eq 'u') { my $cp = hex(substr($s,0,4,''));
        if ($cp >= 0xD800 && $cp <= 0xDBFF && $s =~ /\A\\u([0-9A-Fa-f]{4})/) {
          my $lo = hex($1);
          if ($lo >= 0xDC00 && $lo <= 0xDFFF) {
            $cp = 0x10000 + (($cp-0xD800) << 10) + ($lo-0xDC00); substr($s,0,6,'') } }
        $v .= chr($cp) }
      else  { $v .= $d } }       # \\ and \"
    return (['str', $v], $s);
  }
  $s =~ s/\A([^\s()]+)// or die "not a token: $s";
  return (['num', $1], $s);      # a number, in its printed spelling
}
```

`Pl/t/ir-data-form-01.t` holds exactly this reader, parses the emission of a
fixture with every shape in it and RE-PRINTS — the round trip must be
byte-identical, which is what makes this section a promise rather than a
description.

### The reader, in JavaScript

The same five rules; the string case is `JSON.parse` on the token, because the
escape alphabet above is a subset of JSON's:

```js
function node(s, i) {                       // returns [value, nextIndex]
  while (/\s/.test(s[i])) i++;
  if (s[i] === '(') { const k = []; i++;
    for (;;) { while (/\s/.test(s[i])) i++;
      if (s[i] === ')') return [{list: k}, i + 1];
      const [n, j] = node(s, i); k.push(n); i = j; } }
  if (s[i] === '|') { let n = ''; i++;
    while (s[i] !== '|') { if (s[i] === '\\') i++; n += s[i++]; }
    return [{sym: n}, i + 1]; }
  if (s[i] === '"') { let j = i + 1;
    while (s[j] !== '"') j += (s[j] === '\\' ? 2 : 1);
    return [{str: JSON.parse(s.slice(i, j + 1))}, j + 1]; }
  let j = i; while (j < s.length && !/[\s()]/.test(s[j])) j++;
  return [{num: Number(s.slice(i, j))}, j];
}
```

## 12c. The FACTS form — `pl2cl --facts` (normative, s470bq, task #1213)

§10b's `facts` key says which of PCL's licences fired over a whole program.
This says where: **with `--facts`, every Kind-A/Kind-B licence that HELD is
printed as `(p-fact (NAME …) FORM)` around the form it licensed.**

    (p-fact (foreach-raw) (p-foreach-raw ($v @a) …))
    (p-fact (local-push)  (p-push @a $x))         ; under PCL_OPT=none
    (p-fact (classic-sort :num-asc) (p-sort …))

`p-fact` is a transparent macro (it expands to FORM), so the annotation costs
nothing at run time and a consumer that ignores it reads the same program.
The NAMES are the optimization registry's (`Pl/Passes.pm`), and the registry
is where the closed set is checked.

**Why it exists** (`docs/plan-speed-and-ir-s470.md` §B.3): a foreign backend
cannot use PCL's fast SHAPES — `%p-push1`, `%p-sort-classic` and `p-incf-raw`
are SBCL-shaped — but it can use the PROOF behind each of them to pick its
own.  So `PCL_OPT=none --facts` is the general-form IR with every proof
attached: the portable speed, with PCL's own consumption of it switched off.
For that to work the FACT must be computed independently of the switch, and
each wired site is written fact-first for exactly that reason.

**Coverage, stated because it is partial.**  Ten licences are wired:
`foreach-range`, `foreach-raw`, `foreach-arrays`, `raw-topic`, `local-push`,
`classic-sort`, `tail-return`, `elem-setf`, `insensitive-call`,
`symref-const`, plus `numeric-slot` with the caveat below.  The rest of the
registry is the **verdict-coverage family** (`raw-slot`, `raw-numeric`,
`str-buffer`, `raw-block-eval`, `raw-op-family`, `raw-closure-capture`,
`raw-return-family`) and `dyn-loop-exit`.  Their licence is not a local form
choice: it is a DECLARATION's class, and that class is already in the IR as
`p-let`'s `:class` and facts tail (§2b.2a) — the thing `--facts` would add is
what the class would have been had the verdict not been suppressed, which
means running the verdict anyway.  `numeric-slot` is the boundary case: it is
wired, but its SITE is only reached because `raw-slot` fired, so it does not
appear under `PCL_OPT=none`.  Task #1216 owns the remainder.
