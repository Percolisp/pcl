# PPI bugs PCL works around — the upstream report

PPI is the Perl parser PCL is built on (`PPI::Document`).  Some of what looks
like a PCL limitation is really a PPI tokenizer or lexer bug, and this file is
where each one is written down: a **minimal repro**, the actual token dump
against the expected one, the **PPI version tested**, and the workaround PCL
carries.  It is meant to be sendable to the PPI maintainers as it stands.

* **Commit ids of the branch `pcl` written below name commits of the tag `pcl-before-rewrite`** (the branch was
  replaced on 2026-12-12 by the maintainer's rebase of the same series: `docs/ppi-fix-at-source-s527.md` 12);
  `vendor/PPI/UPSTREAM` lists today's ids by subject.
* Upstream: <https://github.com/Perl-Critic/PPI> (issues), or rt.cpan.org / PPI.
* **PPI version tested: 1.291** (perl 5.40.3).  Re-run a repro before filing it —
  a newer PPI may have fixed it.
* `docs/ppi-bug-report.t` is the same list as a runnable `Test::More` file:
  every row FAILS on the current PPI, so a passing row means the bug is gone.
* **Fixed at the source (s543i, where PCL's PPI program ended; s543w, the
  Rosetta batch of the lexer's term position; s543x and s546b, fix batches):**
  78 of the catalogued mis-lexes are fixed on PCL's PPI branch (`vendor/PPI`:
  67 groups A .. BO, 163 commits over upstream master `455bfa73`, upstream
  pull request #459); what stays PCL's and why is
  `docs/ppi-fix-at-source-s527.md` §11.

> **Scope.**  Not every PCL parse problem is a PPI bug.  Counter-example:
> `$$ref->()` mis-association is *PCL's* — PPI emits a faithful flat token
> stream (`Cast '$'`, `Symbol '$r'`, `Op '->'`, `List '()'`) and leaves
> precedence to the consumer; PCL's expression parser orders it wrongly.  Only
> things PPI itself tokenizes or structures incorrectly belong here.

## The list

| # | what PPI gets wrong | status |
|---|---|---|
| [1](#1-ref-triple-dereference-tokenized-as---ref--confirmed-1291) | `$$$ref` (triple dereference) tokenized as `$$` + `$ref` | CONFIRMED 1.291 |
| [2](#2-c99-hex-float-literal-0x18p1-split-into-5-tokens--confirmed-1291) | C99 hex-float literal `0x1.8p+1` split into 5 tokens | CONFIRMED 1.291 |
| [3](#3--expr--comparison-chain-misread-as-a-globreadline--fixed-in-ppi) | `< EXPR >` comparison chain misread as a glob/readline | FIXED in PPI |
| [4](#4-7-3-tokenized-as-the-magic-hash---modulo-lost--confirmed-1291) | `7%-3` tokenized as the magic hash `%-` (modulo lost) | CONFIRMED 1.291 |
| [5](#5--literal----anon-hash-comma-separated-misclassified-as-a-block--confirmed-1291) | `{ LITERAL , ... }` (anon hash, comma-separated) misclassified as a Block | CONFIRMED 1.291 |
| [6](#6-for-f-list----lexer-dies-illegal-state-in-for-compound-statement--confirmed-1291) | `for ${*$f} (LIST) { }` — LEXER DIES: "Illegal state in 'for' compound statement" | CONFIRMED 1.291 |
| [7](#7-sub-lvalue-----an-anon-subs-attribute-at-expression-start-becomes-a-label--confirmed-1291) | `(sub :lvalue { … })` — an anon sub's ATTRIBUTE at expression start becomes a LABEL | CONFIRMED 1.291 |
| [8](#8-a-variable-declarations-attribute-is-not-a-tokenattribute--confirmed-1291) | A variable declaration's ATTRIBUTE is not a `Token::Attribute` | CONFIRMED 1.291 |
| [9](#9--punctuation--is-a-variable-but-lexes-as-cast--block--confirmed-1291) | `${ PUNCTUATION }` is a variable, but lexes as Cast + Block | CONFIRMED 1.291 |
| [10](#10-for-accepts-only-my-scalar-as-its-loop-variable--and-mis-lexes-the-rest-of-the-file--confirmed-1291) | `for` accepts only `[my] $scalar` as its loop variable — and mis-lexes the rest of the FILE | CONFIRMED 1.291 |
| [11](#11-pattern-after-a-paren-less-word-is-tokenized-as-division--confirmed-1291) | `/PATTERN/` after a paren-less WORD is tokenized as division | CONFIRMED 1.291 |
| [12](#12-name--a--after-a-term-is-lexed-as-a-glob-not-multiplication--confirmed-1291) | `)*name` — a `*` after a term is lexed as a GLOB, not multiplication | CONFIRMED 1.291 |
| [13](#13-tokenization-of-a-trailing-__end____data__-section-depends-on---confirmed-1291) | Tokenization of a trailing `__END__`/`__DATA__` section depends on `$/` | CONFIRMED 1.291 |
| [14](#14-fh--glob-after-a-list-operator-or-a-block-is-lexed-as-----confirmed-1291) | `<FH>` / `<glob>` after a list operator or a block is lexed as `<` … `>` | CONFIRMED 1.291 |
| [15](#15--followed-by--1--the-operator-is-swallowed-into-a-negative-number--confirmed-1291) | `)` followed by `-1` — the operator is swallowed into a negative NUMBER | CONFIRMED 1.291 |
| [16](#16-perl-540s--logical-xor-is-tokenized-as-two--operators--confirmed-1291) | perl 5.40's `^^` (logical XOR) is tokenized as two `^` operators | CONFIRMED 1.291 |
| [17](#17-a-subscript-after-a-deref-or-a-kv-slice-is-structured-as-something-else--confirmed-1291) | A SUBSCRIPT after a deref or a KV slice is structured as something else | CONFIRMED 1.291 |
| [18](#18-finally----is-not-part-of-the-try-statement--and-eats-the-next-one--confirmed-1291) | `finally { … }` is not part of the `try` statement — and eats the next one | CONFIRMED 1.291 |
| [19](#19-a-call-to-a-sub-named-x-after-a-list-operator-is-lexed-as-the-repetition-operator--confirmed-1291) | A call to a sub named `x` after a list operator is lexed as the repetition operator | CONFIRMED 1.291 |
| [20](#20-two-of-perls-three-ways-to-enable-try-are-not-recognised-so-the-construct-mis-lexes--confirmed-1291) | Two of perl's three ways to enable `try` are not recognised, so the construct mis-lexes | CONFIRMED 1.291 |
| [21](#21-a-term-initial--is-lexed-as-the-smart-match-operator--confirmed-1291) | A term-initial `~~` is lexed as the smart-match operator | CONFIRMED 1.291 |
| [22](#22-a-filetest-after-a-scalar-filehandle-is-split-into----word--confirmed-1291) | A filetest after a SCALAR filehandle is split into `-` + WORD | CONFIRMED 1.291 |
| [23](#23-a--scalar-with-a-non-ascii-name-is-split-into-cast--word--but--are-not--confirmed-1291) | A `$` scalar with a NON-ASCII name is split into Cast + Word — but `@`/`%`/`*`/`&` are not | CONFIRMED 1.291 |
| [24](#24-a-punctuation-named-array--is-split-into-cast--operator--confirmed-1291) | A PUNCTUATION-named array `@?` is split into Cast + Operator | CONFIRMED 1.291 |
| [25](#25--name-after-a-token-that-ends-a-term-is-lexed-as-one-negative-bareword-word--confirmed-1291) | `-name` after a token that ENDS A TERM is lexed as one negative-bareword Word | CONFIRMED 1.291 |
| [26](#26-a-glob-whose-name-is-punctuation-or-a-digit-run-is-split-into-two-operators--confirmed-1291) | A glob whose NAME is punctuation or a digit run is split into two operators | CONFIRMED 1.291 |

Also below: [possibly fixed upstream](#possibly-fixed-upstream--verify-before-trusting) (verify before trusting), and [how to add to this list](#how-to-add-to-this-list).

---

## 1. `$$$ref` (triple dereference) tokenized as `$$` + `$ref`  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527b: group Q, commit `eb16e9d2` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md): upstream PR #428 (toddr-bot, issue #60) taken as it stands and widened to `$${EXPR}`; `$$` before a `$`, a word character or a `{` is a dereference Cast.  PCL's `Pl::PExpr::_split_pid_magic_cast_run` DELETED (corpus-diff identical); upstream PR: #428 (credited in `PR-Q.md`).

**Perl:** `$$$ref` means `${${$ref}}` — a triple scalar dereference.

**PPI:** tokenizes it as the special PID variable `$$` (`PPI::Token::Magic`)
followed by `$ref` (`PPI::Token::Symbol`):

```perl
use PPI;
my $d = PPI::Document->new(\'$$$ref');
$_->isa('PPI::Token') && printf "%-22s %s\n", ref($_), $_->content
    for @{ $d->find(sub { $_[1]->significant }) || [] };
# PPI::Token::Magic        $$
# PPI::Token::Symbol        $ref
```

**Expected:** a Cast/Symbol structure equivalent to `${ ${ $ref } }` (e.g.
`Cast '$'`, `Cast '$'`, `Symbol '$ref'`), the way `$$ref` already yields
`Cast '$'` + `Symbol '$ref'`.

**Impact:** any triple (or deeper) sigil deref is unparseable. PCL documents the
`${$$ref}` block form as the workaround (`docs/not-supported.md` →
"Triple … dereference without braces").

**WORKED AROUND IN PCL (s390, #305) — the workaround note above is retired.**
The mis-lex is positional and therefore repairable: `$$` is the PID only when
it is NOT directly followed by another deref sigil, a scalar, or a brace
block.  `Pl::PExpr::_split_pid_magic_cast_run` is one pre-pass over the token
list (beside `_default_filetest_operand`, before any term machinery) that
rewrites such a `Magic('$$')` into two `Cast('$')`; source ADJACENCY is read
from PPI's own sibling links, not from the whitespace-filtered `@$e`, so
`$$ $x` is left alone.  Everything downstream then sees the ordinary cast run
it already understands.

Note the mis-lex is not uniform, which is why one repair covers all depths:
`$$rr` lexes CORRECTLY (Cast+Symbol), `$$$rr` gives Magic+Symbol, `$$$$rr`
gives Magic+Cast+Symbol — PPI takes `$$` greedily and then resumes normally.

Until s390 this was a **silent statement drop**: the stray Magic matched no
case, the "Missing case" die degraded to a `;; PARSE ERROR` comment, and
`print "x=", $$$rrr->{k}, "\n";` printed NOTHING AT ALL — not even the
literal prefix.  Three such statements were being dropped inside
`perl-tests/ref.t`.  Guard rows: `Pl/t/transpile-test-10.t` (`#305` × 3,
including the inverse that bare `$$` is still the PID).

### 1b. `$${EXPR}` — the same mis-lex, plus a STRUCTURE error on the braces  [CONFIRMED 1.291]

**Perl:** `$${$ref}` is `${ ${$ref} }`, and `$$ {$ref}` — with a space — is
something else entirely (an element of the hash `%$`), so the two spellings
must not be conflated.  Probed on 5.40.3: the adjacent form prints the
double-deref value, the spaced form prints undef.

**PPI:** the adjacent form gives `Magic '$$'` as in bug 1, and then structures
the braces as a **`PPI::Structure::Subscript`** — a hash key — because they
follow what it believes is a variable.  The correct structure is the one PPI
already produces for `${$ref}`: `Cast '$'` + `PPI::Structure::Block`.

```perl
use PPI;
my $d = PPI::Document->new(\'$${$ref}');
print ref($_), "  [", $_->content, "]\n" for $d->schild(0)->schildren;
# PPI::Token::Magic          [$$]
# PPI::Structure::Subscript  [{$ref}]
#
# vs.  PPI::Document->new(\'${$ref}')  ->
# PPI::Token::Cast           [$]
# PPI::Structure::Block      [{$ref}]
```

The child statement differs too: the Subscript wraps a
`PPI::Statement::Expression`, the Block a plain `PPI::Statement`.

**Impact:** repairing only the `Magic` (bug 1's fix) is not enough — a consumer
is then left with `Cast, Cast, Subscript` and a subscript that has no base in
front of it.

**WORKED AROUND IN PCL (s441b, #463 item 1):** the same pre-pass,
`Pl::PExpr::_split_pid_magic_cast_run`, now also re-blesses that
`Structure::Subscript` to `Structure::Block` (and its
`Statement::Expression` child to `Statement`) — exactly the shape `${$ref}`
arrives in — whenever it is the token that made the `$$` two casts.  The
adjacency test that already guards the split keeps the spaced form out, which
is what perl does.  Guard rows: `Pl/t/prefix-incr-deref-01.t` (`#463(1)`, with
the PID and `$$h{k}` inverses).  Unblocked: `t/op/gv.t:911-912` and
`t/uni/gv.t:805-806` (a tie class whose `FETCH`/`STORE` are `$${$_[0]}`), four
dropped statements.

---

## 2. C99 hex-float literal `0x1.8p+1` split into 5 tokens  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527a: group I, commit `d93bd718` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-I.md`).

**Perl 5.22+:** `0x1.8p+1` is a single numeric literal (== 3.0).

**PPI:** tokenizes it as five separate tokens:

```perl
use PPI;
my $d = PPI::Document->new(\'my $x = 0x1.8p+1;');
printf "%-26s %s\n", ref($_), $_->content
    for @{ $d->find(sub { $_[1]->significant }) || [] };
# ...
# PPI::Token::Number::Hex    0x1
# PPI::Token::Number::Float  .8
# PPI::Token::Word           p
# PPI::Token::Operator       +
# PPI::Token::Number         1
```

**Expected:** one `PPI::Token::Number::*` (a dedicated hex-float number token, as
Perl itself tokenizes it).

**Impact:** hex-float literals are uninterpretable from the token stream. PCL
skips `perl-tests/hexfp.t` for this reason (`docs/not-supported.md` → "Hex
floating-point literals").

---

## 3. `< EXPR >` comparison chain misread as a glob/readline  [FIXED in PPI]

**Reported earlier** (PCL `docs/ppi-glob-disambiguation.md`): a chain like
`$x->[0] < $x->[1] > $x->[2]` was misread by PPI as a `<...>` readline/glob,
silently dropping/garbling the statement.

**Status on PPI 1.291:** FIXED upstream — it tokenizes correctly now (zero
`PPI::Token::QuoteLike::Readline`). Do NOT file. It is **not** in
`docs/ppi-bug-report.t`. PCL keeps its own regression guard for it in
`Pl/t/misc-fixes-02.t` ("chained < > comparison is not misparsed as a
glob/readline") so we notice if either PPI or PCL regresses.

---

## 4. `7%-3` tokenized as the magic hash `%-` (modulo lost)  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527a: group B, commit `1cff9293` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-B.md`).

**Perl:** `7%-3` is `7 % -3` → `-2`. `%+`/`%-` are the named-capture magic
*hashes*; they only appear in term position, never right after a term.

**PPI:** with no space, `%-` (and `%+`) tokenizes as `PPI::Token::Magic`, losing
the `%` operator:

```
PPI::Token::Number  7        # PPI gives the spaced form 7 % -3 correctly:
PPI::Token::Magic   %-       #   Number 7 / Operator % / Number -3
PPI::Token::Number  3
```

**Repro + ready-to-send report:** `docs/ppi-bug-modulo-magic.md`. Failing test is
Bug 3 in `docs/ppi-bug-report.t`.

**Impact:** any `term%-operand` / `term%+operand` is a PCL PARSE ERROR. PCL works
around it in `Pl/Parser.pm` (`_fix_modulo_magic`): a `%-`/`%+` Magic token that
directly follows a term is re-split into `% -`/`% +` on the PPI tree, then
re-parsed (so strings/regexes are untouched). Regression guard in
`Pl/t/misc-fixes-02.t`.

---

## 5. `{ LITERAL , ... }` (anon hash, comma-separated) misclassified as a Block  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527c: group W, commit `a2f28ed9` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-W.md`).  PCL's _bare_block_is_anon_hash is deleted.  Not covered (a different toke.c rule): a { first inside a map/grep block, #3962.

**Perl:** in term context, a leading `{` whose first element is a *string or
number literal* followed by `,` is an anonymous-hash constructor, exactly like the
`=>` form.  `eval "{ 'a' , 'foo' }"` returns a HASH ref (`{a => 'foo'}`); `{ 1, 2 }`
likewise.  (Barewords `{ foo, 1 }` and variables `{ $x, 1 }` stay code blocks —
Perl only promotes a *literal* first element.)

**PPI:** only `=>` triggers Constructor classification.  With a comma it returns a
`PPI::Statement::Compound` wrapping a `PPI::Structure::Block`, i.e. a code block:

```perl
use PPI;
for my $src ("{ 'a' , 'foo' }", "{ 'a' => 'foo' }") {
  my ($c) = PPI::Document->new(\$src)->schildren;
  printf "%-18s -> %s :: %s\n", $src, ref($c), join(",", map ref, $c->schildren);
}
# { 'a' , 'foo' }   -> PPI::Statement::Compound :: PPI::Structure::Block
# { 'a' => 'foo' }  -> PPI::Statement          :: PPI::Structure::Constructor
```

**Expected:** both should be `PPI::Structure::Constructor` (anon hash), since Perl
treats `{ LITERAL , ... }` and `{ LITERAL => ... }` identically in term context.

**Impact:** `eval "{ 'a', 'b' }"`-style hash construction (and any rvalue
`{ LITERAL, ... }` PPI happens to flatten to a Compound) was generated as a bare
block.  Surfaced via Perl's own `t/comp/term.t` tests 15/17/19.  PCL works around
it in `Pl/Parser.pm` (`_bare_block_is_anon_hash`, used from
`_process_compound_statement`): a leading-`{` Compound whose body is a single
expression statement starting with a `Quote`/`Number` literal followed by `,`/`=>`
is re-routed to the anon-hash constructor codegen.  Deliberately narrower than the
map/grep block detector (`_block_is_hash_constructor`), where `{ 'a', $_ }` is a
genuine code block.  Regression guard in `Pl/t/transpile-test-04.t`.

---

## 6. `for ${*$f} (LIST) { }` — LEXER DIES: "Illegal state in 'for' compound statement"  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527c: group U, commit `a320f21a` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-U.md`).  A dereference loop variable now costs its STATEMENT (announced, run-time die; #1580), not the file.

Minimal repro (found s358, task #253 — kills `t/op/for.t` line 767 whole-file):

```perl
no strict 'refs';
my $f = "v";
for ${*$f} (5,11,33) { print }     # valid perl; runs, printing 5,11,33
```

`PPI::Document->new` returns undef with `Lexer failed: Illegal state in
'for' compound statement`.  This is not a mis-tokenization but a hard LEXER
failure: the foreach loop-variable slot accepts `$x` / `my $x` but not a
block-deref lvalue `${*$f}` (a glob-deref used as the loop alias — the perl
suite's low-refcnt-package-var / assert-SEGV regression test).  Plain
`for $x (…)` is fine; `foreach ${*$f} (…)` fails identically.

PCL-side status: **no workaround** — the whole file fails to transpile, and
that is the honest report.  `t/op/for.t`'s rows in the s323e suite snapshot
were an ACCIDENT of `--lenient-ppi` truncation (the same class as the #228
`lex.t` registration); the flag was retired by ruling (§5a.4, s356), so the
file now reads TRANSPILE-FAIL.  It is NOT a flip loss and NOT a PCL
regression (task #253, `docs/fable-answers-s357.md`); it joins the #254 §4
residue registration with this cause.  Ready to file upstream as **bug 4
in `docs/ppi-bug-report.t`** (self-contained Test::More file, all four
rows FAIL on 1.291 = the bugs).  A CANARY row in `Pl/t/misc-fixes-02.t`
asserts the current broken state — when a PPI upgrade fixes the lexer,
that row FAILS, which is the signal to drop this section and un-register
op/for.t.

---

## 7. `(sub :lvalue { … })` — an anon sub's ATTRIBUTE at expression start becomes a LABEL  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527b: group S, commit `6a5de5c1` on branch `pcl`, vendored as vendor/PPI; `Tokenizer::_label_position`: a word before a colon is a label only where a statement starts -- the tokenizer alone, upstream PR #430 (a Lexer site) is not needed for these rows); PCL's `Pl::Parser2::_normalize_anon_sub_attrs` + `_repair_swallowing_prototypes` DELETED, so `(sub :prototype($) {…})` keeps its prototype; upstream PR: pending (`PR-S.md`).

Minimal repro (found s365, task #268 — `t/op/sub_lval.t`):

```perl
my @a = (sub :lvalue { 1 });          # perl: one code ref
for my $s (sub :lvalue { 1 }) { }     # perl: one iteration
```

Token dump — the SAME text tokenizes two different ways depending on
position:

```
my $f = sub :lvalue { 7 };        # mid-expression: CORRECT
   Word(sub)  Operator(:)  Attribute(lvalue)  Block

my @a = (sub :lvalue { 1 });      # at expression START: WRONG
   Label(sub :)  Word(lvalue)  Block

my @a = (sub :lvalue :method {}); # chained attributes chain as Labels
   Label(sub :)  Label(lvalue :)  Word(method)  Block

for my $s (sub :lvalue {1}, 2) {} # inside a `for` list, WORSE:
   Structure::For
     Statement::Compound [ Label(sub :) ]        <- its own STATEMENT
     Statement           [ Word(lvalue) Block Operator(,) Number(2) ]
```

Expected: `Word(sub) Operator(:) Attribute(lvalue)` in every position — a
`sub` keyword cannot be a label name, so `sub :` is never a label.  The
lexer's statement-start heuristic ("Word `:`" = label) fires before the
`sub` keyword is considered.  In the `for` case the mis-lex also makes PPI
call the loop parens a `PPI::Structure::For` (a C-style for header), so the
loop VARIABLE and the list end up in structurally different shapes than a
plain `for my $x (LIST)`.

PCL-side workaround: `Pl::Parser2::_normalize_anon_sub_attrs` (a
document-level pass beside the other PPI repairs) merges the split
statements back together, drops the attribute run, and re-blesses the
`Label('sub :')` into a plain `Word('sub')`; the `Structure::For`
re-bless sits in `_lower_compound` and keys on "a C-style `for` never has a
loop VARIABLE before its parens".  Before it, the expression fell through to
`Bug. Fell through. Missing case: [` and the whole statement was replaced by
a PARSE ERROR comment — silently dropping code.  Guard rows:
`Pl/t/transpile-test-09.t` (`anon sub with attributes in expression
position (#268)`), which also holds the inverse guards (a REAL loop label
must still lower as a label).

### 7b. …and if the prototype text ends in `$`, the `$)` eats the paren too  [CONFIRMED 1.291]

Found s367 (task #270) by adversarial probing of the 7 repair.  INSIDE the
mis-lexed run, `prototype($)`'s closing paren is tokenized as the **magic
variable `$)`**, so the attribute's paren group never closes there — PPI
closes it on the SUB's own closing paren instead and swallows the block:

```perl
my @l = (sub :prototype($) { 42 });   # perl: 42.  PCL (before the fix): NOTHING, exit 0.

   Label(sub :)  Word(prototype)
   Structure::List ( … )              <- closed by the OUTER `)`
     Magic($))                        <- ate the prototype's own `)`
     Structure::Subscript { 42 }      <- the sub's BLOCK, swallowed
   … and the enclosing List is left UNFINISHED (`( ... ???`)
```

Every prototype whose text ends in `$` hits it — `($)`, `(;$)`, `($;$)`,
`($$;$)`, … including the single most common prototype there is.  `($$)`,
`(\@)`, `($_)` and friends lex correctly and take the 7 path unchanged
(verified live).  `(;$)` mangles one layer further again: its `;` becomes a
`Statement::Null`, which is INSIGNIFICANT, so any `schildren`-based walk
misses it.

Because the stolen `)` belongs to the enclosing structure, no local tree
edit restores a well-formed tree (and inside a `for` LIST the damage spreads
across sibling statements).  So `Pl::Parser2::_repair_swallowing_prototypes`
runs BEFORE all the 7 tree surgery and does not read the tree at all: it
walks the RAW TOKEN STREAM from each `sub :` Label and, when the run spells
`:[attr:]*prototype(` … `$)`, blanks exactly those tokens.  The document
text then reads `sub { … }` as if the attribute had never been written, and
one reparse (`_reparse_doc`, shared with the state prepass) yields the tree
PPI would have built for the plain anon sub.  Dropping the prototype is
effect-only and ANNOUNCES on stderr, per the s329 boundary.

The silent half is closed too: 7's repair used to `next` when its run did
not end at a Block — the deliberate "don't guess" guard — after which the
statement was dropped with a PARSE-ERROR comment at exit 0.  A `sub :` Label
is only ever produced by this mis-lex, so a run that does NOT end at a Block
is known-mangled input, and it now **dies naming the shape**.  Guard rows:
`Pl/t/transpile-test-09.t` (`anon sub :prototype ending in $ at expression
start (#270)`), with `($$)`/`(\@)` and a NAMED `sub f :prototype($)` as the
inverse guards.

---

## 8. A variable declaration's ATTRIBUTE is not a `Token::Attribute`  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527b: group S, commit `6a5de5c1`; `Tokenizer::_after_declared_variables`: the colon after `my`/`our`/`state` + a variable or list introduces Attribute tokens; a TYPED declaration -- `my Dog $spot : attr` -- by `ded727c3` (s530: the companion run of t/op/attrs.t found `eval q{my A $x : plugh;}` dying, because `_strip_decl_decorations` had stopped reading the Word form); `Pl::Parser2::_strip_decl_decorations` STAYS (it is the drop-and-announce semantics) and now reads the Attribute tokens; upstream PR: pending (`PR-S.md`).

Minimal repro (found s395, task #314 family F-A2 — `t/op/attrs.t`, `t/uni/attrs.t`):

```perl
my $x : shared = 1;      # valid perl; prints 1
```

```
# PPI::Document->new(\'my $x : shared = 1;')->tokens
# PPI::Token::Word          my
# PPI::Token::Symbol        $x
# PPI::Token::Operator      :          <-- expected PPI::Token::Attribute 'shared'
# PPI::Token::Word          shared     <--
# PPI::Token::Operator      =
# PPI::Token::Number        1
# PPI::Token::Structure     ;
# (statement class: PPI::Statement::Variable)
```

PPI *does* produce a `PPI::Token::Attribute` for the same syntax on a **sub**
(`sub f : lvalue {…}`), but inside a `PPI::Statement::Variable` the attribute
run comes back as a bare `Operator ':'` followed by ordinary `Word`s (plus an
argument `List` for `: Foo(bar)`). So there is no way to tell a declaration's
attribute from an unrelated `?:` fragment except by position.

Why it matters beyond tidiness: the shape is indistinguishable from a
declaration followed by a trailing expression, so a consumer that supports
`my $x <tail>` will silently take `: shared = 1` as that tail. In PCL that made
`my $x : shared = 1; print $x` **print nothing** — a silent wrong that had been
live since the scalar branch shipped, found only by probing the family.

PCL-side workaround: `_strip_decl_decorations` (Pl/Parser2.pm) deletes the
attribute run in ONE document pre-pass, before any decl-shape matcher runs, and
ANNOUNCES the drop (rule 12, effect-only). Unblocked `t/op/attrs.t` 0 → 28 and
`t/uni/attrs.t` 0 → 8; the remainder is the attribute PROTOCOL (task #322).

---

## 9. `${ PUNCTUATION }` is a variable, but lexes as Cast + Block  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527d: group AF, commit `320d7a97` on branch `pcl`, vendored as vendor/PPI -- the Magic token keeps the braced text (`@{+}`); PCL reads the plain spelling through `Pl::Parser::_canonical_spaced_symbols`; a name outside PPI's %MAGIC (`%{^}`) still lexes as Cast + Block, so `Pl::PExpr::_fold_braced_punct_magic` STAYS (the registry row's `want` changed to the braced text)); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-AF.md`).

Minimal repro (found s395 — `t/re/pat_rt_report.t`, 2513 rows behind it):

```perl
my @plus = @{+};        # valid perl: @{+} IS the magic array @+
print "@{+}";           # same in a string, and in a pattern: qr/A@{+}B/
```

```
# @{+}    -> Cast '@'  Structure '{'  Operator '+'  Structure '}'
# @{foo}  -> Cast '@'  Structure '{'  Word     'foo'  Structure '}'   (same shape)
# ${!}    -> Cast '$'  Structure '{'  Operator '!'  Structure '}'
# $#-     -> PPI::Token::Magic '$#-'                 (NOT an ArrayIndex)
```

Perl's `${ NAME }` accepts a punctuation name, so `@{+}` is `@+`, `${!}` is
`$!`, `%{+}` is `%+`. PPI folds the **identifier** spelling (`@{foo}` → `@foo`)
and the **caret** spelling itself, but leaves the punctuation ones as a deref
Cast over a Block containing a lone `Operator`. A deref block holding exactly
one Operator token can never be an expression, so this is unambiguous and PPI
could fold it the same way it folds the others.

Second half, same family: `$#foo` lexes as `PPI::Token::ArrayIndex`, but `$#-`
and `$#+` come back as a single `PPI::Token::Magic` — so a consumer keyed on
ArrayIndex sees no case at all and emits the name as a bare symbol.

In PCL this was a **silent empty list** in plain code and a die in a pattern.
Workaround: one decision function (`Pl::PExpr::braced_punct_magic_name`) asked
by the token pre-pass and by StringInterpolation's `@{…}` scanner — a pure
re-tokenization, no new emission case. `t/re/pat_rt_report.t` 0 → 2431.

---

## 10. `for` accepts only `[my] $scalar` as its loop variable — and mis-lexes the rest of the FILE  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527c: group U, commit `a320f21a` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-U.md`).  _repair_nary_foreach / _repair_alias_foreach STAY: they are the lowering of the two heads, not a PPI repair.

Minimal repros (found s396, tasks #327 and #329):

```perl
use feature 'refaliasing', 'declared_refs';
for \my %e (@l) { A() }          # valid perl 5.22+: %e aliases each element
for my ($q, $r) (@l) { A() }     # valid perl 5.36+: two at a time
```

```
# for \my %e (@l) { A() } print "x";
#   PPI::Statement::Compound   for
#   PPI::Statement             \my %e (@l) { A() } print "x";
#
# for my ($q, $r) (@l) { A() } print "x";
#   PPI::Statement::Compound   for my
#   PPI::Statement             ($q, $r) (@l) { A() } print "x";
#
# for my $q (@l) { A() } print "x";            <-- the shape PPI does handle
#   PPI::Statement::Compound   for my $q (@l) { A() }
#   PPI::Statement             print "x";
```

The loop-variable slot only accepts `$scalar` or `my $scalar`. A `\`-cast
(refaliasing), a non-scalar (`%e`, `@a`), and the 5.36 parenthesized
n-at-a-time list all fail it — and unlike §6 this is **not** a clean lexer
error: the `Compound` statement silently keeps only the keyword, and the entire
rest of the construct **plus every following statement up to the next `;`** is
swallowed into one flat sibling `PPI::Statement`. A consumer therefore sees a
`for` with no list and no block, and loses unrelated code with it.

Related: §6 is the same slot rejecting a block-deref lvalue `${*$f}`, where it
dies loudly instead. The two together suggest the loop-variable slot is the
thing to widen upstream.

PCL-side workaround: repair the RAW TOKEN STREAM and reparse (the §7b pattern —
no tree edit can work, the enclosing structure is unfinished). Both shapes are
re-spelled into constructs PPI does lex:

```perl
for \my %e (@l) { BODY }      =>  for my $tmp (@l) { \my %e = $tmp; BODY }
for my ($q,$r) (@l) { BODY }  =>  my @L = map \$_, (@l); my $I = 0;
                                  while ($I < @L) { \my $q = $L[$I];
                                                    \my $r = $L[$I+1]; BODY }
                                  continue { $I += 2 }
```

`_repair_alias_foreach` / `_repair_nary_foreach` (Pl/Parser2.pm). Unblocked
`t/op/const-optree.t` 0 → 86 and `t/op/for-many.t` 0 → 63. Guard rows in
`Pl/t/refaliasing-01.t`.

---

## 11. `/PATTERN/` after a paren-less WORD is tokenized as division  [CONFIRMED 1.291]

**SPLIT (s543f).**  The half after a BUILTIN that takes an operand (`print /x/`, `when /x/`,
`1 while /x/g`, `sin /;/`) is §71, FIXED on PCL's branch (group BE).  What stays here is the half
after a USER'S word (`ok /x/`, `is`, `like`): perl reads a match there only when a sub of that name
is declared before the line, so only a declaration decides -- PCL's `_repair_word_match` (the
prototype table), registry row §11 (open), the twins' §11 rows 9 / 13 / 15 / 16 (TODO on the
branch).

**Perl:** after a bareword that is not a known unary operator, the tokenizer
expects a TERM, so `/` starts a match against `$_`:

```perl
sub ok { print "ok(@_)\n" }
$_ = "aa";
ok /a/, "desc";        # perl: ok(1 desc)
print /a/, "\n";       # perl: 1        <- a CORE list operator, same shape
```

**PPI:** correct after `grep`, `return`, `(` and `=` — and wrong after any
other Word, including core list operators:

```
ok /x/, 1;      Word(ok)     Operator(/) Word(x) Operator(/) Operator(,) Number(1)
print /x/, 1;   Word(print)  Operator(/) Word(x) Operator(/) Operator(,) Number(1)
grep /x/, @a;   Word(grep)   Regexp::Match(/x/)  Operator(,) Symbol(@a)      <- right
return /x/;     Word(return) Regexp::Match(/x/)                              <- right
ok(/x/);        Word(ok) Structure(() Regexp::Match(/x/) Structure())        <- right
```

Nothing downstream can recover it: the pattern's own text has been
re-tokenized *as code* (`/$qr/` becomes two divisions around a Symbol), so the
match and the whole argument list are lost. The rule PPI already implements
for `grep`/`return` is the general one — a `/` in TERM position (after a Word
that is not a term itself) starts a match.

**Repro + failing row:** Bug 8 in `docs/ppi-bug-report.t`.

**Impact on PCL: SILENT WRONG, two flavours (task #351).**  The statement is
dropped whole — `ok /$qr/, "desc";` produces no call at all (`t/re/pat_re_eval.t`
line 1114, `t/re/pat.t`) — and with a modifier letter it compiles to real
DIVISION: `ok /foo/x, "d";` emits `(P-/ (P-/ …) "x")` and dies at run time with
`division-by-zero`.

**PCL workaround (s404):** `_repair_word_match` in `Pl/Parser2.pm` rewrites the
opening `/` to `m/` on the raw token stream and reparses.  Its condition is
perl's, and it is a NEGATIVE, which is what makes it safe: perl reads `/` after
a bareword as division ONLY when the word is a TERM (a constant, a
`()`-prototyped sub, or a 0-ary builtin) — for anything else perl does not fall
back to division, it is a **syntax error** (measured: `ok /foo/` with `ok`
undeclared, and with `ok` declared BELOW, are both syntax errors).  PCL assumes
valid Perl (principle 9), so "not a term" is exactly the test.  Measured over
both populations: 28 `WORD /` sites, of which the repair fires on `ok`, `while`
and `when` and must NOT fire on `map { … } <op/*>`, where PPI derails a GLOB
into `< Word / * >` — hence the `<` guard.  Removes 11 dropped statements.

### 11a. The mis-lex takes THREE shapes, and the s404 workaround only saw one  (task #872, s458)

The repair asks one sanity question before firing — *is there a closing `/`?* —
and it asked it by scanning forward for a bare `Operator(/)`, stopping at the
first `Structure(;)`.  Both halves are wrong, because **everything between the
two delimiters has been re-tokenized as code**, so the pattern's own text
supplies `;`s and eats `/`s:

```
1 while /b(?{$n++; $n++})c/g;         # the `;` is INSIDE a (?{…}) code block
  Word(while) Operator(/) Word(b) Structure(() Operator(?) Structure({)
  Symbol($n) Operator(++) Structure(;)   <-- scan stopped here, repair declined
  … Structure(}) Structure()) Word(c) Operator(/) Word(g) Structure(;)

1 while /(a+b?)x/g;                   # after a (…) group PPI is in TERM position
  Word(while) Operator(/) Structure<(a+b?)> Operator(x)
  Regexp::Match</g;\nprint "next\n";>    <-- the closing / STARTED a match that
                                            swallowed the rest of the FILE

push @p, $1 while /([a-c])\//g;       # an escaped delimiter
  … Structure()) Cast(\) Operator(//) Word(g) Structure(;)
                          ^^ the closing / merged with the modifier-less / into
                             the defined-or operator
```

Note the second: PPI emits **both** an `Operator(/)` and a `Regexp::Match`, so
the statement it builds is not merely wrong, it is unbounded — one file-length
token.  The third shows the delimiter merging into a LONGER operator (`//`,
and by the same route `/=`, `//=`).

**PCL (s458, `Pl::Parser2::_match_close_after`):** the forward scan now tracks
`(`/`{`/`[` nesting and honours a `;` only at the statement's own depth, and
accepts as the close any `Operator`- or `Regexp`-class token whose content
BEGINS with `/`.  It answers yes/no, never *where*, so a `/` that is pattern
text rather than the true close is still the right answer.  Closes 5 census
drops in `t/re/pat.t` and `t/re/pat_advanced.t` — the `1 while /…(?{…})…/g`
counting loop — and the escaped-delimiter shape probed above.

### 11b. The damage CASCADES to the next statement, and MANUFACTURES tokens  (task #931, s461ar)

§11a noted in passing that after a `(…)` group PPI is back in term position and
the closing delimiter starts a match of its own.  That is not a property of the
group — it is the general shape, and it is what makes this bug *unbounded*: the
tokenizer passes the closing `/` and is in term position again, so the **next**
`/` in the file opens a `Regexp::Match` that runs to the one after it.  Two
adjacent `ok /…/` statements therefore collapse into ONE, with the second `ok`
buried *inside a token*:

```perl
sub ok { 1 }
$_ = 'aaabccc';
 ok /a+b?c+/, "one";
 ok /a*b?c*/, "two";
print "done\n";
```

perl: five statements, both calls run.  PPI 1.291 (`->schildren`): **three**,
the last of which is the whole rest of the file.  The token stream:

```
Word(ok) Operator(/) Word(a) Operator(+) Word(b) Operator(?) Word(c) Operator(+)
Regexp::Match</, "one";\n ok /a>          <-- the SECOND `ok` is inside this token
Symbol(*b)                                <-- manufactured: see below
Operator(?) Word(c) Operator(*)
Regexp::Match</, "two";\nprint "done\n";\n>
```

Two consequences a consumer has to plan for, and neither is visible from one
statement:

1. **A repair cannot be a single pass.**  The second `ok` is not a `Word` token
   at all until the first repair has been applied and the document reparsed, so
   a one-pass rewrite fixes the first of a run and loses the rest.
2. **The pattern text is tokenized as code, and some of it becomes tokens that
   appear nowhere in the source.**  The `*b` of `a*b?c*` above is a
   `PPI::Token::Symbol` — a typeglob — and `$_` and `*b` are the only Symbols
   the document has.  Any *other* repair that runs over this region is reading
   the inside of a regular expression: a consumer that repairs bug 12
   (`)*name` lexed as a glob) will faithfully rewrite `*b` to `* b` and splice
   a space into the middle of the pattern.  The result still compiles, matches
   something else, and says nothing — the worst outcome available.

**Repro + failing rows:** Bug 8b in `docs/ppi-bug-report.t` (statement count,
manufactured symbol).

**PCL workaround (s461ar):** `_repair_word_match` is now a bounded driver over
`_repair_word_match_pass`, iterating to a fixpoint (each round repairs at least
one `/` or stops, and a file's `/` characters are finite) — the same two-sub
shape `_repair_glob_pattern_cascade` was given in s449 for §14's cascade.  And
it MOVED to run second in `Pl::Parser2::parse`'s repair block, right after that
one and before `_repair_glob_multiply`: a repair whose damage is unbounded must
run before the repairs that read the damaged region, never beside them.
Removes the `t/re/pat.t:106` census drop, which had swallowed three statements
including a `$_ = 'aaaccc'` reset.

### 11c. A pattern that STARTS with a quote-like letter swallows the closing `/` into a QUOTE token  (task #940, s462at)

§11b's manufactured tokens are the general case; this is its worst spelling,
because the token that is manufactured is a **quote-like operator** and it
takes the closing delimiter — and the rest of the file — inside itself.

```perl
sub ok { print(($_[0] ? "ok" : "not ok"), " - $_[1]\n") }
$_ = "zzz";
ok /q*/, "four";
```

perl prints `ok - four`: the pattern `q*` (a literal `q`, zero or more) matches
the empty string in `"zzz"`.  PPI 1.291, after reading the `/` as division, is
in TERM position and reads `q*…*` as a `Quote::Literal` — running to the next
`*` or, as here, to end of file:

```
Word(ok) Operator(/) Quote::Literal<q*/, "four";\n>
```

There is **no closing-delimiter token at all**: it is characters 2-3 of the
quote's content.  A consumer scanning the token stream for the match's closing
`/` finds nothing and declines the repair.

Every quote-like letter derails this way, and the class of the manufactured
token follows the letter — probed one by one on 1.291:

| source        | manufactured token                            |
|---------------|-----------------------------------------------|
| `ok /q*/, …`  | `Quote::Literal <q*/, "four";\n>`             |
| `ok /qq*/, …` | `Quote::Interpolate`                          |
| `ok /m*/, …`  | `Regexp::Match <m*/, "two";\n>`               |
| `ok /s*/, …`  | `Regexp::Substitute`                          |
| `ok /y*/, …`  | `Regexp::Transliterate`                       |
| `ok /tr*/, …` | `Regexp::Transliterate`                       |
| `ok /x*/, …`  | *(nothing — `x` is not a quote-like letter)*  |

**Repro + failing rows:** Bug 8c in `docs/ppi-bug-report.t`.

**PCL workaround (s462at):** `_match_close_after` also answers yes when the
token IMMEDIATELY after the mis-lexed `/` is a quote-like token spelled with an
operator letter and a non-word delimiter and containing a `/`
(`_manufactured_quote_close`).  **Strictly the next token**, and that is
measured, not tidiness: `ok /bcd|xyz/, qq [… /…/];` (`t/re/pat.t:113`) ends in
a description string that contains `/`, so a scan of the whole statement also
"finds a close" after the real closing delimiter — whose preceding token is the
Word `xyz` — and repairs that one too, giving `m/bcd|xyzmmmm/`, one `m` per
fixpoint round.  perl's own lexer licenses the repair wherever it fires:
`sub w {8} print w / 2, " a/b\n";` is a syntax error in perl (`Unknown regexp
modifier "/b"`), i.e. perl reads that `/` as a match as well.

---

## 12. `)*name` — a `*` after a term is lexed as a GLOB, not multiplication  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527a: group B, commit `1cff9293` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-B.md`).

**Perl:** a `*` where a term has just ENDED is multiplication; a glob can only
start where a TERM can.

```perl
my ($s, $k) = (0, "ab");
$s += length($k)*length($k);   # perl: 4
```

**PPI:** after a token that ends a term, `*name` written with no space becomes
one `PPI::Token::Symbol` (a typeglob):

```
$s += length($k)*length($k);   Word(length) List Symbol(*length) List     <- wrong
$s = $x*length($k);            Symbol($x)   Symbol(*length) List          <- wrong
$s = $a[0]*foo();              Structure(]) Symbol(*foo)                  <- wrong
$s = $h{x}*foo();              Structure(}) Symbol(*foo)                  <- wrong
$s = "3"*length($k);           Quote("3")   Symbol(*length)               <- wrong
$s = 2*length($k);             Number(2) Operator(*) Word(length)         <- RIGHT
$s = length($k) * length($k);  … Operator(*) Word(length)                 <- RIGHT (space)
sub f { 1 } *bar = \&f;        Structure(}) Symbol(*bar)                  <- RIGHT (a real glob)
```

A NUMBER on the left, or a single space, lexes correctly — which is what makes
this so easy to miss.

**Repro + failing row:** Bug 9 in `docs/ppi-bug-report.t`.

**Impact on PCL: SILENT WRONG (task #354).**  The statement reaches PExpr as
`Word List Symbol List`, a shape it has no case for, so the WHOLE STATEMENT is
dropped (#138 family).  `Data::Dump` line 325 is exactly this, in any program
that uses it.  **Workaround (s404):** `_repair_glob_multiply` splits the token
back into `*` + word when the previous significant token ends a term.  `}` is
counted only when it closes a SUBSCRIPT — the block-closing case above is a
real glob, and the tree is what tells them apart.

---

## 13. Tokenization of a trailing `__END__`/`__DATA__` section depends on `$/`  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527d: group X, commit `9b106126` on branch `pcl`, vendored as vendor/PPI -- the root: a standalone `PPI::Tokenizer` takes the line end of a comment and of an `__END__` line without `chomp`, so it no longer reads `$/` (s527c fixed the Document entry)); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-X2.md`).

**FIXED on PCL's PPI branch** (s527c: group X, commit `3a08ed1f` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-X.md`).  The Lexer runs the tokenizer with $/ = "\n"; PCL's _trim_invented_tail is deleted.  A standalone PPI::Tokenizer still reads $/ in Token::Word / Token::Comment's chomp (a token-file change, handed over).

**Perl:** `$/` is an input-record separator for *reading*; it has nothing to do
with how source text is parsed.

**PPI:** with `$/` undefined (slurp mode — extremely common in code that has
just read the source with `local $/`), a document whose LAST line is `__END__`
or `__DATA__` comes back with ONE EXTRA newline in the section:

```perl
my $src = "# c\n__END__\n";
{ local $/; PPI::Document->new(\$src)->serialize }   # 13 bytes — an extra "\n"
PPI::Document->new(\$src)->serialize                 # 12 bytes — correct
```

so `serialize` is not the identity and the DATA section gains a line that the
file does not contain.

**Repro + failing row:** Bug 10 in `docs/ppi-bug-report.t`.

**Impact on PCL: SILENT WRONG, fixed at both ends (s404).**  `pl2cl`'s stdin
branch had a bare `local $/;` that stayed in effect across the parse, so every
program transpiled through `pl2cl < file` got an extra empty line in its
`<DATA>` handle (this is how `tools/emission-ab.pl` feeds files, which is where
it surfaced).  The slurp is now scoped, and `_ppi_parse` — the one place either
pipeline turns source into a document — trims trailing whitespace the parse
invented, so the result no longer depends on the caller's `$/` at all.

---

## 14. `<FH>` / `<glob>` after a list operator or a block is lexed as `<` … `>`  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527d: group AH, commit `a33452b4` on branch `pcl`, vendored as vendor/PPI -- the after-a-BLOCK half only (`map { … } <$fh>`, `if (…) { } <STDIN>`); s527g: group AH, commit `5c74a167` -- the after-an-OPERATOR and after-a-BUILTIN half, §14d; after a USER sub only the prototype table knows, so that half stays PCL's (`_repair_readline_cascade`, `_fix_ppi_glob_after_block`)); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-AH.md`).

**Perl:** `<…>` in TERM position is a readline/glob, wherever that position
comes from — after `sort`, after `print`, after a `map`/`grep` block.

**PPI:** correct after `=` and after a comma, wrong after a list-operator Word
or a closing brace it took for the end of a term:

```
my @s = <op/*>;               QuoteLike::Readline(<op/*>)              <- right
join ",", <STDIN>;            QuoteLike::Readline(<STDIN>)             <- right
sort <STDIN>;                 Word(sort) Operator(<) Word(STDIN) Operator(>)   <- WRONG
print <STDIN>;                Word(print) Operator(<) …                <- WRONG
my @l = sort <$fh>;           … Operator(<) Symbol($fh) Operator(>)    <- WRONG
map { $h{$_}++ } <op/*>;      … Structure(}) Operator(<) Word(op) Operator(/) Operator(*) Operator(>)  <- WRONG
my @s = grep { 1 } <op/*>;    same                                     <- WRONG
```

This is the same operator-vs-term expectation error as §11 and §12, in the
third direction: a TERM position PPI reads as an operator one.  (§3 was the
INVERSE — comparison chains read as globs — and was fixed upstream in 1.291;
this direction was not.)

**Repro + failing row:** Bug 11 in `docs/ppi-bug-report.t`.

**Impact on PCL: none today, because two workarounds cover it — but they are
load-bearing and undocumented until now (logged s404).**
`Pl::PExpr::_fix_ppi_glob_after_block` scans the token run for `< … >` that
looks like a glob/readline and rebuilds the single
`PPI::Token::QuoteLike::Readline` token; it is why `sort <$fh>`, `print <$fh>`
and `map { … } <op/*>` all transpile correctly (probed against perl, s404).
The second is a NEGATIVE dependency: `_repair_word_match` (§11) must NOT treat
the `/` inside a derailed `<op/*>` run as a match, so it skips a `/` whose
Word is preceded by `<` — i.e. this bug's damage is what that guard is keyed
on.  If PPI is fixed, both come out together.

### 14b. THE CASCADE — a `/` after the mis-read `>` becomes a MATCH  (task #479)

The claim above that the impact is "none today" was true only of the three
tokens the rebuild reaches.  Once `>` has been taken for an operator, the
tokenizer is in OPERATOR-just-seen state, so the **next `/` is read as the
start of a match** — and PExpr's rebuild cannot undo that, because by then the
`/` and everything it swallowed are ONE token:

```
my $so = $ok ? <$f> // "" : "";
  Operator(?) Operator(<) Symbol($f) Operator(>) Regexp::Match(//) Quote::Double("") …
                                                 ^^^^^^^^^^^^^^^^^ should be Operator(//)

my $so = $ok ? <$f> / 2 : "";
  Operator(?) Operator(<) Symbol($f) Operator(>) Regexp::Match(/ 2 : "";)
                                                 ^^^ the REST OF THE STATEMENT
```

perl reads both as one would expect (`<$f>` is a term, so `/` and `//` are
operators):

```
$ printf 'hello\n' > /tmp/x
$ perl -e 'open(my $f,"<","/tmp/x"); my $s = 1 ? <$f> // "" : ""; print $s'
hello
```

**Impact on PCL: a DROPPED STATEMENT (#138 family) — and it was in our own
harness.** `perl-tests/t/test.pl`'s `runperl_and_capture` had two of them, so
every one of the 108 sweep files re-transpiled a file with two dropped
statements; it was the first thing the #472 child-drop instrument found.  The
`/ 2` spelling is worse: the swallowed text takes the rest of the statement
with it, so the drop message quotes code from three lines further down.

**Workaround (s446k):** `Pl::Parser2::_repair_readline_cascade`.  The cascade
cannot be undone token by token, so the repair works at SOURCE level like
`_rewrite_state_prepass`: it spells the diamond as the call perlop says it is
(`<$f>` → `readline($f)`) and reparses, after which PPI tokenizes the whole
statement correctly.  It fires only where the cascade actually happened — the
`<` must be in term position (`_ends_term`), the body must be a readline body
(a simple scalar or a bareword handle; `<>` is left alone) and a `Regexp` token
must follow the `>`.  `readline(...)` rather than `(<$f>)` because parenthesing
would create perl's `print (...) interpreted as function` gotcha for
`print <$f> // ""`.

**Repro + failing rows:** Bugs 13 and 14 in `docs/ppi-bug-report.t`.  Guard:
`Pl/t/readline-ternary-01.t` (the shape occurs in ZERO files of all four
in-repo populations, so those rows are the only guard there can be).

### 14c. THE CASCADE with a GLOB PATTERN — the `>` is swallowed too  (task #563)

§14b is the cascade when the body is a *readline* body, where the `>` still
stands as an operator and only the token after it is mis-lexed.  When the body
is a **glob pattern**, the `/` that starts the match is *inside* the diamond, so
the `>` goes with it — and the match then runs on to the next `/`, which is
normally lines away:

```
my @f = sort <./nope-*-xyz>;
  Word(sort) Operator(<) Operator(.) Regexp::Match(/nope-*-xyz>;)
                                     ^^^^^^^^^^^^^^^^^^^^^^^^^^^ the `>` is in here

my @f = sort <./a-*>; print "y"; print "z";
  Word(sort) Operator(<) Operator(.) Regexp::Match(/a-*>; print "y"; print "z";)
```

and it does not stop at end of line: `sort <./a-*>;` followed by three more
statements is FOUR tokens, the last of them a Regexp holding all three.  perl
reads the diamond as a glob and the rest of the file as itself:

```
$ perl -e 'my @f = sort <./nope-*-xyz>; print "n=", scalar(@f), "\n"'
n=0
```

The trigger is the *first* character of the pattern: `.` and `~` are operators
to PPI, so a term is expected when the `/` arrives.  A pattern whose `/` count
happens to close the match survives (`<./x/*>`, `<./a/b/*>`), and one with no
leading `.` never derails at all (`<op/*.t>`) — which is why this went unnoticed
while §14's rebuild carried the family.

**Impact on PCL: an UNBOUNDED dropped statement (#138 family).**
`Pl::PExpr::_fix_ppi_glob_after_block` cannot reach it, because its rebuild
needs the `<` … `>` run to still be a run, and `_repair_readline_cascade`'s
body test is perlop's readline whitelist.

**Workaround (s449s):** `Pl::Parser2::_repair_glob_pattern_cascade`, which runs
FIRST of the repair block precisely because this damage is the widest.  It
rewrites the diamond into the `glob("PATTERN")` perlop says it is (`<…>` and
`glob` interpolate identically, so only a `"` needs escaping) and reparses.
Its conditions: the `<` is in TERM position, the first `>` is found *inside* a
`PPI::Token::Regexp` (when the `>` survived, the run was not derailed and the
existing rebuild owns it), and the pattern is one contiguous word.

**What it cost to make the term test honest** — two real gaps in PCL's
`_ends_term` oracle, both found by looking for the case the repair would
break, and both shared by the other repairs in this family: `$#a` is a
`PPI::Token::ArrayIndex`, not a Symbol, and a **deref block's** `}` is a
`PPI::Structure::Block`, not a Subscript (that second one was already known —
§12's repair works around it with a whitelist).  Without them
`$#a<3&&$s=~/a>b/` and `${$x}<3&&$s=~/a>b/`, both valid Perl, transpiled to
`$#aglob("3&&$s=~/a")b/`.

**Repro + failing rows:** Bugs 15 and 16 in `docs/ppi-bug-report.t`.  Guard:
`Pl/t/readline-ternary-01.t` (like §14b, ZERO sites in every population —
emission-ab over 921 files was SAME 921 — so the rows are the only guard).

### 14d. The list-operator half, FIXED on PCL's PPI branch -- and the `-DIGIT` cascade  (task #4100, s527g)

**FIXED on PCL's PPI branch** (s527g: group AH, commit `5c74a167` on branch
`pcl`, vendored as vendor/PPI): where perl expects a term -- after an operator,
and after a BUILTIN that takes an operand (`print <FH>`, `sort <*.pl>`,
`return <$fh>`, `$s .= <STDIN>`, `$ok ? <$f> // "" : ""`) -- a closed `<...>`
is ONE `QuoteLike::Readline` (toke.c `yyl_leftpointy`: `PL_expect` is not
`XOPERATOR`).  The term test is the one PPI already used for a term-initial
`~~` (§21), moved to `PPI::Tokenizer::_term_expected` and shared.  It un-TODOs
the five §14 / §14b / §14c rows of the report.  After a USER's word (`foo
<FH>`) the tokenizer cannot know whether the sub is declared (perl: a declared
sub is a list operator, an undeclared bareword a term), so that half stays
PCL's: `_fix_ppi_glob_after_block` and `_repair_readline_cascade` remain, and
`Pl/t/misc-fixes-02.t`'s canary now asserts the user-sub spelling.

The shape that found it (#4100, a Fable merge probe): a glob whose path holds
`-DIGIT` after `sort`:

```
my @b = sort </tmp/x-1/y/*.pl>; print scalar(@b), "\n";
  Word(sort) Operator(<) Regexp::Match(/tmp) … Word(x) Number(-1) Operator(/)
  Regexp::Transliterate(y/*.pl>; print scalar(@b),"\n";\nmy @c = sort </tmp)
```

The `-1` became a Number, the `/` after it a division and the `y/` a
transliteration that swallowed the rest of the line and the next one, which
PCL's token-level rebuild cannot undo: PCL died at load with a Lisp backtrace
(`invalid number of arguments: 5`).  perl prints 1.  **Repro + row:** the
last §14 row of `docs/ppi-bug-report.t`; guard `Pl/t/ppi-token-rows-01.t`.

---

## 15. `)` followed by `-1` — the operator is swallowed into a negative NUMBER  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527a: group A, commit `a737c524` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-A.md`).

**Perl:** `(1+2)-1` is subtraction; a `-` where a term has just ended cannot
start a literal.

**PPI:**

```
my $x = (1+2)-1;   … Structure()) Number(-1) Structure(;)     <- WRONG
my $x = (1+2) - 1; … Structure()) Operator(-) Number(1)        <- right (space)
```

so the subtraction disappears and the consumer sees two adjacent terms.  Same
operator-vs-term family as §11/§12/§14: after `)` a term has ENDED, so `-` is
an operator.

**Repro + failing row:** Bug 12 in `docs/ppi-bug-report.t`.

**Impact on PCL: none today** — `Pl::PExpr::_fix_ppi_negative_number_bug`
splits such a Number back into `Operator(-)` + the positive number when the
previous token ends a term.  Logged s404 (the workaround predates the log).

---

## 16. perl 5.40's `^^` (logical XOR) is tokenized as two `^` operators  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527a: group C, commit `21394cc3` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-C.md`).

**Perl 5.40:** `$a ^^ $b` is the low-precedence-style logical XOR operator.

**PPI:** `Operator(^) Operator(^)` — two bitwise XORs, which is a different
expression entirely (and, applied to two operands, a parse the consumer cannot
tell from `$a ^ (^$b)`).

**Repro + failing row:** Bug 13 in `docs/ppi-bug-report.t`.

**Impact on PCL: none today** — `Pl::PExpr::_fix_ppi_logical_xor_bug` merges the
adjacent pair back into one `^^` token.  Logged s404 (the workaround predates
the log).

---

## 17. A SUBSCRIPT after a deref or a KV slice is structured as something else  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527c: group V, commit `75fc24e8` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-V.md`).  PCL's _retag_braced_deref_subscript and the Block/Constructor arms of the four KV-slice predicates are deleted.

**Perl:** `${$r}[0]` is element 0 of `@$r`, and `%h{...}` (5.20+) is a key/value
hash slice — in both, the bracketed part SUBSCRIPTS what precedes it.

**PPI:** it builds a different structure class for each:

```
my $v = ${$r}[0];        Structure::Block({$r})  Structure::Constructor([0])   <- WRONG
my %kv = %h{qw(a b)};    Symbol(%h)              Structure::Block({qw(a b)})   <- WRONG
my @s  = @h{qw(a b)};    Symbol(@h)              Structure::Subscript({…})     <- right
```

`Constructor` means "an anonymous arrayref literal" and `Block` means "a code
block" — so a consumer that trusts the structure class reads `${$r}[0]` as a
deref followed by a fresh `[0]` arrayref, and the KV slice as a hash followed by
a block.

**Repro + failing row:** Bug 14 in `docs/ppi-bug-report.t`.

**Impact on PCL: none today** — `Pl::PExpr` re-blesses both shapes at the sites
noted around `_parse_subscript_ix` (the braced-deref case) and the `%h{…}` /
`%a[…]` KV-slice cases.  Logged s404 (the workarounds predate the log).

---

## 18. `finally { … }` is not part of the `try` statement — and eats the next one  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527c: group T, commit `4e021b91` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-T.md`).  PCL's _repair_try_finally and the _lower_block finally join are deleted.

**Perl:** `try BLOCK catch (VAR) BLOCK finally BLOCK` (5.34's `use feature
'try'`, finally since 5.36) is ONE statement, and it self-terminates: no `;` is
needed after the closing brace, exactly like `if`/`while`.

**PPI:** with `use feature 'try'` in scope PPI knows the construct half way.  It
builds a `PPI::Statement::Compound` for `try {…} catch (VAR) {…}` and then stops
— `finally {…}` is left out, and because the orphan statement it starts is not
terminated, that statement SWALLOWS everything up to the next `;`:

```perl
use feature 'try';
try { foo(); } catch ($e) { bar($e); } finally { baz(); }
is($x, 1, 'desc');
```

```
PPI::Statement::Include     use feature 'try';
PPI::Statement::Compound    try { foo(); } catch ($e) { bar($e); }
PPI::Statement              finally { baz(); } is($x, 1, 'desc');   <- WRONG, two statements
```

Expected: one `PPI::Statement::Compound` holding try/catch/finally, then
`is($x, 1, 'desc');` as its own statement.

Two neighbouring facts, both measured on 1.291:

* **Without the pragma** the whole construct is one plain `PPI::Statement` that
  swallows the rest — but perl does not compile that file either, so PCL leaves
  it alone (principle 9: assume valid Perl input).
* **`use experimental 'try'`** — the other way real code enables the feature —
  does NOT switch PPI's `try` support on, so it lexes like the no-pragma case.

**PPI version tested:** 1.291.

**Repro + failing row:** Bug 15 in `docs/ppi-bug-report.t`.

**Impact on PCL: a whole statement disappeared.**  The assertion after a
`finally` block was swallowed into it and never ran — in `t/op/try.t` that is
several rows.  `Pl::Parser2::_repair_try_finally` terminates the orphan where
perl does (a `;` on the finally block's closing brace) and `_lower_block` joins
the `finally {…};` that is left back onto its `try` — the same route the
unlabeled `continue` block already takes.  Canary:
`Pl/t/misc-fixes-02.t`; end-to-end guard: `Pl/t/try-catch-01.t`.

## 19. A call to a sub named `x` after a list operator is lexed as the repetition operator  [CONFIRMED 1.291]

**Perl:** `x` is both the repetition operator and a legal sub name, and perl
decides by asking whether a complete TERM precedes it.  After a list operator
there is none, so the word is the call:

```perl
sub x { "PKG" }
print x(), "|\n";        # perl prints: PKG|
print x, "|\n";          # perl prints: PKG|   (no parens, same reading)
print STDOUT x(), "|\n"; # perl prints: PKG|   (a handle is not an operand either)
```

**PPI:** any Word before `x` counts as a term, so the operator reading wins:

```
PPI::Token::Word           [print]
PPI::Token::Operator       [x]        <- WRONG, should be Word
PPI::Token::Structure      [(]
PPI::Token::Structure      [)]
PPI::Token::Operator       [,]
PPI::Token::Quote::Double  ["|\n"]
```

Expected: `Word(print) Word(x) Structure(() Structure()) Operator(,) …` — which
is what PPI produces in every position where it expects a term, e.g. after `=`
(`my $r = x();`), after a comma, or after the `+` disambiguator
(`print +x(), …`).

**PPI version tested:** 1.291.

**Repro + failing row:** Bug 16 in `docs/ppi-bug-report.t`.

**Impact on PCL: SILENT WRONG, rc 0 (task #361).**  `print x(), "|\n"` compiled
to `(p-str-x (p-print $_) (progn))` — the print of `$_` repeated zero times.
Nothing was printed and nothing was announced.  `Pl::Parser2::_repair_word_x_call`
inserts perl's own disambiguator (a unary `+`, a documented no-op that PCL
already emits as a plain call) when the Word before `x` is not a DECLARED term —
the same condition `_repair_word_match` uses for `/PATTERN/` (§11), with the
ALL-CAPS shortcut dropped, because an ALL-CAPS word before `x` is a filehandle
rather than a constant.  Guard rows: `Pl/t/bareword-call-01.t`; canary:
`Pl/t/misc-fixes-02.t`.

**FIXED on PCL's PPI branch for the builtin half** (s539c: group AY, commit `a9a16511` -- §66's
rule: after a builtin that takes an operand perl expects a term, so `print x()` is the call;
registry row `fixed_in => 'pcl'`).  `_repair_word_x_call` STAYS for the half the tokenizer
cannot decide -- a bareword handle or a user's word before `x` (`print STDOUT x()`,
`foo x 3`): perl asks whether the word is a declared sub or a constant.  The
`Pl/t/misc-fixes-02.t` canary now asserts that shape.

### 19b. …and the same `x` STARTING a statement  [CONFIRMED 1.291, found s456ag]

**FIXED on PCL's PPI branch** (s536j: group AW, commit `e45f69ab` on branch `pcl` -- §63's rule: after the `}` of a block that ends a statement perl does not expect an operator, so `x` is a word; the statement-start arm of `_repair_word_x_call` is DELETED).  §19's own row (`print x()`, after a list operator) is unchanged and keeps the first arm.

A second position, the same misreading, and here there is no operator reading
available at all: `x` is INFIX, so a statement cannot begin with it.  PPI does
begin one with it whenever the previous token is a sub definition's closing
brace — and a bare `x` right after `sub x {…}` is precisely how such a sub is
called with neither parens nor arguments:

```perl
sub x { print "PKG\n" }   x         # perl prints PKG
my sub x { print "LEX\n" } x        # perl prints LEX  (t/op/lexsub.t writes this)
```

```
# PPI::Document->new(\'my sub x { 1 } x')->tokens
# PPI::Token::Word       my
# PPI::Token::Word       sub
# PPI::Token::Word       x
# PPI::Structure::Block  { 1 }
# PPI::Token::Operator   x     <-- WRONG: expected Word (a call)
```

A `;` after the sub's brace makes PPI lex the next `x` as a Word, which is the
control.

**Impact on PCL:** the statement was DROPPED ("Handle single node of unknown
type") — `t/op/lexsub.t` lines 448 and 836 are the `state sub` and `my sub`
spellings of it, one census drop each.  The same `_repair_word_x_call` handles
it, with a second arm whose discriminator is PPI's own TREE rather than the
previous token: the `x` must be the FIRST significant child of its Statement.
That is what keeps the genuine operator out — in `do { "a" } x 3` and
`map { … } x 3` the `x` sits in the MIDDLE of its statement, and those are
exactly the shapes a "previous token does not end a term" test would have
broken (`_ends_term` answers 0 for a `do`/`map` block's brace, correctly for
its other callers).  Guard rows: `Pl/t/method-name-word-01.t`.

---

## 20. Two of perl's three ways to enable `try` are not recognised, so the construct mis-lexes  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527d: group AG, commit `9e862724` on branch `pcl`, vendored as vendor/PPI -- `use experimental 'try'` (upstream PR #361's change, credited) and the 5.40 bundle; PCL's `_pcl_feature_include_cb` STAYS: it also models a version bundle REPLACING the feature set, `no feature;` and the `:5.NN` bundle names); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-AG.md`).

**Perl:** three spellings enable 5.34's try/catch, and they are equivalent —
`use feature 'try'`, `use experimental 'try'` (which *is* `feature->import` plus
a warnings unimport), and the version bundles `use v5.40` / `use 5.040` (perl's
`:5.39` and `:5.40` bundles contain `try`; `:5.36` does not).

**PPI:** `PPI::Statement::Include::feature_mods` knows only the first.  For the
other two the lexer never switches `try` on, so the construct lexes like the
no-pragma case — ONE unterminated statement that swallows what follows:

```perl
use v5.40;
try { die "boom\n" } catch ($e) { print "caught: $e" }
print "after\n";
```

```
PPI::Statement::Include     use v5.40;
PPI::Statement              try { … } catch ($e) { … } print "after\n";   <- WRONG
```

Expected: a `PPI::Statement::Compound` for the try/catch, then `print "after\n";`
as its own statement — which is exactly what PPI produces for the same file
with `use feature 'try';` on the first line.

Two separate defects behind it, both in `feature_mods`:

* **the version hack.**  Its comment says installing a future `feature.pm` is
  impossible, so it hard-codes `signatures` for `>= 5.035` and stops.  No bundle
  ever enables `try`.
* **the `experimental` branch** answers `{ signatures => … }` and nothing else —
  so `use experimental 'try'` not only fails to enable `try`, it returns
  `signatures => 0` and *disables* signatures.  It also ignores `use` vs `no`,
  so `no experimental 'signatures'` reads as an enable.

**PPI version tested:** 1.291.

**Repro + failing rows:** Bug 17 in `docs/ppi-bug-report.t`.

**Impact on PCL: a whole statement disappeared** — `use v5.40; try {…}` was an
announced DROP at rc 0, and `use experimental 'try'` did not compile at all.
PPI has the hook for it (`custom_feature_include_cb`, consulted BEFORE the
built-in logic), so the fix is a table rather than a source rewrite:
`Pl::Parser::_pcl_feature_include_cb` answers all three spellings and the `no`
forms, with the bundle thresholds taken from perl's own `%feature::feature_bundle`.
Guard: `Pl/t/feature-pragma-01.t` (which also re-derives the thresholds from the
running perl, so a perl that changes them fails a row).

---

## 21. A term-initial `~~` is lexed as the smart-match operator  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527a: group E, commits `5caa125f` + `e309445b` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-E.md`).

**Perl:** `~~` is the smart match only where an OPERATOR may stand.  Where a
TERM is expected it is two complements, `~(~$x)` — the classic "numify /
truncate to integer" idiom, which perl-tests/bop.t and t/op/bop.t both assert:

```perl
my $y = 3;
print ~~$y, "\n";     # perl prints: 3
is(~~$y, 3);          # bop.t:196
is(~~$y, "c");        # bop.t:285, on a string
```

**PPI:** one `~~` token, always the operator:

```
PPI::Token::Word           [is]
PPI::Token::Structure      [(]
PPI::Token::Operator       [~~]      <- WRONG: two Operator [~] are meant here
PPI::Token::Symbol         [$y]
PPI::Token::Operator       [,]
PPI::Token::Number         [3]
PPI::Token::Structure      [)]
PPI::Token::Structure      [;]
```

Expected: `… Structure(() Operator(~) Operator(~) Symbol($y) …`, which is what
PPI produces for `~ ~$y` (with a space) and for every other prefix operator in
that position.  The decision is the same one PPI already makes correctly for
`x` (§19) and `/` (§11): does a complete TERM precede the token?

**PPI version tested:** 1.291.

**Repro + failing row:** Bug 20 in `docs/ppi-bug-report.t`.

**Impact on PCL (task #370): the statement was DROPPED WHOLE.**  The main loop
saw a binary operator with no left operand ("Fell through. Missing case"), so
two rows of bop.t vanished in each population — silently, until the drop
announcement (#339) started naming them.  `Pl::Parser2::_repair_term_initial_complement`
splits a `~~` whose previous significant token does not satisfy `_ends_term`
into two `~` tokens, and reparses; an INFIX `~~` is left alone, and PCL then
refuses it perl-shaped (smart match was removed in perl 5.42 — task #371,
`docs/not-supported.md`).  Guard rows + canary: `Pl/t/misc-fixes-02.t`.


## 22. A filetest after a SCALAR filehandle is split into `-` + WORD  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527b: group N, commit `5b822dea` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md; `Tokenizer::_minus_starts_term`: a - in the print-filehandle slot with no whitespace or = after it, or after the } of a statement block, starts a term); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-N.md`); PCL's `Pl::PExpr::_fuse_print_filehandle_filetest` DELETED (corpus-diff identical).

**Perl:** in `print FILEHANDLE LIST` the handle may be a bareword, a scalar or
a block, and a leading `-X` in the LIST is one filetest operator in all three.
`perl -MO=Deparse` agrees, and it distinguishes the spaced form:

```perl
print $fh -e $f;      # deparse: print $fh -e $f       (one filetest)
print $fh - e $f;     # deparse: print $fh -(e($f))    (minus, then a call)
```

Adjacency is the discriminator, and perl honours it.

**PPI:** the BAREWORD handle lexes correctly and the SCALAR/BLOCK handle does
not — the same `-e`, two answers:

```
# PPI::Document->new(\'print STDERR -e $f;')->tokens   -- CORRECT
# PPI::Token::Word          print
# PPI::Token::Word          STDERR
# PPI::Token::Operator      -e         <-- one filetest operator
# PPI::Token::Symbol        $f

# PPI::Document->new(\'print $fh -e $f;')->tokens      -- WRONG
# PPI::Token::Word          print
# PPI::Token::Symbol        $fh
# PPI::Token::Operator      -          <-- expected Operator '-e'
# PPI::Token::Word          e          <--
# PPI::Token::Symbol        $f
```

`print {$x} -e $f;` splits the same way.  The rule PPI appears to apply is
"after a scalar variable a `-` must be binary minus", which is wrong here
because the scalar is a FILEHANDLE, not a term — and, notably, `-e` cannot be
a binary operator anywhere: `$n -e $b` is a perl SYNTAX ERROR (`syntax error
near "$n -e "`), so there is no competing reading to protect.  PPI already
makes exactly this term-or-not decision correctly for `x`, for `/PATTERN/`
and for `~~` after a bareword handle.

**Impact on PCL (task #372): silent-wrong, then a crash.**  PCL lowered
`print $fh -e $f` to `(p-print (p-- $fh (pl-e $f)))` — a subtraction of a call
to a sub named `e`, printed to STDOUT instead of to `$fh` — which dies at load
with "The function main::pl-e is undefined" when no such sub exists.
`Pl::PExpr::_fuse_print_filehandle_filetest` fuses the two tokens back into
the `-X` Operator when they are ADJACENT (`next_sibling`, not
`snext_sibling`), the head word is `print`/`printf`/`say`, the next element is
a scalar or block filehandle, and the letter is in PExpr's `prefix` table — so
the spaced form keeps its correct reading.  Guard rows:
`Pl/t/filetest-stack-01.t`.

---

## 23. A `$` scalar with a NON-ASCII name is split into Cast + Word — but `@`/`%`/`*`/`&` are not  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527a: group G, commit `c6b17b5e` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-G.md`).

Perl has allowed unicode identifiers since 5.8 (`use utf8`), and PPI reads them
correctly for every sigil except `$`:

```perl
perl -MPPI -CS -e 'use utf8; for my $c (q{$Ｘ}, q{%Ｘ}, q{@Ｘ}, q{*Ｘ}, q{&Ｘ}) {
  my $d = PPI::Document->new(\$c);
  print "$c => ", join(" ", map { ref($_) . "[" . $_->content . "]" } $d->tokens), "\n" }'

$Ｘ => PPI::Token::Cast[$] PPI::Token::Word[Ｘ]        <-- WRONG
%Ｘ => PPI::Token::Symbol[%Ｘ]
@Ｘ => PPI::Token::Symbol[@Ｘ]
*Ｘ => PPI::Token::Symbol[*Ｘ]
&Ｘ => PPI::Token::Symbol[&Ｘ]
```

perl reads all five as variables (`$Ｘ = 1; print $Ｘ` prints 1).

**The line.**  `PPI/Token/Unknown.pm`, the `$` branch of
`__TOKENIZER__on_char`:

```perl
} elsif ( $c eq '$' ) {
        ...
        if ( $char =~ /[a-z_]/i ) {            # <-- ASCII-only
                # Symbol
                $t->{class} = $t->{token}->set_class( 'Symbol' );
```

Every sibling branch in the same function (`*`, `%`, `&`, `@`) tests
`/[\w:]/`, which matches a unicode word character, and
`PPI::Token::Symbol::__TOKENIZER__on_char` then consumes the rest of the name
with `m/\G([\w:\']+)/gc` — also unicode-clean.  So the name only has to survive
the first character test; `$` is the one sigil that does not use it.  (This is
also why `$$Ｘ` works: the inner symbol is created by the `^\$\$\w` branch of
`PPI::Token::Magic`, not by this test.)

The proposed fix is to make the `$` branch match its siblings — `/[\w:]/`, with
the existing "not after a Number" guard the others carry.

**Second-order damage: the LEXER has already chosen.**  Merging the two tokens
back into one Symbol is not enough, because by then the structure that follows
was built against the bareword:

```
$Ｘ{a}   ⇒  Symbol($Ｘ)  PPI::Structure::Block        { a }        <-- expected Subscript
$Ｖ[0]   ⇒  Symbol($Ｖ)  PPI::Structure::Constructor  [ 0 ]        <-- expected Subscript
$Ｘ->{a} ⇒  Symbol($Ｘ)  Operator(->)  PPI::Structure::Subscript   <-- correct
```

so the enclosing statement is not a subscripted variable at all.

**Impact on PCL (task #410): 21 dropped statements** across `t/uni/gv.t`,
`t/uni/stash.t`, `t/uni/caller.t`, `t/uni/method.t`, `t/uni/readline.t`,
`t/mro/basic_utf8.t` and `t/mro/package_aliases_utf8.t` — every one of them a
`$NONASCII{…}` hash/stash element or a `$NONASCII[…]` array element.
`Pl::Parser::_merge_unicode_symbols` (which already merged the tokens) now also
re-classes the postfix chain that follows a repaired symbol: the `{…}`/`[…]`
containers become `PPI::Structure::Subscript` and their inner `PPI::Statement`
an `Expression`, which is what the lexer would have chosen had the symbol been
whole.  Text and tokens are untouched; an explicit `->` is stepped over because
PPI already got that one right.  Guard row: `Pl/t/utf8-source-01.t`.

**Addendum (s421): the LEXER fails the WHOLE document on a non-ASCII foreach
loop variable.**  `for my $Ｉ (1,2) { 1 }`, `foreach my $Ｉ (…)`, `for $Ｉ (…)`,
`for my $Ｉ(…)` and `for my $Ｉ (@a)` all return undef from
`PPI::Document->new` with `errstr` "Lexer failed: Illegal state in 'foreach'
compound statement" (1.291), while `for (my $Ｉ=0; $Ｉ<2; $Ｉ++)`, `while (my $Ｉ =
shift)` and `my $Ｉ = 1;` lex fine — the foreach-slot state machine expects a
Symbol where the `$` split has put a Cast.  PCL cannot repair this at the
token level (there are no tokens); it dies "PPI failed to tokenize".  Corpus
cost: 0 files (only t/lib/warnings/pad, a data file).  Task #422 item 3;
row in `docs/ppi-bug-report.t`.

---

## 24. A PUNCTUATION-named array `@?` is split into Cast + Operator  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527a: group D, commit `6876d6eb` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-D.md`).  The one punctuation hash the group left as two tokens, `%^`, is §74 (s543f, group BH).

perl lets any punctuation character name a global, and real code uses it —
`t/re/subst.t:346` is `ok( ! @?, 'parsing of split subst with comment' );`.
PPI has `PPI::Token::Magic` entries for the arrays perl documents (`@-`, `@+`,
`@*`, `@_`, `@ARGV`, …) and its `Symbol` name regex is word-bounded, so every
other punctuation name falls through to the `@` CAST branch and the character
after it is tokenized on its own:

```perl
perl -MPPI -e 'for my $c (q{@?}, q{@!}, q{@.}, q{@-}, q{@+}) {
  my $d = PPI::Document->new(\"my $n = scalar($c);");
  print "$c => ", join(" ", map { ref($_) =~ s/^PPI::Token:://r . "[" . $_->content . "]" }
                            grep { $_->significant } $d->tokens), "\n" }'

@? => ... Cast[@] Operator[?] ...      <-- WRONG
@! => ... Cast[@] Operator[!] ...      <-- WRONG
@. => ... Cast[@] Operator[.] ...      <-- WRONG
@- => ... Magic[@-] ...                (correct — it is in %MAGIC)
@+ => ... Magic[@+] ...                (correct — it is in %MAGIC)
```

perl accepts all of them: `@? = (1,2); print scalar(@?)` prints 2, and so does
every punctuation character except `@+`/`@-` (read-only) and `@{` (a syntax
error).  Probed on perl 5.40.3.

**Why it is a bug and not a missing feature.**  A `@` Cast is only ever
followed by `$`, `{` or an identifier in valid perl, so `Cast + Operator` is
not a parse of anything — the token stream describes no legal program.  The
same holds for the `%` sigil, where PPI does not even produce a Cast: `%?`
comes out as `Operator[%] Operator[?]`, i.e. a modulus.

The proposed fix is the one `%MAGIC` already implies: after the sigil, accept
a single punctuation character as the whole name (which is exactly perl's own
rule in `toke.c`'s `scan_ident`), rather than enumerating the documented
names.

**Impact on PCL (task #415): one dropped statement** (`t/re/subst.t:346`) plus
a LATENT CRASH the same family caused without any PPI bug at all — `$?[1]` is
element 1 of `@?`, and PCL lowers it to `(p-aref @? 1)` through the machinery
that also serves `$#[0]`/`@#`, but only `@#` was ever forward-declared, so a
file containing `$?[…]` died at load with an unbound variable.
`Pl::Parser::_merge_punct_array_symbols` merges the two tokens back into one
`PPI::Token::Symbol`, and Parser2's punctuation forward-declaration bucket now
covers the whole family instead of `@#` alone.  Guard rows:
`Pl/t/punct-array-glob-01.t`.

### 24b. The `%` twin, and why it needed a POSITION rule  (tasks #550 + #449, s449s)

The array repair above was first limited to the punctuation characters that are
CL symbol CONSTITUENTS (`? ! . / ~ ^ & % = < >`); the rest (`@,`, `@|`, `@@`,
`@\`) were left dropping as task #449 because a bare `@,` is not a CL symbol at
all — `,` ends a token, `|` opens a quoted one — so the emitted file failed to
READ.  That is now `Pl::CLForm::needs_pipes`' second arm: a name carrying a
CL-unsafe character is pipe-quoted, exactly as a non-ASCII one is (#418).  It
cannot collide with the "ASCII stays bare" half, because no perl identifier,
package name or bareword can contain those characters — the only names it
reaches are punctuation variables, which carry no letters.

**The HASH twin is a different repair, and PPI's own output says why:**

```
my @k = keys %?;    Word(keys) Operator(%) Operator(?)     <- no Cast at all
%? = (a => 1);      Operator(%) Operator(?) Operator(=) …
@? = (1, 2);        Cast(@)     Operator(?) …
```

An `@` Cast can only ever be a sigil, so the array repair decides on ADJACENCY
alone.  `%` is also the MODULO operator, and PPI hands the sigil over as a bare
`Operator` when it reads it that way, so the hash repair needs perl's rule for
which one it is — and perl's rule is POSITION, `%` opening a hash where a TERM
is expected.  It is not the obvious answer (probed 5.40.3):

```
$ perl -e 'sub f { 7 } print f % 3, "\n"'
7$                       # `%3, "\n"` is the HASH %3, passed to f
$ perl -e 'sub f { 7 } print f() % 3, "\n"'
1                        # after `)` a term has ended: modulo
```

**Workaround (s449s):** `Pl::Parser2::_repair_punct_hash_name` (plus its Cast
sibling for `%%` / `%*`), keyed on `_ends_term` and the declared-term test for
a Word — the same pair §14c's repair uses for the term-position `<`.  The
CHARACTER SET is the array repair's (`Pl::Parser::punct_container_chars`): one
set, two arms, this file's half supplying the position.  The rewrite is
TEXTUAL, into perl's own BLOCK spelling of a name — `%?` → `%{?}` — for two
reasons: a repair in Parser2's chain is undone by the next repair's
`_reparse_doc` unless it changes the TEXT (measured), and perlref's `%{ NAME }`
is the VARIABLE, so the block form is legal under `use strict 'refs'` where the
symbolic `%{'?'}` would die.

What still drops is decided by PPI, not by CL, and each was measured one
character at a time: `" ' \` #` (the token PPI built SWALLOWED the rest of the
line), `$` (the deref spelling; PPI hands `$;` over as Magic), `( ) [ ] ;` (a
`Token::Structure` the lexer has already built a Structure around), `%/` (PPI
derails it into a Regexp) and `%@` / `%\` (PCL drops the `%{@}` target).  `@:`
and `%:` are a different bug — PPI makes those a Symbol, so they REACH emission
and fail there.  All of it is task #653.

---

## 25. `-name` after a token that ENDS A TERM is lexed as one negative-bareword Word  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527a: group A, commit `a737c524` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-A.md`).

The third sibling of §12 (`)*name` read as a glob) and §15 (`)-1`), and the one
that was still unrepaired when the s435 announce→DIE flip made it fatal.

**Perl:** after a `)` a term has ENDED, so `-` is binary minus.  The
negative-bareword string form (`-foo` ⇒ `"-foo"`) can only start where a TERM
can.  `perl -MO=Deparse` on the reproducer gives
`length('abc') - length('a')`.

```perl
my $z = length("abc")-length("a");   # perl: 2
```

**PPI:** the `-` is glued to the following identifier and the pair becomes one
`PPI::Token::Word`:

```
# PPI::Document->new(\'my $z = length("abc")-length("a");')->tokens  -- WRONG
# PPI::Token::Word          length
# PPI::Token::Structure     (
# PPI::Token::Quote::Double "abc"
# PPI::Token::Structure     )
# PPI::Token::Word          -length     <-- expected Operator('-') Word('length')
# PPI::Token::Structure     (
# PPI::Token::Quote::Double "a"
# PPI::Token::Structure     )
```

A SPACE fixes it (`) - length(`), and a NUMBER on the right is already handled
(`)-1` is §15).  PPI makes the same operator-vs-term decision correctly for
`x` after a list operator and for `/PATTERN/` after a bareword, so the machinery
exists — this position is simply not asking it.

**Impact on PCL (task #457): silent-wrong, then an unloadable module.**  PExpr
has no case for `Word(-length) List`, so the WHOLE STATEMENT was dropped (#138
family).  Measured over five populations: **zero** sites in `lib/` (22 files),
`cpan-tests/modules` (402), `perl-tests` (111) and perl's own `t/` (604), and
**two** in one board dist — `Text-Balanced-2.07-0/lib/Text/Balanced.pm` lines
118 and 397:

```perl
$escs .= substr($escs,-1) x (length($dels)-length($escs));   # line 118
$closetagpos = pos($$textref)-length($1);                    # line 397
```

Line 118 is inside `gen_delimited_pat`, which the module's own top level CALLS
at line 308 — so once a dropped statement started DYING when reached (s435),
`use Text::Balanced` died and the dist went from **958 passing rows to zero**.
Before the flip the same bug was silent: `$escs` kept its initial `'\\'` and
the generated pattern was quietly wrong.

`Pl::Parser2::_repair_minus_word` splits the token back into `-` + WORD on the
raw stream when the previous significant token `_ends_term`, and reparses —
the same predicate and the same shape as `_repair_glob_multiply`.  The
condition is a NEGATIVE, which is what makes it safe: `(-f => 4)`,
`foo(-bar)`, `$h{-key}` and `1, -bar` all follow `(`, `{` or `,`, none of which
ends a term (all probed against perl).  Guard rows: `Pl/t/minus-word-01.t`.

---

## 26. A glob whose NAME is punctuation or a digit run is split into two operators  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527b: group P, commits `6100d8b3` + `5ef65f34` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md; `Token/Unknown.pm`'s `*` arm takes a digit run, a caret letter or a magic-scalar punctuation character into one Symbol where a term is expected); PCL's `Pl::Parser2::_repair_punct_glob_name` + `_glob_name_position` DELETED, the leaf lowers the Symbol through `Pl::Environment::punct_glob_name` (corpus-diff: two comment lines echoing the source, and perl-tests/magic.t:254 `*@{HASH}` now takes the HASH slot of `*@` -- still the blessed #1459 failure); upstream PR: pending (`PR-P.md`).

**Perl:** a glob is named by whatever names a variable, and punctuation and
digits name variables (`$-`, `$!`, `$1`), so `*-`, `*!` and `*1` are globs.
Real perl test code writes them:

```
*X = *-;            t/re/reg_namedcapture.t:18   makes %X the named-capture hash
*Y = *!;            t/re/reg_namedcapture.t:25   makes %Y the errno hash
local *a = *1;      t/re/subst.t:951             makes $a the first capture
local *1 = sub {…}; t/op/method.t:38             installs main::1
```

**PPI:** `PPI::Token::Symbol`'s name is word-bounded, so only `*word` is a
Symbol.  The rest come out as two ordinary tokens:

```
our %X; *X = *-;      Symbol(*X) Operator(=) Operator(*) Operator(-)
local *a = *1;        Word(local) Symbol(*a) Operator(=) Operator(*) Number(1)
*^R = *g;             Operator(*) Operator(^) Word(R) Operator(=) Symbol(*g)
```

This is the same class as §24 (`@?` → Cast + Operator), one sigil over — but
NOT the same repair, because `*` is also multiplication and a glob pattern's
metacharacter, so a `Cast` never appears and adjacency cannot decide it.

**Impact on PCL: the statement was DROPPED** (#138 family), with the compiler's
own message `Got op '-', not postfix.  But there is nothing after it??` for the
punctuation forms and `Bug. Fell through. Missing case: []` for the digits.

**Workaround (s446k, task #463):** `Pl::Parser2::_repair_punct_glob_name`
rewrites the name into the symbolic spelling the compiler already lowers —
`*-` → `*{'-'}` — and reparses.  The two are the same glob in perl even inside
a package (probed: both reach the forced-`main` punctuation globals).  Its
condition is a WHITELIST of the positions where a `*` can OPEN a glob name
(statement/list start, after `=`, `,` or `return`), not `_ends_term`'s
negative, because a false positive turns working multiplication into a glob:
measured over all four populations, 1329 files hold 23 term-position `*` sites
and only 8 are globs — the rest are glob PATTERNS inside a `<…>` run PPI
derailed (§14), regex bodies in a file PPI mis-lexed whole, and `@{$h} * (…)`,
where `_ends_term` itself wrongly says the term has not ended because a deref
block's `}` is not a subscript's.

**The two remaining spellings, covered s448o (task #562)** — same PPI bug, two
more token shapes, repaired in the same walk:

```
*^R = *g;             Operator(*) Operator(^) Word(R) Operator(=) Symbol(*g)
tie my $v=>'m', *];   … Operator(,) Operator(*) Structure(])
```

* **`*^R` is three tokens, and the name is NOT `^`.**  perl's caret convention
  means the glob named chr(18) — the one `$^R` reads — so `*{'^'}R` would have
  been a silent wrong.  The repair emits the CONTROL CHARACTER, `*{'<chr18>'}`,
  which is what perl means by it (probed: `*^R = *g` aliases `$^R` to `$g`;
  `${"\cR"}` IS `$^R` while `${"^R"}` is a different variable; `"" . *^R` is
  `*main::` followed by chr(18)).  Only a Word of ONE upper-case letter is
  taken: PPI hands the whole following word over as one token, so `*^Rfoo` is
  `Word("Rfoo")` — `*^R` followed by `foo`, not a glob name — and a longer Word
  keeps dropping loudly.
* **`*]` needs a Structure-aware arm, and PPI itself supplies the
  discriminator.**  A bracket that closes a real subscript, list or constructor
  is the `finish` of a `PPI::Structure`; an orphan is parked in a
  `PPI::Statement::UnmatchedBrace`.  Measured over subscripts, slices, anon
  constructors, list slices and `($x)[0]`, that test separates them exactly.  A
  `(*)` PROTOTYPE never reaches the arm at all — PPI lexes it as one
  `Token::Prototype`.  Only CLOSERS (`]`, `)`, `}`) are in the set: `*{` is the
  deref-block spelling and must never be claimed, an opener is never orphaned
  so the test could not protect it, and deleting a `;` would take the statement
  terminator with it.

### 26b. A SIGIL-named glob is two CASTS, not two operators  (task #564, s449s)

The third token shape, and the one the two arms above could not reach, because
neither token is an Operator:

```
local *@;             Word(local) Cast(*) Cast(@)          perl-tests/local.t:828
*@ = *x;              Cast(*) Cast(@) Operator(=) Symbol(*x)
my $z = *@;           … Operator(=) Cast(*) Cast(@)
```

`$@`, `$$`, `$%` and `$&` are variables, so `*@`, `*$`, `*%` and `*&` are the
globs that hold them — but `@`/`$`/`%`/`&` are also sigils, so PPI classifies
each as a `Token::Cast` rather than an Operator, and the `*` in front of one
becomes a Cast too.

**Impact on PCL: the statement was LOST, silently** — `local *@;` fell through
every branch of `_process_local_declaration` to a bare `return`.

**Workaround (s449s):** the same walk, one more arm.  Its extra condition is
the token AFTER the second Cast: a real deref cast applies to *something* (a
Symbol, a `{` block, another Cast), while a glob name is followed by whatever
ends or continues the statement — so `@$r`, `%$h`, `@{$r}` and `&$cr` cannot be
claimed.  The lowering the repaired `*{'@'}` reaches is `p-local-glob-dynamic`
(task #564), which is why the `local` position could only be whitelisted once
that existed.

**Repro + failing rows:** Bugs 15 and 16 in `docs/ppi-bug-report.t`.  Guard:
`Pl/t/punct-glob-name-01.t`.

---

## 27. `->symbol` answers `%x` for the `$x` in `*$x{SLOT}` — the `*` cast is missing from its "cast trumps braces" set  [CONFIRMED 1.291]

**Scope note:** this is not a mis-TOKENIZATION — PPI's token stream for
`*$x{SCALAR}` is right (`Cast(*) Symbol($x) Structure::Subscript({SCALAR})`).
It is PPI's own documented ANALYSIS method giving a wrong answer for valid
Perl, and the fix upstream is one token, so it is worth reporting here rather
than filing as a PCL-only task.

**Perl:** `*$x{SCALAR}` is the glob-slot syntax — `*{$x}{SCALAR}` — whose
operand is the **scalar** `$x`.  The braces are the slot name, not a hash
subscript.  Real code writes it:

```
*$_{HASH}         lib/5.40.3/Carp.pm:34, 122, 124   (five sites in one core module)
${*$_{SCALAR}}    lib/5.40.3/Carp.pm:127
*$fh{IO}          t/op/filetest.t:313, t/op/stat.t:485
*$handleref{NAME} t/op/gv.t:1100
${*$a{SCALAR}}    t/uni/parser.t:75, 76
```

`*$x[0]{…}` is not valid Perl at all (`syntax error … near "$a["`), so braces
after a `*` cast are never an element access.

**PPI:** `PPI::Token::Symbol::symbol` documents itself as returning "the ACTUAL
symbol this token refers to" and resolves `$foo{…}` to `%foo` — correctly
skipping that resolution when a cast trumps the braces.  Its cast set omits
`*`:

```perl
my %cast_which_trumps_braces = map { $_ => 1 } qw{ $ @ % };   # PPI/Token/Symbol.pm
```

Measured on 1.291 (`$doc->find('PPI::Token::Symbol')`, `->symbol` per token):

| source           | `->symbol` | perl means |
|------------------|-----------|------------|
| `$x = *$a{SCALAR};` | `%a`  | `$a`  ← **wrong** |
| `$x = *$a{ARRAY};`  | `%a`  | `$a`  ← **wrong** |
| `$x = $$a{k};`      | `$a`  | `$a`  (cast `$` trumps) |
| `$x = @$a{'k','j'};`| `$a`  | `$a`  (cast `@` trumps) |
| `$x = $a{k};`       | `%a`  | `%a`  |
| `$x = ${$a}{k};`    | `$a`  | `$a`  |

**Fix upstream:** add `*` to `%cast_which_trumps_braces`.  (`&` already returns
early, one line above.)

**Impact on PCL: two independent failures, one of them a SILENT WRONG** (task
#663).  `->symbol` is the one question ~40 sites in the compiler ask a Symbol
token — "which variable is this".  (a) The `my $a`/`my $b` exception rename
skips a token whose `->symbol` is a different variable, so `*$a{SCALAR}` kept
reading the never-assigned package global `$a`: the whole top-level form died
`Can't use an undefined value as a symbol reference` and `t/uni/parser.t` lost
35 rows of coverage (18/5 with one aborted form → 28/30, 58 rows).  (b) With a
MAGIC symbol it reached the expression compiler: `*$_{HASH}` emitted
`(p-dynamic-typeglob (p-gethash %_ "HASH"))` — a typeglob of the hash element
`$_{HASH}` of a phantom `%_` — where perl reads the glob's HASH slot.  That one
is live in core `Carp.pm`.

**Workaround (s451w):** `Pl::Parser::_brace_glob_slot_symbol`, one pass in
`_ppi_parse`'s repair group, wraps the Symbol's TEXT in braces so the reparse
yields `*{$x}{SLOT}` — the spelling PCL's machinery already consumes,
emission-identical, and a Symbol PPI can no longer mis-canonicalise because the
subscript is no longer its next sibling.  It keys on `Token::Cast` eq `*`, and
PPI itself separates the dangerous case: in `8 *$Config{sizesize}` (a real line
in `perl-tests/vec.t`) the `*` is an `Operator`, not a `Cast` — verified after a
call, a subscript, a hash element, a string, a number and a paren.

**Repro + failing rows:** Bug 27 in `docs/ppi-bug-report.t`.  Guard:
`Pl/t/glob-slot-operand-01.t`.


**FIXED on PCL's PPI branch** (s527b: group L, commit `dc242138` on branch `pcl` -- `*` joins `%cast_which_trumps_braces`); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-L.md`).  PCL's `_brace_glob_slot_symbol` STAYS: deleting it changed core Carp.pm's `*$_{HASH}` to an element access of `%_` (emission-ab, s527b) -- the expression lowering needs the braced spelling, not only ->symbol.

---

## 28. `$x.2` — a `.` followed by a digit after a term is lexed as a Number::Float, so the concatenation OPERATOR disappears  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527a: group F, commits `a39e723d` + `8955ba30` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-F.md`).

The fourth sibling of §12 (`)*name`), §15 (`)-1`) and §25 (`)-name`): the same
operator-vs-term decision, in the one position PPI still gets wrong.

**Perl:** `perlop` and `toke.c` agree — a number may START at `.` only where a
TERM is expected.  After a complete term `.` is the concatenation operator, so
`$_.2` is `$_ . 2`.  `perl -MO=Deparse -e 'my $x = $_.2'` prints
`my $x = $_ . 2;`.

```perl
local $_ = "a";  my $x = $_.2;   # perl: x is "a2"
my $y  = "b";    my $z = $y.5;   # perl: z is "b5"
```

**PPI:** there is no `.` operator in the stream at all — the dot is absorbed
into the number:

```
# PPI::Document->new(\'my $x = $_.2;')->tokens  -- WRONG
# PPI::Token::Word          my
# PPI::Token::Symbol        $x
# PPI::Token::Operator      =
# PPI::Token::Magic         $_
# PPI::Token::Number::Float .2        <-- expected Operator('.') Number('2')
# PPI::Token::Structure     ;
```

A space (`$_ . 2`) or a non-digit (`$_."2"`) makes PPI lex it correctly — the
bug needs the digit adjacent to the dot.  Every term-ending token on the left
triggers it: `$x.2`, `$a[1].3`, `$h{k}.4`, `f().6`, `$#a.7`, `"r".8`,
`$r->[0].1`.

**Impact on PCL (task #480):** the term walker sees SYMBOL NUMBER juxtaposed
with no operator between them and DROPS the whole statement ("Bug. Fell
through. Missing case: ['Token::Magic<\$_>','Token::Number::Float<.2>']") — the
#138 family, fatal since the s435 announce→DIE flip.  Found by the s438 cpan-`t`
census population in `Text-CSV-2.04/t/78_fragment.t:101`, the only site in the
six census populations.

`Pl::Parser2::_repair_dot_number` splits the token back into `.` + NUMBER on
the raw stream when the previous significant token `_ends_term`, and reparses —
the same predicate and shape as `_repair_minus_word`.  The condition is the
family's NEGATIVE, which is what makes it safe: `= .5`, `return .5`,
`(a => .5)`, `[.5]`, `f(.5)`, `1, .5` and `-.5` all follow a token that does
not end a term (all probed against perl).  ONE position needs an exception the
shape oracle cannot see — a `print`/`printf`/`say` FILEHANDLE is shaped like a
term but STARTS the argument list, so `print $fh .5` writes the number `0.5`
(probed); `Pl::Parser2::_is_print_filehandle_slot` is that exception.  Guard
rows: `Pl/t/minus-word-01.t`.

---

## 29. A DEREFERENCE as the `foreach` loop variable fails the LEXER: "Illegal state in 'for' compound statement"  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527c: group U, commit `a320f21a` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-U.md`).  A dereference loop variable now costs its STATEMENT (announced, run-time die; #1580), not the file.

Not a mis-tokenization — a hard lexer failure.  `PPI::Document->new` returns
`undef` and `PPI::Document->errstr` says `Lexer failed: Illegal state in 'for'
compound statement`, so the WHOLE FILE is unparseable, not one statement.

**Perl:** `foreach` accepts any lvalue as its loop variable, not just a plain
symbol.  A dereference is the documented way to alias a symbol-ref target for
the duration of the loop:

```perl
our $z = 7;  my $f = "z";  no strict "refs";
my @seen;  for $$f (5,11) { push @seen, $$f }   # perl: @seen = (5,11), $z = 7 after
```

**PPI:** every dereferenced loop variable fails, and the same dereference
outside a `for` head is fine — so it is the `for`-compound lexer, not the
tokenizer:

```
for $$f (1,2) { }          FAIL  Lexer failed: Illegal state in 'for' compound statement
for ${$f} (1,2) { }        FAIL  same
for ${*$f} (5,11,33) { }   FAIL  same
foreach ${*$f} (1,2) { }   FAIL  same
my $x = ${*$f};            OK    <-- the control: the deref alone lexes
for $x (1,2) { }           OK    <-- the control: a plain Symbol lexes
for my $x (1,2) { }        OK
```

`PPI::Lexer::_statement_continues`/the `for` branch accepts a `Token::Symbol`
or a `my`/`our`/`local` declaration in the loop-variable slot and has no arm
for a `Token::Cast` + operand, which is how a dereference arrives.

**Impact on PCL (task #1580):** `t/op/for.t:767` is
`for ${*$f} (5,11,33) {`, and PCL reports `PCL: cannot parse (inline code):
PPI failed to tokenize it` for the whole file — **149 perl rows, the entire
file, produce nothing** (the file is `TRANSPILE` in
`baselines/perl-suite-run.tsv`).  No workaround is shipped yet; the shape of
one is the family's usual repair — rewrite the for-head into a spelling PPI
lexes, restore the dereference when lowering.

### 29a. …and a DECLARED REF as the loop variable falls OUT of the compound (task #1649)

The same `for`-compound lexer, one step milder: `for my \$x (LIST) {…}` (the
`declared_refs` feature, perl 5.26+) does not fail the lexer — it builds a
`Statement::Compound` holding *only the two Words* and leaves the loop
variable, the list and the block in a **sibling `PPI::Statement`**.  So the
document exists and is silently wrong-shaped:

```perl
for my \$x (\$main::y) {
    print "hi\n";
}
```

```
PPI::Document
  PPI::Statement::Compound
    PPI::Token::Word      'for'
    PPI::Token::Word      'my'
  PPI::Statement                       <-- should all be INSIDE the Compound
    PPI::Token::Cast      '\'
    PPI::Token::Symbol    '$x'
    PPI::Structure::List      ( ... )
      PPI::Statement::Expression
        PPI::Token::Cast      '\'
        PPI::Token::Symbol    '$main::y'
    PPI::Structure::Block     { ... }
      PPI::Statement
        PPI::Token::Word      'print'
        PPI::Token::Quote::Double  '"hi\n"'
        PPI::Token::Structure ';'
```

Expected: ONE `Statement::Compound` with the Words, the declared-ref loop
variable, the List and the Block.  perl runs the snippet and prints `in loop
x=5` for `our $z = 5`-style input; the loop aliases `$x` to each element's
referent.

**Impact on PCL (task #1649):** `_lower_compound` finds no
`PPI::Structure::List` among the compound's children and dies `Parser2 TODO:
foreach without list`, which inside `t/op/decl-refs.t`'s `eval $code or die $@`
kills the enclosing top-level loop — **nine of that file's 21 eval'd programs
carry this shape and nothing else**, and 195 of its 402 rows are lost (shared
with #1648).  PPI version tested 1.291; no workaround shipped.

---

## 30. An indented here-doc's INDENTATION is `^(\s*)` of the whole terminator line, so a delimiter that begins with whitespace (or is empty) over-counts  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527b: group M, commit `3ed5f883` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md; `Token/HereDoc.pm` `_indent` = the terminator line minus its newline minus the terminator); PCL's `_repair_indented_heredocs` DELETED (corpus-diff identical); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-M.md`).

**Perl:** `<<~DELIM` strips, from every body line, the whitespace that stands
**before the delimiter TEXT** on the terminator line.  The delimiter may itself
begin with whitespace (`<<~' EOF'`) or be empty (`<<~''`), and perl still
measures only what precedes it:

```perl
print <<~' EOF'          #   terminator line is "   EOF": 2 spaces + " EOF"
  some data              #   so perl strips 2 and prints "some data"
   EOF
```

**PPI:** `PPI::Token::HereDoc::_indent` is

```perl
my ($indent) = $token->{_terminator_line} =~ /^(\s*)/;
```

which for `"   EOF\n"` answers three spaces — the delimiter's own leading space
is counted as indentation — and for the empty delimiter answers `"  \n"`,
with the NEWLINE in it.  `_is_match_indent` then fails (no body line starts
with the over-long indent), PPI marks the here-doc `_damaged` and strips
NOTHING; when the body happens to be indented as far as the over-count it
strips ONE CHARACTER TOO MANY instead.  The public effect, `$hd->heredoc`:

```
source                                   perl prints      PPI's heredoc()
<<~EOF     / body "  x" / term "  EOF"   "x"              "x"              OK
<<~' EOF'  / body "  x" / term "   EOF"  "x"              "  x"            WRONG
<<~' EOF ' / body "  x" / term "   EOF " "x"              "  x"            WRONG
<<~"  EOF" / body "    x"/term "      EOF" "x"            "    x"          WRONG
<<~' EOF'  / body "   x"/ term "   EOF"  " x"             "x"              WRONG (over-strip)
<<~''      / body "  x" / term "  "      "x"              "  x"            WRONG
```

`$doc->serialize` is wrong on the same inputs, in a second way: it rebuilds
each body line as `indentation . line`, so the over-counted indent is added to
an unstripped body and the document GROWS — 9 of the 13 shapes in
`scratch/s473t5b/probes/roundtrip-ppi.pl` do not round-trip through plain PPI
(`print <<~' EOF'\n  some data\n   EOF\n` comes back with five leading spaces).

**Impact on PCL (task #1501 round 3, s473t5b):** `t/op/heredoc.t` builds one
child program per delimiter spelling, so 20 of its rows are exactly this bug
(8 for `' EOF'`/`' EOF '`, 8 for `" EOF"`/`" EOF "`, 4 for the empty delimiter
with a trailing newline).  The body is printed with its indentation intact —
a SILENT WRONG, not a diagnostic.

**PCL's workaround:** `Pl::Parser::_repair_indented_heredocs`, a fourth
in-place token repair beside `_reclassify_bare_vwords` /
`_merge_unicode_symbols` / `_merge_punct_array_symbols` (and so it runs on
fragments too, #435).  It recomputes the indentation as the terminator line
minus the delimiter text — recoverable because PPI keeps its own answer in
`_indentation` and has already removed it from `_terminator_line`, so the two
concatenated are the original line — and then either strips it from the body
(when PPI gave up) or gives the over-count back (when PPI stripped).  After
the repair, all 13 shapes round-trip byte-exact through `serialize`, which is
the check that says the repair is complete.  Guard `Pl/t/heredoc-indent-01.t`.

**Residue, one shape:** when the terminator is the FILE'S LAST LINE with no
newline PPI takes a third path (it runs off the end and pops the terminator
back out of the body), and there its own match test decided whether the body
was stripped.  That test's condition is recoverable — it stripped only if
every body line began with the over-long indent — so the repair separates the
two except when the body is indented at least as far as the over-count, where
the answer stays what it is today.  t/op/heredoc.t has EIGHT rows in the
recoverable half (every `$script_end = ""` twin), which is why the file moves
20 rows and not 12.

---

## 31. `sub _ { … }` — the NAME `_` after `sub` is lexed as `Token::Magic`, so no `Statement::Sub` is built and the FOLLOWING statement is swallowed  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527a: group H, commit `8cefefce` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-H.md`).

**Perl:** `_` is an ordinary subroutine name.  `sub _ { "x" }` defines
`&main::_`, and the bareword `_` keeps its magic meaning (the stat buffer)
only in filetest operand position — `perldoc -f -X` says so explicitly, and
`t/op/filetest.t:160-162` is the test that pins it:

```perl
-f 'TEST';
is(-f _, 1, "_ is bareword after filetest operator");
sub _ { "this is not a file name" }
is(-f _, 1, "_ is bareword after filetest operator");   # STILL the stat buffer
```

**PPI:** the tokenizer classifies `_` as `PPI::Token::Magic` wherever it
appears, including directly after the keyword `sub`.  `PPI::Lexer`'s
`Statement::Sub` rule requires a `Token::Word` there, so it does not fire: the
whole thing becomes one plain `PPI::Statement` that runs on past the block and
**absorbs the next statement**.

```
$ perl -MPPI -e '
  my $d = PPI::Document->new(\q{sub _ { "x" } print 1;});
  for my $e ($d->schildren) { printf "%s: %s\n", ref($e), $e->content }
  for my $t ($d->tokens)    { printf "  %-24s %s\n", ref($t), $t->content }'

PPI::Statement: sub _ { "x" } print 1;          <-- ONE statement, both halves
  PPI::Token::Word         sub
  PPI::Token::Magic        _                    <-- expected Token::Word
  PPI::Token::Structure    {
  PPI::Token::Quote::Double "x"
  PPI::Token::Structure    }
  PPI::Token::Word         print
  PPI::Token::Number       1
  PPI::Token::Structure    ;
```

Expected: `PPI::Statement::Sub` for `sub _ { "x" }` and a separate
`PPI::Statement` for `print 1;`, with the `_` a `PPI::Token::Word`.

The same shape holds for a forward declaration (`sub _;`) and for a qualified
name (`sub main::_ { }` lexes correctly — it is only the bare `_`).

**PPI version tested:** 1.291.

**What it costs PCL:** the statement is a `#138` DROP
(`Bug. Fell through. Missing case: ['Token::Magic<_>', …]`) that takes the
swallowed sibling with it, and in `t/op/filetest.t` the die that follows
(`Undefined subroutine &main::f called`) aborts the top-level form, so the two
`_ is bareword after filetest operator` rows are never produced.  **No
workaround is implemented** — task **#1817** owns it and carries this repro;
the natural shape is a `_ppi_parse` in-place repair that re-classifies a
`Token::Magic` `_` that directly follows the keyword `sub` as a `Token::Word`
and re-lexes, in the family of `_reclassify_bare_vwords` /
`_merge_unicode_symbols` / `_merge_punct_array_symbols` /
`_repair_indented_heredocs`.

---

## 32. `$)` is tokenized as `Symbol:$` + `Structure:)` ANYWHERE once the `signatures` feature is on — and the stray `)` wrecks the enclosing structure  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527b: group R, commit `61817c99` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md; `Tokenizer::_in_signature`: a nameless parameter only inside a signature; `$,` and `$=` had the same bug and are fixed with it); PCL's source repair (`Pl::Parser::_signature_gid_offsets` + `_restore_signature_gid` + `_walk_token_offsets`) DELETED; upstream PR: pending (`PR-R.md`).

**PPI version tested:** 1.291 (`perl -MPPI -e 'print $PPI::VERSION'`).

**Minimal repro** (valid Perl; `$)` is the effective GID):

```perl
use v5.36;
sub f {
    my $ok = 1;
    if ($ok) {
        $ok = grep { $_ == 5 } split /\s+/, $)
    }
    return $ok;
}
say f() ? "yes" : "no";
```

perl prints `no`.  Delete the pragma line and PPI is right; keep it and PPI
is wrong.  `$(`, the twin, is NOT affected.

**The token dump** (line 5, `PPI::Document->new(\$src)` with the feature on):

```
… Word:split | Regexp::Match:/\s+/ | Operator:, | Symbol:$ | Structure:)
expected:                                        … | Magic:$)
```

**And the LEXER has already used it** — this is the part a token-class repair
cannot undo:

```
PPI::Statement::Sub
  PPI::Structure::Block   { ... ???          <- unclosed
    …
    PPI::Structure::Block { ... ???          <- unclosed
      PPI::Statement
        PPI::Token::Symbol '$ok'
        PPI::Token::Operator '='
        PPI::Token::Symbol '$'
PPI::Statement::UnmatchedBrace  ')'
PPI::Statement::UnmatchedBrace  '}'
PPI::Statement::Break …
PPI::Statement::UnmatchedBrace  '}'
```

**Cause.**  `PPI/Token/Unknown.pm`'s `$` branch tests
`_current_token_has_signatures_active`, which is FILE-REGION state ("the
feature is on here"), not "the tokenizer is inside a signature", and turns
`$` + `)` into an unnamed placeholder parameter plus the closing paren.
Inside a real signature that is right (`sub f ($x, $) {…}`); anywhere else
`$)` is the magic variable.

**PCL's workaround** (`Pl::Parser::_signature_gid_offsets` /
`_restore_signature_gid`, called from the one construction site `_ppi_new`, so
`fragment_doc`'s re-parses get it too): a SOURCE pre-pass, because the tree is
already wrong by the time any token pass could run.

Its oracle is **PPI's own tokenizer run WITHOUT the feature tracking** —
`PPI::Tokenizer->new(\$src)->all_tokens` answers `Magic:$)` for the variable
in every position, and every shape that could be a false positive keeps its
`$)` INSIDE another token: a real signature is a single `Prototype:($x, $)`
(named, leading-placeholder and anonymous alike), a dq string one
`Quote::Double`, a comment one `Comment`, a pattern one `Regexp::Match`.  So
"a `Magic` token whose content is `$)`" is exactly the set to repair, with no
signature or paren analysis at all.  The token stream concatenates to the
source, so the running length is each token's byte offset.

The replacement is the SAME LENGTH (`$;`, which PPI lexes whole), so every
later offset, line and column is byte-identical; the token's content is put
back to `$)` after the parse by the same offset walk, leaving a
`PPI::Token::Magic` the rest of the compiler reads normally.

**What it unblocks:** core `File::Copy` (it starts `use 5.035007;`) was
REFUSED WHOLE — `PCL: statement not supported at …/File/Copy.pm line 238: )` —
so `copy`/`move`/`cp` did not exist under PCL at all.  Guard rows in
`Pl/t/sig-param-shadow-01.t`; the upstream rows are in `docs/ppi-bug-report.t`.

---

## 33. A `*` right after a BLOCK's `}` is lexed as MULTIPLICATION when the block's last statement ends in a hash subscript  [CONFIRMED 1.291]

**Minimal repro** (valid perl; perl 5.40.3 installs the glob, `x()` prints 7):

```perl
for (1) { $h{$_}; }
*{"main::x"} = sub { 7 };
```

**PPI 1.291 tokens**: `… Structure[}] Structure[;] Structure[}] Operator[*] Structure[{] …`
— the `*` that starts the second statement is an **Operator**.
**Expected**: `Cast[*]`, as PPI itself answers when the block's last statement
does not end in a subscript (`for (1) { f($_); }` → `Cast[*]`) or has no `;`
(`for (1) { $h{$_} }` → `Cast[*]`).  The `}` that closes a compound
statement's block ends the statement, so the next `*` is in TERM position;
PPI's operator-vs-cast guess evidently looks at the tokens before the `}`
(the `}` of `$h{$_}`) instead of at what the `}` closes.

**PCL's workaround** (s494p, task #2098): `Pl::Parser::_desugar_loop_modifiers`
rewrites `EXPR for LIST;` into `for (LIST) { EXPR; }` and KEEPS the statement's
own `;` after the block (`for (LIST) { EXPR; };`) — the `;` puts the next `*`
back in term position.  Found by the full gate: Moo::Role line 68–71
(`_install_tracked $target => $_ => $install{$_} for sort keys %install;`
followed by `*{_getglob("${target}::meta")} = …`) made every Moo test die.
Source that is WRITTEN with this shape still mis-lexes (not seen in any
population yet).  Upstream row: `docs/ppi-bug-report.t`.

**FIXED on PCL's PPI branch** (s527b: group J, commit `d8bcdfa1` on branch `pcl` -- the `}` back-scan of `_cast_or_op` stopped at the first `;` or `(` inside the block and took the subscript's `}` for the block's opener; the shared `Tokenizer::_curly_kind` counts braces only); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-J.md`).

---

## 34. After a FLOAT / EXP / HEX / OCTAL / BINARY number, `-N` is lexed as a NEGATIVE NUMBER — the subtraction operator disappears  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527a: group A, commit `a737c524` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-A.md`).
Task #2095 (s493: `print int(0.6/0.2-2)`, perlfaq4's first example, and `0.5-1`, `$x*0.5-1`) is this row,
filed before the branch existed: verified s543d -- 51 probes (every number spelling, a `)` `]` `}`, a
variable, a quote, a list slice (#2541), the negative-literal controls) perl = main = tree.  The term
end PPI still missed after `__LINE__` is §68.

The sibling of §15 (`)` then `-1`), from the other side: here the term that
ends before the minus is itself a number.  PPI's plain-integer tokenizer
consults the previous token before taking a sign; the Float / Exp / Hex /
Octal / Binary tokenizers do not.

**Minimal repro** (perl 5.40.3 prints `1 999 15`):

    print 1.5-0.5, " ", 1e3-1, " ", 0x10-1, "\n";

**PPI 1.291 token stream** (whitespace omitted) vs expected:

    1.5-0.5   => Number::Float<1.5> Number::Float<-0.5>     expected Float<1.5> Operator<-> Float<0.5>
    1.5 -0.5  => Number::Float<1.5> Number::Float<-0.5>     (a space BEFORE the minus: same)
    1.5- 0.5  => Number::Float<1.5> Operator<-> Number::Float<0.5>   (a space AFTER it: right)
    1e3-1     => Number::Exp<1e3> Number<-1>
    0.5-1     => Number::Float<0.5> Number<-1>
    3.-1      => Number::Float<3.> Number<-1>
    0x10-1    => Number::Hex<0x10> Number<-1>
    2-0.5     => Number<2> Operator<-> Number::Float<0.5>   (an INTEGER before: right)
    1.5+0.5   => Number::Float<1.5> Operator<+> Number::Float<0.5>   (`+`: right)

A second consequence is not a PPI bug but rides on the same token: `-1.5**2`
arrives as `Number::Float<-1.5> ** 2`, exactly as `-2**2` arrives as
`Number<-2> ** 2`, and perl's unary minus binds LOOSER than `**`.

**PCL's workaround (s500a, task #2530):** `Pl::PExpr::_fix_ppi_negative_number_bug`
— the §15 repair — tested `ref($token) eq 'PPI::Token::Number'` for both the
negative literal and the term before it, so it repaired only the integer
spellings.  It now asks one predicate, `_is_number_token` (any Number
subclass), and splits the literal into `-` + the unsigned number of the SAME
class.  Unblocked: every `FLOAT-N` / `EXP-N` / `HEX-N` statement was a whole
statement DROP ("Bug. Fell through. Missing case: [Number::Exp<1e15>,
Number::Float<-0.5>]"); `-1.5**2`, `-2.0**2`, `-1e1**2`, `-0x10**2` answered
the SQUARE (+2.25 …) where perl answers its negation — a silent wrong.
Guards: `Pl/t/minus-word-01.t` rows (the drop spellings), the arithmetic rows
beside them; canary `Pl/t/misc-fixes-02.t`.  Upstream row: `docs/ppi-bug-report.t`.

---

## 35. A filetest right after a `BEGIN { … }` block on the same line is split into `-` + WORD  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527b: group N, commit `5b822dea` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md; `Tokenizer::_minus_starts_term`: a - in the print-filehandle slot with no whitespace or = after it, or after the } of a statement block, starts a term); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-N.md`); the `;` `PCLSwitches::prefix_first_code_line` puts after a switch prefix stays (a statement separator, not a repair).

The statement-start sibling of §21 (a filetest after a SCALAR/BLOCK
filehandle).  **Minimal repro** (valid perl; perl 5.40.3 prints `x`):

```perl
BEGIN { 1 } -e _; print "x\n";
```

**PPI 1.291 tokens**: `Word[BEGIN] Structure[{] Number[1] Structure[}]
Operator[-] Word[e] Magic[_] Structure[;] …` — the filetest became a
subtraction of a call to sub `e`.  **Expected**: `Operator[-e]`: the `}` of a
`BEGIN` block ends a statement (no `;` needed), so `-e` starts a new one in
term position, where it can only be the filetest.  The same with `$f` for `_`.

**PCL's workaround** (s506f, s507 review): `PCLSwitches::prefix_first_code_line`
ends a switch prefix that closes with a block (`BEGIN { $^W = 1; }`,
`CHECK {…}`) with `; ` — the program's first statement then starts a
statement.  Found by the companion's op/filetest.t ("no uninit warnings from -T
with no preceding stat": `runperl(prog => '-T _', switches => ['-w'])` died
"Undefined subroutine &main::T").  Source WRITTEN with the shape still mis-lexes
in PCL (task #2670).  Upstream row: `docs/ppi-bug-report.t`.

---

## 36. The `[i]` of a braced element `${name}[i]` is lexed as an anonymous-array CONSTRUCTOR  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527c: group V, commit `75fc24e8` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-V.md`).  The Constructor branch of _brace_name_refs is deleted (the helper stays).

**Minimal repro** (valid perl; perl 5.40.3 prints `2`):

```perl
@a = (1, 2, 3); print ${a}[1], "\n";
```

**PPI 1.291 structure**: `Token::Cast[$] Structure::Block[{a}]
Structure::Constructor[[1]]` — while the hash spelling `${h}{k}` gets
`Structure::Subscript[{k}]`, and the unbraced `$a[1]` is `Symbol[$a]
Structure::Subscript[[1]]`.  **Expected**: `Structure::Subscript` — a term
cannot follow a term, so a `[` right after a deref block can only subscript
it.

**PCL's workaround** (s508a, task #2645): `Parser2::_brace_name_refs` — the ONE
reading of which variable a code-level `${name}` / `@{name}` / `%{name}`
mentions — takes a `[` Constructor after the block as the subscript, so
`${x}[1]` is attributed to `@x` (not `$x`) and a capture promotion of `@x`
renames it.  Before, the promotion refused the whole `${x}` spelling and the sub
read the package `@x`.  The emitter already read the shape right.  Upstream row:
`docs/ppi-bug-report.t`.

---

## 37. `print({$fh} LIST)` -- the parenthesised block filehandle -- is split into two statements, or its block is a CONSTRUCTOR  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527c: group Y, commit `56330a40` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-Y.md`).  PPI's own fixture t/data/05_lexer/13_braces_in_parens.dump stored the bug and is updated in the fix commit (s529 ruling).  PCL's _repair_paren_block_filehandle is deleted.

**Minimal repro** (valid perl; perl 5.40.3 prints `ab` then `c`):

```perl
my $fh = \*STDOUT; print({$fh} "a", "b"); printf({$fh} "%s\n", "c");
```

**PPI 1.291 structure**: for `print(` / `say(`: `Structure::List[ Statement::Compound[
Structure::Block[{$fh}] ] Statement::Expression["a", "b"] ]` -- the block is a
compound statement of its own and the list a second statement.  For `printf(` /
`CORE::say(`: `Structure::List[ Statement[ Structure::Constructor[{$fh}]
Quote["%s\n"] … ] ]` -- one statement, but the braces are an anonymous-hash
constructor directly followed by a term (no comma), which perl never parses.
**Expected**: one statement whose first element is `Structure::Block[{$fh}]`,
the shape PPI already builds for the paren-less `print {$fh} "a"` and for
`print(STDERR {$fh} "x")`.  (`print({a=>1})` -- a constructor followed by the
closing paren -- is a hash, in perl and in PPI.)

**PCL's workaround** (s516a, task #3244): `Pl::Parser::_repair_paren_block_filehandle`,
an in-place pass in `_ppi_parse` and `fragment_doc`, moves the Block into the
following statement (with the whitespace between, so the text is unchanged) or
reblesses the Constructor as a Block when a term follows it; the existing
paren-form filehandle path (`Pl::PExpr::_extract_paren_filehandle`) then reads
it.  Before, the whole statement was DROPPED ("Fell through. Missing case").
Unblocks HTTP-Tiny t/Util.pm:46 (`print({$fh} @_) || die`) and Path-Tiny's
`spew` (`print( {$fh} map {...} @data)`).  Guard `Pl/t/print-block-fh-01.t`;
canary `Pl/t/misc-fixes-02.t`; upstream rows: `docs/ppi-bug-report.t`.

---

## 38. A statement that begins with `*$name` after a bare block is lexed with a multiplication OPERATOR  [CONFIRMED 1.291]

**Minimal repro** (valid perl; perl 5.40.3 prints `7`):

```perl
use Symbol; my $o = Symbol::gensym();
{ my $c = 1; $c++ }
*$o->{A} = 7; print *$o->{A}, "\n";
```

**PPI 1.291 structure**: `Statement::Compound[ Block ]` then `Statement[
Token::Operator['*'] Symbol['$o'] Operator['->'] Subscript ... ]` -- the
statement STRUCTURE is right (the braces are a Block, the `*` starts a new
statement), but the tokenizer has already classed the `*` as the binary
operator, apparently reading the `}` that closes a block whose first token is
a scalar as the end of an anonymous hash.  After `{ my $b = 1; }` (first token
a Word) the same `*` is a Cast.  **Expected**: `Token::Cast['*']`, as PPI
gives after a `;` or a block whose first token is a word.

**PCL's workaround** (s517b, task #3342): `Pl::Parser::_repair_statement_start_glob_cast`,
an in-place pass in `_ppi_parse` and `fragment_doc`: a `*` Operator that is
the FIRST significant token of its statement and is followed by a `$name`
symbol becomes a Cast (a statement cannot begin with a binary operator; the
text is unchanged).  Real victim: core IO::Uncompress::Base, whose
`*$obj->{InputLength} = ...` (after an `if` block ending in
`*$obj->{Buffer} = \$buff ;`) became `undef * $obj->{InputLength}`, and every
gunzip died "Not a HASH reference".  Guard `Pl/t/zlib-01.t` ("-NAME and
statement-start glob"); canary `Pl/t/misc-fixes-02.t`; upstream rows:
`docs/ppi-bug-report.t`.

**The CODE-sigil twin** (s523a, task #1511; PPI 1.291): after a bare block
whose first token is a NUMBER (or whose statement carries a loop modifier),
the `&` that begins `&$cb(...)` is the bitwise-AND Operator:

```perl
my $cb = sub { print "called $_[0]\n" }; my $x = 0;
{ 1 while $x; }
&$cb(7);            # perl prints `called 7`
```

PPI: `Statement[ Token::Operator['&'] Symbol['$cb'] List ]`; expected
`Token::Cast['&']`.  PCL emitted `(p-bit-and ARGS $cb)` -- the call never
happened.  Real victim: Algorithm::Diff's `traverse_sequences`, whose
`&$discardACallback( $ai++, $bi, @_ ) if $ai <= $lastA;` follows an `if`
block ending in `... while $ai <= $lastA;` -- base.t lost the trailing
DISCARD_A callbacks (`a h` for `a h n p`).  **Workaround**: the same pass,
widened to `&` (`_repair_statement_start_glob_cast`: a `*` or `&` Operator
that is the first significant token of its statement and is followed by a
`$name` symbol becomes a Cast).  Guard `Pl/t/regex-pos-01.t` (the
traverse_sequences tail shape); canary `Pl/t/misc-fixes-02.t`; upstream row
`docs/ppi-bug-report.t`.

**FIXED on PCL's PPI branch** (s527b: the mid-document spelling by group J's brace-only scan, commit `d8bcdfa1`; a block that opens the document by group K, commit `0a536af5` -- `_curly_kind` called that `{` a hash constructor); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-K.md`).
PCL's `_repair_statement_start_glob_cast` was deleted in s527b (corpus-diff identical; guards regex-pos-01.t and zlib-01.t green).

---


## 39. A SPACED sigil `$ name` is split into Cast + Word  [CONFIRMED 1.291 and PCL's branch a2fa26a0]

**FIXED on PCL's PPI branch** (s527d: group AE, commit `f780c125` on branch `pcl`, vendored as vendor/PPI -- a name on the same line; a name on the NEXT line (`$\nname`) and `@ name` / `% name` are not covered, so `_fix_spaced_sigils` stays for them); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-AE.md`).

**Minimal repro** (perl 5.40.3 prints `5`): `my $ bits = 5; print $bits, "\n";`
perl's `scan_ident` (toke.c, reached from `yyl_dollar`) skips whitespace
between a sigil and its identifier, so `$ bits` IS `$bits` (perl's own
t/op/caller.t:279, t/re/pat_rt_report.t:568 `$ i++`, t/op/signatures.t:1037
across a newline).  **PPI**: `Word[my] Cast[$] Word[bits] …`; a name PPI lexes
as something else goes further wrong (`$ x` an operator, `$ s` a substitution).
**Expected**: one `Symbol[$ bits]` -- PPI's `Symbol::canonical` already strips
the whitespace, so the text stays round-trip.  **PCL**: `Pl::Parser::_fix_spaced_sigils`
merges Cast + Word on the tree and re-parses (Word names only).  Registry §39,
checker `cast-then-word`; task #3744.

**The CALL sigil** (s557n, #6601; not on the branch): `\& name`, `defined & name`, `& name(1)` are `&name` to perl
(toke.c `yyl_ampersand` scans the name after the blank).  **PPI** 1.291 and the branch: `Operator[&] Word[name]`.
**Expected**: one `Symbol[& name]`.  **PCL**: `Pl::Parser::_canonical_spaced_symbols` makes the Symbol where perl
expects a term; a `&` behind a value stays the operator.

---

## 40. A FORMAT body is tokenized as CODE  [CONFIRMED 1.291 and PCL's branch a2fa26a0]

**Minimal repro** (perl prints `hello world` then `after`):

```perl
format STDOUT =
hello world
.
write;
print "after\n";
```

perl reads everything after `format NAME =` up to a line holding a lone `.`
as picture text (`scan_formline`).  **PPI**: `Word[format] Word[STDOUT]
Operator[=] Word[hello] Word[world] Operator[.] Word[write] …` -- the body is
code, and the statement runs on through the `.` into `write;`.  With a real
picture line (`@<< @>>`) the body is casts and comparison operators.
**Expected**: the body as ONE picture-text token (the sibling of a here-doc
body), the statement ended at the `.` line.  **PCL**: `Pl::Parser::_strip_format_blocks`
blanks the format's lines in the SOURCE before PPI sees it (formats are
not-supported, `docs/not-supported.md`).  Registry §40, checker
`format-body-lexed-as-code`; task #3745.

**FIXED on PCL's PPI branch** (s532e: group AU, commit `1ff6ccd8` + the second pair `87166cf8` + the third `800aedcb` + the fourth `86623347` on branch `pcl`, vendored as vendor/PPI -- a new `PPI::Token::Format` holds the picture and argument lines up to and including the `.` line, like a Pod token its section: when the word `format` starts a statement and the rest of its line is `[NAME] =`, `Tokenizer::_format_declaration` makes that line's tokens itself (the name as one Word -- perl takes `'one` and `::two` there) and the next line starts the body; the Lexer ends the statement after the Format token, and a statement starts after it -- the second pair taught the three context tests that read it as a term end: `_opcontext`, `_cast_or_op` and the `/` rule, so `*STDOUT = *A{FORMAT};` after a format is a glob assignment, t/comp/form_scope.t; the third: a `.` inside the braces of a multi-line ARGUMENT block does not end the format -- a nested format, t/op/write.t; the fourth: a `sub NAME` right after a format body keeps its prototype and attributes (Whitespace.pm and Unknown.pm accepted only a Structure before `sub`)); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-AU.md`).  PCL's SOURCE pass `Pl::Parser::_strip_format_blocks` is DELETED; `_elide_format_declarations` takes the format statement out of the parsed document and leaves its newlines (line numbers unchanged).  Emission identical for the files the stripper read right (t/op/gv.t, t/op/rt119311.t, t/uni/gv.t, t/op/closure.t); it changes where the line-based stripper blanked text that was not a format: format-shaped lines inside here-docs, strings and a regex code block are kept (t/op/write.t's fresh_perl programs and three `eval` strings, t/comp/parser.t's `(?{ format = ... })`), and the code a mis-stripped span had wiped comes back (t/op/write.t lines 1930-1956).  Guard `Pl/t/format-skip-01.t`.

---

## 41. A name with an EMPTY package segment (`foo::::bar`) is split into two Words  [CONFIRMED 1.291 and PCL's branch a2fa26a0]

**FIXED on PCL's PPI branch** (s527d: group AB, commit `cb213af0` on branch `pcl`, vendored as vendor/PPI -- Word and Symbol; PCL's two merges (Parser2's sub-name merge, `Pl::PExpr::_merge_split_qualified_words`) DELETED, corpus-diff identical); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-AB.md`).

**Minimal repro** (perl prints `7`): `sub foo::::bar { 7 } print foo::::bar(), "\n";`
perl's `scan_word6` takes `::` runs inside a name (t/base/lex.t `foo::::::bar`).
**PPI**: `Word[foo::] Word[::bar]`, twice.  **Expected**: `Word[foo::::bar]`.
**PCL**: no repair; the transpile happens to print 7.  Registry §41, checker
`word-after-sub-name`; task #3748.

---

## 42. A HERE-DOC introduced inside a quote-like body does not consume its body  [CONFIRMED 1.291 and PCL's branch a2fa26a0]

**Minimal repro** (perl prints `foo`):

```perl
$_ = "a"; s/a/<<END/e;
foo
END
print;
```

A here-doc's body starts on the line after the statement that holds the `<<`,
wherever the introducer sits -- an `s///e` replacement, a `(?{ })` block, a
call inside either.  **PPI**: `Regexp::Substitute[s/a/<<END/e]` and then the
body as code: `Word[foo] Word[END] Word[print]`.  **Expected**: the body lines
belong to the substitution; `print;` is the next statement.  **PCL**: no
repair; the body becomes code and the program dies ("Undefined subroutine
&main::END").  Registry §42 (not attributable by the checker); task #3749.

**FIXED on PCL's PPI branch** (s531e: group AQ, commit `a376a6d8` on branch `pcl`, vendored as vendor/PPI -- `_QuoteEngine::Full::_read_code_heredocs` reads the lines after the token for each here-doc a code part of an `s///e` replacement or a `(?{ })` / `(??{ })` block introduces on the token's last line and keeps them on the token (`heredoc_lines`); `Document::serialize` writes them back after the next newline and `index_locations` counts them, so the round trip and every later line number are unchanged); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-AQ.md`).  PCL's half: `Pl::ExprToCL` compiles the `s///e` replacement with the token's `heredoc_lines` after it (a `(?{ })` block is not compiled by PCL, its here-doc only stops swallowing code); guard `Pl/t/regexp-subst-01.t` (its last row FAILS on the base; the row before it is the perl oracle).

---

## 43. A LEXICAL SUB named like a keyword keeps the keyword lexing  [CONFIRMED 1.291 and PCL's branch a2fa26a0]

**FIXED on PCL's PPI branch** (s527g: group AL, commit `c4d0da86` on branch `pcl`, vendored as vendor/PPI -- the tokenizer keeps the names a `my`/`state`/`our sub` declares, with the brace depth of their block, and `__current_token_is_forced_word` treats such a name as a word where perl does not expect an operator: `s(1)`, `y(2)`, `q(3)`, `m(4)`, `tr(1)`, `x(5)` are calls; after a term `3 x 2` repeats; after the block the keyword is back.  `my sub if` + `if if if` is a STATEMENT question (the Lexer), not a token one -- the token is a Word either way); upstream PR: pending.

**Minimal repro** (perl prints `S1`):
`use feature "lexical_subs"; no warnings; my sub s { "S@_" } print s(1), "\n";`
Since 5.18 a `my sub` / `state sub` / `our sub` may take a keyword's name, and
in its scope the bare name is the sub (t/op/lexsub.t, t/op/lvref.t:644).
**PPI**: `Word[print] Regexp::Substitute[s(1), "\n";…]`.  **Expected**:
`Word[s] Structure[(] Number[1] Structure[)]`.  **PCL**: SILENT WRONG (an
empty line).  Registry §43 (the stream is a valid substitution, so the checker
cannot see it); task #3750.

---

## 44. `CORE::__END__` / `CORE::__DATA__` is a Word, not a Separator  [CONFIRMED 1.291 and PCL's branch a2fa26a0]

**FIXED on PCL's PPI branch** (s527d: group AA, commit `cf13afb5` on branch `pcl`, vendored as vendor/PPI -- the token; the Lexer's statement-class table still keys on `__END__` / `__DATA__` (hand-over to s527e, task #3981)); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-AA.md`).

**The statement half FIXED** (s527f: group AA's second fix commit `49a24b96` on branch `pcl` -- the Lexer's `%STATEMENT_CLASSES` knows `CORE::__END__` / `CORE::__DATA__`, so the Separator leads a Statement::End / ::Data); PCL's `Pl::Parser::_core_separator_statements` repair made INERT (never fired, corpus IDENTICAL) and DELETED (task #3981).

**Minimal repro** (perl prints `x`): `print "x\n";` then a line `CORE::__END__`
then `not code`.  perl ends the code at either spelling (`yyl_data_handle`,
t/op/coreamp.t:1225).  **PPI**: `Word[CORE::__END__] Operator[not] Word[code]`.
**Expected**: `Separator[CORE::__END__]` and the rest an End (Data) section.
**PCL**: no repair; dies "Undefined subroutine &main::__END__".  Registry §44,
checker `data-marker-as-word`; task #3751.

---

## 45. `& {BLOCK}` with a space after the `&` is a bitwise and  [CONFIRMED 1.291 and PCL's branch a2fa26a0]

**FIXED on PCL's PPI branch** (s527d: group AD, commit `bc7d176b` on branch `pcl`, vendored as vendor/PPI -- `& {` and `& $` where a term is expected); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-AD.md`).

**Minimal repro** (perl prints `ok`): `& {sub { print "ok\n" }};`
Where a term is expected `&` is the code sigil (`yyl_ampersand`: not
XOPERATOR => `scan_ident`), whitespace or not (t/op/goto.t:569).  **PPI**:
`Operator[&] Structure::Block{…}`.  **Expected**: `Cast[&]` and the braces a
dereference block.  **PCL**: the statement is DROPPED loudly ("Fell through").
Registry §45, checker `ampersand-as-bitand`; task #3752.

---

## 46. The old package separator `'` opening a SUB NAME lexes as a quote  [CONFIRMED 1.291 and PCL's branch a2fa26a0]

**FIXED on PCL's PPI branch** (s527d: group AC, commit `45bf106d` on branch `pcl`, vendored as vendor/PPI -- PCL's tick-name source rewrite also takes the leading tick); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-AC.md`).

**Minimal repro** (perl prints `hi`):
`no warnings; sub 'Hello'_he_said { "hi" } print Hello::_he_said(), "\n";`
After `sub` perl reads a name, and `'` is (deprecated, still valid in 5.40) a
package separator (t/comp/parser.t:456).  **PPI**: `Word[sub]
Quote::Single['Hello'] Word[_he_said]`.  **Expected**: `Word['Hello'_he_said]`.
**PCL**: the statement is DROPPED loudly.  Registry §46; task #3754.

---

## 47. `WORD :` inside a ternary's middle operand lexes as a Label  [CONFIRMED 1.291; FIXED on PCL's branch by group S]

**Minimal repro** (perl prints `5`):
`sub f { my $c = 0 ? ref shift : shift; return $c } print f(5), "\n";`
(YAML::Tiny lib/YAML/Tiny.pm:171/214).  **PPI 1.291**: `Word[ref] Label[shift :]
Word[shift]`.  **Expected**: `Word[shift] Operator[:] Word[shift]` -- a label
only under XSTATE.  This is the shape the "Possibly FIXED upstream" entry
below (#357) was looking for: the ternary MIDDLE operand after a
named-unary operator, where the previous significant token is a Word.
**FIXED on PCL's PPI branch** (s527b group S, commit `6a5de5c1`: a label only
at a statement's start; the regression row is group Z, `2d912294`, s527d); upstream PR: pending (PR-Z).  PCL's
`Pl::PExpr::_fix_ppi_ternary_label_bug` was the workaround.  Registry §47;
tasks #357, #3755.

---

## 55. A method name after `->`, a postfix `++`/`--` and the `}` of a subscript or a dereference block END A TERM, but PPI lexes what follows as a term  [CONFIRMED 1.291]

**Minimal repro** (valid perl; perl 5.40.3 prints `20 10 0`):

```perl
package O; sub w { 10 } package main; my $o = bless {}, "O";
sub w { 2 } my %h = (a => 5); my $i = 5;
print $o->w*w(), " ", $i++*w(), " ", $h{a}%-1, "\n";
```

**PPI 1.291 tokens**: `… Operator[->] Word[w] Symbol[*w] …`, `… Operator[++] Symbol[*w] …`,
`… Structure[}] Magic[%-] Number[1] …` -- a glob and the magic hash where perl has
a multiplication and a modulo.  The same three term ends mis-lex every other
character that is an operator after a term and a term before one: `$i++ / 2`
starts a MATCH, `$i++.2` / `$o->name.2` are a Number::Float, `$o->w-1` /
`$i++-1` a negative Number, `@{$h}*$x` / `${$x}%$y` a Cast; a match, a
substitution, a transliteration and a here-doc were missing from the same table
(`/a/*f()` a glob, `<<E.2` a Number).
**Expected**: the operator, as after a Symbol or a `)`.  This is toke.c's one
rule -- after a TERM perl expects an operator (`PL_expect == XOPERATOR`) -- and
PPI's `_opcontext` knew the term ends by class and content only: a Word is "unknown"
(a method name is a Word), `++` is an Operator (so "an operand follows"), and a
`}` is ambiguous (a block's end or a subscript's), so `_after_term` (s527a group
B) excluded it.  Found by s527a's deletion yield (`docs/ppi-fix-at-source-s527.md`
§9): PCL's repairs for §4 §12 §15/§34 §21 §24 §25 §28 lean on `Pl::Parser2::_ends_term`,
which has all of these, so they stayed alive.  Main dropped `print @{$h}*$y`,
`print ${$x}%$y` and `print $i++ / 2` whole ("Fell through", probed s527b).

**FIXED on PCL's PPI branch** (s527b: group J, commit `d8bcdfa1` on branch `pcl`:
`Tokenizer::_ends_term_at` + `_curly_kind`, used by `_opcontext`, the `%`/`*`
arms, the `.digit` test and the `/` arm); upstream PR: pending
(`briefs-and-rules-for-claude-subagents/s527/upstream/PR-J.md`).  Upstream row:
`docs/ppi-bug-report.t` (21 rows, 6 of them controls); registry row §55.

---

## 56. A `/` after the `}` of a statement block is lexed as a DIVISION  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527b: group O, commit `c1058d05` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-O.md`).  Task #3942.

**Minimal repro** (valid perl; 5.40.3 prints `m`, `b`, `x`):

```perl
$_ = "x"; BEGIN { 1 } /x/ and print "m\n"; { 1 } /x/ and print "b\n";
my @a = grep { 1 } /(x)/; print "@a\n";
```

After the `}` of a block that opens a statement (a bare or labelled block) or
follows a word (`BEGIN`, `END`, `map`, `grep`, `sort`, a sub's name) perl
expects a TERM, so a `/` starts a match.  **PPI 1.291**: `Structure[}]
Operator[/] Word[x] Operator[/]` -- a division.  **Expected**:
`Regexp::Match[/x/]`.  The sibling of §35 (the same rule for a `-`), found
while fixing it.

**Impact on PCL**: the statement was DROPPED (loudly: "Handle single node of
unknown type").  No PCL workaround existed.  **Fix**: `Token/Whitespace.pm`'s
`/` arm asks `Tokenizer::_after_statement_block` (group N's helper); after a
subscript, a dereference block, an anonymous sub or an anonymous hash a `/`
still divides.  Report rows: the six `§56` rows at the end of
`docs/ppi-bug-report.t`.

---


## 48. A LIST SLICE `(LIST)[i]` / `qw(..)[i]`: the `[` is built as an anonymous-array CONSTRUCTOR  [CONFIRMED 1.291]

**Minimal repro** (valid perl; perl 5.40.3 prints `2`):

```perl
my @x = (1, 2, 3)[1]; print "@x\n";
```

**PPI structure**: `Structure::List[(1, 2, 3)] Structure::Constructor[[1]]`.
**Expected**: `Structure::Subscript[[1]]` -- after the `)` of a list (or a
`qw()`) perl's lexer expects an operator (toke.c `yyl_rightparen` returns a
TERM; `yyl_leftsquare` under XOPERATOR is a subscript), so the `[` subscripts
the list.  The expect-state checker's `list-slice-as-constructor` rows: 311
over the four populations (s527e M0), the largest single kind.

**PCL's workaround**: PExpr reads a List / Condition / qw primary followed by a
`[` Constructor as a list slice -- `_retag_list_slice_subscripts`,
`_is_elided_call_prev`, `$is_qw_subscript`, `_term_extent`'s W4.  Task #3740.

**FIXED on PCL's PPI branch** (s532e: group AR, commit `4637db29` on branch `pcl`, vendored as vendor/PPI -- `_square` returns a Subscript when the element before the `[` is a `Structure::List`, a `Structure::Condition` or a `QuoteLike::Words`; a `{` after the slice's `]` is then a Subscript by `_curly`'s existing rule); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-AR.md`).  PCL reads the Subscript: `Pl::PExpr::_mark_list_slice_runs` marks the arrow-less `[` groups after a List / Condition / qw (not after `->(...)`, the elided-arrow call) at parse() entry, and the arrow loop builds each as the list-context `a_ref_acc`.  DELETED, each instrumented to die first and never fired over the corpus, perl's t/ + core lib, lib/ and the board's 402 files: `_retag_list_slice_subscripts`, the qw-slice and Constructor-after-node builders of the arrow loop, `_term_extent`'s W4 and the Constructor arm of `_is_elided_call_prev` (and the Constructor half of the `$cr->()[i]` retag).  Emission: `EXPR if (LIST)[i]` lowers (it was a "Missing case" drop -- the Condition spelling), and a hash key after a slice (`({foo => 1})[0]{foo}`) is no longer asked the prototype table as a call (one detector-table row in perl-tests/ref.t).  Guard `Pl/t/list-slice-01.t` row 18 (FAILS on the base).

---

## 49. A GLOB SLOT `*NAME{THING}` (`*STDOUT{IO}`, `*x{HASH}`): the `{THING}` is built as a BLOCK  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527e: group AI, commit `52c4e102` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-AA.md`).  PCL's `$is_typeglob_slot` reads the Subscript (the Block reading is gone), so `*x{HASH}{a}` is no longer dropped.

**Minimal repro** (valid perl; perl 5.40.3 prints `1`):

```perl
our %x = (a => 1); my $h = *x{HASH}; print $h->{a}, "\n";
```

**PPI structure**: `Symbol[*x] Structure::Block[{HASH}]` -- and
`*x{HASH}{a}` a Block after a Block.  **Expected**: `Structure::Subscript` --
a glob is a complete term, and perl reads a `{` after a term as a subscript
(toke.c `yyl_leftcurly` under XOPERATOR), the rule PPI already applies after
`$x`, `@x`, `%x` and a `$ @ %` dereference block.  The same holds after a
glob's own dereference block, `*{"x"}{HASH}`.

**PCL's workaround**: `Pl::PExpr::parse` read `Symbol('*name') + Block('{SLOT}')`
as a glob slot (`$is_typeglob_slot`); the `*x{HASH}{a}` chain was DROPPED
("Fell through. Missing case"), and the slot word (`HASH`, `IO`, `CODE`) was
recorded in the #2610 detector table as an unknown bareword call.  Tasks #3741,
#3964.

---

## 50. An ANONYMOUS HASH right after a list operator or named unary is built as a BLOCK  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527e: group AK, commit `dd90e749` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-AK.md`).  `Pl::PExpr::_block_is_hash_constructor` STAYS (a map BLOCK whose body is a pair is still PPI's Block, and PCL classifies it); guard `Pl/t/anon-hash-term-01.t` (row 1 FAILS on the base: `map { Foo, $_ }, LIST` / `map {}, LIST` / `map { "k" => $_ }, LIST` lost their hashes).

**Minimal repro** (valid perl; perl 5.40.3 prints `42`):

```perl
eval { die { code => 42 } }; print $@->{code}, "\n";
```

**PPI structure**: `Word[die] Structure::Block[{code => 42}]` -- `_curly`
answers Block for every `{` after any element it has no rule for (its own
FIXME).  **Expected**: `Structure::Constructor` -- after `die` / `exists` the
lexer expects a term (toke.c XTERM: a `{` is an anonymous hash), and after
`map` / `grep` (XREF) the look-ahead decides: a word or a string followed by
`,` or `=>`, or an immediate `}`, is a hash (`map {a => $_}, 1, 2` returns two
hashes) -- the sibling of §5 in the term positions.

**PCL's workaround**: `Pl::PExpr::_block_is_hash_constructor` classifies the
Block (it stays: PCL still classifies what PPI leaves ambiguous).  Task #3742.

---

## 51. A BARE BLOCK with a `continue` block: `continue` starts a NEW statement  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527e: group AJ, commit `b23d5869` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-AJ.md`).  PCL's repair DELETED: the Parser2 orphan-continue join arm and v1's `_find_continue_sibling` + `_process_trailing_tokens` (instrumented to die first: never fired over the corpus).

**Minimal repro** (valid perl; perl 5.40.3 prints `11`):

```perl
my $n = 0; { $n++ } continue { $n += 10 } print "$n\n";
```

**PPI structure**: `Statement::Compound[{ $n++ }]` then
`Statement[continue { $n += 10 } print "$n\n";]` -- the continue block and the
statement AFTER it in one statement.  A labelled bare block (`L: { } continue
{ }`) is right.  **Expected**: one `Statement::Compound[{ $n++ } continue
{ $n += 10 }]` -- a bare block is a loop that runs once and takes a continue
block (perly.y `block cont`); `_continues` ends a one-block statement before it
looks at the next token.

**PCL's workaround**: `Pl::Parser2` joins the orphan `continue` statement back
onto the compound and lowers the swallowed tokens as a synthetic statement (the
"unlabeled `{ … } continue { … }`" arm; a declarator there dies "Parser2 TODO").
Task #3743.

---

## 52. `defer BLOCK` (perl 5.36) is not a statement of its own  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527f: group AM, commit `41cf1558` on branch `pcl`, vendored as vendor/PPI -- under the feature `defer` opens a Statement::Compound of type `defer` that ends at its block, the shape of `try`); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-AM.md`).  PCL had no repair: `defer` joins `%Pl::Parser::PCL_FEATURE_BUNDLE` (threshold `:all` only) and `Pl::Parser::feature_statement_refusal` refuses the compound at its own statement, so the statement after it runs (guard `Pl/t/refusal-site-01.t` 7b).

**Minimal repro** (valid perl; perl 5.40.3 prints `a` then `b`):

```perl
use feature 'defer'; no warnings; defer { print "b\n" } print "a\n";
```

**PPI structure**: `Statement[defer { print "b\n" } print "a\n";]`.
**Expected**: `defer { print "b\n" }` a statement that ends at its block, and
`print "a\n";` the next one.  The keyword exists only under the `defer`
feature, so the fix needs `Statement::Include::feature_mods` to know `defer`
(today it knows `signatures` and `try`) -- a tokenizer-side half.

**PCL**: a defer block is refused loudly (`docs/not-supported.md` "defer { … }
blocks"); the refusal reads `Word(defer) + Block` and stays.  Task #3746.

---

## 53. Perl 5.38 CLASS syntax builds no statements of its own  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527f: group AN, commit `9286f7c0` on branch `pcl`, vendored as vendor/PPI -- under the feature `class` leads a Statement::Package, `field` a ::Variable, `ADJUST` a ::Scheduled and `method NAME` a ::Sub: the statement classes of upstream PR #346, credited); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-AN.md`).  PCL had no repair and builds no lowering: `class` joins `%Pl::Parser::PCL_FEATURE_BUNDLE`, `Pl::Parser::feature_statement_refusal` refuses each of the four statements at its own site (Parser2 `_lower_block_1`, before the declaration paths; `$consume_pkg` keeps a class out of the package sections), so the statement after a class block is no longer swallowed (guard `Pl/t/refusal-site-01.t` 7a').

**Minimal repro** (valid perl; perl 5.40.3 prints `1`):

```perl
use v5.38; use experimental 'class'; class P { field $v = 1; method get { $v } } print P->new->get, "\n";
```

**PPI structure**: `Statement[class P { … } print P->new->get, "\n";]` -- the
class block ends nothing; `method get {` lexes as a Word + a match (`m {`).
**Expected**: `class NAME BLOCK` a statement of its own (the shape of
`package NAME BLOCK`), `class NAME;` like `package NAME;`, `field` a variable
declaration, `method NAME BLOCK` a sub, `ADJUST BLOCK` a scheduled-like block.
Like §52 it is a FEATURE (`use feature 'class'`, `use experimental 'class'`),
so `feature_mods` must know it first.

**PCL**: refused loudly (`docs/not-supported.md` "Perl 5.38 class / field /
method syntax"; the s417 `class NAME ;` refusal).  Task #3747.

---

## 54. The dereference block of a glob cast after `require` is built as a hash CONSTRUCTOR  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527e: group AI, commit `52c4e102` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-AA.md`).  PCL had no repair.

**Minimal repro** (valid perl; perl 5.40.3 prints `died`):

```perl
eval { require *{"\0a"} }; print $@ ? "died\n" : "lived\n";
```

**PPI structure**: `Word[require] Cast[*] Structure::Constructor[{"\0a"}]` --
`_curly`'s rule for `use constant { … }` (a `{` right after use / no / require
and one more element) fires on the cast.  **Expected**: `Structure::Block`,
the block a cast takes everywhere else (toke.c `yyl_star` + the dereference
block).  From `t/op/require_errors.t:256`.

**PCL**: no wrong answer (the require dies either way).  Task #3753.

---

## 57. A `{` after a glob symbol is a BLOCK -- the same bug as §49  [CONFIRMED 1.291]

**FIXED on PCL's PPI branch** (s527e: group AI, commit `52c4e102` on branch `pcl`, vendored as vendor/PPI -- docs/ppi-fix-at-source-s527.md); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-AA.md`).

Filed twice: #3741 from the expect-state checker's measurement (s525p) and
#3964 from s527b's hand-over (s527c).  One rule, one fix and one registry row
(§49); this section keeps the number the hand-over was given.

---

## 58. The `(` after a METHOD named `if` / `elsif` / `unless` / `while` / `until` is built as a CONDITION  [CONFIRMED 1.291 and PCL's branch 9286f7c0]

**Minimal repro** (valid perl; perl 5.40.3 prints `if1`):

```perl
sub F::if { "if$_[1]" } print F->if(1), "\n";
```

**PPI structure**: `Word[F] Operator[->] Word[if] Structure::Condition[(1)]`.
**Expected**: `Structure::List` holding a `Statement::Expression`, as after
any method name (`$f->foo(1)`) -- a word after `->` is a method name (toke.c
reads it where it expects an operator, as a METHCALL, never as a keyword).
The cause is `PPI::Lexer::_round`, which looks the word up in its keyword
table (`%ROUND`) without asking whether it follows `->`; `->for(` and
`->foreach(` come out a List only because the ForLoop check reblesses a For
with fewer than two statements.

**PCL's workaround**: none -- the method call met a Condition and the
statement was DROPPED (`Fell through. Missing case: [methodcall,
'Structure::Condition<(1)>']`).  Template Toolkit's generated grammar
(`lib/Template/Grammar.pm`) calls `$factory->if(...)` and
`$factory->while(...)`: six statement drops, and 153 board rows of every
template with `[% IF %]` / `[% UNLESS %]` / `[% WHILE %]`.  s531c fixed the
PCL half (the statement-modifier split, #4083).  Task #4201.

**FIXED on PCL's PPI branch** (s531e: group AO, commit `db20f1eb` on branch `pcl`, vendored as vendor/PPI -- `_round` skips `%ROUND` when the word follows `->`, the test its own List branch already makes for `->(`); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-AO.md`).  PCL had no repair; `./pl2cl --module lib/Template/Grammar.pm` drops 6 -> 0 and the 153 Template-Toolkit board rows keyed on #4201 left `baselines/cpan-board14-fails.tsv` BY EDIT (one-file runs); guard `Pl/t/method-modifier-name-01.t` rows 10-11.

---

## 59. A `{` FIRST inside a map / grep / sort block or a dereference block is built as a BLOCK  [CONFIRMED 1.291 and PCL's branch 9286f7c0]

**Minimal repro** (valid perl; perl 5.40.3 prints `1 HASH`):

```perl
my @c = map { { %$_, x => 1 } } ({a => 1}); print scalar(@c), " ", ref $c[0], "\n";
```

**PPI structure**: `Word[map] Structure::Block[{ Statement::Compound[Structure::Block[{ %$_, x => 1 }]] }]`.
**Expected**: the inner `{` a `Structure::Constructor` -- perl lexes the
block of map, grep and sort, the filehandle block of print / printf / say /
exec / system, and the block of a `$ @ % & $#` dereference where it expects
a REFERENCE (toke.c: those list operators are `LOP(..., XREF)`, a cast is
`PREREF`), and a `{` right after that block's `{` makes it expect a TERM
(`yyl_leftcurly`, `block_expectation`: "treat it as a term to make
`${{...}}{k}` ... dwim"), so that `{` is an anonymous hash whatever follows it
(`perl -MO=Deparse` gives `map({+{$_, 1};} 1, 2)`).  PPI decided the inner `{`
by the statement-start look-ahead (a word or string then `,` / `=>`), which
takes `{ %$_, x => 1 }` and `{ $_, 1 }` for blocks.  After `map {;` the `{`
starts a statement and is a block again (perl: `map {; { $_, 1 } } 1..2`
returns 4 elements); `map { {; 1 } }` is a perl syntax error.

**PCL's workaround**: none for the map/grep block -- the bare block's list was
flattened into map's result (a silent wrong: `map { { %$_, x => 1 } }` returned
the pairs, not one hash per element).  For the dereference block
`Pl::PExpr::_deref_inner_brace` + `_block_is_hash_constructor($b, 'deref')`
(#2085) read PPI's `Statement::Compound` + bare `Block` as the hash.  Task #3962.

**FIXED on PCL's PPI branch** (s531e: group AP, commit `0aae7704` on branch `pcl`, vendored as vendor/PPI -- `_curly` asks the new `_opens_xref_block` for a `{` that starts the first statement of a map / grep / sort block, a print-family filehandle block or a dereference block (a null statement counts, so `map {; {` stays a block): a `PPI::Structure::Constructor`); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-AP.md`).  PCL's repair DELETED: `Pl::PExpr::_deref_inner_brace` and the 'deref' position of `_block_is_hash_constructor` (#2085; instrumented to die first: never fired over the corpus, perl's t/ + core lib, lib/ and the board's 402 files; corpus-diff IDENTICAL after the deletion).  The map-block half was a silent wrong with no repair: 6 core-lib / 4 board files change emission (ExtUtils::Constant::ProxySubs, Term::Table, Test2::Event / ::Pass / ::Fail / ::V2 -- `[map {{ %$_ }} LIST]` now copies each hash, as perl does).  Guard `Pl/t/anon-hash-term-01.t` rows 4-5 (FAIL on the base).

---

## 60. The ATTRIBUTES of a LEXICAL sub (`my sub y :prototype() {...}`) are lexed as an Operator and a Word  [CONFIRMED 1.291 and PCL's branch a376a6d8]

**Minimal repro** (valid perl; perl 5.40.3 prints `43`):

```perl
use feature "lexical_subs"; no warnings; { my $x = 43; my sub y :prototype() {$x} print y, "\n"; }
```

**PPI tokens**: `Word[my] Word[sub] Word[y] Operator[:] Word[prototype] Structure[(] Structure[)] Structure[{] ...`.
**Expected**: `Attribute[prototype()]` -- perl reads the attribute list of a
lexical sub (`my sub NAME`, `our sub NAME`, `state sub NAME`) as it reads a
named sub's: toke.c `yyl_sub` takes the same path after the name.  PPI's
`Token/Unknown.pm` `__TOKENIZER__is_an_attribute` accepted `sub NAME :` only
when `sub` starts the statement (nothing, a Structure or an empty Whitespace
before it), so after `my` / `our` / `state` the `:` became an Operator, the
attribute's name a Word and its parameters a List -- and the prototype was
lost (`Token/Whitespace.pm`'s prototype test already knew the lexical case).

**PCL's workaround**: none -- the lexical sub was renamed `y__lexsub__N`, the
`prototype` Word became a second sub, and `print y` printed 0 (a SILENT WRONG,
found by s527d's wide emission-ab at t/op/lexsub.t:850).  Task #3983.

**FIXED on PCL's PPI branch** (s532e: group AS, commit `c020b142` on branch `pcl`, vendored as vendor/PPI -- `__TOKENIZER__is_an_attribute` also accepts `sub NAME :` when the word before `sub` is `my`, `our` or `state`); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-AS.md`).  PCL needed no change: the lexical sub takes its prototype as a named sub does (`print y` prints 43; `state sub z :prototype($)` takes one argument).  Guard `Pl/t/lexical-sub-02.t` (FAILS on the base).

---

## 61. A quote-like operator's name as the NAME of a braced element (`${m{q}}`, `${y[1]}`) is lexed as a quote-like  [CONFIRMED 1.291 and PCL's branch a376a6d8]

**Minimal repro** (valid perl; perl 5.40.3 prints `r6`):

```perl
our %m = (q => "r"); our @y = (5, 6); print ${m{q}}, ${y[1]}, "\n";
```

**PPI tokens**: `Cast[$] Structure[{] Regexp::Match[m{q}] Structure[}]`, and for
`${y[1]}` a `Regexp::Transliterate` whose body runs on past the closing brace
(`${s{x}} . ${y[0]}` swallows the rest of the statement into a substitution).
**Expected**: `Cast[$] Structure[{] Word[m] Structure[{] Word[q] Structure[}] Structure[}]`
-- perl reads an identifier straight after the `{` of a sigil (toke.c
`S_scan_ident`), and a `[` or `{` after it (white space allowed: `${ m{q} }`)
makes the block that element, whatever the identifier is; only `sub` before
a `{` is excluded.  PPI's Word saw `m` / `s` / `y` / `tr` / `q` / `qq` / `qw`
followed by an opening bracket and started a quote-like token.

**PCL's workaround**: none -- #3864's `_block_word_subscript` collapse makes
`${name{KEY}}` / `${name[IDX]}` / `@{name[LIST]}` the element or slice, but
it never saw a name here: `${m{q}}` matched `/q/` against `$_` (a SILENT
WRONG).  Task #4102.

**FIXED on PCL's PPI branch** (s532e: group AT, commit `a800b8cd` on branch `pcl`, vendored as vendor/PPI -- `__current_token_is_forced_word` forces the word after the `{` of a sigil cast (`$ @ % & * $#`) when a `[` or `{` follows it, beside its rule for a word before `}`; `sub` before `{` excluded, as in perl); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-AT.md`).  PCL needed no change: #3864's collapse takes the Word + Block / Constructor.  Guard `Pl/t/braced-elem-01.t` r23-r26 (FAIL on the base).

---

## 62. A NEGATED package-qualified bareword (`-Foo::bar`, `-CORE::log(...)`) is lexed as two Words split at the first `::`  [CONFIRMED 1.291 and PCL's branch 86623347]

**Minimal repro** (valid perl; perl 5.40.3 prints `-Foo::bar -3 -2`):

```perl
sub Foo::baz { 3 } print -Foo::bar, " ", -Foo::baz, " ", -CORE::abs(-2), "\n";
```

**PPI tokens**: `Word[-Foo] Word[::bar]`, `Word[-Foo] Word[::baz]`, `Word[-CORE] Word[::abs]`.
**Expected**: `Word[-Foo::bar]`, `Word[-Foo::baz]`, `Word[-CORE::abs]` -- perl reads the minus,
then the WHOLE word, package part and all (toke.c `yyl_hyphen`: only a single letter before a
non-word character is a filetest, so `-e::foo` stays the filetest on `::foo`).
`PPI::Token::DashedWord` sucked `\w+` only.

**PCL's workaround**: none -- every negated qualified word DIED ("Undefined subroutine
&main::bar"; core Math::Complex lines 750 `-CORE::exp(...)` and 1081 `-CORE::log(...)`, so
`cbrt` and `acos` died).  Task #4701.

**FIXED on PCL's PPI branch** (s536j: group AV, commit `ce2aaa80` on branch `pcl`, vendored as vendor/PPI -- `DashedWord` reads the qualified tail with `PPI::Token::Word`'s name pattern after the filetest test); upstream PR: pending (`briefs-and-rules-for-claude-subagents/s527/upstream/PR-AV.md`).  PCL half: `Pl::PExpr::_split_negated_call_words` (s536g's `-NAME` split) accepts a qualified NAME and splits `-Foo::` into the minus and the package word; `Pl::PExpr::_qualified_word_callable` keeps the fat comma and both subscript autoquotes from quoting a qualified CALLABLE name (perl quotes an identifier only: `(Foo::bar => 1)` and `$h{-Foo::bar}` call a declared `Foo::bar`, probed).  Guard `Pl/t/ppi-token-rows-01.t` r25-r28 (FAIL on the base).

---

## 63. A sub named `x<digits>` (`x3`, `x64`) called right after the `}` of a block that ends a statement is lexed as the repetition operator and a number  [CONFIRMED 1.291 and PCL's branch 86623347]

**Minimal repro** (valid perl; perl 5.40.3 prints `called`):

```perl
sub x3 { print "called\n" } x3();
```

**PPI tokens**: `Structure[}] Operator[x] Number[3] Structure[(] Structure[)]`.
**Expected**: `Structure[}] Word[x3] Structure[(] Structure[)]` -- perl reads `x3` as `x 3` only
where it expects an OPERATOR (toke.c, `yylex`: `case 'x'` tests `PL_expect == XOPERATOR`);
after the `}` of a sub definition, a bare block, `BEGIN`, a compound statement's block or a
`map` / `grep` / `sort` block it expects a statement or a term.  PPI's
`_current_x_is_operator` took every `}` as the end of a term.  The same position is §19b's
(`sub x { } x`).

**PCL's workaround**: none for `x<digits>` -- `x3();` compiled to `(p-str-x (progn) 3)`, the
empty list repeated, a SILENT WRONG; §19b's statement-start `x` had an arm of
`Pl::Parser2::_repair_word_x_call`.  Task #4542.

**FIXED on PCL's PPI branch** (s536j: group AW, commit `e45f69ab` on branch `pcl`, vendored as vendor/PPI -- `_current_x_is_operator` asks `_after_statement_block`, the rule the `-` / `/` / `<` decisions already use, and that helper learns a sub body after a prototype or attributes (`_before_sub_decorations`) and a block after the `)` of a compound statement's condition, a foreach list or a named sub's signature (`_paren_heads_statement_block`), so `if (1) { } -e $f` is a filetest too); upstream PR: pending (`PR-AW.md`).  PCL needed no change for `x3`; §19b's arm of `_repair_word_x_call` is DELETED (instrumented to die first: never fired over the wide A/B population and the gate).  Guard `Pl/t/ppi-token-rows-01.t` r29.

---

## 64. `__DATA__` / `__END__` followed by a fat comma starts the data section  [CONFIRMED 1.291 and PCL's branch 86623347]

**Minimal repro** (valid perl; perl 5.40.3 prints `__DATA__,__END__`):

```perl
our %K = (
  __DATA__ => 2,
  __END__  => 3,
);
print join(",", sort keys %K), "\n";
```

**PPI tokens**: `Structure[(] Separator[__DATA__] Comment[ => 2,] Data[  __END__  => 3, ...]` --
the rest of the file is one `PPI::Token::Data`.
**Expected**: `Word[__DATA__] Operator[=>] Number[2] ... Word[__END__] Operator[=>] Number[3]` --
perl tests for `=>` right after a word BEFORE it looks the word up as a keyword (toke.c
`yyl_keylookup`), on the same source line; `CORE::__DATA__` / `CORE::__END__` reach the keyword
without that test.

**PCL's workaround**: none -- the statement was refused and the rest of the file lost
(`Pl/PPIExpect.pm`'s own `%KEYWORD` table has the layout).  Task #4482.

**FIXED on PCL's PPI branch** (s536j: group AX, commit `e395a534` on branch `pcl`, vendored as vendor/PPI -- `PPI::Token::Word::__TOKENIZER__commit` looks at the rest of the line for `=>` before it starts the End / Data zone); upstream PR: pending (`PR-AX.md`).  PCL needed no change: the fat comma quotes the word.  Guard `Pl/t/ppi-token-rows-01.t` r31.

---

## 65. Every CR LF, CR CR LF and lone CR in the SOURCE is rewritten to LF, so a CR inside a string literal or the `__DATA__` section is lost  [CONFIRMED 1.291 and PCL's branch 86623347]

**Minimal repro** (valid perl; the `"c?d"` holds a real CR; perl 5.40.3 prints `13`):

```perl
print ord(substr("c\rd", 1, 1)), "\n";     # the \r stands for a CR BYTE in the source
```

**PPI tokens**: `Quote::Double["c<LF>d"]`.  **Expected**: `Quote::Double["c<CR>d"]`.
`PPI::Tokenizer::new` runs `s/(?:\015{1,2}\012|\015|\012)/\n/g` over the source before
splitting it into lines.  perl's rule (toke.c without `PERL_STRICT_CR`, probed): in a source
FILE the CR before the LF at each line end INSIDE a multi-line literal or a here-doc becomes
LF, a lone CR in a here-doc becomes LF, every other CR is kept; in a STRING EVAL (one buffer)
literals keep every CR (`length eval "q{a\r\nb}"` is 4), here-docs still convert; the
`__DATA__` section is read raw.

**PCL's workaround**: none.  Template-Toolkit's `t/parser.t` row 35 compiles a template whose
`replace("(\r\n){2,}", ...)` puts CR LF characters into a string EVAL; PCL's eval sees LF and
the replace never matches.  Task #4302.

**NOT FIXED (s536j measured it; task #4761)**: dropping the rewrite fails exactly one row of
PPI's own suite, `t/06_round_trip.t` 2146 (`t/perf.t` has CR LF line ends, and the test
normalizes its expected text with the same regex; `t/08_regression.t:270` does it too) -- the
rewrite is PPI behaviour its tests assert, so the fix is a behaviour change or a new Document
attribute, plus perl's CR rules in PCL's lowering (here-doc bodies in both modes, file-mode
multi-line literals); #4761 has the design.  The report rows stay inside a PCL §65 TODO block.

**FIXED on PCL's PPI branch** (s539c: group BA, commit `66e690d2` on branch `pcl-s539c`, vendored
as vendor/PPI -- an OPT-IN, because the normalisation is PPI behaviour its own tests assert:
`PPI::Document->new(\$src, keep_line_endings => 1)` (and the same argument to `PPI::Lexer` /
`PPI::Tokenizer->new`) tokenizes the source as it is, lines ending at LF; a here-doc's terminator
line and an indented here-doc's measured lines may end in CR LF; the rest of an `__END__` /
`__DATA__` line keeps its CR LF as Whitespace; the document cache is skipped for such a document;
the default is unchanged); upstream PR: pending (`PR-BA.md`).  The §65 report rows now pass the
attribute (five more rows and two controls).  **PCL half** (the USER's s538 ruling, perl shape by
shape): every PCL document is built with the attribute (`Pl::Parser::_ppi_new`); a source FILE
gets perl's line-reader reading first, once (`Pl::Parser::_file_line_endings`: CR LF -> LF before
the data section, the data section raw, a lone CR kept; only a text holding a CR LF pays a second
tokenization to find the separator); an eval STRING keeps every CR except in its here-doc bodies,
which take perl's eval reading in place (`Pl::Parser::_eval_heredoc_line_endings`: CR LF and lone
CR -> LF).  Probe table `scratch/s539c/p/cr` (file and eval mode x q / qq / qw / here-doc /
regex / comment / POD / code / `__DATA__` x CR LF / CR / CR CR LF): base 30 of 57 = perl -> tree
51 of 57; the six left are four FILE-mode here-docs perl itself rejects (a lone CR or CR CR LF
terminator: "Can't find string terminator", rule 9) and two EVAL-mode CR CR LF here-docs, which
read as before (the eval text with a lone-CR here-doc takes the old normalised reading,
`_lone_cr_heredoc_unterminated`, task #4902).

---

## 66. A sub named `x<digits>` (`x3`, `x64`) where perl expects a TERM -- after a builtin that takes an operand, in the `print $fh` slot, before a `(` -- is lexed as the repetition operator and a number  [CONFIRMED 1.291 and PCL's branch c2f21706]

**Minimal repro** (valid perl; perl 5.40.3 prints `X3` twice):

```perl
sub x3 { "X3" }
print x3(), "\n";             # after a builtin list operator
print STDOUT x3(), "\n";      # after a bareword filehandle
```

**PPI tokens**: `Word[print] Operator[x] Number[3] Structure[(] Structure[)]` and
`Word[print] Word[STDOUT] Operator[x] Number[3] ...`.  **Expected**: `Word[x3]` both times.
perl reads `x3` as `x 3` only where it expects an OPERATOR (toke.c, `yylex`: `case 'x'` tests
`PL_expect == XOPERATOR`).  After a builtin that takes an operand (`print`, `return`, `sort`,
`defined`, the `if` of a statement modifier, ...) it expects a term; in the filehandle slot of
`print $fh LIST` it reads the whole word after the handle (toke.c, `case '$'`: only a
binary-operator keyword such as `x` itself keeps `XOPERATOR`, so `print $fh x3()` calls `x3` and
`print $s x 3` repeats); after a bareword (`print STDOUT x3()`) perl expects a term unless the
word is a constant -- which the tokenizer cannot know, but a number is never followed by an
opening paren, so `x3(` is a call wherever it stands.  PPI's `_current_x_is_operator` took every
Word as the end of a term.  The same question as §19 (a sub named `x`) and §63 (after a block).

**PCL's workaround**: none for `x<digits>` -- `print x64()` and `print x3() x2` were DROPPED
statements, `print STDOUT x3()` printed NOTHING at exit 0 (a SILENT WRONG).  Task #4784.

**FIXED on PCL's PPI branch** (s539c: group AY, commit `a9a16511` on branch `pcl-s539c`, vendored
as vendor/PPI -- `_current_x_is_operator` asks `_term_expected` (the rule the readline and `~~`
decisions use) after a Word, gives the `print $fh` slot perl's whole-word answer (the
Whitespace caller says whether the x is glued to digits), and the look-ahead that splits `x3`
into `x` + `3` leaves `x3(` whole); upstream PR: pending (`PR-AY.md`).  PCL needed no change.
The same rule fixes §19's builtin half (`print x()`).  NOT decided by the tokenizer, left as
they were: a bareword handle or a user's word before a paren-less `x3` (`print STDOUT x3, ...`
-- a drop; `x3 x3` with `x3` a list operator -- a silent wrong) -- perl asks whether the word is a
declared sub or a constant, which only PCL's lowering knows (task #4901).  Guard
`Pl/t/ppi-token-rows-01.t` (two rows).

---

## 67. The first `{` inside an anonymous array or hash constructor is lexed as a block unless a literal and a comma follow it  [CONFIRMED 1.291 and PCL's branch c2f21706]

**Minimal repro** (valid perl; perl 5.40.3 prints `HASH HASH 1`):

```perl
my $x = "k";
my $r = [ { \1, "abc" }, 0 ];   # IO-Compress t/004gziphdr.t line 357: [ { \1 , "abc" } => "..." ]
my $s = [ { $x, 1 } ];
print ref($r->[0]), " ", ref($s->[0]), " $s->[0]{k}\n";
```

**PPI structure**: `Structure::Constructor[ Statement::Compound( Structure::Block{ \1, "abc" } ... ) ]`
-- the statement inside the `[` is reblessed a Compound and the `{` is a Block.  **Expected**:
`Structure::Constructor{ ... }` inside a plain statement.  perl expects a term after the `[` of an
anonymous array (and after the `{` of an anonymous hash), and where it expects a term every `{`
is an anonymous hash (toke.c `yyl_leftcurly`: `XTERM` makes `HASHBRACK`); the look-ahead that
tells a block from a hash runs only where a statement or a block may start.  PPI's `_curly`
sent the first `{` of a statement inside a constructor to that statement-start look-ahead,
which knows a hash only by a literal and a comma after the `{` (§5) -- so `[ { 'abc', 1 } ]`
was right and `[ { \1, "abc" } ]`, `[ { $x, 1 } ]`, `[ { %h } ]`, `[ { foo(), 1 } ]` were not.

**PCL's workaround**: none -- the Block became a statement DROP (`[ { \1, "abc" } ]`, the
IO-Compress line) or a SILENT WRONG (`[ { $x, 1 } ]` and `[ { %h } ]` printed empty fields).
Task #3555 (filed for the `{ 'abc', 1 }` row, which s527c's §5 work already fixed; the row that
stops the file today is the `{ \1 , "abc" }` two lines further).

**FIXED on PCL's PPI branch** (s539c: group AZ, commit `af11a2c3` on branch `pcl-s539c`, vendored
as vendor/PPI -- `_curly` returns a Constructor for the first `{` of a statement whose parent is a
`Structure::Constructor`, the sibling of the rule that makes a `{` opening a list's statement a
constructor; a `{` after `do` / `sub` / `eval` / `map` / `grep` inside the constructor is decided
by that word as before); upstream PR: pending (`PR-AZ.md`).  PCL needed no change (its
statement-level `_bare_block_is_anon_hash` was deleted by s527c; `PExpr::_block_is_hash_constructor`
is the map / grep body rule and stays).  Guard `Pl/t/ppi-token-rows-01.t`.

---

## 68. After `__FILE__`, `__LINE__`, `__PACKAGE__`, `__SUB__` or `__CLASS__` a `-` or a `.` before a digit is lexed as part of a NUMBER  [CONFIRMED 1.291 and PCL's branch 66e690d2]

**Minimal repro** (valid perl; perl 5.40.3 prints `main1 0 15`):

```perl
my $l = __LINE__-1;                 # Test-Simple t/Legacy/use_ok.t line 87; perl's t/op/coreamp.t line 1141
print __PACKAGE__.1, " $l ", __LINE__.5, "\n";
```

**PPI tokens**: `Word<__LINE__> Number<-1>`, `Word<__PACKAGE__> Number::Float<.1>`, and `print __LINE__ %h`
is `Word<__LINE__> Symbol<%h>`.  **Expected**: `Operator<-> Number<1>`, `Operator<.> Number<1>`,
`Operator<%> Word<h>`.  Each of the five words is a whole TERM in perl's lexer (toke.c: `FUN0OP` for
`__FILE__` `__LINE__` `__PACKAGE__` `__SUB__`, `FUN0` for `__CLASS__`, both setting
`PL_expect = XOPERATOR`), exactly as `time` and `wantarray` are; PPI's term-end table
`%NO_OPERAND` (s527b group J, §55) listed the builtins that take no operand but not these words, so
every decision that asks "does a term end here" -- the sign of a number, `.digit` (§28), the `%`
and `*` arms -- read a term after them.  Found by s543d (#2095's member): the expect-state checker's
three `minus-in-number` rows on the populations were all `__LINE__-1`.

**PCL's workaround**: for `-N`, the bareword arm of `Pl::PExpr::_fix_ppi_negative_number_bug` (any
Word that is not a named unary before `Number<-N>`), which stays for a user constant (`K -1`: only
PCL's prototype table knows that `K` is a term); `__FILE__.1` / `__LINE__.5` had none -- a statement
DROP ("Missing case: [funcall, Number::Float<.1>]", probed s543d).

**FIXED on PCL's PPI branch** (s543d: group BB, commit `b341df79` on branch `pcl-s543d`, vendored as
vendor/PPI -- the five words join `%NO_OPERAND`, which `_ends_term_at` reads); upstream PR: pending
(`PR-BB.md`).  Guard `Pl/t/ppi-token-rows-01.t` (§68 row; inverse-verified: it fails on main);
registry row §68.

---

## 69. `<<` and a word right after a TERM (`1<<index($s, $c)`, `$x<<CONST`) is lexed as a HERE-DOC  [CONFIRMED 1.291 and PCL's branch 66e690d2]

**Minimal repro** (valid perl; perl 5.40.3 prints `2`):

```perl
my $n = (1<<index("ab","b")); print "$n\n";
# core Devel::Peek, debug_flags():
#   $num |=  (1<<index($D_flags, $_)) for split //, $on;
```

**PPI tokens**: `Number<1> HereDoc<<<index> Structure<(> ...` -- and the here-doc's body is every
following line up to one that reads `index`, so the rest of the file is swallowed.  **Expected**:
`Number<1> Operator<<<> Word<index> Structure<(> ...`.  perl starts a here-doc only where it expects
a term (toke.c `yyl_leftpointy`: under `XOPERATOR` `<<` is `SHop(OP_LEFT_SHIFT)`; `scan_heredoc`
runs otherwise); PPI's `Token::Operator` made a here-doc of every `<<` followed by a word, a quote
or `\word`.  `1<<2` was right (a digit cannot name a here-doc), which is why arithmetic never showed
it.  In the filehandle slot `print $fh <<EOT` (whitespace before the `<<`) perl reads the here-doc;
`print $fh<<EOT` is a shift for perl too (probed: perl then fails on the body line).

**PCL's workaround**: none -- the statement was DROPPED (task #483: Devel::Peek's `debug_flags`,
reached by perl-tests/undef.t's run-time load, found by the #472 child-drop instrument).

**FIXED on PCL's PPI branch** (s543d: group BC, commit `eebdaacc` on branch `pcl-s543d`, vendored as
vendor/PPI -- the `<<` arm asks `_after_term` before it makes a here-doc of `<<NAME`); upstream PR:
pending (`PR-BC.md`).  **Left as it was**: a QUOTED terminator after a term (`1 << "EOT"`, a shift by
a string for perl) keeps the here-doc reading -- no real program writes it, and PPI's fuzzed
regression fixtures `t/data/08_regression/45_heredoc_w_paren_in_terminator` and `47_...` test the
here-doc terminator scanner on exactly that shape (`)<<~'...'`), which the full rule would leave
untested; its row stays TODO in the twin.  PCL needed no change.  Guard `Pl/t/ppi-token-rows-01.t`
(§69 row; inverse-verified); registry row §69; the checker's `term-after-term` HereDoc rule now
names §69.

---

## 70. A bare block opened by `{;` does not end its statement: the next statement is swallowed  [CONFIRMED 1.291 and PCL's branch 66e690d2]

**Minimal repro** (valid perl; perl 5.40.3 prints `after`):

```perl
{;} print "after\n";
```

**PPI structure**: ONE `Statement( Structure::Block{;} print "after\n" ; )` (on 1.291 the brace is
a Block too).  **Expected**: `Statement::Compound( {;} )` + `Statement( print ... )`.  perl reads a
`{` that starts a statement as a block unless its look-ahead finds an anonymous hash, and `{;` is
perlref's way of saying "block" (toke.c `yyl_leftcurly` under `XSTATE`); a bare block is a statement
of its own.  PPI's `_curly` blesses the statement into a Compound only when `_curly_lookahead` finds
nothing; when the look-ahead itself answers Block (the `;` at its first position) the class was
returned at once and the statement stayed plain, so its `}` did not end it.

**NOT A BUG -- the EMPTY block of task #937.**  `{}`, `{ }` and `{ # comment }` at a statement start
are an ANONYMOUS HASH for perl itself: toke.c's `XSTATE` arm skips whitespace and comments and
returns `HASHBRACK` when a `}` follows the `{` at once.  `perl -e '{} print 1'` is a syntax error
("near "} print""), and so is perl-tests/sprintf2.t lines 741-752 -- a block whose only statement
PCL commented out long ago ("PPI cannot parse hex float literals", fixed since §2), followed by a
`{` (`perl` on that region: "syntax error ... near "{""; the census row is PCL's own edit, task
#5190).  PPI's Constructor there is perl's reading; the twin's controls assert it.

**PCL's workaround**: `Pl::Parser2::_normalize_null_statements` rewrites the `;` of a statement-start
`{;` to `();` and reparses (#2701) -- for its OWN reparse (deleting the Null statement would leave
`{}`, an anonymous hash), and the rewritten `{ (); }` takes the look-ahead's fall-through, which was
always a Compound.  So PCL lowered every probed shape right (40 + 12 probes, base = tree = perl);
the rewrite STAYS.

**FIXED on PCL's PPI branch** (s543d: group BD, commit `842e6bbd` on branch `pcl-s543d`, vendored as
vendor/PPI -- a Block from the look-ahead is the same bare block as its fall-through); upstream PR:
pending (`PR-BD.md`).  Guard: the registry row §70 (inverse: it fails on 1.291 and on main's
vendored lib) and `Pl/t/ppi-token-rows-01.t` (§70 row, end to end; it passes on main too, because of
the rewrite above); the checker's `statement-not-ended` after a bare block now names §70.

---

## 71. `/PATTERN/` after a BUILTIN that takes an operand is tokenized as division (§11's builtin half)  [CONFIRMED 1.291 and PCL's branch 842e6bbd]

**Minimal repro** (valid perl; perl 5.40.3 prints `1`, then `died=yes`):

```perl
$_ = "a;b"; print /;/, "\n";
$_ = "x 25 ; # y";
eval { my $r = sin / 25 ; # / ; die "regex\n" }; print "died=", ($@ ? "yes" : "no"), "\n";
```

**PPI tokens** (1.291 and the branch before group BE): `Word(print) Operator(/) Structure(;)
Regexp::Match(/, "\n";…)` -- the `;` inside the pattern ends the statement and the closing `/` opens
a match that runs to the next `/`; on the `sin` line the `#` starts a Comment and the `die` is
commented out.  **Expected**: `Word(print) Regexp::Match(/;/)`, `Word(sin) Regexp::Match(/ 25 ; # /)`.
perl expects a TERM after a builtin that takes an operand (a list operator, a named unary, the
`when` / `while` / `until` / `for` modifiers), and there a `/` starts a match (toke.c `yyl_slash`:
`scan_pat` unless `PL_expect` is `XOPERATOR`).  PPI's `/` arm in `Token/Whitespace.pm` asked a word
list of its own (`return split if unless grep map`) and read every other builtin's `/` as a division;
the rule the `<` (§14, group AH), `x` (§66, AY) and `~~` (§21, E) arms already ask is
`PPI::Tokenizer::_term_expected`.  Two neighbours of the same question, both perl's:

* after a builtin whose operand may be left out -- `getc pop pos readline readlink readpipe shift
  undef umask`, toke.c's `UNIDOR` (`XTERMORDORDOR`) -- a `//` is the defined-or
  (`my $x = shift // 7`); after every other builtin a `//` is an empty match (`split //, $s`);
* in the filehandle slot of `print $fh LIST` (whitespace before the `/`, none after it) a `/`
  starts the list (toke.c, case `'$'`: "e.g. print $fh /.../"); `print $fh / 2` divides.

After a method name (`P->new->split / 3`, a match on 1.291 because `split` was in the list), a builtin
that takes no operand (`time / 2`) or a user's word the `/` divides -- the user word is §11.

**Impact on PCL** (probe table `scratch/s543f/p1` of batch s543f, 42 rows perl -> main -> tree):
`print /;/`, `print/x/` (the repair re-spelled it `printmmmm…/x/`), `print $fh /x/`, `sin /;/, 9`,
`print /=/ ? …` and `print // ? …` were whole-statement DROPS on main; `sin / 25 ; # / ; die` was
a SILENT WRONG (the die commented out, task #2774); `P->new->split / 3` dropped.  PCL's
`_repair_word_match` (§11) re-lexed the `when` / `while` shapes of t/op/switch.t and
t/re/pat_advanced.t and the rest of these shapes was out of its reach.

**FIXED on PCL's PPI branch** (s543f: group BE, commit `d27d0c37` on branch `pcl-s543f`, vendored as
vendor/PPI -- the `/` arm asks `_term_expected` after a Word, the `UNIDOR` words keep `//`, the
print-filehandle slot reads perl's whitespace rule; `_term_expected` learned that a Word spelled like
an operator or a quote-like operator, `x` `lt` `s` `y`, is a user's sub); upstream PR: pending
(`PR-BE.md`).  The two `while` rows of §11 pass with it.  PCL halves: `_repair_word_match` NARROWED
(no code deleted: on the branch a builtin's pattern is one Regexp::Match, so the pass now fires only
after a user word -- s543d's count 4 files / 12 fires, `when` `while` `ok`, -> 3 files / 9 fires, all `ok`: t/re/pat.t, pat_advanced.t, pat_re_eval.t); PExpr's
term walker (`_term_extent`) takes a Regexp token as a primary, so a named unary's match operand
followed by `,` or `?` lowers (`sin /;/, 9` and `lc /A/i ? …` died "term walker declined", also with
`m/…/` on main).  Guard: the registry row §71 (inverse: fails on 1.291 and on main's vendored lib),
the twins' §71 rows, `Pl/t/ppi-token-rows-01.t` (§71 rows, end to end; they fail on main).

---

## 72. `%` and a digit run where perl expects a TERM is lexed as the MODULUS: the hash `%12` (task #1680)  [CONFIRMED 1.291 and PCL's branch 842e6bbd]

**Minimal repro** (valid perl; perl 5.40.3 prints `a`):

```perl
no strict; %12 = (a => 1); print join(",", keys %12), "\n";
```

**PPI tokens**: `Operator(%) Number(12) Operator(=) …` and `Word(keys) Operator(%) Number(12)`.
**Expected**: `Symbol(%12)` both times, as `@12` is one token.  perl names a package hash with a digit
run as it names an array (`%12`, `@119797`; only `$12` is a capture variable): under `XTERM` a `%`
starts `scan_ident` and a digit run is an identifier (toke.c `yyl_percent`); after a term it is the
modulus.  PPI's `%` arm in `Token/Unknown.pm` made an Operator of every `%` that a digit follows.  The
neighbour PPI did not know either: a CAST takes a term, so `\%12`, `\*1` (the glob) and `\<STDIN>`
(a readline's value) lexed as a modulus, a multiplication and a less-than.

**Impact on PCL**: `%12 = (a => 1)` was a whole-statement DROP (#1680, the hash twin of #1650's
`@119797`); `keys %12`, `\%12`, `scalar(%12)`, `print %12`, `f(%12)` the same.

**FIXED on PCL's PPI branch** (s543f: group BF, commit `911e43a3` on branch `pcl-s543f`, vendored as
vendor/PPI -- the digit test asks `_term_expected`, the rule of the `<` `x` `~~` `/` arms: where a term
is expected `%12` is one Symbol whose name is the digit run (it ends at the last digit, as `scan_ident`
reads it: `%12x 2` is `%12 x 2`); after a term, after `time`, after a user's word (a constant, for all
PPI knows: `K %12`) and in `print $fh %12` it stays the modulus.  `_opcontext` reads a Cast as an
operand context, and `_ends_term_at` reads only the operator entries of its class table); upstream
PR: pending (`PR-BF.md`).  PCL needed no change (it lowers the Symbol as any package hash).  The first
cut let the Symbol run on over word characters, and the wide A/B found it: the binder reads a quote's
text as code for string-eval captures, and `sprintf "%02x"` in t/op/taint.t became one Symbol `%02x`,
a variable shape it rightly refuses (the transpile died) -- with the digit run it is `%02` `x`.  NOT
changed: `@1x` is one Magic on 1.291 and the branch (perl: `@1 x`), an array spelling PCL meets
nowhere (#5233: the binder refuses `@1x 2`).  Guard: the registry row §72, the twins' §72 rows, `Pl/t/transpile-test-09.t`'s #1680 row
beside #1650's.

---

## 73. A lone `_` that is not a filetest's or `stat`'s operand is lexed as the stat filehandle: `_()`, `_ => 1`, `$h{_}`, `->_`, `sort _`, `my $v = _` (task #3922)  [CONFIRMED 1.291 and PCL's branch 842e6bbd]

**Minimal repro** (valid perl; perl 5.40.3 prints `xy`, then `_`):

```perl
sub _ { "x" } print _(), "y\n";
my %h = (_ => 1); print keys %h, "\n";
```

**PPI tokens**: `Word(print) Magic(_) Structure(() Structure())` and `Magic(_) Operator(=>)`.
**Expected**: `Word(_)` both times.  perl reads `_` as a plain word (toke.c); the bareword `_` is the
stat filehandle only as the operand of a filetest, `stat` and `lstat` (op.c `ck_ftst`).  PPI makes a
lone `_` Magic everywhere but after `sub` (§31, group H), so the gettext idiom `_("text")` is a
filehandle followed by a list.

**Impact on PCL**: `_()` was a whole-statement DROP (#3922), `sort _ @l` too; `my $v = _;` (with a
`sub _`), `@h{_, "a"}` and a key read as `$h{_}` after `(_ => 1)` were SILENT WRONGS -- each `_` read the stat
cache's name `%pcl-stat-cache` (a program that wrote AND read `_ =>` / `$h{_}` was right only because
both sides were wrong the same way).

**FIXED on PCL's PPI branch** (s543f: group BG, commit `f8630d3e` on branch `pcl-s543f`, vendored as
vendor/PPI -- `Token/Word.pm`'s `__underscore_class` makes `_` Magic only after a filetest operator
(`-e _`, `-f -w _`) and after `stat` / `lstat` with or without a `(` between, and a Word everywhere
else; the fuzzed fixture `t/data/08_regression/45_heredoc_w_paren_in_terminator` opens with `_+`, perl's
bareword (`perl -MO=Deparse -e '_+1;'` prints `'_' + 1;`), and its one changed dump line is that token);
upstream PR: pending (`PR-BG.md`).  PCL needed no change: it lowers the Word as any bareword or call,
and it already forces a `sub _` into `main` as perl does.  A bare `_` VALUE with no `sub _` and no
strict (`my $v = _;`, perl `_`) now meets PCL's general bareword policy -- an unknown bareword in value
position is a call, a LOUD "Undefined subroutine &main::_" exactly as `my $v = foo;` -- where it was a
silent `%pcl-stat-cache`.  Guard: the registry row §73 (its `got` is
1.291's, which also lexed the `_` after `sub` as Magic, §31), the twins' §73 rows, `Pl/t/ppi-token-rows-01.t`
(§73 rows, end to end).

---

## 74. `%^` where perl expects a TERM -- the punctuation hash -- is lexed as `%` `^`  [CONFIRMED 1.291 and PCL's branch 842e6bbd]

**Minimal repro** (valid perl; perl 5.40.3 prints `a`, then `w`):

```perl
no strict; %^ = (a => 1); print keys %^; print "\n";
no strict; %^W = (w => 1); print keys %^W; print "\n";
```

**PPI tokens**: `Operator(%) Operator(^) Operator(=) …`, `Word(keys) Operator(%) Operator(^)`, and
`Operator(%) Operator(^) Word(W)`.  **Expected**: `Magic(%^)`, `Magic(%^W)`.  perl reads `%^` as the hash
of `$^` (the format-top name), one punctuation variable like `%-` and `%+` (§24's family), and `%^W` as
the hash of the caret variable `$^W`.  `Token/Magic.pm` kept `%^` only when the one caret hash it knew,
`%^H`, followed, and otherwise backed the `%` off to an Operator.

**Impact on PCL**: none measured -- `_repair_punct_hash_name`'s caret arm rewrote `% ^` in term position
to `%{^}`, which PCL lowers; 0 fires over the 2,053-file list (s543d), so the shape is absent from the
populations.  `%^W` was a whole-statement DROP.

**FIXED on PCL's PPI branch** (s543f: group BH, commit `72d2bd9e` on branch `pcl-s543f`, vendored as
vendor/PPI -- the `%` arm of `Token/Unknown.pm` starts a Magic `%^` only where no term has ended, and
there `Token/Magic.pm` keeps `%^` + a caret name's character as one token and `%^` alone otherwise);
upstream PR: pending (`PR-BH.md`).  PCL half: the caret arm of `Pl::Parser2::_repair_punct_hash_name`
DELETED; its magic-split arm (`N %.5e1` after a declared constant: the prototype table's) stays and now
also splits a `%^` after a declared term.  Guard: the registry row §74, the twins' §74 rows,
`Pl/t/punct-array-glob-01.t` (§74 rows, end to end).

---

## 75. A digit-named array followed by word characters is lexed as ONE token: `@1x 2` (task #5233)  [CONFIRMED 1.291 and PCL's branch 72d2bd9e]

**Minimal repro** (valid perl; perl 5.40.3 prints `11`):

```perl
no strict; @1 = (5); print @1x 2, "\n";
```

**PPI tokens**: `Word(print) Magic(@1x) Number(2)`; `@12x3` is one `Magic(@12x3)`.
**Expected**: `Magic(@1) Operator(x) Number(2)` and `Magic(@12) Operator(x) Number(3)`.  perl's
`scan_ident` reads a digit run after a sigil as the whole name and stops at the last digit (toke.c), so
`@1x 2` is the array `@1` in scalar context repeated twice; `@1::x` is a syntax error for perl (the
`::x` is a bareword after a term).  PPI's `Token/Symbol.pm` sucks every word character after the sigil
into the token and then classes a digit-led name as Magic -- the array twin of §72's `%12x`, which the
`%` arm reads right since group BF.  The capture variable `$1x` was right (`Token/Magic.pm` takes only
the digits).

**Impact on PCL**: the binder refused the transpile ("unknown variable token shape `@1x`"): `@1x 2`,
`@12x3`, `my $c = @1x2`.  No file of the four populations spells it (s543f's wide A/B); `"@1x"` in a
string was right (PCL's interpolation scanner reads the digit run).

**FIXED on PCL's PPI branch** (s543i: group BI, commit `7fd02b75` on branch `pcl-s543i`, vendored as
vendor/PPI -- `Token/Symbol.pm` keeps only the digit run of a digit-led `$` / `@` name in the token and
hands the rest back to the tokenizer, which reads the `x` after a term as the repetition); upstream
PR: pending (`PR-BI.md`).  PCL needed no change.  Guard: the registry row §75, the twins' §75 rows (six
+ eight controls), `Pl/t/transpile-test-09.t`'s §75 row beside #1680's.

## 76. `<...>` after the module name of `use` / `no` is lexed as `<` ... `>`: a word list written as a glob imports nothing (task #650)  [CONFIRMED 1.291 and PCL's branch 7fd02b75]

**Minimal repro** (valid perl; perl 5.40.3 prints `93`):

```perl
use List::Util <max sum>; print max(3, 9), sum(1, 2), "\n";
```

**PPI tokens**: `Word(use) Word(List::Util) Operator(<) Word(max) Word(sum) Operator(>) Structure(;)` --
also for `use Mod<a b>`, `no Mod <a b>`, `use Mod::Sub <a b>`, `use Mod 1.2 <a b>` (after a version) and
`use lib <./x ./y>` (there the `/` started a match).  **Expected**: `QuoteLike::Readline(<max sum>)`.  After
the module name, and after the version that may follow it, perl expects a TERM, the import list (toke.c
`S_tokenize_use` sets `PL_expect = XTERM` before it forces the name and the version), so `<` opens
`scan_inputsymbol`: `<max sum>` is `glob("max sum")`, the two words (a pattern without a wildcard is
itself; `<a>` alone reads the filehandle `a`).  PPI's `_term_expected` could not know that the word before
the `<` is a module name.  Its feature tracking (`Statement/Include.pm`) then also has to read the glob:
`use feature <say signatures>` names `say` and `signatures`.

**Impact on PCL**: LOUD -- nothing was imported and the first call died ("Undefined subroutine"):
`Pl::PExpr::_fix_ppi_glob_after_block` rebuilt the run by joining the token contents WITHOUT the
whitespace and emitted a READLINE of a filehandle named `maxsum`.  Six Rosetta programs (census B, s543q:
`use List::Util <...>`, `use builtin <...>`, `use feature <...>`); `use Mod 1.2 <a b>` and
`use lib <./x ./y>` dropped the statement.

**FIXED on PCL's PPI branch** (s543w: group BJ, commit `d20ff42c` on branch `pcl-s543w`, vendored as
vendor/PPI -- `Tokenizer::_term_expected` asks a new `_after_use_module` (the tokens before the `<` are a
word and a `use` / `no` that opens its statement, with an optional Number between), the `<` arm of
`Token/Whitespace.pm` asks it after a Number too, and `Statement/Include.pm`'s feature decomposition reads a
word-list glob); upstream PR: pending (`PR-BJ.md`).  The PCL side: none -- a Readline in an import list was
already globbed (`use Pm "x", <a b>` was right).  Guard: the registry row §76, the twins' §76 rows (seven +
six controls), `Pl/t/` rows (s543w).

## 77. A SPACED `<...>` where perl expects a term is lexed as `<` ... `>`: `[< 4 5 >]` (task #650)  [CONFIRMED 1.291 and PCL's branch 7fd02b75]

**Minimal repro** (valid perl; perl 5.40.3 prints `6 7`):

```perl
my @r = ([< 4 5 >], [< 6 7 >]); print "@{$r[1]}\n";
```

**PPI tokens**: `Structure([) Operator(<) Number(4) Number(5) Operator(>) Structure(])`; the same after
`{`, `=>`, `return`, `sort`, `?` / `:`, a binary operator (`$x . < a >`), `use Mod`, and after the block
of `map` / `grep` (`map { $_ => 1 } < a b >`).  **Expected**: `QuoteLike::Readline(< 4 5 >)`.  Where perl
expects a term, `<` opens `scan_inputsymbol` whatever character follows it (toke.c `yyl_leftpointy`: under
any expectation but XOPERATOR), and scan_inputsymbol reads to the first `>`: `< 4 5 >` is
`glob(" 4 5 ")`, the two words, and `< $s >` globs the words of `$s` (more than a filehandle name, so not
a readline).  PPI's two readline tests of the `<` arm (`_term_expected`, `_after_statement_block`) asked
for a `<...>` whose first character was not whitespace; only an older rule after `(` `;` `=` `,` and
`while` took the spaced list.

**Impact on PCL**: after `[` the statement DROPPED ("Handle single node of unknown type"; two Rosetta
programs, a table of rows); after `{`, `=>`, `return`, `?`, `not`, `and` the list was SILENTLY empty or
wrong; after a `map` / `grep` block silently empty; `sort < ./g-*.t >` dropped (#650 (b)).
`Pl::Parser2::_repair_glob_pattern_cascade` takes only one contiguous pattern, by design.

**FIXED on PCL's PPI branch** (s543w: group BK, commit `ea961bca` on branch `pcl-s543w`, vendored as
vendor/PPI -- both readline tests of the `<` arm ask one helper, `_closed_angle`: `<>`, or a `<` whose next
character is not `<`, `>` or `=`, closed by a `>` on the line; the term tests themselves are unchanged, so
after a variable, a number, a call, a subscript, a method name or a builtin that takes no operand the `<`
still compares); upstream PR: pending (`PR-BK.md`).  Over the 2,697 files of the wide list + the Rosetta
corpus the token streams of BJ + BK differ from the base in exactly the 13 Rosetta programs that hold a
word-list glob and nowhere else (s543w's token-signature A/B).  Guard: the registry row §77, the twins' §77
rows (eleven + twelve controls), `Pl/t/` rows (s543w).

## 78. An anonymous hash right after an operator (`not { ... }->{k}`, `!{ ... }`, `\{ ... }`) is built as a BLOCK (task #5508)  [CONFIRMED 1.291 and PCL's branch 7fd02b75]

**Minimal repro** (valid perl; perl 5.40.3 prints `no`):

```perl
my @l = (3, 4); print "no\n" if not { map { $_ => 1 } @l }->{5};
```

**PPI structure**: `Operator(not) Structure::Block({ map { ... } @l }) Operator(->) Structure::Subscript({5})`;
the same after `!`, `-`, `~`, `and`, `.`, `*`, a `\` cast, `defined` and `ref`.  **Expected**:
`Structure::Constructor`.  After an operator perl expects a TERM, and a `{` there is ALWAYS an anonymous hash
(toke.c `yyl_leftcurly`: under XTERM it is HASHBRACK, whatever follows; `perl -MO=Deparse -e '$w = not
{a=>1}->{a}'` prints `$w = !{'a', 1}->{'a'}`).  PPI's `Lexer::_curly` makes the `{` a Constructor only after
the operators its `%CURLY_CLASSES` names (`=` `||=` `&&=` `//=` `||` `&&` `//` `?` `:` `,` `=>` `+`) and the
words `scalar` `return` `bless` `die` `warn` `exists` `delete`; everything else after an element is a Block.
PPI's own `t/ppi_token_unknown.t` recorded the bug: its `1*{2}` / `1 % {x=>2}` fixtures said "should be
constructor".

**Impact on PCL**: LOUD where the body is not a `WORD =>` pair head: `PExpr::_block_is_hash_constructor`
re-reads such a Block as a hash by its first tokens (`!{ a => 1 }->{b}` was right), but a `map` body after
`not` / `!` was dereferenced as the map's LIST ("Not a HASH reference"; Rosetta 0493, census B).

**FIXED on PCL's PPI branch** (s543w: group BL, commit `9a7338de` on branch `pcl-s543w`, vendored as
vendor/PPI -- `_curly` makes the `{` a Constructor after any Operator but a postfix `++` / `--`, and after a
`\` cast; `%CURLY_CLASSES` learns `defined` and `ref`; a sigil cast's `{` stays its dereference block and the
`{` of `do`, `sub`, `eval`, `map`, `grep`, `sort` their block); PPI's fixture rows updated in the fix commit
under the four conjuncts (the `{$args}` fixture serves cast rows too, so its operator rows take a twin
`@hashctor3_term`); upstream PR: pending (`PR-BL.md`).  The PCL side: none; `_block_is_hash_constructor`
STAYS (it decides what PPI leaves ambiguous).  Over the 2,697-file wide list + Rosetta the structure changes
in 9 files: 0493 (the target), `ref {}` in core CPAN/Mirrors.pm (twice), `\{}` in t/perf/opcount.t, `-l{0}`
in t/base/lex.t (all perl's reading), and five t/class/*.t files where `method x { ... }` lexes `x` as the
repetition operator (a separate mis-lex in a refused `class` statement: #5601, §79 below).  Guard: the
registry row §78, the twins' §78 rows (ten + thirteen controls), `Pl/t/anon-hash-term-01.t` (s543w).

## 79. Under the class feature the name after `method` is lexed by its spelling: `method x { ... }` (task #5601)  [CONFIRMED PCL's branch 7fd02b75; 1.291 has no class feature]

**Minimal repro** (valid perl 5.38+; `use feature "class"; no warnings; class C { method x { 7 } } print
C->new->x` prints `7`):

```perl
use feature "class";
class C { method x { 1 } method y { 2 } }
```

**PPI tokens**: `Word(method) Operator(x) Structure({) ...` and `Word(method) Regexp::Transliterate(y { 2 } })`
-- the method body is swallowed.  **Expected**: `Word(method) Word(x)`, a `Statement::Sub` per method (group
AN's shape).  perl reads the word after `method` as the name, as after `sub`; PPI's
`__current_token_is_forced_word` forces the word after `sub` `package` `use` `no` only.

**Impact on PCL**: none at run time (PCL refuses `class` statements, `Pl::Parser::feature_statement_refusal`).
Found when group BL (§78) changed the class of the `{` after the mis-lexed `x` in five of perl's own
t/class/*.t files: the expect checker's brace-class kind rose by those cascades.

**FIXED on PCL's PPI branch** (s543w: group BM, commit `eca93377` on branch `pcl-s543w`, vendored as
vendor/PPI -- the word after a `method` Word is forced while the tokenizer's feature set has `class` on, not
after `->`); the feature is on from the line after its `use` (the tokenizer reads a line ahead of the lexer
that switches it on); upstream PR: pending (`PR-BM.md`).  Guard: the registry row §79, the twins' §79 rows
(one + one control).

---

## 80. In sort's indirect-object slot (`sort $by LIST`) the list's first token is lexed as after a term: `sort $by -1, 0` (task #5510)  [CONFIRMED 1.291 and PCL's branch eca93377]

**Minimal repro** (valid perl; prints `0,-1`):

```perl
my $by = sub { $b <=> $a }; print join(",", sort $by -1, 0), "\n";
```

**PPI tokens**: `Word(sort) Symbol($by) Operator(-) Number(1) ...`.  **Expected**: `Word(sort) Symbol($by)
Number(-1) ...`.  perl's `sort SUBREF LIST` is `LSTOP indirob listexpr`, and the lexer reads what follows the
scalar exactly as it does after `print $fh` (toke.c, case '$': ONE rule for every list operator that takes an
indirect object -- a sign or a dot glued to a number, a `%` / `*` / `&` glued to a name, a `/` with no space
after it start a term).  PCL's branch applied that rule (`Tokenizer::_after_scalar_filehandle`, groups N and
8955ba30) after print, printf, say, exec and system, not after sort.  On 1.291 `sort $by -1` and
`sort $by /re/` are wrong; `sort $by .5`, `sort $by %h`, `sort $by *STDOUT` are RIGHT on 1.291 and went wrong
on the branch with its term-end rule (group J: after a Symbol a term has ended), which print's slot was
exempted from and sort's was not -- the twins keep all five rows.

**Impact on PCL**: before s543x every `sort $scalar` was taken as the comparator, so `-1` came out right by
accident and `.5`, `%h`, `*STDOUT` were statement drops.  s543x's PCL half (#5510) asks the filehandle slot's
predicate (`Pl::PExpr::_sort_scalar_is_comparator` -> `_is_print_term_start`), which reads these tokens: without
this fix `sort $by .5, .2` and `sort $by %h` would have become SILENT wrongs (a concatenation, a modulo).

**FIXED on PCL's PPI branch** (s543x: group BN, commit `f687c2ae` on branch `pcl-s543x` over `eca93377`,
vendored as vendor/PPI -- `%FILEHANDLE_LISTOP` holds `sort`); the spaced operators (`sort $x - 1`, `% 2`,
`* 2`, `/ 3`), the keyword `x` and `.` before a string keep their binary reading.  **The readline half**
(group BN's second pair, commit `a8178635`): in the slot -- print's as well as sort's -- a `<` glued to an
identifier start is a readline (`print $fh <DATA>`, `sort $by <FH>`; the `<` arm of `Token/Whitespace.pm`
asks `_after_scalar_filehandle` before it takes a `<` after a Symbol for a less-than); before a `$` or a digit
it stays the less-than (`print $fh <$in>` is a perl syntax error).  `sort $by <FH>` had been right by accident
on PCL (every scalar was the comparator); `print $fh <DATA>` (DBD-SQLite's t/rt_48393 holds it) was a drop.
Not covered, as after print: a sign before a variable (`sort $by -$n`, `+1`: PPI's tokens are the same for the
spaced and the glued form -- PCL's predicate reads the whitespace, #405).  Upstream PR: pending.  Guard: the
registry row §80, the twins' §80 rows (five + eight controls, three readline rows + three controls).

---

## 81. A `/PATTERN/` right after an opening `[` is lexed as two divisions: `[ /b/g ]`, `$a[ /x/ ? 0 : 1 ]` (task #6040)  [CONFIRMED 1.291 and PCL's branch a8178635]

**Minimal repro** (valid perl; perl 5.40.3 prints `2`, then `5`):

```perl
$_ = "xbxb"; my $r = [ /b/g ]; print scalar(@$r), "\n";
$_ = "x"; my @a = (5, 6); print $a[ /x/ ? 0 : 1 ], "\n";
```

**PPI tokens**: `Structure([) Operator(/) Word(b) Operator(/) Word(g) Structure(])` and
`Structure([) Operator(/) Word(x) Operator(/) Operator(?) ...`; the same for `[ /(b)/ ]` (a List inside the
"divisions"), `map [ /(.)b/g ], LIST`, `[ //, 1 ]` (the defined-or), `[/b/]`, `[[ /a/ ]]`, and `[ /=/ ]` (a `/=`
operator and a Regexp::Match that runs to the next `/`).  **Expected**: `Structure([) Regexp::Match(/b/g)
Structure(])`.  After an opening `[` perl expects a TERM -- the first element of an anonymous array, a
subscript's index -- and there a `/` starts a match (toke.c `yyl_slash`: `scan_pat` unless `PL_expect` is
XOPERATOR).  PPI's `/` arm in `Token/Whitespace.pm` named the openers after which a match starts itself, `(` `{`
`;`, and fell through to the division after `[` (only a pattern starting with `^`, `[` or `\` came out right, by
its look at the next character).  The question it should ask is `PPI::Tokenizer::_term_expected`, which the `<`
(§14, §77), `x` (§66) and `~~` (§21) arms already ask and whose table (`_opcontext`'s `%OBVIOUS_CONTENT`)
holds `[` with `(` `{` `;`.

**Impact on PCL**: a whole-statement DROP (`Bug. Fell through. Missing case: []`, or `Handle single node of
unknown type`); PCL's `_repair_word_match` (§11) even re-spelled `[ /a/, /b/ ]` around the word `a`.  Found by
the census of the second kind's sample (pwcin/00679, a list-context match as an anonymous array given to
`map`).

**FIXED on PCL's PPI branch** (s546b: group BO, commit `3cd86dab` on the branch `pcl` over `a8178635`
(written on `pcl-s546b`; the mirror's `pcl` fast-forwarded at MERGE-READY), vendored as vendor/PPI -- the Structure arm of `/` asks `_term_expected`; a block's `}` is still decided by
`_after_statement_block`, and after a closing `]` or `)` the term has ended and the `/` divides); upstream PR:
pending.  The controls that stayed: the match after `(` `{` `,` `=>` `=` `return` `and` `or` `not` `?` `:` `+`,
in a hash subscript (`$h{ /x/ }`) and an anonymous hash (`{ /a/ => 1 }`); the division after a subscript's `]`
or `}`, a `)`, a number and a variable, also inside the brackets (`$x[1] / 2`, `$a[$i]/$b[$i]`, `$a[1] / 2 /
2`, `(8) / 2`, `$h{k} / 2 / 3`, `[ 4 / 2 ]`, `[ $x / $y / $z ]`, `$m[0][0] / 2`, `[8]->[0] / 2`).  PCL had no
repair for it, so none is deleted.  Guard: the registry row §81, the twins' §81 rows (nine + fifteen controls),
`Pl/t/ppi-token-rows-01.t` (s546b, end to end).

---

## 82. After a module VERSION in `use MODULE VERSION LIST`, a one-letter file test is lexed as a binary minus and a word: `use M 1.2 -w` (task #6661)  [CONFIRMED PCL's branch d4630fb3; 1.291 RIGHT]

**Minimal repro** (valid perl; `lib/VM.pm` prints what `VERSION` and `import` receive):

```perl
use VM 1.2 -w;        # perl 5.40.3: VERSION(1.2), import()    -- the file test of $_ (false)
use VM 1.2 -f $0;     # perl 5.40.3: VERSION(1.2), import(1)
```

**PPI tokens** (the branch): `Word(use) Word(VM) Number::Float(1.2) Operator(-) Word(w)` and `... Number::Float(1.2)
Operator(-) Word(f) Magic($0)`; the same after a v-string (`use VM v1.2.3 -w`).  **Expected** (1.291 gives it):
`Word(use) Word(VM) Number::Float(1.2) Operator(-w)` / `Operator(-f) Magic($0)`.  perl reads the version of a
`use` / `no` by itself (toke.c `S_force_version`: a number followed by white space, `;`, `{` or `}` becomes the
VERSION token), and the LIST after it is lexed from a fresh TERM position -- where `-w` is a file test, exactly
as in `use VM -w` (right on both).  The branch's term-end reading after a Number (right in `print 1.2 -w`, a
subtraction, which 1.291 lexes as the file test) has no exception for a `use` statement's version.  Two-letter
`-words` are a string either way (`use M 1.2 -setup => 1` imports `-setup`, #6644; 1.291 lexes it as one Word
`-setup`, the branch as `Operator(-) Word(setup)` -- both read right by PCL).

**Impact on PCL**: `use VM 1.2 -w` / `use VM 1.2 -e, 'a'` pass the STRING `-w` / `-e` to import (perl: the file
test's value); `use VM 1.2 -f $0` dies `Undefined subroutine &main::f called`.  Rare (found by a review probe of
#6644); the same list WITHOUT a version is right.

**No workaround: LISTED, #6661** (a PCL-side re-lex of the token after the version would be a new repair pass,
`docs/parser-review-s525.md` section 5; the PPI program is closed, `docs/ppi-fix-at-source-s527.md` 11).  The
fix belongs on the branch: inside a `use` / `no` Include, the token after the module version starts a term.
Guard: the registry rows §82 in `docs/ppi-bug-report.t` (they PASS on 1.291 and FAIL on the branch, like three
of §80's).

---

## 83. `&NAME` right behind a value is lexed as the call `&NAME`: `$x &MASK`, `$x&MASK` (task #9140)  [CONFIRMED 1.291 and PCL's branch d4630fb3]

**Minimal repro** (perl 5.40.3 prints `6`): `use constant MASK => 6; my $x = 7; my $y = $x &MASK; print "$y\n";`

**PPI**: `Symbol[$x] Symbol[&MASK]`; the same behind `]`, `}`, `)`, a number, a string, a method's name.
**Expected**: `Symbol[$x] Operator[&] Word[MASK]`.  perl (toke.c `yyl_ampersand`) reads the operator whenever
`PL_expect == XOPERATOR`.  **The exception**: behind a list operator's first scalar, with a blank between, the
scalar is the handle and the `&` starts the list (`print $fh &header();`, ExtUtils::Embed line 61; toke.c `yyl_dollar`).

**PCL**: the statement was dropped (loud).  The mirror of the call sigil of 39, and answered in the same place:
`Pl::Parser::_canonical_spaced_symbols` splits the Symbol where `_behind_value` is certain a value has ended; behind a
block, an anonymous array or a sub's name it stays PPI's call (what is left: #9260).  Registry §83, checker
`code-for-bitand`.  **For the repair to go** PPI would have to lex a `&` followed by a name as `Operator[&] Word[NAME]`
whenever a term has just ended, and keep `Symbol[&NAME]` behind a list operator's first scalar and a blank.  That a
constant's name or `do { }` has ended a term it can know only in part: a constant is known to the program, not to PPI.

---

## Possibly FIXED upstream — verify before trusting

* **`word :` in a ternary lexed as a Label** — **RESOLVED (s527d): the shape is §47 (the ternary MIDDLE operand after a named unary), fixed on PCL's branch by group S.** `Pl::PExpr::_fix_ppi_ternary_label_bug`
  exists for it, but on 1.291 six spellings (`$c ? foo : bar` at statement
  start, in a list, in a call, ALL-CAPS, with parens, without spaces) all lex
  CORRECTLY.  Either the trigger is narrower than the comment says or PPI fixed
  it; task #357 is to find the shape or drop the workaround, with a canary
  either way.

---

## How to add to this list

When PCL hits a parse problem, first check whether **PPI** mis-tokenizes it
(dump `PPI::Document->new(\$src)` and inspect the token stream) vs. whether PCL's
PExpr just interprets a correct token stream wrongly. Only the former belongs
here. Include: minimal repro, the PPI token dump, expected tokens, PPI version,
and the PCL-side workaround/affected tests.
