# Pl::InterpScan — the shared variable-reference event scanner (#237)

**Status (s426, Opus): CONSUMERS 1 AND 3 ARE WIRED.**  Consumer 1 (s382f) is
the regex-pattern interpolator, which IS #237: `_gen_interp_regex_pattern`'s
private walk is DELETED (the ruled acceptance bar) and both it and the
`_has_regex_interpolation` gate go through `Pl::InterpScan::scan(…, in_regex
=> 1)`; guard rows in `Pl/t/regex-interp-01.t`.  **Consumer 3 (s426) is
`Pl/PExpr/StringInterpolation.pm`**: `parse_interpolated_variable` is a
`scan_one` dispatcher, and the hand-rolled scanning it replaced —
`parse_braced_expression`, `parse_array_braced_interpolation`,
`parse_array_subscript`, `parse_hash_subscript`, `_parse_subscript_chain`,
the `\G` name grabs, the `$#`/`$::`/punct branches and nine brace-depth
walks — is deleted (1216 → 664 lines).  It closes divergences 3–7 below and
tasks #420 / #422 item 1; guard rows in
`Pl/t/interp-chained-subscript-01.t`.  **Consumer 2 (the rename machinery)
is NOT wired — wiring plan below; every reader of literal text, and the
design of that step: `docs/interp-readers-design-s557.md` (s557g).**

*(s382, Fable: the scanner core + intuit_more classifier + probe table —
the ruled Fable half of #237, `docs/fable-answers-s378.md` §3 = b′, split
USER s379c.)*

Design lineage: `docs/var-handling-review-s379.md` §4 (direction B — one
interpolation scanner; 26 hand-rolled scanning sites, this module is the one
copy of the answer).  Standing rule §8 applies: new interpolation behavior is
implemented in `Pl/InterpScan.pm` or not at all.

## What shipped

- `Pl/InterpScan.pm` — `scan($text, %opt)` (whole text → event list),
  `scan_one($text, $pos, %opt)` (one reference, for callers with their own
  outer loop), `intuit_more($text, $pos, %opt)` and `regcurly($text, $pos)` —
  line-faithful ports of perl 5.40.3's `S_intuit_more` (toke.c) and
  `Perl_regcurly` (regcomp.c), read from the running perl's own source.
  Event schema is documented in the module header (sigil/form/name/canon/
  span/name_span/expr_span/chain/slice/postderef).
- `escape_skip($text, $pos, %opt)` (s483c, #1621) — THE escape rule as one
  step: given a backslash at `$pos`, how many characters it hides from
  reference detection (2, or 3 for a dq-text `\cX`, whose char toke eats in
  string mode but not in a pattern).  Extracted out of `scan`'s driver loop
  (byte-identical there) for a consumer that runs its OWN narrower name scan
  and must decide "is this sigil escaped?" the same way — `Pl::VarAnnotator`'s
  quote-leaf USE scan, where an escaped `\$name` had been licensing the B-str
  raw-slot freeze.  §8 applies to the escape rule too: one definition.
- `undelimit($text, $open, $close, %opt)` (s557a, #8810) — the text of a
  delimited literal as perl reads it (toke.c scan_str), the step BEFORE any
  scan: what `scan` is given by the emission and by the binder
  (`TokenUtils::literal_section`, `interp_texts`) is this text.  `undelimit_places`
  (s557m) also says where a backslash was taken out, so a place in this text is
  a place in the SOURCE.  `VarAnnotator`'s quote-leaf scan still walks the source
  text; `escape_skip` hides the same characters there.
- `Pl/t/interp-scan-01.t` — 180 assertions, three layers over one row table:
  the PROBE TABLE re-derives every recorded verdict from the running perl at
  test time (a perl drift fails loudly), the classifier must match each
  probed verdict, and the scanner's event shapes are pinned (spans exact —
  they are the rename machinery's splice targets).  47 ms.

## The probed facts (the #237 heart)

All taken live on perl 5.40.3 (s382) and frozen into the test:

| shape in a pattern | verdict |
|---|---|
| `$x[0]` `$x[42]` `$x[89]` `$x[-1]` `$x[$i]` `$x[@foo]` | subscript |
| `$x[abc]` `$x[^a]` `$x[a-z]` `$x[\w]` `$x[\n]` `$x[-12]` | charclass |
| `$x[100]` `$x[123]` | charclass (only 1–2 digit guts are subscripts) |
| `$x{k}` `$x{'k'}` `$x{$i}` `$x{-3}` `$x{}` `$x{2x}` | subscript |
| `$x{2}` `$x{2,}` `$x{2,3}` `$x{,3}` `$x{ 2, 3 }` | quantifier (regcurly) |
| `$ar->[anything]` `$hr->{anything}` | subscript, unconditionally |
| `$m[0][abc]`, `$h2{k}{2,3}` | continuation groups ALWAYS bind — only the FIRST group is classified |
| `@x[1]` / `@x{k}` vs `@x[abc]` | slices classify like elements |
| `${x}[0]` `${x}{k}` `${ar}->@*` | braces CLOSE the reference (both modes) |
| `$x[\n@foo]` vs `$x[\n@main::zqx]` | the weigher's symbol-table hook is real: @foo known → subscript, unknown → charclass |
| `a$\|b` `(a$)` `a@-` `a@+` | literal ($ anchor rule; @+/@- never interpolate in patterns) |
| `$#x` `$$sref` `a$$` `a$"b` `$+[0]` `$+{L}` `\c$x` | all interpolate in patterns (\c does not hide a following $) |
| `$x[abc$]` | charclass AND `$]` interpolates, eating the `]` — pattern breaks |

**Correction to DECIDED s378b**: its parenthetical guessed "`$x{2}` …
perl picks the subscript".  Probed: `{2}` is a QUANTIFIER.  The passing
shapes to preserve are exactly `/$x[abc]/`, `/$x[^a]/`, `/$x{2,3}/` (plus
`{2}`-style), and the failing side is `/$a[0]/`, `/$h{k}/`, `qr/\G$_[1]/`.

`known_name` (the `gv_fetchpvn_flags` stand-in) means "is NAME a package
GLOB already known" — subs count, lexicals do NOT.  Default `sub {0}` leans
charclass by at most 90 weight; the verdict only flips on charclass-heavy
guts (the `[\n@foo]` family).  Wiring may pass an Environment-backed oracle;
`sub {0}` is an acceptable v1 with that flip family understood.

## Divergence table — scanner (= perl) vs today's consumers

The scanner follows PERL.  Each entry names a spot where an existing
consumer is narrower or wrong; the wiring session handles each by
probe-and-guard (fix) or by clamping to the event subset it consumes today.

1. **`_gen_interp_regex_pattern` (ExprToCL) — the #237 cause.**  Handles
   only `${name}`, `$name`, `->[i]`/`->{k}` chains.  Direct subscripts
   (`$_[1]`, `$a[0]`, `$h{k}`) leak into the pattern as literal text;
   `@arr`/`@{...}`/`$#x`/`$$r`/punct-magic never interpolate at all (though
   `_has_regex_interpolation` fires on `@arr`, so the array SPELLING lands
   in the pattern).  Deleting this walk in favor of
   `scan($pat, in_regex => 1, ...)` is the ruled acceptance criterion.
2. **`_interp_fixer`'s `${x}[` arms have the WRONG sigil family**
   (pre-existing, found by the s382 probes): its `@`-family arm rewrites
   `${x}[` and its `$`-family arm refuses it — but `"${m}[0]"` under strict
   dies "Global symbol $m": braces close the reference, the SCALAR is read,
   `[0]` is literal.  A rename of `$x` must rewrite `${x}[`; a rename of
   `@x` must NOT.  Fixed for free when the fixer becomes a name_span splice.
   **CLOSED s539b (#4921)** without the splice: the braced arms take no
   subscript lookahead and belong to the sigil they spell (`${x}` -> $x,
   `@{x}` -> @x); found by 1c port 4, whose binder (this scanner) held the
   `"${a}{"` uses of t/comp/parser.t that the fixer could not reach.  The
   same batch: a scalar deref with a subscript (`"$$x[0]"`) is $x's, and a
   whole `%h` in an interpolation's CODE is a use (#4822) -- the code spans
   are ONE reading, `Pl::InterpScan::code_spans`.
3. **`$$r[0]` / `@$r[0]` / `$#$r`** — perl chains/derefs
   (`$r->[0]` / slice); StringInterpolation stopped after the name, leaving
   `[0]` literal.  Probed: dq `"$$ar[0]"` prints the element.
   **CLOSED s426 by consumer 3** (task #420).
4. **`@-[0]` / `@+[0]` in dq text** — perl slices; StringInterpolation
   fell through to literal.  Probed: `"a@-[1]b"` prints the offset.
   **CLOSED s426 by consumer 3.**
5. **`${ x }` (blanks around a braced identifier)** — perl reads `$x`;
   StringInterpolation took its expression-deref path.
   **CLOSED s426 by consumer 3** (`_braced_ident` allows the blanks).
6. **`$12abc`** — perl reads `${12} . "abc"` (digit names are digits-only);
   StringInterpolation's `\w+` grabbed `$12abc` as one name.
   **CLOSED s426 by consumer 3** (`_scan_name`'s digits-only rule).
7. **`$::a::b`** — perl reads the full `$main::a::b`;
   StringInterpolation's `$::` branch stopped after one segment.
   **CLOSED s426 by consumer 3.**
8. **`$Foo::.`** — a dangling `::` is swallowed into the reference
   (probed: `"a$Foo::.b"` prints "a.b").  Scanner: span includes the `::`,
   `name`/`name_span` do not.
9. **`$$$x`** — perl reads nested deref `${${$x}}`; the scanner read pid +
   `$x`.  **CLOSED s555m (#7570)**: `_deref_event` is the ONE reader of a run
   of casts (`$$r`, `$$$r`, `@$$r`, `$#$$r`, `$${r}`, `$${ EXPR }`, `$$::r`),
   by toke.c S_scan_ident's rule: a `$` before an identifier start, a digit,
   `$`, `{` or `::` dereferences; before anything else `$$` is the pid
   (`_cast_at`).  The event is form `deref`, named after the INNERMOST scalar;
   `casts` counts the dereferences.  A braced NAME closes the reference there
   too (`"$${s}[0]"` is `$$s . "[0]"`).  A run that ends in the pid itself
   (`"$$$ "`, `"@$$|"`) dereferences `$$` since s557u (#7650): form `expr` over the
   inner `$$`.  (Its VALUE is still the pid where perl reads the variable named
   by it, empty: `${$n}` of a number, in code as well: #551.)
10. **`@x[1][0]`** — a bracket after a slice is a perl COMPILE error
    ("syntax error near ]["); scanner takes the slice and leaves `[0]`
    unconsumed.  No legal program is affected.
11. **Bracket-guts balance counting ignored quoting** (`$h{'}'}`, `join '}'`).
    **CLOSED s557u (#9084)**: `_match_bracket` still COUNTS first.  Only when
    the code it found holds the mark of a literal or a comment (a quote, a
    backtick, `/`, `#`, `<<`, a quote-like word), and not merely a simple quote
    without a bracket, `_lexed_close` reads the rest of the text with PPI's
    tokenizer and returns the first bracket TOKEN that closes; a here-doc's body
    counts as read.  Code the tokenizer cannot read keeps the counted answer.
    `"@{[ f($x) ]}"` never leaves the count.  `${'}` is a name, not a literal.
    StringInterpolation's own copy of the count is gone.
12. **Regex-mode non-goals (v1)**: `(?{...})` code blocks are scanned as
    plain text (events inside them are still emitted); `@'foo` / `$pkg'var`
    (perl-4 separator) unsupported.  Postderef `%`-forms never interpolate
    (matches perl).
    **CONTRACT (task #3856, RULED s529 -- the v1 non-goal is lifted):** in a
    pattern (`in_regex`), outside a character class, `(?#...)` up to the next
    `)` and -- with `x => 1`, the op's TRAILING /x or /xx (an inline `(?x)`
    does not count; a `use re '/x'` in scope counts -- the compiler merges it into the op's flags, ir-spec §10-reflags, task #4042) -- a `#` up to the end of the
    line are COMMENTS: no event is emitted inside them, and `comment_spans()`
    reports them for a consumer running its own name scan (VarAnnotator).
    Character-class state is TRACKED for this purpose only, with toke.c's
    S_scan_const logic (an unescaped `[` enters, `]` leaves, no `[]...]`
    refinement) and its reset after every interpolated variable (scan_const
    returns there); the intuit_more classifier is unchanged.  Every in_regex
    caller passes `x`: ExprToCL (m//, qr//, s/// pattern), Binder, VarAnnotator.

13. **White space behind the `$`** (`"$ {x}"`, `"$ x"`, `"$ $r"`) -- perl skips
    it, a `#` comment included; the scanner took the `$` for text.  **CLOSED
    s556a (#7402)**: `_scan_after_gap` reads the reference as if the gap were
    not there and puts the positions back; the event carries `gap` = [s, e).
    `ref_text($text, $ev)` is the reference's source without it (what a consumer
    compiles or asks "is it braced?"); `ungap($text)` takes every gap out for a
    consumer that only COLLECTS names, deliberately wide, with a regular
    expression of its own; the rename writes at the event's `name_span`
    (`TokenUtils::interp_uses`).  Not after `@`,
    not in a pattern (`$ ` is the anchor).  Left: `"@$ x"` is the array `@$` and
    text in perl, and here since s557u (#8400).

## The punctuation variables

(s557u; #2741 #5232 #7650 #8400)  Which single character behind a sigil is a
NAME is ONE table, `%PUNCT_NAME`, keyed by the sigil and the kind of text.  It
replaced seven places that each listed some of the characters.  Read from toke.c
5.40.3 and probed for every character: the standing table is
`tools/closed-set/interp-punct.pl` (31 characters x 2 sigils x 17 places).

| sigil | text | pattern |
|---|---|---|
| `$` | every graphic ASCII character but `{` (and the word characters, which start a name) | the same without `(` `)` and the bar: before those, and at the end, `$` is the anchor |
| `@` | `:` `$` `'` `+` `-` | `:` `$` `'` |
| `$#` | `$` `:` `+` `-` `@` | the same |

- **S_scan_const** decides whether the text is interrupted at all, **S_scan_ident**
  what the name is.  A `$` interrupts a text before anything but its end; a name
  before white space is #7402's gap.
- **A subscript binds behind every one of them**: `"$,[1]"` is an element of `@,`
  and `"$;{k}"` of `%;`.  `"$*[1]"` and `"$#[1]"` are legal where `"$*"` is not.
- **`$^`** takes one more character when it is a control character's letter,
  `[A-Z[\]^_?]`; before anything else it is a name.  So `"$^[1]"` is `$^[` and `1]`.
- **`'` and `::` behind the sigil** start a name of package main when an
  identifier follows (`"$'xy"` is `$main::xy`); else `$'` is the POSTMATCH.
- **`$$`** is a cast when a name, a digit, `$`, `{` or `::` follows, else the pid.
- The scalars perl names but gives no meaning (`$}`, `$^B`, ...) are owned by the
  runtime like the arrays and hashes of #506: a read nobody declared is a dead file.
- Compiled as a TOKEN, never as source text: PPI cannot read `$}` or `@$` in code.


## Wiring plan (the Opus half)

Recommended order — regex consumer first (it IS #237 and carries the ruled
guard rows), then the rename machinery, then StringInterpolation:

1. **Regex — DONE s382f.**  `_gen_interp_regex_pattern` is a `scan($pattern,
   in_regex => 1)` consumer: literal text between the events is copied
   VERBATIM (regex escapes must reach cl-ppcre unprocessed — the one way
   pattern text differs from dq text), and each event becomes a CLForm.
   *How each event lowers* was the design choice: rather than a second
   lowering table (`$x[i]` → p-aref, `$h{k}` → p-gethash, `@a` → join, `$#a`
   → …, `$$r` → …, `${EXPR}` → …) drifting beside the dq/code one, the
   consumer **compiles the reference's own source text as code** through the
   ordinary expression pipeline (`_compile_ref_text_form`, the move
   `_gen_interp_replacement` and `StringInterpolation::_parse_postfix_deref`
   already make), and joins `@`-sigil results with `$"` exactly as
   `gen_string_concat` does.  One shape is fast-pathed to its atom without a
   sub-parse — a plain unqualified non-magic scalar with no chain — which is
   both the common case and byte-identical to the old walk.  A reference the
   pipeline cannot read DIES (rule 12: it would otherwise become literal
   pattern text, a wrong value the match consumes); zero events on the
   corpus, the perl-tests sweep, or the Pl/t gate.
   `_has_regex_interpolation` became the same scan (behind a `[\$\@]`
   pre-filter), because a narrower gate silently un-did the consumer: the old
   predicate matched only `$name`/`@name`/`${`, so `/$1/`, `/$#a/`, `/$$/`,
   `/\Q$^O\E/` and the punctuation magics stayed literal where perl
   interpolates.  The s/// REPLACEMENT keeps the legacy predicate — it is dq
   text, not a pattern, and a bare `$1$2` replacement is better served by the
   runtime's native backref substitution than by a per-match lambda; widening
   that gate is its own measured change.
   Corpus reach (`tools/corpus-diff.pl`): 2 of 111 files — `qr.t`
   (`s/${qr||}/`, now the expr-form deref perl reads) and `sprintf.t`
   (`\Q$^O\E`).  `lib/**` + `cl/pack-impl.pl` emission byte-identical, so the
   checked-in artifacts did not need regenerating.  Compile time 91.4 s vs
   94.5 s at HEAD over the corpus (no regression).
2. **Rename machinery**: `_interp_canon`/`_interp_names` become filters
   over event `canon`/`name`; `_interp_fixer`'s ten substitution regexes
   become `name_span` splices (killing the backslash-parity/`(?!::)` bug
   class and fixing divergence 2); then `%canon_pat` in
   `_block_captures_name`, `ExprToCL2::_string_literal_form`, and
   VarAnnotator's three quote scans.  Gate per port: corpus-diff
   byte-identical + Pl/t gate (+ sweep when `lib/` shims are reachable).
   **Status (s548d, #6151): `_interp_canon` is DELETED** -- the block-package
   requalifier's candidates in interpolating text are the binder's refs at the
   token (`Binder::use_canons`, the event `canon`), and `_interp_fixer`'s `@`
   element and `%` arms skip a deref's name by the scanner's events; its
   private regex had named `%r` for `"$$r{k}"`.  **(s555r, #7641): what a name
   before a `[` or `{` READS is the scanner's canon, in every arm**
   (`Parser2::_name_reads`, offset of the name => canon; a pattern's section
   scanned `in_regex`, code spans and an s///e replacement included): in a
   PATTERN `$D[\\/]` / `$D{2}` read the scalar, so the rename of `$D` rewrites
   them and that of `@D` / `%D` does not.  **(s557m, #388 consumer 2:
   DONE for the rename.)**  `TokenUtils::interp_uses($token)` is THE answer to
   "which variables does this literal use, and where does each name stand":
   `[AT, LENGTH, CANON, VIA]` per use in the token's source, from `scan`'s
   events (text, pattern) and from the tokens of the fragment (code: a `\` is
   the reference operator there, a bare `%h` is a hash, `'$n'` is text).  The
   binder's refs (`Binder::_interp_refs`) and the rename
   (`Parser2::_interp_renamed`, a splice at the places) are its two readers, so
   they cannot disagree; the third result is code PPI could not read, and a rename
   of a name it spells dies.  `_interp_fixer` (ten regexes), `_name_reads`,
   `_rename_hash_in_code`, `_interp_names` and `_interp_token_text` are deleted.
   `_rewrite_var_uses` ends by asking the binder for a use it did not reach.
   Still with a scan of their own: VarAnnotator's quote leaf, and the readers
   `docs/interp-readers-design-s557.md` lists for steps 2 and later.
3. **StringInterpolation — DONE s426.**  `parse_interpolated_variable` is a
   `scan_one` dispatcher over (sigil, form, chain); the node BUILDING and the
   case-mod/literal outer loop stayed.  Four shapes are built as leaf tokens
   because WHICH token PPI would have made is the only thing left to decide
   (`$name`/`${name}` → Symbol, `$1`/`$$` → Symbol, `$!`/`$^X`/`${1}` →
   Magic, `$#name`/`$#-` → ArrayIndex); one shape is the element/slice
   accessor (`a_acc`/`h_acc`/`slice_*`, exactly one bracket group on a NAME);
   everything else — every deref base, every braced EXPRESSION, a second
   group, an explicit arrow — is **compiled from the reference's own source
   text** through the ordinary expression pipeline, the move
   `_parse_postfix_deref` and consumer 1's `_compile_ref_text_form` already
   made.  That last arm IS the fix: the old scanner had no way to continue
   past a deref, so `"$$r[1]"` printed `ARRAY(0x…)[1]`.
   Two scanner facts were probed and added while wiring (s426, perl 5.40.3):
   a braced **EXPRESSION** does not close the reference (`"${$r}[1]"` is 20,
   `"@{$r}[1]"` is 20, `"@{$hr}{'a','b'}"` is a hash slice, `"${\ $x}[0]"`
   dies *because it took the group*) though a braced **NAME** does; and
   `@{^NAME}` is the magic array of that name, like `${^NAME}` (which is
   what made `"@{^CAPTURE}"` a whole-statement DROP — task #422 item 1).
   `$#-` / `$#+` gained their scanner arm (#417 had them only in the
   consumer).
   Corpus reach (`tools/corpus-diff.pl`): **0 of 111 files** — the port is
   emission-identical on everything perl-tests exercises.  What DID move is
   the emitter half of #420, below.
   *Residue:* the `@{ EXPR }` arm still runs `unescape_string` on the block
   text and the `${ EXPR }` arm still does not — the asymmetry the two old
   builders had, preserved deliberately rather than changed unmeasured.

Cache note for every wiring commit that changes emission: bump
`*pcl-cache-generation*`.

**The s/// replacement has a second reader, and it is asked for permission
(s556a, #8331).**  A replacement that names only `$1`..`$N` is not interpolated
at compile time: the runtime's `perl-to-ppcre-replacement` finds the references
in the text AFTER its escapes are processed.  It misread `$2\x{31}` (as `$21`)
and `\$1` (as a reference).  `ExprToCL::_template_reads_right` compares its
reading with `scan`'s over the source text, and every replacement on which they
differ goes to the dq path.

## Residue after consumer 1 (s382f)

- **`postderef_qq` in pattern mode: DONE (s543m, #5351).**  Perl interpolates
  a postfix deref in a pattern under the feature (`use v5.24; my $r = \"b";
  "abc" =~ s/$r->$*/X/` substitutes).  Both pattern lowerings (the plain
  `_gen_interp_regex_pattern` and the `\Q` path `_regex_case_mod_pattern`)
  take their events from ONE call, `ExprToCL::_pattern_events`, which passes
  `postderef_qq => postderef_qq_active_for(<the op's token>)` to
  `scan(in_regex => 1)`; `_interp_ref_form` joins a `->@` form with `$"`.
  Without the feature the arrow stays pattern text, as before.
- **The feature reader is ONE function (s543k, #5252)**:
  `StringInterpolation::postderef_qq_active_for($tok)`.  The s/// REPLACEMENT
  is compiled through a manufactured `"…"` token with no position, so
  `parse_interpolated_string` takes the s/// token as its ORIGIN (s557a,
  #8810: the text is raw, a `\"` in it is the text's own escape); `VarAnnotator::_tw_scan_quote_leaf` passes the reader's answer
  to `scan_one(postderef_qq => …)` and reads a postderef event as a
  dereference of its base; a string eval's site sends it as the pseudo-feature
  `postderef_qq`, which the eval text's document level answers
  (`$SITE_POSTDEREF_QQ`).
- **`${^TAINT}` reads undef, perl reads 0** — a pre-existing *runtime value*
  divergence (visible in plain code and dq text too), newly visible in
  patterns because the caret-brace magic now interpolates there.  Task #293.
- Divergences 3–11 of the table above are the dq side's, untouched by this
  consumer; they belong to wiring step 3.
- **Where a NAME ends is the unit's source regime (s543y, #5470).**  One
  predicate, `_idc` (exported to the consumers that run their own narrower
  scans as `ident_char_rx`): ASCII `\w` without `use utf8` (a byte >= 0x80 ends
  the name, as in toke.c), XID_Continue within `\w` with it; `local
  $Pl::InterpScan::UTF8_SOURCE`, set by `Pl::Parser2::parse` from the same
  `use utf8` statement test that decides the source decode.  Asked by every
  name scan here, VarAnnotator's quote-leaf USE scan, and, while it had regexes
  of its own, the rename side (their `\b` had read a high byte as a word
  character, so a rename never reached `"$q²"`).  A lone
  Latin-1 graphic byte in braces (`"${\xE9}"`) is still a one-character name
  (toke.c's VALID_LEN_ONE_IDENT).  Residue: `use utf8` is FILE-wide (a `no utf8`
  block is read decoded: the standing approximation, #2192), and an eval text
  is under `use utf8` when it says so OR its SITE does (s543y, #5645: the site's
  pseudo-feature `utf8`; `evalbytes` does not hand it over).

## Task state

#237 remains in_progress: the Fable half and consumer 1 (the #237 cause) are
done, consumers 2–3 are not.  #286 (intuit_curly) is NOT folded in (ruled) —
the classifier lives at module level precisely so a future #286 can sit
beside it.
