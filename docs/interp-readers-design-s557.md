# Who reads the text of a literal (#8536; design, s557g, 2027-01-01)

Read on the code of MAIN-READY-206 (`31744bcf0`, v2-26050).  A design: nothing under `Pl/`, `cl/` or `lib/` changed.  Line numbers are of that commit.
The scanner and its contract: `docs/interp-scan.md`.

## 0. The answer in short

- **69 readers.  15 ask the scanner for everything they need; 54 read by rules of their own** (46 at compile time, 8 at run time).
- **The 54 are not 54 chances to be wrong.**  17 ask "might this text name X?" and answer too often on purpose; 30 read escapes, delimiters or structure, most of them
  the only reader of their question.  Five ask only "does it interpolate?".  Two must find the EXACT place of a name: the rename (C1) and VarAnnotator's quote scan (C2).
- **The silent wrongs sit in one reader, the rename** (`Parser2::_interp_fixer`).  It applies the rule of text ("a backslash hides the sigil", "`%h` is no variable") to code.
  Two of its four silent shapes are ordinary: #9080 `s/(\w)/lk(\%m,$1)/ge` and #9085 `s/X/join ",", sort keys %h/e`, both with a file-level `my` used inside a sub.
- **Structure for that reader, long tail for the rest.**  The change is small: one function that gives the variables of a token WITH THEIR PLACES, read as the binder reads.
  A 38-line prototype reproduces the rename on 18,611 of 18,616 pairs (token, name); the five others are the rename being wrong.  Section 4.
- Of the cluster's 20 pending tasks, **one is a second reader** (#8811).  Seven already equal perl, seven are gaps of the scanner or its tables, five are what the found
  code is compiled into.  The structural step therefore closes new tasks (#9080 #9081 #9082 #9085), not old ones.  The second reader's old tasks were filed under
  `lexical-cell-identity` and fixed one shape at a time: #1919 #4822 #4921 #5470 #6151 #7402 #7641 all changed `_interp_fixer`.

## 1. The readers

"Asks" = every question about the literal goes to `Pl::InterpScan`.  "Own" = a regex or a character walk of its own.  "Unknown text" = what it does with a shape it does not know.

### 1a. Ask the scanner (15)

| reader | line | what for |
|---|---|---|
| `StringInterpolation::parse_interpolated_variable` | 232 | one reference, to nodes (`scan_one`) |
| `ExprToCL::_has_regex_interpolation` | 1164 | does a pattern interpolate |
| `ExprToCL::_replacement_interpolates` | 1205 | the same for a replacement |
| `ExprToCL::_regex_case_mod_pattern`, `_pattern_events`, `_gen_interp_regex_pattern` | 1259-1415 | the pieces of a pattern |
| `ExprToCL::_named_char_pattern` | 1075 | comments of a pattern; then its own walk for `\N{` |
| `ExprToCL::_template_reads_right` | 7364 | may the run time read `$1` in this replacement |
| `Binder::interp_names`, `_code_refs` | 681, 721 | the variables a literal uses: **the best reading there is**, without places |
| `TokenUtils::interp_texts`, `interp_reads` | 1173, 1055 | the texts of a token and their kind: text, pattern, code |
| `TokenUtils::_literal_end` (with `is_literal_text`, `literal_value`) | 1006 | is the literal constant |
| `Parser2::_name_reads` and its two helpers | 4982 | which variable `$x[` names, WITH places; only for the rename's bracket arm |
| `Parser2::_rename_hash_in_code` | 5044 | whole hashes inside code spans |
| `Parser2::_fix_lexsub_interp` | 6818 | a lexical sub called in a code span |
| `Parser2::_scan_pkg_global_spellings` | 4333 | `$Pkg::x` in a literal; reads the SOURCE text, never as a pattern |
| `VarAnnotator::_append_interp`, `_tw_code_uses` | 205, 2572 | `.=` of a literal; uses in a code span (scans code as if it were text) |
| `IncDirs` | 165 | `use lib "$dir/..."` |

### 1b. Own rules, compile time (46)

**The exact place of a name (2).**  A wrong answer changes the program.

| # | reader | line | looks for | unknown text |
|---|---|---|---|---|
| C1 | `Parser2::_interp_fixer` (run by `_fix_interp_token`, `_rename_binding_use`, `_rename_use_token`) | 4878 | ten substitutions: the old name behind `$ @ $# ${ @{` and no backslash | **silent**: the use keeps the old name.  Only the `state` rename checks (`_rename_binding_use` dies) |
| C2 | `VarAnnotator::_tw_scan_quote_leaf` | 2465 | half scanner, half own: name, subscript, arrow, `@{` | safe: a wider match only freezes the variable |

**Does it interpolate at all (5).**  Five copies of one question: `TokenUtils::is_string` (45, the test twice), `PExpr::parse` for `<...>` (1036) and for a here-doc (1165),
`PExpr::_make_command_node` (7492), `Parser2::_regex_pattern_interpolates` (15627).  Too wide is safe (the parser then finds no variable).  None was found too narrow.

**Might it name X (17).**  A yes blocks an optimization or a hoist, so too wide costs speed only: `Parser2::_interp_names` (10633, **dead**: it fills `{disq}` and `{interp}`,
which nobody reads), `_index_token` with `_text_uses` (5206), `_eval_operand_may_name` (6324), `_symbol_confined_to` (6534), `_local_rhs_reads_operand` (8646), `_reads_name_rx` (16868),
`_hoist_reads_rx` (18175), `_goto_hoist_decls` (18117); `Binder::text_uses_in` (1116), `captures_name` (1468); `VarAnnotator::_fh_decl_denial` (1151), `_text_deref_bases` (1196),
`_tw_region_facts` (1336), `_arr_alias_list` (1829); `Parser::_vars_in_interpolated_text` (5936; of a here-doc it reads only the opener), `text_refs_let_bound` (9596);
`Stmt::text_mentions` with `mentions_goto` (133).

**Escapes, delimiters, structure (22).**

| reader | line | looks for | unknown text |
|---|---|---|---|
| `Parser::_preprocess_source` (s557u: two narrow rewrites left) | 312 | hex floats, `sub x'y`, `for my TYPE $x`, `CORE::my` in the RAW SOURCE | **silent**: rewrites any literal it does not step over (#9083) |
| `Parser::_source_says_use_utf8`, `_canonical_spaced_symbols` | 297, 462 | `use utf8`; `$ x` | passes |
| `Parser::word_list_glob_words`, `_literal_list_items`, `eval_text_sub_facts`, `_regex_gap_hits` | 822, 10368, 11667, 12675 | words of a list, subs in an eval text, `(?{` and verbs | passes |
| `PExpr::_command_body` | 7466 | the text between backticks | takes it as it stands |
| `StringInterpolation::parse_interpolated_string` | 51 | the literal runs and `\U \L \Q \E` between references | takes it as text |
| `StringInterpolation::_parse_postfix_deref` | 680 | `->@*`, `->@[`; counts brackets beside the scanner's `_scan_postderef` | text |
| `StringInterpolation::_escaped_delims`, `_interp_hash_key` | 308, 557 | delimiters of `qq`; is a key a bareword | passes |
| `ExprToCL::_parse_regex_content` | 1102 | the sections of a pattern token | -- |
| `ExprToCL::_replacement_case_shifts`, `_regex_has_case_escape`, `_rx_case_literal`, `_apply_case_escapes` | 1226, 1286, 1301, 7907 | `\U \L \Q \E`: four readers | passes |
| `ExprToCL::_take_dq_escape` (with `_process_dq_escape`) | 7309 | THE escape table | passes |
| `ExprToCL::_unescape_subst_replacement` (with `_subst_backref_digit`, `_subst_backrefs_to_dollars`) | 7332 | `\1` in a replacement | passes |
| `ExprToCL::_expand_tr_escapes` | 7684 | escapes of a `tr` list, in `tr'...'` too (#8811) | passes |
| `ExprToCL::_splice_interp_heredocs` | 7522 | `<<E` inside a code span; finds one in a here-doc body too | loud |
| `RegexTier::tier` | 166 | which engine | the full engine |

### 1c. Own rules, run time (8)

One looks for a VARIABLE: `perl-to-ppcre-replacement` (`cl/pcl-runtime.lisp` 52285), `$N` in a replacement; since s556a it is asked only when `_template_reads_right` said the two
readings agree.  The other seven read data that perl too reads at run time: the `tr` list (52596), PCL's own escape notation (`%p-esc-decode`, 9157), the glob family
(31967-32123), `%p-literal-of-regex-text` (39493), the pattern rewriters (`%pcl-*`, 48015-51240), `sprintf` formats (11045-11265), `%p-subst-apply` (52520).
`lib/` has no reader of literal text.

## 2. Where they disagree

156 small programs (and the reproducers of 20 open tasks), perl 5.40.3 beside PCL, aimed at the groups of section 1.  The disagreements that are about READING:

| # | program (a file-level `my` used in a sub) | perl | PCL | reader | |
|---|---|---|---|---|---|
| 1 | `s/(\w)/lk(\%m,$1)/ge`, `"${\$c}"`, `"@{[ f(\@l) ]}"` | the values | empty | C1 | silent, **ordinary** #9080 |
| 2 | `s/X/join ",", sort keys %h/e` | `a,b` | empty | C1 | silent, **ordinary** #9085 |
| 3 | a here-doc block over two lines, `sort keys %h` on the second | `a,b` | empty | C1 | silent, rare #9081 |
| 4 | `"@{[ join '$n', 1, $n ]}"` | `1$n3` | `1$n__file__03` | C1 | silent, rare #9082 |
| 5 | `"@{[ $foo {'aap'} ]}"` (white space before the key) | the element | empty | C1 | silent, rare; in #9080 (met in `perl-tests/lex.t`) |
| 6 | `qq$v=\$n$` (a sigil as delimiter), with `state` | the value | the transpile dies | C1 | loud, rare; in #9080 |
| 7 | `qq{the sub doesn't exist}`, `/sub doesn't/` | the text | `doesn::t` | source pass | silent, rare #9083 |
| 8 | `"for my Dog $x"` in any literal | the text | `for my $x` | source pass | silent, rare #9083 |
| 9 | `0x1p3` in a here-doc | the text | `8` | source pass | silent, rare #9083 |
| 10 | a here-doc inside `@{[ ]}` whose body holds `<<F` | the text | statement dropped | `_splice_interp_heredocs` | loud, rare; not filed |
| 11 | `"@{[ join '{', 1, 2 ]}"`, `join '}'`, `# a brace }` | the value | text / dies / cut short | **the scanner itself** | silent or loud, rare #9084 |

Eleven shapes, nine silent, **two ordinary**.  With `state` instead of `my`, 1 to 3 are loud: that rename checks itself.
The optimizer's wide scans gave nothing: 22 programs aimed at them (loops that write in string code, closures, `s///e`, patterns with `@`, replacement data holding `$1`) equal perl.

**How ordinary are 1 and 2?**  The SHAPES are in held code: `\@values` in the code of an `s///ge` in String::Sprintf (line 34), a whole hash there in File::Stubb (`Render.pm` 217, 461).
In both the variable belongs to the sub, so nothing is renamed and both are right today.  No held program was found that is wrong; one file-level `my` makes it so.

## 3. The tasks of the cluster on this list

| class | open tasks |
|---|---|
| a second reader | #8811 (`_expand_tr_escapes`); new #9080 #9081 #9082 #9085 (C1), #9083 (the source pass) |
| the scanner's or its tables' own gap | #1971 (`$#a->[0]`), #2741 #5232 #7650 #8400 (punctuation variables), #3635 (stash element), #5640 (`$x::`); new #9084 |
| found right, compiled wrong | #382 #415 #1694 #7015 (statements inside a block), #6639 (list context of a block in a pattern) |
| equal perl today; read the other shapes, then close | #444 #575 #693 #1596 #3698 #5580 #7623; also #2014 of `lexical-cell-identity` |
| design and records | #237 (in progress), #388 (consumers 2 and 3: consumer 3 is done, 2 is step 1 here) |

## 4. The change

**STEPS 0 AND 1 ARE BUILT (s557m, v2-26300); "What was built" at the end of this section says what differs from the plan.**

**What the scanner side lacks is the PLACE.**  The binder knows every variable a literal uses, in text, pattern and code, at any depth, and returns names.  The rename needs to write at
them, so it looks for them again.  `_name_reads` already gives places, but reads code as text, and serves one of the ten arms.

**`TokenUtils::interp_uses(TOKEN)`** returns `[at, length, canon]` per variable: the place of the NAME (without sigil or braces) in the token's own source (`content`; for a here-doc
its joined lines).  It is `interp_reads` with offsets kept, and is built from what exists:

1. the texts and kinds are `interp_texts`; `undelimit` gets a second form that also returns the map from read text to source text (a dropped backslash shifts what follows);
2. a text or pattern: the events of `InterpScan::scan`, `name_span` through the map; each `code_spans` piece goes to 3;
3. code: `fragment_doc`, token by token: a Symbol is a use by `_sym_canon`, `$#a` and `${x}` as in the binder, a quote token inside goes back to 1, a `'...'` gives nothing.

Code that PPI cannot read returns "not read", never an empty list; the caller dies or declines (rule 12).
`Binder::interp_names` then takes its names from the same list, so **binder and rename cannot disagree**: a use the binder has is a place the rename writes.

**Measured with a prototype** (`scratch`, 38 lines, not kept): every interpolating token x every sigiled word in it, the new text by places beside the text `_interp_fixer` makes.

| population | files | tokens | pairs | equal |
|---|---|---|---|---|
| `lib`, everyday | 111 | 855 | 759 | 759 |
| `perl-tests` | 111 | 3,147 | 3,998 | 3,996 (`lex.t`: shape 5) |
| Rosetta | 644 | 786 | 1,003 | 1,003 |
| CPAN-R1 to R4 `.pm` under 150 kB | 1,609 | 11,744 | 12,856 | 12,853 (shapes 1 and 2) |

No token was "not read".  Against a file with five known disagreements it reported all five.  All tokens together: 2.5 s by places, 2.3 s by the ten regexes; the compiler
asks only for tokens the use index names, so the cost of step 1 is not known to matter and is to be measured on the corpus compile.

### Steps

| step | moves | closes | bar |
|---|---|---|---|
| 0 | delete `_interp_names` and the facts `{disq}`, `{interp}` (dead) | -- | corpus-diff IDENTICAL |
| **1** | C1 onto `interp_uses`; `_name_reads` (3 subs) and `_rename_hash_in_code` go: 167 lines out | #9080 #9081 #9082 #9085, consumer 2 of #388 | corpus-diff: IDENTICAL, or only the shapes of section 2 |
| 2 | **BUILT in part (s557u, below)** the source pass: each of its four rewrites on the PPI branch, or on tokens after PPI | #9083 | corpus-diff IDENTICAL |
| 3 | the five "does it interpolate" gates onto one `TokenUtils::interpolates` | none | corpus-diff IDENTICAL |
| 4 | C2 and `_tw_code_uses` onto `interp_uses` | none | diffs only where a freeze is lifted; the generated code may get faster |

Steps 3 and 4 close no task.  They are worth doing when someone is in those files, not as a batch.  The 17 wide readers stay: a wrong yes is harmless, and an exact answer costs a parse.

### Step 1, far enough for a brief

- **Commit a (the move).**  `interp_uses` in `Pl/PExpr/TokenUtils.pm`, the mapped `undelimit` in `Pl/InterpScan.pm`.  `_fix_interp_token($t, CANON, NEWBARE, $skip)` splices the
  places of CANON from right to left; a here-doc is joined, spliced, and split back into lines.  Callers: 3969, 5287, 6992, 10227, 10591; `_fix_lexsub_interp` (6717) renames a sub
  and keeps its own way.  `$skip` is still asked only about a token that has a hit (#184).
- **Commit b (the check).**  `_rewrite_var_uses` gets the check `_rename_binding_use` has: a token the binder holds as a use of this binding and the splice did not change DIES.
  That turns any shape still missed from silent to loud.  It needs the sweep: it can refuse a file that passes today.
- **Rows** (each fails on the base): shapes 1 to 6 as a program, 1 and 2 in a module and with `state`, `"$x$x"` (#1919), `"100%h"` unchanged (#4822), `"$$x[0]"` (#4921),
  `m{^$D[\\/]}` (#7641), `"$x::y"` and `"${x}::y"`, an escaped `\$x` in text, `\\$x`.
- **What a wrong build breaks**: `"\$x"` in TEXT must stay; `_resync_quote_sections` after every splice (#1921); a name inside `(?#...)` or an `/x` comment is no use.
- Ladder: a name-resolution change, so the full sweep is the gate; generation bump and the three artifacts only if corpus-diff shows a diff.

### The guard

None exists: `Pl/t/interp-scan-01.t` and its five siblings check answers, and the rule of `interp-scan.md` ("in `Pl/InterpScan.pm` or not at all") is prose.  The model is
`Pl/t/bareword-one-answerer-01.t`.  **`Pl/t/interp-one-reader-01.t`**, with step 1:

- part 1, the answers: `interp_uses` on a table of tokens, and for each token the names equal to `Binder::interp_names`;
- part 2, no new reader: a line of `Pl/` outside `InterpScan.pm` that holds the lookbehind "no backslash before" is counted per file, and the count may only fall.
  Today 18 lines (`Parser2` 11, `Parser` 4, `TokenUtils` 2, `PExpr` 1); after steps 0 and 1, 8.

That lookbehind is the mark of a reader that decides "is this sigil escaped?", which is where both ordinary wrongs came from.  The guard does NOT see a wide reader
(`\Q$name\E`), a character walk, or anything in `cl/`.  A test for every regex with a sigil in it was tried: 151 lines in 11 files, most of them about symbols and not literals.

### What was built (s557m)

- Step 0 also took the fact `{family}`: it was written and never read, like the other two.
- `interp_uses(TOKEN)` returns `([AT, LENGTH, CANON, VIA] ..., UNREAD)`.  UNREAD is the text of code PPI could not read.  The binder counts it (`unread=` in its log row); the
  rename dies only when that text spells the name it is renaming.  The uses are kept on the token, keyed by its source.
- The binder has no reader of its own left: `Binder::interp_names` became `TokenUtils::text_reads`, and a signature's default and a text a string eval may compile go through
  `code_uses`, the same walk over a fragment.  The map from read text to source is `InterpScan::undelimit_places`.
- All callers of the rename go through `Parser2::_interp_renamed` (the new text) and `_set_interp_source` (write it back: a here-doc's lines, a quote's sections).
- The name of `"$x::."` takes its colons (#5640's reading): the rename no longer writes into it, and a renamed `$x` leaves `$x::` alone (the lowering still reads `$x` where no rename runs: #5640 stays open).
- The check of commit b is `_assert_uses_met`; it asks the binder that already holds the statements and never builds one.
- The guard compares with the binder's refs, not with `interp_names`, which is gone.  A section (part 2) proves the check by taking the splice away.
- Measured inside the compiler, one pair per token and binding really renamed: the old rename run beside the new one at every rename the compiler makes, 3,269 files: 
  1,495 programs (`perl-tests`, perl's `t/`, everyday, shapes, Rosetta) 681 pairs, 1,774 modules (`lib`, CPAN-R1 to R4, `--module`) 853 pairs; **all 1,534 equal**, and the emission of every file identical.  The five pairs where the prototype and the regexes differed are names these files never rename; the shapes themselves are in the rows

## 5. The rest is a long tail: three fixes worth doing

**ALL THREE ARE BUILT (s557u, v2-26850)**; `docs/interp-scan.md` (divergence 11, "The punctuation variables") has the rules.

1. **#9084**, brackets inside quotes and comments: one function (`_match_bracket`), and the next wrong it makes will be loud or silent by chance.
2. **The punctuation variables in one table** (#2741 #5232 #7650 #8400): which character after `$` or `@` is a name, per text kind, read from toke.c as the closed set it is.
3. **#6639**, a comma list inside a block in a PATTERN gets scalar context: silent, and the same block in a string is right, so the working path exists.

For 3 the pattern needed no other path: `ExprToCL::_compile_ref_text_form`, which compiles a pattern's variable, never ran the context pass over the code it had parsed, so
every call inside read its default.  One call (`annotate_contexts`) for the pattern, one for an s/// replacement, which had the same hole.

### Step 2, the source pass (s557u)

| rewrite | now | what is left |
|---|---|---|
| hex float `0x1.8p-1` | one Number token to PPI; `_decimal_hex_floats` writes the decimal (inside `_canonical_spaced_symbols`) | nothing |
| `for my TYPE $x`, `CORE::my` | tokens (`_canonical_spellings`, an arm of the existing spelling pass); the document is read again, its statements were built wrong | nothing |
| `sub a'b` | the same | a first part that is a quote-like operator or `x` (`sub x'y`): PPI reads a quote |
| binary and octal float `0b1.1p0`, `010.1p0` | still the source | PPI splits them into several tokens |

What PPI would have to read for the two that stay is written in #9083.

## 6. What was not measured

- No sweep, no corpus-diff, no build of PCL with `interp_uses` in it.  The prototype compares two texts per token; it did not run inside the compiler, and it asks per name, not per binding.
- The prototype compared with every sigiled word of a token.  It did not count how many of those variables the compiler really renames.
- The 17 wide readers were tried as a group; not each has its own program.  `_eval_operand_may_name`, `_fh_decl_denial`, `_arr_alias_list` and `RegexTier::tier` have none.
- The seven run-time readers of patterns, globs and `sprintf` were listed, not compared with perl: the closed-set tables do that.
- Rarity was read by searches over the sample corpora, not by running them; the CPAN-X corpora were not searched.
- The reader list comes from reading every regex of `Pl/` with a sigil, a backslash or a bracket in it; a reader that uses only `index` or `substr` can be missing.
