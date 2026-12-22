<!-- the output of `perl tools/v2-census.pl --jobs 2`, taken 2026-12-22 on 8b9794fa (MAIN-READY-154); recorded by s553w, not edited -->
# v2 census — Tue Dec 22 19:14:26 2026

Corpus: 111 files.  Pipeline: **111 v2-native**, 0 gated to v1.

## Whole-file gates (T-A worklist)

| n | gate | files |
|---|------|-------|

## Expressions and the statement seam

Totals: **20160 expressions** through the one generator, **649 seam statements** (v1's statement layer, whole).

### Statement seam (the E5.3 port worklist)

| n | statement kind |
|---|----------------|
| 230 | `Include:use` |
| 146 | `Scheduled:BEGIN` |
| 124 | `Include:no` |
| 89 | `Sub:sub` |
| 34 | `Include:require` |
| 11 | `Break:return` |
| 4 | `End:__END__` |
| 3 | `Data:__DATA__` |
| 3 | `Scheduled:END` |
| 2 | `Plain:do` |
| 2 | `Plain:push` |
| 1 | `Plain` |

### Expression heads (what the corpus is made of)

| n | first token |
|---|-------------|
| 5446 | `word:is` |
| 3685 | `sym:$` |
| 1095 | `number` |
| 918 | `sym:@` |
| 913 | `word:ok` |
| 669 | `quote-double` |
| 612 | `word:eval` |
| 513 | `word:like` |
| 497 | `word:my` |
| 432 | `list` |
| 423 | `word:cmp_ok` |
| 277 | `quote-single` |
| 271 | `word:print` |
| 193 | `cast` |
| 163 | `word:sub` |
| 147 | `word:tryeq` |
| 140 | `word:last` |
| 137 | `word:undef` |
| 127 | `word:skip` |
| 118 | `word:push` |
| 118 | `word:substr` |
| 116 | `op:!` |
| 107 | `word:fresh_perl_is` |
| 102 | `sym:%` |
| 92 | `word:::is` |
| 86 | `word:reverse` |
| 84 | `word:plan` |
| 81 | `word:bless` |
| 76 | `word:die` |
| 67 | `sym:*` |
| 66 | `word:open` |
| 64 | `word:do` |
| 63 | `word:delete` |
| 58 | `word:pass` |
| 56 | `word:tie` |
| 54 | `word:close` |
| 53 | `constructor` |
| 51 | `op:++` |
| 47 | `word:isnt` |
| 47 | `word:shift` |

### Per-file seam load (worst 25 by seam statements)

| file | expressions | seam-stmt |
|------|-------------|-----------|
| perl-tests/signatures.t | 1266 | 102 |
| perl-tests/bop.t | 437 | 29 |
| perl-tests/sort.t | 833 | 26 |
| perl-tests/method.t | 356 | 23 |
| perl-tests/aassign.t | 309 | 18 |
| perl-tests/scalar.t | 352 | 17 |
| perl-tests/ref.t | 480 | 15 |
| perl-tests/magic.t | 493 | 14 |
| perl-tests/hash.t | 136 | 13 |
| perl-tests/length.t | 95 | 13 |
| perl-tests/pack.t | 1173 | 12 |
| perl-tests/state.t | 385 | 12 |
| perl-tests/postfixderef.t | 252 | 12 |
| perl-tests/tr.t | 673 | 12 |
| perl-tests/sub.t | 233 | 12 |
| perl-tests/hashassign.t | 315 | 11 |
| perl-tests/index.t | 145 | 10 |
| perl-tests/do.t | 319 | 10 |
| perl-tests/reset.t | 117 | 9 |
| perl-tests/parent.t | 17 | 9 |
| perl-tests/lc.t | 169 | 9 |
| perl-tests/vec.t | 148 | 8 |
| perl-tests/chdir.t | 103 | 8 |
| perl-tests/caller.t | 158 | 8 |
| perl-tests/multideref.t | 115 | 8 |
