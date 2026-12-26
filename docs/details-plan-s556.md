# The details plan (s556, #8504): how "getting all the details right" is finished

## 2. Where the bugs come from (study s556p1, #8505)

Every task FOUND since s545, one row each: `baselines/details-plan-s556/found-by-class.tsv`.  Read from the task
store on 2026-12-27, tree `33d8ca4a4`.  Records only, nothing was run.

**In short.**  A missing case of a closed set is the largest class, 208 of the 465 rows that are a wrong behaviour
(45 %), not a clear majority.  Interactions are 92 (20 %), second answerers 64 (14 %, an undercount).  The rare list
is not one class.  What sets it apart is who finds it: neighbour probes filed 45 % of it.

### The population

645 tasks have a `created` of 2026-12-01 or later (the day s545 opened; the field has no hour, so that day's s543
and s544 tasks are in), or no `created` and a number of 5960 or above.  Left out: 55 designs, orders, decisions and
method tasks, 9 duplicates, 27 October tasks whose date is text and sorts wrongly.  **554 rows** (262 fixed, 292
open), not the 600 the task expected.
`found_by` is missing in 82: the finder was read from the description.  `frequency` is missing in 30 (`none`; 11 are
harness tasks).  A fixed task is classed from what the fix changed, an open one from its text (column `basis`).  Read for
each: the subject, the mechanism line and an excerpt of the closing note or the cause, not the whole description.

### The classes: the first rule that fits

| class | rule |
|---|---|
| harness | only an instrument, runner, baseline or gate row was wrong |
| other: speed-size | the answer is right; it takes too long or too much memory |
| second-answerer | the question had, or got by the fix, one right answerer, and the fix made a private copy ask it |
| lexing | the source is grouped wrongly: tokens, an operand's extent, a term with no arm in the parser |
| representation | follows from a chosen data model or from what a static compile can know |
| interaction | two features of different tables, or a state such as "first run", each right alone |
| closed-set | a missing or wrong cell of something perl fixes: operator x operand shape, a builtin's answer, a name, a module's surface |
| other: defect | none of these: a coding error, a portability break, not reduced |

**The double pass.**  A random 60 (seed 8505) were classed twice before the rest: **56 of 60 equal, kappa 0.92**.
Three of the four differences were `interaction` in the first pass (two became closed-set, one defect), the fourth lexing against closed-set.
The rule for `interaction` was then tightened: both features must be nameable.  **The two passes were not
independent**: one agent made both in one session (agents launch no agents), with the second in another order, the numbers hidden and
another excerpt shown.  Read 0.92 as an upper bound.

### Table 1: class x channel

| class | program | neighbour probe | audit, read | review probe | table | bar | total |
|---|---|---|---|---|---|---|---|
| closed-set | 84 | 76 | 3 | 15 | 29 | 1 | 208 |
| interaction | 39 | 38 | 1 | 11 | 1 | 2 | 92 |
| second-answerer | 25 | 21 | 11 | 4 | 3 | 0 | 64 |
| representation | 12 | 17 | 3 | 2 | 1 | 1 | 36 |
| lexing | 14 | 15 | 3 | 2 | 1 | 0 | 35 |
| other: defect | 12 | 4 | 6 | 4 | 1 | 3 | 30 |
| *wrong behaviour* | *186* | *171* | *27* | *38* | *36* | *7* | *465* |
| other: speed-size | 18 | 8 | 22 | 3 | 0 | 16 | 67 |
| harness | 6 | 1 | 1 | 1 | 0 | 13 | 22 |
| total | 210 | 180 | 50 | 42 | 36 | 36 | 554 |

program = a sample, a census, the soak, or a re-run of their rows; bar = gate, sweep, companion, CI, bench or
instrument; audit = a source read, the scaling reviews, the audit of not-supported.md.

- Programs and neighbour probes find the classes in nearly the same proportions (closed-set 45 % and 44 % of the
  wrong behaviours, interaction 21 % and 22 %).  What differs is how ordinary the finds are (table 2).
- Tables find their own class almost alone (29 of 36) and ONE interaction.
- Reading the source finds second answerers: 11 of its 27 wrong behaviours.

### Table 2: class x frequency, and silent or loud

| class | rare | ordinary | none | silent | ordinary AND silent | rare, silent, still open |
|---|---|---|---|---|---|---|
| closed-set | 134 | 65 | 9 | 124 | 32 | 65 |
| interaction | 59 | 31 | 2 | 47 | 15 | 30 |
| second-answerer | 33 | 29 | 2 | 51 | 24 | 12 |
| representation | 29 | 6 | 1 | 14 | 2 | 12 |
| lexing | 22 | 11 | 2 | 13 | 4 | 9 |
| other: defect | 17 | 13 | 0 | 10 | 6 | 2 |
| speed-size, harness | 34 | 41 | 14 | -- | -- | -- |
| total | 328 | 196 | 30 | 259 | 83 | 130 |

- **The rare list is not mostly one class**: closed-set is 41 % of it, and half of its silent, still open part (65 of
  130).
- **It is mostly one or two CHANNELS**: neighbour probes filed 147 of the 328 rare tasks (45 %), programs 70 (21 %).
  Ordinary is 57 % of what programs find, 18 % of what neighbour probes find, 11 % of what tables find.
- Second answerers are 14 % of the wrong behaviours and 29 % of the ordinary silent ones (24 of 83); 51 of the 64 are silent.

### Table 3: class x mechanism, the largest clusters

| mechanism | closed-set | interaction | second-answerer | representation | lexing | other | total |
|---|---|---|---|---|---|---|---|
| place-lowering | 30 | 7 | 5 | 1 | 0 | 4 | 47 |
| builtin-answers | 28 | 1 | 1 | 0 | 0 | 1 | 31 |
| static-import-facts | 8 | 6 | 8 | 5 | 0 | 1 | 28 |
| shipped-module-surface | 24 | 0 | 1 | 1 | 0 | 1 | 27 |
| glob-stash-model | 8 | 6 | 1 | 9 | 0 | 2 | 26 |
| raw-slot-verdict | 7 | 4 | 9 | 0 | 0 | 1 | 21 |
| bareword-resolution | 2 | 6 | 9 | 0 | 2 | 2 | 21 |
| tap-layer | 12 | 5 | 2 | 2 | 0 | 0 | 21 |
| operand-grammar | 2 | 1 | 2 | 0 | 16 | 0 | 21 |

Four share the sixth place; `speed` (47) and `tooling` (21) are not clusters of wrong behaviour.  Three clusters are
closed sets almost alone (builtin-answers, shipped-module-surface, place-lowering: 82 of 105), and hold 39 % of the
class.  raw-slot-verdict and bareword-resolution are second answerers first; glob-stash-model is a representation.

### What a fix closed beside its own task

| class | fixed | other tasks closed by the same fix | fixes that closed any | per fix |
|---|---|---|---|---|
| closed-set | 110 | 13 | 12 | 0.12 |
| second-answerer | 46 | 9 | 7 | 0.20 |
| interaction | 34 | 5 | 4 | 0.15 |
| lexing | 15 | 6 | 3 | 0.40 |
| the rest | 57 | 3 | 3 | 0.05 |

29 fixes closed 36 others, 14 of them older than the period or
duplicates.  A closing note must NAME the other task to be counted, so this is a lower bound.  A second-answerer fix closes little more
than a missing-case fix; the lexing row rests on three fixes.

### What it says for the plan

- **#8508 (tables) has the largest share to reach: 45 % of the wrong behaviours, 41 % of the rare list.**  "Over
  half", the task's condition for making it the main road alone, is not met, and is too close to rule out: at the second pass's
  shift (3 of 60 more to closed-set) the share would be about 51 %.
- **The tables we have caught 29 of the 208.**  84 were found first by a program.  How many of those lie in a cell a
  table could hold is not in the records.
- **#8509 (generated programs) can reach 20 %**, and the tables found one of those 92.
- **#8511 (one answerer) can reach at least 14 %, and 29 % of the ordinary silent wrongs.**  The class shows only when
  a fix is made: 46 of the 224 fixed wrong behaviours (21 %) but 18 of the 241 open ones (7 %).  Some of that gap is
  selection, since several batches of s555 went looking for second answerers.
- **#8507 (the parser)**: grouping errors are still 8 %, 11 of the 35 ordinary.
- No single cure is shown to reach half.  The three together reach at most 364 of 465 (78 %).

### What the records cannot say

- Whether a class is running dry: a class count needs a denominator (cells, sites, pairs), which #8508, #8509 and
  #8511 measure.
- How reproducible the classes are to another reader: a second agent classing the same 60 would tell.
- How much the channels' shares are effort: hours or tokens per channel are not recorded by task (#8512).

Table 1 again: `perl -F'\t' -lane 'next if /^#/; $n{$F[1]}{$F[2]}++; END { for $c (sort keys %n) { print join " ", $c, map { "$_=$n{$c}{$_}" } sort keys %{$n{$c}} } }' baselines/details-plan-s556/found-by-class.tsv`
(the file's header names the columns; the classes are hand work and live only there).
