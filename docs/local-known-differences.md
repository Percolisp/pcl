# Where PCL's `local` differs from perl, by example

**Status: these differences are KNOWN AND LISTED, not planned work** (decided 2026-12-01; the entry in
[`not-supported.md`](not-supported.md#local-the-rare-forms-that-differ-listed-by-example) points here).

## The decision

The question was whether to rebuild `local` the way perl implements it (one rule: a `local` is an
expression whose value is its target, and the restore belongs to the enclosing block) or to write the
remaining differences down.  The project's owner asked for every differing form as a plain example first,
and decided from the list below:

- **The nine causes of sections A, B and C are listed as known differences.**  None of them was found in
  the 8,910 CPAN and core-library files searched, apart from one test helper (A2, the chained globs) and
  perl's own tests (C1).  They stay filed as rare tasks (the numbers are at the end of each item).
- **`local` is not ported.**  It would be reconsidered if a fresh sample of real programs showed the family
  again; on the held-out Rosetta sample `local` broke one program of 103, since fixed.
- **Two bugs found while writing this list ARE to be fixed**, because real code writes them: the chained
  `local` of two elements of one hash (item A4, task #5796 -- Mojolicious, cpanminus) and `*STDOUT = $fh`
  not redirecting output (task #5797; a filehandle bug, not a `local` one, so it has no item below).
  **Both FIXED by batch s544b (2026-12-01).**
- Proposed, not yet scheduled: the SILENT forms of section A (A1, and the silent faces of A2) become the
  LOUD refusal A3 already gives, so that no rare form of a `local` used as a value computes a wrong answer
  quietly.

The list was written by an Opus agent from the measured table (`tools/closed-set/local.pl`; the table of
2026-11-30 is `~/pcl-agent-scratch/s543/review/setC/local-final.tsv`) and every example was run again
under perl 5.40.3 and under PCL on main `8caf3164` (CODE MAIN-READY-126).  The probe files named in
parentheses and their raw output (`outputs.txt`) are in `~/pcl-agent-scratch/s544/local-examples/`.

## The numbers

We measured 1,103 combinations of a `local` target and a position. The 70 kinds of target cover `$x`, `@x`, `%x`, elements, slices, globs, special variables such as `$/` and `%ENV`, and parenthesised lists. The 18 positions cover a plain statement, `= value`, `if` / `unless`, `?:`, after `&&`, inside a list or a `.`, `delete local`, a sub's last statement, a string `eval`, `do {}`, `@{[ ]}` and a `for` body. Perl itself rejects 71 of these combinations. Of the other 1,032, PCL agrees with perl on 755 and **differs on 277, which come from 9 distinct causes**. In 110 of the 277 PCL prints a different answer and says nothing. In the other 167 it stops with an error.

**How each difference behaves:**
- **SILENT**: PCL prints a different answer and gives no warning.
- **LOUD**: PCL stops with an error when the program reaches the line. Output before that line appears normally. While translating the file, PCL already printed a `PCL:` notice naming the line. An `eval { }` around the line catches the error, just as it would catch a perl `die`.
- **ANNOUNCED** means a `PCL:` warning after which the program carries on. None of the 277 differences behaves this way.

**How "Who writes this?" was counted.** Rough regex searches over 8,910 Perl files, which contain 5,186 uses of `local`:
- about 120 CPAN distributions unpacked on this machine;
- perl 5.40's own library;
- PCL's shipped modules.

A second search covered perl's own test files (174 files, 372 uses of `local`).

---

## What already works

All of the following agree with perl (`works.pl`). Where a value is shown, it is what a sub called inside the block sees; after the block, the old value is back.

1. `local $_ = "inner";`: a called sub sees `inner`, and `$_` is `outer` again after the block.
2. `local $/;` followed by `<$fh>` reads the whole file. Afterwards `$/` is a newline again.
3. `local $, = "-"; local $\ = "|\n"; print "a", "b", "c";` prints `a-b-c|`.
4. `local $opt{debug} = 1; delete local $opt{keep};`: inside the block debug is 1 and keep is gone. After it, both are back.
5. `local @ARGV = ("a.txt", "b.txt");`
6. `local $SIG{ALRM} = sub { ... };`: the handler is unset again after the block.
7. `local ($x, @list) = ("L", 7, 8);`
8. `local *greet = sub { "mocked" };`: replaces a sub for one block, as test suites do.
9. `local $Conf::Indent = 0 if $cond;`: another package's variable, with a statement modifier.
10. `local $ENV{TZ} = "UTC"; local $| = 1;`

These are outside the 1,103 combinations; I checked them by hand and they also agree (`works-extra.pl`):
- `local $SIG{__WARN__} = sub {...}`
- `local $@` around an `eval`
- `local` inside a string `eval`
- `my $v = local $x = "v"`
- `local $x = local $y = "both"`

When `local` is a statement of its own (alone, `= value`, with `if` / `unless`, inside `do {}` or a loop body), 60 of the 69 target kinds perl compiles agree with perl in every such position. For 4 of those 60 (`local $$ref` and similar), perl and PCL both die with "Can't localize through a reference". The 9 kinds that do not agree are items B1–B3 and C1–C3 below.

---

## A. A `local` used as a value (164 of the 277)

**What "used as a value" means.** `local` is an expression, so it can stand wherever a value can: `show(local $depth = 1)`, `my $v = (local $x = 5)`, or the last statement of a sub (which becomes the sub's return value). In perl, the value is the localized variable itself: `show` receives `$depth` itself as `$_[0]`, already 1. The old value comes back when the enclosing block ends, not at the end of the statement. For a plain scalar PCL already does this. In `a0-value-intro.pl`, `show(local $depth = 1)` prints `arg=1 depth=1`, then `still in the block: 1`, then `after the block: 0`, the same as perl. The items below are where PCL gets it wrong.

Of the 164, 85 are SILENT and 79 are LOUD.

### A1. A `local` inside `@{[ ... ]}` or `${\ ... }` is undone too late (SILENT)

```perl
our $level = "outer";
{
    my @parts = @{[ local $level = "inner" ]};
    print "after \@{[...]}: $level\n";
}
print "after the block: $level\n";
```
- perl: `after @{[...]}: outer` / `after the block: outer`
- PCL: `after @{[...]}: inner` / `after the block: outer`

Perl treats the braces of `@{ ... }` as a block of their own, so the old value returns as soon as that inner block ends. PCL keeps the new value until the enclosing block ends.

Second face: `my $copy = ${ \ (local $level = "inner") };`. Right after this line, perl's `$level` is `outer` and PCL's is `inner` (`a1b-deref-block-scalar.pl`).

- **Count:** 53 of the 277.
- **Who writes this?** I could not find a realistic use. There are none in the 8,910 CPAN and core-library files. Perl's own tests contain one `@{local $x[0][0]}`, which tests an error message.
- (`a1-deref-block.pl`, `a1b-deref-block-scalar.pl`; key #5381, task #5381)

### A2. The value of a `local` is wrong for some kinds of target (SILENT in 30, LOUD in 20)

For a plain scalar, array or element, the value is right (see `a0`). For these kinds of target it is wrong:
- globs;
- special variables like `$,`;
- symbolic names;
- a hash or slice assigned in scalar context;
- `%ENV` and `%INC`.

```perl
our %opt = (verbose => 0);
sub set_defaults { local %opt = (verbose => 1, depth => 2) }
sub use_dashes   { local $, = "-" }
print "set_defaults returned: ", scalar(set_defaults()), "\n";
print "use_dashes returned: ", (use_dashes() // "undef"), "\n";
```
- perl: `set_defaults returned: 4` / `use_dashes returned: -`
- PCL: `set_defaults returned: 2` / `use_dashes returned: undef` (SILENT)

Other faces:
- **Chained globs:** `local *out = local *err = \ "shared";` followed by `print "out=$out err=$err"`. perl prints `out=shared err=shared`; PCL prints `out= err=shared` (SILENT; `a2c-glob-chain.pl`).
- **`%ENV` in a list:** `my @pairs = (local %ENV = (PATH => "/bin"));`. perl prints `pairs: PATH /bin`. PCL stops with an internal error and a Lisp backtrace, `Unhandled type-error ... The value pcl::%ENV-MARKER% is not of type hash-table` (LOUD, and not a tidy message; `a2d-env-in-list.pl`).

**Breakdown of the 50:**

| face | SILENT | LOUD | example |
|---|---|---|---|
| a sub ending in such a `local` | 14 | | `a2a` above |
| a glob used as a value | 9 | | `a2c` |
| the count of a hash or slice assignment | 7 | | `my $n = (local @color{qw(fg bg)} = ("red", "blue"))`: perl `2`, PCL `ARRAY(0x…)` (`a2b-slice-count.pl`) |
| `local $r->@[0,1]`, `local $r->@{...}` or `local $#a` used as a value | | 16 | refused with `PCL: local in this expression position is not supported (#3370)` (`a2e-postfix-slice.pl`) |
| `%ENV` / `%INC` in a list | | 4 | the crash above |

- **Count:** 50 of the 277.
- **Who writes this?** Using the value of a `local` at all is rare. I found 8 places in the 8,910 files (CPAN.pm is counted twice, once as a CPAN distribution and once as part of perl's library), and every one is a chain of the form `local A = local B = value`:
  - `local $\ = local $, = "\n"` in CPAN.pm, which agrees in PCL;
  - `local $SIG{INT} = local $SIG{TERM} = sub {...}` in Mojolicious, which is item A4 below;
  - `local *STDOUT = local *STDERR = $wh` in IO-Socket-SSL's test helper, which is the chained-glob face above.

  I did not find a sub ending in such a `local`, or code using the count of a localized slice. Perl's own tests use the value in a few forms that agree in PCL (`a2f-value-forms-that-work.pl`): `$n = (local @pkg = split ...)` and `my $v = local $/ = "7"`.
- (`a2a`–`a2e`; key #5763, task #5763)

### A3. A `local` inside `?:` whose result is used (LOUD)

```perl
our $mode = "normal"; my $quiet = 1;
{
    my $now = $quiet ? (local $mode = "quiet") : "unchanged";
    print "now=$now mode=$mode\n";
}
print "after: $mode\n";
```
- perl: `now=quiet mode=quiet` / `after: normal`
- PCL: dies at line 3 with `PCL: local in this expression position is not supported (#3370), at a3-ternary-value.pl line 3`

The same line with its result thrown away, `$quiet ? (local $mode = "quiet") : 0;`, agrees with perl (`a3b-ternary-void.pl`). That form was fixed recently, after a Rosetta Code program used it.

- **Count:** 61 of the 277 are filed under this key.
  - 59 are this refusal, for every target kind perl accepts.
  - The other 2 are SILENT and are really items C1 and C2, seen through the `?:` form. The measurement files each difference under the first cause key that matches it.
- **Who writes this?** I found none, either in the 8,910 files or in perl's own tests.
- **The same refusal when the arm is RETURNED** (probed s546 on MAIN-READY-132; found by the method review's study): `sub h { my $c = shift; return $c ? (local $g = "set") : "no" }` -- perl: `h(1)` is `set` and `$g` is back after the call; PCL: the same message at that line.  A `do { local $g = ...; ... }` arm in the same place agrees with perl.
- (`a3-ternary-value.pl`, `a3b-ternary-void.pl`; key #5512. That task is closed for the throw-away form; the session notes say the remaining form now belongs with #5763.)

### A4. Not among the 277: two `local`s of the same hash, chained (LOUD)

I found this while checking how CPAN code uses the value of a `local`. The 1,103 combinations contain no chains.

```perl
{
    local $SIG{INT} = local $SIG{TERM} = sub { print "stopping\n" };
    print "INT: ", ref $SIG{INT}, ", TERM: ", ref $SIG{TERM}, "\n";
}
print "after: ", defined $SIG{INT} ? "set" : "unset", "\n";
```
- perl: `INT: CODE, TERM: CODE` / `after: unset`
- PCL: dies at line 2 with `PCL: local in this expression position is not supported (#3370), at a4-chained-same-hash.pl line 2`

Only a chain of two elements of the same hash fails. These chains agree with perl (`a4b-chained-others.pl`, and `a2f` for the last one):
- `local $x = local $y = 7`
- `local $h{k} = local $g{j} = 1`
- `local $a[0] = local $h{j} = 2`
- `local $\ = local $, = "-"`

- **Who writes this?** Real code, in 5 places:
  - Mojolicious's server classes: Mojo::Server::Daemon, Mojo::Server::Prefork, Mojo::Server::Morbo, and one example script;
  - cpanminus: `local $ENV{PERL5_CPAN_IS_RUNNING} = local $ENV{PERL5_CPANPLUS_IS_RUNNING} = $$;`.
- (`a4-chained-same-hash.pl`, `a4b-chained-others.pl`; task #5796; not counted in the 277)
- **FIXED by s544b (2026-12-01).**  A chain is now hoisted link by link: `local $SIG{INT} = local
  $SIG{TERM} = sub {...}` runs as `local $SIG{TERM}; local $SIG{INT} = $SIG{TERM} = sub {...};`, both
  restored at the block's end; three links, the same key twice, two elements of one array and a slice
  agree with perl too.  The four chains above keep their code byte for byte.  What stays LOUD (now on
  purpose): a link whose own right side READS what it localizes, `local $x = local $y = $y * 10` -- the
  hoisted form would read the new undef (before s544b two of these were lowered and silently wrong).
  The chained GLOBS of A2 redirect a handle now (`local *STDOUT = local *STDERR = $fh`, via #5797);
  their VALUE face (`a2c-glob-chain.pl`, `out=` empty) is unchanged and stays listed in A2.

### A5. Not among the 277: a `local` in the INIT of a C-style `for` (was LOUD) -- FIXED by s545c

A program of the fresh sample (`docs/rosetta-plan.md` 7) wrote this; the 1,103 combinations have no `for` header
position.

```perl
our $n = 0;
for (local $_ = 1; $_ < 4; $_++) { $n += $_ }
print "$n $_\n";
```
- perl: `6 4` -- the localized value is still in force after the loop; it is restored at the end of the
  block that ENCLOSES the `for` (at the file's end here), not when the loop ends.
- PCL before s545c: `PCL: local in this expression position is not supported (#3370)`.
- **FIXED by s545c (2026-12-01, task #5890).**  The INIT is the first thing the statement evaluates, so the
  term is hoisted as any first-evaluated term is: `local $_; for ($_ = 1; ...) {...}`, restored at the
  enclosing block's end as perl does.  A scalar, a list `local ($p, $q) = ...`, an element `local $h{k}`,
  an array, a label with `next`, `last`, a `return` out of a sub, nested loops and a `die` through `eval`
  agree with perl.
- **Still refused (LOUD, listed here, no task):** a `local` that is not the FIRST thing the init evaluates,
  `for (my $i = 0, local $g = 1; ...)` (perl runs it; nothing in the 8,910 files or the samples writes it),
  and a `local` in the loop's CONDITION or STEP.

---

## B. Three ways of writing the target that PCL accepts in no position (88 of the 277, all LOUD)

These forms fail in every position, including as a plain statement. In most positions it goes like this:
1. While translating the file, PCL prints `PCL: statement dropped at FILE line N: ...`.
2. When the program reaches that line, it dies with `PCL: statement not supported at FILE line N`.

In a few positions PCL dies instead with the A3 message, "local in this expression position is not supported".

### B1. `local ${name{key}}` and `local ${name[1]}` (LOUD)

```perl
our %h = (k => 1);
print "start\n";
{ local ${h{k}} = 2; print "inside: $h{k}\n"; }
print "after: $h{k}\n";
```
- perl: `start` / `inside: 2` / `after: 1`
- PCL: prints `start`, then dies at line 3 with `PCL: statement not supported at b1-brace-element.pl line 3: local ${h{"k"}} = 2; -- Handle single node of unknown type`

- **Count:** 32 of the 277 (16 positions, times the hash and the array spelling).
- **Who writes this?** `${name{key}}` is common inside strings, and PCL reads it correctly there. After `local` I found it nowhere, in the 8,910 files or in perl's own tests.
- (`b1-brace-element.pl`; key #5382, task #5382)

### B2. A nested parenthesis group inside a `local` list (LOUD)

```perl
our ($x, $y, $z) = (0, 0, 0);
sub f { local (($x, $y), $z) = (1, 2, 3); "$x$y$z" }
print "start\n";
print f(), " $x$y$z\n";
```
- perl: `start` / `123 000`
- PCL: prints `start`, then dies at line 2 with ``PCL: statement not supported at b2-nested-parens.pl line 2: local (($x, $y), $z) = (1, 2, 3); -- Parser2 TODO: unsupported `local` target: ($x, $y)``

- **Count:** 28 of the 277.
- **Who writes this?** I found none anywhere.
- (`b2-nested-parens.pl`; key #5702, task #5702)

### B3. A symbolic array or hash inside a `local` list (LOUD)

```perl
no strict 'refs';
our ($sep, @path) = (",", "a", "b");
my $name = "main::path";
print "start\n";
{ local ($sep, @{$name}) = ("/", "x", "y"); print join($sep, @path), "\n"; }
print join($sep, @path), "\n";
```
- perl: `start` / `x/y` / `a,b`
- PCL: prints `start`, then dies at line 5 with ``PCL: statement not supported at b3-symbolic-in-list.pl line 5: ... unsupported `local` target: @{$name}``

The same symbolic array or hash localized on its own (`local @{"name"} = ...`) agrees with perl. It fails only inside a list.

- **Count:** 28 of the 277.
- **Who writes this?** I found none with a rough regex (`local (` … `@{` or `%{` … `)`). If anyone writes it, it would be old code written before `use strict` was usual.
- (`b3-symbolic-in-list.pl`; key #5251, task #5251)

---

## C. Three run-time details (25 of the 277, all SILENT)

### C1. `local` of an array element past the end, and `delete local` with a negative index (SILENT)

```perl
our @a = (1, 2, 3);
sub count { scalar @_ }
{ local $a[5] = "x"; count(@a); }
print "length after: ", scalar(@a), "\n";
```
- perl: `length after: 5`
- PCL: `length after: 3`

The difference appears only when the array is passed to a sub while the element is localized. Without the `count(@a)`, both print 3.

Second face: `our @b = (1, 2, 3); { delete local $b[-1]; } print "@b"`. perl prints `1 3`; PCL prints `1 2 3` (`c1b-delete-local-negative.pl`). Here perl's own result looks like a defect in perl. When restoring, perl puts the saved 3 back at index -1 of the shortened array, which overwrites the 2.

perlsub (5.40) says of exactly these cases: "The behavior of local() on non-existent members of composite types is subject to change in future. The behavior of local() on array elements specified using negative indexes is particularly surprising, and is very likely to change."

- **Count:** 12 of the 277, plus 1 filed under A3.
- **Who writes this?**
  - `local $a[N]` appears once in perl's core library (perl5db.pl's `local $saved[0]`), and it is not past the end.
  - `delete local $a[...]` appears nowhere in CPAN code and 7 times in perl's own `t/op/local.t`.
- (`c1-element-past-end.pl`, `c1b-delete-local-negative.pl`; key #5765, task #5765)

### C2. A hash slice inside a `local` list gets the wrong values (SILENT)

```perl
our $sep = ","; our %opt = (fg => "black", bg => "white");
{
    local ($sep, @opt{qw(fg bg)}) = ("-", "red", "blue");
    print "inside: $sep $opt{fg} $opt{bg}\n";
}
print "after: $sep $opt{fg} $opt{bg}\n";
```
- perl: `inside: - red blue` / `after: , black white`
- PCL: `inside: - black red` / `after: , black white`

PCL treats the slice as if it were only its last element. A slice localized on its own (`local @opt{qw(fg bg)} = ...`) agrees with perl.

- **Count:** 11 of the 277, plus 1 filed under A3.
- **Who writes this?** I found none.
- (`c2-slice-in-list.pl`; key #5764, task #5764)

### C3. `local $0;` without a value reads as undef (SILENT)

```perl
{
    local $0;
    print defined $0 ? "defined [$0]\n" : "undef\n";
}
```
- perl: `defined []`
- PCL: `undef`

`local $0 = "name";`, the normal use (setting the process title), agrees with perl.

- **Count:** 2 of the 277.
- **Who writes this?** `local $0 = ...` appears 3 times (cpanminus, Plack, Mojolicious), always with a value. A bare `local $0;` appears nowhere.
- (`c3-dollar-zero.pl`; key #5766, task #5766)

---

## Summary

| | cause | of the 277 | how it fails | realistic? |
|---|---|---|---|---|
| A1 | `local` inside `@{[ ]}` / `${\ }` is undone too late | 53 | SILENT | no |
| A2 | the value of a `local` is wrong for globs, `$,`-style variables, symbolic names, hash and slice counts, `%ENV` | 50 | 30 SILENT, 20 LOUD | rarely |
| A3 | `local` in a `?:` whose result is used | 61 | 59 LOUD, 2 SILENT (really C1, C2) | no |
| B1 | `local ${h{k}}` / `local ${a[1]}` | 32 | LOUD | no |
| B2 | nested parentheses in a `local` list | 28 | LOUD | no |
| B3 | symbolic `@{$name}` / `%{$name}` in a `local` list | 28 | LOUD | no |
| C1 | array element past the end; `delete local $a[-1]` | 12 | SILENT | rarely (perl's own tests) |
| C2 | hash slice inside a `local` list | 11 | SILENT | no |
| C3 | bare `local $0;` | 2 | SILENT | no |
| | **total** | **277** | **110 SILENT, 167 LOUD** | |
| A4 | not in the 277: `local $SIG{INT} = local $SIG{TERM} = ...` | not counted | LOUD -- FIXED s544b | yes (Mojolicious, cpanminus) |

What the "realistic?" column means:
- **yes**: found in CPAN code.
- **rarely**: a handful of hits, or found only in perl's own tests.
- **no**: none found in the 8,910 CPAN and core-library files.

---

## Notes on the numbers

- **The 755 that agree.** 697 match perl exactly. In the other 58 the output and exit status match, but stderr differs:
  - 52 are the same perl error ("Can't localize through a reference") with a PCL prefix;
  - 4 are a different error message on the same line;
  - 2 are a "Use of uninitialized value" warning that PCL prints under `no warnings` (`local $";` followed by `"@list"`).
- **The 71 that perl rejects.**
  - 17 are `local %h{"k"}`, which perl refuses to compile.
  - 54 are the string-`eval` position, where the program generator wrote an invalid program. As a result, string `eval` was compared for only 15 of the 70 target kinds (all 15 agree), plus the one hand check in `works-extra.pl`.
- **Where the counts come from.** `~/pcl-agent-scratch/s543/review/setC/local-final.tsv` (tree `39976605`, 2026-11-30). Every example here was re-run on main `8caf3164`, and each one shows the same difference.
- **A bug in the generator** makes 54 of those 71: in the string-`eval` template of `tools/closed-set/local.pl` the substitution of the value also rewrites part of a marker word, so the generated program is a syntax error.  It is to be fixed at the table's next regeneration, together with re-keying A3's rows (their task #5512 is closed for the form that was fixed; the remaining form belongs to #5763).
