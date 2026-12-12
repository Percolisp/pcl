#!/usr/bin/perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# tools/t/cpan-scoreboard.t — the guard for the CPAN board instrument (#1502).
#
# NOT IN THE Pl/t GATE: it forks SBCL twice through tools/run-dist-t.pl.
# Measured wall time ~5 s (`prove --timer tools/t/cpan-scoreboard.t`), which is
# far too slow for a gate that runs on every change and far too cheap to skip
# when the board tooling is touched.  Run it directly, like tools/t/tap-align.t.
#
# What it pins, over the two-file fixture dist tools/t/fixture-dist:
#   * the per-FILE table is unchanged in shape and content (PASS/PARTIAL/FAIL,
#     ok, notok, rc) — the blessed board snapshots are diffed against it;
#   * the per-ROW file carries a named failure WITH its got/expected, an
#     UNNAMED failure (the #1041 key: empty description), and the synthetic
#     `*FILE*` row that is the only way a file producing no TAP at all can
#     appear in a file of failing assertions;
#   * a file that DIES after row 1, short of its plan, reads PARTIAL and gets
#     the synthetic `*PLAN*` row (#3241: it used to read PASS 1/0);
#   * a registered TIMEOUT ALLOWANCE is read and announced (the board had none,
#     which is why a merely slow file read as FAIL 0/0 — #1512);
#   * --diff prints NEW / FIXED / LOST and the CAUSES line, and says
#     "LOST: NOT CHECKED" rather than nothing when the per-file tables are
#     absent — an unchecked gate must never look like a passed one;
#   * THE RECOVERY LOAD (s550d, #6371): a die no longer ends a file -- the rows
#     behind it are counted, the file gets ONE `*ABORT*` row and is never PASS
#     (nor SKIP); a die inside a `subtest` leaves the top-level stream at the
#     top level; the recovery's own lines never reach the TAP; the reader's
#     give-up is written on the `*PLAN*` / `*FILE*` row (a stub runner: no valid
#     Perl reaches that path today).

use strict;
use warnings;
use Test::More tests => 99;
use File::Temp qw(tempdir);
use File::Copy qw(copy);
use Cwd ();
use FindBin;
use lib "$FindBin::RealBin/../lib";
use PCLTimeouts ();
use PCLTap ();
use PCLRecovery ();
use PCLFaces ();

my $root = "$FindBin::RealBin/../..";
my $dist = "$FindBin::RealBin/fixture-dist";
my $tmp  = tempdir(CLEANUP => 1);

# ── the registry reader (shared with tools/run-perl-suite.pl) ───────────────
{
  my $reg_file = "$tmp/timeouts.tsv";
  open my $fh, '>', $reg_file or die;
  print $fh "# a comment\n\n";
  print $fh "fixture-dist/rows.t\t200\tfixture allowance\n";
  print $fh "bogus/line-without-seconds\tnot-a-number\tignored\n";
  close $fh;
  my $reg = PCLTimeouts::read_timeouts($reg_file);
  is_deeply([sort keys %$reg], ['fixture-dist/rows.t'], 'registry: comments, blanks and non-numeric rows are skipped');
  is($reg->{'fixture-dist/rows.t'}{cause}, 'fixture allowance', 'registry: the cause column is kept');
  is(PCLTimeouts::timeout_for($reg, 'fixture-dist/rows.t', 120), 200, 'allowance wins over a smaller default');
  is(PCLTimeouts::timeout_for($reg, 'fixture-dist/rows.t', 500), 500, 'a bigger --timeout still wins (max, not override)');
  is(PCLTimeouts::timeout_for($reg, 'fixture-dist/other.t', 120), 120, 'an unregistered file gets the default');
  is_deeply(PCLTimeouts::read_timeouts("$tmp/no-such-file"), {}, 'a missing registry is empty, not fatal');

  # The same file shape carries any per-file NUMERIC allowance with a cause —
  # baselines/perl-suite-heap.tsv says MB of SBCL dynamic space (task #1590) —
  # so read_allowances is the ONE parse and read_timeouts is it with the number
  # named `secs`.  Both readings of the same fixture must agree.
  my $gen = PCLTimeouts::read_allowances($reg_file);
  is_deeply([sort keys %$gen], ['fixture-dist/rows.t'], 'read_allowances: same rows, same skipping');
  is($gen->{'fixture-dist/rows.t'}{n}, 200, 'read_allowances names the number `n` (MB, seconds, ...)');
  is($gen->{'fixture-dist/rows.t'}{cause}, 'fixture allowance', 'read_allowances keeps the cause');
  is($reg->{'fixture-dist/rows.t'}{secs}, $gen->{'fixture-dist/rows.t'}{n},
     'read_timeouts is read_allowances with the number named `secs`');
}

# ── the TAP reader: the counts are the historical ones ─────────────────────
{
  my $tap = PCLTap::parse_tap(<<'TAP');
1..4
ok 1 - a
not ok 2 - b
#      got: '2'
# expected: '3'
not ok 3
not ok 4 - todo it # TODO later
TAP
  is($tap->{ok}, 1, 'ok count matches /^ok \d+/');
  is($tap->{notok}, 3, 'not-ok count counts a TODO row too (the historical rule)');
  is($tap->{rows}[0]{got} . '/' . $tap->{rows}[0]{expected}, "'2'/'3'", 'got/expected are captured');
  is($tap->{rows}[1]{desc}, '', 'an unnamed row keys on the empty description (#1041)');
  is($tap->{rows}[2]{directive}, 'TODO later', 'a directive is recorded on the row, not folded into the count');
}
# is_deeply's diagnostic is Test::More's _format_stack since s548c (#6157):
# the path to the first difference names both sides.
{
  my $tap = PCLTap::parse_tap(<<'TAP');
1..1
not ok 1 - deep
#     Structures begin differing at:
#          $got->{p}[0] = '1'
#     $expected->{p}[0] = Does not exist
TAP
  is($tap->{rows}[0]{got} . '|' . $tap->{rows}[0]{expected},
     q{$got->{p}[0] = '1'|$expected->{p}[0] = Does not exist},
     'is_deeply: the Structures-begin-differing pair is captured with its path');
}

# ── a subtest's INDENTED stream is the child's: counted nowhere (#1576) ────
# perl's TAP::Parser counts only top-level rows; the child's rows, its plan and
# its diagnostics are indented and belong to the parent's ONE row.
{
  my $tap = PCLTap::parse_tap(<<'TAP');
1..2
# Subtest: inner
    1..2
    not ok 1 - inner bad
    #      got: '1'
    ok 2 - inner good
not ok 1 - inner
# Subtest: skipper
    1..0 # SKIP why
ok 2 # skip why
TAP
  is("$tap->{ok}/$tap->{notok}/$tap->{plan}", '1/1/2', 'subtest: only top-level rows and the top-level plan count');
  is($tap->{rows}[0]{desc} . '|' . $tap->{rows}[0]{got}, 'inner|', 'subtest: the parent row is the failing row; a child diagnostic is not attached to it');
  ok(!defined $tap->{skip_all}, 'subtest: a child skip_all is not the file\'s skip_all');
}

# ── the exit status a TAP run ends with (#3651) ─────────────────────────────
# Test::Builder's END: the failures (at most 254), else 255 for a missed plan,
# else 254 for rows with no plan; a status announced as the run's OWN (a die,
# an `exit N') is never the verdict.
is(PCLTap::test_builder_exit(3, 3, 2), 2,     'TB exit: a met plan with 2 failures exits 2');
is(PCLTap::test_builder_exit(300, 300, 300), 254, 'TB exit: failures are capped at 254');
is(PCLTap::test_builder_exit(1, 3, 0), 255,   'TB exit: a missed plan exits 255');
is(PCLTap::test_builder_exit(1, undef, 0), 254, 'TB exit: rows with no plan exit 254');
is(PCLTap::test_builder_exit(2, 2, 0), 0,     'TB exit: a clean run exits 0');
ok(PCLTap::exit_is_verdict("1..3\nok 1\n", 255, 1, 3, 0), 'verdict: 255 for a short plan is the TAP verdict');
ok(!PCLTap::exit_is_verdict("ok 1\n# Looks like your test exited with 255 just after 1.\n", 255, 1, 3, 0),
   'verdict: an announced entry status is not (Test::Builder\'s words)');
ok(!PCLTap::exit_is_verdict("ok 1\n# PCL-EXIT status=255 after=1\n", 255, 1, 3, 0),
   'verdict: an announced entry status is not (the t/test.pl fact line)');
is(PCLTap::parse_tap("1..2\nnot ok 1 # TODO x\nnot ok 2\n")->{failed}, 1, 'parse_tap: failed counts the not-ok rows without a TODO');

# ── the run: per-file table, row file, allowance announcement ──────────────
my $reg_file = "$tmp/board-timeouts.tsv";
{
  open my $fh, '>', $reg_file or die;
  print $fh "fixture-dist/rows.t\t200\tfixture: the allowance must be announced\n";
  close $fh;
}
my ($tsv, $rows) = ("$tmp/board.tsv", "$tmp/board.rows.tsv");
my $err = "$tmp/board.err";
# --no-oracle: this run pins the verdicts WITHOUT a perl oracle (a file PCL
# skips reads FAIL, as it always did); the oracle runs are further down.
system("perl \Q$root/tools/cpan-scoreboard.pl\E --no-oracle --jobs 2 --timeout 120 "
     . "--timeouts \Q$reg_file\E --tsv \Q$tsv\E --rows \Q$rows\E \Q$dist\E "
     . ">$tmp/board.out 2>\Q$err\E") == 0 or diag("scoreboard exited $?");

my $stderr = do { local $/; open my $f, '<', $err or die; <$f> };
like($stderr, qr/timeout allowance: \s*fixture-dist\/rows\.t\s+200s\s+\(fixture: the allowance must be announced\)/,
     'the allowance in effect is announced with its cause');

my @table = do { open my $f, '<', $tsv or die; grep { /\S/ } <$f> };
chomp @table;
is_deeply(\@table,
          ["fixture-dist\tdies.t\tPARTIAL\t1\t0\t0",
           "fixture-dist\trows.t\tPARTIAL\t2\t2\t0",
           "fixture-dist\tskipped.t\tFAIL\t0\t0\t0"],
          'the per-FILE table keeps its six columns and its verdicts');

my @rowlines = do { open my $f, '<', $rows or die; grep { /\S/ && !/^#/ } <$f> };
chomp @rowlines;
is(scalar(@rowlines), 5, 'five rows: the *PLAN* and *ABORT* rows, the named failure, the unnamed failure, the *FILE* row');
is($rowlines[0], "fixture-dist\tdies.t\t0\t*PLAN*\tran 1 of 3, rc 255\t3 row(s)",
   'a file that dies after row 1 gets a *PLAN* row: ran M of N, rc R (#3241)');
# The recovery load (#6371): the die no longer ends the file silently -- the
# aborted form is ONE row of its own, beside the shortfall it caused.
is($rowlines[1], "fixture-dist\tdies.t\t0\t*ABORT*\taborted-forms:1: fixture: dies after row N\tno aborted form",
   'the same file gets an *ABORT* row: the count and the first condition, cleaned (#6371)');
is($rowlines[2], "fixture-dist\trows.t\t2\tfixture named fail\t'2'\t'3'",
   'a named failing assertion carries its got and expected');
is($rowlines[3], "fixture-dist\trows.t\t3\t\t\t",
   'an unnamed failing assertion keys on the empty description');
like($rowlines[4], qr/^fixture-dist\tskipped\.t\t0\t\*FILE\*\t1\.\.0 # SKIP fixture: nothing to run here \(rc=0\)\t/,
     'a file that produced NO TAP gets a *FILE* row naming why');
unlike(join("\n", @rowlines), qr/\trows\.t\t0\t\*PLAN\*/,
       'a file that met its plan gets no *PLAN* row, failing rows or not (it exits with the TAP verdict, #3651)');

# The SBCL child's WAIT STATUS is reported, so a run KILLED by a signal (the
# OOM killer on a loaded box) can be told apart from a run that finished and
# printed nothing.  Only the REPORTING half is asserted here — a killed child
# is not reproducible in a fixture; the retry it feeds is a serial re-run of
# exactly the rows whose signal is nonzero.
my $rows_out = `perl \Q$root/tools/run-dist-t.pl\E --rows \Q$dist\E t/rows.t 2>/dev/null`;
like($rows_out, qr/^SBCL\t2\t0\t1$/m, 'run-dist-t --rows reports the SBCL exit code (rows.t: 2 failures = Test::Builder\'s 2, #3651), signal and verdict');

# ── --diff: NEW / FIXED / LOST / CAUSES ────────────────────────────────────
{
  my $base = "$tmp/base.rows.tsv";
  open my $fh, '>', $base or die;
  print $fh "# blessed\n";
  print $fh "fixture-dist\trows.t\t2\tfixture named fail\t'2'\t'3'\t#999 (a cause)\n";
  print $fh "fixture-dist\trows.t\t9\tgone now\t\t\tUNEXPLAINED\n";
  print $fh "fixture-dist\tskipped.t\t0\t*FILE*\t1..0\t\t\n";
  close $fh;
  my $out = `perl \Q$root/tools/cpan-scoreboard.pl\E --diff \Q$base\E \Q$rows\E 2>&1`;
  my $rc = $? >> 8;
  like($out, qr/^NEW\s+fixture-dist rows\.t #3\s*$/m, 'a row absent from the baseline is NEW');
  like($out, qr/^FIXED\s+fixture-dist rows\.t #9 gone now$/m, 'a baseline row the run did not produce is FIXED');
  like($out, qr/^LOST: NOT CHECKED/m, 'without the per-file tables LOST says so instead of printing nothing');
  like($out, qr/^CAUSES: 1 of 3 — not-supported 0, parked 0, bug 1, other 0, unexplained 2/m,
       'UNEXPLAINED and an empty cause both count as cause-less (class split, s486a)');
  is($rc, 1, '--diff exits nonzero when there are NEW rows');

  # LOST needs the two per-file tables: a file that aborts earlier loses
  # passing rows without adding failing ones.
  my $board_base = "$tmp/board-base.tsv";
  open my $bf, '>', $board_base or die;
  print $bf "fixture-dist\tdies.t\tPASS\t1\t0\t0\n";
  print $bf "fixture-dist\trows.t\tPARTIAL\t5\t2\t0\n";
  print $bf "fixture-dist\tskipped.t\tFAIL\t0\t0\t0\n";
  close $bf;
  my $out2 = `perl \Q$root/tools/cpan-scoreboard.pl\E --diff \Q$base\E \Q$rows\E --board-baseline \Q$board_base\E --board-current \Q$tsv\E 2>&1`;
  like($out2, qr/^LOST\s+fixture-dist rows\.t — 3 passing row\(s\) \(5 -> 2\)$/m,
       'a file whose ok count fell reports its lost passing rows');
  like($out2, qr/^TOTAL passing: baseline 6, current 3$/m, 'the run prints the passing TOTAL both ways');
}

# ── --diff's UNVERIFIED bucket and the moved *PLAN* (#4382) ─────────────────
# dies.t stops after row 1 in the current run (its *PLAN* row), so a blessed
# failing row 2 there was never REACHED: not fixed.  A file the current
# per-file table does not list was not run.  A *PLAN* row whose shortfall
# text moved says so.  (The s532 round: 16 of 18 FIXED were such rows.)
{
  my $base = "$tmp/unver.rows.tsv";
  open my $fh, '>', $base or die;
  print $fh "fixture-dist\tdies.t\t0\t*PLAN*\tran 2 of 3, rc 255\t3 row(s)\t#999 (a cause)\n";
  print $fh "fixture-dist\tdies.t\t2\tdies late\t\t\t#999 (a cause)\n";
  print $fh "fixture-dist\tabsent.t\t1\tnot run\t\t\t#999 (a cause)\n";
  print $fh "fixture-dist\trows.t\t9\tgone now\t\t\t#999 (a cause)\n";
  close $fh;
  my $out = `perl \Q$root/tools/cpan-scoreboard.pl\E --diff \Q$base\E \Q$rows\E --board-baseline \Q$tsv\E --board-current \Q$tsv\E 2>&1`;
  like($out, qr/^\?\s+fixture-dist dies\.t: 1 blessed row\(s\) not reached \(the file ran 1 row\(s\)\)/m,
       'a blessed row above the row a stopped file reached is UNVERIFIED, never FIXED');
  like($out, qr/^\?\s+fixture-dist absent\.t: 1 blessed row\(s\) not reached \(file not in the current board\)/m,
       'a blessed row of a file the current board did not run is UNVERIFIED');
  like($out, qr/^MISMATCH \*PLAN\* fixture-dist dies\.t: blessed 'ran 2 of 3, rc 255', now 'ran 1 of 3, rc 255'$/m,
       'a *PLAN* row whose shortfall text moved prints a MISMATCH line');
  like($out, qr/^NEW\s+fixture-dist dies\.t #0 \*ABORT\*$/m,
       'an *ABORT* row the baseline does not hold is NEW, like any row (#6371)');
  like($out, qr/^4 NEW \/ 1 FIXED \/ 2 UNVERIFIED \/ 0 LOST$/m,
       'only the row of a file that ran its plan is FIXED; the summary counts UNVERIFIED');
}

# ── --dist-serial (#4381): a dist whose t-files depend on an EARLIER file's
# side effect (Template-Toolkit compile2.t reads the cache compile1.t writes)
# runs its files one at a time, in order, on two workers too.  b.t passes
# only when a.t (which sleeps first) has finished before b.t starts.
{
  my $sd = "$tmp/serial-dist";
  mkdir $sd; mkdir "$sd/t";
  open my $a, '>', "$sd/t/a.t" or die;
  print $a "use Test::More tests => 1;\nsleep 3;\nopen my \$f, '>', 't/marker' or die; close \$f;\nok(1, 'a wrote the marker');\n";
  close $a;
  open my $b, '>', "$sd/t/b.t" or die;
  print $b "use Test::More tests => 1;\nok(-e 't/marker', 'a.t ran to its end first');\nunlink 't/marker';\n";
  close $b;
  my ($st, $sr) = ("$tmp/serial.tsv", "$tmp/serial.rows.tsv");
  system("perl \Q$root/tools/cpan-scoreboard.pl\E --no-oracle --jobs 2 --timeout 120 "
       . "--tsv \Q$st\E --rows \Q$sr\E --dist-serial \Q$sd\E >$tmp/serial.out 2>&1") == 0
    or diag("scoreboard exited $?");
  my @t = do { open my $f, '<', $st or die; grep { /\S/ && !/^#/ } <$f> };
  chomp @t;
  is_deeply(\@t, ["serial-dist\ta.t\tPASS\t1\t0\t0", "serial-dist\tb.t\tPASS\t1\t0\t0"],
            '--dist-serial: the dist\'s files ran one at a time, in order (b.t saw a.t\'s marker)');
  # --dist-serial=REGEX: only the matching family is a chain (TT: ^compile).
  open my $c, '>', "$sd/t/c.t" or die;
  print $c "use Test::More tests => 1;\nok(1, 'c is independent');\n";
  close $c;
  system("perl \Q$root/tools/cpan-scoreboard.pl\E --no-oracle --jobs 2 --timeout 120 "
       . "--tsv \Q$st\E --rows \Q$sr\E --dist-serial=^[ab] \Q$sd\E >$tmp/serial2.out 2>&1") == 0
    or diag("scoreboard exited $?");
  @t = do { open my $f, '<', $st or die; grep { /\S/ && !/^#/ } <$f> };
  chomp @t;
  is_deeply(\@t, ["serial-dist\ta.t\tPASS\t1\t0\t0", "serial-dist\tb.t\tPASS\t1\t0\t0",
                  "serial-dist\tc.t\tPASS\t1\t0\t0"],
            '--dist-serial=REGEX: the matching files still run in order; the rest run beside them');
}

# ── THE PERL ORACLE, the SKIP verdict, MISMATCH (s531b, #4160 / ruling 4) ──
# The oracle is tools/t/fixture-oracle-perl: perl itself, except that with
# STUB_PERL_RUNS=1 it RUNS skipped.t (two rows).  Each run has its own oracle
# cache, so one run's answer is never another's.
{
  my $stub = "$FindBin::RealBin/fixture-oracle-perl";
  my $causes = "$tmp/causes.rows.tsv";
  open my $cf, '>', $causes or die;
  print $cf "fixture-dist\tskipped.t\t0\t*FILE*\t1..0\t\tPERL-SKIP (the fixture skips itself)\n";
  print $cf "fixture-dist\trows.t\t2\tfixture named fail\t'2'\t'3'\tPERL-FAILS (perl fails it too)\n";
  print $cf "fixture-dist\trows.t\t0\tfixture named pass\t\t\tPERL-FAILS (a stale claim: perl passes it)\n";
  print $cf "fixture-dist\trows.t\t3\t\t\t\t#77 (an unnamed failure)\n";
  print $cf "fixture-dist\tdies.t\t0\t*PLAN*\tran 1 of 3, rc 255\t3 row(s)\tNS:ns-xs (a ruled whole-file row)\n";
  close $cf;
  my $board = sub {
    my ($tag, %env) = @_;
    local @ENV{keys %env} = values %env;
    local $ENV{PCL_ORACLE_CACHE} = "$tmp/oracle-$tag";
    my $out = `perl \Q$root/tools/cpan-scoreboard.pl\E --jobs 2 --oracle-perl \Q$stub\E --causes \Q$causes\E --tsv \Q$tmp/$tag.tsv\E --rows \Q$tmp/$tag.rows.tsv\E \Q$dist\E 2>&1`;
    my @t = do { open my $f, '<', "$tmp/$tag.tsv" or die; grep { /\S/ } <$f> };
    chomp @t;
    return ($out, \@t);
  };

  my ($out, $t) = $board->('skip');
  is((grep { /\tskipped\.t\t/ } @$t)[0], "fixture-dist\tskipped.t\tSKIP\t0\t0\t0",
     'SKIP: PCL prints 1..0 # SKIP and the perl oracle skips the file too');
  like($out, qr/^  -- 0 PASS \/ 2 PARTIAL \/ 0 FAIL \/ 1 SKIP of 3$/m, 'SKIP has its own column in the per-dist line');
  like($out, qr/^== TOTAL: 0 PASS \/ 2 PARTIAL \/ 0 FAIL \/ 1 SKIP of 3 file\(s\); 3 ok, 2 not ok$/m, '... and in the totals');
  my @rl = do { open my $f, '<', "$tmp/skip.rows.tsv" or die; grep { /\S/ && !/^#/ } <$f> };
  ok((grep { /\tskipped\.t\t0\t\*FILE\*\t/ } @rl), 'a SKIP file still gets its *FILE* row (the blessed PERL-SKIP row is its record)');
  like($out, qr/not ok rows: 1 ours \/ 0 ruled \/ 1 perl's \/ 0 harness \/ 0 unblessed; \+ 2 assertion\(s\) never reached behind 1 whole-file row\(s\) \(0 of them ours\)/,
       'the split: each failing row by its blessed cause; a SKIP file hides nothing; ran 1 of 3 hides 2');
  like($out, qr/^MISMATCH PERL-FAILS fixture-dist rows\.t "fixture named pass": perl's row is ok$/m,
       'MISMATCH fires for a PERL-FAILS claim perl\'s own run contradicts');
  unlike($out, qr/MISMATCH PERL-SKIP/, 'no MISMATCH for a PERL-SKIP claim perl confirms');
  like($out, qr/^ORACLE: 3 file\(s\) -- 0 cached, 3 measured/m, 'the oracle reports what it measured');

  ($out, $t) = $board->('runs', STUB_PERL_RUNS => 1);
  is((grep { /\tskipped\.t\t/ } @$t)[0], "fixture-dist\tskipped.t\tFAIL\t0\t0\t0",
     'a file PCL skips and perl RUNS reads FAIL, never SKIP');
  like($out, qr/^MISMATCH PERL-SKIP  fixture-dist skipped\.t: perl ran 2 row\(s\) \(ok 1, not ok 1\)$/m,
       'MISMATCH fires for a PERL-SKIP claim on a file perl runs');

  # --diff: the SKIP file's *FILE* row is in both files and its ok count is
  # 0 both ways, so the SKIP verdict moves neither FIXED nor LOST.
  my $bb = "$tmp/skip-base.tsv";
  open my $bf, '>', $bb or die;
  print $bf "fixture-dist\tdies.t\tPARTIAL\t1\t0\t0\nfixture-dist\trows.t\tPARTIAL\t2\t2\t0\nfixture-dist\tskipped.t\tFAIL\t0\t0\t0\n";
  close $bf;
  my $d = `perl \Q$root/tools/cpan-scoreboard.pl\E --diff \Q$causes\E \Q$tmp/skip.rows.tsv\E --board-baseline \Q$bb\E --board-current \Q$tmp/skip.tsv\E 2>&1`;
  unlike($d, qr/^(?:FIXED|LOST)\s+fixture-dist skipped\.t/m, '--diff: a SKIP file reports neither FIXED nor LOST');
}

# ── THE RECOVERY READER (tools/lib/PCLRecovery.pm; the companion's reading) ──
# ONE reading of `; PCL recovery: ...` for tools/run-perl-suite.pl and
# tools/run-dist-t.pl (rule 11).  The texts are what the companion has written
# into its signature column since s434, so a condition reads the same in both.
{
  my $r = PCLRecovery::read_recovery(
      "noise\n; PCL recovery: top-level form aborted (recovered): The function\n"
    . "MAIN::PL-NEW\nis undefined.\nok 3 - a row\n"
    . "; PCL recovery: top-level form aborted (recovered): second\n");
  is($r->{aborted}, 2, 'recovery: every per-form abort line is counted');
  is(PCLRecovery::abort_text($r), 'aborted-forms:2: The function MAIN::PL-NEW is undefined.',
     'recovery: the FIRST condition, up to three lines, cut at the next TAP line (the companion\'s text)');
  $r = PCLRecovery::read_recovery("; PCL recovery: top-level form aborted (recovered): PCL: statement not supported"
                                  . " at /srv/build/perl-5.40.3/t/op/substr.t line 12: <Foo=HASH(0x55d4f3a2b1c8)>\n");
  is(PCLRecovery::abort_text($r), 'aborted-forms:1: PCL: statement not supported at substr.t line N: <Foo=HASH(NxN)> ',
     'recovery: a deep path is its basename, digits are N, a hex address is NxN (stable between runs)');
  is(PCLRecovery::unreadable_text($r), '', 'recovery: no give-up line, no unreadable text');
  $r = PCLRecovery::read_recovery("; PCL recovery: unreadable form, stopping: READ error at 1234: too many colons\n");
  is($r->{aborted} . '|' . PCLRecovery::unreadable_text($r), '0|unreadable-form: READ error at N: too many colons',
     'recovery: the reader\'s give-up is its own text (the #1505 shape)');
  is(PCLRecovery::abort_text(PCLRecovery::read_recovery("ok 1\n")), '', 'recovery: a clean load has no abort text');
  is(length(PCLRecovery::abort_text(PCLRecovery::read_recovery(
       "; PCL recovery: top-level form aborted (recovered): " . ('x' x 300) . "\n"))),
     length('aborted-forms:1: ') + 90, 'recovery: the condition keeps the companion\'s 90-character budget');
}

# ── THE RECOVERY LOAD on the board (s550d, #6371) ───────────────────────────
# tools/run-dist-t.pl loads with pcl::p-load-with-recovery, as the sweep and
# the companion do: a die aborts its top-level form, the rows behind it run.
{
  my $ad = "$tmp/abort-dist";
  mkdir $ad; mkdir "$ad/t";
  my %t = (
    # dies at its third statement; every row behind the die passes, the plan
    # is met and the run exits 0 -- the abort ALONE keeps it from PASS.
    'abort-pass.t'    => "use Test::More tests => 3;\nok(1, 'before the die');\n"
                       . "die \"abort-pass fixture: dies at statement three\\n\";\n"
                       . "ok(1, 'behind the die, one');\nok(1, 'behind the die, two');\n",
    # a die INSIDE a subtest: the child is closed and its parent row written,
    # the die propagates and aborts the top-level form; the next row is a
    # TOP-LEVEL row again (the stream's indentation is the subtest's binding).
    'abort-subtest.t' => "use Test::More tests => 3;\nok(1, 'before the subtest');\n"
                       . "subtest 'dies inside' => sub {\n  plan tests => 2;\n  ok(1, 'inside, before the die');\n"
                       . "  die \"abort-subtest fixture: dies inside the subtest\\n\";\n  ok(1, 'inside, never reached');\n};\n"
                       . "is(2, 3, 'behind the subtest');\n",
    # a die while a row is being BUILT, with a stderr line pending without its
    # newline: the recovery's line is on stderr, on a line of its own, never in
    # the TAP (#3241).
    'abort-midrow.t'  => "use Test::More tests => 2;\n\$| = 1;\nprint STDERR 'half a stderr line';\n"
                       . "ok(1, 'first');\nis(sub { die \"abort-midrow fixture: dies while the row is built\\n\" }->(), 1, 'never written');\n"
                       . "ok(1, 'behind the die');\n",
    # a die before any row: *FILE* (DIED with the abort's condition, s550c's
    # face) and *ABORT*.
    'abort-norow.t'   => "use Test::More tests => 2;\ndie \"abort-norow fixture: dies before any row\\n\";\n",
  );
  for my $f (sort keys %t) { open my $fh, '>', "$ad/t/$f" or die; print $fh $t{$f}; close $fh }
  my ($at, $ar) = ("$tmp/abort.tsv", "$tmp/abort.rows.tsv");
  system("perl \Q$root/tools/cpan-scoreboard.pl\E --no-oracle --jobs 2 --timeout 120 "
       . "--tsv \Q$at\E --rows \Q$ar\E \Q$ad\E >$tmp/abort.out 2>&1") == 0
    or diag("scoreboard exited $?");
  my %tsv = map { chomp; my @f = split /\t/; ($f[1] => join('/', @f[2 .. 4])) }
            do { open my $f, '<', $at or die; grep { /\S/ } <$f> };
  my @rl = do { open my $f, '<', $ar or die; grep { /\S/ && !/^#/ } <$f> };
  chomp @rl;
  my %rows; push @{ $rows{ (split /\t/)[1] } }, join("\t", (split /\t/, $_, -1)[2 .. 5]) for @rl;
  my $rowtext = join("\n", @rl);

  is($tsv{'abort-pass.t'}, 'PARTIAL/3/0', 'a file that dies at its third statement: the rows behind the die are counted (3 ok)');
  is_deeply($rows{'abort-pass.t'},
            ["0\t*ABORT*\taborted-forms:1: abort-pass fixture: dies at statement three\tno aborted form"],
            '... and its ONE failing row is *ABORT*: every row passed and the plan was met, yet it is not PASS');
  is($tsv{'abort-subtest.t'}, 'PARTIAL/1/2', 'a die inside a subtest: the subtest row and the row behind it are counted');
  is_deeply($rows{'abort-subtest.t'},
            ["0\t*ABORT*\taborted-forms:1: abort-subtest fixture: dies inside the subtest\tno aborted form",
             "2\tdies inside\t\t", "3\tbehind the subtest\t'2'\t'3'"],
            '... the row behind it is a TOP-LEVEL row (number 3, got / expected), and the plan is met: no *PLAN*');
  is($tsv{'abort-midrow.t'}, 'PARTIAL/2/0', 'a die while a row is built: the row behind it is counted');
  is_deeply($rows{'abort-midrow.t'},
            ["0\t*ABORT*\taborted-forms:1: abort-midrow fixture: dies while the row is built\tno aborted form"],
            '... the abort text is the condition alone (not glued to the pending stderr line)');
  is($tsv{'abort-norow.t'}, 'FAIL/0/0', 'a die before any row: FAIL');
  is_deeply($rows{'abort-norow.t'},
            ["0\t*FILE*\tDIED: abort-norow fixture: dies before any row\t2 row(s)",
             "0\t*ABORT*\taborted-forms:1: abort-norow fixture: dies before any row\tno aborted form"],
            '... with *FILE* and *ABORT* side by side (two keys, each stable)');
  unlike($rowtext, qr/PCL recovery/, 'no recovery line reaches a row');
  like(do { local $/; open my $f, '<', "$tmp/abort.out" or die; <$f> },
       qr/^== TOTAL: 0 PASS \/ 3 PARTIAL \/ 1 FAIL \/ 0 SKIP of 4 file\(s\); 6 ok, 2 not ok$/m,
       'the totals: no PASS among four aborted files, 6 ok / 2 not ok counted behind and before the dies');
  # THE DIED FACE under recovery (s550c on s550d): a zero-row file whose load
  # aborted exits 0, so DIED is read from the recovery line (PCLFaces); the
  # FACES line does not count it -- the abort is counted once, by the split.
  my $aout = do { local $/; open my $f, '<', "$tmp/abort.out" or die; <$f> };
  like($aout, qr/^\s+FAIL\s+abort-norow\.t\s.*rc=0  DIED$/m,
       'a zero-row file whose load aborted shows the DIED face on its line (exit 0)') or diag($aout);
  like($aout, qr/^FACES: transpile-fail 0, exhausted 0, files with drops 0$/m,
       '... and the FACES line does not count it (no double count beside *ABORT*)');

  # The streams of the midrow file, as run-dist-t.pl's plain mode shows them:
  # stdout is the TAP alone, stderr has the recovery line on a line of its own.
  my $so = `cd / && "$root/tools/run-dist-t.pl" "$ad" t/abort-midrow.t 2>$tmp/midrow.err`;
  my $se = do { local $/; open my $f, '<', "$tmp/midrow.err" or die; <$f> } // '';
  unlike($so, qr/PCL recovery/, 'the recovery line is not on the TAP stream (stdout alone is parsed, #3241)');
  like($so, qr/^ok 2 - behind the die$/m, 'the row behind the die is a whole TAP line');
  like($se, qr/^half a stderr line\n?; PCL recovery: top-level form aborted \(recovered\): abort-midrow fixture/m,
       'the recovery line starts on a line of its own on stderr, after the pending half line');
  my $rs = `cd / && "$root/tools/run-dist-t.pl" --rows "$ad" t/abort-pass.t 2>/dev/null`;
  like($rs, qr/^RECOVERY\t1\taborted-forms:1: abort-pass fixture: dies at statement three ?\t$/m,
       'run-dist-t --rows reports the recovery: the count, the abort text, no give-up');
}

# ── the reader's GIVE-UP and SKIP under recovery: a STUB runner ────────────
# No valid Perl makes the emitted CL unreadable today (#419 and #1505 were the
# last shapes, both fixed), so these rows run a byte COPY of the scoreboard in
# a temp tree whose tools/run-dist-t.pl prints canned --rows answers.
{
  my $fake = "$tmp/fake";
  mkdir $fake; mkdir "$fake/tools";
  copy("$root/tools/cpan-scoreboard.pl", "$fake/tools/cpan-scoreboard.pl") or die "copy: $!";
  symlink(Cwd::abs_path("$root/tools/lib"), "$fake/tools/lib") or die "symlink: $!";
  open my $s, '>', "$fake/tools/run-dist-t.pl" or die;
  print $s <<'STUB';
#!/usr/bin/env perl
# A stub of tools/run-dist-t.pl for tools/t/cpan-scoreboard.t: canned answers.
my $t = $ARGV[-1]; $t =~ s{.*/}{};
if (grep { $_ eq '--oracle-only' } @ARGV) {
  print $t eq 'abort-skip.t' ? "PERL\t0\t# SKIP why\t0\t0\t0\n" : "PERL\t2\t\t2\t0\t0\n";
  print "ORACLE\tmeasured\t0.01\n"; exit 0;
}
my %a = (
  'unread-met.t'  => [2, 0, "0\t0\t1", "2\t", "0\t\tunreadable-form: READ error at N: too many colons"],
  'unread-none.t' => [0, 0, "0\t0\t0", "\t",  "0\t\tunreadable-form: READ error at N: too many colons"],
  'abort-skip.t'  => [0, 0, "0\t0\t0", "0\t# SKIP why", "1\taborted-forms:1: boom \t"],
);
my $r = $a{$t} or die "stub: no answer for $t\n";
print "pass=$r->[0] fail=$r->[1]  ($t)\nSBCL\t$r->[2]\nPLAN\t$r->[3]\nRECOVERY\t$r->[4]\n";
STUB
  close $s;
  chmod 0755, "$fake/tools/run-dist-t.pl", "$fake/tools/cpan-scoreboard.pl";
  my $fd = "$tmp/fake-dist";
  mkdir $fd; mkdir "$fd/t";
  for my $f (qw(unread-met.t unread-none.t abort-skip.t)) { open my $fh, '>', "$fd/t/$f" or die; close $fh }
  my $out = `perl \Q$fake/tools/cpan-scoreboard.pl\E --jobs 1 --tsv \Q$tmp/fake.tsv\E --rows \Q$tmp/fake.rows.tsv\E \Q$fd\E 2>&1`;
  my %tsv = map { chomp; my @f = split /\t/; ($f[1] => join('/', @f[2 .. 4])) }
            do { open my $f, '<', "$tmp/fake.tsv" or die "no table: $out"; grep { /\S/ } <$f> };
  my @rl = do { open my $f, '<', "$tmp/fake.rows.tsv" or die; grep { /\S/ && !/^#/ } <$f> };
  chomp @rl;
  my %rows; push @{ $rows{ (split /\t/)[1] } }, join("\t", (split /\t/, $_, -1)[2 .. 5]) for @rl;
  is($tsv{'unread-met.t'}, 'PARTIAL/2/0', 'a reader give-up after a met plan is never PASS');
  is_deeply($rows{'unread-met.t'}, ["0\t*PLAN*\tran 2 of 2, rc 0, unreadable-form: READ error at N: too many colons\t2 row(s)"],
            '... its *PLAN* row carries the give-up text');
  is_deeply($rows{'unread-none.t'}, ["0\t*FILE*\tno TAP rows (rc=0), unreadable-form: READ error at N: too many colons\tTAP rows"],
            'a reader give-up before any row: the *FILE* row carries the give-up text');
  is($tsv{'abort-skip.t'}, 'FAIL/0/0', 'a file that aborted a form and then skipped is FAIL, never SKIP (perl skips it)');
  is_deeply($rows{'abort-skip.t'}, ["0\t*FILE*\t1..0 # SKIP why (rc=0)\t0 row(s)", "0\t*ABORT*\taborted-forms:1: boom\tno aborted form"],
            '... with its *ABORT* row (the cell has no trailing blank)');
  # --diff: an *ABORT* row whose text moved prints a MISMATCH line.
  my $mb = "$tmp/mismatch.rows.tsv";
  open my $mf, '>', $mb or die;
  print $mf "fake-dist\tabort-skip.t\t0\t*ABORT*\taborted-forms:2: boom\tno aborted form\t#999 (a cause)\n";
  close $mf;
  my $d = `perl \Q$root/tools/cpan-scoreboard.pl\E --diff \Q$mb\E \Q$tmp/fake.rows.tsv\E 2>&1`;
  like($d, qr/^MISMATCH \*ABORT\* fake-dist abort-skip\.t: blessed 'aborted-forms:2: boom', now 'aborted-forms:1: boom'$/m,
       'an *ABORT* row whose count or condition moved prints a MISMATCH line');
}
# ── THE FACES (s550c, #6372; tools/lib/PCLFaces.pm) ────────────────────────
# A file pl2cl refuses keeps its FAIL verdict and its *FILE* row, whose got
# column now says TRANSPILE-FAIL and the refusal's first line; a file with a
# dropped statement shows drops=N; the run prints ONE FACES line.
{
  my $fd = "$tmp/faces-dist";
  mkdir $fd; mkdir "$fd/t";
  open my $a, '>', "$fd/t/tfail.t" or die;
  print $a "{ package tmp; our \@c = (1,2);\n  package main;\n  { my \@c = (9); }\n  print \"\@c\\n\";\n}\n";
  close $a;
  open my $b, '>', "$fd/t/drop.t" or die;
  print $b "my \$x = 1;\nsub f :lvalue { \$x }\nprint \"1..1\\n\";\nprint \"ok 1\\n\";\nif (0) { f() = 3 }\n";
  close $b;
  my ($ft, $fr) = ("$tmp/faces.tsv", "$tmp/faces.rows.tsv");
  my $fo = `perl \Q$root/tools/cpan-scoreboard.pl\E --no-oracle --jobs 2 --timeout 120 --tsv \Q$ft\E --rows \Q$fr\E \Q$fd\E 2>&1`;
  my @t = do { open my $f, '<', $ft or die; grep { /\S/ && !/^#/ } <$f> };
  chomp @t;
  is_deeply(\@t, ["faces-dist\tdrop.t\tPASS\t1\t0\t0", "faces-dist\ttfail.t\tFAIL\t0\t0\t2"],
            'the faces change no verdict: the refused file is FAIL 0/0 rc 2, the file with a drop PASSES');
  my @r = do { open my $f, '<', $fr or die; grep { /\S/ && !/^#/ } <$f> };
  like((grep { /\ttfail\.t\t/ } @r)[0] // '', qr/^faces-dist\ttfail\.t\t0\t\*FILE\*\tTRANSPILE-FAIL: PCL: unsupported: `our` alias/,
       "the refused file's *FILE* row says TRANSPILE-FAIL and the refusal's first line");
  like($fo, qr/^\s+PASS\s+drop\.t\s.*\bdrops=1$/m, 'the per-file line shows the drop count') or diag($fo);
  like($fo, qr/^FACES: transpile-fail 1, exhausted 0, files with drops 1$/m, 'the run prints the FACES line')
    or diag($fo);
}
# The reading itself (no SBCL): the heap abort is EXHAUSTED whatever else was
# printed, a drop is counted once per site across the transpile's and the
# run's stderr, and a clean zero-row exit is none of the faces.
is_deeply([PCLFaces::face(stderr => "ok\nHeap exhausted during garbage collection: 0 bytes available\nfatal\n", rows => 2, rc => 1)],
          ['EXHAUSTED', 'Heap exhausted during garbage collection: 0 bytes available'],
          'PCLFaces: the heap abort text is EXHAUSTED, with its line, rows or not');
is(PCLFaces::drop_count("PCL: statement dropped at a.t line 3: x -- y\n",
                        "PCL: statement dropped at a.t line 3: x -- y\nPCL: statement dropped at a.t line 9: z -- y\n"),
   2, 'PCLFaces: drops are DISTINCT sites over both texts');
is_deeply([PCLFaces::face(stderr => '', rows => 0, rc => 0)], ['', ''], 'PCLFaces: a clean exit with no rows is none of the faces');
