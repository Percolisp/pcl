#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# tap-exit-01.t — A Test::More RUN ENDS AS Test::Builder ENDS IT (task #3651).
#
# perl's Test::Builder sets the program's EXIT STATUS at its END: the number of
# failed rows (at most 254), else 255 when the plan was not met (too few, too
# many, none at all: "# No tests run!"), else 254 for rows run with no plan and
# no done_testing -- and a non-zero status the program was ALREADY leaving with
# (a die, `exit N', an END that set $?) is kept and announced: "# Looks like
# your test exited with N just after M."  PCL's TAP layer (cl/pcl-test.lisp)
# never set the status, so every failing Test::More file exited 0, and two of
# its closing lines were not Test::Builder's ("planned 1 tests", "planned 3
# tests but ran 0" where perl says "No tests run!").
#
# A file driven by perl's t/test.pl keeps that harness's ending, which sets NO
# status (perl-tests/ under the sweep): the last two rows load the TAP layer
# directly, the way the sweep does, and assert rc 0 for a failing row and the
# PCL-EXIT fact line for an explicit exit (tools/lib/PCLTap.pm reads it).
#
# perl 5.40.3 IS the oracle for the Test::More rows: the same program both
# ways; the closing lines are compared STREAM BY STREAM -- perl writes them on
# STDERR, and since #6140 (s548c) so does PCL's TAP layer; PCL_TAP_DIAG=stdout
# (the runners' switch) keeps every line on the TAP stream as before.

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempdir);
use FindBin qw($RealBin);
use lib $RealBin;
use PCLCore;

my $project_root = "$RealBin/../..";
my $pl2cl        = "$project_root/pl2cl";
my $runtime      = "$project_root/cl/pcl-runtime.lisp";
my $testlib      = "$project_root/cl/pcl-test.lisp";
my @sbcl_rt      = PCLCore::sbcl_prefix($runtime);

plan skip_all => "pl2cl not found" unless -x $pl2cl;
plan skip_all => "sbcl not found"  unless `which sbcl 2>/dev/null`;

my $workdir = tempdir(CLEANUP => 1);

# The closing lines Test::Builder writes, and only those.
sub ending { join "\n", grep { /^# (?:Looks like|No tests run|Tests were run)/ } split /\n/, $_[0] }

sub slurp { my ($p) = @_; open(my $f, '<', $p) or return ''; local $/; my $c = <$f>; $c // '' }

# The ENVIRONMENT of a PCL run (`PCL_TAP_DIAG=stdout' for the runners' view).
our $pcl_env = '';
sub run_pcl {
    my ($tag, $body, @preload) = @_;
    my $src = "$workdir/$tag.pl";
    open(my $s, '>', $src) or die; print {$s} $body; close $s;
    my $cl_code = `$pl2cl $src 2>/dev/null`;
    my $cl_file = "$workdir/$tag.lisp";
    open(my $c, '>', $cl_file) or die; print {$c} $cl_code; close $c;
    my $pre = join ' ', map { "--load $_" } @preload;
    system("$pcl_env sbcl @sbcl_rt $pre --load $cl_file >$workdir/$tag.out 2>$workdir/$tag.err");
    return ($? >> 8, slurp("$workdir/$tag.out"), slurp("$workdir/$tag.err"));
}

my @cases = (
  ['f2',       "use Test::More tests => 3; ok(1,'a'); ok(0,'b'); ok(0,'c');\n"],
  ['f1m',      "use Test::More tests => 5; ok(1,'a'); ok(0,'b');\n"],
  ['extra',    "use Test::More tests => 1; ok(1,'a'); ok(1,'b');\n"],
  ['dtf',      "use Test::More; ok(1,'a'); ok(0,'b'); done_testing;\n"],
  ['dtn',      "use Test::More; ok(1,'a'); done_testing(3);\n"],
  ['zero',     "use Test::More tests => 3;\n"],
  ['die',      "use Test::More tests => 3; ok(1,'a'); die \"dead\\n\";\n"],
  ['endq',     "use Test::More tests => 1; ok(1,'a'); END { \$? = 7 }\n"],
  ['ex3',      "use Test::More tests => 2; ok(1,'a'); ok(1,'b'); exit 3;\n"],
  ['exb',      "use Test::More tests => 3; exit 4;\n"],
  ['noplan',   "use Test::More; ok(1,'a'); ok(0,'b');\n"],
  ['noplanok', "use Test::More; ok(1,'a');\n"],
  ['nop',      "use Test::More 'no_plan'; ok(1,'a'); ok(0,'b');\n"],
  ['todo',     "use Test::More tests => 2; ok(1,'a'); TODO: { local \$TODO = 'x'; ok(0,'b'); }\n"],
  ['many',     "use Test::More tests => 300; ok(0) for 1..300;\n"],
  ['endset',   "use Test::More tests => 2; ok(0,'a'); ok(1,'b'); END { print \"end sees \$?\\n\" }\n"],
  ['bail',     "use Test::More tests => 3; ok(1); BAIL_OUT('stop');\n"],
  ['skip',     "use Test::More skip_all => 'why'; ok(1);\n"],
  ['ok',       "use Test::More tests => 2; ok(1,'a'); ok(1,'b');\n"],
);

for my $c (@cases) {
    my ($tag, $body) = @$c;
    my $src = "$workdir/$tag.perl.pl";
    open(my $s, '>', $src) or die; print {$s} $body; close $s;
    system("$^X $src >$workdir/$tag.perl.out 2>$workdir/$tag.perl.err");
    my $perl_rc = $? >> 8;
    my $perl_end = ending(slurp("$workdir/$tag.perl.out")) . "\n--STDERR--\n" . ending(slurp("$workdir/$tag.perl.err"));
    my ($pcl_rc, $pcl_out, $pcl_err) = run_pcl($tag, $body);
    is($pcl_rc, $perl_rc, "$tag: exit status is Test::Builder's ($perl_rc)");
    is(ending($pcl_out) . "\n--STDERR--\n" . ending($pcl_err), $perl_end,
       "$tag: the closing lines are Test::Builder's, on its streams (#6140)");
}

# done_testing in a Test::More run (#4282 (c), s545b): Test::Builder prints a
# plan line only when none was printed -- no plan yet, or no_plan's -- and
# FAILS a row when a declared plan disagrees with N (without N: with the rows
# run).  The layer printed `1..N' at every done_testing, so a declared plan
# came twice on every run (and no_plan's too).  The TAP lines (every line but
# the `#' comments, which PCL writes to stdout and perl to stderr) and the
# exit status are perl's.  INVERSE: on b71c3dcd dt-tests, dt-tests-n,
# dt-noplan and dt-plan-rt print a second plan line, dt-short prints `1..2'
# where perl fails a row (exit 0 where perl's is 1).
sub tap_lines { join "\n", grep { !/^#/ } split /\n/, $_[0] }
for my $c (['dt-tests',   "use Test::More tests => 2; ok(1,'a'); ok(1,'b'); done_testing();\n"],
           ['dt-tests-n', "use Test::More tests => 2; ok(1,'a'); ok(1,'b'); done_testing(2);\n"],
           ['dt-noplan',  "use Test::More 'no_plan'; ok(1,'a'); done_testing;\n"],
           ['dt-plan-rt', "use Test::More; plan(tests => 1); ok(1,'a'); done_testing(1);\n"],
           ['dt-short',   "use Test::More tests => 3; ok(1,'a'); ok(1,'b'); done_testing();\n"]) {
    my ($tag, $body) = @$c;
    my $src = "$workdir/$tag.perl.pl";
    open(my $s, '>', $src) or die; print {$s} $body; close $s;
    system("$^X $src >$workdir/$tag.perl.out 2>$workdir/$tag.perl.err");
    my $perl_rc = $? >> 8;
    my ($pcl_rc, $pcl_out) = run_pcl($tag, $body);
    is(tap_lines($pcl_out) . " rc:$pcl_rc", tap_lines(slurp("$workdir/$tag.perl.out")) . " rc:$perl_rc",
       "$tag: done_testing's plan line and verdict are Test::Builder's");
}

# A fork CHILD writes no ending (#6144, s548c): Test::Builder records the
# ORIGINAL pid when Test::More loads and its _ending does nothing in another
# process, plan or no plan; a fork inside a subtest leaves the subtest to the
# parent (a child whose CODE returns warns "Forked inside subtest, but subtest
# never finished!" and exits 255).  The layer compared $$ with the pid that set
# the PLAN, so a done_testing program's child (no plan yet) wrote `# Tests were
# run but no plan ...' and exited 254, and a child leaving a subtest wrote the
# subtest's plan and parent row.  The TAP rows (every line but the `#' ones)
# and the exit status are perl's.  INVERSE: on 4b29da03 all three differ.
sub tap_rows { join "\n", grep { !/^\s*#/ } split /\n/, $_[0] }
for my $c (['fk-dt',      "use Test::More; ok(1, 'one'); my \$pid = fork;\n"
                        . "if (\$pid == 0) { open STDOUT, '>', '/dev/null'; exit 0 }\n"
                        . "waitpid \$pid, 0; is(\$? >> 8, 0, 'child exit 0'); done_testing;\n"],
           ['fk-subtest', "use Test::More; subtest 'forky' => sub { ok(1, 'in'); my \$pid = fork;\n"
                        . "  if (\$pid == 0) { exit 0 } waitpid \$pid, 0; is(\$? >> 8, 0, 'child status') };\n"
                        . "ok(1, 'after'); done_testing;\n"],
           ['fk-st-ret',  "use Test::More; my \$pid; subtest 'forky' => sub { ok(1, 'in'); \$pid = fork;\n"
                        . "  if (\$pid == 0) { ok(1, 'in child'); return } waitpid \$pid, 0;\n"
                        . "  is(\$? >> 8, 0, 'child status') };\n"
                        . "exit 0 if \$pid == 0; ok(1, 'after'); done_testing;\n"]) {
    my ($tag, $body) = @$c;
    my $src = "$workdir/$tag.perl.pl";
    open(my $s, '>', $src) or die; print {$s} $body; close $s;
    system("$^X $src >$workdir/$tag.perl.out 2>$workdir/$tag.perl.err");
    my $perl_rc = $? >> 8;
    my ($pcl_rc, $pcl_out) = run_pcl($tag, $body);
    is(tap_rows($pcl_out) . " rc:$pcl_rc", tap_rows(slurp("$workdir/$tag.perl.out")) . " rc:$perl_rc",
       "$tag: a fork child writes no TAP ending and keeps its own status (#6144)");
    if ($tag eq 'fk-st-ret') {
        my ($want) = slurp("$workdir/$tag.perl.err") =~ /^(Forked inside subtest.*)$/m;
        my ($got)  = slurp("$workdir/$tag.err") =~ /^(Forked inside subtest.*)$/m;
        is($got, $want, "$tag: a child whose subtest CODE returns says what Test::Builder says (#6144)");
    }
}

# TWO STREAMS (#6140, s548c): perl's Test::Builder writes `diag', a failing
# row's diagnostics and the ending to STDERR, `note' and the rows to STDOUT,
# and a TODO row's diagnostics to STDOUT.  The layer wrote every line to the
# TAP stream; that stays the RUNNERS' switch, PCL_TAP_DIAG=stdout (the board,
# the sweep and the companion read a failing row's got / expected from the
# lines after it, #3241).  Each program is run by perl and by PCL from the SAME
# file, so the `at FILE line N.' lines compare.  INVERSE: on 4b29da03 all six
# rows fail (one stream; no `Failed test' header; no TODO diagnostics; the
# switch's value never read).
sub run_both {
    my ($tag, $body, $env) = @_;
    my $src = "$workdir/$tag.pl";
    open(my $s, '>', $src) or die; print {$s} $body; close $s;
    system("$^X $src >$workdir/$tag.perl.out 2>$workdir/$tag.perl.err");
    my $perl_rc = $? >> 8;
    system("$^X $src >$workdir/$tag.perl.both 2>&1");
    local $pcl_env = $env // '';
    my ($rc, $out, $err) = run_pcl($tag, $body);
    return ({ rc => $perl_rc, out => slurp("$workdir/$tag.perl.out"), err => slurp("$workdir/$tag.perl.err"),
              both => slurp("$workdir/$tag.perl.both") },
            { rc => $rc, out => $out, err => $err });
}
sub streams { my ($r) = @_; "rc:$r->{rc}\n--STDOUT--\n$r->{out}--STDERR--\n$r->{err}" }
{
    # (a) the census's reproducer (repro/t2.t): three diag lines around two rows.
    my $t2 = "use Test::More tests => 2;\ndiag(\"before\");\nok(1);\ndiag(\"mid\");\nok(1);\ndiag(\"after\");\n";
    my ($p, $c) = run_both('st-t2', $t2);
    is(streams($c), streams($p), 'st-t2: diag lines on STDERR, the rows on STDOUT, as Test::Builder writes them (#6140)');
    # (b) the switch: under PCL_TAP_DIAG=stdout ONE stream, in perl's order (= perl's `2>&1'), and nothing
    # on STDERR -- while the default is (a)'s two.
    my ($p2, $c2) = run_both('st-t2-sw', $t2, 'env PCL_TAP_DIAG=stdout');
    is("$c2->{out}--STDERR--\n$c2->{err}--DEFAULT STDOUT--\n$c->{out}",
       "$p2->{both}--STDERR--\n--DEFAULT STDOUT--\n$p->{out}",
       'st-switch: PCL_TAP_DIAG=stdout keeps every line on the TAP stream; unset, the streams split (#6140)');
    # (c) any other value dies at the first TAP line, naming the legal ones.
    my (undef, $c3) = run_both('st-typo', $t2, 'env PCL_TAP_DIAG=stdot');
    ok($c3->{rc} != 0 && $c3->{err} =~ /PCL_TAP_DIAG=stdot: the value must be stdout or stderr/,
       'st-typo: PCL_TAP_DIAG=stdot dies naming stdout and stderr (#6140)');
    # (d) a failing row inside a TODO keeps its diagnostics on STDOUT (todo_output), a diag there too.
    my ($p4, $c4) = run_both('st-todo', "use Test::More tests => 2;\nTODO: {\n  local \$TODO = 'later';\n"
                                      . "  ok(0, 'not yet');\n  diag('in the todo');\n}\nok(1, 'a');\n");
    is(streams($c4), streams($p4), 'st-todo: a failing TODO row writes `Failed (TODO) test` and its diag on STDOUT (#6140)');
    # (e) a failing row outside a TODO: its `Failed test` header, `at` line and the ending on STDERR --
    # under a harness (HARNESS_ACTIVE) a header that follows a STDOUT line starts with an empty line
    # (Test2::Formatter::TAP); without one it does not.  Both ways, so the row does not depend on prove.
    my $fail = "use Test::More tests => 3;\nok(1, 'a');\nok(0, 'b');\nok(0);\nnote('a note');\n";
    for my $harness (1, 0) {
        local $ENV{HARNESS_ACTIVE} = $harness ? 1 : undef;
        delete $ENV{HARNESS_ACTIVE} unless $harness;
        my ($p5, $c5) = run_both("st-fail$harness", $fail);
        is(streams($c5), streams($p5), "st-fail (HARNESS_ACTIVE " . ($harness ? 'set' : 'unset')
           . "): a failing row's header and the ending on STDERR, `note` on STDOUT (#6140)");
    }
    # A test module written on Test::Builder::Module (#6627, s553e): its import
    # sets the plan, honours `import => [...]`, records exported_to and keeps
    # the module's own import_extra; a failing row's header names the line that
    # CALLED the module's sub ($Test::Builder::Level counts from it); an undef
    # name is no name.  INVERSE: on 620b4bb9 the `use` dies on
    # Test2::API::test2_in_preload.
    mkdir "$workdir/$_" for 'tbm', 'tbm/My';
    open(my $m, '>', "$workdir/tbm/My/Same.pm") or die;
    print {$m} <<'PM'; close $m;
package My::Same; use strict; use warnings;
use base qw( Test::Builder::Module );
our @EXPORT = qw( same_ref ); our @EXPORT_OK = qw( big ); our $extra = 0;
sub import_extra { my ($c, $l) = @_; @$l = grep { $_ ne ':x' or ($extra++, 0) } map { $_ // '' } @$l }
sub same_ref { my ($x, $y, $name) = @_; my $tb = __PACKAGE__->builder;
  return $tb->ok($x == $y, $name) || $tb->diag("not the same") }
sub big { local $Test::Builder::Level = $Test::Builder::Level + 1; return _big(@_) }
sub _big { __PACKAGE__->builder->ok($_[0] > 10, $_[1]) }
1;
PM
    my ($pm, $cm) = run_both('st-tbm', "use lib '$workdir/tbm';\n" . <<'PL');
use My::Same ':x', tests => 6, import => [qw(same_ref big)];
my $r = [];
same_ref($r, $r, 'same');
same_ref($r, [], 'other');
big(11, 'big');
big(3, 'small');
same_ref($r, $r);
package Other;
My::Same->import(import => ['big']);
big(12);
print "# ", Test::Builder::Module->builder->exported_to, " $My::Same::extra ",
  My::Same->isa('Exporter') ? 1 : 0, defined &Other::same_ref ? 1 : 0, "\n";
PL
    is(streams($cm), streams($pm), 'st-tbm: a module on Test::Builder::Module exports, plans and names its caller (#6627)');
}

# cmp_ok runs the OPERATOR ITSELF (#7562, s555ae): an overloaded operand's own
# method decides, a method that dies is a failing row with perl's text, and any
# operator perl parses works.  INVERSE (ad1f49361): the addresses of the two
# objects were compared, `&&' / `**' were refused, and the die was lost.
{
    my ($p, $c) = run_both('st-cmp', <<'PL');
use Test::More; my $calls = 0;
{ package Num; use overload '==' => sub { $calls++; $_[0][0] == $_[1][0] }, '!=' => sub { $_[0][0] != $_[1][0] }, 'eq' => sub { 1 }, '""' => sub { "num" }; sub new { bless [$_[1]], $_[0] } }
{ package Bad; use overload '==' => sub { die "no compare\n" }, '""' => sub { "bad" }; sub new { bless [], shift } }
cmp_ok(Num->new(1), '==', Num->new(1), "own ==");
cmp_ok(Num->new(1), '!=', Num->new(1), "own != fails");
cmp_ok(Num->new(1), 'eq', "zzz", "own eq");
cmp_ok(Bad->new, '==', 3, "dies");
cmp_ok(1, '&&', 2, "and"); cmp_ok(2, '**', 3, "pow"); cmp_ok(5, '%', 5, "mod fails");
{ my $n = 9 ** 9 ** 9; $n = $n - $n; cmp_ok($n, '==', $n, "nan"); }
cmp_ok(18446744073709551615, '==', 18446744073709551614, "uv");
$@ = "kept"; cmp_ok(1, '==', 1, "x"); print "# $calls [$@]\n";
done_testing;
PL
    is(streams($c), streams($p), 'st-cmp: cmp_ok asks the operator, overloaded, dying or outside the usual set (#7562)');
}

# like with a STRING pattern, and the eq_* comparisons of nested data.
{
    my ($p, $c) = run_both('st-strre', <<'PL');
use Test::More;
like("<p>comtelnetters</p>", '/[^<[:space:]]{10}/', 'posix in a negated class');
like("a/b", 'm{a/b}', "m"); like("ABC", '/abc/i', "flag"); unlike("abc", '/[[:digit:]]/', "digit");
print eq_hash({ a => [1] }, { a => [1] }) ? 1 : 0, eq_hash({ a => [1] }, { a => [2] }) ? 1 : 0,
  eq_array([[1], { b => 2 }], [[1], { b => 2 }]) ? 1 : 0, eq_set([[1], 2], [2, [1]]) ? 1 : 0, "\n";
done_testing;
PL
    is(streams($c), streams($p), 'st-strre: a string pattern with a POSIX class, eq_hash / eq_array / eq_set of nested data (#6632 #7408)');
}

# A failing subtest's own row names the line that called subtest, at every
# depth, though Test::Builder keeps these methods in a file of their own; explain
# in scalar context counts.  INVERSE (911d54f12): the scalar explain.
{
    my ($p, $c) = run_both('st-sub', <<'PL2');
use Test::More;
subtest "a" => sub { ok(0, "in a") };
sub deep { my $r = subtest("b", sub { subtest "c" => sub { ok(0, "in c") }; ok(1) }); return $r }
deep(); subtest "empty" => sub { 1 }; Test::More->builder->subtest("meth", sub { ok(0) });
print "# ", scalar(explain([1], "s", { a => 1 })), "\n";
done_testing;
PL2
    is(streams($c), streams($p), 'st-sub: where a failing subtest is at every depth, and explain in scalar context (s555ae)');
}

# ONE COUNTER beside the Test2 stack (#7563, s555ae): a program that has
# Test2::API gets perl's own Test::Builder over its hub, whichever was loaded
# first.  INVERSE (ad1f49361): two counters (`ok 2' twice), the plan of one.
{
    my ($p, $c) = run_both('st-test2', <<'PL');
use Test::More; ok(1, "early"); is(1, 1, "two");
require Test2::API; my $b = Test::More->builder;
sub cx { my $ctx = Test2::API->can("context")->(); $ctx->pass("through the context"); $ctx->release }
cx(); ok(1, "more"); print "# ", $b->current_test, " ", $b == Test::Builder->new ? 1 : 0, "\n";
subtest inner => sub { cx(); ok(1, "in") }; is_deeply([1], [2], "deep"); done_testing;
PL
    is(streams($c), streams($p), 'st-test2: rows through a Test2 context and through Test::More share one counter and plan (#7563)');
    ($p, $c) = run_both('st-tbt', <<'PL');
use Test::Builder::Tester tests => 1; use Test::More; test_out("not ok 1 - foo"); test_fail(+1);
fail("foo"); test_test("fail works");
PL
    is(streams($c), streams($p), 'st-tbt: Test::Builder::Tester captures the rows of a failing test (#6260)');
}

# The t/test.pl ending (the TAP layer preloaded as the runners do, its functions
# bound by t/test.pl itself since s555ae, no `use Test::More`): no status
# of its own, and a non-zero entry status announced by the PCL fact line.
{
    my $bind = qq{BEGIN { require "$project_root/perl-tests/t/test.pl" }\n};
    my ($rc, $out, $err) = run_pcl('h-fail', $bind . "plan(2); ok(1, 'a'); ok(0, 'b');\n", $testlib);
    is($rc, 0, 't/test.pl mode: a failing row leaves the exit status 0, as t/test.pl does');
    unlike($out . $err, qr/^# Looks like you failed/m, 't/test.pl mode: no Test::Builder failed-line, on either stream');
    # The fact line is a DIAGNOSTIC (#6140): on STDERR by default, on the TAP
    # stream under the runners' switch -- where tools/lib/PCLTap.pm reads it.
    ($rc, $out, $err) = run_pcl('h-exit', $bind . "plan(2); ok(1, 'a'); exit 3;\n", $testlib);
    is($rc, 3, 't/test.pl mode: an explicit exit keeps its status');
    ok($err =~ /^# PCL-EXIT status=3 after=1$/m && $out !~ /PCL-EXIT/,
       't/test.pl mode: the entry status is announced by the PCL fact line, on STDERR (#6140)');
    {
        local $pcl_env = 'env PCL_TAP_DIAG=stdout';
        ($rc, $out, $err) = run_pcl('h-exit-sw', $bind . "plan(2); ok(1, 'a'); exit 3;\n", $testlib);
    }
    ok($out =~ /^# PCL-EXIT status=3 after=1$/m && $err !~ /PCL-EXIT/,
       't/test.pl mode: under PCL_TAP_DIAG=stdout the fact line is on the TAP stream the runners read (#6140)');
    # A fresh_perl CHILD has the layer preloaded and never plans: its output
    # is perl's, fact line or not (perl-tests/blocks.t's `BEGIN{exit 1}').
    ($rc, $out, $err) = run_pcl('h-child', "print \"begin\\n\"; BEGIN { print \"b\\n\" } exit 1;\n", $testlib);
    is($rc, 1, 't/test.pl mode: a child that never used the layer keeps its exit status');
    unlike($out . $err, qr/PCL-EXIT/, 't/test.pl mode: and prints no fact line on either stream (it ran no row and set no plan)');
    # t/test.pl's done_testing prints `1..N' whatever was planned (`_print
    # "1..$n\n"'): that personality keeps it (#4282 (c) changed Test::More's).
    ($rc, $out) = run_pcl('h-dt', $bind . "plan(2); ok(1, 'a'); ok(1, 'b'); done_testing();\n", $testlib);
    is(tap_lines($out), "1..2\nok 1 - a\nok 2 - b\n1..2", 't/test.pl mode: done_testing prints its plan line unconditionally');
}

done_testing;
