#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# drop-die-01.t — THE FLIP (Option B phase 2's last step; ruled
# docs/fable-answers-s433.md §A.1, executed s435).
#
# A statement the compiler cannot lower used to be replaced by `nil`: the
# program ran on without it, and nothing at run time ever said so.  That is
# the #138 family — perl-tests/bless.t's drop was a TEST ROW that never ran,
# in a file the sweep reported as passing.  Now the statement is replaced by
# a `p-die` naming the file, line, source text and reason, so reaching it
# dies, perl-shaped and trappable.
#
# What each row is holding down:
#   1  the die is REACHED and TRAPPABLE — `$@` gets it, `eval` returns undef;
#   2  the statements before it ran, and the program continues after the eval
#      (the unit is the STATEMENT — that is what makes the flip affordable);
#   3  a drop the program never REACHES costs nothing at all;
#   4  the `;; PARSE ERROR: <reason>` comment survives BYTE-FOR-BYTE — the
#      census, tools/corpus-diff.pl's SILENT-DROP counter and both runners'
#      `drops` column all find drops by that exact text;
#   5  the transpile-time announcement and the emitted die name the SAME
#      statement.  They are built by ONE helper (Pl::Parser::_drop_site) for
#      exactly this reason: two spellings of the site would read as two
#      events.  This row is the guard on that seam;
#   6  the INVERSE — a program with no drop gets no die and no PARSE ERROR,
#      i.e. the flip is confined to the drop site;
#   7  a dropped statement containing a TILDE is still trappable.  This flip is
#      the first emitter to feed arbitrary user SOURCE TEXT to p-die, whose
#      no-location branch was `(error msg)` — i.e. the message was a CL FORMAT
#      CONTROL string.  `f() = ($x =~ /b/)` fed `~ ` to the format engine and
#      raised an untrappable sb-format:format-error that killed the whole file
#      instead of setting $@ (found in the s435 Fable review; the branch is
#      `(error "~A" msg)` now).  `=~` is common in the census families, so this
#      row guards the flip's central promise for the shapes most likely to hit
#      it.
#
# The shape under test is the lvalue-sub refusal (`f() = 7`), which stays a
# drop by design — docs/not-supported.md §Lvalue subroutines.  perl refuses
# the whole FILE at compile time; PCL is finer-grained, and that divergence
# is documented there, not asserted here.

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempfile);
use FindBin qw($RealBin);
use lib $RealBin;
use PCLCore;

my $project_root = "$RealBin/../..";
my $pl2cl        = "$project_root/pl2cl";
my $runtime      = "$project_root/cl/pcl-runtime.lisp";
my @sbcl_rt = PCLCore::sbcl_prefix($runtime);

plan skip_all => "pl2cl not found" unless -x $pl2cl;
plan skip_all => "sbcl not found"  unless `which sbcl 2>/dev/null`;

plan tests => 15;

sub write_pl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    return $pl_file;
}

# transpile_raw, not transpile: these rows MEAN to read the drop announcement,
# which PCLCore::transpile fails a row for (and rightly, everywhere else).
sub transpile_dropping {
    my ($code) = @_;
    my ($cl, $err, $rc) = PCLCore::transpile_raw("$pl2cl " . write_pl($code));
    die "pl2cl exit " . ($rc >> 8) . ": $err" if $rc != 0;
    return ($cl, $err);
}

sub run_cl {
    my ($cl_code) = @_;
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;
    my $output = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $output =~ s/^;.*\n//gm;
    $output =~ s/^PCL Runtime loaded\n//gm;
    $output =~ s/^\s*\n//gm;
    return $output;
}

# ── The dropping program.  Line 3 is the drop; the prints on either side are
# rows 2's evidence. ─────────────────────────────────────────────────────────
my $DROPPING = <<'PL';
sub f { 42 }
print "before\n";
my $ok = eval { f() = 7; 1 };
print "returned=", (defined $ok ? "value" : "undef"), "\n";
print "err=$@";
print "after\n";
PL

my ($cl, $err) = transpile_dropping($DROPPING);
my $out = run_cl($cl);

# 1 ── the die is reached and trappable.
like($out, qr/^err=PCL: statement not supported at \S+ line 3: f\(\) = 7; -- PCL: Can't modify non-lvalue subroutine call in assignment$/m,
     'the dropped statement DIES when reached, and $@ carries file, line, source text and reason');
like($out, qr/^returned=undef$/m,
     'the eval returns undef — the drop is a real die, not a value');

# 2 ── the unit is the statement: everything around it still runs.
like($out, qr/before.*returned=undef.*after/s,
     'statements before the drop ran, and the program continues after the eval');

# 3 ── a drop the program never reaches costs nothing.
my ($cl_unreached) = transpile_dropping(<<'PL');
sub f { 42 }
if (0) { f() = 7 }
print "unreached-costs-nothing\n";
PL
is(run_cl($cl_unreached), "unreached-costs-nothing\n",
   'a drop in a branch the program never takes neither dies nor warns');

# 4 ── the census key is byte-for-byte what every counter reads.
like($cl, qr/\(progn ;; PARSE ERROR: PCL: Can't modify non-lvalue subroutine call in assignment\n/,
     'the `;; PARSE ERROR: <reason>` comment is unchanged — the census key survives the flip');

# 5 ── ONE builder: the announcement and the die name the SAME statement.
my ($ann_site) = $err =~ /^PCL: statement dropped at (.+?) -- /m;
my ($die_site) = $cl  =~ /"PCL: statement not supported at (.+?) -- /;
ok(defined $ann_site && length $ann_site, 'the transpile-time announcement still fires')
    or diag("stderr was: $err");
is($die_site, $ann_site,
   'the announcement and the emitted die name the SAME statement (one _drop_site builder)');

# 5b ── #6979 (s555j): `local $o->m = V` -- a call -- localized $o ITSELF, to V,
# for the rest of the block, without a word.  It is refused like `local f() = V`.
my ($cl_local) = transpile_dropping(<<'PL');
package A; sub m { $_[0]{a} } package main;
our $o = bless { a => 1 }, "A";
{ my $ok = eval { local $o->m = 5; print "ran\n"; 1 }; print $ok ? "lived" : "died", " ", ref $o, "\n"; }
{ local $o->{a} = 7; print $o->m, "\n"; } print $o->m, "\n";
PL
is(run_cl($cl_local), "died A\n7\n1\n", '#6979: `local` of a method call dies and leaves its object alone; of an element it works');

# 6 ── the inverse: no drop, no die, no PARSE ERROR anywhere in the emission.
my ($cl_clean, $err_clean) = transpile_dropping(<<'PL');
sub f { 42 }
my $x = f();
print "$x\n";
PL
ok($cl_clean !~ /PARSE ERROR/ && $cl_clean !~ /statement not supported/
     && $err_clean !~ /statement dropped/,
   'a program with no drop is untouched by the flip — no die, no PARSE ERROR, nothing on stderr');

# 7 ── a TILDE in the dropped statement's source text must not reach a format
# control string.  Before the p-die fix this died with an unhandled
# sb-format:format-error naming "Unknown format directive (character: Space)",
# outside any eval, taking the file with it.
my ($cl_tilde) = transpile_dropping(<<'PL');
sub f { 42 }
my $x = "abc";
my $ok = eval { f() = ($x =~ /b/); 1 };
print "trapped=", (defined $ok ? "no" : "yes"), "\n";
print "after\n";
PL
my $out_tilde = run_cl($cl_tilde);
like($out_tilde, qr/^trapped=yes$/m,
     'a dropped statement containing `~` still dies TRAPPABLY (p-die takes the message as data, not as a format control string)');
like($out_tilde, qr/^after$/m,
     'and the file survives it — the format-error used to abort the whole load');

# 8 ── THE TRANSPILE-FAIL SIDE CHANNEL (s550c, #6372; pl2cl _note_transpile_fail):
# a PROGRAM whose transpile dies appends `TRANSPILE-FAIL<TAB>FILE<TAB>first
# line` to $PCL_FACE_LOG -- the sample runner counts the face by it, because
# under `pcl` the death is only pl2cl's message and exit 255 -- while the
# error and the exit status stay what they were; a MODULE transpile never
# writes it (its failure is a die of the program that loads it).
{
    my $refused = write_pl("{ package tmp; our \@c = (1,2);\n  package main;\n  { my \@c = (9); }\n  print \"\@c\\n\";\n}\n");
    my (undef, $flog) = tempfile(SUFFIX => '.face', UNLINK => 1);
    my $err8 = `PCL_FACE_LOG=$flog $pl2cl $refused 2>&1 >/dev/null`;
    my $rc8 = $? >> 8;
    my $log = do { open my $h, '<', $flog or die; local $/; <$h> } // '';
    like($log, qr/^TRANSPILE-FAIL\t\Q$refused\E\tPCL: unsupported: `our` alias/m,
         'a refused program leaves its TRANSPILE-FAIL record in $PCL_FACE_LOG')
        or diag("log: $log; stderr: $err8");
    open my $h, '>', $flog or die; close $h;
    my $err8m = `PCL_FACE_LOG=$flog $pl2cl --module $refused 2>&1 >/dev/null`;
    my $log2 = do { open my $h2, '<', $flog or die; local $/; <$h2> } // '';
    ok($rc8 != 0 && $err8 =~ /^PCL: unsupported: `our` alias/m && $log2 eq '',
       'the error and the non-zero exit are unchanged, and a --module transpile writes no record')
        or diag("rc $rc8; stderr: $err8; module log: $log2");
}

# 9 ── A REFUSAL EXITS 255, also after the #6154 split's second attempt (s550c):
# a unit with a splittable bare block whose refused form is ONE statement (a
# list of anonymous subs) is attempted twice and still refused; the exit status
# was an errno the second attempt left in $! (2), now perl's plain-die 255.
{
    my $pad  = join '', map { "  \$H{k$_} = $_ * \$t;\n" } 1 .. 120;
    my $subs = join ', ', map { "sub { return \$_[0] + $_ }" } 1 .. 400;
    my $big  = write_pl("our %H;\n{\n  my \$t = 1;\n$pad}\nmy \@s = ($subs);\nprint scalar(\@s), \"\\n\";\n");
    my $err9 = `$pl2cl $big 2>&1 >/dev/null`;
    my $rc9 = $? >> 8;
    ok($rc9 == 255 && $err9 =~ /^PCL: unsupported: a single generated top-level form of \d+ chars exceeds/m,
       'a program the second attempt still refuses dies tidily with exit 255')
        or diag("rc $rc9; stderr: " . substr($err9, 0, 300));
}

# 14 ── A SEAM-SHADOW REFUSAL DROPS ITS STATEMENT, not the file (#6643, s552b):
# a `my` that re-declares a live lexical inside an anonymous sub / a map block
# and whose `${x}` / `$#{a}` CODE brace the rename does not take (brace-deref,
# not-supported.md ns-seam-shadow-brace) was a transpile-time die -- the whole
# file, and a module holding it failed to load with an SBCL backtrace.  Now
# the statement is dropped: announced, a drop in a branch not taken costs
# nothing, the statements before it run, and reaching it dies perl-shaped.
# (The die goes to stderr, unbuffered: its line can come first.)
# The unit is the statement the compiler was lowering (here the anonymous
# sub's own statement; inside `my $r = eval { ... }` it is that whole
# statement).  (Base: pl2cl exits 255, "Parser2 TODO: ... (non-scalar)".)
{
    my ($cl14, $err14) = transpile_dropping(<<'PL');
my @a = (1); print "before\n";
if ($ENV{PCL_T_NEVER_SET_6643}) { my $d = sub { my @a = (1, 2); return $#{a} }; }
my @r = map { my @a = ($_) x 2; scalar(@a) } 1 .. 2; print "after @a @r\n";
my $d = sub { my @a = (1, 2); return $#{a} };
print "not reached\n";
PL
    my $out14 = run_cl($cl14);
    ok($out14 =~ /^before\nafter 1 2 2\n/m && $out14 !~ /not reached/
       && $out14 =~ /PCL: statement not supported at \S+ line 4: my \$d = sub .*cannot be renamed \(brace-deref\)/
       && $err14 =~ /^PCL: statement dropped at \S+ line 2: /m && $err14 =~ /^PCL: statement dropped at \S+ line 4: /m,
       'a seam-shadow refusal (brace-deref) drops the statement: announced, unreached costs nothing, reached dies (#6643)')
        or diag("out: $out14\nerr: $err14");
}
