#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# run-dist-t.pl — transpile and run a CPAN dist's own t/*.t file through PCL.
#
# Usage:
#   tools/run-dist-t.pl <dist-dir> <t-file>            # run one t-file
#   tools/run-dist-t.pl --no-dist-lib <dist-dir> <t>   # don't add <dist>/lib to @INC
#   tools/run-dist-t.pl --inc DIR <dist-dir> <t>       # also put DIR on @INC (repeatable)
#   tools/run-dist-t.pl --summary <dist-dir> <t-file>  # print only the TAP summary
#   tools/run-dist-t.pl --rows <dist-dir> <t-file>     # summary + one ROW line
#                                                      # per FAILING assertion
#   tools/run-dist-t.pl --rows --oracle DIST T         # ... and the PERL oracle's lines
#   tools/run-dist-t.pl --oracle-only DIST T           # only the oracle (cached)
#        [--refresh-oracle] [--oracle-perl PATH] [--oracle-timeout SECS]
#   (the oracle: real perl on the same t-file, from the dist root, the same
#    @INC rule and PERL5LIB -- see "THE PERL ORACLE" below; s531b)
#
# --rows is the summary plus, for each failing row,
#   ROW <TAB> num <TAB> description <TAB> got <TAB> expected <TAB> directive
# so tools/cpan-scoreboard.pl can keep a ROW-level board baseline with a cause
# column (task #1502).  Both counts and rows come from ONE parse
# (tools/lib/PCLTap.pm) — two parsers would drift (rule 11).  And, when the
# RECOVERY load (below) aborted a form or its reader gave up,
#   RECOVERY <TAB> aborted forms <TAB> aborted-forms:N: FIRST <TAB> unreadable-form: WHY
# (tools/lib/PCLRecovery.pm, the companion's reading; an empty field = none).
#
# THE LOAD IS A RECOVERY LOAD (s550d, task #6371; the rule of
# docs/test-infrastructure.md: every MEASUREMENT runner loads with recovery, a
# program does not): `pcl::p-load-with-recovery` evaluates the emitted file one
# top-level form at a time and goes on past a form an uncaught die aborted, as
# tools/sweep-perl-tests.pl and tools/run-perl-suite.pl have since s434 (#467).
# With the plain `--load` this runner used, the first die ended the file and
# every row behind it was invisible.  A file with an aborted form can never
# read PASS: the scoreboard writes its `*ABORT*` row.  The CPAN-R sample
# (tools/rosetta-corpus) and every program runner stay a PLAIN load.
#
# <t-file> may be relative to <dist-dir> (e.g. t/basic.t) or an absolute path.
#
# `use Test::More` resolves to PCL's TAP layer (cl/pcl-test.lisp), loaded on
# demand by the runtime — so a dist's author tests run as TAP.
#
# @INC for the transpile: the dist's t/lib and (by default) lib are added via
# -I so the module-under-test and its test helpers resolve.
#
# CAVEAT (do NOT remove): for XS-stubbed dists (Scalar-List-Utils etc.) adding
# <dist>/lib pollutes pl2cl's OWN @INC — pl2cl `use`s Moo -> Scalar::Util, and a
# dist copy of Scalar/Util.pm shadows PCL's shim, causing a false TRANSPILE-FAIL.
# PCL uses its lib/ shims for those anyway, so pass --no-dist-lib for them.

use strict;
use warnings;
use File::Basename qw(dirname);
use Cwd qw(abs_path);
use FindBin;
use lib "$FindBin::RealBin/lib";
use PCLTap ();   # the ONE TAP reader shared with tools/cpan-scoreboard.pl
use PCLSbcl ();  # the ONE sbcl command-line builder (task #344; #2959: this runner drifted)
use PCLProc ();  # the ONE child-isolation helper: a run killed by `timeout`
                 # takes its pl2cl / SBCL with it (task #3064)
use PCLDistPrereq ();  # the dist's BUILT prerequisites' blibs (task #3520)
use PCLRecovery ();    # the ONE reading of the recovery load's lines (#467, #6371)
use PCLFaces ();       # the ONE reading of a file that does not transpile (s550c, #6372)
use Digest::MD5 ();    # the oracle cache key (s531b)
use File::Path ();
use File::Spec ();
use Time::HiRes ();

my $root = abs_path(dirname(abs_path($0)) . "/..");

my ($no_dist_lib, $summary_only, $rows_out) = (0, 0, 0);
my ($oracle, $oracle_only, $refresh_oracle, $oracle_perl, $oracle_to) = (0, 0, 0, undef, 120);
my (@args, @extra_inc);
while (@ARGV) {
  $_ = shift @ARGV;
  if    ($_ eq '--no-dist-lib') { $no_dist_lib = 1 }
  elsif ($_ eq '--inc')         { push @extra_inc, shift(@ARGV) // die "--inc needs a directory\n" }
  elsif ($_ eq '--summary')     { $summary_only = 1 }
  elsif ($_ eq '--rows')        { $rows_out = 1; $summary_only = 1 }
  elsif ($_ eq '--oracle')      { $oracle = 1 }
  elsif ($_ eq '--oracle-only') { $oracle = 1; $oracle_only = 1 }
  elsif ($_ eq '--refresh-oracle') { $refresh_oracle = 1 }
  elsif ($_ eq '--oracle-perl') { $oracle_perl = shift(@ARGV) // die "--oracle-perl needs a path\n" }
  elsif ($_ eq '--oracle-timeout') { $oracle_to = shift(@ARGV) // die "--oracle-timeout needs seconds\n" }
  else                          { push @args, $_ }
}

@args == 2 or die "usage: $0 [--no-dist-lib] [--summary] <dist-dir> <t-file>\n";
my ($dist, $tfile) = @args;
$dist = abs_path($dist) or die "dist dir not found: $args[0]\n";
$tfile = "$dist/$tfile" unless $tfile =~ m{^/};
-f $tfile or die "t-file not found: $tfile\n";

# @INC additions for the transpile (-I dirs are baked into the generated @INC):
# THE ONE RULE, PCLDistPrereq::dist_inc_dirs (s547a; the CPAN-R corpus runs
# its dists' test files by it too).
# --inc: a DEPENDENCY's lib/, fetched under ~/.cpan/build and never installed
# (Type-Tiny needs Exporter-Tiny, s518e).
for my $d (@extra_inc) { -d $d or die "--inc: no directory $d\n" }
my @inc = PCLDistPrereq::dist_inc_dirs($dist, no_dist_lib => $no_dist_lib,
                                       extra => [map { abs_path($_) } @extra_inc]);
my $iflags = join " ", map { "-I$_" } @inc;

# CWD = THE DIST ROOT for both children (#1575), as `prove` / `make test` and
# the board's perl oracle run a t-file: a test that reads a RELATIVE path
# (`do "./t/util.pl"`, a `corpus/` fixture) otherwise fails for a reason that
# is not PCL's.  Every path this script passes on is absolute.
# A relative PCL_ORACLE_CACHE names a directory under the CALLER's cwd, not the dist's.
$ENV{PCL_ORACLE_CACHE} = File::Spec->rel2abs($ENV{PCL_ORACLE_CACHE}) if defined $ENV{PCL_ORACLE_CACHE};
# The TAP layer's diagnostics stay on the TAP stream these verdicts read (#6140, #3241).
$ENV{PCL_TAP_DIAG} //= 'stdout';
chdir $dist or die "cannot chdir to $dist: $!\n";

my $lisp = "/tmp/run-dist-t_$$.lisp";
my $err  = "/tmp/run-dist-t_$$.err";

my $out  = "/tmp/run-dist-t_$$.out";

# The environment `make test` has under the CPAN shell (task #3520): a
# requirement the box perl does not satisfy, satisfied by a BUILT copy under
# ~/.cpan/build, goes on PERL5LIB: for the `$^X` children a test spawns (they run
# the box perl), for the perl ORACLE, and since s554v (#6711) for the TRANSPILE,
# which bakes PERL5LIB into the program's @INC -- PCL's side used to lack
# the directories its oracle had, so a copy PCL's shim displaces was not there.  The header
# says what was added, and what is built nowhere (never fetched or built here).
my ($prereq, $prereq_notes) = PCLDistPrereq::built_prereq_blibs(dist => $dist);
my @prereq_dirs = PCLDistPrereq::perl5lib_dirs($prereq);
my $run_perl5lib = join ':', @prereq_dirs, grep { defined && length } $ENV{PERL5LIB};
# The perl ORACLE's switches: THE ONE RULE's (PCLDistPrereq::dist_perl_switches,
# s547a AMENDMENT 1): the -I dirs above and, for a file whose first line holds
# a taint switch, that switch first and the run's PERL5LIB as -I dirs after
# them, as `make test` passes them (under taint perl ignores PERL5LIB).  For a
# file with no taint switch this is exactly $iflags, so its oracle cache key
# does not move.  PCL's side needs nothing: pl2cl reads the program's own #!
# line (tools/lib/PCLSwitches.pm), and PCL applies no taint checks (listed).
my $oflags = join ' ', PCLDistPrereq::dist_perl_switches($tfile, inc => \@inc, perl5lib => $run_perl5lib,
                                                         perl5opt => $ENV{PERL5OPT});
{
  my $hdr = $summary_only || $oracle_only ? \*STDOUT : \*STDERR;
  printf $hdr "PREREQ\tadded\t%s %s (box perl %s) from %s\n", $_->{module}, $_->{built},
    $_->{installed} // 'none', $_->{dir} for @$prereq;
  print $hdr "PREREQ\tmissing\t$_\n" for @$prereq_notes;
}

# ── THE PERL ORACLE (s531b, Fable ruling s531 #4) ──────────────────────────
# The same t-file under real perl, from the dist root, with the same @INC rule
# and the run's PERL5LIB -- what `make test` would say.  Printed as
#
#   PERL    <TAB> plan <TAB> skip_all <TAB> ok <TAB> notok <TAB> rc
#   PERLROW <TAB> num <TAB> description <TAB> directive     (each perl NOT-OK row,
#                                                            its TODO rows included)
#   ORACLE  <TAB> cached|measured|timeout <TAB> seconds
#
# skip_all is `# SKIP reason` when perl printed `1..0` (reason may be empty),
# else empty.  The scoreboard's SKIP verdict needs BOTH sides to skip; its
# MISMATCH line checks a blessed PERL-SKIP / PERL-FAILS row against this.
#
# CACHED under $PCL_ORACLE_CACHE (default ~/.pcl-cache/oracle/), keyed by the
# oracle perl (its version, or a non-default binary's path + size + mtime),
# the t-file's real path + size + mtime, and the switches / PERL5LIB the run
# uses ($oflags: the -I dirs, and the taint switch where the file's first line
# holds one -- s547a, so that change re-measured those files alone)
# -- so after the first board run the oracle costs nothing.  The key cannot
# see a module installed on the box (which changes perl's skips): the round
# run passes --refresh-oracle.  A timed-out oracle is never cached.
sub oracle_lines {
  my $perl = $oracle_perl // $^X;
  my $who = defined $oracle_perl
    ? do { my @s = stat($perl) or die "oracle perl not found: $perl\n";
           join(' ', abs_path($perl), $s[7], $s[9]) }
    : sprintf('perl %vd %s', $^V, $^X);
  my @ts = stat($tfile);
  my $key = Digest::MD5::md5_hex(join "\0", $who, abs_path($tfile), $ts[7], $ts[9],
                                 $oflags, $run_perl5lib);
  my $cdir = $ENV{PCL_ORACLE_CACHE} // "$ENV{HOME}/.pcl-cache/oracle";
  my $cfile = "$cdir/$key";
  if (!$refresh_oracle && open(my $c, '<', $cfile)) {
    local $/; my $body = <$c>; close $c;
    return ($body, "ORACLE\tcached\t0\n");
  }
  my $pout = "/tmp/run-dist-t_$$.perl";
  my $t0 = Time::HiRes::time();
  my ($st) = do {
    local $ENV{PERL5LIB} = $run_perl5lib if length $run_perl5lib;
    PCLProc::run_isolated("timeout -k 5 $oracle_to $perl $oflags $tfile >$pout 2>/dev/null </dev/null");
  };
  my $secs = sprintf '%.2f', Time::HiRes::time() - $t0;
  my $text = '';
  if (open(my $f, '<', $pout)) { local $/; $text = <$f> // '' }
  unlink $pout;
  my $prc = $st >> 8;
  return ('', "ORACLE\ttimeout\t$secs\n") if $prc == 124 || ($st & 127);
  my $tap = PCLTap::parse_tap($text);
  my $body = sprintf "PERL\t%s\t%s\t%d\t%d\t%d\n", $tap->{plan} // '',
    defined $tap->{skip_all} ? '# SKIP ' . PCLTap::tsv_clean($tap->{skip_all}) : '',
    $tap->{ok}, $tap->{notok}, $prc;
  $body .= join("\t", 'PERLROW', $_->{num}, $_->{desc}, $_->{directive}) . "\n" for @{ $tap->{rows} };
  if (File::Path::make_path($cdir) || -d $cdir) {
    my $tmpc = "$cfile.tmp.$$";
    if (open(my $w, '>', $tmpc)) { print $w $body; close $w; rename $tmpc, $cfile or unlink $tmpc }
  }
  return ($body, "ORACLE\tmeasured\t$secs\n");
}
if ($oracle) {
  my ($body, $how) = oracle_lines();
  print $body, $how;
  exit 0 if $oracle_only;
}

# Both children run in their OWN session (PCLProc::run_isolated): a hung SBCL
# ignores TERM, and before #3064 a `timeout N run-dist-t.pl` killed only this
# script and left the SBCL spinning, orphaned, for hours.
# The dist's built prerequisites are on PERL5LIB from here on, transpile and run.
local $ENV{PERL5LIB} = $run_perl5lib if @prereq_dirs;
my ($rc) = PCLProc::run_isolated(
  "perl -I$root $iflags $root/pl2cl --no-cache --lenient-ppi $tfile >$lisp 2>$err");
# The transpile's STDERR is kept: its drop announcements are counted below.
my $terr = do { local $/; open(my $f, '<', $err) or die; <$f> } // '';
if ($rc != 0) {
  print STDERR "TRANSPILE-FAIL ($tfile):\n$terr";
  # --rows (s550c, #6372): the face on STDOUT, where the scoreboard reads it;
  # the counts are zero and the exit is still 2.
  if ($rows_out) {
    print "pass=0 fail=0  ($tfile)\n";
    printf "FACE\tTRANSPILE-FAIL\t%s\n", PCLTap::tsv_clean(PCLFaces::first_line($terr));
    printf "DROPS\t%d\n", PCLFaces::drop_count($terr);
  }
  unlink $lisp, $err;
  exit 2;
}

# The SBCL command line comes from the ONE builder every runner shares (#2959:
# this runner spelled it by hand, in SOURCE mode, so every board file recompiled
# the whole runtime -- ~25 s a file).  PCLSbcl picks the cached core; PCL_NO_CORE=1
# gives the source-mode line back.  `*pcl-skip-cache*` is about the MODULE fasl
# cache (a dist test transpiles its modules fresh), not the runtime: the core
# changes nothing there.
#
# THE LOAD (#6371): `p-load-with-recovery`, as the other two measurement
# runners load (see the header).  It lives in cl/pcl-test.lisp, the TAP layer,
# which the runtime otherwise loads on demand at `use Test::More`
# (p-ensure-test-lib); it is loaded FIRST here, through the SAME extension
# loader that on-demand load calls (the cached fasl, #4962: no compile, no
# style-warnings on stderr) -- not through p-ensure-test-lib itself, which also
# marks the run as Test::Builder's (*p-test-builder-used*: the TAP layer's END
# would then end a file that never said `use Test::More` as Test::Builder ends
# one).  Its dups of descriptors 1 and 2 are taken at `use Test::More`, not at
# load (#3530 #6140), so loading it early changes nothing a file sees.
my $testlib_eval = '(pcl::%p-load-extension-file \"pcl-test\" (merge-pathnames \"pcl-test.lisp\" pcl::*pcl-runtime-directory*))';
my $sbcl_cmd = PCLSbcl::sbcl_prefix_str(runtime => "$root/cl/pcl-runtime.lisp", quote => 0)
  . " --eval \"(setf pcl::*pcl-skip-cache* t)\" --eval \"$testlib_eval\""
  . " --eval \"(pcl::p-load-with-recovery \\\"$lisp\\\")\"";
print STDERR "SBCL[run-dist-t]: $sbcl_cmd\n" if $ENV{PCL_SHOW_SBCL};
my ($sbcl_status) = PCLProc::run_isolated("$sbcl_cmd >$out 2>$err");
# TAP is read from STDOUT ALONE, as `prove` reads it (#3241).  The two streams
# used to share one file, and a stderr line written without its newline (the
# runtime's "While evaluating the form ... of #P\"x.lisp\":" context, ahead of
# a caught error) glued the next TAP line onto its end -- HTTP-Tiny's
# done_testing `1..1` became `...lisp":1..1`, and the file read "no plan".
# Every TAP line, diagnostics included, is on stdout (cl/pcl-test.lisp's
# %tap-out); stderr is shown, never parsed.
my $raw = '';
if (open(my $f, '<', $out)) { local $/; $raw = <$f> // ''; }
my $stderr = '';
if (open(my $f, '<', $err)) { local $/; $stderr = <$f> // ''; }
# The child's WAIT STATUS, which this script used to throw away.  A SIGNAL
# there (the OOM killer on a loaded box) produces an empty TAP stream that is
# indistinguishable from "the file ran and printed nothing" — and the board's
# rule is "zero ok = FAIL", so a killed run is silently published as a verdict.
# Reported in --rows mode so the scoreboard can retry it instead of believing
# it (measured s473w: two Algorithm-Diff files read FAIL 0/0 in a loaded board
# run and 32/3 + 102/20 alone).
unlink $lisp, $err, $out;

# The recovery load's own lines (#6371), read by the companion's reader
# (PCLRecovery, rule 11).  They are written on the program's *error-output*,
# so on stderr -- where they cannot touch the TAP -- unless the program has
# re-pointed STDERR: `open STDERR, '>&STDOUT'` puts them on stdout (read here
# too; the `^;` filter below keeps them out of the TAP), `open STDERR, '>',
# FILE` into that file, where no runner sees them (the companion has the same
# blind spot; docs/test-infrastructure.md names it).
my $recovery = PCLRecovery::read_recovery("$stderr\n$raw");

# Filter SBCL noise.
$raw =~ s/^;[^\n]*\n//gm;
$raw =~ s/^PCL (?:Runtime|Test)[^\n]*\n//gm;
$raw =~ s/^STYLE-WARNING[^\n]*\n//gm;

if ($summary_only) {
  # ONE parse feeds the counts AND the rows (tools/lib/PCLTap.pm).  The counts
  # are the historical /^ok \d+/ and /^not ok \d+/ ones, so no blessed board
  # snapshot moves because the parser moved.
  my $tap = PCLTap::parse_tap($raw);
  print "pass=$tap->{ok} fail=$tap->{notok}  ($tfile)\n";
  if ($rows_out) {
    # The fourth field (#3651): 1 when the exit status is the one the TAP
    # layer's END chose from the rows (Test::Builder's: the failures, or 255
    # for a missed plan), 0 when it is unexplained -- a crash, or an exit the
    # run was already leaving with (PCLTap::exit_is_verdict).
    printf "SBCL\t%d\t%d\t%d\n", $sbcl_status >> 8, $sbcl_status & 127,
           PCLTap::exit_is_verdict($raw, $sbcl_status >> 8, $tap->{ok} + $tap->{notok},
                                   $tap->{plan}, $tap->{failed}) ? 1 : 0;
    # THE FACE (s550c, #6372): EXHAUSTED / DIED / '' -- PCLFaces, the one
    # reading every runner shares -- and the drops the transpile and the run
    # announced, as distinct sites.
    my ($fc, $fd) = PCLFaces::face(stderr => $stderr, rows => $tap->{ok} + $tap->{notok},
                                    rc => ($sbcl_status & 127) ? 128 + ($sbcl_status & 127) : $sbcl_status >> 8);
    printf "FACE\t%s\t%s\n", $fc, PCLTap::tsv_clean($fd);
    printf "DROPS\t%d\n", PCLFaces::drop_count($terr, $stderr);
    printf "PLAN\t%s\t%s\n", $tap->{plan} // '',
           defined $tap->{skip_all}
             ? '# SKIP ' . PCLTap::tsv_clean($tap->{skip_all}) : '';
    for my $r (@{ $tap->{rows} }) {
      print join("\t", 'ROW', $r->{num}, $r->{desc}, $r->{got},
                       $r->{expected}, $r->{directive}), "\n";
    }
    # The recovery's verdict (#6371): the scoreboard turns it into the file's
    # `*ABORT*` row and puts a reader give-up on its `*PLAN*` / `*FILE*` row.
    printf "RECOVERY\t%d\t%s\t%s\n", $recovery->{aborted},
           PCLRecovery::abort_text($recovery), PCLRecovery::unreadable_text($recovery)
      if $recovery->{aborted} || defined $recovery->{unreadable};
  }
  # Show the detail on a failure AND on a run that stops short of its plan
  # (#3282: JSON-PP's 099_binaryNN.t printed `1..1536`, ran 0 rows and its
  # only words -- the TAP layer's `# Looks like you planned 1536 tests but ran
  # 0.` -- were thrown away with the rest of the stream, so the run read as
  # silent) AND on a run whose load aborted a form (#6371).
  my $short = defined $tap->{plan} && $tap->{ok} + $tap->{notok} < $tap->{plan};
  print STDERR $raw, $stderr
    if $tap->{notok} || $short || $recovery->{aborted} || defined $recovery->{unreadable};
} else {
  print $raw;
  print STDERR $stderr;
}
