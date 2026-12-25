#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# cache-surface-01.t — THE CACHE AS A USER MEETS IT (task #1300):
#
#   * the prune keeps what is USED, not what is young (F2, and #682 with it);
#   * the cache directory is created 0700 and an unsafe one is REFUSED (F8);
#   * `pcl --cache-info` / `--no-cache` / `--version` and `pl2cl --help`.
#
# WHY A SECOND FILE.  The directory rows of task #1303 sit in
# Pl/t/module-fasl-cache-01.t, where the module cache's own rows live; these
# would have taken that file from 33 s to well past a minute, and the gate's
# wall time is the slowest single file (CLAUDE.md rule 6).
#
# EVERY ROW THAT WRITES A CACHE RUNS IN ITS OWN $PCL_CACHE_DIR, so nothing
# here reads or writes the developer's ~/.pcl-cache — which is also the point
# being tested, since before #1303 the variable did not reach the module cache
# at all.

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempdir);
use File::Spec;
use FindBin qw($RealBin);

my $root  = File::Spec->rel2abs("$RealBin/../..");
my $pcl   = "$root/pcl";
my $pl2cl = "$root/pl2cl";

use lib "$RealBin/../../tools/lib";
use PCLPaths ();
use PCLSbcl ();   # sbcl_prefix — the %p-mtime contract row asks the runtime itself

plan skip_all => "pcl not found"  unless -x $pcl;
plan skip_all => "sbcl not found" unless `which sbcl 2>/dev/null`;

plan tests => 89;

my $dir = tempdir(CLEANUP => 1);       # where the fixture modules live

sub write_mod {
    my ($name, $body) = @_;
    my $path = File::Spec->catfile($dir, "$name.pm");
    open my $fh, '>', $path or die "write $path: $!";
    print $fh $body;
    close $fh;
    return $path;
}

# Run CODE under `pcl` with $dir on @INC and %env in the environment.
# PCL_COMPILE_DIRS='*' throughout: these fixtures live in a tempdir, and the
# default is to compile only modules from perl's installed library
# directories, so without it every row would take the TEXT path and the fasl
# half of an entry would never exist (the trap #1261's own rows fell into).
sub run_pcl {
    my ($code, %env) = @_;
    my %saved;
    for my $k (sort keys %env) { $saved{$k} = $ENV{$k}; $ENV{$k} = $env{$k} }
    local $ENV{PERL5LIB} = $dir;
    local $ENV{PCL_COMPILE_DIRS} = '*';
    my $out = `$pcl -I '$dir' -E '$code' 2>&1`;
    for my $k (sort keys %saved) {
        if (defined $saved{$k}) { $ENV{$k} = $saved{$k} } else { delete $ENV{$k} }
    }
    $out =~ s/^;.*\n//gm;
    $out =~ s/^PCL Runtime loaded\n//gm;
    $out =~ s/^PCL: module .*\n//gm;
    return $out;
}

# ─────────────────────────────────────────────────────────────────────────
# PRUNE BY LAST USE, not by write date (F2; task #682 folds in).
#
# Validity is the dependency manifest and nothing else (#1261, ir-spec §9.2b),
# so all that is left for the age rule is disk hygiene — and the honest
# question there is "does anything still reach this entry".  The old rule
# (7 days, WRITE date) deleted a correct, daily-used cache once a week and
# rebuilt it.  Now a USED entry is stamped and the prune drops what nothing
# has reached for 30 days, in <cache>/modules/ AND in <cache>/proto/ (#682:
# a prototype entry becomes unreachable the moment the compiler stamp
# changes, and nothing ever removed one).
{
    my $pcache = tempdir(CLEANUP => 1);
    my %env = (PCL_CACHE_DIR => $pcache);

    write_mod('PruneOld',   "package PruneOld;\nsub v { 1 }\n1;\n");
    write_mod('PruneNew',   "package PruneNew;\nsub v { 2 }\n1;\n");
    write_mod('PruneThird', "package PruneThird;\nsub v { 3 }\n1;\n");

    is(run_pcl('use PruneOld; print PruneOld::v();', %env), '1',
       'the prune rows run in a cache directory of their own');
    my @old   = glob("$pcache/modules/*");
    my @proto = glob("$pcache/proto/*");
    ok(scalar(@old) >= 2, '... which now holds a module entry');
    ok(scalar(@proto) >= 1, '... and a prototype entry');

    # Nothing has reached either for 40 days.
    my $past = time - 40 * 24 * 3600;
    utime($past, $past, @old, @proto);
    unlink "$pcache/.last-prune";

    # A cache MISS is when the prune runs.
    is(run_pcl('use PruneNew; print PruneNew::v();', %env), '2',
       'a second module misses, which is when the prune runs');
    is(scalar(grep { -e $_ } @old), 0,
       'a module entry nothing has reached for 30 days is pruned');
    is(scalar(grep { -e $_ } @proto), 0,
       '... and so is a prototype entry (task #682)');
    ok(scalar(glob("$pcache/modules/*.lisp")),
       '... while the entry that was just used survives');

    # THE STAMP.  The scan costs ~21 ms over a real cache (590 module files +
    # 1112 prototype files, measured warm) and it is called on EVERY miss, so
    # it is claimed once a day through a .last-prune marker.  With a fresh
    # marker in place, a further miss must NOT scan.
    ok(-e "$pcache/.last-prune", 'the prune leaves a .last-prune marker');
    my @fresh = glob("$pcache/modules/*");
    utime($past, $past, @fresh);
    is(run_pcl('use PruneThird; print PruneThird::v();', %env), '3',
       'a third module misses with the marker still fresh');
    is(scalar(grep { -e $_ } @fresh), scalar(@fresh),
       '... and the marker stops the scan running twice in one day');
}

# TOUCH ON HIT.  An entry that is USED is re-stamped, at most once a day, so
# that "last use" is what the prune reads.  The fixture's SOURCE is stamped 10
# days back, which is what lets a cache entry be both older than a day and
# still VALID (validity wants the entry newer than its source).
{
    my $tcache = tempdir(CLEANUP => 1);
    my %env = (PCL_CACHE_DIR => $tcache);
    my $src = write_mod('TouchMe', "package TouchMe;\nsub v { 9 }\n1;\n");
    my $ten = time - 10 * 24 * 3600;
    utime($ten, $ten, $src);

    is(run_pcl('use TouchMe; print TouchMe::v();', %env), '9',
       'the touch rows run in a cache directory of their own');
    my @e = glob("$tcache/modules/*");
    ok(scalar(@e) >= 2, '... which holds the entry to be re-stamped');

    my $five = time - 5 * 24 * 3600;
    utime($five, $five, @e);
    is(run_pcl('use TouchMe; print TouchMe::v();', %env), '9',
       'a five-day-old entry is still a HIT (validity has no age clause)');
    is(scalar(grep { (stat $_)[9] > time - 300 } @e), scalar(@e),
       '... and the HIT re-stamps EVERY file of the entry');

    # THE NEGATIVE: one utime a day per module, not one per load.
    my $hour = time - 3600;
    utime($hour, $hour, @e);
    my @before = map { (stat $_)[9] } @e;
    run_pcl('use TouchMe; print TouchMe::v();', %env);
    is(join(',', map { (stat $_)[9] } @e), join(',', @before),
       '... while an entry stamped an hour ago is left alone');
}

# ─────────────────────────────────────────────────────────────────────────
# THE CACHE DIRECTORY IS PRIVATE (F8).  A cached module is a FASL: compiled
# code this process loads and runs.  So PCL creates the directory 0700, and
# refuses one anybody else could write to.
{
    my $parent = tempdir(CLEANUP => 1);
    my $fresh  = "$parent/made-by-pcl";
    write_mod('MadeDir', "package MadeDir;\nsub v { 5 }\n1;\n");
    is(run_pcl('use MadeDir; print MadeDir::v();', PCL_CACHE_DIR => $fresh),
       '5', 'PCL creates a cache directory that does not exist yet');
    my $mode = (stat $fresh)[2] & 07777;
    is(sprintf('%04o', $mode), '0700', '... with mode 0700, because a fasl is code');
    is(sprintf('%04o', ((stat "$fresh/modules")[2] & 07777)), '0700',
       '... and so is the modules/ subdirectory it makes inside');

    # THE REFUSAL.  Rule 12: the message names the value and the fix.
    my $open = tempdir(CLEANUP => 1);
    chmod 0777, $open;
    my $out = run_pcl('use MadeDir; print MadeDir::v();', PCL_CACHE_DIR => $open);
    like($out, qr/refusing to use the cache directory \Q$open\E/,
         'a group- or world-writable cache directory is REFUSED, naming it');
    like($out, qr/group- or world-writable \(mode 0777\)/,
         '... naming the mode it found (rule 12)');
    like($out, qr/chmod 700 \Q$open\E/, '... and the fix');

    # The predicate's OWNERSHIP branch cannot be reached by making a directory
    # (a test cannot own a file as another user), so it is asked directly, of
    # a directory this box certainly has and this user certainly does not own.
    my $problem = PCLPaths::cache_dir_problem('/usr');
    like($problem // '', qr/owned by uid 0, not by you/,
         'the ownership branch answers for a root-owned directory');
    is(PCLPaths::cache_dir_problem("$parent/no-such-directory"), undef,
       '... and a directory that does not exist is not a problem (we make it)');
}

# ─────────────────────────────────────────────────────────────────────────
# THE COMMANDS (§1.2 of docs/plan-cache-and-install-s471.md).
{
    my $ncache = tempdir(CLEANUP => 1);
    write_mod('NoCacheMod', "package NoCacheMod;\nsub v { 7 }\n1;\n");

    # --no-cache forwards pl2cl's existing flag (which sets *pcl-skip-cache*),
    # so THIS run neither reads nor writes a module cache.  There is no second
    # mechanism.
    my $out = `PCL_CACHE_DIR='$ncache' PERL5LIB='$dir' $pcl --no-cache -I '$dir' -E 'use NoCacheMod; print NoCacheMod::v();' 2>&1`;
    like($out, qr/\b7\b/, 'pcl --no-cache runs the program');
    is(scalar(my @none = glob("$ncache/modules/*")), 0,
       '... and writes NO module cache entry');

    my $info = `PCL_CACHE_DIR='$ncache' $pcl --cache-info 2>&1`;
    like($info, qr/^Cache directory: \Q$ncache\E/m,
         'pcl --cache-info names the cache directory');
    like($info, qr/PCL_CACHE_DIR/,
         '... and says the directory came from the environment');
    like($info, qr/^\s*modules\//m, '... lists the module cache');
    like($info, qr/^\s*proto\//m,   '... and the prototype cache');
    like($info, qr/core for this run/i, '... names the core this run would use');
    like($info, qr/PCL_COMPILE_DIRS/, '... and the compile policy in effect');

    # THE TOOLCHAIN HALF OF THE COMPILER FINGERPRINT (task #1843).  The perl
    # binary and PPI's sources are in the cache key, so "why did my whole
    # cache re-transpile" has two answers a stamp alone cannot give.  PPI is
    # resolved through the PROGRAM's @INC, which only a transpiled preamble
    # sets -- asked of a bare image (what --cache-info used to do) both lines
    # would read "not resolvable"/"not found" and the stamp printed would be
    # one no actual run computes.  That is what these two rows pin.
    like($info, qr{^\s*perl binary: /\S+}m,
         '... names the perl binary the fingerprint hashes (#1843)');
    like($info, qr{^\s*PPI sources: /\S+ \(\d+ files\)}m,
         '... and PPI, resolved through a real program @INC');
    # SINCE s527a PPI IS VENDORED (task #3921, s528): the stamp names the tree
    # pl2cl parses with, <root>/vendor/PPI/lib -- on a stock machine there is NO
    # other PPI, and the first CI run of MAIN-READY-48 read "recorded as absent"
    # here, so a re-vendor would never have re-keyed a cached module transpile.
    like($info, qr{^\s*PPI sources: /\S+/vendor/PPI/lib/PPI\.pm \(\d+ files\) vendored}m,
         '... the VENDORED PPI, the one pl2cl parses with (#3921)');
    my $sinfo = `PCL_CACHE_DIR='$ncache' PCL_SYSTEM_PPI=1 $pcl --cache-info 2>&1`;
    unlike($sinfo, qr{vendor/PPI/lib},
           '... and PCL_SYSTEM_PPI=1 stamps the installed PPI instead, or records its absence');
    like($info, qr{^\s*emission env: none set}m,
         '... and the emission-selecting environment, here unset (#1861)');
    my $oinfo = `PCL_CACHE_DIR='$ncache' PCL_OPT=none $pcl --cache-info 2>&1`;
    like($oinfo, qr{^\s*emission env: PCL_OPT=none}m,
         '... which names PCL_OPT when it is set');
    isnt(($oinfo =~ /^\s*compiler stamp: (\S+)/m)[0],
         ($info  =~ /^\s*compiler stamp: (\S+)/m)[0],
         '... and PCL_OPT changes the compiler stamp, so the two do not share entries');

    my $ver = `$pcl --version 2>&1`;
    like($ver, qr/^pcl \(PCL\) \S/m,     'pcl --version prints the PCL version');
    like($ver, qr/^cache generation: v/m, '... the cache generation');
    like($ver, qr/^SBCL /m,               '... the SBCL version');
    like($ver, qr/^PPI /m,                '... and the PPI version');

    my $help = `$pl2cl --help 2>&1`;
    is($? >> 8, 0, 'pl2cl --help exits 0 (it answered "Unknown option: help")');
    like($help, qr/--no-cache/, '... and documents its options');

    # #1060: --executable used to be advertised as a "bonus feature" while it
    # ran the program at BUILD time and produced a binary that did nothing.
    # The behaviour is fixed and tested end to end in tools/t/executable-01.t
    # (not in this gate -- it writes 49 MB images); what belongs HERE is that
    # the help text says what the flag now does AND names the half that is
    # still not embedded, so no doc claims more than the flag delivers.
    like($help, qr/--executable\s+Save a standalone binary that RUNS the program/,
         '... says --executable produces a binary that RUNS the program');
    like($help, qr/single-binary-plan\.md/,
         '... and points at the plan for the closure it does not embed yet');
}

# THE TWO EMISSION-ENV LISTS ARE ONE LIST (task #1861).  The compiler
# fingerprint has a Lisp half (the module and eval caches) and a Perl half
# (the prototype memo), and they must name the same variables or one cache
# notices a PCL_OPT change and the other does not.  Nothing but a row can
# compare them: one is Lisp and one is Perl.
{
    my $lisp = _slurp_file("$root/cl/pcl-runtime.lisp");
    my $pm   = _slurp_file("$root/Pl/ProtoCache.pm");
    my ($l)  = $lisp =~ /\(defparameter \*p-emission-env-vars\*\s*\n?\s*'\(([^)]*)\)/;
    my ($p)  = $pm   =~ /our \@EMISSION_ENV = qw\(([^)]*)\)/;
    my @l = defined $l ? ($l =~ /"([^"]+)"/g) : ();
    my @p = defined $p ? split(' ', $p) : ();
    ok(scalar(@l), 'the runtime names the emission-selecting environment');
    is(join(',', sort @l), join(',', sort @p),
       '... and Pl::ProtoCache names exactly the same variables (#1861)');
    # s552a: the variables that join the stamp ONLY WHEN SET are one list too
    # (PCL_ASK_PERL_ABOUT_IMPORTS: off, every key is the key of before).
    # Inverse: on 128f1608 neither list exists.
    my ($lw) = $lisp =~ /\(defparameter \*p-emission-env-vars-when-set\*\s*\n?\s*'\(([^)]*)\)/;
    my ($pw) = $pm   =~ /our \@EMISSION_ENV_WHEN_SET = qw\(([^)]*)\)/;
    my @lw = defined $lw ? ($lw =~ /"([^"]+)"/g) : ();
    my @pw = defined $pw ? split(' ', $pw) : ();
    ok(scalar(@lw) && join(',', sort @lw) eq join(',', sort @pw),
       '... and so are the when-set variables (s552a): the runtime and Pl::ProtoCache name the same ones');
}

sub _slurp_file {
    my ($p) = @_;
    open my $fh, '<', $p or return '';
    local $/;
    my $t = <$fh>;
    close $fh;
    return $t // '';
}

# ─────────────────────────────────────────────────────────────────────────
# THE SHARED CACHE IS RACY BY DESIGN — a READER never dies over it (#1338).
#
# <cache>/ belongs to the USER, not to a process: two worktrees, two CI jobs
# and the eight workers of a `prove -j8` all write it.  So a file this side
# lists, stats or stamps can be gone before the next call — a `directory`
# listing is a snapshot, and two prunes reaching the same 30-day-old entry is
# enough.  MEASURED (#1338): `(file-write-date file)` sat OUTSIDE the prune's
# ignore-errors, a sibling process replaced `modules/<key>.deps` inside the
# window, and the resulting SB-INT:SIMPLE-FILE-ERROR escaped
# P-CLEANUP-OLD-CACHE through P-LOAD-MODULE-CACHED and killed the unrelated
# program that was loading Sub::Quote (Pl/t/moo-01.t 0/15; 15/15 re-run alone).
#
# WHAT THESE ROWS CAN AND CANNOT CHECK.  The window itself cannot be staged
# from outside the process — an ENOENT that arrives BETWEEN two calls needs a
# scheduler, not a fixture (a dangling symlink does not do it either: SBCL's
# FILE-WRITE-DATE answers the LINK's own date, probed).  So the rows check the
# INVARIANT that makes the window harmless: every mtime the cache side reads
# goes through %P-MTIME, which answers NIL instead of signalling, and NIL is a
# SKIP (hygiene) or a MISS (validity).  Effect-only hygiene, so SKIP is the
# ruling and not rule 12's die (the s329 boundary).
{
    open my $rfh, '<', "$root/cl/pcl-runtime.lisp" or die $!;
    my $rt = do { local $/; <$rfh> };
    close $rfh;
    my @reads = ($rt =~ /\(file-write-date /g);
    is(scalar(@reads), 1,
       'the runtime reads a file mtime in exactly ONE place (#1338)');
    like($rt, qr/\(defun \%p-mtime \(path\)(?:(?!\n\(defun )[\s\S])*\(file-write-date /,
         '... and that place is %p-mtime, whose answer for a vanished file is NIL');

    # The helper's contract, asked of the runtime itself.
    my @prefix = PCLSbcl::sbcl_prefix(runtime => "$root/cl/pcl-runtime.lisp",
                                      env_core => 1);
    my $probe = q{(let ((gone (pcl::%p-mtime "/pcl-no-such-file-1338")) }
              . q{(here (pcl::%p-mtime "} . "$root/cl/pcl-runtime.lisp" . q{"))) }
              . q{(format t "~:[nil~;date~]/~:[nil~;date~]~%" gone here))};
    my $out = `sbcl @prefix --eval '$probe' 2>&1`;
    like($out, qr{^nil/date$}m,
         '%p-mtime: NIL for a file that is not there, a date for one that is');
}

# The two HALF ENTRIES the race leaves behind are a MISS and a clean load, not
# an error.  PCL_NO_FASL_CACHE=1 keeps the question on the TEXT entry: with a
# fasl present, deleting the .lisp alone is answered by the fasl and the row
# would test nothing.
write_mod('Racy', "package Racy;\nsub v { 42 }\n1;\n");
{
    my $rcache = tempdir(CLEANUP => 1);
    my %env = (PCL_CACHE_DIR => $rcache, PCL_NO_FASL_CACHE => 1);

    is(run_pcl('use Racy; print Racy::v();', %env), '42',
       'the text entry is written (the fixture for the two half-entry rows)');
    my ($lisp) = glob("$rcache/modules/*.lisp");
    my ($deps) = glob("$rcache/modules/*.deps");
    ok($lisp && $deps, '... both halves of the entry are there');

    unlink $lisp;
    is(run_pcl('use Racy; print Racy::v();', %env), '42',
       'a .deps whose .lisp has vanished is a MISS and a clean load');
    ok(scalar(glob("$rcache/modules/*.lisp")), '... and the entry is rebuilt');

    unlink glob("$rcache/modules/*.deps");
    is(run_pcl('use Racy; print Racy::v();', %env), '42',
       'a .lisp whose .deps has vanished is a MISS and a clean load');
    ok(scalar(glob("$rcache/modules/*.deps")),
       '... and the manifest is written again');
}

# AN IN-FLIGHT TEMP IS NOT OURS TO TOUCH — not even to stat (#1338, second
# round of evidence).  The file the race was measured on was a WRITER'S TEMP:
# `<key>-<hex>-<pid>.fasl`, listed by one process's prune and renamed away by
# another before the stat.  It hits `prove -j8` itself, not only two agents:
# eighteen write-date signatures in one gate, all on temps.  So the prune skips
# what %P-CACHE-TEMP-P recognises — the one shape %P-CACHE-TEMP-PATH makes, and
# the shape BOTH writers now publish through (rule 11).  The cost is stated in
# the docstring: a temp whose writer crashed is never pruned.
{
    my $tcache = tempdir(CLEANUP => 1);
    my %env = (PCL_CACHE_DIR => $tcache);
    write_mod('TempA', "package TempA;\nsub v { 7 }\n1;\n");
    write_mod('TempB', "package TempB;\nsub v { 8 }\n1;\n");

    is(run_pcl('use TempA; print TempA::v();', %env), '7',
       'the temp-skip rows run in a cache directory of their own');

    # One temp-shaped file and one ordinary file, both 40 days old — older
    # than anything the prune keeps.  The ordinary one is the control: it says
    # the prune really ran.
    my $past = time - 40 * 24 * 3600;
    my $temp = "$tcache/modules/DEADBEEFDEADBEEF-ABCDEF012345-tmp4242.fasl";
    my $junk = "$tcache/modules/DEADBEEFDEADBEEE-ABCDEF012345.fasl";
    for my $p ($temp, $junk) {
        open my $fh, '>', $p or die "write $p: $!";
        print $fh "x";
        close $fh;
        utime($past, $past, $p);
    }
    unlink "$tcache/.last-prune";

    is(run_pcl('use TempB; print TempB::v();', %env), '8',
       'a second module misses, which is when the prune runs');
    ok(-e $temp,
       'an in-flight temp is left alone by the prune even when its mtime is old');
    ok(!-e $junk,
       '... while an ordinary entry of the same age is pruned (so it DID run)');
}

# ---------------------------------------------------------------------------
# THE HEAP OF A USER'S PROGRAM (task #5518; docs/caching.md 1c): `pcl` sizes it
# from the machine, the instruments keep SBCL's own, the nursery stays what it
# is at 1 GB.  The policy is a pure function, so no arm needs its machine.
{
    my $policy = PCLSbcl->can('machine_heap') // sub { { mb => 'no policy' } };
    my $lim  = sub { "Limit  Soft  Hard  Units\nMax address space  $_[0]  unlimited  bytes\n" };
    my $mem  = sub { "MemTotal:       $_[0] kB\nMemFree:  1 kB\n" };
    my @linux = (os => 'linux', overcommit => "0\n", limits => $lim->('unlimited'));
    for my $r (
        ['Linux: MemTotal',              '8000 8000',   @linux, meminfo => $mem->(8_192_000)],
        ['Linux: the cap',               '16384 16384', @linux, meminfo => $mem->(65_536_000)],
        ['Linux: at the 1 GB default',   '- -',         @linux, meminfo => $mem->(1024 * 1024)],
        ['Linux: below the default',     '- -',         @linux, meminfo => $mem->(500_000)],
        ['Linux: unreadable meminfo',    '- -',         @linux, meminfo => "MemTotal: lots\n"],
        ['Linux: no meminfo at all',     '- -',         @linux],
        ['Linux: strict overcommit',     '- -',         @linux, meminfo => $mem->(8_192_000), overcommit => "2\n"],
        # ulimit -v 4000000: 3,906 MB less the 2,048 a start and its children
        # need; the size differs from shell to shell, so it names no core.
        ['Linux: an address-space limit','1858 -',      @linux, meminfo => $mem->(8_192_000), limits => $lim->(4_096_000_000)],
        ['Linux: a tight one',           '- -',         @linux, meminfo => $mem->(8_192_000), limits => $lim->(1_536_000_000)],
        ['Linux: a wide one',            '8000 8000',   @linux, meminfo => $mem->(8_192_000), limits => $lim->(64 * 2**30)],
        ['macOS: hw.memsize',            '8192 8192',   os => 'darwin',  sysctl => "8589934592\n"],
        ['FreeBSD: hw.physmem, capped',  '16384 16384', os => 'freebsd', sysctl => "68585259008\n"],
        ['a sysctl that said nothing',   '- -',         os => 'openbsd', sysctl => ''],
        ['a system with no reader',      '- -',         os => 'solaris'],
    ) {
        my ($name, $want, %facts) = @$r;
        my $got = $policy->(%facts);
        is(join(' ', map { $_ // '-' } @$got{qw(mb core_mb)}), $want, "heap policy: $name");
    }

    delete local $ENV{PCL_DYNAMIC_SPACE_MB};
    my $flag = sub { $_[0] =~ /--dynamic-space-size (\d+)/ ? $1 : 'none' };
    my $rt   = "$root/cl/pcl-runtime.lisp";
    my $here = $policy->(PCLSbcl->can('machine_facts') ? PCLSbcl::machine_facts() : ());
    my $line = `$pcl --verbose -e 1 2>&1`;
    SKIP: {
        skip 'this machine is at or below the default heap', 2 if exists $here->{mb} && !defined $here->{mb};
        is($flag->($line), $here->{mb} // 'the machine policy', 'the DRIVER starts a program with the heap the policy gives here');
        like($line, qr/--non-interactive --eval \(let \(\(n 53687091\)\)/,
             '... and with the nursery of a 1 GB heap (5 % of it), before any other form');
    }
    {
        local $ENV{PCL_DYNAMIC_SPACE_MB} = 1500;
        my $l = `$pcl --verbose -e 1 2>&1`;
        is($flag->($l) . ($l =~ /\(let \(\(n 53687091\)\)/ ? ' pinned' : ''), '1500 pinned',
           'PCL_DYNAMIC_SPACE_MB wins over the machine, with the same nursery');
        local $ENV{PCL_DYNAMIC_SPACE_MB} = 768;
        $l = `$pcl --verbose -e 1 2>&1`;
        is($flag->($l) . ($l =~ /bytes-consed/ ? ' pinned' : ''), '768',
           '... and a heap below 1 GB keeps SBCL\'s own smaller nursery');
        local $ENV{PCL_DYNAMIC_SPACE_MB} = '4g';
        is(scalar(`$pcl -e 1 2>&1`),
           "PCL: PCL_DYNAMIC_SPACE_MB must be a positive integer (the heap in MB), not '4g'\n",
           '... and a typo in it dies naming the variable');
    }
    is($flag->(join ' ', PCLSbcl::sbcl_prefix(runtime => $rt, env_core => 1)), 'none',
       'DID NOT MOVE: the gate\'s own prefix carries no heap flag');
    my $rp = "$dir/heap.pl";
    open my $fh, '>', $rp or die "write $rp: $!";
    print $fh "1;\n";
    close $fh;
    my $shown = `PCL_SHOW_SBCL=1 $root/runpcl $rp 2>&1`;
    is(($shown =~ /^SBCL\[runpcl\]/m ? 'shown ' : '') . $flag->($shown), 'shown none',
       'DID NOT MOVE: neither does runpcl\'s');
    like(scalar(`$pcl --cache-info 2>/dev/null`), qr/^Heap for this run: \d+ MB\n  \(\S/m,
         '--cache-info says how large the heap is and where the number came from');

    # THE CORE the driver starts is saved under the heap it is started with; the
    # instruments' core keeps its name.
    SKIP: {
        skip 'no cached cores in this run (PCL_NO_CORE / PCL_CORE)', 2 if $ENV{PCL_NO_CORE} || $ENV{PCL_CORE};
        my $core_of = sub { $_[0] =~ /--core (\S+)/ ? $1 : 'none' };
        my $theirs  = $core_of->(join ' ', PCLSbcl::sbcl_prefix(runtime => $rt));
        like($theirs, qr{/pcl-[0-9a-f]{8}-[0-9a-f]{12}\.core\z}, 'DID NOT MOVE: the instruments\' core');
        my $want = $theirs;
        my $size = $here->{core_mb};
        if (defined $size && $size =~ /\A[0-9]+\z/) {
            my $p = 1024;
            $p *= 2 while $p < $size;
            $want =~ s/\.core\z/-h$p.core/;
        }
        elsif (!exists $here->{core_mb}) { $want = 'the core for the machine\'s heap' }
        is($core_of->($line), $want, 'the driver\'s core is the one saved under its own heap size');
    }
    SKIP: {
        skip 'ulimit -v is a Linux row', 1 if $^O ne 'linux';
        is(scalar(`(ulimit -v 4000000; $pcl -e 'print 6*7') 2>&1`), '42',
           'DID NOT MOVE: a program starts under ulimit -v 4000000');
    }

    # THE MECHANISM of the nursery form
    # -- about 150 MB of garbage, nothing kept.
    # At 5 % of a 13 GB heap there is no collection at all.
    my $garbage = "$dir/garbage.pl";
    open my $gh, '>', $garbage or die "write $garbage: $!";
    print $gh 'my $t = 0; for my $i (1 .. 200_000) { my @a = split /,/, "a$i,b$i,c$i"; $t += @a } print "$t\n";';
    close $gh;
    my $collections = sub {
        my $log = "$dir/gc.log";
        unlink $log;
        local $ENV{PCL_GC_LOG} = $log;
        my $out = `$pcl $garbage 2>&1`;
        my $text = do { local $/; open my $l, '<', $log or return "no log ($out)"; <$l> };
        return $text =~ /^# summary .*\bgcs=(\d+)/m ? $1 : "no summary";
    };
    my $n = $collections->();
    my $base = do { local $ENV{PCL_DYNAMIC_SPACE_MB} = 1024; $collections->() };
    cmp_ok($base, '>=', 2, 'a garbage-making program is collected at a 1 GB heap');
    is($n, $base, '... and exactly as often at the machine\'s heap');
}
