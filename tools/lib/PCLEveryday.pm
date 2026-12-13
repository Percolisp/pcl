# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

package PCLEveryday;
# PCLEveryday -- THE ONE READING OF A PROGRAM'S RESULT for tools/everyday-smoke.pl
# (task #2099) and the Rosetta classifier, tools/rosetta-corpus classify
# (task #2104, s543o).
#
# A run of tools/everyday-smoke.pl leaves, per program, <outdir>/<area>/<name>.out,
# .err and .rc; the corpus holds <corpus>/<area>/<name>.expect and, when perl
# exits non-zero, .rc.  The runner turns those into a VERDICT (same / DIFF /
# RC / TIMEOUT) and a first differing line; the classifier asks the same
# question of a finished run's outdir.  Two readers, one definition (CLAUDE.md
# rule 11): these subs were the runner's own until s543o and moved here
# unchanged, so the battery's verdicts cannot move by the move.
use strict;
use warnings;
use Exporter 'import';
use File::Basename qw(dirname);
use File::Path qw(make_path remove_tree);
use PCLDistPrereq ();
our @EXPORT_OK = qw(first_diff_line verdict_for expected_rc_of first_complaint child_env TIMEOUT_RC
                    dist_own_file dist_copy dist_command);

# The exit status the runner WRITES into <outdir>/<area>/<name>.rc for a program
# it killed at --timeout (no process exits -1, so it cannot be a real status).
use constant TIMEOUT_RC => -1;

sub _slurp { my ($p) = @_; open my $h, '<:raw', $p or return undef; local $/; my $t = <$h>; close $h; return defined $t ? $t : '' }

# The 1-based number of the first STDOUT line that differs.  When one side is
# a prefix of the other, that is the first line the shorter one does not have.
sub first_diff_line {
    my ($want, $got) = @_;
    my @w = split /(?<=\n)/, $want;
    my @g = split /(?<=\n)/, $got;
    my $n = @w < @g ? @w : @g;
    for my $i (0 .. $n - 1) { return $i + 1 if $w[$i] ne $g[$i] }
    return $n + 1;
}

# The expected exit status of the program whose files are BASE.* (BASE.rc, or 0).
sub expected_rc_of { my ($base) = @_; my $t = _slurp("$base.rc"); return defined $t && $t =~ /(\d+)/ ? $1 : 0 }

sub verdict_for {
    my ($want, $want_rc, $got, $got_rc, $timed_out) = @_;
    return ('TIMEOUT', '-') if $timed_out;
    return ('DIFF', first_diff_line($want, $got)) if $got ne $want;
    return ('RC', '-') if $got_rc != $want_rc;
    return ('same', '-');
}

# THE WORLD A PROGRAM RUNS IN: ONE definition of the environment, used by the
# perl side (expectation derivation), the PCL side (the run) and the reducer
# (tools/rosetta-corpus reduce, s545d).  If these ever differ, every
# expectation is a lie about a world the run does not have.  (The runner's own
# sub until s545d, moved here unchanged.)
sub child_env {
    my %e = %ENV;
    delete @e{ qw(PERL5LIB PERL5OPT PERL_HASH_SEED PERL_PERTURB_KEYS) };
    # s547a: a CPAN distribution's tests read these four to run their author /
    # release / smoker / long tests (the CPAN-R rule of the draw, clause 6:
    # unset on both sides).  A confined run's whitelist drops them anyway.
    delete @e{ qw(AUTHOR_TESTING RELEASE_TESTING AUTOMATED_TESTING EXTENDED_TESTING) };
    $e{TZ} = 'UTC'; $e{LC_ALL} = 'C'; $e{LANG} = 'C';
    # #6001: Test2::Plugin::SRand (every `use Test2::V0` without -no_srand)
    # seeds srand from the LOCAL DATE and prints the seed on STDOUT; a fixed
    # seed holds both.  20261201 = the pwc sample's admission day, so srand is
    # seeded as it was then (docs/rosetta-plan.md 7a).
    $e{T2_RAND_SEED} = '20261201';
    return \%e;
}

# PCL's first REAL complaint: the banner, the compiler's notes and SBCL's
# style warnings are not one, nor the taint switch's announcement (every
# file run under -T / -t prints it, tools/lib/PCLSwitches.pm; s547a: it hid
# the real first complaint of a CPAN-R file that runs tainted).
sub first_complaint {
    my ($text) = @_;
    return '' if !defined $text;
    for my $l (split /\n/, $text) {
        next if $l !~ /\S/;
        next if $l =~ /^PCL Runtime loaded/ || $l =~ /^;/ || $l =~ /^WARNING/ || $l =~ /STYLE-WARNING/;
        next if $l =~ /^pcl: taint checks \(-[Tt]\) are not applied/;
        $l =~ s/\s+$//;
        return $l;
    }
    return '';
}

# ── THE DIST LAYOUT (s547a; the CPAN-R corpus, docs/rosetta-plan.md 9) ─────
# A corpus in the dist layout (tools/everyday-smoke.pl --layout dist) holds
# whole DISTRIBUTIONS: <corpus>/<area>/<Name>/ is a distribution's root as it
# was unpacked, and a PROGRAM is one of its top-level test files t/<file>.t
# that carries an expectation beside it: t/<file>.t.expect (+ t/<file>.t.rc
# for a non-zero status).  The program's GROUP is its distribution.  ONE rule
# for how such a file runs, on both sides, in the admission, the run and the
# reducer alike:
#   * cwd = a FRESH COPY of its distribution's root (dist_copy) -- never the
#     corpus itself, which a test could write into;
#   * the command = CMD, the -I directories of THE ONE @INC rule of a dist's
#     own t/ run (PCLDistPrereq::dist_inc_dirs, tools/run-dist-t.pl's perl
#     oracle's) under that copy, the test file's absolute path in the copy, no
#     arguments (dist_command).

# 1 when a path RELATIVE to a distribution's root is the corpus's own file
# beside a test file (its expectation), never a file of the distribution.
sub dist_own_file { my ($rel) = @_; return $rel =~ m{^t/[^/]+\.t\.(?:expect|rc)\z}s ? 1 : 0 }

# dist_copy(ROOT, DEST): DEST (removed first) becomes a copy of the
# distribution at ROOT -- modes, times and links kept (`cp -a`), the corpus's
# own expectation files left out.  Dies on a failed copy (rule 12).
sub dist_copy {
    my ($root, $dest) = @_;
    remove_tree($dest) if -e $dest || -l $dest;
    make_path(dirname($dest));
    system({ 'cp' } 'cp', '-a', '--', $root, $dest) == 0
        or die "PCLEveryday: cp -a $root $dest failed (exit " . ($? >> 8) . ")\n";
    if (opendir(my $dh, "$dest/t")) {
        for my $f (grep { dist_own_file("t/$_") } readdir $dh) {
            unlink "$dest/t/$f" or die "PCLEveryday: cannot remove $dest/t/$f from the copy: $!\n";
        }
        closedir $dh;
    }
    return;
}

# dist_command(\@CMD, COPY, REL, ROOT) -> the argv that runs the test file
# COPY/REL of the copy at COPY of the distribution at ROOT, under CMD (perl, or
# the command under test).  The -I directories are the ones the rule finds in
# ROOT (default COPY), named under COPY: the argv is made BEFORE the copy is
# (a fresh copy is made at the spawn), so the copy cannot be asked.  The taint
# switch of the file's first line goes first, to perl and to PCL alike
# (PCLDistPrereq::dist_perl_switches; the CPAN-R rule's AMENDMENT 1), read from
# ROOT/REL: the reducer's candidate at COPY/REL runs as its original ran.  The
# world has no PERL5LIB / PERL5OPT to carry (child_env deletes both).
# EXTRA (s551f, the CPAN-D corpus): the lib/ directories of the distribution's
# dependency closure, in closure order, AFTER its own (dist_inc_dirs' `extra`):
# absolute, read in place -- only the distribution itself is copied.
sub dist_command {
    my ($cmd, $copy, $rel, $root, $extra) = @_;
    $root //= $copy;
    my @inc = map { index($_, "$root/") == 0 ? $copy . substr($_, length $root) : $_ }
              PCLDistPrereq::dist_inc_dirs($root, extra => $extra || []);
    return (@$cmd, PCLDistPrereq::dist_perl_switches("$root/$rel", inc => \@inc), "$copy/$rel");
}

1;
