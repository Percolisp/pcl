#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# everyday-smoke.pl — how many ORDINARY Perl programs does PCL answer exactly
# like perl?  (task #2099; USER, s493: "Yes, run on demand", and at the end of
# s494: build it early and STEER BY ITS NUMBER — the goal is > 90 %.)
#
# The suites this project runs measure the language in ISOLATION and in bulk:
# perl's own t/ and perl-tests/ rank exotic gaps first, because that is what
# they contain.  What an ordinary script meets shows up only when ORDINARY
# Perl is compared with perl, byte for byte — which is what the s491/s492/s493
# batteries did by hand (103 programs, 68 identical).  This is that
# measurement made repeatable:
#
#     tools/everyday-smoke.pl
#     …
#     EVERYDAY: 85 of 122 identical to perl (69.7 %) -- 87e4e4b3 gen v2-1740
#
# THE LAST LINE IS THE NUMBER.  It is stable and greppable on purpose: every
# batch report quotes it before and after.
#
# WHAT IT IS NOT: a compatibility percentage.  The programs were written to
# COVER GROUND, not sampled from real code, and the denominator grows as
# programs are added.  It answers one question — "is ordinary Perl getting
# better batch by batch?" — and no other.  docs/everyday-battery.md says this
# at length; do not quote the number without it.
#
# ---------------------------------------------------------------- the design
#
# A RUN NEEDS NO PERL.  Every program's expected STDOUT is checked in beside
# it (`<name>.expect`, bytes) together with its exit status when that is not 0
# (`<name>.rc`), so a run is reproducible on a machine with no perl build and
# cannot drift with the oracle.  perl is needed in exactly two places, both
# opt-in: `--bless-expect` (derive an expectation) and `--verify-with-perl`
# (re-derive everything and report DRIFT).
#
# A PROGRAM IS ADMITTED ONLY IF PERL'S ANSWER IS A FACT OF THE PROGRAM, not of
# the run.  `--bless-expect` runs the program three times under perl — twice in
# place and once as a COPY under a different absolute path with a different cwd
# — and refuses to write an expectation unless all three agree in STDOUT bytes
# and status.  That catches `$0` / `__FILE__`, cwd-relative files, the clock,
# `$$`, `rand`, and unsorted `keys` (perl randomizes its hash seed per run, so
# three plain runs are a real hash-order test).
#
# THE WORLD IS THE SAME ON BOTH SIDES (one sub, `child_env`, builds it for the
# perl side and the PCL side alike): cwd is a fresh empty directory per
# program, TZ=UTC, LC_ALL=C, LANG=C, T2_RAND_SEED=20261201 (#6001: Test2's
# srand note would print the date), and PERL5LIB / PERL5OPT / PERL_HASH_SEED /
# PERL_PERTURB_KEYS are removed.
#
# THE BASELINE IS A LIST OF WHAT IS WRONG (baselines/everyday-baseline.tsv),
# like baselines/fail-baseline.tsv: a `same` program has NO row.  Every row
# carries a CAUSE — a task number or a docs/not-supported.md anchor — that
# explains THE FIRST DIFFERING LINE, and rows leave BY EDIT.  There is
# deliberately no --bless-baseline: a baseline you can re-bless is a baseline
# that absorbs regressions silently.
#
#   NEW          not `same`, no baseline row                    => exit 1
#   FIXED        a row whose program is now `same`              => edit it out
#   MOVED        same row, different first-diff line/verdict    => re-attribute
#   UNEXPLAINED  a row with an empty cause                      => exit 1
#   STALE        a row naming a program that does not exist     => exit 1
#
# USAGE
#   tools/everyday-smoke.pl [OPTIONS] [AREA | FILE …]
#
#   --jobs N            programs in parallel (default 2)
#   --timeout S         seconds per program (default 60; `# timeout: S` in a
#                       program's header raises it for that one)
#   --pcl CMD           the command under test (default <root>/pcl)
#   --corpus DIR        the corpus (default <root>/everyday)
#   --baseline FILE     the baseline (default <root>/baselines/everyday-baseline.tsv;
#                       `--baseline none` = verdicts only, no buckets)
#   --outdir DIR        where results and work directories go (default <root>/.everyday);
#                       also where perl's copies of --verify-with-perl and the
#                       admission's third run are made (#6150: ONE filesystem
#                       for both sides -- a directory reads back in another
#                       order on another filesystem)
#   --record            append one row to baselines/everyday-history.tsv
#                       (whole-corpus runs on a clean tree only; a non-default
#                       corpus needs --history)
#   --history FILE      the history --record appends to (default
#                       <root>/baselines/everyday-history.tsv)
#   --label NAME        a NAMED corpus: the summary line reads `NAME: N of M ...`
#                       (in capitals) instead of `EVERYDAY (corpus DIR): ...`;
#                       refused for the default corpus, whose line is EVERYDAY
#   --bless-expect      derive .expect/.rc for the named programs (needs perl)
#   --verify-with-perl  re-derive everything and report DRIFT / NEEDS (needs perl)
#   --list              print the selected programs and exit
#   --confine CACHE     run EVERY program command (perl's and PCL's, and the
#                       `# needs:` probes) inside the bubblewrap confinement of
#                       tools/lib/PCLConfine.pm, with CACHE as its own PCL cache
#                       root (s544c: programs nobody here vetted).  Its self-test
#                       runs first; bwrap missing or the test failing is exit 2
#                       and nothing runs -- there is no unconfined fallback.
#                       A run first warms CACHE with a program of our own.
#   --as NAME.pl        (s554d, #6881; the flat layout only) every program is started
#                       under ONE script name: copied as NAME.pl into its own work
#                       directory, which is its cwd, and named NAME.pl with no path
#                       -- by perl (the admission's three runs, --verify-with-perl)
#                       and by the command under test alike, so a program that
#                       prints `$0` prints the same on both sides.  The admission's
#                       COPY is then another DIRECTORY with the same name, started
#                       the same way: runs 1 and 2 share one directory.
#                       (A program's INPUT is its own files beside it, on both
#                       sides: NAME.args, one argument per line -- s554d; it wins
#                       over the `# args:` header -- and NAME.stdin, else /dev/null.)
#   --hide-compiled     (s553x; with --confine and a perl mode only) the compiled
#                       modules installed beside perl's own core are not there
#                       (PCLConfine::compiled_inc_dirs, an empty mount over each).
#   --refused-stderr D  (s553x; --bless-expect only) the STDERR of a program
#                       refused because perl exited non-zero, as D/<key>.err
#   --perl-env K=V      (s553x; a perl mode only; repeatable) one more variable
#                       in perl's world (a module's own plain-Perl switch)
#   --layout dist       (s547a) the corpus holds whole DISTRIBUTIONS: a program
#                       is a top-level test file <area>/<Name>/t/<file>.t with
#                       its expectation beside it (t/<file>.t.expect, .rc), run
#                       from a FRESH COPY of its distribution's root with the
#                       one @INC rule of a dist's own t/ run (PCLEveryday's dist
#                       layout); the program's GROUP is its distribution and the
#                       summary line counts GROUPS: `LABEL: n of N distributions
#                       identical to perl`, then `files: f of F`.  A test file
#                       without an expectation is the distribution's, not the
#                       corpus's: a whole-corpus run leaves it out, --bless-expect
#                       may name it.  Default `flat` (<area>/<name>.pl).
#   --drifted FILE      (s547a stage 2; the dist layout only) the programs a
#                       DRIFT PASS taken just before this run named -- perl's
#                       own re-run of them moved against their expectation (a
#                       line `<area>/<Name>/t/<file>.t TAB why` each; `#` lines
#                       are comments).  A drifted program is judged DRIFTED,
#                       never a difference: it is not run, it leaves the files
#                       count, and a distribution whose every program drifted
#                       leaves the count of distributions.  The number reads
#                       over what is left, and a `drifted:` line under the
#                       files line counts what left.  tools/rosetta-corpus run
#                       takes the pass and passes this (the run order of s548).
#   --dist-inc FILE     (s551f; the dist layout only) the -I directories a
#                       distribution's test files get AFTER its own t/lib and
#                       lib -- THE ONE @INC RULE of the CPAN-D corpus: the lib/
#                       of every distribution of its dependency closure, in
#                       closure order -- on BOTH sides: a line `<area>/<Name>
#                       TAB DIR TAB DIR ...` per distribution (no DIR: an empty
#                       closure).  Each DIR is shown read-only to a confined
#                       run.  A selected program whose distribution has no line
#                       is an error, never a run without its dependencies.
#   --strata FILE       (s551f) a line `<area>/<Name> TAB STRATUM` per distribution
#                       (s554d: in the flat layout, per program): the number is
#                       printed per stratum too, `STRATUM: n of N`, under it.
#
# A NAMED CORPUS (s543o, task #2104) is a non-default --corpus with its own
# --label, --baseline and --history: tools/rosetta-corpus run passes all three
# for the Rosetta corpus (ROSETTA, baselines/rosetta-causes.tsv,
# baselines/rosetta-history.tsv).  Its baseline may carry a CLASS column
# before the cause (see read_baseline); the buckets are the battery's.
#
# EXIT  0 all explained · 1 NEW / UNEXPLAINED / STALE / DRIFT · 2 usage, or the
#       tree or the command under test was not found.
use strict;
use warnings;
use Getopt::Long qw(:config no_ignore_case);
use File::Basename qw(basename dirname);
use File::Path qw(make_path remove_tree);
use File::Temp qw(tempdir);
use File::Copy qw(copy);
use File::Spec;
use POSIX qw(:sys_wait_h);
use Text::ParseWords qw(shellwords);
use Cwd qw(abs_path);
use FindBin qw($RealBin);
use lib "$RealBin/lib";
use PCLPaths ();   # the ONE root resolver (task #1302)
use PCLEveryday qw(first_diff_line verdict_for expected_rc_of first_complaint child_env TIMEOUT_RC
                   dist_copy dist_command);
use PCLConfine qw(prefix confined_env self_test compiled_inc_dirs);
use PCLFaces ();   # the ONE reading of a program that does not transpile (s550c, #6372)

# The file in a program's WORK where pl2cl records a failed transpile
# (PCL_FACE_LOG; read and removed by finish()).
my $FACE_LOG = '.pcl-face-log';

my $LINE_WIDTH = 160;   # every per-program line is cut to one terminal line
# A program's STDOUT is read at most this far (s544c: a held-out program that
# printed gigabytes in its eight seconds took the runner down with "Out of memory
# in perl:util:safesysrealloc").  More is a HUGE OUTPUT: refused at admission,
# a DIFF in a run -- no expectation is anywhere near it.
my $MAX_READ = 64 * 1024 * 1024;

# ------------------------------------------------------------------ options
my %opt = (jobs => 2, timeout => 60, layout => 'flat');
GetOptions(\%opt, qw(jobs=i timeout=i pcl=s corpus=s baseline=s outdir=s
                     record history=s label=s bless-expect verify-with-perl list confine=s layout=s drifted=s dist-inc=s strata=s as=s hide-compiled refused-stderr=s perl-env=s@ help|h))
    or usage(2);
usage(0) if $opt{help};
if ($opt{layout} !~ /^(?:flat|dist)\z/) { print STDERR "everyday-smoke: --layout is flat or dist, not '$opt{layout}'\n"; exit 2 }
# THE DIST LAYOUT (s547a): programs are distributions' test files, run from a copy of their distribution.
my $DIST = $opt{layout} eq 'dist';
# THE ONE SCRIPT NAME (s554d): spawn copies the program to WORK/$AS, program_argv names it.
my $AS = $opt{as};
if (defined $AS && ($DIST || $AS !~ /^\w[\w-]*\.pl\z/)) {
    print STDERR "everyday-smoke: --as takes a script name (letters, digits, - or _, then .pl), the flat layout only; got '$AS'\n"; exit 2;
}

my $ROOT = eval { PCLPaths::root($0) };
if (!defined $ROOT) { print STDERR $@; exit 2 }

my $CORPUS_DEFAULT = "$ROOT/everyday";
# ABSOLUTE, because spawn() changes into the program's work directory before it
# opens the output files and execs the program (s543o: a relative --corpus or
# --outdir made every program DIFF, and --bless-expect refuse every program).
my $CORPUS   = defined $opt{corpus} ? File::Spec->rel2abs(_rstrip_slash($opt{corpus})) : $CORPUS_DEFAULT;
my $OUTDIR   = defined $opt{outdir} ? File::Spec->rel2abs(_rstrip_slash($opt{outdir})) : "$ROOT/.everyday";
my $HISTORY  = defined $opt{history} ? $opt{history} : "$ROOT/baselines/everyday-history.tsv";
my $BASELINE = defined $opt{baseline} ? $opt{baseline}
                                      : "$ROOT/baselines/everyday-baseline.tsv";
my $DEFAULT_CORPUS = (abs_path($CORPUS) // $CORPUS) eq (abs_path($CORPUS_DEFAULT) // $CORPUS_DEFAULT);

if (!-d $CORPUS) { print STDERR "everyday-smoke: no corpus directory $CORPUS\n"; exit 2 }

# The summary line's NAME: EVERYDAY for the default corpus, always -- the
# battery's line is quoted by every batch report and by docs/everyday-battery.md,
# so no option renames it.  A named corpus prints its --label in capitals.
my $LABEL;
if (defined $opt{label}) {
    if ($DEFAULT_CORPUS) { print STDERR "everyday-smoke: --label names a non-default --corpus; the default corpus's line is EVERYDAY\n"; exit 2 }
    if ($opt{label} !~ /^[A-Za-z][A-Za-z0-9_-]*$/) { print STDERR "everyday-smoke: --label '$opt{label}' is not a name (a letter, then letters, digits, - or _)\n"; exit 2 }
    $LABEL = uc $opt{label};
}

# The command under test.  Split like a shell word list so `--pcl 'perl -X'`
# works; the default is the tree's own driver (NOT runpcl: script arguments
# must reach the program).
my @PCL = $opt{pcl} ? shellwords($opt{pcl}) : ("$ROOT/pcl");
if (!$opt{'bless-expect'} && !$opt{'verify-with-perl'} && !-x $PCL[0]) {
    print STDERR "everyday-smoke: $PCL[0] is not executable (--pcl CMD overrides it)\n";
    exit 2;
}

# ------------------------------------------------------------ program lookup
#
# A program is <corpus>/<area>/<name>.pl.  A positional argument is an AREA
# (a directory under the corpus) or a path to a .pl file; with none, the whole
# corpus is selected and the run may quote its number as THE number.
my @ALL = all_programs($CORPUS);
if (!@ALL) { print STDERR "everyday-smoke: no programs under $CORPUS\n"; exit 2 }
# The corpus's programs: in the dist layout only the test files that carry an
# expectation (the admitted ones); every test file can still be NAMED (the
# admission names the ones it judges).
my @MEMBERS = $DIST ? grep { -f "$_->{base}.expect" } @ALL : @ALL;

# THE DRIFT PASS'S VERDICT (--drifted): the drifted programs leave the members
# before anything is selected, so the whole corpus is still the whole corpus.
my $DRIFT = defined $opt{drifted} ? read_drifted($opt{drifted}, \@MEMBERS) : undef;
@MEMBERS = grep { !$DRIFT->{keys}{ $_->{key} } } @MEMBERS if $DRIFT;

my ($SELECTED, $IS_SUBSET) = select_programs(\@ALL, \@MEMBERS, \@ARGV);
@$SELECTED = grep { !$DRIFT->{keys}{ $_->{key} } } @$SELECTED if $DRIFT;   # (one named by its key)
if (!@$SELECTED) { print STDERR "everyday-smoke: nothing selected\n"; exit 2 }

# THE CLOSURE'S -I DIRECTORIES and THE STRATA (s551f, the CPAN-D corpus): per
# distribution, from the files tools/rosetta-corpus writes from its manifest.
my $DIST_INC = defined $opt{'dist-inc'} ? read_group_table($opt{'dist-inc'}, '--dist-inc', $SELECTED) : undef;
my $STRATA   = defined $opt{strata}     ? read_group_table($opt{strata}, '--strata', $SELECTED)       : undef;
if ($STRATA && (my ($bad) = grep { @{ $STRATA->{$_} } != 1 } sort keys %$STRATA)) {
    print STDERR "everyday-smoke: --strata $opt{strata}: $bad has no single stratum\n"; exit 2;
}

if ($opt{list}) { print "$_->{key}\n" for @$SELECTED; exit 0 }

# THE CONFINEMENT (s544c): every program command below is exec'd through
# PCLConfine's bubblewrap prefix (spawn), with this cache root.  Its self-test
# runs before anything else; a failure is exit 2 with nothing run.
my $CONFINE;
if (defined $opt{confine}) {
    $CONFINE = File::Spec->rel2abs(_rstrip_slash($opt{confine}));
    # ONE PROGRAM AT A TIME: every sandbox has its own pid namespace, so every
    # confined PCL process sees itself as pid 2 -- and PCL's cache writers name
    # their in-flight temp file by pid (%p-cache-temp-path), so two sandboxes
    # compiling one cache entry at once write ONE temp file (task #5880: a
    # corrupt fasl, an SBCL AVER at its load).  Refused, never silently serialised.
    # (--bless-expect and --verify-with-perl run one program at a time anyway.)
    if ($opt{jobs} > 1 && !$opt{'bless-expect'} && !$opt{'verify-with-perl'}) {
        print STDERR "everyday-smoke: --confine runs one program at a time (--jobs 1): confined processes share one\n"
                   . "  cache and all see pid 2, so cache temp names collide (task #5880); --jobs $opt{jobs} refused\n";
        exit 2;
    }
    if (my $why = self_test(cache => $CONFINE, root => $ROOT)) {
        print STDERR "everyday-smoke: --confine: $why -- nothing run\n";
        exit 2;
    }
    print STDERR "everyday-smoke: confined (bubblewrap; PCL cache $CONFINE)\n";
}

my %PERL_ENV;
for my $kv (@{ $opt{'perl-env'} || [] }) {
    if ($kv !~ /^(\w+)=(.*)\z/s || !($opt{'bless-expect'} || $opt{'verify-with-perl'})) {
        print STDERR "everyday-smoke: --perl-env K=V goes with --bless-expect or --verify-with-perl (perl's side only)\n";
        exit 2;
    }
    $PERL_ENV{$1} = $2;
}
# THE HIDDEN DIRECTORIES (--hide-compiled; s553x): empty for every perl run.  A
# PCL run is refused it: PCL's compiler loads PPI's compiled dependencies there.
my @HIDE;
if ($opt{'hide-compiled'}) {
    if (!defined $CONFINE || !($opt{'bless-expect'} || $opt{'verify-with-perl'})) {
        print STDERR "everyday-smoke: --hide-compiled goes with --confine and --bless-expect or --verify-with-perl (perl's side only)\n";
        exit 2;
    }
    @HIDE = eval { compiled_inc_dirs() };
    if ($@) { print STDERR $@; exit 2 }
    print STDERR "everyday-smoke: hidden from perl (compiled modules beside its core): ", (join(' ', @HIDE) || 'none'), "\n";
}

exit bless_expect($SELECTED)      if $opt{'bless-expect'};
exit verify_with_perl($SELECTED)  if $opt{'verify-with-perl'};
exit run_corpus($SELECTED, $IS_SUBSET);

# =========================================================================
# the corpus
# =========================================================================

# Every <area>/<name>.pl under DIR, sorted, as records the rest of the file
# uses: key, area, name, path, and the header facts (args, needs, timeout,
# expect-rc, stdin).
sub all_programs {
    my ($dir) = @_;
    my @out;
    opendir(my $dh, $dir) or return ();
    for my $area (sort grep { $_ !~ /^\./ } readdir $dh) {
        next if !-d "$dir/$area";
        opendir(my $ah, "$dir/$area") or next;
        if ($DIST) {
            # <area>/<Name>/t/<file>.t: every top-level test file of every distribution
            for my $g (sort grep { $_ !~ /^\./ && -d "$dir/$area/$_" } readdir $ah) {
                opendir(my $th, "$dir/$area/$g/t") or next;
                push @out, map { dist_record($dir, $area, $g, $_) } sort grep { /\.t\z/ && -f "$dir/$area/$g/t/$_" } readdir $th;
                closedir $th;
            }
            closedir $ah;
            next;
        }
        for my $f (sort grep { /\.pl$/ } readdir $ah) {
            (my $name = $f) =~ s/\.pl$//;
            push @out, program_record($dir, $area, $name);
        }
        closedir $ah;
    }
    closedir $dh;
    return @out;
}

sub program_record {
    my ($dir, $area, $name) = @_;
    my $path = "$dir/$area/$name.pl";
    my $p = {
        key => "$area/$name", area => $area, name => $name, path => $path,
        base => "$dir/$area/$name", work => "$area/$name",
        args => [], needs => [], timeout => undef, expect_rc => undef,
    };
    read_headers($p);
    if (defined(my $t = slurp("$p->{base}.args"))) { $p->{args} = [split /\n/, $t] }   # (s554d)
    $p->{stdin} = -f "$p->{base}.stdin" ? "$p->{base}.stdin" : '/dev/null';
    return $p;
}

# A test file of a distribution (the dist layout, s547a): its key and name hold
# the file's own name (`cpanr/Foo-Bar/t/01-basic.t`), its expectation is
# beside it (base = the file itself), its GROUP is the distribution, its ROOT
# the distribution's root in the corpus, and it runs from a fresh copy of that
# root (work: <outdir>/work/<area>/<Name>/<file>).  No header is read (the
# file is its author's), no stdin file, no arguments.
sub dist_record {
    my ($dir, $area, $group, $file) = @_;
    my $path = "$dir/$area/$group/t/$file";
    return {
        key => "$area/$group/t/$file", area => $area, name => "$group/t/$file", path => $path, base => $path,
        # (the copy's own directory is named as the distribution's, as in the admission's runs)
        group => "$area/$group", root => "$dir/$area/$group", rel => "t/$file", work => "$area/$group/$file/$group",
        args => [], needs => [], timeout => undef, expect_rc => undef, stdin => '/dev/null',
    };
}

# The argv of PROGRAM under CMD, run from WORK: a distribution's test file runs
# from the copy of its distribution at WORK (PCLEveryday::dist_command); any
# other program is FILE (the program itself, or the admission's copy) and its
# `# args:`.
sub program_argv {
    my ($cmd, $p, $work, $file) = @_;
    return dist_command($cmd, $work, $p->{rel}, $p->{root}, $DIST_INC ? $DIST_INC->{ $p->{group} } : undef) if $p->{root};
    return (@$cmd, $AS // $file // $p->{path}, @{ $p->{args} });
}

# The header comments the runner reads.  They are ordinary Perl comments, so a
# program still runs by hand:
#   # args: alpha beta        script arguments
#   # needs: Module::Name     perl must have it to DERIVE the expectation
#   # timeout: 120            this one is slow
#   # expect-rc: 2            perl is expected to exit non-zero
#   # origin: …               where the program came from (informational)
sub read_headers {
    my ($p) = @_;
    open my $fh, '<:raw', $p->{path} or return;
    while (defined(my $l = <$fh>)) {
        last if $l !~ /^\s*#/ && $l =~ /\S/;   # headers live in the leading comments
        if    ($l =~ /^#\s*args:\s*(.*?)\s*$/)      { $p->{args}      = [ shellwords($1) ] }
        elsif ($l =~ /^#\s*needs:\s*(.*?)\s*$/)     { push @{ $p->{needs} }, split ' ', $1 }
        elsif ($l =~ /^#\s*timeout:\s*(\d+)\s*$/)   { $p->{timeout}   = $1 }
        elsif ($l =~ /^#\s*expect-rc:\s*(\d+)\s*$/) { $p->{expect_rc} = $1 }
    }
    close $fh;
    return;
}

# --drifted FILE (the dist layout's; s547a stage 2): -> { keys => { key => 1 },
# files, groups (distributions with a drifted file), groups_out (distributions
# whose EVERY member drifted: they leave N) }.  Every key must be a member: a
# drift list of another corpus or another build is an error, never ignored.
sub read_drifted {
    my ($file, $members) = @_;
    my $why = !$DIST ? "--drifted is the dist layout's (--layout dist)"
            : ($opt{'bless-expect'} || $opt{'verify-with-perl'}) ? '--drifted belongs to a run, not to --bless-expect / --verify-with-perl'
            : undef;
    if (defined $why) { print STDERR "everyday-smoke: $why\n"; exit 2 }
    open my $fh, '<:raw', $file or do { print STDERR "everyday-smoke: --drifted $file: $!\n"; exit 2 };
    my %member = map { ($_->{key} => $_) } @$members;
    my (%keys, %n_drift, %n_all);
    while (defined(my $l = <$fh>)) {
        next if $l =~ /^\s*#/ || $l !~ /\S/;
        chomp $l;
        my ($k, $w) = split /\t/, $l, 2;
        if (!$member{$k}) { print STDERR "everyday-smoke: --drifted $file names $k, not a program of $CORPUS\n"; exit 2 }
        next if $keys{$k}++;
        $n_drift{ $member{$k}{group} }++;
    }
    close $fh;
    $n_all{ $_->{group} }++ for @$members;
    return { keys => \%keys, files => scalar(keys %keys), groups => scalar(keys %n_drift),
             groups_out => scalar(grep { $n_drift{$_} == $n_all{$_} } keys %n_drift) };
}

# --dist-inc FILE / --strata FILE (the dist layout's; s551f): -> { group =>
# [FIELD...] }, a line `<area>/<Name> TAB FIELD ...` each (`#` lines are
# comments).  Every selected program's distribution must have a line: one
# without would run without its dependencies, or uncounted in its stratum.
# In the flat layout (--strata only, s554d) a program is its own group.
sub read_group_table {
    my ($file, $what, $selected) = @_;
    if (!$DIST && $what ne '--strata') { print STDERR "everyday-smoke: $what is the dist layout's (--layout dist)\n"; exit 2 }
    open my $fh, '<:raw', $file or do { print STDERR "everyday-smoke: $what $file: $!\n"; exit 2 };
    my %t;
    while (defined(my $l = <$fh>)) {
        next if $l =~ /^\s*#/ || $l !~ /\S/;
        chomp $l;
        my ($g, @f) = split /\t/, $l;
        if (exists $t{$g}) { print STDERR "everyday-smoke: $what $file names $g twice\n"; exit 2 }
        $t{$g} = [grep { length } @f];
    }
    close $fh;
    if (my ($p) = grep { !$t{ $_->{group} // $_->{key} } } @$selected) {
        print STDERR "everyday-smoke: $what $file has no line for ", $p->{group} // $p->{key}, " (its program $p->{key})\n"; exit 2;
    }
    return \%t;
}

# A named program (a key or a path) may be any program of ALL; an AREA (or, in
# the dist layout, a distribution `<area>/<Name>`) selects its MEMBERS.
sub select_programs {
    my ($all, $members, $argv) = @_;
    return ($members, 0) if !@$argv;
    my %by_key  = map { $_->{key} => $_ } @$all;
    my %by_path = map { (abs_path($_->{path}) // $_->{path}) => $_ } @$all;
    my (@sel, %seen);
    for my $a (@$argv) {
        my @hit;
        if (-f $a) {
            my $ap = abs_path($a) // $a;
            @hit = grep { defined } ($by_path{$ap});
            if (!@hit) { print STDERR "everyday-smoke: $a is not in $CORPUS\n"; exit 2 }
        }
        elsif ($by_key{$a}) { @hit = ($by_key{$a}) }
        else {
            (my $area = $a) =~ s{/+$}{};
            @hit = grep { $_->{area} eq $area || ($_->{group} // '') eq $area } @$members;
            if (!@hit) { print STDERR "everyday-smoke: no area or program '$a'\n"; exit 2 }
        }
        for my $h (@hit) { push @sel, $h if !$seen{ $h->{key} }++ }
    }
    return (\@sel, scalar(@sel) != scalar(@$members));
}

# =========================================================================
# the world both sides run in
# =========================================================================

# ONE definition of the environment, used by the perl side (expectation
# derivation) and the PCL side (the run) -- and by tools/rosetta-corpus
# reduce: PCLEveryday::child_env (here until s545d).  If these ever differ,
# every expectation is a lie about a world the run does not have.

# Run COMMAND on a program in a fresh WORK directory, with its stdin, stdout
# and stderr as files.  Returns (exit-status, timed-out).  The child gets its
# own session so a timeout kills the WHOLE tree: a runaway SBCL survives a
# SIGTERM to the driver alone (measured s493), and a leaked child would then
# hold the next program's files open.
sub spawn {
    my ($cmd, $prog, $work, $out, $err) = @_;
    # A distribution's test file (the dist layout) runs from a fresh COPY of its
    # distribution, made here at WORK; any other program from a fresh empty WORK.
    if ($prog->{root}) { dist_copy($prog->{root}, $work) }
    else { remove_tree($work) if -d $work; make_path($work) }
    if (defined $AS && defined $prog->{path}) {    # (a program of the corpus; the runner's own probes have no path)
        copy($prog->{path}, "$work/$AS") or die "everyday-smoke: cannot copy $prog->{path} to $work/$AS: $!\n";
    }
    my $env = child_env();
    # THE TRANSPILE-FAIL SIDE CHANNEL (s550c, #6372; pl2cl _note_transpile_fail):
    # in WORK, which is writable in the confinement too; finish() reads it.
    $env->{PCL_FACE_LOG} = "$work/$FACE_LOG";
    # THE ONE EXEC POINT of a program command: under --confine it goes through
    # the bubblewrap prefix, with the confined world's environment (s544c).
    my @argv = @$cmd;
    if (defined $CONFINE) {
        @argv = (prefix(work => $work, cache => $CONFINE, ro => [$ROOT, $CORPUS, ($DIST_INC && $prog->{group} ? @{ $DIST_INC->{ $prog->{group} } || [] } : ())],
                        hide => \@HIDE, cmd => $cmd), @$cmd);
        $env  = confined_env($env, $CONFINE);
    }
    $env = { %$env, %PERL_ENV } if %PERL_ENV;
    my $pid = fork();
    die "everyday-smoke: fork: $!\n" if !defined $pid;
    if ($pid == 0) {
        POSIX::setsid();
        %ENV = %$env;
        chdir $work           or POSIX::_exit(126);
        open STDIN,  '<', $prog->{stdin} or POSIX::_exit(126);
        open STDOUT, '>', $out           or POSIX::_exit(126);
        open STDERR, '>', $err           or POSIX::_exit(126);
        exec { $argv[0] } @argv or POSIX::_exit(127);
    }
    return $pid;
}

sub status_of { my ($w) = @_; return ($w & 127) ? 128 + ($w & 127) : ($w >> 8) }

# Run one program to completion (used by the perl side, which is serial).
sub run_serial {
    my ($cmd, $prog, $work, $out, $err, $timeout) = @_;
    my $pid = spawn($cmd, $prog, $work, $out, $err);
    my $start = time();
    while (1) {
        my $got = waitpid($pid, WNOHANG);
        return (status_of($?), 0) if $got == $pid;
        if (time() - $start > $timeout) {
            kill 'KILL', -$pid; kill 'KILL', $pid;
            waitpid($pid, 0);
            return (TIMEOUT_RC, 1);
        }
        select(undef, undef, undef, 0.02);
    }
}

# =========================================================================
# comparison
# =========================================================================

sub slurp { my ($p) = @_; open my $h, '<:raw', $p or return undef; local $/; my $t = <$h>; close $h; return defined $t ? $t : '' }
# A program's output: at most $MAX_READ + 1 bytes, so a longer one is seen as
# longer without ever being held whole.
sub slurp_out { my ($p) = @_; open my $h, '<:raw', $p or return undef; my $t = ''; read($h, $t, $MAX_READ + 1); close $h; return $t }
sub huge { my ($t) = @_; return defined $t && length($t) > $MAX_READ }
sub spew  { my ($p, $t) = @_; open my $h, '>:raw', $p or die "everyday-smoke: $p: $!\n"; print $h $t; close $h }

# first_diff_line, verdict_for, first_complaint and the .rc reading live in
# tools/lib/PCLEveryday.pm since s543o: tools/rosetta-corpus classify reads a
# finished run's outdir with the same definitions (rule 11).
sub expected_rc { my ($p) = @_; return expected_rc_of($p->{base}) }

# =========================================================================
# the run
# =========================================================================

sub run_corpus {
    my ($progs, $is_subset) = @_;

    # Pre-flight: an expectation missing is a corpus error, not a verdict.
    my @noexpect = grep { !-f "$_->{base}.expect" } @$progs;
    if (@noexpect) {
        print STDERR "everyday-smoke: no expectation for:\n";
        print STDERR "    $_->{key}\n" for @noexpect;
        print STDERR "Derive it with:  tools/everyday-smoke.pl --bless-expect FILE…\n";
        exit 2;
    }

    confined_warmup() if defined $CONFINE;

    my %res;   # key => { verdict, line, rc, complaint }
    my %kid;   # pid => record
    my @queue  = @$progs;
    while (@queue || %kid) {
        while (@queue && keys(%kid) < $opt{jobs}) {
            my $p = shift @queue;
            my $dir = "$OUTDIR/$p->{area}";
            make_path(dirname("$dir/$p->{name}"));   # a dist-layout name holds <Name>/t/
            my $work = "$OUTDIR/work/$p->{work}";
            my $pid  = spawn([ program_argv(\@PCL, $p, $work) ], $p, $work,
                             "$dir/$p->{name}.out", "$dir/$p->{name}.err");
            $kid{$pid} = { prog => $p, start => time(), work => $work, dir => $dir,
                           timeout => $p->{timeout} || $opt{timeout} };
        }
        my $reaped = 0;
        for my $pid (keys %kid) {
            my $got = waitpid($pid, WNOHANG);
            if ($got == $pid) { finish($kid{$pid}, status_of($?), 0, \%res); delete $kid{$pid}; $reaped = 1; next }
            if (time() - $kid{$pid}{start} > $kid{$pid}{timeout}) {
                kill 'KILL', -$pid; kill 'KILL', $pid;
                waitpid($pid, 0);
                finish($kid{$pid}, TIMEOUT_RC, 1, \%res);
                delete $kid{$pid};
                $reaped = 1;
            }
        }
        select(undef, undef, undef, 0.05) if !$reaped && (%kid || @queue);
    }

    return report($progs, \%res, $is_subset);
}

# A confined run's cache root is its own (PCLConfine): before the first timed
# program, a program of OUR OWN runs through the command under test inside the
# confinement, so a missing saved core is built there by no fetched program and
# no program's timeout pays for it.  It must print its line, or nothing runs.
sub confined_warmup {
    my $dir = "$OUTDIR/confine-warmup";
    make_path($dir);
    spew("$dir/warmup.pl", qq{my \@n = map { \$_ * 2 } 1 .. 3;\nprint "warm-up \@n\\n";\n});
    my $t0 = time();
    my ($rc, $to) = run_serial([ @PCL, "$dir/warmup.pl" ], { stdin => '/dev/null' }, "$dir/work",
                               "$dir/warmup.out", "$dir/warmup.err", 900);
    my $got = slurp("$dir/warmup.out") // '';
    if ($to || $rc != 0 || $got ne "warm-up 2 4 6\n") {
        print STDERR "everyday-smoke: --confine: the warm-up program of our own failed (exit $rc"
                   . ($to ? ', timed out' : '') . "; $dir/warmup.err) -- nothing run\n";
        exit 2;
    }
    printf STDERR "everyday-smoke: confined warm-up done in %d s\n", time() - $t0;
    return;
}

sub finish {
    my ($k, $rc, $timed_out, $res) = @_;
    my $p = $k->{prog};
    spew("$k->{dir}/$p->{name}.rc", "$rc\n");
    my $got  = slurp_out("$k->{dir}/$p->{name}.out");
    my $want = slurp("$p->{base}.expect");
    my ($v, $line) = verdict_for($want, expected_rc($p), $got, $rc, $timed_out);
    my $err = slurp("$k->{dir}/$p->{name}.err");
    # THE FACE (s550c, #6372: tools/lib/PCLFaces.pm, the board's reading too):
    # the transpile-fail record pl2cl left in WORK, the abort text, the drops.
    my $flog = slurp("$k->{work}/$FACE_LOG");
    my ($face) = PCLFaces::face(transpile_failed => (defined $flog && $flog =~ /^TRANSPILE-FAIL\t/m),
                                stderr => $err, rows => 1, rc => $rc);
    unlink "$k->{work}/$FACE_LOG";
    # A program that matched leaves nothing behind; one that did not keeps its
    # work directory, because what it wrote is usually the evidence.
    remove_tree($k->{work}) if $v eq 'same' && -d $k->{work};
    $res->{ $p->{key} } = { verdict => $v, line => $line, rc => $rc,
                            complaint => first_complaint($err),
                            face => $face, drops => PCLFaces::drop_count($err) };
    return;
}

# =========================================================================
# the report
# =========================================================================

sub report {
    my ($progs, $res, $is_subset) = @_;
    my ($rows, $row_err) = read_baseline($BASELINE);
    if ($row_err) { print STDERR $row_err; exit 2 }

    # one line per NON-same program
    for my $p (@$progs) {
        my $r = $res->{ $p->{key} };
        next if $r->{verdict} eq 'same';
        my $b = $rows->{ $p->{key} };
        my $cause = $b ? $b->{cause} : '(no baseline row)';
        my $line = sprintf("%-7s %-38s %-8s %-22s %s",
                           $r->{verdict}, $p->{key},
                           $r->{line} eq '-' ? '' : "line $r->{line}",
                           $cause, $r->{complaint});
        $line =~ s/\s+$//;
        print substr($line, 0, $LINE_WIDTH), "\n";
    }

    # per-area counts
    my (%same, %tot);
    for my $p (@$progs) { $tot{ $p->{area} }++; $same{ $p->{area} }++ if $res->{ $p->{key} }{verdict} eq 'same' }
    print "\n";
    printf("  %-12s %3d/%-3d same\n", $_, $same{$_} // 0, $tot{$_}) for sort keys %tot;
    # THE FACES of the run (s550c, #6372): the board's line, from the same reading.
    {
        my %f;
        for my $p (@$progs) {
            my $r = $res->{ $p->{key} } or next;
            $f{ $r->{face} }++ if length($r->{face} // '');
            $f{drops}++ if ($r->{drops} // 0) > 0;
        }
        print PCLFaces::summary_line(\%f), "\n";
    }

    my $exit = 0;
    if (defined $BASELINE && $BASELINE ne 'none') {
        $exit = buckets($progs, $res, $rows);
    }

    my $n = 0; $n += $same{$_} // 0 for keys %tot;
    my $m = 0; $m += $tot{$_} for keys %tot;
    # A named corpus is named by its label, so it needs no `corpus DIR`; a
    # subset is said either way, so a partial number is never quoted as THE one.
    my $name = defined $LABEL ? $LABEL : 'EVERYDAY';
    my @qual;
    push @qual, "corpus $CORPUS" if !$DEFAULT_CORPUS && !defined $LABEL;
    push @qual, "subset"         if $is_subset;
    my ($sha, $dirty) = git_state();
    my $head = @qual ? "$name (" . join(', ', @qual) . ")" : $name;
    if ($DIST) {
        # THE NUMBER of the dist layout (s547a): a distribution is IDENTICAL when
        # every one of its programs is `same`; the files line follows it.
        my (%gn, %gsame);
        for my $p (@$progs) { $gn{ $p->{group} }++; $gsame{ $p->{group} }++ if $res->{ $p->{key} }{verdict} eq 'same' }
        my @g = keys %gn;
        my $gs = grep { ($gsame{$_} // 0) == $gn{$_} } @g;
        printf("\n%s: %d of %d distributions identical to perl (%.1f %%) -- %s%s gen %s\nfiles: %d of %d\n",
               $head, $gs, scalar @g, @g ? 100 * $gs / @g : 0, $sha, $dirty ? '+dirty' : '', generation(), $n, $m);
        # The drift pass's count, under the files line: what LEFT the number (judged drifted, never run).
        my $pl = sub { my ($k, $w) = @_; return "$k $w" . ($k == 1 ? '' : 's') };
        printf("drifted: %s of %s left F, %s (every file drifted) left N -- perl's own re-run moved; judged drifted, not run\n",
               $pl->($DRIFT->{files}, 'file'), $pl->($DRIFT->{groups}, 'distribution'), $pl->($DRIFT->{groups_out}, 'distribution'))
            if $DRIFT;
        my $strata = strata_lines({ map { ($_ => ($gsame{$_} // 0) == $gn{$_} ? 1 : 0) } @g });
        record_history($gs, scalar @g, { files => $n }, { files => $m }, $is_subset, $sha, $dirty,
                       ($DRIFT ? " drifted=$DRIFT->{files}/$DRIFT->{groups_out}" : '') . $strata) if $opt{record};
        return $exit;
    }
    printf("\n%s: %d of %d identical to perl (%.1f %%) -- %s%s gen %s\n",
           $head, $n, $m, $m ? 100 * $n / $m : 0, $sha, $dirty ? '+dirty' : '', generation());

    my $strata = strata_lines({ map { ($_->{key} => $res->{ $_->{key} }{verdict} eq 'same' ? 1 : 0) } @$progs });
    record_history($n, $m, \%same, \%tot, $is_subset, $sha, $dirty, $strata) if $opt{record};
    return $exit;
}

# THE STRATA (s551f, the CPAN-D corpus; s554d, a flat one): the same count per
# stratum, printed under the number.  SAME = { group => 1 | 0 }; -> the words
# for the history row's by-area column ('' without --strata).
sub strata_lines {
    my ($same) = @_;
    return '' if !$STRATA;
    my (%sn, %ss);
    for my $g (keys %$same) { my $s = $STRATA->{$g}[0]; $sn{$s}++; $ss{$s} += $same->{$g} }
    printf("%s: %d of %d\n", $_, $ss{$_}, $sn{$_}) for sort keys %sn;
    return join('', map { " $_=$ss{$_}/$sn{$_}" } sort keys %sn);
}

# NEW / FIXED / MOVED / UNEXPLAINED / STALE.  NEW, UNEXPLAINED and STALE fail
# the run; FIXED and MOVED are printed, because a row leaves or is
# re-attributed BY HAND.
sub buckets {
    my ($progs, $res, $rows) = @_;
    my %have = map { $_->{key} => 1 } @$progs;
    my (@new, @fixed, @moved, @unexplained, @stale);

    for my $p (@$progs) {
        my $r = $res->{ $p->{key} };
        my $b = $rows->{ $p->{key} };
        if ($r->{verdict} eq 'same') { push @fixed, $p->{key} if $b; next }
        if (!$b) { push @new, sprintf("%s  %s%s  %s", $p->{key}, $r->{verdict},
                                      $r->{line} eq '-' ? '' : " line $r->{line}", $r->{complaint}); next }
        if ($b->{verdict} ne $r->{verdict}) {
            push @moved, "$p->{key}  $b->{verdict} -> $r->{verdict}";
        }
        elsif ($b->{line} ne $r->{line}) {
            push @moved, "$p->{key}  line $b->{line} -> $r->{line}";
        }
    }
    for my $k (sort keys %$rows) {
        # STALE is a fact of the CORPUS, not of this run's selection: ask the
        # disk, so a subset run catches a stale row too (s495 review).
        # (the dist layout: a program is a test file WITH its expectation)
        push @stale, $k if !$have{$k} && !-f ($DIST ? "$CORPUS/$k.expect" : "$CORPUS/$k.pl");
        push @unexplained, $k if $rows->{$k}{cause} !~ /\S/;
    }

    my $exit = 0;
    if (@new) {
        print "\nNEW (", scalar @new, ") -- a regression, or a program added without its baseline row:\n";
        print "  $_\n" for @new;
        $exit = 1;
    }
    if (@fixed) {
        print "\nFIXED (", scalar @fixed, ") -- edit these rows OUT of $BASELINE, citing what fixed them:\n";
        print "  $_\n" for sort @fixed;
    }
    if (@moved) {
        print "\nMOVED (", scalar @moved, ") -- the first difference changed; re-attribute the row:\n";
        print "  $_\n" for sort @moved;
    }
    if (@unexplained) {
        print "\nUNEXPLAINED (", scalar @unexplained, ") -- a baseline row with no cause:\n";
        print "  $_\n" for @unexplained;
        $exit = 1;
    }
    if (@stale) {
        print "\nSTALE (", scalar @stale, ") -- a baseline row naming a program that does not exist:\n";
        print "  $_\n" for @stale;
        $exit = 1;
    }
    print "\nbuckets: NEW ", scalar @new, ", FIXED ", scalar @fixed, ", MOVED ", scalar @moved,
          ", UNEXPLAINED ", scalar @unexplained, ", STALE ", scalar @stale, "\n";
    return $exit;
}

# area/name <TAB> verdict <TAB> first-diff-line [<TAB> class] <TAB> cause
#
# The CLASS column is a named corpus's (s543o): baselines/rosetta-causes.tsv
# carries the first-complaint class of tools/rosetta-corpus classify there.
# The battery's rows have four fields, and a cause never holds a TAB, so a
# FIVE-field row is one with a class.  The runner carries the class and does
# not judge it; the buckets read the verdict, the line and the cause only.
sub read_baseline {
    my ($file) = @_;
    return ({}, undef) if !defined $file || $file eq 'none';
    open my $fh, '<:raw', $file or return ({}, "everyday-smoke: cannot read baseline $file: $!\n");
    my %rows;
    my $n = 0;
    while (defined(my $l = <$fh>)) {
        $n++;
        next if $l =~ /^\s*#/ || $l !~ /\S/;
        chomp $l;
        my @f = split /\t/, $l, 5;
        return ({}, "everyday-smoke: $file line $n: expected 4 tab-separated fields (5 with a class column)\n") if @f < 3;
        my ($class, $cause) = @f == 5 ? @f[3, 4] : (undef, $f[3]);
        $rows{ $f[0] } = { verdict => $f[1], line => $f[2], cause => defined $cause ? $cause : '', class => $class };
    }
    close $fh;
    return (\%rows, undef);
}

# =========================================================================
# provenance: which tree, which emission
# =========================================================================

# The sha of the tree being measured and whether it is dirty.  scratch/ is an
# agent's notebook, never an input to a run, so an untracked scratch/ does not
# make a tree dirty; neither does the task store or the memory notes
# (dot-claude-in-home-dir/: records that agents write at any moment, never an
# input to a run -- #6587, s553: with five agents filing tasks a recorded run
# lost its history row twice in one merge); anything else does.  Outside a
# checkout the answer is ('unknown', 0) — an installed tree has no git, and
# that is not a defect.
sub git_state {
    my $out = qx{git -C "$ROOT" rev-parse --short HEAD 2>/dev/null};
    return ('unknown', 0) if $? != 0 || $out !~ /(\S+)/;
    my $sha = $1;
    my @dirty = grep { /\S/ && !m{^\?\? scratch/} && !m{^.. "?dot-claude-in-home-dir/} } split /\n/, qx{git -C "$ROOT" status --porcelain 2>/dev/null};
    return ($sha, scalar @dirty);
}

sub generation {
    my $t = slurp("$ROOT/cl/pcl-runtime.lisp");
    return 'unknown' if !defined $t;
    return $t =~ /\*pcl-cache-generation\*\s+"([^"]+)"/ ? $1 : 'unknown';
}

# One row per whole-corpus measurement: the trend the project steers by.  A
# SUBSET, a non-default corpus without a history of its own, or a dirty tree
# is refused, because a row that does not identify what was measured is worse
# than no row.  A NAMED corpus records into the file its --history names, in
# the battery's columns (s543o).
sub record_history {
    # (EXTRA: more words for the by-area column -- the dist layout's ` drifted=K/E`:
    #  K files and E distributions the run's drift pass took out of F and N)
    my ($n, $m, $same, $tot, $is_subset, $sha, $dirty, $extra) = @_;
    my $why = $is_subset        ? "it measured a SUBSET ($n of $m), not the whole corpus"
            : !$DEFAULT_CORPUS && !defined $opt{history}
                                ? "it measured $CORPUS, not the default corpus"
                                  . " (a named corpus records into its own history: pass --history FILE;"
                                  . " tools/rosetta-corpus run does)"
            : $dirty            ? "the tree is dirty ($dirty change(s) besides scratch/); the sha would not identify what was measured"
            : $sha eq 'unknown' ? undef
            :                     undef;
    if (defined $why) { print "\n--record REFUSED: $why\n"; return }
    my @t = gmtime(time);
    my $stamp = sprintf("%04d-%02d-%02dT%02d:%02d:%02dZ", $t[5] + 1900, $t[4] + 1, @t[3, 2, 1, 0]);
    my $by = join(' ', map { "$_=" . ($same->{$_} // 0) . "/" . $tot->{$_} } sort keys %$tot) . ($extra // '');
    my $new = !-e $HISTORY;
    make_path(dirname($HISTORY));
    open my $fh, '>>:raw', $HISTORY or die "everyday-smoke: $HISTORY: $!\n";
    print $fh "# tools/everyday-smoke.pl --record: one row per whole-corpus run.\n",
              "# M grows as programs are added, so N alone is not the trend -- read N/M.\n",
              "# date\tsha\tgen\tsame\ttotal\tby-area\n" if $new;
    print $fh join("\t", $stamp, $sha, generation(), $n, $m, $by), "\n";
    close $fh;
    print "\n--record: appended to $HISTORY\n";
    return;
}

# =========================================================================
# perl: expectations
# =========================================================================

# Modules a program declares with `# needs:` that THIS perl does not have.
sub missing_needs {
    my ($p) = @_;
    my @missing;
    for my $m (@{ $p->{needs} }) {
        next if $m !~ /^[A-Za-z_][A-Za-z0-9_:]*$/;   # a header typo is not a module
        # Through spawn, so a --confine run asks inside the confinement too.
        my $tmp = tempdir(CLEANUP => 1);
        my ($rc) = run_serial([ $^X, '-e', "require $m; 1" ], { stdin => '/dev/null' }, "$tmp/work",
                              '/dev/null', '/dev/null', 60);
        push @missing, $m if $rc != 0;
    }
    return @missing;
}

# A throwaway directory for perl's copies ON THE RUN'S FILESYSTEM: under
# --outdir, where the PCL run makes its own (spawn's WORK).  A directory's
# entries come back in creation order on a tmpfs and in hash order on ext4, so
# perl on one and PCL on the other differ by the harness alone for any test
# that prints in readdir order (Test::Pod's all_pod_files: #6150).
sub run_fs_tempdir {
    my $base = "$OUTDIR/perl-scratch";
    make_path($base);
    return tempdir(CLEANUP => 1, DIR => $base);
}

# Run PROGRAM under perl in a throwaway world; returns (stdout, status).
# A distribution's test file (the dist layout, s547a) runs from a copy of its
# distribution: runs a and b IN PLACE -- one path, the copy made fresh for each
# run -- and the third (PATH given) from a copy at ANOTHER path.
sub perl_run {
    my ($p, $tmp, $tag, $path) = @_;
    my $work = $p->{root} ? (defined $path ? "$tmp/alt/x/" : "$tmp/dist/") . (split m{/}, $p->{group})[-1]
             : "$tmp/work-" . (defined $AS && !defined $path ? 'place' : $tag);   # (--as: runs a and b in ONE place)
    my $out  = "$tmp/$tag.out";
    my $err  = "$tmp/$tag.err";
    my ($rc, $to) = run_serial([ program_argv([$^X], $p, $work, $path) ], $p, $work, $out, $err,
                               $p->{timeout} || $opt{timeout});
    return (slurp_out($out), $rc, $to, $err);
}

# THE ADMISSION TEST.  Three runs: twice in place, once as a copy under a
# different absolute path with a different cwd.  Returns (stdout, status) or
# (undef, reason).
sub admit {
    my ($p) = @_;
    my $tmp = tempdir(CLEANUP => 1);
    my ($o1, $rc1, $to1, $err1) = perl_run($p, $tmp, 'a');
    if (defined $opt{'refused-stderr'} && !$to1 && $rc1 != 0) {
        my $keep = "$opt{'refused-stderr'}/$p->{key}.err";
        make_path(dirname($keep));
        copy($err1, $keep) or die "everyday-smoke: cannot keep $keep: $!\n";
    }
    return (undef, undef, "perl timed out") if $to1;
    return (undef, undef, "huge output: perl printed more than $MAX_READ bytes") if huge($o1);
    if ($rc1 != 0 && !defined $p->{expect_rc}) {
        return (undef, undef, "perl exited $rc1 — a program perl rejects is an invalid probe "
                            . "(declare a deliberate exit with `# expect-rc: $rc1`)");
    }
    if (defined $p->{expect_rc} && $rc1 != $p->{expect_rc}) {
        return (undef, undef, "perl exited $rc1 but the program declares `# expect-rc: $p->{expect_rc}`");
    }
    my ($o2, $rc2, $to2) = perl_run($p, $tmp, 'b');
    # (s547a: a later run that hits the clock is a TIMEOUT, not a difference)
    return (undef, undef, "perl timed out in run 2") if $to2;
    return (undef, undef, "huge output: run 2 printed more than $MAX_READ bytes") if huge($o2);
    return (undef, undef, "run 2 differs from run 1 at stdout line " . first_diff_line($o1, $o2)
                        . " (the answer depends on the RUN: the clock, \$\$, rand, or hash order)")
        if $o2 ne $o1;
    return (undef, undef, "run 2 exited $rc2, run 1 exited $rc1") if $rc2 != $rc1;

    # run 3: a copy at another absolute path, run from another cwd (a
    # distribution's test file: a copy of the WHOLE distribution, perl_run's),
    # ON THE RUN'S FILESYSTEM (#6150): runs 1 and 2 copy into the system temp
    # directory (a tmpfs here), the PCL run copies under --outdir, and a
    # directory reads back in a different order on each -- so a file whose
    # output follows readdir order is refused as nondeterministic here rather
    # than differing by the harness alone.
    my $tmp3 = run_fs_tempdir();
    my $alt = "$tmp3/alt";
    make_path($alt);
    if (!$p->{root} && !defined $AS) { copy($p->{path}, "$alt/$p->{name}.pl") or return (undef, undef, "cannot copy the program: $!") }
    my ($o3, $rc3, $to3) = perl_run($p, $tmp3, 'c', $p->{root} ? 'alt' : "$alt/$p->{name}.pl");
    return (undef, undef, "perl timed out in the COPY's run") if $to3;
    return (undef, undef, "huge output: the COPY printed more than $MAX_READ bytes") if huge($o3);
    return (undef, undef, "the COPY at another path differs from run 1 at stdout line "
                        . first_diff_line($o1, $o3)
                        . " (the answer depends on WHERE the program is: \$0, __FILE__, or a cwd-relative file)")
        if $o3 ne $o1;
    return (undef, undef, "the COPY exited $rc3, run 1 exited $rc1") if $rc3 != $rc1;
    return ($o1, $rc1, undef);
}

sub bless_expect {
    my ($progs) = @_;
    my $bad = 0;
    for my $p (@$progs) {
        my @missing = missing_needs($p);
        if (@missing) { printf("NEEDS   %-38s this perl lacks %s\n", $p->{key}, join(' ', @missing)); $bad = 1; next }
        my ($out, $rc, $why) = admit($p);
        if (!defined $out) { printf("REFUSED %-38s %s\n", $p->{key}, $why); $bad = 1; next }
        spew("$p->{base}.expect", $out);
        if ($rc) { spew("$p->{base}.rc", "$rc\n") } else { unlink "$p->{base}.rc" }
        printf("blessed %-38s %d bytes%s\n", $p->{key}, length $out, $rc ? ", rc $rc" : '');
    }
    print "\nperl: $^X ($^V)\n";
    return $bad;
}

# Re-derive every expectation and say where the checked-in one no longer
# matches.  DRIFT is never fixed by rewriting the expectation on the spot: it
# means the program or the perl changed, and which one it was matters.
sub verify_with_perl {
    my ($progs) = @_;
    my (@drift, @needs, @noexpect);
    for my $p (@$progs) {
        if (!-f "$p->{base}.expect") { push @noexpect, $p->{key}; next }
        my @missing = missing_needs($p);
        if (@missing) { push @needs, "$p->{key}  (this perl lacks " . join(' ', @missing) . ")"; next }
        # On the run's filesystem, beside the PCL run's copies (#6150).
        my $tmp = run_fs_tempdir();
        my ($out, $rc, $to) = perl_run($p, $tmp, 'v');
        my $want = slurp("$p->{base}.expect");
        if ($to)             { push @drift, "$p->{key}  perl timed out" }
        elsif ($out ne $want) { push @drift, "$p->{key}  stdout differs at line " . first_diff_line($want, $out) }
        elsif ($rc != expected_rc($p)) { push @drift, "$p->{key}  exit status $rc, expected " . expected_rc($p) }
    }
    print "DRIFT (", scalar @drift, ") -- the checked-in expectation is not what this perl prints:\n";
    print "  $_\n" for @drift;
    print "NEEDS (", scalar @needs, ") -- not verified, this perl lacks the module:\n";
    print "  $_\n" for @needs;
    if (@noexpect) { print "NO EXPECTATION (", scalar @noexpect, "):\n"; print "  $_\n" for @noexpect }
    printf("\nverified %d programs with %s (%s)\n", scalar(@$progs) - @needs - @noexpect, $^X, sprintf("%vd", $^V));
    return (@drift || @noexpect) ? 1 : 0;
}

# =========================================================================

sub _rstrip_slash { my ($p) = @_; $p =~ s{/+$}{}; return $p }

sub usage {
    my ($code) = @_;
    my $fh = $code ? *STDERR : *STDOUT;
    open my $me, '<', $0 or exit $code;
    my $started = 0;
    while (defined(my $l = <$me>)) {
        last if $l =~ /^use strict/;
        next if $l =~ /^#!/;
        $l =~ s/^# ?//;
        next if $l =~ /^(?:Copyright \(c\)|This is free software|same terms as the Perl|SPDX-License-Identifier)/;
        next if !$started && $l !~ /\S/;
        $started = 1;
        print $fh $l;
    }
    close $me;
    exit $code;
}
