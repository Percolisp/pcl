#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# rosetta-corpus.t -- unit and end-to-end tests for tools/rosetta-corpus (the
# Rosetta recipe: build / verify / manifest / run / classify) and for what
# tools/everyday-smoke.pl learned for it in s543o (a NAMED corpus: --label,
# --history, a baseline with a class column).  Task #2104.
#
# NOT part of the Pl/t gate (it measures a measurement tool, like
# tools/t/everyday-smoke.t).  Run it directly:  prove tools/t/rosetta-corpus.t
#
# NO NETWORK, NO SBCL, NO ROSETTA TEXT.  Rosetta Code's text is GFDL 1.2 and
# never enters this repository, so the corpus here is SYNTHETIC: a dozen tiny
# programs written for this file, committed into a throwaway local git
# repository laid out like RosettaCodeData (Task/<task>/Perl/<file>.pl), which
# `build --repo file://... --commit SHA` fetches exactly as it fetches the
# real one.  The command under test is a fake `pcl` written below: it runs
# the program under perl and changes line 2 of the output of a program whose
# name holds `-Diff-`, so every bucket is reachable in seconds.
use strict;
use warnings;
use Test::More;
use FindBin qw($RealBin);
use File::Temp qw(tempdir);
use File::Path qw(make_path remove_tree);
use lib "$RealBin/../lib";
use PCLRosetta qw(static_refusal static_words input_kind_refusal name_kind_refusal @INPUT_WORDS @INPUT_VECTORS task_of program_id class_of @CLASSES
                  corpus corpora pwc_candidate pwc_program_id order_key in_half plan_chunk
                  cpan_dist_name cpan_author cpanr_frame board_dist_names cpanr_unpack cpanr_kind cpanr_dist_reason
                  tree_digest read_manifest);
use Digest::SHA ();
use JSON::PP ();
use PCLPaths ();
use PCLConfine ();
use Cwd ();
use PCLEveryday ();
use PCLDistPrereq ();

my $TOOL  = "$RealBin/../rosetta-corpus";
my $SMOKE = "$RealBin/../everyday-smoke.pl";
plan skip_all => 'git is not installed' if system('git --version >/dev/null 2>&1') != 0;

my $TMP = tempdir(CLEANUP => 1);
$ENV{RCTEST} = "$TMP/counter";   # the run counter of 0010-Mu-Counts-Its-Runs
make_path($ENV{RCTEST});
my $N   = 0;

sub write_file {
    my ($path, $text) = @_;
    (my $d = $path) =~ s{/[^/]*$}{};
    make_path($d);
    open my $fh, '>:raw', $path or die "$path: $!";
    print $fh $text;
    close $fh;
}
sub slurp { my ($p) = @_; open my $h, '<:raw', $p or return ''; local $/; my $t = <$h>; return defined $t ? $t : '' }
sub sh_quote { my ($s) = @_; $s =~ s/'/'\\''/g; return "'$s'" }
sub run_cmd {
    my (@cmd) = @_;
    my $out = qx{@{[ join ' ', map { sh_quote($_) } @cmd ]} 2>&1};
    return ($out, $? >> 8);
}
# The same, from another working directory (the relative-path rows).
sub run_cmd_in {
    my ($dir, @cmd) = @_;
    my $out = qx{cd @{[ sh_quote($dir) ]} && @{[ join ' ', map { sh_quote($_) } @cmd ]} 2>&1};
    return ($out, $? >> 8);
}
sub tool  { return run_cmd($^X, $TOOL, @_) }
sub smoke { return run_cmd($^X, $SMOKE, @_) }
sub git_in {
    my ($dir, @args) = @_;
    local $ENV{GIT_DIR} = "$dir/.git";
    local $ENV{GIT_WORK_TREE} = $dir;
    my $out = qx{@{[ join ' ', map { sh_quote($_) } 'git', '-c', 'user.name=t', '-c', 'user.email=t@t', @args ]} 2>&1};
    die "git @args in $dir: $out" if $? != 0;
    return $out;
}

# ------------------------------------------------------------- the rules
is(static_refusal(qq{print "ok\\n";\n}), undef,            'static: a pure program is a candidate');
is(static_refusal(qq{open my \$f, '<', 'x';\n}), 'open',   'static: a program that opens a file is refused, naming the word');
is(static_refusal(qq{print time, "\\n";\n}), 'time',       'static: the clock is refused');
is(static_refusal(qq{print rand;\n}), 'rand',              'static: chance is refused');
is(static_refusal(qq{print \$ENV{HOME};\n}), undef,        'static: the s493 filter names %ENV, not $ENV{...} (kept verbatim)');
is(static_refusal(qq{use File::Spec;\n}), 'File::',        'static: a File:: module is refused');
is(task_of('Task/100-doors/Perl/100-doors.pl'), '100-doors', 'task_of: Task/<task>/Perl/<file>.pl');
is(task_of('Task/100-doors/Python/x.pl'), undef,           'task_of: another language is not a candidate');
is(program_id(7, "Kappa's (very) long name that goes past forty bytes!"), '0007-Kappa-s-very-long-name-that-goes-past-fo',
   'program_id: NNNN, non-alphanumeric runs made one -, cut to 40 bytes');

is(class_of('same', 0, 0, ''), undef,                            'class: same has no class');
is(class_of('TIMEOUT', -1, 0, ''), 'TIMEOUT',                   'class: TIMEOUT is the runner\'s verdict');
is(class_of('DIFF', 0, 0, "PCL: statement dropped at f line 3\n"), 'DROPPED', 'class: a dropped statement');
is(class_of('DIFF', 0, 0, "PCL: (?{...}) is not supported\n"), 'NOT-SUPPORTED', 'class: an announced not-supported');
is(class_of('DIFF', 2, 0, "Can't locate Foo.pm in \@INC\n"), 'MODULE-MISSING', 'class: a missing module (before LOUD)');
is(class_of('DIFF', 1, 0, "Heap exhausted, game over.\n"), 'EXHAUSTED', 'class: heap / stack exhausted');
is(class_of('DIFF', 255, 0, "Died at x line 1.\n"), 'LOUD',     'class: LOUD -- dies where perl does not');
is(class_of('DIFF', 0, 0, "PCL: a notice\n"), 'NOTICE',         'class: other output, a notice on stderr');
is(class_of('DIFF', 0, 0, ''), 'SILENT',                         'class: SILENT -- status as perl\'s, nothing on stderr');
is(scalar @CLASSES, 8, 'the classes are the plan\'s eight');

# ---------------------------------- the second KIND: input words (s545d)
# A candidate of pwcin: the filter refuses it AND every word of the list it
# matches is an input word.  Mixed words: out, counted by the other word.
# Unrefused: out (the first sample's kind).
is_deeply([@INPUT_WORDS], ['ARGV', 'STDIN', '<>', 'readline', 'getc'], 'kind: the input words of the filter\'s list');
my %KIND = (
    q{my @n = @ARGV ? @ARGV : (1, 2); print "@n\n";}  => [undef,       'ARGV ARGV'],
    q{print $ARGV, "\n";}                               => [undef,       'ARGV'],
    q{while (my $l = <STDIN>) { print $l }}             => [undef,       'STDIN'],
    q{print for <>;}                                    => [undef,       '<>'],
    q{print for <<>>;}                                  => [undef,       '<>'],
    q{my $c = getc; print defined $c ? 1 : 0;}          => [undef,       'getc'],
    q{print readline(STDIN);}                           => [undef,       'readline STDIN'],
    q{@ARGV or die "usage: $0 N\n";}                    => ['$0',        'ARGV $0'],
    q{open my $f, '<', $ARGV[0];}                       => ['open',      'open ARGV'],
    q{print scalar(@ARGV), time;}                       => ['time',      'ARGV time'],
    q{my $n = shift // 3; print "$n\n";}                => ['unrefused', ''],
    q{print ARGVOUT "x"; print STDERR "y";}             => ['unrefused', ''],
);
for my $t (sort keys %KIND) {
    my ($want, $words) = @{ $KIND{$t} };
    is(input_kind_refusal($t), $want, 'kind: ' . ($want // 'IN') . " -- $t");
    is(join(' ', static_words($t)), $words, "kind: every word the filter matches, in order -- $t");
    is(scalar(static_words($t)) ? 1 : 0, defined static_refusal($t) ? 1 : 0, "kind: static_words is empty exactly when static_refusal is undef -- $t");
}

{
    local $ENV{PCL_ROSETTA_DIR} = "$TMP/elsewhere/";
    is(PCLPaths::rosetta_dir(), "$TMP/elsewhere", 'rosetta_dir: $PCL_ROSETTA_DIR wins (trailing / trimmed)');
    local $ENV{PCL_ROSETTA_DIR} = '';
    local $ENV{PCL_CACHE_DIR} = "$TMP/cache";
    is(PCLPaths::rosetta_dir(), "$TMP/cache/rosetta", 'rosetta_dir: else beside the module cache');
}

# ------------------------------------------- a synthetic RosettaCodeData
my $SRC = "$TMP/RosettaCodeData";
my %TREE = (
    'Task/Alpha-Same/Perl/alpha.pl'        => qq{print "alpha \$_\\n" for 1 .. 3;\n},
    'Task/Alpha-Same/Perl/alpha.pm'        => qq{print "not a .pl\\n";\n},
    'Task/Alpha-Same/Python/alpha.pl'      => qq{print "not under Perl/\\n";\n},
    'Task/Beta-Diff-Known/Perl/beta.pl'    => qq{print "beta \$_\\n" for 1 .. 3;\n},
    'Task/Cee-Uses-Clock/Perl/cee.pl'      => qq{print time, "\\n";\n},
    'Task/Delta-Fixed-Now/Perl/delta.pl'   => qq{print "delta\\n";\n},
    'Task/Epsilon-Hash-Order/Perl/eps.pl'  => qq{my \%h = map { \$_ => 1 } 'a' .. 'z'; print join(',', keys \%h), "\\n";\n},
    'Task/Eta-Prints-Nothing/Perl/eta.pl'  => qq{my \$quiet = 42;\n},
    'Task/Gamma-Diff-New/Perl/gamma.pl'    => qq{print "gamma \$_\\n" for 1 .. 3;\n},
    'Task/Iota-Huge/Perl/iota.pl'          => qq{print "x" x 200_001;\n},
    "Task/Kappa's (very) long name that goes past forty bytes!/Perl/kappa.pl" => qq{print "kappa\\n";\n},
    'Task/Lambda-Where-Am-I/Perl/lambda.pl' => qq{print __FILE__, "\\n";\n},
    # Counts its own runs in $RCTEST: the three admission runs print "early", the drift pass's
    # fourth run "late" -- a stand-in, deterministic, for an answer that holds the clock.
    'Task/Mu-Counts-Its-Runs/Perl/mu.pl'   => qq{my \$n = 0; \$n++ while -e "\$ENV{RCTEST}/run\$n"; link(__FILE__, "\$ENV{RCTEST}/run\$n") or die; print \$n >= 3 ? "late\\n" : "early\\n";\n},
    'Task/Theta-Dies/Perl/theta.pl'        => qq{die "theta\\n";\n},
);
write_file("$SRC/$_", $TREE{$_}) for keys %TREE;
git_in($SRC, 'init', '-q', $SRC);
git_in($SRC, 'add', '-A');
git_in($SRC, 'commit', '-q', '-m', 'synthetic');
git_in($SRC, 'config', 'uploadpack.allowAnySHA1InWant', 'true');
git_in($SRC, 'config', 'uploadpack.allowFilter', 'true');
(my $SHA = git_in($SRC, 'rev-parse', 'HEAD')) =~ s/\s+//g;

my @ADMITTED = qw(0001-Alpha-Same 0002-Beta-Diff-Known 0003-Delta-Fixed-Now 0006-Gamma-Diff-New
                  0008-Kappa-s-very-long-name-that-goes-past-fo);
my %REFUSED = ('0004-Epsilon-Hash-Order'  => qr/^run 2 differs from run 1/,
               '0005-Eta-Prints-Nothing'  => qr/^no output/,
               '0007-Iota-Huge'           => qr/^huge output: 200001 bytes/,
               '0009-Lambda-Where-Am-I'   => qr/^the COPY at another path differs/,
               '0010-Mu-Counts-Its-Runs'   => qr/^drift: a re-run minutes after the admission: stdout differs at line 1/,
               '0011-Theta-Dies'          => qr/^perl exited 255/);

# A temporary PCL ROOT (PCLPaths::root asks only for cl/pcl-runtime.lisp): its
# baselines/ hold the test's manifest, table and history, and its tools/ is
# this tree's, so `run` execs the real runner.  Every call below uses it.
my $ROOT = "$TMP/root";
make_path("$ROOT/cl", "$ROOT/baselines");
write_file("$ROOT/cl/pcl-runtime.lisp", qq{(defparameter *pcl-cache-generation* "v2-TEST"\n  "a stub")\n});
symlink("$RealBin/..", "$ROOT/tools") or die "symlink: $!";
$ENV{PCL_ROOT} = $ROOT;

# ------------------------------------------------------------- build
my $D = "$TMP/corpus-dir";
my ($bo, $brc) = tool('build', '--dir', $D, '--repo', "file://$SRC", '--commit', $SHA);
is($brc, 0, 'build: exit 0') or diag($bo);
like($bo, qr/^fetch: \S+ at $SHA \(shallow fetch of the commit\)/m, 'build: a shallow fetch of the pinned commit');
like($bo, qr/^select: 12 Perl solutions, 1 filtered statically, 11 candidates$/m,
     'build: every .pl under a Perl/ directory, the word filter, the rest numbered');
like($bo, qr/^admit: 11 candidates no manifest for this commit: the corpus is DEFINED here, at --timeout 8$/m,
     'build: with no manifest for the commit every candidate faces the 8 s rule');
my @names = sort map { m{/([^/]+)\.pl$} ? $1 : () } glob("$D/corpus/rosetta/*.pl");
is_deeply(\@names, \@ADMITTED, 'build: the admitted programs, numbered among the candidates in sorted path order');
is(slurp("$D/corpus/rosetta/0001-Alpha-Same.pl"), $TREE{'Task/Alpha-Same/Perl/alpha.pl'}, 'build: a program is copied byte for byte');
is(slurp("$D/corpus/rosetta/0001-Alpha-Same.expect"), "alpha 1\nalpha 2\nalpha 3\n", 'build: its .expect is perl\'s STDOUT');
my %why = map { /^([^#\t][^\t]*)\t(.*)$/ ? ($1 => $2) : () } split /\n/, slurp("$D/refused/REASONS.tsv");
is_deeply([sort keys %why], [sort keys %REFUSED], 'build: the refused programs are listed in refused/REASONS.tsv');
for my $k (sort keys %REFUSED) {
    like($why{$k} // '', $REFUSED{$k}, "build: $k refused for its reason");
    ok(-f "$D/refused/$k.pl" && !-e "$D/corpus/rosetta/$k.pl", "build: $k moved to refused/");
}
like(slurp("$D/BUILD-INFO"), qr/^commit\t$SHA$/m, 'build: BUILD-INFO names the commit');
like($bo, qr/^build: 12 Perl solutions: filtered-static=1, admitted=5, refused=6 \(/m, 'build: the summary line');

($bo, $brc) = tool('build', '--dir', $D, '--repo', "file://$SRC", '--commit', $SHA);
is($brc, 2, 'build: refuses to write over an existing corpus');
like($bo, qr/exists -- build writes a FRESH corpus/, 'build: and says why');

# ------------------------------------------------------ manifest / verify
my $MAN = "$ROOT/baselines/rosetta-corpus.tsv";
my ($mo, $mrc) = tool('manifest', '--dir', $D);
is($mrc, 0, 'manifest: exit 0');
write_file($MAN, $mo);
like($mo, qr/^# commit: $SHA$/m, 'manifest: the header names the commit');
like($mo, qr/^rosetta\/0001-Alpha-Same\t[0-9a-f]{64}\t[0-9a-f]{64}\t0$/m, 'manifest: name, two sha256 digests, the exit status');
unlike($mo, qr/alpha [123]/, 'manifest: names and digests only -- no program text, no output');

my ($vo, $vrc) = tool('verify', '--dir', $D, '--manifest', $MAN);
is($vrc, 0, 'verify: a fresh build matches its manifest') or diag($vo);

# A corpus made without the tool has no BUILD-INFO: --commit and --perl name the header facts.
rename("$D/BUILD-INFO", "$TMP/BUILD-INFO.aside") or die;
my ($m2, $m2rc) = tool('manifest', '--dir', $D);
is($m2rc, 2, 'manifest: no BUILD-INFO and no --commit / --perl is refused');
($m2, $m2rc) = tool('manifest', '--dir', $D, '--commit', $SHA, '--perl', 'v5.40.3');
is($m2, $mo =~ s/^# perl: \S+$/# perl: v5.40.3/mr =~ s{^# source: .*$}{# source: $PCLRosetta::UPSTREAM}mr, 'manifest: --commit / --perl stand in for BUILD-INFO');
rename("$TMP/BUILD-INFO.aside", "$D/BUILD-INFO") or die;

my $victim = "$D/corpus/rosetta/0003-Delta-Fixed-Now.pl";
my $orig = slurp($victim);
write_file($victim, $orig =~ s/delta/Delta/r);
($vo, $vrc) = tool('verify', '--dir', $D, '--manifest', $MAN);
is($vrc, 1, 'verify: a changed byte fails');
like($vo, qr/^CHANGED rosetta\/0003-Delta-Fixed-Now\.pl /m, 'verify: and names the file');
write_file($victim, $orig);

rename($victim, "$TMP/aside.pl") or die;
($vo, $vrc) = tool('verify', '--dir', $D, '--manifest', $MAN);
is($vrc, 1, 'verify: a missing program fails');
like($vo, qr/^MISSING rosetta\/0003-Delta-Fixed-Now\.pl$/m, 'verify: and names it');
rename("$TMP/aside.pl", $victim) or die;

write_file("$D/corpus/rosetta/0001-Alpha-Same.stdin", "x\n");
($vo, $vrc) = tool('verify', '--dir', $D, '--manifest', $MAN);
is($vrc, 1, 'verify: an extra file the runner would read fails');
unlink "$D/corpus/rosetta/0001-Alpha-Same.stdin";

# Rebuilding reuses the clone and reproduces the corpus byte for byte.
my $D2 = "$TMP/corpus-dir-2";
make_path("$D2/work");
rename("$D/work/RosettaCodeData", "$D2/work/RosettaCodeData") or die;
($bo, $brc) = tool('build', '--dir', $D2, '--repo', "file://$SRC", '--commit', $SHA);
like($bo, qr/\(reused\)/, 'build: a clone at the pinned commit is reused');
like($bo, qr/^admit: 5 candidates named by the manifest, at --timeout 60$/m,
     'build: the clock is decided once -- the manifest\'s programs are re-admitted at the runner\'s 60 s');
like($bo, qr/^admit: 6 candidates not in the manifest, at --timeout 8$/m,
     'build: the other candidates still face the 8 s rule');
like(slurp("$D2/refused/REASONS.tsv"), qr/^0010-Mu-Counts-Its-Runs\tadmitted here, but the manifest does not name it/m,
     'build: a program admitted here that the manifest does not name stays out, with that reason');
($vo, $vrc) = tool('verify', '--dir', $D2, '--manifest', $MAN);
is($vrc, 0, 'build: a second build verifies against the first one\'s manifest');

# ----------------------------------------------------------------- run
my $FAKE = "$TMP/fake-pcl";
write_file($FAKE, <<'FAKE');
#!/usr/bin/env perl
# a stand-in for pcl: perl's answer, with line 2 changed for a program named *-Diff-*
my ($prog, @args) = @ARGV;
open my $ph, '-|', $^X, $prog, @args or die "fake-pcl: $!\n";
my @lines = <$ph>;
close $ph;
my $status = $? >> 8;
$lines[1] = "NOT WHAT PERL SAID\n" if $prog =~ /-Diff-/ && @lines >= 2;
print @lines;
exit $status;
FAKE
chmod 0755, $FAKE;

my $TAB = "$ROOT/baselines/rosetta-causes.tsv";
my $HIS = "$ROOT/baselines/rosetta-history.tsv";
my $HEAD = "# area/name\tverdict\tfirst-diff-line\tclass\tcause\n";
my %ROW = (beta  => "rosetta/0002-Beta-Diff-Known\tDIFF\t2\tSILENT\tUNREDUCED #2104",
           gamma => "rosetta/0006-Gamma-Diff-New\tDIFF\t2\tSILENT\tUNREDUCED #2104",
           delta => "rosetta/0003-Delta-Fixed-Now\tDIFF\t1\tSILENT\t#1234 since fixed",
           gone  => "rosetta/0099-No-Such-Program\tDIFF\t1\tLOUD\t#1234");
sub run_with {
    my ($rows, @extra) = @_;
    write_file($TAB, $HEAD . join('', map { "$_\n" } @$rows));
    return tool('run', '--dir', $D, '--pcl', $FAKE, '--timeout', 10, '--outdir', "$TMP/out" . ++$N, @extra);
}

# The heap of a sample program (s555af, #5518): 3 GB, unless the caller names one.
my $HEAPSHOW = "$TMP/heap-pcl";
write_file($HEAPSHOW, "#!/usr/bin/env perl\nprint 'heap ', \$ENV{PCL_DYNAMIC_SPACE_MB} // 'unset', \"\\n\";\n");
chmod 0755, $HEAPSHOW;
for my $case ([undef, 3072], ['', 3072], [640, 640]) {
    my ($given, $want) = @$case;
    local %ENV = %ENV;
    delete $ENV{PCL_DYNAMIC_SPACE_MB};
    $ENV{PCL_DYNAMIC_SPACE_MB} = $given if defined $given;
    my $od = "$TMP/heap-" . ++$N;
    tool('run', '--dir', $D, '--pcl', $HEAPSHOW, '--timeout', 10, '--outdir', $od, 'rosetta/0001-Alpha-Same');
    is(slurp("$od/rosetta/0001-Alpha-Same.out"), "heap $want\n",
       'run: a program gets a ' . $want . ' MB heap when the caller names ' . (defined $given ? "'$given'" : 'none'));
}

my ($ro, $rrc) = run_with([@ROW{qw(beta gamma)}]);
like($ro, qr/^ROSETTA: 3 of 5 identical to perl \(60\.0 %\) -- \S+ gen v2-TEST$/m, 'run: the ROSETTA line');
is((split /\n/, $ro)[-1] =~ /^ROSETTA: / ? 1 : 0, 1, 'run: the ROSETTA line is the LAST line');
like($ro, qr/^verify: \S+ matches /m, 'run: the corpus is verified first');
like($ro, qr/^buckets: NEW 0, FIXED 0, MOVED 0, UNEXPLAINED 0, STALE 0$/m, 'run: the table explains every differing program');
like($ro, qr/^DIFF\s+rosetta\/0002-Beta-Diff-Known\s+line 2\s+UNREDUCED #2104$/m, 'run: a five-column row\'s CAUSE is printed (not its class)');
is($rrc, 0, 'run: exit 0');

($ro, $rrc) = run_with([$ROW{beta}]);
like($ro, qr/^NEW \(1\)/m, 'run: a differing program with no row is NEW');
like($ro, qr/^\s+rosetta\/0006-Gamma-Diff-New\s+DIFF line 2/m, 'run: NEW names it');
is($rrc, 1, 'run: NEW fails');

($ro, $rrc) = run_with([@ROW{qw(beta gamma delta)}]);
like($ro, qr/^FIXED \(1\)/m, 'run: a row whose program is now identical is FIXED');
like($ro, qr/^\s+rosetta\/0003-Delta-Fixed-Now$/m, 'run: FIXED names it');
is($rrc, 0, 'run: FIXED does not fail');

($ro, $rrc) = run_with([$ROW{beta}, $ROW{gamma} =~ s/\tUNREDUCED #2104$/\t/r]);
like($ro, qr/^UNEXPLAINED \(1\)/m, 'run: a five-column row with an empty cause is UNEXPLAINED');
is($rrc, 1, 'run: UNEXPLAINED fails');

($ro, $rrc) = run_with([@ROW{qw(beta gamma gone)}]);
like($ro, qr/^STALE \(1\)/m, 'run: a row naming a program that does not exist is STALE');
is($rrc, 1, 'run: STALE fails');

($ro, $rrc) = run_with([@ROW{qw(beta gamma)}], 'rosetta/0001-Alpha-Same');
like($ro, qr/^ROSETTA \(subset\): 1 of 1 /m, 'run: a partial run says (subset)');

($ro, $rrc) = run_with([@ROW{qw(beta gamma)}], '--corpus', $D);
is($rrc, 2, 'run: --corpus is refused (run measures THE corpus)');

write_file("$D/corpus/rosetta/0003-Delta-Fixed-Now.pl", slurp($victim) . "\n");
($ro, $rrc) = run_with([@ROW{qw(beta gamma)}]);
is($rrc, 2, 'run: a corpus that does not match the manifest is not run');
like($ro, qr/not run/, 'run: and says so');
write_file($victim, $orig);

# A RELATIVE --dir / --outdir: spawn() changes into each program's work directory before it
# opens the output files and execs the program, so the runner makes them absolute (before s543o
# every program of a relative --corpus came out DIFF, and --bless-expect refused them all).
($ro, $rrc) = run_cmd_in($TMP, $^X, $TOOL, 'run', '--dir', 'corpus-dir', '--pcl', $FAKE, '--outdir', 'rel-out');
like($ro, qr/^ROSETTA: 3 of 5 identical to perl /m, 'run: a relative --dir and --outdir measure what an absolute one does');
($ro) = run_cmd_in($TMP, $^X, $SMOKE, '--corpus', 'corpus-dir/corpus', '--pcl', $FAKE, '--outdir', 'rel-out2', '--baseline', 'none');
like($ro, qr/^EVERYDAY \(corpus \S+\): 3 of 5 identical to perl /m, 'the runner: a relative --corpus and --outdir work (it makes them absolute)');
($bo, $brc) = run_cmd_in($TMP, $^X, $TOOL, 'build', '--dir', 'rel-build', '--repo', "file://$SRC", '--commit', $SHA);
is($brc, 0, 'build: a relative --dir builds') or diag($bo);
like($bo, qr/^verify: \S+ matches /m, 'build: and its corpus verifies (the admission ran the programs from the right place)');

# ---------------------------------------------------------- classify
($ro) = run_with([@ROW{qw(beta gamma)}]);
my ($co, $crc) = tool('classify', '--dir', $D, '--outdir', "$TMP/out$N");
is($crc, 0, 'classify: exit 0');
like($co, qr/^rosetta\/0002-Beta-Diff-Known\tDIFF\t2\tSILENT\t$/m, 'classify: key, verdict, line, class, complaint');
like($co, qr/^# classes: SILENT 2, LOUD 0, /m, 'classify: the class counts');
like($co, qr/^# 2 of 5 differ, 3 same; 0 not run/m, 'classify: the totals');
unlike($co, qr/^# CLASS MOVED/m, 'classify: no class moved against the table the run used');
write_file("$TMP/moved.tsv", $HEAD . ($ROW{beta} =~ s/\tSILENT\t/\tLOUD\t/r) . "\n$ROW{gamma}\n");
($co) = tool('classify', '--dir', $D, '--outdir', "$TMP/out$N", '--table', "$TMP/moved.tsv");
like($co, qr/^# CLASS MOVED .*: rosetta\/0002-Beta-Diff-Known LOUD -> SILENT$/m,
     'classify: a program whose class is not its row\'s is named (the runner\'s MOVED cannot see it)');

# ------------------------------------------------------------ --record
write_file("$ROOT/.gitignore", "/.rosetta/\n");
git_in($ROOT, 'init', '-q', $ROOT);
write_file($HIS, "# rosetta-history.tsv (test)\n# date\tsha\tgen\tsame\ttotal\tby-area\n");
write_file($TAB, $HEAD . "$ROW{beta}\n$ROW{gamma}\n");
git_in($ROOT, 'add', '-A');
git_in($ROOT, 'commit', '-q', '-m', 'test root');
($ro, $rrc) = tool('run', '--dir', $D, '--pcl', $FAKE, '--outdir', "$TMP/rec1", '--record');
like($ro, qr/^--record: appended to \Q$HIS\E$/m, '--record: a clean whole-corpus run appends');
my @h = grep { !/^#/ } split /\n/, slurp($HIS);
is(scalar @h, 1, '--record: exactly one row');
like($h[0] // '', qr/^\d{4}-\d\d-\d\dT\d\d:\d\d:\d\dZ\t[0-9a-f]{7,}\tv2-TEST\t3\t5\trosetta=3\/5$/,
     '--record: date, sha, generation, N, M, by-area -- the battery\'s columns');
($ro) = tool('run', '--dir', $D, '--pcl', $FAKE, '--outdir', "$TMP/rec2", '--record');
like($ro, qr/^--record REFUSED: the tree is dirty/m, '--record: a dirty tree is refused (the history row just written is uncommitted)');
git_in($ROOT, 'commit', '-q', '-a', '-m', 'history');
($ro) = tool('run', '--dir', $D, '--pcl', $FAKE, '--outdir', "$TMP/rec3", '--record', 'rosetta/0001-Alpha-Same');
like($ro, qr/^--record REFUSED: it measured a SUBSET/m, '--record: a subset is refused');
is(scalar(grep { !/^#/ } split /\n/, slurp($HIS)), 1, '--record: the refused runs wrote nothing');

($ro) = smoke('--corpus', "$D/corpus", '--pcl', $FAKE, '--outdir', "$TMP/rec4", '--baseline', 'none', '--record');
like($ro, qr/^--record REFUSED: it measured \S+, not the default corpus \(a named corpus records into its own history: pass --history FILE/m,
     '--record: a non-default corpus without --history is refused, and the message says how');

# -------------------------------------------- the default corpus is untouched
write_file("$ROOT/everyday/basic/hello.pl", qq{print "hello\\n";\n});
write_file("$ROOT/everyday/basic/hello.expect", "hello\n");
{
    ($ro) = smoke('--pcl', $FAKE, '--outdir', "$TMP/ev1", '--baseline', 'none');
    like($ro, qr/^EVERYDAY: 1 of 1 identical to perl \(100\.0 %\) -- [0-9a-f]+\+dirty gen v2-TEST$/m,
         'the default corpus\'s line is EVERYDAY, as before');
    ($ro, $rrc) = smoke('--pcl', $FAKE, '--outdir', "$TMP/ev2", '--baseline', 'none', '--label', 'OTHER');
    is($rrc, 2, '--label is refused for the default corpus');
}
($ro, $rrc) = smoke('--corpus', "$D/corpus", '--pcl', $FAKE, '--outdir', "$TMP/ev3", '--baseline', 'none', '--label', 'bad label');
is($rrc, 2, '--label must be a name');
($ro) = smoke('--corpus', "$D/corpus", '--pcl', $FAKE, '--outdir', "$TMP/ev4", '--baseline', 'none', '--label', 'mine');
like($ro, qr/^MINE: 3 of 5 identical to perl /m, '--label prints the name in capitals, with no "(corpus DIR)"');

# #6001 (s545b): Test2::Plugin::SRand prints its seed -- the LOCAL DATE unless T2_RAND_SEED is set -- on
# STDOUT, so the world both sides see holds T2_RAND_SEED fixed: the expectation and the run alike.
write_file("$TMP/seed/corpus/s/seed.pl", qq{print exists \$ENV{T2_RAND_SEED} ? "seed \$ENV{T2_RAND_SEED}\\n" : "no seed\\n";\n});
{
    local $ENV{T2_RAND_SEED};
    delete $ENV{T2_RAND_SEED};
    ($ro) = smoke('--corpus', "$TMP/seed/corpus", '--bless-expect', "$TMP/seed/corpus/s/seed.pl");
    is(slurp("$TMP/seed/corpus/s/seed.expect"), "seed 20261201\n", 'the world: perl\'s expectation is derived under T2_RAND_SEED=20261201 (#6001)');
    ($ro) = smoke('--corpus', "$TMP/seed/corpus", '--pcl', $FAKE, '--outdir', "$TMP/seed-out", '--baseline', 'none');
    is(slurp("$TMP/seed-out/s/seed.out"), "seed 20261201\n", 'the world: and the run sees the same T2_RAND_SEED (#6001)');
}

# s544c: a program that prints more than the runner reads (64 MB) is a HUGE OUTPUT, refused -- the runner never
# holds it whole (a held-out program's gigabytes once took the runner down: "Out of memory in perl").
write_file("$TMP/huge/corpus/h/huge.pl", qq{print "x" x 70_000_000;\n});
($ro, $rrc) = smoke('--corpus', "$TMP/huge/corpus", '--bless-expect', "$TMP/huge/corpus/h/huge.pl");
like($ro, qr/^REFUSED h\/huge\s+huge output: perl printed more than 67108864 bytes$/m, 'the runner: an output past 64 MB is refused as huge, unread past the cap');
ok(!-e "$TMP/huge/corpus/h/huge.expect", 'the runner: and no expectation is written');

# =========================================================================
# THE SECOND CORPUS (s544c): `--corpus pwc`, a WALKED sample -- the order of
# SHA-256("<commit>:<path>"), the author cap, the PREFIX chunks, the stop.
# =========================================================================
is_deeply([corpora()], [qw(cpand cpandb cpandc cpandd cpanr cpanrb cpanrc cpanrd cpanre cpanx cpanxb cpanxc pwc pwcb pwcfed pwcin pwcz rosetta)], 'corpora: the eighteen descriptors (s558r2: cpandd; s558r1: cpanre; s558x: cpanxc; s556r2: cpandc; s556d: pwcb; s547a: cpanr; s551f: cpand; s553d: cpanrb; s553x: cpanx; s554d: pwcz, pwcfed; s555x: cpanxb; s555c: cpanrc; s555d: cpandb; s556r1: cpanrd)');
is(corpus('rosetta')->{label}, 'ROSETTA', 'the rosetta descriptor keeps its label');
is(corpus('pwc')->{label}, 'PWC-A', 'the pwc descriptor: its result line is PWC-A');
is(corpus('pwcin')->{label}, 'PWC-IN', 'the pwcin descriptor (s545d): its result line is PWC-IN');
is(corpus('rosetta')->{static}, \&static_refusal, 'the rosetta descriptor selects by the word filter');
is(corpus('pwc')->{static}, \&static_refusal, 'the pwc descriptor selects by the word filter');
is(corpus('pwcin')->{static}, \&input_kind_refusal, 'the pwcin descriptor selects the input kind');
is_deeply([@{ corpus('pwcin') }{qw(upstream pinned clone order_key candidate program_id)}],
          [@{ corpus('pwc') }{qw(upstream pinned clone order_key candidate program_id)}],
          'pwcin: the same repository, pin, candidate rule, order and names as pwc');
is_deeply([@{ corpus('pwcin') }{qw(sample cap run_out confine clone_dir_fn)}], [500, 5, 'all', 1, 'pwc_dir'],
          'pwcin: 500 or all, five per author (its own cap), confined, pwc\'s clone');
is_deeply(corpus('pwcin')->{half}, corpus('pwc')->{half}, 'pwcin: the same half A');
isnt(corpus('pwcin')->{half}, corpus('pwc')->{half}, 'pwcin: its own copy of the half (no shared state)');
{
    local $ENV{PCL_PWCIN_DIR} = "$TMP/pwcin-elsewhere/";
    is(PCLPaths::pwcin_dir(), "$TMP/pwcin-elsewhere", 'pwcin_dir: $PCL_PWCIN_DIR wins');
    local $ENV{PCL_PWCIN_DIR} = '';
    local $ENV{PCL_CACHE_DIR} = "$TMP/cache";
    is(PCLPaths::pwcin_dir(), "$TMP/cache/pwcin", 'pwcin_dir: else beside the module cache');
}
is_deeply([pwc_candidate('challenge-045/some-one/perl/ch-1.pl')], ['045', 'some-one', 'ch-1'], 'pwc_candidate: challenge, author, file');
is(scalar(() = pwc_candidate('challenge-045/some-one/perl/lib/ch-1.pl')), 0, 'pwc_candidate: a nested file is not a candidate');
is(scalar(() = pwc_candidate('challenge-045/some-one/perl/ch-1.pm')), 0, 'pwc_candidate: a .pm is not a candidate');
is(scalar(() = pwc_candidate('challenge-x45/some-one/perl/ch-1.pl')), 0, 'pwc_candidate: the challenge is a number');
is(scalar(() = pwc_candidate('challenge-045/some-one/python/ch-1.pl')), 0, 'pwc_candidate: perl/ only');
is(order_key('abc', 'p/q.pl'), Digest::SHA::sha256_hex('abc:p/q.pl'), 'order_key: sha256 hex of "<commit>:<path>"');
is(pwc_program_id(7, '045', 'Some.One', 'ch-1'), '00007-c045-Some-One-ch-1', 'pwc_program_id: position, then c<challenge>-<author>-<file>');
{
    local $ENV{PCL_PWC_DIR} = "$TMP/pwc-elsewhere/";
    is(PCLPaths::pwc_dir(), "$TMP/pwc-elsewhere", 'pwc_dir: $PCL_PWC_DIR wins');
    local $ENV{PCL_PWC_DIR} = '';
    local $ENV{PCL_CACHE_DIR} = "$TMP/cache";
    is(PCLPaths::pwc_dir(), "$TMP/cache/pwc", 'pwc_dir: else beside the module cache');
}

# ---------------------------------------------- plan_chunk, the prefix rule
{
    my @c = map { +{ author => $_ } } qw(a a b a a c a d);
    my @read;
    my $st = sub { push @read, $_[0]; return $_[0]{refuse} };
    my ($j, $dec, $pend) = plan_chunk(\@c, 0, {}, 0, 100, 3, $st);
    is_deeply($pend, [0, 1, 2, 3], 'plan_chunk: a b and three a are pending');
    is($j, 4, 'plan_chunk: cut BEFORE the 4th a -- its cap status waits for the three a in the chunk');
    is(scalar @read, 4, 'plan_chunk: the undecided candidate is not read');

    @read = ();
    ($j, $dec, $pend) = plan_chunk(\@c, 4, { a => 3 }, 3, 100, 3, $st);
    is_deeply($dec, [[4, 'author-cap', ''], [6, 'author-cap', '']], 'plan_chunk: an author with three admitted is author-cap, decided');
    is_deeply($pend, [5, 7], 'plan_chunk: the others are pending');
    is(scalar(grep { $_->{author} eq 'a' } @read), 0, 'plan_chunk: an author-cap candidate is never read');

    @read = ();
    ($j, $dec, $pend) = plan_chunk(\@c, 0, {}, 98, 100, 3, $st);
    is_deeply([$j, $pend], [2, [0, 1]], 'plan_chunk: no more pending than programs still needed, cut right after the last');
    is(scalar @read, 2, 'plan_chunk: nothing after the cut is read');

    local $c[1]{refuse} = 'open';
    @read = ();
    ($j, $dec, $pend) = plan_chunk(\@c, 0, {}, 98, 100, 3, $st);
    is_deeply([$j, $dec, $pend], [3, [[1, 'static', 'open']], [0, 2]], 'plan_chunk: a static refusal is decided and uses up nothing');

    ($j, $dec, $pend) = plan_chunk(\@c, 0, {}, 0, 100, undef, sub { undef });
    is_deeply([$j, scalar @$pend], [8, 8], 'plan_chunk: no cap, no cut');
    ok(!eval { plan_chunk(\@c, 0, {}, 5, 5, 3, $st); 1 }, 'plan_chunk: a call with nothing needed dies');
}

# ------------------------------------------------ the halves (N1, s544c)
{
    my $hA = corpus('pwc')->{half};
    is_deeply([@{ corpus('pwc') }{qw(sample cap run_out)}], [500, 5, 'all'], 'pwc descriptor: 500 of half A, five per author, a half that runs out gives all');
    is_deeply([@$hA{qw(name first other other_first)}], ['A', '01234567', 'B', '89abcdef'], 'pwc descriptor: half A = keys 0-7, half B = 8-f');
    is_deeply([map { in_half($hA, $_) } qw(0abc 7fff 8000 fedc)], [1, 1, 0, 0], 'in_half: the first hex digit decides');
    ok(!eval { in_half($hA, 'xyz'); 1 }, 'in_half: a key that is not hex dies');
}

# ------------------------------------------------ a synthetic PWC clone
# Sixteen alice programs (so that five per author binds inside one half), one of
# them drifting; a static refusal, two admission refusals, a -Diff- author.
my $PSRC = "$TMP/perlweeklychallenge-club";
my %PWC = (
    (map { my ($ch, $n) = (int($_ / 2) + 1, $_ % 2 + 1);
           (sprintf('challenge-%03d/alice/perl/ch-%d.pl', $ch, $n) => [admit => qq{print "alice $ch-$n\\n";\n}]) } 0 .. 14),
    # counts its own runs: three admission runs say "early", the drift pass's fourth "late" -- in
    # a DBM file in $PCL_CACHE_DIR, the one place a confined run keeps across runs (s544c)
    'challenge-009/alice/perl/ch-9.pl'    => [drift  => qq{dbmopen(my \%h, "\$ENV{PCL_CACHE_DIR}/pwc-runs", 0600) or die "dbm: \$!"; my \$n = \$h{n}++; dbmclose(\%h); print \$n >= 3 ? "late\\n" : "early\\n";\n}],
    'challenge-001/bob/perl/ch-1.pl'      => [static => qq{open my \$f, '<', '/dev/null'; print "bob\\n";\n}],
    'challenge-002/bob/perl/ch-1.pl'      => [admit  => qq{print "bob 2\\n";\n}],
    'challenge-001/carol/perl/ch-1.pl'    => [refuse => qq{print "carol\\n"; die "carol dies\\n";\n}],
    'challenge-002/carol/perl/ch-2.pl'    => [admit  => qq{print "carol 2\\n";\n}],
    'challenge-001/Diff-Dan/perl/ch-1.pl' => [admit  => qq{print "dan \$_\\n" for 1 .. 3;\n}],
    'challenge-003/erin/perl/ch-1.pl'     => [refuse => qq{my \$quiet = 1;\n}],
    'challenge-004/frank/perl/ch-1.pl'    => [admit  => qq{print "frank 1\\n";\n}],
    'challenge-005/frank/perl/ch-2.pl'    => [admit  => qq{print "frank 2\\n";\n}],
);
my %NOT_CANDIDATE = ('challenge-001/alice/perl/lib/Helper.pl' => qq{1;\n}, 'challenge-001/alice/perl/Helper.pm' => qq{1;\n},
                     'challenge-001/alice/python/ch-1.pl' => qq{print "py\\n";\n}, 'challenge-ab/alice/perl/ch-1.pl' => qq{print "ab\\n";\n});
write_file("$PSRC/$_", $PWC{$_}[1]) for keys %PWC;
write_file("$PSRC/$_", $NOT_CANDIDATE{$_}) for keys %NOT_CANDIDATE;
git_in($PSRC, 'init', '-q', $PSRC);
git_in($PSRC, 'config', 'uploadpack.allowAnySHA1InWant', 'true');
git_in($PSRC, 'config', 'uploadpack.allowFilter', 'true');
my $NCAND = keys %PWC;
my $HALF = corpus('pwc')->{half};
sub reset_drift_counter { unlink glob("$TMP/confined/pwc-runs*") }   # the drifting program's DBM counter (the confined cache)

# The sequential walk, by definition (the rule as reset, N1-N4): the whole order,
# half A only, at most five admitted per author, the drifting program refused,
# stopping at $sample admitted or at the half's end.  The reference the tool's
# chunked walk must reproduce.
sub pwc_order { my ($sha) = @_; return sort { order_key($sha, $a) cmp order_key($sha, $b) } keys %PWC }
sub ref_walk {
    my ($sha, $sample) = @_;
    my (%by, @adm, @walked, %v);
    for my $rel (grep { in_half($HALF, order_key($sha, $_)) } pwc_order($sha)) {
        last if @adm == $sample;
        push @walked, $rel;
        my $au = (split m{/}, $rel)[1];
        if (($by{$au} // 0) >= 5) { $v{$rel} = 'author-cap'; next }
        my $o = $PWC{$rel}[0];
        $v{$rel} = $o eq 'admit' ? 'admitted' : $o eq 'static' ? 'static' : 'refused';
        if ($o eq 'admit') { push @adm, $rel; $by{$au}++ }
    }
    return { adm => \@adm, walked => \@walked, v => \%v, ran_out => (@adm < $sample ? 1 : 0) };
}
# Commit until the order makes every row bite: in half A the drift is walked before
# the stop, Diff-Dan is admitted, alice meets her cap before the stop, and an A
# candidate lies after the stop (S1 = all half A admits, less one).
my ($PSHA, $S1, $REF, $REF_ALL);
for my $try (1 .. 400) {
    write_file("$PSRC/README.md", "attempt $try\n");
    git_in($PSRC, 'add', '-A');
    git_in($PSRC, 'commit', '-q', '-m', "synthetic $try");
    (my $sha = git_in($PSRC, 'rev-parse', 'HEAD')) =~ s/\s+//g;
    my $all = ref_walk($sha, 1e9);
    my $s1  = @{ $all->{adm} } - 1;
    next if $s1 < 4;
    my $r = ref_walk($sha, $s1);
    my $nA = grep { in_half($HALF, order_key($sha, $_)) } keys %PWC;
    next if !grep { $PWC{$_}[0] eq 'drift' && $r->{v}{$_} eq 'refused' } @{ $r->{walked} };   # read and run, not capped
    next if !grep { m{/Diff-Dan/} } @{ $r->{adm} };
    next if !grep { $_ eq 'author-cap' } values %{ $r->{v} };
    next if @{ $r->{walked} } >= $nA;
    ($PSHA, $S1, $REF, $REF_ALL) = ($sha, $s1, $r, $all);
    last;
}
ok($PSHA, 'the synthetic clone: a commit whose order makes the drift, the cap and the stop bite inside half A') or BAIL_OUT('no such order in 400 commits');
my %POS = do { my $n = 0; map { ($_ => ++$n) } pwc_order($PSHA) };
sub pwc_id { my ($rel) = @_; my ($ch, $au, $f) = pwc_candidate($rel); return pwc_program_id($POS{$rel}, $ch, $au, $f) }
my @HALF_A = grep {  in_half($HALF, order_key($PSHA, $_)) } keys %PWC;
my @HALF_B = grep { !in_half($HALF, order_key($PSHA, $_)) } keys %PWC;
my %AU_A = map { ((split m{/})[1] => 1) } @HALF_A;
reset_drift_counter();

# ------------------------------------------- THE COMPILED MODULES BESIDE THE CORE (s553x)
{
    my $i = "$TMP/incs";
    write_file("$i/arch/auto/A/A.so", 'x');
    write_file("$i/pure/B.pm", "1;\n");
    write_file("$i/core/auto/C/C.so", 'x');
    write_file("$i/core/.packlist", "$i/core/auto/C/C.so type=file\n");
    my @inc = map { "$i/$_" } qw(arch pure core gone arch);
    is_deeply([PCLConfine::compiled_inc_dirs($^X, inc => \@inc, core => ["$i/core"])], [Cwd::abs_path("$i/arch")],
              'compiled_inc_dirs: the directory with an object is named once; a pure one, an absent one and perl\'s core are not');
    write_file("$i/core/auto/D/D.so", 'x');
    is(eval { PCLConfine::compiled_inc_dirs($^X, inc => \@inc, core => ["$i/core"]); 1 }, undef, 'compiled_inc_dirs: an installed object INSIDE the core directory cannot be hidden: it dies');
    like($@, qr{not perl's own lie in its core directory and cannot be hidden: \S+/D\.so$}, 'compiled_inc_dirs: and names it');
    unlink "$i/core/.packlist";
    is(eval { PCLConfine::compiled_inc_dirs($^X, inc => \@inc, core => ["$i/core"]); 1 }, undef, 'compiled_inc_dirs: a core without a .packlist dies (nothing tells what is perl\'s own)');
}

# ------------------------------------------- THE CONFINEMENT (s544c)
# The fresh sample's programs are not vetted: every execution of one runs under
# bubblewrap (tools/lib/PCLConfine.pm).  These rows need bwrap; a stock CI
# runner has none, and then they -- and the pwc build / run rows, which the
# descriptor confines -- are SKIPPED, saying so.
$ENV{PCL_CONFINED_DIR} = "$TMP/confined";
my $CONFINED_TOOL = "$RealBin/../pcl-confined";
my $CAN_CONFINE = PCLConfine::bwrap() ? !PCLConfine::self_test(cache => "$TMP/confined", root => $ROOT) : 0;
SKIP: {
    skip 'bubblewrap (bwrap) is not installed, or its self-test fails here: the confinement rows and the pwc build / run rows are skipped', 1
        if !$CAN_CONFINE;
    is(PCLConfine::self_test(cache => "$TMP/confined", root => $ROOT), '', 'confine: the self-test holds (network closed, home hidden, checkout read-only)');
    write_file("$TMP/probe-plain.pl", PCLConfine::probe_text());
    my ($po) = run_cmd($^X, "$TMP/probe-plain.pl", $ENV{HOME} // '/', $ROOT, $<);
    isnt($po, "confined\n", 'confine: the same probe run UNCONFINED fails it (the probe can tell)');
    my ($co1) = run_cmd($^X, $CONFINED_TOOL, $^X, '-MSocket', '-e',
        'socket(my $s, PF_INET, SOCK_STREAM, 0) or die; print connect($s, pack_sockaddr_in(53, inet_aton("1.1.1.1"))) ? "open\n" : "closed\n"');
    is($co1, "closed\n", 'confine: a connect to an address fails inside');
    make_path("$TMP/fakehome");
    write_file("$TMP/fakehome/secret.txt", "the owner's\n");
    my ($co2) = do { local $ENV{HOME} = "$TMP/fakehome";
        run_cmd($^X, $CONFINED_TOOL, $^X, '-e', 'opendir my $d, $ENV{HOME} or die; print join(",", sort grep { !/^\.\.?$/ } readdir $d), "|", (-e "$ENV{HOME}/secret.txt" ? "seen" : "hidden"), "\n"') };
    unlike($co2, qr/secret/, 'confine: the home directory lists nothing of the owner\'s');
    like($co2, qr/\|hidden$/, 'confine: a file of the owner\'s home cannot be opened');
    my ($co3) = run_cmd($^X, $CONFINED_TOOL, $^X, '-e',
        'print open(my $f, ">", "$ARGV[0]/escape") ? "wrote" : "refused", " ", open(my $g, ">", "here") ? "cwd-ok" : "cwd-refused", "\n"', $ROOT);
    is($co3, "refused cwd-ok\n", 'confine: a write outside the work directory fails, the work directory is writable');
    ok(!-e "$ROOT/escape", 'confine: and nothing was written there');
    my ($co4) = do { local $ENV{SECRET_TOKEN} = 'x'; local $ENV{DBUS_SESSION_BUS_ADDRESS} = 'unix:path=/run/user/0/bus';
        run_cmd($^X, $CONFINED_TOOL, $^X, '-e', 'print join(",", grep { exists $ENV{$_} } qw(SECRET_TOKEN DBUS_SESSION_BUS_ADDRESS PATH PCL_CACHE_DIR)), "\n"') };
    is($co4, "PATH,PCL_CACHE_DIR\n", 'confine: the environment is a whitelist (a token, a bus address stay outside), PCL_CACHE_DIR is the confined cache');
    smoke('--corpus', "$TMP/seed/corpus", '--pcl', $FAKE, '--outdir', "$TMP/seed-conf", '--baseline', 'none', '--confine', "$TMP/confined", '--jobs', 1);
    is(slurp("$TMP/seed-conf/s/seed.out"), "seed 20261201\n", 'confine: the whitelist keeps the world\'s T2_RAND_SEED (#6001)');
    my ($co5, $c5rc) = do { local $ENV{PCL_BWRAP} = "$TMP/no-such-bwrap"; run_cmd($^X, $CONFINED_TOOL, $^X, '-e', 'print "RAN\n"') };
    is($c5rc, 2, 'confine: bwrap missing is exit 2 -- no unconfined fallback');
    unlike($co5, qr/RAN/, 'confine: and the command did not run');
    like($co5, qr/bwrap is not installed/, 'confine: and it says why');
    my ($co6, $c6rc) = do { local $ENV{PCL_BWRAP} = "$TMP/no-such-bwrap";
        smoke('--corpus', "$D/corpus", '--pcl', $FAKE, '--outdir', "$TMP/conf-none", '--baseline', 'none', '--confine', "$TMP/confined") };
    is($c6rc, 2, 'confine: the runner\'s --confine without bwrap is exit 2');
    ok(!-d "$TMP/conf-none/rosetta", 'confine: and no program ran');
    # Every sandbox sees itself as pid 2, and PCL's cache temp names are per pid (#5880): one at a time.
    my ($co8, $c8rc) = smoke('--corpus', "$D/corpus", '--pcl', $FAKE, '--outdir', "$TMP/conf-jobs", '--baseline', 'none',
                             '--confine', "$TMP/confined", '--jobs', 2);
    is($c8rc, 2, 'confine: a confined run with --jobs 2 is refused (#5880: pid 2 in every sandbox)');
    like($co8, qr/one program at a time/, 'confine: and it says why');
    ok(!-d "$TMP/conf-jobs/rosetta", 'confine: and no program ran');
    my ($co7, $c7rc) = tool('run', '--dir', $D, '--pcl', $FAKE, '--outdir', "$TMP/conf-ros", '--confine', 'rosetta/0001-Alpha-Same');
    like($co7, qr/^everyday-smoke: confined \(bubblewrap; PCL cache \Q$TMP\E\/confined\)$/m, 'confine: `run --confine` confines a corpus that does not ask for it');
    like($co7, qr/^everyday-smoke: confined warm-up done/m, 'confine: a confined run warms its cache with a program of our own first');
    like($co7, qr/^ROSETTA \(subset\): 1 of 1 /m, 'confine: and measures what an unconfined run measures');
    ($co7, $c7rc) = tool('run', '--dir', $D, '--pcl', $FAKE, '--outdir', "$TMP/conf-ros2", 'rosetta/0001-Alpha-Same');
    unlike($co7, qr/confined/, 'confine: the rosetta descriptor alone does not confine');
    # s552d (#6700): a -I directory the confinement does not show is refused, never silently absent (s552c's stand-in
    # runs pointed -I at an unshown archive: one measured without its stand-ins, one died at the warm-up unexplained).
    # (a directory of its own: $TMP itself is shown to the smoke run, whose fake pcl lives there)
    my $UNSHOWN = tempdir(CLEANUP => 1) . '/unshown-inc';
    make_path($UNSHOWN);
    my ($co9, $c9rc) = run_cmd($^X, $CONFINED_TOOL, $^X, "-I$UNSHOWN", '-e', 'print "RAN\n"');
    isnt($c9rc, 0, 'confine: pcl-confined refuses a -I directory the confinement does not show (#6700)');
    like($co9, qr/unshown-inc is not visible inside the confinement/, 'confine: and names the directory');
    unlike($co9, qr/RAN/, 'confine: and the command did not run');
    my ($co10, $c10rc) = smoke('--corpus', "$D/corpus", '--pcl', "$FAKE -I$UNSHOWN", '--outdir', "$TMP/conf-inc",
                               '--baseline', 'none', '--confine', "$TMP/confined", '--jobs', 1);
    isnt($c10rc, 0, 'confine: the runner refuses a --pcl whose -I directory the confinement does not show (#6700)');
    like($co10, qr/unshown-inc is not visible inside the confinement/, 'confine: and names it');
    ok(!-d "$TMP/conf-inc/rosetta", 'confine: and no program ran');
    make_path("$ROOT/inc-shown");   # (not $ROOT/tools: that is a link out of the test's ROOT, into a hidden home)
    my ($co11) = run_cmd($^X, $CONFINED_TOOL, $^X, "-I$ROOT/inc-shown", '-e', 'print -d $INC[0] ? "seen\n" : "absent\n"');
    is($co11, "seen\n", 'confine: a -I directory under the checkout is shown and passes (#6700)');
    my $wd = "$TMP/conf-work";
    make_path("$wd/lib");
    my ($co12) = run_cmd($^X, $CONFINED_TOOL, '--work', $wd, $^X, "-I$wd/lib", '-e', 'print -d $INC[0] ? "seen\n" : "absent\n"');
    is($co12, "seen\n", 'confine: a -I directory under the writable work directory passes too (#6700)');
    # s553x (CPAN-X, clause 4): a compiled module installed beside perl's own core is not there for a hidden run.
    # (the -I directory is shown by --show; `hide` empties it, whatever was mounted before)
    my $SITE = "$TMP/site-arch";
    write_file("$SITE/Inst/Alled.pm", "package Inst::Alled; 1;\n");
    write_file("$SITE/auto/Inst/Alled/Alled.so", "not an object\n");
    for my $c ([[], 'seen'], [[$SITE], 'hidden']) {
        make_path("$TMP/hide-work");
        my @argv = PCLConfine::prefix(work => "$TMP/hide-work", cache => "$TMP/confined", ro => [$SITE], hide => $c->[0], cmd => []);
        my ($o) = run_cmd(@argv, $^X, '-e', 'print -e "$ARGV[0]/auto/Inst/Alled/Alled.so" || -e "$ARGV[0]/Inst/Alled.pm" ? "seen\n" : -d $ARGV[0] ? "hidden\n" : "absent\n"', $SITE);
        is($o, "$c->[1]\n", "confine: a directory of compiled modules is $c->[1] " . (@{ $c->[0] } ? 'when it is hidden (an empty directory in its place)' : 'by default'));
    }
    my ($co13, $c13rc) = smoke('--corpus', "$D/corpus", '--pcl', $FAKE, '--outdir', "$TMP/conf-hide", '--baseline', 'none',
                               '--confine', "$TMP/confined", '--jobs', 1, '--hide-compiled');
    is($c13rc, 2, 'confine: --hide-compiled is perl\'s side only: a PCL run is refused it');
    ok(!-d "$TMP/conf-hide/rosetta", 'confine: and no program ran');
}

# ------------------------------------------------- THE REDUCER (s545d)
# `reduce` over a finished run: two programs of our own and a fake pcl that
# pushes twice where the program pushes once (a SILENT difference) and refuses
# `wantarray` with a complaint naming the line (DROPPED).  The SILENT one holds
# a loop whose exit a candidate deletes: that candidate must be REJECTED as a
# runaway (its own ulimit / its timeout), never killed from outside.
my $RD = "$TMP/red";
write_file("$RD/corpus/rosetta/0001-Zeta-Diff.pl", <<'P1');
# a program of our own: the fake pushes twice
my $s = "x" x 4096;
my @a;
print "start\n";
while (1) { push @a, $s; last if @a >= 41 }
print scalar(@a), "\n";
print "other\n";
P1
write_file("$RD/corpus/rosetta/0002-Eta-Dropped.pl", <<'P2');
my @x = (1, 2, 3);
print "x @x\n";
sub f { return wantarray ? "list" : "scalar" }
my $r = f();
print "r $r\n";
print "end\n";
P2
my $RFAKE = "$TMP/fake-pcl-reduce";
write_file($RFAKE, <<'FAKE');
#!/usr/bin/env perl
# a stand-in for pcl (the reducer rows): pushes twice where the program pushes once; refuses `wantarray`
my ($prog) = @ARGV;
open my $f, '<', $prog or die "fake-pcl: $prog: $!\n";
my $t = do { local $/; <$f> };
close $f;
if ($t =~ /wantarray/) {
    my $n = 1 + (() = substr($t, 0, $-[0]) =~ /\n/g);
    print STDERR "PCL: unsupported wantarray at $prog line $n.\n";
    exit 255;
}
$t =~ s/push \@a, \$s;/push \@a, \$s, \$s;/g;
open my $o, '>', './fake-copy.pl' or die "fake-pcl: ./fake-copy.pl: $!\n";
print $o $t;
close $o;
exec $^X, './fake-copy.pl' or die "fake-pcl: exec: $!\n";
FAKE
chmod 0755, $RFAKE;
smoke('--corpus', "$RD/corpus", '--bless-expect', glob("$RD/corpus/rosetta/*.pl"));
smoke('--corpus', "$RD/corpus", '--pcl', $RFAKE, '--outdir', "$TMP/red-out", '--baseline', 'none');
my ($xo, $xrc) = tool('reduce', '--dir', $RD, '--outdir', "$TMP/red-out", '--pcl', $RFAKE, '--jobs', 2);
is($xrc, 0, 'reduce: exit 0') or diag($xo);
like($xo, qr/^reduce: 2 differing programs of 2 in /m, 'reduce: the differing programs of the last run, read as classify reads them');
like($xo, qr/^0001-Zeta-Diff CONVERGED SILENT: 7 -> 2 lines, /m, 'reduce: the SILENT program converges, 7 -> 2 lines');
like($xo, qr/^0002-Eta-Dropped CONVERGED DROPPED: 6 -> 1 lines, /m, 'reduce: the DROPPED program converges on its complaint\'s line');
my $RR = "$TMP/red-out/reduced";
is_deeply([grep { /\S/ } split /\n/, slurp("$RR/0001-Zeta-Diff/compact.pl")], ['{ push @a, $s;  }', 'print scalar(@a),;'],
          'reduce: the expected two-line core (a statement deleted, a loop head and a list element by phase 2)');
is_deeply([grep { /\S/ } split /\n/, slurp("$RR/0002-Eta-Dropped/compact.pl")], ['sub f { return wantarray ? "list" : "scalar" }'],
          'reduce: a complaint keeps its line: the statement the complaint names, alone');
is(scalar(() = slurp("$RR/0001-Zeta-Diff/reduced.pl") =~ /\n/g), 7, 'reduce: reduced.pl keeps every line of the original (deleted statements blanked)');
my $zr = JSON::PP->new->decode(slurp("$RR/0001-Zeta-Diff/result.json"));
ok($zr->{stat}{runaway_perl_mem} + $zr->{stat}{runaway_perl_time} >= 1, 'reduce: a candidate whose loop lost its exit is a RUNAWAY, rejected and counted');
is($zr->{stat}{killed}, 0, 'reduce: and stopped by its own limits -- no process was killed from outside (the kernel)');
ok($zr->{base}{peak_measured} ? $zr->{base}{perl_mem_mb} == 256 : 1, 'reduce: the perl cap is 4x the measured peak, at least 256 MB');
like($xo, qr/^reduce: runaways runaway_perl_mem \d+, runaway_perl_time \d+, runaway_pcl_mem 0, runaway_pcl_time 0, killed 0 \(in 1 programs\)$/m,
     'reduce: the summary counts the runaways by kind');
like(slurp("$RR/SUMMARY.tsv"), qr/^0002-Eta-Dropped\tDROPPED\tCONVERGED\t6\t1\t/m, 'reduce: SUMMARY.tsv, beside the run\'s output');
ok(!grep({ !/\.(?:pl|expect)\z/ } glob("$RD/corpus/rosetta/*")), 'reduce: nothing written into the corpus');
($xo, $xrc) = tool('reduce', '--dir', $RD, '--outdir', "$TMP/red-out", '--pcl', $RFAKE);
like($xo, qr/^reduce: 0 to reduce, 2 already reduced/m, 'reduce: a program with a result is not reduced again (resumable)');
($xo, $xrc) = tool('reduce', '--dir', $RD, '--outdir', "$TMP/red-out", '--pcl', $RFAKE, 'rosetta/0009-Nothing');
is($xrc, 2, 'reduce: a program the corpus does not hold is refused');
SKIP: {
    skip 'bubblewrap is not available: the confined reducer rows are skipped', 1 if !$CAN_CONFINE;
    ($xo, $xrc) = tool('reduce', '--dir', $RD, '--outdir', "$TMP/red-out", '--pcl', $RFAKE, '--confine', '--jobs', 2);
    is($xrc, 2, 'reduce --confine: --jobs 2 is refused (#5880: one confined process at a time)');
    ($xo, $xrc) = tool('reduce', '--dir', $RD, '--outdir', "$TMP/red-out", '--pcl', $RFAKE, '--confine', '--force', 'rosetta/0001-Zeta-Diff');
    is($xrc, 0, 'reduce --confine: exit 0') or diag($xo);
    like($xo, qr/; confined \(PCL cache \Q$TMP\E\/confined\);/, 'reduce --confine: every candidate runs confined, in the confined cache');
    my $zc = JSON::PP->new->decode(slurp("$RR/0001-Zeta-Diff/result.json"));
    is_deeply([$zc->{confined}, $zc->{stat}{killed}], [1, 0], 'reduce --confine: confined, nothing killed from outside');
    is_deeply([grep { /\S/ } split /\n/, slurp("$RR/0001-Zeta-Diff/compact.pl")], ['{ push @a, $s;  }', 'print scalar(@a),;'],
              'reduce --confine: the same two-line core as unconfined');
}

my $PD = "$TMP/pwc-dir";
# fetch alone (s544c): the clone and nothing else -- no program is read or run.
($bo, $brc) = tool('--corpus', 'pwc', 'fetch', '--dir', $PD, '--repo', "file://$PSRC", '--commit', $PSHA);
is($brc, 0, 'pwc fetch: exit 0') or diag($bo);
like($bo, qr/^fetch: \S+ at $PSHA \(shallow fetch of the commit\) into \Q$PD\E\/work\/perlweeklychallenge-club$/m, 'pwc fetch: a shallow fetch of the commit');
ok(-f "$PD/work/perlweeklychallenge-club/challenge-001/bob/perl/ch-1.pl" && !-e "$PD/corpus" && !-e "$PD/BUILD-INFO",
   'pwc fetch: the sparse checkout is there, no corpus and no build');
ok(!-e "$PD/work/perlweeklychallenge-club/README.md", 'pwc fetch: the sparse checkout holds only the candidate patterns');
SKIP: {   # the pwc descriptor confines every execution: no bwrap, no build (and no fallback)
skip 'bubblewrap is not available: the pwc build / manifest / run rows are skipped', 1 if !$CAN_CONFINE;
my @PB = ('--corpus', 'pwc', 'build', '--dir', $PD, '--repo', "file://$PSRC", '--commit', $PSHA);
($bo, $brc) = tool(@PB, '--sample', $S1);
is($brc, 0, 'pwc build: exit 0') or diag($bo);
like($bo, qr/^fetch: \S+ at $PSHA \(reused\)/m, 'pwc build: the fetched clone is reused');
like($bo, qr/^confine: every program runs under bubblewrap /m, 'pwc build: the descriptor confines the admission and the drift pass');
like(slurp("$PD/BUILD-INFO"), qr/^confined\tbubblewrap /m, 'pwc build: BUILD-INFO says so');
like($bo, qr/^select: \d+ paths at the commit, $NCAND candidates of 6 authors \(0 not a regular file\)/m,
     'pwc build: the candidates are the commit\'s paths the rule matches (not a .pm, a nested file, python/, challenge-ab)');
like($bo, qr/^half A \(order key 0-7\.\.\.\): @{[ scalar @HALF_A ]} candidates of @{[ scalar keys %AU_A ]} authors; half B \(@{[ scalar @HALF_B ]} candidates\) is RESERVED: never read or run$/m,
     'pwc build: the half of the order (N1), the other half counted only');
like($bo, qr/^walk: \d+ program\(s\) drifted -- the walk is taken again/m, 'pwc build: a drifted program makes the walk be taken again');
my @got = sort map { m{/([^/]+)\.pl$} ? $1 : () } glob("$PD/corpus/pwc/*.pl");
is_deeply(\@got, [sort map { pwc_id($_) } @{ $REF->{adm} }], 'pwc build: the admitted set is the sequential walk\'s -- half A, five per author, the drift refused');
my @walk = grep { !/^#/ } split /\n/, slurp("$PD/WALK.tsv");
is_deeply([map { (split /\t/)[0] } @walk], [map { $POS{$_} } @{ $REF->{walked} }],
          'pwc build: WALK.tsv lists exactly half A\'s candidates up to the stop, by their position in the WHOLE order');
my %wv = map { my @f = split /\t/; ($f[1] => $f[2]) } @walk;
is_deeply({ map { (pwc_id($_) => $REF->{v}{$_}) } @{ $REF->{walked} } }, \%wv, 'pwc build: every walked candidate\'s verdict is the reference walk\'s (author-cap, static, refused, admitted)');
ok((grep { $_ eq 'author-cap' } values %wv), 'pwc build: an author with five admitted is capped');
my $drift_id = pwc_id('challenge-009/alice/perl/ch-9.pl');
like(slurp("$PD/refused/REASONS.tsv"), qr{^\Q$drift_id\E\tdrift: }m, 'pwc build: the drifted program is refused as a drift');
my $info = slurp("$PD/BUILD-INFO");
my $stop = $POS{ $REF->{adm}[-1] };
like($info, qr/^stop-position\t$stop$/m, 'pwc build: BUILD-INFO records the stop position (the last admitted, in the whole order)');
like($info, qr/^admitted\t$S1$/m, 'pwc build: and the sample size admitted');
like($info, qr/^ran-out\tno$/m, 'pwc build: it did not run out');
like($info, qr/^half-candidates\t@{[ scalar @HALF_A ]}$/m, 'pwc build: the half\'s candidates counted');
like($info, qr/^other-half-candidates\t@{[ scalar @HALF_B ]}$/m, 'pwc build: the other half counted, nothing else of it');
like($info, qr/^sample\tA -- the half of the order whose key begins 0-7: the first $S1 admitted \(at most 5 per author\)/m,
     'pwc build: and the rule of the sample in one line');
my $everything = $bo . $info . slurp("$PD/WALK.tsv") . slurp("$PD/refused/REASONS.tsv") . join(' ', glob("$PD/corpus/pwc/*"), glob("$PD/refused/*"));
my @b_named = grep { $everything =~ /\Q@{[ pwc_id($_) ]}\E/ } @HALF_B;
is_deeply(\@b_named, [], 'pwc build: no candidate of half B is named, read or run (N1)');
my @after = grep { $POS{$_} > $stop && $everything =~ /\Q@{[ pwc_id($_) ]}\E/ } @HALF_A;
is_deeply(\@after, [], 'pwc build: no candidate of half A after the stop is named, read or run');

# N3: a half that runs out is NOT an error -- the sample is everything it admits.
reset_drift_counter();
($bo, $brc) = tool('--corpus', 'pwc', 'build', '--dir', "$TMP/pwc-big", '--repo', "file://$PSRC", '--commit', $PSHA, '--sample', 1000);
is($brc, 0, 'pwc build: a half that runs out before the sample size is not an error (N3)') or diag($bo);
like($bo, qr/the half RAN OUT/, 'pwc build: and says it ran out');
my @big = sort map { m{/([^/]+)\.pl$} ? $1 : () } glob("$TMP/pwc-big/corpus/pwc/*.pl");
is_deeply(\@big, [sort map { pwc_id($_) } @{ $REF_ALL->{adm} }], 'pwc build: the sample is then everything half A admits');
like(slurp("$TMP/pwc-big/BUILD-INFO"), qr/^ran-out\tyes$/m, 'pwc build: BUILD-INFO says ran-out');
($bo, $brc) = tool('build', '--dir', "$TMP/r-sample", '--sample', 3);
is($brc, 2, 'build: --sample is refused for the rosetta corpus (it admits every candidate)');

# --------------------------------------------- the pwc manifest / verify
my $PMAN = "$ROOT/baselines/pwc-corpus.tsv";
($mo, $mrc) = tool('--corpus', 'pwc', 'manifest', '--dir', $PD);
is($mrc, 0, 'pwc manifest: exit 0');
write_file($PMAN, $mo);
like($mo, qr/^# pwc-corpus\.tsv -- the MANIFEST of the fresh sample/m, 'pwc manifest: its own title');
like($mo, qr/^# commit: $PSHA$/m, 'pwc manifest: the commit');
like($mo, qr/^# sample: A -- the half of the order whose key begins 0-7/m, 'pwc manifest: the sample line');
like($mo, qr/^pwc\/\d{5}-c\d+-[^\t]+\t[0-9a-f]{64}\t[0-9a-f]{64}\t0$/m, 'pwc manifest: name, two digests, the exit status');
unlike($mo, qr/alice \d+-\d/, 'pwc manifest: no program text, no output');
($vo, $vrc) = tool('--corpus', 'pwc', 'verify', '--dir', $PD);
is($vrc, 0, 'pwc verify: the build matches its manifest') or diag($vo);
($vo, $vrc) = tool('verify', '--corpus', 'pwc', '--dir', $PD);
is($vrc, 0, 'pwc verify: --corpus may follow the command word');

# A rebuild against the manifest: the named programs only, no walk.
my $PD2 = "$TMP/pwc-dir-2";
make_path("$PD2/work");
rename("$PD/work/perlweeklychallenge-club", "$PD2/work/perlweeklychallenge-club") or die;
($bo, $brc) = tool('--corpus', 'pwc', 'build', '--dir', $PD2, '--repo', "file://$PSRC", '--commit', $PSHA);
is($brc, 0, 'pwc rebuild: exit 0') or diag($bo);
like($bo, qr/^admit: the $S1 programs the manifest names, at --timeout 60 \(a rebuild: no walk\)$/m, 'pwc rebuild: the manifest is the corpus');
like($bo, qr/^verify: \S+ matches /m, 'pwc rebuild: and verifies byte for byte');

# ------------------------------------------------------------ pwc run
write_file("$ROOT/baselines/pwc-causes.tsv", $HEAD . "pwc/" . pwc_id('challenge-001/Diff-Dan/perl/ch-1.pl') . "\tDIFF\t2\tSILENT\tUNREDUCED #2104\n");
write_file("$ROOT/baselines/pwc-history.tsv", "# pwc-history.tsv (test)\n# date\tsha\tgen\tsame\ttotal\tby-area\n");
($ro, $rrc) = tool('--corpus', 'pwc', 'run', '--dir', $PD, '--pcl', $FAKE, '--timeout', 10, '--outdir', "$TMP/pwc-out");
like($ro, qr/^PWC-A: @{[ $S1 - 1 ]} of $S1 identical to perl \([\d.]+ %\) -- \S+ gen v2-TEST$/m, 'pwc run: the PWC-A line, n of N with the build\'s N');
like($ro, qr/^buckets: NEW 0, FIXED 0, MOVED 0, UNEXPLAINED 0, STALE 0$/m, 'pwc run: against its own cause table');
is($rrc, 0, 'pwc run: exit 0');
($co, $crc) = tool('--corpus', 'pwc', 'classify', '--dir', $PD, '--outdir', "$TMP/pwc-out");
like($co, qr/^pwc\/\d{5}-c001-Diff-Dan-ch-1\tDIFF\t2\tSILENT\t$/m, 'pwc classify: its own area');

}   # SKIP: the pwc build / run rows

# =========================================================================
# THE SECOND KIND (s545d): `--corpus pwcin` -- the same repository, pin, order
# and half, the candidates the filter refuses ONLY for input words; its own
# author cap; pwc's clone (no fetch of its own); confined like pwc.
# =========================================================================
my $ISRC = "$TMP/pwcin-src/perlweeklychallenge-club";
my %PIN = (
    # twelve of one author, so that five per author binds inside half A
    (map { my ($ch, $n) = (int($_ / 2) + 1, $_ % 2 + 1);
           (sprintf('challenge-%03d/ann/perl/ch-%d.pl', $ch, $n) => [admit => qq{my \@n = \@ARGV ? \@ARGV : (1, 2); print "ann $ch-$n \@n\\n";\n}]) } 0 .. 11),
    'challenge-001/ben/perl/ch-1.pl' => [admit     => qq{while (my \$l = <STDIN>) { print \$l } print "ben done\\n";\n}],
    'challenge-002/ben/perl/ch-1.pl' => [admit     => qq{my \@l = <>; print scalar(\@l), " lines\\n";\n}],
    'challenge-001/cy/perl/ch-1.pl'  => [refuse    => qq{\@ARGV or die "Usage: prog N\\n"; print "cy\\n";\n}],
    'challenge-001/dee/perl/ch-1.pl' => [static    => qq{print scalar(\@ARGV), time, "\\n";\n}],
    'challenge-001/eve/perl/ch-1.pl' => [unrefused => qq{print "eve\\n";\n}],
    'challenge-001/fay/perl/ch-1.pl' => [admit     => qq{my \$c = getc; print defined \$c ? "got\\n" : "eof\\n";\n}],
    'challenge-002/fay/perl/ch-2.pl' => [admit     => qq{print "fay ", scalar(\@ARGV), "\\n";\n}],
);
write_file("$ISRC/$_", $PIN{$_}[1]) for keys %PIN;
git_in($ISRC, 'init', '-q', $ISRC);
git_in($ISRC, 'config', 'uploadpack.allowAnySHA1InWant', 'true');
git_in($ISRC, 'config', 'uploadpack.allowFilter', 'true');
sub pin_order { my ($sha) = @_; return sort { order_key($sha, $a) cmp order_key($sha, $b) } keys %PIN }
# The sequential walk of the kind, by definition: half A, five admitted per
# author, the kind's static selection, the admission (a usage death refused).
sub pin_ref_walk {
    my ($sha, $sample) = @_;
    my (%by, @adm, @walked, %v);
    for my $rel (grep { in_half($HALF, order_key($sha, $_)) } pin_order($sha)) {
        last if @adm == $sample;
        push @walked, $rel;
        my $au = (split m{/}, $rel)[1];
        if (($by{$au} // 0) >= 5) { $v{$rel} = 'author-cap'; next }
        if (defined input_kind_refusal($PIN{$rel}[1])) { $v{$rel} = 'static'; next }
        $v{$rel} = $PIN{$rel}[0] eq 'admit' ? 'admitted' : 'refused';
        if ($PIN{$rel}[0] eq 'admit') { push @adm, $rel; $by{$au}++ }
    }
    return { adm => \@adm, walked => \@walked, v => \%v };
}
my ($ISHA, $IS1, $IREF);
for my $try (1 .. 400) {
    write_file("$ISRC/README.md", "attempt $try\n");
    git_in($ISRC, 'add', '-A');
    git_in($ISRC, 'commit', '-q', '-m', "synthetic $try");
    (my $sha = git_in($ISRC, 'rev-parse', 'HEAD')) =~ s/\s+//g;
    my $s1 = @{ pin_ref_walk($sha, 1e9)->{adm} } - 1;
    next if $s1 < 4;
    my $r = pin_ref_walk($sha, $s1);
    my $nA = grep { in_half($HALF, order_key($sha, $_)) } keys %PIN;
    next if !grep { $_ eq 'author-cap' } values %{ $r->{v} };
    next if !grep { $PIN{$_}[0] eq 'refuse' && $r->{v}{$_} eq 'refused' } @{ $r->{walked} };     # the usage death is run
    next if !grep { $PIN{$_}[0] =~ /^(?:static|unrefused)$/ && $r->{v}{$_} eq 'static' } @{ $r->{walked} };
    next if @{ $r->{walked} } >= $nA;
    ($ISHA, $IS1, $IREF) = ($sha, $s1, $r);
    last;
}
ok($ISHA, 'pwcin: a synthetic commit whose order makes the cap, a usage death, a static refusal and the stop bite inside half A')
    or BAIL_OUT('no such order in 400 commits');
my %IPOS = do { my $n = 0; map { ($_ => ++$n) } pin_order($ISHA) };
sub pin_id { my ($rel) = @_; my ($ch, $au, $f) = pwc_candidate($rel); return pwc_program_id($IPOS{$rel}, $ch, $au, $f) }
my @IHALF_B = grep { !in_half($HALF, order_key($ISHA, $_)) } keys %PIN;
SKIP: {
skip 'bubblewrap is not available: the pwcin build / run rows are skipped (the descriptor confines)', 1 if !$CAN_CONFINE;
local $ENV{PCL_PWC_DIR} = "$TMP/pwcin-src-home";     # pwc's home: where pwcin's clone lives
my $ID = "$TMP/pwcin-dir";
($bo, $brc) = tool('--corpus', 'pwcin', 'fetch', '--dir', $ID, '--repo', "file://$ISRC", '--commit', $ISHA);
is($brc, 0, 'pwcin fetch: exit 0') or diag($bo);
like($bo, qr/ into \Q$TMP\E\/pwcin-src-home\/work\/perlweeklychallenge-club$/m, 'pwcin fetch: the clone goes to pwc\'s home (one clone, two corpora)');
($bo, $brc) = tool('--corpus', 'pwcin', 'build', '--dir', $ID, '--repo', "file://$ISRC", '--commit', $ISHA, '--sample', $IS1);
is($brc, 0, 'pwcin build: exit 0') or diag($bo);
like($bo, qr/^fetch: \S+ at $ISHA \(reused\)/m, 'pwcin build: pwc\'s clone is reused, nothing fetched');
ok(!-e "$ID/work/perlweeklychallenge-club", 'pwcin build: and no clone of its own');
like($bo, qr/^kind: scripts that refer to input: /m, 'pwcin build: the log names the kind');
like($bo, qr/^confine: every program runs under bubblewrap /m, 'pwcin build: confined, as pwc');
my @igot = sort map { m{/([^/]+)\.pl$} ? $1 : () } glob("$ID/corpus/pwcin/*.pl");
is_deeply(\@igot, [sort map { pin_id($_) } @{ $IREF->{adm} }], 'pwcin build: the admitted set is the sequential walk\'s -- half A, the input kind, five per author');
my @iwalk = grep { !/^#/ } split /\n/, slurp("$ID/WALK.tsv");
my %iwv = map { my @f = split /\t/; ($f[1] => $f[2]) } @iwalk;
is_deeply(\%iwv, { map { (pin_id($_) => $IREF->{v}{$_}) } @{ $IREF->{walked} } }, 'pwcin build: every walked candidate\'s verdict is the reference walk\'s');
my %idetail = map { my @f = split /\t/; ($f[1] => $f[3] // '') } @iwalk;
for my $rel (grep { $IREF->{v}{$_} eq 'static' } @{ $IREF->{walked} }) {
    is($idetail{ pin_id($rel) }, input_kind_refusal($PIN{$rel}[1]), "pwcin build: a static refusal is counted by its word ($PIN{$rel}[0])");
}
like(slurp("$ID/refused/REASONS.tsv"), qr/\tperl exited 255/, 'pwcin build: a usage death is refused at admission (perl-fails)');
my $iinfo = slurp("$ID/BUILD-INFO");
like($iinfo, qr/^kind\tscripts that refer to input: /m, 'pwcin build: BUILD-INFO names the kind');
like($iinfo, qr/^admitted\t$IS1$/m, 'pwcin build: the sample size admitted');
like($iinfo, qr/^stop-position\t$IPOS{ $IREF->{adm}[-1] }$/m, 'pwcin build: the stop position, in the whole order');
my $ieverything = $bo . $iinfo . slurp("$ID/WALK.tsv") . slurp("$ID/refused/REASONS.tsv") . join(' ', glob("$ID/corpus/pwcin/*"), glob("$ID/refused/*"));
is_deeply([grep { $ieverything =~ /\Q@{[ pin_id($_) ]}\E/ } @IHALF_B], [], 'pwcin build: no candidate of half B is named, read or run');
my $istop = $IPOS{ $IREF->{adm}[-1] };
is_deeply([grep { $IPOS{$_} > $istop && in_half($HALF, order_key($ISHA, $_)) && $ieverything =~ /\Q@{[ pin_id($_) ]}\E/ } keys %PIN], [],
          'pwcin build: no candidate after the stop is named, read or run');
($mo, $mrc) = tool('--corpus', 'pwcin', 'manifest', '--dir', $ID);
is($mrc, 0, 'pwcin manifest: exit 0');
like($mo, qr/^# kind: scripts that refer to input: /m, 'pwcin manifest: the header names the kind');
like($mo, qr/^pwcin\/\d{5}-c\d+-ann-ch-\d\t[0-9a-f]{64}\t[0-9a-f]{64}\t0$/m, 'pwcin manifest: its own area, names and digests');
write_file("$ROOT/baselines/pwcin-corpus.tsv", $mo);
($vo, $vrc) = tool('--corpus', 'pwcin', 'verify', '--dir', $ID);
is($vrc, 0, 'pwcin verify: the build matches its manifest') or diag($vo);
write_file("$ROOT/baselines/pwcin-causes.tsv", $HEAD);
write_file("$ROOT/baselines/pwcin-history.tsv", "# pwcin-history.tsv (test)\n# date\tsha\tgen\tsame\ttotal\tby-area\n");
($ro, $rrc) = tool('--corpus', 'pwcin', 'run', '--dir', $ID, '--pcl', $FAKE, '--timeout', 10, '--outdir', "$TMP/pwcin-out");
like($ro, qr/^PWC-IN: $IS1 of $IS1 identical to perl \(100\.0 %\) -- \S+ gen v2-TEST$/m, 'pwcin run: the PWC-IN line, no arguments and an empty STDIN on both sides');
is($rrc, 0, 'pwcin run: exit 0');
}   # SKIP: the pwcin build / run rows

# =========================================================================
# THE FRESH DRAW OF THE FIRST KIND (s554d, #6881): `--corpus pwcz` -- the
# scripts whose only word of the filter's list is `$0`, both sides started
# under ONE script name (the runner's --as).
# =========================================================================
for my $t ([undef, q{print "usage: $0 N\n";}], [undef, q{(my $n = $0) =~ s/x//; print $0;}], ['time', q{print $0, time;}],
           ['ARGV', q{@ARGV or die "usage: $0 N\n";}], ['unrefused', q{print "x";}], ['$$', q{print $$, $0;}]) {
    is(name_kind_refusal($t->[1]), $t->[0], 'the $0 kind: ' . ($t->[0] // 'IN') . " -- $t->[1]");
}
{
    my ($z, $in) = (corpus('pwcz'), corpus('pwcin'));
    is_deeply([sort grep { ref $z->{$_} ? $z->{$_} != ($in->{$_} // 0) : $z->{$_} ne ($in->{$_} // '') } keys %$z],
              [sort qw(name label area dir_fn half static as seen_in kind manifest causes history outdir title)],
              'pwcz: pwcin\'s descriptor but for its names, its kind and the one script name');
    is_deeply($z->{half}, $in->{half}, 'pwcz: the same half A (a copy)');
    local $ENV{PCL_PWCZ_DIR} = "$TMP/pwcz-elsewhere/";
    is(PCLPaths::pwcz_dir(), "$TMP/pwcz-elsewhere", 'pwcz_dir: $PCL_PWCZ_DIR wins');
    local $ENV{PCL_PWCZ_DIR} = '';
    local $ENV{PCL_CACHE_DIR} = "$TMP/cache";
    is(PCLPaths::pwcz_dir(), "$TMP/cache/pwcz", 'pwcz_dir: else beside the module cache');
}
# The runner's --as by itself, unconfined: `$0` and __FILE__ are the one name, perl's side and the command's.
write_file("$TMP/as/corpus/a/names-itself.pl", qq{print "\$0 ", __FILE__, "\\n";\n});
($ro, $rrc) = smoke('--corpus', "$TMP/as/corpus", '--bless-expect');
like($ro, qr/^REFUSED a\/names-itself/m, 'the runner without --as: a program that prints $0 is refused');
($ro, $rrc) = smoke('--corpus', "$TMP/as/corpus", '--bless-expect', '--as', 'prog.pl');
is(slurp("$TMP/as/corpus/a/names-itself.expect"), "prog.pl prog.pl\n", 'the runner: --as starts it as prog.pl, with no path') or diag($ro);
($ro, $rrc) = smoke('--corpus', "$TMP/as/corpus", '--verify-with-perl', '--as', 'prog.pl', '--outdir', "$TMP/as/out");
is($rrc, 0, 'the runner: --as holds in --verify-with-perl') or diag($ro);
($ro, $rrc) = smoke('--corpus', "$TMP/as/corpus", '--as', 'prog.pl', '--pcl', $FAKE, '--baseline', 'none', '--outdir', "$TMP/as/out");
like($ro, qr/: 1 of 1 identical to perl/, 'the runner: --as starts the command under test the same way') or diag($ro);
for my $bad (['--as', '../x.pl'], ['--as', 'prog.pl', '--layout', 'dist']) {
    ($ro, $rrc) = smoke('--corpus', "$TMP/as/corpus", @$bad);
    is($rrc, 2, "the runner: @$bad is refused");
}
my $ZSRC = "$TMP/pwcz-src/perlweeklychallenge-club";
my %PZ = (
    'challenge-001/ann/perl/ch-1.pl' => [admitted => qq{print "usage: \$0 N\\n";\n}],
    'challenge-002/ann/perl/ch-1.pl' => [seen     => qq{print "seen \$0\\n";\n}],
    'challenge-001/ben/perl/ch-1.pl' => [where    => qq{use Cwd; print "\$0 ", getcwd(), "\\n";\n}],
    'challenge-001/cy/perl/ch-1.pl'  => [static   => qq{print \$0, time, "\\n";\n}],
);
write_file("$ZSRC/$_", $PZ{$_}[1]) for keys %PZ;
git_in($ZSRC, 'init', '-q', $ZSRC);
git_in($ZSRC, 'config', 'uploadpack.allowAnySHA1InWant', 'true');
git_in($ZSRC, 'config', 'uploadpack.allowFilter', 'true');
my $ZSHA;
for my $try (1 .. 400) {
    write_file("$ZSRC/README.md", "attempt $try\n");
    git_in($ZSRC, 'add', '-A');
    git_in($ZSRC, 'commit', '-q', '-m', "synthetic $try");
    (my $sha = git_in($ZSRC, 'rev-parse', 'HEAD')) =~ s/\s+//g;
    next if grep { !in_half($HALF, order_key($sha, $_)) } keys %PZ;
    $ZSHA = $sha;
    last;
}
ok($ZSHA, 'pwcz: a synthetic commit with every candidate in half A') or BAIL_OUT('no such order in 400 commits');
my %ZID = do { my $n = 0; map { ($PZ{$_}[0] => pwc_program_id(++$n, pwc_candidate($_))) } sort { order_key($ZSHA, $a) cmp order_key($ZSHA, $b) } keys %PZ };
SKIP: {
skip 'bubblewrap is not available: the pwcz build / run rows are skipped (the descriptor confines)', 1 if !$CAN_CONFINE;
local $ENV{PCL_PWC_DIR} = "$TMP/pwcz-src-home";
my $ZD = "$TMP/pwcz-dir";
my $z64 = '0' x 64;
write_file("$ROOT/baselines/pwcin-corpus.tsv", "# commit: $ZSHA\npwcin/$ZID{seen}\t$z64\t$z64\t0\n");   # an earlier sample that names one
($bo, $brc) = tool('--corpus', 'pwcz', 'build', '--dir', $ZD, '--repo', "file://$ZSRC", '--commit', $ZSHA);
is($brc, 0, 'pwcz build: exit 0') or diag($bo);
is_deeply([map { m{/([^/]+)\.pl$} } glob("$ZD/corpus/pwcz/*.pl")], [$ZID{admitted}], 'pwcz build: the program that only names $0 is admitted');
is(slurp("$ZD/corpus/pwcz/$ZID{admitted}.expect"), "usage: prog.pl N\n", 'pwcz build: its expectation holds the one script name');
my %zw = map { my @f = split /\t/; ($f[1] => [@f[2, 3]]) } grep { !/^#/ } split /\n/, slurp("$ZD/WALK.tsv");
is_deeply($zw{ $ZID{seen} }, ['static', 'seen'], 'pwcz build: a candidate an earlier sample names is refused as seen');
is_deeply($zw{ $ZID{static} }, ['static', 'time'], 'pwcz build: another word of the list refuses, counted by it');
is($zw{ $ZID{where} }[0], 'refused', 'pwcz build: a program that prints its directory is refused');
my $zinfo = slurp("$ZD/BUILD-INFO");
like($zinfo, qr/^seen\t1 \(/m, 'pwcz build: BUILD-INFO counts the seen ones');
like($zinfo, qr/^refused-by-kind\tpath-dependent=1$/m, 'pwcz build: ... as path-dependent, by the copy in another directory');
($mo, $mrc) = tool('--corpus', 'pwcz', 'manifest', '--dir', $ZD);
write_file("$ROOT/baselines/pwcz-corpus.tsv", $mo);
($vo, $vrc) = tool('--corpus', 'pwcz', 'verify', '--dir', $ZD);
is($vrc, 0, 'pwcz verify: the build matches its manifest') or diag($vo);
write_file("$ROOT/baselines/pwcz-causes.tsv", $HEAD);
write_file("$ROOT/baselines/pwcz-history.tsv", "# date\tsha\tgen\tsame\ttotal\tby-area\n");
($ro, $rrc) = tool('--corpus', 'pwcz', 'run', '--dir', $ZD, '--pcl', $FAKE, '--timeout', 10, '--outdir', "$TMP/pwcz-out");
like($ro, qr/^PWC-Z: 1 of 1 identical to perl \(100\.0 %\) -- \S+ gen v2-TEST$/m, 'pwcz run: the PWC-Z line, both sides started under the one name') or diag($ro);
# A stand-in that starts the program by its path answers another $0: the number sees it, and so does the reducer's oracle.
my $ZPATH = "$TMP/fake-path-pcl";
write_file($ZPATH, qq{#!/usr/bin/env perl\nuse Cwd; my (\$p, \@a) = \@ARGV; \$p = getcwd() . "/\$p" if \$p !~ m[^/]; exec \$^X, \$p, \@a;\n});
chmod 0755, $ZPATH;
($ro, $rrc) = tool('--corpus', 'pwcz', 'run', '--dir', $ZD, '--pcl', $ZPATH, '--timeout', 10, '--outdir', "$TMP/pwcz-out2");
like($ro, qr/^PWC-Z: 0 of 1 identical/m, 'pwcz run: another $0 is a difference');
($ro, $rrc) = tool('--corpus', 'pwcz', 'reduce', '--dir', $ZD, '--pcl', $ZPATH, '--outdir', "$TMP/pwcz-out2");
like($ro, qr/^\Q$ZID{admitted}\E CONVERGED SILENT: /m, 'pwcz reduce: a candidate starts under the one name too') or diag($ro);
}   # SKIP: the pwcz build / run rows

# =========================================================================
# THE FRESH DRAW BEHIND THE AUTHOR CAP (s556d, #8458): `--corpus pwcb` -- pwc's
# kind, a program an earlier sample names refused by name before the cap, two
# per author of its own.
# =========================================================================
{
    my ($b, $a) = (corpus('pwcb'), corpus('pwc'));
    is_deeply([sort grep { ref $b->{$_} ? $b->{$_} != ($a->{$_} // 0) : $b->{$_} ne ($a->{$_} // '') } keys %$b],
              [sort qw(name label area dir_fn clone_dir_fn half sample cap seen_in seen_first manifest causes history outdir title)],
              'pwcb: pwc\'s descriptor but for its names, the seen refusal and the cap');
    is_deeply([@$b{qw(label sample cap static)}, $b->{half}, $b->{seen_in}],
              ['PWC-A2', 300, 2, \&static_refusal, $a->{half}, [qw(pwc pwcin pwcz pwcfed)]], 'pwcb: 300 at two per author, the first sample\'s kind and half, four earlier samples');
    local $ENV{PCL_PWCB_DIR} = "$TMP/pwcb-elsewhere/";
    is(PCLPaths::pwcb_dir(), "$TMP/pwcb-elsewhere", 'pwcb_dir: $PCL_PWCB_DIR wins');
    local $ENV{PCL_PWCB_DIR} = '';
    local $ENV{PCL_CACHE_DIR} = "$TMP/cache";
    is(PCLPaths::pwcb_dir(), "$TMP/cache/pwcb", 'pwcb_dir: else beside the module cache');
    my @read;
    my @c = map { { author => 'a', ($_ == 1 || $_ == 4 ? (by_name => 'seen') : ()) } } 0 .. 4;
    my ($j, $dec, $pend) = plan_chunk(\@c, 0, {}, 0, 9, 2, sub { push @read, $_[0]; return undef });
    is_deeply([$j, $dec, $pend, scalar @read], [3, [[1, 'static', 'seen']], [0, 2], 2], 'plan_chunk: a candidate refused by name is not read and uses up no place of its author');
    ($j, $dec) = plan_chunk(\@c, 3, { a => 2 }, 2, 9, 2, sub { die });
    is_deeply($dec, [[3, 'author-cap', ''], [4, 'static', 'seen']], 'plan_chunk: ... and is asked before the author cap');
}
my $BSRC = "$TMP/pwcb-src/perlweeklychallenge-club";
my %PB = map { ("challenge-00$_/ann/perl/ch-1.pl" => qq{print "program $_\\n";\n}) } 1 .. 5;
$PB{'challenge-001/ben/perl/ch-1.pl'} = qq{print "in: \@ARGV\\n";\n};
write_file("$BSRC/$_", $PB{$_}) for keys %PB;
git_in($BSRC, 'init', '-q', $BSRC);
git_in($BSRC, 'config', 'uploadpack.allowAnySHA1InWant', 'true');
git_in($BSRC, 'config', 'uploadpack.allowFilter', 'true');
my $BSHA;
for my $try (1 .. 2000) {
    write_file("$BSRC/README.md", "attempt $try\n");
    git_in($BSRC, 'add', '-A');
    git_in($BSRC, 'commit', '-q', '-m', "synthetic $try");
    (my $sha = git_in($BSRC, 'rev-parse', 'HEAD')) =~ s/\s+//g;
    next if grep { !in_half($HALF, order_key($sha, $_)) } keys %PB;
    $BSHA = $sha;
    last;
}
ok($BSHA, 'pwcb: a synthetic commit with every candidate in half A') or BAIL_OUT('no such order in 2000 commits');
SKIP: {
skip 'bubblewrap is not available: the pwcb build / run rows are skipped (the descriptor confines)', 1 if !$CAN_CONFINE;
local $ENV{PCL_PWC_DIR} = "$TMP/pwcb-src-home";
my $BD = "$TMP/pwcb-dir";
my $z64 = '0' x 64;
my ($pos, $ben, @ann) = (0);
for my $p (sort { order_key($BSHA, $a) cmp order_key($BSHA, $b) } keys %PB) {
    my $id = pwc_program_id(++$pos, pwc_candidate($p));
    if ($p =~ /ben/) { $ben = $id } else { push @ann, $id }
}
# ann's first is in pwc, the last (behind the cap) in pwcin; the manifests other rows wrote are put back below
my %was = map { ($_ => (-e $_ ? slurp($_) : undef)) } map { "$ROOT/baselines/$_-corpus.tsv" } qw(pwc pwcin pwcz pwcfed);
write_file("$ROOT/baselines/pwc-corpus.tsv", "# commit: $BSHA\npwc/$ann[0]\t$z64\t$z64\t0\n");
write_file("$ROOT/baselines/pwcin-corpus.tsv", "# commit: $BSHA\npwcin/$ann[4]\t$z64\t$z64\t0\n");
write_file("$ROOT/baselines/$_-corpus.tsv", "# commit: $BSHA\n") for qw(pwcz pwcfed);
($bo, $brc) = tool('--corpus', 'pwcb', 'build', '--dir', $BD, '--repo', "file://$BSRC", '--commit', $BSHA);
is($brc, 0, 'pwcb build: exit 0') or diag($bo);
my %bw = map { my @f = split /\t/, $_, -1; ($f[1] => "$f[2] $f[3]") } grep { !/^#/ } split /\n/, slurp("$BD/WALK.tsv");
is_deeply(\%bw, { $ann[0] => 'static seen', $ann[1] => 'admitted ', $ann[2] => 'admitted ', $ann[3] => 'author-cap ', $ann[4] => 'static seen', $ben => 'static ARGV' },
          'pwcb build: the seen ones by name (one of them behind the cap), then two of the author, then the cap; another kind is refused by its word');
like(slurp("$BD/BUILD-INFO"), qr/^seen\t2 \(candidates an earlier sample names: pwc pwcin pwcz pwcfed\)$/m, 'pwcb build: BUILD-INFO counts the seen ones');
($mo, $mrc) = tool('--corpus', 'pwcb', 'manifest', '--dir', $BD);
write_file("$ROOT/baselines/pwcb-corpus.tsv", $mo);
write_file("$ROOT/baselines/pwcb-causes.tsv", $HEAD);
write_file("$ROOT/baselines/pwcb-history.tsv", "# date\tsha\tgen\tsame\ttotal\tby-area\n");
($ro, $rrc) = tool('--corpus', 'pwcb', 'run', '--dir', $BD, '--pcl', $FAKE, '--timeout', 10, '--outdir', "$TMP/pwcb-out");
like($ro, qr/^PWC-A2: 2 of 2 identical to perl \(100\.0 %\) -- \S+ gen v2-TEST$/m, 'pwcb run: the PWC-A2 line') or diag($ro);
for my $m (keys %was) { if (defined $was{$m}) { write_file($m, $was{$m}) } else { unlink $m } }
}   # SKIP: the pwcb build / run rows

# =========================================================================
# THE FED DRAW OF THE SECOND KIND (s554d, #6881): `--corpus pwcfed` -- pwcin's
# kind, each program given the first of five fixed input vectors it reads.
# =========================================================================
is_deeply([map { [scalar @{ $_->{args} }, "@{ $_->{args} }", $_->{stdin}] } @INPUT_VECTORS],
          [[8, '3 1 4 1 5 9 2 6', "3 1 4 1 5 9 2 6\n"], [1, '5', "5\n"], [3, 'perl weekly challenge', "perl weekly challenge\n"],
           [0, '', "3 1 4 1 5 9 2 6\nperl weekly challenge\n5\n"], [1, '10 20 30', '']], 'pwcfed: the five vectors as ruled');
{
    my ($z, $in) = (corpus('pwcfed'), corpus('pwcin'));
    is_deeply([sort grep { ref $z->{$_} ? $z->{$_} != ($in->{$_} // 0) : $z->{$_} ne ($in->{$_} // '') } keys %$z],
              [sort qw(name label area dir_fn half vectors seen_in apart kind manifest causes history outdir title)],
              'pwcfed: pwcin\'s descriptor but for its names and the input vectors');
    local $ENV{PCL_PWCFED_DIR} = "$TMP/pwcfed-elsewhere/";
    is(PCLPaths::pwcfed_dir(), "$TMP/pwcfed-elsewhere", 'pwcfed_dir: $PCL_PWCFED_DIR wins');
    local $ENV{PCL_PWCFED_DIR} = '';
    local $ENV{PCL_CACHE_DIR} = "$TMP/cache";
    is(PCLPaths::pwcfed_dir(), "$TMP/cache/pwcfed", 'pwcfed_dir: else beside the module cache');
}
my $FSRC = "$TMP/pwcfed-src/perlweeklychallenge-club";
my $NEEDS = q{@ARGV or die "input, please\n"; };
my %PF = (    # role => the vector or the reason, program
    'challenge-001/ann/perl/ch-1.pl' => [V1  => $NEEDS . q{print scalar(@ARGV), " args\n";}],
    'challenge-002/ann/perl/ch-1.pl' => [V2  => $NEEDS . q{@ARGV == 1 or die "one\n"; print "$ARGV[0]:", scalar(<STDIN>);}],
    'challenge-003/ann/perl/ch-1.pl' => [V3  => $NEEDS . q{$ARGV[0] =~ /^[a-z]/ or die "a word\n"; print "word $ARGV[0]\n";}],
    'challenge-001/ben/perl/ch-1.pl' => [V4  => q{my @l = <STDIN>; print @l > 1 ? scalar(@l) . " lines\n" : "default\n";}],
    'challenge-002/ben/perl/ch-1.pl' => [V5  => $NEEDS . q{$ARGV[0] =~ / / or die "a list\n"; print "list $ARGV[0]\n";}],
    'challenge-001/cy/perl/ch-1.pl'  => ['input-unread'  => q{print "always the same\n"; my $n = @ARGV;}],
    'challenge-002/cy/perl/ch-1.pl'  => ['perl-fails'    => $NEEDS . q{die "never\n";}],
    'challenge-001/dee/perl/ch-1.pl' => ['v1-as-no-input' => q{die "short\n" if @ARGV == 1; print "same\n";}],
    'challenge-002/dee/perl/ch-1.pl' => [static => q{print scalar(@ARGV), time, "\n";}],
);
write_file("$FSRC/$_", "$PF{$_}[1]\n") for keys %PF;
git_in($FSRC, 'init', '-q', $FSRC);
git_in($FSRC, 'config', 'uploadpack.allowAnySHA1InWant', 'true');
git_in($FSRC, 'config', 'uploadpack.allowFilter', 'true');
my $FSHA;
for my $try (1 .. 8000) {
    write_file("$FSRC/README.md", "attempt $try\n");
    git_in($FSRC, 'add', '-A');
    git_in($FSRC, 'commit', '-q', '-m', "synthetic $try");
    (my $sha = git_in($FSRC, 'rev-parse', 'HEAD')) =~ s/\s+//g;
    next if grep { !in_half($HALF, order_key($sha, $_)) } keys %PF;
    $FSHA = $sha;
    last;
}
ok($FSHA, 'pwcfed: a synthetic commit with every candidate in half A') or BAIL_OUT('no such order in 8000 commits');
my %FID = do { my $n = 0; map { ($PF{$_}[0] => pwc_program_id(++$n, pwc_candidate($_))) } sort { order_key($FSHA, $a) cmp order_key($FSHA, $b) } keys %PF };
SKIP: {
skip 'bubblewrap is not available: the pwcfed build / run rows are skipped (the descriptor confines)', 1 if !$CAN_CONFINE;
local $ENV{PCL_PWC_DIR} = "$TMP/pwcfed-src-home";
my $FD = "$TMP/pwcfed-dir";
my $z64 = '0' x 64;
write_file("$ROOT/baselines/pwcin-corpus.tsv", "# commit: $FSHA\npwcin/$FID{V4}\t$z64\t$z64\t0\n");   # pwcin ran this one with no input
($bo, $brc) = tool('--corpus', 'pwcfed', 'build', '--dir', $FD, '--repo', "file://$FSRC", '--commit', $FSHA);
is($brc, 0, 'pwcfed build: exit 0') or diag($bo);
my @fwalk = map { [split /\t/] } grep { !/^#/ } split /\n/, slurp("$FD/WALK.tsv");
my %fw = map { ($_->[1] => $_) } @fwalk;
is(join(' ', @{ $fw{ $FID{$_} } }[2, 3]), "admitted $_", "pwcfed build: the first vector the program reads is $_") for map { "V$_" } 1 .. 5;
my $finfo = slurp("$FD/BUILD-INFO");
like($finfo, qr/^refused-by-kind\tinput-unread=1, perl-fails=1, v1-as-no-input=1$/m, 'pwcfed build: a refusal is V1\'s reason, or input-unread when every vector gave the no-input output');
like($finfo, qr/^admitted-by-vector\tV1=1, V2=1, V3=1, V4=1, V5=1$/m, 'pwcfed build: BUILD-INFO counts the vectors');
like($finfo, qr/^also-in-pwcin\t1$/m, 'pwcfed build: ... and the programs pwcin holds too, which are NOT refused');
is(slurp("$FD/corpus/pwcfed/$FID{V2}.expect"), "5:5\n", 'pwcfed build: the expectation is perl\'s under the arguments and the STDIN file of the vector');
is_deeply([grep { /\.(?:args|stdin)$/ } glob("$FD/refused/*")], [], 'pwcfed build: a refused program keeps no input files');
($mo, $mrc) = tool('--corpus', 'pwcfed', 'manifest', '--dir', $FD);
like($mo, qr/^pwcfed\/\Q$FID{V3}\E\t[0-9a-f]{64}\t[0-9a-f]{64}\t0\tV3$/m, 'pwcfed manifest: the vector is the fifth column');
write_file("$ROOT/baselines/pwcfed-corpus.tsv", $mo);
($vo, $vrc) = tool('--corpus', 'pwcfed', 'verify', '--dir', $FD);
is($vrc, 0, 'pwcfed verify: the build matches its manifest') or diag($vo);
write_file("$FD/corpus/pwcfed/$FID{V3}.args", "5\n");
($vo, $vrc) = tool('--corpus', 'pwcfed', 'verify', '--dir', $FD);
like($vo, qr/^CHANGED pwcfed\/\Q$FID{V3}\E input \(no vector of the rule, the manifest says V3\)$/m, 'pwcfed verify: a changed input is named');
write_file("$FD/corpus/pwcfed/$FID{V3}.args", "perl\nweekly\nchallenge\n");
($bo, $brc) = tool('--corpus', 'pwcfed', 'build', '--dir', "$FD-2", '--repo', "file://$FSRC", '--commit', $FSHA);
is($brc, 0, 'pwcfed build: a rebuild gives each program the manifest\'s vector and verifies') or diag($bo);
write_file("$ROOT/baselines/pwcfed-causes.tsv", $HEAD);
write_file("$ROOT/baselines/pwcfed-history.tsv", "# date\tsha\tgen\tsame\ttotal\tby-area\n");
($ro, $rrc) = tool('--corpus', 'pwcfed', 'run', '--dir', $FD, '--pcl', $FAKE, '--timeout', 10, '--outdir', "$TMP/pwcfed-out");
like($ro, qr/^PWC-FED: 5 of 5 identical to perl \(100\.0 %\) -- \S+ gen v2-TEST\nalso-in-pwcin: 1 of 1\nnot-in-pwcin: 4 of 4$/m,
     'pwcfed run: both sides get the vector; the programs pwcin holds too are counted apart') or diag($ro);
# A stand-in that drops the last argument: the programs whose answer needs it differ, and the reducer sees the input too.
my $FDROP = "$TMP/fake-drop-pcl";
write_file($FDROP, qq{#!/usr/bin/env perl\nmy (\$p, \@a) = \@ARGV; pop \@a if \@a > 3; exec \$^X, \$p, \@a;\n});
chmod 0755, $FDROP;
($ro, $rrc) = tool('--corpus', 'pwcfed', 'run', '--dir', $FD, '--pcl', $FDROP, '--timeout', 10, '--outdir', "$TMP/pwcfed-out2");
like($ro, qr/^PWC-FED: 4 of 5 identical/m, 'pwcfed run: an argument lost is a difference');
($ro, $rrc) = tool('--corpus', 'pwcfed', 'reduce', '--dir', $FD, '--pcl', $FDROP, '--outdir', "$TMP/pwcfed-out2");
like($ro, qr/^\Q$FID{V1}\E CONVERGED SILENT: /m, 'pwcfed reduce: a candidate runs with the program\'s vector') or diag($ro);
}   # SKIP: the pwcfed build / run rows

# =========================================================================
# THE THIRD KIND (s547a): `--corpus cpanr` -- a random sample of pure-Perl
# CPAN DISTRIBUTIONS' own tests.  NO NETWORK: a synthetic CPAN mirror under
# $TMP (file://), its frame and its tarballs written HERE by Archive::Tar,
# every distribution our own.  The rule of the draw is PCLRosetta's clauses 1-8.
# =========================================================================
require Archive::Tar;
require IO::Compress::Gzip;
my $CPANR = corpus('cpanr');
is_deeply([@$CPANR{qw(label area select layout sample walk_max cap file_cap admit_timeout confine salt)}],
          ['CPAN-R', 'cpanr', 'dists', 'dist', 150, 1500, 2, 20, 60, 1, 'cpanr-s547'],
          'cpanr: the descriptor carries the rule\'s numbers (150 or 1,500 walked, two per author, 20 files, 60 s, confined)');
is_deeply($CPANR->{half}, corpus('pwc')->{half}, 'cpanr: half A is the first hex digits 0-7, as the earlier samples\'');
{
    local $ENV{PCL_CPANR_DIR} = "$TMP/cpanr-elsewhere/";
    is(PCLPaths::cpanr_dir(), "$TMP/cpanr-elsewhere", 'cpanr_dir: $PCL_CPANR_DIR wins');
    local $ENV{PCL_CPANR_DIR} = '';
    local $ENV{PCL_CACHE_DIR} = "$TMP/cache";
    is(PCLPaths::cpanr_dir(), "$TMP/cache/cpanr", 'cpanr_dir: else beside the module cache');
}

# ---------------------------------------------------- clause 1: THE NAME
my %NAMEOF = ('A/AU/AUTHOR/Foo-Bar-1.23.tar.gz' => 'Foo-Bar', 'A/AU/AUTHOR/Foo-Bar-v1.2.3.tgz' => 'Foo-Bar',
              'A/AU/AUTHOR/Foo-0.01_02-TRIAL.zip' => 'Foo', 'A/AU/AUTHOR/sub/dir/Baz-2.0b.tar.bz2' => 'Baz',
              'A/AU/AUTHOR/Acme-2zicon-0.4.tar.gz' => 'Acme-2zicon', 'A/AU/AUTHOR/YARN.tar.gz' => 'YARN',
              'A/AU/AUTHOR/Single.pm.gz' => 'Single', 'A/AU/AUTHOR/Mixed-Case-1.0a.tar.gz' => 'Mixed-Case');
is(cpan_dist_name($_), $NAMEOF{$_}, "name: $_ -> $NAMEOF{$_}") for sort keys %NAMEOF;
ok(!eval { cpan_dist_name('A/AU/AUTHOR/Foo-1.0.rar'); 1 }, 'name: a suffix the rule does not know dies (rule 12), never a guess');
is(cpan_author('A/AU/AUTHOR/sub/Foo-1.0.tar.gz'), 'AUTHOR', 'author: the third component of the path');
my ($fn) = cpanr_frame("Line-Count: 5\nLast-Updated: then\n\n"
    . "Tie::A 1 X/XX/XLOW/Tie-1.0.tar.gz\nTie::A2 1 X/XX/XLOW/Tie-1.0.tar.gz\nTie::B 1 Y/YY/YHIGH/Tie-2.0.tar.gz\n"
    . "Eq::A 1 A/AA/AFIRST/Eq-1.0.tar.gz\nEq::B 1 B/BB/BSECOND/Eq-0.5.tar.gz\n");
is_deeply([@{ $fn->{Tie} }{qw(path packages paths)}], ['X/XX/XLOW/Tie-1.0.tar.gz', 2, 2], 'name: under two paths the one with the MOST package lines');
is($fn->{Eq}{path}, 'B/BB/BSECOND/Eq-0.5.tar.gz', 'name: a tie of package lines goes to the GREATER path in string order');
is($fn->{Tie}{author}, 'XLOW', 'name: the candidate\'s author directory is its chosen path\'s');
write_file("$TMP/board.tsv", "# a board list\nAlgorithm-Diff-1.201-0\tx\ncpan-tests/modules/Text-CSV-2.04\tx\nYAML-PP-v0.39.0-0\tx\nTry-Tiny-0.31-0\tx\n");
is_deeply([sort keys %{ board_dist_names("$TMP/board.tsv") }], [qw(Algorithm-Diff Text-CSV Try-Tiny YAML-PP)],
          'board: the board list\'s build directories and paths read as names (the CPAN shell\'s -N off, then the version)');
is_deeply([cpanr_dist_reason({ 'perl-fails' => 1, 'skip-all' => 2 }), cpanr_dist_reason({ 'skip-all' => 1, nondeterministic => 1 }),
           cpanr_dist_reason({ timeout => 3, 'perl-fails' => 3 })], ['skip-all', 'nondeterministic', 'perl-fails'],
          'dist reason: the most frequent file reason; a tie by the order clause 6 lists them');

# ------------------------------------------- the synthetic distributions
sub meta_json {
    my ($name, $req) = @_;
    return JSON::PP->new->canonical->encode({ abstract => 'x', author => ['x'], dynamic_config => 0, generated_by => 'hand',
        license => ['perl_5'], 'meta-spec' => { version => 2 }, name => $name, release_status => 'stable', version => '1.0',
        prereqs => { runtime => { requires => { strict => 0, %{ $req || {} } } } } });
}
sub ok_t { my ($n, @extra) = @_; return join('', "use strict;\n", @extra, qq{print "1..1\\nok 1 - $n\\n";\n}) }
# (AMENDMENT 1: a `#!perl -T` file runs with -T -- perl dies at once without it -- and prints ${^TAINT};
#  a `#!/usr/bin/perl -w` file gets no switch: perl applies -w itself and prints $^W)
my $T_TAINT = q{#!perl -T} . "\n" . q{use strict; print "1..1\nok 1 - taint ${^TAINT}\n";} . "\n";
my $T_WARN  = q{#!/usr/bin/perl -w} . "\n" . q{use strict; print "1..1\nok 1 - warn $^W\n";} . "\n";
# A distribution: name, files (rel => text), how its archive is made.
sub dist_files {
    my ($name, %f) = @_;
    (my $mod = $name) =~ s/-/::/g;
    (my $pm = "lib/$name.pm") =~ s{-}{/}g;
    return ('META.json' => meta_json($name), $pm => "package $mod;\nsub v { 'v1' }\n1;\n", 't/00-ok.t' => ok_t($name), %f);
}
sub synth_tar {
    my ($path, $top, $files, @links) = @_;
    my $t = Archive::Tar->new;
    $t->add_data(length $top ? "$top/$_" : $_, $files->{$_}) for sort keys %$files;
    $t->add_data("$top/$_->[0]", '', { type => Archive::Tar::Constant::SYMLINK(), linkname => $_->[1] }) for @links;
    make_path($path =~ s{/[^/]+\z}{}r);
    $t->write($path, Archive::Tar::Constant::COMPRESS_GZIP()) or die $t->error;
}
my $SALT = $CPANR->{salt};
sub ckey { return Digest::SHA::sha256_hex("$SALT:$_[0]") }
# A name for ROLE that lands in the half asked for (the order is a hash: search a letter suffix).
sub half_name {
    my ($base, $want_a) = @_;
    for my $s ('', 'A' .. 'Z') { my $n = "$base$s"; return $n if (in_half($CPANR->{half}, ckey($n)) ? 1 : 0) == $want_a }
    die "no name for $base in the half";
}
ok(in_half($CPANR->{half}, ckey('perl')) && in_half($CPANR->{half}, ckey('Try-Tiny')), 'the order: `perl` and Try-Tiny fall in half A (their rows below)');
my $MIR = "$TMP/cpan-mirror";
my (@PKG, %ROLE, %KIND_TREE);
# role => [name, author, files-or-undef (no tarball), packages, extra links]
my $FILES_NAME = half_name(q(Synth-Files), 1);
(my $FILES_MOD = $FILES_NAME) =~ s{-}{::}g;
my %SPEC = (
    board     => ['Try-Tiny', 'ETHER', undef],
    perlcore  => ['perl', 'SHAY', undef],
    fetch     => [half_name('Synth-Gone', 1), 'GONE', undef],
    unpack    => [half_name('Synth-Evil', 1), 'EVIL', 'dotdot'],
    unpacklnk => [half_name('Synth-Link', 1), 'LINKY', 'link'],
    xs        => [half_name('Synth-Xs', 1), 'XSA', { 'Xs.xs' => "/* xs */\n" }],
    ctest     => [half_name('Synth-Ctest', 1), 'CTEST', { 't/helper.c' => "/* a C file inside t/ is not xs */\n", 't/01-taint.t' => $T_TAINT }],
    nolib     => [half_name('Synth-Nolib', 1), 'NOLIB', 'nolib'],
    notests   => [half_name('Synth-Notests', 1), 'NOTESTS', 'notests'],
    ships     => [half_name('Synth-Ships', 1), 'SHIPS', { 'lib/List/Util.pm' => "package List::Util; 1;\n" }],
    nometa    => [half_name('Synth-Nometa', 1), 'NOMETA', 'nometa'],
    deps      => [half_name('Synth-Deps', 1), 'DEPS', { 'META.json' => meta_json('Synth-Deps', { 'Synth::Not::Core' => 0, Moo => '2.0' }) }],
    newperl   => [half_name('Synth-Newperl', 1), 'NEWPERL', { 'META.json' => meta_json('Synth-Newperl', { perl => '9.0' }) }],
    files     => [$FILES_NAME, q(FILES), {
                     't/lib/T/Helper.pm' => "package T::Helper; sub h { 'helped' } 1;\n",
                     't/00-ok.t'    => ok_t(q(lib), "use $FILES_MOD; use T::Helper; print q(# ), ${FILES_MOD}::v(), q( ), T::Helper::h(), qq{\\n};\n"),
                     't/01-fails.t' => qq{print "1..1\\nnot ok 1\\n"; exit 1;\n},
                     't/02-skip.t'  => qq{print "1..0 # SKIP nothing here\\n";\n},
                     't/03-rand.t'  => qq{print "1..1\\nok 1 # ", rand(), "\\n";\n},
                     't/04-where.t' => qq{print "1..1\\nok 1 # \$0\\n";\n},
                     't/05-slow.t'  => qq{sleep 30; print "1..1\\nok 1\\n";\n},
                     't/06-ok.t'    => ok_t('six'), 't/07-ok.t' => ok_t('seven') }],
    allbad    => [half_name('Synth-Allbad', 1), 'ALLBAD', { 't/00-ok.t' => qq{print "1..1\\nnot ok 1\\n"; exit 1;\n},
                     't/b.t' => qq{die "no\\n";\n}, 't/c.t' => qq{print "1..0 # SKIP\\n";\n} }],
    tiebad    => [half_name('Synth-Tiebad', 1), 'TIEBAD', { 't/00-ok.t' => qq{print "1..0 # SKIP\\n";\n},
                     't/b.t' => qq{print "1..1\\nok 1 # ", rand(), "\\n";\n} }],
    cap1      => [half_name('Synth-CapOne', 1), 'CAPPY', {}],
    cap2      => [half_name('Synth-CapTwo', 1), 'CAPPY', {}],
    cap3      => [half_name('Synth-CapThree', 1), 'CAPPY', {}],
    group     => [half_name('Synth-Group', 1), 'GROUP', { 't/00-ok.t' => qq{print "1..2\\nok 1\\nok 2\\n";\n},
                     't/b-diff.t' => qq{print "1..2\\nok 1\\nok 2 - b\\n";\n} }],
    tie       => [half_name('Synth-Tie', 1), 'TIEA', { 't/01-warn.t' => $T_WARN }],
    halfb1    => [half_name('Synth-Bee', 0), 'BEE', {}],
    halfb2    => [half_name('Synth-Bzz', 0), 'BZZ', {}],
);
for my $role (sort keys %SPEC) {
    my ($name, $author, $f) = @{ $SPEC{$role} };
    my $ver = $role eq 'perlcore' ? '5.40.0' : '1.0';
    my $path = sprintf('%s/%s/%s/%s-%s.tar.gz', substr($author, 0, 1), substr($author, 0, 2), $author, $name, $ver);
    $ROLE{$role} = { name => $name, path => $path, author => $author };
    push @PKG, map { [ "$name\::P$_", $path ] } 1 .. ($role eq 'tie' ? 2 : 1);
    next if !defined $f;
    my $top = "$name-$ver";
    my %files = ref $f ? dist_files($name, %$f) : dist_files($name);
    my @links;
    if (!ref $f) {
        if ($f eq 'dotdot')  { $files{'../escaped.txt'} = "x\n" }
        if ($f eq 'link')    { @links = (['lib/up', '../../outside']) }
        if ($f eq 'nolib')   { %files = ('META.json' => meta_json($name), 'Nolib.pm' => "package Nolib; 1;\n", 't/00-ok.t' => ok_t($name)) }
        if ($f eq 'notests') { delete $files{'t/00-ok.t'}; $files{'t/helper.pl'} = "1;\n"; $files{'xt/author.t'} = ok_t('xt') }
        if ($f eq 'nometa')  { delete $files{'META.json'} }
    }
    synth_tar("$MIR/authors/id/$path", $top, \%files, @links);
}
# the tie's other path: fewer package lines, and no tarball -- choosing it would be a `fetch`
push @PKG, [ "$ROLE{tie}{name}::Old", "T/TI/TIEB/$ROLE{tie}{name}-0.9.tar.gz" ];
my $FRAME_TEXT = "File:         02packages.details.txt\nLine-Count:   " . scalar(@PKG) . "\nLast-Updated: Sat, 05 Dec 2026 18:29:03 GMT\n\n"
               . join('', map { sprintf("%-40s %s %s\n", $_->[0], '1.0', $_->[1]) } sort { $a->[0] cmp $b->[0] } @PKG);
make_path("$MIR/modules");
IO::Compress::Gzip::gzip(\$FRAME_TEXT => "$MIR/modules/02packages.details.txt.gz") or die;
my @HB = map { $ROLE{$_}{name} } qw(halfb1 halfb2);

# ---------------------- clause 5 on the unpacked trees (no bwrap needed)
my %PLIB = ('List/Util.pm' => 1);
my %KWANT = (xs => ['xs', []], ctest => [undef, []], nolib => ['no-lib', []], notests => ['no-tests', []], ships => ['pcl-ships-it', []],
             nometa => ['no-meta', []], deps => ['non-core-dep', ['Moo', 'Synth::Not::Core']], newperl => ['non-core-dep', ['perl']],
             files => [undef, []]);
for my $role (sort keys %KWANT) {
    my ($root, $why) = cpanr_unpack("$MIR/authors/id/$ROLE{$role}{path}", "$TMP/kind-$role");
    is($why, undef, "kind: $role unpacks");
    is_deeply([cpanr_kind($root, pcl_lib => \%PLIB)], $KWANT{$role}, "kind: $role -> " . ($KWANT{$role}[0] // 'of the kind')
              . (@{ $KWANT{$role}[1] } ? " (@{ $KWANT{$role}[1] })" : ''));
}
is((cpanr_unpack("$MIR/authors/id/$ROLE{files}{path}", "$TMP/kind-files2"))[0], "$TMP/kind-files2/$ROLE{files}{name}-1.0",
   'unpack: the root is the archive\'s one top-level directory');
my (undef, $uw1) = cpanr_unpack("$MIR/authors/id/$ROLE{unpack}{path}", "$TMP/kind-evil");
like($uw1, qr/^unpack: an entry with an absolute path or a \.\. component: /, 'unpack: a .. entry refuses the whole archive');
ok(!-e "$TMP/escaped.txt" && !-e "$TMP/kind-evil/escaped.txt", 'unpack: and nothing of it was written, inside or outside');
my (undef, $uw2) = cpanr_unpack("$MIR/authors/id/$ROLE{unpacklnk}{path}", "$TMP/kind-link");
like($uw2, qr/^unpack: a link entry whose target has an absolute path or a \.\. component: /, 'unpack: a link whose target climbs out refuses the archive');
ok(!eval { cpanr_unpack("$MIR/authors/id/$ROLE{files}{path}", "$TMP/kind-files"); 1 }, 'unpack: into an existing directory dies (its own NEW empty directory)');
is(tree_digest("$TMP/kind-files/$ROLE{files}{name}-1.0"), tree_digest("$TMP/kind-files2/$ROLE{files}{name}-1.0"),
   'tree digest: two unpacks of one tarball digest alike (relative paths, contents)');

# ----------------------------------------------------- THE GROUP RULE
# The runner's dist layout, unconfined: one differing file makes its
# distribution differ; a test file without an expectation is not a program.
my $GD = "$TMP/group-corpus";
for my $g (['Gx-One', { 't/a.t' => ok_t('a'), 't/b-diff.t' => qq{print "1..2\\nok 1\\nok 2\\n";\n}, 't/c-unblessed.t' => qq{exit 1;\n} }],
           ['Gx-Two', { 't/a.t' => ok_t('two'), 't/t-taint.t' => $T_TAINT, 't/w.t' => $T_WARN }]) {
    my ($n, $f) = @$g;
    my %files = dist_files($n, %$f);
    write_file("$GD/cpanr/$n/$_", $files{$_}) for keys %files;
}
my $CFAKE = "$TMP/fake-pcl-dist";
write_file($CFAKE, <<'FAKE');
#!/usr/bin/env perl
# a stand-in for pcl in the dist layout: perl with the same -I flags; line 2 changed for a test file named *diff*
my $file = $ARGV[-1];
open my $ph, '-|', $^X, @ARGV or die "fake-pcl: $!\n";
my @lines = <$ph>;
close $ph;
my $st = $? >> 8;
$lines[1] = "NOT WHAT PERL SAID\n" if $file =~ /diff/ && @lines >= 2;
print @lines;
exit $st;
FAKE
chmod 0755, $CFAKE;
my ($go, $grc) = smoke('--corpus', $GD, '--layout', 'dist', '--bless-expect', map { "$GD/cpanr/$_" } 'Gx-One/t/a.t', 'Gx-One/t/b-diff.t',
                       'Gx-Two/t/a.t', 'Gx-Two/t/t-taint.t', 'Gx-Two/t/w.t');
is($grc, 0, 'dist layout: --bless-expect admits a distribution\'s test files by path') or diag($go);
like($go, qr{^blessed cpanr/Gx-One/t/a\.t }m, 'dist layout: a program is <area>/<Name>/t/<file>');
ok(-f "$GD/cpanr/Gx-One/t/a.t.expect" && !-e "$GD/cpanr/Gx-One/t/c-unblessed.t.expect", 'dist layout: the expectation beside the test file');
is(slurp("$GD/cpanr/Gx-Two/t/t-taint.t.expect"), "1..1\nok 1 - taint 1\n",
   'AMENDMENT 1: a `#!perl -T` test file is admitted -- perl ran it with -T, as `make test` does');
is(slurp("$GD/cpanr/Gx-Two/t/w.t.expect"), "1..1\nok 1 - warn 1\n", 'AMENDMENT 1: a `#!/usr/bin/perl -w` file: perl applies -w itself');
is_deeply([PCLEveryday::dist_command(['PCL'], '/copy', 't/t-taint.t', "$GD/cpanr/Gx-Two")], ['PCL', '-T', '-I/copy/lib', '/copy/t/t-taint.t'],
          'AMENDMENT 1: the command of a `#!perl -T` file carries -T first, PCL\'s as perl\'s (dist_command, the ONE rule)');
is_deeply([PCLEveryday::dist_command(['PCL'], '/copy', 't/w.t', "$GD/cpanr/Gx-Two")], ['PCL', '-I/copy/lib', '/copy/t/w.t'],
          'AMENDMENT 1: a `#!/usr/bin/perl -w` file gets no switch');
write_file("$TMP/taint-t/t.t", q{#!/usr/bin/perl -wt} . "\nprint 1;\n");
is_deeply([PCLDistPrereq::dist_perl_switches("$TMP/taint-t/t.t", inc => ['/i'], perl5lib => '/p1:/p2', perl5opt => '-Mstrict')],
          ['-t', '-I/i', '-I/p1', '-I/p2', '-Mstrict'],
          'AMENDMENT 1: -t too; under taint PERL5LIB\'s dirs follow as -I and PERL5OPT\'s words after them, as the harness passes them');
is_deeply([PCLDistPrereq::dist_perl_switches("$GD/cpanr/Gx-Two/t/w.t", inc => ['/i'], perl5lib => '/p1')], ['-I/i'],
          'AMENDMENT 1: no taint switch, no PERL5LIB -I (perl reads PERL5LIB itself)');
($go) = smoke('--corpus', $GD, '--layout', 'dist', '--pcl', $CFAKE, '--list');
is_deeply([split /\n/, $go], ['cpanr/Gx-One/t/a.t', 'cpanr/Gx-One/t/b-diff.t', 'cpanr/Gx-Two/t/a.t', 'cpanr/Gx-Two/t/t-taint.t', 'cpanr/Gx-Two/t/w.t'],
          'dist layout: the corpus\'s programs are the test files WITH an expectation');
($go, $grc) = smoke('--corpus', $GD, '--layout', 'dist', '--label', 'CPAN-R', '--pcl', $CFAKE, '--outdir', "$TMP/group-out", '--baseline', 'none');
like($go, qr/^CPAN-R: 1 of 2 distributions identical to perl \(50\.0 %\) -- \S+ gen v2-TEST\nfiles: 4 of 5$/m,
     'THE GROUP RULE: one differing file makes its distribution differ (1 of 2 distributions, 4 of 5 files)');
is(slurp("$TMP/group-out/cpanr/Gx-Two/t/t-taint.t.out"), "1..1\nok 1 - taint 1\n",
   'AMENDMENT 1: the command under test got -T too (the stand-in runs perl with its argv: without -T perl dies)');
ok(!-e "$GD/cpanr/Gx-One/t/a.t.out" && !grep({ /\.out\z/ } glob("$GD/cpanr/*/t/*")), 'dist layout: the run writes nothing into the corpus');
like(slurp("$TMP/group-out/cpanr/Gx-One/t/b-diff.t.out"), qr/NOT WHAT PERL SAID/, 'dist layout: the outputs beside the run, under <Name>/t/');

# THE DRIFT PASS'S VERDICT in the dist layout (s547a stage 2; the run order of s548): a file the drift pass
# named is judged DRIFTED, never a difference -- it is not run and leaves F; its distribution is judged on its
# other files, and a distribution whose every file drifted leaves N.  The number reads over what is left.
my @GDRUN = ('--corpus', $GD, '--layout', 'dist', '--label', 'CPAN-R', '--pcl', $CFAKE, '--baseline', 'none');
write_file("$TMP/drift-1.tsv", "# a drift list\ncpanr/Gx-One/t/b-diff.t\tstdout differs at line 2\n");
($go, $grc) = smoke(@GDRUN, '--outdir', "$TMP/drift-out1", '--drifted', "$TMP/drift-1.tsv");
like($go, qr/^CPAN-R: 2 of 2 distributions identical to perl \(100\.0 %\) -- \S+ gen v2-TEST\nfiles: 4 of 4\ndrifted: 1 file of 1 distribution left F, 0 distributions \(every file drifted\) left N -- /m,
     'drift: a drifted file leaves F (judged drifted, not a difference); its distribution is judged on its other files') or diag($go);
ok(!-e "$TMP/drift-out1/cpanr/Gx-One/t/b-diff.t.out" && -e "$TMP/drift-out1/cpanr/Gx-One/t/a.t.out",
   'drift: a drifted file is never run under the command under test');
write_file("$TMP/drift-2.tsv", "cpanr/Gx-One/t/b-diff.t\tstdout differs at line 2\ncpanr/Gx-One/t/a.t\tperl timed out\n");
($go, $grc) = smoke(@GDRUN, '--outdir', "$TMP/drift-out2", '--drifted', "$TMP/drift-2.tsv");
like($go, qr/^CPAN-R: 1 of 1 distributions identical to perl \(100\.0 %\) -- \S+ gen v2-TEST\nfiles: 3 of 3\ndrifted: 2 files of 1 distribution left F, 1 distribution \(every file drifted\) left N -- /m,
     'drift: a distribution whose every admitted file drifted leaves N') or diag($go);
write_file("$TMP/drift-3.tsv", "cpanr/Gx-One/t/c-unblessed.t\tstdout differs at line 1\n");
($go, $grc) = smoke(@GDRUN, '--outdir', "$TMP/drift-out3", '--drifted', "$TMP/drift-3.tsv");
is($grc, 2, 'drift: a drift list that names a file which is not a program of the corpus is an error, never ignored');
like($go, qr/--drifted \S+ names cpanr\/Gx-One\/t\/c-unblessed\.t, not a program of /, 'drift: and says which');
($go, $grc) = smoke('--corpus', $GD, '--layout', 'dist', '--verify-with-perl', '--drifted', "$TMP/drift-1.tsv");
is($grc, 2, 'drift: --drifted belongs to a run (refused beside --verify-with-perl)');

# ----------------------------------------- THE BUILD (confined admission)
SKIP: {
skip 'bubblewrap is not available: the cpanr build / run rows are skipped (the descriptor confines)', 1 if !$CAN_CONFINE;
write_file("$ROOT/baselines/cpan-board-dists.tsv", slurp("$TMP/board.tsv"));
write_file("$ROOT/lib/List/Util.pm", "package List::Util; 1;\n");
my $CD = "$TMP/cpanr-dir";
my @CB = ('--corpus', 'cpanr', 'build', '--mirror', "file://$MIR", '--file-cap', 2, '--admit-timeout', 2);
($bo, $brc) = tool('--corpus', 'cpanr', 'fetch', '--dir', $CD, '--mirror', "file://$MIR");
is($brc, 0, 'cpanr fetch: exit 0') or diag($bo);
like($bo, qr/^fetch: the frame \Q$CD\E\/frame\/02packages\.details\.txt\.gz \(fetched\)$/m, 'cpanr fetch: the frame alone');
ok(!-e "$CD/work/tarballs" && !-e "$CD/corpus", 'cpanr fetch: no tarball fetched, no corpus');
($bo, $brc) = tool(@CB, '--dir', $CD);
is($brc, 0, 'cpanr build: exit 0') or diag($bo);
like($bo, qr/^frame: \S+ \(reused: the pinned frame on disk is never fetched again\), sha256 [0-9a-f]{64}, Last-Updated Sat, 05 Dec 2026 18:29:03 GMT: /m,
     'cpanr build: the frame is fetched ONCE, its pin read');
my @CWALK = grep { !/^#/ } split /\n/, slurp("$CD/WALK.tsv");
my %CV = map { my @f = split /\t/; ($f[1] => [@f[0, 2, 3], $f[4] // '']) } @CWALK;
my @A_ORDER = sort { ckey($a) cmp ckey($b) } grep { in_half($CPANR->{half}, ckey($_)) } map { $ROLE{$_}{name} } keys %ROLE;
is_deeply([map { (split /\t/)[1] } @CWALK], \@A_ORDER, 'cpanr build: WALK.tsv walks half A in the order sha256("cpanr-s547:<name>"), every candidate (the half ran out)');
is_deeply([map { (split /\t/)[0] } @CWALK], [1 .. @A_ORDER], 'cpanr build: positions in the half, 1..');
my %VWANT = (board => 'board', perlcore => 'perl-core', fetch => 'fetch', unpack => 'unpack', unpacklnk => 'unpack', xs => 'xs',
             nolib => 'no-lib', notests => 'no-tests', ships => 'pcl-ships-it', nometa => 'no-meta', deps => 'non-core-dep',
             newperl => 'non-core-dep', files => 'admitted', ctest => 'admitted', allbad => 'perl-fails', tiebad => 'nondeterministic',
             group => 'admitted', tie => 'admitted');
is($CV{ $ROLE{$_}{name} }[2], $VWANT{$_}, "cpanr build: $_ ($ROLE{$_}{name}) -> $VWANT{$_}") for sort keys %VWANT;
my @capv = map { $CV{ $ROLE{$_}{name} }[2] } sort { ckey($ROLE{$a}{name}) cmp ckey($ROLE{$b}{name}) } qw(cap1 cap2 cap3);
is_deeply(\@capv, ['admitted', 'admitted', 'author-cap'], 'cpanr build: an author directory with two admitted is capped (`author-cap`, never fetched)');
is($CV{ $ROLE{tie}{name} }[1], $ROLE{tie}{path}, 'cpanr build: a name under two paths is fetched by the one with more package lines');
like($CV{ $ROLE{deps}{name} }[3], qr/^Moo Synth::Not::Core$/, 'cpanr build: non-core-dep records its modules');
like(slurp("$CD/MODULES.tsv"), qr/^Moo\t1\nSynth::Not::Core\t1\nperl\t1\n/m, 'cpanr build: MODULES.tsv, the modules by the distributions they refuse');
ok(!-e "$CD/work/tarballs/E/ET/ETHER" && !-e "$CD/work/tarballs/S/SH/SHAY", 'cpanr build: board and perl-core are refused BEFORE any fetch');
my ($cap3) = grep { $CV{ $ROLE{$_}{name} }[2] eq 'author-cap' } qw(cap1 cap2 cap3);
ok(!-e "$CD/work/tarballs/$ROLE{$cap3}{path}", 'cpanr build: and author-cap too');
my %FR = map { my @f = split /\t/; ("$f[0]/$f[1]" => $f[2]) } grep { !/^#/ } split /\n/, slurp("$CD/refused/REASONS.tsv");
my $FN = $ROLE{files}{name};
is_deeply({ map { ($_ => $FR{"$FN/$_"}) } qw(00-ok.t 01-fails.t 02-skip.t 03-rand.t 04-where.t 05-slow.t 06-ok.t) },
          { '00-ok.t' => 'admitted', '01-fails.t' => 'perl-fails', '02-skip.t' => 'skip-all', '03-rand.t' => 'nondeterministic',
            '04-where.t' => 'nondeterministic', '05-slow.t' => 'timeout', '06-ok.t' => 'admitted' },
          'cpanr build: every admission reason of clause 6 (perl-fails, skip-all, nondeterministic: run 2 or the copy at another path, timeout)');
ok(!exists $FR{"$FN/07-ok.t"}, 'cpanr build: the files after the first --file-cap admitted are never run');
like(slurp("$CD/BUILD-INFO"), qr/^file-cap\t1$/m, 'cpanr build: and counted `file-cap`');
is_deeply([sort map { m{/t/([^/]+)\.expect\z} } glob("$CD/corpus/cpanr/$FN/t/*.expect")], ['00-ok.t', '06-ok.t'],
          'cpanr build: an admitted distribution keeps its first --file-cap admitted files\' expectations');
like(slurp("$CD/corpus/cpanr/$FN/t/00-ok.t.expect"), qr/^# v1 helped$/m, 'cpanr build: a test file runs with -I lib and -I t/lib, from its root');
is(join(' ', map { $FR{"$ROLE{$_->[0]}{name}/$_->[1]"} // 'unjudged' } [ctest => '01-taint.t'], [tie => '01-warn.t']), 'admitted admitted',
   'cpanr build: AMENDMENT 1 -- a `#!perl -T` file and a `#!/usr/bin/perl -w` file are admitted (confined)');
is(slurp("$CD/corpus/cpanr/$ROLE{ctest}{name}/t/01-taint.t.expect"), "1..1\nok 1 - taint 1\n", 'cpanr build: the `#!perl -T` file ran tainted');
like(slurp("$CD/BUILD-INFO"), qr/^admission\t.*; amendment 1: the taint switch of a test file's first line is passed/m,
     'cpanr build: BUILD-INFO names the amendment in force');
ok(!-e "$CD/corpus/cpanr/$ROLE{allbad}{name}" && !-e "$CD/corpus/cpanr/$ROLE{xs}{name}", 'cpanr build: a refused distribution leaves the corpus');
ok(!glob("$CD/work/unpack/*"), 'cpanr build: every unpack directory is removed after its verdict');
my $cinfo = slurp("$CD/BUILD-INFO");
like($cinfo, qr/^distributions\t6$/m, q(cpanr build: N = 6 distributions));
like($cinfo, qr/^files\t10$/m, q(cpanr build: F = 10 files));
like($cinfo, qr/^walk-ended\tthe half RAN OUT: everything it admits$/m, 'cpanr build: running out is not an error');
like($cinfo, qr/^other-half-candidates\t2$/m, 'cpanr build: half B is counted, nothing else of it');
my $ceverything = join('', $bo, $cinfo, map { slurp($_) } "$CD/WALK.tsv", "$CD/refused/REASONS.tsv", "$CD/MODULES.tsv", "$CD/build.log",
                       "$CD/work/journal.jsonl") . join(' ', glob("$CD/work/tarballs/*/*/*/*"), glob("$CD/corpus/cpanr/*"));
is_deeply([grep { $ceverything =~ /\Q$_\E/ } @HB], [], 'cpanr build: no distribution of half B is fetched, read, run, named or listed');

# The walk's two bounds: the sample size and the walk's length.
($bo, $brc) = tool(@CB, '--dir', "$TMP/cpanr-s1", '--sample', 1);
my $first_adm = (grep { $CV{$_}[2] eq 'admitted' } @A_ORDER)[0];
like(slurp("$TMP/cpanr-s1/BUILD-INFO"), qr/^walk-ended\tthe sample size: 1 admitted$/m, 'cpanr build --sample 1: the walk stops at the sample size');
is_deeply([map { (split /\t/)[1] } grep { !/^#/ } split /\n/, slurp("$TMP/cpanr-s1/WALK.tsv")], [@A_ORDER[0 .. $CV{$first_adm}[0] - 1]],
          'cpanr build --sample 1: and walks nothing after the first admitted');
($bo, $brc) = tool(@CB, '--dir', "$TMP/cpanr-w3", '--walk-max', 3);
like(slurp("$TMP/cpanr-w3/BUILD-INFO"), qr/^walked\t3\n(?:.*\n)*walk-ended\tthe walk's bound: 3 candidates walked$/m, 'cpanr build --walk-max 3: everything admitted among the first 3 walked');

# RESUMABLE: slices end cleanly (exit 3); a cut candidate is decided again; the result is the one-shot walk's.
my $CS = "$TMP/cpanr-sliced";
my ($so, $src) = tool(@CB, '--dir', $CS, '--slice', 1);
is($src, 3, 'cpanr build --slice: a slice ends before the walk does: exit 3') or diag($so);
like($so, qr/^build: SLICE ENDED after \d+ s at position \d+ of the half/m, 'cpanr build --slice: and says where');
make_path("$CS/corpus/cpanr/Synth-Stray/t");
my ($slices, $all) = (1, $so);
while ($src == 3 && $slices < 60) { ($so, $src) = tool(@CB, '--dir', $CS, '--slice', 1); $all .= $so; $slices++ }
is($src, 0, "cpanr build --slice: the walk ends after $slices slices") or diag($so);
like($all, qr/^resume: cpanr\/Synth-Stray has no verdict in the journal \(a cut slice\): removed, decided again$/m, 'cpanr build: a resumed walk removes what a cut slice left');
is(slurp("$CS/WALK.tsv"), slurp("$CD/WALK.tsv"), 'cpanr build: the sliced walk is the one-shot walk, verdict for verdict');
($so, $src) = tool(@CB, '--dir', $CS, '--file-cap', 3);
is($src, 2, 'cpanr build: a walk is continued only by the rule it began with (work/params.json)');

# ------------------------------------------- manifest / verify / run / classify / reduce
my $CMAN = "$ROOT/baselines/cpanr-corpus.tsv";
($mo, $mrc) = tool('--corpus', 'cpanr', 'manifest', '--dir', $CD);
is($mrc, 0, 'cpanr manifest: exit 0') or diag($mo);
write_file($CMAN, $mo);
like($mo, qr/^# frame: [0-9a-f]{64} modules\/02packages\.details\.txt\.gz$/m, 'cpanr manifest: the frame\'s pin');
like($mo, qr/^# frame-updated: Sat, 05 Dec 2026 18:29:03 GMT$/m, 'cpanr manifest: its Last-Updated line');
like($mo, qr/^# dist: \Q$FN\E\t\Q$ROLE{files}{path}\E\t[0-9a-f]{64}\t[0-9a-f]{64}$/m, 'cpanr manifest: a distribution\'s path, tarball and tree digests');
like($mo, qr/^cpanr\/\Q$FN\E\/t\/00-ok\.t\t[0-9a-f]{64}\t[0-9a-f]{64}\t0$/m, 'cpanr manifest: a row per admitted file');
unlike($mo, qr/helped|package /, 'cpanr manifest: names and digests only');
my (undef, $mhead) = read_manifest($CMAN);
is(scalar keys %{ $mhead->{dist} }, 6, q(cpanr manifest: read_manifest reads the six distributions));
($vo, $vrc) = tool('--corpus', 'cpanr', 'verify', '--dir', $CD);
is($vrc, 0, 'cpanr verify: the build matches its manifest') or diag($vo);
my $pmf = "$CD/corpus/cpanr/$FN/lib/" . ($FN =~ s{-}{/}gr) . ".pm";
my $pmt = slurp($pmf);
write_file($pmf, $pmt . "# touched\n");
($vo, $vrc) = tool('--corpus', 'cpanr', 'verify', '--dir', $CD);
is($vrc, 1, 'cpanr verify: a changed byte of ANY file of a distribution fails (the tree digest)');
like($vo, qr/^CHANGED cpanr\/\Q$FN\E \(tree digest /m, 'cpanr verify: and names the distribution');
write_file($pmf, $pmt);
write_file("$CD/corpus/cpanr/$FN/t/07-ok.t.expect", "x\n");
($vo, $vrc) = tool('--corpus', 'cpanr', 'verify', '--dir', $CD);
like($vo, qr/^EXTRA   cpanr\/\Q$FN\E\/t\/07-ok\.t\.expect /m, 'cpanr verify: an expectation the manifest does not name fails');
unlink "$CD/corpus/cpanr/$FN/t/07-ok.t.expect";
my $GN = $ROLE{group}{name};
write_file("$ROOT/baselines/cpanr-causes.tsv", $HEAD . "cpanr/$GN/t/b-diff.t\tDIFF\t2\tSILENT\tUNREDUCED #2104\n");
write_file("$ROOT/baselines/cpanr-history.tsv", "# cpanr-history.tsv (test)\n# date\tsha\tgen\tsame\ttotal\tby-area\n");
($ro, $rrc) = tool('--corpus', 'cpanr', 'run', '--dir', $CD, '--pcl', $CFAKE, '--timeout', 10, '--outdir', "$TMP/cpanr-out");
like($ro, qr/^CPAN-R: 5 of 6 distributions identical to perl \(83\.3 %\) -- \S+ gen v2-TEST\nfiles: 9 of 10$/m,
     'cpanr run: THE NUMBER counts distributions, and the files line under it');
like($ro, qr/^buckets: NEW 0, FIXED 0, MOVED 0, UNEXPLAINED 0, STALE 0$/m, 'cpanr run: against its own cause table');
like($ro, qr/^everyday-smoke: confined \(bubblewrap;/m, 'cpanr run: confined');
is($rrc, 0, 'cpanr run: exit 0');
like($ro, qr/^drift: 10 admitted programs re-run once: .*--verify-with-perl/m, 'cpanr run: THE DRIFT PASS first, the runner\'s --verify-with-perl');
like($ro, qr/^verified 10 programs with .*\ndrift: 0 of 10 files drifted -> \Q$TMP\E\/cpanr-out\/DRIFTED\.tsv\n(?:.*\n)*everyday-smoke: confined \(bubblewrap;/m,
     'cpanr run: the drift pass ends (its verdicts written) before the PCL run starts');
like($ro, qr/^files: 9 of 10\ndrifted: 0 files of 0 distributions left F, 0 distributions \(every file drifted\) left N -- /m,
     'cpanr run: and the drifted line under the files line');
($co, $crc) = tool('--corpus', 'cpanr', 'classify', '--dir', $CD, '--outdir', "$TMP/cpanr-out");
like($co, qr/^cpanr\/\Q$GN\E\/t\/b-diff\.t\tDIFF\t2\tSILENT\t$/m, 'cpanr classify: a row per differing file');
like($co, qr/^# distributions: 1 of 6 differ /m, 'cpanr classify: and the group rule\'s count');
($xo, $xrc) = tool('--corpus', 'cpanr', 'reduce', '--dir', $CD, '--outdir', "$TMP/cpanr-out", '--pcl', $CFAKE, '--max-secs', 120);
is($xrc, 0, 'cpanr reduce: exit 0') or diag($xo);
like($xo, qr/^\Q$GN\E\/t\/b-diff\.t (?:CONVERGED|BUDGET) SILENT: /m, 'cpanr reduce: the differing file reduces in a copy of its distribution');
($vo, $vrc) = tool('--corpus', 'cpanr', 'verify', '--dir', $CD);
is($vrc, 0, 'cpanr reduce / run: nothing written into the corpus') or diag($vo);

# THE RUN'S DRIFT PASS (s547a stage 2; the run order of s548): three recorded expectations perl no longer prints
# (one of $FN's two files, both of $GN's) -- a manifest that names them, so the corpus is still THE corpus.
my @GEXP = map { m{/t/([^/]+)\.expect\z} } glob("$CD/corpus/cpanr/$GN/t/*.expect");
is(scalar @GEXP, 2, "cpanr drift: $GN has two admitted files");
write_file($_, "an expectation perl no longer prints\n") for "$CD/corpus/cpanr/$FN/t/06-ok.t.expect", map { "$CD/corpus/cpanr/$GN/t/$_.expect" } @GEXP;
($mo) = tool('--corpus', 'cpanr', 'manifest', '--dir', $CD);
write_file($CMAN, $mo);
($ro, $rrc) = tool('--corpus', 'cpanr', 'run', '--dir', $CD, '--pcl', $CFAKE, '--timeout', 10, '--outdir', "$TMP/cpanr-drift");
is($rrc, 0, 'cpanr drift: exit 0 (a drifted file with a cause row is neither NEW nor STALE)') or diag($ro);
like($ro, qr/^drift: 3 of 10 files drifted -> /m, 'cpanr drift: perl\'s re-run names the three, before any PCL run');
like($ro, qr/^CPAN-R: 5 of 5 distributions identical to perl \(100\.0 %\) -- \S+ gen v2-TEST\nfiles: 7 of 7\ndrifted: 3 files of 2 distributions left F, 1 distribution \(every file drifted\) left N -- /m,
     'cpanr drift: the drifted files leave F, the distribution whose every file drifted leaves N; the number reads over what is left');
ok(!-e "$TMP/cpanr-drift/cpanr/$FN/t/06-ok.t.out" && -e "$TMP/cpanr-drift/cpanr/$FN/t/00-ok.t.out", 'cpanr drift: a drifted file is never run under PCL');
like(slurp("$TMP/cpanr-drift/DRIFTED.tsv"), qr{^cpanr/\Q$FN\E/t/06-ok\.t\tstdout differs at line 1$}m, 'cpanr drift: DRIFTED.tsv, in the runner\'s own words');
($co, $crc) = tool('--corpus', 'cpanr', 'classify', '--dir', $CD, '--outdir', "$TMP/cpanr-drift");
like($co, qr/^# distributions: 0 of 5 differ /m, 'cpanr drift: classify reads the drift pass (the group rule over what is left)');
like($co, qr/^# drifted: 3 files \(of 2 distributions\) left F, 1 distributions \(every file drifted\) left N$/m, 'cpanr drift: classify counts what left');
like($co, qr{^# DRIFTED \(the run's drift pass; not run, not counted\): cpanr/\Q$FN\E/t/06-ok\.t stdout differs at line 1$}m,
     'cpanr drift: classify names each drifted file, not as NOT RUN');
unlike($co, qr/^# NOT RUN: /m, 'cpanr drift: a drifted file is not a file that did not run');
}   # SKIP: the cpanr build / run rows

# =========================================================================
# THE FOURTH KIND (s551f): `--corpus cpand` -- CPAN distributions whose WHOLE
# dependency closure is pure Perl, their own tests run with the closure on
# @INC.  NO NETWORK: a second synthetic mirror, and a synthetic KIND 3 WALK
# (its frame, journal, kept tarballs and manifest header) written HERE: kind
# 3 "walked" the first half of half A's positions, the CPAN-D walk goes on
# past it by fetching from the mirror.
# =========================================================================
my $CPAND = corpus('cpand');
is_deeply([@$CPAND{qw(label area select layout frame_from walk_max cap stratum_size max_closure file_cap admit_timeout address_space_kb confine salt)}],
          ['CPAN-D', 'cpand', 'closure', 'dist', 'cpanr', 4000, 2, 60, 40, 20, 60, 262144, 1, 'cpanr-s547'],
          'cpand: the descriptor carries the rule\'s numbers (4,000 walked, 60 a stratum, two per author, 40 a closure, 256 MB, confined)');
is_deeply($CPAND->{strata}, [['M', 'Moo'], ['O']], 'cpand: the strata M (a closure holding Moo) and O (the rest)');
is_deeply([@$CPAND{qw(frame salt)}, $CPAND->{half}], [@$CPANR{qw(frame salt)}, $CPANR->{half}], 'cpand: kind 3\'s frame, order and half');
{
    local $ENV{PCL_CPAND_DIR} = "$TMP/cpand-elsewhere/";
    is(PCLPaths::cpand_dir(), "$TMP/cpand-elsewhere", 'cpand_dir: $PCL_CPAND_DIR wins');
    local $ENV{PCL_CPAND_DIR} = '';
    local $ENV{PCL_CACHE_DIR} = "$TMP/cache";
    is(PCLPaths::cpand_dir(), "$TMP/cache/cpand", 'cpand_dir: else beside the module cache');
}
# A dependency's static facts (clause 3) on its tree.
for my $c (['pure', { 'lib/Dep/P.pm' => "package Dep::P; 1;\n", 't/x.c' => "/* a test helper */\n" }, { xs => [], build => undef }],
           ['xs', { 'lib/Dep/X.pm' => "1;\n", 'X.xs' => "/* */\n", 'ppport.h' => "/* */\n" }, { xs => ['X.xs', 'ppport.h'], build => undef }],
           ['root', { 'Dep.pm' => "1;\n" }, { xs => [], build => 'no lib/ holding a .pm' }],
           ['plgen', { 'lib/Dep/G.pm' => "1;\n", 'lib/Dep/Gen.pm.PL' => "1;\n" }, { xs => [], build => 'a module generated at build time (lib/Dep/Gen.pm.PL)' }],
           ['plfiles', { 'lib/Dep/F.pm' => "1;\n", 'Makefile.PL' => "WriteMakefile(NAME => 'F', PL_FILES => { 'x.PL' => 'lib/F.pm' });\n" },
            { xs => [], build => 'its Makefile.PL lists PL_FILES' }],
           ['plfiles-empty', { 'lib/Dep/E.pm' => "1;\n", 'Makefile.PL' => "WriteMakefile(NAME => 'E', PL_FILES => {});\n" }, { xs => [], build => undef }]) {
    my ($n, $files, $want) = @$c;
    write_file("$TMP/depfacts/$n/$_", $files->{$_}) for keys %$files;
    is_deeply(PCLRosetta::cpand_dep_facts("$TMP/depfacts/$n"), $want, "dependency facts: $n");
}
# THE ONE @INC RULE in the command (clause 6): the closure's directories after the distribution's own, absolute.
make_path("$TMP/incd/Dist/lib", "$TMP/incd/Dist/t/lib", "$TMP/incd/deps/A/lib", "$TMP/incd/deps/B/lib");
write_file("$TMP/incd/Dist/t/a.t", "print 1;\n");
is_deeply([PCLEveryday::dist_command(['P'], '/copy', 't/a.t', "$TMP/incd/Dist", ["$TMP/incd/deps/B/lib", "$TMP/incd/deps/A/lib", "$TMP/incd/deps/none/lib"])],
          ['P', '-I/copy/t/lib', '-I/copy/lib', "-I$TMP/incd/deps/B/lib", "-I$TMP/incd/deps/A/lib", '/copy/t/a.t'],
          'dist_command: t/lib, lib of the copy, then the closure\'s lib/ in the order given, read in place (a missing one left out)');

SKIP: {
skip 'bubblewrap is not available: the cpand build / run rows are skipped (the descriptor confines)', 1 if !$CAN_CONFINE;
my $M2 = "$TMP/cpand-mirror";
my $K3 = "$TMP/cpand-k3";
$ENV{PCL_CPANR_DIR} = $K3;
# role => [module(s) it provides, dist name, author, files-or-undef (index only), kind 3's verdict when it walks it]
sub dmeta {
    my ($name, $req, $extra) = @_;
    return JSON::PP->new->canonical->encode({ abstract => 'x', author => ['x'], dynamic_config => 0, generated_by => 'hand',
        license => ['perl_5'], 'meta-spec' => { version => 2 }, name => $name, release_status => 'stable', version => '1.0',
        prereqs => { runtime => { requires => { strict => 0, %{ $req || {} } } }, %{ $extra || {} } } });
}
sub dpm { my ($mod, $v) = @_; (my $f = "lib/$mod.pm") =~ s{::}{/}g; return ($f => "package $mod;\nsub v { '$v' }\n1;\n") }
my %DS;
my $cand = sub {
    my ($role, $base, $author, $req, %f) = @_;
    my $name = half_name($base, 1);
    (my $mod = $name) =~ s/-/::/g;
    $DS{$role} = { name => $name, author => $author, mods => [$mod], k3 => 'non-core-dep',
                   files => { 'META.json' => dmeta($name, $req), dpm($mod, 'c'), 't/00-ok.t' => ok_t($name), %f } };
};
my $dep = sub {
    my ($role, $base, $want_a, $mod, $files, $k3) = @_;
    my $name = $base eq 'Moo' ? 'Moo' : half_name($base, $want_a);
    $DS{$role} = { name => $name, author => 'DEPS' . uc($role), mods => [$mod], k3 => $k3 // 'no-tests', files => $files };
};
$cand->('ok', 'Cd-Ok', 'OKAY', { 'Dep::Pure' => 0 },
        't/00-ok.t'   => ok_t('ok', "use Dep::Pure; use Dep::Leaf; print q(# ), Dep::Pure::v(), q( ), Dep::Leaf::v(), qq{\\n};\n"),
        't/01-diff.t' => qq{use Dep::Pure; print "1..2\\nok 1\\nok 2 - ", Dep::Pure::v(), "\\n";\n});
$cand->('moo', 'Cd-Moo', 'MOOER', { 'Moo' => '2.0' }, 't/00-ok.t' => ok_t('moo', "use Moo; print q(# ), Moo::v(), qq{\\n};\n"));
$cand->('xs', 'Cd-Xs', 'XSER', { 'Dep::Mid' => 0 });
$cand->('xsneed', 'Cd-Xsneed', 'NEEDER', { 'Dep::Xs' => 0 }, 't/00-ok.t' => ok_t('need', "use Dep::Xs; print q(# ), Dep::Xs::v(), qq{\\n};\n"));
$cand->('unres', 'Cd-Unres', 'UNRES', { 'No::Such::Mod' => 0 });
$cand->('build', 'Cd-Build', 'BUILDER', { 'Dep::Build' => 0 });
$cand->('nometa', 'Cd-Nometa', 'NOMETAD', { 'Dep::Nometa' => 0 });
$cand->('perl', 'Cd-Perl', 'PERLER', { 'Dep::Newperl' => 0 });
$cand->('fetch', 'Cd-Fetch', 'FETCHER', { 'Dep::Gone' => 0 });
$cand->("cap$_", "Cd-Cap$_", 'CAPD', { 'Dep::Pure' => 0 }) for 1 .. 3;
$cand->('cpanr', 'Cd-Cpanr', 'CPANRD', { 'Dep::Pure' => 0 });
$cand->('board', 'Cd-Board', 'BOARDD', { 'Dep::Pure' => 0 });
$cand->('core', 'Cd-Core', 'COREY', { 'Carp' => 0 });
$DS{core}{k3} = 'admitted';
$cand->('fails', 'Cd-Fails', 'FAILER', { 'Dep::Pure' => 0 }, 't/00-ok.t' => qq{print "1..1\\nnot ok 1\\n"; exit 1;\n});
$DS{halfb} = { name => half_name('Cd-Bee', 0), author => 'BEED', mods => ['Cd::Bee'], k3 => 'non-core-dep',
               files => { 'META.json' => dmeta('Cd-Bee', { 'Dep::Pure' => 0 }), dpm('Cd::Bee', 'b'), 't/00-ok.t' => ok_t('bee') } };
$DS{k3cap} = { name => half_name('Cd-Capped', 1), author => 'CAPD', mods => ['Cd::Capped'], k3 => 'author-cap', files => undef };
$dep->('pure', 'Dep-Pure', 1, 'Dep::Pure', { 'META.json' => dmeta('Dep-Pure', { 'Dep::Leaf' => '1.0' }), dpm('Dep::Pure', 'pure') });
$dep->('leaf', 'Dep-Leaf', 0, 'Dep::Leaf', { 'META.json' => dmeta('Dep-Leaf', {}, { test => { requires => { 'Test::Never::Followed' => 0 } } }),
                                             dpm('Dep::Leaf', 'leaf') });
$dep->('moodist', 'Moo', 1, 'Moo', { 'META.json' => dmeta('Moo', {}), dpm('Moo', 'moo') });
$dep->('mid', 'Dep-Mid', 1, 'Dep::Mid', { 'META.json' => dmeta('Dep-Mid', { 'Dep::Xs' => 0 }), dpm('Dep::Mid', 'mid') });
$dep->('depxs', 'Dep-Xs', 1, 'Dep::Xs', { 'META.json' => dmeta('Dep-Xs', {}), 'lib/Dep/Xs.pm' => "package Dep::Xs; our \$VERSION = 1; require XSLoader;\nXSLoader::load('Dep::Xs') if !\$ENV{DEP_XS_PP};\nsub v { 'x' }\n1;\n", 'Xs.xs' => "/* xs */\n" }, 'xs');
$dep->('depbuild', 'Dep-Build', 1, 'Dep::Build', { 'META.json' => dmeta('Dep-Build', {}), 'Build.pm' => "package Dep::Build; 1;\n" }, 'no-lib');
$dep->('depnometa', 'Dep-Nometa', 1, 'Dep::Nometa', { dpm('Dep::Nometa', 'n') });
$dep->('newperl', 'Dep-Newperl', 1, 'Dep::Newperl', { 'META.json' => dmeta('Dep-Newperl', { perl => '9.0' }), dpm('Dep::Newperl', 'np') });
$dep->('gone', 'Dep-Gone', 1, 'Dep::Gone', undef, 'fetch');
my @PKG2;
for my $role (sort keys %DS) {
    my $d = $DS{$role};
    my $a = $d->{author};
    $d->{path} = sprintf('%s/%s/%s/%s-1.0.tar.gz', substr($a, 0, 1), substr($a, 0, 2), $a, $d->{name});
    push @PKG2, map { [$_, $d->{path}] } @{ $d->{mods} };
    synth_tar("$M2/authors/id/$d->{path}", "$d->{name}-1.0", $d->{files}) if $d->{files};
}
my $FT2 = "File:         02packages.details.txt\nLine-Count:   " . scalar(@PKG2) . "\nLast-Updated: Sun, 13 Dec 2026 10:00:00 GMT\n\n"
        . join('', map { sprintf("%-40s %s %s\n", $_->[0], '1.0', $_->[1]) } sort { $a->[0] cmp $b->[0] } @PKG2);
make_path("$K3/frame");
IO::Compress::Gzip::gzip(\$FT2 => "$K3/frame/02packages.details.txt.gz") or die;
make_path("$M2/modules");     # (the mirror serves the index too: a failed fetch asks it whether it answers)
IO::Compress::Gzip::gzip(\$FT2 => "$M2/modules/02packages.details.txt.gz") or die;
my $FSHA2 = Digest::SHA->new(256)->addfile("$K3/frame/02packages.details.txt.gz", 'b')->hexdigest;
# THE KIND 3 WALK: the first half of half A's positions, kind 3's verdicts, its kept tarballs.
my @ORD2 = sort { ckey($a) cmp ckey($b) } grep { in_half($CPANR->{half}, ckey($_)) } map { $DS{$_}{name} } keys %DS;
my %RO = map { ($DS{$_}{name} => $_) } keys %DS;
my $K = int(@ORD2 / 2);
my $jl = '';
for my $p (1 .. $K) {
    my $d = $DS{ $RO{ $ORD2[$p - 1] } };
    my %r = (pos => $p, name => $d->{name}, path => $d->{path}, author => $d->{author}, verdict => $d->{k3});
    if ($d->{files}) {
        make_path("$K3/work/tarballs/" . ($d->{path} =~ s{/[^/]+\z}{}r));
        system('cp', "$M2/authors/id/$d->{path}", "$K3/work/tarballs/$d->{path}") == 0 or die;
        $r{tarball} = Digest::SHA->new(256)->addfile("$K3/work/tarballs/$d->{path}", 'b')->hexdigest;
    }
    $jl .= JSON::PP->new->canonical->encode(\%r) . "\n";
}
write_file("$K3/work/journal.jsonl", $jl);
my $K3MAN = "$ROOT/baselines/cpanr-corpus.tsv";
write_file($K3MAN, "# cpanr-corpus.tsv (test: kind 3's header)\n# frame: $FSHA2 modules/02packages.details.txt.gz\n"
                   . "# dist: $DS{cpanr}{name}\t$DS{cpanr}{path}\t" . ('0' x 64) . "\t" . ('0' x 64) . "\n");
write_file("$ROOT/baselines/cpan-board-dists.tsv", "# a board list\n$DS{board}{name}-1.0-0\tx\n");
my $DD = "$TMP/cpand-dir";
my @DB = ('--corpus', 'cpand', 'build', '--mirror', "file://$M2", '--file-cap', 2, '--admit-timeout', 5);
my ($dbo, $dbrc) = tool(@DB, '--dir', $DD);
is($dbrc, 0, 'cpand build: exit 0') or diag($dbo);
like($dbo, qr/^frame: \S+ \(the cpanr corpus's, pinned by baselines\/cpanr-corpus\.tsv\), sha256 $FSHA2, /m, 'cpand build: kind 3\'s frame, by its manifest\'s pin');
like($dbo, qr/^kind 3's walk: $K positions decided /m, 'cpand build: kind 3\'s walk read');
my %W = map { my @f = split /\t/; ($f[1] => [@f[0, 3], $f[4] // '']) } grep { !/^#/ } split /\n/, slurp("$DD/WALK.tsv");
is_deeply([sort { $W{$a}[0] <=> $W{$b}[0] } keys %W], \@ORD2, 'cpand build: WALK.tsv walks half A in kind 3\'s order, past kind 3\'s walk (the half ran out)');
ok(!grep({ in_half($CPANR->{half}, ckey($_)) ? 0 : $W{$_} } map { $DS{$_}{name} } keys %DS), 'cpand build: no position of half B is walked');
my %DW = (ok => 'admitted', moo => 'admitted', xs => 'xs-dep', xsneed => 'xs-dep', unres => 'unresolved', build => 'needs-build', nometa => 'no-meta',
          perl => 'perl-version', fetch => 'dep-fetch', cpanr => 'cpanr', board => 'board', fails => 'perl-fails');
is($W{ $DS{$_}{name} }[1], $DW{$_}, "cpand build: $_ ($DS{$_}{name}) -> $DW{$_}") for sort keys %DW;
is_deeply([map { $W{ $DS{$_}{name} }[1] } sort { ckey($DS{$a}{name}) cmp ckey($DS{$b}{name}) } qw(cap1 cap2 cap3)], ['admitted', 'admitted', 'author-cap'],
          'cpand build: two admitted per author directory within a stratum, the third `author-cap`');
like($W{ $DS{core}{name} }[1], qr/^(?:kind3:admitted|core-only)$/, 'cpand build: a distribution of core requirements only is not a candidate');
is($W{ $DS{k3cap}{name} } && $W{ $DS{k3cap}{name} }[1], $W{ $DS{k3cap}{name} }[0] <= $K ? 'kind3:author-cap' : 'fetch',
   'cpand build: a position kind 3 walked carries kind 3\'s verdict');
ok(grep({ $W{$_}[0] > $K && $W{$_}[1] !~ /^kind3:/ } keys %W), 'cpand build: the walk went on past kind 3\'s, judging by kind 3\'s steps');
my %CL = map { my @f = split /\t/; ($f[0] => \@f) } grep { !/^#/ } split /\n/, slurp("$DD/CLOSURES.tsv");
my ($PN, $LN, $MN) = map { $DS{$_}{name} } qw(pure leaf moodist);
is($CL{ $DS{ok}{name} }[5], "$PN $LN", 'cpand build: the closure in order, breadth-first (Dep::Pure, then the Dep::Leaf it requires)');
is($CL{ $DS{ok}{name} }[2], 'O', 'cpand build: a closure without Moo is stratum O');
is($CL{ $DS{moo}{name} }[2], 'M', 'cpand build: a closure holding Moo is stratum M');
is_deeply([@{ $CL{ $DS{xs}{name} } }[6, 7]], [$DS{depxs}{name}, 'Dep::Mid'], 'cpand build: xs-dep two levels down, blamed on the direct requirement');
like(slurp("$DD/corpus/cpand/$DS{ok}{name}/t/00-ok.t.expect"), qr/^# pure leaf$/m,
     'cpand build: THE ONE @INC RULE -- the test file loaded both closure distributions from their lib/');
is_deeply([sort map { s{.*/}{}r } glob("$DD/deps/*")], [sort map { "$_-1.0" } $PN, $LN, $MN], 'cpand build: DIR/deps holds the admitted closures\' dependencies only');
my $REF = slurp("$DD/REFUSALS.tsv");
like($REF, qr/^reason\txs-dep\t2$/m, 'cpand build: REFUSALS.tsv counts each reason');
like($REF, qr/^module\tall\tDep::Mid\t1$/m, 'cpand build: and the modules that refuse the most closures');
like($REF, qr/^culprit\tall\t\Q$DS{depxs}{name}\E\t2$/m, 'cpand build: and the culprit distributions');
my $DI = slurp("$DD/BUILD-INFO");
like($DI, qr/^strata\tM 1 \(SHORT: 60 asked\), O 3 \(SHORT: 60 asked\)$/m, 'cpand build: the strata, a short stratum said so');
like($DI, qr/^closures-reaching-the-reserved-half\t\d+ candidates, 4 of them admitted$/m, 'cpand build: closures reaching a dependency of the reserved half, counted');
ok(!-e "$DD/work/tarballs/T/TE/Test::Never::Followed", 'cpand build: a dependency\'s test requirements are never followed');
unlike(join('', $dbo, $DI, slurp("$DD/WALK.tsv"), slurp("$DD/CLOSURES.tsv")), qr/\Q$DS{halfb}{name}\E/, 'cpand build: a candidate of half B is never named');
# THE MANIFEST, verify, run, classify, reduce
my $DMAN = "$ROOT/baselines/cpand-corpus.tsv";
my ($dmo, $dmrc) = tool('--corpus', 'cpand', 'manifest', '--dir', $DD);
is($dmrc, 0, 'cpand manifest: exit 0') or diag($dmo);
write_file($DMAN, $dmo);
like($dmo, qr/^# closure: \Q$DS{ok}{name}\E\tO\t\Q$PN\E-1\.0 \Q$LN\E-1\.0$/m, 'cpand manifest: a closure line, its stratum, its dependencies in order');
like($dmo, qr/^# dep: \Q$PN\E-1\.0\t\Q$DS{pure}{path}\E\t[0-9a-f]{64}\t[0-9a-f]{64}$/m, 'cpand manifest: a dep line, its path, tarball and tree digests');
like($dmo, qr/^# THE REFUSAL TABLE .*\n(?:#.*\n)*#   xs-dep\t2$/m, 'cpand manifest: the refusal table in its header');
# (s552 ruling) a dependency of the reserved half is fetched, loaded and MARKED; Dep-Leaf and Moo lie in half B
like($dmo, qr/^# dep: \Q$LN\E-1\.0\t\Q$DS{leaf}{path}\E\t[0-9a-f]{64}\t[0-9a-f]{64}\tseen-as-dep$/m,
     'cpand manifest: a dependency of the reserved half is marked seen-as-dep');
like($dmo, qr/^# seen-as-dep: 2 of them in the reserved half B /m, 'cpand manifest: the marked dependencies counted in the header');
my ($dvo, $dvrc) = tool('--corpus', 'cpand', 'verify', '--dir', $DD);
is($dvrc, 0, 'cpand verify: the build matches its manifest') or diag($dvo);
write_file($DMAN, $dmo =~ s/^(# dep: \Q$LN\E-1\.0\t.*)\tseen-as-dep$/$1/mr);
($dvo, $dvrc) = tool('--corpus', 'cpand', 'verify', '--dir', $DD);
like($dvo, qr/^CHANGED the dependency \Q$LN\E-1\.0 \(its distribution lies in the reserved half: its dep: line must say seen-as-dep\)$/m,
     'cpand verify: a dependency of the reserved half without its mark fails');
write_file($DMAN, $dmo =~ s/^(# dep: \Q$PN\E-1\.0\t.*)$/$1\tseen-as-dep/mr);
($dvo, $dvrc) = tool('--corpus', 'cpand', 'verify', '--dir', $DD);
like($dvo, qr/^CHANGED the dependency \Q$PN\E-1\.0 \(its distribution lies in the half walked: /m, 'cpand verify: a mark on a dependency of the half walked fails');
write_file($DMAN, $dmo);
my $depf = "$DD/deps/$PN-1.0/lib/Dep/Pure.pm";
my $dept = slurp($depf);
write_file($depf, $dept . "# touched\n");
($dvo, $dvrc) = tool('--corpus', 'cpand', 'verify', '--dir', $DD);
like($dvo, qr/^CHANGED the dependency \Q$PN\E-1\.0 \(tree digest /m, 'cpand verify: a changed byte of a dependency fails');
write_file($depf, $dept);
make_path("$DD/deps/Stray-1.0");
($dvo, $dvrc) = tool('--corpus', 'cpand', 'verify', '--dir', $DD);
like($dvo, qr/^EXTRA   \S+\/deps\/Stray-1\.0 /m, 'cpand verify: a dependency the manifest does not list fails');
rmdir "$DD/deps/Stray-1.0";
write_file("$ROOT/baselines/cpand-causes.tsv", $HEAD . "cpand/$DS{ok}{name}/t/01-diff.t\tDIFF\t2\tSILENT\tUNREDUCED #2104\n");
write_file("$ROOT/baselines/cpand-history.tsv", "# cpand-history.tsv (test)\n# date\tsha\tgen\tsame\ttotal\tby-area\n");
my ($dro, $drrc) = tool('--corpus', 'cpand', 'run', '--dir', $DD, '--pcl', $CFAKE, '--timeout', 10, '--outdir', "$TMP/cpand-out");
like($dro, qr/^CPAN-D: 3 of 4 distributions identical to perl \(75\.0 %\) -- \S+ gen v2-TEST\nfiles: 4 of 5\n(?:drifted: .*\n)?M: 1 of 1\nO: 2 of 3$/m,
     'cpand run: THE NUMBER, the files line, and the number per stratum') or diag($dro);
is($drrc, 0, 'cpand run: exit 0 against its cause table');
like($dro, qr/^drift: 5 admitted programs re-run once: .*--verify-with-perl/m, 'cpand run: the drift pass first');
like(slurp("$TMP/cpand-out/DIST-INC.tsv"), qr{^cpand/\Q$DS{ok}{name}\E\t\Q$DD\E/deps/\Q$PN\E-1\.0/lib\t\Q$DD\E/deps/\Q$LN\E-1\.0/lib$}m,
     'cpand run: the closure\'s lib/ directories from the manifest (the runner\'s --dist-inc)');
is(slurp("$TMP/cpand-out/cpand/$DS{ok}{name}/t/00-ok.t.out"), slurp("$DD/corpus/cpand/$DS{ok}{name}/t/00-ok.t.expect"),
   'cpand run: the command under test got the same -I directories (the stand-in loads the closure as perl did)');
my ($dco) = tool('--corpus', 'cpand', 'classify', '--dir', $DD, '--outdir', "$TMP/cpand-out");
like($dco, qr/^# distributions: 1 of 4 differ /m, 'cpand classify: the group rule');
my ($dxo, $dxrc) = tool('--corpus', 'cpand', 'reduce', '--dir', $DD, '--outdir', "$TMP/cpand-out", '--pcl', $CFAKE, '--max-secs', 120);
is($dxrc, 0, 'cpand reduce: exit 0') or diag($dxo);
like($dxo, qr/^\Q$DS{ok}{name}\E\/t\/01-diff\.t (?:CONVERGED|BUDGET) SILENT: /m, 'cpand reduce: the differing file reduces with its closure on @INC (perl runs it clean)');
($dvo, $dvrc) = tool('--corpus', 'cpand', 'verify', '--dir', $DD);
is($dvrc, 0, 'cpand reduce / run: nothing written into the corpus or its dependencies') or diag($dvo);
# The walk's bounds, resumable slices, the rule's numbers kept.
my ($wo) = tool(@DB, '--dir', "$TMP/cpand-w", '--walk-max', $K);
like(slurp("$TMP/cpand-w/BUILD-INFO"), qr/^walk-ended\tthe walk's bound: $K positions walked$/m, 'cpand build --walk-max: kind 3\'s positions only');
my ($so1) = tool(@DB, '--dir', "$TMP/cpand-s1", '--stratum-size', 1);
like(slurp("$TMP/cpand-s1/BUILD-INFO"), qr/^walk-ended\tthe strata are full: 1 admitted in each$/m, 'cpand build --stratum-size 1: the walk ends when both strata are full');
my $DSL = "$TMP/cpand-sliced";
my ($dso, $dsrc) = tool(@DB, '--dir', $DSL, '--slice', 1);
my $dslices = 1;
while ($dsrc == 3 && $dslices < 80) { ($dso, $dsrc) = tool(@DB, '--dir', $DSL, '--slice', 1); $dslices++ }
is($dsrc, 0, "cpand build --slice: the walk ends after $dslices slices") or diag($dso);
is(slurp("$DSL/WALK.tsv"), slurp("$DD/WALK.tsv"), 'cpand build: the sliced walk is the one-shot walk');
is(slurp("$DSL/CLOSURES.tsv"), slurp("$DD/CLOSURES.tsv"), 'cpand build: closure for closure');
($dso, $dsrc) = tool(@DB, '--dir', $DSL, '--stratum-size', 3);
is($dsrc, 2, 'cpand build: a walk is continued only by the rule it began with');
# THE FIFTH KIND (s553x, --corpus cpanx): the candidates that walk refused xs-dep, nothing built, perl decides.
{
    local $ENV{PCL_CPAND_DIR} = $DD;
    my $XD = "$TMP/cpanx-dir";
    my @XB = ('--corpus', 'cpanx', 'build', '--mirror', "file://$M2", '--file-cap', 2, '--admit-timeout', 5, '--dir', $XD);
    write_file("$ROOT/baselines/cpanx-switches.tsv", "# test\nDEP_XS_PP\t1\tDep-Xs\tlib/Dep/Xs.pm:2\t2\n");
    my ($xb, $xrc2) = tool(@XB);
    is($xrc2, 0, 'cpanx build: exit 0') or diag($xb);
    like($xb, qr/^candidates: the 2 positions the cpand walk gave the verdict xs-dep /m, 'cpanx build: the candidates are the cpand walk\'s xs-dep');
    like($xb, qr/^everyday-smoke: hidden from perl \(compiled modules beside its core\): /m, 'cpanx build: the admission\'s perl sees no compiled module beside its core');
    my %XW = map { my @f = split /\t/; ($f[1] => $f[3]) } grep { !/^#/ } split /\n/, slurp("$XD/WALK.tsv");
    is_deeply(\%XW, { $DS{xs}{name} => 'admitted', $DS{xsneed}{name} => 'needs-xs' }, 'cpanx build: perl decides -- one passes with the XS distribution unbuilt, one needs it');
    my ($need) = grep { $_->{name} eq $DS{xsneed}{name} } map { JSON::PP->new->utf8->decode($_) } split /\n/, slurp("$XD/work/journal.jsonl");
    is_deeply([@$need{qw(unbuilt xs_files asked)}], [[$DS{depxs}{name}], { '00-ok.t' => $DS{depxs}{name} }, { $DS{depxs}{name} => ['Dep::Xs'] }],
              'cpanx build: the unbuilt distribution, the culprit the failure names, and the modules asked of it');
    my ($xm, $xmrc) = tool('--corpus', 'cpanx', 'manifest', '--dir', $XD);
    write_file("$ROOT/baselines/cpanx-corpus.tsv", $xm);
    like($xm, qr/^# closure: \Q$DS{xs}{name}\E\tO\t\S+-1\.0 \Q$DS{depxs}{name}\E-1\.0\txs-unbuilt: \Q$DS{depxs}{name}\E-1\.0$/m, 'cpanx manifest: the closure line names its unbuilt distributions');
    my ($xv, $xvrc) = tool('--corpus', 'cpanx', 'verify', '--dir', $XD);
    is($xvrc, 0, 'cpanx verify: the build matches its manifest') or diag($xv);
    my ($xs2, $xs2rc) = tool('--corpus', 'cpanx', 'switched', '--dir', $XD);
    is($xs2rc, 0, 'cpanx switched: exit 0') or diag($xs2);
    like($xs2, qr/^switched: 1 needs-xs candidates with 1 switches set: admitted=1$/m, 'cpanx switched: the module\'s own plain-Perl switch admits it in the second pass');
    ($xv, $xvrc) = tool('--corpus', 'cpanx', 'verify', '--dir', $XD);
    is($xvrc, 0, 'cpanx switched: nothing written into the corpus') or diag($xv);
    my $wall = `"$^X" "$RealBin/../cpanx-wall.pl" --dir "$XD" 2>&1`;
    like($wall, qr/^WALKED 2 of 2; REACH PERL 2$/m, 'cpanx-wall: the candidates walked and those that reach perl') or diag($wall);
    like($wall, qr/^needs-xs +1 +50\.0 % \S+ \S+ +50\.0 % /m, 'cpanx-wall: a verdict as two shares');
    like($wall, qr/^needs-xs with the switches: admitted 1$/m, 'cpanx-wall: the second pass');
    like($wall, qr/^\Q$DS{depxs}{name}\E +1 +1 +1 +0 +1  Dep::Xs$/m, 'cpanx-wall: the culprit row (no shim: Dep::Xs has no file under lib/)');
    # THE FRESH DRAW OF THE FIFTH KIND (s555x, --corpus cpanxb): the same list after the positions cpanx's walk judged.
    {
        my ($X, $XB) = map { corpus($_) } qw(cpanx cpanxb);
        my %own = map { ($_ => 1) } qw(name label area dir_fn after refuse_deps_of manifest causes history outdir title);
        is_deeply({ map { ($_ => $XB->{$_}) } grep { !$own{$_} } keys %$XB }, { map { ($_ => $X->{$_}) } grep { !$own{$_} } keys %$X },
                  'cpanxb: every number and rule of the descriptor is cpanx\'s (its names, its start and the refusal by name differ)');
        is_deeply([@$XB{qw(label after refuse_deps_of)}], ['CPAN-X2', 'cpanx', ['cpand', 'cpanx']], 'cpanxb: after cpanx, the dependencies of both closure corpora refused');
        local $ENV{PCL_CPANXB_DIR} = '';
        { local $ENV{PCL_CACHE_DIR} = "$TMP/cache"; is(PCLPaths::cpanxb_dir(), "$TMP/cache/cpanxb", 'cpanxb_dir: beside the module cache'); }
        local $ENV{PCL_CPANX_DIR} = "$TMP/cpanx-first";     # a first walk that judged one of the two candidates
        my ($first, $second) = sort { ckey($a) cmp ckey($b) } map { $DS{$_}{name} } qw(xs xsneed);
        write_file("$TMP/cpanx-first/work/journal.jsonl", join '', grep { /"name":"\Q$first\E"/ } map { "$_\n" } split /\n/, slurp("$XD/work/journal.jsonl"));
        my @B2 = ('--corpus', 'cpanxb', 'build', '--mirror', "file://$M2", '--file-cap', 2, '--admit-timeout', 5);
        my ($bo, $brc) = tool(@B2, '--dir', "$TMP/cpanxb-dir");
        is($brc, 0, 'cpanxb build: exit 0') or diag($bo);
        like($bo, qr/^after: the cpanx walk judged 1 of them \(\S+\); 1 are left, the first at position \d+$/m, 'cpanxb build: goes on after the positions the first walk judged');
        my %v = map { my @f = split /\t/; ($f[1] => $f[3]) } grep { !/^#/ } split /\n/, slurp("$TMP/cpanxb-dir/WALK.tsv");
        is_deeply(\%v, { $second => $XW{$second} }, 'cpanxb build: only the candidate not judged is walked, by the same rule');
        my $XMAN = slurp("$ROOT/baselines/cpanx-corpus.tsv");
        my ($sd) = grep { $DS{$_}{name} eq $second } qw(xs xsneed);
        write_file("$ROOT/baselines/cpanx-corpus.tsv", $XMAN . "# dep: $second-1.0\t$DS{$sd}{path}\t" . ('0' x 64) . "\t" . ('0' x 64) . "\n");
        ($bo, $brc) = tool(@B2, '--dir', "$TMP/cpanxb-seen");
        like(slurp("$TMP/cpanxb-seen/WALK.tsv"), qr/^\d+\t\Q$second\E\t\S+\tseen-as-dep\t/m, 'cpanxb build: a distribution an earlier closure loaded is refused by name');
        like(slurp("$TMP/cpanxb-seen/BUILD-INFO"), qr/^closure-refusals\tboard=0, cpanr=0, seen-as-dep=1, /m, 'cpanxb build: and counted by that reason');
        write_file("$ROOT/baselines/cpanx-corpus.tsv", $XMAN);
        # THE SECOND ONE (s558x, --corpus cpanxc): after BOTH earlier walks, every closure corpus in the refusal.
        my $XC = corpus('cpanxc');
        is_deeply({ map { ($_ => $XC->{$_}) } grep { !$own{$_} } keys %$XC }, { map { ($_ => $X->{$_}) } grep { !$own{$_} } keys %$X },
                  'cpanxc: every number and rule of the descriptor is cpanx\'s');
        is_deeply([@$XC{qw(label after refuse_deps_of)}], ['CPAN-X3', ['cpanx', 'cpanxb'], [qw(cpand cpandb cpandc cpanx cpanxb)]],
                  'cpanxc: after both earlier walks, the dependencies of the five closure corpora refused');
        local $ENV{PCL_CPANXC_DIR} = '';
        { local $ENV{PCL_CACHE_DIR} = "$TMP/cache"; is(PCLPaths::cpanxc_dir(), "$TMP/cache/cpanxc", 'cpanxc_dir: beside the module cache'); }
        my %had = map { my $f = "$ROOT/baselines/$_-corpus.tsv"; ($f => -e $f ? slurp($f) : undef) } qw(cpandb cpandc cpanxb);
        write_file($_, $XMAN) for grep { !defined $had{$_} } keys %had;
        my @B3 = ('--corpus', 'cpanxc', 'build', '--mirror', "file://$M2", '--file-cap', 2, '--admit-timeout', 5);
        # a second walk that judged nothing of this list leaves the other candidate; one that judged it leaves none
        write_file("$TMP/cpanxb-none/work/journal.jsonl", slurp("$TMP/cpanx-first/work/journal.jsonl"));
        { local $ENV{PCL_CPANXB_DIR} = "$TMP/cpanxb-none"; ($bo, $brc) = tool(@B3, '--dir', "$TMP/cpanxc-dir"); }
        is($brc, 0, 'cpanxc build: exit 0') or diag($bo);
        like($bo, qr/^after: the cpanx walk judged 1 of them .*\nafter: the cpanxb walk judged 0 of them \(\S+\); 1 are left, the first at position \d+$/m, 'cpanxc build: both walks are read, in turn');
        %v = map { my @f = split /\t/; ($f[1] => $f[3]) } grep { !/^#/ } split /\n/, slurp("$TMP/cpanxc-dir/WALK.tsv");
        is_deeply(\%v, { $second => $XW{$second} }, 'cpanxc build: only the candidate neither walk judged is walked');
        { local $ENV{PCL_CPANXB_DIR} = "$TMP/cpanxb-dir"; ($bo, $brc) = tool(@B3, '--dir', "$TMP/cpanxc-end"); }
        isnt($brc, 0, 'cpanxc build: a list both walks exhausted is an error, not an empty sample');
        like($bo, qr/the cpanxb walk judged every candidate/, 'cpanxc build: and it says which walk ended it');
        for (keys %had) { defined $had{$_} ? write_file($_, $had{$_}) : unlink $_ }
    }
    my ($ub, $dof) = ({ 'A-B' => 1 }, sub { return { 'A::B' => 'A-B', 'A::B::Sub' => 'A-B', 'C::D' => 'C-D' }->{ $_[0] } });
    for my $c (["Can't locate loadable object for module C::D in \@INC", [1, 'C-D'], 'a loadable object'],
               ["Can't locate A/B/Sub.pm in \@INC (you may need", [1, 'A-B'], 'a module of an unbuilt distribution'],
               ["Can't locate C/D.pm in \@INC (you may need", [0], 'a module of another distribution is something else'],
               ["C::D object version 2 does not match bootstrap parameter 1 at", [1, 'C-D'], 'an object of another version'],
               ["not ok 3 - a sum\n", [0], 'a failing row']) {
        is_deeply([PCLRosetta::unbuilt_failure($c->[0], $dof, $ub)], $c->[1], "unbuilt_failure: $c->[2]");
    }
}
write_file($K3MAN, slurp($K3MAN) =~ s/$FSHA2/'f' x 64/er);
($dso, $dsrc) = tool(@DB, '--dir', "$TMP/cpand-pin");
like($dso, qr/pins f{64} -- not THE frame/, 'cpand build: a frame that is not the one kind 3\'s manifest pins is refused');
}   # SKIP: the cpand build / run rows

# =========================================================================
# THE FRESH DRAW OF THE THIRD KIND (s553d): `--corpus cpanrb` -- the cpanr
# descriptor over the same frame and order, on the part 8-b, with a third
# refusal by name.  NO NETWORK: a third synthetic mirror; the frame lies in a
# synthetic cpanr home and is never on the mirror's build path.
# =========================================================================
my $CPANRB = corpus('cpanrb');
{
    my %own = map { ($_ => 1) } qw(name label area half frame_from refuse_deps_of dir_fn manifest causes history outdir title);
    is_deeply({ map { ($_ => $CPANRB->{$_}) } grep { !$own{$_} } keys %$CPANRB }, { map { ($_ => $CPANR->{$_}) } grep { !$own{$_} } keys %$CPANR },
              'cpanrb: every number and rule of the descriptor is cpanr\'s (only its names, its part of the order, the frame\'s home and the third refusal differ)');
    is_deeply([@$CPANRB{qw(name label area frame_from refuse_deps_of dir_fn outdir)}],
              ['cpanrb', 'CPAN-R2', 'cpanrb', 'cpanr', 'cpand', 'cpanrb_dir', '.cpanrb'], 'cpanrb: its own names and home');
    my $digits = sub { my ($h) = @_; return join '', grep { in_half($h, $_) } 0 .. 9, 'a' .. 'f' };
    is_deeply([$digits->($CPANR->{half}), $digits->($CPANRB->{half}), $CPANRB->{half}{other_first}], ['01234567', '89ab', 'cdef'],
              'cpanrb: B1 = 8-b; cpanr\'s half A and the reserved B2 = c-f are outside it');
    local $ENV{PCL_CPANRB_DIR} = "$TMP/cpanrb-elsewhere/";
    is(PCLPaths::cpanrb_dir(), "$TMP/cpanrb-elsewhere", 'cpanrb_dir: $PCL_CPANRB_DIR wins');
    local $ENV{PCL_CPANRB_DIR} = '';
    local $ENV{PCL_CACHE_DIR} = "$TMP/cache";
    is(PCLPaths::cpanrb_dir(), "$TMP/cache/cpanrb", 'cpanrb_dir: else beside the module cache');
}
SKIP: {
skip 'bubblewrap is not available: the cpanrb build / run rows are skipped (the descriptor confines)', 1 if !$CAN_CONFINE;
my $M3 = "$TMP/cpanrb-mirror";
my $R3 = "$TMP/cpanrb-frame-home";
local $ENV{PCL_CPANR_DIR} = $R3;
# A name whose order key begins with one of DIGITS.
my $part_name = sub {
    my ($base, $digits) = @_;
    for my $s ('', 'A' .. 'Z', map { "Z$_" } 'A' .. 'Z') { my $n = "$base$s"; return $n if index($digits, substr(ckey($n), 0, 1)) >= 0 }
    die "no name for $base in $digits";
};
my %RS = (ok    => [$part_name->('Rb-Ok', '89ab'), 'RBOK', 1],
          diff  => [$part_name->('Rb-Diff', '89ab'), 'RBDIFF', 1],
          dep   => [$part_name->('Rb-Dep', '89ab'), 'RBDEP', 0],       # (no tarball: a fetch would be `fetch`)
          board => [$part_name->('Rb-Board', '89ab'), 'RBBOARD', 0],
          halfa => [$part_name->('Rb-Walked', '01234567'), 'RBA', 0],
          b2    => [$part_name->('Rb-Reserved', 'cdef'), 'RBTWO', 0]);
my @PKG3;
for my $role (sort keys %RS) {
    my ($n, $a, $tar) = @{ $RS{$role} };
    my $p = sprintf('%s/%s/%s/%s-1.0.tar.gz', substr($a, 0, 1), substr($a, 0, 2), $a, $n);
    push @{ $RS{$role} }, $p;
    push @PKG3, [($n =~ s/-/::/gr), $p];
    synth_tar("$M3/authors/id/$p", "$n-1.0", { dist_files($n, $role eq 'diff' ? ('t/b-diff.t' => qq{print "1..2\\nok 1\\nok 2 - b\\n";\n}) : ()) }) if $tar;
}
my $FT3 = "File:         02packages.details.txt\nLine-Count:   " . scalar(@PKG3) . "\nLast-Updated: Sat, 05 Dec 2026 18:29:03 GMT\n\n"
        . join('', map { sprintf("%-40s %s %s\n", $_->[0], '1.0', $_->[1]) } sort { $a->[0] cmp $b->[0] } @PKG3);
make_path("$R3/frame", "$M3/modules");
IO::Compress::Gzip::gzip(\$FT3 => "$R3/frame/02packages.details.txt.gz") or die;
my $FSHA3 = Digest::SHA->new(256)->addfile("$R3/frame/02packages.details.txt.gz", 'b')->hexdigest;
write_file("$ROOT/baselines/cpan-board-dists.tsv", "$RS{board}[0]-1.0\tx\n");
write_file("$ROOT/baselines/cpanr-corpus.tsv", "# frame: $FSHA3 modules/02packages.details.txt.gz\n");
write_file("$ROOT/baselines/cpand-corpus.tsv", join("\t", "# dep: $RS{dep}[0]-1.0", $RS{dep}[3], 'a' x 64, 'b' x 64, 'seen-as-dep') . "\n");
my $RD = "$TMP/cpanrb-dir";
my @RB = ('--corpus', 'cpanrb', 'build', '--mirror', "file://$M3", '--admit-timeout', 10);
my ($rbo, $rbrc) = tool('--corpus', 'cpanrb', 'fetch', '--dir', $RD);
is($rbrc, 2, 'cpanrb fetch: refused -- it reads cpanr\'s pinned frame and fetches none');
($rbo, $rbrc) = tool(@RB, '--dir', $RD);
is($rbrc, 0, 'cpanrb build: exit 0') or diag($rbo);
ok(!-e "$RD/frame", 'cpanrb build: no frame of its own (the mirror has none: a fetch would have failed)');
my %RV = map { my @f = split /\t/; ($f[1] => $f[3]) } grep { !/^#/ } split /\n/, slurp("$RD/WALK.tsv");
is_deeply(\%RV, { $RS{ok}[0] => 'admitted', $RS{diff}[0] => 'admitted', $RS{dep}[0] => 'seen-as-dep', $RS{board}[0] => 'board' },
          'cpanrb build: walks 8-b alone; a dependency of the cpand manifest is refused by name (`seen-as-dep`), before any fetch');
my $rinfo = slurp("$RD/BUILD-INFO");
like($rinfo, qr/^half\tB1 \(order key 8-b\.\.\.\)\nhalf-candidates\t4\nother-half-candidates\t1$/m,
     'cpanrb build: the reserved part is counted (c-f alone, not the half cpanr walked)');
like($rinfo, qr/^walk-ended\tthe part RAN OUT: everything it admits$/m, 'cpanrb build: and says which piece of the order ran out');
my $rall = join('', $rbo, $rinfo, map { slurp($_) } "$RD/WALK.tsv", "$RD/build.log", "$RD/work/journal.jsonl", "$RD/refused/REASONS.tsv");
is_deeply([grep { $rall =~ /\Q$_\E/ } $RS{b2}[0], $RS{halfa}[0]], [], 'cpanrb build: no distribution of B2 or of half A is named');
my ($rmo) = tool('--corpus', 'cpanrb', 'manifest', '--dir', $RD);
write_file("$ROOT/baselines/cpanrb-corpus.tsv", $rmo);
like($rmo, qr/^# frame: $FSHA3 /m, 'cpanrb manifest: the same frame\'s pin');
($rbo, $rbrc) = tool('--corpus', 'cpanrb', 'verify', '--dir', $RD);
is($rbrc, 0, 'cpanrb verify: the build matches its manifest') or diag($rbo);
write_file("$ROOT/baselines/cpanrb-causes.tsv", $HEAD);
write_file("$ROOT/baselines/cpanrb-history.tsv", "# cpanrb-history.tsv (test)\n# date\tsha\tgen\tsame\ttotal\tby-area\n");
($rbo, $rbrc) = tool('--corpus', 'cpanrb', 'run', '--dir', $RD, '--pcl', $CFAKE, '--timeout', 10, '--outdir', "$TMP/cpanrb-out");
like($rbo, qr/^CPAN-R2: 1 of 2 distributions identical to perl \(50\.0 %\) -- \S+ gen v2-TEST\nfiles: 2 of 3\ndrifted: 0 files /m,
     'cpanrb run: THE NUMBER under its own label') or diag($rbo);
write_file("$ROOT/baselines/cpand-corpus.tsv", join("\t", "# dep: Other-1.0", 'O/OT/OTHER/Other-1.0.tar.gz', 'a' x 64, 'b' x 64) . "\n");
($rbo, $rbrc) = tool(@RB, '--dir', $RD);
is($rbrc, 2, 'cpanrb build: a walk is continued only with the dependency list it began with');
write_file("$ROOT/baselines/cpanr-corpus.tsv", '# frame: ' . ('f' x 64) . " modules/02packages.details.txt.gz\n");
($rbo, $rbrc) = tool(@RB, '--dir', "$TMP/cpanrb-pin");
like($rbo, qr/pins f{64} -- not THE frame/, 'cpanrb build: a frame that is not the one cpanr\'s manifest pins is refused');
}   # SKIP: the cpanrb build / run rows

# =========================================================================
# THE SECOND FRESH DRAW (s555c): `--corpus cpanrc` -- cpanrb's descriptor on the
# part c-d (e-f stays reserved), refusing by TWO corpora's dependency lists.
# =========================================================================
my $CPANRC = corpus('cpanrc');
{
    my %own = map { ($_ => 1) } qw(name label area half refuse_deps_of dir_fn manifest causes history outdir title);
    is_deeply({ map { ($_ => $CPANRC->{$_}) } grep { !$own{$_} } keys %$CPANRC }, { map { ($_ => $CPANRB->{$_}) } grep { !$own{$_} } keys %$CPANRB },
              'cpanrc: every number and rule of the descriptor is cpanrb\'s (its names, its part of the order and the list it refuses by differ)');
    is_deeply([@$CPANRC{qw(name label area refuse_deps_of dir_fn outdir)}],
              ['cpanrc', 'CPAN-R3', 'cpanrc', ['cpand', 'cpanx'], 'cpanrc_dir', '.cpanrc'], 'cpanrc: its own names and home');
    my $digits = sub { my ($h) = @_; return join '', grep { in_half($h, $_) } 0 .. 9, 'a' .. 'f' };
    is_deeply([$digits->($CPANRC->{half}), $CPANRC->{half}{other_first}], ['cd', 'ef'], 'cpanrc: B2a = c-d; the reserved B2b = e-f is outside it');
    local $ENV{PCL_CPANRC_DIR} = "$TMP/cpanrc-elsewhere/";
    is(PCLPaths::cpanrc_dir(), "$TMP/cpanrc-elsewhere", 'cpanrc_dir: $PCL_CPANRC_DIR wins');
    local $ENV{PCL_CPANRC_DIR} = '';
    local $ENV{PCL_CACHE_DIR} = "$TMP/cache";
    is(PCLPaths::cpanrc_dir(), "$TMP/cache/cpanrc", 'cpanrc_dir: else beside the module cache');
}
SKIP: {
skip 'bubblewrap is not available: the cpanrc build rows are skipped (the descriptor confines)', 1 if !$CAN_CONFINE;
my $R4 = "$TMP/cpanrc-frame-home";
local $ENV{PCL_CPANR_DIR} = $R4;
my $name_in = sub {
    my ($base, $digits) = @_;
    for my $s ('', 'A' .. 'Z', map { "Z$_" } 'A' .. 'Z') { my $n = "$base$s"; return $n if index($digits, substr(ckey($n), 0, 1)) >= 0 }
    die "no name for $base in $digits";
};
# No tarball exists: a name refused before the fetch keeps its reason, any other reads `fetch`.
my %N4 = (free => $name_in->('Rc-Free', 'cd'), ddep => $name_in->('Rc-Ddep', 'cd'), xdep => $name_in->('Rc-Xdep', 'cd'),
          b1 => $name_in->('Rc-Walked', '89ab'), b2b => $name_in->('Rc-Reserved', 'ef'));
my %P4 = map { ($_ => "R/RC/RC\U$_\E/$N4{$_}-1.0.tar.gz") } keys %N4;
my $FT4 = "File:         02packages.details.txt\nLine-Count:   5\nLast-Updated: Sat, 05 Dec 2026 18:29:03 GMT\n\n"
        . join('', sort map { sprintf("%-40s %s %s\n", $N4{$_} =~ s/-/::/gr, '1.0', $P4{$_}) } keys %N4);
make_path("$R4/frame", "$TMP/cpanrc-mirror/modules");
# (the mirror answers for its index, so a missing tarball is that candidate's `fetch`, not an outage)
write_file("$TMP/cpanrc-mirror/modules/02packages.details.txt.gz", "x");
IO::Compress::Gzip::gzip(\$FT4 => "$R4/frame/02packages.details.txt.gz") or die;
write_file("$ROOT/baselines/cpanr-corpus.tsv", '# frame: ' . Digest::SHA->new(256)->addfile("$R4/frame/02packages.details.txt.gz", 'b')->hexdigest
                                               . " modules/02packages.details.txt.gz\n");
write_file("$ROOT/baselines/cpand-corpus.tsv", join("\t", "# dep: $N4{ddep}-1.0", $P4{ddep}, 'a' x 64, 'b' x 64, 'seen-as-dep') . "\n");
write_file("$ROOT/baselines/cpanx-corpus.tsv", join("\t", "# dep: $N4{xdep}-1.0", $P4{xdep}, 'a' x 64, 'b' x 64, 'seen-as-dep') . "\n");
my $D4 = "$TMP/cpanrc-dir";
my ($o4) = tool('--corpus', 'cpanrc', 'build', '--mirror', "file://$TMP/cpanrc-mirror", '--admit-timeout', 10, '--dir', $D4);
my %V4 = map { my @f = split /\t/; ($f[1] => $f[3]) } grep { !/^#/ } split /\n/, slurp("$D4/WALK.tsv");
is_deeply(\%V4, { $N4{free} => 'fetch', $N4{ddep} => 'seen-as-dep', $N4{xdep} => 'seen-as-dep' },
          'cpanrc build: walks c-d alone; a dependency of the cpand OR the cpanx manifest is refused by name, before any fetch') or diag($o4);
my $all4 = join('', $o4, map { slurp($_) } "$D4/WALK.tsv", "$D4/BUILD-INFO", "$D4/build.log", "$D4/work/journal.jsonl");
is_deeply([grep { $all4 =~ /\Q$_\E/ } @N4{qw(b1 b2b)}], [], 'cpanrc build: no distribution of B1 or of the reserved B2b is named');
}   # SKIP: the cpanrc build rows

# =========================================================================
# THE FRESH DRAW OF THE FOURTH KIND (s555d): `--corpus cpandb` -- the cpand
# descriptor on the part 8-b: its candidates are the non-core-dep of the cpanrb
# walk (a synthetic journal and tarball store in cpanrb's home), then the walk
# goes on in the same part.  NO NETWORK: a fourth synthetic mirror.
# =========================================================================
my $CPANDB = corpus('cpandb');
{
    my %own = map { ($_ => 1) } qw(name label area half walk_from refuse_dists_of refuse_deps_of kept_from dir_fn manifest causes history outdir title);
    is_deeply({ map { ($_ => $CPANDB->{$_}) } grep { !$own{$_} } keys %$CPANDB }, { map { ($_ => $CPAND->{$_}) } grep { !$own{$_} } keys %$CPAND },
              'cpandb: every number and rule of the descriptor is cpand\'s (only its names, its part of the order, the walk its candidates come from, the name refusals and the kept stores differ)');
    is_deeply([@$CPANDB{qw(name label area walk_from refuse_dists_of refuse_deps_of dir_fn outdir)}, $CPANDB->{half}],
              ['cpandb', 'CPAN-D2', 'cpandb', 'cpanrb', ['cpanr', 'cpanrb'], ['cpand', 'cpanx'], 'cpandb_dir', '.cpandb', $CPANRB->{half}],
              'cpandb: its own names and home, cpanrb\'s part of the order');
    local $ENV{PCL_CPANDB_DIR} = "$TMP/cpandb-elsewhere/";
    is(PCLPaths::cpandb_dir(), "$TMP/cpandb-elsewhere", 'cpandb_dir: $PCL_CPANDB_DIR wins');
    local $ENV{PCL_CPANDB_DIR} = '';
    local $ENV{PCL_CACHE_DIR} = "$TMP/cache";
    is(PCLPaths::cpandb_dir(), "$TMP/cache/cpandb", 'cpandb_dir: else beside the module cache');
}
# THE SECOND FRESH DRAW OF THE FOURTH KIND (s556r2): `--corpus cpandc`, the cpandb recipe on the part c-d.  The
# recipe's own rows are cpandb's below; these hold what the descriptor changes.
{
    my $CPANDC = corpus('cpandc');
    my %own = map { ($_ => 1) } qw(name label area half walk_from refuse_dists_of refuse_deps_of kept_from dir_fn manifest causes history outdir title);
    is_deeply({ map { ($_ => $CPANDC->{$_}) } grep { !$own{$_} } keys %$CPANDC }, { map { ($_ => $CPANDB->{$_}) } grep { !$own{$_} } keys %$CPANDB },
              'cpandc: every number and rule of the descriptor is cpandb\'s');
    is_deeply([@$CPANDC{qw(name label area walk_from refuse_dists_of refuse_deps_of dir_fn outdir half)}],
              ['cpandc', 'CPAN-D3', 'cpandc', 'cpanrc', ['cpanr', 'cpanrb', 'cpanrc'], ['cpand', 'cpandb', 'cpanx', 'cpanxb'], 'cpandc_dir', '.cpandc',
               { name => 'B2a', word => 'part', first => 'cd', other => 'B2b', other_first => 'ef' }],
              'cpandc: its own names and home, cpanrc\'s part of the order (e, f reserved), every earlier corpus in the refusals by name');
    local $ENV{PCL_CPANDC_DIR} = "$TMP/cpandc-elsewhere/";
    is(PCLPaths::cpandc_dir(), "$TMP/cpandc-elsewhere", 'cpandc_dir: $PCL_CPANDC_DIR wins');
    local $ENV{PCL_CPANDC_DIR} = '';
    local $ENV{PCL_CACHE_DIR} = "$TMP/cache";
    is(PCLPaths::cpandc_dir(), "$TMP/cache/cpandc", 'cpandc_dir: else beside the module cache');
}
# DRAW ROUND 2 OF THE FOURTH KIND (s558r2): `--corpus cpandd`, the same recipe on the part e.
{
    my $CPANDD = corpus('cpandd');
    my %own = map { ($_ => 1) } qw(name label area half walk_from refuse_dists_of refuse_deps_of kept_from dir_fn manifest causes history outdir title);
    is_deeply({ map { ($_ => $CPANDD->{$_}) } grep { !$own{$_} } keys %$CPANDD }, { map { ($_ => $CPANDB->{$_}) } grep { !$own{$_} } keys %$CPANDB },
              'cpandd: every number and rule of the descriptor is cpandb\'s');
    is_deeply([@$CPANDD{qw(name label area walk_from refuse_dists_of refuse_deps_of dir_fn outdir half)}],
              ['cpandd', 'CPAN-D4', 'cpandd', 'cpanrd', ['cpanr', 'cpanrb', 'cpanrc', 'cpanrd'], ['cpand', 'cpandb', 'cpandc', 'cpanx', 'cpanxb'], 'cpandd_dir', '.cpandd',
               { name => 'B2b1', word => 'part', first => 'e', other => 'B2b2', other_first => 'f' }],
              'cpandd: its own names and home, cpanrd\'s part of the order (f reserved), every earlier corpus in the refusals by name');
    local $ENV{PCL_CPANDD_DIR} = "$TMP/cpandd-elsewhere/";
    is(PCLPaths::cpandd_dir(), "$TMP/cpandd-elsewhere", 'cpandd_dir: $PCL_CPANDD_DIR wins');
    local $ENV{PCL_CPANDD_DIR} = '';
    local $ENV{PCL_CACHE_DIR} = "$TMP/cache";
    is(PCLPaths::cpandd_dir(), "$TMP/cache/cpandd", 'cpandd_dir: else beside the module cache');
}
SKIP: {
skip 'bubblewrap is not available: the cpandb build / run rows are skipped (the descriptor confines)', 1 if !$CAN_CONFINE;
my ($M4, $F4, $W4, $K4) = map { "$TMP/cpandb-$_" } qw(mirror frame-home walk-home kept-home);
local $ENV{PCL_CPANR_DIR}  = $F4;
local $ENV{PCL_CPANRB_DIR} = $W4;
local $ENV{PCL_CPAND_DIR}  = $K4;
my $in_part = sub {
    my ($base, $digits, $n) = @_;
    my @n = grep { index($digits, substr(ckey($_), 0, 1)) >= 0 } map { "$base$_" } '', 'A' .. 'Z', map { "Z$_" } 'A' .. 'Z';
    die "no $n names for $base in $digits" if @n < $n;
    return (sort { ckey($a) cmp ckey($b) } @n[0 .. $n - 1]);
};
# The roles IN THE ORDER of the part: the cpanrb walk decided the first four, this walk goes on with the rest.
my @ROLE4 = qw(kept admitted cpanr seen | past pastseen);
my @cn = $in_part->('Db-Cand', '89ab', 6);
my (%D4, @PKG4, $walked4);
for my $role (@ROLE4) {
    if ($role eq '|') { $walked4 = keys %D4; next }
    $D4{$role} = { name => shift(@cn), author => 'DB' . uc $role, req => { 'Db::Near' => 0 } };
}
$D4{near} = { name => ($in_part->('Db-Near', '01234567', 1))[0], author => 'DBNEAR', mod => 'Db::Near', req => { 'Db::Far' => 0 } };
$D4{far}  = { name => ($in_part->('Db-Far', 'cdef', 1))[0],      author => 'DBFAR',  mod => 'Db::Far',  req => {} };
$D4{halfa} = { name => ($in_part->('Db-Walked', '01234567', 1))[0], author => 'DBHA', req => { 'Db::Near' => 0 } };
$D4{b2}    = { name => ($in_part->('Db-Reserved', 'cdef', 1))[0],   author => 'DBBT', req => { 'Db::Near' => 0 } };
# where a tarball lies: the walk's store, an earlier walk's store (the half A dependency), or the mirror alone
my %AT4 = (near => "$K4/work/tarballs", far => "$M4/authors/id", past => "$M4/authors/id", map { ($_ => "$W4/work/tarballs") } qw(kept admitted cpanr seen));
for my $role (sort keys %D4) {
    my $d = $D4{$role};
    $d->{mod} //= $d->{name} =~ s/-/::/gr;
    $d->{path} = sprintf('%s/%s/%s/%s-1.0.tar.gz', substr($d->{author}, 0, 1), substr($d->{author}, 0, 2), $d->{author}, $d->{name});
    push @PKG4, [$d->{mod}, $d->{path}];
    synth_tar("$AT4{$role}/$d->{path}", "$d->{name}-1.0", { 'META.json' => dmeta($d->{name}, $d->{req}), dpm($d->{mod}, $role),
        't/00-ok.t' => ok_t($role, "use Db::Near; use Db::Far; print q(# ), Db::Near::v(), q( ), Db::Far::v(), qq{\\n};\n") }) if $AT4{$role};
}
my $FT4 = "File:         02packages.details.txt\nLine-Count:   " . scalar(@PKG4) . "\nLast-Updated: Sat, 05 Dec 2026 18:29:03 GMT\n\n"
        . join('', map { sprintf("%-40s %s %s\n", $_->[0], '1.0', $_->[1]) } sort { $a->[0] cmp $b->[0] } @PKG4);
make_path("$F4/frame", "$M4/modules");
IO::Compress::Gzip::gzip(\$FT4 => $_) or die for "$F4/frame/02packages.details.txt.gz", "$M4/modules/02packages.details.txt.gz";
my $FSHA4 = Digest::SHA->new(256)->addfile("$F4/frame/02packages.details.txt.gz", 'b')->hexdigest;
my $jl4 = '';
for my $p (1 .. $walked4) {
    my $role = $ROLE4[$p - 1];
    my $d = $D4{$role};
    $jl4 .= JSON::PP->new->canonical->encode({ pos => $p, name => $d->{name}, path => $d->{path}, author => $d->{author},
        verdict => $role eq 'admitted' ? 'admitted' : 'non-core-dep',
        tarball => Digest::SHA->new(256)->addfile("$W4/work/tarballs/$d->{path}", 'b')->hexdigest }) . "\n";
}
write_file("$W4/work/journal.jsonl", $jl4);
my $Z4 = '0' x 64;
write_file("$ROOT/baselines/cpan-board-dists.tsv", "Not-A-Candidate-1.0\tx\n");
write_file("$ROOT/baselines/cpanr-corpus.tsv", "# frame: $FSHA4 modules/02packages.details.txt.gz\n");
write_file("$ROOT/baselines/cpanrb-corpus.tsv", "# dist: $D4{cpanr}{name}\t$D4{cpanr}{path}\t$Z4\t$Z4\n");
write_file("$ROOT/baselines/cpand-corpus.tsv", "# dep: $D4{seen}{name}-1.0\t$D4{seen}{path}\t$Z4\t$Z4\tseen-as-dep\n");
write_file("$ROOT/baselines/cpanx-corpus.tsv", "# dep: $D4{pastseen}{name}-1.0\t$D4{pastseen}{path}\t$Z4\t$Z4\n");
my $BD = "$TMP/cpandb-dir";
my @BB = ('--corpus', 'cpandb', 'build', '--mirror', "file://$M4", '--admit-timeout', 10);
my ($bbo, $bbrc) = tool(@BB, '--dir', $BD);
is($bbrc, 0, 'cpandb build: exit 0') or diag($bbo);
my %V4 = map { my @f = split /\t/; ($f[1] => $f[3]) } grep { !/^#/ } split /\n/, slurp("$BD/WALK.tsv");
is_deeply(\%V4, { $D4{kept}{name} => 'admitted', $D4{admitted}{name} => 'kind3:admitted', $D4{cpanr}{name} => 'cpanr', $D4{seen}{name} => 'seen-as-dep',
                  $D4{past}{name} => 'admitted', $D4{pastseen}{name} => 'seen-as-dep' },
          'cpandb build: the cpanrb walk\'s non-core-dep are the candidates, the walk goes on past it; a CPAN-R2 member and a CPAN-D or CPAN-X dependency are refused by name');
like(slurp("$BD/BUILD-INFO"), qr/^closure-refusals\tboard=0, cpanr=1, seen-as-dep=2, /m, 'cpandb build: the name refusals counted by reason');
like(slurp("$BD/work/deps.jsonl"), qr/"fetched":0,"path":"\Q$D4{near}{path}\E"/, 'cpandb build: a dependency an earlier walk kept is read from its store, never fetched again');
my $all4 = join('', $bbo, map { slurp("$BD/$_") } qw(WALK.tsv CLOSURES.tsv BUILD-INFO work/journal.jsonl));
is_deeply([grep { $all4 =~ /\Q$_\E/ } map { $D4{$_}{name} } qw(halfa b2)], [], 'cpandb build: no candidate of half A or of B2 is named');
my ($bmo) = tool('--corpus', 'cpandb', 'manifest', '--dir', $BD);
write_file("$ROOT/baselines/cpandb-corpus.tsv", $bmo);
like($bmo, qr/^# dep: \Q$D4{far}{name}\E-1\.0\t.*\tseen-as-dep$/m, 'cpandb manifest: a dependency of the reserved part c-f is marked');
like($bmo, qr/^# dep: \Q$D4{near}{name}\E-1\.0\t\S+\t[0-9a-f]{64}\t[0-9a-f]{64}$/m, 'cpandb manifest: one of half A (walked long ago, not reserved) is not');
($bbo, $bbrc) = tool('--corpus', 'cpandb', 'verify', '--dir', $BD);
is($bbrc, 0, 'cpandb verify: the build matches its manifest') or diag($bbo);
write_file("$ROOT/baselines/cpandb-causes.tsv", $HEAD);
write_file("$ROOT/baselines/cpandb-history.tsv", "# cpandb-history.tsv (test)\n# date\tsha\tgen\tsame\ttotal\tby-area\n");
($bbo, $bbrc) = tool('--corpus', 'cpandb', 'run', '--dir', $BD, '--pcl', $CFAKE, '--timeout', 10, '--outdir', "$TMP/cpandb-out");
like($bbo, qr/^CPAN-D2: 2 of 2 distributions identical to perl \(100\.0 %\) -- \S+ gen v2-TEST\nfiles: 2 of 2\n(?:drifted: .*\n)?O: 2 of 2$/m,
     'cpandb run: THE NUMBER under its own label, per stratum') or diag($bbo);
write_file("$ROOT/baselines/cpanx-corpus.tsv", "# dep: Other-1.0\tO/OT/OTHER/Other-1.0.tar.gz\t$Z4\t$Z4\n");
($bbo, $bbrc) = tool(@BB, '--dir', $BD);
is($bbrc, 2, 'cpandb build: a walk is continued only with the dependency lists it began with');
}   # SKIP: the cpandb build / run rows

# =========================================================================
# THE SECOND MIRROR (s558r1): a tarball the first mirror does not give is asked of the second, by the same path; `fetch`
# is a verdict only when BOTH say it does not exist; any other failure is an outage and decides nothing.  No network: a
# stub `curl` first in PATH answers from a table (URL TAB HTTP code; absent = 404).
# =========================================================================
SKIP: {
    skip 'bubblewrap is not available: the second-mirror rows are skipped (the descriptor confines)', 9 if !$CAN_CONFINE;
    my $R6 = "$TMP/mirror2-frame-home";
    local $ENV{PCL_CPANR_DIR} = $R6;
    # (an earlier block left a synthetic cpanrb manifest: the closing verify of this build has none to read)
    my $MB = "$ROOT/baselines/cpanrb-corpus.tsv";
    rename($MB, "$MB.aside") or die if -f $MB;
    my %N6;
    for my $k (qw(moved gone down)) {
        for my $s ('', 'A' .. 'Z', map { my $a = $_; map { "$a$_" } 'A' .. 'Z' } 'A' .. 'Z') {
            $N6{$k} = "Mi-\u$k$s";
            last if index('89ab', substr(ckey($N6{$k}), 0, 1)) >= 0;
        }
    }
    my %P6 = map { ($_ => "M/MI/MI\U$_\E/$N6{$_}-1.0.tar.gz") } keys %N6;
    my $FT6 = "File:         02packages.details.txt\nLine-Count:   3\nLast-Updated: Sat, 05 Dec 2026 18:29:03 GMT\n\n"
            . join('', sort map { sprintf("%-40s %s %s\n", $N6{$_} =~ s/-/::/gr, '1.0', $P6{$_}) } keys %N6);
    make_path("$R6/frame", "$TMP/stub-bin");
    IO::Compress::Gzip::gzip(\$FT6 => "$R6/frame/02packages.details.txt.gz") or die;
    write_file("$ROOT/baselines/cpanr-corpus.tsv", '# frame: ' . Digest::SHA->new(256)->addfile("$R6/frame/02packages.details.txt.gz", 'b')->hexdigest
                                                   . " modules/02packages.details.txt.gz\n");
    write_file("$ROOT/baselines/cpand-corpus.tsv", join("\t", '# dep: Mi-None-1.0', 'M/MI/MINONE/Mi-None-1.0.tar.gz', 'a' x 64, 'b' x 64, 'seen-as-dep') . "\n");
    write_file("$TMP/stub-bin/curl", "#!$^X\n" . <<'STUB');
my ($out, $url);
while (@ARGV) { my $a = shift; if ($a eq '-o') { $out = shift } elsif ($a eq '--') { $url = shift } }
open my $l, '>>', "$ENV{STUB_CURL}.log" or die; print $l "$url\n"; close $l;
my %t; open my $h, '<', $ENV{STUB_CURL} or die; while (<$h>) { chomp; my ($u, $c) = split /\t/; $t{$u} = $c }
my $code = $t{$url} // 404;
if ($code == 200) { open my $o, '>', $out or die; print $o "not a tarball\n"; close $o }
print $code;
exit($code >= 400 ? 22 : 0);
STUB
    chmod 0755, "$TMP/stub-bin/curl";
    local $ENV{PATH} = "$TMP/stub-bin:$ENV{PATH}";
    local $ENV{STUB_CURL} = "$TMP/stub-curl.tsv";
    my ($M1, $M2) = ('https://cpan.metacpan.org', 'https://www.cpan.org');
    my $D6 = "$TMP/mirror2-dir";
    my $walk = sub {
        my ($down1, $down2) = @_;
        my %t = ("$M1/authors/id/$P6{moved}" => 503, "$M2/authors/id/$P6{moved}" => 200, "$M1/authors/id/$P6{gone}" => 404, "$M2/authors/id/$P6{gone}" => 410,
                 "$M1/authors/id/$P6{down}" => $down1, "$M2/authors/id/$P6{down}" => $down2);
        write_file($ENV{STUB_CURL}, join('', map { "$_\t$t{$_}\n" } sort keys %t));
        unlink "$ENV{STUB_CURL}.log";
        my ($o, $rc) = tool('--corpus', 'cpanrb', 'build', '--mirror', $M1, '--dir', $D6);
        my %j = map { ($_->{name} => $_) } map { JSON::PP->new->utf8->decode($_) } -e "$D6/work/journal.jsonl" ? split(/\n/, slurp("$D6/work/journal.jsonl")) : ();
        return ($o, $rc, \%j);
    };
    my ($o6, $rc6, $j6) = $walk->(503, 503);
    ok($rc6 != 0, 'second mirror: 503 from both is an outage, the build stops') or diag($o6);
    like($o6, qr/an OUTAGE of the mirrors .*stops undecided at \Q$N6{down}\E/, 'second mirror: and says where');
    ok(!$j6->{ $N6{down} }, 'second mirror: and that candidate is undecided, never `fetch`');
    ($o6, $rc6, $j6) = $walk->(404, 429);
    ok($rc6 != 0 && !$j6->{ $N6{down} }, 'second mirror: 404 from one and 429 from the other is an outage too') or diag($o6);
    ($o6, $rc6, $j6) = $walk->(200, 404);
    is($rc6, 0, 'second mirror: the next slice goes on') or diag($o6);
    is_deeply([map { [@{ $j6->{ $N6{$_} } }{qw(verdict fetched)}] } qw(moved down)], [['unpack', $M2], ['unpack', $M1]],
              'second mirror: a 503 of the first is fetched from the second; the journal names the mirror of each tarball');
    is($j6->{ $N6{gone} }{verdict}, 'fetch', 'second mirror: gone from both (404, 410) is the verdict `fetch`');
    like(slurp("$D6/BUILD-INFO"), qr/^tarball-sources\t\Q$M1=1, $M2=1\E$/m, 'second mirror: BUILD-INFO counts the sources');
    unlike(slurp("$ENV{STUB_CURL}.log"), qr/\Q$M2\E.*\Q$N6{down}\E/, 'second mirror: not asked when the first answers');
    rename("$MB.aside", $MB) or die if -f "$MB.aside";
}

# =========================================================================
# DRAW ROUND 1 OF THE BUDGET (s556r1): `--corpus cpanrd` -- cpanrc's descriptor on
# the part e (f stays reserved), refusing by FOUR corpora's dependency lists.
# =========================================================================
my $CPANRD = corpus('cpanrd');
{
    my %own = map { ($_ => 1) } qw(name label area half refuse_deps_of dir_fn manifest causes history outdir title);
    is_deeply({ map { ($_ => $CPANRD->{$_}) } grep { !$own{$_} } keys %$CPANRD }, { map { ($_ => $CPANRC->{$_}) } grep { !$own{$_} } keys %$CPANRC },
              'cpanrd: every number and rule of the descriptor is cpanrc\'s (its names, its part of the order and the lists it refuses by differ)');
    is_deeply([@$CPANRD{qw(name label area refuse_deps_of dir_fn outdir)}],
              ['cpanrd', 'CPAN-R4', 'cpanrd', ['cpand', 'cpanx', 'cpandb', 'cpanxb'], 'cpanrd_dir', '.cpanrd'], 'cpanrd: its own names and home');
    my $digits = sub { my ($h) = @_; return join '', grep { in_half($h, $_) } 0 .. 9, 'a' .. 'f' };
    is_deeply([$digits->($CPANRD->{half}), $CPANRD->{half}{other_first}], ['e', 'f'], 'cpanrd: B2b1 = e; the reserved B2b2 = f is outside it');
    local $ENV{PCL_CPANRD_DIR} = "$TMP/cpanrd-elsewhere/";
    is(PCLPaths::cpanrd_dir(), "$TMP/cpanrd-elsewhere", 'cpanrd_dir: $PCL_CPANRD_DIR wins');
    local $ENV{PCL_CPANRD_DIR} = '';
    local $ENV{PCL_CACHE_DIR} = "$TMP/cache";
    is(PCLPaths::cpanrd_dir(), "$TMP/cache/cpanrd", 'cpanrd_dir: else beside the module cache');
}
# DRAW ROUND 2 (s558r1): `--corpus cpanre` -- cpanrd's descriptor on the last part, f; a FIFTH dependency list.
{
    my $CPANRE = corpus('cpanre');
    my %own = map { ($_ => 1) } qw(name label area half refuse_deps_of dir_fn manifest causes history outdir title);
    is_deeply({ map { ($_ => $CPANRE->{$_}) } grep { !$own{$_} } keys %$CPANRE }, { map { ($_ => $CPANRD->{$_}) } grep { !$own{$_} } keys %$CPANRD },
              'cpanre: every number and rule of the descriptor is cpanrd\'s (its names, its part of the order and the lists it refuses by differ)');
    is_deeply([@$CPANRE{qw(name label area refuse_deps_of dir_fn outdir)}],
              ['cpanre', 'CPAN-R5', 'cpanre', ['cpand', 'cpanx', 'cpandb', 'cpanxb', 'cpandc'], 'cpanre_dir', '.cpanre'], 'cpanre: its own names and home');
    is_deeply([join('', grep { in_half($CPANRE->{half}, $_) } 0 .. 9, 'a' .. 'f'), $CPANRE->{half}{other_first}], ['f', ''], 'cpanre: B2b2 = f; no part is left reserved');
    local $ENV{PCL_CPANRE_DIR} = "$TMP/cpanre-elsewhere/";
    is(PCLPaths::cpanre_dir(), "$TMP/cpanre-elsewhere", 'cpanre_dir: $PCL_CPANRE_DIR wins');
    local $ENV{PCL_CPANRE_DIR} = '';
    local $ENV{PCL_CACHE_DIR} = "$TMP/cache";
    is(PCLPaths::cpanre_dir(), "$TMP/cache/cpanre", 'cpanre_dir: else beside the module cache');
}
# CORPUS walks the names of @$deps' dependencies and a free one in DIGIT; the names in @$not are never written anywhere.
sub draw_build_rows {
    my ($corpus, $digit, $deps, $not) = @_;
    my $R5 = "$TMP/$corpus-frame-home";
    local $ENV{PCL_CPANR_DIR} = $R5;
    my $name_in = sub {
        my ($base, $digits) = @_;
        for my $s ('', 'A' .. 'Z', map { my $a = $_; map { "$a$_" } 'A' .. 'Z' } 'A' .. 'Z') { my $n = "$base$s"; return $n if index($digits, substr(ckey($n), 0, 1)) >= 0 }
        die "no name for $base in $digits";
    };
    # No tarball exists: a name refused before the fetch keeps its reason, any other reads `fetch`.
    my %N5 = (free => $name_in->('Rd-Free', $digit), (map { ($_ => $name_in->("Rd-\u$_", $digit)) } @$deps),
              not0 => $name_in->('Rd-Walked', $not->[0]), not1 => $name_in->('Rd-Reserved', $not->[1]));
    my %P5 = map { ($_ => "R/RD/RD\U$_\E/$N5{$_}-1.0.tar.gz") } keys %N5;
    my $FT5 = "File:         02packages.details.txt\nLine-Count:   7\nLast-Updated: Sat, 05 Dec 2026 18:29:03 GMT\n\n"
            . join('', sort map { sprintf("%-40s %s %s\n", $N5{$_} =~ s/-/::/gr, '1.0', $P5{$_}) } keys %N5);
    make_path("$R5/frame", "$TMP/$corpus-mirror/modules");
    # (the mirror answers for its index, so a missing tarball is that candidate's `fetch`, not an outage)
    write_file("$TMP/$corpus-mirror/modules/02packages.details.txt.gz", "x");
    IO::Compress::Gzip::gzip(\$FT5 => "$R5/frame/02packages.details.txt.gz") or die;
    write_file("$ROOT/baselines/cpanr-corpus.tsv", '# frame: ' . Digest::SHA->new(256)->addfile("$R5/frame/02packages.details.txt.gz", 'b')->hexdigest
                                                   . " modules/02packages.details.txt.gz\n");
    write_file("$ROOT/baselines/$_-corpus.tsv", join("\t", "# dep: $N5{$_}-1.0", $P5{$_}, 'a' x 64, 'b' x 64, 'seen-as-dep') . "\n") for @$deps;
    my $D5 = "$TMP/$corpus-dir";
    my ($o5) = tool('--corpus', $corpus, 'build', '--mirror', "file://$TMP/$corpus-mirror", '--admit-timeout', 10, '--dir', $D5);
    my %V5 = map { my @f = split /\t/; ($f[1] => $f[3]) } grep { !/^#/ } split /\n/, slurp("$D5/WALK.tsv");
    is_deeply(\%V5, { $N5{free} => 'fetch', map { ($N5{$_} => 'seen-as-dep') } @$deps },
              "$corpus build: walks $digit alone; a dependency of any of the " . @$deps . ' closure manifests is refused by name, before any fetch') or diag($o5);
    my $all5 = join('', $o5, map { slurp($_) } "$D5/WALK.tsv", "$D5/BUILD-INFO", "$D5/build.log", "$D5/work/journal.jsonl");
    is_deeply([grep { $all5 =~ /\Q$_\E/ } @N5{qw(not0 not1)}], [], "$corpus build: no distribution of another part (keys @$not) is named");
    like(slurp("$D5/BUILD-INFO"), $digit eq 'f' ? qr/; no part of the order is left reserved$/m : qr/; part B2b2 \(keys f\.\.\.\) is reserved, unseen$/m, "$corpus build: BUILD-INFO says what is left reserved");
}
SKIP: {
skip 'bubblewrap is not available: the cpanrd and cpanre build rows are skipped (the descriptors confine)', 6 if !$CAN_CONFINE;
draw_build_rows('cpanrd', 'e', [qw(cpand cpanx cpandb cpanxb)], ['cd', 'f']);
draw_build_rows('cpanre', 'f', [qw(cpand cpanx cpandb cpanxb cpandc)], ['cd', 'e']);
}   # SKIP: the cpanrd and cpanre build rows

done_testing();
