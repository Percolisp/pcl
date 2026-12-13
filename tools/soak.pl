#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# soak.pl -- run ONE program for minutes to an hour, under PCL or under real
# perl, and sample what a long-running process shows over TIME: resident
# memory, its high-water mark, open descriptors, threads, CPU, the program's
# own progress and -- under PCL -- SBCL's garbage-collector events (task
# #2945, s551b; docs/soak-test.md).
#
# Usage:
#   tools/soak.pl PROG.pl [--minutes N] [--sample SECONDS] [--perl]
#                 [--out FILE.tsv] [--mem SIZE] [--swap SIZE] [--nofile N]
#                 [--hup-at SECONDS]... [--term-grace SECONDS]
#                 [--warmup-max SECONDS] [--pcl CMD] [--no-gc-log]
#                 [--no-feeder] [--feed ARG]... [--cwd DIR] [--keep] [--no-cap]
#                 [-- PROGRAM ARGS]
#
# THE CHILD.  PROG runs as `<root>/pcl PROG ARGS` (the tree's own driver, as
# tools/everyday-smoke.pl runs it: a runner chooses WHAT to load, never HOW
# SBCL starts) or, with --perl, as `perl PROG ARGS` -- the perl twin, whose
# curve is the reference.  Both sides get the same world: the environment of
# PCLEveryday::child_env, a fresh temporary directory in $SOAK_DIR (made and
# removed by this tool: the programs keep every file there), a FIXED cwd --
# --cwd, default PROG's own directory: PCL's script cache keys on the cwd
# (docs/caching.md 2c), so a fresh cwd per run would make every soak run a
# first run that transpiles the program again and leaves one more cache entry,
# which a service started from its working directory is not --, stdin
# /dev/null, the soft
# descriptor limit --nofile (default 1024: what a login session or a systemd
# service gives a process), and a memory cap: the child runs in its own
# systemd scope, MemoryMax=--mem (default 2G), MemorySwapMax=--swap (default
# 256M), so a leak kills the child, never the box.  Without a usable
# `systemd-run --user --scope` the tool refuses unless --no-cap is given.
#
# THE PROGRESS PROTOCOL (ONE protocol, on the child's STDERR):
#   SOAK <iterations>          progress: printed after the FIRST full
#                              iteration (it starts the soak clock) and then
#                              at most about once a second
#   SOAK-SIG <NAME> <iter>     printed by the program's %SIG handler when it
#                              runs (the latency is measured from the send)
#   SOAK-INFO <text>           a fact the program reports (kept, printed)
# and on its STDOUT one line `RESULT ...` at the end: for the same iteration
# count it must be identical under perl and PCL.  Every other STDERR line is
# kept in FILE.stderr; the last 20 are printed when the child dies early.
#
# A FEEDER.  A program whose first 40 lines hold `# soak-feeder: FILE ARGS`
# gets FILE (beside it) started first, always under real perl, in its own
# capped scope with the same $SOAK_DIR (a log writer, a client): the load
# generator is the same for both sides and is not what is measured.  --feed
# ARG appends to its arguments; --no-feeder starts none.
#
# THE CLOCK.  The warm-up -- a first run transpiles and compiles the program
# (docs/caching.md) -- ends at the first `SOAK` line; the soak clock starts
# there and runs --minutes (default 1).  At its end the child gets SIGTERM;
# after --term-grace seconds (default 30) SIGKILL.  --hup-at S sends SIGHUP S
# seconds into the soak (repeatable).  A child that exits before the deadline
# is a RESULT (`end=selfexit` when it finished with status 0 after its first
# iteration, else `end=early`) with its time, exit status and last stderr
# lines -- never a silent short run.  No first iteration within --warmup-max
# seconds (default 900) is `end=nostart`.
#
# THE TSV (--out, default ./soak-<prog>-<side>.tsv): `#` lines (the run's
# facts, and at the end the summary), a header row, then one row every
# --sample seconds (default 10):
#   t_s phase rss_kb hwm_kb fds threads cpu_s iterations gc_count gc_trigger_kb
# phase w = warm-up, s = soak.  rss/hwm/threads from /proc/PID/status (VmRSS,
# VmHWM, Threads), fds = entries of /proc/PID/fd, cpu_s = utime + stime.
#
# THE GC COLUMNS (PCL only; `-` for perl).  SBCL's counters (bytes consed, GC
# run time) can be read only INSIDE the image, and this batch adds no runtime
# hook (task #6520 files it).  What SBCL gives from OUTSIDE is its C runtime's
# GC log: with SBCL_DYNDEBUG__GENCGC_VERBOSE=1 in the environment (set here
# unless --no-gc-log) the runtime prints `Next gc when N bytes have been
# consed` on stderr after every collection.  gc_count counts those lines;
# gc_trigger_kb is the last N / 1024 = the heap in use after that collection
# PLUS the nursery (bytes-consed-between-gcs, a constant of the run: 51.2 MB
# with SBCL's 1 GB default heap) -- so its SLOPE is the slope of the live heap
# after collection, the leak signal RSS hides (SBCL keeps freed pages
# resident).  BUT a collection of the nursery leaves the garbage already
# PROMOTED to an older generation in place until that generation is
# collected (logproc: every ~210 collections, ~11 minutes), so the figure
# climbs between those and DROPS at them: the leak signal is the FLOOR --
# gc_drops counts the drops (> 5 % and > 1 MB), gc_floor_q2_kb /
# gc_floor_q4_kb are the lowest figures of the soak's second and last
# quarter.  A floor judges memory only if its quarter holds a drop or the
# figure stays within ~2 % (nothing promoted to wait for).
#
# THE GC PAUSES (PCL only; `-` for perl, with --no-gc-log, or for a tree
# without the hook).  The child also gets PCL_GC_LOG=OUT.gc.tsv (task #6520,
# s551c): the runtime appends one row per collection -- `t_s gcs pause_ms
# cpu_ms gen consed_bytes dynamic_bytes`, a block per process headed `#
# pcl-gc-log pid=N start_epoch=E`, a `# summary` line at exit
# (docs/soak-test.md "The GC log").  The rows of the CHILD's block (its pid;
# else the last block) that fall inside the soak give gc_pause_max_ms and
# gc_pause_p99_ms (nearest rank) -- `-` when the soak holds no collection.  A
# row covers `gcs` collections (normally one; their pauses summed), so both
# can only overstate.
#
# THE SUMMARY (stdout, and as the TSV's last `#` line), one line:
#   SOAK: PROG minutes=N iterations=I rss_start=.. rss_end=.. rss_max=..
#     rss_slope_kb_per_min=.. fds_start=.. fds_max=.. fds_end=.. exit=..
#     side=.. end=.. warmup_s=.. iter_per_s=.. hwm_kb=.. cpu_s=.. gc=.. gc_warmup=..
#     gc_trigger_start_kb=.. gc_trigger_end_kb=.. gc_trigger_slope_kb_per_min=..
#     gc_drops=.. gc_floor_q2_kb=.. gc_floor_q4_kb=.. gc_pause_max_ms=.. gc_pause_p99_ms=..
#     hup_ms=.. term_ms=.. exit_ms=.. result=..
# (memory in kB; the slopes by least squares over the SECOND HALF of the soak
# rows -- the first half holds what is left of the warm-up; exit = the status,
# `sigN` for a signal; hup_ms / term_ms = from the send to the handler's
# SOAK-SIG line, `lost` if none came, `-` if none was sent; exit_ms = from the
# SIGTERM to the exit; result = the first 8 hex digits of the RESULT line's
# MD5, `none` without one).  Then `SOAK-RESULT: <the RESULT line>`, every
# `SOAK-INFO:` line, and for an early end `SOAK-STDERR-TAIL:` lines.
#
# Exit status: 0 = the run went as planned (the deadline was met, or the
# program finished by itself with status 0), 1 = it did not, 2 = usage.
#
# Its test: tools/t/soak.t (a 20-second run of a trivial program under perl
# and under PCL; skipped without /proc or systemd-run).
use strict;
use warnings;
use FindBin;
use lib "$FindBin::RealBin/lib";
use PCLPaths ();
use PCLProc ();
use PCLEveryday ();
use Getopt::Long qw(GetOptionsFromArray);
use IO::Select;
use POSIX qw(WNOHANG);
use Time::HiRes qw(time);
use File::Temp qw(tempdir);
use File::Path qw(remove_tree);
use File::Basename qw(basename dirname);
use File::Spec;
use Digest::MD5 qw(md5_hex);
use Text::ParseWords qw(shellwords);

my $ROOT = PCLPaths::root($FindBin::RealBin);

# ------------------------------------------------------------------ options
my %opt = (minutes => 1, sample => 10, mem => '2G', swap => '256M', nofile => 1024,
           'term-grace' => 30, 'warmup-max' => 900, hup => [], feed => []);
my @argv = @ARGV;
my @prog_args;
if (my ($i) = grep { $argv[$_] eq '--' } 0 .. $#argv) {
    @prog_args = @argv[$i + 1 .. $#argv];
    splice @argv, $i;
}
GetOptionsFromArray(\@argv, \%opt, 'minutes=f', 'sample=f', 'perl', 'out=s', 'mem=s', 'swap=s',
                    'nofile=i', 'hup-at=f' => $opt{hup}, 'term-grace=f', 'warmup-max=f', 'pcl=s',
                    'cwd=s', 'no-gc-log', 'no-feeder', 'feed=s' => $opt{feed}, 'keep', 'no-cap', 'help')
    or usage();
usage(0) if $opt{help};
usage() if @argv != 1;
my $PROG = File::Spec->rel2abs($argv[0]);
-f $PROG or die "soak: $argv[0]: no such file\n";
$opt{sample} > 0 && $opt{minutes} > 0 or usage();
my $SIDE  = $opt{perl} ? 'perl' : 'pcl';
my $NAME  = basename($PROG, '.pl');
my $OUT   = File::Spec->rel2abs($opt{out} // "soak-$NAME-$SIDE.tsv");
my $CWD   = File::Spec->rel2abs($opt{cwd} // dirname($PROG));
-d $CWD or die "soak: --cwd $CWD is not a directory\n";

sub usage {
    my ($rc) = @_;
    print STDERR "usage: tools/soak.pl PROG.pl [--minutes N] [--sample S] [--perl] [--out FILE.tsv]\n"
               . "         [--mem SIZE] [--swap SIZE] [--nofile N] [--hup-at S]... [--term-grace S]\n"
               . "         [--warmup-max S] [--pcl CMD] [--no-gc-log] [--no-feeder] [--feed ARG]...\n"
               . "         [--cwd DIR] [--keep] [--no-cap] [-- PROGRAM ARGS]   (the header of tools/soak.pl says more)\n";
    exit($rc // 2);
}

# --------------------------------------------------------------- the world
-d '/proc/self/fd' or die "soak: /proc is needed (Linux): the samples are read from /proc/PID\n";
my @SCOPE = $opt{'no-cap'} ? () : scope_base();

# The scope command, or a die naming --no-cap.  `--expand-environment=no`
# (systemd >= 254) keeps a `$` in a program argument a `$`; an older
# systemd-run expands nothing and does not know the switch.
sub scope_base {
    if (_have('systemd-run')) {
        for my $x (['--expand-environment=no'], []) {
            my @p = ('systemd-run', '--user', '--scope', '-q', @$x);
            return @p if system({ $p[0] } @p, '-p', 'MemoryMax=64M', 'true') == 0;
        }
    }
    die "soak: no usable `systemd-run --user --scope` here, so the child cannot be capped;\n"
      . "      --no-cap runs it uncapped (a leak then reaches the whole machine)\n";
}

# The prefix that caps one child at MEM / SWAP (empty under --no-cap).
sub cap {
    my ($mem, $swap) = @_;
    return () if !@SCOPE;
    return (@SCOPE, '-p', "MemoryMax=$mem", '-p', "MemorySwapMax=$swap");
}

sub _have {
    my ($cmd) = @_;
    for my $d (split /:/, $ENV{PATH} // '') { return 1 if -x "$d/$cmd" }
    return 0;
}

# The command under test, and its feeder.
my @RUN = $opt{perl} ? ($^X) : ($opt{pcl} ? shellwords($opt{pcl}) : ("$ROOT/pcl"));
my @FEEDER = $opt{'no-feeder'} ? () : feeder_command($PROG);

sub feeder_command {
    my ($prog) = @_;
    open my $fh, '<', $prog or die "soak: $prog: $!\n";
    while (my $l = <$fh>) {
        last if $. > 40;
        next if $l !~ /^#\s*soak-feeder:\s*(.+?)\s*$/;
        my ($file, @a) = shellwords($1);
        my $path = File::Spec->rel2abs($file, dirname($prog));
        -f $path or die "soak: $prog names the feeder $file, which is not at $path\n";
        return ($^X, $path, @a, @{ $opt{feed} });
    }
    return ();
}

my $DIR = tempdir("soak-$NAME-XXXXXX", TMPDIR => 1);
my $ENV_CHILD = PCLEveryday::child_env();
$ENV_CHILD->{SOAK_DIR} = $DIR;
$ENV_CHILD->{SBCL_DYNDEBUG__GENCGC_VERBOSE} = 1 if $SIDE eq 'pcl' && !$opt{'no-gc-log'};
my $GC_LOG = "$OUT.gc.tsv";
unlink $GC_LOG;
$ENV_CHILD->{PCL_GC_LOG} = $GC_LOG if $SIDE eq 'pcl' && !$opt{'no-gc-log'};

# ------------------------------------------------------------------ start
open my $TSV, '>', $OUT or die "soak: $OUT: $!\n";
open my $ERRLOG, '>', "$OUT.stderr" or die "soak: $OUT.stderr: $!\n";
my $T0 = time;
my $started = localtime;
printf $TSV "# soak.pl %s side=%s sha=%s gen=%s started=%s\n", $PROG, $SIDE, sha(), generation(), $started;
printf $TSV "# minutes=%s sample=%s mem=%s swap=%s nofile=%d cap=%s hup_at=%s cwd=%s run=%s args=%s feeder=%s\n",
    $opt{minutes}, $opt{sample}, $opt{mem}, $opt{swap}, $opt{nofile}, (@SCOPE ? 'scope' : 'none'),
    (join(',', @{ $opt{hup} }) || '-'), $CWD, join(' ', @RUN), (join(' ', @prog_args) || '-'),
    (@FEEDER ? join(' ', map { basename($_) } @FEEDER[1 .. $#FEEDER]) : '-');
print $TSV join("\t", qw(t_s phase rss_kb hwm_kb fds threads cpu_s iterations gc_count gc_trigger_kb)), "\n";
$TSV->autoflush(1);
$ERRLOG->autoflush(1);

my ($feeder_pid, $feeder_log);
if (@FEEDER) {
    $feeder_log = "$OUT.feeder.log";
    $feeder_pid = spawn(\@FEEDER, $feeder_log, undef, [cap('512M', '64M')]);
    select undef, undef, undef, 0.3;
}
pipe(my $ERR_R, my $ERR_W) or die "soak: pipe: $!\n";
my $PID = spawn([@RUN, $PROG, @prog_args], "$OUT.stdout", $ERR_W, [cap($opt{mem}, $opt{swap})]);
close $ERR_W;

# The tool killed while it runs (timeout, ^C) takes its children with it.
for my $sig (qw(TERM INT HUP)) {
    $SIG{$sig} = sub {
        PCLProc::reap_session($PID);
        PCLProc::reap_session($feeder_pid) if $feeder_pid;
        remove_tree($DIR) if !$opt{keep};
        print STDERR "soak: killed by SIG$sig; the children are reaped\n";
        exit(128 + ($sig eq 'INT' ? 2 : $sig eq 'HUP' ? 1 : 15));
    };
}

# spawn(\@cmd, $stdout_file, $stderr_fh|undef, \@cap) -> pid, in its own
# session, cwd $CWD, the child environment, the soft descriptor limit.
sub spawn {
    my ($cmd, $outfile, $errfh, $cap) = @_;
    my $pid = fork();
    die "soak: fork: $!\n" if !defined $pid;
    return $pid if $pid;
    POSIX::setsid();
    chdir $CWD or POSIX::_exit(126);
    open STDIN, '<', '/dev/null';
    open STDOUT, '>', $outfile or POSIX::_exit(126);
    if ($errfh) { open STDERR, '>&', $errfh or POSIX::_exit(126) }
    else        { open STDERR, '>&', \*STDOUT or POSIX::_exit(126) }
    %ENV = %$ENV_CHILD;
    my @c = (@$cap, '/bin/sh', '-c', 'ulimit -S -n "$1" || exit 126; shift; exec "$@"', 'soak-sh', $opt{nofile}, @$cmd);
    { exec { $c[0] } @c };
    POSIX::_exit(127);
}

# ------------------------------------------------------------------- loop
my (@rows, $iter, $soak_start, $deadline, $term_sent, $kill_sent, $status, $exit_t);
my ($gc_count, $gc_trigger, $gc_warm) = (0, undef, undef);
my @gc_events;                     # [t, bytes] of every collection after the soak clock started
my (%sig_sent, %sig_seen, %sig_iter, @info, @tail, $result, $nostart);
my @hups = sort { $a <=> $b } @{ $opt{hup} };
my $buf = '';
my $sel = IO::Select->new($ERR_R);
my $next_sample = $T0;
my $eof = 0;

while (1) {
    my $now = time;
    if ($now >= $next_sample && !$term_sent) {
        sample($now);
        $next_sample += $opt{sample} while $next_sample <= $now;
    }
    if (defined $soak_start) {
        if (@hups && $now >= $soak_start + $hups[0] && !$term_sent) {
            shift @hups;
            kill 'HUP', $PID;
            $sig_sent{HUP} = time;
        }
        if (!$term_sent && $now >= $deadline) {
            sample($now);                 # the END sample is taken AT the deadline
            kill 'TERM', $PID;
            $term_sent = $sig_sent{TERM} = time;
        }
    }
    elsif (!$term_sent && $now - $T0 > $opt{'warmup-max'}) {
        $nostart = 1;
        kill 'TERM', $PID;
        $term_sent = time;
    }
    if ($term_sent && !$kill_sent && $now - $term_sent > $opt{'term-grace'}) {
        kill 'KILL', $PID;
        $kill_sent = time;
    }
    my $wait = $term_sent ? 0.2 : $next_sample - time;
    $wait = 0.5 if $wait > 0.5;
    $wait = 0.01 if $wait < 0.01;
    if (!$eof && $sel->can_read($wait)) {
        my $n = sysread($ERR_R, $buf, 65536, length $buf);
        if (!$n) { $eof = 1 }
        else     { stderr_lines() }
    }
    elsif ($eof) {
        select undef, undef, undef, $wait;
    }
    my $w = waitpid($PID, WNOHANG);
    if ($w == $PID) {
        $status = $?;
        $exit_t = time;
        # what is still in the pipe (a grandchild may hold it open: do not wait for EOF)
        my $until = time + 2;
        while (!$eof && time < $until && $sel->can_read(0.2)) {
            my $n = sysread($ERR_R, $buf, 65536, length $buf);
            if (!$n) { $eof = 1 } else { stderr_lines() }
        }
        $buf .= "\n" if length $buf;
        stderr_lines();
        last;
    }
}
PCLProc::reap_session($PID);
PCLProc::reap_session($feeder_pid) if $feeder_pid;
waitpid($feeder_pid, 0) if $feeder_pid;
$result = result_line("$OUT.stdout");

sub stderr_lines {
    while ($buf =~ s/\A([^\n]*)\n//) {
        my $l = $1;
        my $t = time;
        printf $ERRLOG "%.1f\t%s\n", $t - $T0, $l;
        # SBCL's GC log (it may land inside another line: match anywhere, take it out)
        while ($l =~ s/Next gc when (\d+) bytes have been consed//) {
            $gc_count++;
            $gc_trigger = $1;
            push @gc_events, [$t, $1] if defined $soak_start;
        }
        next if $l =~ /^\s*$/ || $l =~ /^pseudostatic codeblob vector is /;
        if ($l =~ /^SOAK (\d+)\s*$/) {
            $iter = $1;
            if (!defined $soak_start && $1 > 0) {
                $soak_start = $t;
                $deadline   = $t + 60 * $opt{minutes};
                $gc_warm    = $gc_count;
                sample($t);               # the START sample is taken AT the first iteration
                $next_sample = $t + $opt{sample};
            }
        }
        elsif ($l =~ /^SOAK-SIG (\w+)(?:\s+(\d+))?/) {
            $sig_seen{$1} //= $t;
            $sig_iter{$1} //= $2;
        }
        elsif ($l =~ /^SOAK-INFO (.*)/) { push @info, $1; shift @info if @info > 50 }
        else { push @tail, $l; shift @tail if @tail > 20 }
    }
}

sub sample {
    my ($now) = @_;
    my %st;
    if (open my $fh, '<', "/proc/$PID/status") {
        while (<$fh>) { $st{$1} = $2 if /^(VmRSS|VmHWM|Threads):\s+(\d+)/ }
        close $fh;
    }
    return if !defined $st{VmRSS};        # gone, or a zombie
    my $fds = 0;
    if (opendir my $dh, "/proc/$PID/fd") { $fds = grep { !/^\./ } readdir $dh; closedir $dh }
    my $cpu = '-';
    if (open my $fh, '<', "/proc/$PID/stat") {
        my $s = <$fh>;
        close $fh;
        my @f = split ' ', substr($s, rindex($s, ')') + 2);
        $cpu = sprintf '%.1f', ($f[11] + $f[12]) / (POSIX::sysconf(POSIX::_SC_CLK_TCK()) || 100);
    }
    my $row = {
        t => $now - $T0, phase => (defined $soak_start ? 's' : 'w'), rss => $st{VmRSS},
        hwm => $st{VmHWM}, fds => $fds, threads => $st{Threads} // '-', cpu => $cpu,
        iter => $iter // 0, gc => ($SIDE eq 'pcl' && !$opt{'no-gc-log'} ? $gc_count : '-'),
        trig => (defined $gc_trigger ? int($gc_trigger / 1024) : '-'),
    };
    push @rows, $row;
    printf $TSV "%.1f\t%s\t%d\t%d\t%d\t%s\t%s\t%d\t%s\t%s\n",
        @$row{qw(t phase rss hwm fds threads cpu iter gc trig)};
}

sub result_line {
    my ($file) = @_;
    open my $fh, '<', $file or return undef;
    my $r;
    while (<$fh>) { $r = $1 if /^(RESULT .*?)\s*$/ }
    close $fh;
    return $r;
}

# ---------------------------------------------------------------- summary
my @soak = grep { $_->{phase} eq 's' } @rows;
my ($end, $exit_s);
if (!defined $status)            { $exit_s = 'none' }
elsif ($status & 127)            { $exit_s = 'sig' . ($status & 127) }
else                             { $exit_s = $status >> 8 }
if ($nostart)                    { $end = 'nostart' }
elsif ($term_sent && defined $soak_start) { $end = $kill_sent ? 'deadline-kill' : 'deadline' }
elsif (defined $soak_start && defined $status && $status == 0) { $end = 'selfexit' }
else                             { $end = 'early' }
my $soak_end_t = $term_sent // $exit_t // time;
my $minutes = defined $soak_start ? ($soak_end_t - $soak_start) / 60 : 0;
my %s = (
    minutes => sprintf('%.2f', $minutes),
    iterations => $iter // 0,
    rss_start => (@soak ? $soak[0]{rss} : '-'),
    rss_end => (@soak ? $soak[-1]{rss} : '-'),
    rss_max => (@soak ? max(map { $_->{rss} } @soak) : '-'),
    rss_slope_kb_per_min => slope(\@soak, 'rss'),
    fds_start => (@soak ? $soak[0]{fds} : '-'),
    fds_max => (@soak ? max(map { $_->{fds} } @soak) : '-'),
    fds_end => (@soak ? $soak[-1]{fds} : '-'),
    exit => $exit_s,
    side => $SIDE,
    end => ($end eq 'early' && $exit_t ? sprintf('early@%.0fs', $exit_t - $T0) : $end),
    warmup_s => (defined $soak_start ? sprintf('%.1f', $soak_start - $T0) : '-'),
    iter_per_s => ($minutes > 0 && defined $iter ? sprintf('%.1f', $iter / ($minutes * 60)) : '-'),
    hwm_kb => (@rows ? $rows[-1]{hwm} : '-'),
    cpu_s => (@rows ? $rows[-1]{cpu} : '-'),
    gc => ($SIDE eq 'pcl' && !$opt{'no-gc-log'} ? $gc_count - ($gc_warm // $gc_count) : '-'),
    gc_warmup => ($SIDE eq 'pcl' && !$opt{'no-gc-log'} ? ($gc_warm // $gc_count) : '-'),
    gc_trigger_start_kb => first_trig(\@soak),
    gc_trigger_end_kb => (@soak && $soak[-1]{trig} ne '-' ? $soak[-1]{trig} : '-'),
    gc_trigger_slope_kb_per_min => slope(\@soak, 'trig'),
    gc_floors(\@gc_events, $soak_start, $soak_end_t),
    gc_pauses($GC_LOG, $PID, $soak_start, $soak_end_t),
    hup_ms => sig_ms('HUP'),
    term_ms => ($nostart ? '-' : sig_ms('TERM')),
    exit_ms => ($term_sent && $exit_t ? sprintf('%.0f', 1000 * ($exit_t - $term_sent)) : '-'),
    result => (defined $result ? substr(md5_hex($result), 0, 8) : 'none'),
);
my @order = qw(minutes iterations rss_start rss_end rss_max rss_slope_kb_per_min fds_start fds_max
               fds_end exit side end warmup_s iter_per_s hwm_kb cpu_s gc gc_warmup gc_trigger_start_kb
               gc_trigger_end_kb gc_trigger_slope_kb_per_min gc_drops gc_floor_q2_kb gc_floor_q4_kb
               gc_pause_max_ms gc_pause_p99_ms hup_ms term_ms exit_ms result);
my @lines = ("SOAK: $NAME " . join(' ', map { "$_=$s{$_}" } @order));
push @lines, 'SOAK-RESULT: ' . ($result // '(no RESULT line on stdout)');
push @lines, map { "SOAK-INFO: $_" } @info;
push @lines, "SOAK-SIG-ITER: $_ handler at iteration $sig_iter{$_}" for grep { defined $sig_iter{$_} } sort keys %sig_iter;
if ($end ne 'deadline' && $end ne 'selfexit') {
    push @lines, "SOAK-STDERR-TAIL: $_" for @tail;
    push @lines, 'SOAK-STDERR-TAIL: (no other stderr line)' if !@tail;
}
push @lines, "SOAK-FEEDER: $feeder_log" if $feeder_log;
print "$_\n" for @lines;
print $TSV "# $_\n" for @lines;
close $TSV;
close $ERRLOG;
remove_tree($DIR) if !$opt{keep};
print STDERR "soak: kept $DIR\n" if $opt{keep};
exit(($end eq 'deadline' || $end eq 'selfexit') ? 0 : 1);

# ---------------------------------------------------------------- helpers
sub max { my $m = shift; for (@_) { $m = $_ if $_ > $m } return $m }
sub min { my $m = shift; for (@_) { $m = $_ if $_ < $m } return $m }

# Least squares of KEY (kB) against minutes over the SECOND HALF of the soak
# rows, in kB a minute; `-` with fewer than 2 rows or a non-numeric column.
sub slope {
    my ($rows, $key) = @_;
    return '-' if @$rows < 4;
    my $mid = ($rows->[0]{t} + $rows->[-1]{t}) / 2;
    my @r = grep { $_->{t} >= $mid && $_->{$key} =~ /^\d+$/ } @$rows;
    return '-' if @r < 2;
    my $n = @r;
    my ($sx, $sy, $sxx, $sxy) = (0, 0, 0, 0);
    for (@r) { my $x = $_->{t} / 60; my $y = $_->{$key}; $sx += $x; $sy += $y; $sxx += $x * $x; $sxy += $x * $y }
    my $d = $n * $sxx - $sx * $sx;
    return '-' if $d == 0;
    my $v = sprintf '%.1f', ($n * $sxy - $sx * $sy) / $d;
    return $v eq '-0.0' ? '0.0' : $v;
}

# THE FLOORS of the heap after collection (see the header): the collections
# whose figure DROPS by more than 5 % and 1 MB from the one before (an older
# generation collected: the garbage promoted since the last one is gone), and
# the LOWEST figure of the soak's second and last quarter (by time).  `-` for
# perl, with --no-gc-log, or when a quarter holds no collection.
sub gc_floors {
    my ($ev, $from, $to) = @_;
    return (gc_drops => '-', gc_floor_q2_kb => '-', gc_floor_q4_kb => '-')
        if $SIDE ne 'pcl' || $opt{'no-gc-log'} || !defined $from;
    my $drops = 0;
    for my $i (1 .. $#$ev) {
        my ($p, $v) = ($ev->[$i - 1][1], $ev->[$i][1]);
        $drops++ if $v < 0.95 * $p && $p - $v > 1_048_576;
    }
    my $q = ($to - $from) / 4;
    my $floor = sub {
        my ($lo, $hi) = @_;
        my @v = map { $_->[1] } grep { $_->[0] >= $lo && $_->[0] <= $hi } @$ev;
        return '-' if !@v;
        return int(min(@v) / 1024);
    };
    return (gc_drops => $drops,
            gc_floor_q2_kb => $floor->($from + $q, $from + 2 * $q),
            gc_floor_q4_kb => $floor->($from + 3 * $q, $to));
}

# THE PAUSES from the runtime's PCL_GC_LOG file (see the header): the rows of
# the block of process PID (else the last block) whose time falls in
# [FROM, TO]; the largest pause_ms and the nearest-rank p99.  `-` for perl,
# with --no-gc-log, without the file (a tree without the hook), or when the
# soak holds no row.
sub gc_pauses {
    my ($file, $pid, $from, $to) = @_;
    my %none = (gc_pause_max_ms => '-', gc_pause_p99_ms => '-');
    return %none if $SIDE ne 'pcl' || $opt{'no-gc-log'} || !defined $from;
    open my $fh, '<', $file or return %none;
    my (@order, $cur);
    while (my $l = <$fh>) {
        if ($l =~ /^# pcl-gc-log pid=(\d+) start_epoch=([\d.]+)/) {
            $cur = { pid => $1, start => $2, pauses => [] };
            push @order, $cur;
            next;
        }
        next if !$cur || $l =~ /^(?:#|t_s\t)/;
        my @f = split /\t/, $l;
        next if @f < 7 || $f[0] !~ /^[\d.]+$/ || $f[2] !~ /^[\d.]+$/;
        my $t = $cur->{start} + $f[0];
        push @{ $cur->{pauses} }, $f[2] if $t >= $from && $t <= $to;
    }
    close $fh;
    my ($blk) = grep { $_->{pid} == $pid } @order;
    $blk //= $order[-1];
    return %none if !$blk || !@{ $blk->{pauses} };
    my @p = sort { $a <=> $b } @{ $blk->{pauses} };
    my $rank = int(0.99 * @p + 0.999999);
    $rank = 1 if $rank < 1;
    return (gc_pause_max_ms => sprintf('%.3f', $p[-1]),
            gc_pause_p99_ms => sprintf('%.3f', $p[$rank - 1]));
}

sub first_trig {
    my ($rows) = @_;
    for (@$rows) { return $_->{trig} if $_->{trig} ne '-' }
    return '-';
}

sub sig_ms {
    my ($name) = @_;
    return '-' if !$sig_sent{$name};
    return 'lost' if !$sig_seen{$name};
    return sprintf '%.1f', 1000 * ($sig_seen{$name} - $sig_sent{$name});
}

sub sha {
    my $o = qx{git -C "$ROOT" rev-parse --short HEAD 2>/dev/null};
    chomp $o;
    return length $o ? $o : 'unknown';
}

sub generation {
    open my $fh, '<', "$ROOT/cl/pcl-runtime.lisp" or return 'unknown';
    while (<$fh>) { return $1 if /\*pcl-cache-generation\*\s+"([^"]+)"/ }
    return 'unknown';
}
