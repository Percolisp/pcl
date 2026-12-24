# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

package PCLReduce;
# PCLReduce -- THE REDUCER of a held-out corpus's differing program
# (`tools/rosetta-corpus --corpus NAME reduce`; s545d, ported from the method
# review's prototype WP3, docs/method-review-s545.md section 7).
#
# A differing program is shrunk while PCL still differs from perl IN THE SAME
# WAY and perl still runs it cleanly, so a census reads a few lines instead of
# a whole program.  Delta debugging (Zeller's ddmin, complement form) over the
# STATEMENTS of the program's PPI document, level by level (depth 0 = the
# file's own statements, depth d = statements inside d nested blocks),
# repeated until a full sweep deletes nothing or the budget is spent; then
# PHASE 2 inside statements (one element of a comma list, an elsif / else
# clause, a compound statement's head).  A deleted statement is replaced by
# its NEWLINES (a deleted here-doc by blank lines), so every line of a
# candidate is the same line of the original: a complaint's `line N` names the
# same statement in every candidate, and the result maps back to the original.
#
# THE ORACLE ("the same kind of difference"), per candidate:
#   perl  run twice with two hash seeds; both runs agree, finish, exit as the
#         original did, print no stderr line the original did not print (a
#         reduction must not make perl warn or die in a new way) and no error
#         text (`... line N.`) or address (`(0x...)`) on STDOUT the original
#         did not.  Cheap: it rejects most candidates before PCL runs.
#   PCL   the census CLASS (PCLRosetta::class_of over the runner's verdict,
#         PCLEveryday::verdict_for) is the original's, and for a class with a
#         complaint (LOUD DROPPED NOTICE NOT-SUPPORTED MODULE-MISSING) the FIRST
#         complaint line -- the program's path made neutral, its line number
#         kept -- is the original's.  SILENT: the class alone.
# The resource classes (TIMEOUT, EXHAUSTED) are not reduced: their difference
# IS a limit, so every interesting candidate would run into one.
#
# THE MEMORY CAPS (the reviewing session, s545 23:3x: no kernel OOM kill,
# ever): the original's perl peak (maximum resident set, /usr/bin/time) is
# measured once; every perl CANDIDATE runs under `ulimit -v` = 4x that, 256 to
# 600 MB, set in its own shell, so a runaway (a deleted statement was a loop's
# exit) fails its own allocation and stops itself; a PCL candidate has no cap
# below SBCL's own heap (it stops itself with `Heap exhausted`).  Both run
# under `ulimit -f` (the admission's) and a timeout (perl: 10x the original's
# seconds, 3 to 20 s; PCL: 4x + 10 s, at most 60 s).  A candidate that runs
# out or times out is a RUNAWAY: rejected, counted, never retried.  A process
# killed by a signal nobody here sent (the kernel) is counted apart (`killed`).
#
# THE CONFINEMENT: a program of a confined corpus (pwc, pwcin) and every
# candidate made from it run under PCLConfine's bubblewrap, like the run
# itself, ONE process at a time (#5880); the caller passes the cache root.
#
# THE RESULT, per program, in its own directory OUT (beside the run's output
# directory -- NEVER in the repository: a reduced sample program is still its
# author's text): reduced.pl, compact.pl (blank lines squeezed, for reading),
# log.tsv (one row per test) and result.json (status, sizes, runs, runaways).
use strict;
use warnings;
use POSIX qw(:sys_wait_h);
use Digest::MD5 qw(md5_hex);
use File::Path qw(make_path remove_tree);
use File::Spec;
use JSON::PP ();
use Time::HiRes qw(time);
use Scalar::Util qw(refaddr);
use PCLFaces ();   # $EXHAUSTED_RE: the ONE heap / stack abort test (s551d)
use Exporter 'import';
use Pl::VendorPPI;
use PCLEveryday qw(verdict_for first_complaint child_env dist_copy dist_command);
use PCLRosetta qw(class_of $FILE_BLOCKS $ADDRESS_SPACE_KB);
use PCLConfine qw(prefix confined_env);
our @EXPORT_OK = qw(reduce_program norm_complaint perl_stderr_ok);

my $MAX_READ = 64 * 1024 * 1024;   # the runner's cap on a program's output
my $TIME     = '/usr/bin/time';    # the peak-RSS measurement (GNU time's %M)
our @RUNAWAY = qw(runaway_perl_mem runaway_perl_time runaway_pcl_mem runaway_pcl_time killed);

# ======================================================================= harness

sub _slurp { my ($p, $max) = @_; open my $h, '<:raw', $p or return ''; my $t = ''; if ($max) { read($h, $t, $max) } else { local $/; $t = <$h> // '' } close $h; return $t }
sub _spew  { my ($p, $t) = @_; open my $h, '>:raw', $p or die "PCLReduce: $p: $!\n"; print $h $t; close $h or die "PCLReduce: $p: $!\n" }

# run_text($R, side => perl|pcl, text, timeout, env => {...}, vmem => KB, peak => 1)
#   -> { rc, out, err, secs, timed_out, runaway, killed, peak_kb }
# Writes TEXT as <work>/<side>/<name>.pl and runs it from a fresh cwd beside
# it, stdin /dev/null, in the runner's world (child_env), confined when the
# reduction is.  EXTRA env goes through /usr/bin/env (a confined run's
# environment is a whitelist: the hash seed would not reach the program).
sub run_text {
    my ($R, %a) = @_;
    my $dir  = "$R->{work}/$a{side}";
    my $cwd  = "$dir/cwd";
    my $meta = "$dir/meta";
    remove_tree($cwd) if -d $cwd;
    make_path($cwd, $meta);
    unlink "$meta/peak";
    my ($file, @cmd);
    my $side = $a{side} eq 'perl' ? [$R->{perl}] : $R->{pcl};
    if (my $g = $R->{group}) {
        # A distribution's test file (the dist layout, s547a): the candidate
        # replaces the file in a fresh copy of its distribution at CWD and runs
        # from there by the one rule (PCLEveryday::dist_command).
        dist_copy($g->{root}, $cwd);
        $file = "$cwd/$g->{rel}";
        _spew($file, $a{text});
        @cmd = dist_command($side, $cwd, $g->{rel}, $g->{root}, $g->{inc});
    } elsif (defined $R->{as}) {
        # (s554d) the runner's --as: the candidate is NAME.pl in its cwd, named without a path
        $file = "$cwd/$R->{as}";
        _spew($file, $a{text});
        @cmd = (@$side, $R->{as}, @{ $R->{args} || [] });
    } else {
        $file = "$dir/$R->{name}.pl";
        _spew($file, $a{text});
        @cmd = (@$side, $file, @{ $R->{args} || [] });
    }
    @cmd = ($TIME, '-f', '%M', '-o', "$meta/peak", @cmd) if $a{peak} && -x $TIME;
    my %extra = %{ $a{env} || {} };
    @cmd = ('/usr/bin/env', (map { "$_=$extra{$_}" } sort keys %extra), @cmd) if %extra;
    @cmd = ('/bin/sh', '-c', 'ulimit -f "$1" && { [ "$2" = 0 ] || ulimit -v "$2"; } && shift 2 && exec "$@"',
            'sh', $FILE_BLOCKS, $a{vmem} || 0, @cmd);
    my $env = child_env();
    if (defined $R->{confine}) {
        @cmd = (prefix(work => $cwd, cache => $R->{confine}, ro => [$R->{root}, @{ $R->{show} || [] }],
                       rw => [$meta], hide => ($a{side} eq 'perl' ? $R->{perl_hide} : undef), cmd => [$file, @{ $R->{pcl} }]), @cmd);
        $env = confined_env($env, $R->{confine});
    }
    my $t0  = time;
    my $pid = fork();
    die "PCLReduce: fork: $!\n" if !defined $pid;
    if ($pid == 0) {
        POSIX::setsid();
        %ENV = %$env;
        chdir $cwd                          or POSIX::_exit(126);
        open STDIN,  '<', $R->{stdin} // '/dev/null' or POSIX::_exit(126);
        open STDOUT, '>', "$meta/out"       or POSIX::_exit(126);
        open STDERR, '>', "$meta/err"       or POSIX::_exit(126);
        exec { $cmd[0] } @cmd or POSIX::_exit(127);
    }
    my ($w, $to) = (undef, 0);
    while (1) {
        my $got = waitpid($pid, WNOHANG);
        if ($got == $pid) { $w = $?; last }
        if (time - $t0 > $a{timeout}) { kill 'KILL', -$pid; kill 'KILL', $pid; waitpid($pid, 0); $w = $?; $to = 1; last }
        select(undef, undef, undef, 0.02);
    }
    my $secs = time - $t0;
    my $rc   = ($w & 127) ? 128 + ($w & 127) : ($w >> 8);
    my $err  = _slurp("$meta/err", $MAX_READ);
    my $killed = (!$to && ($w & 127) == 9) ? 1 : 0;   # SIGKILL that the timeout did not send: the kernel's
    # A RUNAWAY: a perl under its address-space cap that ran out (`Out of memory!`, or SIGSEGV / SIGABRT
    # on a failed allocation); an SBCL that stopped itself at its own heap or stack limit; a kill.
    my $ra = ($killed
              || ($a{vmem} && !$to && ($rc == 139 || $rc == 134 || ($rc != 0 && $err =~ /Out of memory/)))
              || (!$to && $err =~ $PCLFaces::EXHAUSTED_RE)) ? 1 : 0;
    my $pk = $a{peak} ? _slurp("$meta/peak") : '';
    return { rc => $rc, out => _slurp("$meta/out", $MAX_READ + 1), err => $err, secs => $secs,
             timed_out => $to, runaway => $ra, killed => $killed, peak_kb => ($pk =~ /(\d+)\s*\z/ ? $1 : undef) };
}

# A complaint with the run's own path made neutral: a candidate lives in a
# work directory, so `at /.../w/pcl/NAME.pl line 2.` would never match the
# original's.  Line numbers are KEPT: deletions blank a statement to its
# newlines, so a line is the same statement in every candidate.
sub norm_complaint {
    my ($c, $name) = @_;
    return '' if !defined $c;
    $c =~ s{\S*/\Q$name\E\.pl}{PROG}g;
    $c =~ s{\S*/cwd\b}{CWD}g;
    $c =~ s/\s+$//;
    return $c;
}

# perl's stderr of a candidate is acceptable when every line of it (made
# neutral) was already in the ORIGINAL program's perl stderr.
sub perl_stderr_ok {
    my ($err, $orig_err, $name) = @_;
    my %seen = map { (norm_complaint($_, $name) => 1) } grep { /\S/ } split /\n/, $orig_err;
    for my $l (grep { /\S/ } split /\n/, $err) {
        return 0 if !$seen{ norm_complaint($l, $name) };
    }
    return 1;
}

sub perl_run {
    my ($R, $text, $seed, $baseline) = @_;
    $R->{stat}{perl_runs}++;
    my $r = run_text($R, side => 'perl', text => $text, timeout => $R->{perl_to},
                     env => { PERL_HASH_SEED => $seed, PERL_PERTURB_KEYS => 0 },
                     ($baseline ? (peak => 1, vmem => $ADDRESS_SPACE_KB) : (vmem => $R->{perl_mem} * 1024)));
    $R->{stat}{perl_secs} += $r->{secs};
    return $r;
}
sub pcl_run {
    my ($R, $text, $to) = @_;
    $R->{stat}{pcl_runs}++;
    my $r = run_text($R, side => 'pcl', text => $text, timeout => $to);
    $R->{stat}{pcl_secs} += $r->{secs};
    return $r;
}
sub over_budget { my ($R) = @_; return $R->{stat}{pcl_runs} >= $R->{max_pcl} || (time - $R->{t0}) > $R->{max_secs} }

# ======================================================================= the oracle

# perl printed an error text (`... at FILE line N.`, a $@) or an address
# (HASH(0x...)) on STDOUT: a difference there is a message or an address, not
# a behaviour -- unless the original did too.
sub suspicious { my ($t) = @_; return ($t =~ / line \d+\.$/m || $t =~ /\(0x[0-9a-f]{6,}\)/) ? 1 : 0 }

sub _runaway_kind { my ($side, $r) = @_; return $r->{killed} ? 'killed' : "runaway_${side}_" . ($r->{timed_out} ? 'time' : 'mem') }

# 1 when TEXT shows the same kind of difference as the original; cached by digest.
sub test_text {
    my ($R, $text, $phase, $depth, $nunits) = @_;
    my $st = $R->{stat};
    $st->{tests}++;
    my $k = md5_hex($text);
    if (exists $R->{cache}{$k}) { $st->{cache_hits}++; return $R->{cache}{$k} }
    my ($res, $ps, $cs, $cls, $cpl) = (0, 0, 0, '-', '-');
    my $pa = perl_run($R, $text, 1); $ps += $pa->{secs};
    if ($pa->{runaway} || $pa->{timed_out}) {
        $st->{perl_rejects}++; $st->{ _runaway_kind('perl', $pa) }++; $cls = 'runaway-perl';
    } elsif ($pa->{rc} != $R->{want_rc} || !perl_stderr_ok($pa->{err}, $R->{perl_err0}, $R->{name})) {
        $st->{perl_rejects}++; $cls = 'perl-reject';
    } else {
        my $pb = perl_run($R, $text, 2); $ps += $pb->{secs};
        if ($pb->{runaway} || $pb->{timed_out}) { $st->{perl_rejects}++; $st->{ _runaway_kind('perl', $pb) }++; $cls = 'runaway-perl' }
        elsif ($pb->{out} ne $pa->{out} || $pb->{rc} != $pa->{rc}) { $st->{perl_rejects}++; $cls = 'perl-nondet' }
        elsif (suspicious($pa->{out}) && !$R->{susp0}) { $st->{perl_rejects}++; $cls = 'perl-errtext' }
        else {
            my $c = pcl_run($R, $text, $R->{pcl_timeout}); $cs = $c->{secs};
            $st->{ _runaway_kind('pcl', $c) }++ if $c->{runaway} || $c->{timed_out};
            my ($v) = verdict_for($pa->{out}, $R->{want_rc}, $c->{out}, $c->{rc}, $c->{timed_out});
            $cls = class_of($v, $c->{rc}, $R->{want_rc}, $c->{err}) // 'same';
            $cpl = norm_complaint(first_complaint($c->{err}), $R->{name});
            $res = (!$c->{runaway} && !$c->{timed_out} && $cls eq $R->{class}
                    && (!$R->{check_complaint} || $cpl eq $R->{compl0})) ? 1 : 0;
            $cls = 'runaway-pcl' if $c->{runaway};
        }
    }
    $st->{accepted}++ if $res;
    (my $short = $cpl) =~ s/\t/ /g;
    printf { $R->{log} } "%d\t%s\t%s\t%d\t%d\t%.2f\t%.2f\t%s\t%s\n", $st->{tests}, $phase, $depth, $nunits, $res, $ps, $cs, $cls, substr($short, 0, 120);
    return $R->{cache}{$k} = $res;
}

# ======================================================================= the serializer

# PPI::Document::serialize with the tokens of DELETED statements replaced by
# their newlines; a deleted here-doc's body and terminator become blank lines.
sub serialize_minus {
    my ($R, $doc, $del) = @_;      # $del: refaddr of token => 1
    my ($out, $heredoc) = ('', '');
    for my $t ($doc->tokens) {
        my $gone = $del->{ refaddr $t };
        if (!$t->isa('PPI::Token::HereDoc')) {
            my $c = $t->content;
            $c =~ s/[^\n]//g if $gone;
            if ($heredoc ne '' && $c =~ /\n/) { $c =~ s/\n/\n$heredoc/; $heredoc = '' }
            $out .= $c;
            if ($t->{_heredoc_lines}) {
                my $h = join '', @{ $t->{_heredoc_lines} };
                $h =~ s/[^\n]//g if $gone;
                $heredoc .= $h;
            }
            next;
        }
        $out .= $gone ? '' : $t->content;
        my $ind = $t->indentation || '';
        my $h = '';
        for my $line ($t->heredoc) { $h .= "\n" eq $line ? $line : $ind . $line }
        $h .= $ind . $t->{_terminator_line} if defined $t->{_terminator_line};
        $h =~ s/[^\n]//g if $gone;
        $heredoc .= $h;
    }
    if ($heredoc ne '') { $out .= "\n" if $out !~ /\n$/; $out .= $heredoc }
    utf8::encode($out) if $R->{utf8};
    return $out;
}

sub doc_of { my ($R, $bytes) = @_; my $s = $bytes; utf8::decode($s) if $R->{utf8}; return PPI::Document->new(\$s) }

# ======================================================================= the units

sub depth_of {
    my ($s) = @_;
    my $d = 0;
    for (my $p = $s->parent; $p; $p = $p->parent) { $d++ if $p->isa('PPI::Structure::Block') }
    return $d;
}
# The statements at DEPTH of the current text: [ [token refaddrs], ... ]
sub units_at {
    my ($doc, $depth) = @_;
    my @u;
    for my $s (@{ $doc->find('PPI::Statement') || [] }) {
        next if $s->isa('PPI::Statement::End') || $s->isa('PPI::Statement::Data');
        my $p = $s->parent;
        next if !$p || !($p->isa('PPI::Document') || $p->isa('PPI::Structure::Block'));
        next if depth_of($s) != $depth;
        next if $s->isa('PPI::Statement::Null');
        push @u, [ map { refaddr $_ } $s->tokens ];
    }
    return \@u;
}
sub max_depth {
    my ($doc) = @_;
    my $m = 0;
    for my $s (@{ $doc->find('PPI::Statement') || [] }) { my $d = depth_of($s); $m = $d if $d > $m }
    return $m;
}

# PHASE 2, inside statements: (a) one element of a comma list (with its comma)
# -- inside any expression, and after the first element of a plain statement
# (`print A, B` keeps `print A`); (b) an `elsif (C) {B}` / `else {B}` clause;
# (c) a compound statement's HEAD (`if (C)`, `while (C)`, `for my $x (L)`),
# leaving its block as a bare block.
sub units_phase2 {
    my ($doc) = @_;
    my @u;
    my $toks = sub { [ map { $_->isa('PPI::Token') ? refaddr($_) : map { refaddr $_ } $_->tokens } @_ ] };
    for my $s (@{ $doc->find('PPI::Statement') || [] }) {
        next if $s->isa('PPI::Statement::End') || $s->isa('PPI::Statement::Data');
        push @u, _comma_units($s, $toks);
        push @u, _compound_units($s, $toks) if $s->isa('PPI::Statement::Compound');
    }
    return \@u;
}
sub _comma_units {
    my ($s, $toks) = @_;
    my @k = $s->children;
    pop @k if @k && $k[-1]->isa('PPI::Token::Structure') && $k[-1]->content eq ';';
    my (@seg, @cur);
    for my $e (@k) {
        push @cur, $e;
        if ($e->isa('PPI::Token::Operator') && ($e->content eq ',' || $e->content eq '=>')) { push @seg, [@cur]; @cur = () }
    }
    push @seg, [@cur] if grep { $_->significant } @cur;
    return () if @seg < 2;
    my $first = $s->isa('PPI::Statement::Expression') ? 0 : 1;
    return map { $toks->(@{ $seg[$_] }) } $first .. $#seg;
}
sub _compound_units {
    my ($s, $toks) = @_;
    my @u;
    my @sk = $s->schildren;
    for my $i (0 .. $#sk) {
        next if !($sk[$i]->isa('PPI::Token::Word') && $sk[$i]->content =~ /^(?:elsif|else)$/);
        my @cl = ($sk[$i]);
        my $j = $i + 1;
        while ($j <= $#sk && !$sk[$j]->isa('PPI::Structure::Block')) { push @cl, $sk[$j++] }
        push @cl, $sk[$j] if $j <= $#sk;
        # the whitespace between the clause's parts goes with it
        my @span;
        my ($a, $b) = (refaddr($cl[0]), refaddr($cl[-1]));
        my $on = 0;
        for my $c ($s->children) { $on = 1 if refaddr($c) == $a; push @span, $c if $on; last if refaddr($c) == $b }
        push @u, $toks->(@span);
    }
    my $hasbranch = grep { $_->isa('PPI::Token::Word') && $_->content =~ /^(?:elsif|else|continue)$/ } @sk;
    my ($blk) = grep { $_->isa('PPI::Structure::Block') } $s->children;
    if ($blk && !$hasbranch && $sk[0]->isa('PPI::Token::Word') && $sk[0]->content =~ /^(?:if|unless|while|until|for|foreach)$/) {
        my @head;
        for my $c ($s->children) { last if refaddr($c) == refaddr($blk); push @head, $c }
        push @u, $toks->(@head);
    }
    return @u;
}

# ======================================================================= ddmin

# keep-set over indices 0..$#$units; text = current minus the units not kept.
sub ddmin {
    my ($R, $doc, $units, $phase, $depth) = @_;
    my @c = (0 .. $#$units);
    my $mk = sub {
        my ($keep) = @_;
        my %k = map { ($_ => 1) } @$keep;
        my %del;
        for my $i (0 .. $#$units) { next if $k{$i}; $del{$_} = 1 for @{ $units->[$i] } }
        return serialize_minus($R, $doc, \%del);
    };
    my $n = 2;
    while (@c >= 1 && !over_budget($R)) {
        if (@c == 1) {   # try the last one alone
            @c = () if test_text($R, $mk->([]), $phase, $depth, 0);
            last;
        }
        $n = @c if $n > @c;
        my @chunks;
        my $sz = @c / $n;
        for my $i (0 .. $n - 1) { push @chunks, [ @c[ int($i * $sz) .. int(($i + 1) * $sz) - 1 ] ] }
        my $done = 0;
        for my $ch (@chunks) {
            last if over_budget($R);
            my %d = map { ($_ => 1) } @$ch;
            my @cand = grep { !$d{$_} } @c;
            if (test_text($R, $mk->(\@cand), $phase, $depth, scalar @cand)) {
                @c = @cand; $n = $n > 2 ? $n - 1 : 2; $done = 1; last;
            }
        }
        next if $done;
        last if $n >= @c;
        $n = 2 * $n; $n = @c if $n > @c;
    }
    return $mk->(\@c);
}

# ======================================================================= one program

# reduce_program(%a) -> the result (also written to OUT/result.json)
#   prog      the program file;  name  its name (its runs are <name>.pl)
#   class     the class the run gave it (PCLRosetta::class_of)
#   want_rc   its expected exit status
#   out       the result directory (made fresh)
#   pcl       the command under test, an array ref;  perl  the perl ($^X)
#   confine   the confined cache root, or undef;  root  the checkout;  show  more read-only paths
#   max_pcl / max_secs   the budget (PCL runs, wall seconds);  phase2  1 = phase 2 too
#   as        (s554d) the ONE script name every candidate is started under (the runner's --as)
#   args / stdin  (s554d) the program's input: [ARG...] and a file; default none and /dev/null
#   group     (s547a) { root => a distribution's root, rel => 't/<file>.t' }: PROG is that
#             distribution's test file, and every candidate runs in a copy of the distribution
#             (s551f: inc => [DIR...], the closure's lib/ directories after its own -- the
#             caller shows them to a confined run through `show`)
sub reduce_program {
    my (%a) = @_;
    my $R = { %a, perl => $a{perl} // $^X, max_pcl => $a{max_pcl} // 200, max_secs => $a{max_secs} // 600,
              phase2 => $a{phase2} // 1, t0 => time, cache => {}, work => "$a{out}/w",
              stat => { map { ($_ => 0) } qw(tests cache_hits perl_rejects pcl_runs perl_runs pcl_secs perl_secs accepted), @RUNAWAY } };
    remove_tree($R->{out}) if -d $R->{out};
    make_path($R->{out});
    open $R->{log}, '>:raw', "$R->{out}/log.tsv" or die "PCLReduce: $R->{out}/log.tsv: $!\n";
    $R->{log}->autoflush(1);
    print { $R->{log} } join("\t", qw(n phase depth units-kept result perl-secs pcl-secs class complaint)), "\n";
    my $orig = _slurp($R->{prog});
    $R->{orig} = $orig;
    return finish($R, 'SKIPPED-RESOURCE', $orig, {}) if $R->{class} =~ /^(?:TIMEOUT|EXHAUSTED)$/;
    my $why = baseline($R, $orig);
    return finish($R, $why, $orig, $R->{base_extra} || {}) if $why;
    my $cur = reduce_text($R, $orig);
    return finish($R, over_budget($R) ? 'BUDGET' : 'CONVERGED', $cur, { after_phase1 => $R->{after1} });
}

# The ORIGINAL, measured: perl twice (the second under the cap the candidates
# get), PCL once; its class must be the run's.  -> undef, or why not.
sub baseline {
    my ($R, $orig) = @_;
    $R->{perl_to} = 20;
    my $p0a = perl_run($R, $orig, 1, 1);
    my $cap = defined $p0a->{peak_kb} ? int(4 * $p0a->{peak_kb} / 1024) : 600;
    $cap = 256 if $cap < 256;
    $cap = 600 if $cap > 600;
    $R->{perl_mem} = $cap;
    my $p0b = perl_run($R, $orig, 2);       # the first run UNDER THE CAP: the original must pass it
    # a candidate that makes perl loop costs its whole timeout: 10x the original, 3..20 s
    $R->{perl_to} = 10 * $p0a->{secs};
    $R->{perl_to} = 3  if $R->{perl_to} < 3;
    $R->{perl_to} = 20 if $R->{perl_to} > 20;
    $R->{perl_err0} = $p0a->{err};
    $R->{susp0} = suspicious($p0a->{out});
    my $pcl0 = pcl_run($R, $orig, $R->{pcl_timeout0} || 90);
    my ($v0) = verdict_for($p0a->{out}, $R->{want_rc}, $pcl0->{out}, $pcl0->{rc}, $pcl0->{timed_out});
    my $class0 = class_of($v0, $pcl0->{rc}, $R->{want_rc}, $pcl0->{err});
    $R->{compl0} = norm_complaint(first_complaint($pcl0->{err}), $R->{name});
    $R->{pcl_timeout} = int(4 * $pcl0->{secs} + 10);
    $R->{pcl_timeout} = 60 if $R->{pcl_timeout} > 60;
    $R->{check_complaint} = $R->{class} =~ /^(?:LOUD|DROPPED|NOTICE|NOT-SUPPORTED|MODULE-MISSING)$/ ? 1 : 0;
    $R->{base} = { perl_secs => $p0a->{secs}, pcl_secs => $pcl0->{secs}, verdict => $v0, class => $class0 // 'same',
                   complaint => $R->{compl0}, perl_rc => $p0a->{rc}, perl_deterministic => ($p0a->{out} eq $p0b->{out} ? 1 : 0),
                   perl_peak_kb => $p0a->{peak_kb}, perl_mem_mb => $cap, peak_measured => (defined $p0a->{peak_kb} ? 1 : 0) };
    if ($p0b->{runaway} || $p0b->{timed_out} || $p0b->{rc} != $R->{want_rc} || $p0b->{out} ne $p0a->{out}) {
        $R->{base_extra} = { p0b_rc => $p0b->{rc}, p0b_runaway => $p0b->{runaway} };
        return 'PERL-UNDER-CAP-DIFFERS';
    }
    if (!defined $class0 || $class0 ne $R->{class} || $p0a->{rc} != $R->{want_rc}) {
        $R->{base_extra} = { got_class => $class0 // 'same' };
        return 'BASELINE-MISMATCH';
    }
    # The serializer must reproduce the original byte for byte with nothing
    # deleted.  A file PPI cannot lex as bytes (a UTF-8 identifier) is lexed
    # as characters.
    $R->{utf8} = 0;
    { my $t = $orig; if (!PPI::Document->new(\$t)) { my $u = $orig; $R->{utf8} = 1 if utf8::decode($u) } }
    my $d = doc_of($R, $orig);
    return 'PPI-ROUNDTRIP-FAILS' if !$d || serialize_minus($R, $d, {}) ne $orig;
    return undef;
}

sub reduce_text {
    my ($R, $cur) = @_;
    {   # step 0: comments and POD away (one test)
        my $d = doc_of($R, $cur);
        my %del;
        for my $t ($d->tokens) {
            next if !($t->isa('PPI::Token::Comment') || $t->isa('PPI::Token::Pod'));
            next if $t->content =~ /^#!/ || $t->content =~ /^#\s*line\s+\d/;
            $del{ refaddr $t } = 1;
        }
        if (%del) { my $t = serialize_minus($R, $d, \%del); $cur = $t if test_text($R, $t, 'comments', '-', 0) }
    }
    my $sweeps = 0;
    SWEEP: while (!over_budget($R)) {
        $sweeps++;
        my $before = $cur;
        my $d0 = doc_of($R, $cur) or last;
        for my $depth (0 .. max_depth($d0)) {
            last SWEEP if over_budget($R);
            my $doc = doc_of($R, $cur) or last SWEEP;
            my $units = units_at($doc, $depth);
            next if !@$units;
            $cur = ddmin($R, $doc, $units, "s$sweeps", $depth);
        }
        last if $cur eq $before;
    }
    $R->{after1} = { sizes => sizes($R, $cur), tests => $R->{stat}{tests}, pcl_runs => $R->{stat}{pcl_runs},
                     wall => sprintf('%.1f', time - $R->{t0}) };
    return $cur if !$R->{phase2};
    for my $round (1 .. 3) {
        last if over_budget($R);
        my $before = $cur;
        my $doc = doc_of($R, $cur) or last;
        my $units = units_phase2($doc);
        $cur = ddmin($R, $doc, $units, "p2r$round", '-') if @$units;
        # a statement may have become deletable
        for my $depth (0 .. max_depth(doc_of($R, $cur))) {
            last if over_budget($R);
            my $d = doc_of($R, $cur) or last;
            my $u = units_at($d, $depth);
            next if !@$u;
            $cur = ddmin($R, $d, $u, "p2s$round", $depth);
        }
        last if $cur eq $before;
    }
    return $cur;
}

# ======================================================================= the result

sub sizes {
    my ($R, $t) = @_;
    my $d = doc_of($R, $t);
    my $tok = $d ? scalar(grep { $_->significant } $d->tokens) : -1;
    my $lines = grep { /\S/ } split /\n/, $t;
    my $stm = $d ? scalar(@{ $d->find('PPI::Statement') || [] }) : -1;
    return { lines => scalar $lines, tokens => $tok, statements => $stm, bytes => length($t) };
}
sub finish {
    my ($R, $status, $text, $extra) = @_;
    close $R->{log};
    remove_tree($R->{work}) if -d $R->{work};
    _spew("$R->{out}/reduced.pl", $text);
    (my $compact = $text) =~ s/\n\s*(?=\n)//g;
    _spew("$R->{out}/compact.pl", $compact);
    my $runaways = 0;
    $runaways += $R->{stat}{$_} for @RUNAWAY;
    my $r = { name => $R->{name}, status => $status, class => $R->{class}, base => $R->{base} || {},
              orig => sizes($R, $R->{orig}), reduced => sizes($R, $text), stat => $R->{stat}, runaways => $runaways,
              wall => sprintf('%.1f', time - $R->{t0}), pcl_timeout => $R->{pcl_timeout},
              confined => defined $R->{confine} ? 1 : 0, %$extra };
    _spew("$R->{out}/result.json", JSON::PP->new->canonical->pretty->encode($r));
    return $r;
}

1;
