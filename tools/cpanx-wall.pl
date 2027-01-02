#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# cpanx-wall.pl [--corpus cpanx|cpanxb|cpanxc] [--dir DIR] -- THE WALL TABLES of the CPAN-X walk (s553x; docs/rosetta-plan.md
# section 11): perl only, from the journals of `tools/rosetta-corpus --corpus cpanx build` and
# `switched`; nothing is run or fetched.  (a) each verdict as a share of the candidates walked and of
# those whose tests reached perl, projected on all candidates (one binomial standard error); (b) the
# distributions the needs-xs candidates name, with PCL's shims (STATIC: each module the closure asks
# for has a file under lib/, marked *); then the needs-build culprits and what the admitted hold.
use strict;
use warnings;
use FindBin ();
use lib "$FindBin::RealBin/lib";
use File::Find ();
use JSON::PP ();
use Getopt::Long ();
use PCLPaths ();
my ($A, $H) = ('cpanx');
Getopt::Long::GetOptions("dir=s" => \$H, "corpus=s" => \$A) && !@ARGV && $A =~ /^cpanx[bc]?\z/ or die "usage: cpanx-wall.pl [--corpus cpanx|cpanxb|cpanxc] [--dir DIR]\n";
$H //= PCLPaths->can("${A}_dir")->();
my $ROOT = PCLPaths::root($FindBin::RealBin);
sub jr { my %r; my @o; open my $f, '<:raw', $_[0] or return []; while (<$f>) { my $r = JSON::PP->new->utf8->decode($_); push @o, $r->{name} if !$r{ $r->{name} }; $r{ $r->{name} } = $r } return [map { $r{$_} } @o] }
my @j = @{ jr("$H/work/journal.jsonl") }; my %sw = map { ($_->{name} => $_) } @{ jr("$H/switched/journal.jsonl") };
die "cpanx-wall: no walk under $H\n" if !@j;
my ($N) = map { /^half-positions\t(\d+)/ ? $1 : () } do { open my $f, "<:raw", "$H/BUILD-INFO" or die "cpanx-wall: no $H/BUILD-INFO: the walk has not ended\n"; <$f> };
my %n; $n{ $_->{verdict} }++ for @j; my $w = @j;
my @reach = qw(admitted needs-xs perl-fails-other skip-all nondeterministic timeout);
my %is = map { ($_ => 1) } @reach; my $d = 0; $d += $n{$_} // 0 for @reach;
my $shim = sub { my $f = "$_[0].pm"; $f =~ s{::}{/}g; -f "$ROOT/lib/$f" };
my $has_shim = sub { my ($r, $x) = @_; my @m = @{ $r->{asked}{$x} || [] }; @m && !grep { !$shim->($_) } @m };
my $pc = sub { my ($k, $of) = @_; return '-' if !$of; my $p = $k / $of; sprintf '%.1f %% +- %.1f', 100 * $p, 100 * sqrt($p * (1 - $p) / $of) };
my $proj = sub { my $p = $_[0] / $w; sprintf '%d +- %d', $N * $p + .5, $N * sqrt($p * (1 - $p) / $w) + .5 };
my (%cul, $static, $static2);
for my $r (grep { $_->{verdict} eq 'needs-xs' } @j) {
    my %c = map { ($_ => 1) } values %{ $r->{xs_files} };
    my $all = !grep { !$has_shim->($r, $_) } keys %c;
    my $s = $sw{ $r->{name} }; my $sv = $s ? $s->{verdict} : '?';
    $static++ if $all; $static2++ if $all && $sv ne 'admitted';
    my ($ff) = map { $_->[0] } grep { $_->[1] eq 'perl-fails' } @{ $r->{files} };
    $cul{ $r->{xs_files}{$ff} }{first}++;
    for (keys %c) { $cul{$_}{n}++; $cul{$_}{alone}++ if keys %c == 1; $cul{$_}{shim}++ if $has_shim->($r, $_); my $x = $_; $cul{$x}{mods}{$_}++ for @{ $r->{asked}{$x} || [] }; $cul{$x}{sw}++ if $sv eq 'admitted' }
}
my %sv; $sv{ ($sw{ $_->{name} } || { verdict => 'not run' })->{verdict} }++ for grep { $_->{verdict} eq 'needs-xs' } @j;
print "WALKED $w of $N; REACH PERL $d\n";
printf "%-20s %5s  %-16s %-16s %s\n", 'class', 'n', 'of walked', 'of those perl decided', "projected on $N";
for my $v (@reach, sort grep { !$is{$_} } keys %n) { next if !$n{$v}; printf "%-20s %5d  %-16s %-16s %s\n", $v, $n{$v}, $pc->($n{$v}, $w), ($is{$v} ? $pc->($n{$v}, $d) : ''), $proj->($n{$v}) }
print "\nneeds-xs with the switches: ", join(', ', map { "$_ $sv{$_}" } sort keys %sv), "\n";
print "needs-xs, every named culprit has a PCL shim (static): ", $static // 0, " (", $static2 // 0, " of them not admitted with the switches)\n";
# what the first file that names an object shows on its kept STDERR
my %ev;
for my $r (grep { $_->{verdict} eq 'needs-xs' } @j) {
    my ($ff) = grep { exists $r->{xs_files}{$_} } map { $_->[0] } @{ $r->{files} };
    open my $f, '<:raw', "$H/stderr/$A/$r->{name}/t/$ff.err" or die "cpanx-wall: no kept STDERR of $r->{name} $ff\n";
    my $what = 'a loader error';
    while (my $l = <$f>) {
        if ($l =~ /Can't locate loadable object/) { $what = 'no loadable object'; last }
        next if $l !~ /Can't locate \S+\.pm in \@INC/;
        $what = $l =~ m{checked:.*?/deps/} ? 'its .pm is not under lib/ (a root-layout distribution)' : 'its .pm is not found by a child perl the test starts without the closure';
        last;
    }
    $ev{$what}++;
}
print "needs-xs, what the first such file shows: ", join('; ', map { "$_: $ev{$_}" } sort { $ev{$b} <=> $ev{$a} } keys %ev), "\n";
my @sk = grep { $_->{verdict} !~ /^(?:admitted|needs-xs)$/ && %{ $_->{xs_files} || {} } } @j;
print "not needs-xs by the rule, yet a file fails naming a loadable object: ", join(', ', map { "$_->{name} ($_->{verdict})" } @sk), "\n";
my @pa = grep { $_->{verdict} eq 'admitted' && %{ $_->{xs_files} || {} } } @j; print "admitted, with some file that needs an object: ", scalar @pa, "\n";
print "\nCULPRITS of needs-xs: dist | candidates | first failing file | alone | shim for all asked modules | admitted with switches | modules asked\n";
for (sort { $cul{$b}{n} <=> $cul{$a}{n} || $a cmp $b } keys %cul) { my $c = $cul{$_}; printf "%-28s %3d %3d %3d %3d %3d  %s\n", $_, $c->{n}, map({ $c->{$_} // 0 } qw(first alone shim sw)), join ' ', map { $_ . ($shim->($_) ? '*' : '') } sort keys %{ $c->{mods} } }
my (%b, %why);
for my $r (grep { $_->{verdict} eq 'needs-build' } @j) { for (keys %{ $r->{build} }) { $b{$_}{n}++; $b{$_}{alone}++ if keys %{ $r->{build} } == 1; ($b{$_}{why} = $r->{build}{$_}) =~ s/ \(.*// } $why{ join ' + ', sort { $a cmp $b } keys %{ { map { (s/ \(.*//r => 1) } values %{ $r->{build} } } } }++ }
print "\nneeds-build by reason: ", join('; ', map { "$_: $why{$_}" } sort keys %why), "\nCULPRITS of needs-build: dist | candidates | alone | reason\n";
my @b = sort { $b{$b}{n} <=> $b{$a}{n} || $a cmp $b } keys %b; printf "%-32s %3d %3d  %s\n", $_, $b{$_}{n}, $b{$_}{alone} // 0, $b{$_}{why} for @b[0 .. ($#b < 24 ? $#b : 24)]; print scalar(@b), " distributions in all\n";
my $adm = [grep { $_->{verdict} eq 'admitted' } @j]; my ($sh, $un, $moo, $f) = (0) x 4; my %sd;
for my $r (@$adm) { my @s = grep { $has_shim->($r, $_) } @{ $r->{unbuilt} || [] }; $sh++ if @s; $sd{$_}++ for @s; $un += @{ $r->{unbuilt} || [] }; $moo++ if $r->{stratum} eq 'M'; $f += grep { $_->[1] eq 'admitted' } @{ $r->{files} } }
printf "\nADMITTED %d (%d files): M %d; closures holding an xs-unbuilt distribution PCL ships a shim for: %d (%s)\n", scalar @$adm, $f, $moo, $sh, join(', ', map { "$_ $sd{$_}" } sort { $sd{$b} <=> $sd{$a} } keys %sd);
# an admitted distribution whose admitted files name none of its own modules (a boilerplate or POD check
# passes where the load test fails): STATIC, by the module names its lib/ holds
my @idle = grep {
    my $r = $_;
    my $root = "$H/corpus/$A/$r->{name}";
    my @mods;
    File::Find::find({ no_chdir => 1, wanted => sub { push @mods, $1 =~ s{/}{::}gr if m{^\Q$root\E/lib/(.+)\.pm\z} } }, "$root/lib") if -d "$root/lib";
    my $re = join '|', map { quotemeta } @mods;
    !grep { open my $f, '<:raw', "$root/t/$_->[0]" or die "cpanx-wall: $root/t/$_->[0]: $!\n"; local $/; <$f> =~ /\b(?:$re)\b/ }
        grep { $_->[1] eq 'admitted' } @{ $r->{files} };
} @$adm;
my ($ix, $io) = (scalar(grep { %{ $_->{xs_files} } } @idle), scalar @sk);
printf "admitted, yet no admitted file names a module of the distribution: %d (%s)\n", scalar @idle, join(', ', map { $_->{name} } @idle);
printf "  of them %d have a file that fails naming a loadable object; with those and the %d above, %d candidates stop on compiled code: %s of walked, %s of decided, %s projected\n",
    $ix, $io, map { ($_, $pc->($_, $w), $pc->($_, $d), $proj->($_)) } ($n{'needs-xs'} // 0) + $ix + $io;

print "PERL-FAILS-OTHER:\n"; for (grep { $_->{verdict} eq 'perl-fails-other' } @j) { my $d = $_->{detail}; $d =~ s/\(\@INC.*?\) at/at/; print "  $_->{pos} $_->{name}: ", substr($d, 0, 170), "\n" }
