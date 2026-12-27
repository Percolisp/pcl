# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# draw.pl ROOT [--paths LIST]
#   without --paths: DRAW 200 files (id, stratum, path), 50 of each of four strata in the order of
#   SHA-256("s556p3:<stratum>:<path>"), board at most 5 per distribution, none replaced:
#     rosetta  *.pl of the Rosetta corpus          pwc    *.pl of the sample PWC-A
#     lib      *.pm under the checkout's lib/       board  *.pm under lib/ of the board's distributions
#   with --paths: the rows of LIST with each file's absolute path added (run.sh); a row that has one keeps it.
use strict; use warnings; use Digest::SHA 'sha256_hex'; use File::Find;
my $root = shift; unshift @INC, "$root/tools/lib"; require PCLPaths;
sub board_dir { $ENV{PCL_CPAN_BUILD} // "$ENV{HOME}/.cpan/build" }   # as tools/drop-census.pl
my %dir = (rosetta => PCLPaths::rosetta_dir().'/corpus/rosetta', pwc => PCLPaths::pwc_dir().'/corpus', lib => "$root/lib");
sub tree { my ($d,$re)=@_; my @f; find({no_chdir=>1,wanted=>sub{push @f,substr($_,1+length $d) if -f && /$re/}},$d); @f }
if (@ARGV && $ARGV[0] eq '--paths') { $dir{board} = board_dir(); open my $l,'<',$ARGV[1] or die "$ARGV[1]: $!";
  while(<$l>){ next if /^#/ || !/\S/; chomp; my ($id,$st,$r,$p)=split /\t/; $p//=($dir{$st}//die "no stratum $st")."/$r"; print join("\t",$id,$st,$r,$p),"\n" } exit }
my %pop = (rosetta=>[tree($dir{rosetta},qr/\.pl\z/)], pwc=>[tree($dir{pwc},qr/\.pl\z/)], lib=>[tree($dir{lib},qr/\.pm\z/)]);
$dir{board} = board_dir(); my %d;
open my $bf,'<',"$root/baselines/cpan-board14-fails.tsv" or die; while(<$bf>){next if /^#/; $d{$1}++ if m{^([^/\t]+)} && -d "$dir{board}/$1/lib"}
$pop{board}=[map{my $d=$_; map{"$d/lib/$_"} tree("$dir{board}/$d/lib",qr/\.pm\z/)} sort keys %d];
for my $s (qw(rosetta pwc lib board)) { my (%n,$k); print STDERR "$s population ".@{$pop{$s}}."\n";
  for my $r (sort{$a->[0] cmp $b->[0]} map{[sha256_hex("s556p3:$s:$_"),$_]} @{$pop{$s}}) { my $p=$r->[1];
    if($s eq 'board'){my($d)=$p=~m{^([^/]+)}; next if $n{$d}++>=5}
    print join("\t",sprintf('%s-%02d',$s,++$k),$s,$p),"\n"; last if $k==50 } }
