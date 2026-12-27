# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# one.pl FILE INS OUT [-I...] : (inside the confinement) Deparse -p -l of FILE and of FILE with PCL's parentheses; the chunks that differ.
use strict; use warnings; my ($file,$ins,$out,@inc)=@ARGV; $ENV{PERL_HASH_SEED}=0;
sub slurp { open my $f,'<:raw',$_[0] or return ''; local $/; scalar <$f> }
my $src=slurp($file); my (@I,@meta); for (split /\n/,slurp($ins)) { my @f=split /\t/; if($f[0] eq 'I'){push @I,[@f[1..5]]} else {push @meta,$_} }
(my $dir=$file)=~s{/[^/]*\z}{}; my $tmp="./copy"; mkdir $tmp;
my $sfx = $file=~/(\.\w+)\z/ ? $1 : '.pl';
sub deparse { my ($text)=@_; my $f="$tmp/unit$sfx"; open my $o,'>:raw',$f or die; print $o $text; close $o;     # the same name both times
  my $pid=fork(); if(!$pid){ open STDIN,'<','/dev/null'; open STDOUT,'>',"$tmp/o"; open STDERR,'>',"$tmp/e"; alarm 40; exec $^X,@inc,($file=~m{\.pl\z}?"-I$dir":()),'-MO=Deparse,-p,-l',$f; exit 9 }
  waitpid $pid,0; return ($?,slurp("$tmp/o"),slurp("$tmp/e")) }
sub apply { my (@i)=@_; my %a; my $s=$src; for(@i){ my($p,$q,$k)=@$_; $a{$q}[0].=')'; $a{$p}[$k eq 'call'?1:2].='(' }
  for my $p (sort{$b<=>$a} keys %a){ substr($s,$p,0)=join '',map{$_//''}@{$a{$p}}[0,1,2] } $s }
sub chunks { my @c; my $l=0; my $t=''; for(split /^/,$_[0]){ if(/^\s*#line (\d+)/){push @c,[$l,$t];$l=$1;$t=''} else {$t.=$_} } push @c,[$l,$t]; for(@c){$_->[1]=~s/^\s+//mg} @c }
open my $O,'>:raw',$out or die; my ($r0,$o0,$e0)=deparse($src);
if ($r0 || $e0!~/syntax OK/) { print $O "R\tperl-cannot\t".(split /\n/,$e0)[0]."\n"; exit }
my @a=chunks($o0); print $O "N\tchunks\t".@a."\n"; print $O "N\tinsertions\t".@I."\n";
my ($r1,$o1,$e1); my $rm=0; my @use=@I; my $try=0;
while(1){ ($r1,$o1,$e1)=deparse(apply(@use)); last if !$r1 && $e1=~/syntax OK/; if(++$try>60){print $O "R\tgave-up\t".substr($e1,0,200)=~s/\n/ | /gr."\n";exit}
  my ($l)=$e1=~/ line (\d+)/; my ($msg)=split /\n/,$e1; $msg//='(none)'; if(!defined $l){print $O "R\tno-line\t$msg\n";exit}
  my %bad; my $w=0; while(!%bad && $w<40 ){ $bad{$_->[3]}=1 for grep{$_->[4]<=$l && $_->[4]>=$l-$w} @use; $w++ } my $n=@use; @use=grep{!$bad{$_->[3]}} @use; $rm+=$n-@use;
  print $O "X\t$l\t".($n-@use)."\t$msg\n"; if($n==@use){print $O "R\tstuck\t$msg\n";exit} }
print $O "N\tremoved\t$rm\nN\tretries\t$try\n"; my @b=chunks($o1); print $O "N\tchunks2\t".@b."\n";
sub key { my $t=$_[0][1]; $t=~s{\(0x[0-9a-f]+\)}{(0x)}g; $t }   # the text; a #line may move with a parenthesis
if (@a==@b) { for my $i(0..$#a){ next if key($a[$i]) eq key($b[$i]); d($a[$i],$b[$i]) } }
else { print $O "N\tchunkcount-differs\t1\n"; my ($i,$j)=(0,0); while($i<@a||$j<@b){ if($i<@a&&$j<@b&&key($a[$i]) eq key($b[$j])){$i++;$j++;next}
    my ($x,$y); W: for my $q(1..200){for my $p(0..$q){ my $u=$i+$p;my $v=$j+$q-$p; if($u<@a&&$v<@b&&key($a[$u]) eq key($b[$v])){($x,$y)=($u,$v);last W}}} $x//=@a;$y//=@b;
    while($i<$x||$j<$y){ d($i<$x?$a[$i++]:[0,'(none)'],$j<$y?$b[$j++]:[0,'(none)']) } } }
sub d { my($a,$b)=@_; my @t=map{(my $t=$_->[1])=~s/\n/~/g;$t} $a,$b; my $p=0; $p++ while $p<length $t[0] && $p<length $t[1] && substr($t[0],$p,1) eq substr($t[1],$p,1); my $s=$p>40?$p-40:0;
  print $O "D\t".($a->[0]||$b->[0])."\t".substr($t[0],$s,150)."\t".substr($t[1],$s,150)."\n" }
print $O "E\tdone\n";
