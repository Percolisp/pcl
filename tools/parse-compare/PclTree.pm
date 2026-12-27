# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

package PclTree;
# Loaded with -MPclTree into pl2cl (no change under Pl/): records the expression trees that are LOWERED
# (Pl::ExprToCL::gen_node_form's nodes), maps their PPI tokens back to the file, and writes the parentheses
# that spell PCL's grouping: O <pos> <kind> <root> <line> / C <pos> ... ; positions are byte offsets of the file.
use strict; use warnings; no warnings 'recursion';
use Scalar::Util qw(refaddr);
our (%idx, @T, @keep, %seen, @ins, %stat, %unk, $file, $maindoc, $root, %mutate);
my %OPEN = map {$_=>1} qw/( [ {/; my %CLOSE = map {$_=>1} qw/) ] }/;
my $ASSIGN = qr/^(?:\*\*|\|\||&&|\/\/|[-+*\/.x%&|^]|<<|>>|[&|^]\.|\^\^)?=\z/;
my %ACC = map {$_=>1} qw(a_acc h_acc a_ref_acc h_ref_acc slice_a_acc slice_h_acc slice_a_ref_acc slice_h_ref_acc kv_slice_a_acc kv_slice_h_acc ref_funcall glob_slot);
my %NOPAREN = map {$_=>1} qw(last next redo goto require do eval sub my our local state no use package dump);
my %BLOCKOK = map {$_=>1} qw(print printf say exec system); our ($cur_e,$cur_id);
sub raw { open my $f,'<:raw',$_[0] or die "$_[0]: $!"; local $/; scalar <$f> }
INIT {
  require Pl::Parser; require Pl::ExprToCL; no warnings 'redefine'; no strict 'refs';
  $file = $ENV{PCLTREE_FILE};
  my $pp = \&Pl::Parser::_ppi_parse;
  *Pl::Parser::_ppi_parse = sub { my $d = $pp->(@_);
    if ($d && !$maindoc && length($_[1]) > 0.8 * -s $file) { $maindoc = $d; index_doc($d) } $d };
  my $g = \&Pl::ExprToCL::gen_node_form;
  *Pl::ExprToCL::gen_node_form = sub { my ($s,$id) = @_; my $e = $s->expr_o;
    if ($maindoc && !$seen{refaddr $e}{$id}) { push @keep, $e; $root++; eval { my $sp=span($e,$id,0); my $n=$e->get_a_node($id); if ($sp && c($sp->[0]-1)=~$ASSIGN && !$T[$sp->[0]-1]{seenop} && !($e->is_internal_node_type($n) && $n->{type} eq 'tree_val')) { paren(@$sp,'rhs') } 1 } or $stat{walk_died}++ }
    $g->(@_) };
  if (my $mu = $ENV{PCLTREE_MUTATE}) {                       # THE SENSITIVITY TEST: a planted grouping error, "P:OP:FIELD=V" or "F:NAME=V"
    my ($pm,$fm) = (\&Pl::PExpr::Config::precedences, \&Pl::PExpr::Config::known_no_of_params);
    if ($mu =~ m{^P:(.+):(\w+)=(\w+)\z}) { my ($o,$f,$v)=($1,$2,$3); *Pl::PExpr::Config::precedences = sub { my $h=$pm->(@_); die "no op $o" if !$h->{$o}; $h->{$o}{$f}=$v; $h } }
    elsif ($mu =~ m{^F:(\w+)=(-?\d+)\z}) { my ($o,$v)=($1,$2); *Pl::PExpr::Config::known_no_of_params = sub { my $h=$fm->(@_); $h->{$o}=$v; $h } }
    elsif ($mu =~ m{^W:(\w+)=(\w+)\z}) { my ($o,$v)=($1,$2); my $wc=\&Pl::PExpr::word_class; *Pl::PExpr::word_class = sub { $_[1] eq $o ? $v : $wc->(@_) } }
    else { die "bad mutation $mu" } }
}
sub index_doc { my ($d) = @_;
  for my $t ($d->tokens) { next if !$t->significant; $idx{refaddr $t} = @T; push @T, {t=>$t, c=>$t->content, k=>ref $t} }
  my @st; for my $i (0..$#T) { next if $T[$i]{k} ne 'PPI::Token::Structure'; my $c=$T[$i]{c};
    if ($OPEN{$c}) { push @st,$i } elsif ($CLOSE{$c} && @st) { my $o = pop @st; $T[$o]{m}=$i; $T[$i]{m}=$o } } }
sub c { my $i=shift; defined $i && $i>=0 && $i<=$#T ? $T[$i]{c} : '' }
sub isopen { my $i=shift; $i<=$#T && $T[$i]{k} eq 'PPI::Token::Structure' && $OPEN{$T[$i]{c}} && defined $T[$i]{m} }
sub isclose { my $i=shift; $i>=0 && $T[$i]{k} eq 'PPI::Token::Structure' && $CLOSE{$T[$i]{c}} && defined $T[$i]{m} }
sub isword { my $i=shift; $i>=0 && $i<=$#T && $T[$i]{k} eq 'PPI::Token::Word' }
sub widen { my ($s,$e)=@_; my $go=1; while($go){$go=0; for my $i ($s..$e){ my $m=$T[$i]{m}; next if !defined $m;
  if($m>$e){$e=$m;$go=1;last} if($m<$s){$s=$m;$go=1;last} } } ($s,$e) }
sub chain_fwd { my ($i)=@_;                                              # a term starting at $i, with its postfix chain
  while(1){ if (isopen($i+1) && !(isword($i) && c($i+1) ne '(')) { $i=$T[$i+1]{m}; next }
    if (c($i+1) eq '->' && $i+2<=$#T) { $i+=2; $i=$T[$i]{m} if isopen($i); next } last } return $i }
sub chain_back { my ($i)=@_; my $g=0;
  while($i>0 && $g++<200){ if (isclose($i)) { my $m=$T[$i]{m}; my $p=$m-1;
      if ($p>=0 && isword($p) && c($p)=~/^(?:do|eval)\z/ && c($m) eq '{') { return $p }
      if ($p>=0 && c($p) eq '->') { $i=$p-1; next } if ($p>=0 && isclose($p)) { $i=$p; next }
      if ($p>=0 && $T[$p]{k}=~/Symbol|Magic/) { $i=$p; last } if ($p>=0 && isword($p) && !$NOPAREN{c($p)} && c($p) !~ /^(?:return|if|while|until|unless|and|or|not)\z/) { $i=$p; if(c($p-1) eq '->'){$i=$p-2;next} last }
      $i=$m; last }
    if (c($i-1) eq '->') { $i-=2; next } last }
  $i-- while $i>0 && $T[$i-1]{k} eq 'PPI::Token::Cast' && c($i-1) ne '\\'; return $i }
sub atom_after { my ($i)=@_; return if $i<0||$i>$#T; my $k=$T[$i]{k};
  return [$i,chain_fwd($T[$i]{m})] if isopen($i);
  return [$i,$i] if $k=~/::(?:Quote|QuoteLike|Number|HereDoc|Regexp)\b/ && c($i+1) ne '->';
  return [$i,chain_fwd($i)] if $k=~/::(?:Symbol|Magic|ArrayIndex|Quote)\b/;
  if (c($i) eq '\\') { my $x=atom_after($i+1); return $x?[$i,$x->[1]]:undef }
  if (isword($i)) { return [$i,$i] if c($i+1) eq '=>';
    return [$i,$T[$i+1]{m}] if c($i)=~/^(?:do|eval)\z/ && c($i+1) eq '{' && isopen($i+1);
    if (c($i) eq 'sub') { my $j=$i+1; $j++ while $j<=$#T && c($j) ne '{' && $j<$i+40; return [$i,$T[$j]{m}] if isopen($j) }
    return [$i,chain_fwd($i)] if c($i+1) eq '->' || (c($i+1) eq '(' && isopen($i+1));
    return [$i,$i] if $i==$#T || isclose($i+1) || c($i+1)=~/^[,;?:]\z/ || $T[$i+1]{k} eq 'PPI::Token::Operator' && c($i+1)!~/^(?:[-+<\\!~]|<<|-\w|\+\+|--)\z/ }
  return }
sub atom_before { my ($i)=@_; return if $i<0; my $k=$T[$i]{k};
  return [chain_back($i),$i] if isclose($i) || $k=~/::(?:Quote|QuoteLike|Number|HereDoc|Regexp|Symbol|Magic|ArrayIndex)\b/ || (isword($i) && c($i-1) eq '->') || (isword($i) && !$NOPAREN{c($i)} && ($i==0 || c($i-1)=~/^[;,(\[{]\z/));
  return }
sub fix { my ($s,$e)=@_; ($s,$e)=widen($s,$e); $s-- while $s>0 && isword($s-1) && c($s-1)=~/^(?:my|our|local|state)\z/; [$s,$e] }
sub paren { my ($s,$e,$kind)=@_; push @ins,[$s,$e,$kind,$root]; $stat{"ins_$kind"}++ }
sub dump1 { my ($e,$id)=@_; my $n=$e->get_a_node($id); my @k=@{$e->get_node_children($id)||[]}; my $x=$e->is_internal_node_type($n)?"<$n->{type}>":(ref $n?$n->content.(defined $idx{refaddr $n}?'@':''):$n); @k?"$x(".join(' ',map{dump1($e,$_)}@k).')':$x }
sub miss { print STDERR "MISS $_[0]: ",dump1($cur_e,$cur_id),"\n" if $ENV{PCLTREE_DEBUG}; $stat{unlocated}++; $unk{$_[0]}++; return }
sub term { my ($e,$k)=@_; my $n=$e->get_a_node($k); my $int=$e->is_internal_node_type($n); return 1 if !$int && !@{$e->get_node_children($k)||[]}; return 0 if !$int; return $n->{type}=~m{^(?:string_concat|array_str_interp|filehandle|func_ref|inline_lambda|anon_sub|readline|glob|backtick|tree_val|progn|arr_init|hash_init|funcall|methodcall)\z} || $ACC{$n->{type}} ? 1 : 0 }
sub kids_seq { my ($e,$from,@k)=@_; my ($cur,$s,$end)=($from); my ($bad,$blk)=(0,0);    # spans of comma-separated kids
  for my $k (@k) { my $n=$e->get_a_node($k); my $sp=span($e,$k,0);
    if (!$sp && defined $cur && term($e,$k)) { my $j=$cur; $j++ if defined $end && c($j)=~/^(?:,|=>)\z/;
      my $imp = !$e->is_internal_node_type($n) && ref($n)=~/Symbol|Magic/;
      if (defined $end && $j==$cur && !$blk) { }                              # no comma: an implicit argument
      else { $sp=atom_after($j); $sp=undef if $sp && $imp && c($sp->[0]) ne $n->content; $bad=1 if !$sp && !$imp } }
    elsif (!$sp) { $bad=1 }
    if ($sp) { $s=$sp->[0] if !defined $s || $sp->[0]<$s; $end=$sp->[1] if !defined $end || $sp->[1]>$end; $cur=$sp->[1]+1; $bad=0; $blk=($e->is_internal_node_type($n) && $n->{type} eq 'inline_lambda' && c($sp->[1]) eq '}') ? 1 : 0 } }
  return ($s,$end,$bad) }
sub span { my ($e,$id,$now)=@_; local ($cur_e,$cur_id)=($e,$id); $seen{refaddr $e}{$id}=1; my $n=$e->get_a_node($id); my @k=@{$e->get_node_children($id)||[]};
  my $int=$e->is_internal_node_type($n); my $i = ref $n && !$int ? $idx{refaddr $n} : undef;
  if (!$int && !@k) { return defined $i ? fix($i,$i) : undef }
  my $ty = $int ? $n->{type} : $n->content;
  if ($int && $ACC{$ty}) { my $b=span($e,$k[0],0); my @r=map{scalar span($e,$_,0)} @k[1..$#k]; 
    if (!$b && @r && $r[0]) { my $q=$r[0][0]; $q-- while $q>0 && !isopen($q-1) && !isclose($q-1) && $r[0][0]-$q<40; my $p=$q-2; $p-- if c($p) eq '->'; $b=[chain_back($p),$p] if isopen($q-1) && $p>=0 && ($T[$p]{k}=~m{Symbol|Magic} || isclose($p)) }
    return miss($ty) if !$b;
    my ($s,$t)=@$b; my $did=0;
    if (c($t+1) eq '}' && c($s-1) eq '{' && $T[$s-1]{m}//-1==$t+1) { $s--; $t++; }
    $s-- if $s>0 && $T[$s-1]{k} eq 'PPI::Token::Cast' && c($s-1) ne '\\';
    my $j=$t+1; $j++ if c($j) eq '->'; if (isopen($j)) { $t=$T[$j]{m}; $did=1 } elsif ($j>$t+1 && $j<=$#T) { $t=$j; $did=1 }
    for (grep {$_} @r) { return miss("$ty-kid") if $_->[1]>$t } return fix($s,$t) }
  if ($ty eq 'methodcall' && $int) { my $m; my $mn=$e->get_a_node($k[1]//-1); $m=$idx{refaddr $mn} if ref $mn && defined refaddr $mn;
    my $b=span($e,$k[0],0); my @r=map{scalar span($e,$_,0)} @k[1..$#k]; 
    if (!defined $m && $b && c($b->[1]+1) eq '->') { $m=$b->[1]+2 } return miss($ty) if !defined $m;
    if (c($m-1) eq '->') { $b=isword($m-2)?[$m-2,$m-2]:atom_before($m-2) if !$b; return miss($ty) if !$b; my $t=$m; $t=$T[$m]{m} if isopen($m); $t=$T[$t+1]{m} if c($t+1) eq '(' && isopen($t+1); return fix($b->[0],$t) }
    my $t=$m+1; for (grep{$_}$b,@r){$t=$_->[1] if $_->[1]>$t} $t=$T[$t+1]{m} if c($t+1) eq '(' && isopen($t+1); return fix($m,$t) }
  if ($ty eq 'funcall' && $int) { my $fn=$e->get_a_node($k[0]); my $f=ref $fn?$idx{refaddr $fn}:undef; my $name=ref $fn && !$e->is_internal_node_type($fn)?$fn->content:'?'; $seen{refaddr $e}{$k[0]}=1;
    if (defined $f && c($f) ne $name && c($f)!~/\Q$name\E\z/) { $f=undef }
    my ($s,$t,$bad)=kids_seq($e,defined $f?(c($f+1) eq "(" ? $f+2 : $f+1):undef,@k[1..$#k]);
    if (!defined $f) { return miss('funcall-name') if !defined $s; my $sp=fix($s,$t); my $p=$sp->[0]-1; $p-- if c($p) eq '('; return miss('funcall-name') if !(isword($p) && c($p)=~/\Q$name\E\z/); $f=$p }
    if (c($f+1) eq '(' && isopen($f+1)) { my $cl=$T[$f+1]{m}; return [$f,$cl] if !defined $t || $t<=$cl; }
    elsif (c($f+1) eq '{' && isopen($f+1)) { my $cl=$T[$f+1]{m}; $t=$cl if !defined $t || $t<$cl; }
    return $bad?miss("args:$name"):[$f,$f] if !defined $t; return miss("args:$name") if $bad;
    (undef,$t)=widen($f,$t);
    if ($NOPAREN{$name}) { }
    elsif (c($f+1) eq '{' && !$BLOCKOK{$name}) { paren($f,$t,'blockcall') if !$now }
    else { push @ins,[$f+1,$t,'call',$root,$f]; $stat{ins_call}++ }
    return [$f,$t] }
  if ($ty eq 'ternary' && $int) { my @s=map{scalar span($e,$_,0)} @k; my ($c,$a,$b)=@s; 
    if(!$c && term($e,$k[0])){ my $q; if($a){$q=$a->[0]-1} $c=atom_before($q-1) if defined $q && c($q) eq '?' }
    if(!$b && term($e,$k[2])){ my $q; if($a){$q=$a->[1]+1}elsif($c && c($c->[1]+1) eq '?'){my $x=atom_after($c->[1]+2); $q=$x->[1]+1 if $x} $b=atom_after($q+1) if defined $q && c($q) eq ':' }
    return miss('ternary') if !$c||!$b; my $sp=fix($c->[0],$b->[1]); paren(@$sp,'ternary') if !$now; return $sp }
  if ($ty eq 'prefix_op' && $int) { my $on=$e->get_a_node($k[0]); my $o=ref $on?$idx{refaddr $on}:undef; $seen{refaddr $e}{$k[0]}=1; my $oc=eval{$on->content}//'';
    my $r=span($e,$k[1],0); $r=atom_after($o+1) if !$r && defined $o && term($e,$k[1]); return miss("prefix $oc") if !$r;
    if (!defined $o) { my $p=$r->[0]-1; $p++ if c($p) ne $oc && length $oc && index(c($p+1),$oc)==0; return miss("prefix $oc") if index(c($p),$oc)!=0 || !length $oc; $o=$p }
    my $sp=fix($o,$r->[1]); paren(@$sp,'prefix') if !$now && $oc!~/^(?:[\$\@%&*]|\$#)\z/; return $sp }
  if ($ty eq 'postfix_op' && $int) { my $r; for(@k){my $x=span($e,$_,0); $r//=$x if $x} return miss('postfix') if !$r; my $t=$r->[1]; $t++ if c($t+1)=~/^(?:\+\+|--)\z/; paren($r->[0],$t,'postfix') if !$now && c($t)=~/^(?:\+\+|--)\z/; return fix($r->[0],$t) }
  if ($int && $ty=~/^(?:tree_val|arr_init|hash_init|progn)\z/) { my ($s,$t,$bad)=kids_seq($e,undef,@k); 
    if (defined $s) { my $sp=fix($s,$t); return $sp if $ty eq 'progn'; ($s,$t)=@$sp; $t++ if c($t+1)=~/^,|=>\z/ && isclose($t+2); 
      my $p=$s; $p-- while $p>0 && !isopen($p-1) && !isclose($p-1) && $bad>=0 && $s-$p<200 && $p-1>=0 && c($p-1) ne ';';   # leading unlocated items
      if (isopen($p-1) && $T[$p-1]{m}>=$t) { return fix($p-1,$T[$p-1]{m}) } return miss($ty) } return }
  if ($int && $ty=~m{^(?:string_concat|filehandle|func_ref|inline_lambda|anon_sub|readline|glob|backtick|tree_val)\z}) { span($e,$_,0) for @k; return }
  if (@k==2) { my $op=$ty; my $as=$op=~$ASSIGN; my $kn=$as; 
    if ($op eq 'x') { my $c=$e->get_a_node($k[0]); my $ct=$e->is_internal_node_type($c)?$c->{type}:(@{$e->get_node_children($k[0])||[]}?$c->content:'leaf'); $kn=1 if $ct!~m{^(?:[-+*/.%]|<<|>>|[<>]=?|[=!]=|[lg][te]|eq|ne|cmp|<=>|&&?|\|\|?|//|and|or|xor|ternary|\.\.\.?)\z} }
    my $l=span($e,$k[0],$kn); my $r=span($e,$k[1],0);
    if (!defined $i) { my $p=$l?$l->[1]+1:$r?$r->[0]-1:-1; $i=$p if c($p) eq $op; } return miss("synthetic $op") if !defined $i;
    $l=atom_before($i-1) if !$l && term($e,$k[0]); $r=atom_after($i+1) if !$r && term($e,$k[1]); $T[$i]{seenop}=1; return miss("bin $op") if !$l||!$r;
    return miss("order $op") if $l->[1]>=$i || $r->[0]<=$i;
    my $sp=fix($l->[0],$r->[1]); $T[$i]{ok}=1; paren(@$sp,'binary') if !$now; $stat{lhs_not_wrapped}++ if $now; return $sp }
  $unk{"type $ty/".@k}++; if (@k) { span($e,$_,0) for @k } return defined $i?fix($i,$i):undef }
END { if ($maindoc && $ENV{PCLTREE_OUT}) { my $st=$?; eval { finish(); 1 } or print STDERR "PclTree: $@"; $?=$st } }
sub finish {
  my $src=raw($file); my $d=Pl::Parser::_ppi_new($src) or die "no raw doc"; my @ls=(0); push @ls,pos($src) while $src=~/\n/g;
  my @R; for my $t ($d->tokens) { next if !$t->significant; my $l=$t->location; my $o=$ls[$l->[0]-1]+$l->[1]-1; my $c=$t->content; 
    push @R,{c=>$c,o=>$o,l=>$l->[0],good=>substr($src,$o,length $c) eq $c} }
  if ($ENV{PCLTREE_DEBUG}) { for (@R) { if (!$_->{good}) { print STDERR "BADOFF line $_->{l} off $_->{o} token ",substr($_->{c},0,30)," text ",substr($src,$_->{o},12),"\n"; last } } }
  my ($i,$j)=(0,0); my @map; my $dbg=$ENV{PCLTREE_DEBUG}; my $enc=sub{my $c=$T[$_[0]]{c}; utf8::encode($c) if $c=~/[^\x00-\xff]/ ; $c};
  my $same=sub{ my($a,$b)=@_; return 0 if $a>$#T||$b>$#R; my $x=$enc->($a); my $y=$R[$b]{c}; return 1 if $x eq $y; my $z=$x; utf8::encode($z); $z eq $y };
  while($i<@T && $j<@R){ if($same->($i,$j)){$map[$i++]=$j++;next} my $hit; W: for my $d(1..300){for my $a(0..$d){my $b=$d-$a; if($same->($i+$a,$j+$b)&&$same->($i+$a+1,$j+$b+1)&&$same->($i+$a+2,$j+$b+2)){$hit=[$a,$b];last W}}} if (!$hit) { print STDERR "ALIGN lost at ", join(" ",map{c($_)}$i-2..$i+4)," | ",join(" ",map{$_->{c}}@R[$j..$j+4]),"\n" if $dbg; last } $i+=$hit->[0];$j+=$hit->[1]; $stat{realigned}++ }
  open my $o,'>:raw',$ENV{PCLTREE_OUT} or die; my %dup;
  for my $x (@ins) { my ($s,$e,$k,$r,$f)=@$x; next if $dup{"$s,$e,".($k eq 'call'?'c':'w')}++; my ($p,$q)=($map[$s],$map[$e]); my $pf=defined $f?$map[$f]:undef;
    if(!defined $p||!defined $q||!$R[$p]{good}||!$R[$q]{good}||(defined $f&&!defined $pf)){$stat{unmapped}++;next}
    if(defined $pf && ($k eq 'call')){ printf $o "I\t%d\t%d\t%s\t%d\t%d\n",$R[$pf]{o}+length($R[$pf]{c}),$R[$q]{o}+length($R[$q]{c}),$k,$r,$R[$p]{l} }
    else { printf $o "I\t%d\t%d\t%s\t%d\t%d\n",$R[$p]{o},$R[$q]{o}+length($R[$q]{c}),$k,$r,$R[$p]{l} } $stat{inserted}++ }
  my ($ops,$in,$ok)=(0,0,0); for(@T){ next if $_->{k} ne 'PPI::Token::Operator' || $_->{c}=~/^(?:,|=>|->|[?:]|!|~|\\|not|\+\+|--|-[a-zA-Z])\z/; $ops++; $in++ if $_->{seenop}; $ok++ if $_->{ok} }
  for my $z (0..$#T){ my $t=$T[$z]; next if $t->{k} ne "PPI::Token::Operator" || $t->{seenop} || $t->{c}=~/^(?:,|=>|->|[?:]|!|~|\\|not|\+\+|--|-[a-zA-Z])\z/; my $j=$map[$z]; print $o "M\t$t->{c}\t".(defined $j?$R[$j]{l}:"?")."\n" }
  @stat{qw(ops ops_seen ops_ok tokens)}=($ops,$in,$ok,scalar @T);
  print $o "S\t$_\t$stat{$_}\n" for sort keys %stat; print $o "U\t$_\t$unk{$_}\n" for sort keys %unk; close $o }
1;
