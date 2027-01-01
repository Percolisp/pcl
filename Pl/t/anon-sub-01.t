#          -*-Mode: CPerl -*-
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# Test anonymous subroutines in map/grep/sort

use v5.32;
use strict;
use warnings;

use lib ".";


use FindBin ();
use lib "$FindBin::RealBin/../..";
use Pl::VendorPPI;   # PPI, from vendor/PPI/lib (s527a)
use PPI::Dumper;
use File::Temp qw(tempfile);
use FindBin qw($RealBin);
use lib $RealBin;
use PCLCore;

use Test::More tests => 75;
BEGIN { use_ok('Pl::PExpr') };

my $code;
my $doc;
my $expr_o;
my $expr;
my $node_id;

# ----------------------------------------------------------------------
# Helper functions

sub parse_expr {
  my $code    = shift;

  my $doc     = PPI::Document->new(\$code);
  my $expr    = _get_ppi_part($doc);
  my $expr_o  = Pl::PExpr->new(
      e => $expr,
      full_PPI => $doc,
  );

  my $node_id = $expr_o->parse_expr_to_tree($expr);

  return ($expr_o, $node_id);
}

sub _get_ppi_part {
  my $doc     = shift;
  my $stmt_ix = shift // 0;

  my @stmts;
  my @parts;
  if (ref($doc) eq 'PPI::Document') {
    @stmts    = $doc->children();
    @parts    = $stmts[$stmt_ix]->children();
  } elsif (ref($doc) eq 'PPI::Statement') {
    @parts    = $doc->children();
  } else {
    die "Code is not PPI::Document?? Is: " . ref($doc);
  }

  return \@parts;
}

sub verify_funcall {
  my ($expr_o, $node_id, $func_name, $msg) = @_;
  
  my $node = $expr_o->get_a_node($node_id);
  ok($expr_o->is_internal_node_type($node), "$msg - is internal node");
  is($node->{type}, 'funcall', "$msg - is funcall");
  
  my $children = $expr_o->get_node_children($node_id);
  my $func_node = $expr_o->get_a_node($children->[0]);
  is($func_node->content(), $func_name, "$msg - function name is $func_name");
  
  return $children;
}

sub verify_has_anon_sub {
  my ($expr_o, $children, $msg) = @_;
  
  # Second child should be anon_sub (first arg to map/grep/sort)
  ok(scalar(@$children) >= 2, "$msg - has at least 2 children");
  
  my $block_node = $expr_o->get_a_node($children->[1]);
  ok($expr_o->is_internal_node_type($block_node), "$msg - first arg is internal node");
  is($block_node->{type}, 'anon_sub', "$msg - first arg is anon_sub");
}

# ----------------------------------------------------------------------
# Tests

diag "";
diag "-------- map with Block:";

# map { $_ * 2 } @array
($expr_o, $node_id) = parse_expr('map { $_ * 2 } @array');
my $children = verify_funcall($expr_o, $node_id, 'map', "map with block");
verify_has_anon_sub($expr_o, $children, "map has anon_sub");

# Check that it has 3 children: map, block, @array
is(scalar(@$children), 3, "map has 3 children (func, block, array)");


diag "";
diag "-------- grep with Block:";

# grep { $_ > 5 } @list
($expr_o, $node_id) = parse_expr('grep { $_ > 5 } @list');
$children = verify_funcall($expr_o, $node_id, 'grep', "grep with block");
verify_has_anon_sub($expr_o, $children, "grep has anon_sub");

is(scalar(@$children), 3, "grep has 3 children (func, block, list)");


diag "";
diag "-------- sort with Block:";

# sort { $a <=> $b } @numbers
($expr_o, $node_id) = parse_expr('sort { $a <=> $b } @numbers');
$children = verify_funcall($expr_o, $node_id, 'sort', "sort with block");
verify_has_anon_sub($expr_o, $children, "sort has anon_sub");

is(scalar(@$children), 3, "sort has 3 children (func, block, numbers)");


diag "";
diag "-------- Hash vs Block Disambiguation:";

# Hash constructor (has =>)
($expr_o, $node_id) = parse_expr('{ key => value }');
my $node = $expr_o->get_a_node($node_id);
is($node->{type}, 'hash_init', "Hash with => is hash_init, not anon_sub");

# Block in map (no =>)
($expr_o, $node_id) = parse_expr('map { $_ * 2 } @x');
$children = $expr_o->get_node_children($node_id);
my $block = $expr_o->get_a_node($children->[1]);
is($block->{type}, 'anon_sub', "Block without => becomes anon_sub in map");


diag "";
diag "-------- Block Metadata:";

# TODO: Block metadata tracking not yet implemented
# The get_metadata call would need to be on $expr_o->node_tree
# and the block_context would need to be set during parsing
SKIP: {
  skip "Block metadata not yet implemented", 1;
  ($expr_o, $node_id) = parse_expr('map { $_ } @x');
  $children = $expr_o->get_node_children($node_id);
  my $block_id = $children->[1];
  my $metadata = $expr_o->node_tree->get_metadata($block_id, 'block_context');
  is($metadata, 'map', "Block metadata records function context");
}


diag "";
diag "-------- Non-Block Functions:";

# Regular function calls should not create anon_sub
($expr_o, $node_id) = parse_expr('push @array, $value');
$children = verify_funcall($expr_o, $node_id, 'push', "push is regular funcall");

# First arg should NOT be anon_sub
my $first_arg = $expr_o->get_a_node($children->[1]);
ok(!($expr_o->is_internal_node_type($first_arg) && $first_arg->{type} eq 'anon_sub'),
   "push first arg is not anon_sub");


diag "";
diag "-------- task #516: `(sub {...})->()` — the paren-scalar-base family's";
diag "-------- fourth member, `->(`";

# `->` on a PARENTHESISED expression dereferences ONE scalar value; the paren
# group is not a list.  ExprToCL's other three postfix-arrow emitters
# (`->method`, `->[i]`, `->{k}`) already ask _is_paren_scalar_base and lower
# such a base in SCALAR context; gen_ref_funcall_form did not.  So in LIST
# context the group lowered to `(vector (lambda ...))` and p-funcall-ref
# rejected the vector — "Not a CODE reference", fatal, taking the whole file
# with it.  In SCALAR context the progn collapsed on its own, which is why
# `my $s = (sub{...})->()` always worked and the SAME expression inside a
# `print` list did not.  Rows 1-7 all died on the base tree; 8, 9, 10 are the
# inverses that were already right and must stay right (verified by an inverse
# run on a 23e3005 worktree, s443h).

my $project_root = "$RealBin/../..";
my $pl2cl_bin    = "$project_root/pl2cl";
my $runtime_lisp = "$project_root/cl/pcl-runtime.lisp";
my @sbcl_rt      = PCLCore::sbcl_prefix($runtime_lisp);

sub _write_pl {
    my ($src) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $src;
    close $fh;
    return $pl_file;
}

sub _run_pcl {
    my ($src) = @_;
    my $cl = PCLCore::transpile("$pl2cl_bin --no-cache " . _write_pl($src));
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl;
    close $cl_fh;
    my $out = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $out =~ s/^;.*\n//gm;
    $out =~ s/^PCL Runtime loaded\n//gm;
    $out =~ s/^\s*\n//gm;
    chomp $out;
    return $out;
}

sub both_agree {
    my ($src, $desc) = @_;
    my $perl = `perl @{[ _write_pl($src) ]} 2>&1`;
    chomp $perl;
    my $pcl  = _run_pcl($src);
    is($pcl, $perl, "$desc (perl: " . ($perl =~ s/\n/\\n/gr) . ")")
        or diag "pcl=[$pcl]";
}

my $F = 'sub f { return "F(@_)" }' . "\n";

# ---- the bug: `->(` on a paren group, in LIST context ---------------------

both_agree('print "c3 [", (sub { return "x" })->(), "]\n";',
           '#516 the repro: an immediately-called anon-sub LITERAL');

both_agree('print "[", (sub { my @a = @_; return "y@a" })->(1,2), "]\n";',
           '#516 ... with arguments');

both_agree('print "[", (sub { return sub { return "z" } })->()->(), "]\n";',
           '#516 ... chained: a sub that returns a sub');

both_agree($F . 'print "[", (\&f)->(7), "]\n";',
           '#516 ... a \&NAME code ref in parens');

both_agree($F . 'my $c = \&f; print "[", ($c)->(9), "]\n";',
           '#516 ... a parenthesised SCALAR (not anon-sub-specific)');

both_agree($F . 'sub mk { return \&f } print "[", (mk())->(3), "]\n";',
           '#516 ... a CALL that returns a code ref');

both_agree('my @r = (sub { return (1,2,3) })->(); print "[", scalar(@r), " @r]\n";',
           '#516 ... list context: the sub is called, its LIST returned');

# ---- the inverses: already right before the fix, must stay right ----------

both_agree('my $s = (sub { return (1,2,3) })->(); print "[$s]\n";',
           '#516 inverse: SCALAR context was already right');

both_agree('(sub { print "[void]\n" })->();',
           '#516 inverse: VOID context was already right');

both_agree('print "[", (sub{ "A" }, sub{ "B" })[1]->(), "]\n";',
           '#516 inverse: a LIST SLICE followed by ->() is a list, not a base');

# ---- the emission shape (what the vector was) ----------------------------

{
    my $cl = PCLCore::transpile("$pl2cl_bin --no-cache "
                 . _write_pl('print "a", (sub { return 1 })->(), "\n";'));
    unlike($cl, qr/\(p-funcall-ref\s*\(vector/,
           '#516 shape: the invocant of ->( is never wrapped in a (vector ...)');
}

diag "";
diag "-------- task #527: a MULTI-element paren base, for all four members";

# #516's residue.  _is_paren_scalar_base required EXACTLY ONE child, but perl's
# rule for the invocant of a postfix `->` is the comma operator's LAST element
# in scalar context -- every element still evaluated, for its side effects.  So
# `(1,2,$r)->[1]` was 2 (the group lowered as a LIST and the subscript indexed
# IT: silent wrong), while `->{k}` / `->(...)` / `->method` died "Not a HASH
# reference" / "Not a CODE reference" / "on unblessed reference".  The first
# FIVE rows diverged on the base tree (verified by an inverse run, s448p); the
# rest are the shapes that were already right and must stay right -- in
# particular the LIST SLICE `(1,2,3)[1]`, a different operator that never
# reaches this predicate (PExpr marks it list_ctx_subscript), and the
# SCALAR-context spelling, where the progn already collapsed on its own.

my $R = 'my $r = [10,20]; my $h = {a=>"HA"}; my $cr = sub { "CR(@_)" };' . "\n"
      . 'package O1; sub new { bless {n=>"obj"}, shift } sub m1 { "M1:" . $_[0]{n} }'
      . "\npackage main; my \$o = O1->new;\n";

both_agree($R . 'print "[", (1,2,$r)->[1], "]\n";',
           '#527 the repro: a multi-element paren base of ->[i]');

both_agree($R . 'print "[", (1,2,$h)->{a}, "]\n";',
           '#527 ... of ->{k}');

both_agree($R . 'print "[", (1,2,$cr)->(4), "]\n";',
           '#527 ... of ->(...)');

both_agree($R . 'print "[", (1,2,$o)->m1(), "]\n";',
           '#527 ... of ->method');

# perl evaluates EVERY element of the comma expression, not just the last.
# Spelled in LIST context (inside a print list) — that is the position the bug
# lived in; the SCALAR spelling `my $v = (f(),g(),$r)->[0]` collapsed the progn
# on its own and was already right, exactly as #516's inverse rows record.
both_agree('my @log; sub f { push @log, "f"; 1 } sub g { push @log, "g"; 2 }
            my $r = [10,20];
            print "[", (f(),g(),$r)->[0], " ", join(",",@log), "]\n";',
           '#527 ... and every element is evaluated for its side effects');

both_agree('my @log; sub f { push @log, "f"; 1 } sub g { push @log, "g"; 2 }
            my $r = [10,20];
            my $v = (f(),g(),$r)->[0];
            print "[$v ", join(",",@log), "]\n";',
           '#527 inverse: the SCALAR-context spelling was already right');

# ---- the inverses: already right before the fix, must stay right ----------

both_agree($R . 'print "[", ($r)->[1], " ", ($h)->{a}, " ", ($cr)->(9), " ", ($o)->m1(), "]\n";',
           '#527 inverse: the SINGLE-element paren base of all four');

both_agree($R . 'print "[", ($r//0)->[0], "]\n";',
           '#527 inverse: a single-element base that is an expression');

both_agree('print "[", ((1,2,3)[1]), " ", join(",", (10,20,30)[0,2]), "]\n";',
           '#527 inverse: the LIST SLICE (LIST)[i] is a different operator');

# ... and its qw spelling.  `qw(a b c)[2]` IS `(LIST)[2]`, but PExpr's
# qw-subscript branch never set the `list_ctx_subscript` marker its paren twin
# sets -- the shape got by on the base "happening" to be a multi-child node.
# The moment #527 taught _is_paren_scalar_base that a multi-element group IS a
# scalar base, all FOUR qw-slice sites in perl-tests (array.t, context.t,
# flip.t, list.t) started dereferencing the LAST WORD; setting the marker is
# the fix, and it also closes the single-word spelling, which answered EMPTY
# on the base tree where perl says the word (measured s448p).
both_agree('print "[", qw(foo bar snorfle)[2], " ", join("", qw(a b c)[2,0,1]),
                  " ", qw(only)[0], " ", join(",", qw(x y z)[0..1]), "]\n";',
           '#527 the qw-slice spelling of (LIST)[i], including a ONE-word list');

both_agree('sub cx { my $c = qw[void scalar list][wantarray + defined wantarray]; $c }
            my @l = cx(); my $s = cx();
            my @sl = qw(a b)[2,3];
            print "[$l[0] $s ", scalar(@sl), "]\n";',
           '#527 ... the corpus shapes: a wantarray-indexed qw slice and an out-of-range one');

# The BRACED spelling of the same base, `${ EXPR }[i]` -- t/op/gmagic.t:109 and
# :114, and the only diff the 1036-file A/B found for this fix.  Same rule: the
# block's value in scalar context, so a multi-element group is the comma
# operator.  All four rows below were EMPTY on the base tree; the first two are
# LVALUES.
both_agree('my $r = [1,2,3]; my $s = \$r; my $true = 1; my $h = {a=>"HA"};
            ${ (), $$s }[0] = 73;
            ( ! $true ? undef : $$s )->[0] = 74;
            print "[", $$s->[0], " ", ${ (), $$s }[1], " ", ${ 0, $$s }[2],
                  " ", ${ (), $h }{a}, "]\n";',
           '#527 the braced ${ EXPR }[i] spelling, as an lvalue and as a read');

both_agree('my @plain = (1,2,3); my @nested = ((1,2,3));
            print "[", scalar(@plain), scalar(@nested), "]\n";',
           '#527 inverse: a paren list with NO arrow stays a list');

# What the fix newly makes reachable: the base as an LVALUE, a chained arrow
# off it, a class NAME in it, and void context.  All four died on the base tree.
both_agree('package C9; sub hi { "HI" }
            package main;
            my $r = [10,20]; my $h = {a=>"HA"}; my $deep = { x => [5,6] };
            (1,2,$r)->[0] = 99;
            (0,$h)->{a} = "NEW";
            (1,2,$r)->[1];
            print "[$$r[0] $h->{a} ", (1,$deep)->{x}[1], " ", (1,2,"C9")->hi, "]\n";',
           '#527 the multi-element base as an lvalue, chained, a class name, and in void context');

diag "";
diag "-------- task #611: the scalar context must reach through a NESTED paren";

# #527's residue.  `_gen_scalar_deref_base_form` forces SCALAR_CTX on the base
# of a postfix `->` at EMIT time, but `annotate_contexts` had already stamped
# the whole subtree -- and `child_context` gives a progn's children LIST_CTX
# unconditionally ("progn (comma operator) forces list context").  A base that
# is itself a TRANSPARENT paren layer collapses to its child's form, so the
# inner group still lowered as `(vector 0 $h)` and the arrow dereferenced the
# vector: `((0,$h))->{k}` DIED "Not a HASH reference" while the depth-1
# spelling `(0,$h)->{k}` was right.  The fix is the SCALAR_CTX counterpart of
# the LIST_CTX push-down in gen_progn_form / gen_tree_val_form, applied to the
# LAST child only -- the comma operator's value in scalar context.
#
# Rows 1-2 diverged on the base tree (`->[i]` was a silent wrong, the other
# three died); rows 3-4 are the inverses that were already right.

my $N = 'my $r = [10,20,30]; my $h = {k=>"HK"}; my $cr = sub { "CR(@_)" };' . "\n"
      . 'package O6; sub new { bless {}, shift } sub m1 { "M1" }'
      . "\npackage main; my \$o = O6->new;\n";

both_agree($N . 'print "[", ((0,$r))->[1], " ", ((0,$h))->{k}, " ",
                        ((0,$cr))->("x"), " ", ((0,$o))->m1, "]\n";',
           '#611 the repro: one transparent paren layer, all four members');

both_agree($N . 'print "[", (((0,$r)))->[1], " ", (((0,$h)))->{k}, "]\n";',
           '#611 ... and two layers deep');

both_agree('my @log; sub s6 { push @log, $_[0]; return $_[1] }
            my $h = {k=>"HK"};
            print "[", ((s6(1,0), s6(2,$h)))->{k}, " ", join(",",@log), "]\n";',
           '#611 ... every element still evaluated, in order');

both_agree('print "[", join("|", ((1,2,3))[1]), " ", join("|", (1,2,3)[1,2]), "]\n";',
           '#611 inverse: a nested LIST SLICE is still a list slice');

both_agree('my @n = ((1,2,3)); my $c = ((1,2,3));
            print "[", scalar(@n), " $c]\n";',
           '#611 inverse: a nested paren list with NO arrow keeps its own context');

diag "";
diag "-------- task #612: the DEREF family joins the paren-scalar-base family";

# The base of a DEREF is the same thing as the invocant of a postfix `->`: ONE
# scalar value.  It arrives in two spellings that mean the same op -- the
# postfix `EXPR->@*` / `->%*` / `->$*` / `->&*` / `->**` / `->$#*` / `->@[…]` /
# `->@{…}` and the prefix `@{ EXPR }` / `%{ EXPR }` / `${ EXPR }` / `$#{ EXPR }`
# -- because PExpr lowers the postfix form ONTO the prefix one.  None of those
# emitters asked _is_paren_scalar_base, so the group flattened INTO the result:
# `(1,2,$r)->@*` was `1,2,ARRAY(0x1)` and `@{ (1,2,$r) }` the same, `->$#*` was
# the group's last index, and the hash spellings DIED.
#
# Two of the ten spellings were NOT parsed at all: `->&*` and `->**` fell
# through to "unhandled postfix '->' term", i.e. a whole-statement DROP that
# now DIES at run time.  They lower onto the `&`/`*` prefix casts that already
# exist, so the arm is two characters wider.
#
# The SINGLE-element base was wrong too (`($r)->@*` was ARRAY(0x…)) -- do not
# read the two spellings that happened to answer right (`->%*` and the
# scalar-context `->@*`) as "half of it worked".

my $P = 'my $r = [10,20]; my $h = {a=>1,b=>2}; my $s = \"SV";' . "\n"
      . 'my $c = sub { "C(@_)" };' . "\n";

both_agree('use v5.24; no warnings;' . "\n" . $P .
           'print "[", join(",", (1,2,$r)->@*), " ",
                       join(",", sort keys +(1,$h)->%*), " ",
                       (1,$s)->$*, " ", (1,2,$r)->$#*, "]\n";',
           '#612 the repro: ->@* / ->%* / ->$* / ->$#* on a multi-element base');

both_agree('use v5.24; no warnings;' . "\n" . $P .
           'print "[", join(",", (1,$r)->@[0,1]), " ",
                       join(",", (1,$h)->@{qw(a b)}), " ",
                       join(",", (1,$r)->%[0,1]), " ",
                       join(",", (1,$h)->%{qw(a)}), "]\n";',
           '#612 ... the four postfix SLICE spellings');

both_agree('use v5.24; no warnings;' . "\n" . $P .
           'print "[", join(",", @{ (1,2,$r) }), " ",
                       join(",", sort keys %{ (1,$h) }), " ",
                       ${ (1,$s) }, " ", $#{ (1,2,$r) }, "]\n";',
           '#612 ... and the BRACED PREFIX twin of each, which is the same op');

both_agree('use v5.24; no warnings;' . "\n" . $P .
           'print "[", join(",", ($r)->@*), " ",
                       join(",", sort keys +($h)->%*), " ", ($s)->$*, "]\n";',
           '#612 ... the SINGLE-element base was wrong too');

# `->&*` calls with the CURRENT @_ (it is `&$c`, not `$c->()`), and `->**` is
# `*$g`.  Both were whole-statement drops.
both_agree('use v5.24; no warnings; my $c = sub { "C:@_" };
            { local @_ = ("z"); print "[", (1,2,$c)->&*, " ", $c->&*, "]\n"; }',
           '#612 ->&* parses at all, on a paren base and a plain one');

both_agree('use v5.24; no warnings; our @arr=(1,2); my $g = \*arr;
            print "[", join(",", @{ (1,$g)->** }), " ", scalar(@{ $g->** }), "]\n";',
           '#612 ->** parses at all, on a paren base and a plain one');

# ---- the inverses: every ordinary deref and slice must be untouched --------

both_agree('my @a=(1,2,3); my %h=(a=>1,b=>2);
            print "[", join(",", @a[0,2]), " ", join(",", @h{qw(a b)}), " ",
                  join(",", %h{"a"}), " ", join(",", %a[1]), "]\n";',
           '#612 inverse: the four PLAIN slice spellings');

both_agree('my @named=(4,5,6); my $r=\@named; my %nh=(a=>7); my $hr=\%nh;
            print "[", join(",", @$r[0,1]), " ", join(",", @{$r}[1,2]), " ",
                  join(",", @$hr{"a"}), " ", join(",", @{$hr}{"a"}), "]\n";',
           '#612 inverse: slices THROUGH a reference (#420 s426 family)');

both_agree('my $r=[1,2,3]; sub g7 { return [7,8,9] } my %hk=(k=>[1,2]); my $t=1;
            print "[", join(",", @{[ 4,5,6 ]}), " ", $#$r, " ", $#{$r}, " ",
                  join(",", @{ g7() }), " ", join(",", @{ $hk{k} }), " ",
                  join(",", @{ $t ? $r : [] }), "]\n";',
           '#612 inverse: anon-ref, $#, a call, an element and a ternary as the base');

# The base can be AUTOVIVIFIED through the paren, so the deref family keeps the
# lvalue context its emitter chose -- the one place it differs from the four
# `->` members, which read their invocant as a value.
both_agree('use v5.24; no warnings; my %h1; my %h2; my $rr=[0,0]; my $r2=[1,2,3];
            @{ ($h1{k}) } = (7,8);
            (1, $h2{k})->@* = (5,6);
            ($rr)->@* = (3,4);
            ${ (0,$r2) }[1] = 99;
            print "[", join(",", @{$h1{k}}), " ", ref($h1{k}), " ",
                  join(",", @{$h2{k}}), " ", join(",", @$rr), " ",
                  join(",", @$r2), "]\n";',
           '#612 the paren base as an LVALUE: it still autovivifies');

both_agree('use v5.24; no warnings; my $r=[10,20]; my @log;
            sub s7 { push @log, $_[0]; $_[1] }
            print "[", join(",", (s7(1,0), s7(2,$r))->@*), " ", join(",",@log), "]\n";',
           '#612 ... every element still evaluated, in order');

# s527b, PCL's PPI at the source (§7 §8 group S, §32 group R): an anonymous sub's
# attribute inside a list is no label, a declaration's attributes are Attribute
# tokens, and $) $, under the signatures feature are the magic variables (on main
# :prototype($) was dropped and '$, = undef' was a dropped statement).
both_agree(<<'PL', 's527b §7/§8/§32: attributes and $) $, under signatures');
use v5.36;
my $x : shared = 1; print "1 $x\n";
my @a = (sub :lvalue { 1 }); print "2 ", ref($a[0]), "\n";
sub f { my $ok = 1; if ($ok) { $ok = grep { $_ == 5 } split /\s+/, $) } return $ok }
say "3 ", f() ? "yes" : "no";
my $p = (sub :prototype($) { 42 }); print "4 ", $p->(), " ", prototype($p) // "u", "\n";
local $, = "-"; print "5", "a"; print "\n"; $, = undef;
sub g ($a, $, $c = 3) { "$a$c" } say "6 ", g(1, 2);
PL

# s527b, the companion's finding (t/op/attrs.t:84): a TYPED declaration's
# attribute.  Group S taught PCL's PPI the colon after `my $x`, and
# _strip_decl_decorations stopped reading the bare Word -- but `my A $x : plugh`
# still lexed as a Word until ded727c3, so `eval 'my A $x : plugh;'` died
# "unsupported declaration" (and the typed form with a following statement was
# a Parser2 TODO).  perl: both evals succeed.
both_agree(<<'PL', 's527b §8: a typed declaration takes an attribute (my A $x : plugh)');
sub A::MODIFY_SCALAR_ATTRIBUTES { return }
sub Dog::MODIFY_ARRAY_ATTRIBUTES { return }
no warnings 'reserved';
eval 'my A $x : plugh;'; print "1 [$@]\n";
eval 'my A $x : plugh; 1'; print "2 [$@]\n";
my Dog @d : shared = (1, 2); print "3 @d\n";
PL

# #6000 (s546a): a scope walk asked "is this block an anonymous sub's body?"
# by its PREVIOUS sibling alone -- a prototype, a `()` or an attribute between
# `sub` and the block hid it, so the walk descended into the body and hoisted
# its `my` into the enclosing loop's `let`: the body declared `$ctx` and its
# reads went to `$ctx__lex__1` (undef).  ONE predicate now
# (Pl::Parser::_block_is_anon_sub_body).  Base: p: / aka bkb (and blanks) / 10 20.
both_agree(<<'PL', '#6000 a prototyped / attributed anon sub in a loop in BEGIN reads its own my');
our (@S, %T, $P);
BEGIN { for my $op (qw/p/) { my $sub = sub ($;@) { my $ctx = 5; return "$op:" . $ctx; }; $P = $sub; } }
BEGIN { for my $op (qw/a b/) { my $k = "k$op"; push @S, sub () { my $z = 7; "$op$k$z" } } }
BEGIN { for my $op (qw/c/) { my $k = "k$op"; push @S, sub :lvalue { my $z = 8; my $r = "$op$k$z"; $r } } }
BEGIN { for my $i (1, 2) { my $h = $i * 10; $T{$i} = sub ($) { my $y = $_[0]; $h + $y } } }
print $P->("Foo"), " ", join(" ", map { $_->() } @S), " ", $T{1}->(1), " ", $T{2}->(2), "\n";
PL

# #6708 (s552h): a function the RUNTIME defines -- a built-in taken as
# \&CORE::NAME, utf8::, builtin:: -- called through a CODE REF with an array
# argument.  perl spreads the array into @_; PCL leaves that to the callee's
# prologue, which a Lisp lambda list does not have, so the function got the
# ARRAY (`\&CORE::lc->(@a)` lower-cased its length).  The call through the
# reference spreads the list for a Lisp-defined function (p-funcall-ref) and
# holds it to the built-in's count (perl: "Too many arguments for lc").
# INVERSE rows: a perl sub through a reference keeps its own @_ (count,
# aliasing); a REFERENCE stays one argument.  Base 4e64edf6: rows 1-12 wrong.
both_agree(<<'PL', '#6708 a runtime-defined function through a code ref spreads an array argument');
no warnings;
sub t { my ($l, $c) = @_; my $v = eval { $c->() }; my $e = $@; $e =~ s/ at \S+ line \d+\.\n\z//; print "$l=", (defined $v ? "[$v]" : "undef"), ($e ? " DIES[$e]" : ""), "\n" }
our $UC = \&CORE::uc; sub amp { &$UC }
t("lc array", sub { my $f = \&CORE::lc; my @a = ("AB"); $f->(@a) });
t("lc slice", sub { my $f = \&CORE::lc; my @a = ("AB", "CD"); $f->(@a[1]) });
t("uc deleg", sub { my $g = sub { $UC->(@_) }; $g->("ab") });
t("uc amp", sub { amp("cd") });
t("lc too many", sub { my $f = \&CORE::lc; my @a = ("A", "B"); $f->(@a) });
t("can CORE::lc", sub { my @a = ("QQ"); main->can('CORE::lc')->(@a) });
t("utf8::encode writes", sub { my $f = \&utf8::encode; my @a = ("\x{100}"); $f->(@a); length $a[0] });
t("utf8::upgrade", sub { my $f = \&utf8::upgrade; my @a = ("x"); $f->(@a) });
t("utf8::is_utf8", sub { my $f = \&utf8::is_utf8; my @a = ("\x{100}"); $f->(@a) ? 1 : 0 });
t("builtin::trim", sub { my $f = \&builtin::trim; my @a = ("  x  "); "[" . $f->(@a) . "]" });
t("builtin::reftype", sub { my $f = \&builtin::reftype; my @a = ({}); $f->(@a) });
t("builtin::ceil", sub { my $f = \&builtin::ceil; my @a = (1.2); $f->(@a) });
t("a ref is one arg", sub { my $f = \&builtin::reftype; my @a = (1); $f->(\@a) });
t("perl anon sub", sub { my $f = sub { scalar @_ }; my @a = (1, 2, 3); $f->(@a) });
t("perl named sub", sub { sub cnt { scalar @_ } my $f = \&cnt; my @a = (1, 2, 3); $f->(@a, 4) });
t("perl sub aliases", sub { my $f = sub { $_[0] = "w" }; my @a = (1); $f->(@a); $a[0] });
PL

# s557w: the closure over an attributed anonymous sub (#3943) equals perl and had no row.
both_agree(<<'PL', '#3943 an anonymous sub WITH ATTRIBUTES captures a fresh variable per round, and keeps it');
my @s; for my $i (1 .. 3) { my $x = $i; push @s, sub :prototype() { $x++ }; $x *= 10 } print join(",", map { $_->() } @s, @s), "\n";
my @l; my $i = 0; while ($i < 3) { my $x = $i++; push @l, sub :method { $x += $_[0] } } print join(",", map { $_->(1) } @l, @l), "\n";
my @p; for (1 .. 2) { my $n = 0; push @p, [sub :prototype() { ++$n }, sub { $n }] } $p[0][0]->() for 1 .. 3; print $p[0][1]->(), $p[1][1]->(), "\n";
my @v; for my $j (1 .. 2) { my $x = $j; push @v, sub :lvalue { $x } } print $v[0]->(), $v[1]->(), "\n";
PL
