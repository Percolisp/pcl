#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# A user sub named like a Test::More function (ok, is, explain, note, diag,
# pass, plan ...) is its CLASS's method and leaves the TAP layer's own
# function alone (#3405: the reader read `sub explain` in package E as the
# inherited pcl: TAP function and the install redefined it program-wide).
# Every row compares against perl (5.38-safe: core only).

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempfile);
use FindBin qw($RealBin);
use lib $RealBin;
use PCLCore;

my $project_root = "$RealBin/../..";
my $pl2cl        = "$project_root/pl2cl";
my $runtime      = "$project_root/cl/pcl-runtime.lisp";
my @sbcl_rt = PCLCore::sbcl_prefix($runtime);

plan skip_all => "pl2cl not found" unless -x $pl2cl;
plan skip_all => "sbcl not found"  unless `which sbcl 2>/dev/null`;

# Run a Perl file and return output
sub run_perl {
    my ($code) = @_;
    my ($fh, $file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    return `perl $file 2>&1`;
}

# Transpile and run CL, return output
sub run_cl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;

    my $cl_code = PCLCore::transpile(qq{$pl2cl $pl_file});

    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;

    my $output = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $output =~ s/^;.*\n//gm;
    $output =~ s/^caught .*\n//gm;
    $output =~ s/^compilation unit.*\n//gm;
    $output =~ s/^\s*Undefined.*\n//gm;
    $output =~ s/^-->.*\n//gm;
    $output =~ s/^==>.*\n//gm;
    $output =~ s/^PCL Runtime loaded\n//gm;
    $output =~ s/^WARNING:.*\n//gm;
    $output =~ s/^\s*\n//gm;
    return $output;
}

sub test_mc {
    my ($name, $code) = @_;
    my $perl_out = run_perl($code);
    my $cl_out   = run_cl($code);
    is($cl_out, $perl_out, $name) or diag("Perl: $perl_out\nCL:   $cl_out");
}

test_mc('#3405 subs named ok / is / explain / note / diag / pass / plan are methods of their class', <<'PERL');
package E; sub new { bless {}, shift }
sub explain { "ex" } sub note { "no" } sub diag { "di" } sub is { "is" }
sub ok { "ok" } sub pass { "pa" } sub plan { "pl" }
package main;
my $e = E->new;
print join(",", map { $e->$_ } qw(explain note diag is ok pass plan)), "\n";
print E::ok(), " ", E->can("explain") ? "can" : "cannot", "\n";
PERL

test_mc('#3405 a class with sub ok / is / explain beside `use Test::More`: both answer their own', <<'PERL');
use Test::More;
package C; sub new { bless {}, shift } sub ok { "C-ok" } sub is { "C-is" } sub explain { "C-ex" }
package main;
ok(1, "a"); is(2, 2, "b");
print "# ", C->new->ok, " ", C->new->is, " ", C->new->explain, "\n";
note explain [1];
done_testing;
PERL

test_mc('#3405 the Error::TypeTiny::Assertion shape: to_string calls $self->explain through an overload', <<'PERL');
package Err;
use overload '""' => sub { $_[0]->to_string }, fallback => 1;
sub new { my ($c, %a) = @_; bless {%a}, $c }
sub explain { my $s = shift; [ "value " . $s->{value} . " failed", "  check: Int" ] }
sub to_string { my $s = shift; join "\n", @{ $s->explain } }
package main;
my $e = Err->new(value => "x");
print "$e\n";
PERL

test_mc('#3405 a call written ABOVE the definition reads the package\'s own sub (the section-head reservation)', <<'PERL');
package E; sub a { explain(1) . note() } sub explain { "E-ex" } sub note { "E-no" }
package main;
sub r { diag("m") } sub diag { "main-diag:$_[0]" }
print E::a(), " ", r(), "\n";
PERL

test_mc('#3405 the same inside a package BLOCK: the forward call and the method both find the block\'s sub', <<'PERL');
{ package E; sub a { explain(1) } sub explain { "E" } }
print E::a(), " ", E->explain, "\n";
PERL

test_mc('#3405 a QUALIFIED definition written in another package (`sub E::explain` in main): forward call, call and method', <<'PERL');
sub r { E::explain() } sub E::explain { "E-ex" }
print r(), " ", E::explain(), " ", E->explain, "\n";
PERL

# #4081 (s530b): the IMPORT twin of #3405.  A sub named like a TAP function
# that is EXPORTED into (or glob-installed in) a package which only inherits
# that name from the runtime redefined the runtime's own function program-wide:
# Template::Test exports an `ok` that calls Test::Builder's ->ok, which is the
# TAP layer's ok -- now the imported sub, so it re-entered itself until the
# binding stack ran out (69 Template-Toolkit files, #3869).  The `deep` guard
# turns the old recursion into a short death.
test_mc('#4081 an Exporter-imported `ok` that calls Test::Builder->ok (the Template::Test shape)', <<'PERL');
BEGIN {
  package Foo;
  use Test::Builder;
  require Exporter;
  our @ISA = ('Exporter');
  our @EXPORT = ('ok');
  my $TB = Test::Builder->new;
  sub ok { my ($ok, $msg) = @_; our $d; die "deep\n" if ++$d > 5; $TB->ok($ok, $msg); return $ok }
  $INC{'Foo.pm'} = 1;
}
use Foo;
Test::Builder->new->plan(tests => 2);
ok(1, "one");
ok(1, "two");
PERL

test_mc('#4081 a glob-installed `ok` / `is` in main: the call reaches it and the TAP layer keeps its own', <<'PERL');
package Foo;
sub ok { our $d; die "deep\n" if ++$d > 5; print "Foo::ok(@_)\n"; Test::Builder->new->ok(@_) }
sub is { print "Foo::is(@_)\n"; Test::Builder->new->ok($_[0] eq $_[1], $_[2]) }
package main;
use Test::Builder;
BEGIN { *main::ok = \&Foo::ok; *main::is = \&Foo::is; }
Test::Builder->new->plan(tests => 3);
ok(1, "one");
is("a", "a", "two");
Test::Builder->new->ok(1, "three");
PERL

# #4363 (the #4081 residue): a LATER `use Test::More` re-wins names an earlier
# user-module import took -- perl's Exporter assigns the glob again (with a
# "Prototype mismatch" warning) -- also for a call compiled BEFORE the import.
# STDOUT only (perl's warning and PCL's detector line are stderr, and differ
# in text); expected text probed vs perl 5.40.3.
{
  local $ENV{PCL_DETECT} = 'off';
  my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
  print $fh <<'PERL';
BEGIN { $INC{"My/T7.pm"} = 1; package My::T7; use Exporter "import"; our @EXPORT = qw(ok is); sub ok { print "myok\n"; 1 } sub is { print "myis\n"; 1 } }
use My::T7;
sub f { ok(1, "compiled before the import"); is(2, 2, "is too") }
no warnings; use Test::More tests => 3;
f();
ok(1, "after");
PERL
  close $fh;
  my $cl_code = PCLCore::transpile(qq{$pl2cl $pl_file});
  my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
  print $cl_fh $cl_code; close $cl_fh;
  my $out = `sbcl @sbcl_rt --load $cl_file 2>/dev/null`;
  $out =~ s/^;.*\n//gm; $out =~ s/^PCL Runtime loaded\n//gm; $out =~ s/^\s*\n//gm;
  is($out, "1..3\nok 1 - compiled before the import\nok 2 - is too\nok 3 - after\n",
     '#4363 a later `use Test::More` re-wins ok / is from an earlier user import');
}

# #7441 (s555h): the TAP layer loaded LATE, into a package that already OWNS a
# symbol of a name it exports.  The late export died of SBCL's name conflict,
# inside the program's `eval "use ..."`; perl's load touches no other package,
# and only an import INTO the package replaces its sub.  INVERSE: 0e9ad3048
# prints `E export pcl::pl-subtest causes name-conflicts ...` in all three.
my $owns = 'BEGIN { $INC{"Owns.pm"} = 1; package Owns; use Exporter "import";'
         . ' our @EXPORT = qw(subtest eq_set next_test run_perl);'
         . ' sub subtest { "my subtest" } sub eq_set { "my eq_set" }'
         . ' sub next_test { "my nt" } sub run_perl { "my rp" } } use Owns;' . "\n";
test_mc('#7441 a late Test::Builder leaves the imported subs of a package alone', $owns . <<'PERL');
sub before { join "|", subtest(), eq_set(), next_test(), run_perl() }
print eval "use Test::Builder; 1" ? "loaded\n" : "E $@";
print before(), "\n", subtest(), "\n", main->can("subtest")->(), "\n";
PERL
test_mc('#7441 a late `use Test::More` re-wins the names IT exports, for calls compiled before it too', $owns . <<'PERL');
my $old = \&subtest; my $c = sub { subtest("st", sub { Test::More::ok(1, "in") }) };
print eval "use Test::More; 1" ? "loaded\n" : "E $@";
$c->(); print $old->(), "|", next_test(), "|", run_perl(), "\n";
Test::More::ok(eq_set([1, 2], [2, 1]), "eq_set is Test::More's"); Test::More::done_testing();
PERL
test_mc('#7441 a glob-assigned sub and a call the program never defined, before a late load', <<'PERL');
{ no strict 'refs'; *{"main::subtest"} = sub { "glob" }; }
my $r = eval { eq_set(); 1 }; print $r ? "ran\n" : "no eq_set\n";
print eval "require Test::More; 1" ? "loaded\n" : "E $@";
print subtest(), " ", defined &eq_set ? "def" : "undef", "\n";
PERL
{
  open my $fh, '<', "$project_root/cl/pcl-test.lisp" or die $!;
  my @bare = grep { /^\s*\((?:export|import)\b/ } <$fh>;
  is(scalar(@bare), 0, '#7441 #7671 the TAP kernel exports no name');
}

# #7011: a TAP function is a symbol every user package inherits; `defined &`,
# `exists &` and *glob{CODE} answer for the packages that were GIVEN the name
# (an import, a re-export by glob) and no other.  INVERSE: 0e9ad3048 prints 1s.
test_mc('#7011 a package that did not import a Test::More function does not have it', <<'PERL');
use Test::More; no strict 'refs';
sub q3 { my $n = shift; join "", map { $_ ? 1 : 0 } defined &{$n}, exists &{$n}, defined *{$n}{CODE} }
package R; print join(",", map { main::q3("R::$_") } qw(note ok is subtest eq_hash)), "\n";
print defined &ok ? 1 : 0, exists &R::plan ? 1 : 0, R->can("note") ? 1 : 0, "\n";
package S; use Test::More; print join(",", map { main::q3("S::$_") } qw(note ok)), defined &ok ? 1 : 0, "\n";
package K; *{"K::ok"} = \&Test::More::ok; print join(",", map { main::q3("K::$_") } qw(note ok)), "\n";
package main; print join(",", map { q3("main::$_") } qw(note ok is subtest eq_hash next_test)), defined &is ? 1 : 0, "\n";
{ package M; for my $n (qw(note plan)) { die "cannot overwrite $n\n" if defined &{"M::$n"}; *{"M::$n"} = sub { "acc-$n" } } }
print M->note, " ", M->plan, "\n"; note("still Test::More's"); ok(1); done_testing;
PERL

# #6696: perl's Test::More loads Test::Builder and Test::Builder::Module, and a
# test module picks its back end by those %INC keys.  The Module file is PCL's
# own lib/ copy: a require after the key is shown must still load it.
# INVERSE: 0e9ad3048 prints `1 0 0`.
test_mc('#6696 use Test::More shows Test/Builder.pm and Test/Builder/Module.pm in %INC, and a require of either works', <<'PERL');
use Test::More tests => 2;
print join(" ", map { exists $INC{$_} ? 1 : 0 } qw(Test/More.pm Test/Builder.pm Test/Builder/Module.pm Test/Simple.pm)), "\n";
require Test::Builder; Test::Builder->new->ok(1, "builder");
print defined $Test::Builder::VERSION ? 1 : 0, "\n";
require Test::Builder::Module;
print Test::Builder::Module->can("import_extra") ? 1 : 0, Test::Builder::Module->isa("Exporter") ? 1 : 0,
  exists $INC{"Test/Builder/Module.pm"} ? 1 : 0, "\n";
ok(1, "last");
PERL

# #7445: Test::Builder prints the word `undef' for an undefined argument, and
# nothing for an empty list.  INVERSE: 0e9ad3048 prints `# ` / `# a` / ...
test_mc('#7445 note / diag write undef for an undefined argument', <<'PERL');
use Test::More tests => 1; my (@none, $u); my $t = Test::Builder->new;
note(undef); note("a", undef); diag("a", undef, "b"); note(@none); note(""); note(explain($u));
$t->note($u, 0); $t->diag(undef); note("x\n", undef); print note("r"), "\n"; ok(1);
PERL

# ── #7671 shape B: Test::More, Test::Simple and Test::Builder are MODULES ────
# Every row below compares with perl; INVERSE (ad1f49361): each prints something else.
test_mc('#7560 `use Test::More import => [...]` imports the list and no more, beside an own ok', <<'PERL');
BEGIN { package Mine; $INC{"Mine.pm"} = 1; use Exporter "import"; our @EXPORT = ("ok"); sub ok { print "mine\n" } }
use Mine; use Test::More import => ["is"];
print defined &note ? 1 : 0, "\n"; main->can("ok")->(1); is(1, 1); Test::More::done_testing();
PERL

test_mc('#7561 local *diag = sub {...} replaces the function for the block, and only there', <<'PERL');
use Test::More; Test::More->builder->failure_output(\*STDOUT);
{ no warnings; local *diag = sub { print "loc @_\n" }; print defined &diag ? 1 : 0, "\n"; diag("x"); }
diag("real"); ok 1; done_testing;
PERL

test_mc('#6843 `&Test::More::ok;` with the live @_, a glob alias, a reference: the verdict is the function\'s', <<'PERL');
#line 1 "clash.pl"
use Test::More; my $e = ""; Test::More->builder->failure_output(\$e); no warnings;
sub h { &Test::More::ok } my $r = h(0, "must fail"); print defined $r ? "[$r]" : "undef", "\n";
*myok = \&Test::More::ok; $r = myok(0, "again"); print defined $r ? "[$r]" : "undef", "\n";
my $c = Test::More->can("is"); print $c->(1, 2, "by ref") ? "yes" : "no", "\n";
print prototype("Test::More::is") // "none", " ", prototype(\&Test::More::ok) // "none", "\n";
END { $? = 0 } done_testing; print grep { /\S/ } $e =~ /(.*\n)/g;
PERL

test_mc('#7602 use_ok hands the import arguments over as they are written', <<'PERL');
BEGIN { package Q; $INC{'Q.pm'} = 1; sub import { my ($c, @a) = @_; print scalar(@a), " ", ref $a[0], "\n" } }
use Test::More; use_ok('Q', [ H => 'a', 'b' ]); use_ok('Q'); use_ok('Q', 1, 2); done_testing;
PERL

test_mc('#7671 redefining Test::More::diag, and a wrapper of Test::Builder::ok, reach every caller', <<'PERL');
use Test::More; no warnings "redefine";
{ my $old = \&Test::Builder::ok; my $n = 0;
  *Test::Builder::ok = sub { $n++; local $Test::Builder::Level = $Test::Builder::Level + 1; $old->(@_) };
  ok(1, "one"); is(1, 1, "two"); pass("three"); print "seen $n\n"; }
*Test::More::note = sub { print "my note @_\n" }; Test::More::note("x"); note("y"); done_testing;
PERL

test_mc('#7671 Test::Builder->create is a second builder; todo_start, level, reset and is_passing are methods', <<'PERL');
use Test::More; my $m = Test::More->builder; my $b = Test::Builder->create;
my ($out, $err, $todo) = ("") x 3; $b->output(\$out); $b->failure_output(\$err); $b->todo_output(\$todo); $b->no_ending(1);
$b->plan(tests => 3); $b->ok(1, "inner"); $b->todo_start("later"); $b->ok(0, "t"); $b->todo_end;
print $b->current_test, " ", $m->current_test, " ", $b->is_passing ? 1 : 0, " ", $b->level, "\n";
$out .= "err $err"; $out .= "\ntodo $todo"; $out =~ s/ at \S+ line \d+\.?//g; print map { "> $_\n" } grep { !/^#\s*$/ } split /\n/, $out;
$b->reset; print $b->current_test, "\n"; print $m == Test::Builder->new ? "one\n" : "two\n";
ok(1, "outer"); done_testing;
PERL

test_mc('#7671 `use Test::More qw(no_plan)`: the prototypes are known to the parse', <<'PERL');
use Test::More qw(no_plan); my @a = (1, 2);
is @a, 2, "count"; is_deeply \@a, [1, 2], "deep"; ok !0, "not";
PERL


# The FIRST run builds the layer's fasls, and a build discards its own STDOUT:
# the program's STDOUT must be autoflushed by then too, or its lines come after
# the rows.  (s555ae; a fresh cache directory is the first run.)
{
    my $cache = File::Temp::tempdir(CLEANUP => 1);
    local $ENV{PCL_CACHE_DIR} = $cache;
    test_mc('#7671 the first run of all: a program line and the rows keep their order', <<'PERL');
use Test::More; ok(1, "a"); print "# mid\n"; note "n"; ok(1, "b"); done_testing;
PERL
}

done_testing;
