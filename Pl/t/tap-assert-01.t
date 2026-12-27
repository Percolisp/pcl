#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# tap-assert-01.t — task #202: the TAP layer's own assertions must be able to
# FAIL.  Every row here is an INVERSE probe: it drives an assertion into the
# state where it must say `not ok`, or into a state it used to answer with a
# manufactured verdict.
#
# What each guard was before the fix (cl/pcl-test.lisp):
#
#   * unlike() swallowed a scanner error into a PASS — `unlike($s, "(")` was
#     an assertion that could not fail, for any typo'd pattern.
#   * cmp_ok() knew twelve operators and reported everything else as a
#     FAILURE after printing a comment: `cmp_ok(1,'<=>',2)` and
#     `cmp_ok($s,'=~',qr/x/)` — ordinary perl — were published as failures.
#   * eq_hash() unwrapped its argument TWICE and type-errored on every real
#     call, killing the file.  It had never worked.
#   * use_ok()'s description carried the import list; Test::More prints
#     "use Foo;" for every form, and descriptions are join keys here.
#   * isa_ok() printed "The object isa X" for an object, a plain reference, a
#     class name and undef alike — one key for four different assertions.
#   * can_ok('Foo') printed "->can(...)" with an empty "method(s) not found:".
#   * skip_without_dynamic_extension() skipped unconditionally — a claim
#     about the environment it never checked.
#   * plan() fell through unrecognized forms silently, leaving the whole file
#     unjudgeable.
#   * the IMPORT-ARG spelling of the plan (`use Test::More tests => N`) was
#     dropped entirely, so such a file published TAP with no plan line at all
#     (task #275).  Every expected block below now opens with its `1..N`.
#
# Plus the runtime bug the audit's own probes found: scalar() DEREFERENCED a
# reference (`ref(scalar($aref))` was "", `scalar($aref)` was the element
# count), so an assertion on a literal ref was judging the wrong value.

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

plan tests => 58;

sub run_cl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    my $cl_code = `$pl2cl $pl_file 2>/dev/null`;
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;
    # The runners' ONE stream (#6140, s548c): these rows assert the layer's
    # verdicts and diagnostic TEXT as the board / sweep read them, every line on
    # the TAP stream.  The default -- perl's two streams, a failing row's
    # `Failed test' header -- is guarded against perl in tap-exit-01.t (st-*).
    my $output = `env PCL_TAP_DIAG=stdout sbcl @sbcl_rt --load $cl_file 2>&1`;
    $output =~ s/^;.*\n//gm;
    $output =~ s/^PCL Runtime loaded\n//gm;
    $output =~ s/^\s*\n//gm;
    return $output;
}

# ------------------------------------------------- 1. unusable regex ≠ verdict

my $bad_re = run_cl(q{use Test::More tests => 3;
my $bad = "/(unclosed/";   # Test::More reads a "/RE/" string as RE (#3436)
unlike("abc", $bad, 'unlike unusable');
like("abc", $bad, 'like unusable');
unlike("abc", "/b/", 'unlike a USABLE pattern that matches');
});
like($bad_re, qr/^not ok 1 - unlike unusable/m,
   'unlike() with an uncompilable pattern is NOT a pass (it used to be)');
like($bad_re, qr/^not ok 2 - like unusable/m,
   'like() with an uncompilable pattern fails');
like($bad_re, qr/Unusable regex:/,
   'the unusable-pattern row names the scanner error');
# INVERSE: a usable pattern still produces a real verdict in both directions.
like($bad_re, qr/^not ok 3 - unlike a USABLE pattern that matches/m,
   'unlike() still fails on a pattern that matches');

# ------------------- 1b. Test::More's like reads a "/RE/flags" STRING (#3436)
# Test::Builder::maybe_regex: "/RE/flags" and "m<d>RE<d>flags" (the SAME
# delimiter twice) are that regex; any other string is not a pattern and the
# row fails "doesn't look much like a regex to me" (perl 5.40.3, probed).
# IO-Compress's own tests spell `like $@, "/^$TopType: expected .../"`.
my $tm_str = run_cl(q{use Test::More tests => 6;
like("Header Error: CRC mismatch.", "/Header Error: CRC mismatch/", "slash string");
like("abc", "/A/i", "slash flag");
like("abc", "m!^A!i", "m-bang flag");
unlike("abc", "/z/", "unlike slash");
like("abc", "abc", "plain string");
like("abc", "m{^a}", "m-braces");
});
is(join("", map { /^(ok|not ok) \d/ ? ($1 eq 'ok' ? 1 : 0) : () } split /\n/, $tm_str),
   "111100", 'Test::More like/unlike: "/RE/" strings are regexes, a plain string is not (#3436)');
like($tm_str, qr/^#\s+'abc' doesn't look much like a regex to me\.$/m,
     '...and the non-regex row says why, as Test::Builder does');
# INVERSE: perl-tests/t/test.pl's like() INTERPOLATES a string pattern (its
# `$got =~ /$expected/`), so the slashes are literal there -- a caller that
# did not `use Test::More` keeps that reading (the sweep's rows depend on it).
{
  my ($fh, $pl) = tempfile(SUFFIX => '.pl', UNLINK => 1);
  print $fh qq{BEGIN { require "$project_root/perl-tests/t/test.pl"; }\n}
          . q{plan(tests => 2);
like("x/foo/y", "/foo/", "slashes literal");
unlike("foo", "/foo/", "no slashes, no match");
};
  close $fh;
  my $cl = `$pl2cl $pl 2>/dev/null`;
  my ($cfh, $clf) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
  print $cfh $cl; close $cfh;
  my $out = `sbcl @sbcl_rt --load $project_root/cl/pcl-test.lisp --load $clf 2>&1`;
  is(join("", $out =~ /^(ok \d|not ok \d)/mg), "ok 1ok 2",
     "test.pl's like keeps interpolating a '/RE/' string (#3436 leaves it alone)");
}

# ------------------------------------------------------- 2. cmp_ok's operators

is(run_cl(q{use Test::More tests => 6;
cmp_ok(1, '<=>', 2, 'spaceship unequal is true');
cmp_ok(1, '<=>', 1, 'spaceship equal is false');
cmp_ok("a", 'cmp', "b", 'cmp unequal is true');
cmp_ok("a", 'cmp', "a", 'cmp equal is false');
cmp_ok("abc", '=~', qr/b/, 'bind matches');
cmp_ok("abc", '!~', qr/b/, 'negated bind matches');
}), <<'TAP', 'cmp_ok answers <=>, cmp, =~ and !~ instead of failing them');
1..6
ok 1 - spaceship unequal is true
not ok 2 - spaceship equal is false
#      got: '1'
# expected: <=> '1'
ok 3 - cmp unequal is true
not ok 4 - cmp equal is false
#      got: 'a'
# expected: cmp 'a'
ok 5 - bind matches
not ok 6 - negated bind matches
#      got: 'abc'
# expected: !~ '(?^:b)'
# Looks like you failed 3 tests of 6.
TAP

# cmp_ok runs the OPERATOR (#7562, s555ae): any operator perl parses, `&&'
# included.  One perl does not parse is a visible failure NAMING it, never a
# plausible verdict, and the rest of the file still runs (perl's own shape:
# `An error occurred while using ...').  These rows asked `&&' until s555ae,
# which PCL could not evaluate and perl can.
my $unknown_op = run_cl(q{use Test::More tests => 2;
cmp_ok(1, 'foo bar', 1, 'unhandled operator');
ok(1, 'the file keeps running');
});
like($unknown_op, qr/^not ok 1 - unhandled operator/m,
   'an unhandled cmp_ok operator is not a pass');
like($unknown_op, qr/expected: foo bar '1'\n.*foo bar/s,
   'the unhandled operator is named in the diagnostic');
like($unknown_op, qr/^ok 2 - the file keeps running/m,
   'an unhandled operator does not abort the file');

# --------------------------------------------------------------- 3. eq_hash

is(run_cl(q{use Test::More tests => 3;
ok(eq_hash({a=>1,b=>2}, {a=>1,b=>2}), 'eq_hash equal');
ok(!eq_hash({a=>1}, {a=>2}), 'eq_hash different value');
ok(!eq_hash({a=>1}, {a=>1,b=>2}), 'eq_hash different size');
}), "1..3\nok 1 - eq_hash equal\nok 2 - eq_hash different value\nok 3 - eq_hash different size\n",
   'eq_hash runs at all (it type-errored on every hashref) and both verdicts are reachable');

# --------------------------------------------------- 3b. eq_set (task #3432)
# Test::More's eq_set: same elements in any order, DUPLICATES COUNT, the
# references kept in their own order and compared deeply (probed vs perl
# 5.40.3).  It was absent: "Undefined subroutine &main::eq_set".
is(run_cl(q{use Test::More tests => 5;
ok(eq_set([1,2,3],[3,1,2]), 'eq_set order-free');
ok(!eq_set([1,1,2],[1,2,2]), 'eq_set duplicates count');
ok(!eq_set([[1],[2]],[[2],[1]]), 'eq_set refs keep their order');
ok(eq_set([[1],[2]],[[1],[2]]), 'eq_set refs compare deeply');
ok(!eq_set([1],[1,1]), 'eq_set length');
}), "1..5\nok 1 - eq_set order-free\nok 2 - eq_set duplicates count\nok 3 - eq_set refs keep their order\nok 4 - eq_set refs compare deeply\nok 5 - eq_set length\n",
   'eq_set exists and both of its verdicts are reachable');

# ------------------------------- 3c. is_deeply unoverloads "" (task #3553)
# Test::More's _unoverload_str: an object with a '""' overload (inherited
# too; a 0+-only one is not) compares as its STRING, at the top and at every
# level (Path::Tiny objects vs path strings).  Verdicts probed vs perl 5.40.3.
is(join('', grep { /^(?:not )?ok / } split /^/, run_cl(q{
package P; use overload '""' => sub { "x" }, fallback => 1;
package N; use overload '0+' => sub { 7 }, fallback => 1;
package C; our @ISA = ('P');
package main; use Test::More tests => 9;
is_deeply([bless [], 'P'], ['x'], 'nested');
is_deeply(['x'], [bless {}, 'P'], 'nested, expected side');
is_deeply([bless [], 'C'], ['x'], 'inherited');
is_deeply({ k => [bless [], 'P'] }, { k => ['x'] }, 'two levels');
is_deeply(bless([], 'P'), 'x', 'top level');
is_deeply([bless [], 'N'], ['7'], 'numify only');
is_deeply([bless [], 'P'], ['y'], 'mismatch');
is_deeply(bless([1], 'P'), [1], 'top-level object vs array');
is_deeply([1], 'ARRAY', 'ref vs string');
})), "ok 1 - nested\nok 2 - nested, expected side\nok 3 - inherited\nok 4 - two levels\nok 5 - top level\n"
   . "not ok 6 - numify only\nnot ok 7 - mismatch\nnot ok 8 - top-level object vs array\nnot ok 9 - ref vs string\n",
   'is_deeply compares a "" -overloaded object as its string, at every level (#3553)');

# ------------------------------- 3d. is_deeply ignores blessing (#6157, s548c)
# Test::More's _deep_check compares referents by reftype, never by class; a
# failure's diagnostic is _format_stack's path to the first difference.  The
# TAP rows and the `#     ...' lines are perl 5.40.3's (its diagnostics on
# STDERR, PCL's on STDOUT: #6140).  INVERSE: the base failed rows 1-4 (the
# class compared), printed `got: 'X=HASH(0x..)'` lines and exited 5.
is(run_cl(q{use Test::More tests => 6;
is_deeply(bless({a => 1}, 'X'), {a => 1}, 'blessed hash vs plain hash');
is_deeply([bless([1, 2], 'Y')], [[1, 2]], 'blessed array inside');
is_deeply({p => bless({type => 'plan'}, 'Z')}, {p => {type => 'plan'}}, 'nested blessed');
is_deeply(bless({a => 1}, 'X'), bless({a => 1}, 'Y'), 'two classes');
is_deeply(bless({p => [1, 2]}, 'X'), {p => [1]}, 'the path');
is_deeply(\\\\1, \\\\2, 'ref to ref');
}), <<'TAP', 'is_deeply ignores blessing and names the path to the first difference (#6157)');
1..6
ok 1 - blessed hash vs plain hash
ok 2 - blessed array inside
ok 3 - nested blessed
ok 4 - two classes
not ok 5 - the path
#     Structures begin differing at:
#          $got->{p}[1] = '2'
#     $expected->{p}[1] = Does not exist
not ok 6 - ref to ref
#     Structures begin differing at:
#     ${${     $got}} = '1'
#     ${${$expected}} = '2'
# Looks like you failed 2 tests of 6.
TAP

# ------------------------- 3e. a harness function through a CODE REF (#6708)
# `Test::More->can('ok')->(@args)` (Test::Mojo asserts only this way) and
# `my $f = \&Test::More::is; $f->(@args)`: perl spreads the array into @_;
# the harness's functions are Lisp defuns with fixed lambda lists, and a call
# through a reference handed them the ARRAY -- `ok' tested it (always true)
# and lost its name, so a FAILING test printed `ok 1'; `is' / `like' died
# "invalid number of arguments".  The call through the reference spreads the
# list for a Lisp-defined function (p-funcall-ref, s552h).  Rows 4-6: an
# array REF arrives as ONE argument (Test::Mojo's json_is shape).  Verdicts
# probed vs perl 5.40.3; INVERSE: on 4e64edf6 row 1 is `ok 1' and the run
# dies at row 2.
is(join('', grep { /^(?:not )?ok |^1\.\./ } split /^/, run_cl(q{use Test::More tests => 11;
my @f = (0, 'ok through can, an array: must fail'); Test::More->can('ok')->(@f);
my $is = \&Test::More::is; my @p = (1, 1, 'is through \&, an array'); $is->(@p);
my @l = ('abc', qr/z/, 'like through can: must fail'); Test::More->can('like')->(@l);
my @aa = (1, 2); my @bb = (1, 3);
Test::More->can('is_deeply')->(\@aa, \@bb, 'is_deeply two array REFS: must fail');
Test::More->can('is_deeply')->([1, 2], [1, 2], 'is_deeply two anon array refs');
my @y = ([1, 2], [1, 2], 'is_deeply an array holding two refs'); Test::More->can('is_deeply')->(@y);
my @c = (3, '<', 5, 'cmp_ok through can'); Test::More->can('cmp_ok')->(@c);
sub amp { &$is } amp(7, 7, 'the &$f; form passes the caller @_');
sub deleg { $is->(@_) } deleg(8, 8, 'delegating $f->(@_)');
my @s = (1, 1, 'a slice', 'x'); $is->(@s[0 .. 2]);
my %h = (got => 1); $is->(%h, 'a hash spreads: must fail');
})), <<'TAP', 'a harness function called through a code ref spreads an array argument; a ref stays one argument (#6708)');
1..11
not ok 1 - ok through can, an array: must fail
ok 2 - is through \&, an array
not ok 3 - like through can: must fail
not ok 4 - is_deeply two array REFS: must fail
ok 5 - is_deeply two anon array refs
ok 6 - is_deeply an array holding two refs
ok 7 - cmp_ok through can
ok 8 - the &$f; form passes the caller @_
ok 9 - delegating $f->(@_)
ok 10 - a slice
not ok 11 - a hash spreads: must fail
TAP

# ---------------------------------------------------- 4. Test::More's wording

is(run_cl(q{use Test::More tests => 1;
use_ok('File::Basename', 'basename');
}), "1..1\nok 1 - use File::Basename;\n",
   'use_ok description is "use Foo;" — never the import list (descriptions are keys)');

is(run_cl(q{use Test::More tests => 4;
isa_ok(bless({}, 'Foo'), 'Bar');
isa_ok([1,2], 'Bar');
isa_ok('Plain', 'Bar');
isa_ok(undef, 'Bar');
}), <<'TAP', 'isa_ok names WHAT the thing is — four kinds, four distinct rows');
1..4
not ok 1 - An object of class 'Foo' isa 'Bar'
#     The object of class 'Foo' isn't a 'Bar'
not ok 2 - A reference of type 'ARRAY' isa 'Bar'
#     The reference of type 'ARRAY' isn't a 'Bar'
not ok 3 - The class (or class-like) 'Plain' isa 'Bar'
#     The class (or class-like) 'Plain' isn't a 'Bar'
not ok 4 - undef isa 'Bar'
#     undef isn't defined
# Looks like you failed 4 tests of 4.
TAP

# #6141 (s548c): a given NAME is quoted into Test::More's `'NAME' isa 'CLASS'`
# -- '' included -- and the failure says `'NAME' isn't a 'CLASS'` / `'NAME'
# isn't defined` (the name alone was printed before).  #206: an UNBLESSED
# reference answers by UNIVERSAL::isa's reftype rule, as Test::More asks it
# (rows 4 and 5 failed); a qr// is an OBJECT of class Regexp (Scalar::Util::
# blessed, row 6 read "A reference of type").  The TAP rows are perl 5.40.3's;
# the two diagnostics are perl's text (perl writes them to STDERR).
is(run_cl(q{use Test::More tests => 6;
isa_ok(bless({}, 'Foo'), 'Foo', 'the thing');
isa_ok(bless({}, 'Foo'), 'Bar', 'the thing');
isa_ok(undef, 'Foo', 'nothing');
isa_ok([], 'ARRAY', '');
isa_ok(sub { 1 }, 'CODE');
isa_ok(qr/x/, 'Regexp');
}), <<'TAP', "isa_ok quotes a NAME (#6141), honours the reftype rule (#206), a qr// is an object");
1..6
ok 1 - 'the thing' isa 'Foo'
not ok 2 - 'the thing' isa 'Bar'
#     'the thing' isn't a 'Bar'
not ok 3 - 'nothing' isa 'Foo'
#     'nothing' isn't defined
ok 4 - '' isa 'ARRAY'
ok 5 - A reference of type 'CODE' isa 'CODE'
ok 6 - An object of class 'Regexp' isa 'Regexp'
# Looks like you failed 2 tests of 6.
TAP

# #6142 (s548c): new_ok is Test::More's -- `$class->new(@$args)', isa_ok's
# row on what it returns (a NAME quoted), `CLASS->new() died' + `Error was:'
# when new dies; it returns the object.  TAP rows and `#     ' lines are perl
# 5.40.3's (its diagnostics on STDERR: #6140).  INVERSE: the base died
# `Undefined subroutine &main::new_ok'.
is(run_cl(q{use Test::More tests => 4;
package Foo; sub new { my ($c, @a) = @_; bless {n => scalar @a}, $c }
package Dies; sub new { die "boom\n" }
package Other; sub new { bless {}, 'Bar' }
package main;
my $o = new_ok('Foo', [1, 2], 'named');
new_ok('Dies');
new_ok 'Other';
is($o->{n}, 2, 'returns the object');
}), <<'TAP', "new_ok: Test::More's rows, diagnostics and return value (#6142)");
1..4
ok 1 - 'named' isa 'Foo'
not ok 2 - Dies->new() died
#     Error was:  boom
not ok 3 - An object of class 'Bar' isa 'Other'
#     The object of class 'Bar' isn't a 'Other'
ok 4 - returns the object
# Looks like you failed 2 tests of 4.
TAP

# #6143 (s548c): a row's NAME is written as Test::Builder's TAP formatter
# writes it -- `#' as `\#' (and `\' doubled when the name holds `#' or ends in
# `\' outside the passing fast path), each further line of a name holding a
# newline as its own `# ' line; a skip reason's and a subtest's note's newline
# continued with `# '.  The whole STDOUT is perl 5.40.3's, byte for byte.
# INVERSE: the base printed `a # b', a bare `line2', an empty line after `x',
# `back\' and bare `lines' / `t' lines.
is(run_cl(q{use Test::More tests => 7;
ok(1, "a # b");
ok(1, "line1\nline2");
ok(1, "x\n");
pass("end\\\\");
TODO: { local $TODO = "t"; ok(1, "back\\\\"); }
SKIP: { skip "two\nlines", 1; }
subtest "s\nt" => sub { plan tests => 1; ok(1, "in # x") };
}), join('', map { "$_\n" } '1..7', 'ok 1 - a \# b', 'ok 2 - line1', '# line2',
          'ok 3 - x', '# ',    # one space: the empty piece after "x\n"
          'ok 4 - end\\', 'ok 5 - back\\\\ # TODO t', 'ok 6 # skip two', '# lines',
          '# Subtest: s', '# t', '    1..1', '    ok 1 - in \# x', 'ok 7 - s', '# t'),
   "a test NAME holding # or a newline is written as Test::Builder writes it (#6143)");

is(run_cl(q{use Test::More tests => 3;
my $o = bless {}, 'Foo';
can_ok($o, 'nope');
can_ok($o, 'nope1', 'nope2');
can_ok('Foo');
}), <<'TAP', 'can_ok names the class and the single method, and rejects a no-method call');
1..3
not ok 1 - Foo->can('nope')
#     Foo->can('nope') failed
not ok 2 - Foo->can(...)
#     Foo->can('nope1') failed
#     Foo->can('nope2') failed
not ok 3 - Foo->can(...)
#     can_ok() called with no methods
# Looks like you failed 3 tests of 3.
TAP

# #3245: a Test::More function is a perl SUB, so an ARRAY argument flattens --
# `can_ok($class, @methods, @accessors)` (HTTP-Tiny t/001_api.t) read
# `main->can('ARRAY(0x1)') failed`, and diag/note joined their flattened list
# (perl's `join '', @_`) only after it printed `# ARRAY(0x..)`.  The expected
# text is perl's (probed 5.40.3) less its `Failed test` / `at` lines, which
# this layer does not print (the rows above show the same).
is(run_cl(q{use Test::More tests => 2;
sub new {} sub get {} sub agent {} sub timeout {}
my @m = qw(new get); my @a = qw(agent timeout);
can_ok("main", @m, @a);
can_ok("main", @m, "nope");
my @d = ("d1", "d2\nd3");
note(@d);
}), <<'TAP', 'can_ok flattens its method list; note/diag join theirs (#3245)');
1..2
ok 1 - main->can(...)
not ok 2 - main->can(...)
#     main->can('nope') failed
# d1d2
# d3
# Looks like you failed 1 test of 2.
TAP

# #3245, second half: Test::More's functions are subs IN the Test::More stash
# (perl: `Test::More->can('ok')`, `defined &Test::More::is`), can_ok's class
# slot is `$` (an array there is its COUNT: `2->can(...)`), and use_ok's
# import list flattens.  Expected = perl 5.40.3 less the `Failed test` lines.
is(run_cl(q{use Test::More tests => 4;
my @imp; BEGIN { @imp = qw(max min) }
BEGIN { use_ok('List::Util', @imp) }
print "# ", max(1,5,3), min(4,2), "\n";
can_ok('Test::More', 'ok', 'is');
my @args = ('main', 'new');
can_ok(@args);
ok(defined &Test::More::is && !Test::More->can('nope'), 'stash');
}), <<'TAP', 'Test::More functions are in its stash; can_ok($@); use_ok flattens (#3245)');
1..4
ok 1 - use List::Util;
# 52
ok 2 - Test::More->can(...)
not ok 3 - 2->can(...)
#     can_ok() called with no methods
ok 4 - stash
# Looks like you failed 1 test of 4.
TAP

# ------------------------------------------- 5. skip_without_dynamic_extension

# It is t/test.pl's function: Test::More has none, and perl dies on a call.
my $test_pl = qq{BEGIN { require "$project_root/perl-tests/t/test.pl"; }\n};
my $skip_ext = run_cl($test_pl . q{plan(tests => 2);
SKIP: { skip_without_dynamic_extension("No::Such::Extension", 1);
        fail("must not run"); }
SKIP: { skip_without_dynamic_extension("File::Basename", 1);
        ok(1, "an AVAILABLE module is not skipped"); }
});
like($skip_ext, qr/^ok 1 # skip No::Such::Extension was not built/m,
   'skip_without_dynamic_extension still skips what really is missing');
like($skip_ext, qr/^ok 2 - an AVAILABLE module is not skipped/m,
   'skip_without_dynamic_extension no longer skips a module PCL can load');

# --------------------------------------------------------- 6. plan says so

like(run_cl(q{use Test::More;
plan('bogus');
ok(1, 'never judged');
}), qr/plan\(\) doesn't understand bogus/,   # perl 5.40.3's text (s553i)
   'an unrecognized plan form names itself instead of leaving the file unjudgeable');

# ------------------- 6b. the plan can also be spelled as an import list (#275)
#
# Test::More's import IS its plan setter, so `use Test::More tests => N`,
# `use Test::More 'no_plan'` and `use Test::More skip_all => "why"` must mean
# exactly the matching plan() call.  PCL used to DROP the whole import list for
# a PCL-provided module, so a file spelling its plan this way published TAP
# with no plan line and no done_testing — one no harness can judge.  The
# `tests => N` spelling is guarded by the `1..N` first line of every expected
# block above; these two cover the other spellings.  A VERSION
# (`use Test::More 0.88`) is not an import arg and must stay plan-less.
is(run_cl(q{use Test::More 'no_plan';
ok(1, 'a'); ok(1, 'b');
}) . "--\n" . run_cl(q{use Test::More skip_all => 'why not';
ok(1, 'never runs');
}) . "--\n" . run_cl(q{use Test::More 0.88;
ok(1, 'a');
}), "ok 1 - a\nok 2 - b\n1..2\n--\n1..0 # SKIP why not\n--\nok 1 - a\n"
   . "# Tests were run but no plan was declared and done_testing() was not seen.\n",
   'no_plan / skip_all / a bare VERSION each reach the TAP layer as perl reads them');

# #6592 (s552i): the words of a PARENTHESISED / qw plan list are arguments of
# Test::More's import, never names to import: every assertion keeps its
# prototype.  Read as an import list, `is` / `cmp_ok` lost theirs and a list
# slice / reverse argument was evaluated in LIST context -- failing rows where
# perl passes.  Expected text perl 5.40.3's.  INVERSE: ee912918 fails the first two.
for my $use ('qw(no_plan)', '0.88 ("no_plan")', "'no_plan'") {
  is(run_cl("use Test::More $use;\n" . <<'PL'), <<'OUT', "#6592: use Test::More $use brings the prototypes");
package O; sub new { bless {n => 4}, shift }
sub add { my ($s, @l) = @_; my @r; for (@l) { $s->{n}++; push @r, $s->{n} } @r }
package main; sub ctx { wantarray ? "list" : "scalar" }
my $o = O->new;
cmp_ok(($o->add(1))[0], "==", 5, "slice"); is(($o->add(1))[0], 6, "is slice");
is(reverse("ab", "cd"), "dcba", "reverse"); is(ctx(), "scalar", "ctx");
PL
ok 1 - slice
ok 2 - is slice
ok 3 - reverse
ok 4 - ctx
1..4
OUT
}

# #6860 (s553i): the plan count is a NUMBER whatever spelling brought it.  A
# `qw(tests 2)` list, `"2"` and `done_testing("2")` left the STRING in the
# layer and the END block died of a Lisp type error after the rows had passed.
# What is no count dies where perl does; `Test::More->import(LIST)` written as
# a call plans too.  Expected text perl 5.40.3's.  INVERSE: on the base
# a73a4de95 all three rows fail.
is(join('', map { run_cl("$_\nok(1, 'a'); ok(1, 'b');\n") } 'use Test::More qw(tests 2);',
        'use Test::More tests => "2";', 'use Test::More; my @l = (tests => "2"); plan @l;',
        'use Test::More; Test::More->builder->plan(tests => "2");', 'use Test::Simple qw(tests 2);',
        'BEGIN { require Test::More; Test::More->import(tests => 2) }'),
   "1..2\nok 1 - a\nok 2 - b\n" x 6, '#6860: a plan count that arrives as a string is a number at the end');
is(run_cl(q{BEGIN { require Test::More; Test::More->import("no_plan") } ok(1, 'a');})
   . run_cl(q{use Test::More tests => "1"; subtest s => sub { plan qw(tests 1); ok(1, 'x') }; done_testing("1");})
   . run_cl(q{BEGIN { require Test::More; Test::More->import(skip_all => "why") } die;}),
   "ok 1 - a\n1..1\n1..1\n# Subtest: s\n    1..1\n    ok 1 - x\nok 1 - s\n1..0 # SKIP why\n",
   '#6860: ->import("no_plan" / skip_all) as a call, a string count in a subtest and in done_testing');
is(run_cl(<<'PL'), <<'OUT', '#6860: what is no plan count dies with the text of Test::Builder');
use Test::More;
for my $n ("abc", "2.0", " 2", "", 0, "0", undef, -1) {
  eval { plan(tests => $n); 1 } or print $@ =~ s/ at \S+ line.*//sr, "\n";
}
eval { plan(foo => 3) }; print $@ =~ s/ at \S+ line.*//sr, "\n";
plan(tests => "1"); eval { plan(tests => 1) }; print $@ =~ s/ at \S+ line.*//sr, "\n";
ok(1, 'a');
PL
Number of tests must be a positive integer.  You gave it 'abc'
Number of tests must be a positive integer.  You gave it '2.0'
Number of tests must be a positive integer.  You gave it ' 2'
You said to run 0 tests
You said to run 0 tests
You said to run 0 tests
Got an undefined number of tests
Number of tests must be a positive integer.  You gave it '-1'
plan() doesn't understand foo 3
1..1
You tried to plan twice
ok 1 - a
OUT

# ---------------- 6c. plan()'s argument list FLATTENS, like any perl sub (#317)
#
# `plan reverse 9;` is t/op/select.t's first statement.  `plan` is a perl sub
# in t/test.pl, so its arguments flatten and it receives ONE argument, 9; PCL
# implements it in CL, so the call site handed it the value of `(p-reverse 9)`
# — a one-element vector — and the form dispatch DIED, which left that whole
# file with no TAP at all.  pl-plan now spreads its arguments through
# p-flatten-args, the same flattening a p-sub does to build @_.
# (Probed against perl: `plan reverse 3` there prints `1..3`.  Test::More's own
# plan dies on it, `plan() doesn't understand 3', and so does PCL's since s555ae.)
is(run_cl($test_pl . q{
plan reverse 3;
ok(1, 'one'); ok(1, 'two'); ok(1, 'three');
}), "1..3\nok 1 - one\nok 2 - two\nok 3 - three\n",
   'plan reverse N — a one-element aggregate is the count, as perl flattens it');

# ------------------------------- 7. scalar() never dereferences (runtime fix)

is(run_cl(q{my $ar = [1,2,3]; my %h; my $hr = \%h;
print "A:", ref(scalar($ar)), "\n";
print "B:", ref(scalar([1,2])), "\n";
print "C:", ref(scalar(\5)), "\n";
print "D:", ref(scalar($hr)), "\n";
my @a = (1,2,3); print "E:", scalar(@a), "\n";
my %g = (x=>1); print "F:", scalar(%g), "\n";
print "G:", scalar("str"), "\n";
}), "A:ARRAY\nB:ARRAY\nC:SCALAR\nD:HASH\nE:3\nF:1\nG:str\n",
   'scalar(REF) is the ref itself; scalar(@a)/scalar(%h) are still the counts');

# 7b. …and a hash ref that was NOT built by `\%h` (task #1525).  The row above
# passed for two years while this one was broken, because `\%h` sets the box's
# is-ref flag and a `{…}` CONSTRUCTOR does not: the ref arm caught the first
# spelling and the hash arm merely DECLINED for the second, so it fell through
# to the catch-all and returned the RAW HASH TABLE.  `scalar($href)` then lost
# the reference — an overloaded object printed HASH(0x1) instead of running its
# `""` handler, and `my $c = scalar($href)` stored the KEY COUNT.  The array arm
# had been given the box-preserving shape and the hash arm had not (rule 11).
# Every expected value below is real perl 5.40.3's (probed).
is(run_cl(q{{ package H; use overload '""' => sub { "H<".$_[0]{v}.">" }, fallback => 1;
  sub new { my ($c,$v)=@_; bless {v=>$v}, $c } }
my $h = H->new(9);
my $c = scalar($h);
print "A:", scalar($h), "\n";
print "B:$c\n";
print "C:", ref($c), "\n";
my $a = { v => 9 };
print "D:", ref(scalar($a)), "\n";
print "E:", scalar(@{[1,2,3]}), "\n";
my %g = (x=>1, y=>2); print "F:", scalar(%g), "\n";
my @ar = (1,2,3);     print "G:", scalar(@ar), "\n";
print "H:", (scalar(%ENV) > 0 ? "many" : "none"), "\n";
print "I:", ref(scalar(\%g)), "\n";
}), "A:H<9>\nB:H<9>\nC:H\nD:HASH\nE:3\nF:2\nG:3\nH:many\nI:HASH\n",
   'scalar(HASHREF) keeps the reference — overload, assignment and ref(); %h/%ENV/@a counts unmoved');

# ------------------------------------ 8. explain() DUMPS a ref (task #236)
#
# Test::More::explain renders a ref with Data::Dumper (Indent 1, Terse 1,
# Sortkeys 1) and passes a non-ref through.  PCL stringified instead, so every
# is_deeply failure that printed its operands read `got 'ARRAY(0x53)'` and was
# undiagnosable.  The expected text below is the LIVE Data::Dumper output for
# each value (probed s374), Dumper's trailing newline included (s555ae: PCL
# dropped it until explain became perl's own three lines over the kernel).

is(run_cl(q{use Test::More;
plan tests => 1;
print explain([1,[2,3]]), "|\n";
print explain({b=>2,a=>1}), "|\n";
print explain([undef,1.5,"x","10",-3]), "|\n";
print explain("plain"), "|\n";
ok(1);
}), <<'EXPECT', 'explain() renders arrays, hashes, sorted keys, number-vs-string quoting');
1..1
[
  1,
  [
    2,
    3
  ]
]
|
{
  'a' => 1,
  'b' => 2
}
|
[
  undef,
  '1.5',
  'x',
  '10',
  -3
]
|
plain|
ok 1
EXPECT

is(run_cl(q{use Test::More;
plan tests => 1;
print explain(bless({a=>1},"Foo")), "|\n";
print explain(\"str"), "|\n";
print explain(sub {1}), "|\n";
print explain([]), "|", explain({}), "|\n";
print explain(["it's","a\\\\b"]), "|\n";
ok(1);
}), <<'EXPECT', 'explain() renders bless/scalar-ref/code-ref/empty forms and quotes like Dumper');
1..1
bless( {
  'a' => 1
}, 'Foo' )
|
\'str'
|
sub { "DUMMY" }
|
[]
|{}
|
[
  'it\'s',
  'a\\b'
]
|
ok 1
EXPECT

# A cycle must TERMINATE with Dumper's back-reference, not recurse forever;
# a shared ref prints the path of its first occurrence.
is(run_cl(q{use Test::More;
plan tests => 1;
my $c = [1]; push @$c, $c;
print explain($c), "|\n";
my $s = {k=>1};
print explain([$s,$s]), "|\n";
ok(1);
}), <<'EXPECT', 'explain() prints $VAR1 back-references for a cycle and a shared ref');
1..1
[
  1,
  $VAR1
]
|
[
  {
    'k' => 1
  },
  $VAR1->[0]
]
|
ok 1
EXPECT

# ── s473t1 / task #1432: a perl-tests/t/ SHARED HELPER must not be a stub ────
#
# The same family as the rows above — a harness file that silently removes
# assertions.  `perl-tests/t/op/caller.pl` is perl's own file, `do`ne by
# perl-tests/caller.t for 47 of its 112 rows.  It had been replaced by a
# 4-line stub ("Stub: XS hint_fetch/hint_exists not available in PCL", commit
# 6b8e524c) on a premise that is false: caller.t DEFINES hint_fetch and
# hint_exists itself, in plain perl, over `(caller $n)[10]`.  The loss was
# invisible: caller.t sat PARTIAL 65/112 and the sweep's shortfall said
# UNEXPLAINED, because a `do FILE` that returns 1 having run nothing looks
# exactly like success.  Restored from perl 5.40.3 — the file produces all
# 112 rows now.  Two independent conjuncts: it is perl's file (its own first
# line), and it actually carries the shared assertions (a stub carries none).
{
  my $helper = "$project_root/perl-tests/t/op/caller.pl";
  open my $hfh, '<:raw', $helper or die "$helper: $!";
  my $text = do { local $/; <$hfh> };
  close $hfh;
  my $asserts = () = $text =~ /^\s*(?:is|ok|isnt)\(/gm;
  my $is_perls = $text =~ /^# tests shared between/;
  ok($is_perls && $asserts >= 40,
     "perl-tests/t/op/caller.pl is perl's shared helper, not a stub"
     . " (perls=" . ($is_perls ? 1 : 0) . " asserts=$asserts)");
}

# ── task #1576: Test::More's `subtest` -- a NESTED stream, one parent row ────
# Probed against perl 5.40.3's Test::More (stdout): the child stream is the
# same TAP indented four spaces per level, opened by `# Subtest: NAME`; its
# plan is its own (declared inside, or `1..N` printed at the END); a child
# with no assertions fails the parent as `No tests run for subtest "NAME"`;
# `plan skip_all` inside makes the parent `ok N # skip REASON`; subtest
# returns 1 / 0; a die inside closes the child, reports the parent row, and
# PROPAGATES (perl 5.40 does not trap it).  Before #1576 every one of these
# died "Undefined subroutine &main::subtest" with no TAP at all.
{
  my $st = run_cl(q{use Test::More tests => 5;
subtest 'inner' => sub { plan tests => 1; ok(1, 'a') };
my $r = subtest 'failing' => sub { ok(0, 'bad'); ok(1, 'good'); };
print "# r=$r\n";
subtest 'empty' => sub { 1 };
$r = subtest 'nested' => sub { ok(1,'n1'); subtest 'deep' => sub { ok(1,'d1'); done_testing; }; };
print "# r=$r\n";
subtest 'skipper' => sub { plan skip_all => 'why'; ok(1) };
});
  like($st, qr/^# Subtest: inner\n    1\.\.1\n    ok 1 - a\nok 1 - inner$/m,
     'subtest: the child stream is indented, with its own plan and numbering');
  like($st, qr/^    not ok 1 - bad\n    ok 2 - good\n    1\.\.2\n(?:.*\n)*?not ok 2 - failing\n(?:#.*\n)*?# r=0$/m,
     'subtest: a failing child fails the parent row; the implicit plan is printed at the end; answers 0');
  like($st, qr/^    1\.\.0\n(?:.*\n)*?not ok 3 - No tests run for subtest "empty"$/m,
     'subtest: a child with no assertions fails the parent (No tests run)');
  like($st, qr/^    # Subtest: deep\n        ok 1 - d1\n        1\.\.1\n    ok 2 - deep\n    1\.\.2\nok 4 - nested\n# r=1$/m,
     'subtest: nested subtests indent further; a passing one answers 1');
  like($st, qr/^    1\.\.0 # SKIP why\nok 5 # skip why$/m,
     'subtest: plan skip_all inside a child is a skip row in the parent, not an exit');
  my $die = run_cl(q{use Test::More tests => 2;
subtest 'dies' => sub { ok(1,'x'); die "boom\n"; };
ok(1, 'never');
});
  ok($die =~ /^    ok 1 - x$/m && $die =~ /^    1\.\.1\nok 1 - dies$/m && $die =~ /boom/ && $die !~ /never/,
     'subtest: a die inside closes the child, reports the parent row, then propagates');
}

# ── task #3530 (= #3434 part 2): the TAP stream is Test::More's OWN dup ─────
# Test::Builder dups STDOUT at load and prints through the dup, so a program
# that closes STDOUT, re-opens it from a saved dup or points it at a string
# never loses a TAP line -- nor the no_plan trailer the END block prints
# (probed vs perl 5.40.3, byte-identical).  Before: `ok 2` died with SBCL's
# raw closed-stream error and the trailer went into the re-opened handle.
is(run_cl(q{use Test::More 'no_plan';
ok 1, 'one';
open my $save, '>&', \*STDOUT or die;
close STDOUT;
ok 2, 'after close';
open STDOUT, '>&', $save or die;
print "program line\n";
my $buf = '';
close STDOUT; open STDOUT, '>', \$buf;
ok 3, 'stdout is a string';
print "into buf\n";
close STDOUT; open STDOUT, '>&', $save;
print "buf=[$buf]\n";
}), "ok 1 - one\nok 2 - after close\nprogram line\nok 3 - stdout is a string\nbuf=[into buf\n]\n1..3\n",
   'TAP reaches the original stdout through a close / re-open / in-memory STDOUT; the no_plan trailer too');

# ── tasks #4186 #4203: the Test::Builder methods a Test::Builder-based module
# calls -- Test::Pod's import (`$Test->exported_to($caller); $Test->plan(@_)`,
# @_ empty for `use Test::Pod 1.00`), Test::Warn's warning_like
# (`$Tester->maybe_regex($exp)`), Test::LeakTrace (`$Test->cmp_ok`).  Before:
# "Can't locate object method" -- Test::Pod did not load and two board files
# PCL skipped ran in perl.  Expected text probed vs perl 5.40.3.
is(run_cl(q{use Test::More tests => 2;
my $tb = Test::Builder->new;
print "# exp=", $tb->exported_to, "\n";
for my $s ('/ab+c/i', 'm{ab}', 'm!x.y!s', '/plain/', 'nope', undef) {
  my $r = $tb->maybe_regex($s);
  print "# mr(", (defined $s ? $s : 'undef'), ")=", (defined $r ? $r : 'undef'), "\n";
}
my $q = qr/zz/; print "# qr passes: ", ($tb->maybe_regex($q) == $q ? "same" : "diff"), "\n";
$tb->exported_to('Foo::Bar'); print "# set=", $tb->exported_to, "\n";
$tb->cmp_ok(3, '<', 4, 'cmp via builder');
$tb->plan();
pass('after empty plan');
}),
   "1..2\n# exp=main\n# mr(/ab+c/i)=(?i)ab+c\n# mr(m{ab})=undef\n# mr(m!x.y!s)=(?s)x.y\n"
   . "# mr(/plain/)=plain\n# mr(nope)=undef\n# mr(undef)=undef\n# qr passes: same\n"
   . "# set=Foo::Bar\nok 1 - cmp via builder\nok 2 - after empty plan\n",
   'Test::Builder->exported_to / maybe_regex / cmp_ok / an empty plan, as Test::Builder answers (#4186 #4203)');
SKIP: {
  skip 'Test::Pod is not installed for this perl', 1 if !eval { require Test::Pod; 1 };
  is(run_cl(q{eval "use Test::Pod 1.00";
print $@ ? "FAIL: " . substr($@, 0, 200) . "\n" : "loaded\n";
}), "loaded\n", 'the installed Test::Pod loads (its import calls exported_to and an empty plan, #4186)');
}

# ── s539a, tasks #3823 #3495: the builder's state reads and delegations ─────
# Test::Warnings asks ->parent ("in a subtest?") in done_testing and
# ->expected_tests in its END block; Test::NoWarnings' warning record asks
# ->details.  Before: "Can't locate object method" -- URI escape.t and
# IO-Compress 112utf8-zip.t stopped there.  Every expected text below is the
# perl 5.40.3 (Test::Builder 1.302199) output of the same program.
is(run_cl(q{use Test::More;
my $tb = Test::Builder->new;
sub show { my $w = shift; my $b = Test::Builder->new;
  printf "# %s: parent=%s expected=%s current=%s has_plan=%s level=%s in_todo=%s todo=%s is_passing=%s\n", $w,
    (defined $b->parent ? ref($b->parent) : 'undef'), $b->expected_tests, $b->current_test,
    (defined $b->has_plan ? $b->has_plan : 'undef'), $b->level, ($b->in_todo ? 1 : 0),
    (defined $b->todo ? $b->todo : 'undef'), $b->is_passing; }
show("start");
ok(1, "one");
subtest inner => sub { plan tests => 2; show("in-subtest"); ok(1); ok(1); };
{ our $TODO; local $TODO = "later"; show("todo"); }
my @s = $tb->summary; print "# summary=@s\n";
print "# same=", (Test::Builder->new == $tb ? 1 : 0), "\n";
done_testing;
show("end");
}), "# start: parent=undef expected=0 current=0 has_plan=undef level=1 in_todo=0 todo=undef is_passing=1\nok 1 - one\n# Subtest: inner\n    1..2\n# in-subtest: parent=Test::Builder expected=2 current=0 has_plan=2 level=1 in_todo=0 todo=undef is_passing=1\n    ok 1\n    ok 2\nok 2 - inner\n# todo: parent=undef expected=0 current=2 has_plan=undef level=1 in_todo=1 todo=later is_passing=1\n# summary=1 1\n# same=1\n1..2\n# end: parent=undef expected=2 current=2 has_plan=2 level=1 in_todo=0 todo=undef is_passing=1\n",
   'Test::Builder parent / expected_tests / level / in_todo / todo / summary answer as perl (#3823)');
{
  my $out = run_cl(q{use Test::More;
my $tb = Test::Builder->new;
ok(1, "a pass");
ok(0, "a fail");
ok(1);
TODO: { local $TODO = "not yet"; ok(0, "todo fail"); ok(1, "todo pass"); }
SKIP: { skip "no reason", 2; }
subtest "sub one" => sub { ok(1, "inner"); };
subtest "sub skip" => sub { plan skip_all => "skipping sub"; };
ok(0, "is fails");
pass();
my @d = $tb->details;
for my $i (0 .. $#d) {
  my $h = $d[$i];
  print "# $i: ", join(", ", map { "$_=" . (defined $h->{$_} ? "<$h->{$_}>" : "undef") } sort keys %$h), "\n";
}
print "# summary=", join(",", $tb->summary), "\n";
print "# scalar details=", scalar($tb->details), "\n";
done_testing;
});
  is(join("", grep { /^# (\d+:|summary|scalar)/ } split /^/, $out),
     "# 0: actual_ok=<1>, name=<a pass>, ok=<1>, reason=<>, type=<>\n# 1: actual_ok=<0>, name=<a fail>, ok=<0>, reason=<>, type=<>\n# 2: actual_ok=<1>, name=<>, ok=<1>, reason=<>, type=<>\n# 3: actual_ok=<0>, name=<todo fail>, ok=<1>, reason=<not yet>, type=<todo>\n# 4: actual_ok=<1>, name=<todo pass>, ok=<1>, reason=<not yet>, type=<todo>\n# 5: actual_ok=<1>, name=<>, ok=<1>, reason=<no reason>, type=<skip>\n# 6: actual_ok=<1>, name=<>, ok=<1>, reason=<no reason>, type=<skip>\n# 7: actual_ok=<1>, name=<sub one>, ok=<1>, reason=<>, type=<>\n# 8: actual_ok=<1>, name=<sub skip>, ok=<1>, reason=<skipping sub>, type=<skip>\n# 9: actual_ok=<0>, name=<is fails>, ok=<0>, reason=<>, type=<>\n# 10: actual_ok=<1>, name=<>, ok=<1>, reason=<>, type=<>\n# summary=1,0,1,1,1,1,1,1,1,0,1\n# scalar details=11\n",
     'Test::Builder->details: the five fields of every row kind, summary, scalar count (#3495)');
}
is(run_cl(q{use Test::Builder;
my $tb = Test::Builder->new;
$tb->expected_tests(7);
print "# expected=", $tb->expected_tests, " has_plan=", $tb->has_plan, "\n";
$tb->is_eq("a", "a", "is_eq");
$tb->isnt_eq("a", "b", "isnt_eq");
$tb->is_num(undef, undef, "is_num undef");
$tb->is_num("1.0", 1, "is_num numeric");
$tb->isnt_num(1, 2, "isnt_num");
$tb->like("abc", "/B/i", "builder like reads /RE/");
$tb->unlike("abc", qr/z/, "builder unlike");
my @e = $tb->explain([1]);
print "# explain lines=", scalar(@e), "\n";
print "# level=", $tb->level, "\n";
{ local $Test::Builder::Level = $Test::Builder::Level + 2; print "# level+2=", $tb->level, "\n"; }
}), "1..7\n# expected=7 has_plan=7\nok 1 - is_eq\nok 2 - isnt_eq\nok 3 - is_num undef\nok 4 - is_num numeric\nok 5 - isnt_num\nok 6 - builder like reads /RE/\nok 7 - builder unlike\n# explain lines=1\n# level=1\n# level+2=3\n",
   'Test::Builder expected_tests(N) / is_eq / isnt_eq / is_num / isnt_num / like / unlike / explain / $Level (#3823)');
SKIP: {
  # Looked up, never loaded: Test::Warnings' own END block would add a row
  # to THIS file.
  skip 'Test::Warnings is not installed for this perl', 1
    if !grep { !ref($_) && -f "$_/Test/Warnings.pm" } @INC;
  is(run_cl(q{use Test::More; use Test::Warnings; ok(1); done_testing;
}), "ok 1\nok 2 - no (unexpected) warnings (via done_testing)\n1..2\n",
     'the installed Test::Warnings: its done_testing row and plan, as perl (#3823)');
}
# 44. The TAP layer loads through the EXTENSION FASL CACHE (task #4962): built
# once per content + runtime identity, a fasl hit after that, the text with
# (Since s555ae lib/Test/Builder.pm asks for it, inside that module's own fasl
# build: the first run loads the text and builds the fasl when the outer build ends.)
# PCL_NO_FASL_CACHE=1 -- and the same TAP all three ways.  (Before: `load` of
# the text in every program that said `use Test::More`, no extension line.)
{
  require File::Temp;
  my $cache = File::Temp::tempdir(CLEANUP => 1);
  my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
  print $fh qq{use Test::More tests => 2;\nok(1, "a");\nis(2, 2, "b");\n};
  close $fh;
  my $cl_code = `$pl2cl $pl_file 2>/dev/null`;
  my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
  print $cl_fh $cl_code;
  close $cl_fh;
  my $run = sub {
    my ($no_fasl) = @_;
    local $ENV{PCL_CACHE_DIR}  = $cache;
    local $ENV{PCL_FASL_DEBUG} = 1;
    local $ENV{PCL_NO_FASL_CACHE};
    $ENV{PCL_NO_FASL_CACHE} = 1 if $no_fasl;
    my $o = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    my ($how) = $o =~ /extension pcl-test -> (fasl-build|FASL HIT|TEXT)/;
    my $tap = join '', grep { /^(?:ok|not ok|1\.\.)/ } split /^/, $o;
    return ($how // 'no extension line', $tap);
  };
  my @r = ($run->(0), $run->(0), $run->(1));
  is(join('|', @r[0, 2, 4]) . '|' . ($r[1] eq $r[3] && $r[3] eq $r[5] ? 'same' : 'DIFF') . "|$r[1]",
     "TEXT|FASL HIT|TEXT|same|1..2\nok 1 - a\nok 2 - b\n",
     'the TAP layer: built, then a fasl hit, the text under PCL_NO_FASL_CACHE; same TAP (#4962)');
}
# 45. todo_skip (#4884): COUNT `not ok N # TODO & SKIP WHY` rows and `last
# TODO`, the builder method one row, ->details type todo_skip; and note / diag
# end their last line at ONE trailing newline (#4883).  Expected = perl 5.40.3.
is(run_cl(q{use Test::More tests => 5;
ok(1, "first");
TODO: {
  local $TODO = "not yet";
  todo_skip "cannot run", 2;
  ok(0, "never");
}
my $tb = Test::More->builder;
$tb->todo_skip("builder one");
ok(1, "last");
my @d = $tb->details;
for my $i (1, 3) { my $h = $d[$i]; print "# d$i ", join(",", map { "$_=$h->{$_}" } sort keys %$h), "\n" }
note "x\n"; note "a\n\nb\n"; note ""; note "\n\n"; note "one", "two\n", "three";
}), "1..5\nok 1 - first\nnot ok 2 # TODO & SKIP cannot run\nnot ok 3 # TODO & SKIP cannot run\nnot ok 4 # TODO & SKIP builder one\nok 5 - last\n# d1 actual_ok=0,name=,ok=1,reason=cannot run,type=todo_skip\n# d3 actual_ok=0,name=,ok=1,reason=builder one,type=todo_skip\n# x\n# a\n# \n# b\n# \n# \n# \n# onetwo\n# three\n",
   'todo_skip rows / builder todo_skip / details type; note ends at one trailing newline (#4884 #4883)');
# 46. A LIST-context call as an argument (#5882, s545b): is_deeply has no
# prototype, so its argument list flattens -- `Dumper(...)` / a sub returning
# a list names the row with its text (it arrived whole: ARRAY(0x..)); pass /
# fail take their name in SCALAR context, as Test::More's `(;$)` says
# (`pass(reverse "ab", "cd")` is `dcba`).  The breaking shape: a user sub
# called the same way still gets the flattened list.  Expected = perl 5.40.3;
# INVERSE: on b71c3dcd rows 1-3 are named ARRAY(0x..).
is(run_cl(q{use Test::More tests => 3;
use Data::Dumper; $Data::Dumper::Indent = 0;
sub one { return ("only") }
sub g { print "# g: ", join(",", @_), "\n" }
is_deeply([1], [1], Dumper([5, 4]));
is_deeply({a => 1}, {a => 1}, one());
pass(reverse("ab", "cd"));
g(1, 1, one(), Dumper([3]));
}), "1..3\nok 1 - \$VAR1 = [5,4];\nok 2 - only\nok 3 - dcba\n# g: 1,1,only,\$VAR1 = [3];\n",
   'is_deeply flattens its list arguments; pass takes its name in scalar context (#5882)');
# 47. is_deeply reads a TIED scalar through its FETCH (#4563; found fixed by
# the s555t task sweep): the operand itself, a tied reference, and inside a
# structure.  Expected = perl 5.40.3.
is(run_cl(q{use Test::More;
{ package Bar; sub FETCH { ${$_[0]} } sub STORE { ${$_[0]} = $_[1] } sub TIESCALAR { my $v; bless \$v, "Bar" } }
my $bar; tie $bar, "Bar"; $bar = "#"; is_deeply($bar, "#", "scalar");
my $o; tie $o, "Bar"; $o = [1, {a => 2}]; is_deeply($o, [1, {a => 2}], "ref");
is_deeply([$bar], ["#"], "inside"); done_testing;
}), "ok 1 - scalar\nok 2 - ref\nok 3 - inside\n1..3\n", 'is_deeply on tied operands compares the FETCHed value (#4563)');
