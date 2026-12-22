#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

#          -*-Mode: CPerl -*-

# Test eval { } block handling and $@ error variable

use v5.30;
use strict;
use warnings;

use lib ".";

use Test::More tests => 72;
use File::Temp qw(tempfile);
use FindBin qw($RealBin);
use lib $RealBin;
use PCLCore;
BEGIN { use_ok('Pl::Parser2') };
BEGIN { use_ok('Pl::Environment') };


# Helper: parse code and return generated CL
sub parse_code {
    my $code = shift;
        return Pl::Parser2->parse_code($code);
}


# Helper: check if output contains expected string
sub output_contains {
    my $code     = shift;
    my $expected = shift;
    my $desc     = shift // "contains: $expected";

    my $result = parse_code($code);
    like($result, qr/\Q$expected\E/, $desc);
}


# Helper: check if output matches a regex
sub output_matches {
    my $code     = shift;
    my $pattern  = shift;
    my $desc     = shift // "matches pattern";

    my $result = parse_code($code);
    like($result, $pattern, $desc);
}


# ========================================
diag "";
diag "-------- Basic eval { } block:";

output_contains('eval { 1 };',
                'p-eval-block',
                'eval block generates p-eval-block');

output_contains('eval { die "oops" };',
                'p-eval-block',
                'eval with die generates p-eval-block');

output_contains('eval { die "oops" };',
                'p-die',
                'die inside eval block');


# ========================================
diag "";
diag "-------- $@ error variable:";

output_contains('print $@;',
                '(p-print $@)',
                '$@ used as variable');

output_contains('if ($@) { print "error" }',
                '$@',
                '$@ in condition');


# ========================================
diag "";
diag "-------- eval { } return value:";

output_contains('my $result = eval { 42 };',
                'p-eval-block',
                'eval block in assignment');


# ========================================
diag "";
diag "-------- eval { } with multiple statements:";

# Multi-statement blocks are inlined directly in p-eval-block (no funcall)
output_matches('eval { my $x = 1; $x + 1 };',
               qr/p-eval-block/s,
               'eval with multiple statements generates p-eval-block');


# ========================================
diag "";
diag "-------- Nested eval blocks:";

output_matches('eval { eval { die "inner" }; print $@ };',
               qr/p-eval-block.*p-eval-block/s,
               'nested eval blocks');


# ========================================
diag "";
diag "-------- eval with exception objects:";

# die carries a (:loc "FILE line N") marker so the runtime can append Perl's
# " at FILE line N." suffix; the exception variable is still the final arg.
output_contains('eval { die $exception };',
                '(p-die :loc "- line 1" $exception)',
                'die with variable exception object');


# ========================================
diag "";
diag "-------- eval combined with control flow:";

output_matches('if (eval { dangerous() }) { ok() }',
               qr/p-if.*p-eval-block/s,
               'eval in condition');


# ========================================
diag "";
diag "-------- Runtime: eval STRING:";

# The sbcl command line comes from the ONE builder every runner shares
# (tools/lib/PCLSbcl.pm via PCLCore::sbcl_prefix, task #344): the saved core
# with the runtime already compiled in, and the 512 MB control stack.  This
# file used to keep its own `my $runtime = 'cl/pcl-runtime.lisp'` and `--load`
# it, which recompiles the whole runtime on EVERY row -- 2.89 CPU-s a row
# against 0.007 s from the core (measured s473u, #1544) -- ran on the default
# 2 MB stack, and depended on prove's cwd for that relative path.
my @sbcl_rt = PCLCore::sbcl_prefix("$FindBin::Bin/../../cl/pcl-runtime.lisp");
my $pl2cl   = "./pl2cl";

# Helper: write Perl to temp file, transpile, run under SBCL, return output
sub run_pl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    my $cl_code = PCLCore::transpile(qq{$pl2cl --no-cache $pl_file});
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;
    my $out = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $out =~ s/^;.*\n//gm;
    $out =~ s/PCL Runtime loaded\n?//g;
    $out =~ s/^\s*\n//gm;
    return $out;
}

SKIP: {
    skip "pl2cl not found", 55 if !-x $pl2cl;
    skip "sbcl not found",  55 if !`which sbcl 2>/dev/null`;

    # Test 1: basic arithmetic
    {
        my $out = run_pl('my $r = eval "1 + 2"; print $r, "\n";');
        like($out, qr/^3/, 'eval "string": basic arithmetic returns 3');
    }

    # Test 2: string result
    {
        my $out = run_pl('my $r = eval q{"hello"}; print $r, "\n";');
        like($out, qr/^hello/, 'eval "string": string literal result');
    }

    # Test 3: $@ is empty string on success
    {
        my $out = run_pl('eval "1"; print length($@), "\n";');
        like($out, qr/^0/, 'eval "string": $@ has length 0 on success');
    }

    # Test 4: die inside eval sets $@
    {
        my $out = run_pl('eval "die \"boom\""; print $@ =~ /boom/ ? "caught" : "missed", "\n";');
        like($out, qr/^caught/, 'eval "string": die sets $@');
    }

    # Test 5: eval returns undef on die
    {
        my $out = run_pl('my $r = eval "die \"err\""; print defined($r) ? "defined" : "undef", "\n";');
        like($out, qr/^undef/, 'eval "string": returns undef on die');
    }

    # Test 6: eval undef — returns undef, $@ = ""
    {
        my $out = run_pl('my $r = eval undef; print defined($r) ? "defined" : "undef", "\n"; print length($@), "\n";');
        like($out, qr/undef.*0/s, 'eval undef: returns undef, $@ is ""');
    }

    # Test 7: multi-statement, return value is last expression
    {
        my $out = run_pl('my $r = eval "my \$x = 10; \$x * 3"; print $r, "\n";');
        like($out, qr/^30/, 'eval "string": multi-statement returns last value');
    }

    # Test 8: package (our) variable visible in eval
    {
        my $out = run_pl('our $n = 5; my $r = eval "\$n + 1"; print $r, "\n";');
        like($out, qr/^6/, 'eval "string": package variable visible in eval');
    }

    # Test 9: multiple evals in same program — each independent, $@ cleared
    {
        my $out = run_pl(
            'my $a = eval "2 * 3"; my $b = eval "10 - 1"; print $a, " ", $b, "\n";'
        );
        like($out, qr/^6 9/, 'multiple evals in same program work independently');
    }

    # Test 10: second eval after a failing one — $@ is cleared on success
    {
        my $out = run_pl(
            'eval "die \"first\""; my $r = eval "42"; print $r, " ", length($@), "\n";'
        );
        like($out, qr/^42 0/, '$@ cleared by successful eval after failing one');
    }

    # Test 11: eval calling a sub defined in outer code
    {
        my $out = run_pl(
            'sub double { my $x = shift; $x * 2 }' . "\n" .
            'my $r = eval "double(7)"; print $r, "\n";'
        );
        like($out, qr/^14/, 'eval "string": can call sub defined in outer code');
    }

    # Test 12: eval with string variable (not a literal)
    {
        my $out = run_pl(
            'my $code = "3 + 4"; my $r = eval $code; print $r, "\n";'
        );
        like($out, qr/^7/, 'eval $var: eval of string variable');
    }

    # Test 13: cache hit — same code evaluated twice gives same result
    {
        my $out = run_pl(
            'my $a = eval "100"; my $b = eval "100"; print $a == $b ? "same" : "diff", "\n";'
        );
        like($out, qr/^same/, 'eval cache: identical string evaluated twice');
    }

    # Test 14: eval with nested eval block (string eval containing block eval)
    {
        my $out = run_pl(
            'my $r = eval "eval { 5 * 5 }"; print $r, "\n";'
        );
        like($out, qr/^25/, 'nested: eval "string" containing eval { block }');
    }

    # Test 15: object exception propagates correctly through eval
    {
        my $out = run_pl(
            'eval "die bless { msg => \"objdie\" }, \"MyErr\"";' . "\n" .
            'print ref($@), "\n";'
        );
        like($out, qr/^MyErr/, 'eval "string": object die preserved in $@');
    }

    # Test 16: eval inside a sub
    {
        my $out = run_pl(
            'sub compute { eval "2 ** 8" }' . "\n" .
            'print compute(), "\n";'
        );
        like($out, qr/^256/, 'eval "string" inside a sub');
    }

    # Test 17: eval with array result
    {
        my $out = run_pl(
            'my @a = (eval "1 + 1", eval "2 + 2"); print "@a\n";'
        );
        like($out, qr/^2 4/, 'eval "string": multiple evals in list context');
    }

    # ========================================
    diag "";
    diag "-------- Persistent transpiler server:";

    # Test 18: 50 distinct eval strings in a loop — each is a cache miss,
    # exercising the persistent server directly.  With per-process spawning
    # (old behaviour) 50 * ~500ms = 25s → would timeout; with the persistent
    # server 50 * ~5ms = ~250ms.
    {
        my $out = run_pl(q{
            my $sum = 0;
            for my $n (1..50) {
                $sum += eval "$n";
            }
            print $sum, "\n";
        });
        like($out, qr/^1275/, 'persistent server: 50 distinct evals sum to 1275');
    }

    # Test 19: eval that defines a sub — sub becomes callable in current package
    {
        my $out = run_pl(q{
            eval 'sub runtime_greet { "Hello, " . shift }';
            print runtime_greet("world"), "\n";
        });
        like($out, qr/^Hello, world/, 'eval "sub ...": defines callable sub');
    }

    # Test 20: eval can assign to a package (our) variable
    {
        my $out = run_pl(q{
            our $counter = 10;
            eval '$counter = $counter * 3';
            print $counter, "\n";
        });
        like($out, qr/^30/, 'eval "string": assigns to our variable');
    }

    # Test 21: eval inside map — each call independent, returns list of results
    {
        my $out = run_pl(q{
            my @sq = map { eval "$_ ** 2" } 1..5;
            print join(" ", @sq), "\n";
        });
        like($out, qr/^1 4 9 16 25/, 'eval in map: squares 1..5');
    }

    # Test 22: repeated eval of same string — cache returns consistent results
    {
        my $out = run_pl(q{
            my @r;
            push @r, eval "2 ** 10" for 1..5;
            print join(",", @r), "\n";
        });
        like($out, qr/^1024,1024,1024,1024,1024/,
             'cache: repeated identical eval returns same value each time');
    }

    # ========================================
    diag "";
    diag "-------- die/warn 'at FILE line N' location:";

    # Test 23: explicit die (no trailing newline) gets the source location
    {
        my $out = run_pl(qq{eval { die "boom" }; print \$\@;});
        like($out, qr/^boom at \S+ line 1\.\n/,
             'die "msg" appends " at FILE line N."');
    }

    # Test 24: die whose message ends in \n does NOT get a location appended
    {
        my $out = run_pl(qq{eval { die "clean\\n" }; print \$\@;});
        like($out, qr/^clean\n\z/,
             'die "msg\\n" suppresses the location suffix');
    }

    # Test 25: warn (no newline) routes through __WARN__ with the real location
    {
        my $out = run_pl(q{
            my $w; local $SIG{__WARN__} = sub { $w = $_[0] };
            warn "careful";
            print $w;
        });
        like($out, qr/^careful at \S+ line 3\.\n/,
             'warn "msg" appends " at FILE line N." with the real line');
    }

    # Test 26: line number tracks the actual source line of the die
    {
        my $out = run_pl(qq{\n\neval { die "deep" }; print \$\@;});
        like($out, qr/ line 3\.\n/,
             'die location reports the actual die statement line');
    }

    # ========================================
    diag "";
    diag "-------- yada-yada (...) Unimplemented location:";

    # Test 27: bare '...' dies "Unimplemented at $0 line N." with the runtime
    # program name and the real source line (not "(eval 0) line 0").
    {
        my $out = run_pl(qq{\neval { ... }; print \$\@;});
        like($out, qr/^Unimplemented at \S+ line 2\.\n/,
             'yada-yada dies "Unimplemented at \$0 line N."');
    }

    # Test 28: '...' inside a map block carries the same location format
    {
        my $out = run_pl(qq{my \@r; eval { \@r = map {; ... } (1,2,3) }; print \$\@;});
        like($out, qr/^Unimplemented at \S+ line 1\.\n/,
             'yada-yada inside map block reports a real location');
    }

    # ========================================
    diag "";
    diag "-------- Lexical capture in string eval:";

    # Test 29: eval READS an enclosing sub's `my` lexical (not a defvar/our).
    {
        my $out = run_pl(q{
            sub r { my $captured = "SECRET"; return eval '$captured'; }
            print r(), "\n";
        });
        like($out, qr/^SECRET/, 'eval string reads enclosing sub lexical');
    }

    # Test 30: eval WRITES back to an enclosing sub lexical (shared box).
    {
        my $out = run_pl(q{
            sub w { my $x = 10; eval '$x = 99'; return $x; }
            print w(), "\n";
        });
        like($out, qr/^99/, 'eval string writes back to enclosing lexical');
    }

    # Test 31: a closure BUILT inside the eval captures the enclosing lexical
    # (the Sub::Defer / Moo idiom that motivated this feature).
    {
        my $out = run_pl(q{
            sub make { my $c = "deferred"; return eval 'sub { "got: $c" }'; }
            my $f = make();
            print $f->(), "\n";
        });
        like($out, qr/^got: deferred/,
             'closure inside eval captures enclosing lexical');
    }

    # Test 32: eval reads an enclosing lexical ARRAY element.
    {
        my $out = run_pl(q{
            sub a { my @items = (11, 22, 33); return eval '$items[1]'; }
            print a(), "\n";
        });
        like($out, qr/^22/, 'eval string reads enclosing lexical array element');
    }
}

# ---- #363: a DROP inside a string eval DIES into $@ -------------------------
#
# A #138-family drop replaces a statement with nil and lets the program run on.
# In FILE mode that is announced on stderr; in an EVAL STRING nothing can say
# so — the runtime starts `pl2cl --server` with :error nil, so the statement
# simply disappeared and the eval returned a value built without it.  perl's
# contract for eval STRING is "what does not compile sets $@", so here the drop
# dies and the eval reports it.  (Option B phase 2's announce->DIE step, taken
# early for the one path that cannot announce.)
SKIP: {
    skip "pl2cl not found", 3 unless -x $pl2cl;
    skip "sbcl not found",  3 unless `which sbcl 2>/dev/null`;

    # The reproducer is ANY statement the compiler still DROPS — the assertion
    # is about drops-in-eval, not about one statement.  The original repro
    # (`f ref $u, "m" or g "fb";`) was CLOSED by the #343 ceiling fix (s418),
    # which made these three rows fail as stale guards; the current shape is
    # #335's list-slice-of-call condition, closed by s532e (PCL's PPI subscripts a
    # list slice, §48); the current shape is the indirect-object method call
    # with a string argument (perl-tests/method.t's census drop, #399).  When
    # that closes too, swap in another shape from
    # baselines/parse-error-drop-census-s399.tsv — and expect exactly this
    # failure mode as the tell.
    my $out = run_pl(q{
        no warnings;
        sub M::meth { "m@_" } my $obj = bless {}, "M";
        my $r = eval q{ my @x = (meth $obj "a"); 7 };
        print "r=[", (defined $r ? $r : ""), "] err=[", ($@ ? "set" : "EMPTY"), "]\n";
        print "msg=[$@]\n";
    });
    like($out, qr/r=\[\] err=\[set\]/,
         'a drop inside a string eval leaves $@ SET and the eval undef, never a '
       . 'value built without the dropped statement');
    like($out, qr/PCL: statement dropped at \(eval\)/,
         '…and $@ carries the drop message, with the fixed prefix');

    # FILE mode is deliberately unchanged: the same statement outside an eval
    # is still a drop the program survives (announced on stderr, rc 0).
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh qq{no warnings;\nsub M::meth { 1 } my \$obj = bless {}, "M";\n}
            . qq{my \@x = (meth \$obj "a");\nprint "after\\n";\n};
    close $fh;
    my (undef, $err, $rc) = PCLCore::transpile_raw(qq{$pl2cl --no-cache $pl_file});
    like($err, qr/PCL: statement dropped at \S+ line \d+/,
         'in FILE mode the same statement still ANNOUNCES and does not die');

# ── eval's operand is an EXPR in SCALAR context (task #1249(4), s473h) ──────
# `eval @a` is `eval("4")` — the element COUNT.  PCL stringified the raw
# vector as ARRAY(0x…) and the eval died "Undefined subroutine &main::ARRAY".
{
    my $out = run_pl(q{my @a = qw(a b c d); my @b = eval @a;}
                   . q{print "b=@b err=[$@]\n";});
    like($out, qr/^b=4 err=\[\]/m, 'eval @array evaluates the array in scalar context (the count)');

    $out = run_pl(q{my @a = ("2+3"); my $l = eval @a;}
                . q{print "l=", (defined $l ? $l : "undef"), "\n";});
    like($out, qr/^l=1$/m, 'a ONE-element array is still its count, not its element');

    $out = run_pl(q{my %h = (a=>1,b=>2); my $r = eval %h;}
                . q{print "r=", (defined $r ? $r : "undef"), " err=[$@]\n";});
    like($out, qr/^r=2 err=\[\]/m, 'eval %hash is the key count (perl 5.26+ scalar %h)');

    $out = run_pl(q{my $r = eval "3+4"; print "r=$r\n";});
    like($out, qr/^r=7$/m, 'a plain string operand is unchanged by the scalar-context coercion');
}


# ── eval's operand gets scalar CONTEXT, not a scalar-valued coercion ────────
# (task #1249(4), Fable review of s473h).  The first fix coerced the operand's
# VALUE with p-scalar, which is right for an array variable (an ARRAY in scalar
# context IS its count) and wrong for anything else: perl runs a CALL in that
# slot with wantarray FALSE, so `sub two { ("3+4","x") } eval two()` evaluates
# the string "x", not the list's count.  `eval` and `evalbytes` therefore join
# the scalar-argument named-unary family in PExpr::child_context, and p-scalar
# stays as the second half (p-scalar-ctx of a bare array read still yields the
# vector).  `eval BLOCK` is a different node (p-eval-block) and keeps the
# caller's context, as perl does.  Every expectation is the live perl answer.
{
    my $out = run_pl(q{sub two { return ("3+4", "x") } my @r = eval two();}
                   . q{print "[@r]\n";});
    like($out, qr/^\[x\]$/m, 'eval CALL(): the call runs in SCALAR context, so eval sees "x"');

    $out = run_pl(q{sub one { return "3+4" } my @o = eval one();}
                . q{print "[@o]\n";});
    like($out, qr/^\[7\]$/m, '…and a one-element return is still evaluated');

    $out = run_pl(q{my @a=(1,2,3,4); my @b = eval @a; print "[@b]\n";});
    like($out, qr/^\[4\]$/m, 'eval @array is still the COUNT (an array in scalar context)');

    $out = run_pl(q{my @c = eval (1,2,3); print "[@c]\n";});
    like($out, qr/^\[3\]$/m, 'eval (1,2,3) is the comma operator: eval("3")');

    $out = run_pl(q{sub wa { return wantarray ? "LIST" : "5+5" } my @f = eval wa();}
                . q{print "[@f]\n";});
    like($out, qr/^\[10\]$/m, 'the callee SEES wantarray false');

    $out = run_pl(q{my @r = eval { (1,2,3) }; print "[@r]\n";});
    like($out, qr/^\[1 2 3\]$/m, 'eval BLOCK keeps the caller LIST context (the negative)');
}


# ---------------------------------------------------------------------------
# `die` WITH NO ARGUMENTS REUSES $@, and $@ IS CLEARED ON THE WAY INTO AN EVAL
# (s473t6b).  The two are ONE fact: the reuse is defined in terms of $@, so a
# stale $@ makes a bare `die` propagate the wrong error — which is exactly what
# the negatives below caught when only the first half was in.  Every
# expectation is the live perl 5.40.3 answer (the round's probes/p8.pl and
# probes/p9.pl, byte-compared).
{
    my $out = run_pl(<<'PL');
{ package Error; sub PROPAGATE { bless [$_[0]->[0]], "Out" } }
eval { eval { die bless [7], "Error" }; die if $@ };
print "A:", ref($@), "\n";
eval { eval { die [5] }; die if $@ };
print "B:", ref($@), ":", $@->[0], "\n";
eval { $@ = 100; die };
print "C:", ($@ =~ s/\n/|/gr), "\n";
eval { eval { die "Horribly\n" }; die if $@ };
print "D:", ($@ =~ s/\n/|/gr), "\n";
PL
    like($out, qr/^A:Out$/m,
         'die with no args: $@->PROPAGATE replaces the object');
    like($out, qr/^B:ARRAY:5$/m,
         'die with no args: a reference with no PROPAGATE is re-thrown unchanged');
    like($out, qr/^C:100\t\.\.\.propagated at \S+ line \d+\.\|$/m,
         'die with no args: a non-PV $@ gets "\t...propagated at F line N."');
    like($out, qr/^D:Horribly\|\t\.\.\.propagated at \S+ line \d+\.\|$/m,
         'die with no args: a newline-terminated $@ keeps its newline');
}

{
    # The NEGATIVES — what the reuse must NOT do.  `die ""` inside an eval is
    # "Died", because ENTERING the eval cleared $@; an ARGUMENT die never
    # propagates; and a bare `die` in a fresh eval sees an empty $@, so what
    # the enclosing eval finally propagates is a STRING, not the inner ref.
    my $out = run_pl(<<'PL');
eval { die "noline" };
eval { die "" };
print "E:", ($@ =~ s/\n/|/gr), "\n";
eval { die "first\n" };
eval { die "second\n" };
print "F:", ($@ =~ s/\n/|/gr), "\n";
eval { eval { die [9] }; eval { die }; die };
print "G:", (ref($@) || "notref"), "\n";
PL
    like($out, qr/^E:Died at \S+ line \d+\.\|$/m,
         'die "" inside an eval is "Died" - the entry clear, not a propagation');
    like($out, qr/^F:second\|$/m, 'an ARGUMENT die never propagates');
    like($out, qr/^G:notref$/m,
         'a bare die in a fresh eval sees an EMPTY $@, so the outer one propagates a STRING');
}

{
    # $@ is cleared on ENTRY to an eval — block form, string form, and as seen
    # by a sub CALLED inside the eval.  perl's CLEAR_ERRSV in pp_entertry /
    # pp_entereval; p-try has done it since #340 and these two had not.
    my $out = run_pl(<<'PL');
sub peek { return "[" . ($@ =~ s/\n/|/gr) . "]" }
eval { die "first\n" };
eval { print "H:[", ($@ =~ s/\n/|/gr), "]\n" };
eval { die "second\n" };
eval q{ print "I:[", ($@ =~ s/\n/|/gr), "]\n" };
eval { die "third\n" };
eval { print "J:", peek(), "\n" };
PL
    like($out, qr/^H:\[\]$/m, '$@ is "" inside an eval BLOCK');
    like($out, qr/^I:\[\]$/m, '$@ is "" inside a STRING eval');
    like($out, qr/^J:\[\]$/m, '$@ is "" in a sub called from inside an eval');
}

{
    # THE EMPTINESS TEST NEVER STRINGIFIES A REFERENCE, and the message is built
    # ONCE (s490 review of s473t6b).  Deciding "were there arguments?" by
    # concatenating them ran an exception object's `""` overload on every
    # `die $obj` — perl runs it ZERO times there — and twice for a list.
    # Live perl 5.40.3: K: n=0 ref=Ex / L: n=1 [strx|].
    my $out = run_pl(<<'PL');
package Ex; use overload '""' => sub { $main::n++; "str" }, fallback => 1;
sub new { bless {}, shift }
package main; our $n = 0;
eval { die Ex->new };
print "K: n=$n ref=", ref($@), "\n";
$n = 0; eval { die Ex->new, "x\n" };
print "L: n=$n [", ($@ =~ s/\n/|/gr), "]\n";
PL
    like($out, qr/^K: n=0 ref=Ex$/m,
         'die OBJECT never runs the object\'s "" overload');
    like($out, qr/^L: n=1 \[strx\|\]$/m,
         'die LIST stringifies each piece ONCE');
}

{
    # #6403 (s550e): an eval TEXT with NO run-time statement -- white space,
    # a comment, `;`, POD, `__END__`, a pragma alone -- yields the empty list /
    # undef, as `eval ""` does; it yielded the last HEAD form's value (the
    # symbol $b).  Twice (the eval cache), and the `map { eval } <DATA>` face.
    # Live perl 5.40.3.
    my $out = run_pl(<<'PL');
my @t = (" ", "\n", "\n\n", "# c\n", ";", ";;", "\n# c\n;\n", "\n=pod\n\nx\n\n=cut\n", "__END__\nx\n", "use strict;", "", "1;\n", "2");
for my $pass (1, 2) { print "M$pass: ", join(" ", map { my @l = eval $_; my $s = eval $_; scalar(@l) . (defined $s ? "=$s" : "u") } @t), "\n"; }
my @out = map { eval } ("1+1\n", "2*3\n", "\n"); print "N: ", scalar(@out), ": @out\n";
PL
    is($out, "M1: 0u 0u 0u 0u 0u 0u 0u 0u 0u 0u 0u 1=1 1=2\n"
           . "M2: 0u 0u 0u 0u 0u 0u 0u 0u 0u 0u 0u 1=1 1=2\nN: 2: 2 6\n",
       'an eval text with no statement is the empty list / undef (#6403)');
}

{
    # #6306 (s551e): a run-time text with SEVERAL package sections compiles,
    # each `package` statement lowered in place (Parser2::_lower_package_stmt)
    # -- it died "PCL: unsupported in string eval: multiple package sections":
    # two switches, the caller's package after; a sub per section; `our` in
    # each (the alias crosses the package line) and the same text twice; a
    # captured lexical written in the second section; Sub::Quote's curried
    # shape (a bare block led by an ARRAY `my`, a sub with an inner package and
    # BEGIN); two versioned switches; a block form with a non-literal tail in a
    # bare block (#1642); a `do FILE` of a file with two packages, called from
    # package Cl (perl compiles it in the CALLER's package).  Live perl 5.40.3.
    my $out = run_pl(<<'PL');
my $cap = "CAP";
my $r1 = eval q{ package P1a; my @p = (__PACKAGE__); package P1b; push @p, __PACKAGE__; "@p" };
print "A1:$r1:", __PACKAGE__, ":$@\n";
eval q{ package P2a; sub f { "f@" . __PACKAGE__ } package P2b; sub g { "g@" . __PACKAGE__ } 1 };
print "A2:", P2a::f(), " ", P2b::g(), "\n";
for my $k (1, 2) {
  my $r3 = eval q{ package P3a; our $x; $x .= "a"; package P3b; my $s = $x; our $x = "b"; "$s/$x/$P3a::x/$P3b::x" };
  print "A3:$r3\n";
}
my $r5 = eval q{ package P5a; my $t = 1; package P5b; $cap .= "!"; "$cap/$t/" . __PACKAGE__ };
print "A5:$r5:$cap\n";
my @c = (7, 8); my $um;
eval q{ { my @cc = @c; my $u = \$um; package P14; sub go2 { package P14::In; BEGIN { $^H = $^H } join(",", __PACKAGE__, @cc, @_) } $$u = \&go2; } 1 };
print "A14:", $um->("x"), "|$@\n";
my $r17 = eval q{ package P17a 1.5; package P17b 2.5; "$P17a::VERSION $P17b::VERSION" };
print "A17:$r17\n";
our @z; my $r19 = eval q[{ package BB7 { sub h { 1 } } push @main::z, __PACKAGE__; }];
print "A19:$r19:@z\n";
my $inc = ($0 =~ m{^/} ? $0 : "./$0") . ".inc.pl";
open my $fh, '>', $inc or die; print $fh "{ package D1; sub f { 'D1' } package D2; sub g { 'D2' } }\n(__PACKAGE__, D1::f(), D2::g());\n"; close $fh;
package Cl; my @d = do $inc; print "A20:@d:$@\n"; unlink $inc;
PL
    is($out, "A1:P1a P1b:main:\nA2:f\@P2a g\@P2b\nA3:a/b/a/b\nA3:aa/b/aa/b\n"
           . "A5:CAP!/1/P5b:CAP!\nA14:P14::In,7,8,x|\nA17:1.5 2.5\nA19:1:main\n"
           . "A20:Cl D1 D2:\n",
       'a run-time text with several package sections compiles (#6306)');
}
{
    # #6920 (s553e): a DYING eval in list context leaves the EMPTY LIST -- the
    # block and the string form, `eval ""` / `eval undef` too; it left one undef
    # ELEMENT.  Scalar slots (also inside a sub called in LIST context) stay
    # undef, and a succeeding `eval { undef }` is one element.  Live perl 5.40.3.
    my $out = run_pl(<<'PL');
sub p { die "bad\n" if $_[0] > 2; $_[0] }
sub cnt { scalar @_ }
my @r; push @r, eval { p($_) } for 1..4;
my @z = (1, eval { p(9) }); my @s = (eval "die 1", 2); my @y = (1, eval "1 +* ;)", 2);
print scalar(@r), scalar(@z), scalar(@s), scalar(@y), "\n";
print join(",", (eval { p(5) }, "a")), "\n";
print "loop\n" for eval { die 1 }; print "loop\n" for eval "die 1";
print cnt(1, eval { die }, 3), cnt(eval { die }), cnt(1, eval "", 3), cnt(1, eval { undef }, 3), "\n";
sub tail { eval { die } } sub ret { return eval "die" }
my @t = (1, tail(), ret(), 2); my @n = (1, eval { eval { die }; }, 2); my @c = (1 ? eval { die } : 5, 1);
print scalar(@t), scalar(@n), scalar(@c), "\n";
sub li { my $v = 5; $v = eval { die }; my %h = (a => 1); $h{z} = eval "die"; my $w = tail();
  return join ",", map({ defined $_ ? 1 : 0 } $v, $h{z}, $w), (eval { die } // "d"), (eval { die; 1 } ? "T" : "F"), scalar(my @o = (scalar(eval { die }), 1)) }
my @l = li(); my $l = li(); print "$l[0] $l\n";
PL
    is($out, "2112\na\n2023\n221\n0,0,0,d,F,2 0,0,0,d,F,2\n",
       'a dying eval in list context is the empty list (#6920)');
}
}
