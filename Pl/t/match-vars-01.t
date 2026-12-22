#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# match-vars-01.t: $& (MATCH), $` (PREMATCH), $' (POSTMATCH) runtime behaviour.
#
# These punctuation match variables were previously broken at the codegen level:
# $' was emitted as a bare `$'` (CL quote reader macro) and $` as `$`` (CL
# quasiquote), so any code using them produced unreadable Lisp.  They are now
# mapped to pipe-quoted symbols (|$&| |$`| |$'|), defvar'd/exported, and *set*
# on every successful match/substitution via set-match-vars.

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

sub run_cl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    my $cl_code = PCLCore::transpile(qq{$pl2cl $pl_file});
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;
    my $out = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $out =~ s/^;.*\n//gm;
    $out =~ s/^PCL Runtime loaded\n//gm;
    $out =~ s/^\s*\n//gm;
    return $out;
}

plan tests => 54;

# 1. $& whole match
is run_cl(<<'END'), "world\n", '$& is the whole matched string';
"hello world" =~ /w\w+/;
print "$&\n";
END

# 2. $` prematch and $' postmatch
is run_cl(<<'END'), "abc|def\n", '$` prematch and $\' postmatch';
"abcXYZdef" =~ /XYZ/;
print "$`|$'\n";
END

# 3. All three together
is run_cl(<<'END'), "[ab][cd][ef]\n", '$`/$&/$\' partition the string';
"abcdef" =~ /cd/;
print "[$`][$&][$']\n";
END

# 4. Match vars only update on success (failed match leaves them)
is run_cl(<<'END'), "cd\n", 'failed match does not clobber $&';
"abcdef" =~ /cd/;
"abcdef" =~ /zzz/;   # fails
print "$&\n";
END

# 5. $& after substitution
is run_cl(<<'END'), "foo\n", '$& set by s///';
my $s = "foofoofoo";
$s =~ s/foo/bar/;
print "$&\n";
END

# 6. $& in s///e replacement
is run_cl(<<'END'), "[A][B]\n", '$& available inside s///e';
my $s = "ab";
$s =~ s/(\w)/"[".uc($&)."]"/ge;
print "$s\n";
END

# 7. $` / $' standalone (not interpolated) assign to a variable
is run_cl(<<'END'), "pre=abc post=def\n", '$` and $\' as standalone scalars';
"abcMMMdef" =~ /MMM/;
my $pre  = $`;
my $post = $';
print "pre=$pre post=$post\n";
END

# ── qr// stringification preserves modifier flags (Perl 5.14+ "(?^FLAGS:pat)").
#    The flag check used non-existent keys (:case-insensitive ...) so flags were
#    always dropped; Perl emits them in the fixed order m,s,i,x.

# 8. single flag
is run_cl(qq{print qr/abc/i, "\\n";\n}), "(?^i:abc)\n",
    'qr/abc/i stringifies as (?^i:abc)';

# 9. all four flags, in Perl's canonical m,s,i,x order regardless of source order
is run_cl(qq{print qr/abc/imsx, "\\n";\n}), "(?^msix:abc)\n",
    'qr/abc/imsx stringifies as (?^msix:abc)';

# 10. a subset preserves order
is run_cl(qq{print qr/abc/xs, "\\n";\n}), "(?^sx:abc)\n",
    'qr/abc/xs stringifies as (?^sx:abc)';

# 11. no flags
is run_cl(qq{print qr/abc/, "\\n";\n}), "(?^:abc)\n",
    'qr/abc/ stringifies as (?^:abc)';

# 12. an interpolated case-insensitive qr keeps its flag when matched
is run_cl(qq{my \$q = qr/HELLO/i; print(("hello world" =~ \$q) ? "match\\n" : "no\\n");\n}),
    "match\n",
    'qr/HELLO/i still matches case-insensitively when used as a variable';

# ── Unknown ${^NAME} caret variables degrade to ordinary main-forced global
#    scalars (perlvar) instead of aborting the transpile.  Previously any
#    unmodelled ${^...} threw "unsupported special variable" and killed the
#    whole file (e.g. magic.t was 0/208 because of ${^TAINT} on line 44).

# 13. an unallocated caret name reads as undef
is run_cl(<<'END'), "undef\n", '${^MPE} reads as undef before assignment';
print defined(${^MPE}) ? "def\n" : "undef\n";
END

# 14. it autovivifies and increments like a normal global (magic.t's assertion)
is run_cl(<<'END'), "1\n", '++${^MPE} is 1 (autovivifies from undef)';
print ++${^MPE}, "\n";
END

# 15. it holds an assigned value
is run_cl(<<'END'), "42\n", '${^MY_VAR} round-trips an assigned value';
${^MY_VAR} = 42;
print ${^MY_VAR}, "\n";
END

# ── @- (@LAST_MATCH_START) and @+ (@LAST_MATCH_END): match/group offset arrays
#    set on every successful match.  Element 0 is the whole match; element N is
#    capture group N.  (magic.t lines 627-628.)

# 16. @- / @+ as plain arrays
is run_cl(<<'END'), "0 0 2 7 | 10 1 6 10\n", '@- and @+ hold match/group offsets';
"I like pie" =~ /(I) (like) (pie)/;
my @s = @-;
my @e = @+;
print "@s | @e\n";
END

# 17. @- / @+ interpolated directly (the original 5.6.1 interpolation bug)
is run_cl(<<'END'), "0 0 2 7\n10 1 6 10\n", '@- and @+ interpolate in strings';
"I like pie" =~ /(I) (like) (pie)/;
print "@-\n@+\n";
END

# ── $$ is assignable (Perl 5.16+); previously it was a bare integer, not a box.

# 18. $$ reads as the real pid (> 0)
is run_cl(<<'END'), "ok\n", '$$ reads as a positive pid';
print $$ > 0 ? "ok\n" : "no\n";
END

# 19. $$ can be assigned (magic.t: 'is $$, 42')
is run_cl(<<'END'), "42\n", '$$ can be modified';
$$ = 42;
print "$$\n";
END

# ── The BRACE spelling of a punctuation variable: `@{+}`, `@{-}`, `%{+}` ─────
# Perl's `${ NAME }` takes a punctuation name as readily as an identifier, so
# these are the variables @+ / @- / %+ themselves.  PPI produces a single Magic
# token for the identifier and caret spellings but Cast + Block{Operator} for
# these, so they were a SILENT EMPTY list in code and a die inside a regex
# ("cannot compile interpolated regex reference '@{+}'") — which was all of
# t/re/pat_rt_report.t, 2513 rows (#314).  Expectations probed against perl.

# 20. @{+} / @{-} in ordinary code
is run_cl(<<'END'), "3/1\n", '@{+} and @{-} are the magic arrays';
"abcd" =~ /bc/;
my @p = @{+};
my @m = @{-};
print "@p/@m\n";
END

# 21. …and interpolated in a string
is run_cl(<<'END'), "3/1\n", '@{+} interpolates like @+';
"abcd" =~ /bc/;
print "@{+}/@{-}\n";
END

# 22. …and inside a regex, which is where perl's own suite spells it
is run_cl(<<'END'), "ok\n", '@{+} interpolates into a pattern (Bug 27940)';
"abcd" =~ /bc/;
print "ok\n" if "A@+B" =~ /A@{+}B/;
END

# 23. %{+} is the named-capture hash
is run_cl(<<'END'), "n\n", '%{+} is %+';
"x" =~ /(?<n>x)/;
print join(",", sort keys %{+}), "\n";
END

# 24. $#- / $#+ — PPI lexes these as ONE Magic token, not an ArrayIndex, so
# they used to be emitted as the literal (unbound) symbols |$#-| / |$#+|.
is run_cl(<<'END'), "3 3\n", '$#- and $#+ are the last indices of @- and @+';
"I like pie" =~ /(I) (like) (pie)/;
print "$#- $#+\n";
END

# 25. INVERSE: the ordinary `@{…}` derefs must not have moved.
is run_cl(<<'END'), "7 8|3|A3B\n", 'ordinary @{$ref} and @{[expr]} are untouched';
my $r = [7,8];
my @c = @{[1+2]};
print "@{$r}|@c|", ("A3B" =~ /A@{[1+2]}B/ ? "A3B" : "no"), "\n";
END

# 26. @{^CAPTURE} (5.26+) and its two hash synonyms.  The array had no runtime
# variable at all (the emission was a BARE symbol, which reads down-cased under
# :invert and aborted the load unbound), and `$#{^CAPTURE}` — the one spelling
# PPI hands over as Cast + Block — was dropped whole (task #412; 5 rows of
# t/re/pat.t).  One program, every shape, all values perl-probed.
is run_cl(<<'END'), "2 1 a|b\n0 -1 \n1 0 a\nx a x\n", '@{^CAPTURE} / $#{^CAPTURE} / %{^CAPTURE}';
sub show { print scalar(@{^CAPTURE}), " ", $#{^CAPTURE}, " ",
                 join("|", map { defined $_ ? $_ : "U" } @{^CAPTURE}), "\n" }
"abc" =~ /(a)(b)/;   show();
"abc" =~ /a/;        show();
"abc" =~ /(a)(z)?/;  show();
"abc" =~ /(?<x>a)/;
print join(",", sort keys %{^CAPTURE}), " ", ${^CAPTURE}[0], " ",
      join(",", sort keys %{^CAPTURE_ALL}), "\n";
END

# 27. @- and @+ are sized DIFFERENTLY, and perl means it (task #417): @- stops
# after the last PARTICIPATING group, @+ runs to the pattern's group count.
is run_cl(<<'END'), "3 1\n2 2\n0 0\n", '$#+ counts the groups, $#- the matched ones';
"ab" =~ /(a)(x)?(y)?/; print "$#+ $#-\n";
"ab" =~ /(a)(b)/;      print "$#+ $#-\n";
"ab" =~ /a/;           print "$#+ $#-\n";
END

# 28. s/// with no match returns perl's FALSE — PL_sv_no, the ("",0) dualvar —
# not the number 0, so it prints as nothing (task #416).  tr/// really does
# return a count of 0 there (probed), and m// already answered "".
is run_cl(<<'END'), "1:<> 0 T F\n2:<1>\n3:<0>\n4:<>\n", 's/// no-match returns "" (PL_sv_no)';
my $q = "abc";
my $n = ($q =~ s/zzz/x/);
print "1:<$n> ", $n+0, " ", (defined $n ? "T" : "F"), " ", ($n ? "T" : "F"), "\n";
my $m = ($q =~ s/b/B/);   print "2:<$m>\n";
my $t = "abc"; my $c = ($t =~ tr/z/y/);  print "3:<$c>\n";
my $u = ("abc" =~ /zzz/); print "4:<$u>\n";
END

# 29-31: $&/$`/$' are CUT ON DEMAND from the last match's offsets (task #477 —
# building them eagerly made every scalar-context m//g loop quadratic: 100k
# chars 3.4 s, 200k 12.8 s, where perl does 1M in 0.09 s).  These three rows
# are the invariants a deferred cut can break; every expectation is perl
# 5.40.3's own output.

# 29. THE ONE A LAZY CUT COULD GET WRONG: the subject is MUTATED between the
# match and the read.  perl answers from the string as it was AT MATCH TIME,
# and so must this — which holds because every string writer in the runtime
# builds a new string rather than mutating one (lvalue substr, 4-arg substr,
# tr///, chop probed here; see the set-match-vars comment).
is run_cl(<<'END'), "1:[ab][cd][ef] Zbcdef\n2:[ab][cd][ef] zbcdef\n3:[ab][cd][ef] aQcde\n",
   '$`/$&/$\' answer from the subject AS IT WAS AT MATCH TIME';
my $m = "abcdef"; $m =~ /cd/; substr($m, 0, 1) = "Z";
print "1:[$`][$&][$'] $m\n";
my $t = "abcdef"; $t =~ /cd/; $t =~ tr/a/z/;
print "2:[$`][$&][$'] $t\n";
my $c = "abcdef"; $c =~ /cd/; chop $c; substr($c, 1, 1, "Q");
print "3:[$`][$&][$'] $c\n";
END

# 30. The symbolic spelling ${"&"} (task #505) still answers.  A computed magic
# scalar holds NO value in its symbol, so the `boundp`/`symbol-value` route
# that serves ${NAME} has to know about it.
is run_cl(<<'END'), "[f][oob][ar]\n", '${"&"} / ${"`"} / ${"\'"} read the computed match vars';
"foobar" =~ /oob/;
print "[", ${"`"}, "][", ${"&"}, "][", ${"'"}, "]\n";
END

# 31. A read MEMOISES the cut; the next match must not answer from the memo.
is run_cl(<<'END'), "[y][y][q][p][r]\n", 'a new match invalidates the memoised $&';
"xyz" =~ /y/;
my $a1 = $&; my $a2 = $&;
"pqr" =~ /q/;
print "[$a1][$a2][$&][$`][$']\n";
END

# 32-34: the #680 per-match cost work (memoized p-regex / struct-cached
# scanner / high-water capture clear / in-place @-/@+ element boxes).  Every
# expectation is perl 5.40.3's own output.

# 32. @-/@+ ELEMENTS ARE MAGIC in perl: a saved \$-[0] reads the CURRENT
# match.  The in-place box reuse (%p-at-elem-set) is what makes this true —
# rebuilding with fresh boxes left the saved ref on the stale box (a live
# divergence before #680).  \@- identity must survive matches too.
is run_cl(<<'END'), "elem-ref=2 arr-ref=2\n", 'a saved \\$-[0] reads the CURRENT match (magic elements)';
"ab"=~/(a)/;
my $r=\$-[0]; my $ra=\@-;
"zzb"=~/b/;
print "elem-ref=$$r arr-ref=$$ra[0]\n";
END

# 33. THE HIGH-WATER CLEAR must be invisible: a 0-group SUCCESSFUL match
# clears $1..$N from the previous match (perl does), a FAILED match keeps
# them, and a match with FEWER groups clears the excess.
is run_cl(<<'END'), "a:1undef 4undef\nb:1z\nc:1c 2undef\n", 'capture vars clear per perl across group counts';
"abcd" =~ /(a)(b)(c)(d)/;
"q" =~ /q/;
print "a:", (defined $1 ? "1def" : "1undef"), " ", (defined $4 ? "4def" : "4undef"), "\n";
"z" =~ /(z)/;
"q" =~ /x/;
print "b:1$1\n";
"ab" =~ /(a)(b)/;
"cd" =~ /(c)/;
print "c:1$1 2", (defined $2 ? $2 : "undef"), "\n";
END

# 34. THE MEMO CANNOT CONFLATE: the same pattern TEXT under different
# modifiers is a different op (p-regex keys on the whole source text), and an
# interpolated /$pat/g (p-regex-from-parts, list-keyed in the same table)
# still iterates and terminates.
is run_cl(<<'END'), "mods=01\ninterp-g=2\n", 'regex-op memo keys keep modifiers and interpolation apart';
my $m1 = "ABC" =~ /abc/ ? 1 : 0;
my $m2 = "ABC" =~ /abc/i ? 1 : 0;
print "mods=$m1$m2\n";
my $pat = "b"; my $c = 0;
$c++ while "abcabc" =~ /$pat/g;
print "interp-g=$c\n";
END

# ── #962 / #459: A FAILED MATCH IN LIST CONTEXT IS THE EMPTY LIST ────────────
# perlop: "in list context a failed match returns the empty list".  PCL's
# do-regex-match answered raw NIL there, and raw nil is the runtime's empty
# list to ONE consumer only — %p-flatten-list drops it as an empty-list/hole
# marker.  Every other list consumer reads it as one slot: p-array-fill keeps
# it as an array HOLE and p-flatten-args spreads it as one argument.  So a
# failed match ALONE on the RHS was right (`my @l = (/zzz/)` is 0) and a
# failed match anywhere ELSE in a list contributed a phantom element that
# shifted every value after it.  It now returns %p-empty-list — a zero-length
# vector, the shape the SUCCESS arm and the /g list arm already yield, which
# every consumer splices to nothing with no arm of its own.

# 35. THE ARGUMENT LIST is where it bites hardest: perl hands the callee one
# argument, PCL handed it two.  The capture-BEARING failure is the same bug
# (a captured miss and a capture-less miss are both the empty list), and the
# two successful twins are the negatives that must not move.
is run_cl(<<'END'), "n=1 [d]\nn=2 [1][d]\nn=3 [a][a][d]\nn=1 [d]\n", 'a failed match contributes NO argument (#459)';
sub sh { print "n=", scalar(@_), " [", join("][", map { defined $_ ? $_ : "U" } @_), "]\n" }
$_ = 'aaaccc';
sh(/a*b/, "d");
sh(/a/, "d");
sh(/(a)(a)/, "d");
sh(/(z)(z)/, "d");
END

# 36. THE SHAPE THAT MAKES IT A SILENT WRONG rather than a count: `ok /pat/,
# "desc"` is the Test::More idiom, so on a MISS perl's $_[0] is the
# DESCRIPTION (a true string) and $_[1] is undef — the row reads "ok" with no
# name.  PCL's phantom "" took $_[0] and the description slid into $_[1], so
# the row reported the opposite verdict.  This is #940's residue, isolated.
is run_cl(<<'END'), "ok - U\nok - hit\n", 'a miss does not shift `ok /pat/, "desc"` (#962)';
sub myok { print(($_[0] ? "ok" : "not ok"), " - ", (defined $_[1] ? $_[1] : "U"), "\n") }
$_ = "zzz";
myok /q+/, "miss";
myok /z+/, "hit";
END

# 37. EVERY LIST CONSUMER, because the fix is a VALUE change and each consumer
# has its own walk: array assignment, map/grep/sort, join, push, foreach, hash
# assignment (an odd phantom would have shifted the key/value pairing), a miss
# in the MIDDLE of a literal list, and the array-HOLE question — p-array-fill's
# nil arm is exactly what made the old value a defined-less phantom slot.
is run_cl(<<'END'), "arr=1\nmap=1\ngrep=1\nsort=1\njoin=b\npush=1\neach=1\nhash=k,v\nmid=2:1 2\nhole=D:b\n", 'a failed match splices to nothing in every list consumer';
$_ = "aaa";
my @a = (/zzz/, "b");                 print "arr=", scalar(@a), "\n";
my @m = map { "x" } (/zzz/, "b");     print "map=", scalar(@m), "\n";
my @g = grep { 1 } (/zzz/, "b");      print "grep=", scalar(@g), "\n";
my @s = sort (/zzz/, "b");            print "sort=", scalar(@s), "\n";
print "join=", join("|", /zzz/, "b"), "\n";
my @p; push @p, /zzz/, "b";           print "push=", scalar(@p), "\n";
my $c = 0; foreach my $e (/zzz/, "b") { $c++ }  print "each=$c\n";
my %h = (/zzz/, "k", "v");            print "hash=", join(",", %h), "\n";
my @n = (1, /zzz/, 2);                print "mid=", scalar(@n), ":@n\n";
my @h2 = (/zzz/, "b");                print "hole=", (defined $h2[0] ? "D" : "U"), ":$h2[0]\n";
END

# 38. THE NEIGHBOUR THAT MUST NOT MOVE (#416): the SCALAR answer of a failed
# match is perl's DEFINED "" — not undef, not 0 — and s/// answers the same
# while tr/// answers the count 0.  Only the LIST-context value changed, so
# every row here reads the same before and after (it passes on the base tree,
# which is the point of having it).
is run_cl(<<'END'), "m=<>D\ns=<>D\nt=<0>D\ng=<>D\nif=F not=T\nnum=1\n", 'the scalar answer of a failed match is unchanged (#416)';
my $q = "abc";
my $m = ($q =~ /zzz/);   print "m=<$m>", (defined $m ? "D" : "U"), "\n";
my $s = ($q =~ s/zzz/x/);print "s=<$s>", (defined $s ? "D" : "U"), "\n";
my $t = ($q =~ tr/z/y/); print "t=<$t>", (defined $t ? "D" : "U"), "\n";
my $g = ($q =~ /zzz/g);  print "g=<$g>", (defined $g ? "D" : "U"), "\n";
print "if=", ($q =~ /zzz/ ? "T" : "F"), " not=", ($q !~ /zzz/ ? "T" : "F"), "\n";
print "num=", (($q =~ /zzz/) + 1), "\n";
END

# 39. THE OTHER LIST-CONTEXT ARMS and the two consumers that read the value as
# a COUNT: /g in list context (which already yielded an empty vector, so it is
# the shape the no-/g arm was taught), the `() = ` count, a list assignment in
# BOOLEAN position (the count must stay 0 = false), the `my ($x) = $s =~ /…/`
# loop idiom, and a failed match RETURNED from a sub in list context.
is run_cl(<<'END'), "gmiss=1\nghit=3:1 2 b\ncount0=0\nbool=FT\nloop=2/1\nret=1\n", 'count, boolean and return consumers of an empty match list';
$_ = "a1b2";
my @c = (/zzz/g, "b");                 print "gmiss=", scalar(@c), "\n";
my @d = (/(\d)/g, "b");                print "ghit=", scalar(@d), ":@d\n";
my $n = (() = /zzz/);                  print "count0=$n\n";
print "bool=", ((my ($k) = /zzz/) ? "T" : "F"), ((my ($j) = /a/) ? "T" : "F"), "\n";
my @src = ("a1", "bb", "c2");
my $i = 0; my $u = 0;
for my $t (@src) { my ($z) = $t =~ /(\d)/; defined $z ? $i++ : $u++ }
print "loop=$i/$u\n";
sub sub_ret { my $x = shift; $x =~ /zzz/ }
my @r = (sub_ret("q"), "b");           print "ret=", scalar(@r), "\n";
END

# ── THE MATCH RECORD (task #1804) ──────────────────────────────────────────
# $+, $^N, %+, %-, @-, @+ and @{^CAPTURE} are no longer written at the match:
# they are built from a per-match RECORD the first time one of them is READ.
# Every row below is a shape that laziness could get wrong, probed against
# perl 5.40.3 first (scratch/s473v/probe/match-vars*.pl of the s473v worktree).

# 40. Captures and named captures PERSIST across a failed match, and a later
# match with FEWER groups clears only what it does not set (perl's
# clear-to-count rule).  PCL used to clrhash %+/%- on every ATTEMPT, which is
# not what perl does.
is run_cl(<<'END'), "p=ab k=2 f=a\nc=undef\n", 'captures and %+ persist across a failed match';
"ab" =~ /(?<f>a)(?<s>b)/;
"zz" =~ /(q)/;
print "p=$1$2 k=", scalar(keys %+), " f=$+{f}\n";
"ab" =~ /(a)(b)/;
"a"  =~ /(a)/;
print "c=", (defined $2 ? "def" : "undef"), "\n";
END

# 41. @- and @+ are SIZED DIFFERENTLY and perl means it (task #417): @- stops
# after the last participating group, @+ runs to the group count.
is run_cl(<<'END'), "m=1 p=3 s=0 e=1 g1=0\nn=0 0 1 2\n", '@-/@+ sizes and offsets';
"ab" =~ /(a)(x)?(y)?/;
print "m=$#- p=$#+ s=$-[0] e=$+[0] g1=$-[1]\n";
"abc" =~ /b/;
print "n=$#- $#+ $-[0] $+[0]\n";
END

# 42. perl's @-/@+ elements are MAGIC: a saved \$-[0] reads the CURRENT match.
# This is what stops the arrays being materialised as plain values.
is run_cl(<<'END'), "before=2 after=4 now=4\n", 'a saved \$-[0] reads the current match';
"hello" =~ /l/;
my $r = \$-[0];
my $before = $$r;
"xxhello" =~ /ll/;
print "before=$before after=$$r now=$-[0]\n";
END

# 43. ... but a COPY of @- copies VALUES, not the magic.
is run_cl(<<'END'), "copy=2 now=4\n", 'my @c = @- copies values, not the magic';
"hello" =~ /ll/;
my @c = @-;
"xxhello" =~ /l/;
print "copy=@c now=$-[0]\n";
END

# 44. A write through an offset element is perl's read-only death.
is run_cl(<<'END'), "w=died v=1\n", 'a write through $-[0] dies as perl does';
"abc" =~ /b/;
my $ok = eval { $-[0] = 5; 1 };
print "w=", ($ok ? "allowed" : "died"), " v=$-[0]\n";
END

# 45. $+ is the highest-numbered PARTICIPATING group; $^N the one whose
# closing paren is rightmost.
is run_cl(<<'END'), "plus=c n=c m=3 p=3\n", '$+ and $^N with a non-participating group';
"ac" =~ /(a)(b)?(c)/;
print "plus=$+ n=$^N m=$#- p=$#+\n";
END

# 46. @{^CAPTURE} is truncated after the last participating group, and a
# later 0-group match empties it.
# (The reads are spelled in CODE, not interpolated: `"${^CAPTURE}[0]"` inside a
# string is `${^CAPTURE}` followed by a literal `[0]` in PERL TOO — probed —
# so an interpolated spelling would assert perl's tokenizer, not this state.)
is run_cl(<<'END'), "n=2 a=a b=b\nafter=0 d1=undef\n", '@{^CAPTURE} truncation and reset';
"ab" =~ /(a)(b)(z)?/;
print "n=", scalar(@{^CAPTURE}), " a=", ${^CAPTURE}[0], " b=", ${^CAPTURE}[1], "\n";
"zz" =~ /z/;
print "after=", scalar(@{^CAPTURE}), " d1=", (defined $1 ? "def" : "undef"), "\n";
END

# 47. %- keeps EVERY buffer with a given name.
is run_cl(<<'END'), "b=xy n=2\n", '%- buffers for two same-named groups';
"xy" =~ /(?<p>x)(?<p>y)/;
print "b=$-{p}[0]$-{p}[1] n=", scalar(@{$-{p}}), "\n";
END

# 48. The SYMBOLIC-reference spellings reach the same state (the derived names
# hold no value in their symbol, so `boundp` cannot answer for them — the
# ${"&"} mechanism of task #477, widened).
is run_cl(<<'END'), "m=3 p=3 d=b nm=a\n", 'symref spellings of the derived match names';
no strict 'refs';
"ab" =~ /(?<n>a)(b)/;
print "m=", scalar(@{"-"}), " p=", scalar(@{"+"}),
      " d=", ${"+"}, " nm=", ${"+"}{n}, "\n";
END

# 49. Before ANY match in the process, every derived name reads empty.
is run_cl(<<'END'), "m=-1 p=-1 a=0 b=0 d=undef n=undef k=0 c=0\n", 'the derived names before any match';
print "m=$#- p=$#+ a=", scalar(@-), " b=", scalar(@+),
      " d=", (defined $+ ? "def" : "undef"),
      " n=", (defined $^N ? "def" : "undef"),
      " k=", scalar(keys %+), " c=", scalar(@{^CAPTURE}), "\n";
END

# 50. THE SAME RULE FOR THE OTHER MAGIC SCALAR: pushing $. records the line
# number AT THE PUSH, not the current one (task #683, filed at #477 and fixed
# with the record: an array store of a magic-cell box stores its VALUE).
is run_cl(<<'END'), "1 2 3\n", 'push @a, $. records each line number (#683)';
my $f = "/tmp/pcl-s473v-dot-$$.txt";
open(my $w, ">", $f) or die "w: $!";
print $w "a\nb\nc\n";
close $w;
open(my $fh, "<", $f) or die "r: $!";
my @l;
while (my $x = <$fh>) { push @l, $. }
close $fh;
unlink $f;
print "@l\n";
END

# 51. #683's other half (s543n): an EXPLICIT close resets THAT handle's line
# count (doio.c do_close: IoLINES = 0), open or already closed -- `$.` reads 0
# when the closed handle was the last read, and another handle's close leaves
# it alone; a REOPEN without close keeps counting (perl's implicit close does
# not reset); `close ARGV if eof` (#2684) is the control.  Probed 5.40.3;
# the base printed `a 3 3`, `b 2 1 1 1`, `c 2 1 1`.
is run_cl(<<'END'), "a 0 0\nb 2 1 1 0\nc 2 3 0\nd 1 2 3 4 1 2 3 4\n", 'close resets $. for its handle; a reopen keeps counting (#683)';
my $f = "/tmp/pcl-s543n-dot-$$.txt";
open(my $w, ">", $f) or die; print $w "a\nb\nc\nd\n"; close $w;
open(my $fh, "<", $f) or die; while (my $l = <$fh>) { last if $. >= 3 } close $fh;
my $x = $.; my $y = $.; print "a $x $y\n";
open(my $g, "<", $f) or die; <$g>; <$g>; my @r = ($.);
open(my $h, "<", $f) or die; <$h>; push @r, $.; close $g; push @r, $.; close $h; push @r, $.; print "b @r\n";
open(FH, "<", $f) or die; <FH>; <FH>; open(FH, "<", $f) or die; @r = ($.); <FH>; push @r, $.; close FH; push @r, $.; print "c @r\n";
@ARGV = ($f, $f); @r = (); while (<>) { push @r, $.; close ARGV if eof } print "d @r\n";
unlink $f;
END

# 52. #932's sub half (s543t, found again as #2560: Math::BigRat->new("49/4")
# built its denominator from Math::BigFloat::new's own $2 and answered 1):
# the capture variables are DYNAMICALLY SCOPED to the sub frame -- a called
# sub's matches leave the caller's $1 $2 $& @- %+ as they were, the callee's
# `return $1' is its own capture, nested frames each get theirs back, and an
# anonymous sub is a frame too.  Probed 5.40.3; the base printed
# `in:49 no 49  49 [0 0]` / `kv g:g f:gh | gh ` / `7 7` / `e e`.
is run_cl(<<'END'), "in:49 in:4 49 4 49/4 [0 0 3]\nkv g:g f:ef | ab a\nx1 y2\ne cd\n", 'a called sub\'s match does not reach the caller\'s capture variables (#932, #2560)';
sub inner { my $x = shift; $x =~ /^(\d+)$/ or return "no"; return "in:$1" }
sub ret1 { "kq" =~ /(k)(q)/; return $1 }
sub tail2 { "uv" =~ /(u)(v)/; $2 }
sub g2 { "gh" =~ /(g)(h)/; "g:$1" }
sub f2 { "ef" =~ /(e)(f)/; my $in = g2(); "$in f:$1$2" }
if ("49/4" =~ m|^(\S+)/(\S+)$|) { my $a = inner($1); my $b = inner($2); print "$a $b $1 $2 $& [@-]\n" }
if ("ab" =~ /(?<first>a)(b)/) { print ret1(), tail2(), " ", f2(), " | $1$2 $+{first}\n" }
my @w; my $str = "x1y2"; while ($str =~ /(\w)(\d)/g) { inner("7"); push @w, "$1$2" } print "@w\n";
if ("cd" =~ /(c)(d)/) { my $r = sub { "ee" =~ /(e)/; $1 }->(); print "$r $1$2\n" }
END

# 53-54. /p, ${^MATCH}, ${^PREMATCH}, ${^POSTMATCH} (#1718): what $& $` $' hold
# when the last successful match was of a /p regex -- the operation's own /p,
# its qr's, an inline `(?p)' -- and undef after a match without one; the p is
# part of a qr's text.  Probed 5.40.3.  Mojolicious routes by ${^POSTMATCH}.
# The base answered undef everywhere and died on `(?p)'.
is run_cl(<<'END'), <<'EXP', '/p sets ${^MATCH} and its siblings, a match without /p undefines them (#1718)';
sub s3 { join "|", map { defined $_ ? "<$_>" : "undef" } ${^PREMATCH}, ${^MATCH}, ${^POSTMATCH} }
my $q=qr/b/p; "abc"=~$q; print "1 ",s3(),"\n"; "abc"=~/$q/; print "2 ",s3(),"\n"; "abc"=~/a$q/; print "3 ",s3(),"\n"; "abc"=~/x|c/; print "4 ",s3(),"\n";
my $n=qr/b/; "abc"=~/$n/p; print "5 ",s3(),"\n"; "abc"=~/$n/; print "6 ",s3(),"\n"; "abc"=~/(?p)b/; print "7 ",s3(),"\n"; "abc"=~/(?p:b)/; print "8 ",s3(),"\n";
"abc"=~/(?pi)B/; print "9 ",s3(),"\n"; "a(?pb"=~/\(\?p/; print "10 ",s3(),"\n"; my $x="abc"; $x=~s/$q/Z/; print "11 $x ",s3(),"\n"; $x="abc"; $x=~s/$n/Z/p; print "12 $x ",s3(),"\n";
"abc"=~/(b)/p; print "13 $^N $+ ",s3(),"\n"; { "xyz"=~/y/; print "14 ",s3(),"\n"; } print "15 ",s3(),"\n"; $x="aXbXc"; my @p; push @p, s3() while $x=~/X/gp; print "16 @p\n";
print "17 ", join(",", "a1b2"=~/(\d)/gp), " ", s3(), "\n"; my $u="h\x{e9}\x{263a}llo"; $u=~/\x{263a}/p; print "18 ", length(${^PREMATCH}), ord(${^MATCH}), " ${^POSTMATCH}\n";
my $t="12abc34"; if ($t=~/[a-z]+/p) { my ($a,$b,$c)=(${^PREMATCH},${^MATCH},${^POSTMATCH}); $t="new"; print "19 $a $b $c ", s3(), "\n"; }
print "20 ", eval q{ "evl"=~/v/p; s3() }, "\n"; my $v="f"; "f(x)"=~/\Q$v\E\(/p; print "21 ",s3(),"\n"; "aab" =~ m{a+}xpms; print "22 ",s3(),"\n"; print "23 ", ("abc" =~ /B/pi ? "${^MATCH}" : ""), length ${^PREMATCH}, "\n";
"" =~ /^$/p; print "24 ",s3(),"\n"; my %h=(m=>${^MATCH}//'u'); print "25 [$h{m}]\n"; $x="aaa"; my $k=0; $x=~s/a/$k++ ? "${^PREMATCH}" : "b"/gep; print "26 $x\n"; my $y=($x="qrs")=~s/r/-/rp; print "27 $y ",s3(),"\n";
END
1 <a>|<b>|<c>
2 <a>|<b>|<c>
3 <>|<ab>|<c>
4 undef|undef|undef
5 <a>|<b>|<c>
6 undef|undef|undef
7 <a>|<b>|<c>
8 <a>|<b>|<c>
9 <a>|<b>|<c>
10 undef|undef|undef
11 aZc <a>|<b>|<c>
12 aZc <a>|<b>|<c>
13 b b <a>|<b>|<c>
14 undef|undef|undef
15 <a>|<b>|<c>
16 <a>|<X>|<bXc> <aXb>|<X>|<c>
17 1,2 <a1b>|<2>|<>
18 29786 llo
19 12 abc 34 <12>|<abc>|<34>
20 <e>|<v>|<l>
21 <>|<f(>|<x)>
22 <>|<aa>|<b>
23 b1
24 <>|<>|<>
25 []
26 baaa
27 q-s <q>|<r>|<s>
EXP
is run_cl(<<'END'), <<'EXP', 'the /p of a qr is in its text; ${^MATCH} follows the scope, the frame and local (#1718)';
my $re = qr/^/ps; my $j = "/j"; my @c = $j =~ $re; print "post=[${^POSTMATCH}] $re ", qr/a/p, " ", qr/a/pix, " ", qr/a/i, " ", qr/a/up, "\n";
"012-345" =~ /345/p; "zz" =~ /y/p; print "kept ${^PREMATCH}${^MATCH}.\n"; "outer" =~ /ut/p; { "in" =~ /n/p; print "in ${^MATCH}\n" } print "out ${^MATCH}\n";
print "used ", ("xutx" =~ /x${^MATCH}x/ ? "y" : "n"), "\n"; "q1" =~ /\d/p; { local ${^MATCH}; } print "after local ${^MATCH}\n";
sub inner { "deep" =~ /ee/p; ${^MATCH} } "top" =~ /o/p; print "frames ", inner(), " ${^MATCH}\n"; print "ref ${ \(${^MATCH}) } @{[ ${^PREMATCH} . 'x' ]}\n";
END
post=[/j] (?^ps:^) (?^p:a) (?^pix:a) (?^i:a) (?^up:a)
kept 012-345.
in n
out ut
used y
after local 1
frames ee o
ref o tx
EXP
