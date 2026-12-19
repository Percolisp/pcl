#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# posix-01.t — task #1997 (which folds #1613).
#
# `lib/POSIX.pm` was a 45-name stub with an EMPTY @EXPORT, so the two
# commonest spellings both failed: `use POSIX; floor(3.7)` died "Undefined
# subroutine &main::floor" and `use POSIX qw(strftime)` died AT THE IMPORT.
# It is now plain Perl (rule 9a) with perl's own default export list
# restricted to what it implements.
#
# perl is the ORACLE for every row: the expectation is what perl printed.
# The four RISKS the task named are rows here — a user sub of the same name
# in BOTH orders, builtin-named names staying out of @EXPORT, the warm cost
# of `use POSIX;` (measured 13 ms over a bare program with `pcl`, not
# asserted here), and a bareword constant parsing as a TERM (`INT_MAX - 1`
# was `INT_MAX(-1)` and swallowed the rest of the argument list until POSIX
# left `_extract_module_prototypes`'s skip list).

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

plan tests => 25;

sub write_pl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    return $pl_file;
}

sub run_cl {
    my ($code) = @_;
    my $cl_code = PCLCore::transpile("$pl2cl " . write_pl($code));
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;
    my $output = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $output =~ s/^;.*\n//gm;
    $output =~ s/^PCL Runtime loaded\n//gm;
    $output =~ s/^\s*\n//gm;
    return $output;
}

# perl is the oracle: its stdout IS the expectation.
sub both_agree {
    my ($code, $desc) = @_;
    my $perl = `perl @{[ write_pl($code) ]} 2>/dev/null`;
    my $pcl  = run_cl($code);
    is($pcl, $perl, "$desc (perl: " . ($perl =~ s/\n/\\n/gr) . ")");
}

# ---- the two spellings that failed outright -----------------------------

both_agree('use POSIX; print floor(3.7), " ", ceil(3.2), " ", floor(-3.7), " ", ceil(-3.2), "\n";',
           'bare `use POSIX;` default-exports floor/ceil');

both_agree('use POSIX qw(strftime); print strftime("%Y-%m-%d", 0, 0, 0, 1, 0, 70), "\n";',
           '`use POSIX qw(strftime)` imports instead of dying at the import');

# ---- strftime, the most-used name after the constants -------------------

both_agree('use POSIX; print strftime("%Y-%m-%d %H:%M:%S", 5, 4, 3, 2, 0, 100), "\n";',
           'strftime over the everyday conversions');

both_agree('use POSIX; print strftime("%a %b %e %j %F %T %u %w %C %y %I %p", 0, 30, 14, 25, 11, 99), "\n";',
           '... and over %a %b %e %j %F %T %u %w %C %y %I %p');

both_agree('use POSIX; print strftime("%Y-%m-%d", 0, 0, 0, 32, 0, 100), "\n";',
           'an out-of-range field is MKTIME-NORMALISED, not an error');

both_agree('use POSIX; print strftime("%G-W%V|%U|%W", 0, 0, 12, 1, 0, 105), "\n";',
           '... and the ISO week / week-number conversions');

# s545c (#5886): the ISO week is the week of its THURSDAY.  The late-December
# days of a 53-week year (2004, 2009, 2015, 2026) and the first days of a year
# that starts on a Thursday (2004-01-01 .. 04) were one week short; the year
# turns over (2018-12-31 is 2019-W01, 2021-01-03 is 2020-W53).
# INVERSE: main bd11b41e printed W52 / 2003-W52 / 2008-W52 on those dates.
both_agree('use POSIX; print join(" ", map { strftime("%G-W%V-%u %g", 0, 0, 12, @$_) }'
         . ' [28, 11, 104], [31, 11, 104], [1, 0, 105], [1, 0, 104], [4, 0, 104], [31, 11, 109], [1, 0, 109],'
         . ' [31, 11, 115], [31, 11, 118], [3, 0, 121], [28, 11, 126], [31, 11, 100], [1, 0, 100]), "\n";',
           'strftime %G / %V / %g: a 53-week year and a Thursday new year (#5886)');

both_agree('use POSIX; my $t = mktime(0, 0, 12, 1, 6, 100);'
           . ' my @l = localtime($t); print "$l[3] $l[4] $l[5]\n";',
           'mktime round-trips through localtime');

both_agree('use POSIX; print asctime(0, 0, 12, 1, 6, 100);',
           'asctime prints the wday it was GIVEN (0 when omitted), as perl does');

# ---- the W* macros on a real status word --------------------------------

both_agree('use POSIX qw(:sys_wait_h); system("sh", "-c", "exit 3");'
           . ' printf "%d %d %d\n", WIFEXITED($?) ? 1 : 0, WEXITSTATUS($?), WIFSIGNALED($?) ? 1 : 0;',
           'the :sys_wait_h macros on a real `system` status');

# ---- strtol/strtod answer TWO values ------------------------------------

both_agree('use POSIX; print join(",", strtol("  0x1f junk", 16)), "|", join(",", strtol("42abc")),'
           . ' "|", join(",", strtol("zz")), "\n";',
           'strtol takes a BASE and reports the unparsed length (the stub said 0)');

both_agree('use POSIX; print join(",", strtod("3.25e2xyz")), "|", join(",", strtod("nope")), "\n";',
           'strtod likewise');

# ---- the four risks -----------------------------------------------------

both_agree('package A1; use POSIX; sub floor { "mine:$_[0]" } print floor(3.7), "\n";',
           'RISK 1a: a user sub defined AFTER the use wins (perl warns and redefines)');

both_agree('package A2; sub floor { "mine:$_[0]" } use POSIX; print A2::floor(3.7), "\n";',
           'RISK 1b: ... and in the other order POSIX wins, as perl says');

both_agree('use POSIX; print abs(-4), " ", int(log(exp(1))), " ", sleep(0), "\n";',
           'RISK 2: builtin-named names are NOT default-exported, so abs/log/sleep stay core');

both_agree('use POSIX; print +(INT_MAX > 0 ? "pos" : "neg"), " ", INT_MAX - 1, " ", EXIT_FAILURE + 1, "\n";',
           'RISK 4: a bareword constant is a TERM (was INT_MAX(-1), swallowing the list)');

# ---- an unimplemented name stays LOUD -----------------------------------

both_agree('use POSIX; my $ok = eval { POSIX::sigprocmask(0); 1 };'
           . ' my $ok2 = eval "use POSIX qw(nosuchname); 1";'
           . ' print +($ok ? "silent" : "loud"), " ", ($ok2 ? "silent" : "loud"), "\n";',
           'an unimplemented name is LOUD at the call AND at the import');

# ---- #4169: the legacy tag spelling without its colon -------------------
# perl's POSIX::import rewrites `foo_h` to `:foo_h` (t/run/locale.t does
# `POSIX->import("locale_h")`, and skipped the whole file when it failed).
both_agree('eval { require POSIX; POSIX->import("locale_h") }; print "err=[$@] ", LC_ALL() + 0, "\n";'
           . ' package Q; use POSIX qw(sys_wait_h); print +(defined &Q::WNOHANG ? 1 : 0), "\n";',
           'POSIX->import("locale_h"): the colon-less tag spelling imports the tag (#4169)');

# ---- s540e, task #4991: strftime normalises by ARITHMETIC ------------------
# The fields are broken down from their epoch value as if UTC (perl's
# mini_mktime: no time zone), so only %z / %Z / %s read the zone, once a call.
# Until s540e the fields came out of localtime(mktime(...)), which SHIFTED a
# time inside a DST gap by the gap: 03:30 on Europe/Bucharest's spring-forward
# morning printed 04:30 (perl: 03:30).  Both runs get TZ=Europe/Bucharest from
# the environment; the gap row fails on the s540e base.
{
    local $ENV{TZ} = 'Europe/Bucharest';
    both_agree('use POSIX; print join("|", map { strftime("%F %T %a %j %U %V %G", @$_) }'
             . ' [30, 30, 3, 31, 2, 124], [0, 0, 3, 31, 2, 124], [59, 59, 2, 31, 2, 124], [30, 30, 3, 27, 9, 124]), "\n";',
               'strftime does not shift a time in a DST gap (perl: mini_mktime normalisation)');
    both_agree('use POSIX; print strftime("[%z] [%s] %d %e %k %l %I %M %S %D %R %r %T", 5, 4, 3, 2, 0, 100, -1, -1, 0),'
             . ' "|", strftime("no conversions %% here %n%t", 0, 0, 0, 1, 0, 70), "|", strftime("%Y", 0, 0, 0, 1, -13, 100), "\n";',
               'strftime: the zone letters, the padded fields, literals only, a month out of range');
}

# ---- s543z, task #5506: perl 5.40.3's whole export list --------------------
# `use POSIX qw(getenv INFINITY)` died at the import ("not exported"): the shim
# held 191 of perl's 766 names.  Every name is now implemented or listed in
# docs/not-supported.md ns-posix.  The env row SETS what it reads (no row reads
# the environment).  glibc's isinf answers -1 for -Inf (probed 5.40.3).
both_agree('use POSIX qw(getenv INFINITY NAN); $ENV{PCL_S543Z_ROW} = "v";'
           . ' print getenv("PCL_S543Z_ROW"), " "; delete $ENV{PCL_S543Z_ROW};'
           . ' print defined(getenv("PCL_S543Z_ROW")) ? "set" : "unset", " ", INFINITY > 1e308 ? "inf" : "finite",'
           . ' " ", -INFINITY, " ", INFINITY - 1, " ", (NAN == NAN ? "eq" : "ne"), "\n";',
           '#5506: getenv reads %ENV as written; INFINITY / NAN are () terms');

# The math functions are libm's own (builtin::libm): a Perl formula missed the
# last bit -- log10(1000) was 2.9999999999999996, nearbyint / remainder rounded
# half AWAY from zero, fmod(1e17 + 2, 3) lost the remainder, copysign ignored -0.0.
both_agree('use POSIX (); my @f = POSIX::frexp(48); my $e = POSIX::frexp(48);'
           . ' print join(" ", POSIX::log10(1000) == 3 ? "exact" : "inexact", POSIX::nearbyint(2.5), POSIX::remainder(5, 2),'
           . ' POSIX::fmod(1e17 + 2, 3), POSIX::expm1(1e-10) > 0 ? "pos" : "zero", POSIX::copysign(3, -0.0), POSIX::fmax(9**9**9 - 9**9**9, 1),'
           . ' "@f", $e, join(",", POSIX::modf(-3.25)), POSIX::ldexp(0.75, 4), POSIX::lrint(2.5), POSIX::ilogb(8), POSIX::signbit(-0.0),'
           . ' POSIX::fpclassify(1e-310) == POSIX::FP_SUBNORMAL ? "sub" : "no", POSIX::isinf(-9**9**9), POSIX::tgamma(5)), "\n";'
           . ' printf "%.12f %.12f %.12f %s\n", POSIX::erf(0.5), POSIX::jn(2, 1.5), POSIX::acosh(2), POSIX::log10(0);',
           '#5506: the C99 math functions answer libm\'s bits, the out-parameter ones a list or their last value');

both_agree('local $SIG{__WARN__} = sub {}; my $i = eval "use POSIX qw(strcpy); 1" ? "imported" : $@ =~ /^Unimplemented: POSIX::strcpy\(\)/ ? "refused" : "other";'
           . ' my $c = eval { POSIX::strlen("x"); 1 } ? "ran" : $@ =~ /^Unimplemented: POSIX::strlen\(\): C-specific: use length instead/ ? "refused" : "other";'
           . ' my $m = eval { POSIX::ARG_MAX(); 1 } ? "ran" : $@ =~ /^Your vendor has not defined POSIX macro ARG_MAX, used/ ? "undefined" : "other";'
           . ' my $u = eval { POSIX::acos(1, 2); 1 } ? "ran" : $@ =~ /^Usage: POSIX::acos\(x\)/ ? "usage" : "other";'
           . ' print "$i $c $m $u\n";',
           '#5506: perl\'s C-specific names are refused at the import and the call, an undefined macro at the call, a wrong count is a usage error');

both_agree('use POSIX; print join(" ", abs(-3), sqrt(16), INT_MAX - 1, EOF + 1, SIGRTMIN + 0, FLT_RADIX + 1, B9600 - 1,'
           . ' ECONNREFUSED + 0, FP_ZERO + 1, M_SQRT1_2 * 2 > 1.41 ? 1 : 0), "|", floor(2.5), ceil(-2.5), "\n";',
           '#5506: a bare `use POSIX;` imports perl\'s @EXPORT -- constants are TERMS, the builtins stay the builtins');

# s552d (#6646): POSIX::dup2 is real -- dup2(2) over builtin::dup2.  A handle
# PCL holds on the target descriptor reads / writes the new file (its buffered
# text too), STDOUT redirected by it carries our prints and a child's, and the
# return is perl's SysRet (FD2, "0 but true" for 0, undef + $!).  Main died at
# the import ("dup2" is not exported by the POSIX module).
both_agree('use POSIX qw(dup2); use File::Temp qw(tempdir); my $t = tempdir(CLEANUP => 1);'
           . ' sub put { open my $w, ">", "$t/$_[0]" or die; print $w $_[1]; close $w }'
           . ' sub slurp { open my $h, "<", "$t/$_[0]" or die; local $/; my $c = <$h>; $c =~ s/\n/|/g; $c }'
           . ' put("a", "A1\nA2\n"); put("b", "B1\nB2\nB3\n");'
           . ' open my $A, "<", "$t/a" or die; open my $B, "<", "$t/b" or die;'
           . ' my $r = dup2(fileno($B), fileno($A)); my $l = <$A>; print "ret ", ($r == fileno($A) ? "fd2" : $r), " A reads $l";'
           . ' open my $X, ">", "$t/x" or die; open my $Y, ">", "$t/y" or die; print $X "before\n";'
           . ' dup2(fileno($Y), fileno($X)) or die; print $X "via-X\n"; close $X; print $Y "via-Y\n"; close $Y;'
           . ' print "x=[", slurp("x"), "] y=[", slurp("y"), "]\n";'
           . ' open my $S, ">", "$t/s" or die; open my $saved, ">&", \*STDOUT or die; $| = 1;'
           . ' dup2(fileno($S), 1) or die; print "into-file\n"; system("echo from-child"); dup2(fileno($saved), 1) or die;'
           . ' print "s=[", slurp("s"), "]\n";'
           . ' my $bad = dup2(99, 9); print "bad ", (defined $bad ? $bad : "undef"), " ", ($!{EBADF} ? "EBADF" : 0 + $!), "\n";'
           . ' print "usage ", (eval { dup2(1); 1 } ? "lived" : ($@ =~ /^Usage: POSIX::dup2\(fd1, fd2\)/ ? "usage" : "other")), "\n";'
           . ' open my $in0, "<&", \*STDIN or die; open my $D, "<", "$t/a" or die;'
           . ' my $r0 = dup2(fileno($D), 0); my $l0 = <STDIN>; print "to-0 [$r0] $l0"; dup2(fileno($in0), 0);',
           '#6646: POSIX::dup2 onto descriptors PCL handles hold: read, write, STDOUT + a child, the SysRet shape');
