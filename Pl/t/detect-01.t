#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# detect-01.t -- task #2610: the DETECTOR (s513d an instrument, s514d the FLAG).
#
# perl parses a statement after the one before it has RUN, so a sub or a
# prototype that BEGIN-time code installs changes how LATER statements parse;
# PCL parsed the whole unit before anything ran.  The compiler writes into
# every program and module unit (s514d; s513d: only under PCL_DETECT_TABLE) how it read each bareword call name (and marks
# each BEGIN / `use`); under PCL_DETECT_LOG the runtime writes one line per
# install that disagrees with a call site below it:
#   unit  name  install-line  install-kind  call-line  assumed-kind  installed-prototype
# That LOG mode (PCL_DETECT_LOG, or PCL_DETECT=log) is the measurement: the
# rows below check that the programs' own output is untouched.  The s514d rows
# at the end are the production FLAG (USER ruling, DECIDED ## s513): one stderr
# line per site per process under PCL_DETECT=announce (the default; OFF from
# 2026-10-11 until #3184 + #3206 closed, announce again since s516a), PCL_DETECT=die dies trappably,
# PCL_DETECT=off is silent, the harmless nullary-constant shape is never
# announced, and a string eval carries no table.
#
# The three shapes are the family's named examples: brian d foy's conditional
# glob assignment in BEGIN, merlyn's `BEGIN { eval "sub zany ();" }`, and
# Scalar::Util::set_prototype in BEGIN (#2610's own reproducer).  No 5.40
# syntax: CI's perl is 5.38.

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempfile tempdir);
use FindBin qw($RealBin);
use lib $RealBin;
use PCLCore;

my $project_root = "$RealBin/../..";
my $pl2cl        = "$project_root/pl2cl";
my $runtime      = "$project_root/cl/pcl-runtime.lisp";
my @sbcl_rt = PCLCore::sbcl_prefix($runtime);

plan skip_all => "pl2cl not found" unless -x $pl2cl;
plan skip_all => "sbcl not found"  unless `which sbcl 2>/dev/null`;

plan tests => 49;

# The instrument's emission must never reach the shared module cache.
my $cache = tempdir(CLEANUP => 1);
chmod 0700, $cache;

sub write_pl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    return $pl_file;
}

# Transpile and run with the detector ON; return (stdout, [log lines]).
sub detect_run {
    my ($code) = @_;
    my $pl = write_pl($code);
    my ($lfh, $log) = tempfile(SUFFIX => '.log', UNLINK => 1);
    close $lfh;
    unlink $log;
    local $ENV{PCL_CACHE_DIR}    = $cache;
    local $ENV{PCL_DETECT_TABLE} = 1;
    local $ENV{PCL_DETECT_LOG}   = $log;
    local $ENV{PCL_DETECT}       = 'log';   # robust to a PCL_DETECT in the caller's environment
    my $cl = PCLCore::transpile("$pl2cl $pl");
    my ($cfh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cfh $cl;
    close $cfh;
    my $out = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $out =~ s/^;.*\n//gm;
    $out =~ s/^PCL Runtime loaded\n//gm;
    my @lines;
    if (open my $lh, '<', $log) { @lines = <$lh>; chomp @lines }
    s/\A[^\t]*\t// for @lines;       # the unit is a temp file name
    return ($out, \@lines);
}

my $FOY = <<'PL';
BEGIN {
  my $subname = 'do_it';
  no strict 'refs';
  *{$subname} = (time > 0) ? sub ($) { "A: $_[0]" } : sub ($$) { "B: $_[0] \U$_[1]" };
}
print do_it('a', 'b'), "\n";
PL

my ($out, $log) = detect_run($FOY);
is($out, "A: a\n", 'foy: the program output is untouched (the wrong parse still runs)');
is_deeply($log, ["main::do_it\t5\tglob\t6\tunknown\t(\$)"],
          'foy: a conditional glob assignment in BEGIN is ONE event, at the call below it');

my $MERLYN = <<'PL';
BEGIN { eval((time > 0) ? "sub zany ();" : "sub zany (\@);") }
sub zany { 42 }
print zany + 1, "\n";
PL

($out, $log) = detect_run($MERLYN);
is($out, "42", 'merlyn: the program output is untouched');
# s551a (the facts of one name in source order, ir-spec 5.2 / 9.3c): the named
# definition on line 2 comes AFTER the install and redefines the sub, prototype
# included ("Prototype mismatch: sub main::zany () vs none"), so perl too calls
# `zany + 1, "\n"` with the list and prints 42 -- the parse is RIGHT and the
# event this row asserted until s551a was a false one.  FAILS on e02c741e (one
# `declare ... list-call ()` line).
is_deeply($log, [],
          'merlyn: the definition below the eval-made declaration decides the call (perl 42): no event');

# ... and the event is still there where the parse IS wrong: a call BETWEEN
# the eval-made `()` declaration and the definition (perl 43, PCL 42).
my $MERLYN2 = <<'PL';
BEGIN { eval((time > 0) ? "sub zany ();" : "sub zany (\@);") }
print zany + 1, "\n";
sub zany { 42 }
PL
($out, $log) = detect_run($MERLYN2);
is_deeply($log, ["main::zany\t1\tdeclare\t2\tlist-call\t()"],
          'merlyn: an eval-made forward declaration in BEGIN is ONE event at a call above the definition');

# s551e (#6503): the same declaration as a LITERAL eval text is read by the
# parse (Pl::Parser::eval_text_sub_facts), so the call between it and the
# definition is perl's `zany() + 1` (43) and no event; what the parse cannot
# read still is one: a COMPUTED name, and two if/else arms that disagree on
# the prototype (the arm that ran decides in perl).  FAILS on 143bb968 (42,
# and a third event, zany's `declare ... list-call ()`).
my $EVALSUB = <<'PL';
BEGIN { eval "sub zany ();" }
print zany + 1, "\n";
sub zany { 42 }
BEGIN { my $n = "dyn"; eval "sub $n () { 8 }" }
my $d = dyn + 1; print "$d\n";
BEGIN { if (time > 0) { eval "sub arm () { 1 }" } else { eval 'sub arm ($) { 0 }' } }
my @a = (arm + 1, "x"); print "@a\n";
PL
($out, $log) = detect_run($EVALSUB);
like($out, qr/\A43\n/, 'a literal eval text\'s forward declaration in BEGIN is read: zany() + 1 (perl 43)');
is_deeply($log, ["main::dyn\t4\tsub\t5\tunknown-args\t()", "main::arm\t6\tsub\t7\tproto:\$\t()"],
          'an eval text with a computed name, and disagreeing arms, are still ONE event each');

my $SETP = <<'PL';
sub sp { scalar(@_) }
my @l = (1, 2, 3);
BEGIN { require Scalar::Util; Scalar::Util::set_prototype(\&sp, q($$)); }
print "c ", sp(@l, 5), "\n";
PL

($out, $log) = detect_run($SETP);
is($out, "c 4\n", 'set_prototype: the program output is untouched');
is_deeply($log, ["main::sp\t3\tset-prototype\t4\tlist-call\t(\$\$)"],
          'set_prototype in BEGIN is ONE event, at the call below it');

my $PLAIN = <<'PL';
use Scalar::Util qw(blessed);
sub f ($) { "f:$_[0]" }
BEGIN { *g = sub ($) { "g:$_[0]" } }
my $o = bless {}, 'K';
print f(1), g(2), (blessed $o), "\n";
PL

($out, $log) = detect_run($PLAIN);
is($out, "f:1g:2K\n", 'a plain program runs unchanged under the detector');
is_deeply($log, [], '... and logs nothing: every install is one the compiler saw');

# ---- the table is emitted by default (s514d) ----------------------------
# s513d emitted it only under PCL_DETECT_TABLE; since the FLAG ruling every
# program and module unit carries it, with or without that variable.

{
    local $ENV{PCL_DETECT_TABLE};
    delete $ENV{PCL_DETECT_TABLE};
    my $cl = PCLCore::transpile("$pl2cl " . write_pl($FOY));
    like($cl, qr/\(pcl::p-detect-table /, 'the table is emitted by default (no switch) ...');
    like($cl, qr/\(pcl::p-detect-at 5\)/, '... and the BEGIN block is marked at its last line');
}

# ---- production mode: the FLAG (USER ruling, DECIDED ## s513) -----------
# Run with PCL_DETECT set (or unset = announce, the default again since s516a) and NO log; return
# (stdout, [the PCL: detector lines of stderr], the whole stderr text).
sub flag_run {
    my ($code, $mode) = @_;
    my $pl = write_pl($code);
    local $ENV{PCL_CACHE_DIR} = $cache;
    local $ENV{PCL_DETECT_LOG};
    delete $ENV{PCL_DETECT_LOG};
    local $ENV{PCL_DETECT};
    if (defined $mode) { $ENV{PCL_DETECT} = $mode } else { delete $ENV{PCL_DETECT} }
    my $cl = PCLCore::transpile("$pl2cl $pl");
    my ($cfh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cfh $cl;
    close $cfh;
    my ($efh, $err) = tempfile(SUFFIX => '.err', UNLINK => 1);
    close $efh;
    my $out = `sbcl @sbcl_rt --load $cl_file 2>$err`;
    $out =~ s/^;.*\n//gm;
    $out =~ s/^PCL Runtime loaded\n//gm;
    my (@lines, $all);
    if (open my $eh, '<', $err) { local $/; $all = <$eh>; @lines = grep { /^PCL: / } split /^/m, $all; s/\n\z// for @lines }
    s/^PCL: \S+ line/PCL: FILE line/ for @lines;    # the unit is a temp file name
    return ($out, \@lines, $all // '');
}

# Two call sites below the install, one of them in a loop; a nullary constant
# read as a bareword term (shape 1, harmless); a string eval (no table).
my $FLAG = <<'PL';
BEGIN {
  my $subname = 'do_it';
  no strict 'refs';
  *{$subname} = (time > 0) ? sub ($) { "A:$_[0]" } : sub ($$) { "B:$_[0]" };
}
print do_it 'a', 'b';
print "\n";
for (1 .. 2) { print do_it 'c', 'd'; print "\n" }
BEGIN { no strict 'refs'; *{"main::KONST"} = sub () { 0 } }
print "k\n" if !KONST;
my $r = eval q{ BEGIN { *main::ev = sub ($) { "E:$_[0]" } } ev 'x', 'y' };
print "eval [$r]\n";
PL

my $SITE = "was parsed as a call of a sub it did not know but code that ran at line 5 "
         . "installed a sub with prototype (\$); set PCL_DETECT=die to stop here";
($out, $log) = flag_run($FLAG, 'announce');
is($out, "A:a\nA:c\nA:c\nk\neval [y]\n", 'PCL_DETECT=announce: the run continues, output untouched');
is_deeply($log, ["PCL: FILE line 6: 'main::do_it' $SITE", "PCL: FILE line 8: 'main::do_it' $SITE"],
          'announce: two call sites are two lines, the loop is one; the harmless constant and the eval are silent');

my ($out_off, $log_off) = flag_run($FLAG, 'off');
is($out_off, $out, 'PCL_DETECT=off: the same output ...');
is_deeply($log_off, [], '... and not one line');

# THE DEFAULT IS ANNOUNCE again (USER ruling s516, s516a: it was off from
# s515 until #3184 and #3206 / #2879 closed).  Inverse: on main 709b3f60 the
# unset default is off, so the lines row fails there.
my ($out_def, $log_def) = flag_run($FLAG);
is($out_def, $out, 'PCL_DETECT unset (the default, announce): the same output ...');
is_deeply($log_def, $log, '... and the same two announced lines');

my $DIE = <<'PL';
BEGIN {
  no strict 'refs'; my $n = "do_it";
  my $ok = eval { *{"main::$n"} = sub ($) { "A:$_[0]" }; 1 };
  print "trapped: $@" if !$ok;
}
print do_it 'a', 'b';
print "\n";
PL

($out, $log) = flag_run($DIE, 'die');
like($out, qr/^trapped: 'main::do_it' was parsed as a call of a sub it did not know but code that ran at line 5 installed a sub with prototype \(\$\) at \S+ line 6\.\n/,
     'PCL_DETECT=die: dies perl-shaped and trappably, $@ naming the site');
is_deeply($log, [], '... and announces nothing');

($out, $log) = flag_run($DIE, 'bogus');
unlike($out, qr/A:a/, 'an unknown PCL_DETECT mode stops the program ...');

# s551a (#4793 member 2): the program above was spelled with the LITERAL name
# `*{"main::do_it"}` until the static reading learned that spelling (Pl::Parser
# ::glob_literal_name); the die row now uses a computed name, and the literal
# spelling must PARSE RIGHT -- perl's `A:ab`, no die even under die mode.
# Inverse: on 8d189b89 this program dies "trapped: 'main::do_it' was parsed ...".
(my $DIE_LIT = $DIE) =~ s/\*\{"main::\$n"\}/*{"main::do_it"}/;
($out, $log) = flag_run($DIE_LIT, 'die');
is($out, "A:ab\n", 'a literal braced glob name in BEGIN is read statically: parsed right, nothing to die on');

# ---- #4793: the table says what the parse DID with an unknown word ------
# The lookup answers `unknown` for a TERM (`print Y, ...`: no argument either
# way, the harmless class) and for a word the parse then GIVES arguments
# (`Y + 1` is the list call Y(+1), which perl never makes to a `()` sub); the
# second is the table kind `unknown-args` and is REPORTED.  (`print Y + 1` is
# neither: the word in print's handle slot is a filehandle there -- the
# task's second sign, not built: #6500.)  Inverse: on main 8d189b89 the site is
# `unknown`, the harmless class drops it and rows 23 / 24 / 26 / 27 fail.
# Two shapes no static reading sees: a COMPUTED glob name in BEGIN, and a
# constant a module generates through a helper and exports by name
# (Data::Float's shape, Pl/t/lib/DetectGen.pm).
my $ARGS = <<'PL';
BEGIN { no strict 'refs'; my $n = "Y"; *{"main::$n"} = sub () { 7 } }
print Y, "\n";
my $v = Y + 1; print "$v\n";
PL
my $ARGS_SITE = "PCL: FILE line 3: 'main::Y' was parsed as a call of a sub it did not "
              . "know but code that ran at line 1 installed a sub with prototype () "
              . "(the parse gave that call arguments; perl reads it without); set PCL_DETECT=die to stop here";
($out, $log) = flag_run($ARGS, 'announce');
is($out, "7\n7\n", 'unknown-args: the wrong parse still runs (Y swallows "+1"; perl 8)');
is_deeply($log, [$ARGS_SITE],
          '... the call GIVEN arguments is announced once; the term on line 2 stays silent');
{
    my $cl = PCLCore::transpile("$pl2cl " . write_pl($ARGS));
    like($cl, qr/\("main" "Y" 2 "unknown"\)\s*\("main" "Y" 3 "unknown-args"\)/,
         '... the table: the term is `unknown`, the call with arguments `unknown-args`');
    my $cl_plain = PCLCore::transpile("$pl2cl " . write_pl("no strict;\nprint Y, \"\\n\";\nmy \@r = (Y, 1);\n"));
    unlike($cl_plain, qr/unknown-args/, '... a program whose unknown words are all terms has no such kind');
}
my $ARGS_DIE = <<'PL';
BEGIN {
  no strict 'refs';
  my $n = "Y";
  my $ok = eval { *{"main::$n"} = sub () { 7 }; 1 };
  print "trapped: $@" if !$ok;
}
my $v = Y + 1; print "$v\n";
PL
($out, $log) = flag_run($ARGS_DIE, 'die');
like($out, qr/^trapped: 'main::Y' was parsed as a call of a sub it did not know but code that ran at line 6 installed a sub with prototype \(\) \(the parse gave that call arguments; perl reads it without\) at \S+ line 7\.\n/,
     'unknown-args under PCL_DETECT=die: a perl-shaped, trappable die naming the site');
my $GEN = <<"PL";
use lib '$RealBin/lib';
use strict;
use DetectGen qw(gen_max);
print gen_max, "\\n";
my \$v = gen_max + 1; print "\$v\\n";
PL
($out, $log) = flag_run($GEN, 'announce');
# s552a (#2610 member 3): the sub is IMPORTED (compiled in DetectGen, installed
# in main), and the unit was compiled without --ask-perl-about-imports, so the
# line ends with one clause pointing at that flag (perl prints 1023 / 1024;
# the wrong parse's 1023 / 1023 is unchanged).  Inverse: on 128f1608 the line
# ends "perl reads it without); set PCL_DETECT=die ...", no clause.
my $IMPORT_CLAUSE = " (imported from DetectGen: pcl --ask-perl-about-imports may read that import as perl does)";
is_deeply([$out, $log],
          ["1023\n1023\n", ["PCL: FILE line 5: 'main::gen_max' was parsed as a call of a sub it did not "
                            . "know but code that ran at line 3 installed a sub with prototype () "
                            . "(the parse gave that call arguments; perl reads it without)$IMPORT_CLAUSE; set PCL_DETECT=die to stop here"]],
          'a constant a module GENERATES and exports by name: its call with arguments is announced (Data::Float), naming the flag');
# ... the same clause in every mode: the die text carries it too (the import
# runs in a BEGIN's eval, so the die is trapped where the install happens).
my $GEN_DIE = <<"PL";
use lib '$RealBin/lib';
BEGIN { my \$ok = eval { require DetectGen; DetectGen->import('gen_max'); 1 }; print "trapped: \$@" if !\$ok }
my \$v = gen_max + 1; print "\$v\\n";
PL
($out, $log) = flag_run($GEN_DIE, 'die');
like($out, qr/^trapped: 'main::gen_max' was parsed as .*perl reads it without\)\Q$IMPORT_CLAUSE\E at \S+ line 3\.\n/,
     '... and PCL_DETECT=die dies with the same words, the clause included');
# The BEGIN-installed name of $ARGS above (compiled in main, installed in main)
# is not imported: its line keeps today's text ($ARGS_SITE, unchanged).

# ---- s552a: --ask-perl-about-imports (task #2610, the owner's ruling) -----
# The OPT-IN second source of parse facts: for a `use` line the static reading
# leaves unresolved (Pl::Parser::use_unresolved_reason) the transpiler asks a
# child of $^X what the line imports (Pl/AskPerl.pm).  THE OWNER'S GUARANTEE:
# WITHOUT THE SETTING THE TRANSPILER EXECUTES NO USER CODE.  The fixture
# Pl/t/lib/AskPerlGen.pm writes a marker file at load; the rows read it after
# TRANSPILES ONLY (the program's own run loads the module, so a run row has no
# marker set).  Inverse: on 128f1608 the setting does not exist -- the marker
# rows for the setting, the answer rows and the failure lines all fail there.
my $mark = "$cache/askperl.mark";
sub mark_lines {
    open my $mh, '<', $mark or return ();
    my @l = <$mh>; chomp @l;
    return @l;
}
# Transpile CODE with the setting VALUE (undef = unset) and the marker named;
# return (cl, stderr, rc).
sub ask_transpile {
    my ($code, $value, %env) = @_;
    my $pl = write_pl($code);
    local $ENV{PCL_CACHE_DIR} = $cache;
    local $ENV{PCL_ASKPERL_TEST_MARK} = $mark;
    local $ENV{PCL_ASK_PERL_ABOUT_IMPORTS};
    if (defined $value) { $ENV{PCL_ASK_PERL_ABOUT_IMPORTS} = $value }
    else { delete $ENV{PCL_ASK_PERL_ABOUT_IMPORTS} }
    local @ENV{keys %env} = values %env;
    my ($cl, $err, $rc) = PCLCore::transpile_raw("$pl2cl $pl");
    s/\Q$pl\E/FILE/g for $cl, $err;   # the unit is a temp file name
    return ($cl, $err, $rc);
}
# Run emitted CL TEXT (no marker, default detector); return (stdout, [PCL: lines]).
sub run_text {
    my ($cl) = @_;
    my ($cfh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cfh $cl;
    close $cfh;
    my ($efh, $err) = tempfile(SUFFIX => '.err', UNLINK => 1);
    close $efh;
    local $ENV{PCL_CACHE_DIR} = $cache;
    local $ENV{PCL_DETECT};
    delete $ENV{PCL_DETECT};
    my $out = `sbcl @sbcl_rt --load $cl_file 2>$err`;
    $out =~ s/^;.*\n//gm;
    $out =~ s/^PCL Runtime loaded\n//gm;
    my @lines;
    if (open my $eh, '<', $err) { @lines = grep { /^PCL: / } <$eh>; chomp @lines }
    return ($out, \@lines);
}
my $ASKGEN = <<"PL";
use lib '$RealBin/lib';
use strict;
use AskPerlGen qw(ask_max);
print ask_max, "\\n";
my \$v = ask_max + 1; print "\$v\\n";
PL

# THE SETTING OFF: nothing of the module runs at transpile time.
unlink $mark;
my ($cl_off, $err_off, $rc_off) = ask_transpile($ASKGEN, undef);
is_deeply([$rc_off, [mark_lines()]], [0, []],
          'flag off: the transpile succeeds and the module is NOT loaded (the marker is not written)');

# `=OtherModule`: as off -- nothing loaded, and the emission is the off
# emission but for the detector table's note of the setting.
my ($cl_oth) = ask_transpile($ASKGEN, 'Some::Other');
(my $cl_oth_plain = $cl_oth) =~ s/ '\("Some::Other"\)\)\)/))/;
is_deeply([[mark_lines()], $cl_oth_plain], [[], $cl_off],
          '=Some::Other: AskPerlGen is not asked; the emission is the off emission (plus the table\'s note)');

# A line the static reading RESOLVES is never asked, the setting on: an
# ordinary Exporter module whose names it sees (a sub, a variable), the
# compiler's own pragmas `use vars` / `use subs`, a shim, `use M ()`.  The
# side channel PCL_ASK_PERL_LOG names every line asked; it stays empty, and
# the module's marker is not written.
{
    my $log = "$cache/askperl-resolved.log";
    unlink $mark, $log;
    my ($cl_res, $err_res) = ask_transpile(<<"PL", '1', PCL_ASK_PERL_LOG => $log);
use lib '$RealBin/lib';
use AskPerlPlain qw(plain_f \$plain_v);
use vars qw(\$vv);
use subs qw(sb);
use List::Util qw(first);
use AskPerlGen ();
print plain_f 3, "\\n";
PL
    is_deeply([$err_res, [mark_lines()], -e $log ? 'a line was asked' : 'none asked'],
              ['', [], 'none asked'],
              'flag on: a line the static reading resolves is never asked (Exporter names seen, vars, subs, a shim, M ())');
}

# THE SETTING ON: perl loads the module ONCE at transpile time ...
my ($cl_on, $err_on, $rc_on) = ask_transpile($ASKGEN, '1');
my @m = mark_lines();
is_deeply([$rc_on, $err_on, scalar(grep { $_ eq 'loaded' } @m)], [0, '', 1],
          'flag on: the child perl loads the module once at transpile time, silently');
# ... with the program's `use lib` directory and never PCL's shim directory (#6308).
my %inc = map { (substr($_, 4) => 1) } grep { /^INC / } @m;
ok($inc{"$RealBin/lib"} && !$inc{"$project_root/lib"} && !grep({ m{/lib\z} && -e "$_/../cl/pcl-runtime.lisp" } keys %inc),
   '... its @INC holds the program\'s `use lib` directory and not PCL\'s shim lib/');
# ... and a second transpile asks nothing: the answer is cached.
my ($cl_on2) = ask_transpile($ASKGEN, '1');
is_deeply([scalar(grep { $_ eq 'loaded' } mark_lines()), $cl_on2 eq $cl_on ? 1 : 0], [1, 1],
          '... a second transpile does not load it again (the answer cache) and emits the same text');
my ($o_on, $l_on) = run_text($cl_on);
is_deeply([$o_on, $l_on], ["1023\n1024\n", []],
          '... and the program prints what perl prints (ask_max + 1 = 1024), nothing announced');

# S3: a module whose OWN import installs a `(&@)` sub -- the block form parses.
my $ASKIMP = <<"PL";
use lib '$RealBin/lib';
use AskPerlImport;
my \@r = twice_each { \$_ * 2 } 1, 2, 3;
print "\@r\\n";
PL
my ($cl_imp, $err_imp) = ask_transpile($ASKIMP, '1');
my ($o_imp) = run_text($cl_imp);
is_deeply([$err_imp, $o_imp], ['', "2 4 6\n"],
          'flag on: a sub a module\'s own import installs with (&@) takes its block (perl: 2 4 6)');

# ... and an import the static reading does not see (a glob-assigned closure
# handing the call on) asked for with a word only it reads, `'*'`: an import
# word the module holds nothing for is unresolved too (List::Gen::Lazy's
# `use List::Gen::Lazy '*'`).
my $ASKSTAR = $ASKIMP =~ s/use AskPerlImport;/use AskPerlStar '*';/r;
my ($cl_star, $err_star) = ask_transpile($ASKSTAR, '1');
my ($o_star) = run_text($cl_star);
is_deeply([$err_star, $o_star], ['', "2 4 6\n"],
          'flag on: `use M \'*\'` through a glob-assigned import is asked too, the block form parses (perl: 2 4 6)');

# ... and perl's answer is in force BELOW the line, never in its own list:
# `use AskPerlNamed EACH, BOTH;` passes the strings (Class::Constant's shape;
# s552a's CPAN-R run with the flag found Class-Constant's tests dying
# "Undefined subroutine &main::ZERO" when the answer was sited AT the line).
my $ASKNAMED = <<"PL";
use lib '$RealBin/lib';
use AskPerlNamed EACH, BOTH;
print EACH { \$_ * 2 } 1, 2, 3;
print "\\n";
print BOTH { \$_ + 1 } 1, 2;
print "\\n";
PL
my ($cl_named, $err_named) = ask_transpile($ASKNAMED, '1');
my ($o_named) = run_text($cl_named);
is_deeply([$err_named, $o_named], ['', "2,4,6\n2,3\n"],
          'flag on: the names a line imports are not subs in its own list, its calls below parse with the answer (perl: 2,4,6 / 2,3)');

# WHEN PERL CANNOT ANSWER the static reading stands and ONE stderr line says
# which line and why -- never a die: a module that dies at load, one that is
# absent, one that sleeps past the timeout (a short PCL_ASK_PERL_TIMEOUT).
my $why_re = sub { qr/\APCL: --ask-perl-about-imports: perl could not answer for `use $_[0]` at FILE line 2: $_[1]; the static reading stands\n\z/ };
for my $case (['AskPerlDies', qr/perl died: AskPerlDies refuses to load/, {}],
              ['AskPerlAbsent', qr/perl died: Can't locate AskPerlAbsent\.pm in \@INC[^;]*/, {}],
              ['AskPerlSleeps', qr/perl did not answer within 1 s/, { PCL_ASK_PERL_TIMEOUT => 1 }]) {
    my ($mod, $re, $env) = @$case;
    my $prog = "use lib '$RealBin/lib';\nuse $mod qw(nothing_here);\nprint \"x\\n\";\n";
    my ($cl_a, $err_a, $rc_a) = ask_transpile($prog, '1', %$env);
    my ($cl_s) = ask_transpile($prog, undef);
    (my $cl_a_plain = $cl_a) =~ s/(p-detect-table .*?\)) t\)\)/$1))/s;
    like($err_a, $why_re->($mod, $re), "$mod: one stderr line names the line and why");
    is_deeply([$rc_a, $cl_a_plain eq $cl_s ? 1 : 0], [0, 1], "... the transpile succeeds with the static reading's emission");
}

# The flag's spelling: a misspelled question dies naming the one there is.
{
    my $pcl = "$project_root/pcl";
    my $msg = `$pcl --ask-perl-about-import -e 1 2>&1`;
    is_deeply([$? >> 8, $msg], [2, "pcl: unknown option --ask-perl-about-import: the questions are --ask-perl-about-imports\n"],
              'pcl --ask-perl-about-import (a typo) dies naming --ask-perl-about-imports');
    # The setting is part of the COMPILER FINGERPRINT when set, and only then:
    # unset and empty are one stamp (every key of a default run is the key of
    # before), `1` another.
    my $stamp = sub {
        local $ENV{PCL_CACHE_DIR} = $cache;
        local $ENV{PCL_ASK_PERL_ABOUT_IMPORTS};
        if (defined $_[0]) { $ENV{PCL_ASK_PERL_ABOUT_IMPORTS} = $_[0] } else { delete $ENV{PCL_ASK_PERL_ABOUT_IMPORTS} }
        my ($s) = `$pcl --cache-info 2>/dev/null` =~ /compiler stamp: (\S+)/;
        return $s // '';
    };
    my ($s_unset, $s_empty, $s_on) = ($stamp->(undef), $stamp->(''), $stamp->('1'));
    ok(length $s_unset && $s_unset eq $s_empty, 'the compiler stamp: unset and empty are the same stamp ...');
    isnt($s_on, $s_unset, '... and the setting on is another (with and without never share a cache entry)');
}
