# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# pcl-shim: must-win -- perl's own Test::Builder is a front of the Test2 stack (45 files, 0.4 s of every test program's start under PCL); this one is the same interface over PCL's TAP kernel, cl/pcl-test.lisp.

# Test::Builder -- the one object every test module writes its rows through.
#
# Shape B of the design #7671 (the owner, 2026-12-25): the interface is perl's
# (perldoc Test::Builder) and is Perl; what COUNTS and WRITES is the kernel,
# reached as builtin::tap_* (docs/tap-assertion-audit.md "The boundary").  A
# method that is not here is absent on purpose: calling it dies naming it.
#
# BESIDE THE TEST2 STACK this file steps aside: see _move_to_test2 in
# Test/Builder/Extra.pm.
#
# WHERE A ROW IS.  $Level counts call frames up from the method that was called,
# as in perl.  A method here that calls another one of this file raises $Level
# by ONE for the call, and nothing else ever does.

package Test::Builder;

use strict;
use warnings;

our $VERSION = '1.302199';
our $Level   = 1;

builtin::load_extension('pcl-test');

# True when the run writes the runners' ONE stream (PCL_TAP_DIAG=stdout): the
# baselines hold that stream's got / expected text, which is not perl's.
my $Runner_Text = builtin::tap_builder_load();

our $Test = Test::Builder->new;

# ----- the object -----------------------------------------------------------
# {Hub}: the kernel's handle of the object's own stream, undef for the
# singleton, which writes to whatever stream is current.

sub new {
    my ($class) = @_;
    $Test = $class->create(singleton => 1) if !$Test;
    return $Test;
}

sub create {
    my ($class, %params) = @_;
    my $self = bless { Original_Pid => $$ }, $class;
    $self->{Hub} = $self->{Root} = builtin::tap_new_hub(0, undef) if !$params{singleton};
    return $self;
}

sub exported_to {
    my ($self, $pack) = @_;
    $self->{Exported_To} = $pack if defined $pack;
    return $self->{Exported_To};
}

sub level {
    my ($self, $level) = @_;
    $Level = $level if defined $level;
    return $Level;
}

# ----- where, and dying there -------------------------------------------------

sub caller {
    my ($self) = @_;
    my @call = builtin::tap_caller($Level);
    return wantarray ? @call : $call[0];
}

sub _at {
    my ($file, $line) = @_;
    return $line ? " at $file line $line.\n" : " at $file.\n";
}

sub carp {
    my $self = shift;
    my (undef, $file, $line) = builtin::tap_caller($Level);
    return warn join('', @_), _at($file, $line);
}

sub croak {
    my $self = shift;
    my (undef, $file, $line) = builtin::tap_caller($Level);
    die join('', @_), _at($file, $line);
}

# ----- the plan ---------------------------------------------------------------

my %Plan_Command = (
    no_plan  => \&no_plan,
    skip_all => \&skip_all,
    tests    => \&_plan_tests,
);

sub plan {
    my ($self, $cmd, $arg) = @_;
    return if !$cmd;
    local $Level = $Level + 1;
    $self->croak('You tried to plan twice') if builtin::tap_hub_state($self->{Hub}, 'plan');
    my $method = $Plan_Command{$cmd};
    if (!$method) {
        my @args = grep { defined } $cmd, $arg;
        $self->croak("plan() doesn't understand @args");
    }
    $self->$method($arg);
    return 1;
}

sub _plan_tests {
    my ($self, $arg) = @_;
    local $Level = $Level + 1;
    $self->croak('Got an undefined number of tests') if !defined $arg;
    $self->croak('You said to run 0 tests')          if !$arg;
    return $self->expected_tests($arg);
}

sub expected_tests {
    my $self = shift;
    if (@_) {
        my ($max) = @_;
        if ($max !~ /^\+?\d+$/) {
            local $Level = $Level + 1;
            $self->croak("Number of tests must be a positive integer.  You gave it '$max'");
        }
        builtin::tap_hub_plan($self->{Hub}, $max, undef);
    }
    my $plan = builtin::tap_hub_state($self->{Hub}, 'plan');
    return $plan && $plan !~ /\D/ ? $plan : 0;
}

sub no_plan {
    my ($self, $arg) = @_;
    if (defined builtin::tap_hub_state($self->{Hub}, 'plan')) {
        warn 'Plan already set, no_plan() is a no-op, this will change to a hard failure in the future.';
        return;
    }
    if ($arg) {
        local $Level = $Level + 1;
        $self->carp('no_plan takes no arguments');
    }
    builtin::tap_hub_plan($self->{Hub}, 'NO PLAN', undef);
    return 1;
}

sub has_plan {
    my ($self) = @_;
    my $plan = builtin::tap_hub_state($self->{Hub}, 'plan');
    return undef     if !$plan;
    return $plan     if $plan !~ /\D/;
    return 'no_plan' if $plan eq 'NO PLAN';
    return undef;
}

# Ends the stream: a subtest's by leaving its block, the program's by exit.
sub skip_all {
    my ($self, $reason) = @_;
    builtin::tap_hub_plan($self->{Hub}, 'SKIP', $reason);
    if (builtin::tap_hub_state($self->{Hub}, 'nested')) {
        no warnings 'exiting';
        last T2_SUBTEST_WRAPPER;
    }
    exit 0;
}

sub done_testing {
    my ($self, $num_tests) = @_;
    my $hub = $self->{Hub};
    my (undef, $file, $line) = builtin::tap_caller($Level);
    local $Level = $Level + 1;

    my $done = builtin::tap_hub_state($hub, 'done_testing');
    if (defined $done) {
        $self->ok(0, "done_testing() was already called at $done");
        return;
    }
    builtin::tap_hub_state($hub, 'done_testing', "$file line $line");

    my $plan = builtin::tap_hub_state($hub, 'plan');
    if (!defined $num_tests) {
        $num_tests = $self->current_test;
    }
    elsif (!$plan || $plan eq 'NO PLAN') {
        builtin::tap_hub_plan($hub, $num_tests, undef);
    }
    my $expected = $self->expected_tests;
    if ($expected && $num_tests != $expected) {
        $self->ok(0, "planned to run $expected but done_testing() expects $num_tests");
    }
    $self->_finish_plan;
    return 1;
}

# The plan line of a stream that has none yet, then the stream's end.
sub _finish_plan {
    my ($self) = @_;
    my $hub  = $self->{Hub};
    my $plan = builtin::tap_hub_state($hub, 'plan');
    if (!defined $plan || $plan eq 'NO PLAN') {
        builtin::tap_hub_plan($hub, builtin::tap_hub_state($hub, 'count'), undef);
    }
    builtin::tap_hub_state($hub, 'finalize');
    return;
}

# ----- one row ------------------------------------------------------------------

sub ok {
    my ($self, $test, $name) = @_;
    return builtin::tap_hub_ok($self->{Hub}, $Level, $self->{Exported_To}, $test, $name);
}

sub skip {
    my ($self, $why, $name) = @_;
    $why = '' if !$why;
    $self->_unoverload_str(\$why);
    $name = defined $name ? "$name" : '';
    $name =~ s/#/\\#/g;
    $name =~ s/\n/\n# /g;
    return builtin::tap_hub_skip($self->{Hub}, $Level, $self->{Exported_To}, $why, $name, 0);
}

sub todo_skip {
    my ($self, $why) = @_;
    $why = '' if !$why;
    return builtin::tap_hub_skip($self->{Hub}, $Level, $self->{Exported_To}, $why, '', 1);
}

sub BAIL_OUT {
    my ($self, $reason) = @_;
    $self->{Bailed_Out} = 1;
    builtin::tap_bail_out($reason);
    exit 255;
}

{
    no warnings 'once';
    *BAILOUT = \&BAIL_OUT;
}

# ----- comparing ------------------------------------------------------------------

sub is_eq {
    my ($self, $got, $expect, $name) = @_;
    local $Level = $Level + 1;
    if (defined $got && defined $expect) {
        return $self->cmp_ok($got, 'eq', $expect, $name) if ref $got || ref $expect;
        my $ok = $self->ok($got eq $expect, $name);
        $self->_is_diag($got, 'eq', $expect) if !$ok;
        return $ok;
    }
    my $test = !defined $got && !defined $expect;
    $self->ok($test, $name);
    $self->_is_diag($got, 'eq', $expect) if !$test;
    return $test;
}

sub is_num {
    my ($self, $got, $expect, $name) = @_;
    local $Level = $Level + 1;
    return $self->cmp_ok($got, '==', $expect, $name) if defined $got && defined $expect;
    my $test = !defined $got && !defined $expect;
    $self->ok($test, $name);
    $self->_is_diag($got, $Runner_Text ? 'eq' : '==', $expect) if !$test;
    return $test;
}

sub isnt_eq {
    my ($self, $got, $dont_expect, $name) = @_;
    local $Level = $Level + 1;
    if (defined $got && defined $dont_expect) {
        return $self->cmp_ok($got, 'ne', $dont_expect, $name)
          if !$Runner_Text && (ref $got || ref $dont_expect);
        my $ok = $self->ok($got ne $dont_expect, $name);
        $self->_isnt_diag($got, 'ne') if !$ok;
        return $ok;
    }
    my $test = defined $got || defined $dont_expect;
    $self->ok($test, $name);
    $self->_isnt_diag($got, 'ne') if !$test;
    return $test;
}

sub isnt_num {
    my ($self, $got, $dont_expect, $name) = @_;
    local $Level = $Level + 1;
    return $self->cmp_ok($got, '!=', $dont_expect, $name)
      if defined $got && defined $dont_expect;
    my $test = defined $got || defined $dont_expect;
    $self->ok($test, $name);
    $self->_isnt_diag($got, '!=') if !$test;
    return $test;
}

my %Numeric = map { ($_ => 1) } '<', '<=', '>', '>=', '==', '!=', '<=>';
my %Not_A_Comparison = map { ($_ => 1) } '=', '+=', '.=', 'x=', '^=', '|=', '||=', '&&=', '...';

# One closure per operator, made once: the operator itself runs, so it asks an
# overloaded operand, NaN and undef as it does in the program's own text (#7562).
# perl compiles `$got OP $expect' at every call; an operator outside the table is
# compiled that way here too, once.
my %Compare;
{
    no warnings;
    %Compare = (
        '=='  => sub { $_[0] == $_[1] },
        '!='  => sub { $_[0] != $_[1] },
        '<'   => sub { $_[0] < $_[1] },
        '<='  => sub { $_[0] <= $_[1] },
        '>'   => sub { $_[0] > $_[1] },
        '>='  => sub { $_[0] >= $_[1] },
        '<=>' => sub { $_[0] <=> $_[1] },
        'eq'  => sub { $_[0] eq $_[1] },
        'ne'  => sub { $_[0] ne $_[1] },
        'lt'  => sub { $_[0] lt $_[1] },
        'le'  => sub { $_[0] le $_[1] },
        'gt'  => sub { $_[0] gt $_[1] },
        'ge'  => sub { $_[0] ge $_[1] },
        'cmp' => sub { $_[0] cmp $_[1] },
        '=~'  => sub { $_[0] =~ $_[1] },
        '!~'  => sub { $_[0] !~ $_[1] },
        '&&'  => sub { $_[0] && $_[1] },
        '||'  => sub { $_[0] || $_[1] },
        'and' => sub { $_[0] && $_[1] },
        'or'  => sub { $_[0] || $_[1] },
        'xor' => sub { ($_[0] xor $_[1]) },
    );
}

sub _compiled_operator {
    my ($type) = @_;
    ## no critic (BuiltinFunctions::ProhibitStringyEval)
    my $code = eval "no strict; no warnings; sub { (\$_[0] $type \$_[1]) }";
    die $@ if !$code;
    return $Compare{$type} = $code;
}

sub cmp_ok {
    my ($self, $got, $type, $expect, $name) = @_;
    local $Level = $Level + 1;
    $self->croak("$type is not a valid comparison operator in cmp_ok()")
      if $Not_A_Comparison{$type};
    my ($test, $error);
    {
        local ($@, $!, $SIG{__DIE__});
        $error = $@
          if !eval { $test = ($Compare{$type} || _compiled_operator($type))->($got, $expect); 1 };
    }
    my $ok = $self->ok($test, $name);
    if (defined $error && !$Runner_Text) {
        my $rule = '-' x 36;
        $self->diag("An error occurred while using $type:\n$rule\n$error\n$rule\n");
    }
    if (!$ok) {
        if ($Runner_Text) {
            chomp $error if defined $error;
            $self->_row_diag('     got: ' . _quoted($got) . "\nexpected: $type " . _quoted($expect)
                  . (defined $error ? "\n    $error" : ''));
            return $ok;
        }
        $Numeric{$type}
          ? $self->_unoverload_num(\$got, \$expect)
          : $self->_unoverload_str(\$got, \$expect);
        if ($type eq 'eq' || $type eq '==') {
            $self->_is_diag($got, $type, $expect);
        }
        elsif (($type eq 'ne' || $type eq '!=') && defined $got == defined $expect) {
            $self->_isnt_diag($got, $type);
        }
        else {
            $self->_cmp_diag($got, $type, $expect);
        }
    }
    return $ok;
}

sub like {
    my ($self, $thing, $regex, $name) = @_;
    local $Level = $Level + 1;
    return $self->_regex_ok($thing, $regex, '=~', $name);
}

sub unlike {
    my ($self, $thing, $regex, $name) = @_;
    local $Level = $Level + 1;
    return $self->_regex_ok($thing, $regex, '!~', $name);
}

# A qr// object is itself; the strings `/RE/flags' and `m<d>RE<d>flags' are
# that regex; anything else is no regex (#3436).
sub maybe_regex {
    my ($self, $regex) = @_;
    return undef  if !defined $regex;
    return $regex if re::is_regexp($regex);
    my ($re, $opts);
    if ($regex =~ m{^/(.*)/(\w*)$}s) {
        ($re, $opts) = ($1, $2);
    }
    elsif ($regex =~ m{^m([^\w\s])(.+)\1(\w*)$}s) {
        ($re, $opts) = ($2, $3);
    }
    else {
        return undef;
    }
    return length $opts ? "(?$opts)$re" : $re;
}

# A pattern that cannot be COMPILED is a failing row in both directions, never
# a verdict (task #202): perl lets `unlike' pass there.
sub _regex_ok {
    my ($self, $thing, $regex, $cmp, $name) = @_;
    local $Level = $Level + 1;
    my $usable = $self->maybe_regex($regex);
    if (!defined $usable) {
        my $ok = $self->ok(0, $name);
        $self->_row_diag('    ' . _quoted($regex) . " doesn't look much like a regex to me.");
        return $ok;
    }

    my ($matched, $error) = $self->_try(sub {
        no warnings 'uninitialized';
        return $thing =~ /$usable/ ? 1 : 0;
    });
    my $test = defined $matched && ($cmp eq '=~' ? $matched : !$matched);
    my $ok = $self->ok($test, $name);
    return $ok if $ok;

    my $shown = _quoted($thing);
    if (!defined $matched) {
        chomp $error;
        $self->_row_diag("     got: $shown\nexpected: usable regex " . _quoted($regex)
              . "\n    Unusable regex: $error");
    }
    elsif ($Runner_Text) {
        my ($pattern) = re::is_regexp($regex) ? re::regexp_pattern($regex) : $regex;
        $self->_row_diag($cmp eq '=~'
            ? "                  got: $shown\nexpected to match: $pattern"
            : "                      got: $shown\nexpected NOT to match: $pattern");
    }
    else {
        $self->diag(sprintf "                  %s\n    %13s '%s'\n",
            $shown, $cmp eq '=~' ? "doesn't match" : 'matches', $regex);
    }
    return $ok;
}

# ----- a failing row's own lines ------------------------------------------------

sub _quoted {
    my ($value) = @_;
    return defined $value ? "'$value'" : 'undef';
}

# The lines go out as `diag' does; the runners' stream leaves them out in a TODO.
sub _row_diag {
    my ($self, $text) = @_;
    local $Level = $Level + 1;
    return $self->diag($text) if !$Runner_Text;
    return builtin::tap_hub_comment($self->{Hub}, $Level - 1, $self->{Exported_To}, 'row', $text);
}

sub _diag_fmt {
    my ($self, $type, $val) = @_;
    if (!defined $$val)                      { $$val = 'undef' }
    elsif ($type eq 'eq' || $type eq 'ne')   { $$val = "'$$val'" }
    else                                     { $self->_unoverload_num($val) }
    return;
}

sub _is_diag {
    my ($self, $got, $type, $expect) = @_;
    $self->_diag_fmt($type, $_) for \$got, \$expect;
    local $Level = $Level + 1;
    return $self->_row_diag("     got: $got\nexpected: $expect") if $Runner_Text;
    return $self->diag("         got: $got\n    expected: $expect\n");
}

sub _isnt_diag {
    my ($self, $got, $type) = @_;
    $self->_diag_fmt($type, \$got);
    local $Level = $Level + 1;
    return $self->_row_diag("got: $got\nexpected: anything else") if $Runner_Text;
    return $self->diag("         got: $got\n    expected: anything else\n");
}

sub _cmp_diag {
    my ($self, $got, $type, $expect) = @_;
    local $Level = $Level + 1;
    return $self->diag('    ' . _quoted($got) . "\n        $type\n    " . _quoted($expect) . "\n");
}

# ----- overloaded values ----------------------------------------------------------

sub _unoverload {
    my ($self, $type, $thing) = @_;
    return if !ref $$thing || !defined builtin::blessed($$thing);
    require overload;
    my $method = overload::Method($$thing, $type) || return;
    $$thing = $$thing->$method(undef, 0);
    return;
}

sub _unoverload_str {
    my $self = shift;
    $self->_unoverload('""', $_) for @_;
    return;
}

sub _unoverload_num {
    my $self = shift;
    for my $val (@_) {
        $self->_unoverload('0+', $val);
        $$val = $$val + 0 if $self->_is_dualvar($$val);
    }
    return;
}

sub _is_dualvar {
    my ($self, $val) = @_;
    return 0 if !defined $val || ref $val;
    no warnings 'numeric';
    my $num = $val + 0;
    return $num != 0 && $num ne $val ? 1 : 0;
}

# CODE's value and what it died of, with $@, $! and $SIG{__DIE__} left alone.
sub _try {
    my ($self, $code, %opts) = @_;
    my ($return, $error);
    {
        local ($@, $!, $SIG{__DIE__});
        $return = eval { $code->() };
        $error  = $@;
    }
    die $error if $error && $opts{die_on_fail};
    return wantarray ? ($return, $error) : $return;
}

# ----- comments ---------------------------------------------------------------------

sub diag {
    my $self = shift;
    return if !@_;
    my $text = join '', map { defined $_ ? $_ : 'undef' } @_;
    return builtin::tap_hub_comment($self->{Hub}, $Level, $self->{Exported_To}, 'diag', $text);
}

sub note {
    my $self = shift;
    return if !@_;
    my $text = join '', map { defined $_ ? $_ : 'undef' } @_;
    return builtin::tap_hub_comment($self->{Hub}, $Level, $self->{Exported_To}, 'note', $text);
}

sub explain {
    my $self = shift;
    my @text = builtin::tap_explain(@_);
    return wantarray ? @text : scalar @text;
}

# ----- the state of the stream --------------------------------------------------------

sub current_test {
    my ($self, $num) = @_;
    return defined $num
      ? builtin::tap_hub_state($self->{Hub}, 'count', $num)
      : builtin::tap_hub_state($self->{Hub}, 'count');
}

sub is_passing {
    my $self = shift;
    if (@_) {
        builtin::tap_hub_state($self->{Hub}, 'failed', 0) if $_[0];
        return builtin::tap_hub_state($self->{Hub}, 'passing', $_[0]);
    }
    return builtin::tap_hub_state($self->{Hub}, 'passing');
}

sub use_numbers {
    my ($self, $use) = @_;
    builtin::tap_hub_state($self->{Hub}, 'no_numbers', !$use) if defined $use;
    return builtin::tap_hub_state($self->{Hub}, 'no_numbers') ? 0 : 1;
}

sub no_header {
    my ($self, $no) = @_;
    builtin::tap_hub_state($self->{Hub}, 'no_header', $no) if defined $no;
    return builtin::tap_hub_state($self->{Hub}, 'no_header');
}

sub no_diag {
    my ($self, $no) = @_;
    builtin::tap_hub_state($self->{Hub}, 'no_diag', $no) if defined $no;
    return builtin::tap_hub_state($self->{Hub}, 'no_diag');
}

sub no_ending {
    my ($self, $no) = @_;
    builtin::tap_hub_state($self->{Hub}, 'no_ending', $no) if defined $no;
    return builtin::tap_hub_state($self->{Hub}, 'no_ending');
}

# ----- the handles ----------------------------------------------------------------------

sub output {
    my ($self, $fh) = @_;
    return builtin::tap_hub_handle($self->{Hub}, 0, $fh);
}

sub failure_output {
    my ($self, $fh) = @_;
    return builtin::tap_hub_handle($self->{Hub}, 1, $fh);
}

sub todo_output {
    my ($self, $fh) = @_;
    return builtin::tap_hub_handle($self->{Hub}, 2, $fh);
}

sub reset_outputs {
    my ($self) = @_;
    builtin::tap_reset_handles($self->{Hub});
    return;
}

# ----- TODO --------------------------------------------------------------------------------

sub todo {
    my ($self, $pack) = @_;
    if ($pack) {
        no strict 'refs';
        no warnings 'once';
        return ${ $pack . '::TODO' };
    }
    return builtin::tap_hub_todo($self->{Hub}, $Level + 1, undef);
}

sub in_todo {
    my ($self) = @_;
    return defined builtin::tap_hub_todo($self->{Hub}, $Level + 1, undef) ? 1 : 0;
}

# ----- the methods a program seldom calls ------------------------------------------------------
# They are in Test/Builder/Extra.pm, loaded at the first call of one: this file
# is transpiled and compiled on a user's first test run, and those are a third
# of it.  `goto' keeps the caller's frames, which $Level counts.

for my $method (
    qw(reset name parent no_log_results details summary is_fh find_TODO todo_start todo_end
    child finalize subtest _move_to_test2)
  )
{
    no strict 'refs';
    *$method = sub {
        require Test::Builder::Extra;
        goto &{"Test::Builder::Extra::$method"};
    };
}

_move_to_test2() if $INC{'Test2/API.pm'};

1;
