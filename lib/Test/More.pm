# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# pcl-shim: must-win -- perl's own Test::More is a front of the Test2 stack; this one is the same interface over lib/Test/Builder.pm and PCL's TAP kernel.  This shim is found BEFORE @INC is
# searched, so a PERL5LIB or -I copy of the real module cannot shadow it
# (task #2462, docs/ir-spec.md 9, docs/shipped-modules.md).

# Test::More -- real subs with perl's prototypes, perl's @EXPORT and perl's
# import (Test::Builder::Module's), each one a call of the builder's method
# (#7671 shape B; the builder and the kernel: lib/Test/Builder.pm).
#
# THE PROTOTYPES DECIDE HOW A CALL PARSES: `is(try { 42 }, 42)' evaluates its
# first argument in scalar context because of the `$' here.  A function without
# one (is_deeply, diag, plan ..) has none in perl either.
#
# `use_ok(MODULE, LIST)' in a BEGIN block imports as `use MODULE LIST' would:
# the import-directive fact is in lib/PCL/Facts/Test/More.pm (#4881).

package Test::More;

use strict;
use warnings;

use Test::Builder::Module;

our $VERSION = '1.302199';
our @ISA     = qw(Test::Builder::Module);
our @EXPORT  = qw(ok use_ok require_ok
  is isnt like unlike is_deeply
  cmp_ok
  skip todo todo_skip
  pass fail
  eq_array eq_hash eq_set
  $TODO
  plan
  done_testing
  can_ok isa_ok new_ok
  diag note explain
  subtest
  BAIL_OUT
);
our $TODO;

# `use Test::More LIST': `no_diag' and the `import' lists are taken out (the
# rest is the plan), and the caller's $TODO becomes this package's.
sub import_extra {
    my ($class, $list) = @_;
    my (@rest, $import);
    while (@$list) {
        my $item = shift @$list;
        if (defined $item && $item eq 'no_diag') {
            $class->builder->no_diag(1);
        }
        elsif (defined $item && $item eq 'import') {
            my $names = shift @$list;
            if ($import) { push @$import, @$names }
            else         { push @rest, 'import', $import = [@$names] }
        }
        else {
            push @rest, $item;
        }
    }
    @$list = @rest;
    if ($class eq __PACKAGE__ && (!$import || grep { $_ eq '$TODO' } @$import)) {
        my $to = $class->builder->exported_to;
        no strict 'refs';
        *{"$to\::TODO"} = \$TODO;
        @$import = grep { $_ ne '$TODO' } @$import if $import;
    }
    return;
}

# A warning at the place that called the function.
sub _carp {
    my (undef, $file, $line) = caller 1;
    return warn @_, " at $file line $line\n";
}

# ----- the plan -----------------------------------------------------------------

sub plan {
    my $tb = Test::More->builder;
    return $tb->plan(@_);
}

sub done_testing {
    my $tb = Test::More->builder;
    return $tb->done_testing(@_);
}

# ----- one row -------------------------------------------------------------------

sub ok ($;$) {
    my $tb = Test::More->builder;
    return $tb->ok(@_);
}

sub pass (;$) {
    my $tb = Test::More->builder;
    return $tb->ok(1, @_);
}

sub fail (;$) {
    my $tb = Test::More->builder;
    return $tb->ok(0, @_);
}

sub is ($$;$) {
    my $tb = Test::More->builder;
    return $tb->is_eq(@_);
}

sub isnt ($$;$) {
    my $tb = Test::More->builder;
    return $tb->isnt_eq(@_);
}

sub like ($$;$) {
    my $tb = Test::More->builder;
    return $tb->like(@_);
}

sub unlike ($$;$) {
    my $tb = Test::More->builder;
    return $tb->unlike(@_);
}

sub cmp_ok ($$$;$) {
    my $tb = Test::More->builder;
    return $tb->cmp_ok(@_);
}

# ----- classes and objects ----------------------------------------------------------

sub can_ok ($@) {
    my ($proto, @methods) = @_;
    my $class = ref $proto || $proto;
    my $tb = Test::More->builder;
    if (!$class) {
        my $ok = $tb->ok(0, '->can(...)');
        $tb->_row_diag('    can_ok() called with empty class or reference');
        return $ok;
    }
    if (!@methods) {
        my $ok = $tb->ok(0, "$class->can(...)");
        $tb->_row_diag('    can_ok() called with no methods');
        return $ok;
    }
    my @missing = grep { my $method = $_; !$tb->_try(sub { $proto->can($method) }) } @methods;
    my $name = @methods == 1 ? "$class->can('$methods[0]')" : "$class->can(...)";
    my $ok = $tb->ok(!@missing, $name);
    $tb->_row_diag(join '', map { "    $class->can('$_') failed\n" } @missing) if @missing;
    return $ok;
}

sub isa_ok ($$;$) {
    my ($thing, $class, $thing_name) = @_;
    my $tb = Test::More->builder;
    my $what =
        !defined $thing                   ? 'undef'
      : !ref $thing                       ? 'class'
      : defined builtin::blessed($thing)  ? 'object'
      :                                     'reference';

    # The METHOD, so an overriding isa answers.
    my ($isa, $error) = $tb->_try(sub { $thing->isa($class) });
    if ($error && $error !~ /^Can't (locate|call) method "isa"/) {
        die "WHOA! I tried to call ->isa on your $what and got some weird error.\n"
          . "Here's the error.\n$error\n";
    }
    $isa = UNIVERSAL::isa($thing, $class) if $what eq 'reference';    # isa_ok([], 'ARRAY')

    my ($shown, $diag);
    if (defined $thing_name) {
        $shown = "'$thing_name'";
        $diag  = defined $thing ? "$shown isn't a '$class'" : "$shown isn't defined";
    }
    elsif ($what eq 'object') {
        $shown = "An object of class '" . ref($thing) . "'";
        $diag  = "The object of class '" . ref($thing) . "' isn't a '$class'";
    }
    elsif ($what eq 'reference') {
        $shown = "A reference of type '" . ref($thing) . "'";
        $diag  = "The reference of type '" . ref($thing) . "' isn't a '$class'";
    }
    elsif ($what eq 'undef') {
        $shown = 'undef';
        $diag  = "undef isn't defined";
    }
    else {
        $shown = "The class (or class-like) '$thing'";
        $diag  = "$shown isn't a '$class'";
    }
    my $ok = $tb->ok($isa, "$shown isa '$class'");
    $tb->_row_diag("    $diag") if !$ok;
    return $ok;
}

sub new_ok {
    my $tb = Test::More->builder;
    $tb->croak('new_ok() must be given at least a class') if !@_;
    my ($class, $args, $object_name) = @_;
    my $object;
    my ($success, $error) = $tb->_try(sub { $object = $class->new(@{ $args || [] }); 1 });
    if ($success) {
        local $Test::Builder::Level = $Test::Builder::Level + 1;
        isa_ok $object, $class, $object_name;
    }
    else {
        $class = 'undef' if !defined $class;
        $tb->ok(0, "$class->new() died");
        $tb->_row_diag("    Error was:  $error");
    }
    return $object;
}

# ----- loading a module -----------------------------------------------------------------

sub _is_module_name {
    my ($module) = @_;
    $module =~ s/\b::\b//g;
    return $module =~ /^[a-zA-Z]\w*$/ ? 1 : 0;
}

# perl evaluates `package CALLER; use MODULE LIST'; the kernel's loader is the
# runtime's own `use', given the package (a string eval costs a transpile).
sub _load_ok {
    my ($tb, $verb, $module, $shown, $package, $list, $version) = @_;
    my $error;
    {
        local ($@, $!, $SIG{__DIE__});
        $error = $@ || 'unknown error' if !eval { builtin::tap_load_module($package, $verb, $module, $list, $version); 1 };
    }
    local $Test::Builder::Level = $Test::Builder::Level + 1;
    my $ok = $tb->ok(!defined $error, "$verb $shown;");
    if (!$ok) {
        chomp $error;
        $tb->_row_diag("    Tried to $verb '$module'.\n    Error:  $error\n");
    }
    return $ok;
}

sub require_ok ($) {
    my ($module) = @_;
    my $tb = Test::More->builder;
    my $shown = _is_module_name($module) ? $module : "'$module'";
    return _load_ok($tb, 'require', $module, $shown, scalar caller);
}

sub use_ok ($;@) {
    my ($module, @imports) = @_;
    my $tb = Test::More->builder;
    # one number is a VERSION, as in `use Foo 1.23;'
    my $version = @imports == 1 && defined $imports[0] && $imports[0] =~ /^\d+(?:\.\d+)?$/
      ? $imports[0] : undef;
    my $list = @imports && !defined $version ? \@imports : undef;
    return _load_ok($tb, 'use', $module, $module, scalar caller, $list, $version);
}

# ----- structures ----------------------------------------------------------------------------

sub is_deeply {
    my $tb = Test::More->builder;
    if (@_ != 2 && @_ != 3) {
        my $count = @_;
        _carp("is_deeply() takes two or three args, you gave $count.\n"
              . "This usually means you passed an array or hash instead \n"
              . 'of a reference to it');
        return $tb->ok(0);
    }
    my ($got, $expected, $name) = @_;
    $tb->_unoverload_str(\$expected, \$got) if ref $got || ref $expected;
    return $tb->is_eq($got, $expected, $name) if !ref $got && !ref $expected;

    my ($difference) = builtin::tap_deep($got, $expected);
    my $ok = $tb->ok(!defined $difference, $name);
    $tb->_row_diag($difference) if !$ok;
    return $ok;
}

sub _same {
    my @difference = builtin::tap_deep($_[0], $_[1]);
    return @difference ? 0 : 1;
}

sub eq_array { return _same(@_) }
sub eq_hash  { return _same(@_) }

# Each side's references first, in their own order, then the rest sorted.
sub eq_set {
    my ($a1, $a2) = @_;
    return 0 if @$a1 != @$a2;
    no warnings 'uninitialized';
    return eq_array(
        [ grep({ ref } @$a1), sort(grep { !ref } @$a1) ],
        [ grep({ ref } @$a2), sort(grep { !ref } @$a2) ],
    );
}

# ----- comments ---------------------------------------------------------------------------------

sub diag    { return Test::More->builder->diag(@_) }
sub note    { return Test::More->builder->note(@_) }
sub explain { return Test::More->builder->explain(@_) }

# ----- leaving a block --------------------------------------------------------------------------

sub skip {
    my ($why, $how_many) = @_;
    my $tb = Test::More->builder;
    if (!defined $how_many) {
        my $plan = $tb->has_plan;
        _carp('skip() needs to know $how_many tests are in the block')
          if $plan && $plan =~ /^\d+$/;
        $how_many = 1;
    }
    if ($how_many =~ /\D/) {
        _carp('skip() was passed a non-numeric number of tests.  Did you get the arguments backwards?');
        $how_many = 1;
    }
    $tb->skip($why) for 1 .. $how_many;
    no warnings 'exiting';
    last SKIP;
}

sub todo_skip {
    my ($why, $how_many) = @_;
    my $tb = Test::More->builder;
    if (!defined $how_many) {
        my $plan = $tb->has_plan;
        _carp('todo_skip() needs to know $how_many tests are in the block')
          if !defined $plan || $plan ne 'no_plan';
        $how_many = 1;
    }
    $tb->todo_skip($why) for 1 .. $how_many;
    no warnings 'exiting';
    last TODO;
}

sub subtest {
    my $tb = Test::More->builder;
    return $tb->subtest(@_);
}

sub BAIL_OUT {
    my ($reason) = @_;
    my $tb = Test::More->builder;
    $tb->BAIL_OUT($reason);
}

1;
