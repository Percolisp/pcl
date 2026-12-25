# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# The methods of PCL's Test::Builder (lib/Test/Builder.pm) that a program seldom
# calls: subtests, todo_start / todo_end, reset, the row list, and the step aside
# for the Test2 stack.  Test::Builder loads this file at the first call of one.
# perl has no such file; nothing but lib/Test/Builder.pm uses it.

package Test::Builder::Extra;

use strict;
use warnings;


sub reset {
    my ($self) = @_;
    $Test::Builder::Level = 1;
    $self->{Original_Pid} = $$;
    $self->{Exported_To}  = undef;
    builtin::tap_hub_state($self->{Hub}, 'reset');
    $self->use_numbers(1);
    $self->no_header(0);
    $self->no_ending(0);
    $self->reset_outputs;
    return;
}

sub name {
    my ($self) = @_;
    my $name = builtin::tap_hub_state($self->{Hub}, 'name');
    return defined $name ? $name : $0;
}

sub parent {
    my ($self) = @_;
    my $hub = builtin::tap_hub_parent($self->{Hub});
    return undef if !defined $hub;
    return bless { Original_Pid => $$, Hub => $hub }, ref $self;
}

sub no_log_results {
    my ($self) = @_;
    return $self->{no_log_results} = 1;
}

sub details {
    my ($self) = @_;
    return if $self->{no_log_results};
    my @rows = builtin::tap_hub_details($self->{Hub});
    return @rows;
}

sub summary {
    my ($self) = @_;
    return map { $_->{ok} } $self->details;
}

sub is_fh {
    my ($self, $maybe_fh) = @_;
    return 0 if !defined $maybe_fh;
    return 1 if ref $maybe_fh eq 'GLOB';
    return 1 if ref \$maybe_fh eq 'GLOB';
    return eval { $maybe_fh->isa('IO::Handle') }
      || eval { tied($maybe_fh)->can('TIEHANDLE') };
}

sub find_TODO {
    my ($self, $pack, $set, $new_value) = @_;
    $pack = $pack || (builtin::tap_caller($Test::Builder::Level))[0] || $self->exported_to;
    return if !$pack;
    no strict 'refs';
    no warnings 'once';
    my $old_value = ${ $pack . '::TODO' };
    ${ $pack . '::TODO' } = $new_value if $set;
    return $old_value;
}

sub todo_start {
    my ($self, $message) = @_;
    builtin::tap_hub_todo_push($self->{Hub}, defined $message ? $message : '');
    return;
}

sub todo_end {
    my ($self) = @_;
    if (!builtin::tap_hub_todo_push($self->{Hub}, undef)) {
        local $Test::Builder::Level = $Test::Builder::Level + 1;
        $self->croak('todo_end() called without todo_start()');
    }
    return;
}

# ----- subtests --------------------------------------------------------------------------------
# A child's hub is the current stream from child() to finalize().  A create'd
# builder has a stack of its own: there the object itself is moved to the
# child's hub, so its rows go there and the program's do not.

sub child {
    my ($self, $name) = @_;
    $name = 'Child of ' . $self->name if !$name;
    local $Test::Builder::Level = $Test::Builder::Level + 1;
    my $package = (builtin::tap_caller($Test::Builder::Level - 1))[0];
    my $in_todo = defined builtin::tap_hub_todo($self->{Hub}, $Test::Builder::Level - 1, undef);
    my $todo    = $self->find_TODO($package, 1, undef);

    my $hub   = builtin::tap_hub_child($self->{Hub}, $name);
    my $child = bless {
        Original_Pid => $$,
        Hub          => $hub,
        Parent       => $self,
        Name         => $name,
        Todo         => [ $package, $todo ],
        Outer        => $self->{Hub},
    }, ref $self;
    builtin::tap_hub_state($hub, 'todo_outside', 1) if $in_todo;
    if (defined $self->{Root}) {
        $child->{Root} = $self->{Root};
        $self->{Hub} = $hub;
    }
    else {
        builtin::tap_set_hub($hub);
    }
    return $child;
}

sub finalize {
    my $self = shift;
    my $ok     = @_ ? $_[0] : 1;
    my $parent = $self->{Parent};
    return if !$parent;
    local $? = 0;
    local $Test::Builder::Level = $Test::Builder::Level + 1;
    my $hub = $self->{Hub};
    $self->_finish_plan
      if $ok
      && $self->current_test
      && !$self->no_ending
      && !builtin::tap_hub_state($hub, 'ended');

    my $plan   = builtin::tap_hub_state($hub, 'plan') || 0;
    my $count  = $self->current_test;
    my $failed = builtin::tap_hub_state($hub, 'failed');
    my $passed = $self->is_passing;
    my $extra  = $plan =~ /\D/ ? 0 : $count - $plan;
    if ($count && $extra) {
        $self->diag("Looks like you planned $plan test" . ($plan == 1 ? '' : 's') . " but ran $count.\n");
    }
    if ($failed) {
        $self->diag("Looks like you failed $failed test" . ($failed == 1 ? '' : 's')
              . " of $count" . ($extra ? ' run' : '') . ".\n");
    }
    if (!$passed && !$failed && $count && !$extra) {
        $self->diag("All assertions inside the subtest passed, but errors were encountered.\n");
    }

    if   (defined $self->{Root}) { $parent->{Hub} = $self->{Outer} }
    else                         { builtin::tap_set_hub(undef) }
    $parent->find_TODO($self->{Todo}[0], 1, $self->{Todo}[1]);

    if ($plan eq 'SKIP') {
        my $why = builtin::tap_hub_state($hub, 'skip_all');
        $parent->skip($why, $self->{Name});
    }
    elsif (!$count) {
        $parent->ok(0, qq[No tests run for subtest "$self->{Name}"]);
    }
    else {
        $parent->ok($passed, $self->{Name});
    }
    return $passed;
}

sub subtest {
    my ($self, $name, $code, @args) = @_;
    local $Test::Builder::Level = $Test::Builder::Level + 1;
    $self->croak("subtest()'s second argument must be a code ref")
      if !$code || builtin::reftype($code) ne 'CODE';
    $name = 'Child of ' . $self->name if !$name;
    $self->note("Subtest: $name");

    my $child     = $self->child($name);
    my $start_pid = $$;
    my ($ok, $error, $status, $finished);
  T2_SUBTEST_WRAPPER: {
        $ok = eval { local $Test::Builder::Level = 1; $code->(@args); 1 };
        ($error, $status) = ($@, $?);
        $finished = 1;
    }
    $ok = 1 if !$finished;    # skip_all left the block

    if ($start_pid != $$) {
        warn $ok ? "Forked inside subtest, but subtest never finished!\n" : $error;
        exit 255;
    }
    if (!$child->current_test) {
        my $plan = builtin::tap_hub_state($child->{Hub}, 'plan');
        if (!defined $plan || $plan ne 'SKIP') {
            builtin::tap_hub_plan($child->{Hub}, 0, undef) if !defined $plan;
            $child->diag('No tests run!');
        }
    }
    my $passed = $child->finalize;
    die $error if !$ok;
    $? = $status if defined $status;
    return $passed;
}

# ----- beside Test2 (#7563) -----------------------------------------------------------------------
# A program that has the Test2 stack gets perl's own Test::Builder, over that
# stack: one counter, one plan, one writer.  Called by lib/Test2/API.pm when the
# stack loads after Test::Builder, and by Test::Builder when it was there before.
# The builder object the program may hold stays the same object; rows and a plan
# the kernel wrote already are counted into the top hub.

sub _move_to_test2 {
    my $single = $Test::Builder::Test;
    my %was = map { ($_ => builtin::tap_hub_state(undef, $_)) } qw(count failed plan);
    my $exported_to = $single->{Exported_To};
    builtin::tap_hub_state(undef, 'reset');
    builtin::tap_hub_state(undef, 'no_ending', 1);

    {
        no strict 'refs';
        delete $Test::Builder::{$_} for grep { defined &{"Test::Builder::$_"} } keys %Test::Builder::;
        undef $Test::Builder::Test;
        builtin::load_displaced('Test/Builder.pm');
        # what lib/Test/More.pm asks beyond perl's methods
        *{'Test::Builder::_row_diag'} = sub {
            my ($self, $text) = @_;
            local $Test::Builder::Level = $Test::Builder::Level + 1;
            return $self->diag($text);
        };
    }
    %$single = %$Test::Builder::Test;
    $Test::Builder::Test = $single;
    $Test::Builder::Test->{Exported_To} = $exported_to if defined $exported_to;

    if ($was{count} || $was{plan}) {
        my $hub = Test2::API::test2_stack()->top;
        $hub->set_count($was{count});
        $hub->set_failed($was{failed});
        $hub->plan($was{plan}) if $was{plan};
    }
    return;
}

1;
