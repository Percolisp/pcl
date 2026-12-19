# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# pcl-shim: must-win -- both of perl's implementations stand on what PCL does
# not have: the XS one on Variable::Magic's free hook on %^H, the pure-Perl one
# on an object in %^H whose field-hash entry is deleted when perl frees the
# scope's hints (Hash::Util::FieldHash's weak keys).  PCL keeps no %^H per
# scope (docs/not-supported.md ns-compile-hints) and runs DESTROY at exit, so
# the real module, found on @INC, would load and never fire.  This shim is
# found BEFORE @INC is searched (docs/shipped-modules.md).
#
# B::Hooks::EndOfScope (CPAN 0.28; task #6634, batch s552c): `on_scope_end
# BLOCK` runs BLOCK when the scope being compiled has been compiled -- what
# namespace::clean and namespace::autoclean build on.  PCL knows that moment
# for a whole compilation UNIT (a file a `use` / `require` loads, the main
# program): the unit's boundary, where its UNITCHECK blocks run.  So the shim
# hands the block to ONE runtime primitive, builtin::queue_end_of_compile(CODE),
# which queues it for the unit compiling NOW (docs/ir-spec.md 9.0a, "the
# end-of-compile queue"): called from a module's `import` that is the unit
# holding the `use` line, as perl's hook belongs to the scope being compiled.
# The queue runs at the unit's boundary, oldest first, BEFORE its UNITCHECK
# blocks -- perl's order, probed.  A call when no unit is compiling (run time)
# queues nothing: the block never runs, as perl's pure-Perl implementation
# (the one perl here runs: Variable::Magic is XS) never runs it.
#
# NOT perl's (docs/not-supported.md ns-scope-end-is-unit-end): perl fires at
# the end of the enclosing LEXICAL scope, PCL at the end of the UNIT -- a hook
# registered inside a `{ ... }` block or a `package NAME { ... }` block runs
# when the file has compiled, not when the block has.
#
# A block that dies: perl's pure-Perl implementation cannot propagate the
# exception from the scope's end, so it warns (a Carp::cluck) and the program
# goes on; the shim does the same, with that implementation's text.
#
# Exports as the real module (Sub::Exporter::Progressive's rules): on_scope_end
# by default, the `:all` / `-all` and `:default` / `-default` groups, plain
# names; a Sub::Exporter-style argument needs Sub::Exporter, as there.  The
# real module's ::PP and ::XS packages are not provided: no code of the
# samples names them (a direct `use B::Hooks::EndOfScope::PP` loads perl's
# own file, which then never fires).

package B::Hooks::EndOfScope;

use strict;
use warnings;

our $VERSION = '0.28';

our @EXPORT_OK   = qw(on_scope_end);
our @EXPORT      = qw(on_scope_end);
our %EXPORT_TAGS = (default => [qw(on_scope_end)], all => [qw(on_scope_end)]);

sub on_scope_end (&) {
  my ($code) = @_;
  builtin::queue_end_of_compile(sub { _invoke_callback($code) });
  return;
}

sub _invoke_callback {
  local $@;
  eval { $_[0]->(); 1 } or do {
    my $err = $@;
    require Carp;
    Carp::cluck((join ' ',
      'A scope-end callback raised an exception, which can not be propagated when',
      'B::Hooks::EndOfScope operates in pure-perl mode. Your program will CONTINUE',
      'EXECUTION AS IF NOTHING HAPPENED AFTER THIS WARNING. Below is the complete',
      'exception text, followed by a stack-trace of the callback execution:',
    ) . "\n\n$err\n\r");
  };
  return;
}

sub import {
  my ($self, @args) = @_;
  if (grep { length ref $_ or $_ !~ /\A[:-]?\w+\z/ } @args) {
    require Carp;
    Carp::croak('your usage of Sub::Exporter::Progressive requires Sub::Exporter to be installed')
      if !eval { require Sub::Exporter };
    my $exporter = Sub::Exporter::build_exporter({
      exports => ['on_scope_end'],
      groups  => { default => ['on_scope_end'] },
    });
    goto $exporter;
  }
  if (defined((my ($num) = grep { /^\d/ } @args)[0])) {
    require Carp;
    Carp::croak("cannot export symbols with a leading digit: '$num'");
  }
  require Exporter;
  s/\A-/:/ for @args;
  @_ = ($self, @args);
  goto \&Exporter::import;
}

1;
