# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# perl's own charnames cannot run under PCL: its _charnames.pm reads the
# 1.1 MB unicore/Name.pl, whose one string literal is past PCL's limit for a
# single top-level form, so its `import` printed "No such script" and an
# Internals::SvREADONLY notice and `viacode` / `vianame` answered empty
# (measured s543y, task #1494).  PCL's lib/ precedes perl's own library
# directories on @INC, so this shim is the one found (docs/shipped-modules.md
# step 5; it is not an XS replacement, so it carries no must-win marker and is
# not in lib/Config.pm's extension list).
#
# PCL shim for charnames.  What `use charnames LIST` DOES is a COMPILE-TIME
# fact: it chooses which names a `\N{NAME}` of the program resolves (the
# `:full` / `:short` names, a script list, `:loose`, `:alias`).  The
# TRANSPILER resolves every `\N{NAME}` its source holds -- strings, here-docs,
# patterns, s/// replacements, tr/// lists -- through perl's own charnames,
# with the unit's `use charnames` options (Pl::ExprToCL::charname_string,
# docs/ir-spec.md §3.2g), so at run time the pragma has nothing left to do:
# `import` and `unimport` are no-ops.
#
# The RUN-TIME functions are not implemented: each produces a VALUE the
# program reads, so each dies by name rather than answer wrong
# (docs/not-supported.md ns-charnames-runtime, task #5643).

package charnames;
use strict;
use warnings;

our $VERSION = '1.50';

sub import   { return }
sub unimport { return }

sub _not_supported {
  my ($what) = @_;
  die "PCL: charnames::$what is not supported (the run-time charnames API; \\N{NAME} literals are resolved at compile time)\n";
}

sub viacode        { _not_supported('viacode') }
sub vianame        { _not_supported('vianame') }
sub string_vianame { _not_supported('string_vianame') }

1;
