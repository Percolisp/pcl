# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# pcl-shim: must-win -- the runtime supplies Test::More itself and never loads any Test/More.pm; this file is only read for prototypes.  This shim is found BEFORE @INC is
# searched, so a PERL5LIB or -I copy of the real module cannot shadow it
# (task #2462, docs/ir-spec.md 9, docs/shipped-modules.md).

# Test::More — PROTOTYPE-ONLY shim for PCL.
#
# PCL provides the actual Test::More TAP implementation INTERNALLY: `use
# Test::More` is intercepted by the runtime (cl/pcl-runtime.lisp) to load the
# TAP layer in cl/pcl-test.lisp.  This file is therefore NOT loaded at run time
# — it exists so the transpiler's prototype extractor
# (Pl::Parser::_extract_module_prototypes) can learn the assertion prototypes.
#
# Why it matters: the comparison assertions take their value arguments in
# SCALAR context (Perl prototypes ($$;$) etc.).  Without these prototypes the
# parser evaluates e.g. `is(try { 42 }, 42)` in the caller's (void) context, so
# wantarray() reports undef inside the callee and a context-sensitive argument
# (Try::Tiny's try, a bare `eval {}`, sort/reverse, …) returns the wrong thing.
# child_context() reads the `$` slots from here and imposes scalar context.
#
# Only the prototypes are declared (forward declarations, no bodies).  List/ref
# assertions (is_deeply, diag, note, plan, …) have no scalar-forcing prototype
# and are intentionally omitted — their arguments correctly inherit list/normal
# context.

package Test::More;

our $VERSION = '1.302199';

# Test::More has its OWN import (Test::Builder::Module's): the words of its
# `use` line are arguments of that import, never names -- `use Test::More
# qw(no_plan)` / `(skip_all => $why)` still brings every prototype below
# (#6592; Pl::Parser::_import_list_is_arguments).
sub import;

sub ok      ($;$);
sub is      ($$;$);
sub isnt    ($$;$);
sub like    ($$;$);
sub unlike  ($$;$);
sub cmp_ok  ($$$;$);
sub isa_ok  ($$;$);
sub can_ok  ($@);    # #3245: the CLASS slot is `$` -- can_ok(@a) reads the COUNT
# `use_ok(MODULE, LIST)` imports from MODULE as `use MODULE LIST` would, so in
# a BEGIN block (`BEGIN { use_ok('Foo') }`) its imports are in force for the
# rest of the parse: the IMPORT-DIRECTIVE fact (task #4881,
# docs/shipped-modules.md).  The attribute is PCL's: perl never loads this file.
sub use_ok  ($;@) :pcl_import_directive;
sub require_ok ($);
sub BAIL_OUT ($);
# pass / fail take their NAME in scalar context, as Test::More declares them:
# `pass(reverse "ab", "cd")` is the row `dcba` (s545b, #5882 -- without the
# prototype the list reached the TAP layer whole and named the row ARRAY(0x..)).
sub pass (;$);
sub fail (;$);

1;
