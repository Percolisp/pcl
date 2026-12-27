# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# Facts for the transpiler ABOUT Test::More (docs/shipped-modules.md; read by
# Pl::Parser's prototype merge, never loaded by a program).
#
# `use_ok(MODULE, LIST)' imports from MODULE as `use MODULE LIST' would, so in a
# BEGIN block (`BEGIN { use_ok('Foo') }') its imports are in force for the rest
# of the parse: the IMPORT-DIRECTIVE fact (task #4881).

# `sub import;': Test::More has its OWN import (Test::Builder::Module's, inherited):
# the words of its `use' line are that import's arguments, never names -- `use
# Test::More qw(no_plan)' brings every prototype (#6592;
# Pl::Parser::_import_list_is_arguments).

package Test::More;

sub import;

sub use_ok ($;@) :pcl_import_directive;

1;
