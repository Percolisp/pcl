# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# PCL FACTS OVERLAY for File::Spec::Functions (task #3201; docs/shipped-modules.md
# "The compile-time facts").  Declarations only.
package File::Spec::Functions;

# A `use lib` path is computed with these before the next line is parsed: the
# compiler may run them (each depends on its arguments and the working
# directory only).

sub canonpath :pcl_compile_time;
sub catdir :pcl_compile_time;
sub catfile :pcl_compile_time;
sub curdir :pcl_compile_time;
sub rootdir :pcl_compile_time;
sub updir :pcl_compile_time;
sub rel2abs :pcl_compile_time;

our @EXPORT = qw(canonpath catdir catfile curdir rootdir updir no_upwards
                 file_name_is_absolute path);

1;
