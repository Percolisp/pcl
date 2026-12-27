# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# PCL FACTS OVERLAY for FindBin (task #3201; docs/shipped-modules.md
# "The compile-time facts").  Declarations only.
package FindBin;

# FindBin computes these from $0 when it loads: the directory of the running
# script, and the one its symbolic links lead to.
our $Bin :pcl_script_dir;
our $Dir :pcl_script_dir;
our $RealBin :pcl_script_real_dir;
our $RealDir :pcl_script_real_dir;

1;
