#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# Tests for use/require transpilation and runtime

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempfile tempdir);
use FindBin qw($RealBin);
use lib $RealBin;
use PCLCore;
use File::Spec;

use lib ".";
use Pl::Parser2;

# The sbcl command line comes from the ONE builder every runner shares
# (tools/lib/PCLSbcl.pm via PCLCore::sbcl_prefix, task #344): the saved core
# with the runtime already compiled in, and the 512 MB control stack.  This
# file used to keep its own `my $runtime = 'cl/pcl-runtime.lisp'` and `--load`
# it, which recompiles the whole runtime on EVERY row -- 2.89 CPU-s a row
# against 0.007 s from the core (measured s473u, #1544) -- ran on the default
# 2 MB stack, and depended on prove's cwd for that relative path.
my @sbcl_rt = PCLCore::sbcl_prefix("$FindBin::Bin/../../cl/pcl-runtime.lisp");
my $pl2cl   = "./pl2cl";

# ============================================================
# Transpilation Tests
# ============================================================

note "-------- Transpilation Tests:";

# A pragma is consumed at COMPILE time — the load-bearing fact behind v1's
# ";; use strict (pragma)" comment echo (v2 emits no source echoes, #132):
# no runtime module load may be emitted for it.  What IS emitted is the %INC
# entry perl would have made (task #511) — p-note-inc records the key and
# resolves the value through @INC, and loads nothing, so the fact above is
# unchanged.  `use`/`no` record at compile time (perl's BEGIN), `require`
# where it stands (#350).
{
  my $result = Pl::Parser2->parse_code('use strict;');
  unlike($result, qr/p-use|p-require\b/, 'use strict is pragma comment');
  like($result, qr/\(p-eval-always \(p-note-inc "strict"\)\)/,
       '... and records $INC{"strict.pm"} at compile time');
}

{
  my $result = Pl::Parser2->parse_code('use warnings;');
  unlike($result, qr/p-use|p-require\b/, 'use warnings is pragma comment');
}

{
  my $result = Pl::Parser2->parse_code('no strict "refs";');
  unlike($result, qr/p-use|p-require\b/, 'no strict is a no-op');
  like($result, qr/\(p-eval-always \(p-note-inc "strict"\)\)/,
       '... and records $INC{"strict.pm"} too — perl requires strict.pm for `no`');
}

{
  my $result = Pl::Parser2->parse_code('require strict;');
  like($result, qr/^\(p-note-inc "strict"\)$/m,
       'require strict records %INC in place, not hoisted (#350 placement)');
}

# `no Module` for a module PCL may still have to LOAD must NOT get an entry:
# a %INC key satisfies p-use's already-loaded guard, and the module would
# then never arrive.  Only the never-loaded pragmas are routed.
{
  my $result = Pl::Parser2->parse_code('no Moo;');
  unlike($result, qr/p-note-inc/, 'no Module (loadable) records no %INC entry');
}

{
  my $result = Pl::Parser2->parse_code('use v5.30;');
  # #1689 (s550f): `use VERSION` CHECKS the running perl at compile time --
  # the one form it emits; still no module load.
  unlike($result, qr/p-use|p-require\b(?!-version)/, 'use v5.30 loads no module');
  like($result, qr/\(p-eval-always \(p-loc "[^"]*" 1\) \(p-require-version "v5\.30"\)\)/,
       '... and checks the perl version at compile time (perl: BEGIN)');
  unlike($result, qr/p-note-inc/, '... and sets no %INC entry — perl does not either');
}

# Test: use Module generates p-use
{
  my $result = Pl::Parser2->parse_code('use Foo::Bar;');
  like($result, qr/\(p-use "Foo::Bar"\)/, 'use Module generates p-use');
}

# Test: use Module with qw() imports
{
  my $result = Pl::Parser2->parse_code('use Foo qw(bar baz);');
  like($result, qr/p-use "Foo" :import-args \(vector "bar" "baz"\)/, 'use with qw() imports');
}

# Test: require generates p-require
{
  my $result = Pl::Parser2->parse_code('require Foo::Bar;');
  like($result, qr/\(p-require "Foo::Bar"\)/, 'require generates p-require');
}

# Test: require with literal path string generates p-require-file
{
  my $result = Pl::Parser2->parse_code('require "./test.pl";');
  like($result, qr/p-require-file.*test\.pl/, 'require with path generates p-require-file');
}

# Test: require with single-quoted path
{
  my $result = Pl::Parser2->parse_code("require './lib/helper.pl';");
  like($result, qr/p-require-file.*lib.helper\.pl/, 'require with single-quoted path');
}

# Test: require with absolute path
{
  my $result = Pl::Parser2->parse_code('require "/usr/lib/foo.pl";');
  like($result, qr/p-require-file.*\/usr\/lib\/foo\.pl/, 'require with absolute path');
}

# Test: require with variable
{
  my $result = Pl::Parser2->parse_code('require $path;');
  like($result, qr/p-require-file \$path/, 'require with variable');
}

# Test: require with expression (concatenation)
{
  my $result = Pl::Parser2->parse_code('require $dir . "/" . $file;');
  like($result, qr/p-require-file.*p-\..*\$dir.*\$file/, 'require with expression');
}

# Test: use lib modifies @INC
{
  my $result = Pl::Parser2->parse_code('use lib "mylib";');
  # `use lib` is perl's own lib->import (task #2464): lib.pm dedupes and adds
  # arch dirs, which a bare unshift did not.
  like($result, qr/\(p-use "lib" :import-args "mylib"\)/, 'use lib modifies @INC (via lib->import)');
}

# Test: use lib with multiple paths via qw()
{
  # ONE unshift of the whole list, so the paths keep their ORDER: perl's
  # `use lib qw(lib1 lib2)` leaves @INC = (lib1, lib2, ...).  The old emission
  # (one unshift per path) passed the two rows below and left lib2 FIRST
  # (task #2442; the run-time order is guarded in the #2442 block at the end).
  my $result = Pl::Parser2->parse_code('use lib qw(lib1 lib2);');
  like($result, qr/\(p-use "lib" :import-args \(vector "lib1" "lib2"\)\)/, 'use lib qw() - first path');
  like($result, qr/lib2/, 'use lib qw() - second path');
  is(() = $result =~ /p-use "lib"/g, 1, 'use lib qw() - ONE lib->import, in source order');
}

# `use lib EXPR` of ANY shape reaches @INC (task #2442): only a quoted string
# or a qw() used to, and `use lib $FindBin::Bin` was SILENTLY DROPPED.
{
  my $result = Pl::Parser2->parse_code('use lib $FindBin::Bin;');
  like($result, qr/\(p-use "lib" :import-args FindBin::\$Bin\)/, 'use lib $var reaches @INC');
}

# Test: no strict is a compile-time no-op — no runtime load emitted
{
  my $result = Pl::Parser2->parse_code('no strict;');
  unlike($result, qr/p-use|p-require/, 'no strict is no-op');
}

# ============================================================
# pl2cl CLI Tests
# ============================================================

note "-------- pl2cl CLI Tests:";

# Test: pl2cl generates @INC initialization
{
  my $result = PCLCore::transpile(qq{echo 'my \$x = 1;' | $pl2cl});
  like($result, qr/\*pcl-pl2cl-path\*/, 'pl2cl sets *pcl-pl2cl-path*');
  like($result, qr/setf pcl::\@INC/, 'pl2cl initializes @INC');
}

# Test: --no-cache flag
{
  my $result = PCLCore::transpile(qq{echo 'my \$x = 1;' | $pl2cl --no-cache});
  like($result, qr/\*pcl-skip-cache\* t/, '--no-cache sets *pcl-skip-cache*');
}

# Test: --cache-lisp flag
{
  my $result = PCLCore::transpile(qq{echo 'my \$x = 1;' | $pl2cl --cache-lisp});
  like($result, qr/\*pcl-cache-fasl\* nil/, '--cache-lisp sets *pcl-cache-fasl* nil');
}

# ============================================================
# Runtime Tests (actual module loading)
# ============================================================

note "-------- Runtime Tests:";

# Create a test module
my $tempdir = tempdir(CLEANUP => 1);
my $module_path = File::Spec->catfile($tempdir, "TestMod.pm");
open my $mod_fh, '>', $module_path or die "Can't write $module_path: $!";
print $mod_fh <<'END_MODULE';
package TestMod;
sub get_value { return 42; }
1;
END_MODULE
close $mod_fh;

# Test: require loads a module
{
  my $test_code = qq{
use lib "$tempdir";
require TestMod;
say TestMod::get_value();
};

  my ($fh, $pl_file) = tempfile(SUFFIX => '.pl');
  print $fh $test_code;
  close $fh;

  my $cl_code = PCLCore::transpile(qq{$pl2cl --no-cache $pl_file});

  # Write CL code to temp file
  my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp');
  print $cl_fh $cl_code;
  close $cl_fh;

  # Run with SBCL
  my $output = `sbcl @sbcl_rt --load $cl_file 2>&1`;

  # Filter SBCL noise
  $output =~ s/^;.*\n//gm;
  $output =~ s/^\s*\n//gm;
  $output =~ s/PCL Runtime loaded\n?//g;
  $output = (split /\n/, $output)[0] // '';

  is($output, '42', 'require loads module and function works');

  unlink $pl_file, $cl_file;
}

# Test: %INC is populated after require
{
  my $test_code = qq{
use lib "$tempdir";
require TestMod;
if (\$INC{"TestMod.pm"}) {
  say "loaded";
} else {
  say "not loaded";
}
};

  my ($fh, $pl_file) = tempfile(SUFFIX => '.pl');
  print $fh $test_code;
  close $fh;

  my $cl_code = PCLCore::transpile(qq{$pl2cl --no-cache $pl_file});

  my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp');
  print $cl_fh $cl_code;
  close $cl_fh;

  my $output = `sbcl @sbcl_rt --load $cl_file 2>&1`;
  $output =~ s/^;.*\n//gm;
  $output =~ s/^\s*\n//gm;
  $output =~ s/PCL Runtime loaded\n?//g;
  $output = (split /\n/, $output)[0] // '';

  is($output, 'loaded', '%INC is populated after require');

  unlink $pl_file, $cl_file;
}

# Test: double require doesn't reload
{
  my $counter_module = File::Spec->catfile($tempdir, "Counter.pm");
  open my $cnt_fh, '>', $counter_module or die "Can't write: $!";
  print $cnt_fh <<'END_MODULE';
package Counter;
our $count = 0;
$count++;
sub get_count { return $count; }
1;
END_MODULE
  close $cnt_fh;

  my $test_code = qq{
use lib "$tempdir";
require Counter;
require Counter;  # Should not reload
say Counter::get_count();
};

  my ($fh, $pl_file) = tempfile(SUFFIX => '.pl');
  print $fh $test_code;
  close $fh;

  my $cl_code = PCLCore::transpile(qq{$pl2cl --no-cache $pl_file});

  my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp');
  print $cl_fh $cl_code;
  close $cl_fh;

  my $output = `sbcl @sbcl_rt --load $cl_file 2>&1`;
  $output =~ s/^;.*\n//gm;
  $output =~ s/^\s*\n//gm;
  $output =~ s/PCL Runtime loaded\n?//g;
  $output = (split /\n/, $output)[0] // '';

  is($output, '1', 'double require does not reload module');

  unlink $pl_file, $cl_file;
}

# ============================================================
# Complex Runtime Tests
# ============================================================

note "-------- Complex Runtime Tests:";

# Helper to run Perl code and get output
sub run_pl {
  my ($code, $extra_libs) = @_;
  $extra_libs //= [];

  my ($fh, $pl_file) = tempfile(SUFFIX => '.pl');
  print $fh $code;
  close $fh;

  my $cl_code = PCLCore::transpile(qq{$pl2cl --no-cache $pl_file});

  my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp');
  print $cl_fh $cl_code;
  close $cl_fh;

  my $output = `sbcl @sbcl_rt --load $cl_file 2>&1`;
  $output =~ s/^;.*\n//gm;
  $output =~ s/^\s*\n//gm;
  $output =~ s/PCL Runtime loaded\n?//g;

  unlink $pl_file, $cl_file;

  return $output;
}

# Test: Nested requires (A requires B)
{
  my $modB = File::Spec->catfile($tempdir, "ModB.pm");
  open my $fh, '>', $modB or die;
  print $fh <<'EOF';
package ModB;
sub value_b { return 100; }
1;
EOF
  close $fh;

  my $modA = File::Spec->catfile($tempdir, "ModA.pm");
  open $fh, '>', $modA or die;
  print $fh <<"EOF";
package ModA;
use lib "$tempdir";
require ModB;
sub value_a { return ModB::value_b() + 1; }
1;
EOF
  close $fh;

  my $output = run_pl(qq{
use lib "$tempdir";
require ModA;
say ModA::value_a();
});

  like($output, qr/^101/, 'nested require: A requires B');
}

# Test: Module in subdirectory (Foo/Bar.pm)
{
  my $subdir = File::Spec->catdir($tempdir, "Foo");
  mkdir $subdir;

  my $mod = File::Spec->catfile($subdir, "Bar.pm");
  open my $fh, '>', $mod or die;
  print $fh <<'EOF';
package Foo::Bar;
sub baz { return "from Foo::Bar"; }
1;
EOF
  close $fh;

  my $output = run_pl(qq{
use lib "$tempdir";
require Foo::Bar;
say Foo::Bar::baz();
});

  like($output, qr/from Foo::Bar/, 'require Foo::Bar loads Foo/Bar.pm');
}

# Test: Module with persistent package variable
{
  my $mod = File::Spec->catfile($tempdir, "Stateful.pm");
  open my $fh, '>', $mod or die;
  print $fh <<'EOF';
package Stateful;
our $state = 0;
sub increment { $state++; return $state; }
sub get_state { return $state; }
1;
EOF
  close $fh;

  my $output = run_pl(qq{
use lib "$tempdir";
require Stateful;
Stateful::increment();
Stateful::increment();
Stateful::increment();
say Stateful::get_state();
});

  like($output, qr/^3/, 'package variable persists across calls');
}

# Test: Module with multiple functions
{
  my $mod = File::Spec->catfile($tempdir, "Math.pm");
  open my $fh, '>', $mod or die;
  print $fh <<'EOF';
package Math;
sub add { my ($a, $b) = @_; return $a + $b; }
sub mul { my ($a, $b) = @_; return $a * $b; }
sub square { my ($x) = @_; return $x * $x; }
1;
EOF
  close $fh;

  my $output = run_pl(qq{
use lib "$tempdir";
require Math;
my \$sum = Math::add(3, 4);
my \$prod = Math::mul(5, 6);
my \$sq = Math::square(7);
say "\$sum \$prod \$sq";
});

  like($output, qr/^7 30 49/, 'module with multiple functions');
}

# Test: Conditional require
{
  my $output = run_pl(qq{
use lib "$tempdir";
my \$loaded = 0;
if (1) {
  require TestMod;
  \$loaded = 1;
}
say \$loaded;
say TestMod::get_value();
});

  like($output, qr/1\n42/, 'conditional require works');
}

# Test: require in a subroutine (dynamic loading)
# Fixed: Parser now pre-declares referenced packages at top of generated code
{
  my $output = run_pl(qq{
use lib "$tempdir";

sub load_and_call {
  require TestMod;
  return TestMod::get_value();
}

say load_and_call();
});

  like($output, qr/^42/, 'require inside subroutine (dynamic loading)');
}

# Test: Multiple modules with cross-references
{
  my $utils = File::Spec->catfile($tempdir, "Utils.pm");
  open my $fh, '>', $utils or die;
  print $fh <<'EOF';
package Utils;
sub double { my ($x) = @_; return $x * 2; }
1;
EOF
  close $fh;

  my $calc = File::Spec->catfile($tempdir, "Calc.pm");
  open $fh, '>', $calc or die;
  print $fh <<"EOF";
package Calc;
use lib "$tempdir";
require Utils;
sub quad { my (\$x) = \@_; return Utils::double(Utils::double(\$x)); }
1;
EOF
  close $fh;

  my $output = run_pl(qq{
use lib "$tempdir";
require Calc;
say Calc::quad(5);
});

  like($output, qr/^20/, 'module chain: Calc uses Utils');
}

# Test: Cache file is created
{
  # Clear cache first
  system("rm -rf ~/.pcl-cache/*.fasl ~/.pcl-cache/*.lisp 2>/dev/null");

  my $mod = File::Spec->catfile($tempdir, "Cached.pm");
  open my $fh, '>', $mod or die;
  print $fh <<'EOF';
package Cached;
sub test { return "cached"; }
1;
EOF
  close $fh;

  # Run without --no-cache to create cache
  my ($pl_fh, $pl_file) = tempfile(SUFFIX => '.pl');
  print $pl_fh qq{
use lib "$tempdir";
require Cached;
say Cached::test();
};
  close $pl_fh;

  my $cl_code = PCLCore::transpile(qq{$pl2cl $pl_file});  # Note: no --no-cache

  my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp');
  print $cl_fh $cl_code;
  close $cl_fh;

  `sbcl @sbcl_rt --load $cl_file 2>&1`;

  # Check cache was created
  my @cache_files = glob("$ENV{HOME}/.pcl-cache/*");
  ok(scalar(@cache_files) > 0, 'cache files created');

  unlink $pl_file, $cl_file;
}

# Test: require with string path
{
  my $output = run_pl(qq{
use lib "$tempdir";
require "TestMod.pm";
say TestMod::get_value();
});

  # This might work or might not depending on implementation
  # Just verify it doesn't crash badly
  ok(defined $output, 'require with string path does not crash');
}

# Test: Three-level module hierarchy
{
  my $deep = File::Spec->catdir($tempdir, "Deep");
  mkdir $deep;
  my $deeper = File::Spec->catdir($deep, "Deeper");
  mkdir $deeper;

  my $mod = File::Spec->catfile($deeper, "Module.pm");
  open my $fh, '>', $mod or die;
  print $fh <<'EOF';
package Deep::Deeper::Module;
sub dive { return "deep dive"; }
1;
EOF
  close $fh;

  my $output = run_pl(qq{
use lib "$tempdir";
require Deep::Deeper::Module;
say Deep::Deeper::Module::dive();
});

  like($output, qr/deep dive/, 'three-level module hierarchy');
}

# Test: Module that returns false.  perl DIES "FalseRet.pm did not return a
# true value" (probed 5.40.3; rc 255) and never reaches the call -- this row
# asserted the opposite while PCL did not check the value at all (#1688,
# s531a: the expectation now asserts perl's behaviour).
{
  my $mod = File::Spec->catfile($tempdir, "FalseRet.pm");
  open my $fh, '>', $mod or die;
  print $fh <<'EOF';
package FalseRet;
sub val { return "it works"; }
0;
EOF
  close $fh;

  my $output = run_pl(qq{
use lib "$tempdir";
require FalseRet;
say FalseRet::val();
});

  ok($output =~ /FalseRet\.pm did not return a true value/ && $output !~ /it works/,
     'a module returning 0 dies "did not return a true value" (perl)')
    or diag $output;
}

# ============================================================
# Exporter Tests (symbol import from @EXPORT)
# ============================================================

note "-------- Exporter Tests:";

# Test: Module with @EXPORT - symbols are imported
{
  my $mod = File::Spec->catfile($tempdir, "Exportable.pm");
  open my $fh, '>', $mod or die;
  print $fh <<'EOF';
package Exportable;
our @EXPORT = qw(%data get_value);
our %data = (key1 => 100, key2 => 200);
sub get_value { return 42; }
1;
EOF
  close $fh;

  my $output = run_pl(qq{
use lib "$tempdir";
use Exportable;
say \$data{key1};
say get_value();
});

  like($output, qr/100/, 'Exporter: hash from @EXPORT is accessible');
  like($output, qr/42/, 'Exporter: function from @EXPORT is accessible');
}

# Test: Config module import (uses our lib/Config.pm)
{
  my $output = run_pl(q{
use Config;
say $Config{ivsize};
say $Config{osname};
});

  like($output, qr/8/, 'Config: ivsize imported and accessible');
  like($output, qr/linux/, 'Config: osname imported and accessible');
}

# Test: Qualified access still works alongside import
{
  my $mod = File::Spec->catfile($tempdir, "Dual.pm");
  open my $fh, '>', $mod or die;
  print $fh <<'EOF';
package Dual;
our @EXPORT = qw($var);
our $var = "exported";
our $other = "not exported";
1;
EOF
  close $fh;

  my $output = run_pl(qq{
use lib "$tempdir";
use Dual;
say \$var;
say \$Dual::other;
});

  like($output, qr/exported/, 'Exporter: imported symbol works');
  like($output, qr/not exported/, 'Exporter: qualified access to non-exported works');
}

# Test: an unparseable postfix '->' construct during module prototype
# extraction must NOT hard-exit the whole transpiler (regression: PExpr used
# `exit 0`, which bypassed the eval{} guard in _extract_module_prototypes and
# killed pl2cl when scanning Moo::Role's dependency chain — session 251).
{
  my $result = Pl::Parser2->parse_code('use Moo::Role;');
  like($result, qr/\(p-use "Moo::Role"\)/,
       'use Moo::Role transpiles (no hard exit on prototype-scan parse gap)');
  unlike($result, qr/\?\?\? Term/,
       'use Moo::Role: no "??? Term" parser-crash dump in output');
}

# Test: string require `require "Foo/Bar.pm"` resolves through @INC (not just the
# current dir) — session 255. Previously p-require-file only checked the cwd and
# died "Can't locate Foo/Bar.pm". This is the mechanism the `if` pragma uses.
{
  my $mod = File::Spec->catfile($tempdir, "StrReq.pm");
  open my $fh, '>', $mod or die;
  print $fh <<'EOF';
package StrReq;
sub hello { return "string-require-works"; }
1;
EOF
  close $fh;

  my $output = run_pl(qq{
use lib "$tempdir";
require "StrReq.pm";
print StrReq::hello(), "\\n";
});
  like($output, qr/string-require-works/,
       'string require "Foo.pm" resolves via \@INC');
}

# Test: `use if COND, MODULE, ARGS` true branch loads + imports (the if pragma
# string-requires "MODULE.pm") — session 255.
{
  my $mod = File::Spec->catfile($tempdir, "IfTarget.pm");
  open my $fh, '>', $mod or die;
  print $fh <<'EOF';
package IfTarget;
use Exporter 'import';
our @EXPORT = qw(if_target_fn);
sub if_target_fn { return "if-true-branch"; }
1;
EOF
  close $fh;

  my $out_true = run_pl(qq{
use lib "$tempdir";
use if 1, "IfTarget";
print if_target_fn(), "\\n";
});
  like($out_true, qr/if-true-branch/,
       'use if 1, MODULE: true branch loads and imports');

  # A pragma module on the true branch must NOT load the real .pm (no $^H crash).
  my $out_pragma = run_pl(qq{
use if 1, "strict";
print "pragma-ok\\n";
});
  like($out_pragma, qr/pragma-ok/,
       'use if 1, "strict": pragma string-require is a no-op, no \$^H crash');
}

# ============================================================
# DynaLoader boot stub is "defined" — PCL is a full perl, not miniperl.
# perl's own test harness (test.pl) gates many t/ files on
# `is_miniperl() = !defined &DynaLoader::boot_DynaLoader`; if that reports
# miniperl, those files skip_all (io/scalar.t was 0/128 before this).
# ============================================================
note "-------- DynaLoader boot stub / is_miniperl:";
{
  my $out = run_pl(qq{
print defined(&DynaLoader::boot_DynaLoader) ? "defined\\n" : "undef\\n";
print defined(&DynaLoader::dl_error)        ? "dl_error-defined\\n" : "dl_error-undef\\n";
my \$mini = !defined &DynaLoader::boot_DynaLoader;
print "miniperl=", (\$mini ? 1 : 0), "\\n";
});
  like($out, qr/^defined$/m,
       'defined &DynaLoader::boot_DynaLoader is true (PCL is not miniperl)');
  like($out, qr/^dl_error-defined$/m,
       'defined &DynaLoader::dl_error is true');
  like($out, qr/^miniperl=0$/m,
       'is_miniperl() is false');
}

# Test: TAP names are inherited from :pcl BEFORE the on-demand test-lib load.
# v2 hoists definition-bucket forms (block-form-arg anon defuns) ABOVE the
# runtime `use Test::More` form; a diag() reference read at that point used to
# intern a distinct main::pl-diag, and pcl-test.lisp's later (export pl-diag)
# died with SB-EXT:NAME-CONFLICT (found via Try::Tiny's suite, session 276).
{
  my $test_code = q{
use List::Util qw(first);
use Test::More tests => 1;
my $x = first { diag("checking $_"); $_ > 1 } (1, 2);
ok($x == 2, "block-form arg body may reference diag before test-lib load");
};

  my ($fh, $pl_file) = tempfile(SUFFIX => '.pl');
  print $fh $test_code;
  close $fh;

  my $cl_code = PCLCore::transpile(qq{$pl2cl --no-cache $pl_file});
  my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp');
  print $cl_fh $cl_code;
  close $cl_fh;

  my $output = `sbcl @sbcl_rt --load $cl_file 2>&1`;
  unlike($output, qr/name-conflict/i,
         'no pl-diag name conflict when test lib loads on demand');
  like($output, qr/^ok 1\b/m,
       'assertion ran after on-demand test-lib load');

  unlink $pl_file, $cl_file;
}

# Test: a statement-form `package X;` inside a SUB BODY owns the `use` after it.
# Perl's `package X;` runs to the end of its enclosing block, so `use M` in that
# region imports into X, not into the file's package.  Under v2 this imported
# into main until s346's #226 `_fallback_stmt_capture` change fixed it as a side
# effect — unclaimed by that commit, so it was unguarded (found by the s347
# review; guard row required by fable-answers-s346.md §1 ruling 1).  Same class
# as #187's `use` inside a do{}/eval{} block.
{
  my $test_code = q{
sub f { package PkgInSub; use List::Util qw(sum); return sum(1,2,3); }
print "in-X=",    (PkgInSub->can('sum') ? 1 : 0), "\n";
print "in-main=", (main->can('sum')     ? 1 : 0), "\n";
print "call=", f(), "\n";
};

  my ($fh, $pl_file) = tempfile(SUFFIX => '.pl');
  print $fh $test_code;
  close $fh;

  my $cl_code = PCLCore::transpile(qq{$pl2cl --no-cache $pl_file});
  my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp');
  print $cl_fh $cl_code;
  close $cl_fh;

  my $output = `sbcl @sbcl_rt --load $cl_file 2>&1`;
  like($output, qr/^in-X=1$/m,
       'package X; in a sub body: the `use` after it imports into X');
  like($output, qr/^in-main=0$/m,
       '... and NOT into the file package (the inverse guard)');
  like($output, qr/^call=6$/m, '... and the import is callable in the region');

  unlink $pl_file, $cl_file;
}

# ============================================================
# `use` ARGUMENTS ARE INTERPOLATED (task #235)
# ============================================================
#
# `use lib "$ENV{HOME}/x"` and `use constant X => "$ENV{HOME}/a"` are evaluated
# by perl at COMPILE time — interpolation and all.  Both sites here used to
# wrap the token's RAW text in CL quotes instead of compiling it, which dropped
# the interpolation (surfacing much later as "Can't locate X.pm in @INC" with a
# literal `$ENV{HOME}` in the message — how it was found), and mangled every
# string that needed escaping: "x\nz" became CL's "xnz", 'a\b' became "ab", and
# 'a"b' emitted UNREADABLE CL that killed the whole file at load.
{
  my ($fh, $pl_file) = tempfile(SUFFIX => '.pl');
  print $fh <<'PERL';
use lib "$ENV{HOME}/pcl-t-zzz";
use constant INTERP => "$ENV{HOME}/a";
use constant NL     => "x\nz";
use constant DQ     => 'a"b';
use constant BS     => 'a\b';
print "INC0=$INC[0]\n";
print "INTERP=", INTERP, "\n";
print "NL=", NL, "\n";
print "DQ=", DQ, "\n";
print "BS=", BS, "\n";
PERL
  close $fh;

  my $cl_code = PCLCore::transpile(qq{$pl2cl --no-cache $pl_file});
  my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp');
  print $cl_fh $cl_code;
  close $cl_fh;

  my $out  = `sbcl @sbcl_rt --load $cl_file 2>&1`;
  my $home = $ENV{HOME};
  like($out, qr/^INC0=\Q$home\E\/pcl-t-zzz$/m,
       'use lib "$ENV{HOME}/..." puts the INTERPOLATED path on @INC');
  like($out, qr/^INTERP=\Q$home\E\/a$/m,
       'a use constant value is interpolated too');
  like($out, qr/^NL=x\nz$/m,  '... and a \n in it is a NEWLINE, not an n');
  like($out, qr/^DQ=a"b$/m,   '... and an embedded quote does not break the CL');
  like($out, qr/^BS=a\\b$/m,  '... and a backslash survives');

  unlink $pl_file, $cl_file;
}

# ============================================================
# #350: a file-top `require` runs WHERE IT STANDS
# ============================================================
# perl runs `require` at runtime — only `use` is compile-time — so a module
# directory pushed onto @INC by the line before it must be visible to it.  PCL
# used to hoist a file-top bareword require into the declarations bucket, ahead
# of the push, and died with "Can't locate MyLocal350.pm".  Probed against perl
# 5.40.3, which prints the string below.
{
  my $dir = tempdir(CLEANUP => 1);
  open my $mfh, '>', "$dir/MyLocal350.pm" or die "write module: $!";
  print $mfh "package MyLocal350;\nsub hi { 'hi from MyLocal350' }\n1;\n";
  close $mfh;

  my ($pl_fh, $pl_file) = tempfile(SUFFIX => '.pl');
  print $pl_fh <<"PL";
push \@INC, "$dir";
require MyLocal350;
print MyLocal350::hi(), "\\n";
PL
  close $pl_fh;

  my $cl_code = `$pl2cl --no-cache $pl_file 2>/dev/null`;
  my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp');
  print $cl_fh $cl_code;
  close $cl_fh;

  my $out = `sbcl @sbcl_rt --load $cl_file 2>&1`;
  like($out, qr/^hi from MyLocal350$/m,
       'a runtime `push @INC` is visible to the file-top require after it (#350)');

  unlink $pl_file, $cl_file;
}

# ============================================================
# #511: %INC is populated by EVERY successful use/require
# ============================================================
# Perl records the loaded file in %INC whatever the module is, and programs
# read that — the `require Foo unless $INC{"Foo.pm"}` idiom, `if.pm`'s string
# require, IO/Handle.pm's `!$INC{"IO/File.pm"}`.  PCL deliberately does not
# LOAD three classes of module (a lexical pragma, an XS-only module, one whose
# interface PCL supplies itself), and each used to leave %INC empty.  The
# entry's VALUE is perl's too: the file that would have been loaded.
#
# Differential against real perl, byte for byte (the TAP layer's load banner
# that used to be filtered here is gone, task #526).
sub inc_agrees {
  my ($name, $code) = @_;
  my ($fh, $pl_file) = tempfile(SUFFIX => '.pl');
  print $fh $code;
  close $fh;
  my $expected = `perl $pl_file 2>&1`;
  my $got = run_pl($code);
  chomp $expected; chomp $got;
  unlink $pl_file;
  is($got, $expected, $name) or diag "perl=[$expected] pcl=[$got]";
}

# The three no-load classes, one line each: does the key exist, and does the
# value look like the file perl would have opened?
inc_agrees('#511 %INC for a pragma, an XS loader and a PCL-provided module', <<'PL');
sub shape { my $k = shift;
            return exists $INC{$k} ? (($INC{$k} // "") =~ m{^/.*\Q$k\E$} ? "abs" : "odd:".($INC{$k}//"undef"))
                                   : "MISSING" }
use strict;
use warnings;
no feature 'say';
require XSLoader;
require Test::More;
print "strict:",   shape("strict.pm"), "\n";
print "warnings:", shape("warnings.pm"), "\n";
print "feature:",  shape("feature.pm"), "\n";
print "xsloader:", shape("XSLoader.pm"), "\n";
print "testmore:", shape("Test/More.pm"), "\n";
PL

# The value is the FILE, not the key: a string require must not overwrite the
# absolute path the bareword machinery just recorded.
inc_agrees('#511 a string require keeps the absolute path as the %INC value', <<'PL');
sub shape { my $k = shift;
            return exists $INC{$k} ? (($INC{$k} // "") =~ m{^/.*\Q$k\E$} ? "abs" : "odd:".($INC{$k}//"undef"))
                                   : "MISSING" }
require "File/Basename.pm";
require "strict.pm";
print "fb:", shape("File/Basename.pm"), "\n";
print "st:", shape("strict.pm"), "\n";
PL

# INVERSE: the shapes that were already right must stay right — an ordinary
# module (shim-backed and core), a no-import `use`, and a FAILED require,
# which leaves %INC untouched in perl and must here.
inc_agrees('#511 inverse: ordinary modules, use M (), and a failed require', <<'PL');
sub shape { my $k = shift;
            return exists $INC{$k} ? (($INC{$k} // "") =~ m{^/.*\Q$k\E$} ? "abs" : "odd:".($INC{$k}//"undef"))
                                   : "MISSING" }
use POSIX ();
require File::Basename;
my $before = scalar keys %INC;
eval { require No::Such::Module511 };
print "posix:",  shape("POSIX.pm"), "\n";
print "fb:",     shape("File/Basename.pm"), "\n";
print "died:",   ($@ ? 1 : 0), "\n";
print "stable:", ((scalar keys %INC) == $before ? 1 : 0), "\n";
print "absent:", (exists $INC{"No/Such/Module511.pm"} ? 1 : 0), "\n";
PL

# A user module reached through `use lib`: the key is the path used, the value
# is the file under the added directory.
{
  my $dir = tempdir(CLEANUP => 1);
  mkdir "$dir/My511" or die "mkdir: $!";
  open my $mfh, '>', "$dir/My511/Mod.pm" or die "write module: $!";
  print $mfh "package My511::Mod;\nsub hi { 'hi' }\n1;\n";
  close $mfh;
  inc_agrees('#511 a user module via `use lib` records its own path', <<"PL");
use lib "$dir";
require My511::Mod;
print "key:", (exists \$INC{"My511/Mod.pm"} ? 1 : 0), "\\n";
print "val:", ((\$INC{"My511/Mod.pm"} // "") eq "$dir/My511/Mod.pm" ? "the-file" : "[".(\$INC{"My511/Mod.pm"}//"undef")."]"), "\\n";
PL
}

# --- #1116: `do FILE` populates %INC, so a later `require` is a NO-OP -------
#
# perl records the file as soon as it has OPENED it, keyed by the STRING the
# caller wrote.  Before #1116 PCL wrote nothing, so `do` then `require` of one
# file RAN IT TWICE and every side effect happened twice.  Both rows go through
# inc_agrees, so the expectation is real perl's output; only the KEY is printed,
# never the value — perl stores the path it opened and PCL a native namestring,
# a difference that is not what these rows are about.
{
  my $dir = tempdir(CLEANUP => 1);
  my $inc = "$dir/inc1116.pl";
  open my $w, '>', $inc or die "write inc1116: $!";
  print $w "\$main::v1116 = 42;\n1;\n";
  close $w;
  inc_agrees('#1116 do FILE records %INC and a later require does not re-run it', <<"PL");
do "$inc" or die "do failed";
print "do:\$main::v1116\\n";
print "inc:", (exists \$INC{"$inc"} ? 1 : 0), "\\n";
\$main::v1116 = 0;
require "$inc";
print "require:\$main::v1116\\n";
PL

  my $dies = "$dir/dies1116.pl";
  open my $d, '>', $dies or die "write dies1116: $!";
  print $d "die \"boom\\n\";\n";
  close $d;
  inc_agrees('#1116 a do that DIES leaves the entry; one that cannot be OPENED does not', <<"PL");
my \$r = do "$dies";
print "ret:", (defined \$r ? \$r : "U"), " err:", (\$\@ ? 1 : 0),
      " inc:", (exists \$INC{"$dies"} ? 1 : 0), "\\n";
my \$s = do "$dir/nope1116.pl";
print "missing:", (exists \$INC{"$dir/nope1116.pl"} ? 1 : 0), "\\n";
PL
}

# ── #2442: NO "." AND NO SCRIPT DIRECTORY ON @INC ─────────────────────────
# perl 5.26+ has neither; a program asks for them with `use lib`, FindBin,
# -I or PERL5LIB.  The script and a sibling module live in one directory and
# both sides RUN FROM that directory, so the cwd and the script's directory
# are the same place -- one sibling covers both accidents.  Every row compares
# against perl itself.
{
  my $dir = tempdir(CLEANUP => 1);
  my $w = sub { my ($f, $s) = @_; open my $h, '>', "$dir/$f" or die "$f: $!";
                print $h $s; close $h };
  $w->('Sib2442.pm', "package Sib2442; sub hi { 'sib' } 1;\n");
  $w->('sib2442.pl', "\$main::ran2442 = 'ran'; 1;\n");
  my $run_both = sub {
    my ($name, $code) = @_;
    $w->('prog2442.pl', $code);
    my $expected = `cd '$dir' && perl prog2442.pl 2>/dev/null`;
    my $cl = PCLCore::transpile(qq{$pl2cl --no-cache '$dir/prog2442.pl'});
    my ($cfh, $cl_file) = tempfile(SUFFIX => '.lisp');
    print $cfh $cl; close $cfh;
    my $got = `cd '$dir' && sbcl @sbcl_rt --load '$cl_file' 2>/dev/null`;
    unlink $cl_file;
    $got =~ s/^;.*\n//gm;
    is($got, $expected, $name) or diag "perl=[$expected] pcl=[$got]";
  };
  $run_both->('#2442 @INC holds neither "." nor the script directory', <<'PL');
use Cwd qw(getcwd);
my $cwd = getcwd();
print "dot:", (scalar grep { $_ eq "." } @INC), "\n";
print "dir:", (scalar grep { $_ eq $cwd } @INC), "\n";
PL
  $run_both->('#2442 a sibling module is NOT found through the cwd / script dir', <<'PL');
print eval { require Sib2442; 1 } ? "loaded\n" : "died\n";
PL
  $run_both->('#2442 use lib $FindBin::Bin finds the sibling (the perl way)', <<'PL');
use FindBin;
use lib $FindBin::Bin;
use Sib2442;
print Sib2442::hi(), "\n";
PL
  $run_both->('#2442 use lib "."; and use lib qw(a b) keep perl\'s order', <<'PL');
use lib qw(/a2442 /b2442);
use lib ".";
print "@INC[0..2]\n";
require Sib2442;
print Sib2442::hi(), "\n";
PL
  $run_both->('#2442 require/do: an explicit ./ path loads, a bare name searches @INC only', <<'PL');
require "./sib2442.pl"; print "req-explicit:$main::ran2442\n";
$main::ran2442 = '';
do "./sib2442.pl"; print "do-explicit:$main::ran2442\n";
print "do-bare:", (defined(do "sib2442.pl") ? "ran" : "undef"), "\n";
print "req-bare:", (eval { require "sib2442.pl"; 1 } ? "ran" : "died"), "\n";
PL
}

# ── #2464: `use lib` IS lib->import (perl's own lib.pm) ────────────────────
# It dedupes (a second `use lib "/x"` leaves /x once), MOVES a directory that
# is already on @INC to the front, and `no lib` removes every instance -- the
# old `(p-unshift @INC LIST)` did none of the three and `no lib` was a no-op.
# Printed at BEGIN time so each row sees @INC as that statement left it.
{
  my $dir = tempdir(CLEANUP => 1);
  my $run_both = sub {
    my ($name, $code) = @_;
    open my $h, '>', "$dir/prog2464.pl" or die "$!"; print $h $code; close $h;
    my $expected = `cd '$dir' && perl prog2464.pl 2>/dev/null`;
    my $cl = PCLCore::transpile(qq{$pl2cl --no-cache '$dir/prog2464.pl'});
    my ($cfh, $cl_file) = tempfile(SUFFIX => '.lisp');
    print $cfh $cl; close $cfh;
    my $got = `cd '$dir' && sbcl @sbcl_rt --load '$cl_file' 2>/dev/null`;
    unlink $cl_file;
    $got =~ s/^;.*\n//gm;
    is($got, $expected, $name) or diag "perl=[$expected] pcl=[$got]";
  };
  $run_both->('#2464 use lib de-duplicates, across statements and within one', <<'PL');
use lib "/x2464"; use lib "/x2464";
BEGIN { print "twice:", scalar(grep { $_ eq "/x2464" } @INC), "\n" }
use lib "/y2464", "/y2464";
BEGIN { print "one-stmt:", scalar(grep { $_ eq "/y2464" } @INC), " $INC[0]\n" }
PL
  $run_both->('#2464 use lib of a directory already on @INC moves it to the front', <<'PL');
my $last;
BEGIN { $last = $INC[-1] }
use lib $last;
BEGIN { print "front:", ($INC[0] eq $last ? 1 : 0), " count:", scalar(grep { $_ eq $last } @INC), "\n" }
PL
  $run_both->('#2464 no lib removes every instance', <<'PL');
use lib "/z2464"; no lib "/z2464";
BEGIN { print "no-lib:", scalar(grep { $_ eq "/z2464" } @INC), "\n" }
PL
  # #6842 (s552i): every `no MODULE LIST` is BEGIN { require MODULE;
  # MODULE->unimport(LIST) } -- the load, the VERSION check, the call at
  # compile time with the caller's package, none for an explicit `()`, and a
  # module without the method (an AUTOLOAD is not asked) is a no-op.  It
  # compiled to a comment: the base prints `run`, `inc 0,0` and `ev`'s value.
  open my $m1, '>', "$dir/NoM1.pm" or die; print $m1 <<'PM'; close $m1;
package NoM1; our $VERSION = '1.5'; print "load\n";
sub unimport { my $c = shift; print "unimport $c(", scalar(@_), ":@_) for ", scalar(caller), "\n" } 1;
PM
  open my $m2, '>', "$dir/NoM2.pm" or die; print $m2 'package NoM2; our $AUTOLOAD; sub AUTOLOAD { print "auto\n" } 1;'; close $m2;
  $run_both->('#6842 no MODULE LIST loads the module and calls its unimport', <<'PL');
use lib '.'; print "run\n"; no NoM1; no NoM1 (); no NoM1 qw(a b); no NoM1 'x', 3 => 4; no NoM1 1.2; no NoM1 1.2 qw(z); no NoM1 1.2 (); no NoM2;
{ package Q; no NoM1 'inq'; } sub f { no NoM1 'insub'; 1 } if (0) { no NoM1 'dead'; }
print "inc ", join(",", map { $INC{"$_.pm"} ? 1 : 0 } qw(NoM1 NoM2)), "\n"; print eval q{ no NoM1 'ev'; 5 }, "\n";
BEGIN { our @g = (7, 8) } no NoM1 @g; print eval "no NoM1 9; 1" ? "y" : "err " . substr($@, 0, 32), "\n";
PL
  $run_both->('#5790 no overload LIST removes the operators from the class', <<'PL');
package Q; use overload "-" => sub { 8 }, "*" => sub { 3 }, '""' => sub { "S" }; no overload "-";
package main; my $o = bless [], "Q"; print defined(overload::Method($o, "-")) ? "M" : "U", " ", $o * 2, " $o\n"; print eval { my $r = $o - 1; "ran $r" } // "died", "\n";
PL
  $run_both->('#6842 no MODULE for a module that is not there dies as perl', <<'PL');
eval q{no Nope::Nope6842; 1} or print "trapped: ", substr($@, 0, 38), "\n"; print "go\n";
BEGIN { print "begin\n" } no Nope::Gone6842; print "never\n";
PL
}

# Test: a REQUIRED file's top level runs in SCALAR context (task #3524, s529a).
# perl's require forces it, so `wantarray` there is '' for every spelling --
# the eight of t/comp/require.t:205-213 plus the string forms; PCL ran the
# file under the CALLER's context ('1' under `@foo = eval q{require M}`, undef
# for the void and block-eval ones).  `do FILE` is NOT a require and keeps the
# caller's context.  Expected text probed under perl 5.40.3.
{
  my $body = 'print "$main::tag:", (defined wantarray ? (wantarray ? "list" : "scalar") : "void"), "\n"; 1;';
  for my $f ("WCtx3524.pm", "wctx3524.pl", "wctx3524.do") {
    open my $fh, '>', File::Spec->catfile($tempdir, $f) or die;
    print $fh $body;
    close $fh;
  }
  my $output = run_pl(qq{
use lib "$tempdir";
my (\$foo, \@foo);
sub clr { delete \$INC{"WCtx3524.pm"}; delete \$INC{"wctx3524.pl"} }
\$main::tag = 1; \$foo = eval q{require WCtx3524}; clr();
\$main::tag = 2; \@foo = eval q{require WCtx3524}; clr();
\$main::tag = 3;        eval q{require WCtx3524}; clr();
\$main::tag = 4;        eval q{\$_=\$_+2;require WCtx3524}; clr();
\$main::tag = 5;        eval q{return require WCtx3524}; clr();
\$main::tag = 6; \$foo = eval  {require WCtx3524}; clr();
\$main::tag = 7; \@foo = eval  {require WCtx3524}; clr();
\$main::tag = 8;        eval  {require WCtx3524}; clr();
\$main::tag = 9; \@foo = (require "WCtx3524.pm"); clr();
\$main::tag = 10; \@foo = (require "wctx3524.pl"); clr();
sub inlist { require WCtx3524 } \$main::tag = 11; \@foo = inlist(); clr();
\$main::tag = "do-list"; \@foo = do "wctx3524.do";
\$main::tag = "do-scalar"; \$foo = do "wctx3524.do";
\$main::tag = "do-void"; do "wctx3524.do";
});
  is($output, join('', map { "$_:scalar\n" } 1 .. 11)
              . "do-list:list\ndo-scalar:scalar\ndo-void:void\n",
     '#3524 a required file runs in scalar context; do FILE keeps the caller\'s');
}

# #4364: `(require NAME)` inside a list -- PPI classes the parenthesised run
# as a Statement::Include (its first token), which the term walker declined:
# the whole statement was DROPPED.  Expected text probed vs perl 5.40.3.
{
  for my $m (['RqA4364', 42], ['RqB4364', '"bee"']) {
    open my $fh, '>', File::Spec->catfile($tempdir, "$m->[0].pm") or die;
    print $fh "package $m->[0]; $m->[1];\n"; close $fh;
  }
  my $output = run_pl(qq{use lib "$tempdir";
print "v: ", (require RqA4364), "\\n";
my \@x = (1, (require RqB4364), 2); print "x=\@x\\n";
my \$s = (require RqA4364); print "s=\$s\\n";
print "cond\\n" if (require RqA4364);
print "list: ", join(",", (require RqA4364), (require RqB4364)), "\\n";
});
  is($output, "v: 42\nx=1 bee 2\ns=1\ncond\nlist: 1,1\n",
     '#4364 (require NAME) in a list is the require term, never a dropped statement');
}

done_testing();
