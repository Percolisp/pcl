#          -*-Mode: CPerl -*-
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# Test prototype extraction and & (block argument) handling

use v5.32;
use strict;
use warnings;

use lib ".";

use FindBin ();
use lib "$FindBin::RealBin/../..";
use Pl::VendorPPI;   # PPI, from vendor/PPI/lib (s527a)
use Test::More;

BEGIN { use_ok('Pl::Parser2') };
BEGIN { use_ok('Pl::Environment') };
BEGIN { use_ok('Pl::PExpr') };
BEGIN { use_ok('Pl::ExprToCL') };


# ============================================================
diag "";
diag "-------- Old-style Prototype Extraction:";

# Helper to parse a sub and extract prototype info
sub get_prototype_info {
  my $code = shift;

    my $parser = Pl::Parser2->new(code => $code);
  $parser->parse;

  return $parser->environment;
}

# Test basic prototypes
{
  my $env = get_prototype_info('sub foo ($$) { }');
  my $proto = $env->get_prototype('foo');
  ok($proto, 'foo prototype extracted');
  is($proto->{is_proto}, 1, 'foo is old-style prototype');
  is($proto->{min_params}, 2, 'foo has 2 required params');
  ok(!$proto->{has_block_arg}, 'foo has no block arg');
}

{
  my $env = get_prototype_info('sub bar (&) { }');
  my $proto = $env->get_prototype('bar');
  ok($proto, 'bar prototype extracted');
  is($proto->{is_proto}, 1, 'bar is old-style prototype');
  ok($proto->{has_block_arg}, 'bar has block arg');
}

{
  my $env = get_prototype_info('sub baz (&;@) { }');
  my $proto = $env->get_prototype('baz');
  ok($proto, 'baz prototype extracted');
  ok($proto->{has_block_arg}, 'baz has block arg (with optional list)');
  is($proto->{proto_string}, '&;@', 'baz proto_string preserved');
}

{
  my $env = get_prototype_info('sub quux ($&) { }');
  my $proto = $env->get_prototype('quux');
  ok($proto, 'quux prototype extracted');
  ok($proto->{has_block_arg}, 'quux has block arg (not first)');
}


# ============================================================
diag "";
diag "-------- Prototype from use'd Module:";

# Create a test module with prototyped subs
my $test_module_dir = "/tmp/pcl_proto_test_$$";
mkdir $test_module_dir;

# Write a module with a prototyped sub
{
  open my $fh, '>', "$test_module_dir/ProtoTest.pm" or die $!;
  print $fh <<'END_MODULE';
package ProtoTest;
use strict;
use warnings;

sub try_it (&;@) {
    my ($block, @rest) = @_;
    return $block->(@rest);
}

sub normal_sub {
    return 42;
}

1;
END_MODULE
  close $fh;
}

# Test that we can extract prototypes from the module
{
  my $code = qq{
    use lib "$test_module_dir";
    use ProtoTest;
    try_it { print "hello" };
  };

    my $parser = Pl::Parser2->new(code => $code);
  my $env = $parser->environment;

  eval { $parser->parse() };
  ok(!$@, 'Parser handles use with prototyped module') or diag $@;

  # Verify prototype was imported
  my $proto = $env->get_prototype('try_it');
  ok($proto, 'try_it prototype imported from module');
  ok($proto && $proto->{has_block_arg}, 'try_it has block arg');
  is($proto && $proto->{proto_string}, '&;@', 'try_it proto_string correct');
}


# ============================================================
diag "";
diag "-------- Block-to-Sub Conversion with & Prototype:";

# Helper to transpile and check output
sub transpile {
  my $code = shift;

    return Pl::Parser2->parse_code($code);
}

# Test that sub with & prototype can be called with block
{
  my $cl = transpile(<<'END_PERL');
sub wrapper (&) {
    my $block = shift;
    $block->();
}

wrapper { print "inside"; };
END_PERL

  # The call 'wrapper { print "inside" }' should be converted to
  # 'wrapper(sub { print "inside" })' internally
  like($cl, qr/wrapper/, 'wrapper call present');
  # For now, just check it transpiles without error
  ok(defined $cl, 'Code with & prototype transpiles');
}

# Test that module-imported prototype triggers block conversion
{
  my $code = qq{
    use lib "$test_module_dir";
    use ProtoTest;
    my \$result = try_it { return 42; };
  };

    my $cl = Pl::Parser2->parse_code($code);

  # Verify try_it is called as a function (not method call on block)
  like($cl, qr/try_it|try-it/i, 'try_it function call present');
  # Should have a function reference or lambda for the block
  like($cl, qr/lambda|defun|func[_-]ref/i, 'block converted to function');
}


# ============================================================
diag "";
diag "-------- Multiple & Arguments and Edge Cases:";

# Test multiple blocks in prototype (&;&)
{
  my $env = get_prototype_info('sub double_block (&;&) { }');
  my $proto = $env->get_prototype('double_block');
  ok($proto, 'double_block prototype extracted');
  ok($proto->{has_block_arg}, 'double_block has block arg');
  is($proto->{proto_string}, '&;&', 'double_block proto_string correct');
}

# Test & at end of prototype
{
  my $env = get_prototype_info('sub block_last ($$&) { }');
  my $proto = $env->get_prototype('block_last');
  ok($proto, 'block_last prototype extracted');
  ok($proto->{has_block_arg}, 'block_last has block arg (at end)');
}

# Test & mixed with other types
{
  my $env = get_prototype_info('sub mixed_proto (&$@) { }');
  my $proto = $env->get_prototype('mixed_proto');
  ok($proto, 'mixed_proto extracted');
  ok($proto->{has_block_arg}, 'mixed_proto has block arg');
  is($proto->{min_params}, 2, 'mixed_proto has 2 required params (& and $)');
}

# Test that new-style signatures don't have has_block_arg
{
  my $env = get_prototype_info('sub new_style ($x, $y) { }');
  my $proto = $env->get_prototype('new_style');
  ok($proto, 'new_style prototype extracted');
  ok(!$proto->{has_block_arg}, 'new_style signature has no block arg');
  ok(!$proto->{is_proto}, 'new_style is not old-style prototype');
}


# ============================================================
diag "";
diag "-------- Chained Prototype Calls:";

# Test that block is properly parsed in assignment context
{
  my $cl = transpile(<<'END_PERL');
sub execute (&) {
    my $block = shift;
    return $block->();
}

my $result = execute { return 42; };
END_PERL

  like($cl, qr/execute/, 'execute call present');
  like($cl, qr/\$result/, 'result variable present');
  ok(defined $cl, 'Chained prototype call transpiles');
}


# ============================================================
diag "";
diag "-------- Recursive Module Import:";

# Create a module that uses another module with prototypes
{
  open my $fh, '>', "$test_module_dir/ProtoHelper.pm" or die $!;
  print $fh <<'END_MODULE';
package ProtoHelper;
use strict;
use warnings;

sub helper_block (&) {
    my $block = shift;
    return $block->();
}

1;
END_MODULE
  close $fh;
}

{
  open my $fh, '>', "$test_module_dir/ProtoUser.pm" or die $!;
  print $fh <<'END_MODULE';
package ProtoUser;
use strict;
use warnings;
use ProtoHelper;

sub user_block (&;@) {
    my ($block, @rest) = @_;
    return helper_block { $block->(@rest) };
}

1;
END_MODULE
  close $fh;
}

# Test that recursive module imports work
{
  my $code = qq{
    use lib "$test_module_dir";
    use ProtoUser;
    my \$x = user_block { return 1; };
  };

    my $parser = Pl::Parser2->new(code => $code);
  my $env = $parser->environment;

  eval { $parser->parse() };
  ok(!$@, 'Recursive module import works') or diag $@;

  my $proto = $env->get_prototype('user_block');
  ok($proto, 'user_block prototype imported from nested module');
  ok($proto && $proto->{has_block_arg}, 'user_block has block arg');
}


# ============================================================
diag "";
diag "-------- Complex Prototype Patterns:";

# Test all reference types in one prototype
{
  my $env = get_prototype_info('sub all_refs(\$\@\%) { }');
  my $proto = $env->get_prototype('all_refs');
  ok($proto, 'all_refs prototype extracted');
  is($proto->{proto_string}, '\$\@\%', 'all_refs proto_string preserved');
  is(scalar @{$proto->{params}}, 3, 'all_refs has 3 params');
  is($proto->{params}[0]{proto_type}, '\$', 'first param is \$');
  is($proto->{params}[1]{proto_type}, '\@', 'second param is \@');
  is($proto->{params}[2]{proto_type}, '\%', 'third param is \%');
}

# Test optional reference params
{
  my $env = get_prototype_info('sub opt_ref(\@;\%) { }');
  my $proto = $env->get_prototype('opt_ref');
  ok($proto, 'opt_ref prototype extracted');
  is($proto->{min_params}, 1, 'opt_ref has 1 required param (before ;)');
  is($proto->{proto_string}, '\@;\%', 'opt_ref proto_string preserved');
}

# Test glob reference \*
{
  my $env = get_prototype_info('sub glob_ref(\*) { }');
  my $proto = $env->get_prototype('glob_ref');
  ok($proto, 'glob_ref prototype extracted');
  is($proto->{params}[0]{proto_type}, '\*', 'glob_ref has \* param');
}

# Test complex mixed prototype
{
  my $env = get_prototype_info('sub complex($\@$$\%;@) { }');
  my $proto = $env->get_prototype('complex');
  ok($proto, 'complex prototype extracted');
  is($proto->{min_params}, 5, 'complex has 5 required params');
  is($proto->{params}[0]{proto_type}, '$', 'param 0 is $');
  is($proto->{params}[1]{proto_type}, '\@', 'param 1 is \@');
  is($proto->{params}[2]{proto_type}, '$', 'param 2 is $');
  is($proto->{params}[3]{proto_type}, '$', 'param 3 is $');
  is($proto->{params}[4]{proto_type}, '\%', 'param 4 is \%');
}

# Test underscore prototype (_)
{
  my $env = get_prototype_info('sub with_underscore(_) { }');
  my $proto = $env->get_prototype('with_underscore');
  ok($proto, 'with_underscore prototype extracted');
  is($proto->{params}[0]{proto_type}, '_', 'underscore param recognized');
}

# Test empty prototype ()
{
  my $env = get_prototype_info('sub no_args() { }');
  my $proto = $env->get_prototype('no_args');
  ok($proto, 'no_args prototype extracted');
  is($proto->{min_params}, 0, 'no_args has 0 params');
  is(scalar @{$proto->{params}}, 0, 'no_args params array is empty');
}


# ============================================================
diag "";
diag "-------- Module Import with Reference Prototypes:";

# Create a module with reference prototypes
{
  open my $fh, '>', "$test_module_dir/RefProto.pm" or die $!;
  print $fh <<'END_MODULE';
package RefProto;
use strict;
use warnings;

sub modify_array(\@) {
    my $arr_ref = shift;
    push @$arr_ref, 'added';
    return scalar @$arr_ref;
}

sub modify_hash(\%) {
    my $hash_ref = shift;
    $hash_ref->{modified} = 1;
    return keys %$hash_ref;
}

sub modify_scalar(\$) {
    my $scalar_ref = shift;
    $$scalar_ref .= '_modified';
    return $$scalar_ref;
}

sub mixed_refs($\@\%$) {
    my ($prefix, $arr_ref, $hash_ref, $suffix) = @_;
    return $prefix . scalar(@$arr_ref) . scalar(keys %$hash_ref) . $suffix;
}

1;
END_MODULE
  close $fh;
}

# Test that reference prototypes are imported from module
{
  my $code = qq{
    use lib "$test_module_dir";
    use RefProto;
  };

    my $parser = Pl::Parser2->new(code => $code);
  my $env = $parser->environment;

  eval { $parser->parse() };
  ok(!$@, 'RefProto module loads without error') or diag $@;

  # Check modify_array prototype
  my $proto = $env->get_prototype('modify_array');
  ok($proto, 'modify_array prototype imported');
  is($proto->{proto_string}, '\@', 'modify_array has \@ prototype');
  ok($proto->{params}[0]{proto_type} eq '\@', 'modify_array param is \@');

  # Check modify_hash prototype
  $proto = $env->get_prototype('modify_hash');
  ok($proto, 'modify_hash prototype imported');
  is($proto->{proto_string}, '\%', 'modify_hash has \% prototype');

  # Check modify_scalar prototype
  $proto = $env->get_prototype('modify_scalar');
  ok($proto, 'modify_scalar prototype imported');
  is($proto->{proto_string}, '\$', 'modify_scalar has \$ prototype');

  # Check mixed_refs prototype
  $proto = $env->get_prototype('mixed_refs');
  ok($proto, 'mixed_refs prototype imported');
  is($proto->{proto_string}, '$\@\%$', 'mixed_refs has complex prototype');
  is($proto->{min_params}, 4, 'mixed_refs has 4 required params');
}

# Test that auto-boxing works with imported prototypes
{
  my $code = qq{
    use lib "$test_module_dir";
    use RefProto;
    my \@arr = (1, 2, 3);
    my \%hash = (a => 1);
    my \$scalar = "test";
    modify_array(\@arr);
    modify_hash(\%hash);
    modify_scalar(\$scalar);
  };

    my $cl = Pl::Parser2->parse_code($code);

  like($cl, qr/pl-modify_array \(p-backslash \@arr\)/,
       'modify_array call auto-boxes array from imported module');
  like($cl, qr/pl-modify_hash \(p-backslash %hash\)/,
       'modify_hash call auto-boxes hash from imported module');
  like($cl, qr/pl-modify_scalar \(p-backslash \$scalar\)/,
       'modify_scalar call auto-boxes scalar from imported module');
}

# Test mixed_refs with imported prototype
{
  my $code = qq{
    use lib "$test_module_dir";
    use RefProto;
    my \@data = (1, 2);
    my \%info = (x => 1);
    mixed_refs("pre", \@data, \%info, "post");
  };

    my $cl = Pl::Parser2->parse_code($code);

  like($cl, qr/pl-mixed_refs "pre" \(p-backslash \@data\) \(p-backslash %info\) "post"/,
       'mixed_refs auto-boxes only reference params (positions 2 and 3)');
}


# ============================================================
diag "";
diag "-------- Prototype Override and Shadowing:";

# Test that local sub definition overrides imported prototype
{
  my $code = qq{
    use lib "$test_module_dir";
    use RefProto;

    # Local definition with different prototype
    sub modify_array(\\\$) {
        my \$ref = shift;
        return \$\$ref;
    }

    my \$s = "test";
    modify_array(\$s);
  };

  my $parser = Pl::Parser2->new(code => $code);
  my $cl  = $parser->parse;
  my $env = $parser->environment;

  # The local definition should take precedence
  my $proto = $env->get_prototype('modify_array');
  is($proto->{proto_string}, '\$', 'Local prototype overrides imported');

  # Call should auto-box scalar, not array
  like($cl, qr/pl-modify_array \(p-backslash \$s\)/,
       'Call uses local prototype, not imported');
}


# ============================================================
diag "";
diag "-------- Edge Cases with Prototypes:";

# Test calling function before definition (prototype not yet known)
{
  my $cl = transpile(<<'END_PERL');
# Call before definition - no auto-boxing expected
early_call(@arr);

sub early_call(\@) {
    my $ref = shift;
}
END_PERL

  # PERL SEMANTICS: a prototype applies only to calls compiled AFTER its
  # declaration — the forward call must flatten @arr, not pass a ref.  v1
  # matched this by processing statements in order; v2's prototype
  # pre-scan applied it retroactively to the earlier call (task #256) until
  # the lookup became position-aware (task #2871, s513b).
  unlike($cl, qr/early_call \(p-backslash/,
         'Call before prototype definition does not auto-box');
}

# Test that non-symbol arguments are not auto-boxed
{
  my $cl = transpile(<<'END_PERL');
sub takes_array_ref(\@) { }
takes_array_ref([1, 2, 3]);  # Anonymous array ref, not @array
END_PERL

  # Anonymous array ref should not be wrapped
  unlike($cl, qr/p-backslash \(vector/,
         'Anonymous array ref is not auto-boxed');
}

# Test function call result as argument (not auto-boxed)
{
  my $cl = transpile(<<'END_PERL');
sub takes_scalar_ref(\$) { }
sub get_scalar { return "value"; }
takes_scalar_ref(get_scalar());
END_PERL

  # Function call result should not be auto-boxed
  unlike($cl, qr/p-backslash \(p-get_scalar/,
         'Function call result is not auto-boxed');
}


# ============================================================
diag "";
diag "-------- Reference Prototype Auto-boxing:";

# Test \@ prototype auto-boxes array argument
{
  my $cl = transpile(<<'END_PERL');
sub ref_array(\@) {
    my $arr_ref = shift;
    print @$arr_ref;
}
my @arr = (1, 2, 3);
ref_array(@arr);
END_PERL

  like($cl, qr/p-backslash \@arr/, '\@ prototype auto-boxes array arg');
}

# Test \% prototype auto-boxes hash argument
{
  my $cl = transpile(<<'END_PERL');
sub ref_hash(\%) {
    my $hash_ref = shift;
}
my %h = (a => 1);
ref_hash(%h);
END_PERL

  like($cl, qr/p-backslash %h/, '\% prototype auto-boxes hash arg');
}

# Test \$ prototype auto-boxes scalar argument
{
  my $cl = transpile(<<'END_PERL');
sub ref_scalar(\$) {
    my $scalar_ref = shift;
}
my $s = "test";
ref_scalar($s);
END_PERL

  like($cl, qr/p-backslash \$s/, '\$ prototype auto-boxes scalar arg');
}

# Test mixed prototype with reference
{
  my $cl = transpile(<<'END_PERL');
sub mixed_ref($\@$) {
    my ($x, $arr_ref, $y) = @_;
}
my @data = (1, 2);
mixed_ref(1, @data, 2);
END_PERL

  # Only @data (second arg) should be auto-boxed
  like($cl, qr/pl-mixed_ref 1 \(p-backslash \@data\) 2/,
       'Mixed prototype auto-boxes only the reference param');
}

# Test that explicit reference is not double-wrapped
{
  my $cl = transpile(<<'END_PERL');
sub ref_array(\@) { }
my @arr = (1, 2);
ref_array(\@arr);
END_PERL

  # When explicitly passing \@arr, it should not be wrapped again
  # (The backslash is part of the call, not auto-added)
  unlike($cl, qr/p-backslash \(p-backslash/,
         'Explicit reference is not double-wrapped');
}


# ============================================================
diag "";
diag "-------- Unique Parameter Names (Issue: duplicate \$ params):";

# Test that $$$ generates unique parameter names, not ($ $ $)
{
  my $code = 'sub takes_three($$$) { my ($p1,$p2,$p3)=@_; }';
  my $parser = Pl::Parser2->new(code => $code);
  my $env = $parser->environment;
  my $cl  = $parser->parse;

  # Should NOT have duplicate param names like ($ $ $)
  unlike($cl, qr/\(p-sub pl-takes_three \(\$ \$ \$\)/,
         'Prototype $$$ does not generate duplicate $ param names');

  # Old-style prototypes use &rest %_args (body accesses @_)
  # (`:writes-args nil` since #2860: a prototyped sub carries its proven
  # writes_args fact -- `my (...) = @_` is a read.)
  like($cl, qr/\(p-sub pl-takes_three\s+\(&rest %_args\)\s+\(:writes-args nil :prototype "\$\$\$" :needs \(\)\)/,
       'Prototype $$$ uses &rest pattern for @_ access, and says so on the definition');

  # The proto_type should preserve original
  my $proto = $env->get_prototype('takes_three');
  is($proto->{params}[0]{proto_type}, '$', 'param 0 proto_type is $');
  is($proto->{params}[1]{proto_type}, '$', 'param 1 proto_type is $');
  is($proto->{params}[2]{proto_type}, '$', 'param 2 proto_type is $');
}

# Test * (typeglob) prototype is NOT skipped
{
  my $code = 'sub with_glob(*@) { }';
  my $parser = Pl::Parser2->new(code => $code);
  my $env = $parser->environment;
  my $cl  = $parser->parse;

  # Should have parameters for both * and @
  my $proto = $env->get_prototype('with_glob');
  is(scalar @{$proto->{params}}, 2, '*@ has 2 params');
  is($proto->{params}[0]{proto_type}, '*', 'first param proto_type is *');
  is($proto->{params}[1]{proto_type}, '@', 'second param proto_type is @');

  # Old-style prototypes use &rest (body accesses @_).  \s+, not one space: the
  # printer breaks the form onto lines when it is long (s507b: the empty body
  # now ends in (p-return-empty)), and the lambda list is the claim here.
  like($cl, qr/\(p-sub pl-with_glob\s+\(&rest %_args\)/,
       '*@ prototype uses &rest pattern for @_ access');
}


# ============================================================
diag "";
diag "-------- Top-level POD in a let-bound block (task #353):";

# A module whose prototypes were SILENTLY LOST.  The sub-hoist pre-pass in
# Parser::_process_block walks `children` (which includes INSIGNIFICANT tokens)
# and skipped only Whitespace and Comment by class name — so a PPI::Token::Pod
# reached a `find` call, which is a PPI::Node method.  The die was caught by
# _extract_module_prototypes, reported once as "Failed to extract prototypes
# from <Module>", and undef was cached: EVERY prototype in the module became
# invisible to the compiler.  Real victim: Unicode::UCD, in six companion files.
# The pre-pass only runs when the block has let-bound vars and a sub is CALLED
# before its definition, which is why most POD-carrying modules never hit it.
{
  open my $fh, '>', "$test_module_dir/PodProto.pm" or die $!;
  print $fh <<'END_MODULE';
package PodProto;
use strict;

{
  my $counter = 0;
  sub bump ($) { $counter += $_[0]; readout(); }

=head1 NAME

PodProto - top-level POD inside a block that binds a lexical

=cut

  sub readout { $counter }
}
1;
END_MODULE
  close $fh;

  my $code = qq{
    use lib "$test_module_dir";
    use PodProto;
    bump 1;
  };
  my $parser = Pl::Parser2->new(code => $code);
  my $env = $parser->environment;
  eval { $parser->parse() };
  ok(!$@, 'parser handles a module with POD inside a let-bound block') or diag $@;

  my $proto = $env->get_prototype('bump');
  ok($proto, 'prototype extracted despite the top-level POD (task #353)');
  is($proto && $proto->{proto_string}, '$', 'bump proto_string is $');
}


# ============================================================
diag "";
diag "-------- The prototype-collection FACTS walk (task #391, s412):";
# A use'd module's contribution is gathered by Pl::Parser::collect_prototypes,
# a document walk that reads only sub heads / includes / `use constant` —
# never the bodies (v1's whole-file walk in collect mode is gone).  Every
# registration shape v1's walk found must still be found, in document order:
# a sub inside a BEGIN block, inside a nested block, a NAMED sub nested in a
# sub body, one declared inside an anon-sub body in an expression statement,
# `use constant` (scalar and hash forms), a `:prototype` attribute, a
# signature (in its own module — under `use feature 'signatures'` perl reads
# `sub f (&@)` as a signature and dies, so prototypes and signatures never
# share a file), and a TRANSITIVE `use` of another module (its exports merge in).
{
  open my $fh, '>', "$test_module_dir/FactsInner.pm" or die $!;
  print $fh <<'END_MODULE';
package FactsInner;
use strict;
our @EXPORT = qw(inner_plain inner_proto);
sub inner_plain { 1 }
sub inner_proto ($$) { 2 }
1;
END_MODULE
  close $fh;
  open $fh, '>', "$test_module_dir/FactsWalk.pm" or die $!;
  print $fh <<'END_MODULE';
package FactsWalk;
use strict;
use warnings;
use FactsInner;
use FactsSig;
use constant PI => 3.14;
use constant { ALPHA => 1, BETA => 2 };
sub top_level (&@) { 1 }
BEGIN { sub in_begin ($) { 1 } }
{ sub in_block (\@) { 1 } }
sub outer { sub nested_named (;$) { 1 } return 1 }
my $anon = sub { sub in_anon_body ($$$) { 1 } };
sub attr :prototype($;$) { 1 }
1;
END_MODULE
  close $fh;
  open $fh, '>', "$test_module_dir/FactsSig.pm" or die $!;
  print $fh <<'END_MODULE';
package FactsSig;
use strict;
use feature 'signatures';
no warnings 'experimental::signatures';
our @EXPORT = qw(sig);
sub sig ($x, $y = 2) { $x + $y }
1;
END_MODULE
  close $fh;

  my $code = qq{
    use lib "$test_module_dir";
    use FactsWalk;
    1;
  };
  my $parser = Pl::Parser2->new(code => $code);
  my $env = $parser->environment;
  eval { $parser->parse() };
  ok(!$@, 'facts walk: the module parses') or diag $@;
  # The MODULE's own record set (what the walk collected — memoized, so this
  # is the same env the user's merge read):
  my $menv = $parser->fallback_parser->_extract_module_prototypes('FactsWalk');
  ok($menv, 'facts walk: FactsWalk was extracted') or diag 'no module env';
  # (A record belongs to its package, #8652: the module's is asked by name.)
  my %want = (top_level => '&@', in_begin => '$', in_block => '\@',
              nested_named => ';$', in_anon_body => '$$$', attr => '$;$');
  for my $name (sort keys %want) {
    my $p = $menv && $menv->get_prototype("FactsWalk::$name");
    ok($p && $p->{is_proto} && ($p->{proto_string} // '') eq $want{$name},
       "facts walk: sub $name collected with prototype ($want{$name})")
      or diag explain $p;
  }
  for my $c (qw(PI ALPHA BETA)) {
    my $p = $menv && $menv->get_prototype("FactsWalk::$c");
    ok($p && $p->{min_params} == 0 && !@{ $p->{params} // [] },
       "facts walk: use constant $c collected as a zero-arg term") or diag explain $p;
  }
  my $sig = $menv && $menv->get_prototype('FactsWalk::sig');
  ok($sig && !$sig->{is_proto} && @{ $sig->{params} // [] } == 2,
     'facts walk: a signature sub (exported by FactsSig, use\'d by FactsWalk) records its two params')
    or diag explain $sig;
  ok($menv && $menv->get_prototype('FactsWalk::inner_plain'),
     'facts walk: a TRANSITIVE use (FactsInner) merges its plain @EXPORT sub into the module env');
  ok($menv && !$menv->get_prototype('BEGIN'),
     'facts walk: a BEGIN block is not collected as a sub named BEGIN');
  # …and what the USER receives through the merge policy (unchanged by the
  # walk): the block-proto and scalar-proto subs (they change how calls
  # parse), including the transitive prototyped export.
  for my $name (qw(top_level in_begin attr inner_proto)) {
    ok($env->get_prototype($name), "facts walk: user env sees $name after `use FactsWalk`");
  }
  unlink "$test_module_dir/FactsWalk.pm";
  unlink "$test_module_dir/FactsInner.pm";
  unlink "$test_module_dir/FactsSig.pm";
}


# ============================================================
diag "";
diag "-------- Task #421: two packages, one bare name, different prototypes:";

# The prototype table was ONE flat bare-name hash, so the LAST registration
# won for every call site.  Probed vs perl 5.40.3 (both declaration orders):
#
#   { package A; sub f($)  {...} } { package B; sub f(&@) {...} }
#   package A; print f 1, 2;        # perl A:12   PCL was A:1   (silent wrong)
#   { package C; sub h(&@) {...} } { package D; sub h($) {...} }
#   print C::h { "y" } 7, 8;        # perl C:y:7 8  PCL DROPPED the statement
#
# Entries are keyed by the DECLARING package now, with the flat table as the
# fallback; the per-package table is consulted only when a bare name has more
# than one declaring package, so nothing else can move.
{
  my $cl = transpile(<<'END_PERL');
{ package A; sub f($)  { $_[0] } }
{ package B; sub f(&@) { 1 } }
package A;
my @r = (f 1, 2);
package B;
my @s = (f { 3 } 4, 5);
END_PERL
  like($cl, qr/\(vector \(p-list-ctx \(A::pl-f 1\)\) 2\)/,
       '#421: the ($) declaration in A ends the argument list after one term');
  # s521d (#3492): a block argument is an anonymous sub, wrapped in
  # (p-anon-sub "PKG" (lambda ...)) -- PKG its compiling package, perl's
  # CvSTASH (perl-probed in Pl/t/b-shim-01.t's 'anon Foo' rows).
  like($cl, qr/B::pl-f\s*\(p-anon-sub "B"\s*\(lambda/,
       '#421: the (&@) declaration in B still takes its block form');
}

# The other declaration order: the collision made this one a DROP, because the
# ($) that won left no block-form parse for the `{ ... }`.
{
  my $cl = transpile(<<'END_PERL');
{ package C; sub h(&@) { my $c = shift; $c->() } }
{ package D; sub h($)  { $_[0] } }
my $r = C::h { 7 } 8, 9;
END_PERL
  unlike($cl, qr/PARSE ERROR/,
         '#421: the qualified block call is not dropped by the other package\'s ($)');
  like($cl, qr/C::pl-h\s*\(p-anon-sub "main"\s*\(lambda/,
       '#421: and its block became a lambda');
}

# INVERSE GUARD: an IMPORTED prototype still reaches the importer's call site,
# and ONLY the importer's (#8652; the row used to want the block form for a
# `w {...}` of a package that has no `w` -- perl 5.40.3 reads that one as
# `do {...}->w`: "Can't locate object method "w" via package "2"").
{
  my $cl = transpile(<<'END_PERL');
{ package Q; sub w(&) { my ($c) = @_; $c->() } }
package main;
my $r = Q::w { 1 };
BEGIN { *w = \&Q::w }
my $s = w { 2 };
package Other;
my $t = eval { w { 3 } };
END_PERL
  unlike($cl, qr/PARSE ERROR/,
         '#421 inverse: a single-package prototype still reaches an outside call site');
  my @lambdas = $cl =~ /pl-w\s*\(p-anon-sub "main"\s*\(lambda/g;
  is(scalar(@lambdas), 2,
     '#421 inverse: the qualified and the IMPORTED call take the block form');
  my @other = $cl =~ /pl-w\s*\(p-anon-sub "Other"\s*\(lambda/g;
  is(scalar(@other), 0,
     '#8652: ... and the same word in a package that has no such sub does not');
}

# The table itself: two declaring packages, both entries kept.
{
  my $env = get_prototype_info(<<'END_PERL');
{ package A; sub f($)  { 1 } }
{ package B; sub f(&@) { 2 } }
END_PERL
  my $per = $env->pkg_prototypes->{f};
  is(scalar(keys %$per), 2, '#421: both declaring packages are recorded for `f`');
  is($per->{A}{proto_string}, '$',  '#421: A::f keeps ($)');
  is($per->{B}{proto_string}, '&@', '#421: B::f keeps (&@)');
}
# ============================================================
diag "";
diag "-------- Package-QUALIFIED prototype declarations (task #413):";

# `sub main::end(&)` declared from inside another package installs `end` in
# MAIN, and perl's call sites there see its (&) prototype — so `end { … }`
# takes the block form (probed: die_unwind.t's own shape runs in perl).  The
# registry is keyed by BARE name (the convention Pl::Bareword
# relies on), so the qualifier is stripped at the seam; before that the whole
# statement was DROPPED (6 census rows across die_unwind.t + die_except.t).
{
  my $cl = transpile(<<'END_PERL');
{ package End;
  sub main::end(&) { my ($c) = @_; return bless(sub { $c->() }, "End"); }
}
my $c = end { print "cleanup" };
END_PERL
  unlike($cl, qr/PARSE ERROR/, 'qualified (&) decl: the call site is not dropped');
  like($cl, qr/lambda/, 'qualified (&) decl: the trailing block became a lambda');
}

# the same declaration made from the package it names
{
  my $cl = transpile(<<'END_PERL');
sub main::f(&) { my ($c) = @_; $c->() }
my $r = f { 42 };
END_PERL
  unlike($cl, qr/PARSE ERROR/, 'qualified (&) decl in its own package: not dropped');
  like($cl, qr/lambda/, 'qualified (&) decl in its own package: block became a lambda');
}

# a QUALIFIED CALL of an unqualified declaration — perl applies the prototype
# there too (probed: `Foo::g { "D" }` prints g:D), so the lookup strips the
# qualifier as well.
{
  my $cl = transpile(<<'END_PERL');
{ package Foo; sub g(&) { my ($c) = @_; $c->() } }
my $r = Foo::g { 7 };
END_PERL
  unlike($cl, qr/PARSE ERROR/, 'qualified CALL of a (&) sub: not dropped');
  like($cl, qr/lambda/, 'qualified CALL of a (&) sub: block became a lambda');
}

# INVERSE GUARD: no prototype, no block form.  `h { a => 1 }` passes a HASHREF
# in perl (probed), and must keep doing so — the qualified-name normalization
# must not make every qualified sub swallow a following brace.
{
  my $cl = transpile(<<'END_PERL');
{ package End; sub main::h { my ($r) = @_; return ref($r) } }
my $x = h({ a => 1 });
END_PERL
  unlike($cl, qr/PARSE ERROR/, 'qualified decl with NO prototype: call not dropped');
  unlike($cl, qr/lambda/, 'qualified decl with NO prototype: no block conversion');
}

# ============================================================
diag "";
diag "-------- Cleanup:";

# Cleanup extra test modules
unlink "$test_module_dir/PodProto.pm";
unlink "$test_module_dir/ProtoHelper.pm";
unlink "$test_module_dir/ProtoUser.pm";
unlink "$test_module_dir/RefProto.pm";

# Cleanup test module
unlink "$test_module_dir/ProtoTest.pm";
rmdir $test_module_dir;
ok(1, 'Cleanup done');


done_testing();
