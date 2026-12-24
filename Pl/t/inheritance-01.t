#          -*-Mode: CPerl -*-
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# Test OO inheritance using @ISA and SUPER::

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
BEGIN { use_ok('Pl::ExprToCL') };


# ============================================================
diag "";
diag '-------- Basic @ISA Parsing:';

# Helper to parse and get output
sub transpile {
  my $code = shift;
  return Pl::Parser2->parse_code($code);
}

# Test @ISA with qw()
{
  my $cl = transpile(<<'END_PERL');
package Child;
our @ISA = qw(Parent);
END_PERL

  # v2 keeps the defclass EMPTY and establishes inheritance through the
  # runtime @ISA write (C3/MRO reads @ISA); `our @ISA = qw(...)` is an
  # assignment, not v1's p-push.
  like($cl, qr/p-array-= Child::\@ISA \(vector "Parent"\)/, '@ISA qw() generates CLOS class with parent');
  like($cl, qr/p-defcell \@ISA/, '@ISA array is still created');
  like($cl, qr/Child::\@ISA[^\n]*"Parent"/, 'Parent lands in @ISA array');
}

# Test @ISA with list syntax
{
  my $cl = transpile(<<'END_PERL');
package Child;
our @ISA = ('Parent1', 'Parent2');
END_PERL

  like($cl, qr/p-array-= Child::\@ISA \(vector "Parent1" "Parent2"\)/, '@ISA list generates CLOS class with parents');
}

# Test nested package names
{
  my $cl = transpile(<<'END_PERL');
package My::Child;
our @ISA = qw(My::Parent);
END_PERL

  like($cl, qr/p-array-= \|My\:\:Child\|::\@ISA \(vector "My::Parent"\)/, 'Nested package names converted to CLOS class names');
}


# ============================================================
diag "";
diag "-------- Package with CLOS Class:";

# Test that package generates CLOS class
{
  my $cl = transpile(<<'END_PERL');
package Animal;
sub speak { "generic sound" }
END_PERL

  like($cl, qr/defclass plc-animal \(\) \(\)/, 'Package generates empty CLOS class');
}


# ============================================================
diag "";
diag "-------- SUPER:: Method Calls:";

# Test SUPER:: method call generation
{
  my $cl = transpile(<<'END_PERL');
package Child;
our @ISA = qw(Parent);

sub greet {
    my $self = shift;
    return $self->SUPER::greet() . " and Child";
}
END_PERL

  like($cl, qr/p-super-call/, 'SUPER:: generates p-super-call');
  like($cl, qr/p-super-call .* "greet" "Child"/, 'SUPER:: call includes current package name');
}

# Test SUPER:: with arguments
{
  my $cl = transpile(<<'END_PERL');
package Child;
our @ISA = qw(Parent);

sub process {
    my ($self, $x, $y) = @_;
    return $self->SUPER::process($x, $y);
}
END_PERL

  like($cl, qr/p-super-call .* "process" "Child"/, 'SUPER:: with args generates correct call');
}


# ============================================================
diag "";
diag "-------- Multiple Inheritance:";

# Test multiple parents
{
  my $cl = transpile(<<'END_PERL');
package Bat;
our @ISA = qw(Mammal Flyer);
END_PERL

  like($cl, qr/p-array-= Bat::\@ISA \(vector "Mammal" "Flyer"\)/, 'Multiple inheritance generates CLOS class with multiple parents');
}


# ============================================================
diag "";
diag "-------- Method Call (Basic):";

# Test regular method calls still work
{
  my $cl = transpile(<<'END_PERL');
my $obj = Dog->new();
$obj->speak();
END_PERL

  like($cl, qr/p-method-call/, 'Regular method call generates p-method-call');
  unlike($cl, qr/p-super-call/, 'Regular method call does not generate p-super-call');
}


# ============================================================
diag "";
diag "-------- Environment Tracking:";

# Test that @ISA is tracked in environment
{
  my $code = <<'END_PERL';
package Child;
our @ISA = qw(Parent1 Parent2);
END_PERL

  # v1's file parse populated the Environment ISA table for `our @ISA`
  # assignments; v2 defers that shape entirely to the runtime @ISA array
  # (the env table is fed by the `use parent`/`use base` path, guarded
  # below).  The observable equivalent of "tracked": both parents reach
  # the runtime array, in order.
  my $cl = transpile($code);
  like($cl, qr/p-array-= Child::\@ISA \(vector "Parent1" "Parent2"\)/,
       '@ISA tracked in environment');
}


# ============================================================
diag "";
diag "-------- Complex Inheritance Hierarchy:";

# Test multi-level inheritance hierarchy
{
  my $cl = transpile(<<'END_PERL');
package Animal;
sub new {
    my $class = shift;
    return bless {}, $class;
}
sub speak { "..." }

package Mammal;
our @ISA = qw(Animal);
sub speak { "mammal sound" }

package Dog;
our @ISA = qw(Mammal);
sub speak { "woof" }

package main;
my $dog = Dog->new();
END_PERL

  # Check that each class is generated
  like($cl, qr/defclass plc-animal \(\) \(\)/, 'Animal CLOS class generated');
  like($cl, qr/p-array-= Mammal::\@ISA \(vector "Animal"\)/, 'Mammal inherits from Animal');
  like($cl, qr/p-array-= Dog::\@ISA \(vector "Mammal"\)/, 'Dog inherits from Mammal');
}


# ============================================================
diag "";
diag "-------- Diamond Inheritance:";

# Test diamond inheritance pattern
{
  my $cl = transpile(<<'END_PERL');
package Animal;
sub desc { "animal" }

package Mammal;
our @ISA = qw(Animal);

package Flyer;
our @ISA = qw(Animal);

package Bat;
our @ISA = qw(Mammal Flyer);
END_PERL

  like($cl, qr/defclass plc-animal \(\)/, 'Animal base class');
  like($cl, qr/p-array-= Mammal::\@ISA \(vector "Animal"\)/, 'Mammal inherits Animal');
  like($cl, qr/p-array-= Flyer::\@ISA \(vector "Animal"\)/, 'Flyer inherits Animal');
  like($cl, qr/p-array-= Bat::\@ISA \(vector "Mammal" "Flyer"\)/, 'Bat has multiple parents (diamond)');
}


# ============================================================
diag "";
diag "-------- Override and SUPER:: Combined:";

# Test override with SUPER:: call
{
  my $cl = transpile(<<'END_PERL');
package Parent;
sub greet { "Hello from Parent" }

package Child;
our @ISA = qw(Parent);

sub greet {
    my $self = shift;
    my $parent_msg = $self->SUPER::greet();
    return $parent_msg . " and Child";
}

package main;
my $c = Child->new();
my $msg = $c->greet();
END_PERL

  # Check SUPER:: call is generated
  like($cl, qr/p-super-call/, 'SUPER:: in override generates p-super-call');
  # Check it references the correct method
  like($cl, qr/p-super-call .* "greet"/, 'SUPER::greet references greet method');
}


# ============================================================
diag "";
diag "-------- Edge Cases:";

# Test empty @ISA
{
  my $cl = transpile(<<'END_PERL');
package Standalone;
our @ISA = ();
END_PERL

  # Should still emit the @ISA initialization
  like($cl, qr/p-defcell \@ISA/, 'Empty @ISA still creates array');
}

# Test @ISA with single quoted strings
{
  my $cl = transpile(<<'END_PERL');
package Child;
our @ISA = ('Parent');
END_PERL

  like($cl, qr/p-array-= Child::\@ISA \(vector "Parent"\)/, 'Single-quoted @ISA works');
}


# ============================================================
diag "";
diag "-------- SUPER:: in Nested Packages:";

# Test SUPER:: in deeply nested package names
{
  my $cl = transpile(<<'END_PERL');
package My::Deep::Child;
our @ISA = qw(My::Deep::Parent);

sub process {
    my $self = shift;
    return $self->SUPER::process();
}
END_PERL

  like($cl, qr/p-array-= \|My\:\:Deep\:\:Child\|::\@ISA \(vector "My::Deep::Parent"\)/, 'Nested package inheritance');
  like($cl, qr/p-super-call .* "process" "My::Deep::Child"/, 'SUPER:: in nested package uses full package name');
}


# ============================================================
diag "";
diag "-------- Multiple SUPER:: Calls:";

# Test multiple SUPER:: calls in the same method
{
  my $cl = transpile(<<'END_PERL');
package Child;
our @ISA = qw(Parent);

sub combined {
    my $self = shift;
    my $a = $self->SUPER::method_a();
    my $b = $self->SUPER::method_b();
    return $a . $b;
}
END_PERL

  # Should have two SUPER:: calls
  my @matches = ($cl =~ /p-super-call/g);
  is(scalar @matches, 2, 'Multiple SUPER:: calls in one method');
  like($cl, qr/p-super-call .* "method_a"/, 'First SUPER:: call to method_a');
  like($cl, qr/p-super-call .* "method_b"/, 'Second SUPER:: call to method_b');
}


# ============================================================
diag "";
diag "-------- Constructor Inheritance Pattern:";

# Test constructor inheritance (Child using Parent's new)
{
  my $cl = transpile(<<'END_PERL');
package Parent;
sub new {
    my $class = shift;
    my $self = bless {}, $class;
    $self->{created_by} = 'Parent';
    return $self;
}

package Child;
our @ISA = qw(Parent);
# No new() defined - inherits from Parent

sub child_method {
    my $self = shift;
    return "child: " . $self->{created_by};
}

package main;
my $c = Child->new();
END_PERL

  # Child should not have its own new, but call should work via inheritance
  like($cl, qr/p-array-= Child::\@ISA \(vector "Parent"\)/, 'Child inherits from Parent');
  # The method call Child->new() should use p-method-call
  like($cl, qr/p-method-call.*"Child".*"new"/s, 'Child->new() generates method call');
}


# ============================================================
diag "";
diag "-------- SUPER:: with Constructor Override:";

# Test constructor override calling SUPER::new
{
  my $cl = transpile(<<'END_PERL');
package Parent;
sub new {
    my $class = shift;
    return bless { parent_init => 1 }, $class;
}

package Child;
our @ISA = qw(Parent);

sub new {
    my $class = shift;
    my $self = $class->SUPER::new();
    $self->{child_init} = 1;
    return $self;
}
END_PERL

  like($cl, qr/p-super-call .* "new" "Child"/, 'SUPER::new in constructor override');
}


# ============================================================
diag "";
diag "-------- Three-Level Inheritance Chain:";

# Test SUPER:: at each level of a three-level hierarchy
{
  my $cl = transpile(<<'END_PERL');
package GrandParent;
sub greet { "GrandParent" }

package Parent;
our @ISA = qw(GrandParent);
sub greet {
    my $self = shift;
    return $self->SUPER::greet() . "->Parent";
}

package Child;
our @ISA = qw(Parent);
sub greet {
    my $self = shift;
    return $self->SUPER::greet() . "->Child";
}
END_PERL

  like($cl, qr/defclass plc-grandparent \(\)/, 'GrandParent class');
  like($cl, qr/p-array-= Parent::\@ISA \(vector "GrandParent"\)/, 'Parent inherits GrandParent');
  like($cl, qr/p-array-= Child::\@ISA \(vector "Parent"\)/, 'Child inherits Parent');

  # Check SUPER:: calls reference correct packages
  like($cl, qr/p-super-call .* "greet" "Parent"/, 'Parent SUPER:: uses "Parent"');
  like($cl, qr/p-super-call .* "greet" "Child"/, 'Child SUPER:: uses "Child"');
}


# ============================================================
diag "";
diag "-------- MRO Order (First Parent Wins):";

# Test that first parent in @ISA is preferred
{
  my $cl = transpile(<<'END_PERL');
package Left;
sub method { "Left" }

package Right;
sub method { "Right" }

package Child;
our @ISA = qw(Left Right);
# No method override - should inherit from Left first
END_PERL

  # CLOS will use C3 MRO, with Left before Right
  like($cl, qr/p-array-= Child::\@ISA \(vector "Left" "Right"\)/, 'Child MRO: Left before Right');
}


# ============================================================
diag "";
diag "-------- Class Method vs Instance Method:";

# Test class methods with inheritance
{
  my $cl = transpile(<<'END_PERL');
package Parent;
sub class_method {
    my $class = shift;
    return "class: $class";
}

sub instance_method {
    my $self = shift;
    return "instance";
}

package Child;
our @ISA = qw(Parent);

package main;
Child->class_method();
my $obj = Child->new();
$obj->instance_method();
END_PERL

  # Both should generate p-method-call
  like($cl, qr/p-method-call.*"Child".*"class_method"/s, 'Class method call on Child');
  like($cl, qr/p-method-call.*\$obj.*"instance_method"/s, 'Instance method call');
}


# ============================================================
diag "";
diag "-------- Chained Method Calls with Inheritance:";

# Test method chaining where methods return $self
{
  my $cl = transpile(<<'END_PERL');
package Builder;
sub new {
    my $class = shift;
    return bless { data => [] }, $class;
}
sub add {
    my ($self, $item) = @_;
    push @{$self->{data}}, $item;
    return $self;
}

package ExtendedBuilder;
our @ISA = qw(Builder);
sub add_twice {
    my ($self, $item) = @_;
    $self->add($item)->add($item);
    return $self;
}

package main;
my $b = ExtendedBuilder->new()->add("x")->add_twice("y");
END_PERL

  # Check chained method calls
  like($cl, qr/p-method-call.*p-method-call/s, 'Chained method calls present');
  like($cl, qr/p-array-= ExtendedBuilder::\@ISA \(vector "Builder"\)/, 'ExtendedBuilder inherits Builder');
}


# ============================================================
diag "";
diag "-------- SUPER:: with Various Argument Patterns:";

# Test SUPER:: with different argument patterns
{
  my $cl = transpile(<<'END_PERL');
package Child;
our @ISA = qw(Parent);

sub no_args {
    my $self = shift;
    return $self->SUPER::no_args();
}

sub with_scalar {
    my ($self, $x) = @_;
    return $self->SUPER::with_scalar($x);
}

sub with_list {
    my ($self, @items) = @_;
    return $self->SUPER::with_list(@items);
}

sub with_hash {
    my ($self, %opts) = @_;
    return $self->SUPER::with_hash(%opts);
}

sub pass_through {
    my $self = shift;
    return $self->SUPER::pass_through(@_);
}
END_PERL

  like($cl, qr/p-super-call .* "no_args" "Child"\)/, 'SUPER:: with no args');
  # a raw-slot `my` argument of SUPER:: (an unseen callee) rides a copy-back
  # box the caller reads back -- #2636, s517b; perl aliases it
  like($cl, qr/p-copy-back \(\(--pcl-cb--0 \$x\)\)\s+\(p-super-call .* "with_scalar" "Child" --pcl-cb--0/s, 'SUPER:: with scalar arg');
  like($cl, qr/p-super-call .* "with_list" "Child" \@items/, 'SUPER:: with list arg');
  like($cl, qr/p-super-call .* "with_hash" "Child" %opts/, 'SUPER:: with hash arg');
  like($cl, qr/p-super-call .* "pass_through" "Child" \@_/, 'SUPER:: with @_ pass-through');
}


# ============================================================
diag "";
diag "-------- Multiple Packages with Different Inheritance:";

# Test multiple unrelated inheritance trees in one file
{
  my $cl = transpile(<<'END_PERL');
# Tree 1
package Animal;
sub speak { "..." }

package Dog;
our @ISA = qw(Animal);
sub speak { "woof" }

# Tree 2 (unrelated)
package Vehicle;
sub move { "..." }

package Car;
our @ISA = qw(Vehicle);
sub move { "drive" }

# Tree 3 (shares nothing)
package Standalone;
sub action { "solo" }
END_PERL

  # Check all classes are generated correctly
  like($cl, qr/defclass plc-animal \(\)/, 'Animal (tree 1)');
  like($cl, qr/p-array-= Dog::\@ISA \(vector "Animal"\)/, 'Dog inherits Animal');
  like($cl, qr/defclass plc-vehicle \(\)/, 'Vehicle (tree 2)');
  like($cl, qr/p-array-= Car::\@ISA \(vector "Vehicle"\)/, 'Car inherits Vehicle');
  like($cl, qr/defclass plc-standalone \(\)/, 'Standalone (no inheritance)');
}


# ============================================================
diag "";
diag '-------- Package Without Explicit @ISA:';

# Test that package without @ISA gets empty CLOS class
{
  my $cl = transpile(<<'END_PERL');
package NoParent;
sub method { "I have no parent" }
END_PERL

  like($cl, qr/defclass plc-noparent \(\) \(\)/, 'Package without @ISA gets empty parent list');
}


# ============================================================
diag "";
diag "-------- Accessor Pattern with Inheritance:";

# Test typical accessor/mutator pattern with inheritance
{
  my $cl = transpile(<<'END_PERL');
package Base;
sub new {
    my ($class, %args) = @_;
    return bless \%args, $class;
}

sub name {
    my $self = shift;
    if (@_) {
        $self->{name} = shift;
        return $self;
    }
    return $self->{name};
}

package Extended;
our @ISA = qw(Base);

sub name {
    my $self = shift;
    if (@_) {
        my $val = shift;
        return $self->SUPER::name(uc($val));
    }
    return $self->SUPER::name();
}
END_PERL

  like($cl, qr/p-array-= Extended::\@ISA \(vector "Base"\)/, 'Extended inherits Base');
  # Two SUPER::name calls (getter and setter paths)
  my @super_calls = ($cl =~ /p-super-call[^)]+name/g);
  is(scalar @super_calls, 2, 'Two SUPER::name calls (getter and setter)');
}


# ============================================================
diag "";
diag "-------- SUPER:: in Block Form Package:";

# Test SUPER:: works in block-scoped package
{
  my $cl = transpile(<<'END_PERL');
package Parent;
sub greet { "parent" }

package Child {
    our @ISA = qw(Parent);

    sub greet {
        my $self = shift;
        return $self->SUPER::greet() . " from child block";
    }
}
END_PERL

  like($cl, qr/p-super-call .* "greet" "Child"/, 'SUPER:: works in block-scoped package');
}


# ============================================================
diag "";
diag '-------- @ISA with Double-Quoted Strings:';

# Test @ISA with double-quoted strings
{
  my $cl = transpile(<<'END_PERL');
package Child;
our @ISA = ("Parent");
END_PERL

  like($cl, qr/p-array-= Child::\@ISA \(vector "Parent"\)/, 'Double-quoted @ISA works');
}


# ============================================================
diag "";
diag '-------- Mixed Quote Styles in @ISA:';

# Test @ISA with mixed quote styles
{
  my $cl = transpile(<<'END_PERL');
package Child;
our @ISA = ('Parent1', "Parent2");
END_PERL

  like($cl, qr/p-array-= Child::\@ISA \(vector "Parent1" "Parent2"\)/, 'Mixed quote styles in @ISA');
}


# ============================================================
diag "";
diag "-------- Very Deep Nesting (4 levels):";

# Test 4-level inheritance
{
  my $cl = transpile(<<'END_PERL');
package Level0;
sub method { 0 }

package Level1;
our @ISA = qw(Level0);

package Level2;
our @ISA = qw(Level1);

package Level3;
our @ISA = qw(Level2);

sub method {
    my $self = shift;
    return $self->SUPER::method() + 3;
}
END_PERL

  like($cl, qr/defclass plc-level0 \(\)/, 'Level0 base');
  like($cl, qr/p-array-= Level1::\@ISA \(vector "Level0"\)/, 'Level1 inherits Level0');
  like($cl, qr/p-array-= Level2::\@ISA \(vector "Level1"\)/, 'Level2 inherits Level1');
  like($cl, qr/p-array-= Level3::\@ISA \(vector "Level2"\)/, 'Level3 inherits Level2');
}


# ============================================================
diag "";
diag "-------- Private Method Pattern:";

# Test private method naming convention with inheritance
{
  my $cl = transpile(<<'END_PERL');
package Base;
sub _private { "base private" }
sub public {
    my $self = shift;
    return $self->_private();
}

package Derived;
our @ISA = qw(Base);
sub _private { "derived private" }
END_PERL

  # Both _private methods should be defined
  like($cl, qr/p-sub pl-_private/, '_private method defined');
  like($cl, qr/p-array-= Derived::\@ISA \(vector "Base"\)/, 'Derived inherits Base');
}


# ============================================================
diag "";
diag "-------- SUPER:: not at Start of Method:";

# Test SUPER:: called after some other code
{
  my $cl = transpile(<<'END_PERL');
package Child;
our @ISA = qw(Parent);

sub process {
    my $self = shift;
    my $prepared = $self->prepare();
    my $result = $self->SUPER::process($prepared);
    return $self->finalize($result);
}
END_PERL

  # Should have both regular method calls and SUPER::
  like($cl, qr/p-method-call .* "prepare"/, 'Regular method call before SUPER::');
  like($cl, qr/p-super-call .* "process"/, 'SUPER:: call in middle');
  like($cl, qr/p-method-call .* "finalize"/, 'Regular method call after SUPER::');
}


# ============================================================
diag "";
diag "-------- can() Method:";

# Test can() method call syntax
{
  my $cl = transpile(<<'END_PERL');
package MyClass;
sub foo { "foo" }

package main;
my $obj = MyClass->new();
if ($obj->can("foo")) {
    print "has foo";
}
END_PERL

  like($cl, qr/p-method-call .* "can"/, 'can() generates method call');
}

# Test can() with string argument
{
  my $cl = transpile(<<'END_PERL');
my $method = $obj->can("process");
END_PERL

  like($cl, qr/p-method-call .* "can" "process"/, 'can() with string arg');
}

# Test can() as class method
{
  my $cl = transpile(<<'END_PERL');
if (MyClass->can("new")) {
    print "can construct";
}
END_PERL

  like($cl, qr/p-method-call.*"MyClass".*"can"/s, 'Class->can() syntax');
}


# ============================================================
diag "";
diag "-------- isa() Method:";

# Test isa() method call syntax
{
  my $cl = transpile(<<'END_PERL');
package Dog;
our @ISA = qw(Animal);

package main;
my $dog = Dog->new();
if ($dog->isa("Animal")) {
    print "is an animal";
}
END_PERL

  like($cl, qr/p-method-call .* "isa" "Animal"/, 'isa() generates method call with class name');
}

# Test isa() with inheritance check
{
  my $cl = transpile(<<'END_PERL');
if ($obj->isa("Parent")) {
    $obj->parent_method();
}
END_PERL

  like($cl, qr/p-method-call .* "isa" "Parent"/, 'isa() with parent class');
}

# Test isa() as class method
{
  my $cl = transpile(<<'END_PERL');
if (Child->isa("Parent")) {
    print "Child inherits from Parent";
}
END_PERL

  like($cl, qr/p-method-call.*"Child".*"isa"/s, 'Class->isa() syntax');
}


# ============================================================
diag "";
diag "-------- can() and isa() Combined:";

# Test using both can() and isa() together
{
  my $cl = transpile(<<'END_PERL');
package Handler;
sub process { }

package AdvancedHandler;
our @ISA = qw(Handler);
sub extra { }

package main;
my $h = AdvancedHandler->new();
if ($h->isa("Handler") && $h->can("extra")) {
    $h->extra();
}
END_PERL

  like($cl, qr/p-method-call .* "isa" "Handler"/, 'isa() in combined check');
  like($cl, qr/p-method-call .* "can" "extra"/, 'can() in combined check');
}


# ============================================================
diag "";
diag "-------- UNIVERSAL::can and UNIVERSAL::isa:";

# Test UNIVERSAL::can function call syntax
{
  my $cl = transpile(<<'END_PERL');
if (UNIVERSAL::can($obj, "method")) {
    print "can do method";
}
END_PERL

  like($cl, qr/UNIVERSAL::pl-can/, 'UNIVERSAL::can generates qualified call');
}

# Test UNIVERSAL::isa function call syntax
{
  my $cl = transpile(<<'END_PERL');
if (UNIVERSAL::isa($obj, "Class")) {
    print "is a Class";
}
END_PERL

  like($cl, qr/UNIVERSAL::pl-isa/, 'UNIVERSAL::isa generates qualified call');
}

# ============================================================
diag "";
diag '-------- use parent / use base:';

# use parent does the implicit require of the parent (Perl: require $_ unless
# -norequire) at the `use` line's own position in the compile phase: after the
# `use lib` above it, before its own @ISA push (#6972).  The defclass stands
# earlier, in the section's head, so what makes it readable is the p-defpackage
# of the parent in front of it.
{
  my $cl = transpile(<<'END_PERL');
package Child;
use lib 'zlib';
use parent 'Parent';
END_PERL
  like($cl, qr/\(p-eval-always \(p-require-parent "Parent"\)\)/,
       'use parent emits the implicit require of the parent');
  like($cl, qr/defclass plc-child \("Parent"\)/,
       'use parent still sets up the CLOS parent class');
  like($cl, qr/p-defpackage :Parent\).*defclass plc-child/s,
       'the parent package is declared before the defclass (read time)');
  like($cl, qr/zlib.*p-require-parent "Parent"\)\)\s*\(p-BEGIN\s*\(p-push \@ISA "Parent"\)/s,
       'the require runs after the `use lib` above it, right before the @ISA push (#6972)');
}

# -norequire suppresses the implicit require (parent defined elsewhere / inline)
{
  my $cl = transpile(<<'END_PERL');
package Child;
use parent -norequire, 'Parent';
END_PERL
  unlike($cl, qr/p-require-parent/,
         'use parent -norequire does NOT emit a require');
  like($cl, qr/defclass plc-child \("Parent"\)/,
       'use parent -norequire still sets up the CLOS parent class');
}

# -norequire inside the qw() list is the SAME flag (#1179).  It used to reach
# @ISA as a class: the emission carried a `-norequire` package, a defclass with
# it as a superclass, and `Bar->isa("-norequire")` was true.  perl 5.40.3 puts
# only Foo in @ISA (parent.pm shifts the flag off its import list).
{
  my $cl = transpile(<<'END_PERL');
package Child;
use parent qw( -norequire Parent );
END_PERL
  # (the `;; use parent qw( -norequire Parent )` source echo is a COMMENT and
  # is expected; what must not appear is a -norequire NAME in emitted code)
  my $code_only = join "\n", grep { !/^\s*;;/ } split /\n/, $cl;
  unlike($code_only, qr/norequire/,
         'qw(-norequire ...) leaves no -norequire name in the emission');
  like($cl, qr/defclass plc-child \("Parent"\)\s*\(\)/,
       'qw(-norequire ...) makes Parent the ONLY superclass');
  unlike($cl, qr/p-require-parent/,
         'qw(-norequire ...) suppresses the implicit require, like the comma form');
}

# use base behaves like use parent (always requires)
{
  my $cl = transpile(<<'END_PERL');
package Child;
use base qw(Parent1 Parent2);
END_PERL
  like($cl, qr/\(p-eval-always \(p-require-parent "Parent1"\)\)/,
       'use base emits require for first parent');
  like($cl, qr/\(p-eval-always \(p-require-parent "Parent2"\)\)/,
       'use base emits require for second parent');
}

# nested parent name is requires by its Perl name, class is pipe-qualified
{
  my $cl = transpile(<<'END_PERL');
package Child;
use parent 'My::Parent';
END_PERL
  like($cl, qr/\(p-require-parent "My::Parent"\)/,
       'nested parent required by its full Perl name');
  like($cl, qr/defclass plc-child \("My::Parent"\)/,
       'nested parent class is named by its perl package name in the defclass (#1570)');
}


done_testing();
