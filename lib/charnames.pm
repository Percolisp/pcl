# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# PCL shim for charnames.  `use charnames LIST` chooses which names a
# `\N{NAME}` of the program resolves, and that is a COMPILE-TIME fact: the
# TRANSPILER resolves every `\N{NAME}` its source holds through perl's own
# charnames, with the unit's options (Pl::ExprToCL::charname_string,
# docs/ir-spec.md 3.2g).  What is left for run time is here: viacode, vianame
# and string_vianame (tasks #1494 #5643).
#
# perl's own _charnames.pm cannot run under PCL: it reads unicore/Name.pl with
# `do`, whose one 1.1 MB string literal is past PCL's limit for a top-level
# form, and it keeps its options in %^H, which PCL has only as a global.  So
# this file reads the SAME table, perl's unicore/Name.pl on @INC, as TEXT, at
# the first look-up and never at `use`; the algorithmic names (Hangul, CJK,
# ...) come from perl's unicore/Name.pm.  Names, aliases, sequences and the
# Unicode version are therefore the installed perl's.
#
# The options of `use charnames` are kept per calling FILE, the union of the
# file's statements (perl scopes them lexically), as the transpiler keeps them
# for `\N{NAME}`: docs/not-supported.md ns-charnames-runtime.
#
# PCL's lib/ precedes perl's own library directories on @INC, so this shim is
# the one found (docs/shipped-modules.md step 5; it is not an XS replacement,
# so it carries no must-win marker and is not in lib/Config.pm's extension
# list).

package charnames;
use strict;
use warnings;
use Carp ();

our $VERSION = '1.50';

$Carp::Internal{ (__PACKAGE__) } = 1;

my %options;                         # file => its `use charnames` options
my $default = { full => 1 };         # perl's %dummy_H: nothing was imported

my %system_aliases = ('SINGLE-SHIFT 2' => 0x8E, 'SINGLE-SHIFT 3' => 0x8F,
                      'PRIVATE USE 1'  => 0x91, 'PRIVATE USE 2'  => 0x92);

sub import {
  my ($class, @args) = @_;
  Carp::carp("'use charnames' needs explicit imports list") if !@args;
  my $o = $options{ (caller)[1] } ||= {};
  my ($plain, $aliased) = (0, 0);
  while (@args) {
    my $arg = shift @args;
    if ($arg eq ':alias') {
      Carp::croak(':alias needs an argument in charnames') if !@args;
      _alias($o, _alias_pairs(shift @args));
      $aliased = 1;
      next;
    }
    $plain = 1;
    if ($arg =~ /^:(full|loose|short)$/) { $o->{$1} = 1 }
    elsif ($arg =~ /^:/) { warn "unsupported special '$arg' in charnames" }
    else { push @{ $o->{scripts} }, uc $arg }
  }
  $o->{full} = 1 if $aliased && !$plain;
  return;
}

sub unimport { return }

# The name => value pairs of an `:alias` argument: a hash reference, or the
# name of a file (unicore/NAME_alias.pl on @INC, or an absolute path).
sub _alias_pairs {
  my ($arg) = @_;
  return %$arg if ref $arg eq 'HASH';
  Carp::croak('Only HASH reference supported as argument to :alias') if ref $arg;
  $arg =~ s/^://;
  my $file = $arg =~ m{^/} && -f $arg ? $arg : "unicore/${arg}_alias.pl";
  my @pairs = do $file;
  Carp::croak("$file did not return a (valid) list of alias pairs") if @pairs % 2;
  return @pairs;
}

sub _alias {
  my ($o, %pairs) = @_;
  for my $name (sort keys %pairs) {
    my $value = $pairs{$name};
    next if !defined $value;
    my $ord = _code_point($value);
    if (defined $ord) {
      $o->{ord_aliases}{$name} = $ord;
      $o->{inverse}{$ord} = $name;
    }
    else { $o->{name_aliases}{$name} = $value }
  }
  return;
}

# A code point as viacode and :alias spell it: decimal first, a leading zero,
# 0x, U+ or a hex letter means hexadecimal; undef for anything else.
sub _code_point {
  my ($arg) = @_;
  return $arg + 0 if $arg =~ /^[1-9][0-9]*$/;
  return hex $1   if $arg =~ /^(?:[Uu]\+|0[xX])?([0-9A-Fa-f]+)$/;
  return undef;
}

# The table: entries "XXXXX\nNAME\n\n", or "XXXX XXXX...\nNAME\n\n" for a named
# sequence; a code point's first entry is its official name.
my $txt;
sub _table {
  return if defined $txt;
  my ($file) = grep { -f $_ } map { "$_/unicore/Name.pl" } grep { !ref $_ } @INC;
  die "PCL: charnames: no unicore/Name.pl on \@INC\n" if !defined $file;
  open my $fh, '<:raw', $file or die "PCL: charnames: cannot read $file: $!\n";
  my $src = do { local $/; <$fh> };
  close $fh;
  my $begin = index($src, "<<'END';\n");
  my $end   = rindex($src, "\nEND\n");
  die "PCL: charnames: $file is not perl's name table\n" if $begin < 0 || $end < $begin;
  $txt = substr($src, $begin + 9, $end + 1 - $begin - 9);
  require unicore::Name;             # name_to_code_point_special and its inverse
  return;
}

# The string the table entry whose name starts at offset $at stands for.
sub _entry_string {
  my ($at) = @_;
  return chr hex substr($txt, $at - 6, 5) if substr($txt, $at - 7, 1) eq "\n";
  my $start = rindex($txt, "\n", $at - 7) + 1;
  return join '', map { chr hex $_ } split / /, substr($txt, $start, $at - $start - 1);
}

my %full_cache;
sub _full {
  my ($name) = @_;
  return $full_cache{$name} if exists $full_cache{$name};
  my $ord = name_to_code_point_special($name, 0);
  return chr $ord if defined $ord;
  my $at = index($txt, "\n$name\n");
  return $at < 0 ? undef : ($full_cache{$name} = _entry_string($at + 1));
}

# :loose -- case, blanks, underscores and medial hyphens do not count.
my %loose_cache;
sub _loose {
  my ($name) = @_;
  return $loose_cache{$name} if exists $loose_cache{$name};
  my $key = uc $name;
  $key =~ s/_//g;
  $key =~ s/(?<=\S)-(?=\S)//g;
  $key =~ s/\s//g;
  return chr $system_aliases{$key} if exists $system_aliases{$key};
  my $ord = name_to_code_point_special($key, 1);
  return chr $ord if defined $ord;
  # Between any two characters a blank or a hyphen may stand; a hyphen that is
  # left was at a word's edge and has its blank on one side.
  my $re = join '[- ]?', map { $_ eq '-' ? '(?:- | -)' : quotemeta $_ } split //, $key;
  $re =~ s/\[- \]\?(?=\(\?:- \| -\))//g;
  $re =~ s/(\(\?:- \| -\))\[- \]\?/$1/g;
  return undef if $txt !~ /^$re$/m;
  my $string = _entry_string($-[0]);
  # The one pair of names that differ by a medial hyphen alone.
  $string = chr 0x1180 if $string eq chr 0x116C && $name =~ /O\s*-[-\s]*E/i;
  return $loose_cache{$name} = $string;
}

# `SCRIPT (CAPITAL|SMALL) LETTER NAME`: `:short`'s "greek:Sigma" and the names
# of the scripts of `use charnames qw(greek ...)`, in their order.
sub _letter {
  my ($o, $name) = @_;
  my @scripts = @{ $o->{scripts} || [] };
  if ($o->{short} && $name =~ /^\s*(.+?)\s*:\s*(.+?)\s*$/s) {
    @scripts = (uc $1);
    $name    = $2;
  }
  my $case = $name =~ /[[:upper:]]/ ? 'CAPITAL' : 'SMALL';
  for my $script (@scripts) {
    my @at = sort { $a <=> $b } grep { $_ >= 0 }
             map { index($txt, "\n$script $_" . uc($name) . "\n") } "$case LETTER ", 'LETTER ';
    return _entry_string($at[0] + 1) if @at;
  }
  return undef;
}

# The string NAME stands for under the options $o, or undef.
sub _string {
  my ($name, $o) = @_;
  return chr $o->{ord_aliases}{$name} if exists $o->{ord_aliases}{$name};
  _table();
  return _full($o->{name_aliases}{$name}) if exists $o->{name_aliases}{$name};
  return chr $system_aliases{$name} if exists $system_aliases{$name};
  my $string;
  $string = _full($name)       if $o->{full} || $o->{loose};
  $string = _loose($name)      if !defined $string && $o->{loose};
  $string = _letter($o, $name) if !defined $string;
  return $string;
}

sub viacode {
  if (@_ != 1) {
    Carp::carp('charnames::viacode() expects one argument');
    return;
  }
  my ($arg) = @_;
  my $ord = _code_point($arg);
  if (!defined $ord) {
    Carp::carp("unexpected arg \"$arg\" to charnames::viacode()");
    return;
  }
  my $o = $options{ (caller)[1] } || $default;
  my $name;
  if ($ord <= 0x10FFFF) {
    _table();
    $name = code_point_to_name_special($ord);
    return $name if defined $name;
    my $line = sprintf("%05X\n", $ord);
    my $at = $ord ? index($txt, "\n$line") + 1 : 0;
    if ($at || !$ord) {
      $at += length $line;
      $name = substr($txt, $at, index($txt, "\n", $at) - $at);
      # These four have no official name, so an alias of the user's wins.
      return $name if $ord != 0x80 && $ord != 0x81 && $ord != 0x84 && $ord != 0x99;
    }
  }
  return $o->{inverse}{$ord} if exists $o->{inverse}{$ord};
  return $name if defined $name;
  Carp::carp(sprintf "Unicode characters only allocated up to U+10FFFF (you asked for U+%X)", $ord)
    if $ord > 0x10FFFF && warnings::enabled('non_unicode');
  return;
}

sub vianame {
  if (@_ != 1) {
    Carp::carp('charnames::vianame() expects one name argument');
    return ();
  }
  my ($name) = @_;
  return () if !length $name;
  return chr hex $1 if $name =~ /^U\+([0-9a-fA-F]+)$/;
  my $string = _string($name, $options{ (caller)[1] } || $default);
  return if !defined $string;
  return ord $string if length $string == 1;
  Carp::carp("charnames::vianame() doesn't handle named sequences ($name).  Use charnames::string_vianame() instead");
  return;
}

sub string_vianame {
  if (@_ != 1) {
    Carp::carp('charnames::string_vianame() expects one name argument');
    return;
  }
  my ($name) = @_;
  return () if !length $name;
  return chr hex $1 if $name =~ /^U\+([0-9a-fA-F]+)$/;
  my $string = _string($name, $options{ (caller)[1] } || $default);
  return if !defined $string;
  utf8::upgrade($string) if $string =~ /[^\x00-\x7F]/;
  return $string;
}

1;
