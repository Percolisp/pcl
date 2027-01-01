# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

package Pl::Parser;

use v5.20;
use strict;
use warnings;

use Moo;

use Pl::VendorPPI;   # PPI, from vendor/PPI/lib (s527a)
use Scalar::Util qw(refaddr);
use File::Basename;
use File::Spec;
use Cwd qw(abs_path);

use Pl::PExpr qw(SCALAR_CTX LIST_CTX VOID_CTX INHERIT_CTX);
use Pl::CLForm qw(cl_sym cl_pkg);
use Pl::ExprToCL;
use Pl::Environment;
use Pl::Passes ();
use Pl::ProtoCache;
use Pl::AskPerl ();   # --ask-perl-about-imports (task #2610, s552a)
use Pl::Stmt ();
use Pl::InterpScan ();
use Pl::IncDirs ();      # the @INC a unit spells, read at transpile time (#3201)
# THE global partition (task #289): every declaration this file emits, and the
# `local` lowering below, ask the same function whether a name keeps today's
# defvar + dynamic-let or becomes a symbol-macro cell.
use Pl::GlobalPartition qw(global_decl_form is_exception_global);

# File-level counters (shared across all Parser instances within a load)
my $anon_block_counter = 0;
my $state_var_counter  = 0;
my $lex_var_counter    = 0;

# Statement-level parser prototype.
# Iterates over PPI statements, delegates expressions to PExpr,
# generates Common Lisp via ExprToCL.

has filename => (
  is        => 'ro',
  predicate => 'has_filename',
);

has code => (
  is        => 'ro',
  predicate => 'has_code',
);

# What `__FILE__` and `$0` name in the unit's text, for the paths the compiler
# reads itself (Pl::IncDirs, #3201); undef = unknown.  `$0` is known in the
# program's own unit only: a module is compiled once for every program.
has unit_file   => (is => 'ro', default => sub { $_[0]->filename });
has script_file => (is => 'ro', default => sub { undef });

# eval_mode: set when transpiling a string for `eval "..."` (via pl2cl
# --eval-pkg / --server).  In this mode, variables used but not declared
# inside the eval string are the caller's in-scope lexicals; instead of
# emitting forward-declaration defvars for them (which proclaim them special
# and break lexical capture), we record them in _eval_free_vars and wrap the
# eval body in a (p-eval-thunk '(names) (lambda (syms) body)) so the runtime
# can bind them to the caller's containers.  See docs/eval-lexical-capture.md.
has eval_mode => (
  is      => 'ro',
  default => sub { 0 },
);

# eval_pkg: the Perl package in effect at the `eval "..."` call site (e.g.
# "Foo" when the eval runs inside `package Foo { ... }`).  Seeds the
# Environment's package_stack so __PACKAGE__ (and other compile-time package
# references) inside the eval string resolve to the caller's package rather
# than defaulting to "main".  Set via pl2cl --eval-pkg / --server.
has eval_pkg => (
  is      => 'ro',
  default => sub { undef },
);

has ppi_doc => (
  is        => 'lazy',
);

has indent_level => (
  is        => 'rw',
  default   => 0,
);


# Output bucket system (replaces flat @output + post-processing)
# Each section = one package entry point; buckets are assembled in order:
#   preamble → declarations → definitions → runtime
has _sections => (
  is      => 'rw',
  default => sub { [] },
);
has _cur_section => (
  is      => 'rw',
  default => 0,
);
has _cur_bucket => (
  is      => 'rw',
  default => 'runtime',
);
has _block_depth => (
  is      => 'rw',
  default => 0,
);

has environment => (
  is        => 'lazy',
);

# @INC paths for module lookup (transpile-time): the program's own @INC in
# perl's order -- PCLPaths::program_inc, the ONE derivation pl2cl's preamble
# also uses (task #2462): -I and PERL5LIB, then PCL's shim lib/, then perl's
# own directories, never the PCL tree root.  A file's own `use lib` dirs are
# unshifted in front as the walk meets them.
my $_pcl_root    = dirname(dirname(abs_path(__FILE__)));
my $_pcl_lib_dir = File::Spec->catdir($_pcl_root, 'lib');
# Is PATH a file PCL ships (its lib/)?
sub is_shipped_file { my ($self, $path) = @_; return index($path, "$_pcl_lib_dir/") == 0 }
my $_paths_loaded;
sub _program_inc {
  if (!$_paths_loaded) {
    local @INC = (@INC, "$_pcl_root/tools/lib");
    require PCLPaths;
    $_paths_loaded = 1;
  }
  return PCLPaths::program_inc($_pcl_root, @INC);
}
# The BASE of the list (task #1860's HEAD/BASE split): the directories the
# child perl's @INC contributed, i.e. the program_inc list minus the shim.  A
# hit anywhere else -- a `use lib` dir, the shim -- is HEAD.
my %_base_dirs;
has inc_paths => (
  is        => 'rw',
  default   => sub {
    my @inc = _program_inc();
    $_base_dirs{$_} = 1 for grep { $_ ne $_pcl_lib_dir } @inc;
    return \@inc;
  },
);

# THE SHIMS THAT WIN BY NAME (task #2462 ruling 2, ir-spec §9).  A shim in
# PCL's lib/ whose header carries the line `# pcl-shim: must-win` replaces a
# module whose real copy cannot run under PCL (an XS module); it is found
# BEFORE the ordinary @INC walk, so a PERL5LIB (local::lib) holding perl's
# real List/Util.pm cannot shadow it.  The DATA is the marker in lib/ (rule
# 9a); the runtime's p-find-module-in-inc reads the same marker.
my %_must_win;
sub must_win_shim {
  my ($file) = @_;                       # "List/Util.pm"
  return $_must_win{$file} if exists $_must_win{$file};
  my $path = "$_pcl_lib_dir/$file";
  return $_must_win{$file} = _shim_header_says($path, 'must-win') ? $path : undef;
}

# Does the file at PATH carry the line `# pcl-shim: MARK` in its header?
sub _shim_header_says {
  my ($path, $mark) = @_;
  my $hit = 0;
  if (-f $path && open my $fh, '<', $path) {
    while (my $line = <$fh>) {
      last if $. > 60;
      if ($line =~ /^# pcl-shim: \Q$mark\E\b/) { $hit = 1; last }
    }
    close $fh;
  }
  return $hit;
}

# Is the module file at PATH a shim of PCL's lib/ that says it holds NO PARSE
# FACTS (`# pcl-shim: no-parse-facts`)?  The prototype walk skips such a file: a
# cost measure for the few shims nearly every program loads (walking Carp's cost
# +22 % of a warm transpile, s552c).  The claim is the shim's own, beside its
# code, and is made of the FILE FOUND, never of a name: a user's module is
# always read (#8656).  Pl/t/module-prototype-scan-01.t checks the claim.
my %_no_parse_facts;
sub shim_without_parse_facts {
  my ($path) = @_;
  return 0 if index($path, "$_pcl_lib_dir/") != 0;
  return $_no_parse_facts{$path} //= _shim_header_says($path, 'no-parse-facts');
}

# Track modules currently being parsed (cycle detection)
has _parsing_modules => (
  is        => 'rw',
  default   => sub { {} },
);


# Flag to suppress output emission (for prototype-only parsing)
has collect_prototypes_only => (
  is        => 'rw',
  default   => 0,
);

# Where the cross-statement lexical registries live (_let_bound_vars,
# _catch_labels, _eval_span_captures): the v2 driver (Pl::Parser2) OWNS them
# (#153 chunk 0) — one registry, one owner, both compilers read through this
# accessor.  A parser serving as a v2 expression seam reaches its owner via
# the _v2_owner back-ref; a standalone parser (the prototype-collection
# walkers) is its own home.  _v2_owner is weakened, so "was owned but the
# owner is gone" must DIE (rule 12): falling back to $self there would read
# a fresh empty registry — silently dropping every live lexical.
sub lex_home {
  my $self = shift;
  return $self->{_v2_owner} if $self->{_v2_owner};
  die "PCL internal error: seam parser outlived its v2 owner; "
    . "lexical registry unreachable" if $self->{_v2_owned};
  return $self;
}

# Make this parser Pl::Parser2's SEAM: v1's machinery runs on it only through
# capture_v1 (statements it has no arm for, embedded blocks the structural
# route declines) and through the expression compiler (`_parse_expression_form`).
# It is never parse()d, so its emission state is set here: one open scratch
# section, so any v1 helper reached OUTSIDE a capture has a bucket to write to
# (that text is never printed).  The owner back-reference is weak — a strong
# one would keep owner and seam alive for the life of the process — and
# _v2_owned is its non-weak twin so lex_home DIES instead of answering with an
# empty registry when the owner is gone (see above).
sub become_seam {
  my ($self, $owner) = @_;
  $self->_sections([]);
  $self->_open_section('pcl');
  $self->_cur_bucket('runtime');
  $self->{_v2_owner} = $owner;
  Scalar::Util::weaken($self->{_v2_owner});
  $self->{_v2_owned} = 1;
  return $self;
}

# (The lenient_ppi truncate-at-first-unparseable-line flag lived here until
# E4.1 step 3 — it only ever worked by silently dropping code, was retired
# by ruling in s356 (§5a.4: a PPI failure dies naming the file), and
# nothing could construct a Parser with it after pl2cl made the flag inert.)


sub _build_environment {
  my $self = shift;
  return Pl::Environment->new(
    source_file => $self->has_filename ? $self->filename : '-',
  );
}


sub _maybe_decode_utf8 {
  # $says (optional): the unit's own answer to "is it under `use utf8`?" --
  # Parser2::parse passes it for a string-eval unit, whose SITE's pragma
  # counts too (#5645); without it the text's own statement test decides.
  my ($src, $says) = @_;
  # `use utf8` tells Perl the source is UTF-8: multi-byte sequences in string
  # literals (and identifiers) are single CHARACTERS, so length/substr/index/
  # regex see characters, not bytes.  PCL reads the source as raw bytes, so we
  # must decode it here when the pragma is in effect — otherwise "café" is 5
  # bytes, not 4 chars.  Only decode raw byte input (an already-decoded char
  # string is left alone); without `use utf8` Perl treats high bytes as Latin-1,
  # which matches reading the bytes unchanged.  The pl2cl output is already
  # written UTF-8, so the wide chars round-trip into the generated CL.
  #
  # "Already decoded?" is a question about the CHARACTERS, and utf8::is_utf8
  # answers a different one — perl's INTERNAL representation.  Source that
  # reaches this function through a UTF-8 transport (the `pl2cl --server`
  # pipe, which `do FILE` and string eval both use) arrives flagged while
  # still holding one character per source OCTET, and the flag test then
  # declined to decode a `use utf8` file the runtime had read as octets
  # (#1084: `do "./u8.pl"` measured length("’") as 3, where perl and PCL's
  # own `require` say 1).  utf8::downgrade(…, FAIL_OK) asks the real
  # question — is every character a byte value? — and yields the octet string
  # when it is; a genuinely decoded source (any character above 255) fails it
  # and is left alone, as before.
  $says = _source_says_use_utf8($src // '') if @_ < 2;
  return $src if !(defined $src && $says);
  my $copy = $src;
  return $src unless utf8::downgrade($copy, 1);
  utf8::decode($copy) and return $copy;     # leaves $src on invalid bytes
  return $src;
}

# Does the SOURCE contain a `use utf8` STATEMENT (task #2192)?  The decode
# must happen before PPI parses, so this stays a textual scan — but of CODE
# only: POD blocks and everything after `__END__` / `__DATA__` are skipped,
# a full-line `#` comment is skipped, a trailing ` # …` comment is cut, and
# the pragma must stand where a statement starts (line start, or after `;`
# or `{`).  A comment, a POD SYNOPSIS or a string that merely MENTIONS it
# used to decode the whole file, turning a literal's UTF-8 bytes into single
# chars printed as one Latin-1 byte.  Still fooled, knowingly: a heredoc body
# or multi-line string holding such a line, and a ` #` inside a string
# before a real pragma on the same line.
sub _source_says_use_utf8 {
  my ($src) = @_;
  return 0 if $src !~ /\buse\s+utf8\b/;
  my $pod = 0;
  for my $line (split /\n/, $src) {
    if ($pod) { $pod = 0 if $line =~ /^=cut\b/; next }
    if ($line =~ /^=[a-zA-Z]/) { $pod = 1; next }
    last if $line =~ /^__(?:END|DATA)__\b/;
    next if $line =~ /^\s*#/;
    (my $code = $line) =~ s/\s#.*//;
    return 1 if $code =~ /(?:^|[;{])\s*use\s+utf8\b/;
  }
  return 0;
}

sub _preprocess_source {
  my ($src) = @_;
  # hex()/oct() on a hex-float mantissa (below) can exceed 0xffffffff (32-bit),
  # which makes Perl emit spurious 'Hexadecimal number > 0xffffffff non-portable'
  # / 'Integer overflow' warnings *from our own toolchain* while transpiling source
  # that legitimately contains large hex literals (hexfp.t, sprintf.t). These
  # conversions are intentional and correct on 64-bit, so silence the noise.
  no warnings 'portable', 'overflow';
  # Convert C99/Perl hex/binary/octal float literals (0x1.8p-1, 0b10p-2, 010.1p0)
  # to decimal before PPI sees them. PPI doesn't understand the 'p' exponent marker
  # and misparses 0x1.8p-1 as: 0x1 . p - 1 (hex-num, concat, bareword, minus, num).
  # Perl allows underscore separators anywhere in these literals.
  #
  # CRITICAL: only convert *numeric literals*, never text that merely looks like one
  # inside a quoted string (e.g. the string '0x1p+0' must stay '0x1p+0', not become
  # '1'). Each substitution therefore matches a quoted string as its FIRST alternative
  # and passes it through unchanged, so the float pattern is never seen inside a string.
  # A float pattern inside a comment is harmless to convert — PPI discards
  # comments — but a comment must still be CONSUMED by the pass-through
  # alternative, and that is not cosmetic (s415):
  #
  #   AN APOSTROPHE IN A COMMENT OPENS A STRING THAT NEVER CLOSES until the
  #   next one, and everything between the two is passed through untouched.
  #   `# it doesn't matter` … `# that's all` therefore hid a whole `format`
  #   block from the stripper below — measured in t/op/closure.t (267 passing
  #   rows), t/comp/parser.t, t/op/gv.t and t/uni/gv.t, where the unstripped
  #   block then swallowed the following statement (the exact corruption the
  #   stripper exists to prevent).  Every pass here has the same failure mode:
  #   the rewrite it owes silently does not happen, and PPI mis-structures the
  #   statement.
  #
  # So the skip alternative is strings OR a comment.  `$#array` and an escaped
  # `\#` are not comment starts; a `#` inside a string is already covered
  # because the string alternative is tried first at every position.
  my $str_re  = qr{'(?:\\.|[^'\\])*'|"(?:\\.|[^"\\])*"};
  my $skip_re = qr{$str_re|(?<![\$\\])#[^\n]*};
  # Hex float: 0x[hex_][.[hex_]]p[+-][decimal_]
  $src =~ s{($skip_re)|0x([0-9a-fA-F_]*)\.?([0-9a-fA-F_]*)[pP]([+-]?[\d_]+)}{
    if (defined $1) { $1 } else {
      my ($int_str, $frac_str, $exp_str) = ($2, $3, $4);
      $int_str  =~ s/_//g;
      $frac_str =~ s/_//g;
      $exp_str  =~ s/_//g;
      my $mantissa = ($int_str ne '' ? hex($int_str) : 0);
      $mantissa += hex($frac_str) / (16 ** length($frac_str)) if $frac_str ne '';
      sprintf("%.17g", $mantissa * (2 ** $exp_str));
    }
  }gex;
  # Binary float: 0b1.1p0, 0b10p-2
  $src =~ s{($skip_re)|0b([01_]+)(?:\.([01_]*))?[pP]([+-]?[\d_]+)}{
    if (defined $1) { $1 } else {
      my ($int_str, $frac_str, $exp_str) = ($2, $3 // '', $4);
      $int_str  =~ s/_//g;
      $frac_str =~ s/_//g;
      $exp_str  =~ s/_//g;
      my $mantissa = oct("0b$int_str");
      $mantissa += oct("0b$frac_str") / (2 ** length($frac_str)) if $frac_str ne '';
      sprintf("%.17g", $mantissa * (2 ** $exp_str));
    }
  }gex;
  # Octal float: 010.1p0, 00p0.  Lookbehind prevents matching digits inside a larger number.
  $src =~ s{($skip_re)|(?<!\w)0([0-7_]+)(?:\.([0-7_]*))?[pP]([+-]?[\d_]+)}{
    if (defined $1) { $1 } else {
      my ($int_str, $frac_str, $exp_str) = ($2, $3 // '', $4);
      $int_str  =~ s/_//g;
      $frac_str =~ s/_//g;
      $exp_str  =~ s/_//g;
      my $mantissa = oct("0$int_str");
      $mantissa += oct("0$frac_str") / (8 ** length($frac_str)) if $frac_str ne '';
      sprintf("%.17g", $mantissa * (2 ** $exp_str));
    }
  }gex;
  # Perl-4 `'` package separator in a SUB DECLARATION name: `sub x'y {…}`
  # → `sub x::y {…}` (A'B == A::B, valid through the 5.40 oracle).  PPI
  # cannot tokenize the tick form at all — `sub x'y { 1 }` reads as
  # Word(sub) Word(x) Quote::Single("'y { 1 }\nx'"), destroying everything
  # up to the next apostrophe — so this must be normalised before PPI.
  # Deliberately narrow: only after `sub\s+`, so `don't`/`can't` in code,
  # comments, regex or tr content are never touched; the $str_re
  # alternative passes quoted strings through untouched.  Symbolic uses of
  # tick names in STRINGS (`&{"x'y"}`) are normalised at runtime instead
  # (%p-tick-package-seps).  Bareword calls `x'y()` stay unsupported.
  # A LEADING tick names the main package: `sub 'Hello'_x` is main'Hello'_x,
  # i.e. Hello::_x (perl 5.40.3; t/comp/parser.t:456, ppi-upstream-bugs §46).
  $src =~ s{($skip_re)|\bsub(\s+)('[A-Za-z_]\w*(?:'[A-Za-z_]\w*)*|[A-Za-z_]\w*(?:'[A-Za-z_]\w*)+)}{
    if (defined $1) { $1 } else {
      my ($ws, $name) = ($2, $3);
      $name =~ s/^'//;
      $name =~ s/'/::/g;
      "sub$ws$name";
    }
  }gex;
  # Strip type annotations from foreach loop variables: `for my Dog $spot` → `for my $spot`.
  # Perl allows `for my ClassName $var` but PPI can't parse the ClassName and stops,
  # producing a broken AST. PCL ignores type constraints anyway, so just drop them.
  $src =~ s/\b(for(?:each)?\s+(?:my|our))\s+[A-Za-z_]\w*(?:::[A-Za-z_]\w*)*\s+(\$)/$1 $2/g;
  # `CORE::my`/`CORE::our`/`CORE::state`/`CORE::local` → drop the `CORE::`.  The
  # prefix forces the core builtin meaning over a same-named user sub, but a
  # declarator can NEVER be shadowed by a user sub (they are grammar keywords,
  # not overridable functions), so `CORE::my` is exactly `my` in every context.
  # It MUST be normalised at the source level rather than on the PPI tree: PPI
  # does not recognise the CORE::-prefixed declarator and mis-structures the
  # enclosing construct (`for CORE::my $v (@l) {…}` yields a `for` compound with
  # NO list/block child — the loop is lost).  The leading $str_re alternative
  # passes quoted strings through untouched, so the identical text inside a
  # string literal is never rewritten.  The negative lookbehind keeps a package
  # variable like `$CORE::my` intact (only a bare declarator word is a target),
  # and the lookahead requires the declarator context (whitespace then a sigil
  # or `(`), so only an actual `CORE::my $x` / `CORE::our (@a)` form is rewritten.
  $src =~ s/($skip_re)|(?<![\w\$\@\%:])CORE::(my|our|state|local)\b(?=\s*[\$\@\%\(])/ defined $1 ? $1 : $2 /ge;
  return $src;
}

# `format NAME = … .` report templates are not supported (docs/not-supported.md
# "format / write"): a declaration does nothing.  PCL's PPI builds one as its
# own statement -- Word `format`, the name, `=`, and a PPI::Token::Format
# holding the picture and argument lines up to the `.` line (vendor/PPI,
# docs/ppi-upstream-bugs.md §40) -- so the statement is taken out of the
# document HERE, at the one place every document is parsed, and replaced by
# the newlines it spanned, so that every later line keeps its number and a
# diagnostic points where perl would point.  (Until s532e a line-anchored
# SOURCE pass, `_strip_format_blocks`, blanked the lines before PPI saw them,
# because PPI lexed the body as code and swallowed the next statement; it also
# blanked format-shaped lines inside here-docs and strings, which this does
# not.)
sub _elide_format_declarations {
  my ($doc) = @_;
  my $formats = $doc->find('PPI::Token::Format') or return;
  for my $body (@$formats) {
    my $stmt = $body->parent;
    next unless $stmt && $stmt->isa('PPI::Statement')
             && $stmt->schild(0) && $stmt->schild(0)->content eq 'format';
    my $lines = () = $stmt->content =~ /\n/g;
    $stmt->insert_before(PPI::Token::Whitespace->new("\n" x $lines))
      if $lines;
    $stmt->remove;
  }
  return;
}

# PCL's PPI lexes a SPACED scalar (`$ bits`, docs/ppi-upstream-bugs.md §39)
# as ONE Symbol whose text keeps the whitespace, as PPI keeps all text.  The
# compiler keys on a variable's content, so the ONE place that drops the
# whitespace is here, in place (no re-parse), for whole documents and for
# fragment documents alike (both entries call it).  `$ _` is the Magic `$_`.
#
# The same holds for a punctuation variable in braces (`@{+}`, `${ ! }`,
# §9): PCL's PPI makes it ONE Magic token keeping the braced text, and the
# compiler's spelling is the plain one (`@+`), as
# Pl::PExpr::braced_punct_magic_name decides for the string scanner too.
#
# And a spaced CALL SIGIL (`\& name`, `defined & name`, `& name(1)`, #6601): PPI
# reads Operator `&` and Word, the compiler's one spelling is the Symbol `&name`.
# perl reads the sigil where it expects a term, so a `&` behind a value or behind
# a word that is no builtin with an operand stays the bitwise operator.
#
# The mirror (#9140): PPI reads `&MASK` in `$x &MASK` as the call, perl, behind a
# value, as the operator `&` and the word.
sub _canonical_spaced_symbols {
  my ($doc, $src) = @_;
  return if defined $src && $src !~ /\$[ \t]|[\$\@%]\{|(?<!&)&\s|[\w\)\]\}'"+-]\s*&[\w:]/;   # the source names none
  my $syms = $doc->find(sub {
    ($_[1]->isa('PPI::Token::Symbol') || $_[1]->isa('PPI::Token::Magic'))
      && $_[1]->content =~ /^(?:\$[ \t]|[\$\@%]\{\s*[^\w\s{}]\s*\}\z)/
  }) || [];
  for my $tok (@$syms) {
    my $c = $tok->content;
    if ($c =~ /^([\$\@%])\{(.*)\}\z/s) {
      $c = Pl::PExpr::braced_punct_magic_name($1, $2) // $c;
    }
    $c =~ s/^\$[ \t]+/\$/;
    $tok->{pcl_spelled} = $tok->content;      # (TokenUtils::code_uses counts places in the source)
    $tok->set_content($c);
  }
  for my $amp (@{ $doc->find(sub {
         $_[1]->isa('PPI::Token::Operator') && $_[1]->content eq '&' }) || [] }) {
    my $name = $amp->snext_sibling;
    next if !$name || !$name->isa('PPI::Token::Word') || _token_autoquoted($name)
         || !_sigil_position($amp);
    $amp->insert_before(PPI::Token::Symbol->new('&' . $name->content));
    $amp->delete;
    $name->delete;
  }
  for my $sym (@{ $doc->find(sub {
         $_[1]->isa('PPI::Token::Symbol') && $_[1]->content =~ /^&[\w:]/ }) || [] }) {
    next if !_behind_value($sym);
    $sym->insert_before(PPI::Token::Operator->new('&'));
    $sym->insert_before(PPI::Token::Word->new(substr $sym->content, 1));
    $sym->delete;
  }
  return;
}

# How many operands the builtin takes that the token WORD names (Config's table).
sub _builtin_arity {
  my ($word) = @_;
  state $arity = Pl::PExpr::Config->new->known_no_of_params;
  return $arity->{ $word->content };
}

# Does perl expect a TERM at the operator token TOK, so that it is a sigil there?
sub _sigil_position {
  my ($tok) = @_;
  my $prev = $tok->sprevious_sibling or return 1;
  return 1 if $prev->isa('PPI::Token::Cast');
  return $prev->content !~ /^(?:\+\+|--|->)\z/ if $prev->isa('PPI::Token::Operator');
  return $prev->isa('PPI::Token::Word') && !_token_autoquoted($prev)
      && ($prev->content =~ /^(?:return|goto)\z/ || (_builtin_arity($prev) // 0) ne '0');
}

# Does a value end right before the token TOK, so that perl reads an operator
# there?  Yes only where that is certain: behind a block (`map { } &f`) or a sub's
# name (`foo &f`) the `&` may begin an argument, and stays what PPI made it.
sub _behind_value {
  my ($tok) = @_;
  my $prev = $tok->sprevious_sibling or return 0;
  return 1 if grep { $prev->isa("PPI::$_") }
    qw(Structure::List Structure::Subscript Token::Number Token::Quote Token::ArrayIndex);
  my $before = $prev->sprevious_sibling;
  return $before && $before->isa('PPI::Token::Cast') if $prev->isa('PPI::Structure::Block');    # @{ ... }
  if ($prev->isa('PPI::Token::Word')) {                    # a method's name, time
    return $before && $before->content eq '->'
        || (_builtin_arity($prev) // '') eq '0' && !_token_autoquoted($prev);
  }
  return _behind_value($prev) if $prev->content =~ /^(?:\+\+|--)\z/;
  return 0 if !$prev->isa('PPI::Token::Symbol') || $prev->content =~ /^&/;
  # `print $fh &f`, and any list operator: with a space the scalar is its handle
  return !($prev->content =~ /^\$/ && $before && $before->isa('PPI::Token::Word')
           && $tok->previous_sibling != $prev && !_operand_of_one($before));
}

# Is WORD no list operator: a named unary operator, or a word of the grammar?
sub _operand_of_one {
  my ($word) = @_;
  return 1 if $word->content =~ /^(?:return|if|unless|while|until|my|our|local|state)\z/;
  my $n = _builtin_arity($word);
  return defined $n && !grep { $_ != 0 && $_ != 1 && $_ != -2 } ref $n ? @$n : $n;
}

# Perl allows whitespace between a sigil and its identifier (`my $ bits = …`
# is the variable $bits — perl's own caller.t line 279 uses this).  PPI
# tokenizes that as a Cast token followed by a bare Word, and PCL then emits
# WRONG code (`print $ arr[1]` called an undefined function `pl-arr`).  A
# genuine dereference Cast is always followed by a Symbol, Magic token, or
# {...} block — never a bare Word — so Cast+Word is unambiguously the
# spaced-sigil form.  Merge the name into the Cast; the caller re-parses, and
# the serialized `$bits` re-tokenizes as one ordinary Symbol.  Working on the
# PPI tree means strings/regex bodies are never touched.  Deliberately Word
# ONLY: names PPI tokenizes as something else (`$ x` → Operator, `$ s` →
# a swallowed substitution) are unsalvageable-torture territory and stay
# unsupported, as does `foreach my $ i` (PPI fails the whole parse).
sub _fix_spaced_sigils {
  my ($doc) = @_;
  my $changed = 0;
  for my $tok (@{ $doc->find('PPI::Token::Cast') || [] }) {
    my $sig = $tok->content;
    next unless $sig eq '$' || $sig eq '@' || $sig eq '%';
    my $next = $tok->snext_sibling;
    next unless $next && $next->isa('PPI::Token::Word');
    my $name = $next->content;
    next unless $name =~ /^(?:::)?\w+(?:(?:::|')\w+)*$/;
    $tok->set_content($sig . $name);
    $next->delete;
    $changed = 1;
  }
  return $changed;
}

# A LOOP STATEMENT MODIFIER IS ITS BLOCK LOOP (s494p, task #2098 member 3).
# `EXPR for LIST;` is perl's `for (LIST) { EXPR; }`, and `EXPR while COND;` /
# `EXPR until COND;` are `while (COND) { EXPR; }` / `until (COND) { EXPR; }`
# — same `$_` aliasing, same `last`/`next`, same statement value (probed
# 5.40.3: `sub f { $_ for 1..3 }` and `sub g { for (1..3) { $_ } }` return the
# same list in both contexts).  PCL compiled the two spellings through
# DIFFERENT routes: the block went native (Parser2's foreach / while arms, with
# the raw-slot, str-buffer and foreach-range licences), the modifier went
# whole-statement through the v1 seam — so every variable the modifier body
# wrote was BOXED, and `$s .= "ab" for 1 .. $n` stayed QUADRATIC (200k
# appends 30 s) where the block spelling is linear.  Normalising the modifier
# into the block spelling HERE, once, gives both routes one compiler (rule 11)
# and needs no second emitter.
#
# Declined (the statement keeps its old route, which is always correct):
#   * a `my` / `our` / `state` anywhere in it — the block would SCOPE the
#     declaration.  `local` IS desugared: perl restores a modifier's `local`
#     once per iteration (probed: `our $p = "o"; local $p = $_ for 1, 2` leaves
#     $p "o"), which is exactly the block's scope — the old route DROPPED it;
#   * `do BLOCK while COND` / any statement starting with `do` — the body
#     runs BEFORE the first test;
#   * a heredoc (its body is attached to the LINE, which reordering breaks);
#   * a LIST / COND that spans lines — the EXPR moves after it, so its line
#     numbers (`die` messages, `__LINE__`, caller) would shift;
#   * a leading label, and any statement PPI did not class as plain.
#
# ONE difference stays: a `while` / `until` MODIFIER is not a scope for the
# match variables, where the block loop is (task #684, probed 5.40.3:
# `$m = ($s =~ /(b)/) while $c--; print $1` prints "b"; the `for` modifier IS
# one, like its block).  The loops this pass makes from a while / until
# modifier are recorded in %$made, keyed "LINE\0TEXT" (the text survives the
# reparse and any later one, a flag on the node would not), and Parser2's
# while arm reads it (Pl::Parser2::_from_loop_modifier).
sub _desugar_loop_modifiers {
  my ($doc, $made) = @_;
  my ($changed, $indexed) = (0, 0);
  # A SUB NAMED LIKE THE KEYWORD (`state sub for() { 3 }` … `$t += for for
  # 1..2;`, t/op/lexsub.t's shapes, task #374(b)) makes the same word a TERM
  # in some positions — the lexsub rename decides which, position by
  # position, AFTER this pass.  A document that declares one keeps the old
  # route for that modifier word.
  my %kw_sub;
  for my $w (@{ $doc->find(sub {
                 $_[1]->isa('PPI::Token::Word') && $_[1]->content eq 'sub' }) || [] }) {
    my $n = $w->snext_sibling;
    $kw_sub{ $n->content } = 1
      if $n && $n->isa('PPI::Token::Word')
         && $n->content =~ /^(?:for|foreach|while|until)$/;
  }
  # INNERMOST FIRST (reverse document order): a statement nested inside
  # another one's EXPR is rewritten before the outer one reads its text.
  # A `local …` statement is a Statement::Variable to PPI; `my`/`our`/`state`
  # ones are declined below anyway.
  my $plain = sub {
    my $r = ref $_[1];
    return 1 if $r eq 'PPI::Statement';
    return 0 if $r ne 'PPI::Statement::Variable';
    my $w = $_[1]->schild(0);
    return $w && $w->isa('PPI::Token::Word') && $w->content eq 'local' ? 1 : 0;
  };
  for my $st (reverse @{ $doc->find($plain) || [] }) {
    my @ch = $st->children;
    my ($mi) = grep {
      Pl::PExpr::Config::is_statement_modifier_word($ch[$_])
    } 0 .. $#ch;
    next if !defined $mi;
    my $mod = $ch[$mi]->content;
    next if $mod !~ /^(?:for|foreach|while|until)$/ || $kw_sub{$mod};
    my @expr = @ch[0 .. $mi - 1];
    my @rest = @ch[$mi + 1 .. $#ch];
    my $semi = (@rest && $rest[-1]->isa('PPI::Token::Structure')
                && $rest[-1]->content eq ';') ? pop @rest : undef;
    my @es = grep { $_->significant } @expr;
    my @rs = grep { $_->significant } @rest;
    next if !@es || !@rs;
    next if $es[0]->isa('PPI::Token::Label');
    next if $es[0]->isa('PPI::Token::Word') && $es[0]->content eq 'do';
    next if $st->find_first(sub {
      ($_[1]->isa('PPI::Token::Word')
         && $_[1]->content =~ /^(?:my|our|state)$/)
        || $_[1]->isa('PPI::Token::HereDoc')
    });
    my $list = join '', map { $_->content } @rest;
    next if $list =~ /\n/;
    $list =~ s/^\s+//;
    $list =~ s/\s+$//;
    # A LIST already in parentheses keeps them: `for ((1..3))` would hide the
    # range from the foreach-range split.
    # An EMPTY one does not: the block spelling `for () {…}` is a perl SYNTAX
    # error (and `while () {…}` loops forever), while the modifier `EXPR for
    # ()` / `EXPR while ()` runs EXPR never — `(())` is the block spelling of
    # that empty list, exactly what a `while ()` modifier (a Condition, not a
    # List, to PPI) already got here (s499i, #2465).
    $list = "($list)"
      if !(@rs == 1 && $rs[0]->isa('PPI::Structure::List')
           && $rs[0]->schildren);
    # EXPR keeps its own text AND the whitespace / comments that followed it,
    # so its tokens stay on their lines.
    my $etext = join '', map { $_->content } @expr;
    my ($body, $gap) = $etext =~ /^(.*?)(\s*)\z/s;
    my @toks = $st->tokens;
    if ($made && $mod =~ /^(?:while|until)$/) {
      # the passes before this one edit tokens in place: lines indexed before
      # them may be stale, so index once, here (later rewrites in this loop
      # touch only text AFTER the statements still to come)
      $doc->flush_locations, $doc->index_locations if !$indexed++;
      $made->{ $toks[0]->line_number . "\0$mod $list { $body;$gap }" } = 1;
    }
    # The statement's own `;` stays after the block: PPI's lexer reads a `*`
    # right after a block's `}` as MULTIPLICATION, so the next statement
    # `*{"name"} = …` (Moo::Role:71) would lex as `} * {…}` without it.
    $toks[0]->set_content("$mod $list { $body;$gap }" . ($semi ? ';' : ''));
    $_->set_content('') for @toks[1 .. $#toks];
    $changed = 1;
  }
  return $changed;
}

# PPI's `->symbol` — the ONE question 40 sites in this compiler ask a Symbol
# token, "which variable is this" — answers `%a` for the `$a` in `*$a{SCALAR}`.
# Its rule is "a `{…}` after a `$`-symbol means the symbol is really `%a`,
# UNLESS a cast trumps the braces", and its cast set is `$ @ %`: `*` is
# missing (PPI 1.291, `PPI::Token::Symbol::symbol`, docs/ppi-upstream-bugs.md
# §24).  But `*$a{SCALAR}` is perl's GLOB-SLOT syntax — `*{$a}{SCALAR}`, where
# `$a` is the scalar holding the glob name — and `*$a[0]{…}` is not even valid
# perl, so the braces after a `*` cast are never an element access.
#
# The damage was silent and total: the rename walk (then `_rename_decl_within`)
# skipped a token whose ->symbol is a different variable, so the `my $a` rename (`$a__excl__0`) left
# the `$a` inside `*$a{SCALAR}` pointing at the never-assigned PACKAGE global
# and the whole top-level form died "Can't use an undefined value as a symbol
# reference" — t/uni/parser.t lost 35 rows to it (task #663).  Every OTHER
# ->symbol consumer (span analysis, capture detection, promotion) was equally
# misinformed.
#
# Fixed where all of them pass through, by normalising the odd spelling into
# the one the generic machinery already consumes (CLAUDE.md rule 11): the
# Symbol's text is wrapped in braces, so the caller's reparse produces
# `*{$a}{SCALAR}` — the same emission (`(p-glob-slot (p-dynamic-typeglob $a)
# …)`, verified byte-identical) with a Symbol PPI cannot mis-canonicalise,
# because it no longer has the subscript as its own next sibling.
#
# PCL's PPI answers ->symbol correctly since s527b (group L adds `*` to the
# cast set), and this repair STAYS anyway, measured: deleting it changed core
# Carp.pm's `*$_{HASH}` from `(p-glob-slot (p-dynamic-typeglob $_) "HASH")` to
# `(p-dynamic-typeglob (p-gethash %_ "HASH"))` -- the expression LOWERING reads
# Cast(*) Symbol Subscript as a cast of an element access, so the braced
# spelling is what it consumes, not only what ->symbol needs.
sub _brace_glob_slot_symbol {
  my ($doc) = @_;
  my $changed = 0;
  for my $tok (@{ $doc->find('PPI::Token::Cast') || [] }) {
    next unless $tok->content eq '*';
    my $sym = $tok->snext_sibling;
    next unless $sym && $sym->isa('PPI::Token::Symbol') && $sym->raw_type eq '$';
    my $after = $sym->snext_sibling;
    next unless $after && $after->isa('PPI::Structure')
             && ($after->braces // '') eq '{}';
    $sym->set_content('{' . $sym->content . '}');
    $changed = 1;
  }
  return $changed;
}

# ---- Core feature pragmas, answered for PPI's own lexer (task #360) -------
#
# PPI decides whether `try` / `signatures` are IN EFFECT at a token, and it
# gets two of perl's three spellings wrong: `use experimental 'try'` comes back
# as `signatures => 0`, and a VERSION BUNDLE (`use v5.40`) answers signatures
# only — so `use v5.40; try {…} catch ($e) {…}` lexed like the no-feature case
# (one swallowing statement) and the whole statement was DROPPED, announced,
# rc 0.  `use feature 'try'` was the only spelling that worked.
#
# A feature-enabling CORE pragma is LANGUAGE, not module behaviour (CLAUDE.md
# 9a): `feature`, `experimental` and the `use vN` bundles are perl's own, the
# way `strict` / `warnings` / `utf8` already are here.  And the mechanism is
# PPI's OWN hook — `custom_feature_include_cb` is consulted BEFORE its built-in
# logic — so this is a table, not a source rewrite.  Returning undef falls
# through to PPI, which still owns every other include.
#
# The bundle thresholds are perl's, read off `%feature::feature_bundle` rather
# than guessed: `try` is in bundles 5.39 and 5.40, `signatures` from 5.35.
# They are a STATIC table on purpose — PCL must compile `use v5.40; try` the
# same way whatever perl it happens to run under — and `Pl/t/feature-pragma-01.t`
# re-derives them from the running perl so a drift fails a row.
#
# `defer` (5.36) and `class` (5.38) are in NO numbered bundle -- only `:all`
# holds them (probed: %feature::feature_bundle) -- so their threshold is the
# `:all` number (9e9) the bundle-name branch below uses.  PPI's Lexer builds
# their statements under the feature (docs/ppi-upstream-bugs.md §52 §53),
# which `feature_statement_refusal` refuses statement by statement.
our %PCL_FEATURE_BUNDLE = (signatures => 5.035, try => 5.039,
                           defer => 9e9, class => 9e9);

# The features of %PCL_FEATURE_BUNDLE that a MODULE's import turns on for its
# caller, per module name: { MODULE => { try => 'perl' } } (#7444; the fact is
# the module's own `import` sub, module_import_effects).  Set by Parser2::parse
# for the extent of one unit (_lexer_features_reread), so every reparse and
# fragment of the unit reads its `use MODULE` lines the same way.
our $IMPORTED_FEATURES = {};

sub _pcl_feature_include_cb {
  my ($inc) = @_;
  my $type = $inc->type // '';
  return undef if $type ne 'use' && $type ne 'no';       # require enables nothing
  # `use v5.40;` / `use 5.040;` — a VERSION BUNDLE.  It REPLACES the scope's
  # feature set (perl: `use feature 'try'; use v5.36;` leaves try OFF), which
  # is why the "off" answers here are explicit rather than omitted.
  my $v = $inc->version;
  if (defined $v && length $v) {
    return undef if $type eq 'no';
    my $n = _perl_version_number($v);
    return undef if !defined $n;
    return { map +($_ => ($n >= $PCL_FEATURE_BUNDLE{$_} ? 'perl' : 0)),
             keys %PCL_FEATURE_BUNDLE };
  }
  my $module = $inc->module // '';
  if ($module ne 'feature' && $module ne 'experimental') {
    my $fx = $IMPORTED_FEATURES->{$module} or return undef;
    return $type eq 'use' && include_calls_import($inc) ? { %$fx } : {};
  }
  # perl's experimental.pm is `feature->import(@names)` plus a warnings
  # unimport, so for the features PPI's lexer knows the two spellings are the
  # same answer.  Naming only what the statement asks for matters: a returned
  # key STOPS PPI's logic, and `use experimental 'try'` must not also claim
  # something about signatures (which is exactly PPI's bug here).
  my $on = $type eq 'use' ? 'perl' : 0;
  my %mods;
  my @names = map { split ' ' } _include_string_args($inc);
  # A bare `no feature;` resets the scope to the default bundle (task #2692).
  if (!@names && $type eq 'no' && $module eq 'feature') {
    return { map +($_ => 0), keys %PCL_FEATURE_BUNDLE };
  }
  for my $name (@names) {
    if (exists $PCL_FEATURE_BUNDLE{$name}) { $mods{$name} = $on; next }
    next if $module ne 'feature';
    # A BUNDLE NAME (task #2692): `:5.40` (a third component is ignored, as
    # perl does), `:all`, `:default`.  It ADDS (or with `no`, removes) the
    # bundle's features, exactly the set `use v5.NN` of that version holds,
    # read off the same thresholds -- unlike `use v5.NN` it does not reset
    # the rest of the scope's features.  `:default` holds none of these.
    my $n = $name eq ':all' ? 9e9
          : $name =~ /^:5\.0*(\d+)(?:\.\d+)?\z/ ? 5 + $1 / 1000
          : undef;
    next if !defined $n;
    for my $f (keys %PCL_FEATURE_BUNDLE) {
      $mods{$f} = $on if $n >= $PCL_FEATURE_BUNDLE{$f};
    }
  }
  # An EMPTY answer, not undef: this table owns both pragmas outright, and
  # "you asked for a feature I do not model" must mean "nothing changes".
  # Falling through would hand `use experimental 'defer'` back to PPI, whose
  # experimental branch answers `signatures => 0` for it — silently turning
  # OFF a feature an earlier `use feature 'signatures'` switched on.
  return \%mods;
}

# A perl version literal as a number comparable with the bundle table above:
# `v5.40` / `v5.40.1` are dotted (minor is thousandths), `5.036` is already
# one.  Deliberately NOT version.pm — `lib/` carries a version.pm SHIM for
# transpiled code, and the transpiler must not depend on which of the two its
# own @INC finds first.
sub _perl_version_number {
  my ($v) = @_;
  return undef if !defined $v;
  $v =~ s/_//g;
  return $1 + $2 / 1000 + ($3 // 0) / 1_000_000
    if $v =~ /^v(\d+)\.(\d+)(?:\.(\d+))?\z/
    || $v =~ /^(\d+)\.(\d+)\.(\d+)\z/;
  return $v + 0 if $v =~ /^\d+(?:\.\d+)?\z/;
  return undef;
}

# Does this `use` / `no` call the module's import / unimport?  Not with an
# EMPTY list (`use M ()`, `use M qw()`): perl then loads the module and calls
# nothing, so none of its import EFFECTS apply (#2872, #2874).
sub include_calls_import {
  my ($inc) = @_;
  # PPI's ->arguments dies on a malformed include (`use,` inside an
  # expression -- invalid perl, but it must not crash the compiler).
  my @args = eval { $inc->arguments };
  return 1 if $@ || @args != 1;
  my $a = $args[0];
  return 0 if $a->isa('PPI::Structure::List') && !$a->schildren;
  return 0 if $a->isa('PPI::Token::QuoteLike::Words') && !(my @w = $a->literal);
  return 1;
}

# The string arguments of an include, in order (a computed string is none):
# parenthesised spellings alike.  (PPI has a private _decompose_arguments; this
# reads the public ->arguments instead, so a PPI internal cannot move under us.)
sub _include_string_args {
  my ($inc) = @_;
  my @out;
  for my $arg ($inc->arguments) {
    my @toks = $arg->isa('PPI::Token') ? ($arg)
             : $arg->isa('PPI::Node')
               ? @{ $arg->find(sub {
                    $_[1]->isa('PPI::Token::Quote') || $_[1]->isa('PPI::Token::QuoteLike') }) || [] }
             : ();
    push @out, map { Pl::PExpr::TokenUtils::literal_value($_) } @toks;
  }
  return @out;
}

# The words of a WORD LIST written as a glob -- `use List::Util <max sum>`,
# `use builtin <floor ceil>`: `<a b>` is glob("a b"), and a pattern without a
# wildcard is itself, so it is the list of its words, a compile-time constant
# as qw<a b> is (perlop "I/O Operators"; docs/ppi-upstream-bugs.md §76).  The
# STATIC readers of an import list (the prototype merge, `use builtin`, the
# feature list) ask it beside their qw arm; the run-time import list needs
# nothing, it globs.  () for every other token: a readline (`<FH>`, `<$fh>`,
# `<>`), a real pattern, a quote or an interpolation inside the brackets.
sub word_list_glob_words {
  my ($t) = @_;
  return () if !$t->isa('PPI::Token::QuoteLike::Readline');
  my ($in) = $t->content =~ /\A<(.*)>\z/s;
  return () if !defined $in || $in =~ /\A\$?[\w':]*\z/;
  return () if $in =~ /[*?\[\]{}~\\"'\$\@]/;
  return split ' ', $in;
}

# THE PPI construction site.  Every document PCL parses is built here — the
# first parse and the post-repair reparse below — so the feature callback is
# attached once and cannot drift between them.  keep_line_endings (PCL's PPI,
# §65): the source is tokenized as it is, a CR is a character as for perl, and
# the CR LF of a source FILE has already been given perl's reading
# (_file_line_endings) by the caller that knows it is a file.
sub _ppi_new {
  my ($src, %opt) = @_;
  my $doc = PPI::Document->new(\$src,
                               custom_feature_include_cb => \&_pcl_feature_include_cb,
                               keep_line_endings => 1,
                               %opt);
  return $doc;
}

# perl's line reader for a source FILE turns every CR LF into LF (toke.c
# without PERL_STRICT_CR) -- in code, comments, multi-line literals and
# here-doc bodies alike -- keeps a lone CR as a character, and leaves the
# __DATA__ / __END__ section raw (the program reads it from the handle).  So a
# FILE's text gets that reading here, once, before the parse; an eval STRING
# does not (perl keeps its CRs; its here-doc bodies are _eval_heredoc_line_endings').
# Only a text holding a CR LF pays the extra tokenization that finds the data
# section.  docs/ppi-upstream-bugs.md §65.
sub _file_line_endings {
  my ($src) = @_;
  return $src if index($src, "\r\n") < 0;
  my $doc = _ppi_new($src);
  my $sep = $doc ? $doc->find_first('PPI::Token::Separator') : undef;
  return $src =~ s/\r\n/\n/gr if !$sep;
  my @lines = split /(?<=\n)/, $src;
  my $last  = $sep->line_number - 1;
  $last = $#lines if $last > $#lines;
  s/\r\n\z/\n/ for @lines[0 .. $last];
  return join '', @lines;
}

# The here-doc bodies of an eval STRING: perl turns a CR LF and a lone CR into
# LF there (toke.c S_scan_heredoc on the one eval buffer), while the eval's
# literals keep every CR (§65).  PPI keeps the body's bytes, so they are given
# perl's reading in place -- the token's own lines, which every reader
# (`->heredoc`) and the serialization of a reparse share.
sub _eval_heredoc_line_endings {
  my ($doc) = @_;
  for my $h (@{ $doc->find('PPI::Token::HereDoc') || [] }) {
    s/\r\n?/\n/g for @{ $h->{_heredoc} };
  }
  return $doc;
}

# The one eval shape PPI's LF lines cannot read: a here-doc whose lines end in a
# lone CR (or CR CR LF), which perl's eval takes as line ends (S_scan_heredoc)
# -- PPI then finds no terminator line.  True when the text holds such a CR and
# a here-doc of the document is unterminated (PPI leaves its terminator line
# undefined); the caller re-parses _normalised_line_endings' text, PPI's own
# reading before keep_line_endings (task #4902: the string CRs of that text are
# lost, as they were).
sub _lone_cr_heredoc_unterminated {
  my ($doc, $src) = @_;
  return 0 if $src !~ /\r(?!\n)/;
  return scalar grep { !defined $_->{_terminator_line} }
                     @{ $doc->find('PPI::Token::HereDoc') || [] };
}

sub _normalised_line_endings { $_[0] =~ s/\r{1,2}\n|\r/\n/gr }

sub _ppi_parse {
  my ($self, $src, %opt) = @_;
  # %opt is how EVAL-MODE seeds the lexer with the features in effect at the
  # eval SITE (#364): perl's feature pragmas are lexical and a string eval
  # inherits them, but this parse only ever sees the bare eval text.
  # `in_eval` is OURS, not PPI's: a string eval's text cannot see the sub the
  # eval sits in, so an unowned __SUB__ there is not "outside any sub".
  my $in_eval = delete $opt{in_eval};
  my $doc = _ppi_new($src, %opt);
  # _extract_prototype_attributes must run BEFORE _desugar_anon_signatures:
  # it strips the `:prototype(...)` attribute (and wraps anon subs), and the
  # signature desugar then finds the now-attribute-free `sub` it spliced in
  # (its find() runs over the already-mutated tree).
  # _rewrite_current_sub runs LAST: an ANON sub's signature is a single
  # Token::Prototype until _desugar_anon_signatures turns it into statements,
  # so a `__SUB__` in a parameter DEFAULT (`sub ($k, $r = __SUB__->($k-1))`)
  # is not a Word — and therefore invisible — before that pass.  A NAMED sub's
  # signature is already a Structure, so it never depended on the order.
  if ($doc && (_fix_spaced_sigils($doc)
               | _brace_glob_slot_symbol($doc)
               | $self->_extract_prototype_attributes($doc)
               | $self->_desugar_anon_signatures($doc)
               | _rewrite_current_sub($doc, $in_eval)
               | _desugar_loop_modifiers($doc, ref $self ? ($self->{_modifier_loops} //= {}) : undef))) {
    my $fixed = $doc->serialize;
    my $redo  = _ppi_new($fixed, %opt);   # the seed applies to the reparse too
    $doc = $redo if $redo;
  }
  _elide_format_declarations($doc) if $doc;
  # AFTER any serialize+reparse: this pass swaps token classes in place with
  # the text unchanged, so a reparse would just re-create the Version tokens.
  _canonical_spaced_symbols($doc, $src) if $doc;
  _reclassify_bare_vwords($doc) if $doc;
  # A DIAGNOSTIC, not a repair — deliberately NOT one of the in-place
  # passes above, so `fragment_doc`'s re-parses do not announce a construct
  # twice (#435 routes those and only those).
  $self->_announce_regex_gaps($doc) if $doc;
  return $doc;
}

# THE FRAGMENT DOCUMENT (task #435).  Everywhere in this compiler that
# re-parses a piece of source — an interpolated subscript, a `@{[ … ]}` block,
# a spliced-in prologue, a renamed embedded span — builds its own
# PPI::Document, and none of them ran the in-place token REPAIRS that
# `_ppi_parse` applies to a whole file.  So a repair shipped at document level
# was silently absent from every fragment: `"$Ｘ[$ｉ]"` read element `$ｉ` as
# the symbolic reference ${"ｉ"} (undef → index 0, a SILENT WRONG) and
# `"$Ｘ[$ｉ+1]"` died calling an undefined sub `ｉ`, because PPI splits `$ｉ`
# into Cast + Word (ppi-upstream-bugs.md §23) and only `_merge_unicode_symbols`
# put it back together.  (Since s527a PCL's own PPI lexes `$ｉ` as one Symbol
# -- vendor/PPI, group G -- and that pass is gone; the fragment's document
# comes from the same tokenizer, so it needs nothing here.)
#
# The passes below are exactly the ones `_ppi_parse` runs AFTER any
# serialize+reparse: the first swaps token CLASSES in place and leaves the
# text untouched (since s527b PCL's own PPI strips an indented here-doc's
# indentation right -- vendor/PPI, group M, §30 -- and that pass is gone),
# and the second (#3244) moves a Block between two statements of a
# print/say/printf paren list without changing the text — which is what makes
# them safe on a fragment.  A fragment is not a
# program, so the passes that rewrite structure (signature desugaring,
# prototype attributes, `__SUB__`) must NOT run here, and do not.
#
# NOT routed through here, deliberately: `_normalize_signature_text`, which
# re-serialises token TEXT and drops comments.  These passes cannot change what
# it produces (they preserve text exactly), so routing it would buy nothing and
# cost a walk on a guarded path.
#
# at => [TOKEN, LINES]: WHERE THE FRAGMENT STANDS (#9200).  The text was lifted
# out of TOKEN and its first line is LINES below the token's.  A fragment
# counts its lines from 1; Pl::Environment::src_location, the one reading of a
# node's location, adds the place, so every statement in it has its line in
# the FILE.  TOKEN may stand in a fragment itself.  LINES is a number, or a sub
# that counts them: most fragments hold no statement and are never asked.
sub fragment_doc {
  # ALWAYS through _ppi_new (#1999): the `$)` source repair lives there, and a
  # fragment that built its own document would take PPI's mis-lex — the same
  # shape #435 fixed for the three token passes below.
  my ($src, %opt) = @_;
  my $at  = delete $opt{at};
  my $doc = _ppi_new($src, %opt);
  return undef unless $doc;
  $doc->{pcl_at} = $at if $at;
  _canonical_spaced_symbols($doc, $src);
  _reclassify_bare_vwords($doc);
  return $doc;
}

# Perl engages v-stringness for a DOTLESS `vNN` only in expression position
# with no sub of that name declared (op/ver.t): `v65 => …` and `$h{v65}`
# autoquote to the plain string "v65" ("v-stringness is not engaged for vX"),
# and a declared `sub v77` wins over the v-string reading — `$x = v77` calls
# it (the "poetry optimization").  PPI tokenizes ALL of these as
# Token::Number::Version, so reclassify the affected tokens as ordinary Words
# and let the existing bareword machinery (fat-comma autoquote, subscript
# autoquote, no-parens sub call) decide the meaning.  Dotted forms
# (v1.2 / 1.2.3) always stay v-strings — even when a sub of the leading name
# exists — and `use`/`require` version statements are never touched.
# Is TOK in one of perl's two bareword-AUTOQUOTE positions -- the left side
# of a fat comma, or the sole content of a hash subscript `{…}`?  Then it is
# a STRING whatever word it is (`__SUB__ => 1`, `$h{v5}`).
sub _token_autoquoted {
  my ($tok) = @_;
  my $next = $tok->snext_sibling;
  return 1 if $next && $next->isa('PPI::Token::Operator') && $next->content eq '=>';
  my $parent = $tok->parent;
  my $gp = $parent && $parent->parent;
  return 1 if $parent && $parent->isa('PPI::Statement::Expression')
           && $gp && $gp->isa('PPI::Structure::Subscript')
           && $gp->start && $gp->start->content eq '{'
           && scalar(grep { $_->significant } $parent->children) == 1;
  return 0;
}

sub _reclassify_bare_vwords {
  my ($doc) = @_;
  my $verts = $doc->find('PPI::Token::Number::Version') || [];
  return if !@$verts;
  my %subs;
  for my $s (@{ $doc->find('PPI::Statement::Sub') || [] }) {
    my $n = $s->name;
    $subs{$n} = 1 if defined $n;
  }
  for my $tok (@$verts) {
    my $c = $tok->content;
    next if $c !~ /^v\d+$/;   # dotless vNN only
    my $stmt = $tok->statement;
    next if $stmt && $stmt->isa('PPI::Statement::Include');
    my $as_word = _token_autoquoted($tok) || $subs{$c};
                      # declared sub wins over the v-string reading
    next if !$as_word;
    my $word = PPI::Token::Word->new($c);
    $tok->insert_before($word);
    $tok->delete;
  }
  return;
}


# __SUB__ (feature "current_sub") is the sub currently executing.  Both
# spellings — the bare word and `CORE::__SUB__` — are rewritten at the shared
# PPI entry, so the answer is static and costs nothing at run time; the walk
# always stops at the INNERMOST enclosing sub.
#
#   NAMED sub  → `(\&name)`.  Its body or its signature default both count as
#     "lexically inside" (op/signatures.t t122: `sub f ($c = 5, $r = $c > 0 ?
#     __SUB__->($c-1) : "")` recurses through the default).  p-backslash-sub's
#     late binding keeps redefinition semantics.
#
#   ANON sub   → a source-level SELF-REFERENCE (task #378).  The closure has
#     no name to take a reference to, so give it one:
#
#       sub { … __SUB__ … }
#         → do { my $__SUB__N; $__SUB__N = sub { … $__SUB__N … }; $__SUB__N }
#
#     `my $w; $w = sub { $w->(…) }` is a shape PCL already compiles, so this
#     rides an existing path with no new mechanism, and `__SUB__ == $f` holds
#     because the variable holds the very coderef being built.  Anon subs that
#     do not mention the token are untouched.  (The rejected alternative was a
#     dynamic *pcl-current-sub* bound per anon call — a special bind on EVERY
#     call to serve a rare token.)  Before #378 these died in the runtime stub,
#     which cost op/sub.t 26 rows by aborting the file at its [perl #122845]
#     closure-recursion test.
sub _rewrite_current_sub {
  my ($doc, $in_eval) = @_;
  my $changed = 0;
  my (@blocks, %words_of);            # anon-sub block => its __SUB__ tokens
  my $regions;                        # current_sub regions, read on demand

  for my $word (@{ $doc->find('PPI::Token::Word') || [] }) {
    next unless $word->parent;
    next unless ($word->content // '') =~ /^(?:CORE::)?__SUB__$/;
    next if _token_autoquoted($word);     # `__SUB__ => 1`, `$h{__SUB__}`: a string
    my ($name, $block) = _current_sub_owner($word);
    if (defined $name) {
      _replace_element($word, "(\\&$name)");
      $changed = 1;
      next;
    }
    # IN NO SUB AT ALL (task #2691): perl's answer is undef ("outside of a
    # subroutine, __SUB__ returns undef") wherever the feature is on, and
    # CORE::__SUB__ needs no feature.  Without the feature the word is an
    # ordinary bareword and stays one.  A STRING EVAL's text is no sub either:
    # perl answers undef there even when the eval sits in a sub (probed
    # 5.40.3), and the feature may come from the eval SITE ($in_eval is the
    # site's inherited feature set).
    if (!$block) {
      my $on = $word->content =~ /^CORE::/
            || ($in_eval && $in_eval->{current_sub});
      if (!$on) {
        $regions //= feature_regions_of($doc, 'current_sub');
        $on = feature_at($regions, $word->location);
      }
      next if !$on;
      _replace_element($word, 'scalar(undef)');
      $changed = 1;
      next;
    }
    # refaddr, NOT the object: PPI overloads stringification to an element's
    # CONTENT, so a text key would both collide between two identical anon
    # subs and go STALE the moment a nested one is rewritten (measured: the
    # outer sub's own __SUB__ silently kept the runtime stub).
    push @blocks, $block unless $words_of{ refaddr $block };
    push @{ $words_of{ refaddr $block } }, $word;
  }

  # Innermost first: wrapping a block SERIALIZES it, so a nested anon sub must
  # already carry its own rewrite when its parent is re-emitted.  Depth is the
  # ancestor count — the same "the covering declaration with the latest start
  # wins" ordering #337's lexical-sub rename uses.
  my %depth = map { refaddr($_) => _ppi_depth($_) } @blocks;
  my $n = 0;                       # per-DOCUMENT: emission stays deterministic
  for my $block (sort { $depth{refaddr $b} <=> $depth{refaddr $a} } @blocks) {
    $changed = 1 if _wrap_anon_self_ref($block, $words_of{ refaddr $block }, $n++);
  }

  return $changed;
}

# Replace one element with the elements a fragment mini-parse produces.
sub _replace_element {
  my ($el, $text) = @_;
  my $ndoc = fragment_doc($text) or return 0;
  my @new = map { $_->isa('PPI::Statement') ? $_->children : $_ }
            $ndoc->children;
  $_->remove for @new;
  $el->insert_before($_) for @new;
  $el->delete;
  return 1;
}

sub _ppi_depth {
  my ($el) = @_;
  my $d = 0;
  $d++ while $el = $el->parent;
  return $d;
}

# The sub a `__SUB__` token belongs to: (NAME, undef) for a named sub,
# (undef, BLOCK) for an anonymous one, () when it is in no sub at all.
sub _current_sub_owner {
  my ($word) = @_;
  for (my $el = $word->parent; $el; $el = $el->parent) {
    # A signature/list directly under a sub statement, or the sub's block:
    # both mean "lexically inside that sub".
    my $par = $el->parent or last;
    if ($el->isa('PPI::Structure::Block')) {
      return ($par->name, undef)
        if $par->isa('PPI::Statement::Sub') && defined $par->name;
      return (undef, $el) if _anon_sub_word($el);
    }
    elsif (($el->isa('PPI::Structure::Signature')
            || $el->isa('PPI::Structure::List'))
           && $par->isa('PPI::Statement::Sub') && defined $par->name) {
      return ($par->name, undef);
    }
  }
  return ();
}

# The `sub` keyword heading an ANONYMOUS sub whose body is $block, or undef.
# Walks back over the signature/prototype/attribute tokens that may sit
# between the keyword and the `{`.
sub _anon_sub_word {
  my ($block) = @_;
  my $p = $block->sprevious_sibling;
  while ($p && ($p->isa('PPI::Structure::List')
             || $p->isa('PPI::Structure::Signature')
             || $p->isa('PPI::Token::Prototype')
             || $p->isa('PPI::Token::Attribute')
             || ($p->isa('PPI::Token::Operator') && $p->content eq ':'))) {
    $p = $p->sprevious_sibling;
  }
  return $p if $p && $p->isa('PPI::Token::Word') && $p->content eq 'sub';
  return undef;
}

# `sub SIG { … __SUB__ … }` → `do { my $__SUB__N; $__SUB__N = sub SIG { …
# $__SUB__N … }; $__SUB__N }`.  No parentheses around the `do`: `print sub
# {…}->()` would become `print (…)->()`, which perl reads as a call.
sub _wrap_anon_self_ref {
  my ($block, $words, $n) = @_;
  my $head = _anon_sub_word($block) or return 0;
  my $var  = "\$__SUB__$n";

  _replace_element($_, $var) for @$words;

  my @run;
  for (my $el = $head; $el; $el = $el->next_sibling) {
    push @run, $el;
    last if $el == $block;
  }
  return 0 unless @run && $run[-1] == $block;

  my $text = join '', map { $_->content } @run;
  return 0 unless _replace_element($run[0],
                                   "do { my $var; $var = $text; $var }");
  $_->delete for @run[1 .. $#run];
  return 1;
}

# The `:prototype(...)` attribute (perl 5.20+) declares a sub's prototype
# while the parenthesised list stays a signature.  PCL desugars it at the
# shared PPI entry into plain Perl that registers the prototype at runtime
# (p-__pcl_set_prototype, the registry p-prototype reads):
#
#   sub f :prototype($) ($a) { … }   →  sub f ($a) { … } __pcl_set_prototype(\&f, '$');
#   sub :prototype($) ($a) { … }     →  CORE::__pcl_set_prototype(sub ($a) { … }, '$')
#
# (`CORE::` names the runtime's operator; a plain non-keyword spelling is a
# SUB call, ir-spec §10-name / #1611.)
#
# The attribute tokens are stripped either way — an attribute between `sub`
# and the signature otherwise derails the anon-sub signature desugar (the
# sig is no longer `sub`'s snext_sibling), which broke `my $c = sub
# :prototype($) ($a) {…}` wholesale (op/signatures.t t118).  Everything is
# spliced as tokens on the SAME line, so line numbers are preserved; the
# serialize+reparse in _ppi_parse rebuilds proper statement structure.
# Other attributes (:method, :lvalue, …) are left untouched.
sub _extract_prototype_attributes {
  my ($self, $doc) = @_;
  my $changed = 0;

  for my $attr (@{ $doc->find('PPI::Token::Attribute') || [] }) {
    next unless $attr->parent;                       # already spliced out
    my $c = $attr->content;
    next unless $c =~ /^prototype\((.*)\)$/s;
    my $proto = $1;
    (my $quoted = $proto) =~ s/([\\'])/\\$1/g;       # single-quote escape

    my $stmt = $attr->statement or next;
    if ($stmt->isa('PPI::Statement::Sub') && defined $stmt->name) {
      # Named sub: needs a body (forward decls keep their attribute).
      next unless grep { $_->isa('PPI::Structure::Block') } $stmt->schildren;
      my $name = $stmt->name;
      # Register at PARSE time too: perl applies :prototype at compile
      # time, so call-site parsing (unary vs list-op, signature-default
      # swallowing) must see it — the runtime registry alone is invisible
      # to the parser.  Marked from_attr so the definition's later default
      # registration knows not to clobber it (both pipelines).
      # The RUN-TIME half travels on the same record: `attr_text` is what
      # sub_proto_text hands both p-sub printers for the `:prototype` fact,
      # which the p-sub macro registers AT DEFINITION (perl applies the
      # attribute at compile time, so a BEGIN or an earlier statement sees
      # it) — task #2533.  Until s500a this spliced a
      # `__pcl_set_prototype(\&f, '…')` STATEMENT after the sub, a second
      # path that ran only when control reached it.
      my $si = $self->parse_prototype_or_signature($proto, $stmt);
      $si->{from_attr} = 1;
      $si->{attr_text} = $proto;          # raw: perl keeps the whitespace
      $self->environment->add_prototype($name, $si, package_of_element($stmt, $self->eval_pkg),
                                        Pl::PExpr::TokenUtils::decl_site($stmt));
      _delete_attribute_and_colon($attr);
      $changed = 1;
    }
    else {
      # Anonymous sub: walk back to the `sub` word, forward to its block.
      my $sub;
      for (my $p = $attr->sprevious_sibling; $p; $p = $p->sprevious_sibling) {
        if ($p->isa('PPI::Token::Word') && $p->content eq 'sub') { $sub = $p; last }
        last unless $p->isa('PPI::Token::Attribute')
                 || ($p->isa('PPI::Token::Operator') && $p->content eq ':');
      }
      next unless $sub;
      my ($block, $ok) = (undef, 1);
      for (my $p = $sub->snext_sibling; $p; $p = $p->snext_sibling) {
        if ($p->isa('PPI::Structure::Block')) { $block = $p; last }
        next if $p->isa('PPI::Token::Attribute')
             || ($p->isa('PPI::Token::Operator') && $p->content eq ':')
             || $p->isa('PPI::Structure::List')
             || $p->isa('PPI::Structure::Signature')
             || $p->isa('PPI::Token::Prototype');
        $ok = 0; last;
      }
      next unless $ok && $block;
      _delete_attribute_and_colon($attr);
      my @span;
      for (my $p = $sub; $p; $p = $p->next_sibling) {
        push @span, $p;
        last if $p == $block;
      }
      my $text = "CORE::__pcl_set_prototype("
               . join('', map { $_->content } @span) . ", '$quoted')";
      my $ndoc = fragment_doc($text) or next;
      my @el = map { $_->isa('PPI::Statement') ? $_->children : $_ }
               $ndoc->children;
      $_->remove for @el;
      $span[0]->insert_before($_) for @el;
      $_->delete for @span;
      $changed = 1;
    }
  }

  return $changed;
}

# Remove one attribute token; its introducing `:` operator goes too unless
# another attribute still follows it (`: prototype($) method` keeps the `:`).
sub _delete_attribute_and_colon {
  my ($attr) = @_;
  my $prev = $attr->sprevious_sibling;
  $attr->delete;
  if ($prev && $prev->isa('PPI::Token::Operator') && $prev->content eq ':') {
    my $after = $prev->snext_sibling;
    $prev->delete unless $after && $after->isa('PPI::Token::Attribute');
  }
  return;
}

# An ANONYMOUS sub's signature — `sub ($x, $y = 3, @rest) { BODY }` — is
# desugared here, at the shared document entry, into the plain-Perl code that
# binds it:
#
#   sub { die "Too few arguments…" if @_ < 1; my ($x,$y,@rest) = @_;
#         $y = (3) if @_ <= 1; BODY }
#
# WHY HERE, and why source-level.  A named sub's signature is lowered by
# _process_sub_statement (p-check-arity + a let* of p-copy-scalar-arg), but an
# anonymous sub in expression position reaches PExpr's handle_subcalls, which
# had no case for it at all: with `use feature "signatures"` in scope PPI hands
# the `($x)` back as a Structure::List, so `sub` looked like a CALL and the
# whole enclosing statement died "Fell through. Missing case" (op/signatures.t);
# without the pragma PPI hands back a Token::Prototype, which handle_subcalls
# silently DROPPED — the params never bound, which is worse than a parse error.
# Both parse routes converge on the PPI tree, so the desugar sits before either
# ever runs, and the resulting body binds its params through the ordinary
# `my (...) = @_` machinery instead of a second signature lowering.
#
# The prologue is emitted on ONE line, so it occupies the line the signature
# already occupied and every line of the body keeps its original number (die
# and warn report source lines).  A `#` anywhere in the generated text — only
# possible from inside a default expression — forces newline separation
# instead, since a comment would otherwise swallow the rest of the line.
sub _desugar_anon_signatures {
  my ($self, $doc) = @_;
  my $changed = 0;

  # Fixpoint: a desugared signature's DEFAULT EXPRESSION can itself contain a
  # signatured anon sub (`sub ($a, $t = sub ($p) {…}) {…}`, op/signatures.t
  # t132/t135).  The inner sub is spliced into the tree as new tokens AFTER
  # find() snapshotted the word list, so one pass never sees it — its
  # signature was silently dropped.  Re-scan until nothing changes; each round
  # consumes at least one signature, so this terminates.
  my $round_changed = 1;
  while ($round_changed) {
    $round_changed = $self->_desugar_anon_signatures_once($doc);
    $changed ||= $round_changed;
  }

  return $changed;
}

sub _desugar_anon_signatures_once {
  my ($self, $doc) = @_;
  my $changed = 0;

  for my $word (@{ $doc->find('PPI::Token::Word') || [] }) {
    # An earlier iteration's $sig->delete destroys the signature's children —
    # including a NESTED `sub` word from a default expression (its rewritten
    # copy was spliced in as new tokens) — so a stale find-list entry can be a
    # destroyed token: no parent, undef content.
    next unless $word->parent && ($word->content // '') eq 'sub';
    my $sig = $word->snext_sibling or next;
    # A NAMED sub has its name here instead, and keeps the named-sub path.
    # PPI hands the parameter list back as a Structure when it saw the
    # signatures feature enabled (`use feature "signatures"`, `use v5.36`,
    # `use experimental "signatures"`) and as a Token::Prototype when it did
    # not.  Both shapes arrive here because PPI's view is not the whole story:
    # its pragma tracking only takes effect on the NEXT LINE (a one-liner
    # `use feature "signatures"; my $c = sub ($x) {…}` yields a Prototype),
    # and a string eval inherits the feature from a scope PPI never sees.
    my $is_struct = $sig->isa('PPI::Structure::List')
                 || $sig->isa('PPI::Structure::Signature');
    next unless $is_struct || $sig->isa('PPI::Token::Prototype');
    my $block = $sig->snext_sibling or next;
    next unless $block->isa('PPI::Structure::Block');

    # So the Structure shape is taken as authoritative — it IS a signature,
    # including `()` (arity 0) and `($, $)` (anonymous mandatory slots) — and a
    # Prototype is read with the SAME textual discriminator the named-sub path
    # uses (parse_prototype_or_signature): a NAMED parameter means signature,
    # anything else is a real prototype ((&@), ($$), ()) which binds nothing and
    # is dropped downstream.  Consequence, shared with named subs: signature
    # syntax with the feature genuinely off is read as a signature, where perl
    # reads a prototype — see docs/not-supported.md §Signature syntax.
    my $text = $sig->content;
    # A position where a pragma PPI cannot see turns the feature on (the
    # pragma's own line, a module import -- #2872) makes ANY shape a signature.
    next if !$is_struct && $text !~ /[\$\@\%]\w/
      && !$self->_signatures_unseen_at($sig);

    my $prologue = $self->_anon_signature_prologue($text);
    next unless defined $prologue;
    # The prologue BINDS; it is not the body's value.  An empty body
    # (`sub ($x) { }`) returns the empty list, so it gets the explicit `()`
    # tail the lowering turns into that value (#752 / #2680) — without it the
    # synthesized `my (…) = @_` was the tail and its value was returned.
    $prologue .= ' ();'
      if !grep { $_->significant && !$_->isa('PPI::Statement::Null') }
                $block->schildren;

    my $pdoc = fragment_doc($prologue) or next;
    my @pel  = $pdoc->children;
    next unless @pel;
    $_->remove for @pel;

    # Prepend: detach the body, add the prologue, re-add the body.  add_element
    # only accepts parentless elements, so the detach has to come first.
    my @body = $block->children;
    $_->remove for @body;
    $block->add_element($_) for @pel, @body;
    $sig->delete;
    $changed = 1;
  }

  return $changed;
}


# The Perl source that binds one anonymous sub's signature, or undef if the
# signature declares nothing at all.  Shares _signature_param_specs with the
# named-sub lowering, so placeholder naming and default-operator handling
# cannot drift between the two.
sub _anon_signature_prologue {
  my ($self, $sig_text) = @_;

  my $inner = $sig_text;
  $inner =~ s/^\s*\(\s*//;
  $inner =~ s/\s*\)\s*$//;

  my $specs = $self->_signature_param_specs($inner);
  # Text that declares nothing recognisable is not a signature we can bind —
  # e.g. `($$)`, which is a syntax error under the feature and an ordinary
  # prototype without it.  Leave it to the prototype drop rather than emit an
  # arity-0 check that would reject every call.
  return undef if !@$specs && $inner ne '';
  my @names = map { $_->{name} } @$specs;

  # Arity bounds, mirroring p-check-arity: min counts the leading mandatory
  # scalars, max is unbounded once a slurpy @/% param appears.
  my $min = 0;
  my $seen_optional = 0;
  for my $spec (@$specs) {
    $seen_optional = 1 if defined $spec->{default_expr};
    $min++ if !$seen_optional && $spec->{name} !~ /^[\@\%]/;
  }
  my $slurpy = (@names && $names[-1] =~ /^[\@\%]/) ? 1 : 0;
  my $max    = $slurpy ? undef : scalar(@names);
  # Perl words a sub that can take a range of counts as "at least"/"at most".
  my $flex   = ($slurpy || $seen_optional) ? 1 : 0;

  my @stmts;
  my $got = q{scalar(@_)};
  my $who = q{"'" . __PACKAGE__ . "::__ANON__'"};
  if ($min > 0) {
    my $want = ($flex ? 'at least ' : '') . $min;
    push @stmts, qq{die "Too few arguments for subroutine " . $who .}
               . qq{ " (got " . $got . "; expected $want)" if \@_ < $min;};
  }
  if (defined $max) {
    my $want = ($flex ? 'at most ' : '') . $max;
    push @stmts, qq{die "Too many arguments for subroutine " . $who .}
               . qq{ " (got " . $got . "; expected $want)" if \@_ > $max;};
  }

  # A slurpy %hash must receive an EVEN number of leftover args (perl dies
  # "Odd name/value argument ..."), mirroring p-check-arity's hash-start.
  if ($slurpy && $names[-1] =~ /^\%/) {
    my $hash_start = scalar(@names) - 1;
    push @stmts, qq{die "Odd name/value argument for subroutine " . $who}
               . qq{ if \@_ > $hash_start && (\@_ - $hash_start) % 2;};
  }

  push @stmts, _signature_binding_stmts($specs);

  return undef if !@stmts;
  my $sep = (grep { /#/ } @stmts) ? "\n" : ' ';
  return join($sep, @stmts) . $sep;
}

# The Perl statements that BIND a signature's parameters (the specs of
# _signature_param_specs): the copy of @_, then the defaults in order.  The one
# copy of that spelling: the anonymous sub's prologue above and the named sub
# whose parameters a nested named sub captures (Parser2::_signature_capture_plan).
sub _signature_binding_stmts {
  my ($specs) = @_;
  my @names = map { $_->{name} } @$specs;
  my @stmts;
  # perl binds in order, so a slurpy parameter is assigned AFTER the defaults
  # ran: what a default did to it is gone (op/signatures.t t152).
  my $slurpy = @names > 1 && $names[-1] =~ /^[\@\%]/ && (grep { defined $_->{default_expr} } @$specs)
    ? pop @names : undef;
  push @stmts, 'my (' . join(', ', @names) . ') = @_;' if @names;

  # Defaults.  `=` applies only when the argument is ABSENT (index test);
  # `//=` and `||=` (perl 5.38+) additionally apply to an undef/false argument,
  # which is exactly what the plain Perl operators already mean.
  my $idx = 0;
  for my $spec (@$specs) {
    my $expr = $spec->{default_expr};
    $idx++, next if !defined $expr;
    my $name = $spec->{name};
    if ($spec->{default_op} eq '=') {
      push @stmts, "$name = ($expr) if \@_ <= $idx;";
    } else {
      push @stmts, "$name $spec->{default_op} ($expr);";
    }
    $idx++;
  }
  push @stmts, "my $slurpy = \@_[" . scalar(@names) . ' .. $#_];' if defined $slurpy;
  return @stmts;
}

sub _build_ppi_doc {
  my $self = shift;

  if ($self->has_filename) {
    open(my $fh, '<', $self->filename)
      or die "Failed to open file: " . $self->filename;
    my $src = _preprocess_source(_file_line_endings(_maybe_decode_utf8(do { local $/; <$fh> })));
    close $fh;
    my $doc = $self->_ppi_parse($src);
    return $doc if $doc;
    die "Failed to parse file: " . $self->filename;
  }
  elsif ($self->has_code) {
    my $code = _preprocess_source(_file_line_endings(_maybe_decode_utf8($self->code)));
    my $doc = $self->_ppi_parse($code);
    return $doc if $doc;
    die "Failed to parse code";
  }
  else {
    die "Must provide either 'filename' or 'code'";
  }
}



# (v1's file-level `parse()` — the whole-file transpile entry until E4.1
# step 3, then the prototype-collection walker only — is DELETED at s412,
# task #391: its last callers, the two prototype extractors below, walk the
# document for FACTS instead.  Nothing constructs a whole-file v1 emission
# any more; the per-statement/expression code stays reachable through
# Parser2's seam only.)

# PROTOTYPE COLLECTION as a FACTS WALK (task #391, s412).  What a use'd
# module contributes to its user is exactly two things — the prototype
# records of the subs it declares (`sub NAME (PROTO)`, signatures, `use
# constant` zero-arg terms, the `:prototype` attribute — and, transitively,
# what ITS use'd modules contribute) and its @EXPORT names — and until s412
# they were gathered by running v1's ENTIRE statement pipeline over the
# module with emission suppressed (`parse()` in collect_prototypes_only
# mode): every statement processed, every expression parsed and generated,
# every block compiled, for a walk whose consumers read `prototypes` and
# `export_names` and nothing else.  Measured s412: 26 % of whole-corpus
# compile time (13.1 s of a 50 s sample; perl-tests' 3 000-line test.pl was
# fully compiled on every transpile).
#
# This walk visits the document in ORDER (the same depth-first source order
# v1's walk registered things in — a nested named sub or a `use` inside a
# body is reached when its enclosing statement is) and reads only the facts:
#   PPI::Statement::Sub      → the head (_sub_head / _sub_sig_info /
#                              _register_sub_prototype — the SAME helpers the
#                              definition uses, one copy), then its body for
#                              nested declarations;
#   PPI::Statement::Include  → v1's own include handler, which is where `use
#                              constant`, `use lib` (the shared @INC list),
#                              `use Module LIST` (extract + merge, recursing
#                              into that module) and `require "file"` live —
#                              its emission is a no-op here;
#   any other node           → recurse (BEGIN blocks, compounds, expression
#                              statements whose anon-sub bodies declare
#                              named subs).
# Nothing else in a module can add a prototype: the four add_prototype sites
# are the sub definition, the :prototype attribute pre-pass (run by _ppi_parse
# when the document is built), `use constant`, and the module merge.
sub collect_prototypes {
  my ($self, $doc) = @_;
  # v1's walk reset these for its own emission; here nothing is emitted, but
  # `use base`/overload/lib handlers still read the package stack.
  $self->environment->package_stack([$self->eval_pkg // 'main']);
  $self->_sections([]);
  $self->_cur_bucket('runtime');
  $self->_open_section('pcl');
  $self->_walk_prototype_facts($doc);
  # Code assigned to a typeglob at LOAD time declares the glob's name with
  # the assigned code's prototype (`BEGIN { *try = \&_manual_try; }` —
  # see glob_sub_alias_fact above).  Resolved AFTER the walk so a target
  # declared below its alias still answers.
  for my $fact (glob_sub_alias_stmts($doc)) {
    # ... in the package the statement compiles in: the target is named from
    # there and the alias is that package's.
    local $self->environment->package_stack->[-1]
      = package_of_element($fact->{stmt}, $self->eval_pkg);
    my $info = $self->_glob_alias_sig_info($fact) or next;
    $self->_register_sub_prototype($fact->{stmt}, $fact->{name}, $info,
                                   'glob-alias', 0, $fact->{site_flags});
  }
  return 1;
}

# THE IMPORT-DIRECTIVE FACT (task #4881, ruled s541; docs/shipped-modules.md
# "The import-directive fact"): a sub DECLARED in a shim or a facts overlay with
# the attribute `:pcl_import_directive` --
#     sub use_ok ($;@) :pcl_import_directive;
# -- is one whose CALL imports from the module its first argument names, the
# remaining arguments being the import list (Test::More's `use_ok`).  The walk
# puts the fact on the sub's prototype record, which travels with the record
# through every merge; Parser2::_import_directive_uses is its one consumer.
# A module PERL loads cannot carry an unknown attribute ("Invalid CODE
# attribute"), so the declaration lives where only PCL reads it.
our $IMPORT_DIRECTIVE_ATTR = 'pcl_import_directive';

sub _with_import_directive {
  my ($self, $stmt, $sig_info) = @_;
  return $sig_info if ref($sig_info) ne 'HASH'
    || !grep { $_ eq $IMPORT_DIRECTIVE_ATTR } $self->sub_attr_names($stmt);
  return { %$sig_info, import_directive => 1 };
}

sub _walk_prototype_facts {
  my ($self, $node) = @_;
  # A `package NAME;` lasts to the end of the enclosing block, so the
  # package that declares a sub is tracked here and restored on the way out:
  # the prototype record is keyed by its DECLARING package (task #3143) --
  # `sub decode($$;$)` in Encode and a prototype-less `sub decode` in
  # Encode::XS are two subs, and the second must not shadow the first.
  # The stack is asked for at every use: an `=> sub {...}` in a `use` line is
  # lowered on the way, and that puts a COPY of the array back, so a reference
  # held here would be to an array nobody reads (`use overload ...;` between
  # two packages: every sub below was recorded under the first one).
  my $env   = $self->environment;
  my $saved = $env->package_stack->[-1];
  for my $child ($node->schildren) {
    if ($child->isa('PPI::Statement::Package')) {
      my $ns = $child->namespace;
      my ($blk) = grep { $_->isa('PPI::Structure::Block') } $child->schildren;
      $env->package_stack->[-1] = $ns if defined $ns;
      $self->_walk_prototype_facts($blk) if $blk;
      $env->package_stack->[-1] = $saved if $blk;
      next;
    }
    # (PPI::Statement::Scheduled — BEGIN/END/… — ISA Statement::Sub; it is a
    # block, not a declaration: recurse only.)
    if ($child->isa('PPI::Statement::Sub') && !$child->isa('PPI::Statement::Scheduled')) {
      my ($name, $prototype, $is_sig_syntax, $block) = $self->_sub_head($child);
      my $sig_info = $self->_sub_sig_info($child, $prototype, $is_sig_syntax);
      $sig_info = $self->_with_import_directive($child, $sig_info);
      $self->_register_sub_prototype($child, $name, $sig_info, $prototype, $is_sig_syntax);
      $self->_walk_prototype_facts($block) if $block;
    }
    elsif ($child->isa('PPI::Statement::Include')) {
      $self->_process_include_statement($child);
    }
    elsif ($child->isa('PPI::Node')) {
      $self->_walk_prototype_facts($child);
    }
  }
  $env->package_stack->[-1] = $saved;
}

# --------------------------------------------------------------------------
# CODE ASSIGNED TO A TYPEGLOB IS A SUB DECLARATION, prototype included — from
# the moment the assignment RUNS.  Test2::Util is the living example of both
# spellings:
#
#     sub _manual_try(&;@) { … }
#     BEGIN { *try = \&_manual_try; }                 # try is (&;@) from here
#     BEGIN { *HAVE_PERLIO = eval {…} ? sub() { 1 } : sub() { 0 }; }
#
# perl's compiler sees `try` with a `(&;@)` prototype for every LATER
# statement — which is exactly what makes `my ($ok, $err) = try { … };`
# a block-form call.  PCL's prototype facts came only from `sub NAME (P)`
# heads, so the whole family was invisible: six census drops in the Test2
# stack (`try { … }` fell through the term grammar) and one more behind
# `HAVE_PERLIO ? … : …` (the zero-arg term was read as a list operator that
# swallowed the `?`).
#
# WHEN an assignment counts is the load-model question:
#   * within the SAME file, only a BEGIN-time assignment affects later
#     compilation (a plain file-scope one runs after the whole file is
#     compiled) — Parser2's pre-scan therefore collects from BEGIN blocks
#     only;
#   * a use'd MODULE has run its whole body by the time the `use` returns,
#     so the module facts walk (collect_prototypes) takes every assignment
#     that runs at load: file scope, compounds, BEGIN — but never the body
#     of a named or anonymous sub (those run at call time, maybe never:
#     Test2::Util's own CAN_REALLY_FORK memoizes by re-assigning ITSELF
#     from inside its body, and that one must NOT override).
#
# glob_sub_alias_fact recognizes one statement (eval_text_sub_facts the
# other spelling of the same fact, a literal eval text's `sub NAME (PROTO)
# {...}`, #6503); glob_sub_alias_stmts collects the ones that run at load
# under a node; _glob_alias_sig_info resolves a fact to the prototype record
# to register (undef = no fact: an unresolvable target, or candidates that
# disagree).

# One statement: `*NAME = RHS ;` where RHS carries code — `\&TARGET`, an
# anon `sub (PROTO) {…}` (any mix, e.g. across a ternary), or a bare anon
# `sub {…}` (existence only, no prototype), or a whole glob `*TARGET` (its
# CODE slot is aliased too, #3851).  The glob may also be spelled with a
# LITERAL name in braces, `*{"PKG::NAME"}` / `*{'NAME'}` (s551a, #4793: the
# same glob, so the same fact; see glob_literal_name).  Returns undef when the
# statement is not this shape or carries no code candidate (`*G = \$x`,
# `local *G = …`, `*$name = …`, `*{"main::$n"} = …` all decline; a `*TARGET`
# with no known sub resolves nothing).
sub glob_sub_alias_fact {
  my ($stmt) = @_;
  my @k = grep { $_->significant } $stmt->children;
  my ($name, $eqi) = glob_assign_target(\@k);
  return undef if !defined $name;
  my @cands;
  # A WHOLE-GLOB alias `*NAME = *TARGET;` (or `*TARGET{CODE}`) aliases the
  # CODE slot too, prototype included -- Test::Warn's `*warning_like =
  # *warnings_like;` (#3851) -- so it is TARGET's sub exactly as `\&TARGET`
  # is.  Only the bare spelling: the RHS is the one glob and nothing else.
  my @rhs = grep { !($_->isa('PPI::Token::Structure') && $_->content eq ';') }
            @k[$eqi + 1 .. $#k];
  return undef if !@rhs;
  my $glob;
  $glob = $1 if $rhs[0]->isa('PPI::Token::Symbol')
    && $rhs[0]->content =~ /\A\*([A-Za-z_'][\w']*(?:::[\w']+)*)\z/;
  if (defined $glob
      && (@rhs == 1
          || (@rhs == 2 && $rhs[1]->isa('PPI::Structure::Subscript')
              && $rhs[1]->content =~ /\A\{\s*CODE\s*\}\z/))) {
    return { name => $name, candidates => [ { target => $glob } ], stmt => $stmt };
  }
  for my $i ($eqi + 1 .. $#k) {
    my $t = $k[$i];
    if ($t->isa('PPI::Token::Cast') && $t->content eq "\\"
        && $i < $#k
        && $k[$i + 1]->isa('PPI::Token::Symbol')
        && $k[$i + 1]->content =~ /\A&([A-Za-z_'][\w']*(?:::[\w']+)*)\z/) {
      push @cands, { target => $1 };
    }
    elsif ($t->isa('PPI::Token::Word') && $t->content eq 'sub' && $i < $#k) {
      if ($k[$i + 1]->isa('PPI::Token::Prototype')) {
        push @cands, { proto => $k[$i + 1]->content };
      }
      elsif ($k[$i + 1]->isa('PPI::Structure::Block')) {
        push @cands, { bare => 1 };
      }
    }
  }
  return undef unless @cands;
  return { name => $name, candidates => \@cands, stmt => $stmt };
}

# The glob a statement's significant tokens K ASSIGN to, as (NAME, index of
# the `=`), or the empty list: `*NAME =` / `*PKG::NAME =`, or the braced
# literal `*{"PKG::NAME"} =` / `*{'NAME'} =` (glob_literal_name).
sub glob_assign_target {
  my ($k) = @_;
  my ($name, $eqi);
  if (@$k >= 3 && $k->[0]->isa('PPI::Token::Symbol')
      && $k->[0]->content =~ /\A\*([A-Za-z_'][\w']*(?:::[\w']+)*)\z/) {
    ($name, $eqi) = ($1, 1);
  }
  elsif (@$k >= 4 && $k->[0]->isa('PPI::Token::Cast') && $k->[0]->content eq '*') {
    ($name, $eqi) = (glob_literal_name($k->[1]), 2);
  }
  return if !defined $name;
  return if !$k->[$eqi]->isa('PPI::Token::Operator') || $k->[$eqi]->content ne '=';
  return ($name, $eqi);
}

# The NAME of a braced glob block `{"PKG::NAME"}` / `{'NAME'}` / `{q{NAME}}`
# when its one statement is one string literal that does not interpolate and
# spells a sub name; undef otherwise (`{"main::$n"}`, `{$ref}`, `{EXPR}`).
# An unqualified name is the current package's, as `*NAME` is.
sub glob_literal_name {
  my ($blk) = @_;
  return undef if !$blk || !$blk->isa('PPI::Structure::Block');
  my @st = $blk->schildren;
  return undef if @st != 1 || !$st[0]->isa('PPI::Statement');
  my @t = $st[0]->schildren;
  return undef if @t != 1 || !$t[0]->isa('PPI::Token::Quote');
  my ($s) = Pl::PExpr::TokenUtils::literal_value($t[0]);
  return defined $s && $s =~ /\A[A-Za-z_][\w]*(?:::\w+)*\z/ ? $s : undef;
}

# Every glob-alias statement under $node that RUNS WHEN $NODE'S CODE RUNS:
# skips named-sub and anon-sub bodies (call time), descends into everything
# else, and of the scheduled blocks descends into BEGIN only (END runs at
# exit, CHECK/INIT after the user's own compilation — neither contributes a
# compile-time fact to anyone).  A BEGIN nested inside a named sub still
# counts: perl runs it when the sub is COMPILED.
sub glob_sub_alias_stmts {
  my ($node) = @_;
  my @out;
  for my $child ($node->schildren) {
    if ($child->isa('PPI::Statement::Scheduled')) {
      next unless ($child->type // '') eq 'BEGIN' && $child->block;
      push @out, glob_sub_alias_stmts($child->block);
      next;
    }
    if ($child->isa('PPI::Statement::Sub')) {
      for my $s (@{ $child->find('PPI::Statement::Scheduled') || [] }) {
        next unless ($s->type // '') eq 'BEGIN' && $s->block;
        push @out, glob_sub_alias_stmts($s->block);
      }
      next;
    }
    if ($child->isa('PPI::Statement')) {
      if (my $fact = glob_sub_alias_fact($child)) { push @out, $fact; }
      # a literal eval text's sub definitions: the same facts (#6503)
      push @out, eval_text_sub_facts($child);
    }
    if ($child->isa('PPI::Node')) {
      next if $child->isa('PPI::Structure::Block') && _block_is_anon_sub_body($child);
      push @out, glob_sub_alias_stmts($child);
    }
  }
  return @out;
}

# The other half of that walk (s552c, #6695): the bare names whose glob a
# statement under $node assigns -- `*NAME = …` / `*{"PKG::NAME"} = …`, any
# right-hand side (glob_assign_target), or a computed package ending in a
# literal `::NAME` (_glob_block_tail_name) -- when that statement provably runs
# at RUN time, after the unit is compiled: outside every BEGIN block (an END /
# INIT / CHECK block runs after the unit's compilation too) and outside every
# named or anonymous sub body (a body may be called at BEGIN time, so it
# proves nothing).  POSITIVE knowledge, like `not-yet`: a word under no strict
# subs that names one of these is perl's STRING even though the image will
# hold a sub of that name by the time the word runs (Pl::Bareword's
# fact `run_glob').  Returns a hash ref NAME => 1.
sub run_time_glob_names {
  my ($node, $out) = @_;
  $out //= {};
  for my $child ($node->schildren) {
    next if $child->isa('PPI::Statement::Scheduled') && ($child->type // '') eq 'BEGIN';
    next if $child->isa('PPI::Statement::Sub');
    if ($child->isa('PPI::Statement')) {
      my @k = grep { $_->significant } $child->children;
      my ($name) = glob_assign_target(\@k);
      # A computed PACKAGE with a literal last component names the same bare
      # word: `*{"${pkg}::rt"} = …`, `*{$pkg . "::rt"} = …`.
      $name = _glob_block_tail_name($k[1])
        if !defined $name && @k >= 4 && $k[0]->isa('PPI::Token::Cast')
           && $k[0]->content eq '*' && $k[2]->isa('PPI::Token::Operator')
           && $k[2]->content eq '=';
      if (defined $name) {
        (my $bare = $name) =~ s/\A.*(?:::|')//;
        $out->{$bare} = 1;
      }
    }
    if ($child->isa('PPI::Node')) {
      next if $child->isa('PPI::Structure::Block') && _block_is_anon_sub_body($child);
      run_time_glob_names($child, $out);
    }
  }
  return $out;
}

# The bare NAME a braced glob block ends in when its one statement's LAST
# token is a string literal whose text ends in `::NAME` with NAME literal --
# `{"${pkg}::rt"}`, `{$pkg . '::rt'}` -- or a BAREWORD joined on by `.`, which
# is its own text there (`{$M.import}`, Mo::Inline's line in YAML::Mo, s553e)
# -- else undef (`{"main::$n"}`, `{$ref}`).
sub _glob_block_tail_name {
  my ($blk) = @_;
  return undef if !$blk || !$blk->isa('PPI::Structure::Block');
  my @st = $blk->schildren;
  return undef if @st != 1 || !$st[0]->isa('PPI::Statement');
  my @t = $st[0]->schildren;
  my $q = $t[-1];
  return $1 if $q && $q->isa('PPI::Token::Word') && @t >= 3
            && $t[-2]->isa('PPI::Token::Operator') && $t[-2]->content eq '.'
            && $q->content =~ /\A(?:\w+::)*([A-Za-z_]\w*)\z/;
  return undef if !$q || !$q->isa('PPI::Token::Quote');
  return $q->string =~ /::([A-Za-z_]\w*)\z/ ? $1 : undef;
}

# THE one answer to "is this Structure::Block an ANONYMOUS sub's body?" (#6000):
# the block's earlier siblings, past the head's optional parts -- a prototype
# (`sub ($;@) {`), a signature or a `()` list (`sub ($x) {`, `sub () {`), and
# attributes (`sub :lvalue {`, `sub :prototype($) {`) -- reach the word `sub`.
# Every scope walk that must not descend into a nested sub asks here; a walk
# that tested only "the previous sibling is `sub`" descended into a
# PROTOTYPED anon sub's body and hoisted its `my` into the enclosing loop's
# `let` (the body declared `$ctx`, its reads were renamed `$ctx__lex__1`).
# Callers ask about blocks OUTSIDE a Statement::Sub (a named sub's block is
# handled as the statement's).
sub _block_is_anon_sub_body {
  my ($blk) = @_;
  my $s = $blk->sprevious_sibling;
  while ($s && ($s->isa('PPI::Token::Prototype')
             || $s->isa('PPI::Structure::Signature')
             || ($s->isa('PPI::Structure') && ($s->braces // '') eq '()')
             || $s->isa('PPI::Token::Attribute')
             || ($s->isa('PPI::Token::Operator') && $s->content eq ':'))) {
    $s = $s->sprevious_sibling;
  }
  return $s && $s->isa('PPI::Token::Word') && $s->content eq 'sub' ? 1 : 0;
}

# The prototype record a glob-alias fact contributes, or undef for none.
# `\&TARGET` reads TARGET's registered record (an unknown target resolves
# nothing — we cannot invent facts perl would have had at run time); a
# literal prototype parses through the SAME helper a sub head uses, with the
# same signature-vs-prototype boundary (#455: a signature sets no prototype
# in perl, so it contributes existence only).  When a statement offers more
# than one candidate (`COND ? sub(){1} : sub(){0}`), they must agree on the
# call-site-parse-relevant shape, or the fact is dropped — perl's answer
# would depend on which branch ran, and guessing is how silent-wrongs start.
sub _glob_alias_sig_info {
  my ($self, $fact) = @_;
  my @infos;
  for my $c (@{ $fact->{candidates} }) {
    if (defined $c->{target}) {
      my $p = $self->environment->raw_prototype($c->{target});
      return undef unless $p;
      push @infos, $p;
    }
    elsif (defined $c->{proto}) {
      if ($self->head_is_signature($c->{proto}, $fact->{stmt})) {
        push @infos, { params => [], min_params => -1, is_proto => 0 };
      }
      else {
        push @infos, $self->parse_prototype_or_signature($c->{proto}, $fact->{stmt});
      }
    }
    else {
      push @infos, { params => [], min_params => -1, is_proto => 0 };
    }
  }
  my $shape = sub {
    my ($p) = @_;
    join '|', ($p->{min_params} // -1), scalar @{ $p->{params} || [] },
              ($p->{has_block_arg} ? 1 : 0), ($p->{is_proto} ? 1 : 0);
  };
  my $first = shift @infos;
  my $k0 = $shape->($first);
  for my $p (@infos) { return undef if $shape->($p) ne $k0; }
  return $first;
}

# The name a sub DEFINED here is emitted under.  Inside a block (block_depth
# > 0) a simple `package Foo;` changes the environment's package stack but
# NOT the CL section: the emitted text is READ in the section's package, so
# the sub must carry a fully-qualified name to be interned in Foo regardless
# of *package*.  ONE rule for every definition that makes a named sub -- a
# `sub NAME {...}` and a `use constant NAME => ...` (#4562: the constant
# took the bare name, so `BEGIN { package R; use constant X => 2 }` defined
# main::X and R::X was undefined).
sub _in_block_sub_name {
  my ($self, $name) = @_;
  return $name if !$name || $name =~ /::/ || $self->_block_depth <= 0;
  my $pkg = $self->environment->current_package();
  return $self->environment->must_spell_package($pkg) ? "$pkg\::$name" : $name;
}

# Transform Perl qualified sub name to CL format
# Perl: A::DESTROY -> CL: A::pl-DESTROY
# Perl: Hash::Util::func -> CL: |Hash::Util|::pl-func
# Perl: Class::DESTROY -> CL: |Class|::pl-DESTROY (avoid CL conflict)
# Perl: simple_sub -> CL: pl-simple_sub
sub _qualified_sub_to_cl {
  my ($self, $name) = @_;
  # Perl allows ' as package separator (old style): BASEOBJ'doit == BASEOBJ::doit
  # Convert to :: before processing
  $name =~ s/'/::/g;
  # gv.c: a forced-main identifier (INC ENV SIG STDIN ...) names main::'s
  # sub from every package (#4163).
  $name = "main::$name" if Pl::Environment::forced_main_name($name);
  if ($name =~ /^(.+)::([^:]+)$/) {
    my ($pkg, $bare) = ($1, $2);
    # Only MULTI-segment names need pipe-quoting; single-segment names are
    # upcased by the reader (matching the runtime's perl-pkg-to-cl-pkg-name).
    # MUST agree with _cl_pkg_designator — single source of truth for the rule.
    # (The old class/error/method/function special-case is obsolete: CLOS class
    #  names are plc-prefixed now, so the package name needs no escaping.)
    (my $cl_pkg = $self->_cl_pkg_designator($pkg)) =~ s/^://;
    # Register package so it gets pre-declared
    $self->environment->add_referenced_package($pkg) if $self->environment;
    return "${cl_pkg}::" . cl_sym("pl-$bare");
  }
  return cl_sym("pl-$name");
}

# ============================================================
# Output bucket system helpers
# ============================================================

# Open a new output section for a package (called from _emit_package_preamble).
# Each section holds four named buckets assembled in order:
#   preamble → declarations → definitions → runtime
sub _open_section {
  my ($self, $pkg_name) = @_;
  push @{$self->_sections}, {
    pkg          => $pkg_name,
    preamble     => [],
    declarations => [],
    definitions  => [],
    runtime      => [],
  };
  $self->_cur_section($#{$self->_sections});
}

# Temporarily switch to a named bucket, run $code, then restore.
#
# A compile-time form (use / no / use lib / use constant / BEGIN / ...) asks
# for `definitions`.  Inside a v1-owned sub at file scope that bucket is
# ALREADY open: the sub's own form is being written there, so the form would
# land inside the sub's parens and run when the sub is CALLED -- after the
# body was read against the names the form should have imported (#6003: `sub
# MAIN() { use M qw(plan); plan 2 }` read `plan` as the inherited pcl name).
# It is HOISTED out of the sub's form, at indent 0, to just AHEAD of it in
# the same bucket (_hoist_ahead_of_sub) -- perl runs it while the body is
# compiled, after every compile-time form above the sub (a `use lib`) and
# before the sub exists; the nested named sub's hoist out of its enclosing
# form (_process_sub_statement) is the same move.  The exception is the
# nested named sub's: a form that NAMES a let-bound lexical of the sub
# (`BEGIN { ... $lex ... }`, `use constant K => $lex`) stays in place --
# out of the sub's `let` the name would be unbound (text_refs_let_bound, the
# question _process_use_overload asks).
sub _with_bucket {
  my ($self, $bucket, $code) = @_;
  my $old = $self->_cur_bucket;
  my $at  = $self->{_open_sub_form};
  my $ct  = $self->{_ct_stmt};
  if ($at && $ct && $bucket eq 'definitions' && $old eq 'definitions'
      && $self->environment->in_subroutine > 0
      && $at->[0] == $self->_sections->[$self->_cur_section]{definitions}
      && !text_refs_let_bound($ct->content, $self->lex_home->{_let_bound_vars})) {
    return $self->_hoist_ahead_of_sub($at, $code);
  }
  $self->_cur_bucket($bucket);
  $code->();
  $self->_cur_bucket($old);
}

# Run $code (which writes to the open `definitions` bucket) at indent 0 and
# take the lines it wrote off the bucket's end into the record's pending list
# ($at->[2], source order); _process_sub_statement splices them in at the
# start of the sub's form ($at->[1]) once that form is complete -- not
# before: an index into the bucket taken while the body is written (the
# goto-label tagbody's start, _process_block) must not move under it.  A
# compile-time form nested in the hoisted one stays inside it.
sub _hoist_ahead_of_sub {
  my ($self, $at, $code) = @_;
  my $defs = $at->[0];
  my $n0 = @$defs;
  my $indent = $self->indent_level;
  $self->indent_level(0);
  {
    local $self->{_open_sub_form};
    $code->();
  }
  $self->indent_level($indent);
  push @{ $at->[2] }, splice @$defs, $n0;
  return;
}

# ---------------------------------------------------------------- the v2 seam
#
# capture_v1 — THE seam function (docs/plan-one-compiler-s411.md Phase B2;
# E5.1 as a function, not an object).  Pl::Parser2 lowers a statement it has
# no native arm for (the ~12 v1 classes + `local`) and an embedded block the
# structural route declines by running v1's machinery ON THIS PARSER — whose
# emission is text into the section buckets.  This function isolates that:
# it saves the parser's emission state (sections, current bucket, indent,
# open `local` depth, block depth), installs a fresh scratch section and the
# caller's choices, runs $code, DRAINS every bucket of every scratch section
# by name, restores the saved state and returns
#
#   { result  => what $code returned,
#     runtime => [lines the statement itself emitted],
#     decls   => [preamble + declarations lines — defvars, package forms],
#     defs    => [definitions lines — hoisted sub/BEGIN definitions],
#     opens   => open `local` let forms the runtime text leaves unclosed }
#
# %opt: bucket => the bucket _emit writes to during $code ('runtime' for a
#       statement; 'definitions' for a block compile whose hoists must land
#       at a section top), block_depth => v1's `_block_depth` for the run
#       (several bucket decisions key on it — a `require` inside a block
#       stays inline), hook => the `_v2_embed` block hook to install.
# Parser2 never reads or writes those five fields itself: it calls this.
sub capture_v1 {
  my ($self, $code, %opt) = @_;
  my @saved = ($self->_sections, $self->_cur_section, $self->_cur_bucket,
               $self->indent_level, $self->{_local_let_depth}, $self->_block_depth);
  my $bucket = $opt{bucket} // 'runtime';
  $self->_block_depth($opt{block_depth}) if defined $opt{block_depth};
  $self->_sections([]);
  $self->_open_section('pcl');
  $self->_cur_bucket($bucket);
  $self->indent_level(0);
  $self->{_local_let_depth} = 0;
  my $result = do {
    local $self->{_v2_embed} = $opt{hook} if $opt{hook};
    $code->();
  };
  my %out = (result => $result, opens => $self->{_local_let_depth},
             runtime => [], decls => [], defs => []);
  for my $sec (@{ $self->_sections }) {
    push @{ $out{decls} },   grep { /\S/ } @{$sec->{preamble}}, @{$sec->{declarations}};
    push @{ $out{defs} },    grep { /\S/ } @{$sec->{definitions}};
    push @{ $out{runtime} }, grep { /\S/ } @{$sec->{runtime}};
  }
  $self->_sections($saved[0]);
  $self->_cur_section($saved[1]);
  $self->_cur_bucket($saved[2]);
  $self->indent_level($saved[3]);
  $self->{_local_let_depth} = $saved[4];
  $self->_block_depth($saved[5]);
  return \%out;
}


# embed_block — how THIS parser compiles an expression-embedded block
# (Phase B3: PExpr's block sites ask exactly this, one route).  $kind is
# 'map' | 'grep' | 'sort' | 'eval' — the answer is an arrayref of BODY forms
# for the inline lambda — or 'do' | 'sub' — the answer is the whole LAMBDA
# form.  A parser serving as Pl::Parser2's seam carries Parser2's hook in
# `_v2_embed` (installed by capture_v1 / _lower_expr around every lowering
# parse), and the hook ALWAYS answers: structurally when it can, else through
# embed_block_v1 below inside its own capture.  Without a hook (a parser with
# no Parser2 above it — the prototype-collection walk of a use'd module,
# v1's constant/default-expression compiles) the answer is v1's own text.
sub embed_block {
  my ($self, $block, $kind) = @_;
  if (my $hook = $self->{_v2_embed}) {
    return $hook->($block, $kind);
  }
  warn "pcl-raw\tdecl:no-hook\n" if $ENV{PCL_E2_RAW_CENSUS};
  return $self->embed_block_v1($block, $kind);
}

# v1's text compile of an embedded block, as the forms embed_block promises:
# the body kinds through parse_block_to_cl_string (a map/grep hash-constructor
# block `map({k => $_}, …)` through its dedicated route), do{} and sub{} through
# parse_block_as_function as a returned lambda — do{} is a plain 0-arg block
# whose body is loop-transparent (an unlabeled last/next inside it reaches
# the enclosing loop, as in perl); a sub receives call arguments via @_.
# The text rides as ONE raw form (E2's residue rule).  parse_block_as_function
# pushes the hoists it finds inside the block (a `use`, a BEGIN, an `our`
# defvar) into the CURRENT section — a seam parser reaches this only inside
# capture_v1, whose drain carries them to Parser2's _captured_decls.
sub embed_block_v1 {
  my ($self, $block, $kind) = @_;
  if ($kind eq 'sub') {
    return Pl::CLForm::raw($self->parse_block_as_function($block, [], 1, 1));
  }
  if ($kind eq 'do') {
    return Pl::CLForm::raw($self->parse_block_as_function($block, [], 0, 1, 1));
  }
  # (map/grep only — after eval the braces are always a BLOCK; see
  # Parser2::_lower_embedded_body.)
  my $text = ($kind eq 'map' || $kind eq 'grep')
             && Pl::PExpr::_block_is_hash_constructor($block)
    ? $self->parse_hash_block_to_cl_string($block)
    : $self->parse_block_to_cl_string($block, $kind);
  return [Pl::CLForm::raw($text)];
}

# The seam's standing scratch section (become_seam) must be EMPTY at the end
# of every Parser2 parse: v1 text is produced on a seam parser only inside
# capture_v1, whose drain hands it back — a line left here is emission nobody
# drained, i.e. silently lost output (rule 12).
sub assert_seam_clean {
  my ($self) = @_;
  for my $sec (@{ $self->_sections }) {
    for my $b (qw(preamble declarations definitions runtime)) {
      my ($line) = grep { /\S/ } @{ $sec->{$b} };
      die "PCL internal: v1 emission on the seam parser outside capture_v1 "
        . "($b): $line\n" if defined $line;
    }
  }
}



# A top-level `local $x = ...;` in Perl puts the whole rest of the enclosing
# block into the dynamic extent of the local, so PCL wraps every subsequent
# statement in one `(let (($x ...)) ...)`.  At file/package scope that can be
# thousands of lines — a single enormous CL function.  R1 declaims the hot
# fast-path operators `inline`, and inlining even a handful of type-dispatch
# diamonds into a function that large makes SBCL's constraint propagation blow
# up superlinearly (measured 1.2 GB compiling local.t's tail form, OOM-killing
# the default 1 GB heap — the s268 R1 crash regression).  Such a form is
# cold top-level code that runs once, so inlining buys nothing there anyway.
# Wrap any oversized top-level runtime form in a `(locally (declare (notinline
# ...)))` so the inline proclamation is suppressed inside it; compilation drops
# back to ~95 MB while hot code elsewhere keeps open-coding the fast paths.
# The hot fast-path operators/accessors that R1 declaims `inline` in the
# runtime (must match the `(declaim (inline ...))` at the end of
# cl/pcl-runtime.lisp).  A `(declare (notinline ...))` naming these overrides
# the global inline proclamation for one lexical scope.
# notinline_ops() is the ONE list (the structured `local` lowering in
# Pl::Parser2 builds the same declaration as a tree from it, s533c).
sub notinline_ops {
  return map { "pcl::$_" } qw(
    p-+ p-- p-* p-/ p-% p-== p-!= p-< p-> p-<= p->= p-<=>
    p-. p-str-eq p-str-ne p-str-lt p-str-gt p-str-le p-str-ge p-str-cmp
    unbox to-number to-string p-true-p p-bool %pcl-nan-p);
}

sub _notinline_ops_decl {
  return "(declare (notinline " . join(' ', notinline_ops()) . "))";
}

our $HUGE_FORM_CHARS = 20000;   # read by Parser2's run-form gate too
sub _cap_inlining_if_huge {
  my ($form, $size) = @_;
  # $size: optional layout-invariant measure of the form (whitespace
  # collapsed).  The v2 assembly passes it because the structural printer's
  # depth indentation inflates length($form) far past the v1-flat text this
  # threshold was calibrated against (E2.final root flip); SBCL's compile
  # cost tracks the form's content, not its indentation.
  return $form unless ($size // length($form)) > $HUGE_FORM_CHARS;
  # Only wrap plain expression forms; never wrap a top-level definition
  # (eval-when / p-sub / defvar / defpackage), since (locally ...) would strip
  # its top-level-ness and break compile-time visibility.
  return $form if $form =~ /\A\s*\((?:eval-when|pcl:p-sub|pcl:p-defpackage|p-sub|defvar|defparameter|defun|in-package)\b/;
  return "(locally " . _notinline_ops_decl() . "\n$form)";
}

# Wrap the minimal set of top-level runtime lines that participate in a
# goto/label pair in individual (tagbody ...) forms.
#
# Real generated labels are marked with a ";; pcl-label" sentinel so we can
# distinguish them from ":word" patterns inside CL string literals.
#
# @rt elements can be multi-line strings.  A goto counts as "top-level" only
# when it is reachable by CL's lexically-scoped (go ...) — meaning it must
# NOT be inside a lambda or named function scope.  We detect this by:
#   - Skipping @rt elements that start with whitespace (indented = nested).
#   - Skipping @rt elements that are p-sub/eval-when definitions.
#   - Skipping a (go :LABEL) match if the text preceding it within the same
#     @rt element contains "lambda" (i.e. the goto is inside a lambda body).
#
# Algorithm:
#   1. Find each ":LABEL  ;; pcl-label" element (real label, first occurrence).
#   2. Find the last qualifying (go :LABEL) for each label.
#   3. Build [min(label_pos, last_goto_pos), max(...)] ranges, merge overlaps.
#   4. Wrap each range in (tagbody ...), hoisting definition elements out.
#   5. Everything outside the ranges is emitted as independent top-level forms.
# Scan a list of generated CL lines and return, for the START of each line:
#   { depth => <paren depth>, in_lambda => <bool: inside a nested lambda/p-sub> }
# plus a trailing entry (index == #lines) holding the final paren depth.
# String-, comment- and #\char-literal-aware (mirrors the paren checker in
# CLAUDE.md).  A line is "in_lambda" when a `(lambda` or `(p-sub` form opened
# earlier and has not yet closed — used to exclude gotos in nested function
# scopes (CL `go` cannot lexically reach a tag across a lambda boundary).
sub _scan_lisp_lines {
  my $lines = shift;
  my @info;
  my $depth = 0;
  my @lambda_at;   # stack of paren depths at which a lambda/p-sub opened
  for my $i (0 .. $#$lines) {
    push @info, { depth => $depth, in_lambda => (@lambda_at ? 1 : 0) };
    my @c = split //, $lines->[$i];
    my ($j, $in_str) = (0, 0);
    while ($j <= $#c) {
      my $ch = $c[$j];
      if ($in_str) {
        if    ($ch eq '\\') { $j += 2; next; }
        elsif ($ch eq '"')  { $in_str = 0; }
        $j++; next;
      }
      if    ($ch eq '"') { $in_str = 1; }
      elsif ($ch eq ';') { last; }                         # comment to EOL
      elsif ($ch eq '#' && $j < $#c && $c[$j+1] eq '\\') { $j += 3; next; } # #\X
      elsif ($ch eq '(') {
        my $rest = join '', @c[$j+1 .. $#c];
        push @lambda_at, $depth if $rest =~ /^\s*(?:lambda|p-sub)\b/;
        $depth++;
      }
      elsif ($ch eq ')') {
        $depth--;
        pop @lambda_at while @lambda_at && $lambda_at[-1] >= $depth;
      }
      $j++;
    }
  }
  push @info, { depth => $depth, in_lambda => (@lambda_at ? 1 : 0) };
  return \@info;
}

# Wrap the minimal run of COMPLETE top-level forms that participate in a
# goto/label pair in a (tagbody ...).  Works at form granularity (not line
# granularity) so a goto nested inside a multi-line form (e.g. inside a
# `(p-if … (progn (go :X)))`) is wrapped together with its enclosing form,
# never splitting parens.  Used for both top-level runtime lines and sub
# bodies (lines may be indented).
# The two spellings a LABEL token can have in emitted text: the bare ASCII
# identifier, or the |…| quoted form a name carrying a non-ASCII character
# takes (#418, Pl::CLForm::cl_sym).  This pass matches the emitted TEXT, so it
# has to know both, or a `use utf8` label's goto/label pair goes unrecognised
# and the tagbody wrap never happens (perl's own t/uni/labels.t).
our $LABEL_TOK = qr/[A-Za-z][A-Za-z0-9_]*|\|[^|]*\|/;

sub _wrap_runtime_labels {
  my $rt_ref = shift;
  my @rt = @$rt_ref;

  # Quick exit: no real label sentinels (allow leading indentation).
  return @rt unless grep { /^\s*:$LABEL_TOK\s*;; pcl-label/ } @rt;

  # Definition lines must stay outside any tagbody (eval-when etc. need
  # top-level context).  Allow leading indentation (sub bodies are indented).
  my $is_definition = sub {
    $_[0] =~ /^\s*\((?:p-sub|eval-when|defvar|defpackage|in-package|p-defpackage|p-BEGIN)\b/;
  };

  # Group lines into complete forms: [start_line, end_line].  A form closes
  # when the running paren depth returns to 0.  Depth-0 blank/comment lines
  # become their own trivial single-line forms.
  my $info = _scan_lisp_lines(\@rt);
  my @forms;
  my $start;
  for my $i (0 .. $#rt) {
    $start = $i unless defined $start;
    if ($info->[$i + 1]{depth} == 0) {     # depth after line $i
      push @forms, [ $start, $i ];
      $start = undef;
    }
  }
  push @forms, [ $start, $#rt ] if defined $start;   # unbalanced tail (defensive)

  # Per-form: label name (if any), and the set of qualifying goto labels.
  my %label_first;   # label name → first form index defining it
  my %last_goto;     # label name → last form index with a reachable goto
  for my $fi (0 .. $#forms) {
    my ($s, $e) = @{$forms[$fi]};
    for my $i ($s .. $e) {
      # A label only belongs to THIS region when it is a direct sibling
      # (paren depth 0).  A label nested inside a child form (depth > 0) is
      # handled by that child's own _process_block wrapping pass.
      if ($info->[$i]{depth} == 0
          && $rt[$i] =~ /^\s*:($LABEL_TOK)\s*;; pcl-label/) {
        $label_first{$1} //= $fi;
      }
      next if $info->[$i]{in_lambda};   # goto inside a nested lambda → unreachable
      while ($rt[$i] =~ /\(go\s+:($LABEL_TOK)\)/g) {
        my $lbl    = $1;
        my $prefix = substr($rt[$i], 0, $-[0]);
        next if $prefix =~ /\b(?:lambda|p-sub)\b/;  # opened+used on same line
        $last_goto{$lbl} = $fi;
      }
    }
  }

  # Keep only labels that have a matching reachable goto.
  delete $label_first{$_} for grep { !exists $last_goto{$_} } keys %label_first;
  return @rt unless %label_first;

  # Minimal [start_form, end_form] ranges covering each label and its goto.
  my @ranges;
  for my $lbl (keys %label_first) {
    my ($lf, $gf) = ($label_first{$lbl}, $last_goto{$lbl});
    push @ranges, [ ($lf < $gf ? $lf : $gf), ($lf > $gf ? $lf : $gf) ];
  }
  @ranges = sort { $a->[0] <=> $b->[0] } @ranges;
  my @merged;
  for my $r (@ranges) {
    if (@merged && $r->[0] <= $merged[-1][1] + 1) {
      $merged[-1][1] = $r->[1] if $r->[1] > $merged[-1][1];
    } else {
      push @merged, [ $r->[0], $r->[1] ];
    }
  }

  # Assemble result, wrapping each form range in (tagbody ...) and hoisting
  # definition forms out of the tagbody.
  my @result;
  my $fpos = 0;
  for my $region (@merged) {
    my ($fs, $fe) = @$region;
    # Forms before this region, emitted as-is.
    push @result, map { @rt[$forms[$_][0] .. $forms[$_][1]] } ($fpos .. $fs - 1)
      if $fs > $fpos;
    my @tb;
    for my $fi ($fs .. $fe) {
      my @flines = @rt[$forms[$fi][0] .. $forms[$fi][1]];
      if ($is_definition->($rt[$forms[$fi][0]])) {
        push @result, "(tagbody", @tb, ")" if @tb;
        @tb = ();
        push @result, @flines;
      } else {
        push @tb, @flines;
      }
    }
    push @result, "(tagbody", @tb, ")" if @tb;
    $fpos = $fe + 1;
  }
  # Forms after the last region.
  push @result, map { @rt[$forms[$_][0] .. $forms[$_][1]] } ($fpos .. $#forms)
    if $fpos <= $#forms;

  return @result;
}

# DELETED: _insert_sub_forward_declarations (replaced by bucket routing)
# DELETED: _reorder_compile_runtime_forms   (replaced by bucket ordering)
# DELETED: _parse_output_chunks             (no longer needed)
# DELETED: _is_compile_time_form            (no longer needed)
# DELETED: _insert_package_predeclarations  (folded into _assemble_output)


# Insert defvar for package variables used without my/our declaration.
# Scans all output buckets; pushes defvars into first section's declarations.
# ── AST-level free-variable detection for eval "STRING" bodies ───────────────
#
# A free variable is one referenced inside the eval but declared NOWHERE in its
# enclosing eval scope chain — it must be captured from the caller (it becomes a
# p-eval-thunk lambda parameter; see docs/eval-lexical-capture.md).  Unlike the
# old post-codegen regex this is SCOPE-AWARE and descends into NAMED subs (the
# Class::Method::Modifiers idiom: eval "sub $name { ... \$wrapped ... }").  Works
# on the PPI parse tree, not generated CL.  See docs/eval-free-vars-plan.md.

# Globals that are NOT capturable lexicals but which PPI classifies as PLAIN
# PPI::Token::Symbol (so the Magic-token filter below does not catch them).
# Punctuation/magic specials ($_, @_, $@, $0, $1.., $., $!, $/, $&, $;, $^W, ...)
# are all PPI::Token::Magic and are excluded by type in _eval_scope_parts.
my %EVAL_RUNTIME_VARS = map { $_ => 1 } qw(
  @ARGV @INC %ENV %INC %SIG $$ $? %_args
);

sub _eval_free_vars_from_ppi {
  my ($self, $doc) = @_;
  return {} unless $doc;
  my %free;
  $self->_eval_scope_free($doc, {}, \%free);
  delete $free{$_} for ('$a', '$b');   # $a/$b handled specially by the caller
  return \%free;
}

# Analyze one lexical scope ($root) given the names bound by enclosing scopes.
# Collects this scope's own declarations, flags free refs, recurses into nested
# subs (each carrying the enclosing+local bound set).
sub _eval_scope_free {
  my ($self, $root, $enclosing, $free) = @_;
  my (@decls, @refs, @subs);
  $self->_eval_scope_parts($root, \@decls, \@refs, \@subs);
  my %bound = (%$enclosing, map { $_ => 1 } @decls);
  for my $v (@refs) {
    next if $bound{$v};
    next if $EVAL_RUNTIME_VARS{$v};
    next if $v =~ /::/;                 # package-qualified: not a lexical
    next if $v =~ /^[\$\@\%][0-9]/;     # $1, $2, ... capture vars
    $free->{$v} = 1;
  }
  $self->_eval_scope_free($_, \%bound, $free) for @subs;
}

# Walk ONE scope's elements: collect declared vars, referenced symbols, and the
# bodies of nested subs (named + anonymous), WITHOUT descending into those sub
# bodies (they are separate scopes, handled by _eval_scope_free recursion).
sub _eval_scope_parts {
  my ($self, $node, $decls, $refs, $subs) = @_;
  for my $child ($node->children) {
    next unless ref $child;
    next if $child->isa('PPI::Token::Whitespace')
         || $child->isa('PPI::Token::Comment')
         || $child->isa('PPI::Token::Pod');
    # Named sub: its block is a nested scope.
    if ($child->isa('PPI::Statement::Sub')) {
      push @$subs, $child->block if $child->can('block') && $child->block;
      next;
    }
    # Anonymous sub block: a Block preceded by 'sub' (optionally a prototype/sig).
    if ($child->isa('PPI::Structure::Block') && _block_is_anon_sub_body($child)) {
      push @$subs, $child;
      next;
    }
    # Variable declaration: record the declared names.  Do NOT `next` — fall
    # through so the initializer's own references (my $x = $y → $y) are scanned.
    if ($child->isa('PPI::Statement::Variable') && $child->can('type') && $child->type) {
      push @$decls, $child->variables;
    }
    # Reference symbol (normalized: $items[1] → @items, $h{k} → %h).
    # Skip MAGIC vars by type ($_, @_, $@, $0, $1.., and every punctuation
    # special: $. $! $/ $& $` $' $+ $; $, $\ $" $^W ...).  They are globals, never
    # capturable lexicals, and many aren't valid CL parameter names.
    if ($child->isa('PPI::Token::Symbol')) {
      push @$refs, $child->symbol unless $child->isa('PPI::Token::Magic');
      next;
    }
    # Recurse into composite nodes (statements, lists, blocks) — still THIS scope.
    if ($child->isa('PPI::Node')) {
      $self->_eval_scope_parts($child, $decls, $refs, $subs);
    }
  }
}




# Transform package-qualified variable names for CL
# $Pkg::Var -> Pkg::$Var, $Pkg::Sub::Var -> |Pkg::Sub|::$Var
# Also: $::var -> main::$var (empty package = main)
sub _transform_pkg_var {
  my ($self, $var) = @_;
  # Handle package stash access: %Pkg:: or $Pkg:: (symbol table reference)
  # Must be checked BEFORE the package-qualified variable regex
  if ($var =~ /^([\$\%])(.*)::$/) {
    my ($sigil, $pkg) = ($1, $2);
    $pkg = 'main' if $pkg eq '';
    return "(p-stash \"$pkg\")";
  }
  # Handle package-qualified variables: $Pkg::var -> Pkg::$var
  # Note: Use (.*) not (.+) to allow empty package (main shorthand)
  if ($var =~ /^([\$\@\%])(.*)::([^:]+)$/) {
    my ($sigil, $pkg, $name) = ($1, $2, $3);
    # Empty package means main (e.g., $::foo = $main::foo)
    $pkg = 'main' if $pkg eq '';
    return cl_pkg($pkg) . '::' . cl_sym("${sigil}${name}");
  }
  # Pipe-quote if the name contains characters CL can't read as a bare symbol
  # (e.g. $" → |$"|, $\ → |$\\|, $| → |$\||, $; → |$;|)
  # A CARET variable ($^W, $^P, $^O …) is pipe-quoted too: it names the
  # RUNTIME's symbol (`|$^W|`), and generated code loads under :invert, where
  # a bare all-caps token reads DOWN-cased — `(let (($^W …)))` bound a
  # symbol nobody reads, so `local $^W = 0` was lost.  The expression path
  # has always quoted them (Pl::ExprToCL's %SPECIAL_VARS); this is the same
  # spelling for the `local` binding (s507 review F1).
  if ($var =~ /["|;,()\[\]{}'`\\]/ || $var =~ /^[\$\@\%]\^/) {
    (my $inner = $var) =~ s/([|\\])/\\$1/g;
    return "|$inner|";
  }
  return cl_sym($var);
}

# Extract individual key/index token groups from a PPI::Structure::Subscript,
# splitting on top-level comma operators.
# Returns a list of arrayrefs, one per key/index expression.
sub _subscript_key_groups {
  my ($self, $sub) = @_;
  # ONE reading of a subscript's key groups (Pl::Stmt, s533c).
  return Pl::Stmt::subscript_key_groups($sub);
}

# Return a list of individual CL key expression strings for a subscript.
# Unlike _subscript_key_groups + _subscript_key_expr, this expands qw// into
# individual strings — needed for delete local @h{qw/a b/} where each key
# must get its own p-local-hash-elem scope.
sub _subscript_key_cl_list {
  my ($self, $sub, $open, $stmt) = @_;

  # Collect non-whitespace children
  my @tokens;
  for my $child ($sub->children()) {
    next if ref($child) eq 'PPI::Token::Whitespace';
    if (ref($child) =~ /^PPI::Statement/) {
      for my $gc ($child->children()) {
        next if ref($gc) eq 'PPI::Token::Whitespace';
        push @tokens, $gc;
      }
    } else {
      push @tokens, $child;
    }
  }

  # Special case: single qw// token — expand into individual quoted strings
  if (@tokens == 1 && ref($tokens[0]) =~ /QuoteLike::Words/) {
    return map { Pl::ExprToCL::cl_string_literal($_) } $tokens[0]->literal;
  }

  # General case: split on commas and evaluate each group
  my @groups = $self->_subscript_key_groups($sub);
  return map { $self->_subscript_key_expr($_, $open, $stmt) } @groups;
}

# Parse one key group to a CL expression string.
# For hash subscripts ({...}), auto-quote single bareword tokens (Perl hash key rule).
# ELEM: the group is the WHOLE subscript of a hash ELEMENT (`local $h{KEY}`,
# not a slice): its key is then compiled by the emitter's ONE subscript-key
# rule (ExprToCL::generate_hash_key -- a bare array keys on its COUNT, #3865),
# which the read, the store, exists and delete already take (task #4062).
sub _subscript_key_expr {
  my ($self, $group, $open, $stmt, $ctx, $elem) = @_;
  $ctx //= 0;  # default SCALAR_CTX
  if ($open eq '{' && @$group == 1 && ref($group->[0]) eq 'PPI::Token::Word') {
    my $word = $group->[0]->content;
    # Only auto-quote if it's not a keyword
    unless ($word =~ /^(?:if|unless|while|until|for|foreach|sub|my|our|local|state|undef|defined|not|and|or)$/) {
      return "\"$word\"";
    }
  }
  if ($elem && $open eq '{') {
    my ($cl) = $self->_parse_expression_internal($group, $stmt, 0, 1);
    return $cl // 'nil';
  }
  return $self->_parse_expression($group, $stmt, $ctx) // 'nil';
}

# Process children of a PPI node (Document or Block)
sub _process_children {
  my $self     = shift;
  my $parent   = shift;
  my %opt      = @_;

  my @children = $parent->children;
  @children = _named_subs_first(@children) if $opt{subs_first};

  for my $i (0 .. $#children) {
    my $child = $children[$i];

    # THE PARSE CLOCK (#2871) is the statement being lowered.  Parser2
    # publishes it per statement it lowers itself; a block it hands to v1
    # whole (a BEGIN body, kind scheduled) kept the BLOCK's site for every
    # statement inside, so a `use constant X => 1` in the BEGIN registered
    # BELOW that site and a later `X` in the same BEGIN read as the string
    # "X" (#4562).  Each statement v1 lowers takes its own site.
    my $site = $child->isa('PPI::Statement')
             ? Pl::PExpr::TokenUtils::decl_site($child) : undef;
    local $self->environment->{parse_site} = $site if $site;

    $self->_process_statement_at($child);

    # Flush any BEGIN blocks hoisted out of an expression-level do{}/eval{} that
    # sat inside this top-level statement (see parse_block_as_function).  Doing
    # it here — once the statement is fully emitted and we are back at file
    # scope — appends the BEGIN to `definitions` AFTER the enclosing form
    # (no mid-form interleaving) yet still before any later runtime code.
    if ($self->environment->in_subroutine == 0
        && $self->{_pending_hoisted_defs}
        && @{$self->{_pending_hoisted_defs}}) {
      my $section = $self->_sections->[$self->_cur_section];
      push @{$section->{'definitions'}}, @{$self->{_pending_hoisted_defs}};
      $self->{_pending_hoisted_defs} = [];
    }
  }
}

# A BEGIN block's named subs, moved to where perl DEFINES them (task #1572).
# perl compiles the whole block before running it, so `BEGIN { package P; use
# M; around 'orig' => sub {...}; sub orig {...} }` has `orig` defined when
# `around` runs (Class::Method::Modifiers' 081: "The method 'orig' is not
# found").  Each named sub moves UP past ordinary statements but never above
# a BARRIER -- a `package` switch (its home), a `use`/`no` (the parse facts it
# was read under), a `my`/`our`/`state`/`local` declaration (a lexical it may
# capture; the sub stays inside that declaration's scope) or another
# scheduled block -- so what it sees is unchanged and only its time moves.
sub _named_subs_first {
  my @in = @_;
  my @out;
  my $floor = 0;      # index in @out just after the last barrier
  for my $c (@in) {
    if ($c->isa('PPI::Statement::Sub') && !$c->isa('PPI::Statement::Scheduled')
        && $c->name && $c->block) {
      splice @out, $floor, 0, $c;
      $floor++;
      next;
    }
    push @out, $c;
    $floor = scalar @out
      if $c->isa('PPI::Statement::Package') || $c->isa('PPI::Statement::Include')
      || $c->isa('PPI::Statement::Variable') || $c->isa('PPI::Statement::Scheduled');
  }
  return @out;
}

# Process a single PPI element
sub _process_element {
  my $self    = shift;
  my $element = shift;

  my $ref = ref($element);

  # Skip whitespace and POD
  return if $ref eq 'PPI::Token::Whitespace';
  return if $ref eq 'PPI::Token::Pod';

  # Emit Perl comments as Lisp comments
  if ($ref eq 'PPI::Token::Comment') {
    my $comment = $element->content;
    chomp $comment;
    $self->_emit(";; $comment");
    return;
  }

  # Handle different statement types
  if ($ref eq 'PPI::Statement') {
    # CORE::state $x = ... is a variable declaration that PPI sees as a plain statement
    my ($first) = grep { ref($_) ne 'PPI::Token::Whitespace' } $element->children;
    if (defined $first && ref($first) eq 'PPI::Token::Word'
        && $first->content =~ /^CORE::(my|our|state|local)$/) {
      $first->{content} = $1;  # strip CORE:: prefix so _process_variable_statement recognizes it
      $self->_process_variable_statement($element);
    } else {
      $self->_process_expression_statement($element);
    }
  }
  elsif ($ref eq 'PPI::Statement::Expression') {
    $self->_process_expression_statement($element);
  }
  elsif ($ref eq 'PPI::Statement::Variable') {
    # Variable declaration: my $x = 10;
    $self->_process_variable_statement($element);
  }
  elsif ($ref eq 'PPI::Statement::Compound') {
    # Control flow: if, while, for, etc.
    $self->_process_compound_statement($element);
  }
  elsif ($ref eq 'PPI::Statement::Sub') {
    # Subroutine declaration
    $self->_process_sub_statement($element);
  }
  elsif ($ref eq 'PPI::Statement::Package') {
    # Package declaration
    $self->_process_package_statement($element);
  }
  elsif ($ref eq 'PPI::Statement::Include') {
    # use/require.  _ct_stmt: the compile-time statement a hoist out of an
    # open sub form asks about (_with_bucket).
    local $self->{_ct_stmt} = $element;
    $self->_process_include_statement($element);
  }
  elsif ($ref eq 'PPI::Statement::Scheduled') {
    # BEGIN, END, CHECK, INIT blocks
    local $self->{_ct_stmt} = $element;
    $self->_process_scheduled_block($element);
  }
  elsif ($ref eq 'PPI::Statement::End' || $ref eq 'PPI::Statement::Data') {
    # __END__ / __DATA__ — register DATA filehandle with embedded text
    my ($data_tok) = grep { ref($_) eq 'PPI::Token::Data'
                            || ref($_) eq 'PPI::Token::End' }
                           $element->children;
    # The section's text through the ONE string writer (task #1212): a
    # `__DATA__` body is the densest source of literal newlines in an emitted
    # file, so it goes out as `(p-esc …)` like every other control-character
    # literal instead of putting the section's own line breaks into the CL.
    my $data = Pl::ExprToCL::cl_string_literal($data_tok ? $data_tok->content : '');
    $self->_with_bucket('preamble', sub {
      $self->_emit(";; $ref — register DATA filehandle");
      # ONE named op, not the pieces spelled out: the old emission put a CL
      # stream constructor in the IR (#1175 family 4).  The handle NAME stays
      # a quoted symbol and MUST: `DATA` is per-package in perl, and
      # *p-filehandles* keys on the symbol, so the name has to be interned in
      # THIS file's package — which only this emission can do.  Interning it
      # inside the runtime made one key for the program and every module it
      # loads, and the last module's `__END__` POD replaced the program's
      # section (measured on sprintf.t: 559 tests -> 1).
      # The SOURCE FILE's path too (s543z, #1716): DATA is that file,
      # positioned at the section, so `seek DATA, 0, 0' rewinds to its first
      # byte (the runtime opens it; an eval text has no file).  The path is
      # the one `(p-file ...)' carries, escaped the same way.  T after it for
      # `__END__': in a REQUIRED file perl opens no DATA for it.
      my $file = $self->eval_mode ? undef
               : $self->environment && $self->environment->source_file;
      my $path = (defined $file && $file ne '' && $file ne '-' && $file ne '-e')
               ? '"' . ($file =~ s/(["\\])/\\$1/gr) . '"' : 'nil';
      my $end  = $ref eq 'PPI::Statement::End' ? ' t' : '';
      $self->_emit("(p-install-data-handle 'DATA $data $path$end)");
    });
    return;
  }
  elsif ($ref =~ /^PPI::Statement/) {
    # Other statement types - treat as expression for now
    $self->_process_expression_statement($element);
  }
  else {
    # Unknown - emit comment
    $self->_emit(";; UNKNOWN: $ref");
  }
}


# Process a simple expression statement
sub _process_expression_statement {
  my $self = shift;
  my $stmt = shift;

  my $perl_code = $stmt->content;
  $perl_code =~ s/;\s*$//;  # Remove trailing semicolon
  $perl_code =~ s/\n/ /g;   # Collapse newlines

  # Get the expression parts (skip semicolon, whitespace, and comments)
  my @parts = grep {
    my $ref = ref($_);
    $ref ne 'PPI::Token::Whitespace'
      && $ref ne 'PPI::Token::Comment'
      && !($ref eq 'PPI::Token::Structure' && $_->content eq ';')
  } $stmt->children;

  return unless @parts;

  # Handle '...' (yada yada / unimplemented placeholder) as a statement.
  # In Perl, a bare '...' statement dies with "Unimplemented".
  if (@parts == 1 && ref($parts[0]) eq 'PPI::Token::Operator' && $parts[0]->content eq '...') {
    $self->_emit(";; $perl_code (yada yada)");
    # Perl dies "Unimplemented at $0 line N.\n".  The file part is the runtime
    # program name ($0), not the compile-time source file, so build the :loc
    # location at runtime from $0 and the literal source line.
    my $yada_line = (ref($parts[0]) && $parts[0]->can('line_number'))
      ? ($parts[0]->line_number // 0) : 0;
    $self->_emit(qq{(p-die "Unimplemented" :loc (format nil "~A line ~D" (to-string (unbox \$0)) $yada_line))});
    return;
  }

  # Handle '++ state $y' / '-- state $y': PPI treats these as generic expression
  # statements (not PPI::Statement::Variable) because they start with an operator.
  # We detect the 'state' keyword here, register the state declaration (emits
  # defvar + rename), strip 'state' from parts, then parse the remaining expression.
  # A `state` the fat comma quotes is a STRING, not a declarator (`return 1,
  # state => 4` reaches this seam; #5515): PExpr's one fat-comma predicate.
  for my $i (0 .. $#parts) {
    if (ref($parts[$i]) eq 'PPI::Token::Word' && $parts[$i]->content eq 'state'
        && !$self->_expr_parser([])->_fat_comma_quotes_word(\@parts, $i)) {
      # Build synthetic parts for just the state declaration (state keyword + vars)
      my @decl_parts = @parts[$i .. $#parts];
      if ($self->environment->in_subroutine == 0) {
        $self->_process_toplevel_state_declaration($stmt, \@decl_parts, $perl_code);
      } else {
        $self->_process_state_declaration($stmt, \@decl_parts, $perl_code);
      }
      # Remove the 'state' token from parts so the remaining expression parses cleanly.
      # The state_var_renames lookup in ExprToCL will apply the rename.
      splice(@parts, $i, 1);
      last;
    }
  }

  # Special case: "import PACKAGE" is syntactic sugar for "PACKAGE->import()"
  # PPI parses this as two barewords, so we detect and convert it
  # Use funcall+intern to avoid read-time package dependency
  # It ASKS whether `import` is callable in THIS package (task #1506, the
  # question the indirect-object pre-pass asks): this package's own `sub
  # import` makes `import Foo;` that sub's call; another package's does not.
  if (@parts == 2
      && ref($parts[0]) eq 'PPI::Token::Word' && $parts[0]->content eq 'import'
      && ref($parts[1]) eq 'PPI::Token::Word'
      && $self->_expr_parser([])->word_kind($parts[0], 'head') ne 'call') {
    my $pkg = $parts[1]->content;
    # The package designator goes through the ONE spelling rule
    # (_cl_pkg_designator / Pl::CLForm::cl_pkg), like every other emitted
    # package reference: `import threads::shared` used to emit the bare
    # `:threads::shared`, which is not a CL token ("too many colons") and made
    # the WHOLE emitted file unreadable — Scalar-List-Utils t/dualvar.t lost
    # all 16 of its rows to it (#1505).
    my $pkg_desig = $self->_cl_pkg_designator($pkg);
    $self->_emit(";; $perl_code");
    $self->_emit("(funcall (intern \"PL-IMPORT\" $pkg_desig))");
    $self->_emit("");
    return;
  }

  # A standalone `delete local SYM SUBSCRIPT` / `delete local $r->SUBSCRIPT`:
  # the structured `local` lowering's text, through the bridge (s533c).
  return $self->_local_via_v2($stmt)
    if @parts >= 4 && ref($parts[0]) eq 'PPI::Token::Word' && $parts[0]->content eq 'delete'
    && ref($parts[1]) eq 'PPI::Token::Word' && $parts[1]->content eq 'local'
    && ref($parts[2]) eq 'PPI::Token::Symbol'
    && (ref($parts[3]) eq 'PPI::Structure::Subscript'
        || (ref($parts[3]) eq 'PPI::Token::Operator' && $parts[3]->content eq '->'));

  # Check for statement modifiers: EXPR if/unless/while/until/for COND
  my $modifier_idx = -1;
  my $modifier;
  for my $i (0 .. $#parts) {
    if (ref($parts[$i]) eq 'PPI::Token::Word') {
      my $word = $parts[$i]->content;
      if (Pl::PExpr::Config::is_statement_modifier_word($parts[$i])) {
        $modifier_idx = $i;
        $modifier = $word;
        last;
      }
    }
  }

  my $cl_code;
  if ($modifier_idx > 0) {
    # Split into expression and condition
    my @expr_parts = @parts[0 .. $modifier_idx - 1];
    my @cond_parts = @parts[$modifier_idx + 1 .. $#parts];

    my $expr_cl = $self->_parse_expression(\@expr_parts, $stmt, VOID_CTX);
    # Drop inline-leading indent: expr/cond are spliced onto the same line as
    # "(p-if "/"(p-foreach " below, so a leading prefix makes a weird gap.
    $expr_cl =~ s/^[ \t]+// if defined $expr_cl;

    $cl_code = $self->_wrap_statement_modifier($expr_cl, $modifier, \@cond_parts,
                                               $stmt, \@expr_parts);
  }
  else {
    # No modifier - bare expression statement; result is normally discarded
    # (void context).  Exception: the tail statement of a map { } block, whose
    # value IS consumed in LIST context — parse it that way so `..` is a range,
    # an @array flattens, etc.  Any other TAIL statement is the sub's VALUE in
    # its caller's context: INHERIT, as v2 lowers a valued tail -- it was
    # VOID, which only the comma's old run-time dispatch made a value at all
    # (#5460: a VOID comma has no value; `sub lst ($x) { ($x, $x + 1) }`
    # returned 6 under PCL_OPT=none).
    my $stmt_ctx = !$self->environment->tail_position ? VOID_CTX
                 : $self->environment->tail_wants_list ? LIST_CTX
                 : INHERIT_CTX;
    $cl_code = $self->_parse_expression(\@parts, $stmt, $stmt_ctx);
  }

  # Emit as comment + code.
  # When inside a sub body and NOT at tail position, wrap in void context so that
  # dynamic operators like /g regex don't inherit the caller's list context.
  #
  # Exception: a bare `return EXPR` (no statement modifier) needs no wrap — the
  # p-return macro re-binds *wantarray* to *pcl-caller-wantarray* before
  # evaluating EXPR, so an enclosing (let ((*wantarray* :void)) ...) is dead code
  # (it is shadowed before it is ever read).  Suppressing it keeps the generated
  # CL readable without any behaviour change.
  my $is_bare_return = ($modifier_idx < 0)
      && ref($parts[0]) eq 'PPI::Token::Word'
      && $parts[0]->content eq 'return';
  if (defined $cl_code
      && $self->environment->in_subroutine > 0
      && !$self->environment->tail_position
      && !$is_bare_return) {
    # Non-tail statement runs in void context.  When a sub-body void regime is
    # active (wa_void_active: *wantarray* already bound to :void once around the
    # whole body), trust that inherited dynamic binding and emit no wrap.
    # Otherwise (a do/eval/map/grep/sort boundary, or no regime) wrap this one.
    $cl_code = "(let ((*wantarray* :void)) $cl_code)"
      unless $self->environment->wa_void_active;
  }
  elsif (defined $cl_code
         && $self->environment->wa_void_active
         && $self->environment->tail_position
         && !$is_bare_return) {
    # Tail (value/return position) under an active void regime: the body bound
    # *wantarray* to :void, but the implicit return value must use the CALLER's
    # context.  Restore it for this one statement (explicit `return` is excluded —
    # p-return already restores *pcl-caller-wantarray* itself).
    $cl_code = "(let ((*wantarray* *pcl-caller-wantarray*)) $cl_code)";
  }
  $self->_emit(";; $perl_code");
  $self->_emit($cl_code) if defined $cl_code;
  $self->_emit("");
}


# Process variable declaration: my $x = 10;
sub _process_variable_statement {
  my $self = shift;
  my $stmt = shift;

  my $perl_code = $stmt->content;
  $perl_code =~ s/;\s*$//;
  $perl_code =~ s/\n/ /g;

  # Get expression parts (skip semicolon and whitespace)
  my @parts = grep {
    my $ref = ref($_);
    $ref ne 'PPI::Token::Whitespace'
      && !($ref eq 'PPI::Token::Structure' && $_->content eq ';')
  } $stmt->children;

  return unless @parts;

  # Check declarator type
  my $declarator = '';
  if (ref($parts[0]) eq 'PPI::Token::Word' && $parts[0]->content =~ /^(my|our|state|local)$/) {
    $declarator = $1;
  }

  # Statement modifier on a `my` declaration inside a sub:
  #   my $x = EXPR if COND;   my @a = LIST unless COND;   my $c = shift if @_;
  # The lexical is declared UNCONDITIONALLY — its `let` is opened by the block
  # scanner from the `my` — and only the initializer assignment is conditional.
  # Strip the declarator and route `$x = EXPR if COND` through the expression-
  # statement path, which already lowers if/unless/while/until/for modifiers.
  # Without this the modifier tokens stayed in @parts and the RHS parser choked
  # (`my $c = shift if @_>1` → (p-shift (p-if ...)) crash; `my $c = 5 if @_>1`
  # → dropped initializer).  Scoped to in-sub `my`: top-level my/our/local/state
  # emit their declaration inline (not via the scanner), so they keep their own
  # paths.
  if ($declarator eq 'my' && $self->environment->in_subroutine > 0) {
    my $mod_idx = -1;
    for my $i (1 .. $#parts) {
      next unless ref($parts[$i]) eq 'PPI::Token::Word';
      if (Pl::PExpr::Config::is_statement_modifier_word($parts[$i])) {
        $mod_idx = $i;
        last;
      }
    }
    if ($mod_idx > 0) {
      $self->_emit(";; $perl_code");
      my $synth = PPI::Statement->new();
      $synth->add_element($_->clone) for @parts[1 .. $#parts];
      $self->_process_expression_statement($synth);
      return;
    }
  }

  # Handle 'our' declarations - package variables
  if ($declarator eq 'our') {
    $self->_process_our_declaration($stmt, \@parts, $perl_code);
    return;
  }

  # A `local` statement: v1's text machinery for it was deleted (s533c).  The
  # blocks this layer still compiles itself (a BEGIN / END body) take the
  # structured lowering's TEXT through the bridge.
  return $self->_local_via_v2($stmt) if $declarator eq 'local';

  # Handle top-level 'my' declarations - need eval-when+defvar for BEGIN block visibility
  # Inside subs, my uses regular let bindings (handled elsewhere)
  # Exception: if the var was renamed by _with_declarations (closure capture at pkg level),
  # skip _process_my_toplevel_declaration and fall through to the rename handling below.
  if ($declarator eq 'my' && $self->environment->in_subroutine == 0) {
    my $scope_renames = $self->{_current_scope_new_renames} // {};
    my $var_for_check;
    for my $p (@parts) {
      my $ref = ref($p);
      last if $ref eq 'PPI::Structure::List';
      if ($ref eq 'PPI::Token::Symbol') { $var_for_check = $p->content; last; }
    }
    unless (defined $var_for_check && exists $scope_renames->{$var_for_check}) {
      $self->_process_my_toplevel_declaration($stmt, \@parts, $perl_code);
      return;
    }
    # Fall through: this var was renamed for closure capture — handle via rename path
  }

  # Check if this is a state declaration inside a sub
  my $is_state = ($declarator eq 'state');
  my $state_vars = $self->{_current_state_vars} // {};

  # Package-level state: needs init-once guard (unlike `my` which runs once at load)
  # Each `state $var` declaration at top-level gets a unique name and init flag
  # so multiple `state $var` in different loops don't share the same variable.
  if ($is_state && $self->environment->in_subroutine == 0) {
    $self->_process_toplevel_state_declaration($stmt, \@parts, $perl_code);
    return;
  }

  if ($is_state && %$state_vars) {
    # State declaration inside a sub - generate init guard
    $self->_process_state_declaration($stmt, \@parts, $perl_code);
    return;
  }

  # Check for bare declaration without assignment (my $x; or my @arr;)
  # These have: declarator, variable, no operator
  my $has_operator = grep { ref($_) eq 'PPI::Token::Operator' } @parts;
  if (!$has_operator) {
    # Bare declaration - just emit as comment, runtime will auto-declare
    # For state, we also need init guard for bare declarations
    if ($is_state && %$state_vars) {
      $self->_process_state_declaration($stmt, \@parts, $perl_code);
      return;
    }
    $self->_emit(";; $perl_code (bare declaration)");
    $self->_emit("");
    return;
  }

  # Special case: scalar 'my $var = EXPR' inside a sub where $var was renamed by
  # _with_declarations (captured by a closure). Parse only the RHS with the rename
  # for $var temporarily absent so that '$var' in the RHS refers to the outer scope.
  # This handles 'my $i = $i + 1' shadowing correctly (outer $i → 5, not the new lex box).
  if ($declarator eq 'my') {
    my $scope_renames = $self->{_current_scope_new_renames} // {};

    # Find the declared scalar variable (skip if list declaration)
    my $var_name;
    for my $p (@parts) {
      my $ref = ref($p);
      last if $ref eq 'PPI::Structure::List';  # list decl — handled below
      if ($ref eq 'PPI::Token::Symbol') { $var_name = $p->content; last; }
    }

    if (defined $var_name && exists $scope_renames->{$var_name}) {
      # Find '=' and split into RHS tokens
      my $eq_idx = -1;
      for my $i (0 .. $#parts) {
        if (ref($parts[$i]) eq 'PPI::Token::Operator' && $parts[$i]->content eq '=') {
          $eq_idx = $i; last;
        }
      }
      if ($eq_idx >= 0) {
        my @rhs_parts = @parts[$eq_idx + 1 .. $#parts];
        my $new_name  = $scope_renames->{$var_name};

        # Temporarily remove new rename so RHS sees the outer/old binding for $var_name
        my $old_rn      = $self->{_current_scope_old_renames} // {};
        my $env_renames = $self->environment->state_var_renames // {};
        my %temp = %$env_renames;
        if (defined $old_rn->{$var_name}) {
          $temp{$var_name} = $old_rn->{$var_name};
        } else {
          delete $temp{$var_name};
        }
        $self->environment->state_var_renames(\%temp);
        # Also remove it from _current_scope_new_renames for the RHS parse: an
        # anon sub in the RHS may RE-DECLARE `my $var_name` (Moo install_delayed:
        # my $c = defer_sub ... sub { my $c = gen(); $c }).  That inner decl is a
        # SHADOW with its own plain let binding; if this map still carries the
        # rename, the inner decl's assignment would target OUR new __lex__ var
        # while the inner body reads its plain binding (assignment lost).
        my $saved_scope_rn = $self->{_current_scope_new_renames};
        {
          my %scope = %{ $saved_scope_rn // {} };
          delete $scope{$var_name};
          $self->{_current_scope_new_renames} = \%scope;
        }

        # An array/hash LHS forces LIST context on the RHS — resolved at COMPILE
        # time (no runtime *wantarray* check): `my @a = (1,2,3)` captured by a
        # closure inside a scalar-context block (my $r = do { ... my @a=... })
        # must still build the whole list, not collapse to its last element.
        my $lhs_ctx = ($var_name =~ /^[\@%]/) ? 1 : 0;  # 1 = LIST_CTX, 0 = SCALAR
        my $rhs_cl = $self->_parse_expression(\@rhs_parts, $stmt, $lhs_ctx);

        # Re-apply new rename
        $self->environment->state_var_renames($env_renames);
        $self->{_current_scope_new_renames} = $saved_scope_rn;

        # Choose the assignment op by LHS sigil.  A captured array/hash is a
        # let-bound LEXICAL (already an adjustable array / hash table), so we
        # fill it in place via p-array-fill / p-hash-fill — NOT p-array-=/p-hash-=
        # (their boundp/proclaim-special guard would make the lexical special and
        # break the closure) and NOT p-my-= (box-set is a no-op on a non-box
        # array/hash place, so the aggregate would never be populated).
        my $sigil = substr($var_name, 0, 1);
        my $assign = $sigil eq '@' ? "(p-array-fill $new_name $rhs_cl)"
                   : $sigil eq '%' ? "(p-hash-fill $new_name $rhs_cl)"
                   :                 "(p-my-= $new_name $rhs_cl)";
        $self->_emit(";; $perl_code");
        $self->_emit($assign) if defined $rhs_cl && $rhs_cl ne '';
        $self->_emit("");
        return;
      }
    }
  }

  # Special case: 'my $x = state $y = EXPR' inside a sub.
  # The state $y part needs its init guard; the whole expr must return $y's current value.
  # Detected when declarator is 'my', there's a state var in state_vars, and RHS has 'state'.
  if ($declarator eq 'my' && %$state_vars) {
    my ($eq_idx, $state_idx) = (-1, -1);
    for my $i (0 .. $#parts) {
      my $pref = ref($parts[$i]);
      if ($pref eq 'PPI::Token::Operator' && $parts[$i]->content eq '=' && $eq_idx < 0) {
        $eq_idx = $i;
      }
      if ($eq_idx >= 0 && $pref eq 'PPI::Token::Word' && $parts[$i]->content eq 'state') {
        $state_idx = $i; last;
      }
    }
    if ($state_idx > $eq_idx && $eq_idx >= 0) {
      # Find the state var and its init
      my $state_var_name;
      my $state_eq_idx = -1;
      my $rhs_state_parts = [grep { ref($_) ne 'PPI::Token::Whitespace' }
                              @parts[($state_idx + 1) .. $#parts]];
      for my $i (0 .. $#$rhs_state_parts) {
        my $pref = ref($rhs_state_parts->[$i]);
        if ($pref eq 'PPI::Token::Symbol' && !defined $state_var_name) {
          $state_var_name = $rhs_state_parts->[$i]->content;
        }
        if ($pref eq 'PPI::Token::Operator' && $rhs_state_parts->[$i]->content eq '=' && $state_eq_idx < 0) {
          $state_eq_idx = $i;
        }
      }
      if (defined $state_var_name) {
        my $renames  = $self->environment->state_var_renames // {};
        my $cl_state = $renames->{$state_var_name} // $state_var_name;
        my $flag     = "${cl_state}__init";

        # Find the LHS variable name
        my $lhs_name;
        for my $p (@parts[0 .. ($eq_idx - 1)]) {
          if (ref($p) eq 'PPI::Token::Symbol') { $lhs_name = $p->content; last; }
        }
        $lhs_name //= '$__unused';

        # Parse init expression if present
        my $init_cl = 'nil';
        if ($state_eq_idx >= 0) {
          my @init_parts = grep { ref($_) ne 'PPI::Token::Whitespace' }
                           @$rhs_state_parts[($state_eq_idx + 1) .. $#$rhs_state_parts];
          $init_cl = $self->_parse_expression(\@init_parts, $stmt) // 'nil' if @init_parts;
        }

        $self->_emit(";; $perl_code");
        $self->_emit("(p-my-= $lhs_name");
        $self->indent_level($self->indent_level + 1);
        $self->_emit("(progn");
        $self->indent_level($self->indent_level + 1);
        $self->_emit("(unless $flag");
        $self->indent_level($self->indent_level + 1);
        $self->_emit("(box-set $cl_state $init_cl)");
        $self->_emit("(setf $flag t))");
        $self->indent_level($self->indent_level - 1);
        $self->_emit("$cl_state))");
        $self->indent_level($self->indent_level - 2);
        $self->_emit("");
        return;
      }
    }
  }

  # For 'my @arr = EXPR' inside a block where init was pre-computed into the let binding
  # (self-referential init: my @bee = @bee), skip the body assignment — it's already done.
  if ($declarator eq 'my') {
    my $binding_inits = $self->{_my_binding_init_vars} // {};
    if (%$binding_inits) {
      my $decl_var;
      for my $p (@parts) {
        my $ref = ref($p);
        last if $ref eq 'PPI::Token::Operator' && $p->content eq '=';
        last if $ref eq 'PPI::Structure::List';  # multi-var: don't skip
        if ($ref eq 'PPI::Token::Symbol') { $decl_var = $p->content; last; }
      }
      if (defined $decl_var && $binding_inits->{$decl_var}) {
        $self->_emit(";; $perl_code (init in let binding)");
        $self->_emit("");
        return;
      }
    }
  }

  # Parse with PExpr (handles declarator extraction)
  my $cl_code = $self->_parse_expression(\@parts, $stmt);

  $self->_emit(";; $perl_code");
  $self->_emit($cl_code) if defined $cl_code;
  $self->_emit("");
}

# Qualify an `our` variable name to its fully-qualified CL symbol, byte-identical
# to what gen_node (ExprToCL.pm ~541-546) emits for *references* to the same var.
# Inside a `{ package Foo; ... }` BLOCK the whole block is one top-level CL form, so
# the inline `(in-package :Foo)` does NOT affect how the reader interns the bare
# names within it — bare `$x` would become MAIN::$x while references read Foo::$x.
# Emitting the qualified name here keeps declaration/assignment and reference in
# the same symbol. (At file scope `package Foo;` bare names already intern into
# Foo, so qualifying is a no-op there.)
sub _our_var_cl_name {
  my ($self, $pkg, $var) = @_;
  return $var if !defined($pkg) || $pkg eq 'main';
  return $var unless $var =~ /^([\$\@\%])(\w+)$/;
  my ($sigil, $name) = ($1, $2);
  return cl_pkg($pkg) . '::' . cl_sym("${sigil}${name}");
}

# Process 'our' variable declaration - package-level variable
sub _process_our_declaration {
  my $self = shift;
  my $stmt = shift;
  my $parts = shift;
  my $perl_code = shift;

  my $pkg = $self->environment->current_package;

  # Find variable(s) and optional initializer
  my @vars;
  my $init_idx = -1;

  # A trailing statement modifier belongs to the STATEMENT, not to the
  # declaration, so it is split off BEFORE the names are read — otherwise
  # `our $c++ if $x` would read $x as a second declared name.  Same scan
  # (and same shared predicate) as the in-sub `my` branch in
  # _process_variable_statement, whose comment explains the shape.
  my $mod_idx = -1;
  for my $i (1 .. $#$parts) {
    next unless ref($parts->[$i]) eq 'PPI::Token::Word';
    next unless Pl::PExpr::Config::is_statement_modifier_word($parts->[$i]);
    $mod_idx = $i;
    last;
  }
  my @decl_parts = $mod_idx > 0 ? @$parts[0 .. $mod_idx - 1] : @$parts;

  my $names_end = 0;
  for my $i (0 .. $#decl_parts) {
    my $p = $decl_parts[$i];
    my $ref = ref($p);

    if ($ref eq 'PPI::Token::Symbol' || $ref eq 'PPI::Token::Magic') {
      push @vars, $p->content;
      $names_end = $i;
    }
    elsif ($ref eq 'PPI::Structure::List') {
      # List declaration: our ($x, $y)
      push @vars, $self->_find_symbols_in_list($p);
      $names_end = $i;
    }
    elsif ($ref eq 'PPI::Token::Operator' && $p->content eq '=') {
      $init_idx = $i;
      last;
    }
  }

  return unless @vars;

  # Register in environment
  for my $var (@vars) {
    $self->environment->add_our_variable($pkg, $var);
  }

  # Special handling for @ISA - inheritance declaration.  Deliberately BEFORE
  # the modifier/tail branch below: `our @ISA = (...)` sets inheritance up at
  # COMPILE time, which a runtime modifier cannot express, and no corpus
  # writes a conditional @ISA (perl-tests + perl's own t/ + lib: zero).
  if (@vars == 1 && $vars[0] eq '@ISA' && $init_idx >= 0) {
    $self->_process_isa_declaration($stmt, $parts, $init_idx, $perl_code);
    return;
  }

  # DECLARE, then run `NAMES <tail>` as an ordinary statement.  Two shapes
  # reach here that the three branches below cannot express, and both used to
  # be lost in SILENCE — the declaration was emitted and the tail simply
  # vanished (measured s410 inside an anon sub containing a `local`, which
  # routes its whole body here: `our $c++` left $c at 0, `our $V ||= 7` left
  # $V undef, `our $d += 4` left $d at 3, `our $e = 1 if 1` left $e undef,
  # `our @a = (1,2) if 1` emitted a PARSE ERROR into the assignment):
  #
  #   - a trailing statement MODIFIER — perl declares the package cell
  #     unconditionally (a compile-time act) and makes only the tail
  #     conditional;
  #   - a tail that is not an `=` assignment at all (`our $count++;`,
  #     `our $Verbose ||= 0;` — Exporter's idiom), which the `=` scan above
  #     never sees and the bare-declaration branch below discards.
  #
  # Both are `NAMES <tail>` once the declarator is stripped, i.e. exactly the
  # statement the expression path already lowers (it owns all six modifiers) —
  # the same move the in-sub `my` branch of _process_variable_statement makes,
  # and the same rule Parser2::_lower_our_decl states for v2.
  my $has_expr_tail = $mod_idx > 0
    || ($init_idx < 0
        && grep { $_->significant } @$parts[$names_end + 1 .. $#$parts]);
  if ($has_expr_tail) {
    $self->_emit_our_declarations(\@vars, $pkg, $perl_code);
    my $synth = PPI::Statement->new();
    $synth->add_element($_->clone) for @$parts[1 .. $#$parts];
    $self->_process_expression_statement($synth);
    $self->_emit("");
    return;
  }

  # Compile-time declarations (defvar) go to declarations bucket.
  # Separate declaration from initialization (runtime) to match Perl:
  # 'our $x = 1; BEGIN { $x = 2 }' → at runtime $x becomes 1 (init overwrites BEGIN)
  # When inside a sub, _insert_variable_forward_declarations won't see our variables
  # at file scope, so we must emit defvars explicitly here.
  $self->_with_bucket('declarations', sub {
    $self->_emit(";; $perl_code");
    if ($self->environment->in_subroutine > 0) {
      $self->_emit($self->_our_cell_decl($pkg, $_)) for @vars;
    }
  });

  if ($init_idx >= 0) {
    # Has initializer - parse the RHS
    my @rhs_parts = @$parts[($init_idx + 1) .. $#$parts];
    @rhs_parts = grep { ref($_) ne 'PPI::Token::Whitespace' } @rhs_parts;

    if (@vars == 1) {
      # Single variable: our $x = value, our @arr = (), our %hash = ()
      my $var = $vars[0];
      my $sigil = substr($var, 0, 1);

      # Check for empty list initializer ()
      my $is_empty_list = (@rhs_parts == 1 &&
                           ref($rhs_parts[0]) eq 'PPI::Structure::List' &&
                           $self->_is_empty_structure($rhs_parts[0]));

      my $cl_var = $self->_our_var_cl_name($pkg, $var);
      if ($sigil eq '@') {
        # Array: declare at compile time, initialize at runtime
        $self->_with_bucket('declarations', sub {
          $self->_emit("(p-eval-always");
          $self->_emit("  " . global_decl_form("$cl_var", "(make-array 0 :adjustable t :fill-pointer 0)") . ")");
        });
        unless ($is_empty_list) {
          # Parse full statement so PExpr sees '@arr = ...' and propagates
          # LIST context to the RHS (e.g. split() gets LIST_CTX, not SCALAR_CTX)
          my $cl_code = $self->_parse_expression($parts, $stmt);
          $self->_emit($cl_code) if defined $cl_code;
        }
      }
      elsif ($sigil eq '%') {
        # Hash: declare at compile time, initialize at runtime
        $self->_with_bucket('declarations', sub {
          $self->_emit("(p-eval-always");
          $self->_emit("  " . global_decl_form("$cl_var", "(make-hash-table :test 'equal)") . ")");
        });
        unless ($is_empty_list) {
          # Parse full statement so PExpr sees '%hash = ...' and propagates
          # LIST context to the RHS
          my $cl_code = $self->_parse_expression($parts, $stmt);
          $self->_emit($cl_code) if defined $cl_code;
        }
      }
      else {
        # Scalar: declare with nil box at compile time, set value at runtime
        $self->_with_bucket('declarations', sub {
          $self->_emit("(p-eval-always");
          $self->_emit("  " . global_decl_form("$cl_var", "(make-p-box nil)") . ")");
        });
        my $cl_code = $self->_parse_expression($parts, $stmt);
        $self->_emit($cl_code) if defined $cl_code;
      }
    }
    else {
      # Multiple variables: our ($x, $y) = (1, 2)
      # First declare all at compile time, then assign at runtime
      $self->_emit_our_declarations(\@vars, $pkg);
      # Now do the assignment at runtime: the whole statement as one expression
      # (the target makes the RHS LIST context; a low-precedence tail, `or
      # next`, stays outside the assignment -- #6992).
      my $cl_code = $self->_parse_expression($parts, $stmt);
      $self->_emit($cl_code) if defined $cl_code;
    }
  }
  else {
    # Bare declaration: our $x; or our @arr; or our %hash;
    $self->_emit_our_declarations(\@vars, $pkg);
  }

  $self->_emit("");
}

# The compile-time half of an `our` declaration: one p-eval-always defvar per
# name, in the declarations bucket, container chosen by sigil.  Three callers
# had the same eight lines (multi-var init, bare declaration, and the
# declare-then-run-the-tail branch); this is the one copy.
sub _emit_our_declarations {
  my ($self, $vars, $pkg, $perl_code) = @_;
  $self->_with_bucket('declarations', sub {
    $self->_emit(";; $perl_code") if defined $perl_code;
    for my $var (@$vars) {
      my $sigil  = substr($var, 0, 1);
      my $cl_var = $self->_our_var_cl_name($pkg, $var);
      my $init = $sigil eq '@' ? "(make-array 0 :adjustable t :fill-pointer 0)"
               : $sigil eq '%' ? "(make-hash-table :test 'equal)"
               :                 "(make-p-box nil)";
      $self->_emit("(p-eval-always");
      $self->_emit("  " . global_decl_form("$cl_var", $init) . ")");
    }
  });
}

# Process top-level 'state' declaration - like my but with init-once guard.
# Each declaration gets a unique renamed CL variable so that multiple `state $x`
# in different loops at the same file scope don't share the same binding.
sub _process_toplevel_state_declaration {
  my ($self, $stmt, $parts, $perl_code) = @_;

  # Parse variable(s) and optional initializer
  my @vars;
  my $init_idx   = -1;
  my $postfix_op = '';  # '++' or '--' after variable (no '=')
  for my $i (0 .. $#$parts) {
    my $p    = $parts->[$i];
    my $pref = ref($p);
    if ($pref eq 'PPI::Token::Symbol' || $pref eq 'PPI::Token::Magic') {
      push @vars, $p->content;
    }
    elsif ($pref eq 'PPI::Structure::List') {
      push @vars, $self->_find_symbols_in_list($p);
    }
    elsif ($pref eq 'PPI::Token::Operator' && $p->content eq '=') {
      $init_idx = $i; last;
    }
    elsif ($pref eq 'PPI::Token::Operator' && $p->content =~ /^(\+\+|--)$/ && @vars) {
      $postfix_op = $p->content; last;
    }
  }
  return unless @vars;

  # Assign each variable a unique renamed CL name and an init flag.
  my %renames_for_this;
  my $env_renames = $self->environment->state_var_renames // {};
  for my $var (@vars) {
    my ($sigil, $bare) = ($var =~ /^([\$\@\%])(.+)$/);
    ($sigil, $bare) = ('$', $var) unless defined $bare;
    (my $slug = $bare) =~ s/[^a-zA-Z0-9]/_/g;
    my $n = ++$state_var_counter;
    my $new_name = sprintf('%sstate__toplevel__%s__%d', $sigil, $slug, $n);
    $renames_for_this{$var} = $new_name;
  }

  # Persist renames so subsequent code in this file uses the new names.
  $self->environment->state_var_renames({ %$env_renames, %renames_for_this });

  # Emit declarations (defvar for each renamed var + init flag)
  $self->_with_bucket('declarations', sub {
    $self->_emit(";; $perl_code");
    for my $var (@vars) {
      my $cl_var = $renames_for_this{$var};
      my $sigil  = substr($cl_var, 0, 1);
      $self->_emit("(p-eval-always");
      if ($sigil eq '@') {
        $self->_emit("  " . global_decl_form("$cl_var", "(make-array 0 :adjustable t :fill-pointer 0)") . ")");
      } elsif ($sigil eq '%') {
        $self->_emit("  " . global_decl_form("$cl_var", "(make-hash-table :test 'equal)") . ")");
      } else {
        $self->_emit("  " . global_decl_form("$cl_var", "(make-p-box nil)") . ")");
      }
      $self->_emit("(p-eval-always " . global_decl_form("${cl_var}__init", "nil") . ")");
    }
  });

  # Emit inline init guard (only runs init expression once)
  if ($init_idx >= 0) {
    my @rhs_parts = grep { ref($_) ne 'PPI::Token::Whitespace' }
                    @$parts[($init_idx + 1) .. $#$parts];
    my $init_cl = 'nil';
    $init_cl = $self->_parse_expression(\@rhs_parts, $stmt) // 'nil' if @rhs_parts;

    $self->_emit(";; $perl_code");
    for my $var (@vars) {
      my $cl_var  = $renames_for_this{$var};
      my $sigil   = substr($cl_var, 0, 1);
      my $flag    = "${cl_var}__init";
      $self->_emit("(unless $flag");
      $self->indent_level($self->indent_level + 1);
      if ($sigil eq '$') {
        $self->_emit("(box-set $cl_var $init_cl)");
      } elsif ($sigil eq '@') {
        $self->_emit("(p-array-= $cl_var (let ((*wantarray* t)) (list $init_cl)))");
      } elsif ($sigil eq '%') {
        $self->_emit("(p-hash-= $cl_var (let ((*wantarray* t)) (list $init_cl)))");
      }
      $self->_emit("(setf $flag t))");
      $self->indent_level($self->indent_level - 1);
    }
    $self->_emit("");
  }

  # Emit post-increment/decrement when no initializer (state $z++)
  if ($postfix_op && $init_idx < 0) {
    my $cl_op = ($postfix_op eq '++') ? 'p-post++' : 'p-post--';
    $self->_emit(";; $perl_code");
    for my $var (@vars) {
      my $cl_var = $renames_for_this{$var};
      $self->_emit("($cl_op $cl_var)");
    }
    $self->_emit("");
  }

  # The value of a `state $x = EXPR` expression is the CURRENT value of $x
  # (not the init-guard result). Emit the variable as the trailing form so the
  # statement yields the right value in tail/expression position — e.g. as a
  # map/grep block return or a sub's implicit return. Only meaningful for a
  # single declared variable; list forms are left as-is.
  if (!$postfix_op && @vars == 1) {
    $self->_emit($renames_for_this{$vars[0]});
  }
}

# Process top-level 'my' declaration - lexical at file scope
# Uses eval-when for BEGIN block visibility: declaration at compile time,
# initialization at runtime. Inside subs, 'my' uses regular let bindings.
sub _process_my_toplevel_declaration {
  my $self = shift;
  my $stmt = shift;
  my $parts = shift;
  my $perl_code = shift;

  # Find variable(s) and optional initializer
  my @vars;
  my $init_idx = -1;

  for my $i (0 .. $#$parts) {
    my $p = $parts->[$i];
    my $ref = ref($p);

    if ($ref eq 'PPI::Token::Symbol' || $ref eq 'PPI::Token::Magic') {
      push @vars, $p->content;
    }
    elsif ($ref eq 'PPI::Structure::List') {
      # List declaration: my ($x, $y) — or a parenthesized single var my ($x)
      push @vars, $self->_find_symbols_in_list($p);
    }
    elsif ($ref eq 'PPI::Token::Operator' && $p->content eq '=') {
      $init_idx = $i;
      last;
    }
  }

  return unless @vars;

  # Compile-time declarations (defvar) go to the declarations bucket
  $self->_with_bucket('declarations', sub {
    $self->_emit(";; $perl_code");
    for my $var (@vars) {
      my $sigil = substr($var, 0, 1);
      $self->_emit("(p-eval-always");
      if ($sigil eq '@') {
        $self->_emit("  " . global_decl_form("$var", "(make-array 0 :adjustable t :fill-pointer 0)") . ")");
      } elsif ($sigil eq '%') {
        $self->_emit("  " . global_decl_form("$var", "(make-hash-table :test 'equal)") . ")");
      } else {
        $self->_emit("  " . global_decl_form("$var", "(make-p-box nil)") . ")");
      }
    }
  });

  # Handle initialization at runtime (stays in current bucket)
  if ($init_idx >= 0) {
    my @rhs_parts = @$parts[($init_idx + 1) .. $#$parts];
    @rhs_parts = grep { ref($_) ne 'PPI::Token::Whitespace' } @rhs_parts;

    # Check for empty list initializer ()
    my $is_empty_list = (@rhs_parts == 1 &&
                         ref($rhs_parts[0]) eq 'PPI::Structure::List' &&
                         $self->_is_empty_structure($rhs_parts[0]));

    unless ($is_empty_list) {
      # Check for: my VARS = delete local SYMBOL SUBSCRIPT
      # This must be handled before normal expression parsing because:
      #  - The local save/restore must scope to the enclosing block
      #  - The delete is done inside the local scope, and result assigned to VARS
      my @clean_rhs = grep { ref($_) ne 'PPI::Token::Whitespace' } @rhs_parts;
      # Match `delete local $h{k}` / `$a[N]` (Symbol Subscript) AND the arrow-deref
      # form `delete local $ref->{k}` / `$ref->[N]` (Symbol -> Subscript), whose
      # container is the unboxed referent.  Without the arrow branch the `local`
      # was silently dropped (no save/restore), so the element never restored.
      my ($dl_sub, $dl_cl_var, $dl_open);
      if (@clean_rhs >= 4
          && ref($clean_rhs[0]) eq 'PPI::Token::Word'  && $clean_rhs[0]->content eq 'delete'
          && ref($clean_rhs[1]) eq 'PPI::Token::Word'  && $clean_rhs[1]->content eq 'local'
          && ref($clean_rhs[2]) eq 'PPI::Token::Symbol'
          && ref($clean_rhs[3]) eq 'PPI::Structure::Subscript') {
        my $sym  = $clean_rhs[2]->content;
        $dl_sub  = $clean_rhs[3];
        $dl_open = $dl_sub->start->content;
        my $base = substr($sym, 1);
        my $new_sigil = ($dl_open eq '{') ? '%' : '@';
        $dl_cl_var = $self->_transform_pkg_var("${new_sigil}${base}");
        # Stash element — not supported; emit comment and skip
        if ($dl_cl_var =~ /^\(p-stash /) {
          $self->_emit(";; $perl_code (delete local on stash — not supported, skipped)");
          return;
        }
      }
      elsif (@clean_rhs >= 5
          && ref($clean_rhs[0]) eq 'PPI::Token::Word'     && $clean_rhs[0]->content eq 'delete'
          && ref($clean_rhs[1]) eq 'PPI::Token::Word'     && $clean_rhs[1]->content eq 'local'
          && ref($clean_rhs[2]) eq 'PPI::Token::Symbol'
          && ref($clean_rhs[3]) eq 'PPI::Token::Operator' && $clean_rhs[3]->content eq '->'
          && ref($clean_rhs[4]) eq 'PPI::Structure::Subscript') {
        $dl_sub    = $clean_rhs[4];
        $dl_open   = $dl_sub->start->content;
        # Container is the unboxed referent of the scalar (same as plain delete's
        # `(p-delete (unbox $ref) k)`); the local macros unbox a hash again (no-op
        # on a hash-table) and use a vector directly.
        my $base_cl = $self->_parse_expression([$clean_rhs[2]], $stmt);
        $dl_cl_var  = "(unbox $base_cl)";
      }
      if ($dl_sub) {
        my $sub     = $dl_sub;
        my $open    = $dl_open;
        my $cl_var  = $dl_cl_var;
        my @key_cls = $self->_subscript_key_cl_list($sub, $open, $stmt);
        if (@key_cls) {
          my $macro   = ($open eq '{') ? 'p-local-hash-elem'  : 'p-local-array-elem';
          my $del_fn  = ($open eq '{') ? 'p-delete'            : 'p-delete-array';
          $self->_emit(";; $perl_code");
          # Pre-evaluate original values BEFORE opening local scopes,
          # so the result of "delete local" is the ORIGINAL value (not the fresh nil box).
          my $get_fn = ($open eq '{') ? 'p-gethash' : 'p-aref';
          $self->{_local_counter} //= 0;
          my @del_tmp_vars;
          for my $key_cl (@key_cls) {
            my $tmp = "pcl-del-" . $self->{_local_counter}++;
            push @del_tmp_vars, $tmp;
            $self->_emit("(let (($tmp ($get_fn $cl_var $key_cl)))");
            $self->indent_level($self->indent_level + 1);
            $self->{_local_let_depth} //= 0;
            $self->{_local_let_depth}++;
          }
          # Open local save/restore scope for each key (nested, closed at block end)
          for my $key_cl (@key_cls) {
            $self->_emit("($macro $cl_var $key_cl");
            $self->_emit("  ($del_fn $cl_var $key_cl)");
            $self->indent_level($self->indent_level + 1);
            $self->{_local_let_depth} //= 0;
            $self->{_local_let_depth}++;
          }
          # Emit the assignment inside the local scope using pre-saved values
          if (@vars == 1 && @key_cls == 1) {
            # my $c = delete local $a[N]  or  my $c = delete local $h{k}
            my $var = $vars[0];
            $self->_emit("(box-set $var $del_tmp_vars[0])");
          } else {
            # my ($x,$y) = delete local @a[N,M]  or  my ($x,$y) = delete local @h{k1,k2}
            my $lhs_cl = "(vector " . join(' ', @vars) . ")";
            my $rhs_cl = "(let ((*wantarray* t)) (vector " . join(' ', @del_tmp_vars) . "))";
            $self->_emit("(p-list-= $lhs_cl $rhs_cl)");
          }
          $self->_emit("");
          return;
        }
      }

      # An array / hash whose init moved to the let binding (self-referential
      # init) is assigned already; everything else is the WHOLE statement as one
      # expression, which reads the target's shape -- `my ($x)` is a list
      # assignment, an `undef` placeholder keeps its position -- and leaves a
      # low-precedence tail (`my ($t) = f() or next`) outside the assignment
      # (#6992: the tail used to be part of the initializer).
      if (@vars == 1 && $vars[0] !~ /^\$/ && ($self->{_my_binding_init_vars} // {})->{ $vars[0] }) {
        $self->_emit(";; $perl_code (init in let binding)");
      } else {
        my $cl_code = $self->_parse_expression($parts, $stmt);
        $self->_emit($cl_code) if defined $cl_code;
      }
    }
  }

  $self->_emit("");
}

# Helper to check if a PPI structure is empty (for () detection)
sub _is_empty_structure {
  my ($self, $struct) = @_;
  my @children = $struct->children;
  # Filter out whitespace
  @children = grep { ref($_) ne 'PPI::Token::Whitespace' } @children;
  return @children == 0;
}

# Process @ISA declaration - emit CLOS class with parents for MRO
sub _process_isa_declaration {
  my ($self, $stmt, $parts, $init_idx, $perl_code) = @_;

  my $pkg = $self->environment->current_package;

  # Extract parent class names from RHS.  Split into LITERAL parents (known at
  # compile time → baked into the CLOS defclass supers + MRO) and INTERPOLATED
  # parents (a runtime-only class name, e.g. File::Spec's
  # `our @ISA = ("File::Spec::$module")`).  An interpolated parent can't go in
  # the defclass — its name isn't known until run time — so it is only pushed
  # onto @ISA at run time, and method dispatch resolves it via the runtime
  # %pcl-isa-ancestry walk (verified: a string pushed onto @ISA dispatches).
  my @rhs_parts = @$parts[($init_idx + 1) .. $#$parts];
  @rhs_parts = grep { ref($_) ne 'PPI::Token::Whitespace' } @rhs_parts;

  my ($parents, $expr_parents) = $self->_classify_isa_parents(\@rhs_parts);

  $self->_with_bucket('declarations', sub {
    $self->_emit(";; $perl_code");
  });

  if (@$parents) {
    # Emit CLOS class with parent classes for MRO tracking
    my $cl_class = $self->_pkg_to_clos_class($pkg);
    my $parents_cl = $self->_clos_parent_names($parents);

    # Store parent list in environment for later use
    $self->environment->set_isa($pkg, $parents);

    # Redefine the CLOS class with parents for MRO.  Normally this goes in the
    # package's preamble (hoisted before runtime code).  But inside a runtime
    # block ({ package X; our @ISA=... }), the package's *bare* defclass is
    # emitted inline (see _emit_package_preamble), so a preamble "Redefine" would
    # be hoisted BEFORE that bare defclass and then get clobbered by it.  Emit the
    # parented defclass inline instead, so it follows the bare one in the stream.
    if ($self->_block_depth > 0) {
      # Qualify the class name (same read-time-package reason as the bare
      # defclass in _emit_package_preamble's block branch).
      my $q_class = $self->_qualified_clos_class($pkg);
      $self->_emit(";; Redefine CLOS class with parents for MRO");
      $self->_emit("(p-defclass $q_class ($parents_cl) ())");
    }
    else {
      $self->_with_bucket('preamble', sub {
        $self->_emit(";; Redefine CLOS class with parents for MRO");
        $self->_emit("(p-defclass $cl_class ($parents_cl) ())");
      });
    }
  }

  # Declare @ISA in declarations bucket, initialize at runtime.
  # When inside a sub OR a runtime block (an inline package whose @ISA push runs
  # under (in-package :Pkg)), qualify @ISA with the package name so the defvar
  # lands in the SAME package the push targets — otherwise the runtime
  # %pcl-isa-ancestry walk reads an unpopulated Pkg::@ISA and inheritance breaks.
  my $qualify = ($self->environment->in_subroutine > 0
                 || $self->_block_depth > 0);
  my $isa_sym = $qualify ? $self->_qualified_isa_symbol($pkg) : "\@ISA";
  $self->_with_bucket('declarations', sub {
    $self->_emit(global_decl_form("$isa_sym", "(make-array 0 :adjustable t :fill-pointer 0)"));
  });
  for my $parent (@$parents) {
    $self->_emit("(p-push $isa_sym \"$parent\")");
  }
  # Interpolated parents: push the runtime-evaluated class-name string.
  for my $expr_cl (@$expr_parents) {
    $self->_emit("(p-push $isa_sym $expr_cl)");
  }

  $self->_emit("");
}

# Classify @ISA RHS elements into literal parent names (compile-time, for the
# CLOS defclass) and interpolated parent expressions (runtime CL strings, for a
# runtime push).  Returns (\@literal_names, \@expr_cl).  Which is which:
# TokenUtils::is_literal_text.
sub _classify_isa_parents {
  my ($self, $parts) = @_;
  my (@literal, @expr);

  for my $part (@$parts) {
    my $ref = ref($part);
    if ($part->isa('PPI::Token::Quote') && !Pl::PExpr::TokenUtils::is_literal_text($part)) {
      # Interpolated, runtime-only class name → (p-string-concat ...).
      my $cl = $self->_parse_expression([$part]);
      $cl =~ s/^[ \t]+//;
      push @expr, $cl if defined $cl && length $cl;
    }
    elsif ($ref eq 'PPI::Structure::List') {
      for my $child ($part->schildren) {
        if ($child->isa('PPI::Statement::Expression')) {
          my ($l, $e) = $self->_classify_isa_parents([$child->schildren]);
          push @literal, @$l;
          push @expr,    @$e;
        }
        elsif ($child->isa('PPI::Token::Quote')) {
          my ($l, $e) = $self->_classify_isa_parents([$child]);
          push @literal, @$l;
          push @expr,    @$e;
        }
      }
    }
    else {
      # a qw, a quote that names no variable: the existing extractor.
      push @literal, $self->_extract_parent_classes([$part]);
    }
  }

  @literal = grep { defined $_ && $_ ne '' } @literal;
  return (\@literal, \@expr);
}

# Process 'use base' / 'use parent' - equivalent to push @ISA, ...
# Also sets up CLOS inheritance for MRO.
# Returns 0 when the argument list is COMPUTED (#7442, #6625): the parents are
# then not known here, and the caller's general `use MODULE LIST` road is what
# perl does -- the module's own import, in BEGIN, on the EVALUATED list
# (ir-spec 7.3).
sub _process_use_base {
  my ($self, $stmt, $perl_code, $module) = @_;

  # Flatten the import list in SOURCE ORDER, exactly as perl hands it to
  # parent.pm's `import` — `-norequire` is NOT special here, it is simply the
  # first element of that list.  Doing it in one pass is what makes the three
  # spellings agree (#1179): the qw() spelling used to reach @parents with the
  # flag still in it (`@ISA = (-norequire, Foo)`, and `->isa("-norequire")`
  # true), because only the two comma spellings had a flag test.
  my $literal = _literal_import_list($self->_use_import_arg_tokens($stmt)) // return 0;
  my @parents = @$literal;

  # parent.pm's own rule, verbatim:
  #     if ( @_ and $_[0] eq '-norequire' ) { shift @_ }
  # — the flag is honoured ONLY in first position.  `use parent qw(Foo
  # -norequire)` really does try to `require Foo.pm` in perl (probed), so a
  # later `-norequire` stays an ordinary (bogus) parent name, as perl leaves it.
  my $norequire = 0;   # 'use parent -norequire, ...' suppresses the implicit require
  if (@parents && $parents[0] eq '-norequire') {
    shift @parents;
    $norequire = 1;
  }

  @parents = grep { /\S/ } @parents;
  return 1 unless @parents;

  my $pkg = $self->environment->current_package;

  # Redefine CLOS class with parents for MRO
  my $qualify  = $self->_reader_pkg_differs;
  my $cl_class = $qualify ? $self->_qualified_clos_class($pkg)
                          : $self->_pkg_to_clos_class($pkg);
  # The CLOS superclass list names each parent ONCE: a repeated parent (`use
  # base qw(A A)`, `use parent -norequire, "A", "A"`) is a circularity CLOS
  # refuses at class finalization -- the program died where perl runs (#4040).
  # The class itself is no superclass either (`package S; use base "S"`:
  # base.pm warns and skips it; CLOS refused the self-reference outright).
  my %seen_parent = ($pkg => 1);
  my @class_parents = grep { !$seen_parent{$_}++ } @parents;
  my $parents_cl = $self->_clos_parent_names(\@class_parents);
  $self->environment->set_isa($pkg, \@parents);
  $self->_with_bucket('preamble', sub {
    $self->_emit(";; $perl_code");
    # Pre-declare each parent's PACKAGE: the parent is LOADED at the `use`
    # line's own source position, after this form (#6972, below), and the
    # defclass must READ now.  p-defpackage is idempotent, and CL allows a
    # forward-referenced superclass at evaluation time.
    for my $parent (@parents) {
      $self->_emit("(p-eval-always (p-defpackage "
                   . $self->_cl_pkg_designator($parent) . "))");
    }
    $self->_emit("(p-defclass $cl_class ($parents_cl) ())");
  });

  # Declare @ISA in declarations bucket, push parents at load time.  Both the
  # class above and @ISA here are QUALIFIED when this `use` sits after a
  # run-time `package X;` switch in a block (#3140): the forms are READ in the
  # enclosing section's package, so a bare `@ISA` was that package's and X
  # kept no parents.
  my $isa_sym = $qualify ? $self->_qualified_isa_symbol($pkg) : "\@ISA";
  $self->_with_bucket('declarations', sub {
    $self->_emit(global_decl_form($isa_sym, "(make-array 0 :adjustable t :fill-pointer 0)"));
  });
  # The push itself runs at BEGIN time, at the statement's OWN source position
  # (task #3860, RULED s528): base.pm / parent.pm run inside the `use`, so a
  # call that runs before the package section -- or a `use base` inside
  # `BEGIN { package X; ... }` -- sees the parents.  It was a RUN-time push, so
  # `MyX->new` above `package MyX; use base ...` found an empty @ISA.  The
  # `definitions` bucket is where a BEGIN block's p-BEGIN goes, interleaved by
  # source position with the sub definitions (Parser2's `sched => 1` route for
  # every Statement::Include) -- exactly what a user-written
  # `BEGIN { push @ISA, ... }` in its place gets.  A cached program run sees it
  # too: the script fasl is built under *pcl-fasl-build*, where p-BEGIN fires
  # at that fasl's load in source order (measured s528).
  #
  # `use base` SKIPS a parent the class already isa (#4040) -- base.pm's
  # `next if grep $_->isa($base), ($inheritor, @bases)` -- through the
  # ordinary `->isa` method call, as base.pm makes it (an overriding `isa` is
  # honoured).  Pushing one parent at a time makes `$inheritor->isa` cover the
  # parents this list already accepted, so the one test is base.pm's two.
  # parent.pm has no such test: `use parent -norequire, "A", "A"` pushes A
  # twice (probed 5.40.3).
  #
  # The implicit `require` of each parent (unless -norequire) runs right
  # before it, at the same position (#6972): `use lib 'lib'; use parent 'M';`
  # finds M through the `use lib` ABOVE it.  It stood in the preamble, ahead
  # of every `use` of the section.  p-require-parent is non-fatal (inline
  # same-file parents have no .pm).
  my $pkg_q = $pkg; $pkg_q =~ s/(["\\])/\\$1/g;
  $self->_with_bucket('definitions', sub {
    if (!$norequire) {
      $self->_emit("(p-eval-always (p-require-parent \"$_\"))") for @parents;
    }
    $self->_emit("(p-BEGIN");
    for my $p (@parents) {
      # base.pm's own warning for a class naming itself (the isa test then
      # skips it); unconditional in base.pm, not a `warnings` category.
      $self->_emit("  (p-warn (p-esc \"Class '$pkg_q' tried to inherit from itself\\\\n\"))")
        if $module eq 'base' && $p eq $pkg;
      my $push = "(p-push $isa_sym \"$p\")";
      $self->_emit($module eq 'base'
        ? "  (unless (p-true-p (p-method-call \"$pkg_q\" \"isa\" \"$p\")) $push)"
        : "  $push");
    }
    $self->_emit(")");
    $self->_emit("");
  });
  return 1;
}

# The import list of a `use` line when every argument is a LITERAL, flattened
# in source order -- the list perl builds and hands to the module's `import` --
# or undef when one argument is computed (a variable, a call, a constant, a
# slice, an operator).  An element is a text the compiler can read
# (TokenUtils::literal_value), a `-word`, or a parenthesised list of these.
# One reading for every spelling (#1179): a leading `-norequire` is an
# ordinary element whether PPI made it one Word, Operator + Word (`- norequire`)
# or a word of a qw().  A bareword WITHOUT the minus is computed: it is a call
# when it names a sub or a constant (`use base PARENT`, #6625), and only the
# expression compiler answers that.
sub _literal_import_list {
  my (@run) = @_;
  my @out;
  for my $slot (Pl::PExpr::TokenUtils::operand_slots(@run)) {
    my @t = @$slot;
    my $minus = @t == 2 && $t[0]->isa('PPI::Token::Operator') && $t[0]->content eq '-';
    shift @t if $minus;
    return undef if @t != 1;
    my $t = $t[0];
    if ($t->isa('PPI::Token::Word')) {
      my $w = ($minus ? '-' : '') . $t->content;
      return undef if $w !~ /\A-[^\W\d]\w*\z/;
      push @out, $w;
    }
    elsif ($minus) { return undef }
    elsif ($t->isa('PPI::Structure::List')) {
      my @in = map { $_->isa('PPI::Statement') ? $_->schildren : $_ } $t->schildren;
      my $l = _literal_import_list(@in) // return undef;
      push @out, @$l;
    }
    elsif (Pl::PExpr::TokenUtils::is_literal_text($t)) {
      push @out, Pl::PExpr::TokenUtils::literal_value($t);
    }
    else { return undef }
  }
  return \@out;
}

# Extract parent class names from an @ISA initializer expression
# Handles: qw(Parent1 Parent2), ('Parent1', 'Parent2'), ("Parent")
sub _extract_parent_classes {
  my ($self, $parts) = @_;
  my @parents;

  for my $part (@$parts) {
    my $ref = ref($part);

    if ($part->isa('PPI::Token::Quote') || $part->isa('PPI::Token::QuoteLike')) {
      my @v = Pl::PExpr::TokenUtils::literal_value($part);
      push @parents, @v;
      _announce_computed_parent($part) if !@v && !$part->isa('PPI::Token::QuoteLike::Words');
    }
    elsif ($ref eq 'PPI::Structure::List') {
      # (list) - recurse into children
      for my $child ($part->schildren) {
        if ($child->isa('PPI::Statement::Expression')) {
          push @parents, $self->_extract_parent_classes([$child->schildren]);
        }
        elsif ($child->isa('PPI::Token::Quote')) {
          push @parents, $self->_extract_parent_classes([$child]);
        }
      }
    }
  }

  return grep { defined $_ && $_ ne '' } @parents;
}

# A class name computed at run time in a `use parent' / `use base' list: the
# compile-time reader has no name to give (rule 12: it says so).
sub _announce_computed_parent {
  my ($t) = @_;
  my $loc = $t->location || ['?'];
  print STDERR "PCL: the parent class " . $t->content . " is computed at run time and not read at line $loc->[0]\n";
}

# ── THE STATEMENT-MODIFIER FAMILY (task #464) ────────────────────────────────
# `EXPR if COND` is the same construct whatever STATEMENT CLASS carries it, so
# the two halves of handling one live here, in one copy each: SPLIT the trailing
# modifier off a token run, and WRAP an already-lowered form in it.
#
# They exist because the split used to live INSIDE
# _process_expression_statement, while every per-class handler that slices its
# statement's tokens by position (`require` + everything after it; `local(LHS)
# = ` + everything after the `=`) handed the modifier straight to
# _parse_expression.  The expression parser then had a bare `if` Word with no
# operator around it and answered "Bug. Fell through. Missing case: [" — the
# WHOLE statement dropped, silently in module mode:
#     require $m if delete $INC{$m};              (Sub::Uplevel)
#     require $file unless $INC{$file};           (Test2::API::Context)
#     local($\, $,) = (undef, '') if $\ || $,;    (Test2::Formatter::TAP)
# while `require $m;`, `require Foo if COND;` (the BAREWORD spelling, which had
# its own copy in _include_statement_modifier) and `local $x = V if COND;` (the
# single-variable branch, which had this splitter) all worked.

# Split a trailing statement modifier off a token run.  Truncates @$parts to the
# part BEFORE the modifier and returns ($modifier, \@cond_parts); ('', []) when
# there is none.  A bare modifier Word can only be the statement modifier in the
# runs this is called on (ternaries use `?:`, hash keys live inside a Subscript,
# a compound `if (…) {…}` is a different PPI statement class), so the FIRST one
# ends the expression.
#
# $accept is the set of modifier words the CALLER can lower, and a modifier
# outside it reads as "no modifier" — the run stays whole and the caller behaves
# exactly as it did before.  That is not laziness: `local $x = 5 for (1,2)`
# localizes and RESTORES once per iteration (probed 5.40.3 — the value does not
# survive the statement), which the open-let shape `local` compiles to cannot
# express, so stripping the `for` there would turn a loud drop into a silent
# wrong.  Default: if/unless only.
sub _split_trailing_modifier {
  my ($self, $parts, $accept) = @_;
  $accept ||= { if => 1, unless => 1 };
  for my $i (0 .. $#$parts) {
    my $p = $parts->[$i];
    next unless ref($p) eq 'PPI::Token::Word';
    next unless Pl::PExpr::Config::is_statement_modifier_word($p);
    return ('', []) unless $accept->{ $p->content };
    my $mod  = $p->content;
    my @cond = @$parts[$i + 1 .. $#$parts];
    splice(@$parts, $i);
    return ($mod, \@cond);
  }
  return ('', []);
}

# All six modifier words — for a caller that can lower every one of them.
sub _all_statement_modifiers {
  return { map { $_ => 1 } qw(if unless while until for foreach) };
}

# Wrap an already-lowered statement form in its trailing statement modifier and
# return the CL text.  $expr_parts is the modifier-free token run when the
# caller has one; only the `do BLOCK while COND` post-test detection reads it,
# so a caller without a token run passes undef.
sub _wrap_statement_modifier {
  my ($self, $expr_cl, $modifier, $cond_parts, $stmt, $expr_parts) = @_;
  my @cond_parts = @$cond_parts;
  $expr_parts ||= [];

  # Unwrap PPI::Structure::Condition to get the inner expression children.
  # PPI wraps postfix-if conditions in Condition nodes: `if ($x > 1)` → Condition(...)
  if (@cond_parts == 1 && ref($cond_parts[0]) eq 'PPI::Structure::Condition') {
    @cond_parts = grep {
      ref($_) ne 'PPI::Token::Whitespace'
    } $cond_parts[0]->children;
  }

  # The dynamic-loop-exit licence (task #1022 half (b), narrowed by #1162): a
  # `for`/`while` MODIFIER is a real loop, and `f() for 1..3` with
  # `sub f { last }` exits it in perl.  Read off the UNTOUCHED token run (the
  # modifier's own expression and its condition), before either is lowered —
  # the same `:dyn t` key Parser2's block loops emit, the same predicate over
  # the same per-unit MAY-DYN-EXIT set, consumed by %p-loop-driver.
  my $dyn_arg = ($modifier =~ /^(?:for|foreach|while|until)$/
                 && Pl::Passes::enabled('dyn-loop-exit')
                 && Pl::PExpr::TokenUtils::may_dyn_exit(
                      [@$expr_parts, @cond_parts],
                      $self->environment->dyn_exit_subs))
              ? ' :dyn t' : '';

  # Generate appropriate control structure
  # Note: 'for' and 'foreach' modifiers use p-foreach (iterate over list),
  # not p-for (C-style for loop)
  my $cl_modifier = $modifier;
  if ($modifier eq 'for' || $modifier eq 'foreach') {
    $cl_modifier = 'foreach';
    # The list must be in LIST_CTX (= 1) so split() returns elements not count
    # An all-single-scalar list takes the `(vector …)` shape at every k, not
    # the run-time flattener — Parser.pm's _foreach_scalar_elements has the
    # rule.  Same decision as the block-form site in Parser2, one resolver.
    my @el = _foreach_scalar_elements(\@cond_parts);
    my $cond_cl;
    if (@el > 1) {
      # Each element run is lowered exactly once; the whole list never is.
      # Alias VERDICTS come off the untouched tokens BEFORE any lowering
      # (PExpr's cleanup mutates them), then map onto the lowered elements
      # by position — the sole-element rewrite, applied k times.
      my @hd = map { [ _foreach_alias_rewrite($_) ] } @el;
      my @forms;
      for my $i (0 .. $#el) {
        my $f = $self->_parse_expression($el[$i], $stmt, 1);
        $f =~ s/^[ \t]+// if defined $f;
        $f = _apply_alias_head($f, @{ $hd[$i] })
          // die "foreach alias: element head "
               . $hd[$i][0] . " not outermost in: $f\n"
          if @{ $hd[$i] };
        push @forms, $f;
      }
      $cond_cl = '(vector ' . join(' ', @forms) . ')';
    }
    else {
      $cond_cl = $self->_parse_expression(\@cond_parts, $stmt, 1);
      $cond_cl =~ s/^[ \t]+// if defined $cond_cl;
      # `$_ = "w" for ($h{k})` aliases the live element exactly as the block
      # form does — same rewrite, same helper (#263).
      $cond_cl = _apply_foreach_alias_rewrite($cond_cl, \@cond_parts);
      $cond_cl = "(vector $cond_cl)" if @el;
    }
    return "(p-foreach (\$_ $cond_cl)$dyn_arg $expr_cl)";
  }

  my $cond_cl = $self->_parse_expression(\@cond_parts, $stmt);
  # Strip leading indent BEFORE the ^\(p-... auto-defined regexes below,
  # which are anchored and would miss a space-prefixed cond.
  $cond_cl =~ s/^[ \t]+// if defined $cond_cl;
  # Apply Perl's auto-defined() insertion for while-modifier loops.
  # while ($x = readdir/each/readline/glob) terminates on undef, not on false.
  $cond_cl = $self->_auto_defined_cond($cond_cl) if $cl_modifier eq 'while';
  # `do BLOCK while/until COND` is a POST-test loop in Perl: BLOCK always
  # runs at least once and the condition is tested afterwards.  Detect the
  # `do { ... }` expression (Word 'do' + Structure::Block) and emit the
  # post-test macro instead of the pre-test p-while/p-until.
  if (($cl_modifier eq 'while' || $cl_modifier eq 'until')
      && @$expr_parts == 2
      && ref($expr_parts->[0]) eq 'PPI::Token::Word'
      && $expr_parts->[0]->content eq 'do'
      && ref($expr_parts->[1]) eq 'PPI::Structure::Block') {
    # `do BLOCK while COND` is not a loop in perl at all, so it takes no
    # dynamic-exit frame either.
    return "(p-do-$cl_modifier $cond_cl $expr_cl)";
  }
  return "(p-$cl_modifier $cond_cl$dyn_arg $expr_cl)";
}

# (v1's `local` statement machinery -- _process_local_declaration and its
# helpers, 1,300 lines of TEXT emission -- was DELETED in s533c: a `local`
# statement is lowered by Pl::Parser2::_lower_local as TREES, from
# Pl::Stmt::local_shape (parser program step 1d / C2 kind 1, task #3694).)
#
# What remains here is the BRIDGE for the blocks this layer still compiles
# statement by statement (a BEGIN / END / CHECK / INIT body, a declined
# embedded block): the owner's plan as text -- its opens left open and counted
# in _local_let_depth, closed at the block's end as before.
sub _local_via_v2 {
  my ($self, $stmt) = @_;
  my $owner = $self->{_v2_owner}
    or die "PCL internal: a `local` statement outside Pl::Parser2: " . $stmt->content . "\n";
  my ($lines, $opens) = $owner->local_stmt_text_for_v1($stmt);
  for my $l (@$lines) {
    $self->_emit($l);
  }
  $self->indent_level($self->indent_level + $opens);
  $self->{_local_let_depth} = ($self->{_local_let_depth} // 0) + $opens;
  $self->_emit("");
  return;
}

# Process state variable declaration with init guard
sub _process_state_declaration {
  my $self = shift;
  my $stmt = shift;
  my $parts = shift;
  my $perl_code = shift;

  # Find the variable name(s) and initializer
  my @vars;
  my $found_assign = 0;  # 1 = '=', 2 = '//='
  my $postfix_op   = '';  # '++' or '--' after variable (no '=')
  my @init_parts;

  for my $part (@$parts) {
    my $ref = ref($part);

    if ($ref eq 'PPI::Token::Word' && $part->content eq 'state') {
      next;  # Skip 'state' keyword
    }
    elsif ($ref eq 'PPI::Token::Symbol' && !$found_assign) {
      push @vars, $part->content;
    }
    elsif ($ref eq 'PPI::Structure::List' && !$found_assign) {
      # state ($t, $u) — extract symbols from the list
      push @vars, $self->_find_symbols_in_list($part);
    }
    elsif ($ref eq 'PPI::Token::Operator' && $part->content eq '=' && !$found_assign) {
      $found_assign = 1;
    }
    elsif ($ref eq 'PPI::Token::Operator' && $part->content eq '//=' && !$found_assign) {
      $found_assign = 2;  # defined-or-assign: same semantics as = for state vars
    }
    elsif ($ref eq 'PPI::Token::Operator' && $part->content =~ /^(\+\+|--)$/ && @vars && !$found_assign) {
      $postfix_op = $part->content; last;
    }
    elsif ($found_assign) {
      push @init_parts, $part;
    }
  }

  # Parse the initializer expression
  my $init_cl = 'nil';
  if (@init_parts) {
    $init_cl = $self->_parse_expression(\@init_parts, $stmt) // 'nil';
  }

  $self->_emit(";; $perl_code");

  # Generate init guard for each state variable, using the unique CL name.
  my $renames = $self->environment->state_var_renames // {};
  for my $var (@vars) {
    my $cl_var   = $renames->{$var} // $var;
    my $init_flag = "${cl_var}__init";
    my $sigil = substr($var, 0, 1);
    $self->_emit("(unless $init_flag");
    $self->indent_level($self->indent_level + 1);
    if ($sigil eq '$') {
      # Use box-set so tied init values call FETCH instead of copying the proxy
      $self->_emit("(box-set $cl_var $init_cl)");
    } elsif ($sigil eq '@') {
      # Array: only initialize if there's an explicit init expression
      # Force list context so qw(...) and other list exprs return all elements.
      $self->_emit("(p-array-= $cl_var (let ((*wantarray* t)) (list $init_cl)))") if @init_parts;
    } elsif ($sigil eq '%') {
      # Hash: only initialize if there's an explicit init expression
      $self->_emit("(p-hash-= $cl_var (let ((*wantarray* t)) $init_cl))") if @init_parts;
    }
    $self->_emit("(setf $init_flag t))");
    $self->indent_level($self->indent_level - 1);
  }

  # Emit post-increment/decrement when no initializer (state $z++)
  if ($postfix_op && !$found_assign) {
    my $cl_op = ($postfix_op eq '++') ? 'p-post++' : 'p-post--';
    for my $var (@vars) {
      my $cl_var = $renames->{$var} // $var;
      $self->_emit("($cl_op $cl_var)");
    }
  }

  # The value of a `state $x = EXPR` expression is the CURRENT value of $x
  # (not the init-guard result), so emit the variable as the trailing form for
  # tail/expression position (map/grep block, implicit sub return). Single
  # scalar/array/hash declarations only; list forms left as-is.
  if (!$postfix_op && @vars == 1) {
    my $cl_var = $renames->{$vars[0]} // $vars[0];
    $self->_emit($cl_var);
  }

  $self->_emit("");
}


# Process compound statement (if/while/for/bare block)
sub _process_compound_statement {
  my $self = shift;
  my $stmt = shift;

  # Get the first keyword to determine statement type
  # Also detect any label (LABEL:) before the keyword
  my $first_word;
  my $first_block;
  my $label;
  for my $child ($stmt->children) {
    my $ref = ref($child);
    if ($ref eq 'PPI::Token::Label') {
      # Label like "OUTER:" - extract just the name
      $label = $child->content;
      $label =~ s/:$//;  # Remove trailing colon
    }
    elsif ($ref eq 'PPI::Token::Word') {
      $first_word = $child->content;
      last;
    }
    elsif ($ref eq 'PPI::Structure::Block' && !$first_block) {
      $first_block = $child;
      last;  # Found the block - don't scan further (avoid picking up 'continue' as first_word)
    }
  }

  if (!$first_word && $first_block) {
    # Bare block: { ... } possibly with continue { ... }
    # Scan remaining children for continue block (when PPI keeps it as child)
    my $continue_block;
    my $found_continue = 0;
    for my $child ($stmt->children) {
      my $ref = ref($child);
      if ($ref eq 'PPI::Token::Word' && $child->content eq 'continue') {
        $found_continue = 1;
      }
      elsif ($ref eq 'PPI::Structure::Block' && $found_continue) {
        $continue_block = $child;
        last;
      }
    }
    $self->_process_bare_block($first_block, $label, $continue_block);
  }
  elsif (!$first_word) {
    if ($label) {
      # Standalone label statement: LABEL: → emit as tagbody tag.
      # The ;; pcl-label sentinel lets _wrap_runtime_labels distinguish
      # real generated labels from ":word" patterns inside string literals.
      $self->_emit(':' . cl_sym($label) . "  ;; pcl-label");
    } else {
      # Neither block nor keyword found - emit as comment
      my $perl_code = $stmt->content;
      $perl_code =~ s/\n/ /g;
      $self->_emit(";; COMPOUND (unknown) not handled: $perl_code");
      $self->_emit("");
    }
  }
  elsif ($first_word eq 'if' || $first_word eq 'unless') {
    $self->_process_if_statement($stmt, $first_word);
  }
  elsif ($first_word eq 'while' || $first_word eq 'until') {
    $self->_process_while_statement($stmt, $first_word, $label);
  }
  elsif ($first_word eq 'for' || $first_word eq 'foreach') {
    $self->_process_for_statement($stmt, $first_word, $label);
  }
  else {
    # Unknown compound - emit as comment
    my $perl_code = $stmt->content;
    $perl_code =~ s/\n/ /g;
    $self->_emit(";; COMPOUND ($first_word) not yet implemented:");
    $self->_emit(";; $perl_code");
    $self->_emit("");
  }
}


# Process a bare block: { ... } possibly with continue { ... }
sub _process_bare_block {
  my $self  = shift;
  my $block = shift;
  my $label = shift;  # Optional label (e.g., TEST1: { ... })
  my $continue_block = shift;  # Optional continue block

  $self->_emit(";; { ... }");

  # Wrap in *package* save/restore so that any (in-package ...) calls inside
  # the block don't leak *package* to subsequent top-level forms after the block.
  # This is a no-op when no package changes happen inside.
  $self->_emit("(let ((*package* *package*))");
  $self->indent_level($self->indent_level + 1);

  # Wrap the entire bare block in a let for any my-declarations inside it.
  # Each bare block is its own lexical scope in Perl, so inner my-vars must
  # NOT be hoisted to the enclosing sub's let (see _find_all_declarations which
  # now stops recursing at Block boundaries).
  $self->_with_declarations($block, sub {

  # Save current section so that package changes inside the block don't
  # permanently redirect subsequent code (including after-block statements)
  # to a different CL package section. The closers and post-block code
  # must go to the same section as the block opening.
  my $saved_section = $self->_cur_section;
  # Save the transpile-time package stack so __PACKAGE__ and variable name
  # generation see the correct package after the block exits.
  my $saved_pkg_stack = [@{$self->environment->package_stack}];

  if ($label) {
    # Labeled bare block: use (block LABEL ...)
    # In Perl, a bare block is a single-iteration loop - last/next/redo all work.
    # With continue: wrap tagbody in catch for labeled next, then run continue after
    $self->_emit('(block ' . cl_sym($label));
    $self->indent_level($self->indent_level + 1);
    # Wrap contents in LAST-LABEL catch so p-last-dynamic can throw to exit the block.
    # Mirrors how p-next/p-redo use throw for dynamic (cross-function) labeled exits.
    # e.g. Test::More's skip() calls (last SKIP) from inside a called function.
    $self->_emit("(catch (pcl::%pcl-loop-tag \"LAST\" '" . cl_sym($label) . ")");
    $self->indent_level($self->indent_level + 1);
    # Always wrap tagbody in NEXT-LABEL catch so that (p-next LABEL) works even
    # without a continue block.  When next LABEL is thrown from an inner function
    # (e.g. eval { next $label }), the throw lands here; when there is a continue
    # block it runs after the catch returns, just as in the continue case.
    $self->_emit("(catch (pcl::%pcl-loop-tag \"NEXT\" '" . cl_sym($label) . ")");
    $self->indent_level($self->indent_level + 1);
    $self->_emit("(tagbody");
    $self->indent_level($self->indent_level + 1);
    $self->_emit(":redo");
    # Use pcl:: prefix to match the package used by p-redo macro's throw
    $self->_emit("(catch (pcl::%pcl-loop-tag \"REDO\" '" . cl_sym($label) . ")");
    $self->indent_level($self->indent_level + 1);
    $self->_emit("(progn");
    $self->indent_level($self->indent_level + 1);
    $self->_block_depth($self->_block_depth + 1);
    $self->_process_block($block);
    $self->_block_depth($self->_block_depth - 1);
    $self->_cur_section($saved_section);
    $self->environment->package_stack($saved_pkg_stack);
    $self->_emit("(go :next)))");  # close progn + catch'REDO + tagbody... no:
    # Actually: close progn ), close catch ), NOT tagbody
    $self->indent_level($self->indent_level - 2);
    # Back to tagbody content level
    $self->_emit("(go :redo)");
    $self->_emit(":next)");  # close tagbody
    $self->indent_level($self->indent_level - 1);
    $self->_emit(")");  # close catch for NEXT
    $self->indent_level($self->indent_level - 1);
    if ($continue_block) {
      $self->_emit("(progn");
      $self->indent_level($self->indent_level + 1);
      $self->_process_block($continue_block);
      $self->indent_level($self->indent_level - 1);
      $self->_emit(")");
    }
    $self->_emit(")");  # close LAST-LABEL catch
    $self->indent_level($self->indent_level - 1);
    $self->indent_level($self->indent_level - 1);
    $self->_emit(")");
  } else {
    # Unlabeled bare block: (block nil (tagbody :redo ... :next))
    # Supports redo, next, last without labels
    # Continue block runs after tagbody (after next/normal exit, not after last)
    #
    # Tail position (task #64): tagbody always yields NIL, which dropped the
    # block's value — but Perl returns the last statement's value from a
    # loop-once bare block that is the sub's tail (`sub f { …; { @x } }`).
    # Capture it by bracketing the SAME statement emission in
    # (setf RET (progn …)) inside the tagbody and reading RET after the
    # block: `last` return-from's past the setf (RET stays nil), `redo`
    # re-runs and re-assigns, `next` jumps to :next skipping the assignment
    # — loop-once semantics unchanged.  Scoped to sub-tail without continue
    # (a continue-block tail keeps the old void shape) so void-position
    # emission is byte-identical.
    my $blk_ret;
    if ($self->environment->in_subroutine > 0
        && $self->environment->tail_position
        && !$continue_block) {
      $blk_ret = '--pcl-blk-ret--' . ($self->{_tail_ret_counter}++);
      $self->_emit("(let (($blk_ret nil))");
      $self->indent_level($self->indent_level + 1);
    }
    $self->_emit("(block nil");
    $self->indent_level($self->indent_level + 1);
    $self->_emit("(tagbody :redo");
    $self->indent_level($self->indent_level + 1);
    if ($blk_ret) {
      $self->_emit("(setf $blk_ret (progn");
      $self->indent_level($self->indent_level + 1);
    }
    $self->_block_depth($self->_block_depth + 1);
    $self->_process_block($block);
    $self->_block_depth($self->_block_depth - 1);
    $self->_cur_section($saved_section);
    $self->environment->package_stack($saved_pkg_stack);
    if ($blk_ret) {
      $self->indent_level($self->indent_level - 1);
      $self->_emit("))");
    }
    $self->_emit(":next)");
    $self->indent_level($self->indent_level - 1);
    if ($continue_block) {
      $self->_emit("(progn");
      $self->indent_level($self->indent_level + 1);
      $self->_process_block($continue_block);
      $self->indent_level($self->indent_level - 1);
      $self->_emit(")");
    }
    $self->indent_level($self->indent_level - 1);
    $self->_emit(")");
    if ($blk_ret) {
      $self->_emit($blk_ret);
      $self->indent_level($self->indent_level - 1);
      $self->_emit(")");
    }
  }

  }); # end _with_declarations

  $self->indent_level($self->indent_level - 1);
  $self->_emit(")");  # close (let ((*package* *package*)) ...)
  $self->_emit("");
}


# Process if/elsif/else statement
# Build a source-echo comment for a compound statement, collapsing each
# top-level brace block to "{ ... }".  The block's inner statements get their
# own ";; ..." comments when we recurse into them, so echoing the whole body in
# the header comment just duplicates it (and produces an absurdly long line).
# Conditions/lists (PPI::Structure::Condition / ::List / ::For) are kept
# verbatim, so hash subscripts and string braces inside them survive intact.
sub _compound_comment {
  my ($self, $stmt) = @_;
  my $code = '';
  for my $child ($stmt->children) {
    if (ref($child) eq 'PPI::Structure::Block') {
      $code .= '{ ... }';
    }
    else {
      $code .= $child->content;
    }
  }
  $code =~ s/\n/ /g;
  return $code;
}

sub _process_if_statement {
  my $self     = shift;
  my $stmt     = shift;
  my $keyword  = shift;  # 'if' or 'unless'

  # Emit the original Perl as comment (body collapsed; see _compound_comment)
  my $perl_code = $self->_compound_comment($stmt);
  $self->_emit(";; $perl_code");

  # Collect the if/elsif/else chain and conditions for declaration scanning
  my @clauses;  # Each: { type => 'if'|'elsif'|'else', cond => ..., block => ... }
  my @conditions;  # All condition elements for declaration scanning

  my $current_type;
  my $current_cond;

  for my $child ($stmt->children) {
    my $ref = ref($child);

    if ($ref eq 'PPI::Token::Word') {
      my $word = $child->content;
      if ($word eq 'if' || $word eq 'elsif' || $word eq 'unless') {
        $current_type = $word;
      }
      elsif ($word eq 'else') {
        $current_type = 'else';
      }
    }
    elsif ($ref eq 'PPI::Structure::Condition') {
      $current_cond = $child;
      push @conditions, $child;
    }
    elsif ($ref eq 'PPI::Structure::Block') {
      push @clauses, {
        type  => $current_type,
        cond  => $current_cond,
        block => $child,
      };
      $current_cond = undef;
    }
  }

  # Use common helper to wrap with declarations
  $self->_with_declarations(\@conditions, sub {
    $self->_generate_if_clauses(\@clauses);
  });

  $self->_emit("");
}


# Generate CL for if/elsif/else chain
sub _generate_if_clauses {
  my $self    = shift;
  my $clauses = shift;
  # $void: are this if/else's branches in void context?  Computed once on the
  # initial call from whether the if-statement itself is in value/tail position
  # (this same generator serves both a tail if-with-else, whose branches DO
  # propagate the caller's wantarray, and a non-tail/void if, whose branches must
  # NOT — else a branch's /g regex inherits list context).  Threaded through the
  # recursive elsif chain.
  my $void = shift;
  $void = ($self->environment->in_subroutine > 0
           && !$self->environment->tail_position) ? 1 : 0
    unless defined $void;

  return unless @$clauses;

  my $first = $clauses->[0];
  my $rest  = [@$clauses[1 .. $#$clauses]];

  # Generate condition
  my $cond_cl = $self->_parse_condition($first->{cond});

  # Emit comment for this clause
  my $cond_perl = $first->{cond} ? $first->{cond}->content : "";
  $cond_perl =~ s/^\s*\(\s*//;  # Remove leading paren
  $cond_perl =~ s/\s*\)\s*$//;  # Remove trailing paren
  $cond_perl =~ s/\n/\n;; /g;   # Add ;; to continuation lines
  $self->_emit(";; $first->{type} ($cond_perl)");

  # Handle 'unless' by negating
  if ($first->{type} eq 'unless') {
    $cond_cl = "(p-not $cond_cl)";
  }

  $self->_emit("(p-if $cond_cl");
  $self->indent_level($self->indent_level + 1);

  # Then block
  $self->_emit("(progn");
  $self->indent_level($self->indent_level + 1);
  $self->_with_declarations($first->{block}, sub {
    $self->_process_block($first->{block}, $void);
  });
  $self->indent_level($self->indent_level - 1);
  $self->_emit(")");

  # Else/elsif part
  if (@$rest) {
    my $next = $rest->[0];
    if ($next->{type} eq 'else') {
      # Simple else
      $self->_emit(";; else");
      $self->_emit("(progn");
      $self->indent_level($self->indent_level + 1);
      $self->_with_declarations($next->{block}, sub {
        $self->_process_block($next->{block}, $void);
      });
      $self->indent_level($self->indent_level - 1);
      $self->_emit(")");
    }
    else {
      # elsif - recursive
      $self->_generate_if_clauses($rest, $void);
    }
  }
  else {
    # No else clause - emit nil
    $self->_emit("nil");
  }

  $self->indent_level($self->indent_level - 1);
  $self->_emit(")");
}


# ── Bare-if implicit return (B1) ─────────────────────────────────────────────
#
# Perl rule: the last expression *evaluated* is the return value of a sub.
# For `if (COND) { BODY }` with no else and COND false, COND itself is the
# last thing evaluated, so COND is returned (not undef).
#
# Fix: when the last statement of a sub block is an if/unless without else
# (block-form or postfix), save the condition into a fresh CL variable, and
# return that variable after the if form.

# Returns a fresh CL symbol name for the if-return let binding.
sub _fresh_ret_var {
  my $self = shift;
  $self->{_tail_ret_counter} //= 0;
  return '--pcl-if-ret--' . $self->{_tail_ret_counter}++;
}

# True if $stmt is a compound if/unless statement WITHOUT a final else.
sub _is_if_without_else {
  my ($self, $stmt) = @_;
  return 0 unless ref($stmt) eq 'PPI::Statement::Compound';
  my ($first_word, $has_else);
  for my $child ($stmt->children) {
    next if ref($child) eq 'PPI::Token::Whitespace';
    if (ref($child) eq 'PPI::Token::Word') {
      my $w = $child->content;
      $first_word //= $w;
      $has_else = 1 if $w eq 'else';
    }
  }
  return 0 if $has_else;
  return ($first_word // '') eq 'if' || ($first_word // '') eq 'unless';
}

# True if $stmt is a postfix if/unless modifier (PPI::Statement with if/unless word).
sub _is_postfix_if_without_else {
  my ($self, $stmt) = @_;
  return 0 unless ref($stmt) eq 'PPI::Statement';
  for my $child ($stmt->children) {
    next if ref($child) eq 'PPI::Token::Whitespace';
    if (ref($child) eq 'PPI::Token::Word') {
      my $w = $child->content;
      return 1 if $w eq 'if' || $w eq 'unless';
    }
  }
  return 0;
}

# Process a single statement in tail position.
# Wraps its result in (setf ret_var ...) so the outer let captures the value.
sub _process_tail_stmt {
  my ($self, $stmt, $ret_var) = @_;

  # Block-form if/unless without else: recurse with same ret_var (no new let)
  if ($self->_is_if_without_else($stmt)) {
    $self->_process_if_tail($stmt, $ret_var);
    return;
  }

  # Postfix if/unless: emit tail form
  if ($self->_is_postfix_if_without_else($stmt)) {
    my $perl_code = $stmt->content;
    $perl_code =~ s/;\s*$//;
    $perl_code =~ s/\n/ /g;
    my @parts = grep {
      my $r = ref($_);
      $r ne 'PPI::Token::Whitespace'
        && $r ne 'PPI::Token::Comment'
        && !($r eq 'PPI::Token::Structure' && $_->content eq ';')
    } $stmt->children;

    my ($modifier_idx, $modifier);
    for my $i (0 .. $#parts) {
      if (ref($parts[$i]) eq 'PPI::Token::Word') {
        my $w = $parts[$i]->content;
        if ($w eq 'if' || $w eq 'unless') {
          $modifier_idx = $i;
          $modifier = $w;
          last;
        }
      }
    }

    if (defined $modifier_idx && $modifier_idx > 0) {
      my @expr_parts = @parts[0 .. $modifier_idx - 1];
      my @cond_parts = @parts[$modifier_idx + 1 .. $#parts];

      if (@cond_parts == 1 && ref($cond_parts[0]) eq 'PPI::Structure::Condition') {
        @cond_parts = grep { ref($_) ne 'PPI::Token::Whitespace' } $cond_parts[0]->children;
      }

      my $expr_cl = $self->_parse_expression(\@expr_parts, $stmt);
      my $cond_cl = $self->_parse_expression(\@cond_parts, $stmt);
      # Drop inline-leading indent so the (setf ...) operands sit flush.
      $expr_cl =~ s/^[ \t]+// if defined $expr_cl;
      $cond_cl =~ s/^[ \t]+// if defined $cond_cl;

      $self->_emit(";; $perl_code");
      if ($modifier eq 'if') {
        $self->_emit("(p-if (setf $ret_var $cond_cl)");
        $self->indent_level($self->indent_level + 1);
        $self->_emit("(setf $ret_var $expr_cl)");
        $self->_emit("nil)");
        $self->indent_level($self->indent_level - 1);
      } else {  # unless
        $self->_emit("(p-unless (setf $ret_var $cond_cl)");
        $self->indent_level($self->indent_level + 1);
        $self->_emit("(setf $ret_var $expr_cl))");
        $self->indent_level($self->indent_level - 1);
      }
      $self->_emit("");
      return;
    }
    # Fall through to normal emit if we couldn't parse the modifier
  }

  # Simple expression statement: wrap result with setf
  if (ref($stmt) eq 'PPI::Statement' || ref($stmt) eq 'PPI::Statement::Expression') {
    my $perl_code = $stmt->content;
    $perl_code =~ s/;\s*$//;
    $perl_code =~ s/\n/ /g;
    my @parts = grep {
      my $r = ref($_);
      $r ne 'PPI::Token::Whitespace'
        && $r ne 'PPI::Token::Comment'
        && !($r eq 'PPI::Token::Structure' && $_->content eq ';')
    } $stmt->children;
    # A trailing for/foreach/while/until modifier (`EXPR foreach LIST`) makes
    # this a loop, not a value: its result in Perl is the empty list.  Don't try
    # to wrap it in (setf ret_var ...) — that fed the modifier tokens into the
    # value parser and fell through to the "Missing case" die.  Emit the loop via
    # the normal statement path and leave ret_var holding "" (empty).
    if (grep { ref($_) eq 'PPI::Token::Word'
               && $_->content =~ /^(?:for|foreach|while|until)$/ } @parts) {
      $self->_emit("(setf $ret_var \"\")");
      $self->_process_expression_statement($stmt);
      return;
    }
    if (@parts) {
      my $cl = $self->_parse_expression(\@parts, $stmt);
      $cl =~ s/^[ \t]+// if defined $cl;  # drop inline-leading indent (setf gap)
      $self->_emit(";; $perl_code");
      $self->_emit("(setf $ret_var $cl)") if defined $cl;
      $self->_emit("");
    }
    return;
  }

  # Everything else (variable decl, loops, etc.): emit normally.
  # ret_var holds the condition value from the outer if — best-effort.
  $self->_process_element($stmt);
}

# Generate CL for an if/elsif/else chain in tail position.
# Mirrors _generate_if_clauses but wraps the condition (and each branch's
# last expr) so that ret_var always holds the correct return value.
sub _generate_if_tail_clauses {
  my ($self, $clauses, $ret_var) = @_;
  return unless @$clauses;

  my $first = $clauses->[0];
  my $rest  = [@$clauses[1 .. $#$clauses]];

  my $cond_cl = $self->_parse_condition($first->{cond});

  my $cond_perl = $first->{cond} ? $first->{cond}->content : "";
  $cond_perl =~ s/^\s*\(\s*//;
  $cond_perl =~ s/\s*\)\s*$//;
  $cond_perl =~ s/\n/\n;; /g;
  $self->_emit(";; $first->{type} ($cond_perl)");

  # Wrap condition to save its Perl value.
  # For 'unless': save first, then negate for the p-if test.
  my $wrapped_cond;
  if ($first->{type} eq 'unless') {
    $wrapped_cond = "(progn (setf $ret_var $cond_cl) (p-not $ret_var))";
  } else {
    $wrapped_cond = "(setf $ret_var $cond_cl)";
  }

  $self->_emit("(p-if $wrapped_cond");
  $self->indent_level($self->indent_level + 1);

  # Then block
  $self->_emit("(progn");
  $self->indent_level($self->indent_level + 1);
  $self->_with_declarations($first->{block}, sub {
    $self->_process_block_in_tail_context($first->{block}, $ret_var);
  });
  $self->indent_level($self->indent_level - 1);
  $self->_emit(")");

  # Else/elsif
  if (@$rest) {
    my $next = $rest->[0];
    if ($next->{type} eq 'else') {
      $self->_emit(";; else");
      $self->_emit("(progn");
      $self->indent_level($self->indent_level + 1);
      $self->_with_declarations($next->{block}, sub {
        $self->_process_block_in_tail_context($next->{block}, $ret_var);
      });
      $self->indent_level($self->indent_level - 1);
      $self->_emit(")");
    } else {
      # elsif: recurse with same ret_var (no new let)
      $self->_generate_if_tail_clauses($rest, $ret_var);
    }
  } else {
    # No else: nil placeholder.  ret_var already holds the last cond value.
    $self->_emit("nil");
  }

  $self->indent_level($self->indent_level - 1);
  $self->_emit(")");
}

# Process a tail-position if/unless compound statement.
# Collects clauses (same as _process_if_statement) and calls
# _generate_if_tail_clauses — no new let is opened here.
sub _process_if_tail {
  my ($self, $stmt, $ret_var) = @_;

  my $perl_code = $stmt->content;
  $perl_code =~ s/\n/ /g;
  $self->_emit(";; $perl_code");

  my @clauses;
  my @conditions;
  my $current_type;
  my $current_cond;

  for my $child ($stmt->children) {
    my $ref = ref($child);
    if ($ref eq 'PPI::Token::Word') {
      my $w = $child->content;
      if ($w eq 'if' || $w eq 'elsif' || $w eq 'unless') {
        $current_type = $w;
      } elsif ($w eq 'else') {
        $current_type = 'else';
      }
    } elsif ($ref eq 'PPI::Structure::Condition') {
      $current_cond = $child;
      push @conditions, $child;
    } elsif ($ref eq 'PPI::Structure::Block') {
      push @clauses, {
        type  => $current_type,
        cond  => $current_cond,
        block => $child,
      };
      $current_cond = undef;
    }
  }

  $self->_with_declarations(\@conditions, sub {
    $self->_generate_if_tail_clauses(\@clauses, $ret_var);
  });

  $self->_emit("");
}

# Process a block's contents where the last statement contributes to ret_var.
# Mirrors _process_block but dispatches the last significant statement
# through _process_tail_stmt instead of _process_element.
sub _process_block_in_tail_context {
  my ($self, $block, $ret_var) = @_;

  # Isolate _pending_let_closes so that our flush at the end does not
  # accidentally close let forms opened by an enclosing _emit_scoped_block.
  # Mirrors the save/reset/restore done by _process_block.
  my $saved_pending = $self->{_pending_let_closes};
  $self->{_pending_let_closes} = [];

  $self->environment->push_scope();
  my $start_depth = $self->{_local_let_depth} // 0;

  my @sig      = $block->schildren;
  my $last_sig = @sig ? $sig[-1] : undef;

  my @children = $block->children;
  for my $i (0 .. $#children) {
    my $child = $children[$i];
    my $ref   = ref($child);
    next if $ref eq 'PPI::Token::Whitespace';
    next if $ref eq 'PPI::Token::Comment';

    # Fire the scoped-block hook before each significant statement.
    $self->{_stmt_pre_hook}->($self, $child) if $self->{_stmt_pre_hook};

    if (defined $last_sig && $child == $last_sig) {
      $self->_process_tail_stmt($child, $ret_var);
    } else {
      $self->_process_element($child);
    }
  }

  # Flush only the let closes opened within this block's scope.
  while (@{$self->{_pending_let_closes} // []}) {
    pop @{$self->{_pending_let_closes}};
    $self->indent_level($self->indent_level - 1);
    $self->_emit(")");
  }

  my $end_depth = $self->{_local_let_depth} // 0;
  while ($end_depth > $start_depth) {
    $self->indent_level($self->indent_level - 1);
    $self->_emit(")  ;; end local");
    $self->{_local_let_depth}--;
    $end_depth--;
  }

  $self->environment->pop_scope();

  # Restore the outer pending closes (from enclosing _emit_scoped_block).
  $self->{_pending_let_closes} = $saved_pending;
}

# ─────────────────────────────────────────────────────────────────────────────


# Process a block's contents
sub _process_block {
  my $self  = shift;
  my $block = shift;
  # $void_body: the block's value is discarded (a loop body — while/for/foreach
  # and continue blocks).  Such a block is NEVER in value/tail position, so its
  # last statement must NOT inherit the enclosing sub's wantarray (otherwise a
  # statement-level `m//g` in a loop body would run in list context — e.g.
  # Text::Balanced::_match_bracketed's tokenizer loop, which then never advances
  # pos() and hangs).  Defaults to false to preserve the value-position behavior
  # for sub bodies and other callers.
  my $void_body = shift;

  # Isolate _pending_let_closes so that inner _process_block calls (e.g.
  # for if/while/bare block bodies) cannot accidentally flush pending let
  # closes that belong to an enclosing _emit_scoped_block context.
  # Each _process_block call owns its own slice; the outer value is restored
  # after this call finishes (including after flushing any closes we opened).
  my $saved_pending_block     = $self->{_pending_let_closes};
  $self->{_pending_let_closes} = [];

  # Enter new scope for filehandles
  $self->environment->push_scope();

  # Track local let depth at block start
  my $start_depth = $self->{_local_let_depth} // 0;

  # ── Tail-if detection ─────────────────────────────────────────────────────
  # When the last significant statement of a sub block is an if/unless without
  # else (or a postfix if/unless), wrap the block in a let-binding that captures
  # the condition value.  This implements Perl's "last expression evaluated"
  # return semantics for bare-if.
  my ($tail_ret_var, $tail_last_sig, $tail_sig);
  if (!$void_body && $self->environment->in_subroutine > 0) {
    my @sig = $block->schildren;
    # Skip BEGIN/END/INIT/CHECK blocks — they produce no runtime code,
    # so the tail is the last *runtime* significant statement.
    my $last;
    for my $s (reverse @sig) {
      unless (ref($s) eq 'PPI::Statement::Scheduled') {
        $last = $s;
        last;
      }
    }
    if ($last) {
      $tail_sig = $last;  # track for tail_position context propagation
      if ($self->_is_if_without_else($last) || $self->_is_postfix_if_without_else($last)) {
        $tail_ret_var  = $self->_fresh_ret_var();
        $tail_last_sig = $last;
      }
    }
  }
  if ($tail_ret_var) {
    $self->_emit("(let (($tail_ret_var nil))");
    $self->indent_level($self->indent_level + 1);
  }
  # ─────────────────────────────────────────────────────────────────────────

  # Save/restore tail_position around child processing: the per-child loop sets
  # it explicitly (0 for non-tail), so without restoring, a value-position tail
  # child would leave tail_position=1 leaking into whatever the caller processes
  # next (e.g. the next top-level statement, making a void call wrongly propagate
  # the ambient wantarray).
  my $saved_tail_position = $self->environment->tail_position;

  my @children = $block->children;
  my %skip;

  # Hoist named sub definitions that are called BEFORE their definition in the block.
  # Perl compiles all named subs at compile time so they are callable anywhere in their
  # lexical scope.  In a let-bound block p-sub is emitted inline and evaluated
  # sequentially — calls to the sub BEFORE the p-sub form would use the forward stub
  # (returns nil).  Only hoist when actually needed (called before defined), to avoid
  # disturbing package context for subs already defined before their calls.
  # Only fires when _let_bound_vars is non-empty (otherwise subs already go to
  # declarations/definitions and are pre-hoisted).
  if (%{$self->lex_home->{_let_bound_vars} // {}}) {
    # First pass: find which sub names appear as word tokens before their FIRST definition.
    # Only the first definition of a sub is ever hoisted — later redefinitions stay in order
    # so that last-definition-wins semantics are preserved.
    my %words_seen;    # token content => 1 if seen in a non-sub statement
    my %sub_defined;   # sub_name => 1 once we've seen the first definition
    my %needs_hoist;   # child index => 1 for subs that need hoisting
    for my $i (0 .. $#children) {
      my $child = $children[$i];
      my $ref = ref($child);
      next if $ref eq 'PPI::Token::Whitespace' || $ref eq 'PPI::Token::Comment';
      if ($ref eq 'PPI::Statement::Sub') {
        my ($sub_name, $has_block) = ('', 0);
        for my $sc ($child->children) {
          my $scref = ref($sc);
          if ($scref eq 'PPI::Token::Word' && $sc->content ne 'sub'
              && $sc->content ne 'my' && $sc->content ne 'our' && $sc->content ne 'state') {
            $sub_name ||= $sc->content;
          }
          $has_block = 1 if $scref eq 'PPI::Structure::Block';
        }
        if ($sub_name && $has_block) {
          # Hoist only if: (a) called before this definition, and (b) no earlier definition
          if ($words_seen{$sub_name} && !$sub_defined{$sub_name}) {
            $needs_hoist{$i} = 1;
          }
          $sub_defined{$sub_name} = 1;
        }
      } else {
        # Record all word tokens as potential calls.
        #
        # ASK THE CLASS, NOT THE NAME (task #353).  `children` (unlike
        # `schildren`) yields INSIGNIFICANT tokens too, and the skips above
        # name only Whitespace and Comment — so a `PPI::Token::Pod` reached
        # here and `find` is a PPI::Node method, not a Token one.  It died,
        # the caller turned that into "Failed to extract prototypes from
        # <Module>" and cached undef, and EVERY prototype in a module with
        # top-level POD inside a let-bound block was silently unavailable to
        # the compiler (Unicode::UCD, six companion files).  A bare Word IS
        # its own call site; anything else here (Pod, __END__ separators)
        # contributes no words.  Same guard shape as
        # Parser2::_collect_named_subs.
        my $words = $child->isa('PPI::Node')
                    ? ($child->find('PPI::Token::Word') || [])
                    : ($child->isa('PPI::Token::Word') ? [$child] : []);
        for my $w (@$words) {
          $words_seen{$w->content} = 1;
        }
      }
    }
    # Second pass: hoist only subs that need it
    for my $i (sort { $a <=> $b } keys %needs_hoist) {
      $self->_process_element($children[$i]);
      $skip{$i} = 1;
    }
  }

  # Capture the bucket + start index of this block's emitted statements so we
  # can post-process any goto/label pairs that are direct siblings here into a
  # (tagbody …).  CL `go` needs a lexically-enclosing tagbody; labels emitted
  # as statement siblings (e.g. an intra-sub `LABEL:` jumped to by `goto LABEL`)
  # would otherwise have no tagbody.  Capturing here (around the child loop)
  # places the tagbody INSIDE any wrapping (let …) for declarations, so the tag
  # is reachable.  No-op unless a label sentinel is emitted as a direct sibling.
  my $lbl_sec    = $self->_cur_section;
  my $lbl_bucket = $self->_cur_bucket;
  my $lbl_start  = scalar @{$self->_sections->[$lbl_sec]{$lbl_bucket}};

  for my $i (0 .. $#children) {
    next if $skip{$i};
    my $child = $children[$i];
    my $ref = ref($child);
    next if $ref eq 'PPI::Token::Whitespace';
    next if $ref eq 'PPI::Token::Comment';

    # Fire the scoped-block hook (set by _emit_scoped_block) before each
    # significant statement.  The hook opens (let ...) for any 'my'
    # declarations associated with this statement's PPI object.
    $self->{_stmt_pre_hook}->($self, $child) if $self->{_stmt_pre_hook};

    # Intercept last significant child when tail-if is active
    if ($tail_ret_var && defined $tail_last_sig && $child == $tail_last_sig) {
      $self->_process_tail_stmt($child, $tail_ret_var);
      next;
    }

    # Set tail_position so gen_funcall/gen_methodcall propagate *wantarray*
    # instead of overriding it — allowing context to flow from the call site.
    # Non-tail statements are void, so set tail_position EXPLICITLY to 0 for them
    # (not merely leave it): otherwise a nested dynamic-context op like /g regex in
    # a non-tail statement inherits the sub's list wantarray.  $void_body (loop
    # bodies) forces every statement void.  tail_position now accurately reflects
    # "the current statement is in value/return position", which _generate_if_clauses
    # reads to decide whether its branches propagate context or are void.
    my $is_tail = !$void_body && defined $tail_sig && $child == $tail_sig;
    $self->environment->tail_position($is_tail ? 1 : 0);
    $self->_process_statement_at($child);
  }
  $self->environment->tail_position($saved_tail_position);

  # Wrap any goto/label pairs that are direct siblings in this block into a
  # (tagbody …).  Only when the block stayed in the same section/bucket and a
  # label sentinel was actually emitted (the helper no-ops otherwise).
  if ($self->_cur_section == $lbl_sec && $self->_cur_bucket eq $lbl_bucket) {
    my $arr = $self->_sections->[$lbl_sec]{$lbl_bucket};
    my $end = $#$arr;
    if ($end >= $lbl_start
        && grep { /^\s*:$LABEL_TOK\s*;; pcl-label/ }
               @{$arr}[$lbl_start .. $end]) {
      my @wrapped = _wrap_runtime_labels([ @{$arr}[$lbl_start .. $end] ]);
      splice @$arr, $lbl_start, ($end - $lbl_start + 1), @wrapped;
    }
  }

  # Flush let forms opened by _emit_scoped_block's hook (innermost first).
  # Must happen here, inside _process_block, so the closes land BEFORE any
  # tagbody/:next structure that $emit_body emits after _process_block returns.
  while (@{$self->{_pending_let_closes} // []}) {
    pop @{$self->{_pending_let_closes}};
    $self->indent_level($self->indent_level - 1);
    $self->_emit(")");
  }

  # Close any let forms opened by local declarations in this block
  my $end_depth = $self->{_local_let_depth} // 0;
  while ($end_depth > $start_depth) {
    $self->indent_level($self->indent_level - 1);
    $self->_emit(")  ;; end local");
    $self->{_local_let_depth}--;
    $end_depth--;
  }

  # Close the tail let (after local lets, so ret_var is the outermost form)
  if ($tail_ret_var) {
    $self->indent_level($self->indent_level - 1);
    $self->_emit("$tail_ret_var)");
  }

  # Leave scope - removes filehandles added in this block
  $self->environment->pop_scope();

  # Restore the outer _pending_let_closes (saved at the top of this call).
  $self->{_pending_let_closes} = $saved_pending_block;
}


# Parse a block as a named function for eval/sub blocks
# Returns the generated function name
# $params is arrayref: [] for eval/sub
# $is_anon_sub: 1 for sub{} anonymous subs (adds &rest %_args + @_ binding)
# $return_lambda: 1 = return a (lambda ...) CL string instead of emitting (defun ...)
# Note: grep/map/sort now use parse_block_to_cl_string with inline lambdas
sub parse_block_as_function {
  my $self          = shift;
  my $block         = shift;  # PPI::Structure::Block
  my $params        = shift // [];  # Parameter names
  my $is_anon_sub   = shift // 0;   # 1 = anonymous sub (receives call args via @_)
  my $return_lambda = shift // 0;   # 1 = return lambda string, don't emit defun
  my $loop_transparent = shift // 0; # 1 = wrap body in (progn ...) not (block nil ...)
                                     #     so unlabeled last/next/redo propagate to the
                                     #     enclosing loop (Perl do{} semantics)

  # Generate unique function name (used only for defun path)
  my $func_name = sprintf("--anon-block-%d--", ++$anon_block_counter);

  # For $return_lambda: redirect all _emit calls to a temp section so we
  # can collect the output as a string to return inline.
  my ($saved_sections, $saved_cur_section, $saved_cur_bucket, $saved_indent);
  if ($return_lambda) {
    $saved_sections    = $self->_sections;
    $saved_cur_section = $self->_cur_section;
    $saved_cur_bucket  = $self->_cur_bucket;
    $saved_indent      = $self->indent_level;
    $self->_sections([{
      pkg => '_lambda_', preamble => [], declarations => [], definitions => [], runtime => [],
    }]);
    $self->_cur_section(0);
    $self->_cur_bucket('runtime');
    $self->indent_level(0);
  }

  # For anonymous subs, detect state variables and wrap in outer let.
  # This mirrors the logic in _process_sub_statement for named subs.
  my %state_renames;
  my %anon_state_vars_set;
  if ($is_anon_sub && $block) {
    my @all_decls = @{$self->_find_all_declarations($block)};
    my %seen;
    my @state_vars = grep { !$seen{$_}++ }
                     map  { $_->{var} }
                     grep { $_->{type} eq 'state' } @all_decls;
    if (@state_vars) {
      %anon_state_vars_set = map { $_ => 1 } @state_vars;
      my @bindings;
      for my $var (@state_vars) {
        my ($sigil, $bare) = ($var =~ /^([\$\@\%])(.+)$/);
        $bare //= $var; $sigil //= '$';
        my $bare_slug = $bare; $bare_slug =~ s/[^a-zA-Z0-9]/_/g;
        my $unique = sprintf("%sstate__anon__%s__%d",
                             $sigil, $bare_slug, ++$state_var_counter);
        $state_renames{$var} = $unique;
        # Initialize to sigil-appropriate empty container
        my $init_val = $sigil eq '$' ? '(make-p-box nil)'
                     : $sigil eq '@' ? '(make-array 0 :adjustable t :fill-pointer 0)'
                     :                 '(make-hash-table :test (quote equal))';
        push @bindings, "($unique $init_val)";
        push @bindings, "(${unique}__init nil)";
      }
      $self->_emit("(let (" . join(" ", @bindings) . ")");
      $self->indent_level($self->indent_level + 1);
    }
  }

  # Anonymous subs accept arguments like named subs: (&rest %_args)
  # with @_ bound inside the body via p-flatten-args.
  my $params_cl = $is_anon_sub ? '&rest %_args' : join(' ', @$params);

  # Emit the function definition.  An anonymous sub is NAMED by its home
  # package (task #3492) -- the twin of Pl::Parser2::_anon_sub_named.
  my $anon_named = $is_anon_sub && $return_lambda;
  if ($anon_named) {
    my $home = ($self->environment && $self->environment->current_package)
               ? $self->environment->current_package : 'main';
    # ... and is a call frame where its body reads one (s539d, #233 item 3;
    # the ONE predicate is Pl::Parser2::anon_reads_frames).
    my $frame = ($block && Pl::Parser2::anon_reads_frames($block)) ? ' :frame' : '';
    $self->_emit("(p-anon-sub \"$home\"$frame");
  }
  if ($return_lambda) {
    $self->_emit("(lambda ($params_cl)");
  } else {
    $self->_emit("(defun $func_name ($params_cl)");
  }
  $self->indent_level($self->indent_level + 1);

  if ($is_anon_sub) {
    # The anon sub's HOME package (task #515) — the twin of
    # Pl::Parser2::_anon_home_pkg_binding, which carries the reasoning.  A
    # sub's home package is the package it was compiled in, and every
    # run-time "unqualified name → current package" rule reads
    # *pcl-current-package* (ir-spec §7.1); p-sub rebinds it per call for a
    # NAMED sub, and an anon lambda has no name to read one off.  This route
    # is reached only when the structural lowering declined the block, so the
    # two spellings must agree or the fix would be decline-shaped.
    my $home_pkg = ($self->environment && $self->environment->current_package)
                   ? $self->environment->current_package : 'main';
    $self->_emit("(let ((\@_ (p-flatten-args %_args))");
    $self->_emit("      (*pcl-current-package* \"$home_pkg\")");
    $self->_emit("      (*pcl-caller-wantarray* *wantarray*))");
    $self->indent_level($self->indent_level + 1);
    $self->_emit("(p-sub-frame");
    $self->indent_level($self->indent_level + 1);
  }

  # Perl block-scopes `package NAME;`: the switch reverts when the block
  # ends.  When the body contains a package statement, bind
  # *pcl-current-package* around the body so the runtime switch
  # (p-set-current-package) reverts on exit too — a let passes the block's
  # tail value through, unlike an appended restore form which would become
  # the do-block's value.  (PPI find returns 0, not undef, when empty.)
  my $bind_cur_pkg = $block && @{$block->find('PPI::Statement::Package') || []};
  if ($bind_cur_pkg) {
    $self->_emit("(let ((*pcl-current-package* *pcl-current-package*))");
    $self->indent_level($self->indent_level + 1);
  }

  # A do{} block is loop-transparent: wrap in (progn ...) so an unlabeled
  # last/next/redo (return-from nil / go :next / go :redo) escapes to the
  # ENCLOSING loop instead of being caught here.  A (block nil) would shadow
  # the loop's own block for the return-from-nil that `last` compiles to.
  # `return` still escapes (it throws :p-return, caught by the enclosing sub).
  $self->_emit($loop_transparent ? "(progn" : "(block nil");
  $self->indent_level($self->indent_level + 1);

  # Anon-sub void regime (like named subs): bind *wantarray* :void once around
  # the body; the tail restores *pcl-caller-wantarray* (bound in the let above).
  # do{}/eval{} blocks (is_anon_sub=0) are boundaries — they run in their OWN
  # caller context, so they keep the per-statement wraps (wa_void_active=0).
  if ($is_anon_sub) {
    $self->_emit("(let ((*wantarray* :void))");
    $self->indent_level($self->indent_level + 1);
  }

  # Enter new scope for filehandles; count as a subroutine so 'my'
  # declarations use the let-binding path, not eval-when+defvar.
  $self->environment->push_scope();
  $self->environment->in_subroutine($self->environment->in_subroutine + 1);

  # A bare `package NAME;` inside a do{}/eval{}/anon-sub body is block-scoped
  # in Perl: the switch reverts when the block ends.  Snapshot the package
  # stack and restore after processing so the switch cannot leak into code
  # after the block — and, because expression blocks are parsed repeatedly by
  # pre-passes, even into code BEFORE it (task #49: `do { package X8; 1 }`
  # made an unrelated earlier call emit as X8::pl-f5).
  my $saved_pkg_stack = [@{$self->environment->package_stack}];
  # The package this block's emitted text will be READ in — i.e. the enclosing
  # section's `in-package`.  A `package Foo;` INSIDE the block is only a
  # RUNTIME switch, so anything hoisted out of here (a `use`, whose import
  # target is *package*) must name its package explicitly once the two
  # diverge.  See the `:into` branch in _process_include_statement.
  local $self->{_seam_outer_pkg} = $saved_pkg_stack->[-1];
  # Bump _block_depth so a named sub defined after the inline switch gets a
  # fully-qualified p-sub name (the emitted form is read in the ENCLOSING
  # section's CL package, where a bare name would intern) — matching the
  # XD::pl-mk qualification its call sites get.  Gated on $bind_cur_pkg so
  # blocks without a package statement emit byte-identically to before.
  $self->_block_depth($self->_block_depth + 1) if $bind_cur_pkg;

  # Wrap body in let for any 'my' declarations, then process contents.
  # For anon subs with state vars, set the rename map so _process_state_declaration
  # uses the unique CL names, and set _current_state_vars so it triggers.
  {
    local $self->environment->{wa_void_active} = $is_anon_sub ? 1 : 0;
    local $self->{_current_state_vars} = \%anon_state_vars_set;
    my $saved_renames = $self->environment->state_var_renames;
    if (%state_renames) {
      # Merge with existing renames (parent closure renames must still apply)
      my %merged = (%{$saved_renames // {}}, %state_renames);
      $self->environment->state_var_renames(\%merged);
    }
    $self->_with_declarations($block, sub {
      $self->_process_block($block);
    }, 1);  # is_sub_body=1: enable two-phase scoped block
    $self->environment->state_var_renames($saved_renames);
  }

  $self->environment->in_subroutine($self->environment->in_subroutine - 1);

  # Leave scope - removes filehandles added in this block
  $self->environment->pop_scope();
  # Revert any inline `package NAME;` switch made inside the block (see above)
  $self->_block_depth($self->_block_depth - 1) if $bind_cur_pkg;
  $self->environment->package_stack($saved_pkg_stack);

  if ($is_anon_sub) {
    $self->indent_level($self->indent_level - 1);
    $self->_emit(")");  # close (let ((*wantarray* :void)))
  }

  $self->indent_level($self->indent_level - 1);
  $self->_emit(")");  # close block nil

  if ($bind_cur_pkg) {
    $self->indent_level($self->indent_level - 1);
    $self->_emit(")");  # close (let ((*pcl-current-package* ...)))
  }

  if ($is_anon_sub) {
    $self->indent_level($self->indent_level - 1);
    $self->_emit(")");  # close p-sub-frame
    $self->indent_level($self->indent_level - 1);
    $self->_emit(")");  # close let @_
  }

  $self->indent_level($self->indent_level - 1);
  $self->_emit(")");  # close defun/lambda
  $self->_emit(")") if $anon_named;  # close p-anon-sub

  # Close outer state let if we opened one
  if (%state_renames) {
    $self->indent_level($self->indent_level - 1);
    $self->_emit(")");  # close state let
  }

  if ($return_lambda) {
    # Collect all emitted lines from temp section and return as lambda string.
    # Definitions (BEGIN blocks) and declarations (our $var defvars) are hoisted
    # to the real buckets rather than inlined — otherwise (eval-when ...) ends up
    # as the first argument to p-funcall-ref, making NIL the function ref.
    # The PREAMBLE is hoisted too (#4521): `do { package X; use parent ... }`
    # writes `use parent`'s package / CLOS-class forms there, and inlined
    # ahead of the `(lambda ...)` they became ARGUMENTS of its `funcall`
    # (`The function NIL is undefined` -- the value of p-eval-always).  They
    # are compile-phase forms, which is what a section's preamble holds; the
    # seam's capture (capture_v1) drains a preamble into its decls the same way.
    my $temp = $self->_sections->[0];
    my @hoisted_defs  = @{$temp->{definitions}};
    my @hoisted_decls = @{$temp->{declarations}};
    my @hoisted_pre   = @{$temp->{preamble}};
    my @lines = (
      @{$temp->{runtime}},
    );
    $self->_sections($saved_sections);
    $self->_cur_section($saved_cur_section);
    $self->_cur_bucket($saved_cur_bucket);
    $self->indent_level($saved_indent);
    # Re-emit hoisted definitions (BEGIN blocks, etc.) into the real sections.
    # Interleaving guard: since s253b a top-level sub body is emitted
    # incrementally into the `definitions` bucket.  If a do{}/eval{} block sits
    # in that sub (e.g. inside an elsif CONDITION) and contains a BEGIN, naively
    # appending the hoisted BEGIN to `definitions` drops it between the lines of
    # the in-progress form — landing a stray (p-BEGIN ...) between two p-if
    # branches and corrupting the macro call.  When the bucket currently being
    # emitted to IS `definitions`, DEFER the hoist into a pending buffer that
    # _process_children flushes once the current top-level statement is fully
    # emitted (so the BEGIN lands AFTER the enclosing sub, where the constants it
    # references — also in `definitions`, earlier in source — already exist).
    if (@hoisted_defs) {
      my $section = $self->_sections->[$self->_cur_section];
      # …but that DEFERRAL is a v1-only mechanism: it relies on
      # _process_children flushing the buffer once the enclosing top-level
      # statement is emitted, and under v2 this parser is only the expression
      # SEAM — nothing ever flushes it, so the hoist was silently DROPPED.
      # `do { package P; use M; … }` lost its `use` entirely that way: the
      # module never loaded and the only symptom was an undefined function at
      # run time.  The interleaving hazard does not exist under v2 either: the
      # seam runs with a FRESH scratch section that _lower_expr drains whole
      # (and an analysis-only parse throws away), so the plain push is both
      # correct and picked up by the existing drain.
      if ($self->_cur_bucket eq 'definitions' && !$self->{_v2_owner}) {
        push @{$self->{_pending_hoisted_defs} //= []}, @hoisted_defs;
      } else {
        push @{$section->{'definitions'}}, @hoisted_defs;
      }
    }
    # Re-emit hoisted declarations (our $var defvars, etc.) into the real sections
    if (@hoisted_decls) {
      my $section = $self->_sections->[$self->_cur_section];
      push @{$section->{'declarations'}}, @hoisted_decls;
    }
    if (@hoisted_pre) {
      my $section = $self->_sections->[$self->_cur_section];
      push @{$section->{'preamble'}}, @hoisted_pre;
    }
    return @lines ? join("\n", @lines) : "(lambda () nil)";
  }

  $self->_emit("");  # Blank line after function

  return $func_name;
}

# Parse a block and return its body as CL code string (for inline lambdas)
# Returns the CL code string for the block body
sub parse_block_to_cl_string {
  my $self     = shift;
  my $block    = shift;  # PPI::Structure::Block
  my $for_func = shift // '';  # 'map'/'grep'/'sort'/... — selects tail context

  # map { ... } evaluates its block in LIST context (so `..` is range, an @array
  # tail flattens, etc.).  grep/sort blocks stay scalar/boolean (their default).
  my $tail_wants_list = ($for_func eq 'map');

  # Boundary: the map/grep/sort macro rebinds *wantarray* (to list/scalar), so an
  # enclosing sub-body void regime does NOT reach here.  Clear wa_void_active so
  # the block's non-tail statements get their own per-statement :void wraps.
  local $self->environment->{wa_void_active} = 0;

  # Save current bucket state and indent; set up a fresh temp section
  my $saved_sections    = $self->_sections;
  my $saved_cur_section = $self->_cur_section;
  my $saved_cur_bucket  = $self->_cur_bucket;
  my $saved_indent      = $self->indent_level;
  my $saved_local_depth = $self->{_local_let_depth} // 0;

  $self->_sections([{
    pkg => '_temp_', preamble => [], declarations => [], definitions => [], runtime => [],
  }]);
  $self->_cur_section(0);
  $self->_cur_bucket('runtime');
  $self->indent_level(1);  # Start with some indent for readability

  # Enter new scope for filehandles
  $self->environment->push_scope();

  # A bare `package NAME;` inside this block is block-scoped in Perl.  Bump
  # _block_depth so the package statement emits INLINE — the top-level path
  # opens a new SECTION, whose lines this string collector silently drops
  # (`eval { package X; ... }` lost its entire body and became
  # `(p-eval-block nil)`).  Snapshot the package stack for the compile-time
  # revert; the runtime revert is the *package*/*pcl-current-package*
  # binding wrapped around the returned body below.  (PPI find returns 0,
  # not undef, when nothing matches.)
  my $has_pkg_stmt = @{$block->find('PPI::Statement::Package') || []};
  my $saved_pkg_stack = [@{$self->environment->package_stack}];
  # See parse_block_as_function: the package this block's text is READ in, so a
  # hoisted `use` can name its import target when an inline `package` diverges.
  local $self->{_seam_outer_pkg} = $saved_pkg_stack->[-1];
  $self->_block_depth($self->_block_depth + 1) if $has_pkg_stmt;

  # Per-iteration closure capture: if a `my` var declared in this block is
  # captured by a nested anon sub, wrap the body in a `let` of a fresh lexical
  # so each block invocation (the block is a (lambda ($_) ...) called once per
  # element) gets its own binding.  No-op for ordinary blocks.
  my $clo_scope = $self->_begin_block_closure_scope($block);

  # Find last significant child so we can set tail_position correctly.
  # This prevents the VOID_CTX wrap (in _process_expression_statement) from
  # incorrectly wrapping the lambda's return value in map/grep/sort blocks.
  my @sig = grep {
    my $r = ref($_);
    $r ne 'PPI::Token::Whitespace' && $r ne 'PPI::Token::Comment'
  } $block->children;
  my $last_sig = @sig ? $sig[-1] : undef;

  # Process block contents
  my $has_content = 0;
  for my $child ($block->children) {
    my $ref = ref($child);
    next if $ref eq 'PPI::Token::Whitespace';
    next if $ref eq 'PPI::Token::Comment';

    my $is_tail = defined $last_sig && $child == $last_sig;
    $self->environment->tail_position(1) if $is_tail;
    $self->environment->tail_wants_list(1) if $is_tail && $tail_wants_list;
    $self->_process_element($child);
    $self->environment->tail_position(0) if $is_tail;
    $self->environment->tail_wants_list(0) if $is_tail && $tail_wants_list;
    $has_content = 1;
  }

  # Close any local forms opened inside this block (e.g. local $h{key})
  # Same logic as _process_block, but emitting into the temp section.
  my $end_depth = $self->{_local_let_depth} // 0;
  while ($end_depth > $saved_local_depth) {
    $self->indent_level($self->indent_level - 1);
    $self->_emit(")");
    $self->{_local_let_depth}--;
    $end_depth--;
  }
  $self->{_local_let_depth} = $saved_local_depth;

  # Close the per-iteration closure-capture let (if one was opened).
  $self->_end_block_closure_scope($clo_scope);

  # Revert any `package NAME;` switch made inside the block (see above)
  $self->_block_depth($self->_block_depth - 1) if $has_pkg_stmt;
  $self->environment->package_stack($saved_pkg_stack);

  # Leave scope
  $self->environment->pop_scope();

  # Collect all lines from the temp section (assembled order)
  my $temp = $self->_sections->[0];
  my @body_lines = (
    @{$temp->{preamble}},
    @{$temp->{declarations}},
    @{$temp->{definitions}},
    @{$temp->{runtime}},
  );

  # Restore original state
  $self->_sections($saved_sections);
  $self->_cur_section($saved_cur_section);
  $self->_cur_bucket($saved_cur_bucket);
  $self->indent_level($saved_indent);

  # Return body as string (or "nil" if empty)
  if (@body_lines) {
    my $body = join("\n", @body_lines);
    # Runtime revert of an inline package switch: the body contains
    # (in-package X) + (p-set-current-package ...); bind both specials so
    # they restore at block exit while the tail value passes through the let.
    $body = "(let ((*package* *package*)\n"
          . "      (*pcl-current-package* *pcl-current-package*))\n"
          . "$body)"
      if $has_pkg_stmt;
    return $body;
  } else {
    return "nil";
  }
}

# Open a per-iteration closure-capture scope for a map/grep/sort block body.
# A `my` var declared in the block AND captured by a nested anonymous sub is
# renamed to a fresh, never-`defvar`'d lexical ($x__lex__N) and bound by a `let`
# wrapping the body.  The block compiles to a (lambda ($_) ...) called once per
# element, so the `let` mints a new box per element — giving Perl's per-iteration
# capture (`map { my $x=$_; sub {$x} } qw(a b c)` → "abc", not "ccc").
#
# This reproduces _with_declarations's rename, but emits the `let` directly into
# the temp-section string this path collects (the bucket-based _emit_scoped_block
# does not compose with that string collection).  Returns a state hashref for
# _end_block_closure_scope, or undef (strict no-op) when the block has no
# closure-captured block-local `my` — the overwhelmingly common case.
sub _begin_block_closure_scope {
  my ($self, $block) = @_;
  return undef unless ref($block) && $block->can('children');

  # Cheap gate: only blocks containing a nested `sub` can capture anything.
  my $captured = $self->_vars_referenced_in_closures($block);
  return undef unless %$captured;

  # Block-local `my` declarations (NOT those inside the nested sub — that path
  # is excluded by _find_all_declarations) that the closure actually captures.
  my %seen;
  my @vars = grep { !$seen{$_}++ }
             grep { $captured->{$_} }
             map  { $_->{var} }
             grep { $_->{type} eq 'my' }
             @{ $self->_find_all_declarations($block) };
  return undef unless @vars;

  my $env_renames = $self->environment->state_var_renames // {};
  my $clo = {
    saved_env       => { %$env_renames },
    saved_scope_new => $self->{_current_scope_new_renames},
    saved_scope_old => $self->{_current_scope_old_renames},
    saved_letbound  => $self->lex_home->{_let_bound_vars},
    saved_indent    => $self->indent_level,
  };

  my (%new_renames, @bindings);
  my %env = %$env_renames;
  for my $var (@vars) {
    my ($sigil, $bare) = ($var =~ /^([\$\@\%])(.+)$/);
    $sigil //= '$'; $bare //= $var;
    (my $slug = $bare) =~ s/[^a-zA-Z0-9]/_/g;
    my $uniq = sprintf('%s%s__lex__%d', $sigil, $slug, ++$lex_var_counter);
    $new_renames{$var} = $uniq;
    $env{$var}         = $uniq;
    push @bindings, "($uniq " . _let_init($sigil) . ")";
  }

  # state_var_renames → references + string interpolation emit the lexical name.
  # _current_scope_new_renames → _process_variable_statement takes the rename path
  #   (and skips _process_my_toplevel_declaration's defvar at top level).
  # _current_scope_old_renames → the RHS of `my $x = $x` sees the outer binding.
  # _let_bound_vars → the var is treated as lexical, not a package global.
  $self->environment->state_var_renames(\%env);
  $self->{_current_scope_new_renames} = { %{$clo->{saved_scope_new} // {}}, %new_renames };
  $self->{_current_scope_old_renames} = { %{$clo->{saved_scope_old} // {}},
                                          map { $_ => $clo->{saved_env}{$_} } @vars };
  $self->lex_home->{_let_bound_vars} = { %{$clo->{saved_letbound} // {}}, map { $_ => 1 } @vars };

  $self->_emit("(let (" . join(" ", @bindings) . ")");
  $self->indent_level($self->indent_level + 1);
  return $clo;
}

# Close the let opened by _begin_block_closure_scope and restore the rename maps.
sub _end_block_closure_scope {
  my ($self, $clo) = @_;
  return unless $clo;
  $self->indent_level($clo->{saved_indent});
  $self->_emit(")");
  $self->environment->state_var_renames($clo->{saved_env});
  $self->{_current_scope_new_renames} = $clo->{saved_scope_new};
  $self->{_current_scope_old_renames} = $clo->{saved_scope_old};
  $self->lex_home->{_let_bound_vars}            = $clo->{saved_letbound};
}


# Parse a block that contains hash key-value pairs: {key => val, ...}
# Used for map({key=>$_}, LIST) where the block is a hash constructor.
# Returns CL string: "(make-p-box (p-hash key val ...))"
sub parse_hash_block_to_cl_string {
  my $self  = shift;
  my $block = shift;  # PPI::Structure::Block

  my @raw = grep { ref($_) !~ /Whitespace|Comment/ } $block->children();
  if (@raw == 1 && $raw[0]->isa('PPI::Statement')) {
    @raw = grep { ref($_) !~ /Whitespace|Comment/ } $raw[0]->children();
  }

  my $result;
  eval {
    my $expr_o = $self->_expr_parser(\@raw);
    my $pair_ids = $expr_o->parse_list(\@raw);
    my ($top_node, $top_id) = $expr_o->make_node_insert('hash_init');
    for my $id (@$pair_ids) {
      $expr_o->add_child_to_node($top_id, $id);
    }
    my $gen = $self->_expr_generator($expr_o);
    $result = $gen->generate($top_id);
  };
  die $@ if $@ && $@ =~ /^PCL:/;
  return $result // '(make-p-box (p-hash))';
}

# task #78: CLForm twin of parse_hash_block_to_cl_string, for the v2
# embedded-block route (`map { {k=>$_} } …` bodies).  Same parse; the
# generation goes through gen_node_form so a converted emitter yields a
# structured form (unconverted children embed as raw atoms — the caller
# runs the embed-safety scan).  undef = decline (caller keeps v1's text).
sub parse_hash_block_to_cl_form {
  my ($self, $block) = @_;
  my @raw = grep { ref($_) !~ /Whitespace|Comment/ } $block->children();
  if (@raw == 1 && $raw[0]->isa('PPI::Statement')) {
    @raw = grep { ref($_) !~ /Whitespace|Comment/ } $raw[0]->children();
  }
  my $result;
  eval {
    my $expr_o = $self->_expr_parser(\@raw);
    my $pair_ids = $expr_o->parse_list(\@raw);
    my ($top_node, $top_id) = $expr_o->make_node_insert('hash_init');
    for my $id (@$pair_ids) {
      $expr_o->add_child_to_node($top_id, $id);
    }
    my $gen = $self->_expr_generator($expr_o);
    $result = $gen->gen_node_form($top_id);
  };
  die $@ if $@ && $@ =~ /^PCL:/;
  return $result;
}


# Find all variable declarations recursively in a PPI element
# Returns arrayref of { type => 'my'|'our'|..., var => '$x' }
sub _find_all_declarations {
  my $self = shift;
  my $elem = shift;
  my @decls;

  # Handle arrays of elements
  my @children;
  if (ref($elem) eq 'ARRAY') {
    @children = @$elem;
  } elsif (ref($elem) && $elem->can('children')) {
    @children = $elem->children;
  } else {
    return [];
  }

  my $pending_decl;
  for my $child (@children) {
    my $ref = ref($child);

    # Found a declarator keyword
    if ($ref eq 'PPI::Token::Word' && $child->content =~ /^(my|our|state|local)$/) {
      $pending_decl = $1;
    }
    # Found a variable after declarator
    elsif ($pending_decl && $ref eq 'PPI::Token::Symbol') {
      push @decls, { type => $pending_decl, var => $child->content };
      $pending_decl = undef;
    }
    # Found a list after declarator: my ($x, $y)
    elsif ($pending_decl && $ref eq 'PPI::Structure::List') {
      # Find all symbols inside the list
      my @list_vars = $self->_find_symbols_in_list($child);
      for my $var (@list_vars) {
        push @decls, { type => $pending_decl, var => $var };
      }
      $pending_decl = undef;
      # Don't recurse into this list - we already processed it
      next;
    }
    # Not a symbol or list after declarator - reset
    elsif ($pending_decl && $ref !~ /Whitespace/) {
      $pending_decl = undef;
    }

    # Recurse into nested elements, but NOT into:
    #   - Named sub definitions (PPI::Statement::Sub)
    #   - BEGIN/END/etc blocks (PPI::Statement::Scheduled)
    #   - Anonymous sub bodies: PPI::Structure::Block whose prev sibling is 'sub'
    #   - eval { } / do { } blocks: PPI::Structure::Block whose prev sibling is
    #     'eval' or 'do'.  Each becomes its own CL lambda scope — `my` vars
    #     inside are scoped to that block, so hoisting them to the enclosing let
    #     would (a) shadow outer vars of the same name and (b) leave the
    #     hoisted let open around the rest of the enclosing body (the do-block's
    #     own (let …) then double-binds and the outer one nests every following
    #     statement, breaking e.g. intra-sub goto/label tagbody wrapping).
    # For bare blocks (no prev non-whitespace sibling): recurse but only keep
    #   'state' declarations — 'my' vars in bare blocks are scoped to the block
    #   by _process_bare_block/_with_declarations and must NOT be hoisted to the
    #   enclosing sub level (would shadow same-name package globals outside).
    if ($ref && $child->can('children')
        && $ref ne 'PPI::Statement::Sub'
        && $ref ne 'PPI::Statement::Scheduled'
        && !($ref eq 'PPI::Structure::Block' && do {
               my $prev = $child->sprevious_sibling;
               _block_is_anon_sub_body($child)
                 || ($prev && ref($prev) eq 'PPI::Token::Word'
                     && ($prev->content eq 'eval' || $prev->content eq 'do'))
             })) {
      my $is_bare_block = $ref eq 'PPI::Structure::Block' && do {
        my $prev = $child->sprevious_sibling;
        !$prev;
      };
      my $inner = $self->_find_all_declarations($child);
      if ($is_bare_block) {
        push @decls, grep { $_->{type} eq 'state' } @$inner;
      } else {
        push @decls, @$inner;
      }
    }
  }

  return \@decls;
}

# Return true if the block contains any directly-nested named sub statements.
# Used by _process_sub_statement to decide whether to use defvar (global) vs
# let (lexical) for state variables: if inner named subs exist, they must be
# hoisted to the definitions bucket and need to access state vars globally.
sub _block_has_inner_named_subs {
  my ($self, $block) = @_;
  for my $child ($block->children) {
    next unless ref($child) eq 'PPI::Statement::Sub';
    for my $c ($child->children) {
      my $ref = ref($c);
      next if $ref eq 'PPI::Token::Whitespace';
      next if $ref eq 'PPI::Token::Word' && $c->content =~ /^(sub|my|our|state)$/;
      return 1 if $ref eq 'PPI::Token::Word';  # first non-reserved word = name
      last;
    }
  }
  return 0;
}

# Helper: find all symbol names in a list structure like ($x, $y, @z)
sub _find_symbols_in_list {
  my $self = shift;
  my $list = shift;
  my @vars;

  for my $child ($list->children) {
    my $ref = ref($child);
    if ($ref eq 'PPI::Token::Symbol') {
      push @vars, $child->content;
    }
    elsif ($ref && $child->can('children')) {
      push @vars, $self->_find_symbols_in_list($child);
    }
  }

  return @vars;
}

# Like _find_symbols_in_list but also includes undef placeholders.
# Used by local() to preserve undef skip slots in list assignment.
sub _find_symbols_and_undefs_in_list {
  my $self = shift;
  my $list = shift;
  my @vars;

  for my $child ($list->children) {
    my $ref = ref($child);
    if ($ref eq 'PPI::Token::Symbol' || $ref eq 'PPI::Token::Magic') {
      push @vars, $self->_transform_pkg_var($child->content);
    }
    elsif ($ref eq 'PPI::Token::Word' && $child->content eq 'undef') {
      push @vars, '(p-undef)';  # skip marker for p-list-=
    }
    elsif ($ref && $child->can('children')) {
      push @vars, $self->_find_symbols_and_undefs_in_list($child);
    }
  }

  return @vars;
}

# Return a hashref of all symbol names referenced inside any nested 'sub { }' blocks
# found within $elements. These are the variables "captured" by closures.
# Only direct PPI children's sub-blocks are searched; the caller intersects
# the result with _find_all_declarations to know which to rename.
sub _vars_referenced_in_closures {
  my ($self, $elements) = @_;
  my @elems = ref($elements) eq 'ARRAY' ? @$elements : ($elements);
  my %captured;
  for my $elem (@elems) {
    next unless ref($elem) && $elem->can('find');
    my $sub_kws = $elem->find(
      sub { $_[1]->isa('PPI::Token::Word') && $_[1]->content eq 'sub' }
    ) || [];   # PPI returns 0 (not undef) when nothing found — use || not //
    for my $kw (@$sub_kws) {
      # NAMED subs (sub foo { ... }) count as capturers too: a named sub inside
      # a block that references a block-local 'my' must see that lexical (Perl
      # closes over the first instance).  Without the rename, the block's let
      # of the defvar'd name dynamically shadows the global the defun reads —
      # the sub sees nil (Moo: Sub::Quote's eval'd `{ my $default_for_b = ...;
      # sub new { ... $default_for_b->($new) ... } }`).  Over-inclusion is safe:
      # callers intersect this set with the block-local 'my' declarations, so
      # file-level `my $x; sub f { $x }` (no enclosing block) is unaffected.

      # Walk forward to find the block (skipping name/prototypes/attributes)
      my $sib = $kw->next_sibling;
      $sib = $sib->next_sibling while $sib && !$sib->isa('PPI::Structure::Block');
      next unless $sib;
      my $syms = $sib->find('PPI::Token::Symbol') || [];  # same: || not //
      $captured{$_->content} = 1 for @$syms;

      # Variables used ONLY via string interpolation / regex (e.g. sub { "v=$x" })
      # are not PPI::Token::Symbol nodes — they live inside quote/heredoc/regex
      # tokens. Scan those too, or the closure-capture rename misses them and the
      # var stays a shared global. Over-inclusion is safe: callers intersect this
      # set with the block-local `my` declarations.
      my $interp = $sib->find(sub {
        my $t = $_[1];
        $t->isa('PPI::Token::Quote::Double')
          || $t->isa('PPI::Token::Quote::Interpolate')
          || $t->isa('PPI::Token::QuoteLike::Backtick')
          || $t->isa('PPI::Token::QuoteLike::Command')
          || $t->isa('PPI::Token::HereDoc')
          || $t->isa('PPI::Token::Regexp::Match')
          || $t->isa('PPI::Token::Regexp::Substitute');
      }) || [];
      for my $t (@$interp) {
        $captured{$_} = 1 for _vars_in_interpolated_text($t->content);
      }
    }
  }
  return \%captured;
}

# Extract interpolated variable names ($name, ${name}, @name, @{name}, and the
# base var of $name[..]/$name{..}) from raw interpolating text. A deliberately
# liberal over-approximation used only to decide closure capture; an unescaped
# sigil immediately followed by a word character (or {word}) is taken as a ref.
sub _vars_in_interpolated_text {
  my $txt = Pl::InterpScan::ungap($_[0]);                       # `$ {x}`, #7402
  my @vars;
  while ($txt =~ /(?<!\\)([\$\@])\{?(\w+)\}?/g) {
    push @vars, "$1$2";
  }
  return @vars;
}

# Build the $outer scope hashref passed to BlockAnalyzer::analyze.
# Collects let-bound, state-renamed, constant, and our variables from the
# current environment so BlockAnalyzer can distinguish local from outer refs.
sub _current_outer_scope {
  my ($self) = @_;
  my %outer;
  for my $v (keys %{$self->lex_home->{_let_bound_vars} // {}}) {
    $outer{$v} = { type => 'my', cl_name => $v };
  }
  my $renames = $self->environment->state_var_renames // {};
  for my $v (keys %$renames) {
    $outer{$v} = { type => 'state', cl_name => $renames->{$v} };
  }
  return \%outer;
}

# CL initialization expression for a let-binding by sigil.
sub _let_init {
  my ($sigil) = @_;
  return '(make-array 0 :adjustable t :fill-pointer 0)' if $sigil eq '@';
  return "(make-hash-table :test #'equal)"              if $sigil eq '%';
  return '(make-p-box nil)';
}

# Scoped block codegen — opens nested (let ...) forms at the exact statement
# where each 'my' declaration first appears, rather than hoisting them all to
# the top of the block.  Called by _with_declarations when $elements is a
# PPI::Structure::Block.  Sets _stmt_pre_hook so _process_block fires the hook
# before each significant statement.
sub _emit_scoped_block {
  my ($self, $analysis, $emit_body) = @_;

  my $decls      = $analysis->{declarations};
  my $vars       = $analysis->{vars};
  my $state_vars = $self->{_current_state_vars} // {};

  # Collect globally unique 'my' vars (excluding state vars and vars already
  # let-bound by an enclosing _emit_scoped_block, preserving order).
  my $already_bound = $self->lex_home->{_let_bound_vars} // {};
  my (%seen_var);
  my @all_my_vars = grep { !$seen_var{$_}++ && !$state_vars->{$_}
                                             && !$already_bound->{$_} }
                    map  { @{$_->{vars}} }
                    grep { $_->{decl_type} eq 'my' } @$decls;

  # Nothing to scope? Emit body, but still isolate _pending_let_closes so that
  # inner _process_block calls (e.g. then/else blocks of a nested if) do not
  # accidentally flush pending closes that belong to an enclosing scoped block.
  unless (@all_my_vars) {
    my $saved_pending = $self->{_pending_let_closes};
    $self->{_pending_let_closes} = [];
    $emit_body->();
    $self->{_pending_let_closes} = $saved_pending;
    return;
  }

  # Compute renames: closure-captured vars → __lex__N.  (Case-collision
  # renaming retired 2026-06-21 — under (readtable-case :invert) lexicals that
  # differ only in case, e.g. $T and $t, already map to distinct CL symbols.)
  my (%new_renames, %old_renames);
  my $existing = $self->environment->state_var_renames // {};
  for my $var (@all_my_vars) {
    my $vinfo = $vars->{$var} // {};
    if ($vinfo->{captured}) {
      my ($sigil, $bare) = ($var =~ /^([\$\@\%])(.+)$/);
      ($sigil, $bare) = ('$', $var) unless defined $bare;
      (my $slug = $bare) =~ s/[^a-zA-Z0-9]/_/g;
      my $u = sprintf('%s%s__lex__%d', $sigil, $slug, ++$lex_var_counter);
      $new_renames{$var} = $u;
      $old_renames{$var} = $existing->{$var};
    }
  }

  # Apply renames to the environment.
  my ($saved_env_renames, $saved_scope_renames);
  $saved_scope_renames = $self->{_current_scope_new_renames};
  if (%new_renames) {
    $saved_env_renames = $self->environment->state_var_renames // {};
    $self->environment->state_var_renames({ %$saved_env_renames, %new_renames });
    $self->{_current_scope_new_renames} = \%new_renames;
    $self->{_current_scope_old_renames} = \%old_renames;
  }

  # Build ppi_stmt_key → [vars] map for the hook.
  # Vars for the same ppi_stmt are batched into one let form.
  my (%vars_at_ppi, %seen_at_ppi);
  for my $d (@$decls) {
    next if $d->{decl_type} ne 'my';
    my $key = "$d->{ppi_stmt}";
    for my $var (@{$d->{vars}}) {
      next if $state_vars->{$var} || $seen_at_ppi{$key}{$var}++;
      push @{$vars_at_ppi{$key}}, $var;
    }
  }

  # Install the per-statement hook.  _process_block calls it with each child
  # element before dispatching.  The hook opens (let ...) for any 'my' vars
  # declared at that statement's position.
  #
  # Pending closes are stored on $self->{_pending_let_closes} (not a local var)
  # so that _process_block can flush them at the end of its statement loop,
  # BEFORE any tagbody/:next structure emitted by $emit_body closes things up.
  # _emit_scoped_block saves/restores so nested scopes don't interfere.
  my $saved_hook        = $self->{_stmt_pre_hook};
  my $old_let_vars      = $self->lex_home->{_let_bound_vars};
  my $saved_pending     = $self->{_pending_let_closes};
  $self->lex_home->{_let_bound_vars}     = { %{$old_let_vars // {}} };
  $self->{_pending_let_closes} = [];

  $self->{_stmt_pre_hook} = sub {
    my ($parser, $child) = @_;
    my $key = "$child";
    return unless $vars_at_ppi{$key};

    my @bindings;
    for my $var (@{$vars_at_ppi{$key}}) {
      my $lv    = $new_renames{$var} // $var;
      my $sigil = substr($lv, 0, 1);
      push @bindings, "($lv " . _let_init($sigil) . ")";
      $parser->lex_home->{_let_bound_vars}{$lv} = 1;
    }
    return unless @bindings;
    $parser->_emit("(let (" . join(" ", @bindings) . ")");
    $parser->indent_level($parser->indent_level + 1);
    push @{$parser->{_pending_let_closes}}, 1;
  };

  $emit_body->();

  # Restore state.  Pending closes are flushed inside _process_block (at end
  # of the statement loop, before any tagbody/:next structure emitted by
  # $emit_body).  Nothing left to close here.
  $self->lex_home->{_let_bound_vars}     = $old_let_vars;
  $self->{_pending_let_closes} = $saved_pending;
  $self->{_stmt_pre_hook}      = $saved_hook;
  if (%new_renames) {
    $self->environment->state_var_renames($saved_env_renames);
    $self->{_current_scope_new_renames} = $saved_scope_renames;
    delete $self->{_current_scope_old_renames};
  }
}

# Common helper: wrap emitted code with let for any 'my' declarations
# Usage: $self->_with_declarations($ppi_elements, sub { ... emit code ... });
# $ppi_elements can be a single PPI element or arrayref of elements to scan
# True if the block has a standalone statement label (`LABEL:` with no block of
# its own — i.e. a goto target, not a loop/bare-block label).  Such a body uses
# the flat-let declaration path (not the two-phase per-statement scoped lets) so
# the label and its sibling statements share one lexical scope, letting
# _process_block wrap them in a single (tagbody …) for `goto LABEL`.
sub _block_has_standalone_label {
  my $block = shift;
  return 0 unless ref($block) eq 'PPI::Structure::Block';
  for my $c ($block->schildren) {
    next unless ref($c) eq 'PPI::Statement::Compound';
    next unless $c->find_first('PPI::Token::Label');
    return 1 unless $c->find_first('PPI::Structure::Block');
  }
  return 0;
}

sub _with_declarations {
  my $self = shift;
  my $elements = shift;  # PPI element(s) to scan for declarations
  my $emit_body = shift; # Callback to emit the body code
  my $is_sub_body = shift // 0;  # 1 only for direct sub body blocks

  # Phase 2: for DIRECT sub body blocks only, use the two-phase scoping fix
  # (_emit_scoped_block) which opens let-bindings at the exact statement where
  # each 'my' declaration first appears, rather than hoisting everything to
  # the top of the block.
  #
  # IMPORTANT: restrict to $is_sub_body=1, set only from _process_sub_statement.
  # if/else/while/bare blocks INSIDE subs must NOT use _emit_scoped_block:
  # those inner blocks share their parent sub's rename map, and running BlockAnalyzer
  # on them re-fires closure-capture detection and creates a spurious nested let that
  # shadows already-bound outer vars (e.g. breaks closure.t bizz() test).
  #
  # At the top level (in_subroutine=0), 'my' vars are defvar'd as dynamic variables,
  # and inline-let semantics interact badly with defvar + _process_my_toplevel_declaration.
  if (ref($elements) eq 'PPI::Structure::Block'
      && $self->environment->in_subroutine > 0
      && $is_sub_body
      && !_block_has_standalone_label($elements)) {
    require Pl::BlockAnalyzer;
    my $outer    = $self->_current_outer_scope();
    my $analysis = Pl::BlockAnalyzer->analyze($elements, $outer);

    # Supplemental hoisting: _find_all_declarations does a deep recursive search
    # and finds 'my' vars declared inside expressions (e.g. open(my $fh, '>', ...)).
    # BlockAnalyzer only sees statement-level PPI::Statement::Variable nodes.
    # Any var found by the deep search but not by BlockAnalyzer needs a hoisted
    # flat-let at the top of the block so it is visible to all subsequent statements.
    my $state_vars    = $self->{_current_state_vars} // {};
    my $already_bound = $self->lex_home->{_let_bound_vars}     // {};
    my %stmt_level    = map  { $_ => 1 }
                        grep { !$state_vars->{$_} && !$already_bound->{$_} }
                        map  { @{$_->{vars}} }
                        grep { $_->{decl_type} eq 'my' } @{$analysis->{declarations}};
    my $deep_decls    = $self->_find_all_declarations($elements);
    my (@hoisted, %seen_hoist);
    for my $d (@$deep_decls) {
      next unless $d->{type} eq 'my';
      my $v = $d->{var};
      next if $seen_hoist{$v}++ || $stmt_level{$v}
           || $state_vars->{$v}  || $already_bound->{$v};
      push @hoisted, $v;
    }

    if (@hoisted) {
      # Open a hoisted flat-let for expression-level my vars, wrapping the
      # inline-let scoped block. This ensures vars like $fh (from open(my $fh,...))
      # are visible to all subsequent statements in the block.
      my $bindings = join(" ", map {
        my $sigil = substr($_, 0, 1);
        "($_ " . _let_init($sigil) . ")"
      } @hoisted);
      $self->_emit("(let ($bindings)");
      $self->indent_level($self->indent_level + 1);
      my $old_let = $self->lex_home->{_let_bound_vars};
      $self->lex_home->{_let_bound_vars} = { %{$old_let // {}}, map { $_ => 1 } @hoisted };
      $self->_emit_scoped_block($analysis, $emit_body);
      $self->lex_home->{_let_bound_vars} = $old_let;
      $self->indent_level($self->indent_level - 1);
      $self->_emit(")");
    } else {
      $self->_emit_scoped_block($analysis, $emit_body);
    }
    return;
  }

  # Collect declarations from all elements
  my @all_decls;
  my @elems = ref($elements) eq 'ARRAY' ? @$elements : ($elements);
  for my $elem (@elems) {
    next unless defined $elem;
    push @all_decls, @{$self->_find_all_declarations($elem)};
  }

  # Get unique 'my' variables (skip state vars - they're handled at sub level)
  my $state_vars = $self->{_current_state_vars} // {};
  my %seen;
  my @my_vars = grep { !$seen{$_}++ }
                grep { !$state_vars->{$_} }  # skip state vars
                map { $_->{var} }
                grep { $_->{type} eq 'my' } @all_decls;

  # When inside a subroutine, rename 'my' vars that are captured by nested closures.
  # Fresh names (e.g. $i__lex__3) are never defvar'd, so the CL 'let' creates a
  # LEXICAL binding. Lambdas then capture the correct per-call copy, not a dynamic ref.
  my %new_renames;  # original perl name → unique CL name
  my %old_renames;  # original perl name → previous rename entry (undef if absent)
  if (@my_vars) {
    my $captured  = $self->_vars_referenced_in_closures($elements);
    my $existing  = $self->environment->state_var_renames // {};
    for my $var (@my_vars) {
      next unless $captured->{$var};
      my ($sigil, $bare) = ($var =~ /^([\$\@\%])(.+)$/);
      $sigil //= '$'; $bare //= $var;
      (my $slug = $bare) =~ s/[^a-zA-Z0-9]/_/g;
      my $unique = sprintf('%s%s__lex__%d', $sigil, $slug, ++$lex_var_counter);
      $new_renames{$var} = $unique;
      $old_renames{$var} = $existing->{$var};  # undef if no prior rename
    }
    # (Case-collision renaming retired 2026-06-21: under (readtable-case
    # :invert) lexicals that differ only in case — e.g. $T and $t — already
    # map to distinct CL symbols, so no disambiguation pass is needed.)
  }

  # Wrap in let if we have declarations
  if (@my_vars) {
    # Pre-scan: for 'my @arr = EXPR' / 'my (LIST) = EXPR' statements where the RHS
    # self-references a declared array/hash variable, pre-evaluate EXPR in the let
    # binding init position so the outer binding is still visible.
    # Single-var my @arr=EXPR: use full EXPR as init, mark to skip body assignment.
    # Multi-var  my(LIST)=EXPR: pre-init @arr to a copy of its outer value only;
    #   keep body so p-list-= can do the actual list destructuring from the correct source.
    my %arr_rhs_inits;   # let_var => cl_init_string
    my %skip_body_vars;  # perl_var => 1  (skip body emit for single-var case)
    {
      my %my_ah_set = map { $_ => 1 } grep { /^[@%]/ } @my_vars;
      if (%my_ah_set) {
        my @top_stmts;
        if (ref($elements) eq 'PPI::Structure::Block') {
          @top_stmts = grep { ref($_) eq 'PPI::Statement::Variable' } $elements->children;
        } elsif (ref($elements) eq 'ARRAY') {
          @top_stmts = grep { ref($_) eq 'PPI::Statement::Variable' } @$elements;
        }
        for my $chk_stmt (@top_stmts) {
          my @sp = grep { ref($_) ne 'PPI::Token::Whitespace' &&
                          !(ref($_) eq 'PPI::Token::Structure' && $_->content eq ';') }
                   $chk_stmt->children;
          next unless @sp >= 3;
          next unless ref($sp[0]) eq 'PPI::Token::Word' && $sp[0]->content eq 'my';
          my $eq_idx = -1;
          my @decl_ah;
          my $is_single = 0;
          if (ref($sp[1]) eq 'PPI::Token::Symbol') {
            my $v = $sp[1]->content;
            push @decl_ah, $v if $my_ah_set{$v};
            $is_single = 1;
            for my $i (2 .. $#sp) {
              if (ref($sp[$i]) eq 'PPI::Token::Operator' && $sp[$i]->content eq '=') {
                $eq_idx = $i; last;
              }
            }
          } elsif (ref($sp[1]) eq 'PPI::Structure::List') {
            # List children may be wrapped in PPI::Statement::Expression — use find()
            my $found = $sp[1]->find('PPI::Token::Symbol') || [];
            for my $lv (@$found) {
              my $v = $lv->content;
              push @decl_ah, $v if $my_ah_set{$v};
            }
            for my $i (2 .. $#sp) {
              if (ref($sp[$i]) eq 'PPI::Token::Operator' && $sp[$i]->content eq '=') {
                $eq_idx = $i; last;
              }
            }
          }
          next if $eq_idx < 0 || !@decl_ah;
          my @rhs_p = @sp[$eq_idx+1 .. $#sp];
          next unless @rhs_p;
          # Skip double-my (e.g. my @x = my @x = qw(...)) — existing code handles it
          next if grep { ref($_) eq 'PPI::Token::Word' && $_->content eq 'my' } @rhs_p;
          # Collect all Symbol tokens from RHS (including inside nested structures)
          my @rhs_syms;
          for my $rp (@rhs_p) {
            if (ref($rp) eq 'PPI::Token::Symbol') {
              push @rhs_syms, $rp->content;
            } elsif ($rp->can('find')) {
              my $found = $rp->find('PPI::Token::Symbol') || [];
              push @rhs_syms, map { $_->content } @$found;
            }
          }
          my %rhs_sym_set = map { $_ => 1 } @rhs_syms;
          my @self_ref = grep { $rhs_sym_set{$_} } @decl_ah;
          next unless @self_ref;
          if ($is_single) {
            my $var     = $self_ref[0];
            my $rhs_cl  = $self->_parse_expression(\@rhs_p, $chk_stmt) // 'nil';
            my $let_var = $new_renames{$var} // $var;
            my $sigil   = substr($var, 0, 1);
            my $copyfn  = $sigil eq '@' ? 'p-copy-array' : 'p-copy-hash';
            $arr_rhs_inits{$let_var} = "($copyfn (let ((*wantarray* t)) $rhs_cl))";
            $skip_body_vars{$var} = 1;
          } else {
            for my $var (@self_ref) {
              my $sigil   = substr($var, 0, 1);
              my $copyfn  = $sigil eq '@' ? 'p-copy-array' : 'p-copy-hash';
              my $outer   = $old_renames{$var} // $var;
              my $let_var = $new_renames{$var} // $var;
              $arr_rhs_inits{$let_var} = "($copyfn (let ((*wantarray* t)) $outer))";
            }
          }
        }
      }
    }

    # Build let bindings using the (possibly renamed) CL variable names
    my $bindings = join(" ", map {
      my $let_var = $new_renames{$_} // $_;
      my $sigil = substr($let_var, 0, 1);
      my $init = exists $arr_rhs_inits{$let_var} ? $arr_rhs_inits{$let_var}
               : $sigil eq '@' ? '(make-array 0 :adjustable t :fill-pointer 0)'
               : $sigil eq '%' ? "(make-hash-table :test #'equal)"
               :                 '(make-p-box nil)';
      "($let_var $init)"
    } @my_vars);
    $self->_emit("(let ($bindings)");
    $self->indent_level($self->indent_level + 1);

    # Track renamed/original vars as let-bound so _emit replaces p-scalar-= with
    # p-my-= (box-set), preventing the proclaim-special side-effect that would
    # turn future let bindings from lexical to dynamic and break closure capture.
    #
    # HAZARD: _let_bound_vars is critical for correctness of closure capture.
    # p-scalar-= has a side effect: (unless (boundp ',place) (proclaim '(special ,place)))
    # which converts a variable to a CL special (dynamic) on its first write. Once
    # special, ALL let-bindings of that name become dynamic forever in this image —
    # closures capture the symbol (which is nil after the loop) rather than the
    # per-iteration value. p-my-= (box-set) skips this proclaim, preserving lexicality.
    # If you add a new let-binding path, you MUST update _let_bound_vars accordingly.
    my $old_let_vars = $self->lex_home->{_let_bound_vars};
    my @bound_names = map { $new_renames{$_} // $_ } @my_vars;
    $self->lex_home->{_let_bound_vars} = { %{$old_let_vars // {}}, map { $_ => 1 } @bound_names };

    # Apply new renames to environment so ExprToCL emits the unique CL names.
    # Also expose them via _current_scope_new_renames for _process_variable_statement
    # to split RHS parsing (handles 'my $i = $i + 1' shadowing correctly).
    #
    # Shadow removal: if any let-bound 'my' var is also in state_var_renames (e.g.
    # 'my $x' in 'foreach my $x' after an outer 'state $x' registered a rename),
    # remove it from the map so the let binding (not the state defvar) is used inside.
    my $saved_env_renames;
    my $saved_scope_renames = $self->{_current_scope_new_renames};
    my $cur_env_renames = $self->environment->state_var_renames // {};
    my %shadowed_state = map { $_ => 1 }
                         grep { exists $cur_env_renames->{$_} }
                         @my_vars;
    if (%new_renames || %shadowed_state) {
      $saved_env_renames = $cur_env_renames;
      my %merged = %$cur_env_renames;
      delete @merged{keys %shadowed_state};    # remove state renames shadowed by let
      %merged = (%merged, %new_renames);       # apply closure-capture renames
      $self->environment->state_var_renames(\%merged);
      if (%new_renames) {
        $self->{_current_scope_new_renames} = \%new_renames;
        $self->{_current_scope_old_renames} = \%old_renames;
      }
      else {
        # All of this body's 'my' vars shadow renames from an OUTER sub scope
        # (e.g. `my $c = sub { my $c = f(); $c }` — Moo's install_delayed maker).
        # The let above binds the PLAIN name and the env map was stripped, so
        # references resolve plainly; _current_scope_new_renames must drop the
        # shadowed names too, or _process_variable_statement's rename path
        # emits the inner decl's assignment against the OUTER __lex__ variable
        # while the body reads the plain let binding (assignment lost).
        my %scope = %{ $saved_scope_renames // {} };
        delete @scope{keys %shadowed_state};
        $self->{_current_scope_new_renames} = \%scope;
      }
    }

    # Save/restore _my_binding_init_vars so nested _with_declarations calls don't interfere.
    # REPLACE (don't merge) with this block's skip set: inner blocks that create a new
    # let for @bee must NOT inherit the outer block's skip flag for @bee — the inner let
    # has its own init and should not inherit the skip from an outer block's let.
    my $old_skip_body = $self->{_my_binding_init_vars};
    $self->{_my_binding_init_vars} = \%skip_body_vars;

    $emit_body->();

    $self->{_my_binding_init_vars} = $old_skip_body;

    # Restore rename map
    if (%new_renames || %shadowed_state) {
      $self->environment->state_var_renames($saved_env_renames);
      if (%new_renames) {
        $self->{_current_scope_new_renames} = $saved_scope_renames;
        delete $self->{_current_scope_old_renames};
      }
      else {
        $self->{_current_scope_new_renames} = $saved_scope_renames;
      }
    }

    $self->lex_home->{_let_bound_vars} = $old_let_vars;
    $self->indent_level($self->indent_level - 1);
    $self->_emit(")");
  } else {
    $emit_body->();
  }
}

# Parse a condition (from PPI::Structure::Condition)
# Returns: ($cl_code, $declarations_arrayref) in list context
#          $cl_code in scalar context
sub _parse_condition {
  my $self = shift;
  my $cond = shift;

  # Find ALL declarations recursively (including nested ones like my $x = my $y = 3)
  my $all_decls = $self->_find_all_declarations($cond);

  # Get the expression inside the condition
  my @parts;
  for my $child ($cond->children) {
    my $ref = ref($child);
    next if $ref eq 'PPI::Token::Whitespace';

    if ($ref eq 'PPI::Statement::Expression') {
      # Get children of the expression
      push @parts, grep {
        ref($_) ne 'PPI::Token::Whitespace'
      } $child->children;
    }
    else {
      push @parts, $child;
    }
  }

  my ($result, $decls) = $self->_parse_expression(\@parts, $cond);
  $result //= "nil";

  # The expression generator prefixes the result with (indent_str x
  # indent_level).  A condition is inlined right after "(p-if "/"(p-while " on
  # the SAME line, so that leading indentation produces a weird gap
  # ("(p-if                       (cond)").  Strip the leading whitespace; any
  # internal newlines (multi-line conditions) keep their alignment.
  $result =~ s/^[ \t]+//;

  # Merge: use our recursive findings (which catches nested decls)
  return wantarray ? ($result, $all_decls) : $result;
}


# Process while/until loop
sub _process_while_statement {
  my $self    = shift;
  my $stmt    = shift;
  my $keyword = shift;
  my $label   = shift;  # Optional loop label

  my $perl_code = $self->_compound_comment($stmt);
  $self->_emit(";; $perl_code");

  # Find condition, block, and optional continue block
  my ($cond, $block, $continue_block);
  my $found_body = 0;
  my $found_continue = 0;
  for my $child ($stmt->children) {
    my $ref = ref($child);
    if ($ref eq 'PPI::Structure::Condition') {
      $cond = $child;
    }
    elsif ($ref eq 'PPI::Structure::Block') {
      if (!$found_body) {
        $block = $child;
        $found_body = 1;
      } elsif ($found_continue) {
        $continue_block = $child;
      }
    }
    elsif ($ref eq 'PPI::Token::Word' && $child->content eq 'continue') {
      $found_continue = 1;
    }
  }

  # Get condition CL code
  my $cond_cl = $cond ? $self->_parse_condition($cond) : "t";
  $cond_cl //= "t";
  $cond_cl =~ s/^\s+//;  # generate() prepends indentation; strip it for regex checks below

  # while (<FH>) with no explicit assignment → implicitly assign to $_
  # PPI: condition has a single Expression containing a single QuoteLike::Readline
  if ($cond && $cond_cl =~ /^\(p-readline\b/) {
    my @non_ws = grep { !ref($_) || ref($_) ne 'PPI::Token::Whitespace' } $cond->children;
    if (@non_ws == 1 && ref($non_ws[0]) eq 'PPI::Statement::Expression') {
      my @expr_ch = grep { ref($_) ne 'PPI::Token::Whitespace' } $non_ws[0]->children;
      if (@expr_ch == 1 && ref($expr_ch[0]) eq 'PPI::Token::QuoteLike::Readline') {
        $cond_cl = "(p-setf \$_ $cond_cl)";
      }
    }
  }

  # Perl auto-defined insertion: while ($x = FUNC) terminates when FUNC returns undef,
  # not when it returns a false-but-defined value like "0".
  # Functions: each, readdir, readline (<FH>), glob.
  # Patterns:
  #   (p-scalar-= $var (p-each/readdir/readline/glob ...)) → (progn COND (p-defined $var))
  #   (p-my-= $var (p-each/readdir/readline/glob ...))     → same
  #   (p-setf (p-gethash/aref ...) (p-each/readdir/...))  → (p-defined COND)
  #   Bare (p-readdir/p-glob ...)   → (progn (p-setf $_ COND) (p-defined $_))
  #   Bare (p-each ...)             → same (sets $_ to each's return value)
  $cond_cl = $self->_auto_defined_cond($cond_cl) if $keyword ne 'until';

  # `until` is its own head (p-until), never a negated p-while: the loop's
  # value is the RAW condition's last value (#4281), as Parser2 emits it.
  my $head = $keyword eq 'until' ? 'p-until' : 'p-while';

  # Build the loop form with optional label
  my $label_arg = $label ? ' :label ' . cl_sym($label) : "";

  # Use common helper to wrap with declarations
  $self->_with_declarations($cond, sub {
    $self->_emit("($head $cond_cl$label_arg");
    $self->indent_level($self->indent_level + 1);
    if ($block) {
      $self->_with_declarations($block, sub {
        $self->_process_block($block, 1);
      });
    }
    if ($continue_block) {
      $self->_emit(":continue (progn");
      $self->indent_level($self->indent_level + 1);
      $self->_process_block($continue_block, 1);
      $self->indent_level($self->indent_level - 1);
      $self->_emit(")");
    }
    $self->indent_level($self->indent_level - 1);
    $self->_emit(")");
  });

  $self->_emit("");
}


# Process for/foreach loop
# Apply Perl's implicit defined() insertion to a loop CONDITION whose value is
# the result of each / readdir / readline(<FH>) / glob — these terminate the
# loop on *undef*, not on a false-but-defined value (each's index 0, a "0" line,
# an empty record).  The call may be wrapped in a CONTEXT BIND — `(p-scalar-ctx
# …)` / `(p-list-ctx …)` since #281 item 1, and still the raw `(let
# ((*wantarray* nil/t)) …)` in older captured text (the wantarray-leak fix, see
# docs/wantarray-leak-review.md) — so the detection sees through either
# spelling.  Shared by the while, while-modifier and C-style-for condition
# handlers.  Returns the (possibly rewritten) condition.
sub _auto_defined_cond {
  my ($self, $cond_cl) = @_;
  return $cond_cl unless defined $cond_cl;
  my $auto_pat = qr/p-each|p-readdir|p-readline|p-glob/;
  my $waw      = qr/(?:\(let \(\(\*wantarray\* (?:nil|t)\)\) |\(p-(?:list|scalar|void|caller)-ctx )?/;
  if ($cond_cl =~ /^\(p-(?:scalar|my)-=\s+(\$\S+)\s+$waw\((?:$auto_pat)\b/) {
    return "(progn $cond_cl (p-defined $1))";
  } elsif ($cond_cl =~ /^\((?:p-)?setf\s+\(p-(?:gethash|aref|if)\b.*\((?:$auto_pat)\b/) {
    # (`setf` as well as `p-setf`: ExprToCL's elem-setf rule writes a
    # let-bound container's element through CL setf directly, s411; `p-if` is a
    # ternary target, `($c ? $a : $b) = readdir(D)`, defins.t t10)
    return "(p-defined $cond_cl)";
  } elsif ($cond_cl =~ /^\(p-setf\s+\$_\s+$waw\((?:$auto_pat)\b/) {
    return "(progn $cond_cl (p-defined \$_))";
  } elsif ($cond_cl =~ /^$waw\((?:$auto_pat)\b/) {
    return "(progn (p-setf \$_ $cond_cl) (p-defined \$_))";
  }
  return $cond_cl;
}

sub _process_for_statement {
  my $self    = shift;
  my $stmt    = shift;
  my $keyword = shift;
  my $label   = shift;  # Optional loop label

  my $perl_code = $self->_compound_comment($stmt);
  $self->_emit(";; $perl_code");

  # Check for C-style for vs foreach style, and detect continue block
  my $c_style_for;
  my $block;
  my $continue_block;
  my $found_continue = 0;

  for my $child ($stmt->children) {
    my $ref = ref($child);
    if ($ref eq 'PPI::Structure::For') {
      $c_style_for = $child;
    }
    elsif ($ref eq 'PPI::Structure::Block') {
      if ($found_continue) {
        $continue_block = $child;
      } elsif (!$block || $c_style_for) {
        $block = $child;
      }
    }
    elsif ($ref eq 'PPI::Token::Word' && $child->content eq 'continue') {
      $found_continue = 1;
    }
  }

  if ($c_style_for) {
    $self->_process_c_style_for($c_style_for, $block, $stmt, $label);
  }
  else {
    $self->_process_foreach_loop($stmt, $block, $label, $continue_block);
  }
}


# Process C-style for loop: for (init; cond; incr) { }
sub _process_c_style_for {
  my $self   = shift;
  my $for_struct = shift;
  my $block  = shift;
  my $stmt   = shift;
  my $label  = shift;  # Optional loop label

  # Collect the three statements from the for structure
  my @statements;
  for my $child ($for_struct->children) {
    my $ref = ref($child);
    next if $ref eq 'PPI::Token::Whitespace';
    if ($ref =~ /^PPI::Statement/) {
      push @statements, $child;
    }
  }

  my $init_cl = '';
  my $cond_cl = 't';  # Default to true
  my $incr_cl = '';

  # Process init statement (may be variable declaration or expression)
  if (@statements >= 1) {
    my $init_stmt = $statements[0];
    my @parts = grep {
      ref($_) ne 'PPI::Token::Whitespace' &&
      !(ref($_) eq 'PPI::Token::Structure' && $_->content eq ';')
    } $init_stmt->children;

    if (@parts) {
      # Strip 'my'/'our'/'local' keywords for parsing (declarations handled by _with_declarations)
      if (ref($init_stmt) eq 'PPI::Statement::Variable') {
        @parts = grep { !(ref($_) eq 'PPI::Token::Word' && $_->content =~ /^(my|our|local)$/) } @parts;
      }
      $init_cl = $self->_parse_expression(\@parts, $stmt) // '' if @parts;
    }
  }

  # Process condition
  if (@statements >= 2) {
    my @parts = grep {
      ref($_) ne 'PPI::Token::Whitespace' &&
      !(ref($_) eq 'PPI::Token::Structure' && $_->content eq ';')
    } $statements[1]->children;
    if (@parts) {
      $cond_cl = $self->_parse_expression(\@parts, $stmt) // 't';
      # Perl special case: for(; $k = each/readline/glob COLL ;) terminates on
      # undef, not on a false-but-defined value (each's index 0).  Shared with
      # the while handlers; also sees through the wantarray-leak `(let …)` wrap.
      $cond_cl = $self->_auto_defined_cond($cond_cl);
    }
  }

  # Process increment
  if (@statements >= 3) {
    my @parts = grep {
      ref($_) ne 'PPI::Token::Whitespace' &&
      !(ref($_) eq 'PPI::Token::Structure' && $_->content eq ';')
    } $statements[2]->children;
    $incr_cl = $self->_parse_expression(\@parts, $stmt) // '' if @parts;
  }

  # Build label argument if present
  my $label_arg = $label ? ' :label ' . cl_sym($label) : "";

  # Use common helper - scan init and condition for declarations
  my @decl_sources = grep { defined } @statements[0..1];
  $self->_with_declarations(\@decl_sources, sub {
    $self->_emit("(p-for ($init_cl)");
    $self->_emit("        ($cond_cl)");
    $self->_emit("        ($incr_cl)$label_arg");
    $self->indent_level($self->indent_level + 1);
    if ($block) {
      $self->_with_declarations($block, sub {
        $self->_process_block($block, 1);
      });
    }
    $self->indent_level($self->indent_level - 1);
    $self->_emit(")");
  });

  $self->_emit("");
}


# The wrappers a foreach LIST can arrive in, peeled down to the significant
# tokens of its sole element.  ONE resolver, shared by every pass that reasons
# about the list's shape: the alias rewrite below, the single-scalar wrap
# (_foreach_single_scalar_p) and VarAnnotator's raw-slot veto.  The spelling
# decides the wrapper — the block form hands over the list's PPI::Statement
# children, the statement-MODIFIER form hands over the parens themselves — and
# when the passes disagreed about which wrappers to peel, the modifier spelling
# silently lost its write-through (#263: `$_ = "w" for ($h{k})` wrote nothing
# while the block form wrote through).
sub _foreach_list_unwrap {
  my ($list_parts) = @_;
  my @sig = grep { ref($_) ne 'PPI::Token::Whitespace' } @$list_parts;
  while (@sig == 1
         && (ref($sig[0]) eq 'PPI::Statement'
             || ref($sig[0]) eq 'PPI::Statement::Expression'
             || ref($sig[0]) eq 'PPI::Structure::List'
             || ref($sig[0]) eq 'PPI::Structure::Condition')) {
    @sig = grep { ref($_) ne 'PPI::Token::Whitespace' } $sig[0]->children;
  }
  return @sig;
}

# Apply the aliasing rewrite (if any) to an already-lowered foreach LIST
# string.  The one place v1 turns the AST verdict into emission, so both v1
# lowering sites — block form and statement modifier — go through it.
sub _apply_foreach_alias_rewrite {
  my ($list_cl, $list_parts) = @_;
  my @hd = _foreach_alias_rewrite($list_parts);
  return $list_cl unless @hd;
  # A FAILED ANCHOR IS ALWAYS A COMPILER SELF-INCONSISTENCY, never a benign
  # decline (ruled s371, task #274): _foreach_alias_rewrite predicted this head
  # from the AST, so if the lowered text's outermost call is not that head then
  # either (a) the verdict was right and the swap is being skipped — the write
  # lands on a copy, which IS the #262/#263 silent-wrong — or (b) the verdict
  # was wrong about the lowering, in which case boxing would be wrong too and
  # the two functions disagree about the same tokens.  Both halves are bugs;
  # neither may pass silently.  Same wording as the multi-element site.
  return _apply_alias_head($list_cl, @hd)
    // die "foreach alias: element head $hd[0] not outermost in: $list_cl\n";
}

# The ONE text head-swap for an already-lowered foreach element (the v1 seam's
# counterpart to Parser2::_alias_box_form, which works on the CLForm tree).
# ANCHORED at the outermost call, allowing the `(vector ` wrap that one site
# applies before this runs and the other after.  The head the AST predicted
# must BE the outermost one: if it is not, boxing some INNER call would hand
# p-gethash a box where it expects a container — a silent wrong in place of a
# missed alias — so a failed anchor returns undef and BOTH callers die on it
# (s371: the k=1 and k>1 paths are the same rule, see the sole-element site).
sub _apply_alias_head {
  my ($list_cl, $from, $to) = @_;
  return undef unless $list_cl =~ s/\A(\s*(?:\(vector\s+)?)\(\Q$from\E /$1($to /;
  return $list_cl;
}

# If a foreach list is a single aliasable lvalue, return (FROM-HEAD, TO-HEAD) so
# the caller can rewrite the generated call head to its box-returning form, making
# the loop variable alias the live container (write-through).  Otherwise ().
# Three shapes are recognised (AST-level, per the codegen-style preference —
# inspect the PPI nodes, don't pattern-match the generated CL):
#   - a magic-lvalue builtin call: substr(...) / pos(...) / vec(...)
#     -> p-substr -> p-substr-lvalue-cell, etc.  (Word + argument-List)
#   - a single hash/array ELEMENT of a NAMED container: $h{k} / $a[i]
#     -> p-gethash -> p-gethash-box  /  p-aref -> p-aref-box  (Symbol + Subscript)
#   - the same element THROUGH A REFERENCE: $r->{k} / $r->[i] / $$r{k} / $$r[i]
#     -> p-gethash-deref -> p-gethash-deref-box  /  p-aref-deref -> …-deref-box
#     (the two spellings lower to the same head, so one entry covers both)
# The element shapes are matched as a two- or three-token TERM, which is also
# what guards against multi-element lists like `for (substr(...), $y)`.
# Slices (@a[...], @h{...}) and `values %h` are intentionally NOT handled here —
# they flatten through the shared copy machinery; see docs/foreach-aliasing.md.
# A list of SEVERAL elements is a known gap in both spellings (task #267): one
# head swap cannot rewrite N element forms, and picking them apart needs the
# per-element lowering the seam does not do.
# The magic-lvalue builtin a foreach element IS, or undef (one predicate for
# the head swap here and VarAnnotator's force-box of the scalar argument).
# `substr(...)` / `pos(...)` / `vec(...)` is Word + argument-List.  The
# PAREN-LESS call is the same element (#4308): `substr` and `vec` are list
# operators, so `substr $s, 0, 1` swallows the rest of the element up to a
# low-precedence `or` / `and` / `xor` (perl dies on a fifth argument), and
# `pos` is a named unary that takes exactly one scalar (`pos $s`).  t/op/
# magic.t builds every caret name through `for (substr $v, 0, 1) { $_ = ... }`.
sub _magic_lvalue_call_head {
  my ($sig) = @_;
  return undef unless @$sig >= 2 && ref($sig->[0]) eq 'PPI::Token::Word';
  my %head = (substr => 'p-substr', pos => 'p-pos', vec => 'p-vec');
  my $name = $sig->[0]->content;
  my $h = $head{$name} or return undef;
  if (ref($sig->[1]) eq 'PPI::Structure::List') {
    return @$sig == 2 ? $h : undef;
  }
  if ($name eq 'pos') {
    return (@$sig == 2 && ref($sig->[1]) eq 'PPI::Token::Symbol'
            && $sig->[1]->content =~ /^\$/) ? $h : undef;
  }
  return undef unless ref($sig->[1]) eq 'PPI::Token::Symbol'
                   || ref($sig->[1]) eq 'PPI::Token::Magic';
  for my $t (@{$sig}[1 .. $#$sig]) {
    return undef if ref($t) eq 'PPI::Token::Operator'
                 && $t->content =~ /^(?:or|and|xor|not)$/;
  }
  return $h;
}

sub _foreach_alias_rewrite {
  my ($list_parts) = @_;
  my @sig = _foreach_list_unwrap($list_parts);
  return () unless @sig;

  # Magic-lvalue builtin call: Word + argument-List, or the PAREN-LESS call.
  my $mh = _magic_lvalue_call_head(\@sig);
  return ($mh, "$mh-lvalue-cell") if $mh;

  # Otherwise: any SINGLE-SCALAR term that ENDS in a subscript is an element
  # access, whatever its spelling — `$h{k}`, `$r->{k}`, `$$r{k}`, `${$r}{k}`,
  # `$h{a}{b}`, `$r->{a}[0]`, `$a[0][1]`.  The term shape is the sibling
  # predicate's decision (one resolver), so anything it rejects — a slice, a
  # bare `$x`, `\@a` — never reaches here.
  return () unless ref($sig[-1]) eq 'PPI::Structure::Subscript'
                && _foreach_single_scalar_p(\@sig);
  # Which HEAD the outermost access emitted follows from what it reads FROM:
  # a scalar REFERENCE (`$r->{k}` / `$$r{k}` / `${$r}{k}`) lowers to the
  # -deref head, a named container or an intermediate value (any chain of two
  # or more subscripts, whose base is the previous access's VALUE) to the
  # plain one.  Only the LAST bracket picks hash vs array.
  my $nsub = grep { ref($_) eq 'PPI::Structure::Subscript' } @sig;
  my $through_ref =
       (ref($sig[0]) eq 'PPI::Token::Cast' && $sig[0]->content eq '$')
    || (@sig > 1 && ref($sig[1]) eq 'PPI::Token::Operator'
        && $sig[1]->content eq '->');
  my $suffix = ($nsub == 1 && $through_ref) ? '-deref' : '';
  my $sub = $sig[-1]->content;
  return ("p-gethash$suffix", "p-gethash$suffix-box") if $sub =~ /^\{/;
  return ("p-aref$suffix",    "p-aref$suffix-box")    if $sub =~ /^\[/;
  return ();
}

# The foreach LIST split into its DEPTH-0 elements, but ONLY when EVERY one of
# them is a single-scalar operand (_foreach_single_scalar_p).  Returns the list
# of significant-token runs (one arrayref per element), or () when the list does
# not qualify — a mixed list (`for ($x, @a)`), a `$x or $y` expression, a
# call-shaped element, an empty slot from a trailing comma.
#
# WHY the whole list and not just the sole element: the N=1 rule below IS the
# N=k rule (ruled s369).  A list whose every element is a single scalar has a
# STATICALLY known length k — perl-side flattening is impossible — so
# `(p-flatten-args (list …))` and `(vector E1 … Ek)` are extensionally identical
# on this population, and only the vector form can carry BOXES (a box handed to
# p-flatten-args is indistinguishable from an @array box and gets spread: the
# #262/#263 silent-wrong, one level up).  Callers therefore switch the wrapper
# for the whole list, never per element.
#
# The split is the SHARED low-precedence one (#140/#138,
# Pl::PExpr::TokenUtils::lowprec_idx) — never a private comma scan.  It also
# splits `=>`, which is right here: `for ($a => $b)` is a two-element list.  An
# `or`/`and`/`xor` at depth 0 means the parens hold ONE expression, not a list,
# and the run declines (as it does today — the operator is not a `->`).
#
# PAIRED WITH Pl::VarAnnotator::_ev_foreach_alias_list, which walks the same
# list for commas a second time (deliberately TWO walks, ruled s371 §3 — read
# that comment too before touching either).  The invariant that makes two
# walks safe:
#   (a) On every list that QUALIFIES here — only `,`/`=>` at depth 0, both
#       walkers fed the same _foreach_list_unwrap output — the two walks
#       partition the tokens IDENTICALLY, so the hazard shape (this function
#       hands out a vector + boxes while the veto missed a raw `$name` slot)
#       cannot occur.
#   (b) On lists that do NOT qualify the veto is deliberately a SUPERSET: it
#       keeps splitting past `or`/`and`/`xor` and vetoes slots this function
#       rejected, because `for ($x, @a)` still aliases `$x` through
#       p-flatten-args.  A superset is the only safe direction for a veto.
# A THIRD comma walk in this family reopens the shared-primitive question.
# The foreach list's DEPTH-0 comma elements, or () when it is not a plain
# comma list.  ONE splitter (rule 11): the scalar-element resolver below and
# the bare-array-run resolver beside it differ only in the PER-ELEMENT test,
# and a second copy of this loop is how the two would drift.
sub _foreach_split_elements {
  my ($list_parts) = @_;
  my @sig = _foreach_list_unwrap($list_parts);
  return () unless @sig;

  my @elems;
  my $from = 0;
  while (defined(my $lp = Pl::PExpr::TokenUtils::lowprec_idx(\@sig, $from))) {
    return () unless $sig[$lp]->content =~ /^(?:,|=>)$/;
    return () unless Pl::PExpr::TokenUtils::lowprec_split_safe(\@sig, $from, $lp);
    push @elems, [ @sig[$from .. $lp - 1] ];
    $from = $lp + 1;
  }
  push @elems, [ @sig[$from .. $#sig] ];
  return @elems;
}

sub _foreach_scalar_elements {
  my ($list_parts) = @_;
  my @elems = _foreach_split_elements($list_parts) or return ();
  for my $e (@elems) {
    return () unless @$e
      && (_foreach_single_scalar_p($e)
          || (@elems > 1 && _foreach_magic_call_elem_p($e)));
  }
  return @elems;
}

# A magic-lvalue CALL as one element of a SEVERAL-element foreach list (#4581):
# `substr(...)` / `vec(...)` / `pos(...)` / `pos $x` is exactly ONE value, so
# the list keeps its static length and each element gets its write-through
# cell from the per-element alias rewrite, as the sole element does (the k=1
# rule IS the k=k rule, s369).  The PAREN-LESS `substr $s, 0, 1` / `vec ...`
# is a list operator that swallows the rest of the list, so the comma split
# does not see its elements and the list declines (the flattener, as before).
# The SOLE call keeps the whole-list lowering and its alias swap, unchanged:
# a cell needs no `(vector …)` wrap -- it never holds a vector to spread.
sub _foreach_magic_call_elem_p {
  my ($e) = @_;
  return 0 unless _magic_lvalue_call_head($e);
  return ref($e->[1]) eq 'PPI::Structure::List' || $e->[0]->content eq 'pos';
}

# `for my $x (@a, @b)` — the ORDERED array names when the foreach list is
# nothing but BARE named arrays (task #1184, the Kind-A `foreach-arrays`
# emission); the empty list otherwise.
#
# ONE ARRAY COUNTS (task #1409).  #1184 required two, because the flattening
# it removed only exists for a multi-element list: `%p-flatten-for-list` hands
# a single bare lexical `@a` STRAIGHT BACK, so there was nothing to save.  The
# measurement said otherwise — `feread` (one array) read 0.47x of perl while
# `feread2` (two) read 0.28x over the same 1000 elements, i.e. the two-array
# loop was FASTER than the one-array loop.  The live array is an adjustable
# vector with a fill pointer, so every element access is a HAIRY
# data-vector-ref and the bound is re-read per iteration; the run indexes each
# source's element-storage SIMPLE vector with `svref` against a snapshotted
# total.  Same licence, one fewer element in the list.
#
# THE ONE SEMANTIC DIFFERENCE, and why the licence already covers it: the live
# path re-reads `(length vec)` per iteration, so `for (@a) { push @a, … }`
# iterates the new elements (perl does too — probed 5.40.3), and the run does
# not.  `push`/`pop`/`shift`/`unshift`/`splice`/`$#a =`/a whole assignment in
# the loop body are all `written_in` for the #1140 array facts, and `escapes`
# covers every path a callee or a closure could take, so the caller's existing
# conjunct declines exactly those loops.  Nothing new is proved here.
#
# STRICTLY bare: one `PPI::Token::Symbol` per element, sigil `@`, a plain
# word name, and NO subscript after it.  `@a[1,2]` is a slice, `@$r` is a
# deref, `@{...}` is a block — none of them is an array this loop may iterate
# in place, and each of them is what the general flattening path is for.  The
# CALLER adds the facts conjunct (#1140: not escaping, not written in the
# body), which it already computes for the read-only verdict.
sub _foreach_bare_arrays {
  my ($list_parts) = @_;
  my @elems = _foreach_split_elements($list_parts);
  return () unless @elems >= 1;
  my @names;
  for my $e (@elems) {
    return () unless @$e == 1;
    my $t = $e->[0];
    return () unless ref($t) eq 'PPI::Token::Symbol';
    my $c = $t->content // '';
    return () unless $c =~ /^\@\w+$/;
    my $nx = $t->snext_sibling;
    return () if $nx && $nx->isa('PPI::Structure::Subscript');
    push @names, $c;
  }
  return @names;
}

# Is this foreach LIST exactly ONE SCALAR-valued operand — `$x`, `$h{k}`,
# `$$r`, `${$r}`, `$obj->{k}`?
#
# perl flattens a foreach list, but a SCALAR contributes exactly one element
# even when it holds an ARRAY or HASH ref.  PCL's box model cannot tell those
# apart at RUNTIME: `\@a` and `[1,2]` are both "a p-box wrapping a vector",
# which is also how an @array box arrives, and there is no ref-kind slot
# (rejected by measurement, ruled s335).  So `%p-flatten-for-list` spread the
# REFERENT: `for ($r) {…}` ran once per element of @$r (probed s361 against
# perl: 3 iterations instead of 1, and the loop var was an element, not the
# ref — a silent wrong for a common idiom).  Since s543e (#1955) the runtime
# takes a BOX as one element (an aggregate VALUE is never boxed), which also
# fixes the shapes no sigil can see (`for (mk())`); this rule stays as the
# statically-sized emission.
#
# The EMITTER knows the sigil, so the decision belongs here — and the fix is
# to route the single scalar through the SAME `(vector …)` shape a
# multi-element list already uses (`for ($r, $h)` was always correct).  Only
# unambiguously-one-value shapes qualify: a `$`-cast run, a `$`-sigil Symbol
# or `${…}` block primary, then subscripts / `->` subscripts.  A `->` WORD is
# a method call (may return a list) and a bare `@`/`%` symbol is a real list —
# both decline, keeping today's behaviour.
sub _foreach_single_scalar_p {
  my ($list_parts) = @_;
  # A sole element arrives wrapped: PPI::Statement (block form) or the
  # parens themselves (statement-modifier form, `EXPR for ($r)`).
  my @sig = _foreach_list_unwrap($list_parts);
  return 0 unless @sig;

  my $i = 0;
  my $casts = 0;
  # A LEADING `\` makes the whole thing one reference — `\@a`, `\%h`, `\&f`
  # are single scalars.  (`\(@a)` is perl's DISTRIBUTED form, a list of refs;
  # it declines below because its primary is a List, not a Symbol.)
  my $refcast = 0;
  if ($i < @sig && ref($sig[$i]) eq 'PPI::Token::Cast'
      && $sig[$i]->content eq '\\') {
    $refcast = 1;
    $i++;
  }
  while ($i < @sig && ref($sig[$i]) eq 'PPI::Token::Cast') {
    return 0 unless $sig[$i]->content eq '$';   # @$r / %$r are real lists
    $casts++;
    $i++;
  }
  return 0 unless $i < @sig;
  my $prim = $sig[$i];
  # isa, not ref-eq: `$_[0]` (@_'s element, #4086) starts with a
  # PPI::Token::Magic `$_`, a Symbol subclass -- an exact-class test sent
  # `for ($_[0]) { s/// }` down the copying flattener.
  if ($prim->isa('PPI::Token::Symbol')) {
    # Without a cast the sigil must be '$'; after a '$' cast the symbol is
    # the ref being dereferenced ($$r), and after `\` any sigil is fine
    # (the reference, not the aggregate, is the value).
    return 0 unless $casts || $refcast || $prim->content =~ /^\$/;
  } elsif (ref($prim) eq 'PPI::Structure::Block') {
    return 0 unless $casts || $refcast;         # only as ${ EXPR } / \{…}
  } elsif (ref($prim) eq 'PPI::Structure::Constructor') {
    # An ANONYMOUS constructor — `[LIST]` or `{LIST}` — is exactly ONE value,
    # a reference, and the sigil-free spelling is the one the k>1 path has
    # always got right (`for ([1],[2])` iterates twice).  At k=1 the missing
    # arm sent the constructor through the run-time flattener, which cannot
    # tell a box wrapping a vector from an @array box, so `for ([1,2]) {…}`
    # ran ONCE PER ELEMENT with `$_` bound to the element (task #1954).
    # A `$`-cast in front (`${[…]}`) is a deref, not a single value.
    return 0 if $casts;
  } else {
    return 0;
  }
  $i++;
  # `\@a[0,1]` / `\@h{a,b}` are SLICES — perl distributes the ref over the
  # elements, so they are lists.  A `\`-cast term takes no postfix here.
  return 0 if $refcast && $i < @sig;

  while ($i < @sig) {
    if (ref($sig[$i]) eq 'PPI::Structure::Subscript') { $i++; next }
    if (ref($sig[$i]) eq 'PPI::Token::Operator'
        && $sig[$i]->content eq '->'
        && $i + 1 < @sig
        && ref($sig[$i + 1]) eq 'PPI::Structure::Subscript') {
      $i += 2;
      next;
    }
    return 0;
  }
  return 1;
}

# Process foreach-style loop: for/foreach VAR (LIST) { }
sub _process_foreach_loop {
  my $self  = shift;
  my $stmt  = shift;
  my $block = shift;
  my $label = shift;  # Optional loop label
  my $continue_block = shift;  # Optional continue block

  my $loop_var;
  my $loop_var_is_my = 0;  # true when declared 'for my $var' (Perl lexical)
  my @list_parts;

  for my $child ($stmt->children) {
    my $ref = ref($child);

    if ($ref eq 'PPI::Token::Word' && $child->content eq 'my') {
      $loop_var_is_my = 1;
    }
    elsif ($ref eq 'PPI::Token::Symbol' && !$loop_var) {
      $loop_var = $child->content;
    }
    elsif ($ref eq 'PPI::Structure::List') {
      # The list expression
      for my $lc ($child->children) {
        next if ref($lc) eq 'PPI::Token::Whitespace';
        if (ref($lc) eq 'PPI::Statement::Expression') {
          push @list_parts, grep {
            ref($_) ne 'PPI::Token::Whitespace'
          } $lc->children;
        }
        else {
          push @list_parts, $lc;
        }
      }
    }
  }

  $loop_var //= '$_';
  # 'for my $var' declares a Perl lexical — it must never be defvar'd as a package global.
  # Record it so _insert_variable_forward_declarations can skip the defvar.
  if ($loop_var_is_my && $loop_var ne '$_') {
    $self->{_lexical_foreach_vars}{$loop_var} = 1;
  }

  # If the loop variable has been renamed for closure capture (e.g. $x → $x__lex__N),
  # the p-foreach form must use the renamed symbol so each iteration's lambda closes
  # over the correct per-iteration binding, not the outer let's initial binding.
  # IMPORTANT: only apply __lex__ renames here. State-variable renames (state__toplevel__
  # or state__subname__) must NOT be applied to loop variables — the loop variable is a
  # fresh lexical binding, not the state variable itself.
  my $renames = $self->environment->state_var_renames // {};
  my $candidate = $renames->{$loop_var};
  my $cl_loop_var = (defined $candidate && $candidate =~ /__lex__\d+$/)
                  ? $candidate
                  : Pl::ExprToCL::qualified_var_to_cl($loop_var, $self->environment);
  # Also track renamed name as lexical foreach var to skip defvar generation
  if ($cl_loop_var ne $loop_var) {
    $self->{_lexical_foreach_vars}{$cl_loop_var} = 1;
  }

  my $list_cl = @list_parts
    ? ($self->_parse_expression(\@list_parts, $stmt, 1) // "(list)")  # 1 = LIST_CTX
    : "(list)";

  # Convert (progn ...) to (vector ...) for foreach list context
  # This handles: foreach (1, 2, 3) which parses as a progn
  # Use \s* to handle potential leading whitespace from indentation
  $list_cl =~ s/^\s*\(progn\b/(vector/;

  # Wrap single scalar values in a vector for foreach
  # This handles: foreach (42) or foreach ($x) where $x is a scalar
  # Skip if it's already a vector, array, hash, range, or function call
  if ($list_cl !~ /^\s*\(/ && $list_cl !~ /^[@%]/) {
    $list_cl = "(vector $list_cl)";
  }

  # foreach-aliasing of a single lvalue: `for (substr($x,1,3)) { $_ = ... }` or
  # `for ($h{k}) { $_ = ... }` must bind $_ to the live lvalue (substr window /
  # hash or array slot) so writing $_ writes through — matching how `for (@a) {
  # $_ = ... }` aliases array elements.  A plain rvalue form ((p-substr ...) /
  # (p-gethash ...)) yields a VALUE in a fresh box, so the write is lost.  Detect
  # the shape at the AST level and rewrite the (one) generated call head to its
  # box-returning form; %p-flatten-for-list keeps the single box and p-foreach
  # binds $_ to it.  The outer call appears before its args, so the first
  # occurrence is the right one; the trailing space avoids matching e.g.
  # (p-substr-ref / (p-gethash-box .
  $list_cl = _apply_foreach_alias_rewrite($list_cl, \@list_parts);

  # Build label argument if present
  my $label_arg = $label ? ' :label ' . cl_sym($label) : "";
  # `:my t` for `foreach my $x` — see the Parser2 foreach branch and
  # %p-cell-loop-var-p: the macro cannot see the declaration, so a package
  # variable of the same name would make it localize a cell where perl
  # declares a lexical (#294).
  $label_arg .= " :my t" if $loop_var_is_my && $cl_loop_var ne '$_';

  $self->_emit("(p-foreach ($cl_loop_var $list_cl)$label_arg");
  $self->indent_level($self->indent_level + 1);
  if ($block) {
    # The foreach loop variable creates a fresh lexical binding that shadows any
    # state_var_rename for the same name (e.g. 'foreach my $x' after 'state $x').
    # Temporarily remove the rename so body expressions use the loop's $x, not the defvar.
    my $saved_loop_var_rename;
    my $cur_renames = $self->environment->state_var_renames // {};
    if (exists $cur_renames->{$loop_var}) {
      $saved_loop_var_rename = delete $cur_renames->{$loop_var};
      $self->environment->state_var_renames({ %$cur_renames });
    }
    # The loop variable is a live CL binding inside the p-foreach body, but it
    # lives in _lexical_foreach_vars, not _let_bound_vars.  Add it to
    # _let_bound_vars for the body so a string eval in the body captures it
    # (e.g. `for my $x (...) { eval '$x' }`).  Save/restore around the body.
    my $saved_let_bound = $self->lex_home->{_let_bound_vars};
    if ($cl_loop_var ne '$_') {
      $self->lex_home->{_let_bound_vars} = { %{$saved_let_bound // {}}, $cl_loop_var => 1 };
    }
    $self->_with_declarations($block, sub {
      $self->_process_block($block, 1);
    });
    $self->lex_home->{_let_bound_vars} = $saved_let_bound;
    if (defined $saved_loop_var_rename) {
      $cur_renames = $self->environment->state_var_renames // {};
      $self->environment->state_var_renames({ %$cur_renames, $loop_var => $saved_loop_var_rename });
    }
  }
  if ($continue_block) {
    $self->_emit(":continue (progn");
    $self->indent_level($self->indent_level + 1);
    $self->_process_block($continue_block, 1);
    $self->indent_level($self->indent_level - 1);
    $self->_emit(")");
  }
  $self->indent_level($self->indent_level - 1);
  $self->_emit(")");
  $self->_emit("");
}


# Process subroutine declaration
# The HEAD of a named-sub statement: its name (PPI may split "main::::foo"
# into "main::" + "::foo" — concatenated), the prototype text or signature
# text, whether the latter is 5.20+ signature SYNTAX, and the body block.
# ONE copy for the two readers: _process_sub_statement (the definition) and
# the prototype-collection walk (task #391 — a facts walk over a use'd
# module reads exactly this and nothing of the body).
# NAMED PARAMETERS, textually — perl's own discriminator between a signature
# and an old-style prototype, and the ONE copy of it (task #455).  A sigil
# followed by an identifier character means named params: `($x, @r)` is a
# signature, `($;$)`, `(&@)`, `()` are prototypes.  Four sites asked this and
# each spelled it out again — `_sub_head` below, parse_prototype_or_signature,
# Parser2's _is_pure_prototype and _signature_param_canons — which is how
# _sub_head came to disagree with the other three.
# Is the `signatures` feature on at this statement?  Only the same-line case
# is ever asked (see _sub_head): PPI answers every other position by handing
# over a Structure::Signature.  An enabling pragma is `use feature` /
# `use experimental` naming `signatures` in ANY quoting (`'signatures'`,
# `qw(say signatures)`, `qw/signatures/`), a `use feature ':5.NN'` bundle
# with NN ≥ 36, or `use v5.36`+ (the version that made signatures
# non-experimental and on by default).  Line order decides, with the column
# breaking a tie on the shared line — perl enables the feature for the REST
# of the line, so `use feature "signatures"; sub f ($x) {…}` is a signature
# and the reverse order is not.  (s439 review fix: the first cut matched a
# QUOTED `'signatures'` only, so the `qw()` spelling on the pragma's own line
# still took the old-prototype lowering — PCL `-u|2 3-2`, perl `0-u|2-2`.)
#
# NOT a lexical scope walk: `no feature "signatures"` in an inner block would
# fool it.  That is deliberately out of scope here — this predicate exists to
# recover PPI's one missing line, and PPI owns every other position.  A `no
# feature …` statement is never an ENABLING site, though, so it is skipped.
sub _signatures_enabled_at {
  my ($self, $stmt) = @_;
  my $doc = eval { $stmt->top } or return 0;
  my $line = eval { $stmt->line_number } // return 0;
  my $col  = eval { $stmt->column_number } // 0;
  my $on = $self->{_sig_feature_sites}{ refaddr $doc } //= do {
    my @sites;
    for my $st (@{ $doc->find('PPI::Statement::Include') || [] }) {
      my $c = $st->content // '';
      next if $c =~ /^\s*no\b/;
      my $enables =
           ($c =~ /^\s*use\s+(?:feature|experimental)\b/
              && ($c =~ /\bsignatures\b/
                  || ($c =~ /:5\.0*(\d+)/ && $1 >= 36)))
        || ($c =~ /^\s*use\s+v?5\.0*(\d+)/ && $1 >= 36);
      next unless $enables;
      push @sites, [ $st->line_number // 0, $st->column_number // 0 ];
    }
    \@sites;
  };
  for my $s (@$on) {
    return 1 if $s->[0] < $line || ($s->[0] == $line && $s->[1] < $col);
  }
  return 0;
}

# THE IMPORT SITES that turn a feature on where PPI cannot see it (#2872): a
# `use MODULE` whose import sub calls `feature->import(…)` /
# `experimental->import(…)` naming the feature (the module's import EFFECTS,
# read from its source by module_import_effects).  Lexical like the import
# itself: it counts only for a statement after it inside the SAME enclosing
# node, and a `no MODULE` is not an enabling site.
sub _feature_import_sites {
  my ($self, $doc, $feature) = @_;
  my $memo = $self->{_feature_import_sites}{ refaddr $doc } //= {};
  return $memo->{$feature} if $memo->{$feature};
  my (@sites, $partial);
  {
    for my $st (@{ $doc->find('PPI::Statement::Include') || [] }) {
      next if ($st->type // '') ne 'use' || !include_calls_import($st);
      my $m = $st->module // '';
      next if $m eq '' || $m =~ /^(?:feature|experimental|lib|strict|warnings|utf8|v?\d)/;
      # A `use lib` the collection has not applied yet (a pre-pass asking
      # early) must not make the module "absent": resolving it now would
      # memoise that answer for the whole process.  Ask again later.
      if (!$self->_find_module_file($m)) { $partial = 1; next }
      my $env = eval { $self->_extract_module_prototypes($m) } or next;
      my $fx = $env->import_effects || {};
      next unless grep { $_ eq $feature } @{ $fx->{features} || [] };
      push @sites, [ $st->line_number // 0, $st->column_number // 0, $st->parent, $st ];
    }
  }
  $memo->{$feature} = \@sites if !$partial;
  return \@sites;
}

# Does a pragma PPI CANNOT SEE enable `signatures` at $at?  PPI answers every
# position after a `use feature`/`use vN` line itself (Structure::Signature),
# so the positions left are (a) the pragma's OWN line, after it, and (b) a
# module whose import enables the feature (_feature_import_sites).  At such
# a position EVERY paren list after a sub name is a signature — `($)`, `(@)`,
# `()` included (#2872): perl reserves the prototype for `:prototype(…)`.
sub _signatures_unseen_at {
  my ($self, $at) = @_;
  my $doc  = eval { $at->top } or return 0;
  my $line = eval { $at->line_number } // return 0;
  my $col  = eval { $at->column_number } // 0;
  $self->_signatures_enabled_at($at);          # fills the pragma site list
  for my $s (@{ $self->{_sig_feature_sites}{ refaddr $doc } || [] }) {
    return 1 if $s->[0] == $line && $s->[1] < $col;
  }
  for my $s (@{ $self->_feature_import_sites($doc, 'signatures') }) {
    next unless $s->[0] < $line || ($s->[0] == $line && $s->[1] < $col);
    for (my $p = $at->parent; $p; $p = $p->parent) {
      return 1 if $p == $s->[2];
    }
  }
  return 0;
}

# IS THIS SUB HEAD A SIGNATURE?  THE one answer for a Token::Prototype head
# (#2872; every classifier asks it -- _sub_head, sub_proto_text,
# parse_prototype_or_signature, Parser2's _is_pure_prototype and its native
# signature lowering, PExpr's anonymous sub).  $text is the head's text, $at
# the element whose POSITION decides.  Where a pragma PPI cannot see is in
# force, any shape is a signature; elsewhere the #455 rule stands (named
# parameters and an enabling pragma at or before the statement) — PPI already
# said "feature off" by handing over a Token::Prototype.
# The prototype RECORD of a named sub's head (#2872): a signature's when the
# head is one (a Structure::Signature, or head_is_signature), else the
# old-style reading.  For callers holding the head's TEXT and its sub.
sub head_record {
  my ($self, $text, $sub) = @_;
  my $sig = (grep { $_->isa('PPI::Structure::Signature') } $sub->children)
    || $self->head_is_signature($text, $sub);
  return $sig ? $self->_sub_sig_info($sub, $text, 1)
              : $self->parse_prototype_or_signature($text, $sub);
}

sub head_is_signature {
  my ($self, $text, $at) = @_;
  return 0 unless ref $at;
  return 1 if $self->_signatures_unseen_at($at);
  return 0 if !proto_text_has_named_params($text);
  return 1 if $self->_signatures_enabled_at($at);
  # NAMED parameters in a unit where nothing visible ever turns the feature on:
  # an import PCL cannot read did (`use Base -signatures`, the call behind a
  # condition), and the head itself says so -- as a prototype this text is
  # illegal in perl (#6848; measured over the seven samples and their
  # dependencies, no such head is a prototype).  Where the unit has an
  # enabling site, its position decides, as above.
  my $doc = eval { $at->top } or return 0;
  return @{ $self->{_sig_feature_sites}{ refaddr $doc } || [] }
      || @{ $self->_feature_import_sites($doc, 'signatures') } ? 0 : 1;
}

# A named parameter is a sigil followed by a word character -- but a LONE `_`
# after a sigil is not one: `($_)`, `($$_)`, `(\@_)` are prototypes with a
# `_` slot (#260), and perl refuses `$_` as a signature parameter.  `$_x` is
# still a name.
sub proto_text_has_named_params {
  my ($text) = @_;
  return 0 unless defined $text;
  (my $inner = $text) =~ s/^\s*\(\s*//;
  $inner =~ s/\s*\)\s*$//;
  return $inner =~ /[\$\@\%](?!_(?!\w))\w/ ? 1 : 0;
}

sub _sub_head {
  my ($self, $stmt) = @_;
  my ($name, $prototype, $is_signature_syntax, $block) = ('', '', 0, undef);
  for my $child ($stmt->children) {
    my $ref = ref($child);
    if ($ref eq 'PPI::Token::Word' && $child->content ne 'sub'
        && $child->content ne 'my' && $child->content ne 'our'
        && $child->content ne 'state') {
      $name .= $child->content unless $block;
    }
    elsif ($ref eq 'PPI::Token::Prototype') {
      $prototype = $child->content;
      # PPI GIVES THE SAME SOURCE BOTH SHAPES (task #455): with
      # `use feature "signatures"` in force it lexes `($x, @r)` as a
      # PPI::Structure::Signature, otherwise the identical text is a
      # PPI::Token::Prototype.  That distinction is perl's own and PPI is
      # RIGHT to make it — `perl-tests/signatures.t:17` asserts it directly:
      #
      #     sub t000 ($a) { $a || "z" }        # line 17, feature NOT yet on
      #     is &t000(456), 123, "(\$a) not signature when not enabled";
      #
      # with `use feature "signatures"` only at line 32, so `$a` in that body
      # is the package `our $a = 123`, NOT a parameter.  A purely textual rule
      # here breaks that row — measured, which is why this is not one.
      #
      # What PPI gets wrong is only the BOUNDARY: its feature tracking starts
      # at the line AFTER the pragma, so a sub sharing the pragma's own line
      # comes back as a Token::Prototype and was emitted through the
      # old-prototype path — the params became a raw CL lambda list
      # (`($x &rest @r)`) instead of arity-checked bindings from @_, and an
      # empty slurpy then interpolated as an uninitialized value where perl is
      # silent.  So the repair is exactly that boundary: named params, and an
      # enabling pragma at or before this statement.
      $is_signature_syntax = $self->head_is_signature($prototype, $stmt);
    }
    elsif ($ref eq 'PPI::Structure::Signature') {
      # Perl 5.20+ signature (when 'use feature "signatures"' is used)
      $prototype = $child->content;
      $is_signature_syntax = 1;
    }
    elsif ($ref eq 'PPI::Structure::Block') {
      $block = $child;
    }
  }
  return ($name, $prototype, $is_signature_syntax, $block);
}

# THE prototype TEXT a named definition carries at run time — what perl's
# `prototype(\&f)` answers — or undef (task #2533).  ONE reading, asked by
# both p-sub printers (Parser2's _sub_facts, v1's _process_sub_statement)
# for the `:prototype` fact the p-sub macro registers:
#   * a `:prototype(…)` attribute (the from_attr record the pre-pass left,
#     its text with whitespace removed) wins — it is perl's prototype even
#     when the parenthesised list after it is a signature;
#   * else the head's Token::Prototype text (prototype_token_text: parens off,
#     whitespace KEPT as perl does, `()` → ''), unless it is a SIGNATURE: with the feature
#     in force at this statement (#455's boundary) EVERY paren list is one;
#   * a Structure::Signature, or no parens at all, is no prototype: undef.
# The ATTRIBUTES a named sub definition carries at run time (task #3162):
# every `:NAME` / `:NAME(ARGS)` on the statement except a prototype (that one
# is sub_proto_text's).  The ONE reading both p-sub printers ask for the
# `:attributes` fact; empty list = no fact.
sub sub_attr_names {
  my ($self, $stmt) = @_;
  return map { $_->content }
         grep { $_->isa('PPI::Token::Attribute') && $_->content !~ /\Aprototype\(/ }
         $stmt->schildren;
}

# THE PACKAGE A NAMED SUB'S CODE RUNS IN (task #4941; ir-spec 2b.2a
# `:package`).  perl runs a sub's body in the package it was COMPILED in
# (CopSTASH: caller's package, a string eval, a symbolic name, Test::More's
# importer check), not the package its NAME is installed in: `sub K::m {...}`
# written in package main runs in main.  The runtime's p-sub takes the home
# from the NAME's symbol, so it needs the compiling package only where the two
# differ -- a qualified name into another package, or a forced-main name
# (`sub ENV {}` in package Q is main::ENV, #4163) written outside main.
# Answers that package's perl name, or undef when the name is the compiling
# package's own.  The ONE reading both p-sub printers ask.
sub sub_code_package {
  my ($self, $name) = @_;
  return undef if !defined $name || !$self->environment;
  my $cur = $self->environment->current_package // 'main';
  (my $n = $name) =~ s/'/::/g;
  my $home;
  if ($n =~ /\A(.*)::[^:]*\z/s) {
    ($home = $1) =~ s/\A(?:(?:main)?::)+//;
    $home = 'main' if $home eq '';
  } elsif (Pl::Environment::forced_main_name($n)) {
    $home = 'main';
  } else {
    return undef;
  }
  return $home eq $cur ? undef : $cur;
}

# The package an element compiles in.  A `package NAME;` statement governs its
# following siblings; a `package NAME { … }` block governs its contents.  Walk
# out through the enclosing nodes, checking the preceding siblings at each
# level and then the parent itself; under none, ROOT (an eval's package) or main.
sub package_of_element {
  my ($el, $root) = @_;
  for (my $n = $el; $n; $n = $n->parent) {
    for (my $p = $n->sprevious_sibling; $p; $p = $p->sprevious_sibling) {
      # A `package NAME { ... }` BLOCK governs only its own contents, never
      # the statements after it (task #3870: index.t's `package o { use
      # overload ... }` put the file's later `use constant`s in `o`).
      next if ref $p && $p->isa('PPI::Statement::Package')
              && grep { $_->isa('PPI::Structure::Block') } $p->schildren;
      return $p->namespace
        if ref $p && $p->isa('PPI::Statement::Package') && $p->namespace;
    }
    my $par = $n->parent or last;
    return $par->namespace
      if $par->isa('PPI::Statement::Package') && $par->namespace;
  }
  return $root // 'main';
}

sub sub_proto_text {
  my ($self, $stmt) = @_;
  my $name = $stmt->name;
  if (defined $name && $self->environment) {
    my $rec = $self->environment->raw_prototype($name);
    return $rec->{attr_text} if $rec && $rec->{from_attr} && defined $rec->{attr_text};
  }
  my ($tok) = grep { $_->isa('PPI::Token::Prototype') } $stmt->children;
  return undef unless $tok;
  return undef if $self->head_is_signature($tok->content, $stmt);
  return prototype_token_text($tok);
}

# The prototype TEXT of a PPI::Token::Prototype exactly as perl reports it:
# the characters between the parens, WHITESPACE KEPT (probed 5.40.3:
# `sub f ( $ ; $ )` answers ' $ ; $ ' -- PPI's own ->prototype strips it).
# Also asked by PExpr for an anonymous `sub ($) {…}`.
sub prototype_token_text {
  my ($tok) = @_;
  (my $c = $tok->content) =~ s/\A\(//;
  $c =~ s/\)\z//;
  return $c;
}

# The sub's prototype RECORD (the sig_info every caller reads through
# get_prototype), from its head.  Default: -1 = "unknown/list" — the sub
# takes any number of args; only an explicit prototype/signature narrows it.
# Signature syntax is ALWAYS parsed as a signature, never as an old-style
# prototype — even all-anonymous forms like ($) or ($, $) that would
# otherwise look like one.  Empty () => min 0.
sub _sub_sig_info {
  my ($self, $stmt, $prototype, $is_signature_syntax) = @_;
  my $sig_info = { params => [], min_params => -1, is_proto => 0 };
  if ($is_signature_syntax) {
    my $inner = $prototype;
    $inner =~ s/^\s*\(\s*//;
    $inner =~ s/\s*\)\s*$//;
    $sig_info = $self->_parse_signature($inner, $stmt);
  } elsif ($prototype) {
    $sig_info = $self->parse_prototype_or_signature($prototype, $stmt);
  }
  return $sig_info;
}

# Register a named sub's prototype record and its declaration site.  A
# :prototype-attribute proto (from_attr, registered by
# _extract_prototype_attributes) is applied at compile time in perl — keep it
# when this definition carries no inline prototype/signature of its own.
# The SITE goes with the declaration: a bareword call site decides
# call-vs-string by asking whether the declaration is above it (task #266),
# and an entry with no site is read as the old whole-file answer — so this
# seam must supply one too, or a sub lowered through here would silently
# neuter the position test for its own name.
sub _register_sub_prototype {
  my ($self, $stmt, $name, $sig_info, $prototype, $is_signature_syntax, $site_flags) = @_;
  return unless $name;
  my $prev = $self->environment->raw_prototype($name);
  my $pkg  = $self->environment->current_package();
  my $site = Pl::PExpr::TokenUtils::decl_site($stmt);
  # What an eval text's sub says about its fact (eval_text_sub_facts): a
  # guarded one holds only where no earlier fact does (`if_undefined`), a
  # bodiless one is a forward declaration (Environment::_site_chain).
  $site = { %$site, %$site_flags } if $site_flags && $site;
  # A `:prototype(…)` attribute IS the prototype, even beside an inline one
  # or a signature (perl: "Prototype '$$' overridden by attribute") — never
  # overwrite its record (s500a, #2533: the signature spelling used to).
  if (!($prev && $prev->{from_attr})) {
    # The declaring package goes with the prototype as it goes with the
    # declaration below (task #421).
    $self->environment->add_prototype($name, $sig_info, $pkg, $site);
  }
  $self->environment->add_declared_sub($name, $pkg, $site);
}

sub _process_sub_statement {
  my $self = shift;
  my $stmt = shift;

  my ($name, $prototype, $is_signature_syntax, $block) = $self->_sub_head($stmt);

  # At file scope, route named sub definitions to the DEFINITIONS bucket, in
  # SOURCE ORDER alongside use/BEGIN/require.  This reproduces Perl's compile-time
  # stream: a `use`/`BEGIN` sees exactly the subs written BEFORE it and none
  # written after.  (The old policy routed subs to the `declarations` bucket,
  # which assembles before `definitions`, so every sub ran before every use/BEGIN
  # — breaking any module that introspects the package's subs at use-time, e.g.
  # Moo::Role's make_role.  See docs/declaration-ordering-fix-plan.md.)
  # Forward references (a runtime `foo()` or `\&foo` written before `sub foo`)
  # still resolve: the compile-time stream is assembled before the runtime stream
  # (C1), and the `p-declare-sub` stub (unshifted into declarations below) covers
  # a `\&foo` taken inside an earlier BEGIN.
  # Inside subs (in_subroutine > 0), nested NAMED subs are hoisted to the
  # definitions bucket (at indent 0) so they are available before the outer
  # sub runs.  Their state variables use defvar (global special) instead of
  # let (lexical) so the inner sub can reference them from outside the let.
  #
  # Exception: when inside a let block (_let_bound_vars non-empty), the sub
  # must be emitted in-place so its lambda closes over the let-bound lexical
  # variables (e.g. $x__lex__N renamed for closure capture).  p-declare-sub
  # still goes to declarations for forward-reference support.
  my $is_nested_named = $name && $self->environment->in_subroutine > 0
                        && !%{$self->lex_home->{_let_bound_vars} // {}};
  my $old_bucket = $self->_cur_bucket;
  my $old_indent = $self->indent_level;
  # Where this sub's form starts in `definitions`: a compile-time form in its
  # body is hoisted to there (_with_bucket, #6003; spliced in at the end).
  local $self->{_open_sub_form} = $self->{_open_sub_form};
  my $own_form;
  if ($self->environment->in_subroutine == 0 && !%{$self->lex_home->{_let_bound_vars} // {}}) {
    $self->_cur_bucket('definitions');
    my $defs = $self->_sections->[$self->_cur_section]{definitions};
    $own_form = $self->{_open_sub_form} = [$defs, scalar @$defs, []];
  } elsif ($is_nested_named) {
    # A nested NAMED sub must be hoisted OUT of the enclosing sub's form so it is
    # installed independently (callable before the outer runs).  The hoist works
    # by emitting it into a DIFFERENT bucket than the one currently open for the
    # enclosing top-level sub — otherwise its lines interleave inside the outer's
    # parens.  Top-level subs now live in `definitions`, so nested subs go to
    # `declarations` (assembled earlier, separate array → clean separation).
    $self->_cur_bucket('declarations');
    $self->indent_level(0);
  }

  # Emit Perl code as comment
  my $perl_code = $stmt->content;
  $perl_code =~ s/\{.*\}$/{ ... }/s;  # Abbreviate body
  $perl_code =~ s/\n/ /g;
  $self->_emit(";; $perl_code");

  # Parse prototype/signature (the shared head reader; see _sub_sig_info).
  my $sig_info = $self->_sub_sig_info($stmt, $prototype, $is_signature_syntax);

  # A real Perl signature (feature "signatures"), not an old-style prototype.
  # When set, args are flattened into @_, arity is checked with Perl's exact
  # error message, and the named params are bound from @_ (see below).
  my $is_sig = $is_signature_syntax && !$sig_info->{is_proto};

  # Partition signature params into required / optional / slurpy and derive the
  # arity bounds.  Used both for the arity check and the @_-based binding.
  my (@sig_req, @sig_opt, $sig_slurpy);
  if ($is_sig) {
    for my $param (@{$sig_info->{params}}) {
      my $pname = $param->{name};
      if ($pname =~ /^[\@\%]/)          { $sig_slurpy = $pname; }
      elsif (defined $param->{default_cl}) { push @sig_opt, $param; }
      else                              { push @sig_req, $param; }
    }
  }
  my $sig_min  = scalar @sig_req;
  my $sig_max  = $sig_slurpy ? 'nil' : ($sig_min + scalar @sig_opt);
  my $sig_flex = (@sig_opt || $sig_slurpy) ? 't' : 'nil';
  # A slurpy %hash must receive an EVEN number of leftover args (perl dies
  # "Odd name/value argument for subroutine ..."): pass the index where the
  # hash's args start so p-check-arity can verify evenness.
  my $sig_hash_start = ($sig_slurpy && $sig_slurpy =~ /^\%/)
                     ? ($sig_min + scalar @sig_opt) : 'nil';

  # Store in environment for later use by PExpr (+ the declaration site).
  $self->_register_sub_prototype($stmt, $name, $sig_info, $prototype, $is_signature_syntax);

  # Build parameter list for defun
  my @param_names;
  my @optional_params;
  my $in_optional = 0;

  for my $param (@{$sig_info->{params}}) {
    my $pname = $param->{name};

    # For old-style prototypes, skip ALL params - body uses @_ directly
    # (We still store proto_type for auto-boxing at call sites)
    next if $sig_info->{is_proto};

    if (defined $param->{default_cl}) {
      # Parameter with default goes to &optional
      push @optional_params, { name => $pname, default => $param->{default_cl} };
      $in_optional = 1;
    }
    elsif ($pname =~ /^[\@\%]/) {
      # Slurpy parameter - use &rest
      push @optional_params, { name => $pname, rest => 1 };
    }
    elsif ($in_optional) {
      # After seeing optional, all are optional
      push @optional_params, { name => $pname, default => 'nil' };
    }
    else {
      # Required parameter
      push @param_names, $pname;
    }
  }

  # Build the parameter string
  # CL order: required &optional &rest &key
  my $params_cl = join(' ', @param_names);

  if (@optional_params) {
    my @opt_strs;
    my $rest_param;

    for my $opt (@optional_params) {
      if ($opt->{rest}) {
        $rest_param = $opt->{name};
      }
      else {
        push @opt_strs, "($opt->{name} $opt->{default})";
      }
    }

    # &optional comes before &rest
    if (@opt_strs) {
      $params_cl .= ' &optional ' . join(' ', @opt_strs);
    }

    # &rest before &key
    if ($rest_param) {
      $params_cl .= ' &rest ' . $rest_param;
    }
  }

  # If no explicit parameters, add &rest %_args to capture arguments
  # Then convert to @_ vector so shift/pop work correctly
  # wantarray is handled via *wantarray* dynamic variable (set by caller)
  my $needs_args_conversion = 0;
  if (!@param_names && !@optional_params) {
    $params_cl = '&rest %_args';
    $needs_args_conversion = 1;
  }

  # Real signatures: discard the CL-lambda param list built above and instead
  # capture every arg via &rest, then flatten + arity-check + bind from @_.
  # This makes foo(@arr) flatten correctly and gives Perl's exact arity error.
  if ($is_sig) {
    $params_cl = '&rest %_args';
    $needs_args_conversion = 0;   # we emit our own @_ binding below
  }

  # Perl package-qualified name for the arity error message ("main::foo").
  my $sig_qname;
  if ($is_sig) {
    my $pkg = $self->environment->current_package();
    my $bn  = $name ne '' ? $name : '__ANON__';
    $sig_qname = ($bn =~ /::/) ? $bn
               : ($pkg eq 'main' ? "main::$bn" : "$pkg\::$bn");
  }

  # Find state declarations in the block (they need special handling)
  my @state_vars;
  if ($block) {
    my @all_decls = @{$self->_find_all_declarations($block)};
    my %seen;
    @state_vars = grep { !$seen{$_}++ }
                  map { $_->{var} }
                  grep { $_->{type} eq 'state' } @all_decls;
  }

  # If we have state vars, wrap defun in a let for persistent storage.
  # Use unique CL names ($state--subname--varname--N) to avoid colliding with
  # any defvar declarations at file scope, which would make the symbol SPECIAL
  # and turn the lexical let into a dynamic binding that evaporates after load.
  #
  # Exception: when the block contains inner NAMED subs (which will be hoisted
  # to the definitions bucket), use defvar (global special) for state vars so
  # the hoisted inner subs can reference them without being inside the let scope.
  my %state_renames;
  my $use_defvar_state = 0;
  if (@state_vars) {
    my $sub_slug = $name ? $name : 'anon';
    $sub_slug =~ s/[^a-zA-Z0-9]/-/g;
    $use_defvar_state = $block && $self->_block_has_inner_named_subs($block);
    my @bindings;
    for my $var (@state_vars) {
      # Strip sigil for the slug part, keep sigil for the CL name
      my ($sigil, $bare) = ($var =~ /^([\$\@\%])(.+)$/);
      $bare //= $var; $sigil //= '$';
      my $bare_slug = $bare; $bare_slug =~ s/[^a-zA-Z0-9]/-/g;
      my $unique = sprintf("%sstate__%s__%s__%d",
                           $sigil, $sub_slug, $bare_slug, ++$state_var_counter);
      $state_renames{$var} = $unique;
      # Initialize state var to an appropriate empty container by sigil.
      # $ → box(nil) so p-pre++/p-post++ work even before init guard fires.
      # @ → empty adjustable vector; % → empty hash table.
      my $init_val = $sigil eq '$' ? '(make-p-box nil)'
                   : $sigil eq '@' ? '(make-array 0 :adjustable t :fill-pointer 0)'
                   :                 '(make-hash-table :test (quote equal))';
      if ($use_defvar_state) {
        # Emit as global defvar so inner named subs can access outside the let.
        # Save/restore bucket+indent to emit at top level in declarations.
        my $saved_b = $self->_cur_bucket; my $saved_i = $self->indent_level;
        $self->_cur_bucket('declarations'); $self->indent_level(0);
        $self->_emit(global_decl_form("$unique", "$init_val"));
        $self->_emit(global_decl_form("${unique}__init", "nil"));
        $self->_cur_bucket($saved_b); $self->indent_level($saved_i);
      } else {
        push @bindings, "($unique $init_val)";
        push @bindings, "(${unique}__init nil)";
      }
    }
    if (!$use_defvar_state) {
      $self->_emit("(let (" . join(" ", @bindings) . ")");
      $self->indent_level($self->indent_level + 1);
    }
  }

  # User-defined subs get p- prefix to avoid conflicts with CL built-ins
  # Use p-sub macro to wrap in eval-when for BEGIN block visibility
  # Wrap body in (block nil ...) so p-return works
  # Handle qualified names: A::foo -> A::p-foo (not p-A::foo)

  my $cl_sub_name = $self->_qualified_sub_to_cl($self->_in_block_sub_name($name));

  # All named subs get a p-declare-sub stub in the declarations bucket.
  # This ensures forward references (e.g. \&foo in a BEGIN block before
  # 'sub foo {}' in source) always resolve, regardless of source order.
  # The declarations bucket is assembled before definitions in the output.
  # p-declare-sub is idempotent: it only creates the stub if the real
  # definition hasn't loaded yet.
  if ($name) {
    my $form = $block ? declare_sub_form($cl_sub_name, $block)
                      : predeclare_sub_form($cl_sub_name);
    unshift @{$self->_sections->[$self->_cur_section]{declarations}},
            "(" . join(" ", @$form) . ")";
  }

  # Forward declaration: sub name; or sub name ($); or sub name : attrs;
  # The stub is in the declarations bucket; the STASH ENTRY perl makes here
  # is the `:forward` form at the declaration's own position (#4583).
  unless ($block) {
    $self->_cur_bucket($old_bucket);
    $self->_emit("(" . join(" ", @{ declare_sub_form($cl_sub_name, 0) }) . ")")
      if $name;
    return;
  }

  # The facts plist sits at a FIXED position after the lambda list (task
  # #1035 step 3, ir-spec 2b.2a): v1 proves none of those facts, so it prints
  # the empty plist -- a consumer reads the slot by position, never by shape --
  # plus the DECLARED `:prototype` text, which the macro registers (#2533),
  # and the package the body runs in when it is not the name's (#4941).
  $self->_emit("(p-sub $cl_sub_name ($params_cl)"
               . _sub_facts_slot($self->sub_proto_text($stmt), [$self->sub_attr_names($stmt)],
                                 $self->sub_code_package($name)));
  $self->indent_level($self->indent_level + 1);

  # Number of wrapper forms ((let ...)/(let* ...)) opened for a signature sub,
  # so the close section emits exactly that many ')'.
  my $sig_wrap_closes = 0;

  if ($is_sig) {
    # (p-args-body ...) — flatten %_args into @_ (foo(@arr) spreads); see the
    # p-args-body macro in cl/pcl-runtime.lisp.
    $self->_emit("(p-args-body");
    $self->indent_level($self->indent_level + 1);
    $sig_wrap_closes++;
    # Arity check BEFORE any binding (a too-few call must not index past @_).
    $self->_emit("(p-check-arity \"$sig_qname\" (length \@_) $sig_min $sig_max $sig_flex $sig_hash_start)");
    # Bind the named params positionally from @_ via a sequential let*
    # (so an optional default can reference an earlier param, e.g. $r = f($c)).
    #
    # Each scalar param is copied into a FRESH box via p-copy-scalar-arg: Perl
    # params are copies of @_ (`my ($x)=@_`), so the param must be its own
    # mutable box.  The param names are also registered in _let_bound_vars (see
    # below) so the body's `$x = ...` lowers to p-my-= (box-set) instead of
    # p-scalar-= — the latter's (proclaim special) would globalise the param and
    # make the write a silent no-op.  See docs/variable-declarations-spec.md §4.1.
    my @binds;
    my @sig_param_names;
    my @local_wraps;          # `local $G = …` defaults: localise $G for the body
    my $idx = 0;
    for my $p (@sig_req) {
      push @binds, "($p->{name} (p-copy-scalar-arg (aref \@_ $idx)))";
      push @sig_param_names, $p->{name};
      $idx++;
    }
    for my $p (@sig_opt) {
      # `=` applies the default only when the arg is absent; `//=` also when the
      # supplied arg is undef; `||=` also when it is false.  The `and` short-
      # circuits so an absent arg never indexes past @_.
      my $op    = $p->{default_op} // '=';
      # `p-arg-supplied-p` and not `(> (length @_) N)` — the availability test
      # is named so CL's `>` stops being a head in the IR (#1175, family 2).
      my $avail = "(p-arg-supplied-p \@_ $idx)";
      my $cond  = $op eq '//=' ? "(and $avail (%pcl-definedp (aref \@_ $idx)))"
                : $op eq '||=' ? "(and $avail (p-true-p (aref \@_ $idx)))"
                :                $avail;
      # A supplied argument is COPIED (the parameter is its own box); a taken
      # default is STORED the way `my $n = DEFAULT` stores (p-box-init =
      # box-set into a fresh box): an array becomes its count, a hash its
      # count, a reference stays a reference (#4782; ir-spec §5.2).
      push @binds,
        "($p->{name} (if $cond (p-copy-scalar-arg (aref \@_ $idx))"
        . " (p-box-init $p->{default_cl})))";
      push @sig_param_names, $p->{name};
      push @local_wraps, { var => $p->{local_var}, name => $p->{name}, idx => $idx }
        if $p->{local_var};
      $idx++;
    }
    if ($sig_slurpy) {
      my $fn = $sig_slurpy =~ /^\@/ ? 'p-sig-rest-array' : 'p-sig-rest-hash';
      push @binds, "($sig_slurpy ($fn \@_ $idx))";
    }
    if (@binds) {
      $self->_emit("(let* (" . join(' ', @binds) . ")");
      $self->indent_level($self->indent_level + 1);
      $sig_wrap_closes++;
    }
    # `local $G = RHS` default: localise $G to the param's value (= RHS) when the
    # default was taken, restored on sub exit via CL dynamic unwinding.  When an
    # arg was supplied the default did not run, so $G is rebound to itself (a
    # no-op rebinding that restores to the same box).  See spec §4.2.
    for my $lw (@local_wraps) {
      $self->_emit("(let (($lw->{var} (if (p-arg-supplied-p \@_ $lw->{idx})"
                 . " $lw->{var}"
                 . " (p-box-for-local (unbox $lw->{name})))))");
      $self->indent_level($self->indent_level + 1);
      $sig_wrap_closes++;
    }
    # Scalar params are lexical 'my'-style boxes: record them so _emit rewrites
    # their (p-scalar-= ...) to (p-my-= ...) for the duration of the body.
    $self->{_sig_param_names} = \@sig_param_names;
  }
  # If using %_args, convert to @_ vector (p-args-body macro binds @_)
  elsif ($needs_args_conversion) {
    $self->_emit("(p-args-body");
    $self->indent_level($self->indent_level + 1);
  }

  $self->_emit("(block nil");
  $self->indent_level($self->indent_level + 1);

  # Sub-body void regime: bind *wantarray* to :void ONCE around the whole body
  # instead of wrapping every non-tail statement.  Nested if/while/for blocks
  # inherit this dynamic binding; the tail (implicit return) restores the
  # caller's context via *pcl-caller-wantarray* (see the wrap site in
  # _process_expression_statement).  wa_void_active tells statement emitters the
  # ambient is already :void so they can trust it.
  $self->_emit("(let ((*wantarray* :void))");
  $self->indent_level($self->indent_level + 1);

  # Track that we're inside a subroutine (for shift/pop @_ vs @ARGV)
  $self->environment->in_subroutine($self->environment->in_subroutine + 1);

  if ($block) {
    local $self->environment->{wa_void_active} = 1;
    # A named sub in a phase block is called from any file, as every sub is:
    # its body names its own (Parser2::_lower_body_regime does it for the rest).
    $self->_emit("($_->[0] $_->[1])")
      for $self->{_phase_loc} ? Pl::Parser2::_body_file_form($self) : ();
    # Wrap sub body with let for local variable declarations.
    # Pass state_vars so _with_declarations knows to skip them.
    # Also set rename map in environment so ExprToCL remaps $x -> $state--sub--x--N.
    local $self->{_current_state_vars} = { map { $_ => 1 } @state_vars };
    my $saved_renames = $self->environment->state_var_renames;
    $self->environment->state_var_renames(\%state_renames) if %state_renames;
    # Register scalar signature params so the body's `$param = ...` is rewritten
    # to p-my-= (box-set) by _emit, not p-scalar-=.  Kept in a SEPARATE set from
    # _let_bound_vars: the latter gates nested-named-sub hoisting (a sub inside a
    # `let` body stays inline to capture the lexicals), and params must NOT flip
    # that gate — an independently-called inner named sub must still hoist.
    local $self->{_sig_param_lexicals} = {
      %{$self->{_sig_param_lexicals} // {}},
      map { $_ => 1 } @{$self->{_sig_param_names} // []},
    };
    delete $self->{_sig_param_names};
    # Save package stack: inline 'package NAME;' inside a sub body must not leak
    my $saved_pkg_stack = [@{$self->environment->package_stack}];
    $self->_with_declarations($block, sub {
      $self->_process_block($block);
    }, 1);  # is_sub_body=1: enable two-phase scoped block
    # An EMPTY body (`sub f ($x) { }`) is the empty list in list context, undef
    # in scalar — a bare `return;`'s value, read in the CALLER's context because
    # the :void regime is bound here (#2680 / #752; Parser2::_empty_value_form
    # is the v2 twin).
    $self->_emit("(p-return-empty *pcl-caller-wantarray*)")
      if !grep { $_->significant && !$_->isa('PPI::Statement::Null') } $block->schildren;
    # Restore package stack in case of inline package switches inside the sub
    $self->environment->package_stack($saved_pkg_stack);
    $self->environment->state_var_renames($saved_renames);
  }
  else {
    $self->_emit("nil");
  }

  # Leaving subroutine
  $self->environment->in_subroutine($self->environment->in_subroutine - 1);

  $self->indent_level($self->indent_level - 1);
  $self->_emit(")");  # close (let ((*wantarray* :void)))

  $self->indent_level($self->indent_level - 1);
  $self->_emit(")");  # close block

  if ($is_sig) {
    for (1 .. $sig_wrap_closes) {
      $self->indent_level($self->indent_level - 1);
      $self->_emit(")");  # close signature let / let*
    }
  }
  elsif ($needs_args_conversion) {
    $self->indent_level($self->indent_level - 1);
    $self->_emit(")");  # close let
  }

  $self->indent_level($self->indent_level - 1);
  $self->_emit(")");  # close defun

  # Close state vars let (only when using lexical let, not defvar)
  if (@state_vars && !$use_defvar_state) {
    $self->indent_level($self->indent_level - 1);
    $self->_emit(")");
  }

  $self->_emit("");

  # The compile-time forms hoisted out of the body go ahead of the form.
  splice @{ $own_form->[0] }, $own_form->[1], 0, @{ $own_form->[2] }
    if $own_form && @{ $own_form->[2] };

  # Restore previous bucket and indent (indent was saved for hoisted inner subs)
  $self->_cur_bucket($old_bucket);
  $self->indent_level($old_indent) if $is_nested_named;
}


# Process package declaration
# `package NAME VERSION [{...}]` sets $NAME::VERSION to VERSION (perlfunc).
# Emit the qualified $VERSION box (defvar, idempotent — the cross-package dedup
# scan keys on the same `(defvar PKG::$var` shape) plus the assignment.  Numeric
# version literals (`11`, `1.23`) are emitted as CL numbers; anything else
# (v-strings) falls back to a string, which stringifies the same way for the
# common comparisons.
sub _emit_package_version {
  my ($self, $pkg_name, $version) = @_;
  return unless defined $version && $version ne '';
  # PPI's ->version returns the BLOCK content (`{ ... }`) for a block-form
  # `package Foo { ... }` with no version, so only accept genuine version
  # literals: an optional leading `v`, digits, dots and underscores.
  return unless $version =~ /^v?\d+(?:[._]\d+)*$/;
  (my $prefix = $self->_cl_pkg_designator($pkg_name)) =~ s/^://;
  my $sym = "$prefix\::\$VERSION";
  my $ver_cl = ($version =~ /^\d+(?:\.\d+)?$/) ? $version : "\"$version\"";
  # NOTE: Perl sets $NAME::VERSION at COMPILE time (visible even on a source line
  # BEFORE the `package` statement).  PCL emits it in source order, so the
  # value is correct from the `package` statement onward — which covers the
  # normal "read $VERSION after the module is loaded" case but not the rare
  # read-before-declaration-in-the-same-unit pattern (perl-tests package_block.t
  # test 2).  Matching that needs cross-section BEGIN-phase emission.
  $self->_emit("(eval-when (:compile-toplevel :load-toplevel :execute)");
  $self->_emit("  " . global_decl_form("$sym", "(make-p-box nil)") . ")");
  $self->_emit("(p-scalar-= $sym $ver_cl)");
}

sub _process_package_statement {
  my $self = shift;
  my $stmt = shift;

  my $pkg_name = $stmt->namespace // 'main';
  my $pkg_version = eval { $stmt->version };

  # Register package as a known class/package for method call resolution
  $self->environment->add_package($pkg_name);

  # Check for block form: package Foo { ... }
  my $block;
  for my $child ($stmt->schildren) {
    if (ref($child) eq 'PPI::Structure::Block') {
      $block = $child;
      last;
    }
  }

  if ($block) {
    # Block form: push package, process block, pop
    if ($self->environment->in_subroutine > 0) {
      # Inside a function body: emit package setup INLINE (no new section, no
      # in-package).  Using (in-package ...) here would change the CL reader's
      # package context for the rest of the file, corrupting all subsequent code.
      # Instead we:
      #   1. Emit (p-defpackage) and (defclass) inline.
      #   2. Temporarily increment _block_depth so _process_sub_statement emits
      #      fully-qualified names like |Point|::p-new (not just p-new).
      #      p-sub already handles qualified names via symbol-package.
      #   3. At runtime (when the enclosing function is called) the eval-when
      #      :execute semantics kick in and the package + methods are created in
      #      the right order within the same call.
      my $saved_pkg_stack = [@{$self->environment->package_stack}];

      my $cl_pkg = $self->_cl_pkg_designator($pkg_name);
      my $cl_class = $self->_pkg_to_clos_class($pkg_name);

      $self->_emit(";;; inline package $pkg_name");
      $self->_emit("(p-defpackage $cl_pkg)");
      $self->_emit(";; CLOS class for MRO");
      $self->_emit("(p-defclass $cl_class () ())");
      $self->_emit("(p-set-current-package $cl_pkg \"$pkg_name\")");
      $self->_emit("");

      $self->environment->push_package($pkg_name);
      $self->_emit_package_version($pkg_name, $pkg_version);
      # Increment _block_depth so sub names become fully qualified (e.g. |Point|::p-new)
      $self->_block_depth($self->_block_depth + 1);

      for my $child ($block->schildren) {
        $self->_process_element($child);
      }

      $self->_block_depth($self->_block_depth - 1);
      $self->environment->pop_package();
      $self->environment->package_stack($saved_pkg_stack);
    }
    else {
      # Top-level block form: push package, process block, pop
      $self->_emit_package_preamble($pkg_name);
      $self->environment->push_package($pkg_name);
      $self->_emit_package_version($pkg_name, $pkg_version);

      # Process the block contents
      for my $child ($block->schildren) {
        $self->_process_element($child);
      }

      $self->environment->pop_package();
      # Switch back to previous package: open a new section with in-package in preamble
      my $prev_pkg = $self->environment->current_package();
      my $cl_prev  = $self->_cl_pkg_designator($prev_pkg);
      $self->_open_section($prev_pkg);
      $self->_cur_bucket('runtime');
      $self->_with_bucket('preamble', sub {
        $self->_emit("(in-package $cl_prev)");
        $self->_emit(";;; end package $pkg_name");
        $self->_emit("");
      });
      # Restore the runtime current-package to the enclosing package.
      $self->_emit("(p-set-current-package $cl_prev \"$prev_pkg\")");
    }
  }
  else {
    # Simple form: package Foo;
    # This changes the current package until another package declaration
    if ($self->environment->in_subroutine > 0) {
      # Inside a sub body: just update the environment.
      # Do NOT emit (in-package) or open a new section — that would break the
      # SBCL reader's package context and corrupt the section/bucket structure.
      # The environment's current_package is used by codegen (e.g. 1-arg bless).
      $self->environment->push_package($pkg_name);
      # Reflect the package switch at runtime too (caller()/__PACKAGE__ case).
      # The setf is restored on sub exit via p-sub's dynamic binding.
      $self->_emit("(p-set-current-package " . $self->_cl_pkg_designator($pkg_name) .
                   " \"$pkg_name\")");
      $self->_emit_package_version($pkg_name, $pkg_version);
    } else {
      $self->_emit_package_preamble($pkg_name);
      $self->environment->push_package($pkg_name);
      $self->_emit_package_version($pkg_name, $pkg_version);
      # Note: no pop - package remains active until next package declaration
    }
  }
}


# Emit CL package preamble (defpackage + in-package)
# Uses pipe-quoting for package names with :: or that conflict with CL symbols
# Also emits a CLOS class for MRO tracking (inheritance)
# The CL package designator codegen uses for a Perl package name.  Names with
# :: (or that collide with CL symbols) are pipe-quoted so the reader preserves
# case; plain single-segment names are emitted bare and the reader upcases them.
# Single source of truth — used wherever a (p-defpackage ...) / in-package form
# or a runtime package reference is emitted.
# The declaration of an `our` variable's package cell from inside a sub: ONE
# spelling for `our $x` and `local our $x` (#3240 -- the `local our` copy built
# "Foo::Bar::$x" from the RAW package name, which the reader rejects as too
# many colons, so a whole file failed to LOAD).  The package prefix comes from
# _cl_pkg_designator, the variable through cl_sym (#418's non-ASCII rule).
sub _our_cell_decl {
  my ($self, $pkg, $var) = @_;
  (my $prefix = $self->_cl_pkg_designator($pkg)) =~ s/^://;
  my $sigil = substr($var, 0, 1);
  my $init = $sigil eq '$' ? '(make-p-box nil)'
           : $sigil eq '@' ? '(make-array 0 :adjustable t :fill-pointer 0)'
           : $sigil eq '%' ? "(make-hash-table :test 'equal)"
           : die "PCL: _our_cell_decl: no cell for sigil '$sigil' of $var\n";
  return global_decl_form("${prefix}::" . cl_sym($var), $init);
}

sub _cl_pkg_designator {
  my ($self, $pkg_name) = @_;
  # Only MULTI-segment names need pipe-quoting (to preserve the '::' and case).
  # Single-segment names are upcased by the reader (:Class -> CLASS), which is
  # exactly what the runtime's perl-pkg-to-cl-pkg-name does and what bareword
  # call qualifiers (Class::pl-foo) resolve to — so they MUST stay bare to agree.
  # (The old `class/error/method/function` special-case existed only because
  # `(defclass class ...)` collided with CL:CLASS; CLOS class names are now
  # plc-prefixed, so escaping the *package* name here is redundant and actually
  # caused a :|Class| vs CLASS mismatch.)
  # A name carrying a NON-ASCII character is quoted too (#418): a bare token's
  # characters go through the reader's NFKC normalisation, so `:ＦＯＯ` names
  # the package "foo" that no runtime string ever spells.  Pl::CLForm::cl_pkg
  # is the one place that rule lives.
  return ':' . cl_pkg($pkg_name);
}

# The package-qualified CL symbol for a package's @ISA array, e.g.
# Dog::@ISA for single-segment, |Foo::Bar|::@ISA for multi-segment.  Built from
# the package designator so it reads into the SAME package the runtime resolves
# via perl-pkg-to-cl-pkg-name (and that %pcl-isa-ancestry searches).
# True when the statement being lowered sits after a RUN-TIME `package X;`
# switch inside a block: its emitted text is READ in the enclosing section's
# CL package (_seam_outer_pkg), not in X's, so a hoisted form naming X's
# globals or class must qualify them.  ONE predicate for every such site:
# the `use` import target (:into) and `use base`/`use parent`'s class + @ISA
# (#3140).
sub _reader_pkg_differs {
  my ($self) = @_;
  my $cur_pkg = $self->environment->current_package // 'main';
  return ($self->_block_depth > 0
          && defined $self->{_seam_outer_pkg}
          && $self->{_seam_outer_pkg} ne $cur_pkg) ? 1 : 0;
}

sub _qualified_isa_symbol {
  my ($self, $pkg_name) = @_;
  (my $prefix = $self->_cl_pkg_designator($pkg_name)) =~ s/^://;
  return "${prefix}::\@ISA";
}

# The package-qualified CLOS class symbol for a package, e.g. Foo::plc-foo (or
# |Foo::Bar|::plc-foo--bar).  Used INSIDE a runtime block, where the whole
# package is one top-level (let ...) form: the inner (in-package :Foo) does not
# take effect at READ time, so a bare `(defclass plc-foo ...)` would intern
# plc-foo in the read-time package instead of :Foo.  A sibling class that names
# this one as a superclass (`(defclass plc-bar (Foo::plc-foo) ())`) DOES use the
# qualified symbol, so without qualifying the definition the two diverge and the
# referenced class is left FORWARD-REFERENCED (finalize-inheritance crash).
sub _qualified_clos_class {
  my ($self, $pkg_name) = @_;
  (my $prefix = $self->_cl_pkg_designator($pkg_name)) =~ s/^://;
  return "${prefix}::" . $self->_pkg_to_clos_class($pkg_name);
}

sub _emit_package_preamble {
  my $self     = shift;
  my $pkg_name = shift;

  my $cl_pkg = $self->_cl_pkg_designator($pkg_name);

  my $cl_class = $self->_pkg_to_clos_class($pkg_name);

  if ($self->_block_depth > 0) {
    # Inside a runtime block: emit package setup inline to the current bucket.
    # Opening a new section here would place its preamble/declarations outside
    # the block in the linear assembly, causing scope and symbol-table confusion.
    $self->_emit(";;; package $pkg_name");
    $self->_emit("(p-defpackage $cl_pkg)");
    $self->_emit("(in-package $cl_pkg)");
    $self->_emit(";; CLOS class for MRO");
    # Qualify the class name: the inline (in-package) above has not taken effect
    # at READ time (the whole block is one top-level form), so a bare class name
    # would intern in the wrong package — see _qualified_clos_class.
    $self->_emit("(p-defclass @{[ $self->_qualified_clos_class($pkg_name) ]} () ())");
    # Declare $a/$b as special in this package using fully-qualified names in the
    # top-level declarations bucket.  Using pkg::$a at top level (where the reader's
    # *package* is whatever the enclosing section uses) ensures SBCL sees these as
    # globally special before compiling any lambdas that reference them.
    # The inline `defvar $a` would declare MAIN::$A (wrong package), so we skip it.
    # Use same quoting as $cl_pkg: strip leading ':' to get the CL symbol prefix.
    # E.g. ':|Class|' → '|Class|::$a' so SBCL reads it as Class::$a not CLASS::$A.
    (my $cl_pkg_sym = $cl_pkg) =~ s/^://;
    my $pkg_a = $cl_pkg_sym . '::$a';
    my $pkg_b = $cl_pkg_sym . '::$b';
    $self->_with_bucket('declarations', sub {
      $self->_emit(global_decl_form("$pkg_a", "(make-p-box nil)"));
      $self->_emit(global_decl_form("$pkg_b", "(make-p-box nil)"));
      $self->_emit("");
    });
    # Record original-case name + make current at runtime (caller()/__PACKAGE__).
    $self->_emit("(p-set-current-package $cl_pkg \"$pkg_name\")");
    $self->_emit("");
    return;
  }

  # Open a new section for this package; preamble goes in its preamble bucket
  $self->_open_section($pkg_name);
  $self->_cur_bucket('runtime');  # subsequent code defaults to runtime

  $self->_with_bucket('preamble', sub {
    $self->_emit(";;; package $pkg_name");
    $self->_emit("(p-defpackage $cl_pkg)");
    $self->_emit("(in-package $cl_pkg)");
    $self->_emit(";; CLOS class for MRO");
    $self->_emit("(p-defclass $cl_class () ())");
    # Register the original-case name eagerly (preamble is hoisted before any
    # runtime code, so before this package's `use` statements run).  Needed so
    # caller()/__PACKAGE__ inside an imported module's import() resolve this
    # use-site package to its original case rather than the upcased CL name.
    $self->_emit("(p-register-pkg-name $cl_pkg \"$pkg_name\")");
    $self->_emit("");
  });
  # Declare $a/$b as special in this package so sort comparator lambdas
  # (lambda ($a $b) ...) create dynamic bindings visible to named comparator subs.
  $self->_with_bucket('declarations', sub {
    $self->_emit(global_decl_form("\$a", "(make-p-box nil)"));
    $self->_emit(global_decl_form("\$b", "(make-p-box nil)"));
    $self->_emit("");
  });
  # Record original-case name + make current at runtime (caller()/__PACKAGE__).
  # Emitted into the section's runtime bucket so it runs in execution order
  # (cur_bucket was set to 'runtime' above), not hoisted with the preamble.
  $self->_emit("(p-set-current-package $cl_pkg \"$pkg_name\")");
}

# Convert Perl package name to CLOS class name
# Foo::Bar -> foo-bar
# Pipe-quote names that might conflict with CL symbols (e.g., class, method)
# The parents of a `p-defclass` form, written as perl package NAMES (strings)
# that the runtime turns into class symbols when the form RUNS (task #1570).
# A qualified symbol `Exporter::plc-exporter` can be read only once its CL
# package exists, and an `@ISA` set inside a BEGIN that `require`s its parent
# is ONE top-level form, read whole before the require runs: the file died at
# READ time ("Package Exporter does not exist").
sub _clos_parent_names {
  my ($self, $parents) = @_;
  return join(' ', map {
    (my $n = $_) =~ s/(["\\])/\\$1/g;
    "\"$n\""
  } @$parents);
}

sub _pkg_to_clos_class {
  my ($self, $pkg) = @_;
  my $class = lc($pkg);
  $class =~ s/::/-/g;
  # Prefix with plc- so the CLOS class symbol can NEVER collide with a
  # COMMON-LISP / SBCL symbol once the reader upcases it.  A Perl
  # `package If` / `Second` / `Symbol` / `List` / `Car` ... would otherwise
  # become CL:IF / CL:SECOND / CL:SYMBOL ... — symbols in the *locked*
  # COMMON-LISP package, so the emitted `(defclass NAME ...)` dies with a
  # package-lock violation.  The plc- prefix (PL Class) extends the existing
  # naming discipline: builtins are `p-`, user subs `pl-`, classes `plc-`.
  # This subsumes the old ad-hoc pipe-escape list (class/method/error/...).
  # MUST stay in lock-step with `perl-pkg-to-clos-class` in cl/pcl-runtime.lisp.
  # cl_sym quotes the token when the package name carried a non-ASCII
  # character (#418) — the runtime interns this name through
  # %pcl-invert-case, which is likewise the identity on such a name, so the
  # two sides land on the same class symbol.
  return cl_sym("plc-$class");
}


# PCL runtime symbols that might conflict with user sub names
my %PCL_SYMBOLS = map { $_ => 1 } qw(
  p-x p-y p-print p-say p-length p-push p-pop p-shift p-unshift
  p-keys p-values p-exists p-delete p-sort p-reverse p-map p-grep
  p-join p-split p-ref p-bless p-die p-warn p-open p-close
  p-read p-write p-int p-abs p-substr p-index p-lc p-uc
);


# The modules a `use`/`no`/`require` names whose .pm PCL NEVER loads: the
# lexical pragmas (PCL models no $^H / ${^WARNING_BITS} bitmask, so loading
# strict.pm would only die on `STRICT::$^H unbound`) plus the two XS loaders.
# ONE list, read by the `use` arm and the `no` arm below — they used to be a
# regex in one place and nothing in the other, which is how `no strict` and
# `use strict` came to disagree about %INC.  It is deliberately NOT the whole
# specially-handled set: `constant`/`vars`/`lib`/`base`/`parent`/`overload`
# are handled without a load too, but they are not this predicate's question.
my $NEVER_LOADED_PRAGMA = qr/^(?:strict|warnings|warnings::register|feature
                              |utf8|open|bytes|locale|integer|builtin
                              |overloading|XSLoader|DynaLoader|re)$/x;
sub _never_loaded_pragma { defined $_[0] && $_[0] =~ $NEVER_LOADED_PRAGMA }

# The names `use builtin LIST` / `no builtin LIST` aliases into the current
# package: the literal words of the import list, with a `:5.NN` VERSION BUNDLE
# standing for perl 5.40.3's bundle.  A `:bundle` is passed through as the
# literal `:5.NN` and the runtime expands (or refuses) it; that keeps the
# bundle's membership in ONE place (the runtime's +p-builtin-bundle-5-40+),
# beside perl's list of importable names, which decides the `use`'s die.
# The builtin:: functions with an EMPTY prototype (perl: prototype
# "builtin::true" is ""): a bareword import of one is a term (#3242).
our %BUILTIN_TERM_PROTO = (true => '()', false => '()', inf => '()', nan => '()');
# The TERM members of the version bundles perl 5.40.3 supports (`:5.39` =
# `:5.40`).  The bundle's MEMBERSHIP is the runtime's (+p-builtin-bundle-5-40+,
# which also validates the name); the parse needs only which members carry the
# `()` prototype, and needs it at parse time (s543z: `use builtin ':5.40';
# (1, true, false)` held the strings, `true + 1` called true(+1)).
our %BUILTIN_BUNDLE_TERMS = (':5.39' => [qw(true false)], ':5.40' => [qw(true false)]);

# `use builtin LIST` / `no builtin LIST` / the bundle `use v5.40` imports:
# the runtime call at compile time, and -- for `use` -- the PROTOTYPE of every
# `()` builtin it brings in, as perl's aliasing does: `true` / `false` / `inf`
# / `nan` are TERMS, so `(1, true, false)` holds two booleans, not two
# barewords (#3242, s517a: they were read as the strings "true" / "false").
# `use VERSION` / `no VERSION` (#1689): a requirement on the running perl,
# checked at COMPILE time where the statement stands (perl: `BEGIN { require
# VERSION }`, so `eval "use 7; 1"` traps it), in source order with the file's
# other `use` lines.  The RUNTIME owns the version PCL answers as
# (*p-perl-version*, ir-spec "use VERSION"), so the check is emitted, never
# folded here: the transpiler runs under whatever perl the host has.
sub _emit_version_requirement {
  my ($self, $type, $v, $stmt) = @_;
  (my $lit = $v) =~ s/(["\\])/\\$1/g;
  my $fn  = $type eq 'no' ? 'p-no-version' : 'p-require-version';
  my $loc = $self->_loc_form($stmt->last_token // $stmt);
  $loc .= ' ' if $loc ne '';
  $self->_with_bucket('definitions', sub {
    $self->_emit("(p-eval-always $loc($fn \"$lit\"))");
  });
}

# THE FUNCTIONS perl's `re` exports on request (re.pm @EXPORT_OK, 5.40.3) and
# their prototypes (#7412).  `re` is a pragma whose .pm PCL never loads, and the
# functions are core perl's own; the runtime defines them in package `re`
# (p-import-re-functions aliases them, and one PCL does not have dies when it is
# CALLED).  A flag of the list (`/x`, `eval`, `debug`) is no function.
our %RE_FUNCTION_PROTO = (is_regexp => '($)', regexp_pattern => '($)',
                          regname => '(;$$)', regnames => '(;$)',
                          regnames_count => '()', regmust => '($)',
                          optimization => '($)');
sub _re_import_names {
  my ($stmt) = @_;
  return () if ($stmt->type // '') ne 'use';
  return grep { exists $RE_FUNCTION_PROTO{$_} } _include_string_args($stmt);
}

# The parse facts of `use re LIST`: the functions' prototypes (asked by the
# include pre-merge, so a sub body lowered before the statement sees them).
sub merge_re_import {
  my ($self, $stmt) = @_;
  $self->environment->add_prototype($_, _imported_record(
    $self->parse_prototype_or_signature($RE_FUNCTION_PROTO{$_})))
    for _re_import_names($stmt);
  return;
}

sub _emit_builtin_import {
  my ($self, $type, @names) = @_;
  my $fn   = $type eq 'no' ? 'p-unimport-builtins' : 'p-import-builtins';
  my $args = join ' ', map { "\"$_\"" } @names;
  $self->_with_bucket('definitions', sub {
    $self->_emit("(p-eval-always ($fn $args))");
  });
  return if $type eq 'no';
  for my $n (grep { exists $BUILTIN_TERM_PROTO{$_} }
             map { @{ $BUILTIN_BUNDLE_TERMS{$_} // [$_] } } @names) {
    $self->environment->lexical_names->{$n} = 1;
    $self->environment->add_prototype($n, _imported_record(
      $self->parse_prototype_or_signature($BUILTIN_TERM_PROTO{$n})));
  }
}

# The import list's words through the ONE static reader of an include's
# strings (_include_string_args: a qw of ANY delimiter by PPI's ->literal, a
# quote, a glob word list, inside parentheses or not).  #5887: a private qw
# parser here stripped only `( [ { <`, so `qw/true false/` gave no name.
sub _builtin_import_names {
  my ($self, $stmt) = @_;
  return grep { defined && /\A(?::[\w.]+|[^\W\d]\w*)\z/ } _include_string_args($stmt);
}

# The %INC entry perl WOULD have made for a module PCL does not load (task
# #511): `use strict` sets $INC{"strict.pm"} to strict.pm's real path, and
# programs read that (`require Foo unless $INC{"Foo.pm"}`, `if.pm`'s string
# require).  Placement follows the general use/require arms below, because
# it follows perl: `use`/`no` are compile-time (`BEGIN { require … }`) and go
# to the definitions bucket inside p-eval-always; `require` runs where it
# stands (task #350) and is emitted in place.  p-note-inc LOADS NOTHING — it
# records the key and resolves the value through @INC — so it cannot satisfy
# p-use's already-loaded guard for a module that still has to arrive.
sub _emit_inc_note {
  my ($self, $module, $type) = @_;
  if (($type // '') eq 'require') {
    $self->_emit("(p-note-inc \"$module\")");
  } else {
    $self->_with_bucket('definitions', sub {
      $self->_emit("(p-eval-always (p-note-inc \"$module\"))");
    });
  }
}

# The layers a `use open` LIST puts in force, read STATICALLY (task #1222).
#
# THE PRAGMA IS A COMPILE-TIME, LEXICAL FACT, so the emitter has to know it at
# each `open` site; a runtime global made a module's own `use open` change its
# CALLER's I/O (measured: 11-octet file, perl `main-plain: 11 module-utf8: 8`,
# PCL `8 8`) and made a block-scoped one leak to the rest of the file.
#
# Answers (IN, OUT, STD): IN/OUT are layer SUFFIX strings as %p-layer-ef reads
# them (":utf8", ":encoding(cp1252)"), undef for "this list does not name that
# direction", and STD is true when `:std` is in the list.  Reading is static
# because perl's own `use` runs `import` at BEGIN: every `use open` in perl's
# t/, perl-tests/, lib/ and the CPAN board is qw()/quoted/fat-comma (surveyed —
# 71 statements, 7 distinct shapes, no computed element).  A non-literal element
# ANNOUNCES rather than guessing, because guessing here is a silent wrong.
sub _use_open_layers {
  my ($stmt) = @_;
  my @words;
  my $nonliteral = 0;
  my $seen_module = 0;
  for my $tok (@{ $stmt->find(sub { $_[1]->isa('PPI::Token') }) || [] }) {
    next if $tok->isa('PPI::Token::Whitespace') || $tok->isa('PPI::Token::Comment');
    if ($tok->isa('PPI::Token::Word')) {
      my $c = $tok->content;
      next if $c eq 'use' || $c eq 'no';
      if (!$seen_module && $c eq 'open') { $seen_module = 1; next }
      push @words, $c;                       # IN / OUT / IO
      next;
    }
    next if $tok->isa('PPI::Token::Structure');
    next if $tok->isa('PPI::Token::Operator')
            && ($tok->content eq ',' || $tok->content eq '=>');
    if (my @v = Pl::PExpr::TokenUtils::literal_value($tok)) {
      push @words, @v;
      next;
    }
    $nonliteral = 1;
  }
  if ($nonliteral) {
    warn "PCL: use open: a computed layer list is not read at compile time — "
       . "the pragma has no effect on this scope (docs/not-supported.md)\n";
    return (undef, undef, 0);
  }
  my ($in, $out, $std, $slot) = (undef, undef, 0, 'both');
  for my $w (@words) {
    if    ($w eq 'IN')  { $slot = 'in';   next }
    elsif ($w eq 'OUT') { $slot = 'out';  next }
    elsif ($w eq 'IO')  { $slot = 'both'; next }
    if (lc($w) eq ':std') { $std = 1; next }
    next unless $w =~ /^:/;
    # Layers STACK, so a second one for the same direction appends — the same
    # left-to-right reading %p-layer-ef makes of a mode's own suffix.
    $in  = ($in  // '') . $w if $slot eq 'in'  || $slot eq 'both';
    $out = ($out // '') . $w if $slot eq 'out' || $slot eq 'both';
    $slot = 'both';
  }
  return ($in, $out, $std);
}

# Every `use open` REGION in a document, as source-location spans (task #1222).
#
# The pragma is LEXICAL, and a location-keyed span is the only reading that can
# answer an `open` site: a scope-stack pragma set when the include statement
# processes is invisible inside a named sub, because the sub's BODY is lowered
# first (task #703 found the same thing for `use subs`).  So this runs as a
# PRE-PASS, before any lowering, exactly like _premerge_use_subs.
#
# A region runs from the pragma statement to the end of its ENCLOSING BLOCK —
# perl's own rule — or to the end of the document when the pragma sits at file
# level.  `no open` in the same block truncates the innermost open region at
# its own position.  Each region carries the layer SUFFIX strings per direction
# (undef = "this pragma does not name that direction", so an inner pragma
# overrides only what it names, as ${^OPEN} does).
#
# Returns an ARRAY of [START, END, IN, OUT]; START/END are [line, column].
sub open_regions_of {
  my ($doc) = @_;
  my @regions;
  for my $stmt (@{ $doc->find('PPI::Statement::Include') || [] }) {
    next if ($stmt->module // '') ne 'open';
    my $loc = $stmt->location or next;
    # `no open` IS A NO-OP, and that is measured, not assumed: perl's own
    # open.pm defines `import` and NO `unimport` (5.40.3, lib/5.40.3/open.pm),
    # so `use open qw(:utf8); no open; open …` still decodes — probed, 8 not 11
    # — and `no open ':utf8'` is a FATAL "Attempt to call undefined unimport
    # method".  A first version of this pass truncated the region at a `no
    # open`, which the probe killed; PCL is merely more permissive about the
    # fatal spelling, which is the harmless direction.
    next if ($stmt->type // 'use') eq 'no';
    my ($in, $out) = _use_open_layers($stmt);
    next unless defined $in || defined $out;
    push @regions, [ [ $loc->[0], $loc->[1] ], _open_region_end($stmt), $in, $out ];
  }
  return \@regions;
}

# The end of the lexical scope a `use open` at STMT governs: its enclosing
# BLOCK's closing brace, or the end of the document at file level.
sub _open_region_end {
  my ($stmt) = @_;
  my $node = $stmt;
  while (my $parent = $node->parent) {
    if ($parent->isa('PPI::Structure::Block')) {
      my $last = $parent->last_token;
      my $l = $last && $last->location;
      return [ $l->[0], $l->[1] ] if $l;
      last;
    }
    last if $parent->isa('PPI::Document');
    $node = $parent;
  }
  return [ 1e9, 1e9 ];
}

sub _loc_lt {
  my ($a, $b) = @_;
  return $a->[0] < $b->[0] || ($a->[0] == $b->[0] && $a->[1] < $b->[1]);
}

# The layers in force at LOC — the INNERMOST region wins, and an inner pragma
# overrides only the directions it names.  Returns (IN, OUT), each possibly ''.
sub open_layers_at {
  my ($regions, $loc) = @_;
  return ('', '') unless $regions && @$regions && $loc;
  my ($in, $out) = ('', '');
  for my $r (@$regions) {
    next unless _loc_lt($r->[0], $loc) && _loc_lt($loc, $r->[1]);
    $in  = $r->[2] if defined $r->[2];
    $out = $r->[3] if defined $r->[3];
  }
  return ($in, $out);
}

# Every `strict 'refs'` REGION in a document, as source-location spans (task
# #2103) — the `use open` shape above, for the same reason: the pragma is
# LEXICAL, and a named sub's BODY is lowered before the in-stream include
# statement is reached, so a scope-stack pragma set when the statement
# processes would be invisible inside every sub.  A FILE-level reading (the
# strict_subs pre-seed in Pl::Parser2) is not usable here: a file that says
# `use strict` and then `{ no strict 'refs'; *{"..."} = ... }` — the idiom
# every symbol-table-writing module lives on — would die in its own block.
#
# A region runs from the statement to the end of its ENCLOSING BLOCK (or of the
# document).  Each carries the value it sets (1 = strict refs on, 0 = off) and
# whether it is EXPLICIT (`use strict` / `no strict` naming refs, or bare) or
# IMPLIED by `use VERSION` >= 5.011.  perl: "any explicit use of use strict or
# no strict overrides use VERSION, even if it comes before it" (perlfunc use;
# probed: `no strict "refs"; use v5.12;` leaves refs OFF).  Statements that do
# not touch refs (`use strict 'subs'`, `no strict 'vars'`) make no region.
#
# Returns an ARRAY of [START, END, VALUE, EXPLICIT]; START/END are [line, col].
sub strict_refs_regions_of { return _strict_regions_of($_[0], 'refs') }

# The same regions for `strict 'subs'` (#6621, s553e): the reading of a
# bareword nothing here can place, asked per SITE by PExpr::_strict_subs_here.
# Only the EXPLICIT ones: `use VERSION` keeps the bareword reading it has had
# (the image is asked, which calls the sub of a program perl compiles).
sub strict_subs_regions_of {
  return [ grep { $_->[3] } @{ _strict_regions_of($_[0], 'subs') } ];
}

sub _strict_regions_of {
  my ($doc, $category) = @_;
  my @regions;
  for my $stmt (@{ $doc->find('PPI::Statement::Include') || [] }) {
    my $loc = $stmt->location or next;
    my $type = $stmt->type // 'use';
    next if $type ne 'use' && $type ne 'no';      # `require strict` enables nothing
    my ($val, $explicit);
    if (($stmt->module // '') eq 'strict') {
      my @args = map { split ' ' } _include_string_args($stmt);
      next if @args && !grep { $_ eq $category } @args;
      ($val, $explicit) = ($type eq 'no' ? 0 : 1, 1);
    }
    elsif ($type eq 'use' && _use_version_implies_strict($stmt)) {
      ($val, $explicit) = (1, 0);
    }
    else { next }
    push @regions, [ [ $loc->[0], $loc->[1] ], _open_region_end($stmt),
                     $val, $explicit ];
  }
  return \@regions;
}

# `use VERSION` with VERSION >= 5.011 (perl: "5.12.0 or greater" enables
# strict; 5.011 is the development series that introduced it, probed).
sub _use_version_implies_strict {
  my ($stmt) = @_;
  my $v = $stmt->version // '';
  return 0 if $v eq '';
  my $is_vstring = ($v =~ /^v/ || $v =~ /\..*\./) ? 1 : 0;
  if ($is_vstring && $v =~ /^v?(\d+)\.(\d+)(?:\.\d+)?$/) {
    my ($maj, $min) = ($1, $2);
    return ($maj > 5 || ($maj == 5 && $min >= 11)) ? 1 : 0;
  }
  (my $n = $v) =~ s/_//g;
  return ($n =~ /^[\d.]+$/ && $n >= 5.011) ? 1 : 0;
}

# Is `strict 'refs'` in force at LOC?  The latest-starting EXPLICIT region
# that contains LOC decides; with none, the latest `use VERSION` one does.
sub strict_refs_at {
  my ($regions, $loc) = @_;
  return 0 unless $regions && @$regions && $loc;
  my ($ex, $im);
  for my $r (@$regions) {
    next unless _loc_lt($r->[0], $loc) && _loc_lt($loc, $r->[1]);
    if ($r->[3]) { $ex = $r if !$ex || _loc_lt($ex->[0], $r->[0]) }
    else         { $im = $r if !$im || _loc_lt($im->[0], $r->[0]) }
  }
  return $ex ? $ex->[2] : $im ? $im->[2] : 0;
}

# ONE reading of a published region set at a token (KEY `_strict_refs` /
# `_strict_subs` / `_unicode_strings` / `_use_integer` / `_use_bytes`: LEX_HOME
# carries KEY_regions and KEY_stmt).  A token of THIS document (the one whose
# refaddr is `_strict_refs_doc`) is placed by its own location; any other (a
# fragment re-parse, a synthesized Word) takes the statement's answer.
sub lexical_region_at_token {
  my ($lh, $tok, $key) = @_;
  my $regions = $lh->{"${key}_regions"};
  return 0 if !$regions || !@$regions;
  if (Scalar::Util::blessed($tok) && $tok->can('top') && $tok->can('location')) {
    my $top = $tok->top;
    if ($top && Scalar::Util::refaddr($top) == ($lh->{_strict_refs_doc} // -1)) {
      my $loc = $tok->location;
      return strict_refs_at($regions, $loc) if $loc;
    }
  }
  return $lh->{"${key}_stmt"} ? 1 : 0;
}

# Every `unicode_strings` REGION in a document (task #2092; docs/ir-spec.md
# §3.2h) — the strict-refs shape above, because the feature is LEXICAL in the
# same way and is asked at a SITE (a case-mapping call) that may sit in a sub
# body lowered before the pragma's statement is reached.  Each region runs to
# the end of its enclosing block and sets the feature on (1) or off (0); the
# LATEST-starting region containing a site decides (every region is marked
# explicit, so strict_refs_at's rule reads it unchanged).  perl's spellings,
# probed 5.40.3:
#   use VERSION            — REPLACES the feature set: on iff VERSION >= 5.011
#                            (`use feature "unicode_strings"; use 5.006;` is OFF)
#   use feature LIST       — `unicode_strings`, `:all`, a `:5.NN` bundle, NN >= 11
#   no feature LIST        — the same names turn it off; a bare `no feature`
#                            resets to the default bundle (off); `:5.10` and
#                            `:default` do not touch it
sub unicode_strings_regions_of { return feature_regions_of($_[0], "unicode_strings") }

# The same regions for any FEATURE that perl's bundles hold from 5.SINCE on
# (task #2691).  One reader, so the spellings above cannot drift between the
# features that ask.  SINCE is the lowest NUMBERED perl bundle holding the
# feature, read off %feature::feature_bundle (5.40.3): unicode_strings 5.11,
# current_sub 5.15; the keyword features of #4603: say 5.10, fc and evalbytes
# 5.15, isa 5.35; unicode_eval 5.15 (#5860: a string eval's text is
# characters, the site's `use utf8` does not decode it); state 5.10.  The
# features the lexer knows come from their own table, %PCL_FEATURE_BUNDLE (try,
# signatures; defer and class, in no numbered bundle).  A feature not in the
# table DIES (rule 12).
our %FEATURE_SINCE = (unicode_strings => 11, current_sub => 15, module_true => 37,
                      say => 10, fc => 15, evalbytes => 15, isa => 35,
                      unicode_eval => 15, state => 10,
                      map { $_ => sprintf '%.0f', ($PCL_FEATURE_BUNDLE{$_} - 5) * 1000 }
                          keys %PCL_FEATURE_BUNDLE);
sub feature_regions_of {
  my ($doc, $feature) = @_;
  my $since = $FEATURE_SINCE{$feature}
    // die "PCL internal: feature '$feature' is not in the feature table"
         . " (Pl::Parser %FEATURE_SINCE)\n";
  my @regions;
  for my $stmt (@{ $doc->find('PPI::Statement::Include') || [] }) {
    my $loc = $stmt->location or next;
    my $type = $stmt->type // 'use';
    next if $type ne 'use' && $type ne 'no';
    my $val;
    my $v = $stmt->version // '';
    if ($type eq 'use' && $v ne '') {
      my $n = _perl_version_number($v);
      next if !defined $n;
      $val = $n >= 5 + $since / 1000 - 1e-9 ? 1 : 0;   # 5.011 vs 5+11/1000
    }
    elsif (($stmt->module // '') eq 'feature') {
      my @args = _include_string_args($stmt);
      my $hit = !@args && $type eq 'no';
      for my $w (map { split ' ' } @args) {
        $hit = 1 if $w eq $feature || $w eq ':all'
                 || ($w =~ /^:5\.0*(\d+)/ && $1 >= $since);
      }
      next if !$hit;
      $val = $type eq 'use' ? 1 : 0;
    }
    else { next }
    # [4]: what spoke -- a `feature` pragma or a `use VERSION` bundle (#4603).
    push @regions, [ [ $loc->[0], $loc->[1] ], _open_region_end($stmt), $val, 1,
                     $v ne '' ? 'version' : 'feature' ];
  }
  return \@regions;
}

# Is `unicode_strings` in force at LOC?  The latest-starting region wins.
sub unicode_strings_at { return strict_refs_at(@_) }

# Every `use integer` / `no integer` REGION in a document (task #3781) -- the
# strict-refs shape, for the reason every lexical pragma here has one: a named
# sub's BODY is lowered before the in-stream include statement is reached, so
# the scope-stack pragma this used to be (Environment's `use_integer`) never
# reached a sub body -- `use integer; sub f { $_[0] / 3 }` divided as floats,
# URI::_punycode's whole algorithm -- and a sub body's own `use integer`
# leaked to every statement lowered after it.  A region runs to the end of
# its enclosing block and sets 1 (`use`) or 0 (`no`); the latest-starting one
# containing a site decides (strict_refs_at's rule, every region explicit).
# Returns an ARRAY of [START, END, VALUE, 1].
sub integer_regions_of { return pragma_regions_of($_[0], 'integer') }

# The same regions for any on/off core PRAGMA whose `use NAME` / `no NAME`
# is lexical in this way -- `integer` (#3781), `utf8` (#5860: a string eval's
# site is under `use utf8` only inside such a region, so a `no utf8` block of
# a use-utf8 file is not) and `bytes` (#5642: `length` / `substr` count
# octets inside the region).  ONE reader, so the three cannot drift.
our %REGION_PRAGMA = map +($_ => 1), qw(integer utf8 bytes);
sub pragma_regions_of {
  my ($doc, $name) = @_;
  $REGION_PRAGMA{$name}
    or die "pragma_regions_of: '$name' is not a region pragma\n";
  my @regions;
  for my $stmt (@{ $doc->find('PPI::Statement::Include') || [] }) {
    next if ($stmt->module // '') ne $name;
    my $type = $stmt->type // 'use';
    next if $type ne 'use' && $type ne 'no';
    # `use bytes ();` -- an EMPTY import list calls no import, so the pragma
    # is not switched on (perl; the documented way to get bytes::length
    # without it, #5642).  The same for `no NAME ()` and `qw()`.
    next if _include_empty_import($stmt);
    my $loc = $stmt->location or next;
    push @regions, [ [ $loc->[0], $loc->[1] ], _open_region_end($stmt),
                     ($type eq 'no' ? 0 : 1), 1 ];
  }
  return \@regions;
}

# Is `use integer` in force at LOC?  The same rule.
sub integer_at { return strict_refs_at(@_) }

# Is a pragma_regions_of pragma in force at LOC?  The same rule.
sub pragma_at { return strict_refs_at(@_) }

# Does the include statement carry an EMPTY import list -- `()` or `qw()`?
# perl then calls no import (no unimport for `no`).
sub _include_empty_import {
  my ($stmt) = @_;
  my @a = $stmt->arguments;
  return 0 if @a != 1;
  if ($a[0]->isa('PPI::Structure::List')) {
    my @k = $a[0]->schildren;
    return @k ? 0 : 1;
  }
  if ($a[0]->isa('PPI::Token::QuoteLike::Words')) {
    my @w = $a[0]->literal;
    return @w ? 0 : 1;
  }
  return 0;
}

# Is the feature of a feature_regions_of answer in force at LOC?  The same rule.
sub feature_at { return strict_refs_at(@_) }

# The same question with a THIRD answer kept apart (#4603): 1 = on; 0 = a
# `no feature` pragma turned it off here (perl: an ordinary identifier, for
# certain); undef = the file's own feature pragmas did not say -- no region
# holds LOC, or the latest is a `use VERSION` bundle without it, after which
# code the compiler cannot read (an import, a BEGIN-time `feature->import`,
# Search::Dict's spelling) may still have turned it on.
sub feature_state_at {
  my ($regions, $loc) = @_;
  return undef unless $regions && $loc;
  my $r;
  for my $x (@$regions) {
    next unless _loc_lt($x->[0], $loc) && _loc_lt($loc, $x->[1]);
    $r = $x if !$r || _loc_lt($r->[0], $x->[0]);
  }
  return undef if !$r;
  return 1 if $r->[2];
  return ($r->[4] // '') eq 'feature' ? 0 : undef;
}

# IS THE FEATURE-GATED KEYWORD NAME A KEYWORD AT THIS CALL SITE (#4603)?  THE
# one answer: the call-site NAMING (ExprToCL::source_call_is_builtin) and the
# PARSE's `$_` default (PExpr::add_implicit_default_param) both ask it.  LH is
# the lex_home Parser2 published the feature regions on, TOK the call's head
# token: a token of THIS document is placed by its own location, any other
# (a fragment re-parse, a synthesized Word) by the statement's.  perl's three
# answers (feature_state_at):
#   on                -- the keyword (1);
#   `no feature` off  -- an ordinary identifier: the sub call, declared or not
#                        (`no feature 'fc'; fc("x")` dies "Undefined
#                        subroutine &main::fc" in perl) (0);
#   unsaid            -- the default set, but code the compiler cannot read
#                        may have turned it on (Search::Dict's BEGIN-time
#                        `'feature'->import('fc')`, an import's effects), so
#                        the keyword stands unless a sub of that name is
#                        KNOWN: declared in this package (below the site too:
#                        perl calls a word followed by `(`), or imported.
sub gated_keyword_at {
  my ($lh, $env, $tok, $feature, $name) = @_;
  $lh //= {};
  my $rf = $lh->{_feature_regions};
  my $loc;
  if (Scalar::Util::blessed($tok) && $tok->can('top') && $tok->can('location')) {
    my $top = $tok->top;
    $loc = $tok->location
      if $top && Scalar::Util::refaddr($top) == ($lh->{_strict_refs_doc} // -1);
  }
  if (!$loc && $env && (my $site = $env->parse_site)) {
    $loc = $site->{pos} ? [ @{ $site->{pos} } ] : undef;
  }
  my $state = ($rf && $loc) ? feature_state_at($rf->($feature), $loc) : undef;
  return 1 if $state;
  return 0 if defined $state;
  return 1 if !$env;
  return Pl::Bareword::kind($name, 'gated', Pl::Bareword::site($env, $tok)) eq 'call' ? 0 : 1;
}

# Process use/require statements
sub _process_include_statement {


  my $self = shift;
  my $stmt = shift;

  # #2871: whatever this statement registers -- a module's imports, a
  # `use constant` -- is in force from HERE (see Pl::Environment reg_site).
  local $self->environment->{reg_site} = Pl::Parser::use_reg_site($stmt);

  my $perl_code = $stmt->content;
  $perl_code =~ s/;\s*$//;
  $perl_code =~ s/\n/ /g;   # Collapse newlines (multi-line use statements break CL ;; comments)

  my $type = $stmt->type // 'use';    # 'use', 'require', 'no'
  my $module = $stmt->module // '';

  # `require Class->method(...)` is a require of the method call's VALUE (a
  # file name): perl reads the bareword as a CLASS name once `->` follows it.
  # PPI's ->module answers the bareword, and the method call was dropped
  # without a word (#3861; Pod-Simple t/search*.t's `require
  # File::Spec->catfile($t_dir, 'ascii_order.pl')`).  The expression path
  # below lowers the whole argument.
  if ($type eq 'require' && $module ne '') {
    my ($w) = grep { $_->isa('PPI::Token::Word') && $_->content eq $module }
              $stmt->schildren;
    my $nx = $w ? $w->snext_sibling : undef;
    $module = '' if $nx && $nx->isa('PPI::Token::Operator') && $nx->content eq '->';
  }

  # `require Foo if COND;` / `require Foo unless COND;` — the statement
  # modifier is part of the statement, and require is a RUNTIME op, so the
  # condition must gate it.  PCL used to hoist every require into the
  # definitions bucket and drop the modifier entirely, so a platform-guarded
  # require ran on every platform: File::Temp's `require VMS::Stdio if $^O eq
  # 'VMS'` died with "Can't locate VMS/Stdio.pm" on Linux, taking all of
  # Capture-Tiny with it (task #197).  Same family as #187, where a `use`
  # inside do{} was dropped.
  if ($type eq 'require' && $module ne '') {
    my ($mod_word, $cond_cl) = $self->_include_statement_modifier($stmt);
    if (defined $mod_word) {
      $self->_emit(";; $perl_code");
      $self->_emit($mod_word eq 'if'
                   ? "(p-if $cond_cl (p-require \"$module\"))"
                   : "(p-unless $cond_cl (p-require \"$module\"))");
      $self->_emit("");
      return;
    }
  }

  # NB `use subs LIST` is recorded in a PRE-PASS (Parser2::_premerge_use_subs,
  # task #703) — a named sub's body is lowered before the in-stream include
  # statement is reached, so recording it here missed every backtick inside a
  # sub.  This statement still falls through to the general `use` arm below,
  # which loads subs.pm and gets %INC right.

  # Handle 'use constant' specially -- a COMPUTED list goes on to the general
  # `use` below: constant->import on the evaluated list, in BEGIN (#6147).
  # `use` ONLY: `require constant;` is the general require below, which loads
  # constant.pm.  It used to return here and emit NOTHING, so `require
  # constant; constant->import(X => 1)` installed X only because a method call
  # used to require its class on the fly (#6485, s552h).
  if ($module eq 'constant' && $type eq 'use') {
    return if $self->_process_use_constant($stmt, $perl_code);
  }

  # Handle 'use vars' - declare package globals with defvar
  if ($module eq 'vars') {
    $self->_process_use_vars($stmt, $perl_code);
    return;
  }

  # `use VERSION` / `no VERSION` are REQUIREMENTS, checked where perl checks
  # them -- at compile time, in source order (_emit_version_requirement).
  if ($module eq '' && ($type eq 'use' || $type eq 'no')) {
    my $v = $stmt->version;
    if (defined $v && length $v) {
      $self->_emit_version_requirement($type, $v, $stmt);
      # perl 5.39+: `use v5.40` also imports the builtin VERSION BUNDLE
      # (perlbuiltin "Version Bundles"; probed 5.40.3: `use v5.40; trim(...)`
      # and `use v5.39` call it, `use v5.36` does not) -- the `use builtin
      # ':5.40'` import, %INC untouched (perl: no builtin.pm entry).
      my $n = _perl_version_number($v);
      $self->_emit_builtin_import('use', ':5.40')
        if $type eq 'use' && defined $n && $n >= 5.039 - 1e-9;
      $self->_emit(";; $perl_code (pragma)");
      $self->_emit("");
      return;
    }
  }

  # Handle 'no' statements
  if ($type eq 'no') {
    if ($module eq 'lib') {
      $self->_process_use_lib($stmt, $perl_code, 'no');
      return;
    }
    # `no integer` is a REGION (Pl::Parser::integer_regions_of, task #3781),
    # read at each site -- never the scope stack.
    # `no strict` is one too (strict_refs_regions_of, strict_subs_regions_of).
    if (_never_loaded_pragma($module)) {
      $self->_emit(";; $perl_code (no-op)");
      # `no strict 'refs'` is `BEGIN { require strict; strict->unimport(...) }`,
      # so perl populates %INC here exactly as `use strict` does (task #511).
      $self->_emit_inc_note($module, $type);
      $self->_emit("");
      return;
    }
    # Every other `no MODULE LIST` IS that BEGIN block: the load and the
    # unimport, at compile time, where the statement stands (task #6842; it
    # was a comment, and `no namespace::clean` never ended its region).
    $self->_with_bucket('definitions', sub {
      $self->_emit(";; $perl_code");
      my $form = $self->_include_call_form($stmt, $module, 'no');
      $self->_emit("(p-eval-always");
      $self->_emit_detect_at($stmt);
      my $end = $self->_emit_use_loc($stmt);
      $self->_emit("  $form$end))");
      $self->_emit("");
    });
    return;
  }

  # Handle require with path expression (e.g., require "./test.pl", require $path,
  # require $path . "/" . $file)
  # PPI returns empty module for these - we need to parse the expression
  if ($module eq '' && $type eq 'require') {
    # Collect all tokens after 'require' (excluding whitespace at start/end and semicolon)
    my @tokens;
    my $found_require = 0;
    for my $child ($stmt->children) {
      if ($child->isa('PPI::Token::Word') && $child->content eq 'require') {
        $found_require = 1;
        next;
      }
      next unless $found_require;
      next if $child->isa('PPI::Token::Structure');  # Skip semicolon
      push @tokens, $child;
    }

    # Skip leading/trailing whitespace
    shift @tokens while @tokens && $tokens[0]->isa('PPI::Token::Whitespace');
    pop @tokens while @tokens && $tokens[-1]->isa('PPI::Token::Whitespace');

    # A trailing statement modifier belongs to the STATEMENT, not to the
    # require's ARGUMENT (task #464).  Splitting it off here — before any of
    # the three shapes below reads @tokens — is what stops `require $m if
    # delete $INC{$m}` from asking the expression parser to make sense of
    # `$m if delete $INC{$m}`, which it cannot: the statement was DROPPED.
    # All six modifiers are lowerable here because `require` is an ordinary
    # runtime op with no scope of its own, so the wrapper's p-if / p-unless /
    # p-while / p-until / p-foreach say exactly what perl says (unlike
    # `local`, whose let must stay open past the modifier — see
    # _split_trailing_modifier).  The BAREWORD spelling `require Foo if COND`
    # is handled earlier, by _include_statement_modifier, which must look for
    # the LAST if/unless because `use if COND, MODULE` names a real pragma.
    my ($rmod, $rcond) =
      $self->_split_trailing_modifier(\@tokens, $self->_all_statement_modifiers);
    my $wrap = sub {
      my ($form) = @_;
      return $rmod
        ? $self->_wrap_statement_modifier($form, $rmod, $rcond, $stmt)
        : $form;
    };

    if (@tokens) {
      # Version number (require 5.007, require v5.10, require 10.0.2): a
      # runtime check that dies when the version exceeds the running perl's.
      if (@tokens == 1 && ($tokens[0]->isa('PPI::Token::Number')
                           || ($tokens[0]->isa('PPI::Token::Word')
                               && $tokens[0]->content =~ /^v\d/))) {
        my $lit = $tokens[0]->content;
        $lit =~ s/(["\\])/\\$1/g;
        $self->_emit($wrap->("(p-require-version \"$lit\")"));
        $self->_emit("");
        return;
      }

      # Check if it's a simple string literal (compile-time).  An INTERPOLATING
      # quote with variables — require "File/Spec/$module.pm" (the real
      # File::Spec OS-dispatch) — must NOT be emitted as a raw literal: the
      # $module is only known at runtime.  Treat it as compile-time literal only
      # when the quote does not interpolate (single-quoted / q{}) OR has no
      # sigils; otherwise fall through to the runtime expression path below,
      # which lowers the interpolation to (p-string-concat ...).
      # A modifier makes it a RUNTIME conditional/loop, so the compile-time
      # (p-eval-always …) reading is wrong for it — `require "f.pl" if COND`
      # falls through to the expression path below, where a non-interpolating
      # Quote lowers to the same string literal and the wrapper gates it.
      if (!$rmod && @tokens == 1 && $tokens[0]->isa('PPI::Token::Quote')) {
        my ($path) = Pl::PExpr::TokenUtils::literal_value($tokens[0]);
        if (defined $path) {
          # Learn prototypes declared in the required file (e.g. test.pl's
          # `sub is ($$@)`) so child_context can impose SCALAR context on the
          # leading args — same mechanism as `use Module` -> shim prototypes.
          my $file_env = $self->_extract_file_prototypes($path);
          $self->_merge_module_prototypes($file_env, undef) if $file_env;
          # A RUN-time statement (#2686): never `p-eval-always`.  Wrapped, a
          # compile-file of this program (the script cache's first run, a
          # module fasl) ran the file's top level at COMPILE time -- its
          # STDOUT muffled, ahead of the program's own earlier statements --
          # and the load then found it in %INC.  The prototypes it declares
          # were learned statically just above; the packages it creates are
          # declared by the preamble.
          $self->_emit(";; $perl_code");
          $self->_emit("(p-require-file \"$path\")");
          $self->_emit("");
          return;
        }
        # interpolating with variables → fall through to the expression path
      }

      # `require(File::Basename);' names a MODULE (#2782), as it does inside an
      # expression: that reading is ExprToCL's.
      my @arg = grep { !$_->isa('PPI::Token::Whitespace') } @tokens;
      if (@arg == 1 && $arg[0]->isa('PPI::Structure::List')
          && $arg[0]->content =~ /\A\(\s*[^\W\d]\w*(?:::\w+)*\s*\)\z/) {
        my ($head) = grep { $_->isa('PPI::Token::Word') } $stmt->schildren;
        if (my $form = $self->_parse_expression([$head, @arg])) {
          $form =~ s/^[ \t]+//;
          $self->_emit($wrap->($form));
          $self->_emit("");
          return;
        }
      }

      # Otherwise, parse as expression (runtime)
      # Use the parser's _parse_expression method
      my $expr_cl = $self->_parse_expression(\@tokens);
      if ($expr_cl) {
        # Only when it is about to be spliced onto a `(p-if …` line: the
        # unwrapped emission stays byte-for-byte what it always was.
        $expr_cl =~ s/^[ \t]+// if $rmod;
        $self->_emit(";; $perl_code");
        $self->_emit($wrap->("(p-require-file $expr_cl)"));
        $self->_emit("");
        return;
      }
    }

    # Fallback
    $self->_emit(";; $perl_code (require without path)");
    $self->_emit("");
    return;
  }

  # Handle use with empty module (version pragmas handled above)
  if ($module eq '') {
    $self->_emit(";; $perl_code (pragma)");
    $self->_emit("");
    return;
  }

  # Handle 'use overload' - register operator overloading for the current package
  if ($module eq 'overload') {
    $self->_process_use_overload($stmt, $perl_code);
    return;
  }

  # Handle 'use base' / 'use parent' - set up @ISA inheritance.  A COMPUTED
  # list goes on to the general `use` below, as a computed `use constant` does.
  if ($module eq 'base' || $module eq 'parent') {
    return if $self->_process_use_base($stmt, $perl_code, $module);
  }

  # Handle pragmas - emit as comment (no CL equivalent)
  if (_never_loaded_pragma($module)) {
    # `use integer` is a REGION (Pl::Parser::integer_regions_of, task #3781),
    # read at each site -- never the scope stack.
    # `use strict` is one too (strict_refs_regions_of, strict_subs_regions_of).
    # `use open` decides whether a later `open` DECODES (task #1115), and it is
    # LEXICAL (task #1222) — so the layers are recorded as a PRAGMA on the
    # Environment's scope stack, exactly as `use integer` above is, and the
    # emitter puts them on each `open` site inside the region.  A runtime global
    # was measured wrong in two directions: a module whose own top carries
    # `use open qw(:utf8)` changed its CALLER's plain `open`, and a block-scoped
    # one leaked to the rest of the file.
    #
    # The `:std` half is the exception and stays a runtime call where the pragma
    # sits: perl applies that to STDIN/STDOUT/STDERR once, at compile time.
    if ($module eq 'open') {
      # The LAYERS are not recorded here: a named sub's BODY is lowered before
      # the in-stream include statement is reached (task #703's finding), so a
      # scope-stack pragma set at this point is invisible to every `open`
      # inside a sub — measured, the module's own `use open` had no effect on
      # its own `slurp`.  They come from `open_regions_of`, a PRE-PASS keyed on
      # SOURCE LOCATION, published before any lowering (Pl::Parser2).
      my (undef, undef, $std) = _use_open_layers($stmt);
      if ($std) {
        my @arg_tokens = $self->_use_import_arg_tokens($stmt);
        if (@arg_tokens) {
          my $args_cl = $self->_parse_expression(\@arg_tokens, $stmt, 1);  # LIST ctx
          $self->_with_bucket('definitions', sub {
            $self->_emit("(p-eval-always (p-use-open $args_cl))");
          });
        }
      }
    }
    # `use builtin LIST` is the one pragma in this list that IMPORTS: perl
    # aliases each named builtin into the calling package, so an unqualified
    # `blessed($x)` after it is `builtin::blessed($x)` (core File::Copy is
    # written that way, and dies "Undefined subroutine &File::Copy::blessed"
    # without it).  The functions already live in the BUILTIN package; only
    # the ALIASING was missing.  `no builtin LIST` removes the alias again —
    # perl's own unimport.
    if ($module eq 'builtin') {
      my @names = $self->_builtin_import_names($stmt);
      $self->_emit_builtin_import($type, @names) if @names;
    }
    # `use re qw(regexp_pattern)` imports too (#7412).
    if ($module eq 're' && (my @names = _re_import_names($stmt))) {
      $self->merge_re_import($stmt);
      $self->_with_bucket('definitions', sub {
        $self->_emit('(p-eval-always (p-import-re-functions '
                     . join(' ', map { "\"$_\"" } @names) . '))');
      });
    }
    $self->_emit(";; $perl_code (pragma)");
    # The pragma itself is a no-op, but its %INC entry is not: perl LOADS
    # strict.pm and programs read $INC{"strict.pm"} (task #511).  See
    # _emit_inc_note — `use` records at compile time like the general `use`
    # below, `require` in place like the general `require`.
    $self->_emit_inc_note($module, $type);
    $self->_emit("");
    return;
  }

  # Handle 'use lib' - modify @INC
  if ($module eq 'lib') {
    $self->_process_use_lib($stmt, $perl_code);
    return;
  }

  # `require` is a RUNTIME statement AT EVERY DEPTH (task #350, s404).  Only
  # `use` is compile-time; perl runs `require Foo;` where it stands, so a
  # file-top one must not be hoisted above the code before it:
  #
  #     push @INC, $dir;  require MyLocal;    perl: loads
  #                                           PCL before this fix: Can't locate
  #
  # It used to hoist only at depth 0 (into the definitions bucket, as
  # `(p-eval-always (p-require …))`).  A nested one never hoisted, for three
  # reasons that were always the same reason: `eval { require Foo }` must be
  # able to catch the load failure, a `require` in a block runs at runtime, and
  # a `require` inside `SKIP { }` must not run when the block is skipped
  # (scalar.t's `require threads` — hoisting it loads XS unconditionally and
  # dies).  The same argument applies at the top level; the hoist predates the
  # emitted `(p-defpackage …)` line that guarantees read-time package existence
  # today, so nothing depends on it (measured: 52 of 657 files over both
  # populations change emission, every one of them exactly this form moving to
  # its own position).  The quoted-path and expression spellings
  # (`require "f.pl"`, `require $var`) already emitted in place — this makes
  # the family consistent.
  if ($type eq 'require') {
    $self->_emit(";; $perl_code");
    $self->_emit("(p-require \"$module\")");
    $self->_emit("");
    return;
  }

  # General use/require — emit to definitions bucket (before runtime code)
  $self->_with_bucket('definitions', sub {
    if ($type eq 'use') {
      # Extract prototypes from module at transpile time (merge_use_facts,
      # the ONE merge of a `use` line's facts).
      $self->merge_use_facts($stmt);

      $self->_emit(";; $perl_code");
      my $form = $self->_include_call_form($stmt, $module, 'use');
      $self->_emit("(p-eval-always");
      $self->_emit_detect_at($stmt);   # #2610, an instrument (off by default)
      my $end = $self->_emit_use_loc($stmt);
      $self->_emit("  $form$end))");
    }
    elsif ($type eq 'require') {
      $self->_emit(";; $perl_code");
      $self->_emit("(p-eval-always");
      $self->_emit("  (p-require \"$module\"))");
    }
    else {
      # Unknown type
      $self->_emit(";; $perl_code");
      $self->_emit(";; (include type '$type' not yet implemented)");
    }
    $self->_emit("");
  });
}

# The runtime call a general `use MODULE [VERSION] [LIST]` / `no MODULE ...`
# is: p-use / p-unimport with the evaluated list, the VERSION and the package.
# The form is returned OPEN, for _emit_use_loc's option and the `)'.
sub _include_call_form {
  my ($self, $stmt, $module, $type) = @_;
  # Perl: `use Module LIST` makes LIST a normal list that is evaluated and
  # passed to Module->import(LIST) (`no`: ->unimport).  Transpile the
  # import-arg tokens through the ordinary list parser (so tests => 5 /
  # qw(a b) / 'no_plan' all work), and hand the resulting vector over.  Bare
  # `use Module;` (no args) passes no :import-args -> import called with no
  # args (default exports).
  my @arg_tokens = $self->_use_import_arg_tokens($stmt);
  my $args_cl = @arg_tokens
              ? $self->_parse_expression(\@arg_tokens, $stmt, 1)  # LIST ctx
              : undef;
  # A `package Foo;` inside a do{}/eval{}/anon-sub body is only a RUNTIME
  # switch (no CL section, so no `in-package`), and this `use` hoists out
  # of the block to the definitions bucket — where *package* is the
  # ENCLOSING package.  Perl imports into the package in effect at the use,
  # so name it explicitly.  _block_depth is bumped exactly for blocks that
  # carry a package statement, so nothing else changes emission.
  my $cur_pkg = $self->environment->current_package // 'main';
  my $into = $self->_reader_pkg_differs
           ? qq{ :into "$cur_pkg"}
           : '';
  # `use Foo VERSION ...`: p-use checks Foo->VERSION(VERSION) between the
  # load and the import (#1689).  The literal lowers as any number or
  # v-string does, so the value is the one perl passes (1.10 is 1.1).
  my $opts = "";
  if (my $mver = use_module_version_token($stmt)) {
    my $v_cl = $self->_parse_expression([$mver], $stmt);
    $v_cl =~ s/^\s+|\s+$//g;
    $opts = " :version $v_cl";
  }
  # `use Foo ()` / `use Foo qw()` — an EXPLICIT empty list means "load it,
  # do NOT call import", which is the only reason anyone writes it (both
  # spellings verified against perl).  This must be decided BEFORE the
  # import-args branch, because an empty list still parses to `(vector)`.
  # Calling import anyway is how core's IO/Handle.pm — whose `use IO ()`
  # exists precisely to skip IO.pm's loader — dragged in IO::Socket and
  # friends behind its back (task #197).
  my $empty = $self->_use_has_empty_import_list($stmt);
  my $has_args = !$empty && defined $args_cl && $args_cl ne '';
  if ($type eq 'no') {   # p-unimport takes the list positionally
    return "(p-unimport \"$module\" " . ($has_args ? $args_cl : '(vector)')
         . ($empty ? ' :do-import nil' : '') . "$opts$into";
  }
  return "(p-use \"$module\""
       . ($empty ? ' :do-import nil' : $has_args ? " :import-args $args_cl" : '')
       . "$opts$into";
}

# #2610 (s513d): the detector's POSITION mark -- an INSTRUMENT, emitted only
# in every program and module unit (never in a string eval).  A BEGIN block or a `use` is
# where a unit's compile phase runs code, and perl parses a statement only
# after the one before it has RUN, so what such a statement installs can change
# the parse of the statements BELOW its last line and of nothing above it.  The
# mark tells the runtime that line (p-detect-at), which is the install position
# the detector compares every recorded call site against.
sub _emit_detect_at {
  my ($self, $stmt) = @_;
  return if $self->eval_mode;
  my $last = $stmt->last_token;
  my $line = $last ? $last->line_number : $stmt->line_number;
  $self->_emit("  (pcl::p-detect-at $line)") if defined $line;
  return;
}

# THE LOCATION OF COMPILE-PHASE CODE (#5101, ir-spec 6.3b): what `caller', a
# runtime die and Carp read while a `use' or a BEGIN body runs.  _loc_form is
# the ONE writer of the form: `(p-loc "FILE" LINE)' sets both registers -- a
# compile-phase form runs between two others whose file is unknown (a module
# load restores ITS caller's, a string eval has its own).  In a string eval
# p-eval owns the file, so only the LINE is written, unless a `# line'
# directive names a file.  '' when the location is not recorded.
# Nothing restores the registers after the form: whatever runs next, compile
# phase or run bucket, writes its own first.
sub _loc_form {
  my ($self, $node, $line) = @_;
  return '' if !$node || !Pl::Passes::enabled('line-track');
  my $env = $self->environment;
  my ($file, $at) = $env->src_location($node);
  $line //= $at;
  return '' if !$line;
  return "(p-line $line)" if $self->eval_mode && $file eq ($env->source_file || '-');
  $file =~ s/(["\\])/\\$1/g;      # as (p-file ...) and a die's :loc
  return "(p-loc \"$file\" $line)";
}

# A BEGIN block runs in a frame whose call site is the block's LAST line.
sub _emit_begin_loc {
  my ($self, $stmt) = @_;
  my $form = $self->_loc_form($stmt->last_token // $stmt);
  $self->_emit($form) if $form ne '';
  return;
}

# `use' / `no': the arguments and the import call are at _use_import_line, the
# BEGIN frame, the `require' and the VERSION call at the statement's last line.
# Returns the option that tells p-use the last line, '' when it is the same.
sub _emit_use_loc {
  my ($self, $stmt) = @_;
  my $last = $stmt->last_token // $stmt;
  my (undef, $end) = $self->environment->src_location($last);
  my $line = $self->_use_import_line($stmt) // $end;
  my $form = $self->_loc_form($last, $line);
  return '' if $form eq '';
  $self->_emit("  $form");
  return $line == $end ? '' : " :end-line $end";
}

# The same for a `use' PCL lowers itself, whose argument values run in place.
sub _emit_value_loc {
  my ($self, $stmt) = @_;
  my $last = $stmt->last_token // $stmt;
  my $form = $self->_loc_form($last, $self->_use_import_line($stmt));
  $self->_emit("(p-eval-always $form)") if $form ne '';
  return;
}

# The line perl gives the import call of `use MODULE LIST' (toke.c's CLINE and
# perly.y's `block'; probed 5.40.3): the smallest line of a TERM in LIST --
# not of the module, the VERSION, a comma or a parenthesis.  A `{' that is not
# an anonymous hash forgets the terms before it; a code block then counts as a
# term at its brace, an anonymous sub and a subscript as none.  undef when no
# term is left: the statement's last line.
sub _use_import_line {
  my ($self, $stmt) = @_;
  my $env = $self->environment;
  my $min;
  my $term = sub {
    my (undef, $l) = $env->src_location($_[0]);
    $min = $l if $l && (!defined $min || $l < $min);
  };
  # __SUB__, not a variable the closure names itself by: that is a reference
  # cycle, and the closure with its pad leaks per call (Pl/t/parser-leak-01.t).
  my $walk = sub {
    for my $c (@_) {
      if ($c->isa('PPI::Structure::Block')) {
        my $p = $c->sprevious_sibling;
        $p = $p->sprevious_sibling
          while $p && ($p->isa('PPI::Token::Prototype') || $p->isa('PPI::Structure::Signature'));
        my $w = $p && $p->isa('PPI::Token::Word') ? $p->content : '';
        $min = undef;
        next if $w eq 'sub';
        # perl looks past the brace of `map {' / `@{' for a hash before it
        # notes the line; `do {' and `eval {' it does not.
        my $in = $w eq 'do' || $w eq 'eval' ? undef : $c->schild(0);
        $in = $in->schild(0) while $in && $in->isa('PPI::Statement');
        $term->($in // $c);
      }
      elsif ($c->isa('PPI::Structure::Subscript') && $c->start->content eq '{') {
        $min = undef;
      }
      elsif ($c->isa('PPI::Node')) {
        __SUB__->($c->schildren);
        # a `]' and a `)' are terms too: they count after a `{' forgot the rest
        $term->($c->finish)
          if $c->isa('PPI::Structure') && $c->finish && $c->finish->content =~ /^[\])]\z/;
      }
      elsif (!$c->isa('PPI::Token::Operator') && !$c->isa('PPI::Token::Structure')
             && !$c->isa('PPI::Token::Cast') && !$c->isa('PPI::Token::HereDoc')
             && $c->content ne 'undef') {
        $term->($c);
      }
    }
  };
  $walk->($self->_use_import_arg_tokens($stmt));
  return $min;
}

# The statements of a phase block's body write their LINE as Parser2's
# _lower_block writes it for every other statement; both statement loops of v1
# (_process_children, _process_block) call this around each child, and it is
# in force only inside a phase block (_process_scheduled_block sets
# {_phase_loc}).  A statement that emits nothing leaves no form behind.
sub _process_statement_at {
  my ($self, $child) = @_;
  return $self->_process_element($child)
    if !$self->{_phase_loc} || !$child->isa('PPI::Statement')
       || $child->isa('PPI::Statement::Sub') || $child->isa('PPI::Statement::Package');
  my $form = $self->_loc_form($child);
  return $self->_process_element($child) if $form eq '';
  # The block's head wrote the unit's file; only a `# line' directive's differs.
  my ($file, $line) = $self->environment->src_location($child);
  $form = "(p-line $line)" if $file eq ($self->environment->source_file || '-');
  my $out = $self->_sections->[$self->_cur_section]{$self->_cur_bucket};
  my $at  = @$out;
  $self->_emit($form);
  $self->_process_element($child);
  splice @$out, $at, 1 if !grep { /\S/ && !/^\s*;/ } @$out[$at + 1 .. $#$out];
  return;
}


# Process scheduled blocks: BEGIN, END, CHECK, INIT
sub _process_scheduled_block {
  my $self = shift;
  my $stmt = shift;

  my $type = $stmt->type;  # 'BEGIN', 'END', 'CHECK', 'INIT', 'UNITCHECK'
  my $perl_code = $stmt->content;
  $perl_code =~ s/\n.*//s;  # First line only for comment

  # Find the block
  my ($block) = grep { $_->isa('PPI::Structure::Block') } $stmt->schildren;
  unless ($block) {
    $self->_emit(";; $type { } (no block found)");
    return;
  }

  # A bare `package NAME;` statement inside the block is block-scoped in Perl:
  # the package reverts when the block ends.  Snapshot the package stack and
  # bump _block_depth so a package switch inside emits inline (no new section)
  # and gets fully-qualified sub names; after processing, revert any switch so
  # both the CL reader package and the parser environment are restored.
  my $saved_pkg_stack = [@{$self->environment->package_stack}];
  my $prev_pkg        = $self->environment->current_package();
  my $process = sub {
    # The package the block's emitted form is READ in -- the enclosing
    # section's -- for the qualification sites keyed on it
    # (_reader_pkg_differs): a `package MyX; use base "P";` inside
    # `BEGIN { }` pushed onto main's @ISA (task #3860), because the inner
    # (in-package :MyX) does not take effect at read time.  Set exactly as
    # parse_block_as_function sets it for a do{}/eval{} body.
    local $self->{_seam_outer_pkg} = $prev_pkg;
    $self->_block_depth($self->_block_depth + 1);
    # A `local` inside the block opens a (let …) that wraps the rest of the
    # block and is closed by whoever owns the scope.  _process_children does
    # NOT close them — only _process_block and the sub-body path do — so
    # without this the block emits one paren too few and swallows whatever
    # follows it.  For END that was catastrophic and silent at transpile time:
    # File::Temp's `END { local($.,$@,$!,$^E,$?); cleanup(at_exit=>1) }` made
    # the emitted `(push (lambda () …) *end-blocks*)` absorb every later
    # top-level form, so the module died at load with "too many elements in
    # (push …)" — and with it every consumer (Capture::Tiny, task #199).
    my $start_depth = $self->{_local_let_depth} // 0;
    # A phase block IS A SUB (perlmod), so a `return` leaves the BLOCK: such a
    # body gets the frame every sub body has (p-sub-frame, #7564).  A block
    # without one keeps its statements bare: in a p-BEGIN they are then
    # top-level forms, each compiled after the one before it ran.
    my $framed = _block_has_own_return($block);
    if ($framed) {
      $self->_emit("(p-sub-frame");
      $self->indent_level($self->indent_level + 1);
    }
    {
      local $self->{_phase_loc} = 1;
      $self->_process_children($block, subs_first => ($type eq 'BEGIN'));
    }
    my $restore_pkg = sub {
      return if $self->environment->current_package() eq $prev_pkg;
      my $cl_prev = $self->_cl_pkg_designator($prev_pkg);
      $self->_emit("(in-package $cl_prev)");
      $self->_emit("(p-set-current-package $cl_prev \"$prev_pkg\")");
    };
    $restore_pkg->() if !$framed;
    my $end_depth = $self->{_local_let_depth} // 0;
    while ($end_depth > $start_depth) {
      $self->indent_level($self->indent_level - 1);
      $self->_emit(")  ;; end local");
      $self->{_local_let_depth}--;
      $end_depth--;
    }
    if ($framed) {                 # (the package comes back on a `return` too)
      $self->indent_level($self->indent_level - 1);
      $self->_emit(")  ;; end frame");
      $restore_pkg->();
    }
    $self->_block_depth($self->_block_depth - 1);
    $self->environment->package_stack($saved_pkg_stack);
  };

  if ($type eq 'BEGIN') {
    # BEGIN blocks execute at compile time — route to definitions bucket.
    # NOT at :load-toplevel - BEGIN should only run once, not again when loading fasl.
    $self->_with_bucket('definitions', sub {
      $self->_emit(";; $perl_code");
      $self->_emit("(p-BEGIN");
      $self->indent_level($self->indent_level + 1);
      $self->_emit_detect_at($stmt);   # #2610, an instrument (off by default)
      $self->_emit_begin_loc($stmt);
      # BEGIN blocks run in the definitions bucket, BEFORE this package's runtime
      # `p-set-current-package` (runtime bucket).  Without setting it here,
      # *pcl-current-package* lags during the BEGIN, so caller()/__PACKAGE__ —
      # and any explicit `Module->import` (Moo's `require Moo; Moo->import;`
      # bootstrap) — resolve to the wrong package.  Set it as the first stmt so
      # imports install into the enclosing package.  (in-package is already set
      # in the hoisted preamble, so the CL reader package is correct; this fixes
      # the runtime call-context pointer.)
      my $cl_cur = $self->_cl_pkg_designator($prev_pkg);
      $self->_emit("(p-set-current-package $cl_cur \"$prev_pkg\")");
      # perl's two frames of a BEGIN (`caller', #7700).  Entered and left by
      # two forms, not one around the body: the body's statements stay
      # top-level forms, each compiled after the one before it ran.
      $self->_emit("(p-begin-enter)");
      $process->();
      $self->_emit("(p-begin-leave)");
      $self->indent_level($self->indent_level - 1);
      $self->_emit(")");
      $self->_emit("");
    });
  }
  elsif ($type eq 'END' || $type eq 'CHECK' || $type eq 'UNITCHECK' || $type eq 'INIT') {
    # A THUNK pushed onto its phase's list (push = LIFO), in the definitions
    # bucket: END at program exit, CHECK / UNITCHECK in reverse order and
    # INIT in source order at the compile->run boundary
    # (p-run-compile-phase-blocks) -- a mid-file INIT must not run at its
    # source position.
    #
    # The thunk RUNS IN ITS OWN PACKAGE, as a sub body does (p-sub binds
    # *pcl-current-package* to its home): perl compiles the block as a sub
    # of the package it stands in, so a string eval, a symbolic name or
    # `caller' inside it answers that package.  Run from a phase list it saw
    # whatever package was current when the list was drained -- main, for a
    # MODULE's block: Test2::API's `INIT { eval 'END { test2_set_is_end() }'
    # }' installed an END block calling &main::test2_set_is_end (s545b,
    # #5881; ir-spec "phase blocks").
    # p-phase-block also pushes the block's frames and sets its FILE: the
    # string, or nil in a string eval, whose `(eval N)' it takes from the
    # register when the block is queued.
    my $list = $type eq 'END'   ? '*end-blocks*'
             : $type eq 'CHECK' ? '*check-blocks*'
             : $type eq 'INIT'  ? '*init-blocks*'
             :                    '*unitcheck-blocks*';
    my ($file) = $self->environment->src_location($stmt);
    $file =~ s/(["\\])/\\$1/g;
    my $file_cl = $self->eval_mode ? 'nil' : "\"$file\"";
    (my $perl_pkg_q = $prev_pkg) =~ s/(["\\])/\\$1/g;
    $self->_with_bucket('definitions', sub {
      $self->_emit(";; $perl_code");
      $self->_emit("(push (p-phase-block (\"$type\" \"$perl_pkg_q\" $file_cl)");
      $self->indent_level($self->indent_level + 2);
      $process->();
      $self->indent_level($self->indent_level - 2);
      $self->_emit("  ) $list)");
      $self->_emit("");
    });
  }
  else {
    $self->_emit(";; $type { } (unrecognized scheduled block)");
  }
}


# Does $block hold a `return` of its OWN -- one that no sub nested in the block
# (named or anonymous) takes?
sub _block_has_own_return {
  my ($block) = @_;
  for my $w (@{ $block->find('PPI::Token::Word') || [] }) {
    next if $w->content ne 'return' || _token_autoquoted($w);
    my $sub = Pl::Parser2::_enclosing_sub_body($w);
    return 1 if !$sub || !Pl::Parser2::_elem_within($sub, $block);
  }
  return 0;
}


# Does TEXT reference any of the LET-BOUND lexical names in LB?
#
# ONE predicate, three askers (rule 11).  All ask the same question — "would
# hoisting this form out of the enclosing `let` change which variable it sees?"
# — and all act on the same answer:
#   * Parser2's nested-sub route, deciding whether a named sub may lower with an
#     EMPTY let-bound set (definitions bucket + nested-sub hoist);
#   * _process_use_overload, deciding whether the overload registration may join
#     the COMPILE phase (#1507);
#   * _with_bucket, deciding whether a compile-time form nested in a sub's body
#     may be hoisted ahead of the sub's form (#6003).
# A second copy would drift, and the cost of drifting is a SILENT WRONG: a form
# hoisted above its `let` reads the promoted package CELL of the same name while
# the code around it keeps using the `let` binding — two variables, no error.
# The TEXT may already carry a rename pass's spelling (`$lex__file__0`: the
# span pass renames the PPI tokens in place), so the name matches with or
# without the suffix.
sub text_refs_let_bound {
  my ($text, $lb) = @_;
  return 0 unless $lb && %$lb;
  for my $lv (keys %$lb) {
    (my $bare = $lv) =~ s/^[\$\@\%]//;
    $bare =~ s/__(?:lex|file|shadow)__\d+$//;
    return 1 if $text =~ /[\$\@\%]\s*\{?\s*\Q$bare\E(?:__(?:lex|file|shadow)__\d+)?\b/;
  }
  return 0;
}

# Process 'use overload' — register operator overloading for the current package.
# Generates: (p-register-overloads (package-name *package*) PAIRS-VECTOR)
# where PAIRS-VECTOR is the transpiled form of the alternating op/handler list.
sub _process_use_overload {
  my ($self, $stmt, $perl_code) = @_;

  # Collect all tokens after the 'overload' keyword and before the semicolon.
  # A module VERSION (`use overload 1.0 LIST`) is not a key of the handler
  # list -- the ONE reader, use_module_version_token, says which token it is;
  # it was read as a key without a value ("The value ...", s550f review).
  # The version itself is not checked: a pragma PCL lowers itself
  # (not-supported.md ns-version-check-gaps).
  my $mver = use_module_version_token($stmt);
  my @arg_tokens;
  my $past_module = 0;
  for my $child ($stmt->children) {
    if (!$past_module) {
      $past_module = 1
        if $child->isa('PPI::Token::Word') && $child->content eq 'overload';
      next;
    }
    next if $mver && $child == $mver;
    next if $child->isa('PPI::Token::Structure');   # semicolon
    # Skip only leading whitespace (preserve whitespace within the list)
    next if !@arg_tokens && $child->isa('PPI::Token::Whitespace');
    push @arg_tokens, $child;
  }

  # Strip trailing whitespace
  pop @arg_tokens while @arg_tokens && $arg_tokens[-1]->isa('PPI::Token::Whitespace');

  if (!@arg_tokens) {
    $self->_emit(";; $perl_code (use overload - no handlers)");
    $self->_emit("");
    return;
  }

  # Parse the arg list in list context.
  # "+" => \&add, "0+" => \&numify, ...  →  (vector "+" #'pl-add "0+" #'pl-numify ...)
  my $args_cl = $self->_parse_expression(\@arg_tokens, $stmt, 1);  # 1 = LIST_CTX

  # Use the Perl package name as a literal string (not (package-name *package*))
  # because CL upcases package names ("MyStr" → "MYSTR") but p-bless stores the
  # original Perl class name as-is.  We need them to match at lookup time.
  my $pkg_name = $self->environment->current_package() // 'main';

  # Sanitize perl_code for comment — multi-line use overload would break CL
  (my $comment = $perl_code) =~ s/\n.*//s;  # keep only first line
  # THE REGISTRATION IS A COMPILE-PHASE MEMBER (#1507).  perl's `use` is a
  # BEGIN: the handler table is installed while the file COMPILES, so it is in
  # force for every run-time statement of the file wherever the `use` sits.
  # Emitting it in the `runtime` bucket put it at the statement's RUN position,
  # and since the phase model (s436) every section's compile phase runs before
  # every section's run phase — so a trailing `{ package Foo; use overload …;
  # sub new {…} }` had its `new` visible to earlier code (perl-correct) while
  # its `""` handler was installed after that code had already run.  The two
  # halves of one `use` disagreed.  The `definitions` bucket is where a BEGIN
  # block's p-BEGIN goes and where the caller (Parser2's `sched => 1` route for
  # every Statement::Include) interleaves it with the sub definitions BY SOURCE
  # POSITION — so the registration now happens exactly where a BEGIN block
  # written in its place would happen.
  #
  # …UNLESS A HANDLER CLOSES OVER A LET-BOUND LEXICAL, which is the hazard the
  # s433 ruling names and which perl-tests/concat2.t (RT #132385) contains:
  #
  #     package RT132385 { my @a;
  #       use overload '.' => sub { push @a, \$_[1]; $_[0] }; … }
  #
  # Hoisted, that handler is compiled ABOVE the `let` that binds `@a`, so it
  # pushes into the promoted package CELL while the code around it reads the
  # `let` binding — two variables and no error, the worst failure mode there
  # is (measured: the row read '' where perl reads 'AB').  Such a statement
  # keeps its RUN position, which is the PRE-EXISTING divergence from perl
  # rather than a new silent wrong.  The test is the one Parser2's nested-sub
  # route already asks for the same question (`text_refs_let_bound`, above).
  my $bucket = text_refs_let_bound($perl_code, $self->lex_home->{_let_bound_vars})
             ? 'runtime' : 'definitions';
  $self->_with_bucket($bucket, sub {
    $self->_emit(";; $comment ...");
    $self->_emit_value_loc($stmt) if $bucket eq 'definitions';
    $self->_emit("(p-register-overloads \"$pkg_name\" $args_cl)");
    $self->_emit("");
  });
}


# Process 'use lib' / 'no lib' statements
sub _process_use_lib {
  my ($self, $stmt, $perl_code, $type) = @_;
  $type //= 'use';

  # use lib is compile-time @INC manipulation — route to definitions bucket
  # so it appears before any 'require' or 'use' in the same section
  $self->_with_bucket('definitions', sub {
    $self->_emit(";; $perl_code");

    # `use lib LIST` IS `BEGIN { require lib; lib->import(LIST) }`, and PCL
    # runs perl's OWN lib.pm (task #2464): its import unshifts the list in one
    # step (`use lib qw(a b)` leaves a, b, ... in that order), puts an existing
    # arch/version subdirectory in front of each entry, and removes the later
    # DUPLICATES -- `use lib "/x"; use lib "/x"` leaves /x once, and a
    # directory already on @INC MOVES to the front.  `no lib LIST` is its
    # unimport, which removes every instance (it used to be a no-op here).
    # The argument LIST goes through the ordinary expression path, the way
    # perl evaluates it at compile time -- `use lib $FindBin::Bin`,
    # `"$FindBin::Bin/lib"`, a function call (task #2442); never
    # $child->string wrapped in CL quotes: `use lib "$ENV{HOME}/lib"` is
    # INTERPOLATED by perl (task #235).
    my @arg_tokens = $self->_use_import_arg_tokens($stmt);
    my $args_cl = @arg_tokens ? $self->_parse_expression(\@arg_tokens, $stmt, 1) : undef;
    $args_cl = undef if defined $args_cl && $args_cl eq '';
    $self->_emit("(p-eval-always");
    my $end = $self->_emit_use_loc($stmt);
    if ($type eq 'no') {
      $self->_emit("  (p-unimport \"lib\" " . ($args_cl // '(vector)') . "$end))");
    } else {
      $self->_emit("  (p-use \"lib\""
                   . (defined $args_cl ? " :import-args $args_cl" : '') . "$end))");
    }
    $self->_emit("");
  });
  return if $type eq 'no';

  # Also add to transpiler's inc_paths for module finding
  unshift @{$self->inc_paths}, Pl::IncDirs::use_lib_dirs($self, $stmt);
}


# Find a module file in @INC paths
# Returns the path to the .pm file, or undef if not found
#
# THE ONE RESOLVER, AND IT RECORDS HOW IT ANSWERED (task #1860).  The cache
# manifest must be able to re-ask THIS question later, and the runtime cannot
# ask it: this list is not the runtime's @INC.  It is
#
#   [ the file's own `use lib` dirs (unshifted, so AHEAD of everything),
#     the child perl's @INC in perl's order, with PCL's shim lib/ placed
#     ahead of perl's own directories (PCLPaths::program_inc, task #2462) ]
#
# -- and before any of it, a must-win shim (must_win_shim above), which is
# returned with nothing tried.
#
# so the manifest is made SELF-DESCRIBING instead: per resolved module it
# records every directory probed BEFORE the hit (the runtime re-probes exactly
# those — a file appearing in one of them is a dependency that has MOVED) and
# whether the hit was in the HEAD or in the BASE (only a BASE hit can be moved
# by a change to the runtime's own search path).  BASE is the child perl's
# part of the list (%_base_dirs, recorded when the list is built); a hit in a
# `use lib` dir or in the shim is HEAD.
sub _find_module_file {
  my ($self, $module) = @_;

  # Convert Module::Name to Module/Name.pm
  my $file = $module;
  $file =~ s/::/\//g;
  $file .= '.pm';

  if (my $shim = must_win_shim($file)) {
    # Nothing was probed before it, and it is HEAD: no search path can move it.
    Pl::ProtoCache::note_resolution($module, $shim, [], 1);
    return $shim;
  }
  my @tried;
  for my $inc (@{$self->inc_paths}) {
    my $path = "$inc/$file";
    if (-f $path) {
      my $head = (ref $inc || !$_base_dirs{$inc}) ? 1 : 0;
      Pl::ProtoCache::note_resolution($module, $path, \@tried, $head);
      return $path;
    }
    # An @INC code ref has no directory spelling and is no directory to probe
    # (the runtime's own -I derivation skips it for the same reason).
    next if ref $inc || !defined $inc || !length $inc;
    push @tried, $inc;
  }

  return undef;
}


# How _extract_module_prototypes answered each module, process-wide as its own
# memo is: { skip => 1 } (a shim that states no parse facts), { path => undef } (no file),
# { path => FILE, shim => 0|1, overlay => 0|1 }.  Read by use_unresolved_reason.
my %_module_how;

# Extract prototypes from a module by parsing it at transpile time.
# Returns the Environment from parsing, or undef on failure.
#
# NOTE: This is RECURSIVE. When the module being parsed contains 'use'
# statements, those trigger _extract_module_prototypes() calls for their
# modules, and so on. The _parsing_modules hash (shared across all
# recursive calls) prevents infinite loops from circular dependencies.
# Results are memoized in a state hash to avoid re-parsing modules.
sub _extract_module_prototypes {
  my ($self, $module) = @_;

  # L1 — the in-process memo (persists across all calls).  L2 is the on-disk
  # one below (Pl::ProtoCache, task #560): this one dies with the process, and
  # every `pl2cl` was therefore paying the whole transitive PPI walk again.
  state $cache = {};
  # What the walk for each module RESOLVED (its transitive dependency list) and
  # whether its result depended on where the process started.  An L1 hit must
  # report both to the walk that is asking, exactly as a fresh walk would.
  state $walk  = {};
  # Set (possibly to undef) only for modules that reached path resolution.
  state $paths = {};

  # The facts overlay each module resolved to (task #2878); undef = none.
  state $overlays = {};

  # Return cached result if already parsed
  if (exists $cache->{$module}) {
    _note_module_dep($module, $paths, $walk);
    _note_overlay_dep($module, $overlays);
    return $cache->{$module};
  }
  # HOW the module was answered goes to %_module_how below (s552a): a shim
  # skipped for cost, no file, PCL's shim, a facts overlay or a file -- what
  # use_unresolved_reason reads.

  # (There used to be a skip here, of `Test2::*` and `Test::*` BY NAME —
  # everything but Test::More.  It was a compile-time cost measure and it cost
  # CORRECTNESS: a `(&)` prototype such a module declares never reached the
  # block-form parser, so `blk { 42; }` was DROPPED and `blk { 42 }` was
  # silently mis-parsed into `(pl-blk 42)` — the block's VALUE where perl
  # passes a code ref.  That was 79 of the 83 drops in the cpan-t census
  # population, and a CPAN-module name inside Pl/ is CLAUDE.md 9a's hard stop
  # besides.  Removed s446k (task #478, ruled s439).
  #
  # THE COST IT WAS BUYING, measured over that population (289 files, one
  # pl2cl process each): 65.5 s / 83 drops with the skip, 281.3 s / 11 drops
  # without it — 4.3x, because a `use Test2::API` walk is 27 modules and
  # 242 KB of PPI parsing and every process pays it again.  The ruling's
  # fallback was a BUDGET on the recursive walk; it was implemented and
  # measured and is NOT here, because its cost curve is not monotone: a
  # partial walk cannot go in the process-wide memo (a truncated env would
  # make file 2's emission depend on file 1's leftover budget), so a cut
  # forces re-walks and 128 KB measured SLOWER (51.6 s / 40 files) than no
  # budget at all (37.9 s).  Only the extreme — read the file's own includes
  # and never recurse — was faster (23.8 s), and that one breaks a genuine
  # re-export chain (`use Encode` in perl-tests/tr.t reaches Storable at
  # depth 2).  The fix for the cost was to memoize the FACTS across processes
  # — Pl::ProtoCache, the L2 lookup below (task #560).

  # Cycle detection.  A walk cut short here produced facts that depend on
  # WHICH module the process reached first, so nothing on the stack may be
  # written to the on-disk cache (Pl::ProtoCache's POD says why).
  if ($self->_parsing_modules->{$module}) {
    Pl::ProtoCache::taint();
    return undef;
  }
  local $self->_parsing_modules->{$module} = 1;

  my $module_path = $self->_find_module_file($module);
  # Both answers are facts the enclosing walk used — "resolves to this file"
  # and "does not resolve at all" (a dist's t/lib can change either).
  $paths->{$module} = $module_path;
  Pl::ProtoCache::note_dep('mod', $module, $module_path);
  if (defined $module_path && shim_without_parse_facts($module_path)) {
    # The facts overlay (task #2878) is DATA about the module, not a walk of
    # it: a module skipped for cost still gets the facts its overlay states.
    my $overlay = $self->_facts_overlay_path($module);
    $overlays->{$module} = $overlay;
    _note_overlay_dep($module, $overlays);
    $_module_how{$module} = { skip => 1 };
    return $cache->{$module} =
      $overlay ? $self->_facts_overlay_env($module, $overlay) : undef;
  }
  $_module_how{$module} = { path => $module_path };
  return $cache->{$module} = undef unless $module_path;
  my $overlay = $self->_facts_overlay_path($module);
  $overlays->{$module} = $overlay;
  $_module_how{$module}{shim}    = index($module_path, "$_pcl_lib_dir/") == 0 ? 1 : 0;
  $_module_how{$module}{overlay} = $overlay ? 1 : 0;

  # L2 — the on-disk memo.  A hit prunes the whole branch: the entry already
  # holds what the recursive walk below would have merged, and its recorded
  # dependencies have just been re-resolved and re-stat'ed.  The overlay's
  # bytes are part of the key (task #2878).
  if (my $hit = Pl::ProtoCache::load($module, $module_path,
                                     sub { $self->_find_module_file($_[0]) },
                                     $overlay)) {
    $walk->{$module} = { deps => $hit->{deps}, taint => 0 };
    Pl::ProtoCache::note_deps($hit->{deps});
    return $cache->{$module} = $hit->{env};
  }

  # A `use lib` inside a module mutates the inc_paths list every later
  # resolution in this process reads, so a walk that changed it is not a fact
  # about the module either.  Compared across the walk, so it stays true
  # however the mutation is spelled.
  my $inc_before = join "\0", @{ $self->inc_paths };
  Pl::ProtoCache::begin_walk();
  # The overlay's resolution -- or its absence -- is a fact this walk used.
  _note_overlay_dep($module, $overlays);
  my $module_env = $self->_walk_module_prototypes($module, $module_path);
  $self->_merge_facts_overlay($module, $module_env, $module_path, $overlay)
    if $module_env && $overlay;
  Pl::ProtoCache::taint() if join("\0", @{ $self->inc_paths }) ne $inc_before;
  my $frame = Pl::ProtoCache::end_walk();
  $walk->{$module} = $frame;
  Pl::ProtoCache::note_deps($frame->{deps});
  # store() is the ONE place that decides whether this walk may be written —
  # a tainted frame leaves no entry, and says so in the stats.
  Pl::ProtoCache::store($module, $module_path, $module_env, $frame, $overlay)
    if $module_env;

  return $cache->{$module} = $module_env;
}

# Report a module the enclosing walk has just consulted through the L1 memo:
# the same dependency facts a fresh walk would have recorded.
sub _note_module_dep {
  my ($module, $paths, $walk) = @_;
  Pl::ProtoCache::note_dep('mod', $module, $paths->{$module})
    if exists $paths->{$module};
  my $w = $walk->{$module} or return;
  Pl::ProtoCache::note_deps($w->{deps});
  Pl::ProtoCache::taint() if $w->{taint};
  return;
}

# ---------------------------------------------------------------------------
# THE FACTS OVERLAY (task #2878; docs/shipped-modules.md "Facts overlays").
#
# A sub -- or a prototype -- that only BEGIN-time CODE installs (a glob-assign
# loop over a name list, an eval-built sub, a computed export list) is
# invisible to a static parse, so a later bareword call is read wrong.  The
# fact is supplied in advance, in perl's own syntax for it: a FORWARD
# DECLARATION (`sub _IS_VMS ();`) in a per-module file of declarations, the
# module `PCL::Facts::<Module>`, resolved by the ONE resolver above under
# every root of the search list (PCL's lib/ ships the overlays; a test
# fixture carries its own under its -I root).  The real module still runs and
# installs the real sub; the overlay defines nothing at run time.
#
# ONE reader: the overlay is walked by _walk_module_prototypes, exactly like a
# module's source, and MERGED into the module's facts (_merge_facts_overlay):
# it fills an absence, a disagreement DIES naming both files, export lists
# are unioned.  Two consumers, both existing registration paths: the `use`
# merge (#2871 positional) and the module's own unit (register_unit_overlay).

# The overlay file for MODULE, or undef.  The overlay of an overlay is none.
sub _facts_overlay_path {
  my ($self, $module) = @_;
  return undef if $module =~ /\APCL::Facts::/;
  local $!;
  return $self->_find_module_file("PCL::Facts::$module");
}

# A FOUND overlay is a dependency of every walk that consulted it: an overlay
# that changes or vanishes invalidates a cached walk and a cached module
# (Pl::ProtoCache and the script manifest re-resolve `mod` dependencies).  An
# ABSENT one is NOT recorded: every module would add a `missing:` entry that
# every cached run re-probes over every root at start-up (measured: the
# script manifest, Pl/t/script-cache-01.t).  So a NEW overlay for a module
# already cached takes effect at the next generation bump -- a shipped
# overlay arrives with one -- or after the cache is cleared.
sub _note_overlay_dep {
  my ($module, $overlays) = @_;
  my $path = $overlays->{$module};
  return if !defined $path;
  Pl::ProtoCache::note_dep('mod', "PCL::Facts::$module", $path);
  return;
}

# The overlay's facts, as an Environment: validated (declarations only), then
# read by THE module walk.  Memoized per file for the process.
sub _facts_overlay_env {
  my ($self, $module, $path) = @_;
  state $memo = {};
  return $memo->{$path} if exists $memo->{$path};
  validate_facts_overlay($path, $module);
  Pl::ProtoCache::begin_walk();
  # Walked under the OVERLAY's name: the walk's proto-oracle dump (#391) is
  # keyed on it, and the real module's own dump must not be overwritten (#2954).
  my $env = $self->_walk_module_prototypes("PCL::Facts::$module", $path);
  Pl::ProtoCache::end_walk();
  die "PCL: facts overlay $path: could not be read\n" if !$env;
  return $memo->{$path} = $env;
}

# An overlay is DECLARATIONS, never code (rule 12): anything else dies naming
# the file and line.
sub validate_facts_overlay {
  my ($path, $module) = @_;
  require PPI;
  my $doc = PPI::Document->new($path)
    or die "PCL: facts overlay $path: PPI cannot parse it\n";
  my $seen_package;
  for my $st ($doc->schildren) {
    next if _facts_overlay_stmt_ok($st, $module, \$seen_package);
    (my $show = $st->content) =~ s/\s+/ /g;
    die sprintf "PCL: facts overlay %s line %d: an overlay holds declarations"
      . " only (package %s first, then any other package its file declares;"
      . " sub NAME (PROTO); our \@EXPORT/\@EXPORT_OK/"
      . "%%EXPORT_TAGS = literal list; our \$NAME :pcl_script_dir; 1;) -- found: %s\n",
      $path, $st->line_number, $module, substr($show, 0, 70);
  }
  return 1;
}

my $_QW_LIST = qr{qw\s*(?:\([^()]*\)|\[[^\[\]]*\]|\{[^{}]*\}|<[^<>]*>|/[^/]*/)};

sub _facts_overlay_stmt_ok {
  my ($st, $module, $seen_package) = @_;
  return 1 if $st->isa('PPI::Statement::End') || $st->isa('PPI::Statement::Data');
  # The FIRST package statement is the module's own; a later one names another
  # package the module's FILE declares (IO::Compress::Base::Common's `package
  # U64;`, task #3521) -- its declarations are recorded under that package.
  if ($st->isa('PPI::Statement::Package')) {
    return 0 if $st->find_first('PPI::Structure::Block');
    my $first = !$$seen_package;
    $$seen_package = 1;
    return $first ? $st->namespace eq $module : 1;
  }
  if ($st->isa('PPI::Statement::Sub')) {
    return !$st->isa('PPI::Statement::Scheduled') && $st->forward ? 1 : 0;
  }
  my $c = $st->content;
  return 1 if $c =~ /\A1\s*;\z/;
  return 0 if !$st->isa('PPI::Statement::Variable');
  return 1 if $c =~ /\Aour\s*\@EXPORT(?:_OK)?\s*=\s*$_QW_LIST\s*;\z/;
  return 1 if $c =~ /\Aour\s*\$\w+\s*:\s*pcl_script_(?:real_)?dir\s*;\z/;   # Pl::IncDirs
  return 1
    if $c =~ /\Aour\s*%EXPORT_TAGS\s*=\s*\(\s*(?:\w+\s*=>\s*\[\s*$_QW_LIST\s*\]\s*,?\s*)*\)\s*;\z/;
  return 0;
}

# Merge an overlay's facts into the facts a walk of the module's source
# produced.  The overlay fills an ABSENCE; a name both declare with different
# prototypes is a CONFLICT and dies naming both files; exports are unioned.
sub _merge_facts_overlay {
  my ($self, $module, $module_env, $module_path, $overlay) = @_;
  my $oenv = $self->_facts_overlay_env($module, $overlay);
  for my $name (sort keys %{ $oenv->prototypes }) {
    my $rec = $oenv->prototypes->{$name} or next;
    next if $oenv->is_builtin_seed_record($name, $rec);
    my $src = $module_env->prototypes->{$name};
    if ($src && !$module_env->is_builtin_seed_record($name, $src)) {
      Pl::Environment::overlay_conflict_check("${module}::$name", $rec, $overlay,
                                              $src, $module_path);
      # The source's record stands; a fact the overlay ADDS to an agreeing
      # prototype (the import directive, #4881) joins it.
      _carry_import_directive($module_env, $name, $module) if $rec->{import_directive};
      next;
    }
    $module_env->prototypes->{$name} = _imported_record($rec);
    my $per = $oenv->pkg_prototypes->{$name} || {};
    $module_env->pkg_prototypes->{$name}{$_} //= _imported_record($per->{$_})
      for keys %$per;
  }
  $module_env->export_names({ %{ $module_env->export_names || {} },
                              %{ $oenv->export_names || {} } });
  my %sets = %{ $module_env->import_sets || {} };
  my $osets = $oenv->import_sets || {};
  for my $k (keys %$osets) {
    my %seen;
    $sets{$k} = [ grep { !$seen{$_}++ } @{ $sets{$k} || [] }, @{ $osets->{$k} } ];
  }
  $module_env->import_sets(\%sets);
  return;
}

# The import-directive fact on the module's own record of NAME: the flat entry
# and the module package's entry (the one a merge's `$own` lookup reads).
sub _carry_import_directive {
  my ($module_env, $name, $module) = @_;
  my $flat = $module_env->prototypes->{$name};
  $module_env->prototypes->{$name} = { %$flat, import_directive => 1 }
    if ref($flat) eq 'HASH';
  my $per = $module_env->pkg_prototypes->{$name} || {};
  $per->{$module} = { %{ $per->{$module} }, import_directive => 1 }
    if ref($per->{$module}) eq 'HASH';
  return;
}

# The module's OWN unit: File/Path.pm calls its own `_IS_VMS`, which its own
# BEGIN block installs.  When the file being transpiled IS PACKAGE's module
# file (its name ends in Package/Path.pm), the overlay's declarations are in
# force from the `package` statement's SITE on, registered like an import; a
# local declaration of the same name with another prototype dies (conflict).
# The check is not here: this runs BEFORE the unit's sub pre-scan registers
# its own subs (#2954 -- a check here never fired), so the record carries
# from_overlay + overlay_unit and add_prototype asks the ONE conflict rule
# when the unit's own declaration replaces it.
sub register_unit_overlay {
  my ($self, $package, $unit_file, $site) = @_;
  return if !defined $unit_file || !defined $package;
  (my $rel = "$package.pm") =~ s{::}{/}g;
  return if $unit_file !~ m{(?:\A|/)\Q$rel\E\z};
  # The root the module was found in comes first: a module unit is
  # transpiled with the RUNTIME's search list, which a shared pl2cl server
  # does not carry (pl2cl's client block; task #3022).
  my $beside = substr($unit_file, 0, length($unit_file) - length($rel))
             . "PCL/Facts/$rel";
  my $overlay = -f $beside ? $beside : $self->_facts_overlay_path($package);
  return if !$overlay;
  # A fact this transpile used (found only -- _note_overlay_dep says why): the
  # module cache's sidecar re-checks it, so an edited overlay re-transpiles.
  # One found BESIDE the unit is a `file` dependency: no name walk found it, so
  # a `mod` record has no `resolve` line and the runtime reads the entry as
  # stale on EVERY run (lib/File/Glob.pm, #6884).
  if ($overlay eq $beside) {
    my $abs = Cwd::abs_path($overlay) // $overlay;
    Pl::ProtoCache::note_dep('file', $abs, $abs);
  }
  else {
    Pl::ProtoCache::note_dep('mod', "PCL::Facts::$package", $overlay);
  }
  my $oenv = $self->_facts_overlay_env($package, $overlay);
  my $env  = $self->environment;
  for my $name (sort keys %{ $oenv->prototypes }) {
    my $rec = $oenv->prototypes->{$name} or next;
    next if $oenv->is_builtin_seed_record($name, $rec);
    # Only the facts the overlay states for THIS package: a second package's
    # declarations (task #3521) are the unit's own `package OTHER;` section's,
    # which declares them itself -- registered here they would answer in the
    # module's package, above any definition.
    my $per = $oenv->pkg_prototypes->{$name};
    if ($per && %$per) {
      $rec = $per->{$package} or next;
    }
    my $r = _imported_record($rec);
    @$r{qw(from_overlay overlay_unit)} = ($overlay, $unit_file);
    $env->add_prototype($name, $r, $package, $site);
  }
  return;
}

# THE walk itself: one PPI parse of the module and the fact collection over it.
# Split out of _extract_module_prototypes so the cache bookkeeping brackets
# exactly one call (every failure path below leaves through the same return).
sub _walk_module_prototypes {
  my ($self, $module, $module_path) = @_;

  my $module_env = Pl::Environment->new();

  my $module_parser = Pl::Parser->new(
    filename                => $module_path,
    environment             => $module_env,
    inc_paths               => $self->inc_paths,
    _parsing_modules        => $self->_parsing_modules,
    collect_prototypes_only => 1,
  );

  # ONE PPI parse (ppi_doc = _ppi_parse: the shared repairs + the :prototype
  # attribute pre-pass); the walk may recursively call
  # _extract_module_prototypes() for the module's own `use` statements.
  my $doc = eval { $module_parser->ppi_doc };
  return undef unless $doc;
  eval { $module_parser->collect_prototypes($doc) };
  if ($@) {
    warn "Failed to extract prototypes from $module: $@";
    return undef;
  }
  # PCL_PROTO_ORACLE=DIR (task #391 measurement): dump what this walk
  # produced — the prototype records and the export names — one JSON file
  # per module, so a facts-only walk can be diffed against it.
  _dump_proto_oracle($module, $module_path, $module_env) if $ENV{PCL_PROTO_ORACLE};

  # The packages the file declares are known to its user (#8657).
  $module_env->add_package($_->namespace)
    for grep { $_->namespace } @{ $doc->find('PPI::Statement::Package') || [] };

  # Record @EXPORT/@EXPORT_OK names: _merge_module_prototypes imports exported
  # plain subs for their EXISTENCE (a bareword before a comma is a call only
  # for a known sub — `catfile(updir, ...)`).  The scan reads qw() lists: the
  # shape every shim (and nearly every real module) uses.
  my %exported;
  for my $st (@{ $doc->find('PPI::Statement::Variable') || [] }) {
    my $content = $st->content;
    next if $content !~ /\@EXPORT(?:_OK)?\b/;
    while ($content =~ /qw\s*[\(\[\{<]\s*([^)\]\}>]*)/g) {
      $exported{$_} = 1 for split ' ', $1;
    }
  }
  # ... and the @EXPORT the import sets resolve in every other literal
  # spelling (`our @EXPORT = 'f'`, `('f', 'g')`, `(@a, @b)`: #7422).
  my $sets = module_import_sets($doc);
  $exported{$_} = 1 for @{ $sets->{''} || [] };
  $module_env->export_names(\%exported);
  $module_env->import_sets($sets);
  # A no-argument delegate `Other->import()` in the import sub answers from
  # Other's own walk, memoised by this module's `use` of it (#6638).
  $module_env->import_effects(module_import_effects($doc, sub {
    my $denv = eval { $module_parser->_extract_module_prototypes($_[0]) };
    return $denv ? $denv->import_effects : undef;
  }));

  return $module_env;
}

# What `use MODULE` does to the IMPORTING SCOPE, read off the module's own
# `import` sub (Environment::import_effects): plain perl a user could write,
# recognised by its shape -- never by a module name (rule 9a).
#   feature->import(LIST) / experimental->import(LIST)  => features (#2872)
#   require utf8; utf8->import / utf8::import()         => features: the
#     pseudo-feature `utf8` (#6638; a string eval's site carries the same name)
#   Other::Module->import() with NO arguments           => Other's own effects
#     (a delegation, #6638: Test2::V0 -> Test2::Plugin::UTF8)
#   overload::constant KIND => \&NAME, ...             => constant (#2874)
# The quoted words of the LIST count; anything computed is not a fact.  A
# constant handler must be a NAMED sub (`\&NAME`, qualified into the package
# the import sub is in): the transpiler compiles each literal of KIND in the
# `use`'s scope as a call NAME('TEXT') -- perl calls the handler with the
# literal's source text first -- so an anonymous handler is not a fact.  A
# condition around a call is not read (as for feature->import): a module whose
# import switches a pragma on only sometimes is read as switching it on
# (not-supported.md ns-import-effect-conditions).  $RESOLVE (optional) maps a
# delegate's module name to its import effects.
sub module_import_effects {
  my ($doc, $resolve) = @_;
  my %fx;
  # perl's utf8::import is in utf8.pm: the module loads it itself
  my $loads_utf8 = $doc->content =~ /\b(?:require|use)\s+utf8\b/ ? 1 : 0;
  for my $sub (@{ $doc->find('PPI::Statement::Sub') || [] }) {
    next if ($sub->name // '') ne 'import';
    my $pkg = 'main';
    for my $p (@{ $doc->find('PPI::Statement::Package') || [] }) {
      last if $p->line_number > $sub->line_number;
      $pkg = $p->namespace;
    }
    my $c = _import_loops_unrolled($sub->content);
    while ($c =~ /\b(?:feature|experimental)->import\s*\(([^)]*)\)/g) {
      my $args = $1;
      push @{ $fx{features} }, $1 while $args =~ /['"]([\w:.]+)['"]/g;
      while ($args =~ m{qw\s*[(\[{<]([^)\]}>]*)}g) {
        push @{ $fx{features} }, split ' ', $1;
      }
    }
    push @{ $fx{features} }, 'utf8'
      if $loads_utf8
      && $c =~ /(?:\butf8|(['"])utf8\1)\s*->\s*import\b(?!::)|\butf8::import\b/;
    if ($resolve) {
      while ($c =~ /(?<![\$\@%&\w:'"])([^\W\d]\w*(?:::\w+)*)\s*->\s*import\b(?!::)\s*(?:\(\s*\))?\s*(?=[;}]|\b(?:if|unless)\b)/g) {
        my $name = $1;
        next if $name eq $pkg || $name =~ /^(?:utf8|feature|experimental|SUPER|__PACKAGE__)\z/;
        my $dfx = $resolve->($name) or next;
        push @{ $fx{features} }, @{ $dfx->{features} || [] };
      }
    }
    while ($c =~ /overload::constant\b([^;]*)/g) {
      my $args = $1;
      while ($args =~ /['"]?(integer|float|binary)['"]?\s*=>\s*\\&([\w:]+)/g) {
        my ($kind, $name) = ($1, $2);
        $fx{constant}{$kind} = $name =~ /::/ ? $name : "${pkg}::$name";
      }
    }
  }
  return \%fx;
}

# An import sub's loop of `$_->import` over a word list, written out as the
# calls it makes, so module_import_effects reads ONE spelling of a call
# (#6638): `$_->import for qw(strict warnings utf8);` (Mojo::Base's spelling
# of `use strict; use warnings; use utf8`) => `strict->import(); ...`.  (The
# `experimental->import($_) for qw(...)` loop is NOT written out: Mojo::Base
# runs it only for its `-signatures` flag, and conditions are not read.)
# A TEXT rewrite, and by construction it does not see a loop variable other
# than `$_`, a list held in an array (`$_->import for @PRAGMAS`), or
# `->import` called with arguments in the loop.  Do not extend it spelling by
# spelling: the next spelling that is needed is the signal to read the import
# sub through the parser instead (not-supported.md ns-import-effect-conditions).
sub _import_loops_unrolled {
  my ($c) = @_;
  # The block spelling `for (qw(...)) { $_->import }` -- also the module
  # walk's own rewrite of the modifier -- as the modifier first.
  my $qw = qr/qw\s*[(\[{<][^)\]}>]*[)\]}>]/;
  $c =~ s/\bfor(?:each)?\s*\(\s*($qw)\s*\)\s*\{\s*(\$_\s*->\s*import\b[^{};]*?)\s*;?\s*\}/$2 for $1;/g;
  $c =~ s/\$_\s*->\s*import\b(?:\s*\(\s*\))?\s+for(?:each)?\s*\(?\s*qw\s*[(\[{<]([^)\]}>]*)[)\]}>]\s*\)?/
          join ' ', map "$_->import();", split ' ', $1/ge;
  return $c;
}

# What a `use MODULE` imports by NAME (task #2873; widened by #3184):
# '' => @EXPORT (what a `use` with NO list imports) and ':tag' => each
# %EXPORT_TAGS list (Exporter's `:tag` spelling).  The lists are read the way
# the module BUILDS them, statically: a list is qw() words, quoted names,
# `@ARRAY` members (the module's own earlier literal arrays -- Encode's
# `all => [ @EXPORT, @EXPORT_OK ]`), `\@ARRAY` and `@{ $EXPORT_TAGS{NAME} }`
# (a tag built from another tag); anything computed contributes nothing.  A
# leading `&` is stripped from every name (Exporter accepts `&name` for the
# sub -- Text::Balanced's tags).  Statements are read in the order perl runs
# them before the import: the module's top-level BEGIN blocks first, then its
# main line (an assignment reads the arrays as they stand at that point).
sub module_import_sets {
  my ($doc) = @_;
  my (@begin, @main);
  for my $st (@{ $doc->find('PPI::Statement') || [] }) {
    my $par = $st->parent or next;
    if ($par->isa('PPI::Document')) { push @main, $st; next; }
    next if !$par->isa('PPI::Structure::Block');
    my $sch = $par->parent;
    push @begin, $st
      if $sch && $sch->isa('PPI::Statement::Scheduled')
         && ($sch->type // '') eq 'BEGIN'
         && $sch->parent && $sch->parent->isa('PPI::Document');
  }
  my (%arrays, %tags);
  my $resolve = sub {
    my ($items) = @_;
    return [ map {;
      $_->[0] eq 'w' ? $_->[1]
      : $_->[0] eq '@' ? @{ $arrays{ $_->[1] } || [] }
      : @{ $tags{ $_->[1] } || [] }
    } @$items ];
  };
  for my $st (@begin, @main) {
    my $c = $st->content;
    if ($c =~ /\A(?:our\s+|my\s+)?\@(\w+)\s*=\s*(.*?)\s*;?\s*\z/s) {
      $arrays{$1} = $resolve->(_literal_list_items($2));
    } elsif ($c =~ /\A(?:our\s+|my\s+)?%EXPORT_TAGS\s*=\s*\((.*)\)\s*;?\s*\z/s) {
      my $body = $1;
      while ($body =~ /(\w+)\s*=>\s*(?:\[([^\]]*)\]|\\\@(\w+))/g) {
        my ($tag, $list, $arr) = ($1, $2, $3);
        $tags{$tag} = $resolve->(defined $list ? _literal_list_items($list)
                                                : [['@', $arr]]);
      }
    } elsif ($c =~ /\A\$EXPORT_TAGS\{\s*['"]?(\w+)['"]?\s*\}\s*=\s*\[([^\]]*)\]\s*;?\s*\z/s) {
      $tags{$1} = $resolve->(_literal_list_items($2));
    }
  }
  my %sets;
  $sets{''} = $arrays{EXPORT} if $arrays{EXPORT};
  $sets{":$_"} = $tags{$_} for keys %tags;
  for my $list (values %sets) {
    s/\A&// for @$list;
  }
  return \%sets;
}

# The members of a literal list's TEXT (module_import_sets): ['w', NAME] for
# a qw() word or a quoted name, ['@', ARRAY] for `@ARRAY` / `\@ARRAY`,
# ['t', TAG] for `@{ $EXPORT_TAGS{TAG} }`.  An element of any other shape
# (a call, an interpolation, a map) is computed and contributes nothing.
my %_QW_CLOSE = ('(' => ')', '[' => ']', '{' => '}', '<' => '>');
sub _literal_list_items {
  my ($text) = @_;
  my @items;
  $text =~ s/\A\s*\(\s*(.*?)\s*\)\s*\z/$1/s;
  while (length $text) {
    $text =~ s/\A[\s,]+//;
    last if !length $text;
    if ($text =~ s/\Aqw\s*([^\w\s])//) {
      my $close = $_QW_CLOSE{$1} // $1;
      my $end = index($text, $close);
      last if $end < 0;
      push @items, map { ['w', $_] } split ' ', substr($text, 0, $end);
      substr($text, 0, $end + 1) = '';
    } elsif ($text =~ s/\A\\?\@(\w+)//) {
      push @items, ['@', $1];
    } elsif ($text =~ s/\A\@\{\s*\$EXPORT_TAGS\{\s*['"]?(\w+)['"]?\s*\}\s*\}//) {
      push @items, ['t', $1];
    } elsif ($text =~ s/\A(['"])(&?[\w:]+)\1//) {
      push @items, ['w', $2];
    } else {
      # A computed element: skip it to the next top-level comma.
      $text =~ s/\A[^,]*//;
    }
  }
  return \@items;
}

sub _dump_proto_oracle {
  my ($module, $path, $env) = @_;
  require JSON::PP;
  (my $slug = $module) =~ s/[^\w.]+/_/g;
  my $dir = $ENV{PCL_PROTO_ORACLE};
  my %rec;
  for my $name (sort keys %{ $env->prototypes }) {
    my $p = $env->prototypes->{$name};
    # default_cl carries compiled CL text (a signature default) — keep it, it
    # is part of the record a caller receives.
    $rec{$name} = $p;
  }
  my $out = { module => $module, path => $path, prototypes => \%rec,
              export_names => [ sort keys %{ $env->export_names // {} } ] };
  open my $o, '>:raw', "$dir/$slug.json" or die "$dir/$slug.json: $!";
  print $o JSON::PP->new->utf8->canonical->pretty->encode($out);
  close $o;
}


# Extract prototypes from a file required by literal path (require "./test.pl").
# This is the require-equivalent of _extract_module_prototypes: perl-tests load
# their assertion helpers via `require './test.pl'` (not `use Test::More`), and
# that file declares the real prototypes (sub is ($$@), ...) which child_context
# needs to impose SCALAR context on the leading args.  Nested requires in the
# parsed file recurse through this same path, so the test.pl -> t/test.pl
# redirect is followed automatically.
sub _extract_file_prototypes {
  my ($self, $path) = @_;
  return undef if index($path, "\0") >= 0;   # names no file (-f would warn); the require itself dies
  state $cache = {};
  state $walk  = {};   # what each walk resolved — see _extract_module_prototypes

  # Resolve the path: relative to cwd first, then to the source file's dir,
  # then walking UP the source file's ancestors.  The ancestor walk handles
  # Perl's ubiquitous test idiom `chdir 't' if -d 't'; require './test.pl'`:
  # at RUNTIME the process is in the `t/` dir so `./test.pl` resolves, but at
  # COMPILE time the source is e.g. `.../t/io/scalar.t` while `test.pl` lives in
  # the grandparent `.../t/`.  Searching ancestors for the (leading-`./`-stripped)
  # basename-path finds it, so the required file's prototypes (test.pl's
  # `sub is ($$@)`) are learned and child_context can impose SCALAR context.
  my $rel = $path;
  $rel =~ s{^\./}{};
  my @candidates = ($path);
  if ($self->filename) {
    require File::Basename;
    my $dir = File::Basename::dirname($self->filename);
    if (defined $dir && length $dir) {
      push @candidates, "$dir/$path";
      # Walk up to 8 ancestors looking for the (relative) required file.
      my $up = $dir;
      for (1 .. 8) {
        push @candidates, "$up/$rel";
        my $parent = File::Basename::dirname($up);
        last if !defined $parent || !length $parent || $parent eq $up;
        $up = $parent;
      }
    }
  }
  my $resolved;
  for my $c (@candidates) {
    if (-f $c) { $resolved = $c; last; }
  }
  return undef unless $resolved;

  require Cwd;
  my $abs = Cwd::abs_path($resolved) // $resolved;
  # This file is an input of whatever walk is asking (a module may `require`
  # one), whether it is parsed now or answered from the memo.  Not cached to
  # disk itself: a path-required file is resolved relative to the REQUIRING
  # file and to the cwd, so it is not keyed by a module name (task #560).
  Pl::ProtoCache::note_dep('file', $abs, $abs);
  if (exists $cache->{$abs}) {
    Pl::ProtoCache::note_deps($walk->{$abs}{deps}) if $walk->{$abs};
    Pl::ProtoCache::taint() if $walk->{$abs} && $walk->{$abs}{taint};
    return $cache->{$abs};
  }

  # Cycle detection (shared across the require chain)
  if ($self->_parsing_modules->{"file:$abs"}) {
    Pl::ProtoCache::taint();
    return undef;
  }
  local $self->_parsing_modules->{"file:$abs"} = 1;

  Pl::ProtoCache::begin_walk();
  my $file_env = $self->_walk_file_prototypes($abs);
  my $frame = Pl::ProtoCache::end_walk();
  $walk->{$abs} = $frame;
  Pl::ProtoCache::note_deps($frame->{deps});
  return $cache->{$abs} = $file_env;
}

# THE walk for a path-required file — see _walk_module_prototypes.
sub _walk_file_prototypes {
  my ($self, $abs) = @_;
  my $file_env = Pl::Environment->new();
  my $file_parser = Pl::Parser->new(
    filename                => $abs,
    environment             => $file_env,
    inc_paths               => $self->inc_paths,
    _parsing_modules        => $self->_parsing_modules,
    collect_prototypes_only => 1,
  );
  my $doc = eval { $file_parser->ppi_doc };
  return undef unless $doc;
  eval { $file_parser->collect_prototypes($doc) };
  return undef if $@;
  _dump_proto_oracle("file:$abs", $abs, $file_env) if $ENV{PCL_PROTO_ORACLE};
  return $file_env;
}


# A module's record as it crosses a `use`: tagged from_module, and WITHOUT the
# site it had in the module's own document -- the import is in force from the
# importing statement, whose site the caller publishes as reg_site (task
# #2871; a cached module record may still carry a site from another process).
sub _imported_record {
  my ($proto) = @_;
  my %r = (%$proto, from_module => 1);
  # ... and without a literal constant's FOLD (task #4982): an imported
  # constant's value is not in this unit's text, so a use of it stays a call.
  # An OVER-IMPORT mark (#6850) crosses with the record: a merge into the
  # importer's own scope settles it anew ($add), the stash pass keeps it.
  delete @r{qw(at const_cl const_pkg)};
  return \%r;
}

# An import list as Exporter reads it (task #2878): `:tag` names the
# `%EXPORT_TAGS` list and `:DEFAULT` the `@EXPORT` list -- the module's
# import_sets, which module_import_sets reads (and a facts overlay can
# supply: Capture::Tiny's `%EXPORT_TAGS = (all => \@EXPORT_OK)` is computed).
# A tag the facts do not hold imports nothing, as before.
sub _expand_import_tags {
  my ($module_env, $imports) = @_;
  my $sets = $module_env->import_sets || {};
  return map {
    /\A:(\w+)\z/ ? @{ $sets->{ $1 eq 'DEFAULT' ? '' : ":$1" } || [] } : $_
  } @$imports;
}

# Merge prototypes from another environment (only exported ones)
sub _merge_module_prototypes {
  my ($self, $module_env, $imports, $module, %opt) = @_;

  # A merged prototype is tagged from_module, and a merge never overwrites
  # a LOCAL declaration (an untagged entry).  Under v2, sub definitions are
  # HOISTED before the use statement's seam re-merge runs, so without this
  # the re-merge clobbered a local `sub modify_array(\$)` override with the
  # imported (\@) — and every later call auto-boxed the WRONG way (silent
  # wrong; Pl/t/prototype-01.t rows 80-82).  Re-merging the same module is
  # still idempotent (from_module entries overwrite each other freely).
  my $add = sub {
    my ($name, $proto, $over) = @_;
    my $existing = $self->environment->raw_prototype($name);
    # A builtin's seed row is no local declaration: `use autodie` imports a
    # sub named `open` with its own prototype (task #2873).
    return if $existing && !$existing->{from_module}
              && !$self->environment->is_builtin_seed_record($name, $existing);
    my $rec = _imported_record($proto);
    delete $rec->{over_import};
    $rec->{over_import} = 1 if $over;
    $self->environment->add_prototype($name, $rec);
  };

  # A module's subs are in its STASH whatever the import list says, so perl
  # parses a package-QUALIFIED call site — `Test2::API::context_do { … }`,
  # `List::Util::first { … } @$self` — with the declared prototype even when
  # the name was never imported (6 census drops).  Register the module env's
  # prototype facts under the MODULE's package, per-package ONLY: the flat
  # table is what unqualified call sites read, and those must keep resolving
  # exactly as before.  Two sources, both of which ProtoCache serializes (a
  # declared-subs pass was tried first and read empty on every L2 cache
  # hit — declared_subs is not in the record):
  #   (1) the module env's flat table, minus the builtin seed rows it was
  #       born with — what the module's own file declared or imported (an
  #       IMPORTED sub is in the importing module's stash too, so
  #       registering it under $module matches perl);
  #   (2) the per-package facts the module env accumulated from ITS own
  #       `use`s through this very pass — so a transitively loaded module's
  #       qualified spelling resolves here as it does in perl ('main'-owned
  #       rows are the facts walk's package-blind self-registrations, which
  #       (1) already covers under the module's real name).
  # A name the module OVER-IMPORTED (the mark set below) crosses with its MARK:
  # the prototype is the parse fact of last resort for the qualified call of a
  # sub the module installs at run time from another package (`*$_ =
  # Twin->can($_)` in a loop: `List::MoreUtils::part { ... } @l`, #7191), and
  # no knowledge that the module's package has such a sub (#6850,
  # Pl::Bareword reads the mark).
  # A name the module EXPORTS is the sub its OWN package declares (task
  # #3143): the flat table holds whichever same-named sub the walk met LAST
  # -- Encode's prototype-less `sub decode` in an encoding-object package
  # shadowed the exported `sub decode($$;$)`.  The qualified spelling asks
  # the module's package first and falls back to the flat entry (a name the
  # module itself imported and re-exports).
  my $own = sub {
    my ($name) = @_;
    return $module_env->module_prototype($module, $name);
  };

  # $module is undef for a path-required FILE, which has no package name to
  # own its subs — the pass is skipped.
  if (defined $module) {
    my $builtins = Pl::Environment::_builtin_prototypes();
    for my $name (keys %{ $module_env->prototypes }) {
      next if exists $builtins->{$name};
      my $proto = $own->($name) or next;
      my $rec = _imported_record($proto);
      delete $rec->{over_import} if $module_env->export_names->{$name};
      $self->environment->add_pkg_prototype($name, $rec, $module);
    }
    for my $bare (keys %{ $module_env->pkg_prototypes }) {
      my $per = $module_env->pkg_prototypes->{$bare};
      for my $pkg (keys %$per) {
        next if $pkg eq 'main' || !$per->{$pkg};
        $self->environment->add_pkg_prototype($bare, _imported_record($per->{$pkg}),
                                              $pkg);
      }
    }
  }

  # `use M ()` does not call M->import at all (perlfunc use): the stash facts
  # above stand (a qualified call still sees M's prototypes), the importing
  # scope gets NOTHING.  Merging every codegen-relevant prototype here made a
  # same-named sub the file declares BELOW its calls look in force ABOVE them
  # (the same-prototype re-registration keeps the earlier site) --
  # CPAN::FirstTime's `use ExtUtils::MakeMaker ()` + its own `sub prompt
  # ($;$)` (task #3961; use_imports_nothing is the ONE reading).
  return if $opt{none};

  # If specific imports requested, only import those.
  #
  # THIS IS WHERE THE STATIC READING GIVES UP on a `use` line (s552a, #2610):
  # a name the line imports that the module's facts hold no record of -- a
  # constant the module GENERATES (Data::Float's _mk_constant), a name its
  # own `import` makes up -- and a `:tag` they hold no list for import
  # NOTHING here.  They are RETURNED (the merge's only result), and
  # use_unresolved_reason reads them.
  if ($imports && @$imports) {
    my $sets = $module_env->import_sets || {};
    my @gaps = grep { /\A:(\w+)\z/ && !$sets->{ $1 eq 'DEFAULT' ? '' : ":$1" } }
               @$imports;
    for my $name (_expand_import_tags($module_env, $imports)) {
      my $proto = $own->($name);
      if ($proto) {
        $add->($name, $proto);
      } else {
        push @gaps, $name;
      }
    }
    return @gaps;
  }

  # Otherwise import @EXPORT (we'd need to track this in Environment)
  # For now, import all prototypes that affect code generation:
  # - has_block_arg: requires &{} wrapping
  # - reference params (\@, \%, \$): require auto-boxing
  # - scalar params ($): impose SCALAR context on that argument (child_context),
  #   so e.g. Test::More's is($$;$) evaluates `is(try {...}, ...)` in scalar
  #   context.  Any old-style prototype ($-proto) is a context signal now, so a
  #   plain ($$) sub propagates too — not just block/ref prototypes.
  # This is a simplification - full implementation would track @EXPORT
  my %default = map { $_ => 1 } @{ ($module_env->import_sets || {})->{''} || [] };
  for my $name (keys %{$module_env->prototypes}) {
    my $proto = $own->($name);
    next unless $proto;

    # Check if this prototype affects code generation
    my $needs_import = 0;
    $needs_import = 1 if $proto->{has_block_arg};

    # An old-style prototype with explicit parameter slots affects argument
    # context (scalar $, ref \X, or slurpy @/%) — import it so child_context
    # can apply the right wantarray to each argument.
    if ($proto->{is_proto} && $proto->{params} && @{$proto->{params}}) {
      for my $param (@{$proto->{params}}) {
        my $ptype = $param->{proto_type} // $param->{name} // '';
        if ($ptype =~ /^\\/ || $ptype eq '$' || $ptype eq '@' || $ptype eq '%') {
          $needs_import = 1;
          last;
        }
      }
    }

    # Exported plain sub: its EXISTENCE is the data — without it a bareword
    # use before a comma (`catfile(updir, ...)`) reads as a string.
    $needs_import = 1 if $module_env->export_names->{$name};

    # An EMPTY prototype is a PARSE fact, not an arity one, so it is imported
    # on the same footing as has_block_arg above and NOT through the export
    # scan (task #365).  `sub pi ()` makes the bareword `pi` a TERM: perl
    # reads `2 * pi` as 2 * pi() and `pi + 1` as pi() + 1.  Without the
    # prototype PCL has no name knowledge at that site, so `pi` is the STRING
    # "pi" after an operator or a comma (`print pi, "\n"` printed `pi`;
    # `2 * pi` was 0) and a LIST OPERATOR at the head of one (`pi + 1` parsed
    # as pi(+1)) — the #266 classifier answering from an absence.
    #
    # WHY THE EXPORT SCAN CANNOT DO IT: `export_names` reads literal `qw()`
    # lists out of the module's `@EXPORT`/`@EXPORT_OK` statements, and real
    # modules build those from variables.  Math::Complex is the measured case:
    #   my @trig = qw( pi tan … );
    #   our @EXPORT = (qw( i Re Im … atan2 ), @trig);
    # so `pi` reaches @EXPORT through @trig and the scan never sees it (and
    # Math::Trig re-exports it from there, which is how `use Math::Trig;
    # print pi` printed the string).  Following that would mean interpreting
    # the module's own code; keying on the PROTOTYPE instead is the same
    # layering rule the `$`/`\X` slots above already follow.
    #
    # THE TRADE, stated: this imports a `()` sub the using file did not ask
    # for, so a bareword that happens to share the name of a module's
    # non-exported `()` sub becomes a call where perl keeps the string.  That
    # is the same over-import the parameter-slot rule above has always done,
    # and measured over the four populations it moves nothing (s438c).
    $needs_import = 1 if $module_env->proto_is_zero_arg($proto);

    # A name the export scan does not know is OVER-IMPORTED: a parse fact for
    # this unit's barewords, never a sub of the importing package.  The mark
    # goes with it when THIS unit is merged into another, where the record is a
    # hint how a qualified CALL parses and not a sub that exists (`use X;
    # X::Y->m` with a `use constant Y` in X::Y called the sub &X::Y, #6850).
    # So is an @EXPORT_OK name when the module's @EXPORT is known: a `use' with
    # no list does not import it (#8666: `-LIM' is its text there).
    if ($needs_import) {
      $add->($name, $proto, !$module_env->export_names->{$name}
                            || (%default && !$default{$name}));
    }
  }
  # ... and with no list, an @EXPORT name the facts hold no record of.
  return grep { !$own->($_) } @{ ($module_env->import_sets || {})->{''} || [] };
}


# The import-argument tokens of a `use`/`no` statement: everything after
# `use Module [VERSION]`, minus the trailing ';'.  These ARE a Perl list (the
# LIST in `use Module LIST`), so the caller runs them through the normal list
# parser.  The optional module VERSION (use Foo 1.2 …) is NOT an import arg
# (Perl calls Foo->VERSION(1.2)), so it's skipped.
sub _include_statement_modifier {
  # An include statement carrying a trailing `if`/`unless` modifier:
  # returns (MODIFIER-WORD, CONDITION-AS-CL) or () when there is none.
  # Only if/unless are recognised — a loop modifier on an include is not
  # something real Perl writes, and guessing at one would be worse than
  # leaving it on the existing (unconditional) path.
  my ($self, $stmt) = @_;
  my @kids = $stmt->schildren;
  my ($mod_i, $mod_word);
  for my $i (0 .. $#kids) {
    next unless $kids[$i]->isa('PPI::Token::Word');
    my $c = $kids[$i]->content;
    next unless $c eq 'if' || $c eq 'unless';
    # The modifier is the LAST such word (a module named `if` is a real
    # pragma, so only a word that has an expression after it counts).
    ($mod_i, $mod_word) = ($i, $c);
  }
  return () unless defined $mod_i;
  my @cond = grep { !($_->isa('PPI::Token::Structure') && $_->content eq ';') }
             @kids[$mod_i + 1 .. $#kids];
  return () unless @cond;
  my $cl = $self->_parse_expression(\@cond, $stmt);
  return () unless defined $cl && $cl ne '';
  return ($mod_word, $cl);
}

sub _use_has_empty_import_list {
  # True for `use Foo ()` / `use Foo ( )` — an explicitly EMPTY import list,
  # which Perl reads as "load the module, do not call its import".  A bare
  # `use Foo;` (no list at all) is a different thing: import with no arguments.
  my ($self, $stmt) = @_;
  my @args = $self->_use_import_arg_tokens($stmt);
  return 0 unless @args == 1;
  my $list = $args[0];
  # qw() with no words is the same statement to perl: import is not called.
  return (($list->literal)[0] ? 0 : 1)
    if $list->isa('PPI::Token::QuoteLike::Words');
  return 0 unless $list->isa('PPI::Structure::List');
  # Empty either way PPI spells it: no children at all, or one expression with
  # no significant children.
  my @kids = $list->schildren;
  return 1 if !@kids;
  return 1 if @kids == 1
           && $kids[0]->isa('PPI::Statement::Expression')
           && !$kids[0]->schildren;
  return 0;
}

sub _use_import_arg_tokens {
  my ($self, $stmt) = @_;
  my $mver = use_module_version_token($stmt);
  my @args;
  my $past_module = 0;
  for my $c ($stmt->schildren) {
    if (!$past_module) {
      next if $c->isa('PPI::Token::Word')
           && ($c->content eq 'use' || $c->content eq 'no' || $c->content eq 'require');
      $past_module = 1, next if $c->isa('PPI::Token::Word');   # module name
      next;                                                    # anything else before it
    }
    next if $c->isa('PPI::Token::Structure') && $c->content eq ';';
    # The module VERSION is not an import argument (use_module_version_token).
    next if $mver && $c == $mver;
    push @args, $c;
  }
  return @args;
}

# The module VERSION of `use Module VERSION LIST` / `no Module VERSION LIST`,
# as its PPI token, or undef (#1689: perl calls Module->VERSION(VERSION) after
# the require).  PPI's $stmt->version is only filled for PERL-version
# statements (`use 5.030`), never for `use Module 1.0 LIST`, so the version is
# recognized positionally: a Number (a v-string is one too) as the FIRST token
# after the module name, and perl's rule (toke.c S_force_version, #6644) is
# about what is written AGAINST the number's text: it is the VERSION when white
# space, `;`, `{`, `}` or the end of the statement follows it directly, else a
# plain list element -- `use Foo 1.0, 'x'` and `use Foo 1.0=>'x'` pass 1.0 to
# import, while `use Foo 1.0 -setup => 1` (the Sub::Exporter family) and even
# `use Foo 1.0 , 'x'` take 1.0 as the version.  ONE reader: the import list
# skips exactly this token (_use_import_arg_tokens; s327: a `use Foo 1.0 LIST`
# once sent "1.0 LIST" through the expression parser), and the `use` emission
# checks it.  (PPI's own Include::module_version guesses by the next
# SIGNIFICANT token being an operator, the heuristic this replaced.)
sub use_module_version_token {
  my ($stmt) = @_;
  my $past_module = 0;
  for my $c ($stmt->schildren) {
    if (!$past_module) {
      next if $c->isa('PPI::Token::Word')
           && ($c->content eq 'use' || $c->content eq 'no' || $c->content eq 'require');
      $past_module = 1 if $c->isa('PPI::Token::Word');   # the module name
      next;
    }
    return undef if !$c->isa('PPI::Token::Number');
    my $against = $c->next_sibling;
    return $c if !$against
              || $against->isa('PPI::Token::Whitespace')
              || ($against->isa('PPI::Token::Structure') && $against->content =~ /^[;{}]\z/)
              || $against->isa('PPI::Structure::Block');
    return undef;
  }
  return undef;
}

# Parse import list from use statement (e.g., qw(foo bar) or ('foo', 'bar')).
#
# `bare_quote => 1` also reads the UNPARENTHESISED single-name spelling
# (`use subs "readpipe";`), which PPI hands over as a direct child of the
# Include statement.  It is OFF by default and that is a MEASURED decision
# (s451z): syntactically `use Test::More 'no_plan'` and
# `use Perl::OSType 'os_type'` are the same shape, and only the module knows
# which is an import name — reading the first as an import list makes
# _merge_module_prototypes restrict to it, so Test::More's `is($$;$)` never
# arrives and every `is(...)` argument loses scalar context (three
# cpan-tests/Test-Simple files moved).  Only a caller that KNOWS every
# argument is a name may ask for it; `use subs` is such a caller.

# THE ONE READING of an unparenthesised quoted import list (#733, widened by
# #2879): a quoted string is an IMPORT NAME exactly when the MODULE knows it --
# a sub it declares (its own package's record first, task #3143: Encode's
# exported `decode($$;$)` is hidden under the bare key by a prototype-less
# same-named sub of an encoding-object package), a name in its
# @EXPORT/@EXPORT_OK, or a `:tag` its %EXPORT_TAGS holds (#3184's sets).  So
# `use File::Glob ':bsd_glob'` is the same import as its qw() spelling and
# `use Test::More 'no_plan'` stays an argument.  Read by the prototype merge
# above AND by Parser2's builtin-override recorder (_use_imported_names).
sub bare_quote_import_names {
  my ($self, $stmt, $module_env, $module) = @_;
  return () if !$module_env;
  return grep { _module_knows_import_name($module_env, $module, $_) }
              $self->_parse_use_import_list($stmt, bare_quote => 1);
}

sub _module_knows_import_name {
  my ($module_env, $module, $name) = @_;
  return 1 if $name =~ /\A:(\w+)\z/
           && exists $module_env->import_sets->{ $1 eq 'DEFAULT' ? '' : ":$1" };
  return ($module_env->module_prototype($module, $name)
          || ($module_env->export_names || {})->{$name}) ? 1 : 0;
}

# Are the words of a `use MODULE qw(...)` / `use MODULE (...)` list ARGUMENTS
# of the module's own `import`, not names (#6592, #733's rule for the
# parenthesised spellings: the reading comes from the MODULE)?  Yes when the
# module declares its own `import` and knows none of the words: `use Test::More
# qw(no_plan)` imports what `use Test::More` does.  An Exporter module's
# unknown word stays a name (perl dies on it).
sub _import_list_is_arguments {
  my ($module_env, $module, $imports) = @_;
  return 0 if !@$imports || !_module_declares_import($module_env, $module);
  return (grep { _module_knows_import_name($module_env, $module, $_) } @$imports) ? 0 : 1;
}

# An `import` the module only TOOK from one whose import the compiler reads
# (`use Exporter 'import'`) is not its own.
sub _module_declares_import {
  my ($module_env, $module) = @_;
  my $per = $module_env && $module_env->pkg_prototypes->{import} || {};
  my $rec = $per->{$module} or return 0;
  return 1 if ref($rec) ne 'HASH' || !$rec->{from_module};
  my @from = grep { $_ ne $module } keys %$per;
  our %IMPORT_READ_BY_COMPILER;
  return @from && !(grep { !$IMPORT_READ_BY_COMPILER{$_} } @from) ? 0 : 1;
}

# Is the `use` statement STMT's import list the literal empty list -- `use M
# ()` / `use M VERSION ()` -- which perl reads as "do not call import" (task
# #3961)?  `use M qw()` and `use M` are NOT: they call import, with an empty
# list (Exporter then imports @EXPORT).  A plain function: both lowering
# paths ask it.
sub use_imports_nothing {
  my ($stmt) = @_;
  my @kids = $stmt->schildren;
  my @lists = grep { $_->isa('PPI::Structure::List') } @kids;
  return 0 if @lists != 1 || $lists[0]->schildren;
  return 0 if grep { $_->isa('PPI::Token::QuoteLike::Words')
                     || $_->isa('PPI::Token::Quote') } @kids;
  return 1;
}

# THE ONE MERGE OF A `use` LINE'S FACTS (s552a).  Both readers of a `use`
# line -- v1's in-stream use branch and Parser2's pre-merge
# (_premerge_one_include, which also takes a BEGIN-body import-directive call
# as a `use`) -- ran the same four lines; they call this.  INC is the Include
# statement, AT the element whose line the import is reported at (the
# directive call's statement, else INC).  Returns the module's facts.
#
# Under PCL_ASK_PERL_ABOUT_IMPORTS (`pcl --ask-perl-about-imports`, task
# #2610) a line the static reading leaves unresolved is then ASKED of the
# host perl (_ask_perl_about_use).  Never from a facts walk
# (collect_prototypes_only): a module's facts for its importers stay the
# static reading's, and the prototype memo never holds an asked answer.
sub merge_use_facts {
  my ($self, $inc, $at) = @_;
  my $module = $inc->module or return undef;
  my @imports = $self->_parse_use_import_list($inc);
  my $menv = $self->_extract_module_prototypes($module);
  my @gaps;
  if ($menv) {
    # (`use M ()` loads the file too)
    $self->environment->note_loaded_packages($menv->defined_packages,
                                             $self->environment->reg_site);
    # #733: `use M 'name';` without parens is the list `use M ('name');` is --
    # and it RESTRICTS as that one does (#8666: `use List::Util 'sum'` gave the
    # unit every other sub of the module) -- when the module knows a word of it.
    # Of a module that knows none, the words are arguments (`'no_plan'`).
    my $bare = !@imports;
    @imports = $self->_parse_use_import_list($inc, bare_quote => 1) if $bare;
    my @args;
    @args = splice(@imports)
      if $bare ? !(grep { _module_knows_import_name($menv, $module, $_) } @imports)
               : _import_list_is_arguments($menv, $module, \@imports);
    @gaps = (@args, $self->_merge_module_prototypes($menv, \@imports, $module,
                                                    none => use_imports_nothing($inc)));
  }
  $self->_ask_perl_about_use($inc, $at // $inc, $module, $menv, \@gaps)
    if !$self->collect_prototypes_only && Pl::AskPerl::asks_about($module);
  return $menv;
}

# THE PREDICATE (s552a, #2610): why the static reading leaves the `use` line
# INC unresolved, or undef when it resolves it -- a line it resolves is never
# asked.  It reads what the reading itself DID: how the ONE resolver answered
# the module (%_module_how) and the import names the ONE merge gave up on
# (GAPS, _merge_module_prototypes' result).
#   * `use M ()` calls no import: nothing to resolve;
#   * PCL's own shim (walked or skipped for cost), a module with a facts
#     overlay: resolved by construction (the run loads THAT, not perl's copy);
#   * no file found: unresolved -- unless the unit defines that package
#     itself (AT, the line's element in its unit: read from the unit, and a
#     child, which has only the file system, could not load it either);
#   * the module's own package defines `import`: unresolved -- the merge
#     reads the list the way Exporter does, and that import may do anything
#     (List::Gen's `use List::Gen::Haskell '*'`);
#   * a core pragma whose import the COMPILER reads itself
#     (%IMPORT_READ_BY_COMPILER): resolved, the whole line;
#   * a word the line imports that the merge holds nothing for -- a sub name,
#     a `:tag`, a `!name`, a `/pattern/`, an argument only the module's import
#     reads (`'*'`: List::Gen::Lazy, whose import is a glob-assigned closure
#     the static reading does not see): unresolved.  A variable (`$x` `@x`
#     `%x` `*x`) is no sub: never a reason.
#
# The core pragmas whose import the compiler READS itself, so a line of theirs
# is resolved although their package defines `import`: `use vars`
# (_process_use_vars declares the variables) and `use subs` (Parser2's
# builtin-override pre-merge predeclares the names).  Core pragmas are
# language (rule 9a's exception); any other pragma with its own import is
# asked like a module (`use if COND, M => LIST` imports M's names).
# Exporter's import is the reading of @EXPORT / @EXPORT_OK / %EXPORT_TAGS that
# module_import_sets does; a module that takes that sub (`use Exporter
# 'import'`) declares no import of its own (_module_declares_import).
our %IMPORT_READ_BY_COMPILER = map { $_ => 1 } qw(vars subs Exporter);

sub use_unresolved_reason {
  my ($self, $inc, $module, $menv, $gaps, $at) = @_;
  return undef if use_imports_nothing($inc) || $IMPORT_READ_BY_COMPILER{$module};
  my $how = $_module_how{$module} or return undef;
  return undef if $how->{skip};
  if (!$how->{path}) {
    # A package the unit defines ITSELF (`package Foo; ... BEGIN { $INC{'Foo.pm'}
    # = 1 } use Foo;`) is read from the unit; a child, which has only the
    # file system, could not load it either.
    return _unit_defines_package($at // $inc, $module) ? undef : 'its file was not found';
  }
  return undef if $how->{shim} || $how->{overlay};
  return 'it defines its own import'
    if _module_declares_import($menv, $module);
  # Every word the module holds nothing for counts -- a name, a `:tag`, and
  # an argument only the module's import reads (`'*'`: List::Gen's "all") --
  # except a VARIABLE (`$x`, `@x`, `%x`, `*x`): no sub, so nothing the parse
  # needs, and an ordinary Exporter module's variable export has no record.
  my @names = grep { !/\A[\$\@%*][\w:^{]/ } @{ $gaps || [] };
  return 'no definition of ' . join(', ', map { "'$_'" } @names) if @names;
  return undef;
}

# Does the document holding EL (the line, or a BEGIN-body directive call's
# statement) have a `package MODULE` statement?
sub _unit_defines_package {
  my ($el, $module) = @_;
  my $doc = $el->top;
  return 0 if !$doc->isa('PPI::Document');
  return scalar grep { ($_->namespace // '') eq $module }
                     @{ $doc->find('PPI::Statement::Package') || [] };
}

# The directories a `use` line at AT sees put in front of @INC above it in its
# document, one list per statement in source order (Pl::IncDirs).
sub _use_lib_lists_above {
  my ($self, $at) = @_;
  my $doc = $at->top;
  return () if !$doc->isa('PPI::Document');
  return map { [ @$_[1 .. $#$_] ] } grep { $_->[0] eq 'unshift' }
         Pl::IncDirs::changes($self, $doc, $at);
}

# DOES A REQUIRED FILE COMPILE CODE IN ITS CALLER'S PACKAGE (#8654, ir-spec
# 9.0e)?  perl compiles a file in the package of the `require' / `use' that
# loads it until the file's first `package NAME;'.  True when TEXT holds code
# before that statement which can tell -- anything but the compiler's own
# pragmas and version lines (no import lands anywhere), a `package NAME {...}'
# or `{ package NAME; ... }' block, and a lone literal (the closing `1;').
# Read from the TOKENS, lazily: the ordinary module stops at its first line.
my $NO_PACKAGE_PRAGMA = qr/\A(?:strict|warnings|feature|utf8|integer|bytes|v?[\d._]+)\z/;

sub unit_in_callers_package {
  my ($text) = @_;
  my $tk = PPI::Tokenizer->new(\$text) or return 1;
  my $next = sub {
    while (my $t = $tk->get_token) { return $t if $t->significant }
    return undef;
  };
  my $is = sub { my $t = shift; $t && $t->content eq $_[0] };
  my $skip_block = sub {              # the opening brace is read
    for (my $depth = 1; $depth; ) {
      my $t = $next->() or return;
      next if !$t->isa('PPI::Token::Structure');
      $depth++ if $t->content eq '{';
      $depth-- if $t->content eq '}';
    }
  };
  while (my $t = $next->()) {
    next if $is->($t, ';');
    return 0 if $t->isa('PPI::Token::Separator') || $t->isa('PPI::Token::End')
             || $t->isa('PPI::Token::Data');
    if ($is->($t, 'package')) {
      $next->();                      # its name
      my $n = $next->();
      $n = $next->() if $n && $n->isa('PPI::Token::Number');
      return 0 if !$is->($n, '{');
      $skip_block->();
    }
    elsif ($is->($t, '{')) {
      return 1 if !$is->($next->(), 'package');
      $next->();
      return 1 if !$is->($next->(), ';');
      $skip_block->();
    }
    elsif ($t->content =~ /\A(?:use|no|require)\z/) {
      my $m = $next->();
      return 1 if !$m || $m->content !~ $NO_PACKAGE_PRAGMA;
      while (my $x = $next->()) { last if $is->($x, ';') }
    }
    elsif ($t->isa('PPI::Token::Number') || $t->isa('PPI::Token::Quote::Single')) {
      my $e = $next->();
      return 1 if $e && !$is->($e, ';');
    }
    else { return 1 }
  }
  return 0;
}

# TEXT as perl compiles it when code in PKG loads it: `package PKG;' in front,
# on the first line, so every line keeps its number.  A first line that must
# start at column 1 (POD, a `# line' directive) stays on a line of its own.
sub text_in_package {
  my ($text, $pkg) = @_;
  my $bom = $text =~ s/\A(\xEF\xBB\xBF)// ? $1 : '';
  my $sep = $text =~ /\A(?:=[a-zA-Z]|#[ \t]*line\b)/ ? "\n# line 1\n" : ' ';
  return "${bom}package $pkg;$sep$text";
}

# Ask the host perl what the `use` line INC imports (task #2610, s552a; the
# child and its answer cache are Pl::AskPerl) when use_unresolved_reason says
# the static reading leaves it unresolved, and merge the answer AFTER the
# static facts at the same site, so perl's answer is the newest fact there:
# each name with its prototype, as if `sub NAME (PROTO)` were seen in the
# module (a name perl reports without one is a plain known sub).  Asked once
# per line per transpile (the pre-merge runs twice and v1's in-stream merge
# once more); the answer is merged again after every static re-merge.  When
# perl cannot answer, the static reading stands and ONE stderr line says so.
sub _ask_perl_about_use {
  my ($self, $inc, $at, $module, $menv, $gaps) = @_;
  my $why = $self->use_unresolved_reason($inc, $module, $menv, $gaps, $at) // return;
  my $file = $self->filename // '-';
  my $line = $at->line_number // 0;
  my $text = $inc->content;
  my $memo = ($self->{_ask_perl_memo} //= {})->{"$file\0$line\0$text"} //= do {
    my ($ans, $fail) = Pl::AskPerl::ask(
      line    => $text,
      module  => $module,
      inc     => [ grep { !ref $_ && $_base_dirs{$_} } @{ $self->inc_paths } ],
      use_lib => [ $self->_use_lib_lists_above($at) ]);
    if (!$ans) {
      print STDERR "PCL: --ask-perl-about-imports: perl could not answer for "
                 . "`use $module` at $file line $line: $fail; the static reading stands\n";
      Pl::AskPerl::log_line('failed', $file, $line, $module, '', '', '', "$why; $fail");
      { failed => 1 };
    } else {
      $self->_ask_perl_answer_env($ans, $menv, $module, $file, $line, $why);
    }
  };
  return if $memo->{failed};
  # The files the line loaded are inputs of this transpile (the module
  # cache's manifest re-checks them, as it does a path-required file).
  Pl::ProtoCache::note_dep('file', $_, $_) for @{ $memo->{files} };
  # perl compiles the WHOLE statement before the import runs: what perl
  # answered is in force BELOW the line, never in its own list (`use
  # Class::Constant ZERO, ONE;` passes the strings "ZERO" and "ONE").
  local $self->environment->{reg_site} = use_reg_site_below($at)
                                         // $self->environment->{reg_site};
  $self->_merge_module_prototypes($memo->{env}, $memo->{names}, undef);
  return;
}

# perl's answer ANS as an Environment of records, counting the names perl
# and the static reading disagree on (perl wins) for PCL_ASK_PERL_LOG.
sub _ask_perl_answer_env {
  my ($self, $ans, $menv, $module, $file, $line, $why) = @_;
  my $aenv = Pl::Environment->new();
  my (@dis, @names);
  for my $n (sort keys %{ $ans->{names} }) {
    my $p = $ans->{names}{$n};
    my $rec = $self->_sub_sig_info(undef, defined $p ? "($p)" : undef, 0);
    $aenv->add_prototype($n, $rec);
    push @names, $n;
    my $static = $menv && $menv->module_prototype($module, $n);
    push @dis, "$n:(" . ($static->{proto_string} // (($static->{min_params} // -1) == 0 ? '' : '-'))
                . ')>(' . (defined $p ? $p : '-') . ')'
      if $static && Pl::Environment::_proto_shape_key($static)
                     ne Pl::Environment::_proto_shape_key($rec);
  }
  Pl::AskPerl::log_line($ans->{cached} ? 'cached' : 'asked', $file, $line, $module,
                        sprintf('%.3f', $ans->{seconds}), scalar(@names), scalar(@dis), $why, join(' ', @dis));
  return { env => $aenv, names => \@names, files => [ sort keys %{ $ans->{files} } ] };
}

sub _parse_use_import_list {
  my ($self, $stmt, %opt) = @_;
  my @imports;

  for my $child ($stmt->schildren) {
    if ($child->isa('PPI::Token::QuoteLike')) {        # qw(foo bar), <max sum>
      push @imports, Pl::PExpr::TokenUtils::literal_value($child);
    }
    elsif ($opt{bare_quote} && $child->isa('PPI::Token::Quote')) {
      # `use subs "readpipe";` — the UNPARENTHESISED single-name form; PPI
      # hands the quote over as a direct child of the Include statement, so
      # the arm above never sees it.  Opt-in only: see the note above.
      push @imports, Pl::PExpr::TokenUtils::literal_value($child);
    }
    elsif ($child->isa('PPI::Structure::List')) {
      # ('foo', 'bar') import list
      for my $item ($child->schildren) {
        if ($item->isa('PPI::Statement::Expression')) {
          for my $expr_child ($item->schildren) {
            if ($expr_child->isa('PPI::Token::Quote')) {
              push @imports, Pl::PExpr::TokenUtils::literal_value($expr_child);
            }
          }
        }
        elsif ($item->isa('PPI::Token::Quote')) {
          push @imports, Pl::PExpr::TokenUtils::literal_value($item);
        }
      }
    }
  }

  return grep { defined $_ && $_ ne '' } @imports;
}


# Process 'use vars' - declare package globals with defvar
# use vars '@foo', use vars qw($a @b %c)
sub _process_use_vars {
  my ($self, $stmt, $perl_code) = @_;

  # Collect variable names from the argument list
  # Handles: use vars '@foo'       (single string)
  #          use vars qw(@a $b %c) (qw() list)
  #          use vars ('@a', '$b') (list)
  my @vars = _include_string_args($stmt);

  # Filter to actual sigiled variables
  @vars = grep { /^[\$\@\%]/ } @vars;
  return unless @vars;

  my $pkg = $self->environment->current_package;
  for my $var (@vars) {
    $self->environment->add_our_variable($pkg, $var);
  }

  # Route defvars to declarations bucket
  $self->_with_bucket('declarations', sub {
    $self->_emit(";; $perl_code");
    for my $var (@vars) {
      my $sigil = substr($var, 0, 1);
      my $name = substr($var, 1);
      my $cl_var;
      if ($sigil eq '$') {
        $cl_var = "\$$name";
      } elsif ($sigil eq '@') {
        $cl_var = "\@$name";
      } else {
        $cl_var = "\%$name";
      }
      my $init = $sigil eq '$' ? '(make-p-box nil)'
               : $sigil eq '@' ? '(make-array 0 :adjustable t :fill-pointer 0)'
               :                 '(make-hash-table :test #\'equal)';
      $self->_emit("(p-eval-always");
      $self->_emit("  " . global_decl_form(cl_sym($cl_var), "$init") . ")");
    }
    $self->_emit("");
  });
}


# Process 'use constant' declarations
# The NAMES a `use constant` statement declares, in both spellings:
#   use constant PI => 3.14;                 -> ("PI")
#   use constant { PI => 3.14, E => 2.71 };  -> ("PI", "E")
# ONE reading of that question (rule 11): use_constant_read below is the walk,
# and it is the one _process_use_constant and the pre-pass
# (Parser2::_premerge_use_constant_prototypes) make -- a name and its VALUE
# tokens, the value never compiled here (the pre-pass must not compile a
# value: only a literal scalar's fold is, constant_fold_cl).
sub use_constant_names {
  my ($stmt) = @_;
  return @{ use_constant_read($stmt)->{names} };
}

# ([NAME, \@VALUE_TOKENS], ...) for a `use constant` statement, in source order:
# the value tokens exactly as the emitting walk collects them (the single form:
# every child after the name but `=>` operators and structure tokens; the hash
# form: the tokens after `=>` up to the next top-level comma).
# A constant's NAME token: a bare Word, or a QUOTED identifier -- constant.pm
# takes the name as a string, and a fat comma quotes a word anyway, so
# `use constant { 'c_sec' => 0 }` (core Time::Piece) and `use constant 'QA' =>
# 4` declare c_sec and QA exactly as the bare spellings do (#5703).  A name may
# carry a PACKAGE part, `::` or the old `'` (constant.pm splits it off:
# `use constant { "rua::rua" => 2, "toru'toru" => 3 }` defines rua::rua and
# toru::toru; s548d, #6147's follow-up), returned with `::`.  An
# interpolating or non-identifier string is no name this walk can read.
sub _use_constant_name {
  my ($tok) = @_;
  return undef unless $tok;
  my $s;
  if ($tok->isa('PPI::Token::Word')) { $s = $tok->content }
  else {
    return undef if !$tok->isa('PPI::Token::Quote');
    ($s) = Pl::PExpr::TokenUtils::literal_value($tok);
    return undef unless defined $s && $s =~ /\A(?:[^\W\d]\w*(?:::|'))*[^\W\d]\w*\z/;
  }
  $s =~ s/'/::/g;
  return $s;
}

# Is $tok the separator after a constant's NAME (`=>` or `,`)?
sub _use_constant_sep {
  my ($tok) = @_;
  return $tok && $tok->isa('PPI::Token::Operator')
      && ($tok->content eq '=>' || $tok->content eq ',') ? 1 : 0;
}

# THE ONE READING of a `use constant` statement (rule 11; #6147, s548d;
# ir-spec §5.1).  Returns a record:
#   static     1 when every argument was read as NAME => VALUE with a literal
#              NAME: the compiler defines each constant itself (the fold, the
#              zero-arg record).  0 when the list is COMPUTED -- `use constant
#              \%c`, `{ map … }`, `{ reverse %h }`, `get_list()`: perl runs
#              constant->import on the EVALUATED list, at the use, in BEGIN,
#              and so does PCL (the general `use MODULE LIST` path, the
#              shipped lib/constant.pm).  A walk that read `map` and `reverse`
#              as constant NAMES (it defined `main::map`) and a hash form it
#              could not read to the end (it stopped without a word) are what
#              this replaced.
#   hash_form  1 for `use constant { … }` and `use constant +{ … }`.
#   pairs      [[NAME, \@VALUE_TOKENS], …] in source order: the single form's
#              value is every token after the name but `=>` operators and
#              structure tokens; the hash form's, the tokens after `=>` up to
#              the next top-level comma.  Meaningful when `static`.
#   names      the names the statement is KNOWN to declare: every pair's, and
#              for a computed hash form also the keys of an element `map {
#              ($_ => …) } qw(A B)` (the keys are the words).  The pre-pass
#              and the emitter give each the zero-arg record, so a bareword
#              use parses as a call.  A name built from data (`use constant
#              \%c`) is unknown to the parse: docs/not-supported.md
#              ns-computed-constant-names.
# `use constant (NAME => VALUE)` is the unparenthesised list; a VERSION after
# the module is skipped as the general path skips it (_use_import_arg_tokens).
sub use_constant_read {
  my ($stmt) = @_;
  my $r = { static => 1, hash_form => 0, pairs => [], names => [] };
  my @args = _use_import_arg_tokens(undef, $stmt);
  if (@args == 1 && $args[0]->isa('PPI::Structure::List')) {
    my @in = $args[0]->schildren;
    return $r if !@in;                       # `use constant ()`: no import
    @args = @in == 1 && $in[0]->isa('PPI::Statement') ? $in[0]->schildren : ();
    @args or return { %$r, static => 0 };
  }
  shift @args if @args == 2 && $args[0]->isa('PPI::Token::Operator')
              && $args[0]->content eq '+'
              && $args[1]->isa('PPI::Structure::Constructor');
  return $r if !@args;                       # `use constant;`
  if ($args[0]->isa('PPI::Structure::Constructor')) {
    $r->{hash_form} = 1;
    $r->{static} = 0 if @args > 1;
    _use_constant_read_hash($r, $args[0]);
  }
  else {
    my $name = _use_constant_name($args[0]);
    if (!defined $name || (@args > 1 && !_use_constant_sep($args[1]))) {
      $r->{static} = 0;
    }
    else {
      my $from = @args > 1 && $args[1]->content eq ',' ? 2 : 1;
      my @value = grep { !($_->isa('PPI::Token::Operator') && $_->content eq '=>')
                         && !$_->isa('PPI::Token::Structure') }
                  @args[$from .. $#args];
      push @{ $r->{pairs} }, [$name, \@value];
    }
  }
  $r->{names} = [ (map { $_->[0] } @{ $r->{pairs} }), @{ $r->{names} } ];
  return $r;
}

# The hash form's content: NAME => VALUE elements; an element that is not one
# makes the list computed, and only `map BLOCK qw(…)` with `$_` as the block's
# KEY still names its constants (into names).
sub _use_constant_read_hash {
  my ($r, $cons) = @_;
  for my $content ($cons->schildren) {
    # PPI wraps the pairs in a Statement::Expression -- or, when the first
    # key is a quoted string, in a plain Statement (#5703).
    if (!($content->isa('PPI::Statement::Expression')
          || ref($content) eq 'PPI::Statement')) {
      $r->{static} = 0;
      next;
    }
    my @parts = $content->schildren;
    my $i = 0;
    while ($i < @parts) {
      my $name = _use_constant_name($parts[$i]);
      if (!defined $name || ($i + 1 < @parts && !_use_constant_sep($parts[$i + 1]))) {
        $r->{static} = 0;
        push @{ $r->{names} }, _use_constant_map_qw_keys(@parts[$i .. $#parts]);
        last;
      }
      $i++;
      if ($i < @parts && $parts[$i]->content eq ',') { $i++ }   # `'A', 1`
      else {
        $i++ while $i < @parts && $parts[$i]->isa('PPI::Token::Operator')
                                && $parts[$i]->content eq '=>';
      }
      my @value;
      while ($i < @parts && !($parts[$i]->isa('PPI::Token::Operator')
                              && $parts[$i]->content eq ',')) {
        push @value, $parts[$i++];
      }
      $i++ if $i < @parts;                # the comma
      push @{ $r->{pairs} }, [$name, \@value];
    }
  }
}

# The KEYS of `map { ($_ => …) } qw(A B)` / `map { $_ => … } qw(A B)` -- the
# words, when the block's first element is `$_` followed by `=>` or `,`; else
# none (the keys are computed).
sub _use_constant_map_qw_keys {
  my (@p) = @_;
  return () if @p != 3 || !$p[0]->isa('PPI::Token::Word') || $p[0]->content ne 'map'
            || !$p[1]->isa('PPI::Structure::Block')
            || !$p[2]->isa('PPI::Token::QuoteLike::Words');
  my @st = $p[1]->schildren;
  return () if @st != 1 || !$st[0]->isa('PPI::Statement');
  my @e = $st[0]->schildren;
  if (@e && $e[0]->isa('PPI::Structure::List')) {
    my @in = $e[0]->schildren;
    return () if @in != 1 || !$in[0]->isa('PPI::Statement');
    @e = $in[0]->schildren;
  }
  return () if !(@e >= 2 && $e[0]->isa('PPI::Token::Symbol') && $e[0]->content eq '$_'
                 && _use_constant_sep($e[1]));
  my @w = $p[2]->literal;
  return () if grep { !/\A[^\W\d]\w*\z/ } @w;
  return @w;
}

# ([NAME, \@VALUE_TOKENS], ...) for a STATIC `use constant` statement, in
# source order (use_constant_read); none for a computed one.
sub use_constant_pairs {
  my ($stmt) = @_;
  my $r = use_constant_read($stmt);
  return $r->{static} ? @{ $r->{pairs} } : ();
}

# THE FOLD of a `use constant` value (task #4982, Kind-A `const-fold`): the CL
# text of a LITERAL SCALAR value -- one number, `-` and a number, or one
# string that does not interpolate -- or undef for anything else (a list, a
# `qw()`, `undef`, an expression: those stay calls).  The text is what the
# expression compiler emits for that literal anywhere, so a folded use reads
# exactly as the literal written there would.  Only such a value is compiled
# here; nothing else is touched (use_constant_names says why).
sub constant_fold_cl {
  my ($self, $parts) = @_;
  my @p = grep { ref $_ && $_->significant
                 && !($_->isa('PPI::Token::Structure') && $_->content eq ';') }
          @$parts;
  my $literal =
       (@p == 1 && ($p[0]->isa('PPI::Token::Number')
                    || $p[0]->isa('PPI::Token::Quote')
                       && Pl::PExpr::TokenUtils::is_literal_text($p[0])))
    || (@p == 2 && $p[0]->isa('PPI::Token::Operator') && $p[0]->content eq '-'
        && $p[1]->isa('PPI::Token::Number'));
  return undef if !$literal;
  my $cl = eval { $self->_compile_constant_value(\@p) };
  # A number, a string datum, or the IR's escaped-string wrapper -- nothing
  # that evaluates anything.
  return undef if !defined $cl;
  return $cl if $cl =~ /\A-?[0-9][^\s()"]*\z/;
  return $cl if $cl =~ /\A"(?:[^"\\]|\\.)*"\z/s;
  return $cl if $cl =~ /\A\(p-esc "(?:[^"\\]|\\.)*"\)\z/s;
  return undef;
}

# The registration SITE of a `use`/`require` statement (task #2871): what it
# imports or declares is in force from the statement on, and a call parsed
# ABOVE it does not know the name at all (`unknown_before`) -- `print PI * 2;
# use constant PI => 3;` prints to the filehandle PI in perl.
sub use_reg_site {
  my ($stmt) = @_;
  my $site = Pl::PExpr::TokenUtils::decl_site($stmt) or return undef;
  return { %$site, unknown_before => 1 };
}

# The site just BELOW the statement STMT (its last token's end): where an
# import perl runs after compiling the whole statement is in force from.  Only
# --ask-perl-about-imports' answers take it (s552a); the static imports are
# still sited AT the statement (use_reg_site), so a bareword in a `use` line's
# own list that the line imports is called there (not-supported.md
# ns-use-list-barewords).
sub use_reg_site_below {
  my ($stmt) = @_;
  my $site = use_reg_site($stmt) or return undef;
  my $last = $stmt->can('last_token') && $stmt->last_token or return $site;
  my $loc  = $last->location or return $site;
  return { %$site, pos => [ $loc->[0], $loc->[1] + length $last->content ] };
}

# The `use` statements of a document as perl IMPORTS them at compile time
# (task #3184; widened s551a, #2610's shape S1): every Include, plus each one
# a LITERAL eval text compiles in a BEGIN body -- perl runs that `use` while
# it parses (the eval only guards a missing module), so its imports are in
# force from the BEGIN statement on (File::Copy: `BEGIN { eval q{ use
# Time::HiRes qw(stat utime) } }`; a test's `BEGIN { $ok = 1; eval "use
# Test::Warn"; $ok = 0 if $@ }`).  THE SHAPE (rule 9a: no module is named
# here): a statement directly in a BEGIN body whose eval RUNS whenever the
# statement does -- see begin_eval_literal -- of ONE string literal that does
# not interpolate (q{} / '' / a "" without `$` `@` `\`; a `<<'T'` here-document
# since s551e: eval_literal_text), and is not guarded, whose text is one or
# more `use MODULE ...;` statements, optionally followed by a bare true value
# (`1`).  Anything else -- a computed text, a text holding other code, an
# eval outside BEGIN (it runs after the file is parsed), `require` + a
# method-call `import` -- stays unread.  Returns [INCLUDE, ANCHOR, KEEP]
# triples: ANCHOR is the statement that gives the import its package and
# site (the Include itself, or the BEGIN), KEEP holds the fragment document
# alive (PPI empties a destroyed document's tokens, #414).
sub use_statements_of {
  my ($doc) = @_;
  my @out = map { [$_, $_, undef] }
            @{ $doc->find('PPI::Statement::Include') || [] };
  for my $pair (begin_body_statements($doc)) {
    my ($sch, $st) = @$pair;
    my ($q, $reads, $guard) = begin_eval_literal($st) or next;
    # A text that runs only where a sub is not yet defined (the guard) may
    # not run at all, and a text that interpolates is computed.
    next if defined $guard;
    my ($text, $interp) = eval_literal_text($q);
    next if $interp;
    my $frag = fragment_doc($text) or next;
    my @fs = $frag->schildren;
    my $tail = @fs > 1 ? _bare_number_statement($fs[-1]) : undef;
    pop @fs if defined $tail;
    # A position that READS the eval's value takes the `use` only when that
    # value is TRUE after it (`eval "use M; 1" or ...`): `eval "use M" or
    # eval 'sub f {...}'` answers false on success, so perl ran the other
    # branch too -- a definition the import must not hide (unread).
    next if $reads && !($tail && $tail != 0);
    next if !@fs || grep { !$_->isa('PPI::Statement::Include')
                           || ($_->type // '') ne 'use' } @fs;
    push @out, map { [$_, $sch, $frag] } @fs;
  }
  return @out;
}

# Every statement DIRECTLY in a BEGIN block's body, as [BEGIN, STATEMENT]
# pairs in source order (a nested BEGIN is reached by its own pair: `find`
# sees every Scheduled statement).  The one walk the BEGIN-time readings of a
# file share (use_statements_of, Parser2::_import_directive_uses).
sub begin_body_statements {
  my ($doc) = @_;
  my @out;
  for my $sch (@{ $doc->find('PPI::Statement::Scheduled') || [] }) {
    next if ($sch->type // '') ne 'BEGIN';
    my ($blk) = grep { $_->isa('PPI::Structure::Block') } $sch->schildren;
    next if !$blk;
    push @out, map { [$sch, $_] } grep { $_->isa('PPI::Statement') } $blk->schildren;
  }
  return @out;
}

# The string-literal token of `eval LITERAL` when STATEMENT (one statement of
# a BEGIN body) runs that eval whenever the statement runs, and whether the
# statement READS the eval's value; the empty list otherwise.  The
# positions, each one where perl evaluates the eval first and always:
#   eval LIT;                    alone (File::Copy's line) -- not read
#   eval LIT OP ...;             the first operand of `or` `||` `and` `&&`
#   my $ok = eval LIT ...;       an assignment's value (`my` / `our` / plain)
#   EXPR if eval LIT;            the condition of a statement modifier
#   if (eval LIT) {...}          the condition of an if / unless compound
#                                (also negated: `!eval LIT`, `not eval LIT`)
# and one where it runs only while a sub is not yet defined -- the third
# value, GUARD, is that sub's name (#6503, s551e):
#   eval LIT unless defined &NAME;     (also `if !defined &NAME`, `if not
#                                      defined &NAME`, `defined(&NAME)`)
# The literal is a quote or a here-document; whether its text interpolates
# is eval_literal_text's answer, for the reader to judge (a computed `use`
# is not the file's; a sub head can be literal in an interpolated text).
sub begin_eval_literal {
  my ($st) = @_;
  if ($st->isa('PPI::Statement::Compound')) {
    my ($kw, $cond) = $st->schildren;
    return if !$kw || !$kw->isa('PPI::Token::Word')
           || ($kw->content ne 'if' && $kw->content ne 'unless')
           || !$cond || !$cond->isa('PPI::Structure::Condition');
    my @c = $cond->schildren;
    return if @c != 1 || !$c[0]->isa('PPI::Statement::Expression');
    my @t = $c[0]->schildren;
    shift @t if @t == 3 && $t[0]->isa('PPI::Token::Operator')
             && ($t[0]->content eq '!' || $t[0]->content eq 'not');
    my $q = @t == 2 ? _eval_literal_at(\@t, 0) : undef;
    return $q ? ($q, 1) : ();
  }
  return if ref $st ne 'PPI::Statement' && ref $st ne 'PPI::Statement::Variable';
  my @t = $st->schildren;
  pop @t if @t && $t[-1]->isa('PPI::Token::Structure') && $t[-1]->content eq ';';
  # eval LIT unless defined &NAME -- the eval, guarded by its modifier
  if (@t >= 5 && $t[2]->isa('PPI::Token::Word')
      && ($t[2]->content eq 'if' || $t[2]->content eq 'unless')) {
    my $q = _eval_literal_at(\@t, 0);
    my $g = $q ? _undefined_sub_guard($t[2]->content, @t[3 .. $#t]) : undef;
    return ($q, 0, $g) if defined $g;
  }
  # EXPR if/unless eval LIT -- the modifier's condition ends the statement
  if (@t >= 4 && $t[-3]->isa('PPI::Token::Word')
      && ($t[-3]->content eq 'if' || $t[-3]->content eq 'unless')) {
    my $q = _eval_literal_at(\@t, $#t - 1);
    return $q ? ($q, 1) : ();
  }
  # an assignment's value: [my|our] $NAME = eval LIT ...
  my $assigned = 0;
  if (@t >= 3 && $t[0]->isa('PPI::Token::Word')
      && ($t[0]->content eq 'my' || $t[0]->content eq 'our')) {
    shift @t;
  }
  if (@t >= 4 && $t[0]->isa('PPI::Token::Symbol') && $t[0]->content =~ /\A\$\w+\z/
      && $t[1]->isa('PPI::Token::Operator') && $t[1]->content eq '=') {
    splice @t, 0, 2;
    $assigned = 1;
  }
  my $q = _eval_literal_at(\@t, 0) or return;
  return ($q, $assigned) if @t == 2;
  return ($t[2]->isa('PPI::Token::Operator')
          && $t[2]->content =~ /\A(?:\|\||or|&&|and)\z/) ? ($q, 1) : ();
}

# The literal of `eval LIT` at $t->[$i] (a quote or a here-document), or
# undef.
sub _eval_literal_at {
  my ($t, $i) = @_;
  my ($w, $q) = @$t[$i, $i + 1];
  return undef if !$w || !$w->isa('PPI::Token::Word') || $w->content ne 'eval';
  return undef if !$q || !($q->isa('PPI::Token::Quote') || $q->isa('PPI::Token::HereDoc'));
  return $q;
}

# The TEXT of an eval literal and whether it INTERPOLATES: the constant value,
# or a computed one as written, escapes and all.
sub eval_literal_text {
  my ($q) = @_;
  my ($text) = Pl::PExpr::TokenUtils::literal_value($q);
  return ($text, 0) if defined $text;
  return ($q->isa('PPI::Token::HereDoc') ? join('', $q->heredoc) : $q->string, 1);
}

# NAME when the modifier `unless defined &NAME` / `if !defined &NAME` (or
# `not`, or `defined(&NAME)`) is exactly what follows the eval; else undef.
sub _undefined_sub_guard {
  my ($kw, @c) = @_;
  if ($kw eq 'if') {
    my $neg = shift @c;
    return undef if !$neg || !$neg->isa('PPI::Token::Operator')
                 || ($neg->content ne '!' && $neg->content ne 'not');
  }
  my $d = shift @c;
  return undef if !$d || !$d->isa('PPI::Token::Word') || $d->content ne 'defined';
  if (@c == 1 && $c[0]->isa('PPI::Structure::List')) {
    my @in = $c[0]->schildren;
    return undef if @in != 1 || !$in[0]->isa('PPI::Statement::Expression');
    @c = $in[0]->schildren;
  }
  return undef if @c != 1 || !$c[0]->isa('PPI::Token::Symbol');
  return $c[0]->content =~ /\A&([A-Za-z_]\w*(?:::\w+)*)\z/ ? $1 : undef;
}

# The SUB DEFINITIONS a literal eval text compiles, as glob_sub_alias_fact
# facts at STATEMENT (#6503, s551e): perl defines a text's named subs when it
# COMPILES the text, so `BEGIN { eval "sub HAS () { 1 }" }` declares HAS's
# `()` to the parse of everything below, exactly as `BEGIN { *HAS = sub ()
# { 1 } }` does -- the same fact, registered by the same consumers
# (glob_sub_alias_stmts' walk; the source-order chain decides between it
# and the file's other facts of the name).  The statement is one of
# begin_eval_literal's positions; the text holds named subs with a body and
# nothing else but `use` / `no` lines and a bare-number tail.  A text that
# interpolates still declares when every sub's NAME and PROTOTYPE are
# literal -- they are what the parse needs; the body is the run time's
# (`eval "sub X () { $v }"`; a prototype in a `""` text is written `(\$)`,
# read as `($)`).  A computed name, a `package` line, an attribute, any other
# statement: no fact (the run-time detector still compares what ran).  A
# GUARDED text (`unless defined &NAME`) declares only NAME, as a fact that
# never displaces an earlier one (Environment::_site_chain `if_undefined`):
# the eval runs only where nothing defined NAME above it.
sub eval_text_sub_facts {
  my ($st) = @_;
  my ($q, undef, $guard) = begin_eval_literal($st) or return;
  my ($text, $interp) = eval_literal_text($q);
  return if $text !~ /\bsub\b/;
  my $frag = fragment_doc($text) or return;
  my @fs = $frag->schildren;
  pop @fs if @fs > 1 && defined _bare_number_statement($fs[-1]);
  my @facts;
  for my $s (@fs) {
    next if $s->isa('PPI::Statement::Include');
    return if !$s->isa('PPI::Statement::Sub') || $s->isa('PPI::Statement::Scheduled')
           || grep { $_->isa('PPI::Token::Attribute') } $s->schildren;
    my $name = $s->name;
    return if !defined $name || $name !~ /\A[A-Za-z_]\w*(?:::\w+)*\z/;
    return if defined $guard && $guard ne $name;
    my ($p) = grep { $_->isa('PPI::Token::Prototype') } $s->schildren;
    my $proto = $p ? $p->content : undef;
    if (defined $proto && $interp) {
      return if $proto =~ /(?<!\\)\$|(?<!\\)\@[\w:{\$]/;
      $proto =~ s/\\(.)/$1/g;
    }
    # A bodiless `sub NAME (PROTO);` is a forward declaration, as in the
    # file (decl_site's `forward`: it never displaces a sub with a body).
    my %flags = ((defined $guard ? (if_undefined => 1) : ()),
                 ($s->block ? () : (forward => 1)));
    push @facts, { name => $name, stmt => $st, (%flags ? (site_flags => \%flags) : ()),
                   candidates => [ defined $proto ? { proto => $proto } : { bare => 1 } ] };
  }
  return @facts;
}

# The number a statement is nothing but (an eval text's `1;` tail: the `use`
# before it ran whatever the eval then answers), or undef.
sub _bare_number_statement {
  my ($st) = @_;
  return undef if ref $st ne 'PPI::Statement';
  my @t = $st->schildren;
  pop @t if @t && $t[-1]->isa('PPI::Token::Structure') && $t[-1]->content eq ';';
  return undef if @t != 1 || ref $t[0] ne 'PPI::Token::Number'
               || $t[0]->content !~ /\A[0-9]+\z/;
  return $t[0]->content;
}

# THE record a constant's name gets: a zero-arg prototype, so a bareword use
# is a CALL and never a list operator.  Written once and called from both the
# emitter and the pre-pass.
sub register_constant_prototype {
  my ($self, $name, $fold_cl) = @_;
  my $env = $self->environment;
  $env->add_prototype($name, {
    params     => [],
    min_params => 0,
    is_proto   => 0,
    # A literal scalar value's fold (constant_fold_cl) and the package it is
    # in force for: ExprToCL folds a use only there (task #4982) -- a
    # qualified NAME's own package (`use constant "rua::rua" => 2` folds a
    # bare `rua` inside package rua, never in the declaring one: s548d).
    (defined $fold_cl
       ? (const_cl => $fold_cl,
          const_pkg => ($name =~ /\A(.+)::[^:]+\z/ ? $1
                        : $env->current_package // 'main'))
       : ()),
  });
}

sub _process_use_constant {
  my $self      = shift;
  my $stmt      = shift;
  my $perl_code = shift;

  # The NAMES and VALUE tokens come from the ONE walk the pre-pass and the
  # prototype registration read (use_constant_pairs, rule 11): this emitter
  # had a second copy of it for each form, and both copies took a name only
  # as a bare Word -- `use constant { 'c_sec' => 0 }` (core Time::Piece)
  # defined NO sub, so every `$time->[c_sec]` read element 0 (#5703).
  # A COMPUTED list is perl's: constant->import on the evaluated list, at the
  # use (#6147) -- the caller's general `use MODULE LIST` path, told so by the
  # false return; its KNOWN names get the zero-arg record here.  Before, the
  # statement was dropped without a form or a word.
  my $r = use_constant_read($stmt);
  if (!$r->{static}) {
    $self->register_constant_prototype($_) for @{ $r->{names} };
    return 0;
  }
  my @pairs = @{ $r->{pairs} };
  return 1 unless @pairs;
  my $hash_form = $r->{hash_form} ? 1 : ();
  # Constants are compile-time — route to definitions bucket
  $self->_with_bucket('definitions', sub {
    $self->_emit(";; $perl_code");
    # A value that is code runs here (p-use-constant), at the `use'.
    $self->_emit_value_loc($stmt)
      if grep { !_constant_value_is_literal($_->[1]) } @pairs;
    $self->_emit_constant($_->[0], $_->[1], $hash_form) for @pairs;
    $self->_emit("");
  });
  return 1;
}


# Emit a single constant definition
# Constants are implemented as zero-arg functions (like Perl does internally)
sub _emit_constant {
  my $self        = shift;
  my $name        = shift;
  my $value_parts = shift;
  my $hash_form   = shift;        # `use constant { NAME => VALUE, … }`

  my $cl_sub_name = $self->_qualified_sub_to_cl($self->_in_block_sub_name($name));

  # A NON-LITERAL value is evaluated ONCE, at the `use`, in LIST context, and
  # the sub answers from that cell (task #2681; runtime p-use-constant,
  # ir-spec §5.1).  Its body used to BE the expression, so `=> [1, 2]` was a
  # fresh array at every use, `=> time` moved and `=> 1 .. 5` was a
  # flip-flop.  A literal keeps the plain body below: it is its own value.
  if (!_constant_value_is_literal($value_parts)) {
    my $cl = $self->_compile_constant_value($value_parts, 'list');
    $self->_emit("(p-use-constant $cl_sub_name $cl" . ($hash_form ? " t" : "")
                 . ")");
    $self->register_constant_prototype($name);
    return;
  }

  # Compile the value expression to CL.  `use constant E => ()` is the empty
  # list — a bare `return;`'s value, not the (progn) = NIL that one undef
  # element in a list (#2680; Parser2::_empty_value_form is the v2 twin).
  my @vp = grep { ref $_ && $_->significant } @$value_parts;
  my $cl_value = (@vp == 1 && $vp[0]->isa('PPI::Structure::List')
                  && !grep { $_->significant } $vp[0]->schildren)
               ? '(p-return-empty)'
               : $self->_compile_constant_value($value_parts);

  # Emit as a function (Perl implements constants as subs)
  # Use p-sub for compile-time visibility (BEGIN blocks can use constants)
  # Every Perl sub accepts @_, so the constant must tolerate args too — a bare
  # `&CONST` (no parens) re-uses the caller's @_ and would otherwise hit an
  # arity error against a strict 0-arg lambda list.  The `(progn %_args VALUE)`
  # references %_args so it ignores (and silences the unused-var warning on)
  # the arguments while still returning the constant value.
  $self->_emit("(p-sub $cl_sub_name (&rest %_args)" . _sub_facts_slot('')
                . " (progn %_args $cl_value))");

  # Register as a zero-arg prototype so bareword is recognized as function call
  # (ONE spelling of that record — see register_constant_prototype, which the
  # #711 pre-pass calls before any sub body is lowered), with the literal's
  # fold when the value is a literal scalar (#4982; the pre-pass computes the
  # same one from the same tokens).
  $self->register_constant_prototype($name, $self->constant_fold_cl($value_parts));
}


# Compile a constant's value expression to CL
# The `p-sub` facts slot as v1 prints it: empty except for `:prototype` (v1
# proves none of the other per-sub facts; the prototype TEXT is declared, not
# proved, and the p-sub macro registers it -- task #2533), and absent entirely
# under the IR verification switch, whose ONE reading is Pl::CLForm::ir_plain.
# $proto: the text from sub_proto_text ('' for a `use constant` sub), or undef.
# $code_pkg: sub_code_package's answer (#4941), or undef.
sub _sub_facts_slot {
  my ($proto, $attrs, $code_pkg) = @_;
  return '' if Pl::CLForm::ir_plain();
  my @f;
  push @f, ':prototype ' . Pl::ExprToCL::cl_string_datum($proto) if defined $proto;
  push @f, ':attributes ('
          . join(' ', map { Pl::ExprToCL::cl_string_datum($_) } @$attrs) . ')'
    if $attrs && @$attrs;
  push @f, ':package ' . Pl::ExprToCL::cl_string_datum($code_pkg) if defined $code_pkg;
  return ' (' . join(' ', @f) . ')';
}

sub _compile_constant_value {
  my $self  = shift;
  my $parts = shift;
  my $mode  = shift // '';   # 'list': the bare LIST-context value (p-use-constant)

  # NOTHING is short-circuited here — every value goes through the same
  # ExprToCL path the rest of the program's expressions use.
  #
  # Numbers never were: emitting $tok->content raw mishandles octal
  # (0777 -> CL 777) and, worse, float literals that overflow double range
  # (e.g. POSIX::LDBL_MAX 1.18e+4932) which SBCL cannot even read, crashing
  # compile-file.  A single QUOTE token used to be, wrapping $tok->string in CL
  # quotes, and that was the same trap one type over — four ways at once
  # (probed s374, task #235's family):
  #   use constant X => "$ENV{HOME}/a";  # interpolation DROPPED
  #   use constant X => "a\nb";          # CL reads \n as n  -> "anb"
  #   use constant X => 'a\b';           # CL eats the \     -> "ab"
  #   use constant X => 'a"b';           # emits "a"b" — UNREADABLE CL, the
  #                                      #   whole file dies at load
  # The ExprToCL path escapes and interpolates correctly for all of them.
  #
  # Complex expression: use PExpr to parse
  my $result;
  eval {
    my $expr_o = $self->_expr_parser($parts);
    my ($node_id, $cdecls) = $expr_o->parse_expr_to_tree($parts);
    # An embedded `our $var` in the constant value (e.g. use constant K => \our
    # $v) is stripped by extract_declarations and otherwise lost: this value
    # compiles to a sub body, so the file-scope forward-declaration scan never
    # sees the reference and the package global is never defvar'd. Register each
    # `our` here (BEFORE generate, so non-main packages qualify consistently) and
    # queue a file-level defvar via expression_our_vars.
    if ($cdecls && $self->environment) {
      my $pkg = $self->environment->current_package;
      for my $d (@$cdecls) {
        next unless ($d->{type} // '') eq 'our';
        my $var = $d->{var} // '';
        next unless $var =~ /^([\$\@\%])\w+$/;
        $self->environment->add_our_variable($pkg, $var);
        $self->environment->expression_our_vars->{ $self->_our_var_cl_name($pkg, $var) } = $1;
      }
    }
    # A LIST-valued constant (`=> (1, 2)`, `=> qw(a b)`: a comma list of two
    # or more elements) is perl's `sub () { @list }` (constant.pm): the whole
    # list in list context, its COUNT in scalar context -- never the comma
    # operator's last element (task #2537).  The value is compiled in LIST
    # context through the same gen_progn_form an ordinary list return takes;
    # the count is the length of that vector.  A single value -- `(1 + 2)` is
    # one element behind a transparent paren -- and the empty `()` keep the
    # scalar shape below.
    my $list_kids = _constant_list_arity($expr_o, $node_id);
    my $gen = $self->_expr_generator($expr_o);
    if ($mode eq 'list') {
      $expr_o->annotate_contexts($node_id, 1);      # LIST_CTX
      $result = $gen->generate($node_id);
    }
    elsif ($list_kids >= 2) {
      $expr_o->annotate_contexts($node_id, 1);      # LIST_CTX
      my $vec = $gen->generate($node_id);
      $result = "(let ((%const-list $vec))"
              . " (if *wantarray* %const-list (length %const-list)))";
    }
    else {
      $result = $gen->generate($node_id);
    }
  };

  die $@ if $@ && $@ =~ /^PCL:/;
  return $result // '0';  # Fallback
}

# How many top-level comma elements a constant's value tree has: the root,
# seen through single-child paren layers, is a comma list (`progn`) -> its
# child count; anything else -> 1.  Used only to pick the list shape (#2537).
sub _constant_list_arity {
  my ($expr_o, $node_id) = @_;
  while (1) {
    my $node = $expr_o->get_a_node($node_id);
    return 1 if !ref($node) || !$expr_o->is_internal_node_type($node);
    my @kids = @{ $expr_o->get_node_children($node_id) };
    my $type = $node->{type} // '';
    return scalar(@kids) if $type eq 'progn';
    return 1 if $type ne 'tree_val' || @kids != 1;
    $node_id = $kids[0];
  }
}


# Is a `use constant` VALUE a LITERAL -- its own once-evaluated value, so the
# sub may keep the plain body (task #2681)?  A number (optionally negated), a
# non-interpolating quote, `qw()`, `undef`, the empty `()`, or a paren list of
# those.  Anything else is evaluated once into a cell (p-use-constant).
sub _constant_value_is_literal {
  my ($parts) = @_;
  my @p = grep { ref $_ && $_->significant
                 && !($_->isa('PPI::Token::Structure') && $_->content eq ';') }
          @$parts;
  return 1 if !@p;
  return 1 if @p == 2 && $p[0]->content eq '-'
              && $p[1]->isa('PPI::Token::Number');
  return 0 if @p != 1;
  my $t = $p[0];
  return 1 if _constant_literal_token($t);
  return 0 if !$t->isa('PPI::Structure::List');
  for my $k (map { $_->schildren } $t->schildren) {
    next if $k->isa('PPI::Token::Operator') && $k->content =~ /^(?:,|=>)$/;
    return 0 if !_constant_literal_token($k);
  }
  return 1;
}

sub _constant_literal_token {
  my ($t) = @_;
  return 1 if $t->isa('PPI::Token::Number');
  return 1 if ($t->isa('PPI::Token::Quote') || $t->isa('PPI::Token::QuoteLike::Words'))
           && Pl::PExpr::TokenUtils::is_literal_text($t);
  return 1 if $t->isa('PPI::Token::Word') && $t->content eq 'undef';
  return 0;
}


# Parse an expression using PExpr and generate CL
sub _parse_expression {
  my $self    = shift;
  my $parts   = shift;
  my $stmt    = shift;  # Original statement for full_PPI
  my $context = shift // 0;  # 0 = SCALAR_CTX (default), 1 = LIST_CTX

  # Call the internal version that returns declarations too
  my ($result, $decls) = $self->_parse_expression_internal($parts, $stmt, $context);

  # In scalar context, just return result (backwards compatible)
  return $result unless wantarray;

  # In list context, return result and declarations
  return ($result, $decls);
}

# Internal: parse expression and return both CL code and declarations
sub _parse_expression_internal {
  my $self    = shift;
  my $parts   = shift;
  my $stmt    = shift;
  my $context = shift // 0;  # 0 = SCALAR_CTX (default), 1 = LIST_CTX
  # AS_KEY: the expression is a hash ELEMENT's subscript, compiled by the
  # emitter's ONE key rule (ExprToCL::generate_hash_key, #3865 / #4062).
  my $as_key  = shift;

  my $result;
  my @decls;

  eval {
    my $expr_o = $self->_expr_parser($parts, $stmt);

    # Capture declarations in list context
    my ($node_id, $decl_list) = $expr_o->parse_expr_to_tree($parts);
    @decls = @{$decl_list // []};

    # Annotate AST with context information (scalar/list)
    $expr_o->annotate_contexts($node_id, $context);

    my $gen = $self->_expr_generator($expr_o);

    $result = $as_key ? $gen->generate_hash_key($node_id) : $gen->generate($node_id);
  };

  if ($@) {
    my $error = $self->_shape_expr_error($@);
    $self->_announce_dropped_statement($parts, $stmt, $error);
    return ($self->_dropped_statement_cl($parts, $stmt, $error), []);
  }

  return ($result // ";; (no output)", \@decls);
}

# THE TWO CONSTRUCTIONS every expression entry in this file makes (#387
# families 14 + 26 — six copies).  They stay two calls rather than one
# "compile this" helper because what happens BETWEEN them differs at every
# site: parse_hash_block_* assembles a hash_init top node, _compile_constant_value
# registers embedded `our` declarations before generating, the two
# _parse_expression entries annotate contexts.  The generator must see the
# tree its own site built.
#
# full_PPI is passed only where the site passed it: it is never READ (grep
# says so) — it exists to keep the PPI document alive so its tokens are not
# collected mid-parse — so handing it undef would be a silent change of who
# owns that reference.
sub _expr_parser {
  my ($self, $parts, $full_ppi) = @_;
  return Pl::PExpr->new(
    e           => $parts,
    (defined $full_ppi ? (full_PPI => $full_ppi) : ()),
    environment => $self->environment,
    parser      => $self,
  );
}

# indent_level 0 at every site: generate() prepends only the form's own
# indentation and _emit re-applies the caller's base indent, so passing
# $self->indent_level here double-counted it and pushed each emitted form far
# right of its ;; comment.
sub _expr_generator {
  my ($self, $expr_o, %opt) = @_;
  return Pl::ExprToCL->new(
    expr_o       => $expr_o,
    environment  => $self->environment,
    indent_level => 0,
    ($opt{sub_info} ? (sub_info => $opt{sub_info}) : ()),
    ($opt{lexicals} ? (lexicals => $opt{lexicals}) : ()),
    ($opt{var_facts} ? (var_facts => $opt{var_facts}) : ()),
  );
}

# Shared by _parse_expression_internal and _parse_expression_form.
# Hard errors (e.g. unsupported features) must propagate — don't swallow.
# EXCEPT: assignment to a non-lvalue (user :lvalue) sub call.  That die is
# only *meant* to be hard in eval-string mode, where it makes a feature
# probe (CMM's `eval 'return 1; &_sub = 1'`) fail and return undef.  In
# whole-file mode it must degrade to a per-statement PARSE ERROR so one
# unsupported lvalue-sub assignment doesn't abort the entire file (e.g.
# perl-tests/substr.t defines `sub bar : lvalue` and does `bar = "XXX"`).
# Returns the shaped one-line message for the soft ones.
sub _shape_expr_error {
  my ($self, $error) = @_;
  die $error if $error =~ /^PCL:/
    && ($self->eval_mode || $error !~ /non-lvalue subroutine/);
  $error =~ s/ at \/.*//s;  # Remove file/line info
  $error =~ s/\n.*//s;      # First line only
  return $error;
}

# ---------------------------------------------------------------------------
# THE RULED REFUSALS AT THE DROP SITE (Option B phase 2 Track A, task #371;
# spec docs/option-b-phase2-plan.md §2).
#
# A statement the compiler could not lower is replaced by `nil` and the
# program runs on -- the #138 family, and silence is its sin (the announcement
# above removes that).  For a handful of shapes, though, CONTINUING is wrong
# too: the drop is not a compiler gap but a FEATURE PCL does not have, so the
# program that results is not the program that was written, and no later fix
# to the term grammar will change that.  perl agrees for two of them --
# `given`/`when` and smart match were REMOVED in perl 5.42, so perl itself
# refuses such a file at compile time rather than running part of it.
#
# The classifier below therefore runs ONLY where a statement was ALREADY lost
# (a statement that compiles never reaches it, so it cannot break working
# code) and DIES perl-shaped, citing docs/not-supported.md, for five families:
# given/when, class/field/method/ADJUST, format, defer, and INFIX `~~`.
# Everything else keeps dropping, announced, until the census is explained and
# the emitters flip wholesale (fable-answers-s400.md §6.4, task #343).
#
# WHAT IS DELIBERATELY NOT HERE:
#   * lvalue-sub assignment -- ruled to stay a loud DROP (§6.3): the drop
#     costs one statement, a die costs every other row of substr.t and
#     op/sub_lval.t.
#   * INDIRECT OBJECT syntax (`doit $object "FOO"`) -- Track A's table lists
#     it, but the measurement says it does not belong with the others: its
#     only two census drops are perl-tests/ref.t:334 and perl-tests/method.t:72
#     -- files that contribute 191 and 97 passing rows today -- and it is a
#     syntax PCL could parse rather than a feature perl has removed.  Task
#     #399 carries the measurement and the decision.
#
# EVERY BRANCH IS CONSERVATIVE, because the two directions are not
# symmetrical: a missed refusal leaves today's behaviour, a false one kills a
# whole file.  `~~` is the sharp edge -- PPI lexes ONE `~~` Operator token for
# both the smart match and the double bitwise complement, and
# `is(~~$y, 3)` (perl-tests/bop.t, 507 rows) is the latter.  So the smart
# match is recognised only when the token has a TERM before it.
sub _drop_lead_parts {
  my ($src) = @_;
  my @el = grep { ref $_ && $_->isa('PPI::Element') } @{ $src // [] };
  return () unless @el;
  # ONE path for the two callers of the announcer: it hands us either the
  # statement itself or the token run that was being lowered.
  return $el[0]->schildren
    if @el == 1 && $el[0]->isa('PPI::Statement');
  return grep { !$_->isa('PPI::Token::Whitespace')
             && !$_->isa('PPI::Token::Comment') } @el;
}

# True when the file has told us the 5.38 object syntax is in play, so that a
# `method`/`field`/`ADJUST` statement is that feature and not a sub of the
# same name (Moose-style `method foo {...}` must NOT be misdiagnosed).
# TWO KEYS, deliberately, and the difference is what the statement costs if the
# answer is wrong (RULED s416, `docs/fable-answers-s415.md` §7.5):
#
#   LOOSE (the default, drop sites) also accepts the `use v5.38+` BUNDLE as
#     evidence.  At a drop site the statement is already lost, so a guess that
#     names the feature is strictly better than "Fell through".
#   STRICT ($strict, for a refusal on code that COMPILES) does NOT.  'class' is
#     experimental and is in NO version bundle — `use v5.38; class Foo;` is a
#     perl SYNTAX ERROR, probed — so a bundle can never be evidence about code
#     that compiles.  Strict also requires a `class NAME {` BLOCK as the
#     in-file evidence, never the statement form: `class NAME ;` cannot be its
#     own reason for being refused.
#
# ONE scanner with a flag rather than two, so the two readings cannot drift.
sub _class_feature_in_scope {
  my ($self, $el, $strict) = @_;
  my $doc = eval { $el->top } or return 0;
  my $key = $strict ? 'strict' : 'loose';
  return $self->{_class_feature_seen}{$key}{ refaddr $doc } //= do {
    my $seen = 0;
    for my $st (@{ $doc->find('PPI::Statement') || [] }) {
      if ($st->isa('PPI::Statement::Include')) {
        my $c = $st->content // '';
        if ($c =~ /\b(?:feature|experimental)\b[^;]*['"]class['"]/
            || (!$strict
                && $c =~ /^\s*(?:use|require)\s+v?5\.0*(\d+)/ && $1 >= 38)) {
          $seen = 1; last;
        }
        next;
      }
      my $w = $st->schild(0) or next;
      next unless $w->isa('PPI::Token::Word') && $w->content eq 'class';
      my $n = $w->snext_sibling;
      next unless $n && $n->isa('PPI::Token::Word');
      if (!$strict) { $seen = 1; last }
      # Strict: the BLOCK form only.  `class NAME { … }` is Word Word Block.
      my $b = $n->snext_sibling;
      if ($b && $b->isa('PPI::Structure::Block')) { $seen = 1; last }
    }
    $seen;
  };
}

# `class NAME ;` — the statement form of perl 5.38's object syntax — parses as
# indirect-object notation, i.e. `NAME->class`, in PPI and in PCL and in PERL
# ITSELF when the feature is off (probed: perl dies "Can't locate object method
# \"class\" via package \"Foo\"").  So the reading is RIGHT by default and must
# not change.  It is wrong only for a file that has actually switched the
# feature on, and there PCL would silently run a method call where the author
# declared a class.  Refuse those, perl-shaped, and leave every other file
# exactly as it was (RULED s416 §7.5; `docs/not-supported.md`).
#
# Returns the refusal text, or undef to lower the statement as usual.
sub class_statement_refusal {
  my ($self, $stmt) = @_;
  return undef unless ref $stmt && eval { $stmt->isa('PPI::Statement') };
  return undef if $stmt->isa('PPI::Statement::Include');
  my $w = $stmt->schild(0)                                  or return undef;
  return undef unless $w->isa('PPI::Token::Word') && $w->content eq 'class';
  my $n = $w->snext_sibling                                 or return undef;
  return undef unless $n->isa('PPI::Token::Word');
  # A BLOCK after the name is the block form, which is a different statement
  # and not what this refusal is keyed on.
  my $after = $n->snext_sibling;
  return undef if $after && $after->isa('PPI::Structure::Block');
  return undef unless $self->_class_feature_in_scope($stmt, 1);
  return "feature 'class' is not supported";
}

# The statements PPI builds only under a feature PCL does not lower: `defer
# BLOCK` is a compound of type defer under `use feature 'defer'` (§52), and
# under `use feature 'class'` (§53) `class` leads a Package, `method` a Sub,
# `field` a Variable and `ADJUST` a Scheduled statement -- each class is
# built for that word ONLY under the feature, so the pair is the evidence.
# The refusal TEXT is the drop-site classifier's -- asked, not copied, so the
# two routes cannot drift (rule 11).  Then the `class NAME ;` refusal above.
my %CLASS_FEATURE_STATEMENT = (
  class  => 'PPI::Statement::Package',  method => 'PPI::Statement::Sub',
  field  => 'PPI::Statement::Variable', ADJUST => 'PPI::Statement::Scheduled',
);
sub feature_statement_refusal {
  my ($self, $stmt) = @_;
  return undef unless ref $stmt && eval { $stmt->isa('PPI::Statement') };
  return $self->_ruled_refusal_for_drop([$stmt])
    if $stmt->isa('PPI::Statement::Compound') && ($stmt->type // '') eq 'defer';
  my $w = $stmt->schild(0);
  if ($w && $w->isa('PPI::Token::Word')) {
    my $cls = $CLASS_FEATURE_STATEMENT{ $w->content };
    return "feature 'class' is not supported" if $cls && ref($stmt) eq $cls;
  }
  return $self->class_statement_refusal($stmt);
}

# A `~~` that has a TERM to its left is the smart match; one that has an
# operator, a comma or nothing to its left is the prefix double complement.
# The left side is a WHITELIST on purpose (see the header): an unrecognised
# neighbour keeps today's drop.
# A `~~` token that reaches a DROP is the smart match, and this asks nothing
# else — because the infix/prefix question is already answered, once, upstream:
# `Parser2::_repair_term_initial_complement` (task #370) splits every `~~` that
# is NOT after a term into two `~` complements before the parse, using
# `_ends_term`.  So anything still spelled `~~` here survived that repair and
# is after a term.  Asking the question a second time here, with a second
# predicate, is exactly the drift CLAUDE.md rule 11 is about — an earlier cut
# of this file had a hand-rolled whitelist that missed `$o->method ~~ 1`,
# which `_ends_term` gets right.
sub _has_infix_smartmatch {
  my ($el) = @_;
  for my $e (@$el) {
    my @ops = $e->isa('PPI::Token::Operator')
            ? ($e) : @{ $e->isa('PPI::Node') ? ($e->find('PPI::Token::Operator') || []) : [] };
    return 1 if grep { $_->content eq '~~' } @ops;
  }
  return 0;
}

# The refusal text for a dropped statement, or undef to keep dropping.
# @$src is the announcer's own view of what was lost -- one list, one place.
sub _ruled_refusal_for_drop {
  my ($self, $src) = @_;
  my @el = grep { ref $_ && $_->isa('PPI::Element') } @{ $src // [] };
  return unless @el;
  my @p   = _drop_lead_parts($src);
  my $w   = @p && $p[0]->isa('PPI::Token::Word') ? $p[0]->content : '';
  my $nx  = $p[1];

  # given / when / default.  PPI has statement classes for the two block
  # forms; `CORE::given` and a lowered token run arrive as words, and there
  # the following List/Block is what makes the word the keyword.
  return "given/when (feature 'switch') is not supported"
       . " -- removed in perl 5.42"
    if $el[0]->isa('PPI::Statement::Given')
    || $el[0]->isa('PPI::Statement::When')
    || ($w =~ /^(?:CORE::)?(?:given|when|default)$/
        && $nx && ($nx->isa('PPI::Structure::List')
                || $nx->isa('PPI::Structure::Block')));

  # class / field / method / ADJUST (perl 5.38 object syntax).
  # `class NAME` carries its own evidence (a call would be followed by a List,
  # a fat-comma key by an Operator).  The other three are ordinary identifiers
  # in every other Perl, so THE FILE has to say the feature is on — and that
  # is the whole guard: no shape test rides along, because PPI does not know
  # the feature either and lexes `method m { 1 }` as Word + a MATCH operator
  # (`m { 1 }`), which is correct for a file without it.
  return "feature 'class' is not supported"
    if ($w eq 'class' && $nx && $nx->isa('PPI::Token::Word'))
    || ($w =~ /^(?:field|method|ADJUST)$/
        && $self->_class_feature_in_scope($el[0]));

  # format NAME = ... .   (`format` alone takes STDOUT.)
  return "format/write report formatting is not supported"
    if $w eq 'format'
    && $nx && (($nx->isa('PPI::Token::Word') && $p[2]
                && $p[2]->isa('PPI::Token::Operator') && $p[2]->content eq '=')
            || ($nx->isa('PPI::Token::Operator') && $nx->content eq '='));

  # defer { ... } (perl 5.36).
  return "defer blocks are not supported"
    if $w eq 'defer' && $nx && $nx->isa('PPI::Structure::Block');

  return "smart match (~~) is not supported -- removed in perl 5.42"
    if _has_infix_smartmatch(\@el);

  return;
}

# THE DROP ANNOUNCEMENT (task #339, ruled fable-answers-s400.md §6.2).
# THE DROP SITE — file, line, source text — built in ONE place, because two
# things must name the SAME statement: the transpile-time announcement below,
# and the RUN-TIME die the two PARSE ERROR emitters now emit (rule 11).  The
# @src elements come back too: the ruled-refusal classifier reads them.
sub _drop_site {
  my ($self, $parts, $stmt) = @_;
  my $file = $self->has_filename ? $self->filename : '-';
  # The statement is the best source text when the caller has it; otherwise the
  # token list it was called with is exactly what could not be lowered.
  my @src = (ref($stmt) && eval { $stmt->isa('PPI::Element') })
          ? ($stmt)
          : grep { ref($_) && eval { $_->isa('PPI::Element') } }
                 (ref($parts) eq 'ARRAY' ? @$parts : ());
  my $line = 0;
  for my $s (@src) { $line = $s->line_number // 0; last if $line }
  my $text = join '', map { $_->content // '' } @src;
  $text =~ s/\s+/ /g;
  $text =~ s/^ //; $text =~ s/ $//;
  $text = substr($text, 0, 120) . '...' if length($text) > 123;
  $text = '(no source text)' unless length $text;
  return ($file, $line, $text, \@src);
}

# THE REFUSAL FORM — a ruled refusal is a STATEMENT-level event (RULED s465,
# USER; task #1037).  ONE builder, because two call sites emit it: the drop
# route below (the five Track A families, recognised by
# `_ruled_refusal_for_drop`) and Parser2's `class NAME ;` route, which refuses
# a statement that would otherwise COMPILE.
#
# The text is byte-for-byte the one the transpile-time die used and the one
# `docs/not-supported.md` documents — `PCL: <reason>, at FILE line N` — because
# only WHEN it is signalled moved, never WHAT it says.  It ends in "\n" so
# `p-die` does not append its own ` at FILE line N.` suffix: the location in
# the text is the PERL file's, not the generated CL's.
#
# THE COMMENT MARKER IS DELIBERATELY NOT `;; PARSE ERROR:`.  That string is the
# census key — `tools/drop-census.pl`, `tools/corpus-diff.pl`'s SILENT-DROP
# counter and both runners' `drops` column read it — and a refused statement is
# not a compiler gap to be closed, so it must not enter the census that exists
# to be shrunk.  It is loud in its own right: announced at transpile
# (`PCL: refused statement at …`) and fatal when reached.
sub refusal_statement_cl {
  my ($file, $line, $refusal) = @_;
  my $msg = "PCL: $refusal, at $file line $line\n";
  return "(progn ;; RULED REFUSAL: $refusal\n "
       . "(pcl:p-die " . Pl::ExprToCL::cl_string_literal($msg) . "))";
}

# The whole refusal event for a statement Parser2 refuses on its own (the
# `class NAME ;` route): announce it exactly as the drop route does, then hand
# back the emission.  In EVAL-STRING mode this dies instead of returning, the
# same #363 reasoning the drop route uses.
sub refused_statement_form {
  my ($self, $stmt, $refusal) = @_;
  my ($file, $line, $text) = $self->_drop_site([$stmt], $stmt);
  $self->announce_refusal($file, $line, $text, $refusal);
  return refusal_statement_cl($file, $line, $refusal);
}

# THE DROP FORM — the announce->DIE flip (Option B phase 2's last step; ruled
# docs/fable-answers-s433.md §A.1, executed s435).
#
# A statement the compiler cannot lower is still REPLACED, and the
# `;; PARSE ERROR: <reason>` comment stays BYTE-FOR-BYTE — it is what
# tools/drop-census.pl, tools/corpus-diff.pl's SILENT-DROP counter and both
# runners' `drops` column read, so the census stays the gap-finder and the
# gate.  What takes the statement's place is no longer `nil`:
#
#   (progn ;; PARSE ERROR: <reason>
#     (pcl:p-die "PCL: statement not supported at F line N: <text> -- <reason>\n"))
#
# ONE shape for every drop in every mode — no exempt/registered/deliberate/gap
# classifier here.  That distinction is the CENSUS's (it owns the reasons and
# their owners), and a classifier in the emitter would be asymmetric in the
# dangerous direction: a MISS on a registered row would kill a whole file.
#
# The unit is the STATEMENT, which is what makes the flip affordable: every row
# before it still runs, a program that never reaches the statement is
# unaffected, and one that does gets perl's own `die` — trappable in `$@`,
# assertable in a test row.  Module mode is covered by construction: the die is
# IN the emission, so it survives the module cache and needs no announcement
# (`pl2cl --module` still says nothing, ruled s403 — the statement now says it
# itself, when it is reached).
#
# The message ends in "\n" so p-die does NOT append its " at FILE line N."
# suffix: the location is already in the text, and it is the PERL file's line,
# not the generated CL's.  The text goes through the string-literal escaper
# (it carries quotes, backslashes and, in the uni/ corpus, characters CL cannot
# spell bare).
sub _dropped_statement_cl {
  my ($self, $parts, $stmt, $error) = @_;
  my ($file, $line, $text, $src) = $self->_drop_site($parts, $stmt);

  # A RULED REFUSAL IS STATEMENT-LEVEL TOO (RULED s465, USER; task #1037).
  # Until s465 a ruled refusal DIED AT TRANSPILE TIME, which cost the whole
  # file: `perl-tests/state.t` and perl's own `t/op/state.t` each contain ONE
  # `given` block, and each lost every one of its ~160 rows to it.  The ruling:
  # a refusal is an event at a STATEMENT, exactly like a drop, so it takes the
  # drop form's shape — a perl-shaped, trappable run-time die at the site, with
  # the rest of the file running.  A refusal that aborts the transpile is a bug
  # in the refusal, not a property of the feature.  Shape and marker:
  # `refusal_statement_cl` above.
  if (my $refusal = $self->_ruled_refusal_for_drop($src)) {
    return refusal_statement_cl($file, $line, $refusal);
  }

  my $msg = "PCL: statement not supported at $file line $line: $text -- $error\n";
  return "(progn ;; PARSE ERROR: $error\n "
       . "(pcl:p-die " . Pl::ExprToCL::cl_string_literal($msg) . "))";
}

# Both PARSE ERROR emitters above replace a whole statement.  They USED to
# replace it with `nil` and let the program run on — the #138 family, and the
# worst failure mode in this codebase, because it was SILENT: perl-tests/
# bless.t dropped a test row that then appeared in no count, in a file the
# sweep reported as passing.  Since s435 the replacement is a `p-die`
# (`_dropped_statement_cl` above), so the statement is loud twice: when the
# file is COMPILED, by the announcement below, and when it is REACHED, by the
# die.  This is what the announcement says, once, on stderr:
#
#   PCL: statement dropped at FILE line N: <source text> -- <reason>
#
# FIXED PREFIX: runners and tools/gate-set-scan.pl key on it, so do not
# reword it.  (The ruling spells the separator as an em dash; it is ASCII `--`
# here because pl2cl does `binmode(STDERR, ":utf8")`, so a raw UTF-8 em dash in
# the source would be DOUBLE-encoded on the way out, and a `\x{2014}` character
# would warn "Wide character" under any entry point without that layer.  Every
# other diagnostic in this compiler is ASCII for the same reason.)  It is a
# TRANSPILE-time diagnostic and pl2cl's exit status stays 0 — the RUN-time
# half of a drop is the emitted die, which is a separate event with its own
# wording (`statement not supported`, not `statement dropped`), deliberately:
# an uncaught die prints to stderr too, and one shared verb would let a
# run-time death be miscounted as a transpile announcement by the runners that
# key on this prefix.  In eval-string mode the transpile runs in the `pl2cl --server`
# subprocess, whose stderr the runtime discards (`:error nil`), so this line
# is a file-mode diagnostic in practice.
#
# Nothing is said at the DECLINE site (Pl/PExpr.pm's "Handle single node of
# unknown type" die): a decline is not an event — the term walker declines by
# design and callers re-route.
# OFF in `pl2cl --module` (set there): that mode is the RUNTIME transpiling a
# module while a program runs, so the line would land in the PROGRAM's stderr —
# and only on a cold module cache, which makes it nondeterministic output as
# well as noise.  Module drops are still counted, by tools/drop-census.pl and
# tools/corpus-diff.pl, which read the emitted CL.  `PCL_DROP_ANNOUNCE=all`
# forces them on, which is how you see a drop inside a CPAN module
# (Data::Dump.pm has one).
our $ANNOUNCE_DROPS = 1;
my %announced_drop;   # "file:line:text" seen this process — announce ONCE
my %logged_drop;      # same key, for the PCL_DROP_LOG side channel (#472)

# THE SIDE CHANNEL (task #472, ruled fable-answers-s437 §2 ask 5).  A program
# run by fresh_perl_is/runperl is transpiled from a STRING at run time
# (tools/pclperl-for-tests), so its emission is never a .lisp FILE and no
# instrument the project has can see a drop in it — tools/drop-census.pl,
# tools/corpus-diff.pl's SILENT-DROP counter and both runners' `drops` column
# all count by reading emitted CL.  Two such drops are known, and BOTH were
# rows that had been passing for years on nothing (perl-tests/split.t:682,
# perl-tests/bop.t:701, exposed by the s435 flip); the size of the population
# was unknown until this arm.
#
# WHY A FILE AND NOT STDERR: the child's stderr IS the row's observed output
# — fresh_perl_is compares it — so routing the announcement there would change
# verdicts, which is the one thing an instrument may not do.  The caller names
# the file in PCL_DROP_LOG; every drop appends one line
# `FILE<TAB>LINE<TAB>TEXT<TAB>REASON`, append-mode so parallel children on one
# file cannot truncate each other.
#
# WHAT IT COUNTS, exactly: the same thing the census counts — a statement lost
# from an EMITTED program.  So it is deduplicated per statement like the
# announcement (a statement can reach an emitter twice), a ruled refusal is not
# a drop (the file is refused, loudly, in every mode), and an eval-string drop
# is not one either: it DIES at transpile (#363) and emits nothing, so it never
# appears in the census's population and must not appear in this one.
sub _log_dropped_statement {
  my ($file, $line, $text, $reason) = @_;
  my $path = $ENV{PCL_DROP_LOG};
  return if !defined $path || !length $path;
  return if $logged_drop{"$file:$line:$text"}++;
  # Never let the instrument break the transpile it is measuring.
  open(my $lh, '>>', $path) or return;
  print $lh join("\t", $file, $line, $text, $reason), "\n";
  close $lh;
  return;
}

sub _announce_dropped_statement {
  my ($self, $parts, $stmt, $reason) = @_;
  # Prototype-extraction parses throw their output away (_emit is a no-op), so
  # a drop there costs the program nothing and would only double the line.
  return if $self->collect_prototypes_only;

  # ONE builder for the site (below): this line, the emitted die and the
  # PCL_DROP_LOG record must name the same statement, or the halves of a drop
  # read as separate events.
  my ($file, $line, $text, $src) = $self->_drop_site($parts, $stmt);
  my @src = @$src;
  # Computed here rather than at its own site below because the log arm must
  # not record a refusal as a drop; the DIE it produces stays below the stderr
  # gate, so module mode is as silent as it was (ruled s403).
  my $refusal = $self->_ruled_refusal_for_drop(\@src);

  # UNGATED BY `PCL_DROP_ANNOUNCE` (#472): the side channel is a measurement,
  # not a diagnostic, and it must count module-mode drops too.
  _log_dropped_statement($file, $line, $text, $reason)
    if !$refusal && !$self->eval_mode;

  # (The eval-mode DIE below is decided before this gate, deliberately: what
  # `PCL_DROP_ANNOUNCE` controls is a diagnostic, not whether a statement may
  # vanish from a program.)
  return if !$self->eval_mode
         && !($ANNOUNCE_DROPS || ($ENV{PCL_DROP_ANNOUNCE} // '') eq 'all');

  # A RULED REFUSAL COMES FIRST (Track A, #371): for the five families above
  # this statement is not a compiler gap but a feature PCL does not have, and
  # the honest answer is perl's -- refuse, rather than run a program the author
  # did not write.  The message keeps its `PCL:` prefix so that in eval-string
  # mode it travels the ruled refusal route into $@.
  #
  # THE UNIT IS THE STATEMENT (RULED s465, USER; task #1037).  In FILE mode the
  # refusal is now emitted as a run-time die at the statement's own site
  # (`_dropped_statement_cl`), so the file transpiles, every other statement
  # runs, and only a program that REACHES the refused statement dies -- with
  # the same text, trappable in `eval {}`.  A whole file lost to one refused
  # statement was a bug in the refusal: `perl-tests/state.t` and `t/op/state.t`
  # cost ~320 rows to one `given` block between them.
  #
  # STRING-EVAL MODE STILL DIES AT TRANSPILE, and that is not an exception to
  # the ruling but the same #363 reasoning as for a drop: the emission is
  # produced by the `pl2cl --server` subprocess and, on an error, discarded --
  # there is nothing to carry a run-time form -- while perl's own contract for
  # `eval STRING` is that what does not compile sets `$@`.  perl 5.42 does not
  # compile `given`, so `$@` is exactly where perl puts it too.
  if ($refusal) {
    $self->announce_refusal($file, $line, $text, $refusal);
    return;
  }
  # ONCE per statement: a statement can reach an emitter twice (the v2 seam
  # tries the form entry, a block body is lowered inside an outer lowering),
  # and op/switch.t measured 138 events for 112 emitted drops.  The COUNT of
  # drops is the runners' `drops` column (task #343), which reads the emitted
  # CL; this line is the identity of the statement that was lost.
  # #363: IN EVAL-STRING MODE A DROP DIES.  perl's contract for `eval STRING`
  # is "what does not compile sets $@", and here nothing else can say so: the
  # runtime starts `pl2cl --server` with :error nil, so the line below goes
  # NOWHERE and the statement simply disappears from the program (measured:
  # `eval q{ f ref $u, "m" or g "fb"; 7 }` returned 7 with $@ empty and the
  # call gone).  The die travels the route the ruled `PCL: unsupported in
  # string eval:` refusals already take — the server answers "err", p-eval
  # turns that into $@ — which is why the text keeps the `PCL:` prefix.
  #
  # This is Option B phase 2's announce->DIE step (fable-answers-s400 §6.4)
  # taken EARLY, and only for the path that cannot announce.  FILE mode is
  # untouched: it still announces and exits 0 until phase 2 flips it too.
  #
  # NOT deduplicated (the dedupe below is for a repeated diagnostic): the
  # first drop in an eval ends that eval.
  die "PCL: statement dropped at (eval) line $line: $text -- $reason\n"
    if $self->eval_mode;
  return if $announced_drop{"$file:$line:$text"}++;
  print STDERR "PCL: statement dropped at $file line $line: $text -- $reason\n";
  return;
}

# THE REFUSAL ANNOUNCEMENT — the transpile-time half of a ruled refusal, in ONE
# place for both routes (the drop classifier above and Parser2's `class NAME ;`).
#
# ITS OWN VERB, `PCL: refused statement at …`: the runners,
# `tools/gate-set-scan.pl` and `tools/drop-harvest.pl` key on the fixed prefix
# `PCL: statement dropped at`, and a refusal is NOT a drop — it is in no census
# and no later fix to the term grammar will close it.  One shared verb would let
# a refusal be counted as a compiler gap.
#
# STRING-EVAL MODE STILL DIES AT TRANSPILE, and that is not an exception to the
# statement-level ruling but the same #363 reasoning as for a drop: the emission
# is produced by the `pl2cl --server` subprocess and, on an error, discarded —
# there is nothing to carry a run-time form — while perl's own contract for
# `eval STRING` is that what does not compile sets `$@`.  perl 5.42 does not
# compile `given`, so `$@` is exactly where perl puts it too.
#
# Gated and deduplicated exactly like the drop announcement, so `pl2cl --module`
# stays as silent as it was (ruled s403) — the emitted die says it itself, when
# it is reached.
sub announce_refusal {
  my ($self, $file, $line, $text, $refusal) = @_;
  # Prototype-extraction parses throw their output away (_emit is a no-op), so
  # a refusal there costs the program nothing and would only double the line —
  # the same first gate `_announce_dropped_statement` applies.
  return if $self->collect_prototypes_only;
  die "PCL: $refusal, at (eval) line $line\n" if $self->eval_mode;
  return if !($ANNOUNCE_DROPS || ($ENV{PCL_DROP_ANNOUNCE} // '') eq 'all');
  return if $announced_drop{"$file:$line:$text"}++;
  print STDERR "PCL: refused statement at $file line $line: $text -- $refusal\n";
  return;
}

# THE UNLOCALIZED-LOCAL ANNOUNCEMENT (RULED s519 #4, s520; task #3370): a
# `local` term in a VOID expression position that no lowering reaches
# (Parser2 _lower_local_terms) keeps the old reading -- the operand is read or
# assigned, never localized -- and says so here, once, on stderr.  Rule 12's
# s329 boundary: what is missing is an EFFECT (the restore), in code that
# otherwise runs, so it ANNOUNCES; a `local` whose VALUE the program consumes
# still refuses at its statement.  Gated and deduplicated like the drop
# announcement, so `pl2cl --module` stays silent (ruled s403).  Its own verb:
# it is neither a drop nor a refusal.
sub announce_unlocalized_local {
  my ($self, $stmt, $line) = @_;
  return if $self->collect_prototypes_only;
  return if !($ANNOUNCE_DROPS || ($ENV{PCL_DROP_ANNOUNCE} // '') eq 'all');
  my ($file) = $self->_drop_site([$stmt], $stmt);
  return if $announced_drop{"$file:$line:unlocalized"}++;
  print STDERR "PCL: local in an unsupported expression position at $file line $line"
             . " -- not localized\n";
  return;
}


# THE OTHER COMPILE-TIME DIAGNOSTIC: the regex constructs PCL strips or cannot
# run, said ONCE, while the compiler holds the pattern (task #874).  Two of
# them, one channel, and they get OPPOSITE treatment for one reason each:
#
#   (?{code}) / (??{code})  are REMOVED from the pattern by the runtime
#       (%pcl-strip-regex-code-blocks) and the match then runs without them, so
#       `1 while /b(?{$foo = $_})c/g` leaves $foo undef and used to say
#       nothing.  That is the #138 family inside a regex.
#   (*SKIP) / (*FAIL) / …   are deliberately NOT removed — dropping `(*FAIL)`
#       would INVERT the match's meaning — so they reach cl-ppcre, which
#       rejects them in its own words, naming a position in a pattern the
#       program never wrote (the code block beside them is already stripped).
#       This line is what says whose fault that is.
#
# WHY COMPILE TIME, and do NOT re-try the run-time version: s458al put a
# `format *error-output*` in the stripper.  The gate stayed green and the FULL
# SWEEP rejected it — `perl-tests/split.t` lost FOUR passing rows, because they
# are `fresh_perl_is('… (?{ undef @ary }) …', '')`: the child asserts EMPTY
# output, so any stderr line fails them permanently and, worse, leaves them
# unable ever again to detect the crash they exist to catch.  Emitted here, the
# line is on the TRANSPILE's stderr, which tools/pclperl-for-tests discards on
# a successful transpile — so no row's observed output can capture it.
#
# Only a LITERAL pattern carries its text at compile time.  A pattern built at
# run time out of an interpolated variable is out of reach and stays silent,
# rather than reintroducing the run-time channel that was measured and rejected.
#
# `PCL: regex …` is a DIFFERENT verb from `PCL: statement dropped at …` on
# purpose: the runners and tools/gate-set-scan.pl key on that fixed prefix, and
# a regex gap is not a dropped statement — the statement runs, the pattern is
# poorer.  Gated exactly like the drop announcement, so `pl2cl --module` is as
# silent here as it is there.
my %announced_regex;   # "file:line:construct" seen this process — announce ONCE

# perl 5.28+'s alphabetic assertions, which the runtime TRANSLATES to the group
# each is (cl/pcl-runtime.lisp +p-alpha-assertions+, s543u): not control verbs,
# so _regex_gap_hits does not announce them.  THE SAME LIST as the runtime's:
# Pl/t/transpile-test-10.t compares the two (rule 11 across the language seam).
our %REGEX_ALPHA_ASSERTION = map { $_ => 1 } qw(
  pla positive_lookahead plb positive_lookbehind
  nla negative_lookahead nlb negative_lookbehind atomic);

sub _announce_regex_gaps {
  my ($self, $doc) = @_;
  return if $self->collect_prototypes_only;
  return if !($ANNOUNCE_DROPS || ($ENV{PCL_DROP_ANNOUNCE} // '') eq 'all');
  my $file = $self->eval_mode ? '(eval)'
           : $self->has_filename ? $self->filename : '-';
  my $toks = $doc->find(sub {
    my $r = ref $_[1];
    return $r =~ /^PPI::Token::Regexp/ || $r eq 'PPI::Token::QuoteLike::Regexp';
  }) || [];
  for my $tok (@$toks) {
    my $content = $tok->content;
    next if !defined $content;
    my $line = $tok->line_number // 0;
    for my $hit (_regex_gap_hits($content)) {
      my ($what, $effect) = @$hit;
      next if $announced_regex{"$file:$line:$what"}++;
      print STDERR "PCL: regex $what at $file line $line -- $effect\n";
    }
  }
  return;
}

# The constructs, and what PCL actually does with each — kept as one list so
# the two opposite answers stay side by side with the reason each is right.
# An escaped `\(` opens nothing; a bare `(*` is a syntax error in perl unless
# it opens a verb, so these shapes are specific enough without re-parsing the
# pattern (which is the runtime's job, and cl-ppcre's).
sub _regex_gap_hits {
  my ($content) = @_;
  my @hits;
  push @hits, ['code block (?{...}) is STRIPPED',
               'cl-ppcre has no mid-match callback, so the match runs WITHOUT '
             . 'the block and its side effects never happen '
             . '(docs/not-supported.md "Regex code blocks")']
    if $content =~ /(?<!\\)\((?:\?\??|\*)\{/;       # (*{...}) too: stripped alike (s496a)
  my %verbs;
  while ($content =~ /(?<!\\)\(\*([A-Za-z_]+|:)(\)|:)?/g) {
    # The bare (*FAIL) / (*F) IS (?!) and the runtime translates it (#2386).
    next if defined $2 && $2 eq ')' && ($1 eq 'FAIL' || $1 eq 'F');
    # An alphabetic ASSERTION `(*pla:` .. `(*atomic:` is the group it names,
    # and the runtime translates it (s543u): no verb.
    next if defined $2 && $2 eq ':' && $REGEX_ALPHA_ASSERTION{$1};
    $verbs{$1 eq ':' ? 'MARK' : $1} = 1;
  }
  push @hits, ['control verb (*' . join('/', sort keys %verbs) . ') is NOT supported',
               'it is left in the pattern on purpose -- removing a verb would '
             . 'change the match -- so cl-ppcre rejects the pattern and it DIES at its '
             . 'first match (#2372; docs/not-supported.md "Regex control verbs")']
    if %verbs;
  return @hits;
}


# E2.final root flip (task #78): identical parse + context annotation to
# _parse_expression_internal, but generation goes through gen_node_form, so
# the caller (Parser2's _lower_expr fallback seam) receives a CLForm TREE
# whose raw residue is only the genuinely-declining subtrees — not the whole
# expression as one text atom.  Error semantics mirror the text entry
# exactly; the PARSE ERROR / no-output shapes come back as raw chunks.
sub _parse_expression_form {
  my ($self, $parts, $stmt, $context, %opt) = @_;
  # %opt: sub_info + lexicals + var_facts — the FACTS ExprToCL's Kind-A rules
  # read (Phase A: the first two used to reach only ExprToCL2's native
  # attempt; var_facts is #1140's array family, for `local-push`).
  # as_key: the expression is a hash ELEMENT's subscript, compiled by the
  # emitter's ONE key rule (_hash_key_form, #3865 / #4062) -- the structured
  # `local $h{KEY}` (s533c) asks it, as _parse_expression_internal's AS_KEY does.
  my $as_key = delete $opt{as_key};
  # keep: a slot for the generator and the root node (Parser2::_note_tail_expr)
  my $keep = delete $opt{keep};

  my $form;
  eval {
    my $expr_o = $self->_expr_parser($parts, $stmt);
    my ($node_id) = $expr_o->parse_expr_to_tree($parts);
    $expr_o->annotate_contexts($node_id, $context);
    my $gen = $self->_expr_generator($expr_o, %opt);
    $form = $as_key ? $gen->_hash_key_form($node_id) : $gen->gen_node_form($node_id);
    $$keep = [$gen, $node_id] if $keep;
  };

  if ($@) {
    my $error = $self->_shape_expr_error($@);
    $self->_announce_dropped_statement($parts, $stmt, $error);
    return Pl::CLForm::raw($self->_dropped_statement_cl($parts, $stmt, $error));
  }

  return $form // Pl::CLForm::raw(";; (no output)");
}


# Emit a line to output
sub _emit {
  my $self = shift;
  my $line = shift;

  # Don't emit if we're just extracting prototypes
  return if $self->collect_prototypes_only;

  # For let-bound 'my' variables, replace (p-scalar-= $var ...) with
  # (p-my-= $var ...) to avoid p-scalar-='s (proclaim 'special) side-effect.
  # proclaim at runtime contaminates future compilations: the next time code
  # using the same name is compiled, the let creates a dynamic binding instead
  # of a lexical one, breaking closure capture.
  # p-my-= is a semantic macro (expands to box-set) that expresses intent for
  # other compiler backends reading the generated IR.
  if ($line && ($self->lex_home->{_let_bound_vars} || $self->{_sig_param_lexicals})) {
    my %lex = (%{$self->lex_home->{_let_bound_vars} // {}},
               %{$self->{_sig_param_lexicals} // {}});
    for my $var (keys %lex) {
      my $pat = quotemeta("(p-scalar-= $var");
      $line =~ s/$pat(?=[\s)])/(p-my-= $var/g;
    }
  }

  my $indent = "  " x $self->indent_level;
  my $section = $self->_sections->[$self->_cur_section];
  push @{$section->{$self->_cur_bucket}}, $indent . $line;
}


# (The parse_file/parse_code convenience class methods — v1's external
# two-pass transpile API — were deleted at E4.1 step 3: their last callers,
# 27 Pl/t files, were ported to Pl::Parser2 in s358 (#255), and parse()
# above now guards against full-emission use.)


# ============================================================
# Parse a subroutine prototype or signature string.
#
# Input: prototype string like "($x, $y = 10, @rest)" or "($$;$)"
# Returns: {
#   params     => [ { name => '$x', default_cl => undef },
#                   { name => '$y', default_cl => '10' },
#                   { name => '@rest', default_cl => undef } ],
#   min_params => 1,   # minimum required parameters
#   is_proto   => 0,   # 1 if old-style prototype, 0 if signature
# }
#
# This is a separate sub so it can be moved to its own module later.
# ============================================================
sub parse_prototype_or_signature {
  my $self      = shift;
  my $proto_str = shift;
  my $context   = shift;  # PPI context for parsing defaults (e.g., the sub statement)

  # Remove surrounding parens and whitespace
  $proto_str =~ s/^\s*\(\s*//;
  $proto_str =~ s/\s*\)\s*$//;

  return { params => [], min_params => 0, is_proto => 0 } if $proto_str eq '';

  # Old-style: ($$), (\@$), ($;$@).  New-style: ($x, $y), ($x = 10).
  my $is_proto = !proto_text_has_named_params($proto_str);

  if ($is_proto) {
    return $self->_parse_old_prototype($proto_str);
  } else {
    return $self->_parse_signature($proto_str, $context);
  }
}


# Parse old-style prototype like "$$", "\@$", "$;$$"
sub _parse_old_prototype {
  my $self      = shift;
  my $proto_str = shift;

  my @params;
  my $min_params = 0;
  my $in_optional = 0;
  my $param_idx = 0;  # Counter for unique parameter names

  # Split into characters, handling backslash escapes
  my $i = 0;
  while ($i < length($proto_str)) {
    my $char = substr($proto_str, $i, 1);

    if ($char eq ';') {
      # Semicolon marks start of optional parameters
      $in_optional = 1;
      $i++;
      next;
    }
    elsif ($char eq '\\') {
      # Reference type: \@, \$, \%, \*, or a set of them \[$@%]: ONE slot
      my $next = substr($proto_str, $i + 1) =~ /\A(\[[^\]]*\])/
               ? $1 : substr($proto_str, $i + 1, 1);
      my $name = '$_proto_arg' . $param_idx++;
      push @params, {
        name => $name,
        default_cl => undef,
        proto_type => "\\$next"  # Preserve original for auto-boxing
      };
      $min_params++ unless $in_optional;
      $i += 1 + length $next;
    }
    elsif ($char =~ /[\$\@\%\&\*_]/) {
      # Generate unique name with appropriate sigil
      my $sigil = ($char eq '@' || $char eq '%') ? $char : '$';
      my $name = $sigil . '_proto_arg' . $param_idx++;
      push @params, {
        name => $name,
        default_cl => undef,
        proto_type => $char  # Preserve original for special handling
      };
      $min_params++ unless $in_optional || $char eq '@' || $char eq '%';
      $i++;
    }
    else {
      # Skip unknown/whitespace
      $i++;
    }
  }

  # Check if prototype has & (block argument)
  my $has_block_arg = ($proto_str =~ /&/);

  return {
    params        => \@params,
    min_params    => $min_params,
    is_proto      => 1,
    has_block_arg => $has_block_arg,
    proto_string  => $proto_str,
  };
}


# Split a signature string into its parameters, PURELY TEXTUALLY: no CL is
# compiled and no environment state is touched.  Returns
#   [ { name => '$y', default_op => '=' | '//=' | '||=', default_expr => '10' }, ... ]
# with default_expr undef for a parameter that has no default.
#
# Two consumers share this: _parse_signature (named subs — compiles each
# default to CL) and _desugar_anon_signatures (anonymous subs — rewrites the
# signature back into Perl source).  Keeping the shape analysis here means the
# two agree on placeholder naming and on which `=`-variant a default uses.
# A signature's text may legally contain comments, newlines, spaced sigils
# (`$ #cmt \n a` is the parameter $a) and repeated commas (op/signatures.t
# t086/t087).  Normalize ONCE here, at the shared spec parser, so both the
# named and anon lowerings see clean text: PPI-tokenize (string literals in
# default expressions survive verbatim as single tokens), drop comments,
# collapse whitespace, and merge a parameter-position sigil onto its name
# (semantics-preserving anywhere: `$ y` IS $y).  Fast path: untouched unless
# a comment or a spaced sigil is present.
sub _normalize_signature_text {
  my ($self, $text) = @_;
  return $text unless $text =~ /#/ || $text =~ /[\$\@\%]\s/;
  my $doc = PPI::Document->new(\$text) or return $text;
  my $out = '';
  for my $tok ($doc->tokens) {
    next if $tok->isa('PPI::Token::Comment');
    if (!$tok->isa('PPI::Token::Whitespace')) { $out .= $tok->content }
    elsif ($out !~ / \z/)                     { $out .= ' ' }
  }
  $out =~ s/(^|,)\s*([\$\@\%])\s+(?=\w)/$1$2/g;
  return $out;
}

# True when a signature-default text contains, at paren/bracket depth 0 and
# outside quotes, a PARENLESS call to a known non-prototyped sub.  Such a
# call is a LIST OPERATOR: perl parses everything to its right — commas and
# all — as its argument list, so the "params" after it are really part of
# this default (`sub t017 ($p = t018 222, $a = 333)` has ONE param;
# op/signatures.t t017).  Old-style prototypes limit the call's arity at
# parse time, so those subs do not swallow.
my %SIG_DEFAULT_KEYWORDS = map { $_ => 1 }
  qw(do state my our local sub undef defined not and or xor eq ne lt gt
     le ge cmp x if unless while until for foreach return);
sub _sig_default_swallows {
  my ($self, $text) = @_;
  # Blank quoted spans and nested groups so only depth-0 unquoted barewords
  # are considered.
  my ($depth, $q, $masked) = (0, '', '');
  for my $c (split //, $text) {
    if ($q)               { $q = '' if $c eq $q; $masked .= ' '; next }
    if ($c =~ /["']/)     { $q = $c; $masked .= ' '; next }
    if ($c =~ /[\(\[\{]/) {
      # keep a depth-0 opener visible: `f(...)` must NOT read as parenless
      $masked .= $depth == 0 ? $c : ' ';
      $depth++;
      next;
    }
    if ($c =~ /[\)\]\}]/) { $depth--; $masked .= ' '; next }
    $masked .= $depth == 0 ? $c : ' ';
  }
  while ($masked =~ /(?<![\$\@\%&>:\w])([a-zA-Z_]\w*)\b(?!\s*(?:\(|=>|::))/g) {
    my $w = $1;
    next if $SIG_DEFAULT_KEYWORDS{$w};
    my $proto = $self->environment ? $self->environment->get_prototype($w)
                                   : undef;
    return 1 if $proto && !$proto->{is_proto};
  }
  return 0;
}

sub _signature_param_specs {
  my $self    = shift;
  my $sig_str = shift;

  $sig_str = $self->_normalize_signature_text($sig_str);

  my @specs;
  my $anon_counter = 0;

  my @segs = signature_parts($sig_str);
  pop @segs if @segs && $segs[-1] eq '';
  # Merge trailing segments into a default that ends in a parenless
  # list-op call (see _sig_default_swallows).
  for my $i (0 .. $#segs - 1) {
    if ($segs[$i] =~ m{(?://=|\|\|=|=)\s*(.+)$}s
        && $self->_sig_default_swallows($1)) {
      splice @segs, $i, scalar(@segs) - $i, join(', ', @segs[$i .. $#segs]);
      last;
    }
  }

  for my $param_str (@segs) {
    $param_str =~ s/^\s+//;
    $param_str =~ s/\s+$//;
    next if $param_str eq '';

    my ($name, $default_expr);
    my $default_op = '=';   # '=' | '//=' | '||=' — when the default applies

    if ($param_str =~ m{^([\$\@\%]\w+)\s*(//=|\|\|=|=)\s*(.+)$}s) {
      # Parameter with default: $x = 10, $x //= 10 (apply on absent/undef),
      # $x ||= 10 (apply on absent/false).  Perl 5.38+ allows //= and ||=.
      ($name, $default_op, $default_expr) = ($1, $2, $3);
    }
    elsif ($param_str =~ /^([\$\@\%]\w+)$/) {
      # Simple parameter: $x
      $name = $1;
    }
    elsif ($param_str =~ /^([\$\@\%])\s*=\s*(.*)$/s) {
      # Anonymous placeholder with default: ($ = undef), ($ =)
      # Still counts toward arity; bound to a throwaway name.
      $name = $1 . '_sig_anon' . (++$anon_counter);
      my $rhs = $2;
      $rhs =~ s/\s+$//;
      $default_expr = ($rhs eq '') ? 'undef' : $rhs;
    }
    elsif ($param_str =~ /^([\$\@\%])$/) {
      # Anonymous mandatory placeholder: ($a, $) — the bare $ is a required slot.
      $name = $1 . '_sig_anon' . (++$anon_counter);
    }
    else {
      # Unknown format, skip
      next;
    }

    push @specs, { name => $name, default_op => $default_op,
                   default_expr => $default_expr };
  }

  return \@specs;
}


# True iff every `(` in $str has a matching `)` (plain count, no string
# awareness — inputs are the short default-expression texts of a signature).
sub _paren_balanced {
  my ($str) = @_;
  my $depth = 0;
  for my $c (split //, $str) {
    $depth++ if $c eq '(';
    if ($c eq ')') { $depth--; return 0 if $depth < 0 }
  }
  return $depth == 0;
}

# Longest prefix of a `state $v = INIT` init text that belongs to the decl:
# stops before an unmatched `)` or `}` (a closer owned by an enclosing paren
# group or do-block, not by the init expression).
sub _init_prefix {
  my ($str) = @_;
  my $depth = 0;
  my $i = 0;
  for my $c (split //, $str) {
    if    ($c eq '(' || $c eq '{') { $depth++ }
    elsif ($c eq ')' || $c eq '}') { last if $depth == 0; $depth-- }
    $i++;
  }
  return substr($str, 0, $i);
}

# Parse new-style signature like "$x, $y = 10, @rest"
sub _parse_signature {
  my $self      = shift;
  my $sig_str   = shift;
  my $context   = shift;

  my @params;
  my $min_params = 0;
  my $seen_optional = 0;

  for my $spec (@{ $self->_signature_param_specs($sig_str) }) {
    my $name         = $spec->{name};
    my $default_op   = $spec->{default_op};
    my $default_expr = $spec->{default_expr};
    $seen_optional = 1 if defined $default_expr;

    # A `local $G = RHS` default localises $G for the sub's dynamic extent (and
    # the param's value is RHS).  PExpr would drop the `local` in expression
    # position (clobbering $G permanently), so peel it off here: compile only the
    # RHS as the default value and record the localised var for a body wrapper.
    # See docs/variable-declarations-spec.md §4.2.
    my $local_var;
    if (defined $default_expr
        && $default_expr =~ /^\s*\(?\s*local\s+(\$\w+)\s*=\s*(.+?)\s*\)?\s*$/s) {
      $local_var    = $1;
      $default_expr = $2;
    }

    # `our $VAR` inside a default declares a package global.  PExpr drops the
    # `our` keyword in expression position (so `(our $k)++` compiles to
    # `(p-post++ $k)`), but without an explicit declaration $VAR is never
    # defvar'd → unbound at runtime.  Register + emit the defvar here, mirroring
    # _process_our_declaration; the default expression keeps referencing $VAR.
    # See docs/variable-declarations-spec.md §4.3.
    if (defined $default_expr && $default_expr =~ /\bour\b/) {
      my $pkg = $self->environment->current_package;
      while ($default_expr =~ /\bour\s+([\$\@\%]\w+)/g) {
        my $ovar  = $1;
        my $sigil = substr($ovar, 0, 1);
        my $init  = $sigil eq '$' ? '(make-p-box nil)'
                  : $sigil eq '@' ? '(make-array 0 :adjustable t :fill-pointer 0)'
                  :                 '(make-hash-table :test #\'equal)';
        $self->environment->add_our_variable($pkg, $ovar);
        $self->_with_bucket('declarations', sub {
          $self->_emit("(p-eval-always " . global_decl_form("$ovar", "$init") . ")");
        });
      }
    }

    # `state $v = INIT` inside a default runs its init ONCE (the first call
    # that hits the default) and evaluates to $v's current value thereafter
    # (op/signatures.t t126/t127).  The statement-level state machinery never
    # sees a default expression, so peel the decls here: each becomes a
    # defvar'd per-sub cell + __init flag box, the decl in the source is
    # replaced by the plain variable (renamed to the cell for the extent of
    # the compile), and a once-guard per init is hoisted in front of the
    # compiled default.  The flag is a p-box tested with Perl truthiness
    # (p-!) — the forward-decl scans declare every name they see in emitted
    # text as `(make-p-box nil)`, and this way that declaration is correct
    # (v2 declares expression-position state cells the same way).  Cell
    # names are DETERMINISTIC (pkg + sub name): a signatured sub is parsed
    # twice — call-site registration and the v1 definition lowering — and
    # both parses must agree on the cell.  Scalar state only; the cell is
    # not visible to the sub body (nothing in the suite references it there).
    my $default_src = $default_expr;
    my (%sig_state_renames, @sig_state_inits);
    if (defined $default_src && $default_src =~ /\bstate\s+\$\w/) {
      my $sub_name = ($context && eval { $context->isa('PPI::Statement::Sub') })
                   ? ($context->name // '') : '';
      my $pkg = $self->environment->current_package // 'main';
      # `(state $v = ...)` whole-default: strip the balanced outer parens so
      # the init capture below never swallows the closing one.
      if ($default_src =~ /^\s*\((.*)\)\s*$/s
          && _paren_balanced($1)) {
        $default_src = $1;
      }
      $default_src =~ s{\bstate\s+(\$\w+)(?:\s*=\s*([^;]*))?}{
        my ($sv, $init) = ($1, $2);
        my $tail = '';
        if (defined $init) {
          # Keep only the part of INIT belonging to the decl: stop at an
          # unmatched paren/brace closer — the decl may sit inside a paren
          # group or a do-block whose closer is not ours to consume.
          my $keep = _init_prefix($init);
          $tail = substr($init, length $keep);
          $init = $keep;
          $init =~ s/\s+$//;
          push @sig_state_inits, [$sv, $init] if $init ne '';
        }
        if (!$sig_state_renames{$sv}) {
          (my $bare = $sv) =~ s/^\$//;
          (my $slug = "${pkg}_${sub_name}") =~ s/[^a-zA-Z0-9]/_/g;
          $slug .= '_' . ++$state_var_counter if $sub_name eq '';
          my $cell = "\$${bare}__state_sig__${slug}";
          $sig_state_renames{$sv} = $cell;
          # v1's forward-decl scan reads perl SOURCE, so it never sees these
          # generated names — declare them here.  Under v2 its text scan also
          # declares them; the duplicate defvars are identical no-ops.
          $self->_with_bucket('declarations', sub {
            $self->_emit(global_decl_form("$cell", "(make-p-box nil)"));
            $self->_emit(global_decl_form("${cell}__init", "(make-p-box nil)"));
          });
        }
        # Substitute the cell name directly: the decl statement's value is
        # the variable itself, and this keeps it correct even on paths that
        # skip the rename lookup (lone-symbol statement in a do-block).
        $sig_state_renames{$sv} . $tail;
      }ge;
    }

    my $default_cl = undef;
    if (defined $default_src) {
      # Compile the default expression to CL
      if (%sig_state_renames) {
        my $saved = $self->environment->state_var_renames // {};
        $self->environment->state_var_renames({ %$saved, %sig_state_renames });
        my @guards;
        for my $st (@sig_state_inits) {
          my ($sv, $init_src) = @$st;
          my $cell    = $sig_state_renames{$sv};
          my $init_cl = $self->_compile_default_expr($init_src, $context);
          next unless defined $init_cl;
          push @guards, "(p-if (p-! ${cell}__init) "
                      . "(progn (box-set $cell $init_cl) "
                      . "(p-scalar-= ${cell}__init 1)))";
        }
        my $rest_cl = $self->_compile_default_expr($default_src, $context);
        $self->environment->state_var_renames($saved);
        if (defined $rest_cl) {
          $default_cl = @guards
            ? '(progn ' . join(' ', @guards) . " $rest_cl)"
            : $rest_cl;
        }
      }
      else {
        $default_cl = $self->_compile_default_expr($default_src, $context);
      }
    }

    push @params, {
      name       => $name,
      default_cl => $default_cl,
      default_op => $default_op,
      local_var  => $local_var,
    };

    # Count mandatory params (before any optional, and not slurpy)
    if (!$seen_optional && !defined $default_expr && $name !~ /^[\@\%]/) {
      $min_params++;
    }
  }

  return {
    params     => \@params,
    min_params => $min_params,
    is_proto   => 0,
  };
}


# THE top-level split of a signature's text (without its parentheses) into its
# comma-separated PARTS, in order: the one reader every textual signature
# question asks (_signature_param_specs here, Parser2::_signature_parts for the
# scope passes and the binder).  A DEFAULT is an expression, so where it ends is
# the tokenizer's answer: the rest of the text is read as the right side of an
# assignment (fragment_doc) and the first comma OPERATOR outside every bracket
# ends it -- a comma or a bracket inside a quote, a `q(...)` or a pattern is
# inside ONE token (#7540).  The head (sigil, name, default operator) is matched
# as text: PPI reads the placeholder `$,` or `$=` as a punctuation variable.
my %SIG_PARTS;
sub signature_parts {
  my ($text) = @_;
  return @{ $SIG_PARTS{$text} //= [_signature_parts_read($text)] };
}

sub _signature_parts_read {
  my ($text) = @_;
  my @parts;
  my $from = 0;
  my $sp   = qr/(?:\s|#[^\n]*(?:\n|\z))*/;                 # blanks, comments
  while (1) {
    pos($text) = $from;
    my $at = $from;
    if ($text =~ m{\G$sp[\$\@\%]$sp\w*$sp(//=|\|\|=|=|(?=,|\z))}gc) { $at = pos($text) }
    my $end = $at + _signature_default_length(substr($text, $at));
    push @parts, substr($text, $from, $end - $from);
    return @parts if $end >= length $text;
    $from = $end + 1;
  }
}

# How many characters of $rest (the text behind a default operator; an argument
# of the default's list operator, `$p = f 1, ','`) belong to this part: up to
# the first comma operator at bracket depth 0, or all.
sub _signature_default_length {
  my ($rest) = @_;
  my $c = index($rest, ',');
  return length $rest if $c < 0;
  # No quote, bracket or pattern can open before the first comma.
  return $c if substr($rest, 0, $c) =~ /\A\s*(?:-?[0-9.]+|\$\w+|undef)?\s*\z/;
  my $lead = 'my $pcl_sig =';
  my $doc  = fragment_doc($lead . $rest)
    or die "PCL internal: cannot tokenize the signature default `$rest`\n";
  my ($depth, $len) = (0, 0);
  for my $t ($doc->tokens) {
    my $s = $t->content;
    if ($t->isa('PPI::Token::Structure')) {
      $depth++ if $s =~ /\A[\(\[\{]\z/;
      $depth-- if $s =~ /\A[\)\]\}]\z/;
    }
    last if $depth == 0 && $s eq ',' && $t->isa('PPI::Token::Operator');
    $len += length $s;
  }
  return $len - length $lead;
}


# Compile a default expression to CL
sub _compile_default_expr {
  my $self    = shift;
  my $expr    = shift;
  my $context = shift;

  my $result;
  eval {
    my $doc = fragment_doc($expr);
    my @stmts = $doc->children;
    return undef unless @stmts;

    my @parts = grep {
      ref($_) ne 'PPI::Token::Whitespace'
    } $stmts[0]->children;

    return undef unless @parts;

    my $expr_o = $self->_expr_parser(\@parts, $doc);

    my $node_id = $expr_o->parse_expr_to_tree(\@parts);

    # A scalar parameter's default is the RHS of a SCALAR assignment
    # (`$n = DEFAULT`, perl's pp_argdefelem): SCALAR context, annotated over
    # the whole tree exactly as `my $n = DEFAULT`'s RHS is -- a call runs in
    # scalar context, `() = LIST` answers its count (#4782).  The store that
    # turns an array into its count is the binding's (p-box-init, below).
    # A `state $v = INIT` init inside a default is a scalar assignment's RHS
    # too, so the one rule serves both callers.
    $expr_o->annotate_contexts($node_id, SCALAR_CTX);

    my $gen = $self->_expr_generator($expr_o);

    $result = $gen->generate($node_id);
  };

  if ($@) {
    die $@ if $@ =~ /^PCL:/;
    warn "Failed to compile default expression '$expr': $@";
    return undef;
  }

  return $result;
}


# The section-head declaration of a named sub (`(p-declare-sub NAME)`), as a
# CLForm list.  A sub the file DEFINES carries :body, which makes the runtime
# RESERVE the name there, before any form that calls it is read -- a call
# written above the definition then reads the package's own symbol, not an
# inherited :pcl function of the same name (#3405: `package E; sub a {
# explain() } sub explain {...}`).  A QUALIFIED name (`sub E::explain` written
# in another package) also carries its qualifier as a keyword, read with the
# same readtable as the name's own prefix, because the reservation happens in
# that package, not the section's.  ONE spelling for the three emitters (rule
# 11): this v1 path and Pl::Parser2's two.
sub declare_sub_form {
  my ($name, $has_body) = @_;
  # A bodyless `sub NAME;` is perl's forward declaration: a stash entry with
  # no body (`:forward`, #4561), never the bare pre-declaration stub.
  return ['p-declare-sub', $name, ':forward'] unless $has_body;
  return ['p-declare-sub', $name, ':body', ":$1"]
    if $name =~ /^(.+)::([^:|]+|\|[^|]*\|)\z/s;
  return ['p-declare-sub', $name, ':body'];
}

# The section-head STUB of a bodyless `sub NAME;` (#4583): the name resolves
# from the section's start, but it is not in the stash yet -- perl creates
# the stub CV where the compiler reaches the declaration, so the `:forward`
# form (declare_sub_form with no body) goes at that position in the
# source-ordered compile stream, after any BEGIN / `use` written above it.
sub predeclare_sub_form {
  my ($name) = @_;
  return ['p-declare-sub', $name];
}

1;
