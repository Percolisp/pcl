# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

package Pl::Environment;

use v5.20;
use strict;
use warnings;

use Moo;
use Scalar::Util ();

=head1 NAME

Pl::Environment - Environment information for Perl expression parser

=head1 SYNOPSIS

    use Pl::Environment;
    
    my $env = Pl::Environment->new(
        prototypes => { my_func => '$$' },
    );

    my $proto = $env->get_prototype('my_func');

=head1 DESCRIPTION

Pl::Environment provides information about the Perl environment that affects
expression parsing. This includes:

- Subroutine prototypes
- Bareword filehandles
- Lvalue subroutines

The environment is INPUT to the parser - it does not manage scope or track
declarations. That's the job of a statement parser (future work).

=cut

=head1 ATTRIBUTES

=head2 prototypes

Hash reference mapping subroutine names to their signature info.

    prototypes => {
        my_func => {
            params     => [ { name => '$x', default_cl => undef },
                            { name => '$y', default_cl => '10' } ],
            min_params => 1,
            is_proto   => 0,
        }
    }

Signature info includes:
- params: Array of parameter hashes with name and optional default_cl (compiled CL)
- min_params: Minimum number of required arguments
- is_proto: True if old-style prototype ($$), false if new-style signature ($x, $y)

=cut

has prototypes => (
    is => 'rw',
    default => sub { _builtin_prototypes() },
);

# The SAME entries, keyed by the DECLARING package: { bare => { pkg => info } }.
# `prototypes` above is one flat bare-name table, so two packages declaring the
# same sub name with different prototypes collide and the LAST registration
# wins for every call site (task #421: a silent wrong in one declaration order,
# a DROP in the other).  This table is consulted ONLY when a bare name has more
# than one declaring package — with 0 or 1 the flat table IS that entry, so
# every non-colliding program takes exactly the path it took before.
has pkg_prototypes => (
    is => 'rw',
    default => sub { {} },
);

# THE PARSE CLOCK and the REGISTRATION SITE (task #2871).  perl applies a
# prototype only to calls it parses AFTER the declaration that carries it
# (perlsub: "called too early to check prototype"); the tables above are
# filled for the whole file before anything is lowered, so every record
# carries the SITE of the statement that introduced it (`at`, a
# TokenUtils::decl_site: { doc, pos => [line, col] }) and the lookup compares
# it with `parse_site`, the site of the statement being lowered (Parser2
# publishes it on the same clock as the strict-refs fact).  `reg_site` is the
# site a registration takes when its caller passes none: a `use` statement's
# handler sets it (`local`), so a module's imports and a `use constant` are
# positioned AT that `use`.  Unset = position unknown = the whole-file
# answer, never "below".  ir-spec §5.
has parse_site => (is => 'rw');
has reg_site   => (is => 'rw');
# #2610 (s513d; default since s514d): the detector table -- set by Parser2 for every non-eval unit;
# _proto_entry records every call-site answer into it (_detect_note).
has detect_calls => (is => 'rw');

# Names in the module's @EXPORT/@EXPORT_OK (set only on the throwaway env a
# _extract_module_prototypes parse fills in).  Sub EXISTENCE is parse data:
# a bareword before a comma is a call only for a KNOWN sub, so the caller's
# merge imports exported plain subs even when they carry no prototype.
# What a `use` of this module imports by NAME (Parser::module_import_sets):
# '' => @EXPORT, ':tag' => %EXPORT_TAGS{tag}.  Read by the builtin-override
# recorder, so a `use M;` with no list displaces the weak builtins M exports
# by default, as perl's import does (task #2873).
has import_sets => (
    is => 'rw',
    default => sub { {} },
);

# What a `use` of this module DOES to the importing scope beyond names, read
# off its `import` sub (Parser::module_import_effects): `features` => the
# feature names it enables (`feature->import(...)`, #2872), `constant` =>
# { integer|float|binary => CLASS } for an `overload::constant KIND => sub {
# CLASS->new(...) }` handler (#2874).  Lexical facts: the reader scopes them
# by the `use` statement's position.
has import_effects => (
    is => 'rw',
    default => sub { {} },
);

has export_names => (
    is => 'rw',
    default => sub { {} },
);

# Built-in function prototypes for functions that take bareword filehandles.
# The '*' prototype means "accepts bareword as filehandle".
# NOTE: We don't set min_params here - that's handled by Config.pm's known_no_of_params.
# These prototypes only provide the '*' type info for post-processing bareword filehandles.
sub _builtin_prototypes {
    return {
        # File I/O - these take filehandle as first arg
        'open'      => { params => [{proto_type => '*'}], is_proto => 1 },
        'close'     => { params => [{proto_type => '*'}], is_proto => 1 },
        'binmode'   => { params => [{proto_type => '*'}], is_proto => 1 },
        'eof'       => { params => [{proto_type => '*'}], is_proto => 1 },
        'tell'      => { params => [{proto_type => '*'}], is_proto => 1 },
        'seek'      => { params => [{proto_type => '*'}], is_proto => 1 },
        'truncate'  => { params => [{proto_type => '*'}], is_proto => 1 },
        'flock'     => { params => [{proto_type => '*'}], is_proto => 1 },
        'read'      => { params => [{proto_type => '*'}], is_proto => 1 },
        'sysread'   => { params => [{proto_type => '*'}], is_proto => 1 },
        'syswrite'  => { params => [{proto_type => '*'}], is_proto => 1 },
        'sysseek'   => { params => [{proto_type => '*'}], is_proto => 1 },
        'fileno'    => { params => [{proto_type => '*'}], is_proto => 1 },
        'getc'      => { params => [{proto_type => '*'}], is_proto => 1 },
        # `expr_slot`: this builtin's bareword slot is an EXPRESSION, so perl
        # CALLS a declared sub there — `sub SPATH {"/etc/passwd"} stat SPATH`
        # is 13 elements, while `sub FILE1 () {42} tell FILE1` is -1, the
        # unopened handle NAMED "42".  Probed 5.40.3 with the warning text as
        # the discriminator (task #1044; the three-rule model is in that task
        # and in docs/ir-spec.md §10c).  `stat` and `lstat` are the only two
        # here; the 26 filetests obey the same rule but are OPERATORS, so
        # PExpr's `_expr_slot_bareword_operand` answers for them.
        'stat'      => { params => [{proto_type => '*'}], is_proto => 1,
                         expr_slot => 1 },
        'lstat'     => { params => [{proto_type => '*'}], is_proto => 1,
                         expr_slot => 1 },
        # Directory operations
        'opendir'   => { params => [{proto_type => '*'}], is_proto => 1 },
        'readdir'   => { params => [{proto_type => '*'}], is_proto => 1 },
        'closedir'  => { params => [{proto_type => '*'}], is_proto => 1 },
        'rewinddir' => { params => [{proto_type => '*'}], is_proto => 1 },
        'seekdir'   => { params => [{proto_type => '*'}], is_proto => 1 },
        'telldir'   => { params => [{proto_type => '*'}], is_proto => 1 },
        # Note: print/say/printf are NOT included here - they have special handling
        # in PExpr.pm that deals with their complex filehandle detection logic.
    };
}

=head2 filehandles

Hash reference of bareword filehandles.

    filehandles => { STDIN => 1, STDOUT => 1, FH => 1 }

Used to distinguish barewords in print statements:

    print FH "data";    # FH is filehandle
    print foo "data";   # foo is function

=cut

has filehandles => (
    is => 'rw',
    coerce => sub {
        my $fh = shift // {};
        return { STDIN => 1, STDOUT => 1, STDERR => 1, DATA => 1, ARGV => 1, %$fh };
    },
    default => sub { { STDIN => 1, STDOUT => 1, STDERR => 1, DATA => 1, ARGV => 1 } },
);

=head2 filehandle_scope

Tracks scope level for each filehandle. Standard filehandles are at scope 0.
When pop_scope() is called, filehandles added at that scope level are removed.

=cut

has filehandle_scope => (
    is => 'rw',
    default => sub { { STDIN => 0, STDOUT => 0, STDERR => 0, DATA => 0, ARGV => 0 } },
);

=head2 scope_level

Current scope nesting level. Starts at 0.

=cut

has scope_level => (
    is => 'rw',
    default => 0,
);

=head2 scope_stack

Array of scope frames for tracking pragmas and variable declarations.
Each frame is { pragmas => {}, declared_vars => {} }.
Pragmas are inherited from parent on push_scope; declared_vars start fresh.

=cut

has scope_stack => (
    is => 'rw',
    default => sub { [{ pragmas => {}, declared_vars => {} }] },
);

=head2 undeclared_vars

Accumulates variables that need file-level defvar (referenced but not
declared in any enclosing scope). Built during code generation.

=cut

has undeclared_vars => (
    is => 'rw',
    default => sub { {} },
);

=head2 caret_globals

Accumulates unknown C<${^NAME}> caret variables encountered during code
generation. Perl treats any C<${^NAME}> not given special meaning as an
ordinary (main-forced) global scalar: undef until assigned, autovivifying.
Each one needs a file-level defvar so CL reads/increments it as a box rather
than crashing. Keyed on the pipe-quoted CL symbol (e.g. C<|${^MPE}|>).

=cut

has caret_globals => (
    is => 'rw',
    default => sub { {} },
);

=head2 expression_our_vars

Accumulates C<our $var> declarations encountered in EXPRESSION context (e.g.
C<\our $referent>, C<bless \our $x>, C<use constant K =E<gt> \our $v>) rather
than as a top-level statement. A statement-level C<our> emits its defvar via
C<_process_our_declaration>, but an embedded C<our> is otherwise reduced to a
bare variable reference, leaving the package global undeclared (it is referenced
inside a generated sub body, so the file-scope forward-declaration scan misses
it). Keyed on the CL symbol (e.g. C<$referent> or C<|Foo|::$x>) → sigil, so the
forward-declaration pass can emit one idempotent file-level defvar each.

=cut

has expression_our_vars => (
    is => 'rw',
    default => sub { {} },
);

=head2 punct_globals

Accumulates punctuation-named C<#> globals (C<$#>, C<@#>, C<%#>) emitted during
code generation.  These arise from the removed C<$#> magic taking a subscript:
Perl parses C<$#[0]> as element 0 of C<@#> and C<$#{k}> as a slice of C<@#>
(verified vs perl: C<@{"#"}=(10,20,30); $#[0]==10>).  Their names are not word
characters, so the file-scope forward-declaration scan misses them; codegen
registers each one here so the forward-declaration pass can emit one file-level
defvar (matching the sigil's container).  An undeclared Perl global reads as
empty/undef, so this avoids an unbound-symbol crash.  Keyed on the CL symbol
(e.g. C<@#>) so duplicates collapse.

=cut

has punct_globals => (
    is => 'rw',
    default => sub { {} },
);

=head2 in_subroutine

Counter tracking subroutine nesting depth. 0 = top level, >0 = inside sub.
Used to determine whether shift/pop should default to @_ or @ARGV.

=cut

has in_subroutine => (
    is => 'rw',
    default => 0,
);

=head2 wa_void_active

Set to 1 while emitting statements inside a sub-body void regime: the body is
wrapped in a single C<(let ((*wantarray* :void)) ...)>, so the ambient
C<*wantarray*> is already C<:void>.  Both the Parser's per-statement wrap site
and ExprToCL's per-call context wrap read this to SKIP a redundant C<:void>
binding (binding C<:void> to C<:void> is a no-op).  Cleared at do/eval/map/grep/
sort boundaries (whose macros rebind C<*wantarray*>, so the ambient is no longer
C<:void> there).

=cut

has wa_void_active => (
    is      => 'rw',
    default => 0,
);

=head2 tail_position

Set to 1 when the current expression is in tail position (last expression of a
sub body, or direct value of a return statement).  gen_funcall reads this to
suppress the *wantarray* binding, allowing context to propagate from the caller.

=cut

has tail_position => (
    is      => 'rw',
    default => 0,
);

=head2 tail_wants_list

Set to 1 while processing the tail (last) statement of a block whose value is
consumed in LIST context — currently a C<map { ... }> block, which Perl
evaluates in list context.  A bare expression statement at tail position
normally compiles in VOID_CTX; when this flag is set it compiles in LIST_CTX
instead, so e.g. C<map { 1..$_ }> treats C<..> as the range operator (not the
flip-flop, which is what scalar/boolean context would select).

=cut

has tail_wants_list => (
    is      => 'rw',
    default => 0,
);

=head2 lvalue_subs

Hash reference of subroutines declared with :lvalue attribute.

    lvalue_subs => { get_value => 1 }

Lvalue subs can appear on the left side of assignment:

    get_value() = 42;

=cut

has lvalue_subs => (
    is => 'rw',
    default => sub { {} },
);

=head2 dyn_exit_subs

Hash-set of the NAMED subs of this compilation unit that MAY perform a
dynamic loop exit (task #1022 half (b)): the fixpoint over the unit's call
graph from the subs that contain a marked bare C<last>/C<next>/C<redo> site.
Computed once per document by C<Pl::Parser2::_mark_dynamic_loop_exits>, and
read by BOTH loop-lowering seams — Parser2's compound loops and Parser.pm's
C<for>/C<while> statement modifiers — to decide whether a loop needs a
dynamic-exit frame.  Empty for a unit with no such site, which is almost
every unit, and that is what makes the frame free.

=cut

has dyn_exit_subs => (
    is => 'rw',
    default => sub { {} },
);

=head2 package_stack

Array reference representing the current package scope stack.
The default is ['main']. When entering a package block, push the
new package name. When leaving, pop back to the previous package.

    package MyClass { ... }  # push 'MyClass', then pop after block

=cut

has package_stack => (
    is => 'rw',
    default => sub { ['main'] },
);

=head2 reader_package

The package the CL READER reads the current section's emitted text in -- the
section's `in-package` (Parser2 sets it per section; an eval string's root
package in eval mode).  It differs from C<current_package> after a run-time
`package X;` inside a block or an eval string's region: `in-package` is
READ-time per top-level form, so a name the emitter writes UNQUALIFIED is
interned in this package, not in X (task #4085: a bareword filehandle).
Undef = the same as C<current_package>.

=cut

has reader_package => (
    is => 'rw',
);

=head2 must_spell_package($pkg)

Must a name of the CURRENT package $pkg be spelled with its package?  A name
of main is spelled bare where main IS the reader's package, and
C<main::pl-f> after a C<package main;> lowered in place under another
section: in an eval text run from package AH, whose unit is read in AH
(#7243), in a sub body or an C<if> block of AH in a file.  Any other package
is always spelled.  ONE predicate for the call, the definition and the C<our>
alias of a name.

=cut

sub must_spell_package {
    my ($self, $pkg) = @_;
    return $pkg ne 'main' || ($self->reader_package // 'main') ne 'main' ? 1 : 0;
}

=head2 known_packages

Hash reference of all declared package/class names.

    known_packages => { Counter => 1, Point => 1 }

Used to distinguish class names from function calls in method calls:

    Counter->new();  # Counter is a known package, use as class name

=cut

has known_packages => (
    is => 'rw',
    default => sub { {} },
);

=head2 referenced_packages

Hash of package names referenced in code (e.g., from Foo::bar() calls).
Used to pre-declare packages that might not be defined until runtime.

=cut

has referenced_packages => (
    is => 'rw',
    default => sub { {} },
);

=head2 our_variables

Hash of package variables declared with 'our'.
Keys are "Package::$varname", values are 1.

    our_variables => { 'Counter::$count' => 1 }

=cut

has our_variables => (
    is => 'rw',
    default => sub { {} },
);

=head2 overridden_builtins

Core builtins a package has displaced with C<use subs>.
Keys are "Package::name", values are the C<[line, column]> of the earliest
declaration.

    overridden_builtins => { 'o::readpipe' => [12, 5] }

perl only lets a compile-time PREDECLARATION (C<use subs>, or an import) take
a builtin's name; a plain C<sub readpipe {...}> in the package does NOT
override (probed s451z, task #703).  The effect is PACKAGE-scoped, not
lexical: C<package Other;> in the same file stops seeing it and re-entering
the declaring package brings it back.

=cut

has overridden_builtins => (
    is => 'rw',
    default => sub { {} },
);

=head2 global_builtin_overrides

Core builtins displaced for EVERY package by a compile-time assignment to
C<*CORE::GLOBAL::NAME> (task #1870).  Keys are the bare builtin name, values
the C<[line, column]> of the earliest assignment — the same position rule the
package-scoped registry uses, because perl decides both at each use site's
parse.

    global_builtin_overrides => { time => [22, 9] }

The sub lives in the C<CORE::GLOBAL> package, so the call must be emitted
QUALIFIED there; a package-scoped override of the same name wins over it
(perl looks in the current package first — probed 5.40.3).

=cut

has global_builtin_overrides => (
    is => 'rw',
    default => sub { {} },
);

=head2 isa_declarations

Hash of @ISA declarations per package.
Keys are package names, values are arrayrefs of parent package names.

    isa_declarations => { 'Child' => ['Parent1', 'Parent2'] }

=cut

has isa_declarations => (
    is => 'rw',
    default => sub { {} },
);

=head2 declared_subs

Array of subs declared in this file, with their package names.
Each entry is { name => 'subname', package => 'PackageName' }.
Used to emit forward declarations so top-level code can call subs
defined later in the file.

=cut

has declared_subs => (
    is => 'rw',
    default => sub { [] },
);

=head2 source_file

The source filename being parsed. Used for __FILE__ token expansion.
Defaults to '-' (stdin) if not set.

=cut

has source_file => (
    is => 'rw',
    default => '-',
);

=head2 src_location($node)

THE SOURCE LOCATION OF A NODE AS PERL REPORTS IT (s539d, task #233 item 4):
C<($file, $line)> after any C<# line N "FILE"> directive above the node --
what C<__FILE__>, C<__LINE__>, a die/warn's C<at FILE line N.> and the
C<line-track> registers all say.  PPI applies perlsyn's directive rule while
it indexes locations (C<PPI::Document::_logical_line_and_file>); a directive
without a file keeps the file.  With no directive, C<$file> is
C<source_file>.  A node PPI cannot locate (a fragment re-parse) answers line
0, as C<line_number> did.  C<$file> is the raw name: a caller embedding it in
a Lisp string escapes it.

=cut

sub src_location {
    my ($self, $node) = @_;
    my $file = $self->source_file || q{-};
    my $loc  = (ref $node && $node->can('location')) ? eval { $node->location } : undef;
    return ($file, 0) unless ref $loc eq 'ARRAY';
    # The logical file is the document's own name until a directive names
    # another; PCL hands PPI a string, so that default is undef.
    my $doc_file = eval { my $d = $node->top; $d->can('filename') ? $d->filename : undef };
    $file = $loc->[4] if defined $loc->[4] && !(defined $doc_file && $loc->[4] eq $doc_file);
    return ($file, $loc->[3] // 0);
}

has state_var_renames => (
    is      => 'rw',
    default => sub { {} },
);

=head1 METHODS

=head2 get_prototype($name)

Returns the signature info hash for a subroutine, or undef if not found.

    my $sig_info = $env->get_prototype('my_func');
    # Returns: { params => [...], min_params => N, is_proto => 0/1 }

=cut

sub get_prototype {
    my $self = shift;
    my $name = shift;

    return $self->_proto_entry($name);
}

# The record as REGISTERED, whatever the parse clock says: for the consumers
# that ask about a DEFINITION (its own `:prototype` record, "was this name
# already declared?" at registration, a module merge's local-wins check) --
# never about a call site (task #2871).
sub raw_prototype {
    my ($self, $name) = @_;
    return $self->_proto_entry($name, 1);
}

# THE one prototype lookup (task #421).  A qualified spelling names its own
# package; an unqualified one is resolved in the CURRENT package, which is
# what perl resolves it in.  The per-package table is consulted only when the
# bare name actually has competing declarations — otherwise the flat table is
# that same entry, and this stays a pure no-op.  When the current package has
# no declaration of its own the flat table answers, because that is how an
# IMPORTED sub's prototype reaches a call site (imports are recorded under the
# exporting module's name, or under no package at all).
sub _proto_entry {
    my ($self, $name, $raw) = @_;
    my $rec = $self->_proto_record($name);
    return $rec if $raw;
    # Above an IMPORT of a builtin's name the builtin's own seed row answers
    # (its `*` filehandle slot) -- the import replaced that row in the table.
    my $ans = (ref($rec) ne 'HASH' || !$rec->{at}) ? $rec
            : (_proto_at_site($rec, $self->parse_site)
               // $Pl::Environment::BUILTIN_SEED->{ _bare_sub_name($name) });
    $self->_detect_note($name, $ans) if $self->{detect_calls};
    return $ans;
}

# THE DETECTOR'S TABLE (task #2610: an instrument in s513d, recorded for
# every program and module unit since s514d).  Every call-site question a parse asks of the prototype
# table goes through _proto_entry, so its answers ARE the compiler's parse
# decisions about bareword calls: record each one as (package, name, the
# statement's line) -> the KIND of call the answer makes.  The closed set:
#   builtin      the name is a perl keyword and nothing displaced it here;
#   proto:TEXT   a prototype (TEXT may be empty: a `()` term);
#   list-call    a known sub with no prototype (a plain list operator);
#   unknown      no record, and the parse made the word a TERM (a string, an
#                image-asked bareword, a call with no argument);
#   unknown-args no record, and the parse then GAVE the word arguments (a
#                list-operator call by shape: `Y + 1, "\n"` is Y(+1, "\n")) --
#                written over `unknown` by detect_note_args, where PExpr builds
#                that call (#4793: the lookup's answer alone could not tell
#                the harmless term from the call perl never makes to a `()`
#                sub).
# Parser2 emits the table into the unit (p-detect-table); the runtime compares
# it with what BEGIN-time code installs (cl/pcl-runtime.lisp %p-detect-check).
# A question asked with no published parse site (a registration-time look)
# has no position and is not a call site: not recorded.
sub _detect_note {
    my ($self, $name, $ans) = @_;
    my ($key, $pkg, $bare, $site) = $self->_detect_key($name) or return;
    my $kind = detect_kind($self, $bare, $ans);
    # #3206: where an import / `use subs` / CORE::GLOBAL override of the
    # builtin is in force, the emission calls the override (ExprToCL's
    # funcall arm and PExpr's `<*.c>` term ask builtin_override_target, the
    # same registry asked here), so the site is a call of a sub the compiler
    # holds no prototype for -- never "builtin".  A module's declared
    # prototype answers before this (its record replaces the seed row).
    $kind = 'list-call'
      if $kind eq 'builtin'
      && defined $self->builtin_override_target($pkg, $bare, @{ $site->{pos} }[0, 1]);
    $self->detect_calls->{$key} //= $kind;
    return;
}

# The table key of a call site of NAME at the statement being parsed --
# (package, bare name, the statement's line) -- with the parts and the site,
# or the empty list when no parse site is published (not a call site) or the
# name has no bare part.  The ONE key both writers use.
sub _detect_key {
    my ($self, $name) = @_;
    my $site = $self->parse_site or return;
    my $line = $site->{pos} ? $site->{pos}[0] : undef;
    return if !defined $line;
    my ($pkg, $bare) = (defined $name && $name =~ /\A(.+)::([^:]+)\z/)
                     ? ($1, $2) : ($self->current_package // 'main', $name);
    return if !defined $bare || $bare eq '';
    return ("$pkg\0$bare\0$line", $pkg, $bare, $site);
}

# The parse GAVE an unknown word ARGUMENTS at the statement being parsed
# (PExpr::handle_subcalls, where it builds that call): the site's `unknown`
# becomes `unknown-args` (see the closed set above).  Any other kind stands --
# a recorded answer that was not `unknown` came from a record, and its call
# was parsed against it.
sub detect_note_args {
    my ($self, $name) = @_;
    return if !$self->{detect_calls};
    my ($key) = $self->_detect_key($name) or return;
    my $calls = $self->detect_calls;
    $calls->{$key} = 'unknown-args'
      if defined $calls->{$key} && $calls->{$key} eq 'unknown';
    return;
}

# The KIND a prototype answer makes of a call (see _detect_note).  A record
# with neither shape is a missing case and dies naming it (rule 12).
sub detect_kind {
    my ($self, $bare, $ans) = @_;
    if (ref($ans) ne 'HASH') {
        return Pl::PExpr::Config::is_call_head_keyword($bare) ? 'builtin' : 'unknown';
    }
    return 'builtin' if $self->is_builtin_seed_record($bare, $ans);
    return 'proto:' . ($ans->{proto_string} // '') if $ans->{is_proto};
    return 'proto:' if $self->proto_is_zero_arg($ans);
    return 'list-call' if defined $ans->{min_params};
    die "PCL: detect table: no call kind for the prototype record of '$bare'\n";
}

# The builtin seed rows, once: what a builtin's name answers where no
# declaration or import of that name is in force, and what a module merge
# may replace (an import of `open` is not a local declaration of it).
our $BUILTIN_SEED = _builtin_prototypes();

sub is_builtin_seed_record {
    my ($self, $name, $rec) = @_;
    my $seed = $BUILTIN_SEED->{ _bare_sub_name($name) } or return 0;
    return (ref($rec) eq 'HASH' && _proto_shape_key($rec) eq _proto_shape_key($seed)) ? 1 : 0;
}

# A call site ABOVE the record's site (same document) does not see the
# prototype (task #2871).  A sub of THIS file is still a declared sub there --
# PCL's existence answer stays whole-file (declared_subs decides the
# bareword-vs-string half on its own, #266) -- so it answers the
# prototype-less record a plain `sub NAME` gets; a `use constant` or a module
# import is simply not known yet (`unknown_before`).  Sites of two documents
# (a fragment, a module) are not comparable: the record answers.
sub _proto_at_site {
    my ($rec, $site) = @_;
    my $at = $rec->{at};
    return $rec if !$site || !$site->{pos} || !defined $site->{doc}
                 || !defined $at->{doc} || $site->{doc} != $at->{doc};
    return $rec if _site_cmp($site->{pos}, $at->{pos}) >= 0;
    # Above the newest fact: the fact in force before it (_sited_record).
    return _proto_at_site($rec->{before}, $site) if ref($rec->{before}) eq 'HASH';
    return undef if $at->{unknown_before};
    return { params => [], min_params => -1, is_proto => 0 };
}

sub _site_cmp {
    my ($p, $q) = @_;
    return ($p->[0] <=> $q->[0]) || (($p->[1] // 0) <=> ($q->[1] // 0));
}

# The parse-relevant SHAPE of a record, for "is this re-registration the same
# prototype?" -- the bookkeeping keys (site, origin tags, attribute text) out.
sub _proto_shape_key {
    my ($rec) = @_;
    require Data::Dumper;
    my %r = %$rec;
    # import_directive (#4881) is a fact ABOUT the sub, not its prototype: an
    # overlay may add it to a prototype the source declares.  const_cl /
    # const_pkg (#4982) are the literal constant's FOLD, not its prototype.
    # over_import (#6850) says how the record got here.
    # before / facts are a stored record's source-order chain (_sited_record).
    delete @r{qw(at from_module from_attr attr_text from_overlay overlay_unit
                 import_directive const_cl const_pkg over_import before facts)};
    local $Data::Dumper::Sortkeys = 1;
    local $Data::Dumper::Indent   = 0;
    local $Data::Dumper::Terse    = 1;
    return Data::Dumper::Dumper(\%r);
}

# THE facts-overlay conflict rule (task #2878; one helper, #2954): the overlay
# OREC from file OVERLAY and the source's REC from file FILE agree on the
# prototype's shape, or the transpile dies naming both files.  Both consumers
# ask it -- the module walk's merge (Pl::Parser::_merge_facts_overlay, the
# `use` path) and a unit's own declaration (add_prototype, the unit path).
sub overlay_conflict_check {
    my ($qname, $orec, $overlay, $rec, $file) = @_;
    return if _proto_shape_key($orec) eq _proto_shape_key($rec);
    my $text = sub { '(' . ($_[0]{proto_string} // '') . ')' };
    die "PCL: facts overlay conflict for $qname: $overlay declares "
      . $text->($orec) . " but $file declares " . $text->($rec) . "\n";
}

# The record a (re)registration stores: a COPY carrying its site -- the
# caller's explicit one, else the one the record already carries, else the
# registering `use` statement's (reg_site).
#
# EVERY registration of a name in ONE document is a FACT at its site, and the
# record in force at a call site is the newest fact at or above it in SOURCE
# order, whatever order the registrations arrive in (ir-spec 5.2; s551a: the
# BEGIN-time glob alias is registered after the named-sub pre-scan, so
# `BEGIN { *V = sub () { 5 } }  sub V { ... }  V + 1` answered `()` -- perl's
# named definition REDEFINES the sub at compile time and the call is a list
# call; in the reverse order the glob assignment redefines it and the call is
# the `()` term).  The stored record is the NEWEST fact -- what a DEFINITION
# question and a call site of another document get -- linked to the fact in
# force above it (`before`, read by _proto_at_site), and it carries every
# fact (`facts`) so a later registration rebuilds the chain exactly.
# _site_chain folds two kinds of fact into their neighbour.  A
# re-registration of the SAME prototype keeps the EARLIER site (`sub f ($);`
# above, the definition below: in force from the forward declaration).  A
# BODILESS declaration (a `forward` site) does not displace a fact of the
# unit's own whose sub has a body (perl warns "Prototype mismatch" and keeps
# the defined sub's prototype); a module's record (`from_module`) is not such
# a fact.  A DIFFERENT prototype is in force from its own site.
sub _sited_record {
    my ($self, $sig_info, $existing, $at) = @_;
    return $sig_info if ref($sig_info) ne 'HASH';   # a bare '$$' (old API)
    my %r = %$sig_info;
    # A record handed in may itself be a stored chain (a re-site of the
    # attribute record): only its own fact is registered.
    delete @r{qw(before facts)};
    $at //= $r{at} // $self->reg_site;
    if ($at) { $r{at} = $at } else { delete $r{at} }
    my $old = ref($existing) eq 'HASH' && $existing->{at};
    if ($old && $r{at} && _same_doc_sites($old, $r{at})) {
        my $keys  = $self->{_fact_keys} //= {};
        my $key   = _fact_key($keys, \%r);
        my @facts = grep { !(_site_cmp($_->{at}{pos}, $r{at}{pos}) == 0
                             && _fact_key($keys, $_) eq $key) }
                    @{ $existing->{facts} || [ _own_fact($existing) ] };
        return _site_chain([ @facts, \%r ], $keys);
    }
    $r{at} = $old if $old && !$r{at}
                     && _proto_shape_key($existing) eq _proto_shape_key(\%r);
    return \%r;
}

sub _same_doc_sites {
    my ($p, $q) = @_;
    return defined $p->{doc} && defined $q->{doc} && $p->{doc} == $q->{doc}
        && ref($p->{pos}) eq 'ARRAY' && ref($q->{pos}) eq 'ARRAY';
}

# The shape key of a FACT, computed once per fact (#6740).  A `use M` line
# re-registers M's prototypes at its own site, so after N lines a name holds N
# facts and each registration re-keyed every one of them (_site_chain): N^2
# Data::Dumper calls (lib/Errno.pm's 134 `use constant` lines, 216,006).  The
# key is the SAME _proto_shape_key string, remembered: a fact is a fresh hash
# made here (_sited_record's copy, _own_fact's) and nothing writes it once it
# is in a `facts` list (only _sited_record reads that list; a stored record
# and its `before` links are copies), so its key cannot change.  The table
# holds the fact itself, so its address is never reused while the entry
# lives; it lives on the Environment, as long as the records it keys.
sub _fact_key {
    my ($keys, $f) = @_;
    my $e = $keys->{ Scalar::Util::refaddr($f) };
    return $e->[1] if $e;
    my $k = _proto_shape_key($f);
    $keys->{ Scalar::Util::refaddr($f) } = [ $f, $k ];
    return $k;
}

# A stored record's OWN fact: the record without its chain.
sub _own_fact {
    my ($rec) = @_;
    my %f = %$rec;
    delete @f{qw(before facts)};
    return \%f;
}

# The chain of FACTS (one document's registrations of one name) in source
# order, newest first: see _sited_record.
sub _site_chain {
    my ($facts, $keys) = @_;
    my $n = 0;
    my @sorted = sort { _site_cmp($a->[1]{at}{pos}, $b->[1]{at}{pos}) || $a->[0] <=> $b->[0] }
                 map { [ $n++, $_ ] } @$facts;
    # [registration index, record, its shape key]: a merged record below is a
    # copy of a fact with another `at`, and `at` is not in the key, so it
    # carries that fact's key (#6740: _fact_key).
    my @eff;
    for my $p (@sorted) {
        my ($i, $f) = @$p;
        my ($pi, $prev, $pkey) = @{ $eff[-1] || [] };
        # A RUN-TIME fact (a file-scope `*NAME = sub () {...}`: perl's parse
        # never sees it, PCL reads it as an arity hint) changes nothing below
        # an earlier fact; nor does an IF-UNDEFINED one (`BEGIN { eval "sub
        # NAME () {...}" unless defined &NAME }`, s551e #6503: an earlier fact
        # means NAME is defined, so that text never ran).
        next if $prev && ($f->{at}{runtime} || $f->{at}{if_undefined});
        # A bodiless declaration below the unit's OWN sub with a body (a
        # definition, a glob alias, a constant) changes nothing.  A module's
        # record is not one: a `require` merges at a RUN-time statement.
        next if $prev && $f->{at}{forward} && !$prev->{at}{forward}
                && !$prev->{at}{runtime} && !$prev->{from_module};
        my $fkey = _fact_key($keys, $f);
        if ($prev && $pkey eq $fkey) {
            # The LATER REGISTRATION's record (its origin tags, a constant's
            # fold -- a package's own `use constant` registered after the
            # same-named record a `require` merged in, #3870) at the EARLIER
            # site -- a site with a body once either has one, a compile-time
            # one once either is.
            my %at = %{ $prev->{at} };
            delete $at{forward} if !$f->{at}{forward};
            delete @at{qw(runtime if_undefined)};
            my ($ri, $rec) = $i > $pi ? ($i, $f) : ($pi, $prev);
            $eff[-1] = [ $ri, { %$rec, at => \%at }, $fkey ];
            next;
        }
        push @eff, [ $i, $f, $fkey ];
    }
    my $head;
    $head = { %{ $_->[1] }, ($head ? (before => $head) : ()) } for @eff;
    $head->{facts} = $facts;
    return $head;
}

sub _proto_record {
    my ($self, $name) = @_;
    my $bare = _bare_sub_name($name);
    my $per  = $self->pkg_prototypes->{$bare};
    my $q    = (defined $name && $name =~ /\A(.*)::[^:]+\z/) ? $1 : undef;
    # `::NAME` is main's sub, `::Pkg::NAME` is Pkg's (#6982's eval probe)
    $q = $q eq '' ? 'main' : $q =~ s/\A:://r if defined $q;
    # A QUALIFIED spelling asks its own package FIRST: a module sub reached
    # only by qualified calls (`Test2::API::context_do { … }`) is in no
    # import list, so the flat table has never heard of it — its record
    # arrives through add_pkg_prototype and lives in the per-package table
    # alone.  (With a single add_prototype-written key the two tables hold
    # the same entry, so answering per-package here changes nothing else.)
    return $per->{$q} if defined $q && $per && exists $per->{$q};
    return $self->prototypes->{$bare} if !$per || keys(%$per) < 2;
    my $pkg = $q // ($self->current_package // 'main');
    return $per->{$pkg} if exists $per->{$pkg};
    return $self->prototypes->{$bare};
}

=head2 prototype_is_by_last_name($name)

True when a QUALIFIED name has a prototype record, but not one of its own
package's: _proto_record answered from the flat table, by the last component
alone (an import into that package -- or the sub C<Y> of package C<X::Y> asked
about as C<X::Y>, task #6707).  Such a record is a hint, not the knowledge that
a sub of that qualified name exists.  A record the package OVER-IMPORTED
(Parser::_merge_module_prototypes: a name the module's export scan does not
know) is no more than that hint either (#6850).

=cut

sub prototype_is_by_last_name {
    my ($self, $name) = @_;
    return 0 unless $name =~ /\A(.+)::([^:]+)\z/;
    my $rec = ($self->pkg_prototypes->{$2} // {})->{$1};
    return 0 if $rec && !(ref($rec) eq 'HASH' && $rec->{over_import});
    return $self->has_prototype($name) ? 1 : 0;
}

=head2 add_pkg_prototype($name, $sig_info, $package)

Register a prototype under its DECLARING package ONLY — the per-package
table, never the flat one.  This is the record a package-QUALIFIED call site
resolves; the flat table is what unqualified call sites read, and a fact
that arrived without an import must not change those.  Consumer:
C<_merge_module_prototypes>'s declared-subs pass (a module's subs are in its
stash whatever the import list says, so perl parses C<Module::name { … }>
with the declared prototype).  A local untagged declaration for the same
package is never overwritten — the same rule the merge applies to the flat
table.

=cut

sub add_pkg_prototype {
    my ($self, $name, $sig_info, $package, $at) = @_;
    my $bare = _bare_sub_name($name);
    my $existing = $self->pkg_prototypes->{$bare}{$package};
    return if $existing && !$existing->{from_module};
    # An OVER-IMPORTED record (a hint) never displaces a sub's own (#7191).
    return if $existing && ref($sig_info) eq 'HASH' && $sig_info->{over_import}
              && !$existing->{over_import};
    $self->pkg_prototypes->{$bare}{$package} =
      $self->_sited_record($sig_info, $existing, $at);
}

=head2 has_prototype($name)

Returns true if the subroutine has a known prototype/signature.

    if ($env->has_prototype('my_func')) { ... }

=cut

sub has_prototype {
    my $self = shift;
    my $name = shift;

    return defined $self->_proto_entry($name);
}

=head2 get_min_params($name)

Returns the minimum number of required parameters for a subroutine,
or undef if not found.

    my $min = $env->get_min_params('my_func');

=cut

sub get_min_params {
    my $self = shift;
    my $name = shift;

    my $sig_info = $self->_proto_entry($name);
    return undef unless $sig_info;
    return $sig_info->{min_params};
}

=head2 proto_is_zero_arg($sig_info)

True when a prototype RECORD is one of perl's zero-argument TERMS — an empty
prototype (`sub pi () {…}`), a `use constant`, an all-defaulted signature.
The record shape is min_params 0 with no parameter slots; `is_proto` does NOT
distinguish it, because the `()` spelling arrives both ways (is_proto 1 with an
empty proto_string from a prototype, is_proto 0 from parse_prototype_or_
signature's empty case and from `use constant`'s registration).

    $env->proto_is_zero_arg($env->get_prototype('pi'))   # 1

Callable as a class method: it reads only the record.  It is THE one reading
of that shape — PExpr::_is_zero_arg_func (does this bareword parse as a term?)
and Parser::_merge_module_prototypes (must this prototype cross a `use`?) both
ask it, and they used to carry the test inline.

=cut

sub proto_is_zero_arg {
    my ($self, $sig_info) = @_;
    return 0 unless $sig_info && defined $sig_info->{min_params};
    return ($sig_info->{min_params} == 0
            && @{ $sig_info->{params} || [] } == 0) ? 1 : 0;
}

=head2 add_prototype($name, $sig_info)

Adds or updates a subroutine signature info.

    $env->add_prototype('my_func', {
        params     => [ { name => '$x' }, { name => '$y', default_cl => '10' } ],
        min_params => 1,
        is_proto   => 0,
    });

=cut

# The prototype table and declared_subs are keyed by the BARE sub name (the
# convention PExpr::_bareword_callable_here documents and relies on: it splits
# a qualified CALL into (package, basename) and matches the basename).  A
# package-QUALIFIED DECLARATION — `sub main::end(&)` written from inside
# another package (die_unwind.t), `sub Foo::g(&)` — broke that convention on
# the way IN: the entry went in under `main::end`, so the `end { … }` call
# site in main found no prototype and the trailing block was not parsed as a
# block-form argument (task #413, 6 census drops).  Normalize at the SEAM, so
# every producer (v1 _register_sub_prototype, v2 _scan_segment, module
# extraction) and every consumer agrees: strip the qualifier on the way in,
# and again on the way out for a qualified call site.  perl agrees with both
# halves — probed: `sub main::f(&)` from main, `sub Foo::g(&)` called as
# `Foo::g { … }`, and the die_unwind.t shape all take the block form.
sub _bare_sub_name {
    my $name = shift;
    return $name unless defined $name;
    $name =~ s/\A.*:://s;
    return $name;
}

# $package is the DECLARING package — the one perl installs the sub in.  A
# qualified NAME carries it and wins (the #413 rule); otherwise the caller
# supplies it (the sub pre-scan already computes it for add_declared_sub) and
# the current package is the fallback.  The entry goes in BOTH tables: the
# flat one keeps answering for imports and for every non-colliding name, the
# per-package one settles a collision (task #421).
sub add_prototype {
    my $self     = shift;
    my $name     = shift;
    my $sig_info = shift;
    my $package  = shift;
    my $at       = shift;     # the declaring statement's site (task #2871)

    my $bare  = _bare_sub_name($name);
    my $owner = (defined $name && $name =~ /\A(.+)::[^:]+\z/) ? $1
              : (defined $package ? $package : ($self->current_package // 'main'));

    # A UNIT's own declaration against its facts overlay (#2954): the record
    # register_unit_overlay put here carries from_overlay, and the unit's own
    # (not imported) record replacing it must agree with it.
    my $prev = $self->pkg_prototypes->{$bare}{$owner};
    overlay_conflict_check("${owner}::$bare", $prev, $prev->{from_overlay},
                           $sig_info, $prev->{overlay_unit})
      if ref($prev) eq q(HASH) && $prev->{from_overlay}
         && ref($sig_info) eq q(HASH) && !$sig_info->{from_module};
    my $rec = $self->_sited_record($sig_info,
                                   $self->pkg_prototypes->{$bare}{$owner}, $at);
    $self->prototypes->{$bare} = $rec;
    $self->pkg_prototypes->{$bare}{$owner} = $rec;
}

=head2 fh_bareword_shape($name)

THE shape test for a bareword FILEHANDLE name — the ALL-CAPS convention every
parse site uses to guess "handle" for a word it has not seen opened (task
#491).  A plain sub, not a method: the parse sites that ask it do not all have
an Environment, and the answer does not depend on one.

It is asked of the NAME, never of the qualifier: C<main::STDOUT> and
C<Foo::H1> are handle spellings exactly as C<STDOUT> and C<H1> are, and perl
reads all four the same way.  Testing the whole spelling made every qualified
handle fail, and the four sites then disagreed with each other — the print
C<:fh> slot said "not a handle" (a CALL to an undefined sub) while
C<readline>, which quotes the name itself, said "handle".

=cut

sub fh_bareword_shape {
    my $name = shift;

    return 0 if !defined $name;
    $name =~ s/\A.*:://;
    return all_caps_shape($name);
}

=head2 print_slot_handle($name, $is_declared_term)

THE handle question of the slot right after C<print> / C<printf> / C<say>: is
the bareword NAME there a FILEHANDLE?  It is when it has the handle shape or is
a registered handle -- unless a DECLARATION makes it a term
(C<$is_declared_term>, the caller's own reading of the prototype table: PExpr's
C<_is_zero_arg_func>, Parser2's C<_word_is_declared_term>), in which case perl
calls it (C<use constant FOO =E<gt> 4; print FOO / 2> divides, C<print STDOUT
/x/> prints a match).  A registered handle wins over a same-named constant.
Asked by the lowering of C<print NAME LIST> and by
C<Parser2::_repair_word_match>, which must agree with it (#5231).

=cut

sub print_slot_handle {
    my ($self, $name, $is_declared_term) = @_;

    my $registered = $self->is_filehandle($name);
    return 0 unless fh_bareword_shape($name) || $registered;
    return 1 if $registered;
    # A CODE ref is asked only here, when the answer matters: the prototype
    # question has a side effect (an unknown word joins the run-time
    # detector's table), so a registered handle must never ask it.
    my $term = ref $is_declared_term eq 'CODE' ? $is_declared_term->() : $is_declared_term;
    return $term ? 0 : 1;
}

=head2 all_caps_shape($name)

THE ALL-CAPS bareword convention, as a shape — the one test behind every site
that guesses "filehandle or constant" for a word it cannot place (task #820).

UNICODE, not ASCII.  Under C<use utf8> a source name is a decoded string and
C<Ạ> (U+1EA0) is an uppercase letter, so C<open Ạ, …> is exactly as much a
handle-shaped bareword as C<open BEE, …> — perl reads both the same way.  The
pattern is a strict superset of the old C<[A-Z][A-Z0-9_]*>: on a pure-ASCII
name C<\p{Lu}> IS C<[A-Z]> and C<\p{Nd}> IS C<[0-9]>, so every ASCII answer is
unchanged by construction.

Asked of a PLAIN name.  A caller that must look through a package qualifier
strips it first — that is what C<fh_bareword_shape> is (a handle NAME is the
same handle however it is qualified, #491), and the callers that must NOT look
through one (the indirect-object skip, the C<WORD /> term guess) ask this
directly.

=cut

sub all_caps_shape {
    my $name = shift;

    return 0 if !defined $name;
    return $name =~ /\A\p{Lu}[\p{Lu}\p{Nd}_]*\z/ ? 1 : 0;
}

=head2 all_caps_call_guess($name)

The SAME convention asked for the opposite purpose: "this bareword cannot be
placed — keep it a CALL rather than read it as a no-strict bareword string".
Three sites ask it (the two C<handle_subcalls> string fall-throughs and the
eval-mode array-subscript autoquote).

ASCII ONLY, and deliberately so — this is the one place where the two
questions must NOT share an answer, because their false positives point in
opposite directions.  A wrong "yes" in a HANDLE slot is harmless (the slot
admits no other reading), while a wrong "yes" HERE turns a value perl prints
into an undefined-subroutine death: perl reads C<no strict; print "x=", Ẹ;>
as the string C<Ẹ>, and PCL already gets the ASCII twin C<ABC> wrong for
exactly this reason (#266's accepted residue — an ALL-CAPS word is far more
often a constant than a string, so the guess earns its keep).  Widening THAT
compromise to a new character range was measured: it converts a correct
answer into a dying one and buys nothing (s457aj probe 08c), so the legacy
ASCII spelling stays until #266's classifier replaces the guess outright.

=cut

sub all_caps_call_guess {
    my $name = shift;

    return 0 if !defined $name;
    return $name =~ /\A[A-Z][A-Z0-9_]*\z/ ? 1 : 0;
}

=head2 class_bareword_shape($name)

The NOT-LOWERCASE-INITIAL bareword convention, as a shape — "this bareword
looks like a CLASS NAME", the test the indirect-object invocant slot uses to
decide that C<nèw Àlìcè> is C<< Àlìcè->nèw >> (task #1736).

UNICODE, not ASCII, for the same reason C<all_caps_shape> is: under C<use utf8>
a source name is a decoded string and C<À> (U+00C0) is an uppercase letter, so
C<nèw Àlìcè> is exactly as much a class-name-shaped bareword as C<new Alice>
is — perl reads both as indirect-object syntax (perl's own heuristic does not
consult case at all; the case test is PCL's conservative narrowing of it).  The
pattern is a strict superset of the old C<^[A-Z]>: on an ASCII name C<\p{Lu}>
IS C<[A-Z]>, so every ASCII answer is unchanged by construction.

AND IT ADMITS A CASELESS SCRIPT (C<\p{Lo}>), because in one there is no
uppercase to require: perl reads C<< ニュー クラス >> as C<< クラス->ニュー >>
exactly as it reads C<new Alice> (probed 5.40.3, t/uni/method.t:165).  What the
narrowing is protecting against is a LOWERCASE invocant — C<cäll ärg> must stay
an ordinary call — and C<\p{Ll}> is excluded by construction here.  C<\p{Lm}>
(modifier letters) is left out: it cannot begin a class name in practice, and
the narrower set is the conservative one.

Asked of the FIRST CHARACTER only — the rest of a class name is unconstrained
(C<Foo::Bar>, C<HTTP_Tiny>), which is why this is not C<all_caps_shape> with a
different anchor.

=cut

sub class_bareword_shape {
    my $name = shift;

    return 0 if !defined $name;
    return $name =~ /\A[\p{Lu}\p{Lt}\p{Lo}]/ ? 1 : 0;
}

# gv.c's forced-main IDENTIFIERS (S_find_default_stash): an unqualified glob
# of one of these names is main::'s from every package -- the variable, the
# handle and the SUB alike (`package Q; sub INC {}` defines main::INC, #4163).
# `our` is the exception perl makes itself: it names the CURRENT package's
# variable explicitly (`package Q; our @INC` is @Q::INC, probed 5.40.3).
my @FORCED_MAIN = qw(_ INC ENV SIG ARGV STDIN STDOUT STDERR ARGVOUT);
my %FORCED_MAIN = map { $_ => 1 } @FORCED_MAIN;

=head2 forced_main_name($name)

True when the unqualified identifier C<$name> is one of gv.c's forced-main
names: a sub, variable or handle of that name is C<main::>'s whatever package
names it.  The sub qualifiers (C<Pl::Parser::_qualified_sub_to_cl> for a
definition, C<Pl::ExprToCL::cl_name> for a call or a C<\&NAME>) ask it.

=cut

sub forced_main_name {
    my $name = shift;
    return defined $name && $FORCED_MAIN{$name} ? 1 : 0;
}

=head2 forced_main_names()

The list itself, in its order.  The runtime keeps the same list as
C<+p-forced-main-names+> (C<cl/pcl-runtime.lisp>, for the symbolic glob names
of task #4310); C<Pl/t/forced-main-sub-01.t> asserts the two are equal, so
they are one fact in two languages, never two that drift.

=cut

sub forced_main_names { return @FORCED_MAIN }

# The handles perl resolves in main:: whatever package names them unqualified
# (gv.c's forced-main list, handle members -- SIG is not a handle the runtime
# interns).  A qualifier on one of these is therefore NOT the same glob as the
# bare name — see canon_filehandle_name.
my %FORCED_MAIN_HANDLE = map { $_ => 1 } grep { $_ ne 'SIG' } @FORCED_MAIN;

=head2 fh_forced_main_name($name)

True when C<$name> (unqualified) is one of the handles perl resolves in
C<main::> from every package.  The same fact C<canon_filehandle_name> uses,
asked separately by C<Pl::ExprToCL::_fh_sym>: the runtime reads a bareword of
one of these names as MAIN's handle whatever package the symbol is in
(C<%p-bareword-handle-keys>, s543n), so a qualified spelling of one must not be
emitted as a symbol carrying that short name — or C<print Foo::STDOUT "x">
silently reaches main's STDOUT where perl writes Foo's own glob.  It is
emitted as one whole-name symbol, which the runtime splits.

=cut

sub fh_forced_main_name {
    my $name = shift;
    return defined $name && $FORCED_MAIN_HANDLE{$name} ? 1 : 0;
}

=head2 punct_glob_name($content)

The NAME of a glob Symbol named by a digit run, a punctuation character or a
caret letter (C<*1>, C<*->, C<*!>, C<*^R>), or undef for any other token text.
PCL's PPI hands these over as ONE Symbol (vendor/PPI, docs/ppi-upstream-bugs.md
§26).  perl forces such names to C<main::>, and C<*^R> is the glob named by the
CONTROL character (toke.c's toCTRL: the character xor 64), the one C<$^R> reads,
so the answer is the name the runtime's dynamic-glob resolver takes -- the same
glob as C<*{'-'}> / C<*{"\cR"}>.  ONE predicate for the expression leaf and the
C<local *NAME> statement.

=cut

sub punct_glob_name {
    my $content = shift;
    return undef if !defined $content
        || $content !~ /^\*(\d+|\^[A-Z\[\]^_?\\]|[^\w\s])$/;
    my $name = $1;
    $name = chr(ord(substr($name, 1)) ^ 64) if length($name) == 2 && $name =~ /^\^/;
    return $name;
}

=head2 canon_filehandle_name($name)

THE canonical registry key AND emitted spelling for a bareword filehandle NAME
(task #491).

Perl names a bareword handle by its GLOB, so one handle has more than one
spelling: C<main::FH> IS C<FH> in package main, and a qualifier equal to the
CURRENT package is the same glob as the unqualified spelling (C<package P;
open(P::FH,...)> and C<open(FH,...)> are one handle).  The registry used to be
keyed by the literal spelling, so C<open(main::FH, ...)> registered "main::FH"
while the later C<print FH "x"> asked about "FH" — the two never met, and the
print was emitted as a CALL to an undefined sub.

Both C<is_filehandle> and C<add_filehandle> ask this, so the registry cannot
disagree with itself, and C<Pl::ExprToCL::_fh_sym> asks it too, so the emitted
CL symbol for the two spellings is one symbol rather than two that have to
find each other at run time.

A qualifier naming some OTHER package (C<Foo::H1> from main) is a different
handle and keeps its qualifier — perl's stash autovivifies, so C<Foo::H1> is a
handle whether or not a C<package Foo> statement exists.

THE ASYMMETRY, probed: the standard handles are forced into C<main::> from
ANY package, so the UNQUALIFIED spelling is main's from everywhere — but an
explicit qualifier still names that package's own glob.  Inside
C<package Foo>, C<print STDOUT "x"> prints and C<print Foo::STDOUT "x">
prints NOTHING and returns undef.  So the C<$pkg eq $here> collapse, which is
right for a user handle (C<package Foo; open(H2,…)> IS C<Foo::H2>, probed),
would be wrong for those eight names.

=cut

sub canon_filehandle_name {
    my $self = shift;
    my $name = shift;

    return $name if !defined $name || index($name, '::') < 0;
    return $name if $name !~ /\A(.+)::([^:]+)\z/;
    my ($pkg, $short) = ($1, $2);
    return $pkg eq 'main' ? $short : $name if $FORCED_MAIN_HANDLE{$short};
    my $here = $self->current_package // 'main';
    return $short if $pkg eq 'main' || $pkg eq $here;
    return $name;
}

=head2 is_filehandle($name)

Returns true if $name is a known filehandle.

    if ($env->is_filehandle('FH')) { ... }

=cut

sub is_filehandle {
    my $self = shift;
    my $name = shift;

    return exists $self->filehandles->{ $self->canon_filehandle_name($name) };
}

=head2 add_filehandle($name)

Adds a bareword filehandle at the current scope level.

    $env->add_filehandle('FH');

=cut

sub add_filehandle {
    my $self = shift;
    my $name = shift;

    $name = $self->canon_filehandle_name($name);
    $self->filehandles->{$name} = 1;
    $self->filehandle_scope->{$name} = $self->scope_level;
}

=head2 push_scope()

Enters a new scope level. Called when entering a block.

    $env->push_scope();

=cut

sub push_scope {
    my $self = shift;
    $self->scope_level($self->scope_level + 1);

    # Push new scope frame: inherit pragmas from parent, fresh declared_vars
    my $parent = $self->scope_stack->[-1];
    push @{$self->scope_stack}, {
        pragmas      => { %{$parent->{pragmas}} },
        declared_vars => {},
    };
}

=head2 pop_scope()

Leaves the current scope level. Removes filehandles added at this level.
Called when leaving a block.

    $env->pop_scope();

=cut

sub pop_scope {
    my $self = shift;
    my $level = $self->scope_level;

    # Remove filehandles added at this scope level
    my $fh = $self->filehandles;
    my $fh_scope = $self->filehandle_scope;

    for my $name (keys %$fh_scope) {
        if ($fh_scope->{$name} == $level) {
            delete $fh->{$name};
            delete $fh_scope->{$name};
        }
    }

    # Pop scope frame (never pop below initial frame)
    pop @{$self->scope_stack} if @{$self->scope_stack} > 1;

    # Decrease scope level (but never below 0)
    $self->scope_level($level - 1) if $level > 0;
}

=head2 set_pragma($name, $val)

Sets a pragma on the current scope frame.

    $env->set_pragma('strict_subs', 1);   # (`use integer` is a REGION, Pl::Parser::integer_regions_of)

=cut

sub set_pragma {
    my ($self, $name, $val) = @_;
    $self->scope_stack->[-1]{pragmas}{$name} = $val;
}

=head2 has_pragma($name)

Returns the value of a pragma in the current scope, or undef if not set.

    if ($env->has_pragma('strict_subs')) { ... }

=cut

sub has_pragma {
    my ($self, $name) = @_;
    return $self->scope_stack->[-1]{pragmas}{$name};
}

=head2 add_caret_global($sym)

Records an unknown C<${^NAME}> caret variable (by its pipe-quoted CL symbol)
that needs a file-level defvar.

=cut

sub add_caret_global {
    my ($self, $sym) = @_;
    $self->caret_globals->{$sym} = 1;
}

=head2 register_punct_global($sym)

Record a punctuation-named C<#> global (C<$#>/C<@#>/C<%#>) seen during codegen so
the forward-declaration pass emits a defvar for it.  See L</punct_globals>.

=cut

sub register_punct_global {
    my ($self, $sym) = @_;
    $self->punct_globals->{$sym} = 1;
}

=head2 get_caret_globals()

Returns sorted list of caret-variable CL symbols needing a file-level defvar.

=cut

sub get_caret_globals {
    my $self = shift;
    return [sort keys %{$self->caret_globals}];
}

=head2 is_lvalue_sub($name)

Returns true if $name is a known lvalue subroutine.

    if ($env->is_lvalue_sub('get_value')) { ... }

=cut

sub is_lvalue_sub {
    my $self = shift;
    my $name = shift;
    
    return exists $self->lvalue_subs->{$name};
}

=head2 add_lvalue_sub($name)

Adds an lvalue subroutine.

    $env->add_lvalue_sub('get_value');

=cut

sub add_lvalue_sub {
    my $self = shift;
    my $name = shift;

    $self->lvalue_subs->{$name} = 1;
}

=head2 current_package()

Returns the current package name (top of stack).

    my $pkg = $env->current_package();  # 'main' by default

=cut

sub current_package {
    my $self = shift;
    return $self->package_stack->[-1];
}

=head2 push_package($name)

Pushes a new package onto the stack.

    $env->push_package('MyClass');

=cut

sub push_package {
    my $self = shift;
    my $name = shift;
    push @{$self->package_stack}, $name;
}

=head2 pop_package()

Pops the current package from the stack.
Never pops below 'main'.

    $env->pop_package();

=cut

sub pop_package {
    my $self  = shift;
    my $stack = $self->package_stack;
    pop @$stack if @$stack > 1;  # Never pop 'main'
}

=head2 add_package($name)

Adds a package to the known packages set.

    $env->add_package('Counter');

=cut

sub add_package {
    my $self = shift;
    my $name = shift;
    $self->known_packages->{$name} = 1;
}

=head2 is_package($name)

Returns true if $name is a known package/class.

    if ($env->is_package('Counter')) { ... }

=cut

sub is_package {
    my $self = shift;
    my $name = shift;
    return exists $self->known_packages->{$name};
}

=head2 add_referenced_package($name)

Records that a package is referenced in code (e.g., via Foo::bar() call).
Only records if the package is not already declared via known_packages.

=cut

sub add_referenced_package {
    my $self = shift;
    my $name = shift;
    return if exists $self->known_packages->{$name};
    $self->referenced_packages->{$name} = 1;
}

=head2 get_undeclared_packages()

Returns list of packages that are referenced but not declared.
Used to emit pre-declarations at the top of generated code.

=cut

sub get_undeclared_packages {
    my $self = shift;
    my @pkgs = grep { !exists $self->known_packages->{$_} }
               keys %{$self->referenced_packages};
    return [sort @pkgs];
}

=head2 add_our_variable($pkg, $var)

Records that a variable was declared with 'our' in the given package.

    $env->add_our_variable('Counter', '$count');

=cut

sub add_our_variable {
    my ($self, $pkg, $var) = @_;
    $self->our_variables->{"${pkg}::${var}"} = 1;
}

=head2 is_our_variable($pkg, $var)

Returns true if $var was declared with 'our' in $pkg.

    if ($env->is_our_variable('Counter', '$count')) { ... }

=cut

sub is_our_variable {
    my ($self, $pkg, $var) = @_;
    return exists $self->our_variables->{"${pkg}::${var}"};
}

=head2 add_builtin_override($pkg, $name, $line, $col) / builtin_is_overridden($pkg, $name, $line, $col)

Records / asks whether C<$pkg> displaced the core builtin C<$name> with a
C<use subs> predeclaration.  See the C<overridden_builtins> attribute.

perl decides this at each use site's PARSE, so a use site BEFORE the
C<use subs> still gets the builtin — hence the source position on both calls.
The earliest declaration for a name wins (a package may say it twice); a query
without a position asks only whether the package declared it at all.

    $env->add_builtin_override('o', 'readpipe', 12, 5);
    if ($env->builtin_is_overridden('o', 'readpipe', $line, $col)) { ... }

=cut

sub add_builtin_override {
    my ($self, $pkg, $name, $line, $col) = @_;
    my $key = "${pkg}::${name}";
    my $at  = [ $line // 0, $col // 0 ];
    my $old = $self->overridden_builtins->{$key};
    return if $old && ($old->[0] < $at->[0]
                       || ($old->[0] == $at->[0] && $old->[1] <= $at->[1]));
    $self->overridden_builtins->{$key} = $at;
}

# A `no MODULE` of a module with an unimport ENDS the override at its own
# position (task #2873: `no autodie;`).  One interval per name: the end is
# the first `no` after the start; a `no` with no override in force is a no-op.
sub end_builtin_override {
    my ($self, $pkg, $name, $line, $col) = @_;
    my $at = $self->overridden_builtins->{"${pkg}::${name}"} or return;
    return if defined $at->[2];
    return if !_override_in_force($at, $line, $col);
    @$at[2, 3] = ($line // 0, $col // 0);
}

sub _override_in_force {
    my ($at, $line, $col) = @_;
    return 0 if !$at;
    return 1 if !defined $line;
    return 0 if $line < $at->[0];
    return 0 if $line == $at->[0] && defined $col && $col < $at->[1];
    if (defined $at->[2]) {
        return 0 if $line > $at->[2];
        return 0 if $line == $at->[2] && (!defined $col || $col >= $at->[3]);
    }
    return 1;
}

=head2 add_global_builtin_override($name, $line, $col) / builtin_override_target($pkg, $name, $line, $col)

C<add_global_builtin_override> records a C<*CORE::GLOBAL::NAME> assignment.

C<builtin_override_target> is the ONE reading of both registries: it answers
the PACKAGE whose sub a use site of builtin C<$name> in C<$pkg> must call, or
undef for the builtin itself.  C<$pkg> when the package predeclared/imported
the name, C<'CORE::GLOBAL'> when only the global assignment is in force.
C<builtin_is_overridden> is the boolean half, kept so callers that only need
"is it displaced here" do not re-derive the answer.

=cut

sub add_global_builtin_override {
    my ($self, $name, $line, $col) = @_;
    my $at  = [ $line // 0, $col // 0 ];
    my $old = $self->global_builtin_overrides->{$name};
    return if $old && ($old->[0] < $at->[0]
                       || ($old->[0] == $at->[0] && $old->[1] <= $at->[1]));
    $self->global_builtin_overrides->{$name} = $at;
}

sub builtin_override_target {
    my ($self, $pkg, $name, $line, $col) = @_;
    return undef if !defined $name;
    return $pkg
      if defined $pkg
         && _override_in_force($self->overridden_builtins->{"${pkg}::${name}"},
                               $line, $col);
    return 'CORE::GLOBAL'
      if _override_in_force($self->global_builtin_overrides->{$name}, $line, $col);
    return undef;
}

sub builtin_is_overridden {
    my ($self, $pkg, $name, $line, $col) = @_;
    return 0 if !defined $pkg || !defined $name;
    return defined $self->builtin_override_target($pkg, $name, $line, $col) ? 1 : 0;
}

=head2 builtin_is_overridable($name)

Whether perl lets a C<use subs>/import predeclaration displace the builtin
C<$name> at all (task #732).  perl's discriminator is the SIGN of the keyword
code: C<Perl_keyword()> returns a NEGATIVE code for a "weak" keyword, and only
then does the toker look for an imported sub.  C<prototype("CORE::NAME")> is
NOT the rule (C<system> has an undef prototype yet IS overridable — probed
5.40.3), so the set below is the weak ('-') half of perl's own
C<regen/keywords.pl> data section, extracted from the 5.40.3 source with

    perl -ne 'print "$1 " if /^-([A-Za-z_2]+)$/' regen/keywords.pl

A strong ('+') keyword — C<print>, C<sort>, C<grep>, C<defined>, … — keeps
the builtin meaning even when a C<use subs> row was recorded for it.

=cut

my %WEAK_KEYWORDS = map { $_ => 1 } qw(
    __FILE__ __LINE__ __PACKAGE__ __CLASS__ __SUB__ abs accept alarm and atan2
    bind binmode bless break caller chdir chmod chomp chop chown chr chroot
    class close closedir cmp connect continue cos crypt dbmclose dbmopen die
    dump each endgrent endhostent endnetent endprotoent endpwent endservent
    eof eq evalbytes exec exit exp fc fcntl field fileno flock fork formline
    ge getc getgrent getgrgid getgrnam gethostbyaddr gethostbyname gethostent
    getlogin getnetbyaddr getnetbyname getnetent getpeername getpgrp getppid
    getpriority getprotobyname getprotobynumber getprotoent getpwent getpwnam
    getpwuid getservbyname getservbyport getservent getsockname getsockopt
    glob gmtime gt hex index int ioctl isa join keys kill lc lcfirst le length
    link
    listen localtime lock log lstat lt method mkdir msgctl msgget msgrcv
    msgsnd ne not oct open opendir or ord pack pipe pop push quotemeta rand
    read readdir readline readlink readpipe recv ref rename reset reverse
    rewinddir rindex rmdir seek seekdir select semctl semget semop send
    setgrent sethostent setnetent setpgrp setpriority setprotoent setpwent
    setservent setsockopt shift shmctl shmget shmread shmwrite shutdown sin
    sleep socket socketpair splice sprintf sqrt srand stat substr symlink
    syscall sysopen sysread sysseek system syswrite tell telldir tie tied
    time times truncate uc ucfirst umask unlink unpack unshift untie utime
    values vec wait waitpid wantarray warn write x xor
);

sub builtin_is_overridable {
    my ($self, $name) = @_;
    return defined($name) && $WEAK_KEYWORDS{$name} ? 1 : 0;
}

=head2 set_isa($pkg, \@parents)

Records the @ISA declaration for a package.

    $env->set_isa('Child', ['Parent1', 'Parent2']);

=cut

sub set_isa {
    my ($self, $pkg, $parents) = @_;
    $self->isa_declarations->{$pkg} = $parents;
}

=head2 add_declared_sub($name, $package, $at)

Records that a sub was declared in the given package.
Used to emit forward declarations.

    $env->add_declared_sub('greet', 'main');

C<$at> is the optional declaration SITE — C<{ doc =E<gt> ..., pos =E<gt> [line, col] }>
as produced by L<Pl::PExpr::TokenUtils/decl_site>.  A bareword call site asks
whether the declaration is ABOVE it before reading the name as a call
(task #266); without a site the entry answers "position unknown", which every
caller must read as the old whole-file answer, never as "below".

=cut

sub add_declared_sub {
    my ($self, $name, $package, $at) = @_;
    # Same normalization as add_prototype, and for the same reason: a
    # qualified declaration `sub main::end(&)` declares `end` in package
    # `main`, not `main::end` in the enclosing package (task #413).  The
    # NAME carries the package when it is qualified, and it wins — that is
    # what perl installs.
    if (defined $name && $name =~ /\A(.+)::([^:]+)\z/) {
        ($package, $name) = ($1, $2);
    }
    push @{$self->declared_subs}, { name => $name, package => $package,
                                    ($at ? %$at : ()) };
}

=head2 declared_sub_at_site($name, $package)

Where THIS file's own `sub NAME` (in PACKAGE) stands relative to the statement
being lowered (`parse_site`, task #2871's clock): C<'before'> when a
declaration of it precedes the site (or is the site), C<'after'> when every
declaration of it comes later in the same document, undef when the file
declares no such sub or the positions are not comparable (another document,
no published site).  perl decides a bareword invocant's class-vs-call at the
site's COMPILE time (perlobj), so a sub defined BELOW does not count (#3369).

=cut

sub declared_sub_at_site {
    my ($self, $name, $package) = @_;
    my $site = $self->parse_site;
    my $ans;
    for my $d (@{ $self->declared_subs }) {
        next if $d->{name} ne $name || ($d->{package} // 'main') ne $package;
        return undef if !$site || !$site->{pos} || !defined $site->{doc}
                     || !$d->{pos} || !defined $d->{doc} || $d->{doc} != $site->{doc};
        return 'before' if _site_cmp($site->{pos}, $d->{pos}) >= 0;
        $ans = 'after';
    }
    return $ans;
}

=head2 get_declared_subs()

Returns arrayref of all declared subs with their packages.

    my $subs = $env->get_declared_subs();
    # [ { name => 'foo', package => 'main' }, { name => 'bar', package => 'MyClass' } ]

=cut

sub get_declared_subs {
    my $self = shift;
    return $self->declared_subs;
}

=head2 merge($other_env)

Merges another environment into this one.

    $env->merge($other_env);

All prototypes, filehandles, and lvalue subs from $other_env
are added to this environment. In case of conflicts, $other_env wins.

=cut

sub merge {
    my $self  = shift;
    my $other = shift;

    # Merge prototypes — both tables, or a merged-in name would be invisible
    # to the per-package lookup and a collision would resolve by the flat
    # table alone (task #421).
    for my $name (keys %{$other->prototypes}) {
        $self->prototypes->{$name} = $other->prototypes->{$name};
    }
    for my $name (keys %{$other->pkg_prototypes}) {
        my $per = $other->pkg_prototypes->{$name};
        $self->pkg_prototypes->{$name}{$_} = $per->{$_} for keys %$per;
    }


    # Merge filehandles
    for my $name (keys %{$other->filehandles}) {
        $self->filehandles->{$name} = 1;
    }
    
    # Merge lvalue subs
    for my $name (keys %{$other->lvalue_subs}) {
        $self->lvalue_subs->{$name} = 1;
    }

    # Merge known packages
    for my $name (keys %{$other->known_packages}) {
        $self->known_packages->{$name} = 1;
    }
}

=head2 clone()

Creates a shallow copy of this environment.

    my $env2 = $env->clone();

Useful for creating a modified environment without affecting the original.

=cut

sub clone {
    my $self = shift;

    return Pl::Environment->new(
        prototypes       => { %{$self->prototypes} },
        pkg_prototypes   => { map { ($_ => { %{ $self->pkg_prototypes->{$_} } }) }
                              keys %{$self->pkg_prototypes} },
        filehandles      => { %{$self->filehandles} },
        filehandle_scope => { %{$self->filehandle_scope} },
        scope_level      => $self->scope_level,
        lvalue_subs      => { %{$self->lvalue_subs} },
        package_stack    => [ @{$self->package_stack} ],
        known_packages   => { %{$self->known_packages} },
    );
}

=head1 SCOPE MANAGEMENT

Scope management for filehandles is handled via push_scope/pop_scope.

Scope management requires tracking:
- Block entry/exit
- my/our/local declarations
- Package changes

This is the job of a statement parser, not an expression parser.

For V1, the environment is INPUT to the parser - typically created by:
1. Scanning declarations in the file
2. Loading from a configuration
3. Building from known built-ins

=cut

=head1 USAGE WITH PARSER

    use Pl::PExpr;
    use Pl::Environment;

    # Create environment
    my $env = Pl::Environment->new(
        prototypes => { my_func => '$$' },
    );
    
    # Parse with environment
    my $parser = Pl::PExpr->new(
        e => $expr,
        environment => $env,
    );
    
    my $tree_id = $parser->parse_expr_to_tree($expr);

The parser can then use the environment to:
- Apply prototype-based parsing rules
- Handle bareword filehandles in print
- Validate lvalue contexts

=cut

1;

=head1 AUTHOR

Perl Expression Parser Project

=head1 SEE ALSO

L<Pl::PExpr>, L<Pl::PExpr::Config>

=cut
