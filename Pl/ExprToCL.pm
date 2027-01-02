# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

package Pl::ExprToCL;

use v5.20;
use strict;
use warnings;

use Moo;

use Scalar::Util qw/looks_like_number/;
use Pl::PExpr qw(SCALAR_CTX LIST_CTX VOID_CTX INHERIT_CTX);
use Pl::CLForm qw(cl_sym cl_pkg);
use Pl::CaseMods ();
use Pl::Place ();
use Pl::ClassicSort ();
use Pl::InterpScan ();
use Pl::Passes ();
use Pl::RegexTier ();     # the regex-literal TIER fact — ir-spec §10 regex row
use Pl::Environment ();

# Per-compilation flip-flop ID counter (increments across all ExprToCL instances)
my $g_flipflop_count = 0;
# Counter for unique gensyms in \(multi-term LIST) code generation
my $g_refgen_count = 0;

# Code generator that transforms Pl::PExpr AST into Common Lisp code.
# Follows conventions from CODEGEN_DESIGN.md:
# - Variables keep Perl sigils ($x, @arr, %hash)
# - All operators/functions use p- prefix
# - Pretty-printed output

has expr_o => (
  is       => 'ro',
  required => 1,
  doc      => 'Pl::PExpr object with parsed tree',
);

has environment => (
  is       => 'ro',
  doc      => 'Pl::Environment for package/class info',
);

has indent_level => (
  is       => 'rw',
  default  => 0,
);

has indent_str => (
  is       => 'ro',
  default  => '  ',
);

# L-value context tracking for array/hash element access
# When true, array/hash access should return boxes instead of values
has lvalue_context => (
  is       => 'rw',
  default  => 0,
);

# The three per-sub / per-scope FACTS the Kind-A rules below consume (Phase A
# of docs/plan-one-compiler-s411.md — the first two folded here from
# ExprToCL2, the deleted second generator).  All default EMPTY: a caller that
# has no facts (v1's statement layer, the re-entrant string/regex compiles)
# simply never licenses the fast shapes.  Parser2::_lower_expr passes its
# _cur_sub_info, _let_bound_vars and _cur_vi.
has sub_info => (          # name → { cl_name, insensitive, … } (Parser2 sub facts)
  is      => 'ro',
  default => sub { {} },
);
has lexicals => (          # sigil-name → 1 for every let-bound lexical in scope
  is      => 'ro',
  default => sub { {} },
);
has var_facts => (         # VarAnnotator's verdicts for the enclosing region;
  is      => 'ro',         # #1140's ARRAY entries are what `local-push` reads
  default => sub { {} },
);


# E2 seam re-housing (docs/v2-endgame-plan.md E2): emitters converted from
# text-producing to CLForm-producing register here, keyed by the same node
# type as `handlers`.  A form handler WINS over the text handler for its
# type, but may DECLINE a shape it does not cover yet by returning undef —
# the text emitter then runs exactly as before.  Convention: a form handler
# must decline BEFORE causing any side effect (gensym counters, _emit,
# environment mutation), because the text path re-runs the node from
# scratch.  A type whose text handler has been deleted must never decline.
has form_handlers => (
  is      => 'ro',
  lazy    => 1,
  builder => '_build_form_handlers',
);

# The node types that have a NAMED emitter — as opposed to a binary
# operator, which is dispatched by its operator text (gen_binary_op_form).
# This is the key set of the pre-E2 text `handlers` table; the table and the
# last text emitter it named are gone (#303 s390, Phase A4 s411).  The SET
# still has to exist: `!$NAMED_TYPE{...}` is the "this type is a binary
# operator" test at the dispatch site, and a named type that fell out of it
# would be handed to gen_binary_op_form under its own name.
my %NAMED_TYPE = map { $_ => 1 } qw(
  funcall methodcall ref_funcall prefix_op postfix_op
  a_acc h_acc a_ref_acc h_ref_acc
  slice_a_acc slice_h_acc kv_slice_h_acc kv_slice_a_acc
  arr_init hash_init progn tree_val filehandle readline
  glob backtick anon_sub func_ref inline_lambda glob_slot
);

sub _build_form_handlers {
  my $self = shift;
  return {
    'funcall'          => \&gen_funcall_form,
    'methodcall'       => \&gen_methodcall_form,
    'ref_funcall'      => \&gen_ref_funcall_form,
    'prefix_op'        => \&gen_prefix_op_form,
    'postfix_op'       => \&gen_postfix_op_form,
    'tree_val'         => \&gen_tree_val_form,
    'ternary'          => \&gen_ternary,
    'string_concat'    => \&gen_string_concat,
    'array_str_interp' => \&gen_array_str_interp,
    'func_ref'         => \&gen_func_ref_form,
    'arr_init'         => \&gen_array_init_form,
    'hash_init'        => \&gen_hash_init_form,
    'a_acc'            => \&gen_array_access_form,
    'h_acc'            => \&gen_hash_access_form,
    'a_ref_acc'        => \&gen_array_ref_access_form,
    'h_ref_acc'        => \&gen_hash_ref_access_form,
    'slice_a_acc'      => \&gen_array_slice_form,
    'slice_h_acc'      => \&gen_hash_slice_form,
    'kv_slice_h_acc'   => \&gen_kv_hash_slice_form,
    'kv_slice_a_acc'   => \&gen_kv_array_slice_form,
    'progn'            => \&gen_progn_form,
    'inline_lambda'    => \&gen_inline_lambda_form,
    'glob'             => \&gen_glob_form,
    'backtick'         => \&gen_backtick_form,
    'readline'         => \&gen_readline_form,
    'filehandle'       => \&gen_filehandle_form,
    'glob_slot'        => \&gen_glob_slot_form,
  };
}

# Runtime built-in names (from pcl-runtime.lisp export list, p- prefix stripped).
# These get the p- prefix in generated code; user-defined subs get p-.
my %RUNTIME_NAMES = map { $_ => 1 } qw(
  ! != !~ $ % %= && * ** **= *= + - -d -e -f -r -s -w -x -z . .. ... .= / // //= /= < << <<=
  -l -p -S -b -c -t -u -g -k -o -O -R -W -X -T -B -M -A -C
  <= <=> == =~ > >= >> >>= abs and and-assign aref aref-box aref-deref array-= array-init
  array-last-index aslice atan2 backslash backtick binmode bit-and bit-and= bit-not bit-or
  bit-or= bit-xor bit-xor= bless box box-p box-value break caller can cast-$ cast-% cast-@
  chain-cmp chdir chmod chomp chop chr close closedir coderef-defined-p coderef-exists-p
  continue cos crypt cwd decf declare-sub defined defpackage delete delete-array delete-array-slice
  delete-hash-slice delete-kv-hash-slice die do each ensure-arrayref ensure-hashref env-get
  env-set eof eval eval-block eval-direct exception exception-object exists exists-array exit
  exp fc fcntl fileno flock flatten flatten-args for foreach fork wait waitpid getppid kill exec
  getpgrp setpgrp getpriority
  funcall-ref get-class get-coderef getc getcwd
  getgrent getgrgid getgrnam endgrent setgrent
  getpwent getpwuid getpwnam endpwent setpwent getlogin
  gethash gethash-box gethash-deref glob glob-assign glob-copy glob-slot glob-undef-name gmtime
  grep hash hash-= hex hslice if incf index int isa join keys kv-aslice kv-hslice last last-dynamic lc
  link symlink readlink chown utime lock
  lcfirst length let list-= list-x local-glob localtime log lstat make-typeglob map method-call
  alarm mkdir my my-= next not oct open sysopen opendir or or-assign ord our pack pipe pop pos post++ post-- pre++
  pre-- print printf prototype push quotemeta rand read readdir readline redo ref reftype regex
  rename require require-file reset resolve-invocant class-invocant return reverse rewinddir rindex rmdir say
  evalbytes scalar scalar-= seek select set-array-length set_up_inc setf shift sin sleep sort splice split
  sprintf sqrt srand stat str-cmp str-eq str-ge str-gt str-le str-lt str-ne str-x str-x=
  string-concat study sub sub-defined sub-exists subst substr super-call sysread sysseek system syswrite
  socket socketpair bind connect listen accept send recv shutdown getsockname getpeername
  getprotobyname getprotobynumber setsockopt getsockopt
  getprotoent setprotoent endprotoent getservbyname getservbyport getservent
  setservent endservent gethostbyname gethostbyaddr gethostent sethostent endhostent
  getnetbyname getnetbyaddr getnetent setnetent endnetent
  telldir seekdir setpriority
  tell tie tie-proxy tie-proxy-p tie-proxy-saved-value tie-proxy-tie-obj tied time times tr
  truncate typeglob typeglob-name typeglob-p typeglob-package uc ucfirst umask undef undef-sub unless
  unlink unpack unshift untie until use values vec version-string wantarray warn weaken isweak
  while write formline xor ||
  overloaded overload-strval
  __pcl_set_prototype __pcl_set_attributes
);

# THE CALL-SITE NAMING RULE (#2100, #1611; docs/ir-spec.md §10-name): does a
# word the PROGRAM spelled as a call head (`NAME(...)`, `NAME LIST`) lower to
# the runtime's builtin (`p-NAME`) rather than to a sub (`pl-NAME`)?  Only when
# NAME is in the table above AND is a perl KEYWORD.  The table is the runtime's
# vocabulary, not perl's builtin list: beside `print` and `reverse` it holds
# internal operators (hash flatten box setf let regex aslice gethash ...), and
# a non-keyword word followed by `(` is a sub call in perl whether or not the
# compiler saw the sub declared -- Test::Deep installs `hash` through a
# COMPUTED glob write, which no declaration scan sees, and `hash($data)` must
# reach it.  A head the COMPILER builds (`__pcl_set_prototype`, ...) carries the
# `CORE::` marker (PExpr::_runtime_op_word) and is never asked this.  Read by
# cl_name and by Pl::Parser2::_rewrite_bareword_stmt (`study;` / `reset;` keep
# their builtin call), so the two cannot disagree.
# A FEATURE-GATED keyword (`say` `fc` `isa` `evalbytes`, Config::keyword_feature)
# is one only where its feature is in force (#4603): GATED_HERE, the call
# site's answer (ExprToCL::_gated_keyword_here), decides it; without a site the
# keyword answer stands.
sub source_call_is_builtin {
  my ($name, $gated_here) = @_;
  $name //= '';
  return 0 if !exists $RUNTIME_NAMES{$name};
  # (`isa` is a keyword only as the infix operator: `isa(...)` is the sub, one
  # a run-time `push @EXPORT` or glob write installed included, #7426.)
  return 0 if !Pl::PExpr::Config::is_call_head_keyword($name);
  my $feature = Pl::PExpr::Config::keyword_feature($name);
  return 1 if !defined $feature || !$gated_here;
  return $gated_here->($feature, $name) ? 1 : 0;
}

# Wantarray-sensitive built-ins: their RETURN VALUE depends on the caller's
# list-vs-scalar context, which they read at runtime from the *wantarray*
# dynamic var (e.g. `(if (eq *wantarray* t) <list> <scalar>)` in pcl-runtime).
# Because *wantarray* is the ENCLOSING SUB's context, a call to one of these in
# a statically-known context (the RHS of `my $x = …`, a boolean position, …)
# must bind *wantarray* to that static context or the sub's context leaks in
# (the recurring "wantarray leak" bug: `my $e = each %h` inside a list-context
# sub wrongly returns the (k,v) pair).  gen_funcall_form wraps every call to one of
# these in `(let ((*wantarray* t/nil)) …)` per the node's annotated context.
#
# INVARIANT (load-bearing since s510c, #2775): this set is the ONLY thing
# that binds a BUILT-IN's context -- a built-in outside it is emitted bare in
# every slot.  So it must list EVERY runtime builtin that reads *wantarray*
# (directly or through a helper); when you add such a builtin to
# pcl-runtime.lisp, add it here.  `readline` and `glob` here are the CALL
# spellings `readline($fh)` / `glob("...")`.
# (readline `<FH>` and the file-glob `<pat>` are separate PPI node types, not
# funcalls — they apply the same wrapper in gen_readline_form / gen_glob_form.)
my %WANTARRAY_SENSITIVE = map { $_ => 1 } qw(
  reverse localtime gmtime caller unpack each splice readdir
  getprotobyname getprotobynumber readpipe stat lstat
  getprotoent getservbyname getservbyport getservent
  gethostbyname gethostbyaddr gethostent
  getnetbyname getnetbyaddr getnetent
  select
  getpwnam getpwuid getpwent getgrnam getgrgid getgrent
  glob readline times
);

# THE LIST BUILDERS WHOSE LIST IS NOT ALWAYS READ: head => { the node's own
# annotated context => the head that stands for it there }; a context that is
# absent keeps the builder itself.  `scalar`: only the COUNT is read --
# `keys` / `values` are their container's key count (p-keys-count: one runtime
# form for both, perl's Perl_do_kv), map / grep count what their block hands
# on.  `void`: the value is DISCARDED, so no list is built (#8114):
# map / grep run their block for its effects, sort evaluates its list and
# calls no comparator, keys / values reset the iterator.  `inherit`: a
# `return` / valued tail, whose context only the RUN knows -- the -tail twin
# asks *wantarray* once, before the first element.
my %LIST_BUILDER_IN = (
  'p-map'    => { scalar => 'p-map-count',  void => 'p-map-void',   inherit => 'p-map-tail' },
  'p-grep'   => { scalar => 'p-grep-count', void => 'p-grep-void',  inherit => 'p-grep-tail' },
  'p-sort'   => { scalar => 'p-sort-void',  void => 'p-sort-void' },
  'p-keys'   => { scalar => 'p-keys-count', void => 'p-keys-count', inherit => 'p-keys-tail' },
  'p-values' => { scalar => 'p-keys-count', void => 'p-keys-count', inherit => 'p-values-tail' },
);

# Only exceptions that need different CL names than p-<perl-op>
# If not listed here, the CL name is p-<perl-name> (runtime) or p-<perl-name> (user)
my %OP_EXCEPTIONS = (
  # Bitwise operators - avoid confusion with CL's & and |
  '&'   => 'p-bit-and',
  '|'   => 'p-bit-or',
  '^'   => 'p-bit-xor',
  '~'   => 'p-bit-not',
  # Dotted string bitwise operators (always string, never numeric)
  '&.'  => 'p-str-bit-and',
  '|.'  => 'p-str-bit-or',
  '^.'  => 'p-str-bit-xor',
  '~.'  => 'p-str-bit-not',

  # Assignment variants with clearer names
  '='   => 'p-setf',
  '+='  => 'p-incf',
  '-='  => 'p-decf',

  # Compound assignment - bitwise
  '&='  => 'p-bit-and=',
  '|='  => 'p-bit-or=',
  '^='  => 'p-bit-xor=',
  '&.=' => 'p-str-bit-and=',
  '|.=' => 'p-str-bit-or=',
  '^.=' => 'p-str-bit-xor=',

  # Compound assignment - logical
  '&&=' => 'p-and-assign',
  '||=' => 'p-or-assign',

  # Logical XOR (Perl 5.40+): same precedence as ||, high-prec version of 'xor'
  '^^'  => 'p-xor',

  # Reference operator
  '\\'  => 'p-backslash',

  # Note: Sigil cast operators (@, %, $) are handled in gen_prefix_op_form
  # They can't be in OP_EXCEPTIONS because % is also the modulo operator

  # Operators with names that could conflict with user subs
  # (these are valid Perl identifiers, so code can define sub x, sub eq, etc.)
  'x'   => 'p-str-x',
  'x='  => 'p-str-x=',
  'lt'  => 'p-str-lt',
  'gt'  => 'p-str-gt',
  'le'  => 'p-str-le',
  'ge'  => 'p-str-ge',
  'eq'  => 'p-str-eq',
  'ne'  => 'p-str-ne',
  'cmp' => 'p-str-cmp',
);

# THE magic-lvalue builtin heads, and the base their write-through forms are
# named from.  ONE table, because two questions ask it and they used to spell
# the same four heads independently: `\substr(…)` / `\pos` / `\vec` / `\$#a`
# want the `-ref` form (a scalar ref to the live cell), and an `=~` target
# whose RHS WRITES wants the bare `-lvalue-cell` (the cell itself, which
# The SHORT-CIRCUIT operators: the value is one of the operands, in the
# operator's own context (gen_binary_op_form re-derives the right operand's),
# and neither operand is an lvalue (#5511: they are lowered as plain reads).
my %SHORT_CIRCUIT_OP = map { $_ => 1 } ('&&', 'and', '||', '//', 'or');

# do-regex-subst then writes through box-set).  Consumers: gen_prefix_op_form's
# `\` arm and _write_through_form.
my %MAGIC_LVALUE_BASE = (
  'p-substr'           => 'p-substr',
  'p-substr-bytes'     => 'p-substr-bytes',     # substr inside `use bytes` (#5642)
  'p-pos'              => 'p-pos',
  'p-vec'              => 'p-vec',
  'p-array-last-index' => 'p-arylen',
);

# THE BYTE TWINS (task #5642; docs/ir-spec.md "use bytes"): inside the
# LEXICAL region of `use bytes` a `length` / `substr` call names its twin,
# which counts the string's OCTETS (bytes::pl-length IS perl's bytes::length,
# one definition).  Every other operator under the pragma is listed
# (docs/not-supported.md ns-use-bytes).  Outside the region nothing changes.
our %BYTES_TWIN = ('p-length' => 'bytes::pl-length', 'p-substr' => 'p-substr-bytes');

# Magic/special variables that need specific CL output
# Maps Perl variable name to its CL representation
# Values are CLForms: atoms (plain strings) or single-level array forms for
# the compound entries — both leaf paths render via gen_symbol_form.
my %SPECIAL_VARS = (
  '$!'  => ['p-errno-string'],
  '$?'  => '$?',
  '$.'  => '|$.|',
  '$0'  => '$0',
  '$@'  => '$@',
  '$^O' => '|$^O|',
  '$^V' => '|$^V|',
  '$^X' => '|$^X|',
  '$^T' => '|$^T|',   # BASETIME - program start time (Unix seconds; used by -M/-A/-C)
  '$^S' => '|$^S|',   # Eval state: 0 runtime, 1 inside eval (bound by p-eval/-block)
  '$^I' => '|$^I|',   # INPLACE_EDIT - in-place edit extension (<> / perl -i)
  '$/'  => '|$/|',
  '$\\' => '|$\\\\|',   # $\ (ORS): backslash must be escaped INSIDE the |...| symbol;
                        # |$\| would escape the closing pipe -> unreadable form
  '$"'  => '|$"|',
  '$&'  => '|$&|',    # MATCH      - whole matched string
  '$`'  => '|$`|',    # PREMATCH   - text before the match
  q{$'} => q{|$'|},   # POSTMATCH  - text after the match
  # NB: do NOT map '$+' here — `$+{name}` is hash access on %+ (named captures);
  # a SPECIAL_VARS entry hijacks it.  Scalar `$+` (last-paren match) is rare; %+
  # is common.  The runtime |$+| var is still set by set-match-vars (harmless).
  '$|'  => '|$\||',
  '$;'  => '|$;|',
  '$,'  => '|$,|',
  '$]'  => '|$]|',
  # Process credentials — MUST be pipe-quoted: a bare $( / $) unbalances
  # the emitted form (op/groups.t read-error family, s310)
  '$<'  => '|$<|',
  '$>'  => '|$>|',
  '$('  => '|$(|',
  '$)'  => '|$)|',
  # Format/write special variables (rarely used; declare to prevent CL read errors)
  '$~'  => '|$~|',    # FORMAT_NAME
  '$='  => '|$=|',    # FORMAT_LINES_PER_PAGE
  '$-'  => '|$-|',    # FORMAT_LINES_LEFT
  '$%'  => '|$%|',    # FORMAT_PAGE_NUMBER
  '$:'  => '|$:|',    # FORMAT_LINE_BREAK_CHARACTERS
  '$^L' => '|$^L|',   # FORMAT_FORMFEED
  '$^A' => '|$^A|',   # ACCUMULATOR (for formline/write)
  '$^'  => '|$^|',    # FORMAT_TOP_NAME
  # @{^CAPTURE} (5.26+) is the last match's capture VALUES; the runtime keeps
  # it beside @-/@+ (set-capture-groups).  %{^CAPTURE} and %{^CAPTURE_ALL} are
  # perl SYNONYMS for %+ and %- — the same variable, so they map onto those two
  # rather than duplicating the state.  MUST be pipe-quoted: generated code
  # loads under :invert, where a bare all-caps token reads DOWN-cased and the
  # runtime's symbol is never found (task #412).
  '@{^CAPTURE}'      => '|@{^CAPTURE}|',
  '%{^CAPTURE}'      => '%+',
  '%{^CAPTURE_ALL}'  => '%-',
  # (Every caret entry above whose value is a plain CL symbol names a variable
  # the RUNTIME owns; runtime_owned_caret_syms below is that reading, and the
  # forward-declaration pass uses it so a file never re-declares one.  Since
  # #1804 `|@{^CAPTURE}|` is a SYMBOL MACRO, and proclaiming one special is a
  # load-time abort of the whole file rather than the no-op it used to be.)
  # ${^MATCH} and its two siblings: $& $` $' of a match compiled with /p
  # (task #1718); symbol macros of the runtime, like $& itself.
  '${^MATCH}'        => '|${^MATCH}|',
  '${^PREMATCH}'     => '|${^PREMATCH}|',
  '${^POSTMATCH}'    => '|${^POSTMATCH}|',
  # a ${^...} caret variable's stub (undef)
  '${^LAST_FH}'      => ['p-undef'],   # last filehandle used (Perl internal)
  # Lexical hints: $^H (hint bits) and %^H (hints hash). PCL does not model
  # compile-time hints, so these are inert always-bound empties — 0 and an empty
  # hash — so `$^H & MASK`, `\%^H` and `keys %^H` never crash with an unbound var.
  '$^H' => '|$^H|',
  '${^WARNING_BITS}' => '|${^WARNING_BITS}|',
  '%^H' => '|%^H|',
  # Remaining caret vars with runtime defvars.  These MUST be pipe-quoted:
  # generated code loads under :invert, so a bare `$^P` token (all-upper) reads
  # as the symbol `$^p` — never the runtime's |$^P| — and aborts unbound.
  '$^P' => '|$^P|',   # PERLDB - debugger flag
  '$^D' => '|$^D|',   # DEBUGGING flags
  '$^F' => '|$^F|',   # SYSTEM_FD_MAX
  '$^M' => '|$^M|',   # emergency memory pool
  '$^R' => '|$^R|',   # last (?{...}) result
  # $^E is $! on POSIX — the SAME variable, probed in both directions (set $!,
  # read $^E; set $^E, read $!), so it maps onto the errno accessor rather than
  # onto a cell of its own.  An inert cell would read "" after a failed syscall
  # where perl reads the strerror text: silent wrong, not a stub (task #571).
  '$^E' => ['p-errno-string'],
  '$^C' => '|$^C|',   # COMPILING — 0 at run time (PCL has no -c)
  '$^N' => '|$^N|',   # most-recently-closed participating capture group
  '$^W' => '|$^W|',   # global warnings flag (inert 0)
  '$['  => '|$[|',    # array base (always 0 since 5.30; inert)
);

# Generate CL operator/function name from Perl name
# - Package-qualified names (Foo::bar) → |Foo|::p-func (user method)
# - Operator exceptions → from %OP_EXCEPTIONS (all runtime → p-)
# - Runtime built-in functions → p-<name>  (from %RUNTIME_NAMES)
# - User-defined functions → p-<name>

sub cl_name {
  my $self       = shift;
  my $perl_name  = shift;
  my $for_funcall = shift // 0;  # 1 = being used as a function call, not an operator
  my $force_user  = shift // 0;  # 1 = &NAME(...) form: call the user sub, never a builtin
  # 1 = the source wrote `CORE::NAME`, which names the builtin UNCONDITIONALLY
  # (PExpr's normalize pre-pass strips the prefix and leaves the marker on the
  # token).  Without it, #2100's "a declared sub of a runtime-internal name is
  # the user's" rule caught `sub cwd { CORE::cwd() }` in lib/Cwd.pm and made it
  # call ITSELF.
  my $force_builtin = shift // 0;
  # The call site's head TOKEN, when the caller has one: a feature-gated
  # keyword asks where it stands (#4603, source_call_is_builtin).
  my $site_tok = shift;

  # Guard against undefined input
  return 'p-UNDEFINED' unless defined $perl_name && length($perl_name);

  # Check for operator exceptions — but NOT when generating a function call name.
  # e.g. `x()` calls user sub x, not the string-repetition operator p-str-x.
  return $OP_EXCEPTIONS{$perl_name} if !$for_funcall && !$force_user && exists $OP_EXCEPTIONS{$perl_name};

  # Leading :: means main:: (e.g. ::is → main::is)
  $perl_name =~ s/^::/main::/;

  # perl's PERL-4 package separator: `A'B` IS `A::B` (still valid in 5.40, the
  # oracle; deprecated in 5.38).  The runtime already reads a SYMBOLIC name
  # that way (%p-tick-package-seps) and the compiler has to agree, or the tick
  # ends up INSIDE a CL symbol — where `'` is the reader's quote character and
  # terminates the token: `pl-main'Backwards` reads as `(pl-main 'Backwards)`,
  # a call of an undefined sub, and in a quoted position it silently becomes
  # two arguments (task #550, found by #514's guard on perl-tests/sort.t:240).
  # An apostrophe in a perl identifier can only ever BE the separator, so the
  # rewrite is the whole rule; the lookahead is perl's own toker test.
  $perl_name =~ s/'(?=\w)/::/g;

  # Check for package-qualified name (Foo::bar or Foo::Bar::baz)
  if ($perl_name =~ /^(.+)::(.+)$/) {
    my ($pkg, $func) = ($1, $2);
    # CORE:: is Perl's built-in namespace — strip it and use the PCL built-in
    if ($pkg eq 'CORE') {
      return exists $RUNTIME_NAMES{$func} ? "p-$func" : "pl-$func";
    }
    # use overload introspection: overload::StrVal($obj), overload::Overloaded($obj)
    if ($pkg eq 'overload') {
      return 'p-overload-strval' if $func eq 'StrVal';
      return 'p-overloaded'     if $func eq 'Overloaded';
    }
    # Record package reference for pre-declaration
    $self->environment->add_referenced_package($pkg) if $self->environment;
    # Pipe-quote a package with ANY colon (Foo::Bar, but also the trailing-:
    # residue of odd names like a:::b) — a bare colon misreads as a package
    # marker and kills the whole file at load.
    my $cl_pkg = cl_pkg($pkg);
    return "${cl_pkg}::" . cl_sym("pl-${func}");
  }

  # Runtime built-in → p-prefix; user-defined sub → pl-prefix.
  # The `&NAME(...)` call form forces the user sub even when NAME is a builtin
  # (Perl's `&` sigil bypasses builtins/prototypes — e.g. a user `sub connect`
  # imported into main:: called as `&connect()`).
  # %RUNTIME_NAMES is NOT perl's builtin list: beside `print` and `reverse` it
  # holds the runtime's own internal operators (flatten, hash, aref, setf,
  # regex, box, cwd, reftype, …).  A CALL the program spells with such a name
  # is a sub call -- perl's rule for any non-keyword word followed by `(` or
  # used as a list operator, declared or not (`source_call_is_builtin`, the
  # one reading of the table; #2100 for a declared sub, #1611 for one a
  # computed glob write installs).  An OPERATOR spelling (`$for_funcall` 0:
  # `+`, `!`, `x`, ...) and a node the compiler synthesised (`$force_builtin`,
  # also the `CORE::NAME` spelling) are the runtime's.  A PERL KEYWORD still
  # wins over a declared sub, because that is what perl does (`sub reverse
  # {…}; reverse(…)` calls the builtin unless imported or `use subs`).
  # `$force_user` (the `&NAME(...)` sigil) already bypassed the table.
  if (!$force_user && exists $RUNTIME_NAMES{$perl_name}
      && ($force_builtin || !$for_funcall
          || source_call_is_builtin($perl_name, $site_tok
               ? sub { $self->_gated_keyword_here($site_tok, @_) } : undef))) {
    return "p-$perl_name";
  }
  # Inside a non-main package, qualify user-defined sub calls so SBCL's reader
  # resolves them in the right package (not MAIN, which is the load-time package).
  my $cur_pkg = ($self->environment && $self->environment->can('current_package'))
                  ? $self->environment->current_package()
                  : 'main';
  # gv.c: a forced-main identifier (INC ENV SIG STDIN ...) is main::'s sub
  # from every package -- qualified explicitly, since the section may be READ
  # in another package (#4163; the definition side: Parser::_qualified_sub_to_cl).
  return cl_pkg('main') . '::' . cl_sym("pl-$perl_name")
    if Pl::Environment::forced_main_name($perl_name);
  # Reader-safety net: a residual colon in the NAME position (e.g. the Word
  # `온ꪵ::` from a unicode stash access PPI can't tokenize as one Symbol)
  # would misread as a package marker — pipe-quote the whole symbol so a bad
  # shape fails as ONE undefined-function, never a whole-file read error.
  my $fn = $perl_name =~ /:/ ? "|pl-$perl_name|" : cl_sym("pl-$perl_name");
  if ($self->environment && $self->environment->must_spell_package($cur_pkg)) {
    my $cl_pkg = cl_pkg($cur_pkg);
    return "${cl_pkg}::${fn}";
  }
  return $fn;
}


# Helper: split a bare function name (from &funcname or &Pkg::funcname)
# into (package_string, plain_name_string).
# Used by exists/defined/undef &funcname codegen.
sub _split_func_sym {
  my ($self, $func_sym) = @_;
  my ($pkg, $name);
  if ($func_sym =~ /^(.+)::([^:]+)$/) {
    ($pkg, $name) = ($1, $2);
  } else {
    $pkg  = $self->environment ? ($self->environment->current_package // 'main') : 'main';
    $pkg  = 'main' if Pl::Environment::forced_main_name($func_sym);   # #4163
    $name = $func_sym;
  }
  return ($pkg, $name);
}


# Helper: if $arg_id is a prefix_op node whose operator is the `&` Cast
# (`&$var` / `&{expr}`), return the node-id of the coderef expression inside;
# undef otherwise.  Perl calls `&$f` (no parens) with the current @_, so the
# `&` prefix lowers to a CALL by default; the closed set of parents that
# instead want the coderef itself — \, defined, exists, undef, goto — use
# this to reach past the call and lower the mention themselves.
sub _amp_cast_operand_id {
  my ($self, $arg_id) = @_;
  return $self->_cast_operand_id($arg_id, '&');
}

# The same shape test for any SIGIL Cast: `*$x` / `*{EXPR}` answer for '*'
# (`defined *{EXPR}` asks whether the glob EXISTS, task #4301).
sub _cast_operand_id {
  my ($self, $arg_id, $sigil) = @_;
  my $arg_node = $self->expr_o->get_a_node($arg_id);
  return undef unless $self->expr_o->is_internal_node_type($arg_node)
    && ($arg_node->{type} // '') eq 'prefix_op';
  my $k = $self->expr_o->get_node_children($arg_id);
  return undef unless @$k >= 2;
  my $op_node = $self->expr_o->get_a_node($k->[0]);
  return undef unless ref($op_node) eq 'PPI::Token::Cast'
    && $op_node->content() eq $sigil;
  return $k->[1];
}


# `\` applied to a `&`-MENTION is the SUB SLOT, never a call — and perl applies
# that per ELEMENT, so the rule has to be one reading (task #1681).  All three
# spellings of the mention (`&NAME` as one Symbol, `&$cr` and `&{EXPR}` as a
# `&`-Cast prefix_op) answer here; a mention WITH argument parens is a
# different node and correctly falls through to the call lowering, which is
# perl's own discriminator: `\(&foo)` is a CODE ref and `\(&foo())` is a
# SCALAR ref to the call's result (probed 5.40.3).  Callers: the bare `\&foo`
# operand, the one-element `\(&foo)`, and every element of `\(&foo, &bar)` —
# before this was shared, only the bare spelling had it, so `\(&foo)` CALLED
# foo with the caller's @_ and took a ref to the result.
sub _backslash_amp_ref_form {
  my ($self, $operand_id) = @_;
  my $operand_node = $self->expr_o->get_a_node($operand_id);
  if (ref($operand_node) eq 'PPI::Token::Symbol'
      && $operand_node->content() =~ /^&(.+)$/) {
    my $cl_func = $self->cl_name($1, 1, 1);
    return ['p-backslash-sub', "'$cl_func"];
  }
  my $amp_id = $self->_amp_cast_operand_id($operand_id);
  return undef unless defined $amp_id;
  my $saved = $self->lvalue_context;
  $self->lvalue_context(1);
  my $inner = $self->gen_node_form($amp_id);
  $self->lvalue_context($saved);
  # p-backslash-sub-ref, not (p-backslash (p-get-coderef …)): a NAME with no
  # body is late-bound exactly as `\&NAME` is (task #517).  p-get-coderef
  # answers NIL there, and the \-wrap made that a SCALAR ref whose call
  # reached AUTOLOAD with an empty name.
  return ['p-backslash-sub-ref', $inner];
}


# The SUB a `&`-MENTION names — `&NAME` / `&Pkg::NAME` as one Symbol token
# (#387, s414: `exists`, `defined` and `undef` each spelled this).  Returns
# the split package and name, or () when ARG is not that shape.  Its sibling
# spelling, `&{EXPR}` / `&$cref`, is _amp_cast_operand_id above — which the
# `undef` arm already used while `exists`/`defined` open-coded the same walk.
sub _amp_sub_name {
  my ($self, $arg_id) = @_;
  my $node = $self->expr_o->get_a_node($arg_id);
  return () unless ref($node) eq 'PPI::Token::Symbol';
  my $sym = $node->content();
  return () unless $sym =~ /^&(.+)$/;
  return $self->_split_func_sym($1);
}


# Main entry point: generate CL code from AST
sub generate {
  my $self    = shift;
  my $node_id = shift // $self->expr_o->root;

  # ONE dialect (Phase A4): the text entry is the FORM entry, printed flat —
  # E2 made the two byte-identical, so every text caller (v1's statement
  # layer, the constant/default compiles, the re-entrant string compiles)
  # now runs the same generator as Parser2.
  return ($self->indent_str x $self->indent_level)
       . Pl::CLForm::to_flat($self->gen_node_form($node_id));
}

# The text entry for a hash ELEMENT's subscript compiled on its own -- the v1
# seam's `local $h{KEY}` forms (Pl::Parser::_subscript_key_expr): the key goes
# through _hash_key_form, the one subscript-key rule every other element
# access takes (a bare array keys on its COUNT, #3865; task #4062).
sub generate_hash_key {
  my ($self, $node_id) = @_;
  return Pl::CLForm::to_flat($self->_hash_key_form($node_id));
}

# The CL symbols that a `${^NAME}`-shaped perl variable resolves to when the
# RUNTIME owns it — i.e. every %SPECIAL_VARS caret entry whose value is a plain
# CL symbol, not a compound form.  ONE reading, because two passes need it and
# they must agree: the leaf renderer (which maps the name to the symbol) and
# Parser2's forward-declaration scan (which must NOT re-declare it).  The scan
# sees only the emitted TEXT, and `|@{^CAPTURE}|` looks exactly like the
# `|${^MPE}|` of an ordinary unknown caret global there.
sub runtime_owned_caret_syms {
  my %syms;
  for my $name (keys %SPECIAL_VARS) {
    next if $name !~ /^[\$\@\%]\{\^/;
    my $v = $SPECIAL_VARS{$name};
    next if ref $v;                      # a compound form, not a symbol
    $syms{$v} = 1;
  }
  return \%syms;
}


# `$#arr` → the CONTAINER name to take the last index of.  Both leaf emitters
# (form and text) carried their own copy of this; the copies also both missed
# %SPECIAL_VARS, so a MAGIC container came out bare — and a bare all-caps token
# reads DOWN-cased under :invert, so `$#{^CAPTURE}` aborted the load unbound
# instead of answering -1 (task #412).
#   $#arr      → @arr
#   $#A::ISA   → A::@ISA        (the @ goes AFTER the package prefix)
#   $#{^CAPTURE} → |@{^CAPTURE}|
# state-renamed arrays follow their rename, as before.
sub _array_index_container {
  my ($self, $content) = @_;
  # A FOREIGN-qualified runtime global (task #700): `$#foo::INC` is the last
  # index of foo's @INC, and the CL-ordered `foo::@INC` below would read the
  # symbol INHERITED from :pcl — main's.  Answer the same form the aggregate
  # spelling emits, flattened, so both callers (form element and text) work.
  if ($content =~ /^\$#(.+)$/) {
    if (my $f = _foreign_runtime_global_form('@' . $1)) {
      return Pl::CLForm::to_flat($f);
    }
  }
  $content =~ s/^\$#(.*)::(.+)$/$1\::\@$2/
      || $content =~ s/^\$#/\@/;
  if ($self->environment) {
    my $renames = $self->environment->state_var_renames;
    $content = $renames->{$content} if $renames && exists $renames->{$content};
  }
  my $special = $SPECIAL_VARS{$content};
  return $special if defined $special && !ref $special;
  # THE #418 SPELLING (s425 review fix): this site built the array token BARE —
  # `@Ｘ` read back NFKC-folded as `@X` ("The variable @X is unbound", code
  # and strings alike), and a MULTI-segment package, `$#Foo::Bar::x`, emitted
  # `Foo::Bar::@x`, which the reader cannot even READ (the file died at load;
  # ASCII, pre-existing).  cl_pkg/cl_sym spell both halves the way every other
  # emitter does: `|Foo::Bar|::@x`, `|@Ｘ|`; identity on single-segment ASCII.
  return cl_pkg($1) . '::' . cl_sym($2) if $content =~ /^(.*)::(\@.+)$/;
  return cl_sym($content);
}

# Generate code for a single node
sub gen_node {
  my ($self, $node_id) = @_;
  # ONE dialect (Phase A4): the flat print of the FORM emitter.  Every
  # "I want this node as text" site (a container symbol, a filehandle word,
  # a method name, the v1 statement layer through generate()) reads the same
  # generator Parser2 does; the text emitters that used to live behind this
  # entry are gone.
  return Pl::CLForm::to_flat($self->gen_node_form($node_id));
}


# E2: form-of-node, for CONVERTED emitters generating their children.
# Returns the child's CLForm when its emitter is converted (and does not
# decline), otherwise the child's v1 text embedded as an opaque raw atom —
# so a converted parent over unconverted children still reproduces v1's
# bytes exactly under to_flat, and under the real printer once the seam
# root goes structural (E2.final).
sub gen_node_form {
  my $self    = shift;
  my $node_id = shift;

  # An operand that an operator hands on as the place it is (_place_arms)
  if (my $arm = $self->{_arm_need} && $self->{_arm_need}{$node_id}) {
    local $self->{_arm_need}{$node_id};
    return $self->place_form($self->_place_of($node_id), @$arm);
  }
  my $node = $self->expr_o->get_a_node($node_id);
  # The target of an assignment that is a CALL (_with_call_targets, #6979)
  return $self->_call_target_form($node_id)
    if $self->{_call_targets} && $self->{_call_targets}{$node_id};
  if ($self->expr_o->is_internal_node_type($node)) {
    my $type = $node->{type};
    my $kids = $self->expr_o->get_node_children($node_id);
    if (my $fh = $self->form_handlers->{$type}) {
      my $form = $fh->($self, $node, $node_id, $kids);
      return $form if defined $form;
    }
    # Internal-node-typed binary op (type not a named handler) → form emitter.
    if (!$NAMED_TYPE{$type}) {
      my $form = $self->gen_binary_op_form($type, $kids, $node_id);
      return $form if defined $form;
    }
    # No form emitter took this node.  Rule 12: a missing case DIES — there is
    # no text emitter to fall back to any more (Phase A4), and a decline here
    # was always a compiler gap; _parse_expression_form turns the die into the
    # announced PARSE-ERROR drop.
    die "PCL internal: no form emitter for expression node type '$type'\n";
  }
  # A PPI::Token::Operator/Word WITH children is a binary op, NOT a leaf →
  # the binary-op form emitter.  A genuine leaf (no children) goes to
  # gen_leaf_form; a leaf it does not cover DIES below (rule 12 — since
  # Phase A4 there is no text emitter to fall back to).
  my $kids = $self->expr_o->get_node_children($node_id) || [];
  if (@$kids
      && (ref($node) eq 'PPI::Token::Operator' || ref($node) eq 'PPI::Token::Word')) {
    my $form = $self->gen_binary_op_form($node->content(), $kids, $node_id);
    return $form if defined $form;
  }
  if (!@$kids && defined(my $lf = $self->gen_leaf_form($node))) {
    # `&NAME` with no argument list is a CALL (the caller's @_, #2632): it is
    # bound by its node's context like any sub call (#2861).
    return $self->_amp_call_ctx_form($lf, $node_id)
      if ref $lf eq 'ARRAY' && $lf->[0] eq 'p-amp-call';
    # A bareword asked of the IMAGE is a CALL when the sub exists, so it is
    # bound by its node's context exactly as the call it stands for (#6148).
    return $self->_image_bareword_ctx_form($lf, $node_id)
      if ref $lf eq 'ARRAY' && $lf->[0] eq 'p-bareword-value';
    return $lf;
  }
  my $desc = ref($node) ? ref($node) . ':' . (eval { $node->content } // '?')
                        : "scratch:$node";
  die "PCL internal: no form emitter for expression leaf " . substr($desc, 0, 60) . "\n";
}

# E2 leaf conversion (docs/v2-endgame-plan.md E2.1, literal/sym frontier):
# CLForm for a converted leaf token, or undef to decline (→ raw v1 text).
# Converted: Symbol/Magic genuine atoms, string/heredoc/word/operator/cast
# atoms, the Number family, $#arr (ArrayIndex), and m// / qr// regex leaves
# (both non-interpolated → (p-regex …)/(pcl::p-qr …) and interpolated →
# (pcl::p-regex-from-parts …)), and s/// / tr/// (gen_substitution_form /
# gen_transliteration_form; the /e-lambda body stays a raw atom until the
# inline_lambda step).  Declines (→ text path): Symbol/Magic compounds
# (stash/typeglob/&sub/errno).  Byte-for-byte gen_leaf's shapes.
# THE ONE NUMERIC-LITERAL WRITER (gen_leaf_form and gen_leaf both call it;
# they were two copies).  An integer LITERAL perl's tokenizer cannot hold as
# an IV/UV is an NV in perl -- at compile time, before any arithmetic (#2016,
# ir-spec §3.6a): a decimal literal above 18446744073709551615 (or, with the
# minus folded into the token, below -18446744073709551615 -- the minus is
# perl's negation, arithmetic), and a hex / octal / binary literal above 64
# bits.  Such a literal is written as the DOUBLE
# perl holds (perl's own numification computes it, here, at transpile time).
# ARITHMETIC that crosses the boundary stays exact (#1513, not-supported).
sub _number_literal_form {
  my ($self, $node) = @_;
  my $ref = ref($node);
  my $num = $node->content();

  # Version strings: v1.20.300 / 256.65.258 → (p-version-string N N N).
  if ($ref =~ /::Version$/ || $num =~ /^v(\d[\d._]*)$/) {
    my $vpart = $num;
    $vpart =~ s/^v//;
    $vpart =~ s/_//g;   # v1.2_3 == v1.23: underscores are digit separators
    return ['p-version-string', split /\./, $vpart];
  }
  # Radix literals → CL #x / #b / #o (optional leading - → (- …)).
  for my $rx ([qr/^(-?)0[xX]([0-9a-fA-F_]+)$/, 'x', 16, 4],
              [qr/^(-?)0[bB]([01_]+)$/,       'b', 64, 1],
              [qr/^(-?)0[oO]([0-7_]+)$/,      'o', 22, 3],
              [qr/^(-?)0([0-7_]+)$/,          'o', 22, 3]) {
    my ($re, $letter, $maxd, $bits) = @$rx;
    next if $num !~ $re || $num eq '0';
    my ($sign, $d) = ($1, $2); $d =~ s/_//g;
    no warnings;   # perl's own "Integer overflow" note is not the transpiler's
    return _wide_literal_double($sign, oct($letter eq "o" ? "0$d" : "0$letter$d"))
      if _radix_beyond_64($d, $letter);
    return $sign ? ['-', "#$letter$d"] : "#$letter$d";
  }
  $num =~ s/_//g;
  if ($num =~ /\A-?0*(\d+)\z/ && _decimal_beyond_uv($1)) {
    return _wide_literal_double('', 0 + $num);
  }
  if ($num =~ /[eE.]/) {
    my $val = eval($num);
    if (defined $val) {
      return ['p-double-inf']      if $val == 9**9**9;
      return ['p-double-inf', 't'] if $val == -(9**9**9);
    }
  }
  return $num;
}

# A decimal integer literal's MAGNITUDE (no sign, no leading zeros) beyond
# perl's UV_MAX.  The sign does not count: perl's tokenizer never sees a
# negative literal -- `-9223372036854775809` is a UV NEGATED, i.e.
# arithmetic, which stays exact under #1513 (op/64bitint.t compares exactly
# such values; measured s523b).
sub _decimal_beyond_uv {
  my ($d) = @_;
  my $lim = '18446744073709551615';
  return length($d) > length($lim)
      || (length($d) == length($lim) && $d gt $lim) ? 1 : 0;
}

# A hex / binary / octal literal's digits beyond 64 bits.
sub _radix_beyond_64 {
  my ($d, $letter) = @_;
  $d =~ s/^0+(?=.)//;
  return length($d) > 16 ? 1 : 0 if $letter eq 'x';
  return length($d) > 64 ? 1 : 0 if $letter eq 'b';
  return length($d) > 22 || (length($d) == 22 && $d gt '1777777777777777777777') ? 1 : 0
    if $letter eq 'o';
  die "PCL: _radix_beyond_64: unknown radix '$letter'\n";
}

# The double a too-wide integer literal is in perl, as a CL float literal.
sub _wide_literal_double {
  my ($sign, $v) = @_;
  no warnings;
  return $sign ? ['p-double-inf', 't'] : ['p-double-inf'] if $v == 9**9**9;
  my $t = sprintf '%.17g', $v;
  $t .= 'd0' if $t !~ /[eE.]/;
  return $sign ? "-$t" : $t;
}

sub gen_leaf_form {
  my ($self, $node) = @_;
  my $ref = ref($node);

  # Symbol / Magic — the frontier's heaviest leaves ($x/@a/%h, magic vars,
  # package-qualified, renamed).  gen_symbol_form returns atoms for genuine
  # variables and single-level array forms for the compound cases (stash /
  # typeglob / &sub-with-callers-args / errno).  Never declines.
  if ($ref eq 'PPI::Token::Symbol' || $ref eq 'PPI::Token::Magic') {
    return $self->gen_symbol_form($node);
  }

  # String literals (Quote::Single/Double/Literal/Interpolate — NOT
  # QuoteLike:: qr//, whose gen_leaf has non-idempotent regex side effects):
  # the form entry, so a literal with surrogate/non-char codepoints comes
  # back as the structural (concatenate 'string … (string (code-char N)) …)
  # instead of raw text (task #78 residue).  Mirrors gen_leaf's Quote branch
  # exactly (content → convert_perl_string).  An interpolated string is a
  # string_concat NODE (already converted), never one of these leaves.
  if ($ref =~ /^PPI::Token::Quote::/) {
    my $f = $self->convert_perl_string_form($node->content());
    # Unknown-format fallthrough returns the token text as-is; a paren-shaped
    # ATOM there is not a form — decline to the text path (belt-and-braces).
    return undef if !ref $f && $f =~ /^\(/;
    return $f;
  }
  # A HEREDOC is a string literal like any other and goes through the ONE
  # writer (task #1212), which since `p-esc` returns a FORM whenever the body
  # holds a control character — and a heredoc body always does.  It used to
  # ride the atom arm below, whose `starts with "(" → decline` guard would
  # send every heredoc to the v1 text path.
  if ($ref eq 'PPI::Token::HereDoc') {
    return _cl_string_literal_form(join('', $node->heredoc()));
  }

  # The ONE Word leaf whose answer is a FORM, not an atom: a qualified
  # bareword the classifier could not place, which asks the image at run time
  # (PExpr::_uncalled_word_token, #1996).  It has to be read here rather
  # than through gen_leaf, whose Word arm declines anything starting with "(".
  if ($ref eq 'PPI::Token::Word' && $node->{_bareword_runtime}) {
    return ['p-bareword-value', _cl_string_literal_form($node->content() // '')];
  }

  # Pure atom leaves: barewords and operator tokens.  gen_leaf for
  # these is pure and its output is always an atom (a "…" literal, a
  # bareword, a number, an operator string), so it never starts with "(" —
  # the guard below is belt-and-braces only, and there is no double-run risk
  # because these never decline.
  if ($ref eq 'PPI::Token::Word'
      || $ref eq 'PPI::Token::Operator'
      || $ref eq 'PPI::Token::Cast') {   # deref sigil (@/%/$/\/&/*): bare content atom
    my $s = $self->gen_leaf($node);
    return undef if $s =~ /^\(/;
    return $s;
  }

  # $#arr / $#Pkg::arr → (p-array-last-index @arr).  Single-level form; the
  # only gen_leaf side effect is an idempotent state-var-rename lookup, so
  # re-deriving the transformed container atom here is safe.
  if ($ref eq 'PPI::Token::ArrayIndex') {
    return ['p-array-last-index', $self->_array_index_container($node->content())];
  }

  return $self->_number_literal_form($node) if $ref =~ /^PPI::Token::Number/;

  # Match m// and qr// regex leaves convert, both non-interpolated and
  # interpolated.  Non-interp → a single-level (p-regex "…") / (pcl::p-qr "…")
  # (content re-escaped).  Interp → (pcl::p-regex-from-parts PAT "flags") where
  # PAT is _gen_interp_regex_pattern's CLForm ("…"/$var/(p-aref …)/(p-gethash …)
  # / (p-string-concat …)).  _parse_regex_content and _has_regex_interpolation
  # are pure; _gen_interp_regex_pattern lowers each reference through a
  # sub-compile whose only side effects are the environment's idempotent
  # set-adds (referenced packages, caret globals) — and this branch never
  # declines, so it runs exactly once per node either way.  s/// and tr/// via
  # gen_substitution_form / gen_transliteration_form (never decline, so their
  # side effects — the /e sub-compile — run exactly once).
  return $self->_regex_literal_form($node, 1)
    if $ref eq 'PPI::Token::QuoteLike::Regexp';
  return $self->gen_substitution_form($node)
    if $ref eq 'PPI::Token::Regexp::Substitute';
  return $self->gen_transliteration_form($node)
    if $ref eq 'PPI::Token::Regexp::Transliterate';
  return $self->_regex_literal_form($node, 0)
    if $ref =~ /^PPI::Token::Regexp/;

  return undef;   # decline: not a converted leaf type (never fires on the
                  # corpus — safety net, verified s304 census)
}


# Generate code for leaf nodes (literals, variables)
# THE ONE REGEX-LITERAL BUILDER (task #1210; ir-spec §10 regex row).
#
# A m// or qr// literal lowers to the STRUCTURED keyword form
#
#   (p-regex   :pat "…" :flags "…" :tier :native)          non-interpolated m//
#   (pcl::p-qr :pat "…" :flags "…" :tier :native)           non-interpolated qr//
#   (pcl::p-regex-from-parts :pat FORM :flags "…" :tier :dynamic)   interpolated
#
# instead of the delimited source text it used to carry
# (`(p-regex "/pat/i")`) — friction §3.3: joining the parts back into `/…/`
# threw away structure PPI had already separated, and made every consumer
# (this runtime included) re-implement perl's delimiter/flag scan.
#
# It is ONE function because it was FOUR (gen_leaf and gen_leaf_form each had
# an m// arm and a qr// arm, byte-identical but for the head symbol) — rule 11:
# the `:tier` fact would otherwise have had to be added in four places.
# `:pat` and `:flags` go out through `_cl_string_literal_form`, the one string
# writer, so a pattern holding a control character or an unrepresentable code
# point is escaped like any other literal (`p-esc` / `p-literal-string`)
# instead of being written raw — the #419 hole in regex literals, closed by
# the routing rather than by a second escaper.
sub _regex_literal_form {
  my ($self, $node, $is_qr) = @_;
  my ($pattern, $flags, $delim) = _parse_regex_content($node->content(), $is_qr);
  # `use re '/FLAGS'` in force here ORs its default modifiers in (#4042) --
  # before the /x reading below, so the scanner sees a pragma /x too.
  $flags = _re_default_flags($flags, $node);
  $pattern = _named_char_pattern($pattern, ($flags // '') =~ /x/ ? 1 : 0);
  # #5402 (s543m): the `unicode_strings` feature (a `use v5.12`+ bundle) is
  # the default CHARSET modifier /u where no charset letter is written or
  # defaulted -- perl's qr stringifies `(?^u:b)`.  PCL's engine matches with
  # Unicode rules anyway, so the letter matters for the qr's STRING (printed,
  # compared, a hash key, interpolated into another pattern): a qr only.
  $flags .= 'u' if $is_qr && ($flags // '') !~ /[adlu]/ && $self->_unicode_strings_here($node);
  # A case escape (\Q \U \L \F \E \u \l) is applied HERE, where the literal is
  # compiled -- never by the runtime (#3510, #2501): a pattern whose escapes
  # fold away entirely stays a literal; one that quotes a run-time value is an
  # interpolated pattern like any other.
  # The EXTENDED flag decides what a `#` is to the interpolation scanner
  # (task #3856): the op's trailing modifiers, never an inline (?x).
  my $x = ($flags // '') =~ /x/ ? 1 : 0;
  # A run-time pattern's head: an interpolated qr is a FRESH Regexp object per
  # evaluation (p-qr-from-parts, task #4060), a match op is not.
  my $dyn_head = $is_qr ? 'pcl::p-qr-from-parts' : 'pcl::p-regex-from-parts';
  if (my $cm = $self->_regex_case_mod_pattern($pattern, $delim, $node, $x)) {
    if (!ref $cm->[0]) {
      $pattern = $cm->[0];
    } else {
      return [$dyn_head,
              ':pat',   $cm->[0],
              ':flags', _cl_string_literal_form($flags),
              ':tier',  ':dynamic'];
    }
  }
  elsif (_delim_interpolates($delim) && _has_regex_interpolation($pattern, $x)) {
    # An interpolated pattern is not known until run time, so the TIER is a
    # run-time question for a target: `:dynamic` is a declared absence, never
    # a guess (Pl::RegexTier's header).
    return [$dyn_head,
            ':pat',   $self->_gen_interp_regex_pattern($pattern, $x, $node),
            ':flags', _cl_string_literal_form($flags),
            ':tier',  ':dynamic'];
  }
  return [($is_qr ? 'pcl::p-qr' : 'p-regex'),
          ':pat',   _cl_string_literal_form($pattern),
          ':flags', _cl_string_literal_form($flags),
          ':tier',  Pl::RegexTier::tier_keyword($pattern, $flags)];
}

# The modifier letters of an s/// or tr/// literal, as ONE string in the same
# `:flags` slot the match literals use.  PPI collapses `/xx` to a single `x`
# (measured s470bq), so `sort keys` is always distinct single letters and the
# runtime's per-letter conversion reproduces the old `map { ":$_" }` keyword
# list exactly.
sub _mod_letters { my ($mods) = @_; return join '', sort keys %$mods }

# The pattern literal NODE's modifier letters OWN with the lexically scoped
# `use re '/FLAGS'` defaults merged in (task #4042) -- the one reading is
# Pl::Parser2::re_merge_default_flags (the `use re` scope walk it shares with
# `use re 'eval'`).  A node that is not a PPI element in a document (a
# fragment's token) has no scope to read and keeps OWN.
sub _re_default_flags {
  my ($own, $node) = @_;
  return $own unless ref $node && eval { $node->isa('PPI::Element') };
  require Pl::Parser2;
  return Pl::Parser2::re_merge_default_flags($own, $node);
}

# The first PPI element in the expression subtree ID (depth first), or undef:
# the token a lexical-scope question about an OPERATOR is asked through.
sub _scope_token {
  my ($self, $id) = @_;
  return undef unless defined $id;
  my $n = $self->expr_o->get_a_node($id);
  return $n if ref $n && eval { $n->isa('PPI::Element') };
  for my $c (@{ $self->expr_o->get_node_children($id) || [] }) {
    my $t = $self->_scope_token($c);
    return $t if $t;
  }
  return undef;
}

# Parse a regex token content into (pattern_content, flags).
# Works for /pat/flags, m/pat/flags, m{pat}flags, qr/pat/flags, qr{pat}flags, etc.
# $is_qr: 1 if token starts with 'qr', 0 otherwise.
# `\N{NAME}` in a PATTERN literal (task #1494): perl's regex compiler resolves
# it when the literal compiles, with the charnames in force -- so it is
# resolved HERE, by charname_string (perl's own), and handed to the run-time
# rewriter as `\x{HEX}` (a named sequence as a group of them): the character
# written as itself could be a metacharacter (`\N{FULL STOP}` is a dot).  A
# counted `\N{3,4}`, `\N{U+HEX}` and an escaped backslash are left alone (the
# rewriter owns them, and a name only a RUN-TIME pattern holds), and so is a
# pattern COMMENT -- perl does not resolve a name there; the comments are the
# ONE scanner's (Pl::InterpScan::comment_spans), keyed on the op's /x.
sub _named_char_pattern {
  my ($pat, $x) = @_;
  return $pat if index($pat, '\\N{') < 0;
  my %skip = map { ($_->[0] => $_->[1]) }
             @{ Pl::InterpScan::comment_spans($pat, in_regex => 1, x => $x) };
  my ($out, $i, $n) = ('', 0, length $pat);
  while ($i < $n) {
    if (exists $skip{$i}) { $out .= substr($pat, $i, $skip{$i} - $i); $i = $skip{$i}; next }
    my $c = substr($pat, $i, 1);
    if ($c ne '\\') { $out .= $c; $i++; next }
    if (substr($pat, $i, 3) eq '\\N{') {
      my $close = index($pat, '}', $i + 3);
      my $body = $close > 0 ? substr($pat, $i + 3, $close - $i - 3) : '';
      if ($close > 0 && $body =~ /[A-Za-z]/ && $body !~ /\A\s*U\+/) {
        my @cp = map { ord } split //, charname_string($body);
        my $hex = join '', map { sprintf '\\x{%X}', $_ } @cp;
        $out .= @cp > 1 ? "(?:$hex)" : $hex;
        $i = $close + 1;
        next;
      }
    }
    $out .= substr($pat, $i, 2);
    $i += 2;
  }
  return $out;
}

sub _parse_regex_content {
  my ($content, $is_qr) = @_;
  my $prefix_len = $is_qr ? 2 : 0;
  $prefix_len++ if !$is_qr && $content =~ /^m/;
  # Perl allows whitespace between the operator and its delimiter: `qr //`
  $prefix_len++ while $prefix_len < length($content)
    && substr($content, $prefix_len, 1) =~ /\s/;
  my $open_ch = substr($content, $prefix_len, 1);
  my %pairs = ('{' => '}', '(' => ')', '[' => ']', '<' => '>');
  my $close_ch = $pairs{$open_ch} // $open_ch;
  my $end_pos = rindex($content, $close_ch);
  # THE LITERAL MUST BE TERMINATED (rule 12).  `rindex` finds the LAST
  # occurrence, so for an unterminated literal it lands on the OPENING
  # delimiter (or on nothing at all): `$foo = /` arrives as the two characters
  # `/` + newline, and the naive arithmetic below then reads an EMPTY pattern
  # with the tail as FLAGS -- an empty pattern matches, so `eval '$foo = /'`
  # returned 1 where perl raises "Search pattern not terminated" (probed
  # 5.40.3: ret=undef, that text in $@).  The parse became load-bearing when
  # the emission moved to the keyword form, so the missing case must say so
  # instead of inventing a pattern the program then matches against.  perl's
  # own text, because it is free here and it is the accurate diagnosis.
  die "Search pattern not terminated\n" if $end_pos <= $prefix_len;
  my $pattern = Pl::InterpScan::undelimit(
    substr($content, $prefix_len + 1, $end_pos - $prefix_len - 1),
    $open_ch, $close_ch, keep_brackets => 1);
  my $flags = substr($content, $end_pos + 1);
  return ($pattern, $flags, $open_ch);
}

# Does a quote-like construct with this OPENING DELIMITER interpolate?
# A SINGLE-QUOTED one does not, and that is a delimiter fact, not a content
# fact: `m'$x'`, `qr'$x'` and `s'$x'$y'` are literal in perl exactly as '…' is
# (probed 5.40.3 — `'m$xn' =~ s'$x'Q'` leaves the string alone, and `s'(A)'$1'`
# writes the two characters `$1`).  One predicate for every gate, so the three
# regex sites and the s/// replacement cannot disagree about it.
sub _delim_interpolates {
  my ($open_ch) = @_;
  return (defined $open_ch && $open_ch eq "'") ? 0 : 1;
}

# The two delimiters of an s/// token, as the interpolation question: perl
# takes them separately, so `s{A}'[$x]'` has a dq-like PATTERN and a literal
# REPLACEMENT (probed).  PPI's get_delimiters returns the pair as two 2-char
# strings ("//" , "''"); a bracketing form gives "{}".
sub _subst_delims {
  my ($node) = @_;
  my @d = eval { $node->get_delimiters };
  return (undef, undef) if $@ || @d < 1;
  my $m = defined $d[0] ? substr($d[0], 0, 1) : undef;
  # A bracketing match delimiter is followed by its own opening delimiter for
  # the replacement; the one-delimiter forms reuse the match's.
  my $r = @d > 1 && defined $d[1] ? substr($d[1], 0, 1) : $m;
  return ($m, $r);
}

# Does a raw regex pattern interpolate?  The scanner answers — the same one
# that then places the references (task #237), so the gate and the consumer
# cannot disagree.  The private predicate this replaced looked only for
# `$name`/`@name`/`${`, so `/$1/`, `/$#a/`, `/$$/` and the punctuation magics
# stayed LITERAL text where perl interpolates them (probed s382f: `"b" =~
# /^$1$/` matches in perl, missed here).  The `[\$\@]` pre-filter keeps the
# no-sigil majority (most patterns) off the scanner entirely.
sub _has_regex_interpolation {
  my ($pattern, $x) = @_;
  return 0 if $pattern !~ /[\$\@]/;
  return scalar @{ Pl::InterpScan::scan($pattern, in_regex => 1, x => $x ? 1 : 0) };
}

# Does an s/// REPLACEMENT need the interpolating (lambda) path?
#
# WHERE THE TEXT MENTIONS A VARIABLE IS THE SCANNER'S ANSWER — Pl::InterpScan,
# the one every interpolation consumer shares (task #237; standing rule
# docs/var-handling-review-s379.md §8).  This site used to ask a private
# `(?<!\\)[\$\@][a-zA-Z_{]` of its own, and that class is ASCII where the rest
# of the pipeline is Unicode-aware, so with `use utf8` in force `s/Ｘ/$ｉ/`
# answered NO and emitted the LITERAL text `$ｉ` (#492) — silent wrong, while
# the braced `${ｉ}` and the identical dq string `"$ｉ"` were both right.  The
# replacement text reaches here DECODED (measured: utf8 flag on, ord 65353), so
# the class was the whole bug.  The same one scanner also answers for `$::qq`,
# `$#arr` and a `\\`-escaped sigil, which the private class read as literal
# text too (all three probed against perl 5.40.3).
#
# THE ONE NAME THIS GATE STILL SKIPS IS A NUMBERED BACKREF.  `$1`..`$N` are
# served by the runtime's native $N rewrite (no lambda call per match), which is
# the gate's deliberate narrowness.  Every OTHER magic goes down the lambda
# path since task #520: `$&`, `` $` ``, `$'`, `$+`, `$^N`, `$!`, `$$`, `$0`,
# `$,`, `@-`, `@+` … all used to emit as LITERAL TEXT (`s/A/[$&]/` on "xAy"
# gave `x[$&]y`).  An earlier attempt widened only this gate and found `` $` ``
# and `$'` coming back EMPTY on the lambda path; that was the OTHER half of the
# bug and is fixed in p-subst — the replacement lambda now gets its match state
# from the same `set-capture-groups` + `set-match-vars` pair the m// path uses,
# so all six magics are live inside it.  `$0` is NOT a backref (it is the
# program name, probed), so only `[1-9][0-9]*` is skipped.  A BRACED spelling
# always takes the lambda path, which is what the `{` in the old class meant and
# is what keeps `${^NAME}` working.
#
# CASE-SHIFT ESCAPES are the second reason to take this path (task #522).  `\U`
# `\L` `\u` `\l` `\Q` `\E` are dq-string operators, not interpolation, so no
# scanner event names them and `s/(A)/[\U$1\E]/` used to emit the escapes
# LITERALLY.  The dq-string compiler already implements them (probed), so the
# fix is to route the replacement there — never a second copy (rule 11).  This
# reason can fire with no sigil in the text at all (`s/A/[\Uab\E]/`), which is
# why it is tested BEFORE the `[\$\@]` pre-filter.
sub _replacement_interpolates {
  my ($subst) = @_;
  return 1 if _replacement_case_shifts($subst);
  return 0 if $subst !~ /[\$\@]/;
  for my $ev (@{ Pl::InterpScan::scan($subst) }) {
    return 1 if $ev->{gap};                    # `$ 1`: no text the runtime reads (#7402)
    return 1 if substr($subst, $ev->{span}[0] + length($ev->{sigil}), 1) eq '{';
    # A BARE capture `$1` is the runtime's native backref; `$1[0]` / `$1{k}`
    # (a subscript chain, the scanner's reading) is an ELEMENT of @1 / %1
    # (#1679) and interpolates.
    next if $ev->{form} eq 'magic' && !@{ $ev->{chain} || [] }
         && defined $ev->{name} && $ev->{name} =~ /^[1-9][0-9]*\z/;
    return 1;
  }
  return 0;
}

# Does the replacement carry a dq case-shift / quotemeta escape?  Walks the
# escapes rather than pattern-matching, so `\\U` (an escaped backslash followed
# by a plain U) is not one — the same pair-skipping rule
# _unescape_subst_replacement and _subst_backrefs_to_dollars use.
sub _replacement_case_shifts {
  my ($subst) = @_;
  my $n = length $subst;
  my $i = 0;
  while ($i < $n) {
    if (substr($subst, $i, 1) eq '\\') {
      return 1 if substr($subst, $i + 1, 1) =~ /^[ULQEul]\z/;
      $i += 2;
      next;
    }
    $i++;
  }
  return 0;
}

# THE CASE ESCAPES OF A REGEX LITERAL (task #3510, closing #2501).  `\U \L \F
# \Q \E \u \l` are DOUBLE-QUOTED-STRING operators (toke.c): perl applies them
# where the pattern literal is interpolated, and the regex compiler never sees
# them -- so a pattern TEXT that reaches the matcher at run time holding a
# backslash-Q means the letter Q (`my $p = q(\Qa.b); /$p/`), and a `'`
# delimiter, which turns interpolation off, turns them off too.  The groups go
# through THE case-escape machine the dq decoder drives (Pl::CaseMods, rule
# 11); what is regex-specific is the TEXT a group covers: the literal pieces
# are the pattern's RAW source (`\.` `\n` `\x{..}` stay two-or-more
# characters, which quotemeta then quotes: perl `/\Qa\nb/` matches a
# backslash and an n), the text as READ (`m!\Qa\!b!` quotes `a!b`:
# Pl::InterpScan::undelimit), and an interpolated reference is its
# run-time value.  A group over ASCII literal text folds here, so `/\Qa.b/`
# stays a native literal `a\.b`; anything else is a run-time p-quotemeta /
# p-uc / ... over the parts.
# Returns undef when the pattern holds no case escape (or the delimiter is
# `'`), else [RESULT] where RESULT is a plain perl string (the folded literal
# pattern) or a CLForm (an interpolated pattern).
sub _regex_case_mod_pattern {
  my ($self, $pattern, $delim, $tok, $x) = @_;
  return undef if !_delim_interpolates($delim) || !_regex_has_case_escape($pattern);
  # the case-mapping REGIME of a run-time \U \L \F \u \l (ir-spec §3.2h)
  my $u = $self->_unicode_strings_here($tok) ? 1 : 0;
  my $cm = Pl::CaseMods->new(
    group => sub { _rx_case_group($_[0], $_[1], $u) },
    char  => sub { _rx_case_char($_[0], $_[1], $u) },
  );
  my $events = _has_regex_interpolation($pattern, $x)
             ? $self->_pattern_events($pattern, $x, $tok) : [];
  my $pos = 0;
  for my $ev (@$events) {
    my ($s, $e) = @{ $ev->{span} };
    _rx_case_literal($cm, substr($pattern, $pos, $s - $pos));
    $pos = $e;
    $cm->add({ form => $self->_interp_ref_form($pattern, $ev, $tok) });
  }
  _rx_case_literal($cm, substr($pattern, $pos));
  my @parts = _rx_merge_lits($cm->finish);
  return [''] if !@parts;
  return [$parts[0]{lit}] if @parts == 1 && exists $parts[0]{lit};
  return [_rx_parts_form(@parts)];
}

# Does PATTERN hold a case escape?  Walks backslash PAIRS, so `\\Q` (an
# escaped backslash, then the letter) is not one.
sub _regex_has_case_escape {
  my ($pattern) = @_;
  return 0 if index($pattern, '\\') < 0;
  my $n = length $pattern;
  for (my $i = 0; $i < $n; $i++) {
    next if substr($pattern, $i, 1) ne '\\';
    return 1 if Pl::CaseMods::is_escape(substr($pattern, $i + 1, 1));
    $i++;
  }
  return 0;
}

# Feed one stretch of RAW pattern text to the machine: literal runs as
# {lit} parts, each case escape as an escape.  `\cX` is one unit (so
# `\c\` cannot pair with what follows), every other backslash pair is copied.
sub _rx_case_literal {
  my ($cm, $text) = @_;
  my ($buf, $i, $n) = ('', 0, length $text);
  while ($i < $n) {
    my $c = substr($text, $i, 1);
    if ($c eq '\\' && $i + 1 < $n) {
      my $d = substr($text, $i + 1, 1);
      if (Pl::CaseMods::is_escape($d)) {
        $cm->add({ lit => $buf }) if length $buf;
        $buf = '';
        $cm->escape($d);
        $i += 2;
        next;
      }
      my $k = ($d eq 'c' && $i + 2 < $n) ? 3 : 2;
      $buf .= substr($text, $i, $k);
      $i += $k;
      next;
    }
    $buf .= $c;
    $i++;
  }
  $cm->add({ lit => $buf }) if length $buf;
  return;
}

# Adjacent literal parts merge.
sub _rx_merge_lits {
  my @out;
  for my $p (@_) {
    if (exists $p->{lit} && @out && exists $out[-1]{lit}) {
      $out[-1] = { lit => $out[-1]{lit} . $p->{lit} };
    } else {
      push @out, $p;
    }
  }
  return @out;
}

# Parts -> the CLForm producing their concatenated text.
sub _rx_parts_form {
  my @forms = map { exists $_->{lit} ? _cl_string_literal_form($_->{lit}) : $_->{form} } @_;
  return @forms == 1 ? $forms[0] : ['p-string-concat', @forms];
}

my %RX_CASE_FN = (Q => 'quotemeta', U => 'uc', L => 'lc', F => 'fc',
                  u => 'ucfirst', l => 'lcfirst');

# Apply one case function to ASCII text at compile time (fc = lc on ASCII).
sub _rx_fold_text {
  my ($mode, $text) = @_;
  return $mode eq 'Q' ? quotemeta($text)
       : $mode eq 'U' ? uc($text)
       : $mode eq 'u' ? ucfirst($text)
       : $mode eq 'l' ? lcfirst($text)
       : ($mode eq 'L' || $mode eq 'F') ? lc($text)
       : die "PCL: unknown case escape mode '$mode'\n";   # rule 12
}

sub _rx_case_group {
  my ($mode, $parts, $u) = @_;
  my @parts = _rx_merge_lits(@$parts);
  return { lit => '' } if !@parts;
  if (@parts == 1 && exists $parts[0]{lit} && $parts[0]{lit} !~ /[^\x00-\x7f]/) {
    return { lit => _rx_fold_text($mode, $parts[0]{lit}) };
  }
  return { form => _rx_case_call($mode, $u, _rx_parts_form(@parts)) };
}

sub _rx_case_char {
  my ($c, $part, $u) = @_;
  if (exists $part->{lit} && $part->{lit} !~ /[^\x00-\x7f]/) {
    return { lit => _rx_fold_text($c, $part->{lit}) };
  }
  return { form => _rx_case_call($c, $u, _rx_parts_form($part)) };
}

# The run-time call for one case mode: a case MAP takes the site's regime
# (:u under unicode_strings, as gen_funcall_form passes it); quotemeta has none.
sub _rx_case_call {
  my ($mode, $u, $form) = @_;
  my @call = ("p-$RX_CASE_FN{$mode}", $form);
  push @call, ":u" if $u && $mode ne "Q";
  return \@call;
}

# Build a CLForm that evaluates to the interpolated pattern string: a "…"
# literal, one reference part, or (p-string-concat …) over a mix.  Text callers
# wrap the result in Pl::CLForm::to_flat; the E2 leaf form path (gen_leaf_form)
# embeds it structurally.
#
# A pattern interpolates like a double-quoted string, but with perl's PATTERN
# start rules ($ before ")|" or whitespace is the tail anchor; @+/@- never
# interpolate) and with S_intuit_more deciding whether a `[…]`/`{…}` group
# after a variable is a SUBSCRIPT or regex syntax (a charclass / a {n,m}
# quantifier).  Both live in Pl::InterpScan — the one scanner every
# interpolation consumer shares (task #237; standing rule
# docs/var-handling-review-s379.md §8: interpolation scanning happens there,
# never in a private walk).  This consumer only places the events: the text
# BETWEEN them is copied verbatim, because regex escapes (\d, \b, \Q…) must
# reach cl-ppcre unprocessed — the one way pattern text differs from dq text.
# The interpolation events of a PATTERN, for both lowerings of one (the plain
# one below and the case-escape one, _regex_case_mod_pattern).  #5351
# (s543m): a postfix dereference (`$r->$*`, `$a->@*`, `->$#*`, `->@[..]`,
# `->@{..}`) interpolates in a pattern too where `postderef_qq` is in force --
# toke.c gates both modes on the one feature, and its ONE reader is asked at
# the op's token (s543k, #5252).
sub _pattern_events {
  my ($self, $pattern, $x, $node) = @_;
  my $pdq = $node ? Pl::PExpr::StringInterpolation::postderef_qq_active_for($node) : 0;
  return Pl::InterpScan::scan($pattern, in_regex => 1, x => $x ? 1 : 0,
                              postderef_qq => $pdq ? 1 : 0);
}

sub _gen_interp_regex_pattern {
  my ($self, $pattern, $x, $node) = @_;
  my $events = $self->_pattern_events($pattern, $x, $node);
  my @parts;
  my $literal = '';
  my $flush = sub {
    return if !length $literal;
    (my $esc = $literal) =~ s/\\/\\\\/g;
    $esc =~ s/"/\\"/g;
    push @parts, qq{"$esc"};
    $literal = '';
  };
  my $pos = 0;
  for my $ev (@$events) {
    my ($s, $e) = @{ $ev->{span} };
    $literal .= substr($pattern, $pos, $s - $pos);
    $pos = $e;
    $flush->();
    push @parts, $self->_interp_ref_form($pattern, $ev, $node);
  }
  $literal .= substr($pattern, $pos);
  $flush->();
  return @parts == 0 ? '""'
       : @parts == 1 ? $parts[0]
       : ['p-string-concat', @parts];
}

# CODE INSIDE A LITERAL (FORM) gives the enclosing statement its location back
# (#9200, ir-spec 6.3b): the literal may span lines, and what follows it in the
# statement is at the statement's line.  PLACE (Environment::place_location's)
# is that of a cast block's expression: it runs at its own line (#9290).  Code
# on the statement's line is FORM unchanged.
sub _loc_saved {
  my ($self, $form, $place) = @_;
  my $env = $self->environment or return $form;
  my $at = $env->{reg_line};
  if ($place && $at && Pl::Passes::enabled('line-track')) {
    my (undef, $line) = $env->place_location($place);
    return ['p-loc-save', ['p-line', $line], $form] if $line && $line != $at;
  }
  return (Pl::CLForm::loc_saved($at, $form))[0];
}

# One scanner event → the CLForm producing its interpolated text.  A plain
# unqualified scalar is its own atom — the overwhelmingly common case, and
# byte-identical to what the private walk emitted.  Everything else (direct
# subscripts $a[i]/$h{k}, chains, package-qualified names, $#a, $$r, arrays,
# slices, ${EXPR}) is lowered by compiling the reference's SOURCE TEXT as
# ordinary code, so the one expression pipeline answers what each shape means
# instead of a second lowering table drifting beside it (rule 11).  An
# '@'-sigil reference yields a list and joins with $", exactly as
# gen_string_concat does for the same reference in dq text.  NODE is the
# PATTERN's token: the reference's place in the file comes from it (#9200).
sub _interp_ref_form {
  my ($self, $pattern, $ev, $node) = @_;
  my $src = Pl::InterpScan::ref_text($pattern, $ev);
  # `->@*` / `->@[..]` / `->@{..}` yield a list, joined with $" as in dq text.
  my $list = $ev->{sigil} eq '@'
          || ($ev->{postderef} && $ev->{postderef}{what} =~ /^\@/);
  if ($ev->{sigil} eq '$' && !@{ $ev->{chain} } && !$ev->{postderef}
      && ($ev->{form} eq 'plain' || $ev->{form} eq 'braced')
      && defined $ev->{name} && $ev->{name} =~ /^[A-Za-z_]\w*\z/
      && !exists $SPECIAL_VARS{ '$' . $ev->{name} }) {
    return "\$$ev->{name}";
  }
  my $at = [$node, sub { Pl::PExpr::TokenUtils::text_lines_down($node, 0, $pattern, Pl::InterpScan::ref_at($ev)) }];
  # A punctuation name is a token here as in a string: in code PPI ends or
  # never ends some of them (`$}', `@$', `@:').  PPI reads `_' in its place.
  my ($code, $tok) = ($src, undef);
  if ($ev->{form} eq 'magic' && $src =~ /^(?:\$\#?|\@)[^\w\{]/) {
    my $sigil = length $ev->{sigil};
    substr($code, $sigil, length $ev->{name}) = '_';
    $tok = ($ev->{sigil} eq '$#' ? 'PPI::Token::ArrayIndex' : 'PPI::Token::Magic')->new(substr($src, 0, $sigil + length $ev->{name}));
  }
  $code =~ s/^[\$\@]\K'(?=[^\W\d])/::/;        # the old spelling of `$::x'
  my $form = $self->_compile_ref_text_form($code, $list, $at, $tok);
  # rule 12: a reference this consumer cannot lower would silently land in
  # the pattern as literal text — a wrong VALUE the match then consumes.
  die "PCL: cannot compile interpolated regex reference '$src'\n"
    if !defined $form;
  my $from = Pl::InterpScan::block_term_at($pattern, $ev);
  $form = $self->_loc_saved($form, defined $from && !Pl::PExpr::TokenUtils::in_lone_replacement($node)
    && [$node, sub { Pl::PExpr::TokenUtils::text_lines_down($node, 0, $pattern, $from) }]);
  return $list ? ['p-join', '|$"|', $form] : $form;
}

# Compile one fragment of Perl source (an interpolated reference) to a CLForm
# through the ordinary expression pipeline — the same move
# _gen_interp_replacement and StringInterpolation::_parse_postfix_deref make
# when a reference is easier to re-parse than to re-implement.  The whole tree
# is given its contexts, as the statement around a string does for the blocks in
# it (#6639: `join(',', qw(a b))` in a pattern's block had read the list as a
# comma operator); $list is the joined reference's own.  Returns undef when
# PPI/PExpr cannot read the fragment.  AT is the fragment's place.  The parts
# are the document's own, never clones: a clone has no place.  $tok takes the
# place of its first token.
sub _compile_ref_text_form {
  my ($self, $src, $list, $at, $tok) = @_;
  my $form = eval {
    require PPI::Document;
    require Pl::PExpr;
    # Lazy: this file is loaded FROM Pl::Parser, so a compile-time
    # `use` would be circular; a runtime require is a %INC lookup once loaded.
    require Pl::Parser;
    my $doc = Pl::Parser::fragment_doc($src, at => $at);
    return undef if !$doc;
    my @stmts = grep { !$_->isa('PPI::Token::Whitespace') } $doc->children;
    return undef if !@stmts || !$stmts[0]->can('children');
    my @parts = grep { ref($_) ne 'PPI::Token::Whitespace' } $stmts[0]->children;
    return undef if !@parts;
    $parts[0] = $tok if $tok;
    my $outer = $self->expr_o;
    my $expr_o = Pl::PExpr->new(
      e        => \@parts,
      full_PPI => $doc,
      ($self->environment ? (environment => $self->environment) : ()),
      (($outer && $outer->has_parser) ? (parser => $outer->parser) : ()),
    );
    my $id = $expr_o->parse_expr_to_tree(\@parts);
    return undef if !defined $id;
    $expr_o->annotate_contexts($id, $list ? LIST_CTX : SCALAR_CTX);
    my $gen = Pl::ExprToCL->new(
      expr_o       => $expr_o,
      environment  => $self->environment,
      indent_level => $self->indent_level,
    );
    $gen->gen_node_form($id);
  };
  return undef if $@ || !defined $form || (!ref($form) && $form eq '');
  return $form;
}

# Symbol / Magic leaf → CLForm (E2-converted; shared by gen_leaf and
# gen_leaf_form).  Genuine variables are atoms; the compound cases — stash,
# typeglob, &foo-with-callers-args, and the compound %SPECIAL_VARS entries —
# are single-level array forms.  Side effects (referenced-package /
# caret-global set-adds, rename lookups) are idempotent.  Never declines.
sub gen_symbol_form {
  my $self = shift;
  my $node = shift;
  # NAME OVERRIDE (task #561): the element-access container asks this renderer
  # for the AGGREGATE spelling of the node's name — see _bare_container_sym.
  my $override = shift;

  my $content = $override // $node->content() // '';
  # Normalize Perl 4 package separator: $pkg'var -> $pkg::var
  $content =~ s/^([\$\@\%\*&])([a-zA-Z_]\w*)'/$1$2::/;
  # Handle magic/special variables via dispatch table
  return $SPECIAL_VARS{$content} if exists $SPECIAL_VARS{$content};
  # A HIGH capture variable (task #851).  $1..$20 are runtime defvars and are
  # emitted as bare symbols — one special per group is what makes a capture
  # read a variable read.  $21 and up have no defvar, so the bare symbol was
  # UNBOUND and the file died at load: `open $99, "foo"` (t/io/open.t:362, and
  # `$99` is a capture variable there precisely because perl's point is that it
  # is read-only) killed the whole file.  p-high-capture reads the same state
  # the specials hold — @{^CAPTURE}, which carries every participating group —
  # so 20 is a SPEED boundary, not a semantic one, and moving it can only cost
  # a function call.  (Reading is all this fixes: the capture variables are
  # still WRITABLE, where perl says "Modification of a read-only value
  # attempted" — task #873.)
  return ['p-high-capture', $1]
    if $content =~ /^\$([0-9]+)$/ && $1 > 20 && $1 !~ /^0/;
  # Handle package-qualified variables: $Pkg::var -> Pkg::$var
  # Perl: $Config::debug  ->  CL: Config::$debug
  # Also: $::foo means $main::foo (empty package = main)
  if ($content =~ /^[\$\@\%].*::[^:]+$/) {
    if (my $sym = _foreign_runtime_global_form($content)) { return $sym }
    return qualified_var_to_cl($content, $self->environment);
  }
  # Handle package stash typeglob: *Pkg:: (no variable name) -> (p-stash "Pkg")
  # Perl: undef *Food:: or *Mover:: = *Mover2::
  # PCL: stash ops not fully supported but must be syntactically valid CL
  if ($content =~ /^\*(.*)::$/) {
    my $pkg = $1;
    $pkg = 'main' if $pkg eq '';
    $self->environment->add_referenced_package($pkg) if $self->environment;
    return ['p-stash', "\"$pkg\""];
  }
  # Handle package-qualified typeglobs: *Pkg::foo -> (p-make-typeglob "Pkg" "foo")
  # Also: *::foo means *main::foo (empty package = main)
  if ($content =~ /^\*(.*)::([^:]+)$/) {
    my ($pkg, $name) = ($1, $2);
    $pkg = 'main' if $pkg eq '';
    $self->environment->add_referenced_package($pkg) if $self->environment;
    return ['p-make-typeglob', "\"$pkg\"", "\"$name\""];
  }
  # A glob named by a digit run, punctuation or a caret letter (*1, *-, *^R):
  # one Symbol from PCL's PPI (§26), lowered as the symbolic *{'NAME'} is.
  if (defined(my $pname = Pl::Environment::punct_glob_name($content))) {
    return ['p-dynamic-typeglob', _cl_string_literal_form($pname)];
  }
  # Handle simple typeglob: *foo -> (p-make-typeglob "current-pkg" "foo")
  if ($content =~ /^\*(\w+)$/) {
    my $name = $1;
    my $pkg  = $self->environment ? $self->environment->current_package : 'main';
    $pkg //= 'main';
    # perl's forced-main names (gv.c): `\*STDIN` in package Foo IS
    # *main::STDIN — IPC::Open3 re-opens the child's STDIN through exactly
    # that glob ref, and a Foo::STDIN glob left descriptor 0 closed (#2082).
    $pkg = 'main' if Pl::Environment::fh_forced_main_name($name);
    return ['p-make-typeglob', "\"$pkg\"", "\"$name\""];
  }
  # Handle package stash access: $Pkg::Sub:: or %Pkg::Sub::
  # Perl: $YAML::Tiny:: or %YAML::Tiny:: -> CL: (p-stash "YAML::Tiny")
  # Also: $:: or %:: means main stash
  if ($content =~ /^([\$\%])(.*)::$/) {
    my ($sigil, $pkg) = ($1, $2);
    # Empty package means main (e.g., $:: = main stash)
    $pkg = 'main' if $pkg eq '';
    # Track referenced package
    $self->environment->add_referenced_package($pkg) if $self->environment;
    return ['p-stash', "\"$pkg\""];
  }
  # &foo (no parens) re-uses the CALLER'S @_ — unlike &foo() which passes an
  # empty list, or foo() which is a normal call.  At file top level @_ is the
  # global empty vector, so emitting @_ is always safe.
  # Note: &foo(@args) is handled as a funcall, not here; \&foo is a refgen.
  if ($content =~ /^&(.+)$/) {
    my $func_name = $1;
    # &NAME (no parens) calls the user sub even when NAME is a builtin.
    my $cl_func = $self->cl_name($func_name, 1, 1);
    return ['p-amp-call', [$cl_func, '@_']];   # the SAME @_ (#2632)
  }
  # Check if this var is a state variable that was renamed
  if ($self->environment) {
    my $renames = $self->environment->state_var_renames;
    return cl_sym($renames->{$content}) if $renames && exists $renames->{$content};
  }
  # Qualify `our` variables in non-main packages using the fully-qualified name.
  # When `our $var` is declared in `package Foo { }` the generated defvar uses
  # `Foo::$var`, but lambdas inside inline package blocks are read/compiled with
  # *package* = main (since only top-level in-package forms affect the reader).
  # Emitting `Foo::$var` makes the reference unambiguous regardless of context.
  if ($self->environment && $content =~ /^([\$\@\%])(\w+)$/) {
    my ($sigil, $name) = ($1, $2);
    my $pkg = $self->environment->current_package // 'main';
    if ($self->environment->must_spell_package($pkg) && $self->environment->is_our_variable($pkg, $content)
        && $self->_our_alias_spelled_here($node, $content, $pkg)) {
      return cl_pkg($pkg) . '::' . cl_sym("${sigil}${name}");
    }
  }
  # Unknown ${^...} caret variables. Perl (perlvar: "alphanumeric strings
  # preceded by a caret") treats any ${^NAME} without assigned special meaning
  # as an ordinary, main-forced global scalar: undef until set, autovivifying
  # (e.g. `is ${^MPE}, undef` then `++${^MPE}` is 1). The reserved names we DO
  # model live in %SPECIAL_VARS above; everything else degrades to a normal
  # global here rather than aborting the whole transpile. We register the
  # symbol so _insert_variable_forward_declarations emits a file-level defvar.
  # Any sigil: `@{^FOO}` and `%{^FOO}` are ordinary globals too, and emitting
  # one BARE produced an unbound symbol under :invert — a load-time abort of
  # the whole file rather than an undef read (found on @{^CAPTURE}, task #412).
  if ($content =~ /^[\$\@\%]\{\^/) {
    my $sym = "|$content|";
    $self->environment->add_caret_global($sym) if $self->environment;
    return $sym;
  }
  # THE plain variable token.  cl_sym is the identity on an ASCII name (which
  # is what keeps every existing emission byte-identical) and pipe-quotes a
  # name carrying a non-ASCII character (#418) — `%Ｘ` and `%X` are otherwise
  # ONE symbol, because the reader NFKC-folds the fullwidth Ｘ to X.
  return cl_sym($content);
}

# May the by-name `our` registry spell this bare token in $pkg (#5374)?  The
# registry (Environment::is_our_variable) knows NAMES, not perl's scopes: a
# `my $w` after `our $w` is the LEXICAL from its declaration on.  Outside a
# REGION the question is moot -- the reader's package IS $pkg, so `Pkg::$w`
# and `$w` are one symbol and a `let` of it shadows both spellings alike.
# Inside one (a `package X;` in a block or leading an eval text: the reader's
# package is not X) the requalifier, which asks the binder token by token,
# has already spelled every use of the alias qualified (#2557, s533b); what
# reaches here bare is a lexical, the `our` statement's own declarator
# (`_lower_our_decl` lowers `$w = 1`), or a `$a` / `$b` the eval-text pass
# keeps -- so the BINDER decides: an `our` binding takes the qualified
# spelling, anything else (or a token no table holds: a re-parsed fragment,
# whose alias uses the requalifier's interpolation rewrite already spelled)
# is left as written.  Before this, `eval q{package T; our $w = 1; sub n {
# my $w = 4; $w + 1 }}` read $T::w in n (2; perl 5), and so did the same
# body in `sub run { package T; ... }`.
sub _our_alias_spelled_here {
  my ($self, $node, $content, $pkg) = @_;
  my $env = $self->environment;
  return 1 if ($env->reader_package // $pkg) eq $pkg;
  return 0 unless ref($node) && $node->isa('PPI::Token');
  my $xo = $self->expr_o;
  my $parser = ($xo && $xo->can('has_parser') && $xo->has_parser) ? $xo->parser : undef;
  my $bd = ($parser && defined &Pl::Binder::held)
         ? Pl::Binder::held($parser->lex_home, $node) : undef;
  my $b = $bd ? $bd->resolve($node, $content) : undef;
  return ($b && $b->{kind} eq 'our') ? 1 : 0;
}

# THE SOURCE LOCATION of NODE as perl reports it -- ($file, $line) after any
# `# line N "FILE"` directive above it (s539d, #233 item 4).  ONE reading for
# __FILE__, __LINE__ and a die/warn's :loc (Pl::Environment::src_location).
sub _src_location {
  my ($self, $node) = @_;
  my $env = $self->environment;
  return $env->src_location($node) if $env;
  return ('-', (ref $node && $node->can('line_number')) ? ($node->line_number // 0) : 0);
}

# Is FILE (_src_location's) known only at RUN time?  The text of a string eval
# is a file named `(eval N)', of a `do FILE' that file's name, and the text is
# compiled without either (one transpile serves every evaluation), so the name
# is read from the file register (ir-spec 6.3b).  A `# line' directive's is a
# constant there too.
sub _file_is_runtime {
  my ($self, $file) = @_;
  my $xo     = $self->expr_o;
  my $parser = $xo && $xo->can('has_parser') && $xo->has_parser ? $xo->parser : undef;
  return $file eq '-' && $parser && $parser->can('eval_mode') && $parser->eval_mode ? 1 : 0;
}

# `__FILE__` / `__LINE__` (CONTENT) at NODE as their compile-time constant
# form, or undef for any other word.  The one spelling of both; the two
# leaf paths (gen_leaf, the single-word funcall) call it.
sub _file_line_token {
  my ($self, $node, $content) = @_;
  return undef unless $content eq '__FILE__' || $content eq '__LINE__';
  my ($file, $line) = $self->_src_location($node);
  return $line if $content eq '__LINE__';
  return '(p-file-name)' if $self->_file_is_runtime($file);
  $file =~ s/(["\\])/\\$1/g;
  return qq{"$file"};
}

sub gen_leaf {
  my $self = shift;
  my $node = shift;

  my $ref  = ref($node);

  # Variable (like $x, @arr, %hash) — shared form logic, flattened for text
  if ($ref eq 'PPI::Token::Symbol' || $ref eq 'PPI::Token::Magic') {
    return Pl::CLForm::to_flat($self->gen_symbol_form($node));
  }

  # Array last index ($#arr)
  if ($ref eq 'PPI::Token::ArrayIndex') {
    return "(p-array-last-index " . $self->_array_index_container($node->content()) . ")";
  }

  # Number literal -- the ONE literal writer, flattened for text.
  return Pl::CLForm::to_flat($self->_number_literal_form($node))
    if $ref =~ /^PPI::Token::Number/;

  # Compiled regex qr// (check before Quote to avoid catching QuoteLike::Regexp)
  if ($ref eq 'PPI::Token::QuoteLike::Regexp') {
    return Pl::CLForm::to_flat($self->_regex_literal_form($node, 1));
  }

  # Heredoc <<'EOF' or <<"EOF" or <<EOF.  Its body is the corpus's densest
  # source of literal newlines, so it goes out through the ONE string writer
  # (`_cl_string_literal_form`) like every other literal — which is what gives
  # it `p-esc` (task #1212) and, incidentally, the #419 unrepresentable-code-
  # point split its own inline escaper never had.
  if ($ref eq 'PPI::Token::HereDoc') {
    # PPI::Token::HereDoc has heredoc() method to get the content lines
    return Pl::CLForm::to_flat(_cl_string_literal_form(join('', $node->heredoc())));
  }

  # String literals
  if ($ref =~ /^PPI::Token::Quote/) {
    my $content = $node->content();
    # Convert Perl escape sequences to actual characters for CL
    return $self->convert_perl_string($content);
  }

  # Bareword (function name, etc.)
  if ($ref eq 'PPI::Token::Word') {
    my $content = $node->can('content') ? ($node->content() // '') : '';
    # Handle __FILE__ and __LINE__ compile-time tokens
    my $loc_form = $self->_file_line_token($node, $content);
    return $loc_form if defined $loc_form;
    # If marked as bareword string by handle_subcalls (unknown word used as a value,
    # e.g. !Bare where Bare is not a known function), emit as a string literal.
    if ($node->{_bareword_string}) {
      (my $escaped = $content) =~ s/"/\\"/g;
      return qq{"$escaped"};
    }
    # A PACKAGE-QUALIFIED word the classifier could not place: perl reads it as
    # a call when the sub exists and as its own text otherwise, and only the
    # IMAGE knows which, because no table here crosses a `use`
    # (PExpr::_uncalled_word_token, #1996).  Same runtime resolver as the
    # whole-statement bareword (#266's `no` verdict).
    if ($node->{_bareword_runtime}) {
      (my $escaped = $content) =~ s/"/\\"/g;
      return qq{(p-bareword-value "$escaped")};
    }
    # A bareword the environment KNOWS to be a filehandle becomes a CL SYMBOL
    # in the emitted call (`(p-open ＦＨ …)`, `(p-close ＦＨ)`, `p-binmode`,
    # `p-eof`, …), so it takes the #418 spelling.  The `is_filehandle`
    # registry is the mechanism that already tells the parser which barewords
    # are handles (PExpr registers them at `open`), so keying on it covers
    # every builtin that takes one, at once — rather than a per-builtin branch
    # (rule 11).  Its SIBLINGS are gen_filehandle_form (`print ＦＨ …`) and
    # gen_readline_form (`<ＦＨ>`), which quote the same name; before this,
    # `open ＦＨ` registered the reader's NFKC-folded `FH` while those two used
    # the pipe-quoted symbol, so the program wrote to one handle, read from
    # another, and printed NOTHING (measured s423).
    # NOT a blanket rule for every Word: this leaf also carries names that are
    # fed BACK to cl_name as perl names (a qualified call's Word), and a
    # `|ＦＯＯ::f|` there splits on `::` into the package `|ＦＯＯ` — an
    # unbalanced token that kills the file at READ (measured s423).
    # A package-QUALIFIED handle name goes out QUOTED and registers its
    # package — see _fh_designator (#491).
    return $self->_fh_designator($content)
      if $self->expr_o->word_kind($node, 'leaf') eq 'handle';
    return $content;
  }

  # Operator token (used as child of prefix_op, etc.)
  if ($ref eq 'PPI::Token::Operator') {
    return $node->content();
  }

  # Substitution s///
  if ($ref eq 'PPI::Token::Regexp::Substitute') {
    return $self->gen_substitution($node);
  }

  # Transliteration tr/// or y///
  if ($ref eq 'PPI::Token::Regexp::Transliterate') {
    return $self->gen_transliteration($node);
  }

  # Match regex m// or //
  if ($ref =~ /^PPI::Token::Regexp/) {
    return Pl::CLForm::to_flat($self->_regex_literal_form($node, 0));
  }

  # Cast (deref sigil)
  if ($ref eq 'PPI::Token::Cast') {
    return $node->content();
  }

  # Fallback
  if ($node->can('content')) {
    return $node->content();
  }

  return "(p-UNKNOWN-LEAF)";
}


# Return true if a PPI node is an integer literal (e.g. 3, 10, 0)
sub _is_integer_literal_node {
  my ($node) = @_;
  return 0 unless defined $node && ref($node) =~ /^PPI::Token::Number/;
  my $content = $node->can('content') ? ($node->content // '') : '';
  return $content =~ /^\d+$/;  # non-negative integer only (negatives are prefix-op)
}

sub _is_string_literal_node {
  # Returns true for PPI string literal nodes (single/double/heredoc quotes etc.)
  # String literals in flip-flops use $.  comparison (may warn "isn't numeric").
  my ($node) = @_;
  return 0 unless defined $node;
  return ref($node) =~ /^PPI::Token::Quote/;
}

# E2 form variant of gen_binary_op.  Converts every binary op structurally,
# mirroring gen_binary_op branch-for-branch (same generation ORDER, so the
# shared $g_flipflop_count and any gensyms match): arithmetic / comparison /
# logical / string / `.` / `x` / `..` flip-flop+range / `isa` / use-integer,
# `=~`/`!~` (whose s///-vs-match wantarray wrap is decided AST-level — RHS is a
# Regexp::Substitute/Transliterate node — instead of grepping the generated
# $right), and `=` assignment.  The `=` LHS-sigil / magic-lvalue / typeglob
# dispatch inspects the FLAT text of the (already-generated) left form (== v1's
# $left bytes by the to_flat contract), so the dispatch decisions match
# gen_binary_op exactly while the OUTPUT is a form — no raw child re-run, no
# double generation.
sub gen_binary_op_form {
  my ($self, $op, $kids, $node_id) = @_;

  my $cl_op = $self->cl_op_name($op);
  return $self->_with_call_targets($kids->[0], sub { $self->_gen_binary_op_form_1($op, $kids, $node_id) })
    if Pl::PExpr::TokenUtils::is_assign_op($op);
  return $self->_gen_binary_op_form_1($op, $kids, $node_id);
}

sub _gen_binary_op_form_1 {
  my ($self, $op, $kids, $node_id) = @_;

  my $cl_op = $self->cl_op_name($op);

  # '..'/'...' — range in list context, flip-flop in scalar context.
  if (($op eq '..' || $op eq '...') && defined $node_id) {
    my $ctx = $self->expr_o->get_node_context($node_id);
    my $left_node  = $self->expr_o->get_a_node($kids->[0]);
    my $right_node = $self->expr_o->get_a_node($kids->[1]);
    my $both_int  = _is_integer_literal_node($left_node) && _is_integer_literal_node($right_node);
    my $both_literal = ($both_int
                        || (_is_string_literal_node($left_node) && _is_string_literal_node($right_node)));
    # The flip-flop flavour follows the operands: integer literals compare
    # with $., string literals compare numerically with $., anything else is
    # a boolean.
    my $ff_macro = $both_int
                 ? (($op eq '...') ? 'p-flipflop-num-3' : 'p-flipflop-num')
                 : $both_literal
                 ? (($op eq '...') ? 'p-flipflop-dyn-3' : 'p-flipflop-dyn')
                 : (($op eq '...') ? 'p-flipflop-3' : 'p-flipflop');
    if ($ctx != LIST_CTX && $ctx != INHERIT_CTX) {
      my $ff_id = $g_flipflop_count++;
      my $left  = $self->gen_node_form($kids->[0]);
      my $right = $self->gen_node_form($kids->[1]);
      return [$ff_macro, $ff_id, $left, $right];
    }
    # An INHERITED context (a sub's return value / tail, a ternary arm under
    # it) is decided at RUN time, as perl's pp_flip asks GIMME: a range when
    # the caller wants a list, a flip-flop otherwise.  This used to be forced
    # to the flip-flop for non-literal operands (#1511: `return ($b + $lo)
    # .. ($b + $hi - 1)` -- Algorithm::Diff's Range -- answered "1E0" in list
    # context instead of the index list).
    if ($ctx == INHERIT_CTX) {
      my $ff_id = $g_flipflop_count++;
      my $left  = $self->gen_node_form($kids->[0]);
      my $right = $self->gen_node_form($kids->[1]);
      my $range_fn = ($op eq '...') ? 'p-...' : 'p-..';
      return ['if', ['eq', '*wantarray*', 't'],
                    [$range_fn, $left, $right],
                    [$ff_macro, $ff_id, $left, $right]];
    }
    # List context: range endpoints are always scalars, not lists.  Fall through.
    $self->expr_o->set_node_context($kids->[0], SCALAR_CTX);
    $self->expr_o->set_node_context($kids->[1], SCALAR_CTX);
  }

  # 'x' — list repeat when LHS is parenthesized and in list context.
  if ($op eq 'x' && defined $node_id) {
    # `+(LIST) x N` too: the parentheses seen through the unary `+` (#7401).
    my $paren = $self->expr_o->paren_list_node($kids->[0]);
    my $ctx = $self->expr_o->get_node_context($node_id);
    if (defined $paren && $ctx == LIST_CTX) {
      $self->expr_o->set_node_context($paren, LIST_CTX);
      my $left  = $self->gen_node_form($paren);
      my $right = $self->gen_node_form($kids->[1]);
      return ['p-list-x', $left, $right];
    }
    if (defined $paren && $ctx == INHERIT_CTX) {
      $self->expr_o->set_node_context($paren, LIST_CTX);
      my $left_list   = $self->gen_node_form($paren);
      $self->expr_o->set_node_context($paren, SCALAR_CTX);
      my $left_scalar = $self->gen_node_form($paren);
      my $right = $self->gen_node_form($kids->[1]);
      return ['if', ['eq', '*wantarray*', 't'],
                    ['p-list-x', $left_list, $right],
                    ['p-str-x', $left_scalar, $right]];
    }
  }

  # `$a[0] =~ s///` and `$h{k} =~ tr///` WRITE their target, so the target has
  # to be the element's BOX — the same lvalue_context the mutating builtins
  # already use, gated the same way (`_is_elem_lvalue_target`: only when the
  # LHS itself IS an element access, so an index subexpression is untouched.
  # ALL FOUR element kinds — the DEREF pair `$r->{k}` / `$r->[i]` was missing
  # until #1508, so `$x->{sign} =~ tr/+-/-+/` — core Math::BigInt's own
  # spelling, six times — ran against a value and, since #911 made the
  # non-writable target perl's read-only DEATH, killed the program).  Without it
  # the substitution ran against a COPY and did NOTHING: silent for an array
  # element, a "Cannot modify non-boxed value" warning for a hash element.
  # Found while building #189 — it is also what kept lib/File/Basename.pm on
  # a shim, since core's _strip_trailing_sep is `$_[0] =~ s{…}{}`.
  #
  # The SIBLING shape is a magic-lvalue builtin: `substr($x,0,2) =~ s/he/XY/`
  # substitutes THROUGH the substr window in perl, and `substr($#ta,0,2) =~
  # s/\A..\z/23/` even resizes @ta.  PCL evaluated substr as an RVALUE and
  # handed do-regex-subst a raw CL string, so the write had nowhere to land —
  # a silent no-op until #911 made it perl's read-only death (task #939).  The
  # target is therefore rewritten to the write-through CELL, which is what
  # `\substr(…)` and `for (substr(…))` already bind (rule 11, one table).
  my $left = do {
    my $writes = ($op eq '=~' || $op eq '!~')
              && _rhs_writes_match_target($self, $kids->[1]);
    my $saved_lv = $self->lvalue_context;
    # (`(X) =~ s///' binds X itself.)
    my $target_id = $op eq '=~' || $op eq '!~' ? $self->_unparen_id($kids->[0]) : $kids->[0];
    $self->lvalue_context(1) if $writes && $self->_is_elem_lvalue_target($target_id);
    # The target is an ASSIGNMENT to an element (`($h{k} = $2) =~ s///`,
    # `($h{a} = "x") .= "y"`): the element's box is the lvalue (#4303).
    $self->lvalue_context(1)
      if ($writes || Pl::PExpr::TokenUtils::is_compound_assign($op))
         && ($self->_elem_assign_target_p($kids->[0])
             || defined $self->_ternary_lvalue_id($kids->[0]));
    # A //g MATCH writes the target's pos() (task #3063): perl keeps it on
    # the element's own SV, so an ELEMENT target is passed as its CELL --
    # the live slot box when it exists, a lazy alias when it does not (a
    # failed match never vivifies, probed 5.40.3).  Passed as a VALUE, the
    # pos was keyed by the string object and `pos($h{k})` (which reads the
    # cell) never saw it: Text::CSV_PP's `__get` loop read undef and spun.
    $self->lvalue_context('matchcell')
      if !$writes && ($op eq '=~' || $op eq '!~')
         && _rhs_is_global_match($self, $kids->[1])
         && $self->_is_elem_lvalue_target($target_id);
    # #3611: the hash-cast LHS of `=` is a WRITE, so its operand takes the
    # vivifying accessor (the `@` twin always does; see the cast arm).
    local $self->{_hash_assign_lhs} = ($op eq '=') ? $kids->[0] : undef;
    # A short-circuit operator's operands are plain reads (#5511, _rvalue_form).
    my $l = $SHORT_CIRCUIT_OP{$op}
          ? $self->_rvalue_form(sub { $self->gen_node_form($kids->[0]) })
          : $self->gen_node_form($kids->[0]);
    $self->lvalue_context($saved_lv);
    if ($writes && ($MAGIC_LVALUE_BASE{ _place_head($l) } || _place_head($l) eq 'p-cast-$')) {
      $l = _write_through_form($l) // $l;
    }
    # `substr($a[0],0,2) = "AB"` / `vec($a[0],0,8) = 65` / `pos($a[0]) = 1` —
    # the `=` spelling of the same write (task #960).  p-setf's own place arms
    # turn these into the writing call (`p-substr` 4-arg, `p-vec-set`,
    # `p-pos` 2-arg), so the HEAD is already right and it is the TARGET
    # ARGUMENT that has to be a place.  A COMPOUND assignment is the fourth
    # write spelling and takes the same target (#971: `substr($a[0],0,2) .=
    # "Q"` / `vec($d[0],0,8) |= 65` / `pos($a[0]) += 1` computed the value and
    # wrote it to the element's VALUE, i.e. nowhere): the runtime's compound
    # family writes the place through the same setf writers
    # (%p-accessor-place-p, p-setf's arms for `||=` `&&=` `//=`).
    elsif (($op eq '=' || Pl::PExpr::TokenUtils::is_compound_assign($op))
           && $MAGIC_LVALUE_BASE{ _place_head($l) }) {
      $l = _lvalue_target_form($l);
    }
    $l;
  };
  # The bound operand of `=~` / `!~` is a SCALAR (perl: "Applying pattern
  # match to @array will act on scalar(@array)"): an aggregate leaf binds its
  # COUNT -- #2030's second site, the same reading as a builtin's `$` slot.
  $left = $self->_aggregate_leaf_count_form($kids->[0], $left) if $op eq '=~' || $op eq '!~';
  # A short-circuit operator's LEFT operand is ONE scalar that may BE the
  # operator's value (#5757, _short_circuit_left_form).
  $left = $self->_short_circuit_left_form($kids->[0], $left, $node_id, $op)
    if $SHORT_CIRCUIT_OP{$op};
  # Flat text of the left form == v1's $left bytes (to_flat contract); used
  # only to make the `=` dispatch decisions below, mirroring gen_binary_op.
  my $left_flat = ($op eq '=') ? Pl::CLForm::to_flat($left) : undef;

  # '=' hash assignment with list — %h = () / %h = (k=>v,…): pass a flat vector
  # so p-hash-= can count input elements for its scalar-context return.  Runs
  # BEFORE right-gen (like gen_binary_op), so the RHS kids are generated here
  # and $right is never produced for this shape (counter order preserved).
  if ($op eq '=' && $left_flat =~ /^%/) {
    my $rhs_node = $self->expr_o->get_a_node($kids->[1]);
    if ($self->expr_o->is_internal_node_type($rhs_node)
        && ($rhs_node->{type} eq 'tree_val' || $rhs_node->{type} eq 'progn')) {
      my $rhs_kids = $self->expr_o->get_node_children($kids->[1]);
      my $result = (@$rhs_kids == 0)
        ? ['p-hash-=', $left,
           ['make-array', '0', ':adjustable', 't', ':fill-pointer', '0']]
        : ['p-hash-=', $left,
           _const_tree_form(['vector', map { $self->gen_node_form($_) } @$rhs_kids])];
      return $self->_aggregate_assign_value($result, $node_id);
    }
  }

  # `\(@a) = LIST` — refaliasing an array's ELEMENT SLOTS (perlref, "Assigning
  # to References": `\(@x) = \(@y)` makes @x's elements the same scalars as
  # @y's, and the array is resized to the right-hand length).  All three
  # spellings — `\(@a)`, `\my(@x)`, `\(my @x)` — reach here as the RVALUE form
  # `(p-list-scalar (p-refgen-list @a))`, a list of FRESH refs, which is not a
  # \-cast place: p-setf's alias arm never saw it and the write landed in a
  # throwaway box, SILENT WRONG (task #332).  Recognised on the FORM, which is
  # the one shape the three spellings share, and lowered to the \-cast place
  # `(p-backslash-list @a)` so it goes through the SAME alias dispatch as
  # `\$x = REF`.  Runs BEFORE right-gen: the right-hand side is a LIST here
  # (`\(@a) = (\$x,\$y)` had been emitting the comma-operator scalar form).
  if ($op eq '=' && defined(my $tgt = _refgen_list_place_target($left))) {
    # A whole ARRAY is the only lvalue perl allows in this position: `\(%h) =`
    # and `\(@$ref) =` are compile errors there ("Can't modify reference to
    # parenthesized hash in list assignment"), and rule 12 says the compiler
    # says so rather than writing into a temporary.
    die "PCL: refaliasing target not supported: " . Pl::CLForm::to_flat($left) . "\n"
      unless !ref($tgt) && $tgt =~ /^(?:[\w:]+::)?\@\w+$/;
    $self->expr_o->set_node_context($kids->[1], LIST_CTX);
    my $rhs = $self->gen_node_form($kids->[1]);
    return ['p-setf', ['p-backslash-list', $tgt], $rhs];
  }

  # 'isa' — RHS bareword class name must be a string literal.
  if ($op eq 'isa') {
    my $rhs_node = $self->expr_o->get_a_node($kids->[1]);
    my $right;
    if (ref($rhs_node) eq 'PPI::Token::Word' && !$self->expr_o->get_node_children($kids->[1])) {
      my $class_name = $rhs_node->content();
      $right = qq{"$class_name"};
    } else {
      $right = $self->gen_node_form($kids->[1]);
    }
    return ['p-isa', $left, $right];
  }

  # A short-circuit operator's VALUE is its right operand's, in the operator's
  # own context (child_context: the left is boolean, the right inherits) -- so
  # the right operand's context is re-derived here from the operator's
  # EMIT-time one, as gen_ternary does for its branches.  A context pushed
  # down after annotate_contexts (#611's paren layer, a valued tail's last
  # element) used to stop at the operator: `my $x = (1 and 2, 0)` lowered the
  # comma list `2, 0` as the stale LIST of the paren list's kid -- a vector,
  # ARRAY(0x1) (#5230).  An EXPLICIT annotation only (#611's licence).
  if ($SHORT_CIRCUIT_OP{$op}) {
    my $own = defined $node_id ? $self->expr_o->get_node_context_raw($node_id) : undef;
    $self->expr_o->set_node_context($kids->[1], $own) if defined $own;
  }

  # So is the value an assignment stores, whoever takes its left side (#8420).
  my $right = $SHORT_CIRCUIT_OP{$op} || $self->lvalue_context && Pl::PExpr::TokenUtils::is_assign_op($op)
            ? $self->_rvalue_form(sub { $self->gen_node_form($kids->[1]) })
            : $self->gen_node_form($kids->[1]);
  # The right operand IS the operator's value: a flat list (#6680).
  $right = $self->_flat_list_operand_form($kids->[1],
                                          $self->expr_o->get_node_context($node_id), $right)
    if $SHORT_CIRCUIT_OP{$op} && defined $node_id;

  # `$s =~ $p` with `use re '/FLAGS'` in force: perl compiles a RUN-TIME
  # pattern with the op's default modifiers too (#4042, probed: `use re '/i';
  # "q" =~ $p` with $p = "Q" matches), so the operand becomes the interpolated
  # pattern form carrying them.  A qr object operand keeps its own flags there
  # (%p-regex-parts), as in perl.  Without the pragma nothing changes.
  if ($op eq '=~' || $op eq '!~') {
    my $rn = $self->expr_o->get_a_node($kids->[1]);
    if (ref($rn) !~ /^PPI::Token::(?:Regexp|QuoteLike::Regexp)/) {
      my $def = _re_default_flags('', $self->_scope_token($kids->[0]));
      $right = ['pcl::p-regex-from-parts', ':pat', $right,
                ':flags', _cl_string_literal_form($def), ':tier', ':dynamic']
        if $def ne '';
    }
  }

  # '=' assignment: dispatch on LHS shape (mirrors gen_binary_op, same order).
  if ($op eq '=') {
    # keys(%h) = N — hash pre-sizing, a no-op in CL: just the RHS value.
    return $right if $left_flat =~ /^\(p-keys(?:-count)? /;
    # $#arr = N  →  (p-set-array-length @arr N).  The container comes out of
    # the LHS FORM when there is one (task #78: no raw wrap around an atom);
    # the text capture stays only for a raw LHS (declined subtree).
    if (ref $left eq 'ARRAY' && @$left == 2 && !ref $left->[0]
        && $left->[0] eq 'p-array-last-index') {
      return ['p-set-array-length', $left->[1], $right];
    }
    if ($left_flat =~ /^\(p-array-last-index (.+)\)$/) {
      return ['p-set-array-length', Pl::CLForm::raw($1), $right];
    }
    # *foo = RHS  →  (p-glob-assign "pkg" "name" rhs)
    if ($left_flat =~ /^\(p-make-typeglob "([^"]+)" "([^"]+)"\)$/) {
      return ['p-glob-assign', qq{"$1"}, qq{"$2"}, $right];
    }
    # *$var = RHS  →  (p-glob-assign-dynamic name-expr rhs); same form-first
    # rule as $#arr above.
    if (ref $left eq 'ARRAY' && @$left == 2 && !ref $left->[0]
        && $left->[0] eq 'p-dynamic-typeglob') {
      return ['p-glob-assign-dynamic', $left->[1], $right];
    }
    if ($left_flat =~ /^\(p-dynamic-typeglob (.+)\)$/) {
      return ['p-glob-assign-dynamic', Pl::CLForm::raw($1), $right];
    }
    # Assigning to a sub/code-ref CALL is a compile error (no lvalue subs); the
    # built-in magic lvalues substr/pos/vec ARE allowed.  AST-level, verbatim
    # from gen_binary_op so eval-string probes see the same failure.
    # A METHOD call is refused when the assignment is REACHED instead: its
    # place form dies (_call_target_form, #6979).
    if (defined $node_id) {
      my $kind = $self->_call_target_kind($kids->[0]) // '';
      die "PCL: Can't modify non-lvalue subroutine call in assignment\n"
        if $kind eq 'sub' || $kind eq 'code';
    }
    # A TERNARY as the target selects the PLACE (#6973): p-setf stores through
    # the chosen arm's own form.  Its arms decide the assignment's kind, as in
    # perl: scalar arms make it a scalar assignment, list arms a list one.
    if (defined $node_id) {
      my $tern_id = $self->_ternary_lvalue_id($kids->[0]);
      if (defined $tern_id) {
        my $arm  = $self->_place_of($self->_place_of($tern_id)->{arms}[0]);
        my $list = @{ $arm->{via} } || $arm->{many} && $arm->{kind} =~ /^(?:agg|deref|slice|list|ternary)\z/;
        $self->expr_o->set_node_context($kids->[1], $list ? LIST_CTX : SCALAR_CTX);
        my $tern = $self->gen_node_form($tern_id);
        my $rhs  = $self->gen_node_form($kids->[1]);
        my $store = ['p-setf', $tern, $rhs];
        return $list ? $self->_aggregate_assign_value($store, $node_id) : $store;
      }
    }
    # A CAPTURE VARIABLE is READ-ONLY in perl, and a write to one is a
    # trappable run-time death (#873).  This is the first of the three write
    # SLOTS the compiler routes; the others are `=~` with a substitution or
    # transliteration, and `open`'s handle argument.  It must precede every
    # dispatch below: `$1 = …` picks the p-scalar-= arm and `$99 = …` the
    # generic p-setf tail, and BOTH silently did nothing (box-set returns on a
    # non-box, and a capture special holds a raw STRING).
    if (defined $self->_capture_read_group($left_flat)) {
      return ['p-capture-write', $right];
    }
    # \($x) = LIST — a one-element \(…) lvalue is still a LIST assignment
    # (see _is_backslash_paren_lvalue); re-wrap it into the (vector …) shape
    # the branch below already handles, rather than adding a second list path.
    if ($left_flat =~ /^\(p-backslash / && $self->_is_backslash_paren_lvalue($kids->[0])) {
      $left      = ['vector', $left];
      $left_flat = Pl::CLForm::to_flat($left);
    }
    # A \-cast LVALUE is refaliasing, and p-setf's place dispatch is what knows
    # it (task #325).  This must precede the sigil tests below: a PACKAGE
    # target emits `(p-backslash main::%a)`, whose text matches the `::%`
    # hash-assignment regex and would lower as an ordinary hash assignment.
    if ($left_flat =~ /^\(p-backslash(?:-sub)? /) {
      return ['p-setf', $left, $right];
    }
    if ($left_flat =~ /^\(vector[ )]/) {
      return $self->_aggregate_assign_value(['p-list-=', _flat_place_vector($left), $right],
                                            $node_id);
    } elsif ($left_flat =~ /^\(p-cast-% /) {
      # %$ref = (list): assign to a dereferenced hash
      return ['p-hash-deref-=', $left, _const_tree_form($right)];
    } elsif ($left_flat =~ /^\(p-cast-@ /) {
      # @$ref = (list): assign to a dereferenced array
      return ['p-array-deref-=', $left, _const_tree_form($right)];
    } elsif ($left_flat =~ /^\(p-(?:gethash|aref|aslice|hslice) /) {
      # Single-element / slice store: $h{k}=… / $a[i]=… (MUST precede the sigil
      # regexes: a package-qualified element form contains "::%"/"::@").
      # Kind-A `elem-setf` (Pl::Passes; ExprToCL2's W11 element-write rule,
      # folded here in Phase A): a plain element of a LET-BOUND lexical
      # container writes through CL's setf directly — p-setf's arm adds only
      # a `boundp` auto-declare, which a lexical never needs and which
      # manufactures a phantom GLOBAL of the same name.  Conditions: an
      # unqualified `%name`/`@name` in `lexicals`, not a state-renamed
      # container, and a key/index form free of side effects (setf
      # evaluates the key BEFORE the value; perl and p-setf evaluate the
      # value first — with a pure key the order cannot be observed).
      my $esf = $self->_elem_setf_ok($left);
      return Pl::Passes::fact("elem-setf", $esf, ["setf", $left, $right])
        if $esf && Pl::Passes::enabled("elem-setf");
      my $store = ["p-setf", $left, $right];
      # a SLICE store is a list assignment: its value is read by context (#1206)
      $store = $self->_aggregate_assign_value($store, $node_id) if $left->[0] =~ /slice\z/;
      return Pl::Passes::fact("elem-setf", $esf, $store);
    # The sigil tests read the EMITTED text, so they must see through the
    # pipe-quoting a non-ASCII name carries (#418): `|@Ｘ|` and
    # `|ＦＯＯ|::|@Ｘ|` are array targets exactly as `@x` and `Foo::@x` are.
    # Without it the quoted name matched none of the three and fell to the
    # generic p-setf tail — a DIFFERENT assignment operator (measured).
    # The quoted alternative requires a WORD-SHAPED name after the sigil:
    # `|$\||`, `|@#|`, `|${^WARNING_BITS}|` are the PUNCTUATION/caret magic
    # globals, which have always taken the p-setf tail (their places have
    # bespoke setf arms) and must keep taking it.
    # The three tests are ANCHORED (#4080): the left side IS a variable -- the
    # sigil starts the text or follows a package prefix with no paren or
    # space.  Unanchored, `::$` matched INSIDE `(p-gethash-deref Q::$t "a")` /
    # `(p-cast-$ Q::$r)` and a store through a qualified scalar took
    # p-scalar-=, whose `(boundp '<place>)` died on the non-symbol place.
    # Every other form takes the generic p-setf tail, as its unqualified twin
    # always did.
    } elsif ($left_flat =~ /^(?:[^()\s]*::)?(?:@|\|@(?=[^\W\d]))/) {
      return ['p-array-=', $left, _const_tree_form($right)];
    } elsif ($left_flat =~ /^(?:[^()\s]*::)?(?:%|\|%(?=[^\W\d]))/) {
      return $self->_aggregate_assign_value(['p-hash-=', $left, _const_tree_form($right)], $node_id);
    } elsif ($left_flat =~ /^(?:[^()\s]*::)?(?:\$|\|\$(?=[^\W\d]))/) {
      return ['p-scalar-=', $left, $right];
    }
    # else: fall through to (p-setf $left $right) at the generic tail.
  }

  # 'use integer' pragma: truncate operands first, then operate -- the binary
  # op and its compound assignment alike (task #3781).
  if ($self->_use_integer_here(defined $node_id ? $self->expr_o->get_a_node($node_id) : undef)) {
    my $int = _integer_op_form($op, $left, $right)
           // integer_compound_form($op, $left, $right);
    return $int if $int;
  }

  # Match operators read *wantarray* at runtime to choose boolean (scalar) vs
  # capture list (list); pin it to the node's static context so an enclosing
  # list construct's *wantarray* can't leak in.  A subst/tr RHS returns a scalar
  # count, so skip the wrapper for those — detected AST-level (the RHS is a
  # Regexp::Substitute / Regexp::Transliterate node) rather than by grepping the
  # generated $right for /^\(p-(subst|tr|translate)/.
  if ($op eq '=~' || $op eq '!~') {
    my $rhs_node = $self->expr_o->get_a_node($kids->[1]);
    my $rhs_is_subst_tr = ref($rhs_node) eq 'PPI::Token::Regexp::Substitute'
                       || ref($rhs_node) eq 'PPI::Token::Regexp::Transliterate';
    # NOT a #873 write slot, and the measurement is why (s460ap).  `$1 =~ s///`
    # and `$1 =~ tr///` ARE writes perl kills — but only SOMETIMES, and perl
    # decides at RUN time: `$1 =~ s/zzz/q/` with no match is "no error", as is
    # any /r, and a tr that cannot change its target (`tr/abcd//`, `tr/abcd/abcd/`,
    # `tr/abcd//c`) is a COUNT, which perl-tests/tr.t rows 631/639/748/752 assert
    # by name ("harmless if explicitly not updating", "explicit read-only count").
    # A compile-time die here therefore breaks four blessed rows.  The right
    # place is the runtime's two existing write sites, which already fire
    # exactly when a write is needed and today only `warn` — task #911.
    if (!$rhs_is_subst_tr) {
      my $ctx = defined $node_id ? $self->expr_o->get_node_context($node_id) : INHERIT_CTX;
      return Pl::CLForm::ctx_bind('nil', [$cl_op, $left, $right])
        if $ctx == SCALAR_CTX;
      return Pl::CLForm::ctx_bind('t', [$cl_op, $left, $right])
        if $ctx == LIST_CTX;
    }
  }

  return [$cl_op, $left, $right];
}

# IS THE TARGET OF AN ASSIGNMENT A CALL?  The one answer every door asks
# (#6979): `method` ($o->m, $o->$m, Class->m), `code` ($r->(...)), `sub`
# (f(...), &f), or undef -- the magic lvalues substr / pos / vec included.
sub _call_target_kind {
  my ($self, $id) = @_;
  my $n = $self->expr_o->get_a_node($id);
  return ref($n) && $n->can('content') && $n->content =~ /^&/ ? 'sub' : undef
    if !$self->expr_o->is_internal_node_type($n);
  return 'method' if $n->{type} eq 'methodcall';
  return 'code'   if $n->{type} eq 'ref_funcall';
  return undef    if $n->{type} ne 'funcall';
  my $k  = $self->expr_o->get_node_children($id) || [];
  my $fn = @$k ? $self->expr_o->get_a_node($k->[0]) : undef;
  my $nm = (ref($fn) && $fn->can('content')) ? $fn->content : '';
  return $nm =~ /^(?:CORE::)?(?:substr|pos|vec)$/ ? undef : 'sub';
}

# THE DOORS (#6979): `=`, `OP=`, `++` / `--`, an element of a list assignment
# and a ternary's arm.  GEN runs with every CALL that TARGET-ID is made of
# marked; a marked node is emitted as the place that DIES when the assignment
# is reached (_call_target_form; ns-lvalue-subs), where its VALUE used to be
# the place and the store was lost without a word.  (`local` refuses in
# _local_plan_items; `f() = V` / `$r->() = V` keep their compile-time refusal
# in the `=` arm below.)
sub _with_call_targets {
  my ($self, $target_id, $gen) = @_;
  my %mark;
  $self->_collect_call_targets($target_id, \%mark);
  return $gen->() if !%mark;
  local $self->{_call_targets} = { %{ $self->{_call_targets} || {} }, %mark };
  return $gen->();
}

sub _collect_call_targets {
  my ($self, $id, $mark) = @_;
  my $kind = $self->_call_target_kind($id);
  if (defined $kind) {
    return if $kind eq 'sub' && !$self->_user_call_target_name($id);
    $mark->{$id} = $kind;
    return;
  }
  my $n = $self->expr_o->get_a_node($id);
  my $k = $self->expr_o->get_node_children($id) || [];
  return $self->_collect_call_targets($k->[0], $mark) if $self->_is_list_repeat($n, $k);
  return if !$self->expr_o->is_internal_node_type($n);
  my @in = $n->{type} eq 'ternary' ? @$k[1 .. $#$k]
         : $n->{type} eq 'tree_val' || $n->{type} eq 'progn' ? @$k
         : $n->{type} eq 'funcall' ? $k->[1] // ()   # the window of substr / pos / vec
         : $n->{type} eq 'prefix_op' ? $self->expr_o->unary_plus_operand($id) // ()
         : ();
  $self->_collect_call_targets($_, $mark) for @in;
}

# Is the node N (children K) a LIST repetition, `(LIST) x N` -- as a target,
# `((undef) x 2, $x) = LIST`?  (A binary operator is its own token, with children.)
sub _is_list_repeat {
  my ($self, $n, $k) = @_;
  return @$k == 2 && ref($n) && $n->can('content') && $n->content eq 'x'
      && defined $self->expr_o->paren_list_node($k->[0]);
}

# The qualified name of the USER sub the call at ID names, or undef: a builtin
# word of a target list (`(undef, $x) = ...`) is not a user's sub.
sub _user_call_target_name {
  my ($self, $id) = @_;
  my $n = $self->expr_o->get_a_node($id);
  $n = $self->expr_o->get_a_node(($self->expr_o->get_node_children($id) || [])->[0])
    if $self->expr_o->is_internal_node_type($n);
  my $nm = (ref($n) && $n->can('content')) ? $n->content : '';
  my $amp = $nm =~ s/^&//;
  return undef if $nm !~ /\A(?:::)?[^\W\d]\w*(?:(?:::|')\w+)*\z/ || $nm =~ /^(?:CORE::|__pcl_)/
               || (!$amp && exists $self->expr_o->known_no_of_params->{$nm});
  $nm =~ s/'/::/g;
  return "main$nm" if $nm =~ /^::/;
  return $nm if $nm =~ /::/;
  return (($self->environment && $self->environment->current_package) // 'main') . "::$nm";
}

sub _is_call_target {
  my ($self, $id) = @_;
  return defined $self->{_call_target_id} && $self->{_call_target_id} == $id;
}

sub _call_target_form {
  my ($self, $id) = @_;
  my $kind = $self->{_call_targets}{$id};
  local $self->{_call_targets} = { %{ $self->{_call_targets} } };
  delete $self->{_call_targets}{$id};        # its own parts are ordinary reads
  return ['p-call-target', ':sub', '"' . $self->_user_call_target_name($id) . '"']
    if $kind eq 'sub';
  my $kids = $self->expr_o->get_node_children($id);
  my $node = $self->expr_o->get_a_node($id);
  local $self->{_call_target_id} = $id;     # the emitter answers the place form
  return $kind eq 'method' ? $self->gen_methodcall_form($node, $id, $kids)
                           : $self->gen_ref_funcall_form($node, $id, $kids);
}

# Generate CL name for an OPERATOR
# No prefix needed - pcl is in use list of all generated packages
sub cl_op_name {
  my $self = shift;
  my $op   = shift;

  # Check for operator exceptions first
  if (exists $OP_EXCEPTIONS{$op}) {
    return $OP_EXCEPTIONS{$op};
  }

  return "p-$op";
}

# THE `use integer` FAMILY: the integer form of binary OP over the forms L and
# R, or undef when OP has none (perl's i_* ops; `**` has none -- probed,
# `use integer; 2 ** 0.5` is 1.414...).  ONE table: the binary op asks it
# directly, and its compound assignment asks it through
# integer_compound_form (task #3781).
sub _integer_op_form {
  my ($op, $l, $r) = @_;
  return ['truncate', ['p-int', $l], ['p-int', $r]]  if $op eq '/';
  return ['rem',      ['p-int', $l], ['p-int', $r]]  if $op eq '%';
  return ['+',        ['p-int', $l], ['p-int', $r]]  if $op eq '+';
  return ['-',        ['p-int', $l], ['p-int', $r]]  if $op eq '-';
  return ['*',        ['p-int', $l], ['p-int', $r]]  if $op eq '*';
  return ['p-to-s64', ['logand', ['pcl::%pcl-to-integer', ['to-number', $l]],
                                 ['pcl::%pcl-to-integer', ['to-number', $r]]]] if $op eq '&';
  return ['p-to-s64', ['logior', ['pcl::%pcl-to-integer', ['to-number', $l]],
                                 ['pcl::%pcl-to-integer', ['to-number', $r]]]] if $op eq '|';
  return ['p-to-s64', ['logxor', ['pcl::%pcl-to-integer', ['to-number', $l]],
                                 ['pcl::%pcl-to-integer', ['to-number', $r]]]] if $op eq '^';
  return ['p-<<-int', $l, $r] if $op eq '<<';
  return ['p->>-int', $l, $r] if $op eq '>>';
  return undef;
}

# A COMPOUND ASSIGNMENT under `use integer` (task #3781): perl's integer ops
# carry the assignment form too (`$y += 2.5` is i_add on $y), so `OP=` is the
# store of _integer_op_form(OP, CUR, VAL) -- the runtime's p-op= evaluates
# PLACE once and VALUE before reading it, and keeps the overload guard every
# compound op has (SLOW = the base op's generic function).  RAW: the place is
# a raw let-bound slot (Parser2's statement-root raw-twin path), so the store
# is p-op=-raw; MARKER is that path's `:numeric' licence, if any.  undef when
# OP is not a compound op of the integer family -- the caller keeps its own
# lowering (`.=`, `x=`, `**=`, `||=` ... are not integer ops).  The CALLER
# asks the pragma; this answers only "which form".
sub integer_compound_form {
  my ($op, $place, $value, $raw, @marker) = @_;
  return undef unless Pl::PExpr::TokenUtils::is_compound_assign($op) && $op =~ /\A(.+)=\z/;
  my $base = $1;
  my ($cur, $val) = ('--pcl-cur', '--pcl-val');
  my $new = _integer_op_form($base, $cur, $val) // return undef;
  return [($raw ? 'p-op=-raw' : 'p-op='), $place, $value, [$cur, $val], $new,
          cl_op_name(undef, $base), @marker];
}


# String concatenation with multiple parts
# Handles array interpolation: "@arr" joins elements with $" (default: space)
# Form-producing (E2-converted).  Never declines.
sub gen_string_concat {
  my $self    = shift;
  my $node    = shift;
  my $node_id = shift;
  my $kids    = shift;

  my @parts;
  for my $kid_id (@$kids) {
    my $kid_node = $self->expr_o->get_a_node($kid_id);

    # Array/hash slices interpolate like arrays: their elements are joined with
    # $".  Force LIST context BEFORE generating — a slice inside a string used
    # in scalar context (my $s = "@a[1..2]") would otherwise inherit that scalar
    # context and reduce to its last element instead of joining all elements.
    my $is_slice = $self->expr_o->is_internal_node_type($kid_node)
                   && ($kid_node->{type} eq 'slice_a_acc'
                       || $kid_node->{type} eq 'slice_h_acc');
    $self->expr_o->set_node_context($kid_id, LIST_CTX) if $is_slice;
    my $generated = $self->gen_node_form($kid_id);

    # Check if this is an array variable (@arr) - needs to be joined
    my $kid_content = (ref($kid_node) eq 'PPI::Token::Symbol' && $kid_node->can('content'))
                      ? ($kid_node->content() // '') : '';
    $generated = $self->_loc_saved($generated, ($self->expr_o->{_block_place} // {})->{$kid_id});
    if ($kid_content =~ /^@/ || $is_slice) {
      # In Perl, "@arr" in string interpolation joins with $" (default space)
      # Use |$"| which is the CL variable for Perl's $" list separator
      push @parts, ['p-join', '|$"|', $generated];
    } else {
      push @parts, $generated;
    }
  }
  return ['p-string-concat', @parts];
}


# Array interpolation in string: "@{[expr]}" or "@{$ref}" → (p-join |$"| (p-cast-@ EXPR))
# Form-producing (E2-converted).  Never declines.
sub gen_array_str_interp {
  my ($self, $node, $node_id, $kids) = @_;
  return '""' unless @$kids;
  # #2103: an interpolation is an RVALUE deref; under strict refs `"@$u"`
  # dies on undef.  `"@{[ … ]}"` builds a fresh array, never undef — unmarked.
  my $k = $self->expr_o->get_a_node($kids->[0]);
  my $strict = ($self->expr_o->is_internal_node_type($k)
                && ($k->{type} // '') eq 'arr_init') ? undef
             : $self->_strict_refs_here(ref($k) && !$self->expr_o->is_internal_node_type($k) ? $k : undef)
               ? ':strict' : ':rvalue';
  return ['p-join', '|$"|',
          _cast_form('p-cast-@', $self->gen_node_form($kids->[0]), $strict)];
}


# Function call: (p-FUNC args...)
# A hash/array ELEMENT passed to a USER sub must reach @_ as an alias to
# the element (perl's defelem magic; task #131).  lvalue_context carries a
# third value, 'argbox', set around user-sub argument generation: the
# named-container element sites pick the -argbox accessor — the live slot
# box when the element exists, a lazy defelem cell when it does not, so a
# read-only callee never vivifies.  Reuses lvalue_context's existing
# set/clear discipline instead of a new flag.  The deref element sites
# (`f($r->{k})`) answer it the same way: the `-deref-argbox` pair (#860).
# True when the RHS of a `=~` / `!~` MODIFIES the bound target.  Node-type
# test, not a grep of the generated text (the same rule the *wantarray*
# wrapper below already uses).  perl's own boundary, probed:
#
#   $a[2] =~ s/x/y/     modifies (and so VIVIFIES a missing element: @a == 3)
#   $a[2] =~ tr/x/y/    modifies, vivifies
#   $a[2] =~ tr/N/N/    COUNTS — identical lists, no d/s/c: @a stays empty
#   $a[2] =~ s/x/y/r    builds a NEW string, target untouched
#   $a[2] =~ /x/        a read
#
# The count-only case matters beyond tidiness: taking the lvalue there creates
# the element, which perl-tests/tr.t checks by name ("doesn't extend the
# array").  An empty tr replacement list replicates the search list, so it is
# a count too — unless /d, where empty means DELETE.
sub _rhs_writes_match_target {
  my ($self, $rhs_id) = @_;
  my $n = $self->expr_o->get_a_node($rhs_id);
  my $r = ref $n;
  return 0 unless $r eq 'PPI::Token::Regexp::Substitute'
               || $r eq 'PPI::Token::Regexp::Transliterate';
  my $mods = eval { $n->get_modifiers } || {};
  return 0 if $mods->{r};
  if ($r eq 'PPI::Token::Regexp::Transliterate') {
    my ($from, $to) = map { Pl::PExpr::TokenUtils::literal_section($n, $_) } 0, 1;
    return 1 unless defined $from && defined $to;
    $to = $from if $to eq '' && !$mods->{d};
    return 0 if $to eq $from && !$mods->{d} && !$mods->{s} && !$mods->{c};
  }
  return 1;
}

# True when the RHS of a `=~` / `!~` is a literal m//g (it records pos()).
sub _rhs_is_global_match {
  my ($self, $rhs_id) = @_;
  my $n = $self->expr_o->get_a_node($rhs_id);
  return 0 if ref $n ne 'PPI::Token::Regexp::Match';
  my $mods = eval { $n->get_modifiers } || {};
  return $mods->{g} ? 1 : 0;
}

# The call head of a generated form, or '' when FORM is not a call.
sub _form_head {
  my ($form) = @_;
  return (ref($form) eq 'ARRAY' && @$form && !ref $form->[0]) ? $form->[0] : '';
}

# The context binds `Pl::CLForm::ctx_bind` wraps a generated operand in.  They
# are single-argument and say nothing about WHERE a value lives, so the
# write-through routing looks THROUGH them and puts them back — otherwise
# `push @r, (substr($s,0,2) =~ s/…/…/)` (a LIST-context operand, so
# `(p-list-ctx (p-substr …))`) declines while the same expression in scalar
# or boolean position is rewritten.  The set is ctx_bind's own, closed table.
my %CTX_WRAP = map { $_ => 1 } qw(p-list-ctx p-scalar-ctx p-void-ctx p-caller-ctx);

# FORM's call head with any context binds looked through.
sub _place_head {
  my ($form) = @_;
  my $head = _form_head($form);
  while ($CTX_WRAP{$head} && ref($form) eq 'ARRAY' && @$form == 2 && ref $form->[1]) {
    $form = $form->[1];
    $head = _form_head($form);
  }
  return $head;
}

# FORM rewritten so it denotes a PLACE the runtime can write through, or undef
# when it is not one of the shapes that has such a form (then the caller leaves
# it alone — the runtime's write sites all end in a p-box test that dies perl's
# read-only death, so a decline is loud, never silent).
#
# Two families, both already named elsewhere in this file: the magic-lvalue
# builtins (their `-lvalue-cell`, from the table above) and a container ELEMENT
# access (its `-box` twin — the same `-box` suffix `_elem_accessor` applies).
# The recursion on the FIRST argument is perl's own rule: substr/vec/pos take
# their target in "loose lvalue context", which is why `substr($#ta,0,2) =~
# s/../23/` resizes @ta (t/op/substr.t's `$#ta` block).
sub _write_through_form {
  my ($form) = @_;
  my $head = _form_head($form);
  return undef unless length $head;
  my @rest = @{$form}[1 .. $#$form];
  if ($CTX_WRAP{$head} && @rest == 1 && ref $rest[0]) {
    my $inner = _write_through_form($rest[0]);
    return defined $inner ? [$head, $inner] : undef;
  }
  if (my $base = $MAGIC_LVALUE_BASE{$head}) {
    my $tgt = _lvalue_target_form([$head, @rest]);
    return ["$base-lvalue-cell", @{$tgt}[1 .. $#$tgt]];
  }
  return ["$head-box", @rest] if $head =~ /^p-(?:aref|gethash)(?:-deref)?\z/;
  # `${EXPR}` written through (an s/// or tr/// target, a 4-argument substr):
  # the REFERENT BOX, never p-cast-$'s value -- `${$_[0]} =~ s/a/b/` died
  # read-only when EXPR was an element (task #3211).  p-cast-$-box is the
  # same resolver tie/untie/tied use (a symbolic name: the package scalar).
  return ['p-cast-$-box', @rest] if $head eq 'p-cast-$';
  # A TERNARY is the place its chosen arm is (#6973): `substr($c ? $a[0] :
  # $h{k}, 0, 1) = "Z"`.  An arm with no such form (a `$` variable is its own
  # box already) stays as it is; with neither, there is nothing to rewrite.
  if ($head eq 'p-if' && @rest == 3) {
    my @arm = map { _write_through_form($_) } @rest[1, 2];
    return ['p-if', $rest[0], $arm[0] // $rest[1], $arm[1] // $rest[2]]
      if defined $arm[0] || defined $arm[1];
  }
  return undef;
}

# FORM (a magic-lvalue builtin call) with its TARGET ARGUMENT — the first —
# rewritten to a write-through place; FORM unchanged when there is nothing to
# rewrite.  This is perl's LOOSE LVALUE CONTEXT, and all THREE write spellings
# of a magic-lvalue window need it (rule 11, one rewriter):
#     substr($a[0],0,2) = "AB"      p-setf's `p-substr' place arm
#     substr($a[0],0,2,"AB")        the 4-argument call
#     substr($a[0],0,2) =~ s/…/…/   #939's `=~' target
# The HEAD is left alone here, and that is the difference from
# _write_through_form: only the `=~' spelling wants the target to BE the cell,
# because do-regex-subst writes through a box.  The other two keep the
# `p-substr' call, which p-setf and the 4-arg form already know how to write —
# what they lacked was a PLACE to write to, since `(p-aref @a 0)' is a raw
# element under the s455 boxed-aggregate model and p-substr's 4-arg form is
# SILENT on a non-box (task #960: `substr($a[0],0,2) = "AB"` wrote nothing and
# said nothing).  Recursive through a context bind for the same reason
# _write_through_form is: a bind says nothing about where a value lives.
sub _lvalue_target_form {
  my ($form) = @_;
  my $head = _form_head($form);
  return $form unless length $head;
  my @rest = @{$form}[1 .. $#$form];
  return [$head, _lvalue_target_form($rest[0])]
    if $CTX_WRAP{$head} && @rest == 1 && ref $rest[0];
  return $form unless $MAGIC_LVALUE_BASE{$head} && @rest && ref $rest[0];
  my $inner = _write_through_form($rest[0]);
  $rest[0] = $inner if defined $inner;
  return [$head, @rest];
}

sub _elem_accessor {
  my ($self, $base) = @_;
  my $lv = $self->lvalue_context;
  return $base unless $lv;
  return "$base-argbox" if $lv eq 'argbox' || $lv eq 'matchcell';
  return "$base-box";
}

# The DEREF pair's head (`$r->[i]` / `$r->{k}`).  Under 'argbox' -- a user
# sub's argument (#860) -- and under 'matchcell' -- the target of a //g match
# (task #3063) -- it is the element's CELL without vivifying the element:
# `-deref-argbox`.  Any other lvalue context takes the eager `-box`.
sub _deref_elem_accessor {
  my ($self, $base) = @_;
  my $lv = $self->lvalue_context;
  return $base if !$lv;
  return "$base-argbox" if $lv eq 'argbox' || $lv eq 'matchcell';
  return "$base-box";
}

# ── THE CONTAINER OF A SUBSCRIPT IS DEREFERENCED (task #1241) ───────────────
# perl autovivifies whenever an undefined value is DEREFERENCED, on a pure
# READ as on a write: `my %h; my $v = $h{a}{b};` leaves perl with one key.
# Only the LAST level is lvalue-only — `my $v = $h{a}` creates nothing — so
# the rule is about the CONTAINER, and it is the same rule for a read, an
# `exists`, a `defined` and a `delete` (all four probed vs perl 5.40.3).
#
# The runtime cannot decide this: `$h{a}` and `$h{a}{b}` lower the inner
# access identically and only the emitter knows the result is dereferenced
# (task #1150).  So the emitter MARKS the container with `p-viv-container` /
# `p-viv-array-container`, which the runtime's existing chain walker
# (expand-autoviv, the one `p-setf` already reaches) expands at compile time —
# no second walker here, and no run-time cost.
#
# The mark is placed from the AST node kind, not by inspecting the generated
# form: a container that IS a subscripted place is exactly the four element
# node types, and that test does not have to know how each of them lowers.
my %ELEM_ACCESS_NODE = map { $_ => 1 } qw(a_acc h_acc a_ref_acc h_ref_acc);

# The CONTAINER of an element access, generated and marked.  Under a LAZY
# element context -- a user-sub argument's defelem ('argbox') or a //g match
# target's cell ('matchcell') -- only the LAST level is deferred: perl
# vivifies every level above it, so `f($d->[0]{a}{b})` leaves $d as
# [{a => {}}] and passes a fresh undef element.  The container is therefore
# generated as an EAGER place (lvalue context: the `-box` accessors, which
# vivify each level at run time), never as another lazy cell, which handed the
# outer accessor a defelem and died in SBCL's gethash (#4283); the lazy
# accessor vivifies the undef box it is handed (p-gethash-argbox /
# p-aref-argbox).  Not the rvalue chain's p-viv-container mark: it expands
# inline at every site, and Pod::Simple::BlackBox's largest sub exhausted
# SBCL's heap compiling 36 of them.  In plain lvalue context the chain stays
# a place as it is.
sub _elem_container_form {
  my ($self, $kid_id, $want) = @_;
  my $lv = $self->lvalue_context;
  my $lazy = defined $lv && ($lv eq 'argbox' || $lv eq 'matchcell');
  $self->lvalue_context(1) if $lazy;
  my $form = $self->_viv_container_form($kid_id, $self->gen_node_form($kid_id), $want);
  $self->lvalue_context($lv) if $lazy;
  return $form;
}

# AN ELEMENT'S SUBSCRIPT IS A PLAIN READ, whatever lvalue context the element
# itself was asked in (#4741): perl creates no `$j{zz}` for `\$r->[$j{zz}]`,
# `$n{$m{y}}++` or `f($a[$j{zz}]{k})`.  The subscript used to inherit the
# context, so under `\` / `++` it took the vivifying `-box` accessor; and the
# eager containers of _elem_container_form (#4283) must select their element
# by READING the subscript, or that fix vivifies a key no statement wrote.
sub _subscript_form {
  my ($self, $kid_id, $is_key) = @_;
  return $self->_rvalue_form(sub {
    $is_key ? $self->_hash_key_form($kid_id) : $self->gen_node_form($kid_id) });
}

# A PLAIN READ whatever lvalue context the enclosing form was asked in (the
# ONE binding; GEN is a thunk that lowers the operand): a subscript (#4741),
# the operands of a short-circuit operator and a ternary's CONDITION (#5511,
# s543z) -- none of them is an lvalue in perl, so none may take the vivifying
# `-box` accessor an enclosing modifying dereference asks for:
# `pop @{ $h{k} || [] }` creates no `$h{k}`, `shift @{ $a[-1] // [] }` on an
# empty array does not die.
sub _rvalue_form {
  my ($self, $gen) = @_;
  my $lv = $self->lvalue_context;
  $self->lvalue_context(0);
  my $form = eval { $gen->() };
  my $err  = $@;
  $self->lvalue_context($lv);
  die $err if $err;
  return $form;
}

sub _viv_container_form {
  my ($self, $kid_id, $form, $want) = @_;
  # In LVALUE context the whole chain is a place: `p-setf` runs the same
  # walker over it and the container is already the `-box` accessor, which
  # this walker does not (and must not) rewrite.
  return $form if $self->lvalue_context;
  my $node = $self->expr_o->get_a_node($kid_id);
  return $form unless $self->expr_o->is_internal_node_type($node);
  return $form unless $ELEM_ACCESS_NODE{ $node->{type} // '' };
  return [$want eq q(%) ? 'p-viv-container' : 'p-viv-array-container', $form];
}

# A glob slot's value (`*x{HASH}`, `*x{ARRAY}`) is a REFERENCE, so a subscript
# after it dereferences it: `*x{HASH}{k}` == `*x{HASH}->{k}` (the arrow between
# two subscripts is optional, and since PPI §49 the slot IS a Subscript).
sub _is_glob_slot_node {
  my ($self, $kid_id) = @_;
  my $an = $self->expr_o->get_a_node($kid_id);
  return $self->expr_o->is_internal_node_type($an)
      && ($an->{type} // '') eq 'glob_slot';
}

# ── THE FORM OF A PLACE (#7072; docs/place-lowering-design-s557.md, ir-spec
# "The place record") ───────────────────────────────────────────────────────
# What a node IS says Pl::Place::of, once.  How it is handed to a consumer is
# this table: a KIND x a NEED.  A cell is a sub that writes the form, or
#   copy     perl itself hands on a temporary here; the form is the plain read
#   { gap }  perl hands on the place and PCL a copy; '#N' is the open task
# and a cell that holds both `form' and `gap' is right but for what its text
# names.  An absent cell DIES naming kind and need.
#
# NEEDS so far (the other consumers still have askers of their own):
#   alias        the item as perl's @_ holds it: the element itself, LAZILY (a
#                missing one is created by the write, perl's defelem, #131 #860)
#   alias_fixed  the same below an operator that chose it (`||', `do { }', a list
#                slice): an element that is there is itself, a missing one is
#                perl's read-only undef and no write creates it (p-fixed-cell)
#   alias_ro     the same where the callee is known to write no argument (#189's
#                `writes_args', the resolver that also boxes a caller's variable):
#                an element behind a reference or an operator is its value, which
#                costs no cell in the container
#   item         an item of the list a foreach, map, grep, `\(...)' or a sort by
#                more than `$a OP $b' walks: the element itself, and a missing one
#                is CREATED as the list is built (perl's OP_GREPSTART).  Below an
#                operator that chose it: alias_fixed, as in an argument
#   item_ro      the same in a foreach whose body writes no item: what creates
#                nothing is read
# and ONE: 1 in a `$' prototype slot, which imposes scalar CONTEXT and nothing
# else (#2860): one scalar place stands there as it is, anything else is read
# through p-scalar.
our %PLACE_FORM = (
  scalar  => { alias => \&_place_scalar, item => \&_place_read,
               alias_fixed => { form => \&_place_scalar, gap => ['#8981 an argument: a variable in a raw slot, below an operator'] } },
  elem    => { alias => \&_place_elem_cell, alias_ro => \&_place_elem_cell_ro, alias_fixed => \&_place_elem_fixed, item => \&_place_elem_box },
  deref   => { alias => \&_place_deref, alias_ro => \&_place_read },
  slice   => { alias => \&_place_viv_slice },
  agg     => { alias => \&_place_read },       # the callee's @_ takes the cells
  glob    => { alias => \&_place_read },
  magic   => { alias => \&_place_magic_cell },
  arylen  => { alias => \&_place_magic_cell, item => { form => \&_place_read, gap => ['#1480 $#a as an item'] } },
  ternary => { alias => \&_place_ternary, item => \&_place_item_ternary },
  either  => { alias => \&_place_either, alias_ro => \&_place_read, item_ro => \&_place_read },
  list    => { alias => \&_place_list, alias_ro => \&_place_read, item => \&_place_item_list },
  lslice  => { alias => \&_place_lslice, alias_ro => \&_place_viv_slice },
  rep     => { alias => { form => \&_place_rep, gap => ['#9020 an array or a hash, repeated'] }, alias_ro => \&_place_read },
  assign  => { alias => { form => \&_place_assigned, gap => ['#8421 a target that assigns', '#7850 a list assignment'] } },
  incdec  => { alias => \&_place_read },
  decl    => { alias => \&_place_read },
  do      => { alias => { form => \&_place_do, gap => ['#8981 an argument: a variable in a raw slot', '#9020 a last statement that is compound or has a modifier'] },
               alias_ro => \&_place_read, item_ro => \&_place_read },
  call    => { alias => 'copy', item => \&_place_item_call, item_ro => 'copy' },
  const   => { alias => 'copy' },
  value   => { alias => 'copy' },               # scalar(LIST) too, where perl hands on the last one: #9020
);
for my $row (values %PLACE_FORM) {
  $row->{$_} //= $row->{alias} for qw(alias_ro alias_fixed item);
  $row->{item_ro} //= $row->{item};
}

sub place_form {
  my ($self, $p, $need, $one) = @_;
  my $cell = ($PLACE_FORM{ $p->{kind} } || {})->{$need}
    // die "PCL internal: place_form: no cell for a place of kind '$p->{kind}' and the need '$need'\n";
  my $sub = ref $cell eq 'HASH' ? $cell->{form} : $cell eq 'copy' ? undef : $cell;
  my $form = $sub ? $self->$sub($p, $need, $one) : $self->_place_read($p);
  return $one && !$self->_is_one_scalar($p, $need, $form) ? ['p-scalar', $form] : $form;
}

# The node a place is generated from: the operand of a no-op (`scalar($x)',
# `+$h{k}', #4323: perl's scalar() answers the operand's own SV), else the node
# as it stands.
sub _place_node {
  my ($self, $p) = @_;
  return Pl::Place::noop($p) && ($self->_holds_place_p($p) || $self->_scalar_place_p($p)) ? $p->{id} : $p->{top};
}

sub _place_read { my ($self, $p) = @_; return $self->gen_node_form($self->_place_node($p)) }

# ... generated under the lvalue context LV.
sub _place_under {
  my ($self, $p, $lv) = @_;
  my $saved = $self->lvalue_context;
  $self->lvalue_context($lv);
  my $form = $self->_place_read($p);
  $self->lvalue_context($saved);
  return $form;
}

# ... with the operands IDS, which the operator hands on, as the places they
# are under NEED and ONE: gen_node_form asks place_form for exactly those.
sub _place_arms {
  my ($self, $p, $need, $one, @ids) = @_;
  $self->{_arm_need} //= {};
  local @{ $self->{_arm_need} }{@ids} = map { [$need, $one] } @ids;
  return $self->_place_under($p, 0);
}

# Does P hand on a place where perl does?  A `||' of plain variables is none
# here (the raw slot, #165), and neither is a list of literals and calls: those
# keep the read they have.
sub _holds_place_p {
  my ($self, $p) = @_;
  my $k = $p->{kind};
  return $p->{many} ? 0 : 1 if $k eq 'assign';
  return grep({ $self->_holds_place_p($self->_place_of($_)) } @{ $p->{arms} }) ? 1 : 0 if $k eq 'ternary';
  return grep({ $_->{kind} ne 'scalar' && $self->_holds_place_p($_) } map { $self->_place_of($_) } @{ $p->{arms} }) ? 1 : 0
    if $k eq 'either';
  return $self->_holds_place_p($self->_place_of($p->{items}[-1])) if $k eq 'list' && @{ $p->{items} };
  return defined $self->_do_tail_place($p) ? 1 : 0 if $k eq 'do';
  return $k =~ /\A(?:scalar|elem|lslice|slice|magic|arylen|incdec)\z/ || $k eq 'deref' && $p->{sigil} eq '$' ? 1 : 0;
}

# A variable is its box already; in a raw slot, handed to a callee nobody has
# seen, it is a box of the caller's for the time of the call (#2636).
sub _place_scalar {
  my ($self, $p) = @_;
  return $self->_copy_back_box($p, $self->_place_read($p));
}

sub _place_elem_cell { my ($self, $p) = @_; return $self->_place_under($p, 'argbox') }

# The element's box itself, a missing element created.  The head of the READ is
# changed, so the container chain above it stays as a read has it.  Under
# `scalar' perl defers the element (#4685).
sub _place_elem_box {
  my ($self, $p) = @_;
  return $self->_place_elem_cell($p) if grep { $_ eq 'scalar' } @{ $p->{via} };
  my $form = $self->_place_read($p);
  return _write_through_form($form) // $form;
}

# A ternary or a list is its arms or members, each an item (#8141, #8143).
sub _place_item_ternary { my ($self, $p, $need) = @_; return $self->_place_arms($p, $need, 0, @{ $p->{arms} }) }

sub _place_item_list {
  my ($self, $p, $need) = @_;
  my $form = $self->_place_arms($p, $need, 0, @{ $p->{items} });
  return $form if _form_head($form) ne 'vector' || !grep { $self->_place_of($_)->{many} } @{ $p->{items} };
  return ['p-flatten-args', ['list', 'list', @{$form}[1 .. $#$form]]];      # a member is a list
}

# perl's `sort' and `reverse' answer their operands themselves; a missing element
# is no place (#8422), no slice creates one there, and an LV (substr, pos, $#a) is
# read.  Every other call copies.
sub _place_item_call {
  my ($self, $p) = @_;
  return $self->_place_read($p) if ($p->{fn} // '') !~ /\A(?:sort|reverse)\z/;
  my (@on, @call);
  for my $id (@{ $p->{args} }) {
    if ($self->_place_of($id)->{kind} eq 'call') { push @call, $id }
    elsif (!grep { $_->{kind} =~ /\A(?:slice|magic|arylen)\z/ } Pl::Place::handed_on($self->expr_o, $id)) { push @on, $id }
  }
  local $self->{_arm_need} = { %{ $self->{_arm_need} || {} }, map { $_ => ['item', 0] } @call };
  return $self->_place_arms($p, 'alias_fixed', 0, @on);
}

sub _place_elem_cell_ro {
  my ($self, $p) = @_;
  return $p->{ref} ? $self->_place_read($p) : $self->_place_elem_cell($p);
}

sub _place_elem_fixed { my ($self, $p) = @_; return ['p-fixed-cell', $self->_place_elem_cell($p)] }

# `${ EXPR }' is the box its reference names (#8204); through a variable,
# `$$r', the read answers that box already.
sub _place_deref {
  my ($self, $p) = @_;
  my $form = $self->_place_read($p);
  return $form if $p->{sigil} ne '$' || $self->_place_of($p->{base})->{kind} eq 'scalar';
  return _write_through_form($form) // $form;
}

# `f($h{k} || 0)' hands the chosen operand itself on.  The box of a variable
# in a raw slot is not taken here: no copy-back below an operator (#165).
sub _place_either {
  my ($self, $p, $need, $one) = @_;
  return $self->_place_read($p) if !$self->_holds_place_p($p);
  local $self->{_copy_back};
  my ($l, $r) = @{ $p->{arms} };
  local $self->{_arm_need} = { %{ $self->{_arm_need} || {} }, $l => ['alias_fixed', 0] };
  return $self->_place_arms($p, 'alias_fixed', $one, $r);
}

# A ternary is the place its chosen arm is (#6973).
sub _place_ternary {
  my ($self, $p, $need, $one) = @_;
  return $self->_holds_place_p($p) ? $self->_place_arms($p, $need, $one, @{ $p->{arms} }) : $self->_place_read($p);
}

# `f((A, B))', `f($c ? (A, B) : C)': the members themselves (#8423); in a `$'
# slot the last one, the others being read for nothing.
sub _place_list {
  my ($self, $p, $need, $one) = @_;
  my @i = @{ $p->{items} };
  return !$one ? $self->_place_arms($p, $need, 0, @i)
       : $self->_holds_place_p($p) ? $self->_place_arms($p, $need, 1, $i[-1]) : $self->_place_read($p);
}

# The members of the list X a list operator picks from, under NEED.
sub _place_members {
  my ($self, $p, $need, $x) = @_;
  my $l = $self->_place_of($x);
  return $self->_place_arms($p, $need, 0, $l->{kind} eq 'list' ? @{ $l->{items} } : $l->{id} == $x ? () : $l->{id});
}

# A LIST SLICE `(LIST)[I]' is the list's own cells (#4682); an element the list
# does not hold is no place (perl's read-only undef, #8141).
sub _place_lslice {
  my ($self, $p) = @_;
  return ['p-viv-slice', $self->_place_members($p, 'alias_fixed', $p->{base})];
}

# `(A, B) x N' repeats the members themselves (#7873).
sub _place_rep {
  my ($self, $p, $need, $one) = @_;
  return $p->{many} && !$one ? $self->_place_members($p, $need, $p->{arms}[0]) : $self->_place_read($p);
}

# `f(do { X })' hands on X itself (#1008).  The block was compiled before the
# call was known: its one expression is written anew, in place (the tail that
# Parser2::_lower_embedded_body keeps).
sub _place_do {
  my ($self, $p, $need, $one) = @_;
  my $t = $self->expr_o->get_a_node($p->{block})->{block_tail};
  $t->{render}->('alias_fixed', $one) if $t && $self->_do_tail_place($p);
  return $self->_place_read($p);
}

# A DEREFERENCE OF THE BLOCK'S VALUE, `push @{ S; $h{k} }, 1' (and of a `do'
# block's): the last expression is the place the dereference creates in, as it
# is without the block (perl: doref() walks into the block).  Its elements are
# written anew where the operand NODE_ID is asked for as an lvalue, and behind a
# subscript, which creates its container on a read too.
sub _do_deref_base {
  my ($self, $node_id, $t) = @_;
  my $xo = $self->expr_o;
  return if !grep { $_->{kind} eq 'elem' } Pl::Place::handed_on($t->{gen}->expr_o, $t->{id});
  my ($id, $p) = ($node_id);      # up through the no-ops: +X, (X)
  while (defined(my $up = $self->_expr_parent($id))) {
    $p = Pl::Place::of($xo, $up);
    last if $p->{id} != $node_id;
    $id = $up;
  }
  return if !$p || ($p->{base} // -1) != $id;
  return if !($p->{kind} eq 'elem' && $p->{ref}) && !($p->{kind} ne 'lslice' && $self->lvalue_context);
  my $gen = $t->{gen};
  $t->{write}->(sub {
    my $saved = $gen->lvalue_context;
    $gen->lvalue_context(1);
    my $form = $gen->gen_node_form($t->{id});
    $gen->lvalue_context($saved);
    return $form;
  });
  return;
}

# The place a `do' block's one expression is, where it is handed on.  A substr /
# pos / vec there is read in the block (probed: no LV leaves it), a plain
# variable may be in a raw slot.
sub _do_tail_place {
  my ($self, $p) = @_;
  my $t = $self->expr_o->get_a_node($p->{block})->{block_tail};
  return undef if !$t || $t->{many};
  my $q = $t->{gen}->_place_of($t->{id});
  return undef if $q->{kind} eq 'scalar'
    || grep { $_->{kind} eq 'magic' || $_->{kind} eq 'arylen' } Pl::Place::handed_on($t->{gen}->expr_o, $t->{id});
  return $q->{kind} eq 'do' ? $t->{gen}->_do_tail_place($q) : $t->{gen}->_holds_place_p($q) ? $q : undef;
}

# perl's assignment answers its LEFT side as an lvalue: an assigned ELEMENT is
# the element's box (#4622); an assigned variable answers its own already.
sub _place_assigned {
  my ($self, $p) = @_;
  return $self->_elem_assign_target_p($p->{top}) ? $self->_place_under($p, 1) : $self->_place_read($p);
}

# A SLICE in an argument list is in perl's lvalue context: its elements are
# aliased into @_ and the missing ones are CREATED AT THE CALL (#1010; probed:
# `f(@h{"a","zz"})' creates $h{zz}, `f($h{zz})' does not).  A called function
# cannot see its argument's form, so the slice is MARKED (p-viv-slice).  The list
# of a foreach / map / grep marks it too; every other builtin copies.
sub _place_viv_slice {
  my ($self, $p) = @_;
  my $form = $self->_place_read($p);
  return $p->{kv} ? $form : ['p-viv-slice', $form];
}

# substr / pos / vec / $#a: perl's LV, the write-through cell that `\substr(...)'
# and `foreach (substr(...))' take (#3141; its getter is lazy).  A 4-argument
# substr answers the replaced text, a value.
sub _place_magic_cell {
  my ($self, $p) = @_;
  my $form = $self->_place_read($p);
  return $form if !$MAGIC_LVALUE_BASE{ _place_head($form) } || @{ $p->{args} || [] } > 3;
  return _write_through_form($form) // $form;
}

sub _place_of { my ($self, $id) = @_; return Pl::Place::of($self->expr_o, $id) }

# An ARGUMENT of a user sub, a method or a code reference: the one door of the
# three call forms.  CALLEE names the sub where the call does (a method or a
# coderef is unseen, so it may write).
sub _arg_need {
  my ($self, $callee) = @_;
  my $info = defined $callee ? $self->sub_info->{$callee} : undef;
  return $info && !$info->{writes_args} ? 'alias_ro' : 'alias';
}

sub _user_arg_form {
  my ($self, $kid, $callee) = @_;
  return $self->place_form($self->_place_of($kid), $self->_arg_need($callee));
}

# A foreach's LIST, from its root node.  A list whose every item is ONE scalar has
# a length the compiler knows and is `(vector ITEM ...)'; anything else is
# flattened as it runs.  WRITTEN->(): does the body write the loop variable?
sub foreach_list_form {
  my ($self, $id, $written) = @_;
  my $p = $self->_place_of($id);
  my $need = $written->() ? 'item' : 'item_ro';
  my @item = $p->{kind} eq 'list' ? map { $self->_place_of($_) } @{ $p->{items} } : ($p);
  my $one = @item && !grep { !$self->_one_scalar_item_p($_) && !(@item > 1 && $_->{kind} eq 'magic' && !$_->{many}) } @item;
  return $one ? ['vector', map { $self->place_form($_, $need) } @item] : $self->place_form($p, $need);
}

# Is the item P exactly one scalar by its shape: a `$' variable, an element, a
# dereference, a reference `\X', `[...]', `{...}'?
sub _one_scalar_item_p {
  my ($self, $p) = @_;
  return 0 if grep { $_ ne 'paren' } @{ $p->{via} };
  my $k = $p->{kind};
  return 1 if $k eq 'scalar' || $k eq 'elem' || $k eq 'deref' && $p->{sigil} eq '$';
  my $n = $self->expr_o->get_a_node($p->{id});
  return 0 if $k ne 'value' || !$self->expr_o->is_internal_node_type($n);
  return 1 if $n->{type} eq 'arr_init' || $n->{type} eq 'hash_init';
  return 0 if $n->{type} ne 'prefix_op';
  my $kid = $self->expr_o->get_node_children($p->{id});
  return 0 if $self->expr_o->get_a_node($kid->[0])->content ne '\\';
  my $o = $self->_place_of($kid->[1]);
  return 0 if @{ $o->{via} };
  return $o->{kind} eq 'deref' ? $o->{sigil} eq '$' : ref($self->expr_o->get_a_node($o->{id})) =~ /\APPI::Token::(?:Symbol|Magic)\z/;
}

# Does `sort' alias its operands as map does?  Not with no comparator and not with
# `$a OP $b' or `$b OP $a', which perl turns into an operator of its own.
sub _sort_walks_items_p { my ($cmp) = @_; return !Pl::ClassicSort::comparator_mode(['p-sort', $cmp]) }

# Does FORM, the argument P as NEED renders it, stand in a `$' slot as it is?
sub _is_one_scalar {
  my ($self, $p, $need, $form) = @_;
  my $k = $p->{kind};
  return 1 if $self->_scalar_place_p($p);
  return !@{ $p->{via} } && $p->{plain} if $k eq 'const';
  return _form_head($form) =~ /-lvalue-cell\z/ if $k eq 'magic' || $k eq 'arylen';
  return 0 if $need eq 'alias_ro' && $PLACE_FORM{$k}{alias_ro} eq \&_place_read;   # `eq': a cell may be the word `copy'
  return $k ne 'slice' || !$p->{kv} if $k ne 'scalar' && $self->_holds_place_p($p);
  return 0;
}

# ---- what the other consumers still ask, as readings of the record (until
# their own steps: `\' = 3, `=~' `=' and `OP=' = 5 and 6) ----

# One scalar PLACE by its shape: a `$' variable, an element, `$$r', a one-index
# list slice, a ternary of them or of literals.
sub _scalar_place_p {
  my ($self, $p) = @_;
  my $k = $p->{kind};
  return 1 if $k eq 'scalar' || $k eq 'elem' || $k eq 'lslice' || $k eq 'deref' && $p->{sigil} eq '$';
  return 0 if $k ne 'ternary';
  return !grep { $_->{kind} ne 'const' && !$self->_scalar_place_p($_) } map { $self->_place_of($_) } @{ $p->{arms} };
}

# The operand of `scalar(E)' / `+E' that is one scalar place, or KID itself.
sub _scalar_noop_operand {
  my ($self, $kid) = @_;
  my $p = $self->_place_of($kid);
  return Pl::Place::noop($p) && $self->_scalar_place_p($p) ? $p->{id} : $kid;
}

# An element (named or through a reference, a list slice's included) as the
# target of `=~' / `OP='; a TERNARY is one when an arm is (#1508, #6973).
sub _is_elem_lvalue_target {
  my ($self, $id) = @_;
  my $p = $self->_place_of($id);
  return 0 if Pl::Place::noop($p);
  return grep({ $self->_is_elem_lvalue_target($_) } @{ $p->{arms} }) ? 1 : 0 if $p->{kind} eq 'ternary';
  return !@{ $p->{via} } && ($p->{kind} eq 'elem' || $p->{kind} eq 'lslice') ? 1 : 0;
}

# An assignment to an element, parenthesised or not (#4303).
sub _elem_assign_target_p {
  my ($self, $id) = @_;
  my $p = $self->_place_of($id);
  return !Pl::Place::noop($p) && $p->{kind} eq 'assign' && $self->_is_elem_lvalue_target($p->{target}) ? 1 : 0;
}

# The TERNARY an lvalue expression is, bare or parenthesised: its node, or undef.
sub _ternary_lvalue_id {
  my ($self, $id) = @_;
  my $p = $self->_place_of($id);
  return $p->{kind} eq 'ternary' && !Pl::Place::noop($p) ? $p->{id} : undef;
}

# The operand inside parentheses that hold just one: `(X)' is X.
sub _unparen_id {
  my ($self, $id, $block) = @_;
  my $xo = $self->expr_o;
  while (1) {
    my $n = $xo->get_a_node($id);
    return $id if !$xo->is_internal_node_type($n) || ($n->{type} // '') !~ ($block ? qr/^(?:tree_val|progn)\z/ : qr/^tree_val\z/);
    my $k = $xo->get_node_children($id) || [];
    return $id if @$k != 1;
    $id = $k->[0];
  }
}

# ... and inside the block of `%{ X }'.
sub _only_operand_id { my ($self, $id) = @_; return $self->_unparen_id($id, 1) }

# The AGGREGATE kind of a builtin's FIRST prototype slot, as `&CORE::NAME`
# reads it (#4383): 'array' for `\@` (`;\@` -- pop / shift), 'hash' for `\%`,
# 'aggr' for `\[%@]` / `\[@%]`; undef for anything else.  Perl's own answer
# (`prototype("CORE::NAME")`, the authority Pl::PExpr::Config reads), never a
# hand list; only the leading slot -- every builtin with an aggregate slot
# has it first.
sub _core_amp_aggr_kind {
  my ($name) = @_;
  (my $bare = $name // '') =~ s/\ACORE:://;
  my $p = eval { prototype("CORE::$bare") };
  return undef unless defined $p;
  return 'array' if $p =~ /\A;?\\\@/;
  return 'hash'  if $p =~ /\A;?\\%/;
  return 'aggr'  if $p =~ /\A;?\\\[(?:%\@|\@%)\]/;
  return undef;
}

# A CLASS-NAME argument position (bless's 2nd arg, tie's 2nd arg): a bareword
# there is a STRING, never a call — perl's own rule for those slots.  This is
# a per-builtin ARGUMENT-POSITION rule on purpose: unlike a global
# bareword-is-a-string rule it cannot reach `Foo::init` in expression position
# or a method invocant (task #142 records three failed global attempts).
# Returns the CL string literal, or undef when the argument is not a bareword —
# then the caller generates it normally (quoted string, `shift`, expression…).
# A list assignment's PLACE VECTOR is FLAT (#5503): perl flattens every paren
# level of the left side before it assigns, so `(($p, $q), ($r, $s)) = LIST`
# and `my ($u, ($v, $w)) = LIST` are four / three targets in order, and an
# inner array still slurps the rest (`(($a, @r), $z) = (1, 2, 3)` leaves $z
# undef).  A nested paren group lowers to a nested `(vector …)`, which
# p-list-= read as ONE slot; the nesting is spliced out here, where the place
# vector is built, so every reader of the form (the macro, the magic-write
# scan) sees the targets perl assigns.  An inner group comes in the two
# shapes gen_progn_form's LIST arm builds -- `(vector …)` when every member is
# one scalar, `(p-flatten-args (list …))` when one is an aggregate, an element
# or a slice -- and both are a GROUP here, never a value.  A `(p-list-x …)`
# repeat or any other element form is a target of its own and is kept.
sub _flat_place_vector {
  my ($v) = @_;
  my $members = sub {
    my ($f) = @_;
    return undef unless ref($f) eq 'ARRAY' && @$f && !ref($f->[0]);
    return [@$f[1 .. $#$f]] if $f->[0] eq 'vector';
    return [@{ $f->[1] }[2 .. $#{ $f->[1] }]]
      if $f->[0] eq 'p-flatten-args' && @$f == 2 && ref($f->[1]) eq 'ARRAY'
      && ($f->[1][0] // '') eq 'list' && ($f->[1][1] // '') eq 'list';
    return undef;
  };
  return $v unless ref($v) eq 'ARRAY' && ($v->[0] // '') eq 'vector';
  my @out;
  for my $e (@$v[1 .. $#$v]) {
    my $m = $members->($e);
    if ($m) { my $f = _flat_place_vector(['vector', @$m]); push @out, @$f[1 .. $#$f] }
    else    { push @out, $e }
  }
  return ['vector', @out];
}

# The class operand of bless / tie as a string literal, or undef: an
# expression, or a sub that perl calls there (Pl::Bareword's slot `class').
sub _class_name_bareword {
  my ($self, $kid_id) = @_;
  my $word = $self->_bareword_arg_word($kid_id) or return undef;
  my $name = $word->content;
  return '"' . (($self->environment && $self->environment->current_package) // 'main') . '"'
    if $name eq '__PACKAGE__';
  return undef if $self->expr_o->word_kind($word, 'class') eq 'call';
  $name =~ s/::\z//;   # o:: -> o
  return qq{"$name"};
}

# The literal a bare `NAME` / `NAME()` folds to (task #4982), or undef.  The
# record asked is the one in force HERE (the parse clock, #2871: a use above
# the declaration never sees it); it carries a fold only for a literal scalar a
# `use constant` of THIS unit declared (Pl::Parser::constant_fold_cl; an import
# drops it, Pl::Parser::_imported_record); and it folds only in the package the
# constant was declared in.  `&NAME` (force_user_sub), `CORE::NAME`, a
# qualified spelling and a method call never reach a fold.  The detector
# (#2610) heard this site from PExpr already, so this second question is kept
# out of its table.
sub _constant_fold {
  my ($self, $node, $word, $name) = @_;
  return undef if $node->{force_user_sub} || (ref($word) && $word->{_core_qualified});
  return undef if $name !~ /\A[A-Za-z_]\w*\z/;
  my $env = $self->environment;
  return undef if !$env || !$env->can('get_prototype');
  my $rec = do { local $env->{detect_calls}; $env->get_prototype($name) };
  return undef if ref($rec) ne 'HASH' || !defined $rec->{const_cl}
               || $rec->{from_module};
  return undef if ($rec->{const_pkg} // '') ne ($env->current_package // 'main');
  return $rec->{const_cl};
}

# ---- E2.1: form-producing funcall (the generic call path) ------------------
# Form-producing (E2-converted).  Covers the GENERIC call path — user subs
# (word:is/ok/… = the seam frontier head) and non-special builtins —
# including the prototype machinery ('$'-slot scalar imposition, \@/\%/\$
# auto-boxing), the print-family $_ default, die/warn :loc, my/our
# identity, the split/join wraps, eval (block + string, with the
# lexical-capture alist), and the *wantarray* context wraps.
# Byte-for-byte the text emitter's shapes.  The only remaining decline is
# a non-Word call head (never fires on the corpus — s304 census); the
# decline decision precedes any side effect.
# A statement keyword is never a FUNCTION, and `if` is in %RUNTIME_NAMES, so a
# bareword one lowered to the p-if MACRO with whatever arity it happened to
# have: `my $x = if if if` (legal perl when a lexical sub is named `if` —
# t/op/lexsub.t asserts it) emitted `(p-if (p-if) (p-my-= $x (p-if)))`, a
# zero-argument p-if whose MACROEXPANSION error killed the whole file at load.
# A statement the compiler cannot lower is a DROP — announced, one statement
# lost, the rest of the program runs (#138 family, task #374).
#
# The word list is Pl::PExpr::Config's `statement_keywords`, not a local copy:
# the same six words are already inlined as a regex in several parser sites and
# an seventh copy here would be the drift rule 11 exists to stop.
# The ops a `use open` decides the default layers for (task #1222).  perldoc
# open names exactly these: "the open() and readpipe() functions, as well as
# the qx// and `` operators".  NOT sysopen (perl's raw open takes no PerlIO
# layer stack), not opendir, not pipe — narrower than a guess would be, and
# that is the point.
my %LAYER_SENSITIVE_OPS = map { $_ => 1 } qw(p-open p-backtick);

# The ops whose chars 128-255 map by the site's REGIME (task #2092).
my %CASE_MAP_OPS = map { $_ => 1 } qw(p-lc p-uc p-lcfirst p-ucfirst p-fc);

# Wrap CALL in the layers a `use open` puts in force AT THIS SITE, or hand it
# back untouched.  The pragma is LEXICAL and compile-time, so the Environment's
# scope stack already carries it (set by the `use open` arm in Pl::Parser,
# inherited and restored by push_scope/pop_scope exactly as `use integer` is) —
# all this does is read it at the site and emit the wrapper the runtime macro
# consumes.  A global instead of this was measured wrong twice: a module's own
# `use open` changed its CALLER's `open`, and a block-scoped one leaked out.
sub _wrap_default_layers {
  my ($self, $cl_func, $call, $site_node) = @_;
  return $call unless $LAYER_SENSITIVE_OPS{$cl_func};
  my $parser = ($self->expr_o && $self->expr_o->can('has_parser')
                && $self->expr_o->has_parser) ? $self->expr_o->parser : undef;
  return $call unless $parser;
  my $regions = $parser->lex_home->{_open_regions};
  return $call unless $regions && @$regions;
  my $loc = (ref($site_node) && $site_node->can('location'))
            ? $site_node->location : undef;
  return $call unless $loc;
  my ($in, $out) = Pl::Parser::open_layers_at($regions, $loc);
  return $call unless length($in) || length($out);
  my $esc = sub { my $s = shift // ''; $s =~ s/(["\\])/\\$1/g; return qq{"$s"} };
  return ['p-default-layers', [ $esc->($in), $esc->($out) ], $call];
}

sub gen_funcall_form {

  my $self    = shift;
  my $node    = shift;
  my $node_id = shift;
  my $kids    = shift;

  # A sub called in a builtin's handle slot: `(pl-NAME)' alone is how a
  # bareword handle is spelled there (%p-fh-arg), so the call is wrapped.
  if ($node->{_slot_call}) {
    local $node->{_slot_call};
    return ['progn', $self->gen_funcall_form($node, $node_id, $kids)];
  }

  if (@$kids >= 1) {
    my $fn = $self->expr_o->get_a_node($kids->[0]);
    # An `&NAME(...)` call is NEVER a keyword (#4202: `&unless(5)` calls the
    # user's sub `unless`); PExpr rebuilds it as a funcall Word marked
    # force_user_sub, and that mark is what tells it from a bare keyword.
    if (ref($fn) eq 'PPI::Token::Word' && $fn->can('content')
        && !$node->{force_user_sub}
        && $self->expr_o->statement_keywords->{ $fn->content // '' }) {
      # NOT a `PCL:`-prefixed message: that prefix is the ruled-refusal channel
      # (_shape_expr_error re-raises it, killing the file).  This is a DROP —
      # one statement replaced by nil, announced, the program runs on.
      die "statement keyword `" . $fn->content . "` used as a function\n";
    }
  }

  # Zero-arg special words (Parser wraps them in funcall when followed by
  # operators) and -bareword strings: pure atoms, same bytes as the text
  # emitter's early branch.
  if (@$kids == 1) {
    my $func_node = $self->expr_o->get_a_node($kids->[0]);
    if (ref($func_node) eq 'PPI::Token::Word' && $func_node->can('content')) {
      my $content = $func_node->content() // '';
      my $loc_form = $self->_file_line_token($func_node, $content);
      return $loc_form if defined $loc_form;
      if ($content eq '__PACKAGE__') {
        my $pkg = $self->environment
            ? $self->environment->current_package : 'main';
        $pkg //= 'main';
        return qq{"$pkg"};
      }
      # Perl: -bareword produces string "-bareword" -- a `-NAME` whose NAME is
      # callable here was split into `-` and the call by PExpr's
      # _split_negated_call_words (#476 #4222 #4602), so a Word still spelled
      # `-NAME` here is the bareword.
      if ($content =~ /^-[A-Za-z_]\w*(?:::\w+)*$/) {
        return qq{"$content"};
      }
      # `eof()` WITH EMPTY PARENS is not bare `eof` (#2703): perlfunc --
      # it tests the pseudo-file of every <> file, true only at the end of
      # the LAST one; bare `eof` tests the last-read handle.  The parse
      # keeps no trace of the parens, but the head is the source token,
      # and its next sibling says it.
      if ($content =~ /\A(?:CORE::)?eof\z/ && $func_node->can('snext_sibling')) {
        my $nx = $func_node->snext_sibling;
        return '(p-eof-argv)'
          if $nx && $nx->isa('PPI::Structure::List') && !$nx->schildren;
      }
      # A use of a LITERAL `use constant` IS its literal (task #4982, Kind-A
      # `const-fold`): perl inlines such a constant at every use it compiles
      # after the declaration, so the call through the constant sub's frame
      # and its context bind buy nothing.  With the name OFF, `--facts`
      # prints the fact on the general form (the recursion's guard).
      my $fold = $self->_constant_fold($node, $func_node, $content);
      if (defined $fold) {
        return Pl::Passes::fact('const-fold', 1, $fold)
          if Pl::Passes::enabled('const-fold');
        if (Pl::Passes::facts_enabled() && !$self->{_const_fold_general}) {
          local $self->{_const_fold_general} = 1;
          return Pl::Passes::fact('const-fold', 1,
                                  $self->gen_funcall_form($node, $node_id, $kids));
        }
      }
    }
  }

  # Only plain Word heads: gen_node on a Word is pure (gen_leaf), so the
  # decline→re-run of the text path repeats no side effect.  Non-Word
  # heads (Symbol '&foo' etc.) stay on the text path entirely.
  if (ref($self->expr_o->get_a_node($kids->[0])) ne 'PPI::Token::Word') {
    return undef;
  }

  my $func_name = $self->gen_node($kids->[0]);

  # SUPER::method(args) — indirect-object super call: all args flatten at
  # runtime; the first element of the combined list is the invocant.
  if ($func_name =~ /^SUPER::(.+)$/) {
    my $method = $1;
    my $cur_pkg = ($self->environment && $self->environment->can('current_package'))
                    ? ($self->environment->current_package // 'main')
                    : 'main';
    if (@$kids >= 2) {
      my @arg_forms = map { $self->gen_node_form($_) } @{$kids}[1 .. $#$kids];
      return ['pcl::%pcl-super-indirect', "\"$method\"", "\"$cur_pkg\"", @arg_forms];
    }
    return ['pcl::%pcl-super-indirect', "\"$method\"", "\"$cur_pkg\"", 'nil'];
  }

  my $force_user = $node->{force_user_sub} ? 1 : 0;

  # A name with a builtin form asks the `use subs` registry (#732): perl lets
  # a user sub displace a core builtin ONLY after a compile-time
  # predeclaration (`use subs`/an import) and only for a WEAK keyword —
  # Perl_keyword()'s negative half, Environment::builtin_is_overridable.
  # A plain `sub length {…}` never displaces (the recorder never saw it), and
  # the CORE::-qualified spelling names the builtin UNCONDITIONALLY — PExpr's
  # normalize pre-pass strips the prefix but leaves the _core_qualified
  # marker on the token for exactly this lookup.
  # A `*CORE::GLOBAL::NAME` override lives in ANOTHER package, so the call is
  # emitted QUALIFIED there; a package-scoped one keeps the force_user path.
  my $override_pkg;
  if (!$force_user && exists $RUNTIME_NAMES{$func_name}
      && $self->environment
      && $self->environment->can('builtin_is_overridable')
      && $self->environment->builtin_is_overridable($func_name)) {
    my $fn = $self->expr_o->get_a_node($kids->[0]);
    unless (ref($fn) && $fn->{_core_qualified}) {
      my $at  = (ref($fn) && $fn->can('location')) ? ($fn->location || undef) : undef;
      my $pkg = $self->environment->current_package // 'main';
      my $target = $self->environment->builtin_override_target($pkg, $func_name,
                                                               $at ? @$at[0,1] : ());
      if (defined $target) {
        $force_user   = 1;
        $override_pkg = $target if $target ne $pkg;
      }
    }
  }

  # The `CORE::NAME` spelling names the builtin unconditionally — the same
  # marker the `use subs` lookup above reads, asked once more here because
  # #2100's declared-sub rule must not catch a shim's own `CORE::` delegation.
  my $head_node      = $self->expr_o->get_a_node($kids->[0]);
  # A head the COMPILER built (PExpr::_runtime_op_word) carries the same
  # marker, so it names the runtime's operator too (#1611).
  my $core_qualified = (ref($head_node) && $head_node->{_core_qualified}) ? 1 : 0;
  my $cl_func = defined $override_pkg
                  ? $self->cl_name("${override_pkg}::${func_name}", 1, 1, $core_qualified)
                  : $self->cl_name($func_name, 1, $force_user, $core_qualified, $head_node);
  # The call IS the user's sub whenever cl_name lowered it to `pl-NAME' --
  # including a DECLARED or imported sub whose name is also a runtime
  # operator (#2100: Test::Fatal's `exception').  Both tail decisions below
  # (the #2636 copy-back and the *wantarray* bind) ask THIS, not the name
  # table, so they cannot disagree with the head they wrap: `exception {..}'
  # as a call argument ran in the statement's VOID context and Try::Tiny
  # returned nothing (#3825).
  my $user_call = ($force_user || !exists $RUNTIME_NAMES{$func_name}
                   || $cl_func =~ /(?:\A|::)\|?pl-/) ? 1 : 0;

  # `readpipe EXPR` — the NAMED spelling of `` `CMD` ``/`qx`/`` <<`TAG` ``, and
  # the SAME runtime function they lower to (task #734): one command capture,
  # four surface syntaxes, so the #731 list-context record split is shared
  # rather than re-derived.  It is spelled here and not in %RUNTIME_NAMES
  # because the runtime name differs from the perl name AND because a package
  # that displaced the builtin with `use subs` must keep winning — the same
  # question `Pl::PExpr::_make_command_node` asks for the term spellings
  # (#703), asked through the same Environment registry so the two cannot
  # disagree.  `&readpipe(…)` (force_user_sub) bypasses builtins as always.
  if ($func_name eq 'readpipe' && !$node->{force_user_sub}) {
    my $fn   = $self->expr_o->get_a_node($kids->[0]);
    my $at   = ($fn && ref($fn) && $fn->can('location')) ? ($fn->location || undef) : undef;
    my $pkg  = $self->environment ? ($self->environment->current_package // 'main') : 'main';
    # CORE::readpipe (the _core_qualified marker, #732) is the builtin even
    # inside a `use subs "readpipe"` package.
    my $target = (!(ref($fn) && $fn->{_core_qualified})
                  && $self->environment
                  && $self->environment->can('builtin_override_target'))
                 ? $self->environment->builtin_override_target($pkg, 'readpipe',
                                                               $at ? @$at[0,1] : ())
                 : undef;
    $cl_func = !defined $target      ? 'p-backtick'
             : $target eq $pkg       ? $cl_func
             : $self->cl_name("${target}::readpipe", 1, 1);
  }

  # `system { PROG } LIST` / `exec { PROG } LIST` — PExpr marks the funcall
  # `indirect_program`; the leading :program keyword tells the runtime that
  # the first argument is the program and the LIST is argv (#2082).  Only the
  # builtin gets it: a `use subs` override (cl_func not p-…) keeps the plain
  # argument list.
  if ($node->{indirect_program} && $cl_func =~ /^p-(?:system|exec)$/) {
    return [$cl_func, ':program',
            map { $self->gen_node_form($_) } @{$kids}[1 .. $#$kids]];
  }

  # ---- converted special branches (same order as the text emitter; a
  # ---- non-matching shape FALLS THROUGH to the generic tail, exactly
  # ---- like the text branches do) ----

  # require BAREWORD in expression context → (p-require "Module")
  if ($func_name eq 'require' && @$kids == 2) {
    my $arg_node = $self->expr_o->get_a_node($kids->[1]);
    my $mod;
    if (ref($arg_node) eq 'PPI::Token::Word') {
      $mod = $arg_node->content;
    }
    elsif ($self->expr_o->is_internal_node_type($arg_node)
           && $arg_node->{type} eq 'funcall') {
      my $ak = $self->expr_o->get_node_children($kids->[1]);
      if (@$ak == 1) {
        my $w = $self->expr_o->get_a_node($ak->[0]);
        $mod = $w->content if ref($w) eq 'PPI::Token::Word';
      }
    }
    if (defined $mod && $mod =~ /^\w+(?:::\w+)*$/) {
      return ['p-require', "\"$mod\""];
    }
    # Non-bareword `require EXPR` (a variable, e.g. the inserted bare-require
    # $_): perl's EXPR form has FILENAME semantics — and p-require-file also
    # dispatches a numeric value to the version check.
    return ['p-require-file', $self->gen_node_form($kids->[1])];
  }

  # eval BLOCK / eval STRING — mirrors the text emitter branch for branch.
  # Block forms → (p-eval-block …) [inline_lambda bodies stay a raw atom
  # until that conversion]; string/computed forms → (p-eval …) carrying the
  # lexical-capture alist (docs/eval-lexical-capture.md).
  # `evalbytes STRING` (the KEYWORD: cl_name lowered it to the builtin, so not
  # a user's sub of that name, #4603) is eval STRING with a byte-string
  # operand (#5271, s543k): the SAME three site inputs -- the alist, the
  # features, the `our:` aliases -- and the same context bind; only the head
  # differs (p-evalbytes refuses a wide character, then compiles as p-eval).
  my $bytes_eval = ($func_name eq 'evalbytes' && !$user_call && @$kids == 2) ? 1 : 0;
  if (($func_name eq 'eval' || $bytes_eval) && @$kids == 2) {
    my $arg_node = $self->expr_o->get_a_node($kids->[1]);
    # Every spelling -- eval BLOCK and eval STRING (#2800) -- is bound by
    # the eval node's own context.
    my $ctx = $self->expr_o->get_node_context($node_id);
    my $wrap = sub {
      my ($inner) = @_;
      return $inner if $ctx == INHERIT_CTX;
      return $self->_ctx_wrap_form($inner, $ctx);
    };
    return $wrap->($self->_gen_eval_string_form($self->gen_node_form($kids->[1]),
                                                'p-evalbytes'))
      if $bytes_eval;
    if ($self->expr_o->is_internal_node_type($arg_node)) {
      if ($arg_node->{type} eq 'anon_sub') {
        my $block_kids = $self->expr_o->get_node_children($kids->[1]);
        # empty eval {}: text emits "(p-eval-block )" (trailing space) —
        # normalize at E2.final with the other empty-shape quirks
        return undef if !@$block_kids;
        my @body_forms = map { $self->gen_node_form($_) } @$block_kids;
        return $wrap->(['p-eval-block', @body_forms]);
      }
      elsif ($arg_node->{type} eq 'inline_lambda') {
        # The body is always forms (structural, or v1's text as one raw form
        # — Phase B3); body-less = an analysis-only tree, never emitted.
        my $bf = $arg_node->{body_form}
          or die "PCL internal: analysis-only inline_lambda (eval) reached emission\n";
        return $wrap->(['p-eval-block', @$bf]);
      }
      elsif ($arg_node->{type} eq 'func_ref' && $arg_node->{block_arg}) {
        # A BLOCK's func_ref (PExpr marks it).  An anonymous-sub literal --
        # `eval sub { ... }` -- is eval STRING of the code ref and takes the
        # string arm below: the sub is never called (the do twin, #3945).
        my $func_ref = $self->gen_node_form($kids->[1]);
        return $wrap->(['p-eval-block', ['funcall', $func_ref]]);
      }
      else {
        # Internal node that is NOT a block form = interpolated/computed
        # STRING — still eval STRING, must carry the capture alist.
        # Bound by its context exactly as eval BLOCK is (#2800).
        return $wrap->($self->_gen_eval_string_form($self->gen_node_form($kids->[1])));
      }
    }
    else {
      # eval STRING (plain string literal) with the caller's in-scope
      # lexicals as an alist (docs/eval-lexical-capture.md).
      return $wrap->($self->_gen_eval_string_form($self->gen_node_form($kids->[1])));
    }
  }

  # An unlabelled next/last/redo whose loop is not LEXICALLY here (task #1022
  # half (a)).  Parser2::_mark_dynamic_loop_exits stamped the keyword token
  # when the walk out to the sub/file boundary met no loop; perl would exit the
  # innermost DYNAMICALLY enclosing loop, which is the caller's.  Emitting the
  # lexical exit anyway is a silent wrong in one spelling (`for` ran to
  # completion with the statements after the call still executing, n=303 where
  # perl says 1) and an SBCL compile error in the other ("attempt to GO to
  # nonexistent tag"), so it becomes a run-time, trappable die at the site.
  # A bare exit with no loop ANYWHERE keeps perl's own text.
  if ($func_name eq 'next' || $func_name eq 'last' || $func_name eq 'redo') {
    my $fn = $self->expr_o->get_a_node($kids->[0]);
    if (ref($fn) && defined $fn->{_pcl_dyn_loop_exit}) {
      # Half (b): the exit is PERFORMED, against the innermost dynamically
      # enclosing loop's frame (%p-dyn-loop-exit throws to it), and dies with
      # perl's own text when no frame is active.  The die below is the Kind-A
      # gate's OFF arm — with no frame emitted, the two halves must agree.
      return ['%p-dyn-loop-exit', ":$func_name"]
        if Pl::Passes::enabled('dyn-loop-exit');
      my $in_sub = $fn->{_pcl_dyn_loop_exit};
      my $msg = length $in_sub
        ? qq{PCL: unsupported: "$func_name" exiting subroutine $in_sub }
          . qq{(dynamic loop exit; docs/not-supported.md)}
        : qq{Can't "$func_name" outside a loop block};
      return ['p-die', cl_string_literal($msg)];
    }
  }

  # next/last/redo LABEL → (p-next LABEL) etc.
  if (($func_name eq 'next' || $func_name eq 'last' || $func_name eq 'redo')
      && @$kids == 2) {
    my $arg_node = $self->expr_o->get_a_node($kids->[1]);
    if ($self->expr_o->is_internal_node_type($arg_node) &&
        $arg_node->{type} eq 'funcall') {
      my $arg_kids = $self->expr_o->get_node_children($kids->[1]);
      if (@$arg_kids == 1) {
        my $label_node = $self->expr_o->get_a_node($arg_kids->[0]);
        if (ref($label_node) eq 'PPI::Token::Word') {
          my $label = cl_sym($label_node->content());
          my $word  = $self->expr_o->get_a_node($kids->[0]);
          return [$cl_func, $label] if !ref $word || !$word->{_pcl_label_elsewhere};
          # No loop of this file has the label: it is a caller's, in its file.
          return ['p-last-dynamic', $label,
                  $func_name eq 'last' ? () : '"' . uc($func_name) . '"'];
        }
      }
    }
  }

  # goto — tail-call (&sub / &$cref), goto LABEL (throw-wrap or lexical go),
  # and computed goto EXPR.  Falls through to the generic tail only for a
  # shape none of these match (which the text emitter never produced).
  if ($func_name eq 'goto' && @$kids == 2) {
    my $arg_node = $self->expr_o->get_a_node($kids->[1]);

    # goto &funcname — tail-call to a named sub.
    if (ref($arg_node) eq 'PPI::Token::Symbol' &&
        $arg_node->content() =~ /^&(.+)$/) {
      my $target = $self->cl_name($1, 1, 1);   # `&' names no builtin (#7443)
      return ['p-goto-sub', "#'$target"];
    }

    # goto &$scalar — tail-call via dynamic coderef (Cast '&' prefix_op).
    # goto wants the coderef MENTION, not the call the `&` prefix lowers to.
    if (defined(my $amp_id = $self->_amp_cast_operand_id($kids->[1]))) {
      return ['p-goto-sub', ['p-get-coderef', $self->gen_node_form($amp_id)]];
    }

    # goto LABEL — forward (catch-wrapped) throw, else lexical (go).
    if ($self->expr_o->is_internal_node_type($arg_node) &&
        $arg_node->{type} eq 'funcall') {
      my $arg_kids = $self->expr_o->get_node_children($kids->[1]);
      if (@$arg_kids == 1) {
        my $label_node = $self->expr_o->get_a_node($arg_kids->[0]);
        if (ref($label_node) eq 'PPI::Token::Word') {
          my $label = $label_node->content();
          my $parser = ($self->expr_o->can('has_parser')
                        && $self->expr_o->has_parser) ? $self->expr_o->parser : undef;
          my $home  = $parser && $parser->lex_home;
          my $catch = $home && $home->{_catch_labels};
          if ($catch && $catch->{$label}) {
            # [TAG] = a #1747 nested-label entry: the thrown 1 sets its flag.
            my $c = $catch->{$label};
            return ref $c ? ['throw', $c->[0], '1'] : ['throw', $c, 'nil'];
          }
          # #2013: a FORWARD goto (its label's tagbody not open yet) that no
          # wrap took -- a `local` or an unhoistable declaration stands
          # between -- cannot be a (go): announced, it falls through (rule
          # 12's effect-only boundary; ir-spec 6.4).
          return ['p-goto-unlowered', cl_string_literal($label)]
            if $home && $home->{_goto_fwd} && $home->{_goto_fwd}{$label};
          return ['progn', ['p-signal-point'], ['go', ':' . cl_sym($label)]];
        }
      }
    }

    # goto EXPR (computed) — no-op stub (CL tags are not first-class).
    return ['p-goto-computed', $self->gen_node_form($kids->[1])];
  }

  # do { BLOCK } — inline evaluation, returns last value.  (do FILE has a
  # non-internal-node arg and falls through to the generic tail, which
  # carries the do ctx-wrap.)  Only the BLOCK's func_ref is called: `do sub
  # { ... }` / `do(sub { ... })` is `do EXPR` with a CODE ref -- perl's do
  # FILE on the ref's string, which fails (undef, $! ENOENT) and never calls
  # the sub (probed 5.40.3, #3945) -- so that func_ref takes the generic tail.
  if ($func_name eq 'do' && @$kids == 2) {
    my $arg_node = $self->expr_o->get_a_node($kids->[1]);
    if ($self->expr_o->is_internal_node_type($arg_node)) {
      if ($arg_node->{type} eq 'func_ref' && $arg_node->{block_arg}) {
        $self->_do_deref_base($node_id, $arg_node->{block_tail}) if $arg_node->{block_tail};
        my $func_ref = $self->gen_node_form($kids->[1]);
        my $ctx = $self->expr_o->get_node_context($node_id);
        return ['funcall', $func_ref] if $ctx == INHERIT_CTX;
        return $self->_ctx_wrap_form(['funcall', $func_ref], $ctx);
      }
      elsif ($arg_node->{type} eq 'anon_sub') {
        my $block_kids = $self->expr_o->get_node_children($kids->[1]);
        my @body_parts = map { $self->gen_node_form($_) } @$block_kids;
        return ['progn', @body_parts];
      }
      elsif ($arg_node->{type} eq 'inline_lambda') {
        # do { BLOCK } parsed as inline_lambda: the body is always forms
        # (structural, or v1's text as one raw form — Phase B3).
        my $ctx  = $self->expr_o->get_node_context($node_id);
        my $bf = $arg_node->{body_form}
          or die "PCL internal: analysis-only inline_lambda (do) reached emission\n";
        return ['progn', @$bf] if $ctx == INHERIT_CTX;
        return $self->_ctx_wrap_form(['progn', @$bf], $ctx);
      }
    }
  }

  # grep/map EXPRESSION form: grep EXPR, LIST → (p-grep (lambda ($_) EXPR) LIST).
  # The BLOCK/lambda form (first arg is the block's inline_lambda, or the
  # parser-less anon_sub) is NOT handled here — it is a plain funcall that
  # rides the generic tail, which gen_node_form's the lambda child (the
  # inline_lambda emitter's output, embedded as a raw atom until THAT emitter
  # is converted — E2's final step — at which point grep/map go structural
  # with no change here).  Exactly the text emitter's split: only the
  # non-lambda first arg gets the lambda wrap.
  # An anonymous `sub { … }` is a func_ref, and for map / grep it is an
  # EXPRESSION, never the block (perl: `map BLOCK LIST` needs the `{` right
  # after `map`): `map(sub { $_ + 1 }, LIST)` is a list of code refs, and
  # `grep(sub { 0 }, LIST)` keeps every element, a code ref being true
  # (#5504 -- the sub's BODY ran per element).  A user (&@) sub's `sub { }`
  # argument is its block argument, but that is a call, not this arm.
  if (($func_name eq 'grep' || $func_name eq 'map') && @$kids >= 2) {
    my $first_arg_node = $self->expr_o->get_a_node($kids->[1]);
    my $is_lambda_form = $self->expr_o->is_internal_node_type($first_arg_node) &&
                         ($first_arg_node->{type} eq 'inline_lambda' ||
                          $first_arg_node->{type} eq 'anon_sub');
    if (!$is_lambda_form) {
      my $expr_form = $self->gen_node_form($kids->[1]);
      my @rest = map { $self->place_form($self->_place_of($kids->[$_]), 'item') } 2 .. $#$kids;
      # each element's EXPR is a match scope, as the block form's body is
      # (#684; Pl::Parser2::_match_scoped's gate)
      $expr_form = ['p-match-scope', $expr_form]
        if Pl::Manifest::may_write_match_state($expr_form);
      return $self->_list_builder_in_ctx(
        [$cl_func, ['lambda', ['list', '$_'], $expr_form], @rest], $node_id);
    }
  }

  # bless(REF, CLASSNAME): bareword class → string; default = current pkg.
  if ($func_name eq 'bless' && @$kids >= 2) {
    my $ref_arg = $self->gen_node_form($kids->[1]);
    my $cur_pkg = $self->environment ? $self->environment->current_package : 'main';
    my $class_arg = "\"$cur_pkg\"";
    if (@$kids >= 3) {
      $class_arg = $self->_class_name_bareword($kids->[2])
                // $self->gen_node_form($kids->[2]);
    }
    return ['p-bless', $ref_arg, $class_arg];
  }

  # tie VARIABLE, CLASSNAME, LIST: same class-name argument position as bless.
  # `tie %h, Tie::StdHash;` (trailing bareword, no LIST) parses as a funcall —
  # every other shape already reaches here as a string (task #142).
  #
  # tie/untie on an ELEMENT need the element's BOX, because the tie proxy IS
  # the box's value slot: `tie $h{foo}, 'C'` on the element's VALUE reached
  # p-tie with a raw string and took the announce-and-drop arm, so `tied
  # $h{foo}` read undef (task #1950).  The box spellings are `tied`'s and
  # `pos`'s own, shared through _elem_box_form.
  # tie/untie/tied on a SCALAR DEREFERENCE -- `tie ${"${pkg}::$name"}, …`,
  # core Env.pm's own spelling (task #155 phase 3) -- need the scalar's BOX,
  # and p-cast-$ answers a symbolic name with its VALUE: p-cast-$-box is the
  # same resolver answering the (vivified) package scalar's box.
  if (($func_name eq 'tie' || $func_name eq 'untie' || $func_name eq 'tied')
      && @$kids >= 2) {
    my $t = $self->gen_node_form($kids->[1]);
    if (ref $t eq 'ARRAY' && ($t->[0] // '') eq 'p-cast-$') {
      my $box = ['p-cast-$-box', @{$t}[1 .. $#$t]];
      return ['p-untie', $box] if $func_name eq 'untie';
      return ['p-tied', $box]  if $func_name eq 'tied';
      if (@$kids >= 3) {
        my $class_arg = $self->_class_name_bareword($kids->[2])
                     // $self->gen_node_form($kids->[2]);
        my @rest = map { $self->gen_node_form($kids->[$_]) } 3 .. $#$kids;
        return ['p-tie', $box, $class_arg, @rest];
      }
    }
  }
  if (($func_name eq 'tie' || $func_name eq 'untie') && @$kids >= 2) {
    if (my $box = $self->_elem_box_form($kids->[1])) {
      return ['p-untie', $box] if $func_name eq 'untie';
      if (@$kids >= 3) {
        my $class_arg = $self->_class_name_bareword($kids->[2])
                     // $self->gen_node_form($kids->[2]);
        my @rest = map { $self->gen_node_form($kids->[$_]) } 3 .. $#$kids;
        return ['p-tie', $box, $class_arg, @rest];
      }
    }
  }
  if ($func_name eq 'tie' && @$kids >= 3) {
    my $class_arg = $self->_class_name_bareword($kids->[2]);
    if (defined $class_arg) {
      my @rest = map { $self->gen_node_form($kids->[$_]) } 3 .. $#$kids;
      return ['p-tie', $self->gen_node_form($kids->[1]), $class_arg, @rest];
    }
  }

  # push/unshift: flatten @-sigiled / @-deref arguments.
  if (($func_name eq 'push' || $func_name eq 'unshift') && @$kids >= 2) {
    my $target = $self->gen_node_form($kids->[1]);
    my @items;
    for my $i (2 .. $#$kids) {
      my $arg_node = $self->expr_o->get_a_node($kids->[$i]);
      my $arg = $self->gen_node_form($kids->[$i]);
      my $should_flatten = 0;
      if (ref($arg_node) eq 'PPI::Token::Symbol') {
        my $sigil = substr($arg_node->content(), 0, 1);
        $should_flatten = 1 if $sigil eq '@';
      }
      elsif ($self->expr_o->is_internal_node_type($arg_node) &&
             $arg_node->{type} eq 'prefix_op') {
        my $arg_kids = $self->expr_o->get_node_children($kids->[$i]);
        if (@$arg_kids >= 1) {
          my $cast_node = $self->expr_o->get_a_node($arg_kids->[0]);
          if (ref($cast_node) eq 'PPI::Token::Cast' && $cast_node->content() eq '@') {
            $should_flatten = 1;
          }
        }
      }
      $arg = ['p-flatten', $arg] if $should_flatten;
      push @items, $arg;
    }
    # Kind-A `local-push` (task #996 half A3, licensed by #1140's array
    # facts): one scalar appended to a `my @a` nothing else can reach needs
    # none of p-push-impl's generality.
    my $lpush = $func_name eq "push" && @items == 1
      && $self->_local_push_ok($kids->[1], $kids->[2], $target);
    return Pl::Passes::fact("local-push", $lpush, ["%p-push1", $target, $items[0]])
      if $lpush && Pl::Passes::enabled("local-push");
    return Pl::Passes::fact("local-push", $lpush, [$cl_func, $target, @items]);
  }

  # readline(BAREWORD) / select(BAREWORD): the arg is a filehandle name — and
  # it goes out through `_fh_sym`, the ONE handle-name emitter, or this site
  # spells a name the `open` beside it does not: `readline(main::FH2)` used to
  # keep its qualifier while `open(main::FH2, …)` canonicalised to `FH2`, which
  # is two symbols for one handle and a read that finds nothing (#491).
  if (($func_name eq 'readline' || $func_name eq 'select') && @$kids == 2) {
    my $head = $func_name eq 'readline' ? 'p-readline' : 'p-select';
    my $word = $self->_bareword_arg_word($kids->[1]);
    return [$head, "'" . $self->_fh_sym($word->content // '')]
      if $word && $self->expr_o->word_kind($word, 'star') ne 'call';
  }

  # tied($a[i]) / tied($h{k}) / tied($r->[i]) / tied($r->{k}): needs the box,
  # because the tie proxy IS the box's value slot.  All four kinds, from the
  # shared table — the deref pair used to be missing here exactly as it was
  # missing from `pos` before task #960.
  if ($func_name eq 'tied' && @$kids == 2) {
    if (my $box = $self->_elem_box_form($kids->[1])) { return ['p-tied', $box] }
  }

  # pos($a[i]) / pos($h{k}) / pos($r->[i]) / pos($r->{k}): needs the box, since
  # *p-match-pos* is keyed by BOX IDENTITY — a raw element reads and writes
  # nothing.  ALL FOUR element kinds, spelled from a table like the `delete`
  # arm just below: the DEREF pair was missing, so `pos($c->{tmp}) = 0` (the
  # shape Text::CSV_PP uses) wrote to a value and `pos($c->{tmp})` read undef,
  # while the same code through a named hash worked (task #960).
  if ($func_name eq 'pos' && @$kids == 2) {
    if (my $box = $self->_elem_box_form($kids->[1])) { return ['p-pos', $box] }
  }

  # delete on array/hash elements and slices: pass container + key/index.
  if ($func_name eq 'delete' && @$kids == 2) {
    my ($kind, $container, @keys) = $self->_elem_container_key($kids->[1]);
    my %head = (
      'a_acc'          => 'p-delete-array',
      'h_acc'          => 'p-delete',
      'a_ref_acc'      => 'p-delete-array',
      'h_ref_acc'      => 'p-delete',
      'slice_h_acc'    => 'p-delete-hash-slice',
      'slice_a_acc'    => 'p-delete-array-slice',
      'kv_slice_h_acc' => 'p-delete-kv-hash-slice',
      'kv_slice_a_acc' => 'p-delete-kv-array-slice',
    );
    # Without the two ref arms the element lowered as a VALUE and delete got
    # one argument — an arity crash, not a wrong answer.
    if ($kind && $head{$kind}) {
      my $form = [$head{$kind}, $container, @keys];
      # A DELETE OF A SLICE IS STILL A SLICE, so it is its LAST element in
      # scalar context and not the COUNT of what it removed (ir-spec 3.2e,
      # #1923 — task #1990).  All four slice kinds take the same wrapper the
      # READ forms take; the two ELEMENT kinds return one value and must not.
      # Probed 5.40.3 over ten shapes: `my $d = delete %h{"a"}` is 1 (the
      # value), `delete @h{"c","d"}` is 4 (the last value), `delete %arr[0]`
      # is 10, `delete @arr[2,3]` is 40 — PCL answered the pair/element count
      # for every one, which also made `delete %j{"q"}` on a ZERO value TRUE.
      $form = $self->_slice_in_context_form($form, $node_id)
        if $kind =~ /^(?:kv_)?slice_[ha]_acc\z/;
      return $form;
    }
  }

  # exists on array/hash elements, refs, and sub/coderef existence.
  if ($func_name eq 'exists' && @$kids == 2) {
    if (my ($pkg, $name) = $self->_amp_sub_name($kids->[1])) {
      return ['p-sub-exists', "\"$pkg\"", "\"$name\""];
    }
    if (defined(my $amp_id = $self->_amp_cast_operand_id($kids->[1]))) {
      return ['p-coderef-exists-p', $self->gen_node_form($amp_id)];
    }
    my ($kind, $container, @keys) = $self->_elem_container_key($kids->[1]);
    my %head = (
      'a_acc'     => 'p-exists-array',
      'h_acc'     => 'p-exists',
      'a_ref_acc' => 'p-exists-array',
      'h_ref_acc' => 'p-exists',
    );
    return [$head{$kind}, $container, $keys[0]] if $kind && $head{$kind};
  }

  # defined: sub/coderef defined check, and bareword-filehandle check.
  if ($func_name eq 'defined' && @$kids == 2) {
    if (my ($pkg, $name) = $self->_amp_sub_name($kids->[1])) {
      return ['p-sub-defined', "\"$pkg\"", "\"$name\""];
    }
    if (defined(my $amp_id = $self->_amp_cast_operand_id($kids->[1]))) {
      return ['p-coderef-defined-p', $self->gen_node_form($amp_id)];
    }
    # `defined *{EXPR}` / `defined *$x`: does the glob EXIST -- perl's rv2gv
    # creates nothing under `defined` (task #4301).  The operand is the one
    # the `*` Cast lowering itself takes.
    if (defined(my $glob_id = $self->_cast_operand_id($kids->[1], '*'))) {
      return ['p-glob-defined',
              $self->_paren_deref_base_form($glob_id, 1)
              // $self->gen_node_form($glob_id)];
    }
    # A bareword is a word like any other: perl has no handle test here (#398).
  }

  # undef &funcname — undefine a sub (keeps it in the exists table).
  if ($func_name eq 'undef' && @$kids == 2) {
    if (my ($pkg, $name) = $self->_amp_sub_name($kids->[1])) {
      return ['p-undef-sub', "\"$pkg\"", "\"$name\""];
    }
    # undef &{expr} / undef &$cref — the coderef mention, not a call.
    if (defined(my $amp_id = $self->_amp_cast_operand_id($kids->[1]))) {
      return ['p-undef', ['p-get-coderef', $self->gen_node_form($amp_id)]];
    }
  }

  # ---- from here on: the text emitter's generic tail, form-shaped ----

  # `&NAME(...)` IGNORES the prototype (perlsub), so it asks no prototype: no
  # slot context, no reference slot -- and no detector-table entry, since
  # nothing installed later can change how it parses (#3260).  The ONE reading
  # is Pl::PExpr::call_prototype, which the argument CONTEXT asks too (#3859).
  my $proto = $self->environment
            ? $self->expr_o->call_prototype($node, $func_name) : undef;
  # A call that lowers to the core BUILTIN obeys the builtin, never the record
  # of a user sub of the same name (`sub read (*\$$;$) { CORE::read($_[0],
  # $$buf, $_[2]) }`, lib/autodie.pm: #6982).  The lookup itself stays: it is
  # what notes "read as the builtin here" for the #2610 detector.
  $proto = undef if !$user_call && Pl::PExpr::Config::is_core_keyword($func_name);
  my @ref_params;
  if ($proto && $proto->{is_proto} && $proto->{params}) {
    @ref_params = map { $_->{proto_type} // $_->{name} } @{$proto->{params}};
  }

  # '$'-slot scalar imposition only when args >= mandatory-param count
  # (fewer args = an array is flattening across the slots; see the text
  # emitter's comment for the full rule).
  my $n_call_args = $#$kids;
  my $may_impose_scalar =
       @ref_params
    && defined $proto->{min_params}
    && $proto->{min_params} >= 0
    && $n_call_args >= $proto->{min_params};

  # Functions that modify their arguments (chop/chomp/undef) need l-value
  # access: undef $hash{k} / undef $arr[i] must receive the box, not the
  # unboxed value.  Same rule as the text emitter's %lvalue_funcs.
  my %lvalue_funcs = map { $_ => 1 } qw(chop chomp undef);
  # (A USER sub's arguments are perl's @_: _user_arg_form.)
  my $user_args    = index($cl_func, 'pl-') >= 0;
  my $needs_lvalue = !$user_args && $lvalue_funcs{$func_name};
  my $need         = $user_args ? $self->_arg_need($func_name) : undef;

  # Arguments are NOT the tail call: clear tail_position around their
  # generation so they get their own annotated context.
  my $saved_tail = $self->environment ? $self->environment->tail_position : 0;
  $self->environment->tail_position(0) if $self->environment && $saved_tail;

  # #2636: a user sub this file has no record of (qualified, imported, not
  # yet seen) is an UNSEEN callee -- copy-in / copy-out its raw-slot scalars.
  # A sub WITH a record is the #189 writes_args fact's, at VarAnnotator --
  # which walks no anonymous sub's body, so a raw slot still met at the call of
  # a known WRITER is one it could not see: the same copy-back (#7420).
  my $cb = $user_call && $user_args
        && (!$self->sub_info->{$func_name} || $self->sub_info->{$func_name}{writes_args})
        && !_core_namespace_callee($func_name) ? { bind => [] } : undef;
  local $self->{_copy_back} = $cb;

  my @args;
  for my $i (1 .. $#$kids) {
    my $param_idx = $i - 1;
    my $place = $user_args ? $self->_place_of($kids->[$i]) : undef;
    my $kid   = $place ? $self->_place_node($place) : $kids->[$i];
    my $impose_scalar = ($may_impose_scalar
                         && $param_idx < @ref_params
                         && defined $ref_params[$param_idx]
                         && $ref_params[$param_idx] eq '$');
    $self->expr_o->set_node_context($kid, SCALAR_CTX) if $impose_scalar;

    # A REFERENCE slot (`\$ \@ \% \& \* \[$@%]`) passes `\ARG`.
    my $ref_form = $param_idx < @ref_params
                 ? $self->_ref_slot_form($ref_params[$param_idx], $kid) : undef;
    if (defined $ref_form) { push @args, $ref_form; next; }

    # open(FH, DUP-MODE, BAREWORD): the THIRD argument of a DUP open is a
    # filehandle DESIGNATOR, not a filename, so a bareword there is a handle
    # NAME and goes out through `_fh_sym` like readline's above (task #594).
    # `open(my $d, ">&", STDOUT)` used to emit the BARE CL symbol and die
    # "The variable STDOUT is unbound", taking the whole top-level form with
    # it — the third site of one family: #452 fixed `<FH>` and print's `:fh`
    # slot, #491 the qualified spellings, and neither reached here.
    #
    # An ARGUMENT override rather than an arm of its own above, so the
    # generic tail's CONTEXT WRAP still applies: an early return dropped the
    # `(p-list-ctx …)` around `ok(open(F, ">&", STDOUT))` — measured on
    # t/io/dup.t, and the kind of shape change an emission A/B is for.
    my $dup_src = ($func_name eq 'open' && @$kids == 4 && $i == 3)
                ? $self->_dup_source_handle($kids->[2], $kids->[3]) : undef;

    my $saved_lvalue = $self->lvalue_context;
    $self->lvalue_context(1) if $needs_lvalue;
    # `keys %{ $h{k} }' creates the hash it walks (#3720), like `%{ X } = ...'.
    local $self->{_hash_walk_operand} = $kid if $func_name =~ /^(?:CORE::)?(?:keys|values|each)\z/;
    my $item = $i > 1 && ($cl_func eq 'p-map' || $cl_func eq 'p-grep' || $cl_func eq 'p-sort' && _sort_walks_items_p($args[0]));
    delete local $self->{_arm_need}{$kid} if $item;       # an item here, whatever reads the answer
    my $arg = defined $dup_src ? $dup_src
            : $place           ? $self->place_form($place, $need, $impose_scalar)
            : $item            ? $self->place_form($self->_place_of($kid), 'item')
            :                    $self->gen_node_form($kid);
    $self->lvalue_context($saved_lvalue);
    # A CORE builtin's `$` slot (its prototype: core_arg_context, the reading
    # the argument's SCALAR annotation came from, #2004) fed an aggregate
    # leaf takes the aggregate's COUNT (#2030: `sprintf(@arr)`).  `scalar(@a)`
    # is that count already (its head IS p-scalar).
    $arg = $self->_aggregate_leaf_count_form($kid, $arg)
      if !$user_args && $cl_func ne 'p-scalar'
      && exists $self->expr_o->known_no_of_params->{$func_name}
      && (Pl::PExpr::Config::core_arg_context($func_name, $param_idx) // '') eq 'SCALAR';

    # Write slot 3 of the #873 family, and the one perl makes CONDITIONAL:
    # `open $1, …` on a DEFINED capture is an ordinary symbolic filehandle
    # NAME and open proceeds, while `open $99, …` on an undef one would have
    # to autovivify a glob into a read-only scalar and dies (probed 5.40.3 —
    # the difference is the vivification, not the variable).  The condition is
    # therefore a RUN-TIME one; p-capture-fh is the identity on a defined
    # value, so p-open sees exactly what it saw before.
    if ($func_name eq 'open' && $i == 1
        && defined $self->_capture_read_group(Pl::CLForm::to_flat($arg))) {
      $arg = ['p-capture-fh', $arg];
    }

    # the runtime's own in-place converters take ONE cell, no list
    $arg = ['p-list-scalar', $arg]
      if $place && $place->{kind} eq 'lslice' && $func_name =~ /\Autf8::(?:en|de)code\z/;
    $arg = ['p-scalar', $arg]
      if $impose_scalar && !$place && !$self->_is_one_scalar($self->_place_of($kid), 'value', $arg);

    push @args, $arg;
  }

  # `&CORE::NAME(REF, ...)` follows the builtin's PROTOTYPE (perldoc CORE): an
  # aggregate first slot (`\@` push / unshift / splice / pop / shift, `\[%@]`
  # keys / values / each) takes the aggregate as a REFERENCE, which the
  # runtime checks and dereferences -- the plain call took the reference as
  # the array and died "Experimental push on scalar" or a raw type error
  # (#4383).  The arity half is #1577's.
  if ($node->{amp_core} && @args) {
    my $kind = _core_amp_aggr_kind($func_name);
    (my $bare = $func_name) =~ s/\ACORE:://;
    $args[0] = ['p-core-amp-aggr', $args[0], qq{"$bare"}, ":$kind"] if $kind;
  }

  # Bare print/say/printf defaults to $_ (a `:fh …` marker is not a list
  # arg).  The text emitter's regex runs on arg text; to_flat gives the
  # same text for form args (a form never starts with ':fh').
  # (Not for a USER sub of the name: a feature-gated `say` where it is no
  # keyword is called with what it was given, #4603.)
  if (($func_name eq 'print' || $func_name eq 'say' || $func_name eq 'printf')
      && !$user_call) {
    push @args, '$_'
      unless grep { Pl::CLForm::to_flat($_) !~ /^:fh\b/ } @args;
  }

  $self->environment->tail_position($saved_tail) if $self->environment && $saved_tail;

  # THE 4-ARGUMENT `substr` WRITES ITS TARGET, so that argument is a place —
  # perl's loose lvalue context again, and the third of the three spellings
  # _lvalue_target_form serves (task #960).  Keyed on the ARGUMENT COUNT
  # because that is what makes the call a write: 2 and 3 arguments READ, and
  # imposing lvalue context on a read would promote an element to a box on
  # every access, which is exactly the cost the boxed-aggregates work removed.
  if ($cl_func eq 'p-substr' && @args == 4) {
    $args[0] = _write_through_form($args[0]) // $args[0];
  }

  my $call;
  if ($cl_func eq 'p-die' || $cl_func eq 'p-warn') {
    my $word = $self->expr_o->get_a_node($kids->[0]);
    my ($file, $line) = $self->_src_location($word);
    my $xo     = $self->expr_o;
    my $parser = $xo && $xo->can('has_parser') && $xo->has_parser ? $xo->parser : undef;
    $line = $parser->word_line($word) if $line && $parser && $parser->can('word_line');
    my $loc = $self->_file_is_runtime($file) ? ['p-loc-text', $line] : undef;
    $file =~ s/(["\\])/\\$1/g;
    $call = [$cl_func, ':loc', $loc // "\"$file line $line\"", @args];
  } else {
    $call = [$cl_func, @args];
  }
  # `print WORD;' of a word only the image can place (#5701)
  my $first_arg = @$kids > 1 ? $self->expr_o->get_a_node($kids->[1]) : undef;
  $call = ['p-print-word', _cl_string_literal_form($first_arg->{image_word}), $call]
    if $self->expr_o->is_internal_node_type($first_arg) && defined $first_arg->{image_word};
  # `use open`'s layers are LEXICAL, so they go on THIS site (task #1222).
  $call = $self->_wrap_default_layers($cl_func, $call,
                                      $self->expr_o->get_a_node($kids->[0]));
  # The case-mapping REGIME is lexical too (task #2092; ir-spec §3.2h): a
  # `unicode_strings` site passes :u, every other site is perl's /d and
  # emits the call unchanged.
  push @$call, ':u'
    if $CASE_MAP_OPS{$cl_func} && @args == 1
    && $self->_unicode_strings_here($self->expr_o->get_a_node($kids->[0]));
  # `use bytes` is lexical too (task #5642): `length` / `substr` inside its
  # region name the byte twin -- the 4-argument substr as well (its target
  # is already the write-through place above).
  $call->[0] = $BYTES_TWIN{$cl_func}
    if $BYTES_TWIN{$cl_func} && !$user_call && $call->[0] eq $cl_func
    && $self->_use_bytes_here($self->expr_o->get_a_node($kids->[0]));

  # 'my'/'our' in expression context is an identity.
  if (($func_name eq 'my' || $func_name eq 'our') && @args == 1) {
    return $args[0];
  }

  my $ctx = $self->expr_o->get_node_context($node_id);

  # `&NAME(LIST)` passes LIST as perl's flat @_ (#3859): the prototype is not
  # asked (Pl::PExpr::call_prototype), so an argument may be an array or a
  # list-context call's vector.  A Perl-defined sub flattens it itself; a
  # sub the runtime defines natively with a fixed lambda list (the TAP
  # entries, `&is(@pair)`) cannot, so the & call SPREADS its arguments at the
  # call (p-amp-spread).  After the copy-back above: it names the call's
  # argument positions.
  # Never for `&CORE::NAME(LIST)` (#4362, Pl::PExpr::amp_ignores_prototype).
  $call = ['p-amp-spread', $call]
    if $force_user && $user_call && Pl::PExpr::amp_ignores_prototype($node)
    && ref $call eq 'ARRAY' && @$call > 1;
  return _copy_back_wrap($self->_gen_funcall_tail($call, $ctx, $func_name, $force_user), $cb)
    if $cb && @{ $cb->{bind} };

  # split: p-split always returns a vector; scalar context takes its length.
  if ($func_name eq 'split') {
    return $ctx == 0 ? ['length', $call] : $call;
  }

  # keys / values in a slot ANNOTATED scalar (scalar(...), a scalar
  # assignment, a condition, an arithmetic or comparison operand): perl reads
  # the stored count and never builds the list (#6785).  An explicit
  # annotation only: get_node_context answers SCALAR for a node nobody
  # annotated, and a list there would silently become its count.  A slot whose
  # context is the caller's (INHERIT) keeps the list; its consumer counts it.
  # The same table names the form of a list builder whose value nobody reads.
  return $self->_list_builder_in_ctx($call, $node_id)
    if !$user_call && $LIST_BUILDER_IN{ ref $call ? $call->[0] : '' };

  # INHERIT_CTX or tail position: let the caller's *wantarray* flow through.
  return $call if $ctx == INHERIT_CTX;
  return $call if $self->environment && $self->environment->tail_position;

  if ($WANTARRAY_SENSITIVE{$func_name}) {
    return $self->_wrap_wantarray_ctx_form($call, $ctx);
  }

  # do FILE: same ctx-wrap as a user sub (do is a built-in, so it needs an
  # explicit case ahead of the bare built-in return below).
  if ($func_name eq 'do') {
    return $self->_ctx_wrap_form($call, $ctx);
  }

  # User sub calls: always bind *wantarray*.  A builtin's name called as the
  # USER's sub -- `&NAME(...)`, or displaced by an import (`use autodie`'s
  # `kill`, #2873) -- is one too: the sub may ask wantarray.
  if ($user_call) {
    # Kind-A `insensitive-call` (Pl::Passes): a KNOWN user sub whose body
    # never observes its context — no `wantarray`, every `return` scalar-
    # rooted (Parser2::_sub_return_facts, the fact rides sub_info) — is
    # called WITHOUT the *wantarray* bind while no proven sub has been
    # replaced (p-insensitive-call, #6560): the callee cannot tell, and the
    # bind is a special-variable rebinding per call.  ExprToCL2's native
    # funcall rule, folded here (Phase A); the general form is the bind.
    return $self->_gen_funcall_tail($call, $ctx, $func_name, $force_user);
  }
  # A built-in outside %WANTARRAY_SENSITIVE never observes its context: it
  # is emitted bare in every slot (#2775).
  return $call;
}

# CALL, a list builder of %LIST_BUILDER_IN, with the head its node's context
# asks for.  The answer to "is this value discarded?" is the ANNOTATION
# (Pl::PExpr::child_context), read raw: get_node_context answers SCALAR for a
# node nobody annotated, and such a one keeps its list.
sub _list_builder_in_ctx {
  my ($self, $call, $node_id) = @_;
  my $raw = $self->expr_o->get_node_context_raw($node_id) // return $call;
  my $name = $raw == SCALAR_CTX  ? 'scalar'
           : $raw == VOID_CTX    ? 'void'
           : $raw == INHERIT_CTX ? 'inherit'
           : $raw == LIST_CTX    ? 'list'
           : die "PCL internal: unknown context $raw for $call->[0]\n";
  my $head = $LIST_BUILDER_IN{ $call->[0] }{$name} // return $call;
  return [$head, @{$call}[1 .. $#$call]];
}

# The user-sub tail of gen_funcall_form (its ctx/insensitive wrap), shared
# with the #2636 copy-back site so that both spell it once.
sub _gen_funcall_tail {
  my ($self, $call, $ctx, $func_name, $force_user) = @_;
  return $call if $ctx == INHERIT_CTX;
  return $call if $self->environment && $self->environment->tail_position;
  my $info = $self->sub_info->{$func_name};
  my $insens = ($info && $info->{insensitive}) ? 1 : 0;
  # The proof is about ONE BODY; the site spends it on the NAME, which a
  # run-time replacement (Memoize, a mock, `local *f`) can give another body.
  # So the site keeps its context: p-insensitive-call binds it once the
  # runtime's guard says a proven sub was replaced (#6560, ir-spec §4).  A
  # site whose ordinary form binds nothing (a void statement in a body that
  # is already void) has nothing to keep.
  return Pl::Passes::fact('insensitive-call', $insens,
                          $self->_ctx_bind_elided($ctx)
                            ? $call
                            : ['p-insensitive-call', _wantarray_value($ctx), $call])
    if $insens && Pl::Passes::enabled('insensitive-call');
  return Pl::Passes::fact('insensitive-call', $insens,
                          $self->_ctx_wrap_form($call, $ctx));
}


# The VALUE of an aggregate assignment whose result depends on its context
# (`p-list-=`, `p-hash-=` and a slice's `p-setf` read *wantarray*: list context yields the
# assigned elements, scalar context the right-hand element COUNT), bound to
# the `=` node's static context.  ONE emission for every spelling of such an
# assignment -- the literal-list hash form, the list form and, since s510c
# (#2803), a hash assignment with any other right-hand side (`%h = (1) x 8`,
# `%h = f()`), which used to inherit whatever bind surrounded it.
sub _aggregate_assign_value {
  my ($self, $result, $node_id) = @_;
  my $ctx = defined $node_id ? $self->expr_o->get_node_context($node_id) : 0;
  return $ctx == LIST_CTX
           ? Pl::CLForm::ctx_bind('t', $result)
       : $ctx == SCALAR_CTX
           ? Pl::CLForm::ctx_bind('nil', $result)
       : $result;
}

# `&NAME` / `&$code` / `&{EXPR}` with no argument list (p-amp-call) is a sub
# CALL, so its node's static context binds *wantarray* exactly as a `NAME()`
# call's does -- it used to inherit whatever bind surrounded it (#2861).
# `(p-bareword-value "NAME")` -- an unplaceable bareword the IMAGE answers
# (PExpr::_uncalled_word_token): the sub's call when one exists, so it takes
# the context wrap of a user sub call (gen_funcall_form's tail): none in an
# inherited slot or a tail position, else the node's context, void included.
sub _image_bareword_ctx_form {
  my ($self, $form, $node_id) = @_;
  my $ctx = defined $node_id
            ? $self->expr_o->get_node_context($node_id) : INHERIT_CTX;
  return $form if $ctx == INHERIT_CTX;
  return $form if $self->environment && $self->environment->tail_position;
  return $self->_ctx_wrap_form($form, $ctx);
}

sub _amp_call_ctx_form {
  my ($self, $call, $node_id) = @_;
  my $ctx = defined $node_id
            ? $self->expr_o->get_node_context($node_id) : INHERIT_CTX;
  return $self->_wrap_wantarray_ctx_form($call, $ctx);
}

# Form variants of _wrap_wantarray_ctx / _ctx_wrap for E2-converted
# emitters: same logic, CLForm output (flat-prints to the same bytes).
sub _wrap_wantarray_ctx_form {
  my ($self, $call, $ctx) = @_;
  return $call if $ctx == INHERIT_CTX;
  return $call if $self->environment && $self->environment->tail_position;
  return Pl::CLForm::ctx_bind($ctx == LIST_CTX ? 't' : 'nil', $call);
}

# elem-setf licence (see the `=` dispatch): LEFT is a lowered element place
# whose container is a let-bound lexical and whose key/index is PURE — an
# atom (literal, symbol) or a tree of the arithmetic/string/comparison ops
# over atoms.  Anything with a call, a deref or an assignment in it is not.
my %PURE_HEAD = map { $_ => 1 }
  qw(p-+ p-- p-* p-/ p-% p-** p-. p-x p-neg p-! p-not
     p-== p-!= p-< p-<= p-> p->= p-<=>
     p-str-eq p-str-ne p-str-lt p-str-gt p-str-le p-str-ge p-str-cmp
     p-and p-or p-&& p-|| p-// p-scalar);
sub _pure_form {
  my ($f) = @_;
  return 1 unless ref $f;                                   # atom
  return 0 unless ref $f eq 'ARRAY' && @$f && !ref $f->[0];
  return 0 unless $PURE_HEAD{ $f->[0] };
  _pure_form($_) or return 0 for @{$f}[1 .. $#$f];
  return 1;
}

# THE SELF-APPEND of a box (`self-append`, #6950): is $form the store of
# PLACE's own value with more text behind it -- `$s = "${s}ab"`, `$o{k} = $o{k}
# . $x . "c"`?  Then the store is wrapped, (p-self-append STORE), and the macro
# appends in place where nobody can tell.  Asked of the LOWERED statement, so
# precedence and interpolation are already decided.  Two shapes stay ordinary:
#   * an ELEMENT whose container or subscript is not a plain variable or a
#     constant: perl evaluates it twice (`$h{f()} = "$h{f()}x"` calls f twice);
#   * an ELEMENT with a piece that can run code: it may delete or create the
#     element, and perl still holds the old one.
# (The raw lexical's twin is VarAnnotator::append_rest, which must answer
# before anything is lowered: it decides the slot.)
my %SELF_APPEND_ELEM = map { $_ => 1 } qw(p-gethash p-gethash-deref p-aref p-aref-deref);
sub self_append_form {
  my ($form) = @_;
  return $form if !(ref $form eq 'ARRAY' && @$form == 3 && !ref $form->[0]
                    && $form->[0] =~ /^(?:p-scalar-=|p-my-=|p-setf|setf)\z/);
  my ($op, $place, $rhs) = @$form;
  my $elem = ref $place eq 'ARRAY';
  if ($elem) {
    return $form if !_plain_elem_form($place);
  } else {
    # (`setf` / `p-setf` of a name is a raw slot or a magic variable)
    return $form if $op !~ /^p-(?:scalar|my)-=\z/ || $place !~ /^(?:\w+::)*\$\w+\z/;
  }
  my $own = Pl::CLForm::to_flat($place);
  my @pieces;
  while (1) {
    return $form if !(ref $rhs eq 'ARRAY' && @$rhs > 2 && !ref $rhs->[0]
                      && ($rhs->[0] eq 'p-.' || $rhs->[0] eq 'p-string-concat'));
    push @pieces, @$rhs[2 .. $#$rhs];
    last if Pl::CLForm::to_flat($rhs->[1]) eq $own;
    return $form if $rhs->[0] ne 'p-.';
    $rhs = $rhs->[1];
  }
  return $form if $elem && grep { !_pure_form($_) && !_plain_elem_form($_) && $_->[0] ne 'p-esc' } @pieces;
  return Pl::Passes::enabled('self-append') ? ['p-self-append', $form] : $form;
}

# An element read or place of a plain variable by a constant or a plain variable.
sub _plain_elem_form {
  my ($f) = @_;
  return ref $f eq 'ARRAY' && @$f >= 3 && !ref $f->[0] && $SELF_APPEND_ELEM{ $f->[0] }
      && !grep({ ref $_ } @$f[1 .. $#$f]) ? 1 : 0;
}

sub _elem_setf_ok {
  my ($self, $left) = @_;
  # THE FACT ONLY -- the Kind-A switch is asked at the SITE, so `--facts` can
  # print the licence even when PCL_OPT has the emission off (task #1213).
  return 0 unless ref $left eq 'ARRAY' && @$left == 3 && !ref $left->[0]
    && ($left->[0] eq 'p-gethash' || $left->[0] eq 'p-aref');
  my $container = $left->[1];
  return 0 if ref $container || $container !~ /^[%@]\w+$/;
  return 0 unless $self->lexicals->{$container};
  return 0 if $self->environment
    && exists +($self->environment->state_var_renames // {})->{$container};
  return _pure_form($left->[2]);
}

# --------------------------------------------------------------------------
# THE `local-push` LICENCE (Kind A; task #996 half A3, task #1140's facts).
#
# `(p-push @a X)` pays, per call: the p-push macro's `(unless (boundp '@a) …)`
# auto-declare, p-push-impl's `&rest` list consing, its array-shape type test
# (is this a real growable array, or a read-only one, or not an array at all)
# and its four-way per-item cond (flatten marker / raw vector / raw hash /
# scalar).  `(%p-push1 @a X)` is `%p-array-store-scalar` — the SAME function
# p-push-impl calls for a scalar, so the copy semantics, the blessed/dualvar/
# ref rules and the raw-element gate cannot drift — plus the new length.
#
# TWO HALVES, and only the first is a fact:
#   * THE ARRAY.  A `my @a` DECLARED in this region that VarAnnotator proved
#     non-escaping.  Deliberately not a shape test at this site (#996's own
#     words): an array that escapes ANYWHERE in its scope keeps p-push-impl,
#     because only the region walk can see the `\@a` three statements later.
#     The emitted symbol must also be a let-bound lexical here — a package
#     cell is a different container from the one the facts speak about, and
#     it is the one case where the macro's auto-declare has work to do.
#   * THE ITEM.  A single argument that provably produces ONE SCALAR, which
#     is a property of the argument's own shape and nothing else.  That is
#     what makes the flatten/spread arms unreachable; `push @a, @b` / `%h` /
#     a list-valued call keep the generic path, because the flattening IS
#     what the four-way cond is for and that is a separate licence.
sub _local_push_ok {
  my ($self, $target_id, $item_id, $target_form) = @_;
  # THE FACT ONLY -- see _elem_setf_ok.
  my $tn = $self->expr_o->get_a_node($target_id);
  return 0 if $self->expr_o->is_internal_node_type($tn);
  return 0 unless ref($tn) eq 'PPI::Token::Symbol'
               && ($tn->content // '') =~ /^\@\w+$/;
  my $af = $self->var_facts->{ $tn->content };
  return 0 unless $af && $af->{array} && !$af->{escapes};
  return 0 if ref $target_form;
  return 0 unless $self->lexicals->{$target_form};
  return $self->_push_item_is_scalar($item_id);
}

# Operators whose p-function COERCES its operands and returns a raw CL number
# or string — one value, whatever the operands were.  The same closed set and
# the same reasoning as Pl::VarAnnotator's %ARITH_OP (its header states the
# invariant); `x` is absent because `(1,2) x 3` repeats a LIST, `..` because a
# range IS a list, `,` and the assignments because their value is an operand's.
my %PUSH_SCALAR_OP = map { $_ => 1 } qw(+ - * / % ** .
                                        < > <= >= == != <=>
                                        eq ne lt gt le ge cmp);
my %PUSH_SCALAR_UNARY = map { $_ => 1 } qw(! not - + ~);

# Provably ONE scalar.  Builds on _node_is_definitely_scalar (literals and
# $-sigiled leaves) rather than widening it: that predicate's other consumer
# (gen_progn_form's `vector` vs `p-flatten-args` choice) would change emission
# corpus-wide, which is a separate optimization with its own bar (#1141).
# A false answer only costs the general path, so every shape not listed
# declines — a funcall, a method call, a slice, a range, `wantarray`.
sub _push_item_is_scalar {
  my ($self, $id) = @_;
  return 1 if $self->_node_is_definitely_scalar($id);
  my $n    = $self->expr_o->get_a_node($id);
  my $kids = $self->expr_o->get_node_children($id) || [];
  if ($self->expr_o->is_internal_node_type($n)) {
    my $t = $n->{type} // '';
    # A LIST SLICE `(LIST)[I]' shares the a_ref_acc node type but is a LIST:
    # nothing for an empty LIST (#3100), several values for several indexes.
    return 0 if $t eq 'a_ref_acc'
             && $self->expr_o->node_tree->get_metadata($id, 'list_ctx_subscript');
    # an interpolated string; an anon container/sub constructor (ONE ref); a
    # single element of an array/hash, through a name or a reference.  (With
    # a parser the anonymous `sub {…}` is a `func_ref` node; the one marked
    # `block_arg` is a `do {}` / `eval {}` BLOCK, whose value may be a list.)
    return 1 if $t eq 'string_concat' || $t eq 'arr_init' || $t eq 'hash_init'
             || $t eq 'anon_sub' || ($t eq 'func_ref' && !$n->{block_arg})
             || $t eq 'h_acc'     || $t eq 'a_acc'
             || $t eq 'h_ref_acc' || $t eq 'a_ref_acc';
    return $self->_push_item_is_scalar($kids->[0])
      if $t eq 'tree_val' && @$kids == 1;              # (EXPR)
    if (($t eq 'prefix_op' || $t eq 'postfix_op') && @$kids == 2) {
      # Dispatch on the operator's CONTENT over a closed set, not on its token
      # class: PPI hands `\` over as a Cast, and so are the sigil casts `@$r`
      # / `%$r` this must decline (`@$r` in a push argument is a LIST).
      my ($op_i, $ex_i) = $t eq 'prefix_op' ? (0, 1) : (1, 0);
      my $op = $self->expr_o->get_a_node($kids->[$op_i]);
      return 0 if $self->expr_o->is_internal_node_type($op);
      my $c = ref($op) ? ($op->content // '') : '';
      return 1 if $c eq '++' || $c eq '--';
      # `\` makes ONE reference of a single named container; `\(@a)` and
      # `\(@a, @b)` make a LIST of them, so only a bare Symbol operand counts
      return $self->_ref_operand_is_single($kids->[$ex_i]) if $c eq "\\";
      return 0 unless $PUSH_SCALAR_UNARY{$c};
      return $self->_push_item_is_scalar($kids->[$ex_i]);
    }
    return 0;
  }
  return 1 if ref($n) eq 'PPI::Token::Operator' && @$kids == 2
           && $PUSH_SCALAR_OP{ $n->content // '' };
  return 0;
}

sub _ref_operand_is_single {
  my ($self, $id) = @_;
  my $n = $self->expr_o->get_a_node($id);
  return 0 if $self->expr_o->is_internal_node_type($n);
  return ref($n) eq 'PPI::Token::Symbol'
      && ($n->content // '') =~ /^[\$\@\%\&]\w+$/ ? 1 : 0;
}

sub _ctx_wrap_form {
  my ($self, $call, $ctx) = @_;
  return $call if $self->_ctx_bind_elided($ctx);
  return Pl::CLForm::ctx_bind(_wantarray_value($ctx), $call);
}

# A void call in a statement whose ambient is already :void binds nothing.
sub _ctx_bind_elided {
  my ($self, $ctx) = @_;
  return $ctx == VOID_CTX
      && $self->environment && $self->environment->wa_void_active;
}

# The *wantarray* value of a static context, as a CL token.
sub _wantarray_value {
  my ($ctx) = @_;
  return $ctx == LIST_CTX ? 't' : $ctx == VOID_CTX ? ':void' : 'nil';
}

# `eval STRING` — the call, with everything the eval SITE knows that the eval
# TEXT cannot: the caller's in-scope lexicals (arg 2) and the perl features in
# effect here (arg 3, #364).  Both are compiler INPUT for the string's own
# transpile, and both are therefore part of the runtime's eval cache key.
# Shorter forms are kept EXACTLY as they were — no features and no lexicals
# still emits a plain (p-eval STRING) — so nothing that has neither moves.
sub _gen_eval_string_form {
  my ($self, $arg_form, $head) = @_;
  $head //= 'p-eval';          # p-evalbytes takes the same inputs (#5271)
  my $alist = $self->_eval_lexical_alist;
  # #5645: evalbytes reads its text as BYTES whatever the site's `use utf8`,
  # so the site's `utf8` is not handed over; nor is `unicode_eval` (#5860:
  # perl's evalbytes is never a unicode eval, so a `use utf8` in its text
  # still decodes what follows).
  my $feats = $self->_eval_site_features($head eq 'p-evalbytes'
                                           ? ('utf8', 'unicode_eval') : ());
  return [$head, $arg_form, ($alist || 'nil'), $feats] if $feats;
  return $alist ? [$head, $arg_form, $alist] : [$head, $arg_form];
}

# The features in effect at this eval site, as a quoted CL list of names, or
# '' when there are none.  Published per statement by Parser2 (#364).
# @drop: names this site does not hand over (evalbytes: `utf8`, `unicode_eval`).
sub _eval_site_features {
  my ($self, @drop) = @_;
  my $parser = ($self->expr_o && $self->expr_o->can('has_parser')
                && $self->expr_o->has_parser) ? $self->expr_o->parser : undef;
  return '' if !$parser;
  my $f = $parser->lex_home->{_eval_site_features};
  if ($f && @drop) {
    my %d = map +($_ => 1), @drop;
    $f = [grep { !$d{$_} } @$f];
  }
  return '' if !$f || !@$f;
  return Pl::CLForm::raw("'(" . join(' ', map { "\"$_\"" } @$f) . ")");
}

# Build the lexical-capture alist passed as the 2nd arg to (p-eval STRING ...).
# Each in-scope lexical becomes (cons "$name" $name), mapping its Perl name to
# its live CL container (box/array/hash).  The in-scope lexicals are the
# parser's _let_bound_vars (the rolling set of `my`/let-bound names, saved and
# restored around every closure).  Returns a CLForm (E2-converted; text
# callers flatten it), or '' when there are none (top-level eval), so codegen
# emits a plain (p-eval STRING).
sub _eval_lexical_alist {
  my $self = shift;
  my $parser = ($self->expr_o && $self->expr_o->can('has_parser')
                && $self->expr_o->has_parser) ? $self->expr_o->parser : undef;
  return '' unless $parser;
  my $lb = $parser->lex_home->{_let_bound_vars} // {};
  # The alist KEY is the original Perl name; the VALUE is the live CL symbol.
  # Closure-captured lexicals are renamed to $name__lex__N (so per-call let
  # bindings stay lexical); strip that suffix so the key matches the bare name
  # the eval body uses (the eval string never sees the rename).  Same for the
  # v2 seam my-shadow renames $name__shadow__N — and within one stripped key
  # the DEEPEST shadow must come FIRST (p-eval-lex-lookup assoc takes the
  # first match = the innermost live binding).  Shadow counters increase with
  # nesting depth (roots rename outer-first), so descending N is innermost-
  # first; the plain name (depth -1) comes last.  __file__N strips the same
  # way (E4.1 M5, s353): the only __file__ cells that ever enter
  # _let_bound_vars are the enclosing-outer block promotions, whose cell
  # must beat the outer plain binding at sites inside the block; their
  # counters mint in source order, so descending N is innermost-first too.
  # Keys v1 can mint (__lex__, plain) keep the plain sort order — v1
  # emissions stay byte-identical.
  # (The two poisoned-`my` renames `__cond__N` and `__emb__N` are GONE with
  # #291 — a lexical and a package global of the same name coexist now, so
  # nothing mints those suffixes and they have no entries below.  `__shadow__`
  # survives as the v1-SEAM rename only.)
  # A named sub's `state`
  # cells are defvar'd, not let bindings, and never enter _let_bound_vars —
  # their pairs arrive via _eval_state_captures below (s418, #401); the
  # source rewrite's PACKAGE cells per eval word (eval_site_cells, #4821);
  # only an anon sub's wrapper cells are let-bound (stripped below).
  # EVERY suffix strips (#2630, s543h): a cell can carry two -- a block
  # lexical the file also spells qualified is the exception rename's
  # `$x__excl__0` promoted to `$x__excl__0__file__0`, and its key was
  # "$x__excl__0", which no eval text names.  The depth is the OUTERMOST
  # numbered suffix's N (the one a single-suffix name has).  A STATE cell
  # strips too (#4821): the only ones let-bound are an ANON sub's, `my`s of
  # its per-clone wrapper (`$x__state__N`, `$x__state__e<hex>_N` in an eval
  # unit); its once-flag (`__init`) keeps its name.
  my $skey = sub {
    my ($v) = @_;
    my $d = -1;
    while ($v =~ s/__(lex|shadow|file|excl|state)__(?:e[0-9a-f]{8}_)?(\d+)$//) {
      $d = $2 if $d < 0 && $1 ne 'lex';
    }
    return ($v, $d);
  };
  my @vars = sort {
    my ($ka, $da) = $skey->($a);
    my ($kb, $db) = $skey->($b);
    $ka cmp $kb || $db <=> $da || $a cmp $b
  } keys %$lb;
  my (@pairs, %seen);
  for my $v (@vars) {
    my ($key) = $skey->($v);
    # KEY is the perl name (a STRING the eval body is matched against); the
    # VALUE is the CL symbol, so it takes the #418 spelling.
    push @pairs, ['cons', "\"$key\"", cl_sym($v)];
    $seen{$key} = 1;
  }
  # State cells (s418, #401): a `state $x` in a named sub is a defvar'd cell
  # `$x__state__N`; the eval body names the ORIGINAL `$x`.  Parser2 registers
  # original→cell when the decl statement lowers (_eval_state_captures,
  # scoped by _lower_sub's save/restore).  APPENDED after the let-bound pairs
  # so a live `my $x` shadow inside the sub wins, and BEFORE the span pairs —
  # the state decl is sub-level, inner to any file-span cell of the name.
  # The cell is a defvar'd box, so eval writes propagate like the span cells.
  my $stcap = $parser->lex_home->{_eval_state_captures} // {};
  for my $key (sort keys %$stcap) {
    next if $seen{$key};
    push @pairs, ['cons', "\"$key\"", cl_sym($stcap->{$key})];
    $seen{$key} = 1;
  }
  # Span-mangled file cells (v2's _rename_spanning_lexicals): the eval body
  # names the ORIGINAL `$x`, but the file lexical was renamed to a package
  # cell `Pkg::$x__file__N`.  The rename pass records original→cell per
  # segment; the section driver publishes the current segment's map here.
  # APPENDED after the let-bound pairs so a live lexical shadow of the same
  # name wins (p-eval-lex-lookup assoc takes the first match); a key already
  # let-bound is skipped outright.  The cell is a defvar'd box, so eval
  # writes propagate back exactly like let-bound captures.
  # (In a NON-program unit a promoted cell still reaches evals through the
  # alias rule too -- p-alias-eval-cell writes the cell into the original-name
  # global, found by p-eval-lex-lookup's global fall-through, #2640; in the
  # program unit only these pairs do: ir-spec §9.1.)
  # The PROMOTED file cells this site's pad sees (#2630, s543h): published per
  # eval word by the binder's answer (Parser2::_publish_eval_cell), so a
  # package switch in the text cannot re-home them -- identity, #2633 and #470
  # cells alike.  After the let-bound and state pairs (an inner `my` wins),
  # before the span pairs.
  my $home = $parser->lex_home;
  for my $p ($home->can('eval_site_cells') ? $home->eval_site_cells : ()) {
    my ($key, $cell) = @$p;
    next if $seen{$key};
    push @pairs, ['cons', "\"$key\"", $cell];
    $seen{$key} = 1;
  }
  # The span cells (#5270, s543k): published per eval word like the promoted
  # ones above, so only a word-less site reads the segment map
  # (Parser2::eval_site_span_cells).
  for my $p ($home->can('eval_site_span_cells') ? $home->eval_site_span_cells
             : map { [$_, $home->{_eval_span_captures}{$_}] }
                   sort keys %{ $home->{_eval_span_captures} // {} }) {
    my ($key, $cell) = @$p;
    next if $seen{$key};
    push @pairs, ['cons', "\"$key\"", $cell];
  }
  # EVAL MODE (#295, ir-spec §9.1): an eval site inside a compiled eval body
  # appends %p-eval-env% — the lexical holding the ENCLOSING eval's alist,
  # bound once at body entry by _assemble_eval_mode.  Perl's rule is that an
  # eval site sees its whole pad chain, which for eval'd text continues past
  # the text into the scope of the outer eval site; the site alist is that
  # chain's reification, so the outer link must ride the ALIST (lexical, so a
  # named sub the eval defines closes over it and keeps it after the eval
  # returns) — never the dynamic *p-eval-lex-alist* (extent dies with the
  # eval, and an ambient rebind would leak the caller's scope into subs it
  # merely CALLS).  Appended LAST: own let-bound pairs are inner scope.
  if ($parser->can('eval_mode') && $parser->eval_mode) {
    $parser->{_eval_env_used} = 1;
    return '%p-eval-env%' if !@pairs;
    return ['list', 'append', ['list', 'list', @pairs], '%p-eval-env%'];
  }
  return '' if !@pairs;
  # NB: a 'list' HEAD is CLForm's bare-parens marker, so the literal CL
  # (list …) call is spelled with 'list' as the first ELEMENT instead.
  return ['list', 'list', @pairs];
}


# COPY-IN / COPY-OUT for an UNSEEN callee (#2636; ir-spec §5 "@_ aliasing").
# A raw-slot `my` scalar (VarAnnotator's unboxable verdict) is a value, not a
# box, so a callee the compiler cannot see -- a method, a coderef, a
# qualified or imported sub -- got a COPY and its write through $_[N] was
# lost silently (`my $out; $z->deflate($in, $out)`, Tie::File's _fixrecs).
# #189 rules out boxing the VARIABLE; instead the CALLER makes the box, hands
# it to the call and stores its value back when the call returns:
#   (p-copy-back ((--pcl-cb--0 $out)) (p-method-call $z "deflate" $in --pcl-cb--0))
# The boxes are held by NAME, never by vector index (the callee's shift moves
# elements; a box's identity does not).
#
# Licensed BY CONSTRUCTION, never by a run-time check: a callee's argument is
# an opaque use, so the variable can carry neither the B-regime coerce verdict
# (raw-numeric / raw-string freeze) nor a str-buffer -- a value written back
# can only land in an untyped slot.  If either fact is ever present here the
# verdicts have drifted, and that dies at compile time (rule 12).
# #3348: a callee in one of perl's CORE namespaces (`builtin::`, `utf8::`,
# `Internals::`, `CORE::`) is the runtime's, never a user sub that could write
# through @_ -- not an UNSEEN callee for #2636's copy-back -- unless it is one of
# the builtins that DO write their argument (`utf8::encode` & co., the ONE
# table: Pl::VarAnnotator::arg_writing_builtin).  A module namespace is not one
# of these (rule 9a): `B::` / `Scalar::Util::` stay unseen callees.
sub _core_namespace_callee {
  my ($name) = @_;
  return 0 unless $name =~ /\A(?:builtin|utf8|Internals|CORE)::/;
  require Pl::VarAnnotator;
  return Pl::VarAnnotator::arg_writing_builtin($name) ? 0 : 1;
}

# THE RAW-SLOT FACT of a scalar NAME at this point of the compile, or undef: the
# compiler's one answer (Pl::Parser2::raw_slot_fact), asked of its live state
# and not of this generator's own `var_facts', because an expression inside an
# embedded block, a string or the v1 statement layer is lowered by a generator
# that carries no facts of the enclosing region (#7420).
sub _raw_slot_fact {
  my ($self, $name) = @_;
  my $x = $self->expr_o;
  my $p = ($x && $x->can('has_parser') && $x->has_parser) ? $x->parser : undef;
  my $home = $p ? $p->lex_home : undef;
  return $home && $home->can('raw_slot_fact') ? $home->raw_slot_fact($name) : undef;
}

# A call form that reaches an unseen callee generates its arguments with the
# collector in force; _place_scalar puts each raw variable it meets there, at
# whatever depth of a list it stands.
sub _copy_back_box {
  my ($self, $p, $form) = @_;
  my $cb = $self->{_copy_back} or return $form;
  my $an = $self->expr_o->get_a_node($p->{id});
  return $form if ref $form || ref($an) ne 'PPI::Token::Symbol';
  my $name = $an->content;
  return $form if $name !~ m{\A\$\w+\z};
  my $vf = $self->_raw_slot_fact($name) or return $form;
  die "PCL: copy-back of $name: the variable carries a "
    . ($vf->{coerce} ? "coerce=$vf->{coerce}" : "str-buffer")
    . " verdict, which an unseen callee's argument rules out (#2636)\n"
    if $vf->{coerce} || $vf->{strbuf};
  # the same variable twice is one scalar, so one box
  for my $b (@{ $cb->{bind} }) { return $b->[0] if $b->[1] eq $form }
  my $box = '--pcl-cb--' . scalar(@{ $cb->{bind} });
  # `:deref t': the body dereferences the variable, so an undef the callee writes
  # comes back as a box (#8871, the parameter's own fact).
  push @{ $cb->{bind} }, [$box, $form, ($vf->{deref} ? (':deref', 't') : ())];
  return $box;
}

sub _copy_back_wrap {
  my ($form, $cb) = @_;
  return $form if !$cb || !@{ $cb->{bind} };
  return ['p-copy-back', ['list', map { ['list', @$_] } @{ $cb->{bind} }], $form];
}

# The value of the call node $id as an invocant: SCALAR context, whatever the
# statement's.
sub _invocant_call_form {
  my ($self, $id) = @_;
  my $f = $self->gen_node_form($id);
  $f = $f->[1] while ref($f) eq 'ARRAY' && @$f == 2 && $CTX_WRAP{$f->[0]};
  return Pl::CLForm::ctx_bind('nil', $f);
}

# The invocant of `NAME->m' (TOK its Word, KID the call node PExpr built of it).
# perl decides class or call when it compiles the site: a sub or builtin known
# there is called (`FOO->new' for a constant FOO, `caller->isa'; #3369 #3401),
# one declared only BELOW is the class (#6623).  What nothing here knows, or
# only an import's record names, the image answers as the site is LOADED
# (p-class-invocant, #3397: Type::Library installs `Types::Standard::ArrayRef'
# as a sub), and the unit's boundary snapshot names it (Parser2).
sub _word_invocant_form {
  my ($self, $tok, $kid) = @_;
  my $name = $tok->content;
  my $kind = $self->expr_o->word_kind($tok, 'invocant');
  return '"' . $name . '"' if $kind eq 'class';
  # A registered HANDLE is a NAME here, as every other word (#491).
  return ['p-resolve-invocant', '"' . $name . '"'] if $kind eq 'handle';
  if ($kind eq 'call') {
    return ['p-scalar-ctx', [$self->cl_name($name, 1)]]
      if exists $self->expr_o->known_no_of_params->{$name};
    return $self->_invocant_call_form($kid);
  }
  my $env = $self->environment or return ['p-resolve-invocant', '"' . $name . '"'];
  my $sub = $name =~ /::/ ? $name : ($env->current_package // 'main') . "::$name";
  push @{ $env->{class_invocants} }, $sub
    if !$env->{class_invocant_seen}{$sub}++;
  return ['p-class-invocant', '"' . $name . '"', ($sub eq $name ? () : '"' . $sub . '"')];
}

# E2 form variant of gen_methodcall.  Same invocant disambiguation, dynamic /
# SUPER:: detection (all AST-level — is_package/has_prototype lookups and node
# ref-type checks, no generated-text inspection except the SUPER:: prefix on a
# STATIC Word method name, which is a bareword and never a converted form here).
# The method child is generated exactly ONCE, in the same position (after the
# invocant, before the args), so gensym/side-effect ordering matches the text
# emitter and byte-parity holds on both pipelines.
sub gen_methodcall_form {
  my ($self, $node, $node_id, $kids) = @_;

  # --- invocant / object ---
  my $obj_node = $self->expr_o->get_a_node($kids->[0]);
  my $obj;
  if ($self->expr_o->is_internal_node_type($obj_node) &&
      $obj_node->{type} eq 'funcall') {
    my $obj_kids = $self->expr_o->get_node_children($kids->[0]);
    if (@$obj_kids == 1) {
      my $class_node = $self->expr_o->get_a_node($obj_kids->[0]);
      if (ref($class_node) eq 'PPI::Token::Word') {
        my $name = $class_node->content();
        my $nx = $class_node->can('snext_sibling') && $class_node->snext_sibling;
        # Indirect object (`new Foo(ARGS)`): the METHOD token is the word
        # just before the class, and the List is the method's arguments.
        my $meth_tok = $self->expr_o->get_a_node($kids->[1]);
        my $pv = $class_node->can('sprevious_sibling') && $class_node->sprevious_sibling;
        my $indirect = ref($meth_tok) && ref($pv) && $pv == $meth_tok;
        if ($nx && $nx->isa('PPI::Structure::List') && $name ne '__PACKAGE__'
            && !$indirect) {
          # `NAME()->m`: the parentheses make it a CALL in perl whatever
          # packages exist -- Type-Tiny's `Types::Standard::Tuple()->of(...)`
          # read the class once Types/Standard/Tuple.pm had loaded (#3397).
          $obj = $self->_invocant_call_form($kids->[0]);
        } elsif ($name eq '__PACKAGE__') {
          my $pkg = ($self->environment && $self->environment->current_package)
                      ? $self->environment->current_package : 'main';
          $obj = '"' . $pkg . '"';
        } else {
          $obj = $self->_word_invocant_form($class_node, $kids->[0]);
        }
      } else {
        $obj = $self->gen_node_form($kids->[0]);
      }
    } else {
      $obj = $self->gen_node_form($kids->[0]);
    }
  } elsif (ref($obj_node) eq 'PPI::Token::Word'
           && $self->expr_o->word_kind($obj_node, 'invocant') eq 'handle') {
    # A registered HANDLE PExpr left a plain Word: the same form, never the leaf
    # emitter's designator, a CL symbol of the wrong package (#491).
    $obj = $self->_word_invocant_form($obj_node, $kids->[0]);
  } elsif ($self->_is_paren_scalar_base($kids->[0])) {
    $obj = $self->_gen_scalar_deref_base_form($kids->[0]);
  } else {
    $obj = $self->gen_node_form($kids->[0]);
  }

  # --- method name (generated once, per dynamic/static branch) ---
  my $method_node = $self->expr_o->get_a_node($kids->[1]);
  my $is_dynamic_method = 0;
  # isa, not ref-eq: `$obj->$_()` names the method by a PPI::Token::Magic
  # (a Symbol subclass) — core Archive::Tar's `map { $entry->$_() } qw[...]`
  # called a method literally named "$_" (s500a, found behind #2533).
  if (Scalar::Util::blessed($method_node) && $method_node->isa('PPI::Token::Symbol')
      && $method_node->content() =~ /^\$/) {
    $is_dynamic_method = 1;
  } elsif ($self->expr_o->is_internal_node_type($method_node)) {
    $is_dynamic_method = 1;
  }
  my ($method_form, $method_text);
  if ($is_dynamic_method) {
    $method_form = $self->gen_node_form($kids->[1]);
  } else {
    $method_text = $self->gen_node($kids->[1]);
  }

  return ['p-call-target', ':method', $obj, $method_form // "\"$method_text\""]
    if $self->_is_call_target($node_id);

  # --- arguments ---
  # Method args alias through @_ like any user-sub call (#131).
  my $cb = local $self->{_copy_back} = { bind => [] };
  my @args = map { $self->_user_arg_form($_) } @$kids[2 .. $#$kids];

  # --- assemble the call form ---
  my $call;
  if (!$is_dynamic_method && $method_text =~ /^SUPER(?:::|')(.+)$/) {
    my $real_method = $1;
    my $current_pkg = $self->environment ? $self->environment->current_package : 'main';
    (my $rm_str = $real_method) =~ s/"/\\"/g;
    $call = ['p-super-call', $obj, "\"$rm_str\"", "\"$current_pkg\"", @args];
  } elsif ($is_dynamic_method) {
    $call = ['p-method-call', $obj, $method_form, @args];
  } else {
    (my $method_str = $method_text) =~ s/"/\\"/g;
    $call = ['p-method-call', $obj, "\"$method_str\"", @args];
  }

  my $ctx = $self->expr_o->get_node_context($node_id);
  return _copy_back_wrap($call, $cb) if $ctx == INHERIT_CTX;
  return _copy_back_wrap($call, $cb)
    if $self->environment && $self->environment->tail_position;
  return _copy_back_wrap($self->_ctx_wrap_form($call, $ctx), $cb);
}


# E2 form variant of gen_ref_funcall.  No operand-text inspection; converts
# fully.  Same ctx-wrap discipline as gen_methodcall_form / gen_funcall_form.
sub gen_ref_funcall_form {
  my ($self, $node, $node_id, $kids) = @_;
  # `->(` is the FOURTH member of the paren-scalar-base family — the invocant
  # of a postfix arrow is a single scalar value, whatever the surrounding
  # context (perl evaluates it in scalar context; `(sub{…})->()` is a call, not
  # a one-element list).  The other three members (`->method`, `->[i]`, `->{k}`)
  # already ask _is_paren_scalar_base; this one did not, so in LIST context the
  # paren group lowered to `(vector (lambda …))` and p-funcall-ref rejected the
  # vector — "Not a CODE reference", fatal, whole file (task #516).  In SCALAR
  # context the progn collapsed on its own, which is why `my $s = (sub{…})->()`
  # always worked and the same expression inside a `print` list did not.
  my $ref = $self->_is_paren_scalar_base($kids->[0])
            ? $self->_gen_scalar_deref_base_form($kids->[0])
            : $self->gen_node_form($kids->[0]);
  return ['p-call-target', ':code', $ref] if $self->_is_call_target($node_id);
  # A coderef call is always user code: its args alias through @_ (#131).
  my $cb = local $self->{_copy_back} = { bind => [] };
  my @args = map { $self->_user_arg_form($_) } @$kids[1 .. $#$kids];
  my $call = ['p-funcall-ref', $ref, @args];

  my $ctx = $self->expr_o->get_node_context($node_id);
  return _copy_back_wrap($call, $cb) if $ctx == INHERIT_CTX;
  return _copy_back_wrap($call, $cb)
    if $self->environment && $self->environment->tail_position;
  return _copy_back_wrap($self->_ctx_wrap_form($call, $ctx), $cb);
}


# Ternary: (p-if cond then else)
# Form-producing (E2-converted; the E2.0 pilot).  Never declines.
sub gen_ternary {
  my $self    = shift;
  my $node    = shift;
  my $node_id = shift;
  my $kids    = shift;

  # The ternary's value is its chosen branch, so the branches inherit the
  # ternary's own context (the condition stays boolean/scalar).  Without this a
  # range in a branch — `wantarray ? (1..3) : "x"` in list context — sees a
  # non-list context and is mis-emitted as a flip-flop.
  my $ctx = $self->expr_o->get_node_context($node_id);
  if (defined $ctx) {
    $self->expr_o->set_node_context($kids->[1], $ctx);
    $self->expr_o->set_node_context($kids->[2], $ctx);
  }
  # The CONDITION is a plain read even when the ternary is an lvalue (#5511,
  # _rvalue_form): `\($h{c} ? $x : $y)` creates no `$h{c}`.
  my $cond = $self->_rvalue_form(sub { $self->gen_node_form($kids->[0]) });
  my $then  = $self->_flat_list_operand_form($kids->[1], $ctx, $self->gen_node_form($kids->[1]));
  my $else  = $self->_flat_list_operand_form($kids->[2], $ctx, $self->gen_node_form($kids->[2]));

  return ['p-if', $cond, $then, $else];
}

# A LIST-context operand that a VALUE-TRANSPARENT wrapper -- a ternary's arm,
# the right side of `&&` `||` `//` -- hands on unchanged must be a FLAT list
# (#6680).  A parenthesised list lowers (gen_tree_val_form) to a `(vector ...)`
# LIST TEMP whose aggregate elements are still unflattened, which is right where
# the consumer flattens deeply (a list assignment, foreach) and wrong where it
# spreads one level (a call's arguments, join, map, grep, sort, push, print):
# `join " ", $c ? (@a, @b) : ()` joined ARRAY(0x..)s.  The flattening rule is
# gen_comma_form's LIST arm: a list whose every element is provably one scalar
# stays a vector, any other goes through p-flatten-args.  "Provably one scalar"
# is the STRONGER existing proof, _push_item_is_scalar (a literal, a string, a
# `$` variable or element, a constructor, a scalar operator, `(ONE such)`), plus
# a ternary of two such (_list_operand_is_scalar), none of them LOWERED as a list
# temp (_form_hands_on_list_temp, #9100) -- so `f($a ? 1 : ($b ? 2 :
# 3))` and `("$_<", "$_>")` keep the vector and only an arm holding an array, a
# hash, a slice, a call or `wantarray` pays the flatten.  (gen_comma_form keeps
# _node_is_definitely_scalar: widening that one moves emission corpus-wide,
# #1141's own optimization.)
sub _flat_list_operand_form {
  my ($self, $node_id, $ctx, $form) = @_;
  return $form if !defined $ctx || $ctx != LIST_CTX;
  return $form if ref($form) ne 'ARRAY' || @$form < 2 || ref($form->[0]) || $form->[0] ne 'vector';
  my $node = $self->expr_o->get_a_node($node_id);
  return $form if !$self->expr_o->is_internal_node_type($node) || ($node->{type} // '') ne 'tree_val';
  my $kids = $self->expr_o->get_node_children($node_id);
  my @elems = @$form[1 .. $#$form];
  my $flat  = ['p-flatten-args', ['list', 'list', @elems]];
  return $flat if grep { !$self->_list_operand_is_scalar($_) } @$kids;
  return $form if !grep { _form_hands_on_list_temp($_) } @elems;
  return @elems == 1 ? $elems[0] : $flat;
}

# Is the value of an operand FORM a list temp on some path?  The operand's NODE
# being one scalar does not say so: `(3)` as a ternary's arm in list context IS
# lowered to `(vector 3)`, and `(vector (p-if $y 2 (vector 3)))` passed on an
# array where perl passes 3 (#9100).  So what the lowering BUILT is asked, not a
# second reading of the node.  Such a ternary is a flat list already (its arms
# went through _flat_list_operand_form), so a lone one needs no vector around
# it: `($y ? 2 : (3))` is then the form `$y ? 2 : (3)` has.
sub _form_hands_on_list_temp {
  my ($f) = @_;
  return 0 if ref($f) ne 'ARRAY' || !@$f || ref($f->[0]);
  return 1 if $f->[0] eq 'vector' || $f->[0] eq 'p-flatten-args';
  return 0 if $f->[0] ne 'p-if';
  return _form_hands_on_list_temp($f->[2]) || _form_hands_on_list_temp($f->[3]);
}

# Provably ONE scalar as an element of a list operand: _push_item_is_scalar, or
# a ternary whose BOTH arms are (kept here, not in _push_item_is_scalar, whose
# other consumers -- push's fast path, local's one-scalar value -- decline a
# ternary on purpose).
sub _list_operand_is_scalar {
  my ($self, $id) = @_;
  my $n = $self->expr_o->get_a_node($id);
  if ($self->expr_o->is_internal_node_type($n) && ($n->{type} // '') eq 'ternary') {
    my $k = $self->expr_o->get_node_children($id) || [];
    return @$k == 3 && $self->_list_operand_is_scalar($k->[1])
                    && $self->_list_operand_is_scalar($k->[2]) ? 1 : 0;
  }
  return $self->_push_item_is_scalar($id) ? 1 : 0;
}


# E2 form variant of gen_prefix_op.  The `\` backslash family and `++`/`--`
# — whose TEXT emitter regexes the generated operand text to detect magic
# lvalues (\$#array→p-arylen-ref, \substr/\pos/\vec→*-ref twins,
# $#array++→p-set-array-length) — convert by destructuring the operand
# FORM's head instead: same generated output inspected, structurally.  A
# producer that emits a different head (e.g. a user-defined `sub substr` →
# pl-substr) falls to the generic wrap on both paths, so parity holds by
# construction.  Never declines (the last decline — the \(RANGE, …)
# range-mix multi-term — converted via _gen_backslash_multi_term_form).
# The `\` of an already-generated scalar operand FORM.  `\${EXPR}` asks for
# the PLACE the deref names, not for its value: a SYMBOLIC name (`\${"P::x"}`,
# the spelling perl's own Exporter builds every scalar export with) must yield
# a reference to the package CELL, or the importer aliases a copy (task #2008).
# p-cast-$ answers the VALUE, and every rvalue read stays on it; only the
# backslash site changes, to p-backslash-cast-$, which resolves a name to its
# cell and falls back to (p-backslash (p-cast-$ ...)) for anything else.
#
# `\($h{k} = V)` / `\($a[i] = V)` (and the `->` spellings) is a reference to
# the ELEMENT the assignment wrote -- perl's assignment returns its left side
# as an lvalue.  The setf form answers the VALUE, so `\` of it made a fresh box
# and a later `$$ref .= …` never reached the element (HTTP::Tiny's
# read_header_lines continuation lines, #3263).  Assign, then take the
# element's box through the same `-box` twin `\$h{k}` uses -- only when every
# place argument is an ATOM (a variable or a literal), so evaluating it again
# cannot repeat a side effect.
my %ELEM_BOX_TWIN = map { $_ => "$_-box" } qw(p-gethash p-gethash-deref p-aref p-aref-deref);
sub _backslash_of {
  my ($form) = @_;
  return ['p-backslash-cast-$', @$form[1 .. $#$form]]
    if ref($form) eq 'ARRAY' && !ref($form->[0]) && $form->[0] eq 'p-cast-$';
  if (ref($form) eq 'ARRAY' && @$form == 3 && !ref($form->[0])
      && ($form->[0] eq 'setf' || $form->[0] eq 'p-setf')
      && ref($form->[1]) eq 'ARRAY' && !ref($form->[1][0])
      && (my $twin = $ELEM_BOX_TWIN{ $form->[1][0] })
      && !grep { ref $_ } @{ $form->[1] }[1 .. $#{ $form->[1] }]) {
    return ['progn', $form, ['p-backslash', [$twin, @{ $form->[1] }[1 .. $#{ $form->[1] }]]]];
  }
  return ['p-backslash', $form];
}

sub gen_prefix_op_form {
  my ($self, $node, $node_id, $kids) = @_;
  my $op_node = $self->expr_o->get_a_node($kids->[0]);
  my $op      = $op_node->content();

  if ($op eq '\\') {
    my $operand_id   = $kids->[1];
    my $operand_node = $self->expr_o->get_a_node($operand_id);
    my $amp_ref = $self->_backslash_amp_ref_form($operand_id);
    return $amp_ref if defined $amp_ref;
    # \(LIST) — the distribute-over-elements family.  Mirrors the text
    # emitter branch for branch: single-scalar tree_val → (p-backslash …),
    # multi-term comma list (with or without ranges) →
    # _gen_backslash_multi_term_form, general list → (p-refgen-list …)
    # [+ (p-list-scalar …) in scalar/void ctx].
    # A BARE slice operand is a list too, and carries no parens to mark it:
    # `\@A[0,1]` is `(\$A[0], \$A[1])` in perl, and answering one ref (to the
    # slice's LAST element) was silent-wrong in both the count and the target
    # (#892).  The gate asks the operand what it PRODUCES, which is the
    # question perl asks, instead of how it was written.
    if ($self->expr_o->node_tree->get_metadata($operand_id, 'backslash_paren_list')
        || $self->_is_refgen_spread_node($operand_id)) {
      my $inner_node = $self->expr_o->get_a_node($operand_id);
      if ($self->expr_o->is_internal_node_type($inner_node)
          && ($inner_node->{type} // '') eq 'tree_val') {
        my $tv_kids = $self->expr_o->get_node_children($operand_id);
        if (@$tv_kids == 1
            && !$self->_is_list_node_for_refgen($tv_kids->[0], 'spread')) {
          # Single scalar child: \(scalar_expr) == \scalar_expr — INCLUDING
          # the `&`-mention, which is why the intercept is a shared helper.
          my $one_amp = $self->_backslash_amp_ref_form($tv_kids->[0]);
          return $one_amp if defined $one_amp;
          # In LVALUE context, exactly as the unparenthesised `\ELEM` below:
          # `\($a[0])` / `\($_[0])` is a ref to the element's own box, and
          # without it the element was read as a VALUE and the ref pointed
          # at a copy (#3862; Pod::Simple::TiedOutFH's `(\($_[0]))[0]`).
          my $saved_ctx = $self->expr_o->get_node_context($operand_id);
          $self->expr_o->set_node_context($operand_id, 0);
          my $ref_form = $self->_backslash_lvalue_form($operand_id);
          $self->expr_o->set_node_context($operand_id, $saved_ctx);
          return $ref_form;
        }
        if (@$tv_kids > 1) {
          return $self->_gen_backslash_multi_term_form($tv_kids);
        }
      }
      my $raw_ctx   = $self->expr_o->get_node_context_raw($node_id);
      my $saved_ctx = $self->expr_o->get_node_context($node_id);
      $self->expr_o->set_node_context($operand_id, LIST_CTX);
      my $list_form = $self->place_form($self->_place_of($operand_id), 'item');
      $self->expr_o->set_node_context($operand_id, $saved_ctx);
      # \(LIST) is a list operator: in explicit scalar/void context it yields
      # a ref to the LAST element (comma-operator semantics); otherwise the
      # full vector.
      if (defined $raw_ctx && ($raw_ctx == SCALAR_CTX || $raw_ctx == VOID_CTX)) {
        return ['p-list-scalar', ['p-refgen-list', $list_form]];
      }
      return ['p-refgen-list', $list_form];
    }
  }

  # `\TERM`: the term in lvalue context -- the one rule every `\` spelling
  # shares (_backslash_lvalue_form).
  return $self->_backslash_lvalue_form($kids->[1]) if $op eq '\\';

  if ($op eq '++' || $op eq '--') {
    # l-value context: ++/-- need writable element boxes — mirrors the text
    # emitter exactly.
    my $saved_lvalue = $self->lvalue_context;
    $self->lvalue_context(1);
    my $operand = $self->_with_call_targets($kids->[1], sub { $self->gen_node_form($kids->[1]) });
    $self->lvalue_context($saved_lvalue);
    my $head = (ref($operand) eq 'ARRAY' && !ref($operand->[0]))
             ? $operand->[0] : '';
    my @rest = ref($operand) eq 'ARRAY' ? @$operand[1 .. $#$operand] : ();
    # prefix ++/--: arylen target gets the setter shape (value = new length)
    if ($head eq 'p-array-last-index') {
      my $delta_op = ($op eq '++') ? '1+' : '1-';
      return ['p-set-array-length', @rest,
              [$delta_op, ['p-array-last-index', @rest]]];
    }
    return ["p-pre$op", $operand];
  }

  # $#{ array } — last index of array (braced form of $#array, and the lowering
  # of `EXPR->$#*`).  #612: a parenthesised operand is the deref family's base.
  if ($op eq '$#') {
    return ['p-array-last-index',
            $self->_paren_deref_base_form($kids->[1], 1)
              // $self->gen_node_form($kids->[1])];
  }

  # Unary + — a pure no-op disambiguator: pass the operand through unchanged,
  # inheriting our context.  `+(EXPR)` unwraps a single-child tree_val; a list
  # of several is flattened where its reader spreads one level (`join '-',
  # +(@l, 1)`).
  if ($op eq '+') {
    my $operand_id = $kids->[1];
    my $my_ctx     = defined $node_id
                     ? $self->expr_o->get_node_context($node_id) : INHERIT_CTX;
    my $on = $self->expr_o->get_a_node($operand_id);
    if ($self->expr_o->is_internal_node_type($on)
        && ($on->{type} // '') eq 'tree_val') {
      my $tv_kids = $self->expr_o->get_node_children($operand_id);
      $operand_id = $tv_kids->[0] if @$tv_kids == 1;
    }
    my $saved = $self->expr_o->get_node_context($operand_id);
    $self->expr_o->set_node_context($operand_id, $my_ctx);
    my $inner = $self->gen_node_form($operand_id);
    $self->expr_o->set_node_context($operand_id, $saved);
    return $self->_flat_list_operand_form($operand_id, $my_ctx, $inner);
  }

  # @ needs lvalue context so subscripts return boxes → p-cast-@ can autoviv.
  # (++/--/\ already declined above.)
  #
  # `%` takes the lvalue accessor ONLY as the direct LHS of `=` (#3611:
  # `%{ $h{k} } = (a=>1)` vivifies the element, perl's answer); an rvalue
  # `%{ $h{k} }` that is no operand of keys / values / each (#3720) must not
  # vivify (`my $n = %{$h->{x}}` leaves no key, probed 5.40.3).  Making
  # EVERY `%` cast an lvalue turned 15 real read sites in Test2/Text::CSV into
  # vivifications (emission A/B, s452ab) -- hence the node-id test below.
  my $needs_lvalue = ($op eq '@')
    || ($op eq '%' && defined $node_id
        && defined $self->{_hash_assign_lhs}
        && $self->{_hash_assign_lhs} eq $node_id);
  # keys / values / each create a MISSING hash and leave an existing element
  # as it is (no cell): an element's marker, any other place its accessor.
  my $walked = $op eq '%' && defined $node_id && ($self->{_hash_walk_operand} // '') eq $node_id;
  $needs_lvalue ||= $walked && defined $self->_ternary_lvalue_id($kids->[1]);
  my $saved_lvalue = $self->lvalue_context;
  $self->lvalue_context(1) if $needs_lvalue;
  # #612: a PARENTHESISED deref operand — `@{ (1,2,$r) }`, and the postfix
  # `(1,2,$r)->@*` that lowers onto it — is ONE scalar value (the comma
  # operator's last element), never the list it looks like.  Keeping the
  # lvalue setting the cast just chose is the point: the base autovivifies.
  my $operand = $self->_paren_deref_base_form($kids->[1], 1)
                // $self->gen_node_form($kids->[1]);
  $self->lvalue_context($saved_lvalue);
  $operand = $self->_viv_container_form($self->_only_operand_id($kids->[1]), $operand, $op) if $walked;

  my $cl_op = $self->cl_name($op);

  # Under 'use integer', ~ returns signed 64-bit complement.
  if ($op eq '~' && $self->_use_integer_here($op_node)) {
    return ['p-to-s64', ['lognot', ['pcl::%pcl-to-integer', ['to-number', $operand]]]];
  }
  # Sigil cast operators (dereference).
  if ($op eq '@' || $op eq '%' || $op eq '$') {
    # #2103: the strict-refs marker, placed by the Cast token itself.
    return _cast_form("p-cast-$op", $operand,
      $self->_strict_deref_marker($node_id,
                                  $self->expr_o->get_a_node($kids->[0])));
  }
  # & Cast: &{expr} / &$var with no argument list — a CALL with the current
  # @_ (the coderef-mention parents intercept before this, as in the text
  # emitter).
  if ($op eq '&') {
    return $self->_amp_call_ctx_form(
      ['p-amp-call', ['p-funcall-ref', $operand, '@_']], $node_id);   # #2632, #2861
  }
  # * Cast: *$var — typeglob ref (distinct marker for lvalue detection).
  if ($op eq '*') {
    return ['p-dynamic-typeglob', $operand];
  }

  return [$cl_op, $operand];
}


# E2 form variant of gen_postfix_op — FULL coverage: the chained-comparison
# container, plain ++/--/other postfix ops, and the `$#array++` arylen
# setter (keyed on the generated operand form's head, like
# gen_prefix_op_form's magic-lvalue routing).
sub gen_postfix_op_form {
  my ($self, $node, $node_id, $kids) = @_;

  # Chained comparison ($x < $y < $z): odd kids >= 5, term/op/term/…/term.
  if (scalar(@$kids) >= 5 && scalar(@$kids) % 2 == 1) {
    my @parts;
    for my $i (0 .. $#$kids) {
      if ($i % 2 == 0) {
        push @parts, $self->gen_node_form($kids->[$i]);                   # term
      } else {
        push @parts, "'" . $self->expr_o->get_a_node($kids->[$i])->content();  # 'op
      }
    }
    return ['p-chain-cmp', @parts];
  }

  my $op_node = $self->expr_o->get_a_node($kids->[1]);
  my $op      = $op_node->content();

  my $needs_lvalue = ($op eq '++' || $op eq '--');
  my $saved_lvalue = $self->lvalue_context;
  $self->lvalue_context(1) if $needs_lvalue;
  my $gen     = sub { $self->gen_node_form($kids->[0]) };
  my $operand = $needs_lvalue ? $self->_with_call_targets($kids->[0], $gen) : $gen->();
  $self->lvalue_context($saved_lvalue);

  # $#array++ / $#array-- : setter shape returning the OLD length — the
  # form twin of the text emitter's operand-text arylen check, keyed on
  # the generated form's head (see gen_prefix_op_form).
  if (($op eq '++' || $op eq '--')
      && ref($operand) eq 'ARRAY' && !ref($operand->[0])
      && $operand->[0] eq 'p-array-last-index') {
    my @arr = @$operand[1 .. $#$operand];
    my $delta_op = ($op eq '++') ? '1+' : '1-';
    return ['let', ['list', ['list', '_prev', ['p-array-last-index', @arr]]],
            ['p-set-array-length', @arr, [$delta_op, '_prev']],
            '_prev'];
  }

  my $cl_op = ($op eq '++' || $op eq '--')
            ? "p-post$op"
            : $self->cl_name($op) . '-post';
  return [$cl_op, $operand];
}



# E2 form variant of gen_array_access.  Same shape/side effects as the text
# emitter; generation ORDER preserved (container then index).  The container
# is a text-atom string only for a bare variable (so the sigil rewrite and the
# @N / @# / rename string ops apply); a nested container is a structural form.
sub gen_array_access_form {
  my ($self, $node, $node_id, $kids) = @_;
  return $self->gen_array_ref_access_form($node, $node_id, $kids)
    if $self->_is_glob_slot_node($kids->[0]);
  my $arr_node = $self->expr_o->get_a_node($kids->[0]);
  my $is_bare = ref($arr_node) eq 'PPI::Token::Symbol'
             || ref($arr_node) eq 'PPI::Token::Magic';
  # `$h{a}[0]` / `$a[0][1]` — a nested container is a subscripted PLACE and
  # is dereferenced (_elem_container_form marks it).
  my $arr = $is_bare ? $self->gen_node($kids->[0])
                     : $self->_elem_container_form($kids->[0], q(@));
  my $idx = $self->_subscript_form($kids->[1]);
  if ($is_bare) {
    $arr = $self->_bare_container_sym($arr_node, $arr, q(@));
    # A digit-named array (`$12[1]`, `$1[0]`, `$0[0]`) is an ordinary package
    # array like any other (#1650 / #1679): only the BARE `$12` is the capture
    # group.  (A rule here answered undef for every element of `@<digits>`,
    # "not a valid identifier" -- it is one -- in code and in a string alike.)
    $self->environment->register_punct_global($arr)
      if $self->environment && $arr eq '@#';
    if ($self->environment) {
      my $renames = $self->environment->state_var_renames;
      $arr = $renames->{$arr} if $renames && exists $renames->{$arr};
    }
  }
  my $func = $self->_elem_accessor('p-aref');
  return [$func, $arr, $idx];
}


# Hash access: (p-gethash hash key) or (p-gethash-box hash key) in l-value context
# In Perl, $hash{key} accesses %hash, so we convert $sigil to %sigil
# Perl's element-access sigil swap: $h{k} reads %h, $a[i] reads @a.  The
# rendered symbol may be pipe-quoted (|$-|, |$^H|) when the name needs CL
# escaping — swap inside the pipes, keeping them (harmless when unneeded).
# Package-qualified renders (|Pkg|::$h) hit the first branch via `::$`.
# Package function (not a method): render a package-qualified Perl variable
# name in CL order — `$Pkg::var` -> `Pkg::$var`, `$::foo` -> `main::$foo`,
# nested `$A::B::x` -> `|A::B|::$x`.  Unqualified names (and stash refs like
# `$Pkg::Sub::`, excluded by the [^:]+ tail) return unchanged.  Registers the
# package with ENV (optional) so the preamble pre-declares it.  Used by
# gen_symbol_form and by both pipelines' loop-variable bindings, which take
# the name from raw token content (a raw `$main::x` binding is UNREADABLE —
# the CL reader parses `$MAIN` as a package; comp/require.t s309).
# THE FOURTH name table (task #700).  Its question: "would interning this
# name in a FOREIGN package's CL package find the symbol :pcl EXPORTS instead
# of that package's own?"  Every Perl package PCL makes is `(:use :cl :pcl)`,
# so the CL reader answers an INHERITED symbol for a sigil-named export — and
# `%foo::SIG` then WAS main's %SIG: 68 keys where perl has 0, and a write
# through it clobbered main's (probed s451z, both directions).
#
# Read `docs/DECIDED.md` §s451z and the note above Parser2's
# %PKG_SWITCH_IMMUNE_VARS before editing: there are now FOUR tables with the
# same membership and four different questions, deliberately NOT derived from
# each other.  `Pl/t/global-partition-01.t` pins the coincidence, so a
# divergence fails a row instead of drifting.
#
# Only WORD-SHAPED names are here: the punctuation exports cannot be written
# in a literally-qualified spelling at all (`$foo::!` is a perl SYNTAX ERROR,
# probed), so they reach a foreign package only through the SYMBOLIC form,
# which #685 already fixed in the runtime.
my %PCL_EXPORTED_GLOBALS = map { $_ => 1 }
  qw($_ @_ %_ %_args @ARGV $ARGV @ARGVOUT @INC %ENV %INC %SIG);

# ── strict refs at a dereference site (task #2103; docs/ir-spec.md §3.2f) ────
# `use strict 'refs'` is LEXICAL, so the question is asked per SITE: the
# regions come from Pl::Parser::strict_refs_regions_of (a source-location
# pre-pass Parser2 publishes before any lowering, the `use open` shape).  A
# token of THIS document is placed by its own location; a token of a fragment
# re-parse (an interpolated string) has the fragment's locations, so it takes
# the answer Parser2 published for the statement being lowered.
sub _strict_refs_here {
  my ($self, $tok) = @_;
  return $self->_lexical_region_here($tok, '_strict_refs');
}

# The same question for `unicode_strings` (task #2092; ir-spec §3.2h): the
# case-mapping regime of the site.  Regions from
# Pl::Parser::unicode_strings_regions_of, published beside strict refs.
sub _unicode_strings_here {
  my ($self, $tok) = @_;
  return $self->_lexical_region_here($tok, '_unicode_strings');
}

# The same question for `use integer` (task #3781): the integer family of the
# operator at this site.  Regions from Pl::Parser::integer_regions_of,
# published beside strict refs -- a named sub body is lowered before the
# pragma's statement is reached, so the scope stack cannot answer it.
sub _use_integer_here {
  my ($self, $tok) = @_;
  return $self->_lexical_region_here($tok, '_use_integer');
}

# The same question for `use bytes` (task #5642): a `length` / `substr` call
# at this site names its byte twin (%BYTES_TWIN).
sub _use_bytes_here {
  my ($self, $tok) = @_;
  return $self->_lexical_region_here($tok, '_use_bytes');
}

# ONE reading of a lexical-region pragma at a site
# (Pl::Parser::lexical_region_at_token).
sub _lexical_region_here {
  my ($self, $tok, $key) = @_;
  my $parser = ($self->expr_o && $self->expr_o->can('has_parser')
                && $self->expr_o->has_parser) ? $self->expr_o->parser : undef;
  return 0 unless $parser;
  return Pl::Parser::lexical_region_at_token($parser->lex_home, $tok, $key);
}

sub _gated_keyword_here {
  my ($self, $tok, $feature, $name) = @_;
  my $parser = ($self->expr_o && $self->expr_o->can('has_parser')
                && $self->expr_o->has_parser) ? $self->expr_o->parser : undef;
  require Pl::Parser;   # at run time (s438f: ExprToCL may be loaded alone)
  return Pl::Parser::gated_keyword_at($parser ? $parser->lex_home : undef,
                                      $self->environment, $tok, $feature, $name);
}

# The PARENT of each node of the current expression tree, built once per tree
# (the tree has child links only).  A node the map does not know — one added
# after the build — answers "unknown", which every caller reads as "not an
# rvalue": the safe direction (no marker, today's behaviour).
sub _expr_parent {
  my ($self, $id) = @_;
  my $xo = $self->expr_o;
  my $root = $xo->root;
  my $key = Scalar::Util::refaddr($xo) . ":$root";
  if (($self->{_pmap_key} // '') ne $key) {
    my %p;
    my @work = ($root);
    while (defined(my $n = pop @work)) {
      for my $k (@{ $xo->get_node_children($n) || [] }) {
        next if !defined $k || exists $p{$k};
        $p{$k} = $n;
        push @work, $k;
      }
    }
    $self->{_pmap} = \%p;
    $self->{_pmap_key} = $key;
  }
  return $self->{_pmap}{$id};
}

# Perl evaluates a core builtin's operand as a plain RVALUE -- a deref of undef
# there is empty, and "Can't use an undefined value" under strict refs -- with
# these exceptions (every builtin x operand position asked of perl 5.40.3,
# s557e): an operand the builtin WRITES, which VarAnnotator's two tables name
# by position (arg_writing_builtin, array_operand_way), and every operand of
# the ones here, which take a place without writing it (from that operand on:
# `map EXPR, LIST' reads its expression and aliases the list).
my %VIVIFY_DEREF_FN = (map => 1, grep => 1, map { $_ => 0 }
  qw(defined exists delete each keys values lock sprintf tied));
# Does builtin NAME (NARGS operands) read operand number IDX as an rvalue?  A
# user sub or method never does: its arguments are aliases.
sub _builtin_reads_operand {
  my ($name, $nargs, $idx) = @_;
  return 0 if $idx >= ($VIVIFY_DEREF_FN{$name} // $idx + 1)
              || !source_call_is_builtin($name);
  require Pl::VarAnnotator;
  my $way = Pl::VarAnnotator::array_operand_way($name, $idx);
  return $way eq 'read' ? 1 : 0 if defined $way;
  return Pl::VarAnnotator::arg_writing_builtin($name, $nargs, $idx) ? 0 : 1;
}
my %COMPOUND_ASSIGN_OP = map { $_ => 1 }
  Pl::PExpr::TokenUtils::compound_assign_ops();          # #140: the one set

# Is the dereference at node ID in an RVALUE position?  Walks up through the
# value-transparent wrappers (parens, comma lists, a ternary's branches,
# unary +) to the first node that decides.  At the ROOT the caller decides:
# Parser2 sets `_deref_rvalue_root` around the lowerings whose whole
# expression is an rvalue (a scalar initialiser / assignment RHS, a
# condition).  ONE answer for every deref spelling that asks.
sub _deref_is_rvalue {
  my ($self, $site) = @_;
  my $id = $site;
  my $xo = $self->expr_o;
  my $via = '';                                # `?' a ternary, `x' a repetition passed
  while (1) {
    my $pid = $self->_expr_parent($id);
    if (!defined $pid) {
      return 0 if $id != $xo->root;              # unknown node: unmarked
      my $parser = ($xo->can('has_parser') && $xo->has_parser)
                   ? $xo->parser : undef;
      return ($parser && $parser->lex_home->{_deref_rvalue_root}) ? 1 : 0;
    }
    my $p     = $xo->get_a_node($pid);
    my $pkids = $xo->get_node_children($pid) || [];
    my ($idx) = grep { $pkids->[$_] == $id } 0 .. $#$pkids;
    if ($xo->is_internal_node_type($p)) {
      my $t = $p->{type} // '';
      if ($t eq 'tree_val' || $t eq 'progn') { $id = $pid; next }
      if ($t eq 'ternary') {
        return 1 if ($idx // -1) == 0;           # the condition
        $via ||= '?';
        $id = $pid; next;                        # a branch: its value passes on
      }
      return 1 if $t eq 'string_concat' || $t eq 'array_str_interp'
               || $t eq 'arr_init' || $t eq 'hash_init';
      if ($t eq 'prefix_op') {
        my $op = $xo->get_a_node($pkids->[0]);
        my $c  = ref($op) ? ($op->content // '') : '';
        return 1 if $c =~ /^(?:!|not|-|~|-[A-Za-z])\z/;
        if ($c eq '+') { $id = $pid; next }
        # `\((@$o) x 2)' takes references to what the repetition read
        return $c eq '\\' && $via eq 'x' ? 1 : 0;
      }
      if ($t eq 'funcall') {
        my $f = $xo->get_a_node($pkids->[0]);
        my $name = ref($f) eq 'PPI::Token::Word' ? $f->content : '';
        # so do `scalar' and `defined' of a repetition, and `defined' of a ternary
        return 1 if $via && $name eq 'defined' || $via eq 'x' && $name eq 'scalar';
        # `f(scalar @$o)' vivifies, `my $n = scalar @$o' does not; `substr' and
        # `vec' are a place in their first operand (`\substr($$o, 0, 1)', `++').
        if ($name eq 'scalar' || ($idx // 0) == 1 && $name =~ /^(?:substr|vec)\z/) { $id = $pid; next }
        return _builtin_reads_operand($name, $#$pkids, ($idx // 1) - 1);
      }
      # What a subscripted node is says Pl::Place: its subscripts are read, and a
      # LIST slice reads the list (`(@$o)[0]'; `($$o)->[0]' has the same shape
      # and dereferences its base).  An element's or a slice's container is no read.
      my $q = $self->_place_of($pid);
      return 0 if $q->{kind} !~ /^(?:elem|slice|lslice)\z/;
      return 1 if $idx;
      return $q->{kind} eq 'lslice' && $self->_place_of($site)->{many} ? 1 : 0;
    }
    if (ref($p) eq 'PPI::Token::Operator') {
      my $op = $p->content // '';
      return 0 if ($op eq '=' || $COMPOUND_ASSIGN_OP{$op})
               && ($idx // -1) == 0;             # an assignment TARGET
      # `$$o =~ s/../../' writes its target; a match reads both sides.
      if ($op eq '=~' || $op eq '!~') {
        my $pat = $xo->get_a_node($pkids->[1]);
        return ($idx // 0) == 0 && ref($pat)
               && $pat->isa('PPI::Token::Regexp')
               && !$pat->isa('PPI::Token::Regexp::Match') ? 0 : 1;
      }
      # The list a `(LIST) x N' repeats passes the question up.  A logical operator
      # reads both sides (`f($c || @$o)') -- but perl folds one with a literal left
      # side away, and its right side stands there alone (`f(0 || @$o)').
      if (($idx // 0) == 1 ? $op =~ /^(?:&&|\|\||\/\/|and|or)\z/
                                && $self->_place_of($pkids->[0])->{kind} eq 'const'
          : $op eq 'x' && $id != $site) { $via = 'x' if !$idx; $id = $pid; next }
      return 1;
    }
    return 0;
  }
}

# The deref-site marker for a dereference at node ID (whose own token, for
# placing it, is TOK): under strict refs :strict for an rvalue site and
# :strict-lv for every other (a vivifying position still dies on a string);
# outside strict refs :rvalue for an rvalue site — perl reads the symbolic
# `@{""}` there and VIVIFIES NOTHING — and undef (unmarked) for the rest.
sub _strict_deref_marker {
  my ($self, $id, $tok) = @_;
  my $rv = $self->_deref_is_rvalue($id);
  return $self->_strict_refs_here($tok) ? ($rv ? ':strict' : ':strict-lv')
       : $rv                           ? ':rvalue'
       :                                  undef;
}

# The strict-refs marker of an ELEMENT READ `$r->[i]` / `$r->{k}` (#2103) —
# as a LIST, empty outside strict refs and on the lvalue `-box` accessors
# (the write path is not marked: `$str->{k} = 1` under strict is a residue,
# task #2403).  An element read vivifies an undef BOX in perl with or without
# strict, so the one marker `:strict` means here: a string or a number dies,
# and so does a raw undef (`f()->[0]` when f returns undef).
sub _strict_elem_marker {
  my ($self, $func, $kids) = @_;
  return () if $func =~ /-box$/;
  my $xo = $self->expr_o;
  my $id = $kids->[0];
  my $n  = $xo->get_a_node($id);
  # `(LIST)[i]` — a list slice, `(caller 0)[1]` — lowers to the same op over a
  # PARENTHESISED base and is no dereference at all (an empty list there is not
  # "an undefined value used as an ARRAY reference"), so a paren/list base is
  # never marked; a call's result (`f()->[0]`, `$o->m->[0]`) is a deref.
  if ($xo->is_internal_node_type($n)) {
    return () if ($n->{type} // '') =~ /^(?:tree_val|progn)$/;
  }
  elsif (!(ref($n) eq 'PPI::Token::Symbol' && $n->content =~ /^\$/)) {
    return ();
  }
  else {
    # A plain VARIABLE base (`$t->{k}`, `$$t[0]`): perl never dies on undef
    # here -- the read vivifies the variable -- so the undef arm is the
    # vivifying one (:strict-lv) and only a string / a number dies.  A
    # written lexical may be a RAW slot with no place to vivify into, and the
    # :strict raw-undef death killed `my ($self, $opt) = @_; $opt->{k}` with
    # no $opt passed (task #3858; YAML::PP Parser.pm cb_end_flowmap_empty).
    return $self->_strict_refs_here($n) ? (':strict-lv') : ();
  }
  while ($xo->is_internal_node_type($n)) {          # the base's first token
    my $k = $xo->get_node_children($id) || [];
    last unless @$k;
    $id = $k->[0];
    $n  = $xo->get_a_node($id);
  }
  my $tok = $xo->is_internal_node_type($n) ? undef : $n;
  return $self->_strict_refs_here($tok) ? (':strict') : ();
}

# ── The Kind-A `symref-const` emission (task #1180) ──────────────────────────
# ONE builder for every `(p-cast-$ …)` / `(p-cast-@ …)` / `(p-cast-% …)` form
# (rule 11: five emitters used to spell the two-element list themselves, and a
# per-emitter licence would be the same test copied five times).
#
# THE FACT is syntactic and local: the cast's operand is a CL string LITERAL,
# so the name it dereferences is the same at every execution of the site and
# the SYMBOL it denotes can live in a cell the site owns.  The runtime's
# `(p-symref-site)` is that cell; `p-cast-*` take it as an optional second
# argument, which is why the form's HEAD does not change — p-setf's place
# tables, %p-accessor-place-p and the four ++/-- macros all key on `p-cast-$`
# and keep matching, and `(setf (p-cast-$ NAME SITE) v)` reaches the same
# writer through CL's own setf-function rule.
#
# The licence is DENIED for anything but a plain literal with no escape: a
# backslash could spell a NUL (which the runtime's readers answer with undef /
# a fresh empty container, a decision the site cache must not be asked to
# hold), and a control character in the name is the same question.  A
# NON-constant operand — `${"${pkg}::x"}` — keeps today's generic path, which
# is what #812's name memo is for.
sub _cast_form {
  my ($head, $operand, $strict) = @_;
  # #2103: a deref-site marker takes the site slot.  A STRICT one never needs
  # the symref cache — under strict refs a name there is perl's fatal, not a
  # lookup.  The no-strict `:rvalue` one is about UNDEF, which a literal name
  # can never be, so a literal keeps its cache and drops the marker.
  $strict = undef
    if ($strict // '') eq ':rvalue'
    && !ref($operand) && $operand =~ /\A"/;
  return [$head, $operand, $strict] if $strict;
  # THE FACT (a compile-time literal name with no escape) is computed BEFORE
  # the switch is consulted, so `--facts` can print the licence even with the
  # emission turned off by PCL_OPT (task #1213).
  my $const = (!ref($operand) && $operand =~ /\A"([^"\\\x00-\x1f]+)"\z/) ? 1 : 0;
  return Pl::Passes::fact('symref-const', $const, [$head, $operand])
    unless $const && Pl::Passes::enabled('symref-const');
  return Pl::Passes::fact('symref-const', $const,
                          [$head, $operand, ['p-symref-site']]);
}

# `%foo::SIG` → `(p-cast-% "foo::SIG")` — the SAME form `%{"foo::SIG"}`
# already lowers to, so the fix is one emission rule over the resolver #685
# corrected, not a second mechanism.  Returns () for everything else.
sub _foreign_runtime_global_form {
  my ($content) = @_;
  my ($sigil, $pkg, $base) = $content =~ /^([\$\@\%])(.*)::([^:]+)$/ or return;
  # `$::x` and `$main::x` ARE main's — the leak is only what perl says lives
  # somewhere else.
  return if $pkg eq '' || $pkg eq 'main';
  return unless $PCL_EXPORTED_GLOBALS{"$sigil$base"};
  my %cast = (q($) => 'p-cast-$', q(@) => 'p-cast-@', q(%) => 'p-cast-%');
  return _cast_form($cast{$sigil}, "\"${pkg}::${base}\"");
}

sub qualified_var_to_cl {
  my ($name_in, $env) = @_;
  if ($name_in =~ /^([\$\@\%])(.*)::([^:]+)$/) {
    my ($sigil, $pkg, $name) = ($1, $2, $3);
    $pkg = 'main' if $pkg eq '';
    $env->add_referenced_package($pkg) if $env;
    return cl_pkg($pkg) . '::' . cl_sym("${sigil}${name}");
  }
  # An UNQUALIFIED name still needs the #418 spelling: this is the entry point
  # the foreach loop variable and the try/catch variable use for their BINDING
  # token, and the body's uses come through gen_symbol_form, which quotes.
  return cl_sym($name_in);
}

# The container and subscript(s) of an ELEMENT or SLICE access, decomposed
# once for every builtin arm that needs them (#387 families 2 + 10).  Given
# the node id of a builtin's single argument, answers
#     ($kind, $container, @keys)
# where $kind is the access node's type and $container is the form to hand
# the runtime for the aggregate; () when ARG is not such an access, so the
# caller falls through to the generic funcall path exactly as before.
#
# The container is built by the rule its kind needs:
#   a_acc / h_acc        the container's TEXT with its scalar sigil swapped
#                        for the aggregate one;
#   a_ref_acc/h_ref_acc  (unbox FORM) — the container is a reference;
#   slice_h_acc          @h{…} names the hash, so @ → %;
#   kv_slice_a_acc       %a[…] names the array, so % → @;
#   slice_a_acc / kv_slice_h_acc   the slice token already names the right
#                        aggregate — no swap.
#
# A SIGIL SWAP HAPPENS ONLY FOR A BARE Symbol/Magic CONTAINER.  That guard is
# load-bearing, not tidiness: _swap_elem_sigil's regex is unanchored, so on a
# nested access's already-generated text it also rewrites a package-qualified
# INDEX — `$a[$i]{$k}` with `our $i` emitted (p-aref @a Pkg::%i …), a
# reference to a different variable (ac6fdc1).  exists/delete were guarded
# then; tied/pos and the kv_slice_a_acc swap were not, and this unification
# is what fixes them (task #397).

# `+EXPR` is perl's pure disambiguator and MEANS EXPR — gen_prefix_op_form's
# `+` arm already passes the operand through unchanged, unwrapping a
# single-child tree_val on the way.  But every site that INSPECTS the argument
# NODE (exists / delete / pos, through _elem_container_key below) saw the
# prefix_op wrapper instead of the element and declined, so
# `exists +($r//0)->[$i]{$k}` lowered to a ONE-argument `(p-exists VALUE)` and
# died with a raw CL "invalid number of arguments: 1" (s473t1;
# perl-tests/multideref.t:125 and the 12 rows after it).  Same two steps as the
# emitter, in the emitter's order, so the node this returns is exactly the one
# the `+` arm would have generated.  The walk itself is PExpr's
# (Pl::PExpr::thru_unary_plus), which the assignment's context rules ask too.
sub _thru_unary_plus {
  my ($self, $id) = @_;
  return $self->expr_o->thru_unary_plus($id);
}

# The BOX of an element PLACE, for the builtins that must reach the SLOT and
# never its value: `pos` (*p-match-pos* is keyed by box identity, task #960),
# and the tie trio `tie`/`tied`/`untie` (the tie proxy IS the box's value
# slot, task #1950).  ONE table, because a missing kind is a silent wrong at
# every one of them, and the three sites had three different subsets of it.
# Returns undef for anything that is not one of the four element kinds — a
# named scalar already IS its box and takes the ordinary path.
my %ELEM_BOX_FORM = (
  'a_acc'     => 'p-aref-box',          'h_acc'     => 'p-gethash-box',
  'a_ref_acc' => 'p-aref-deref-box',    'h_ref_acc' => 'p-gethash-deref-box',
);

sub _elem_box_form {
  my ($self, $arg_id) = @_;
  my ($kind, $container, @keys) = $self->_elem_container_key($arg_id);
  $kind //= '';
  return undef if !$ELEM_BOX_FORM{$kind};
  return [$ELEM_BOX_FORM{$kind}, $container, $keys[0]];
}

sub _elem_container_key {
  my ($self, $arg_id) = @_;
  $arg_id = $self->_thru_unary_plus($arg_id);
  my $node = $self->expr_o->get_a_node($arg_id);
  return () unless $self->expr_o->is_internal_node_type($node);
  my $kind = $node->{type} // '';
  my %swap = ('a_acc'          => [q($), q(@)],
              'h_acc'          => [q($), q(%)],
              'slice_h_acc'    => [q(@), q(%)],
              'kv_slice_a_acc' => [q(%), q(@)]);
  my $is_slice = $kind =~ /^(?:kv_)?slice_[ah]_acc$/;
  return () unless $is_slice || $kind =~ /^[ah]_(?:ref_)?acc$/;

  # A SLICE needs only its container: `scalar delete @h{()}` ([perl #29127])
  # is a legal one-child node and must reach the slice runtime — the two
  # siblings that demanded a subscript (slice_a_acc, kv_slice_h_acc) fell
  # through to the scalar `delete`, which then CRASHED on arity: probed,
  # `delete @a[()]` = "invalid number of arguments: 1" where perl gives undef.
  my $kids = $self->expr_o->get_node_children($arg_id);
  return () unless $kids && @$kids >= ($is_slice ? 1 : 2);

  my $container;
  if ($kind =~ /_ref_acc$/) {
    # The reference is DEREFERENCED, so an undef one vivifies — `exists
    # $u->{k}` / `delete $u->{k}` leave ref($u) HASH in perl (#2341; a bare
    # `(unbox …)` handed exists NIL, and delete died on it).  The ONE
    # vivifying resolver, which also reads a string as its symbolic name.
    # Under `strict refs` the container is the strict CAST instead (#2103):
    # the same vivification of an undef box, and a string or a number dies
    # (`exists $str->{k}` / `delete $str->[0]`, #1390's spellings).
    my @strict = $self->_strict_elem_marker('p-aref-deref', $kids);
    $container = @strict
      ? [($kind =~ /^h/ ? 'p-cast-%' : 'p-cast-@'),
         $self->gen_node_form($kids->[0]), ':strict-lv']
      : [($kind =~ /^h/ ? 'p-ensure-hashref' : 'p-ensure-arrayref'),
         $self->gen_node_form($kids->[0])];
  }
  else {
    my $c_node = $self->expr_o->get_a_node($kids->[0]);
    $container = $self->gen_node($kids->[0]);
    if ($swap{$kind}
        && (ref($c_node) eq 'PPI::Token::Symbol'
            || ref($c_node) eq 'PPI::Token::Magic')) {
      $container = $self->_bare_container_sym($c_node, $container,
                                              $swap{$kind}[1], $swap{$kind}[0]);
    }
    # A SLICE through a reference (`delete @$h{a}`, `exists @$r[0]`) has a
    # SCALAR container the swap cannot touch — the same hole the four slice
    # emitters carried, and the same one-line answer (s426, task #420).
    $container = $self->_slice_container_form($kids->[0], $container,
                   $kind =~ /_a_acc$/ ? 'p-cast-@' : 'p-cast-%')
      if $is_slice;
    # `exists $h{a}{b}` / `delete $h{a}{b}`: the container is dereferenced,
    # so it vivifies exactly as it does in a plain read (#1241; perl creates
    # $h{a} for both, probed).  `delete` did not merely under-create — the
    # undef container reached SBCL's GETHASH and the program ABORTED.
    $container = $self->_viv_container_form($kids->[0], $container,
                   $kind =~ /^h_/ ? q(%) : q(@))
      if !$is_slice;
  }
  # A hash ELEMENT's key is formed by the ONE key rule the read uses
  # (_hash_key_form: `$h{a,b}` joins with $;, a bare array is its count) --
  # `exists $h{@a}` / `delete $h{@a}` keyed on the array itself (#3865).
  my @keys = $is_slice
    ? (map { $self->gen_node_form($kids->[$_]) } 1 .. $#$kids)
    : ($kind =~ /^h_/ ? $self->_hash_key_form($kids->[1])
                      : $self->gen_node_form($kids->[1]));
  return ($kind, $container, @keys);
}

# The BARE CONTAINER of an element access, as symbol TEXT.  Perl swaps the
# sigil on the NAME — `$h{k}` reads %h — and PCL swaps it on the RENDERED
# scalar, which is exactly right for every name whose render IS a symbol:
# `$h` → `%h`, `|$-|` → `|@-|`, `|Foo|::$h` → `|Foo|::%h`.
#
# It is not right for a %SPECIAL_VARS name that renders as a compound FORM.
# `$!` is `(p-errno-string)`, and no sigil swap reaches inside a call, so
# `$!{ENOENT}` emitted (p-gethash (p-errno-string) "ENOENT") — a symbolic hash
# whose NAME was the strerror text — and answered undef, silently, instead of
# reading %! (task #561).  The three such names today are `$!`, `$^E` and the
# `['p-undef']` caret stub; for those, and only those, the container is
# re-rendered from the AGGREGATE spelling through this same one renderer, so
# `%!`/`@!` and `%{^LAST_FH}` come out the way every other container does.
# Every other name keeps the text swap and its bytes.
#
# A FOREIGN-QUALIFIED runtime global is the same case for the same reason
# (task #700): `%foo::SIG` renders as `(p-cast-% "foo::SIG")`, so the text
# swap on `foo::$SIG` produced `foo::%SIG` — the symbol INHERITED from :pcl,
# i.e. main's %SIG — and `$foo::SIG{B} = 1` wrote there (probed: perl leaves
# main's %SIG clean).  Re-render from the aggregate spelling, as above.
sub _bare_container_sym {
  my ($self, $node, $rendered, $to, $from) = @_;
  $from = q($) unless defined $from;
  # The kv-array-slice site hands over whatever its child node is, and an
  # INTERNAL node (`['a'..'z']->%[…]`) is a plain hashref with no ->content.
  my $content = (ref($node) && Scalar::Util::blessed($node)
                 && $node->can('content')) ? ($node->content() // '') : '';
  (my $agg = $content) =~ s/^\Q$from\E/$to/;
  # A STASH (`@Pkg::{LIST}` names `%Pkg::`, task #3511) goes through the
  # symbol form too: its `%Pkg::` arm is the stash lowering, and a bare
  # `%Pkg::` symbol cannot even be READ ("too many colons").  So does a
  # DIGIT name (#1679): the scalar `$119797` renders as the capture group
  # `(p-high-capture 119797)`, which has no sigil to swap, while `@119797`
  # is the ordinary package array the element belongs to.
  if ($agg ne $content
      && (ref $SPECIAL_VARS{$content} || _foreign_runtime_global_form($agg)
          || $agg =~ /^%.*::\z/ || $content =~ /\A\$\d+\z/)) {
    return Pl::CLForm::to_flat($self->gen_symbol_form($node, $agg));
  }
  return _swap_elem_sigil($rendered, $to, $from);
}

sub _swap_elem_sigil {
  my ($sym, $sigil, $from) = @_;
  my $f = quotemeta(defined $from ? $from : q($));   # $ unless told otherwise
  # The sigil always opens the NAME, and the name has exactly two spellings:
  # BARE (`$x`, `Foo::$x`) or #418 pipe-quoted (`|$Ｘ|`, `|ＦＯＯ|::|$Ｘ|`),
  # which differ only by the `|` in front of the sigil.  ONE pattern with an
  # optional `|` covers both — the older two-alternative form matched a whole
  # `|$x|` token but not the QUALIFIED `Pkg::|$x|`, so `"$main::Ｌ[0]"` asked
  # p-aref for the SCALAR `$Ｌ` and died in gethash (measured s423).
  $sym =~ s/(^|::)(\|?)$f/$1$2$sigil/;
  return $sym;
}


# True when NODE is a PARENTHESISED base of a postfix `->` — a tree_val or
# progn, e.g. the `($r//0)` in `($r//0)->[i]`.  The invocant of an arrow is ONE
# scalar value in every context, so such a base is a scalar REF being
# dereferenced, not a list.
#
# A MULTI-element group is the same case (#527): perl's rule is the comma
# operator's LAST element in scalar context, so `(1,2,$r)->[1]` is 20 — every
# element is still evaluated for its side effects, which is exactly what the
# scalar-context progn this licenses already does.  Requiring exactly one child
# made `(1,2,$r)->[1]` answer 2 (silent wrong — the group lowered as a list and
# the subscript indexed IT), and made `->{k}` / `->(…)` / `->method` die "Not a
# HASH reference" / "Not a CODE reference" / "on unblessed reference".
# The LIST-SLICE spelling `(1,2,$r)[1]` is a different operator and never
# arrives here — PExpr marks it `list_ctx_subscript` and gen_array_ref_access_form
# refuses the scalar base for it.
sub _is_paren_scalar_base {
  my ($self, $node_id) = @_;
  my $node = $self->expr_o->get_a_node($node_id);
  return 0 unless $self->expr_o->is_internal_node_type($node);
  my $type = $node->{type} // '';
  return 0 unless $type eq 'tree_val' || $type eq 'progn';
  my $kids = $self->expr_o->get_node_children($node_id);
  return $kids && @$kids >= 1;
}

# E2 form twin: same scalar-context/lvalue dance, structural child.
#
# $KEEP_LVALUE (#612) is for the DEREF family — a sigil cast (`@$r`, `@{…}`,
# `->@*`), a `$#`, a slice container.  Those bases can be AUTOVIVIFIED
# (`@{ ($h{k}) } = (7,8)` makes $h{k} an ARRAY ref, probed vs perl 5.40.3), so
# they need the box their emitter already asked for; forcing rvalue would take
# the autovivification away.  The four `->` MEMBERS keep the rvalue force: an
# arrow invocant is read as a value.
sub _gen_scalar_deref_base_form {
  my ($self, $base_id, $keep_lvalue) = @_;
  my $saved_ctx = $self->expr_o->get_node_context($base_id);
  $self->expr_o->set_node_context($base_id, 0);   # SCALAR_CTX
  my $saved_lv = $self->lvalue_context;
  $self->lvalue_context(0) unless $keep_lvalue;
  my $f = $self->gen_node_form($base_id);
  $self->lvalue_context($saved_lv);
  $self->expr_o->set_node_context($base_id, $saved_ctx);
  return $f;
}

# #612 — the base of a DEREF is the same thing as the invocant of a postfix
# `->`: ONE scalar value, whatever the group around it looks like.  It reaches
# the compiler in two spellings that mean the same op — the postfix
# `EXPR->@*` / `->%*` / `->$*` / `->&*` / `->**` / `->$#*` / `->@[…]` / `->@{…}`
# and the prefix `@{ EXPR }` / `%{ EXPR }` / `${ EXPR }` / `$#{ EXPR }` /
# `@{ EXPR }[…]` — because `Pl::PExpr` lowers the postfix form ONTO the prefix
# one (`_prefix_op_node` / the slice node types).  So this is ONE predicate and
# ONE helper for both, exactly the pair the four `->` members use.
#
# Returns the lowered base when NODE is a parenthesised base, and undef when it
# is not, so each call site keeps its own ordinary path unchanged.
sub _paren_deref_base_form {
  my ($self, $base_id, $keep_lvalue) = @_;
  return undef unless $self->_is_paren_scalar_base($base_id);
  return $self->_gen_scalar_deref_base_form($base_id, $keep_lvalue);
}

# The KEY of a hash element (#387 family 20, s413 — the half that was
# identical between the bare `$h{…}` and the `->{…}` access): a multi-key
# `$h{a,b,c}` (a progn of 2+ parts) joins with $; — (p-join |$;| (vector …));
# anything else is the key expression itself.
sub _hash_key_form {
  my ($self, $key_id) = @_;
  my $key_node = $self->expr_o->get_a_node($key_id);
  if ($self->expr_o->is_internal_node_type($key_node)
      && $key_node->{type} eq 'progn') {
    my $key_kids = $self->expr_o->get_node_children($key_id);
    # Each part is its own operand of join, as `join($;, LIST)` emits it: an
    # array part SPREADS (`$h{@a, 1}` is join($;, @a, 1)); a literal vector
    # around them made the array ONE element (#5888's neighbour).
    return ['p-join', '|$;|', map { $self->gen_node_form($_) } @$key_kids]
      if @$key_kids > 1;
  }
  # A bare AGGREGATE as the key -- `$h{@a}`, `$h{@$r}`, `$r->{@{...}}`, and
  # `$h{@_}` / `$h{@-}` (a Magic token, #5888) / `$h{%k}` -- is in SCALAR
  # context (the subscript rule of #3863, PExpr child_context) and keys on its
  # COUNT; the operand itself is emitted bare whatever its context, so the
  # count is asked for here, the way `scalar(@a)` spells it (#3865), by the
  # ONE aggregate-leaf rule a builtin's `$` slot uses (rule 11: the key had
  # its own Symbol-only copy, which missed `@_`).  An array INDEX needs no
  # wrap: p-aref numifies a vector to its length already.
  return $self->_aggregate_leaf_count_form($key_id, $self->gen_node_form($key_id));
}

# E2 form variant of gen_hash_access.  Container then key (order preserved);
# multi-key $h{a,b,c} → (p-join |$;| (vector …)); bare-var sigil rewrite /
# %# register / rename as strings, nested container structural.
sub gen_hash_access_form {
  my ($self, $node, $node_id, $kids) = @_;
  return $self->gen_hash_ref_access_form($node, $node_id, $kids)
    if $self->_is_glob_slot_node($kids->[0]);
  my $hash_node = $self->expr_o->get_a_node($kids->[0]);
  my $is_bare = ref($hash_node) eq 'PPI::Token::Symbol'
             || ref($hash_node) eq 'PPI::Token::Magic';
  # `$h{a}{b}` — a nested container is a subscripted PLACE and is
  # dereferenced (_elem_container_form marks it).
  my $hash = $is_bare ? $self->gen_node($kids->[0])
                      : $self->_elem_container_form($kids->[0], q(%));

  my $key = $self->_subscript_form($kids->[1], 1);

  if ($is_bare) {
    $hash = $self->_bare_container_sym($hash_node, $hash, q(%));
    $self->environment->register_punct_global($hash)
      if $self->environment && $hash eq '%#';
    if ($self->environment) {
      my $renames = $self->environment->state_var_renames;
      $hash = $renames->{$hash} if $renames && exists $renames->{$hash};
    }
  }
  my $func = $self->_elem_accessor('p-gethash');
  return [$func, $hash, $key];
}



# E2 form variant of _slice_in_context (same context rule, CLForm in/out).
sub _slice_in_context_form {
  my ($self, $slice_form, $node_id) = @_;
  my $ctx = defined $node_id ? $self->expr_o->get_node_context_raw($node_id) : undef;
  return $slice_form unless defined $ctx;
  return ['p-list-scalar',  $slice_form] if $ctx == SCALAR_CTX;
  return ['p-slice-result', $slice_form] if $ctx == INHERIT_CTX;
  return $slice_form;
}

# --- E2 form variants of the access / slice family --------------------------

# $ref->[i] → (p-aref-deref ref i) / (p-aref-deref-box …) in lvalue context.
sub gen_array_ref_access_form {
  my ($self, $node, $node_id, $kids) = @_;
  my $is_list_subscript =
      $self->expr_o->node_tree->get_metadata($node_id, 'list_ctx_subscript');
  my $child0_node = $self->expr_o->get_a_node($kids->[0]);
  my $paren_scalar_base =
      !$is_list_subscript && $self->_is_paren_scalar_base($kids->[0]);
  if (!$paren_scalar_base
      && ($is_list_subscript
          || ($self->expr_o->is_internal_node_type($child0_node)
              && $child0_node->{type} eq 'progn'))) {
    $self->expr_o->set_node_context($kids->[0], 1);
  }
  # NB the base is NOT generated in lvalue context, and `${ $h{k} }[0] = 3`
  # therefore still writes nowhere — task #753 has the measurement and the
  # two-line fix, which was tried here and backed out: it also flips a NESTED
  # `p-aref-deref` base to the live-box `-deref-box` accessor (4 corpus files),
  # a widening that needs its own sweep leg.
  # `${ $h{k} }[0]` / `$a[0]->[1]`: the REF operand is a subscripted place and
  # is dereferenced, so it vivifies (#1241, _elem_container_form).  A plain
  # `$r` base is NOT an element node and keeps today's answer — the
  # single-level deref root is task #1350.
  my $ref = $paren_scalar_base
            ? $self->_gen_scalar_deref_base_form($kids->[0])
            : $self->_elem_container_form($kids->[0], q(@));
  my $idx = $self->_subscript_form($kids->[1]);
  my $func = $self->_deref_elem_accessor('p-aref-deref');
  my $form = [$func, $ref, $idx, $self->_strict_elem_marker($func, $kids)];
  # A LIST SLICE IN SCALAR CONTEXT YIELDS ITS LAST SELECTED ELEMENT (perl's
  # comma-operator rule): `$foo = ('a'..'f')[0,2,4]` is 'e', not the count.
  # The index list is a LIST (task #2004 annotates it so, which is what makes
  # `(localtime)[5,4,3]` three values instead of `(progn 5 4)`), so
  # p-aref-deref answers with the selected VECTOR here and the collapse has to
  # be said explicitly — before #2004 this row passed by accident, on a
  # `(progn 0 2 4)` that evaluated to the last INDEX.  p-list-scalar is
  # identity on a non-vector, so a single-index slice is untouched.
  return $self->_list_slice_in_context_form($form, $node_id)
    if $is_list_subscript && !$self->lvalue_context && defined $node_id;
  return $form;
}

# THE VALUE OF A LIST SLICE IN ITS CONTEXT -- the slice context rule
# (_slice_in_context_form's, which every array / hash slice asks) for the
# `(LIST)[I]` spelling, plus its one-index list rule.  ir-spec §3.2e / 3.2e2.
#   SCALAR   -> (p-list-scalar F): the LAST selected element (perl's comma
#               rule), never the count.
#   INHERIT  -> (p-slice-result F): a sub's tail / `return` value decides at
#               run time, as the array slice `@x[0,1]` already did -- the
#               list slice there handed its VECTOR to the caller's scalar
#               context, which counted it (#2766: `sub g { (@_)[0,1] }` gave 2).
#   LIST     -> F.
# ONE INDEX (a scalar subscript, not a `(vector ...)` index list) in a list
# or inherited context is (p-lslice-1 LIST I): an EMPTY list selects nothing
# (#3100: `my @x = (stat $missing)[7]` is empty), a non-empty one ONE value,
# on one emptiness test and no per-call vector (the multi-index form's empty
# arm is #2953's, in p-aref-deref).  Scalar context keeps the element read.
sub _list_slice_in_context_form {
  my ($self, $form, $node_id) = @_;
  my $ctx = $self->expr_o->get_node_context($node_id);
  return ['p-list-scalar', $form] if $ctx == SCALAR_CTX;
  my $idx = $form->[2];
  my $one_index = !(ref $idx eq 'ARRAY' && ($idx->[0] // '') eq 'vector');
  $form = ['p-lslice-1', @$form[1 .. $#$form]]
    if $one_index && $form->[0] eq 'p-aref-deref';
  return ['p-slice-result', $form] if $ctx == INHERIT_CTX;
  return $form;
}

# $ref->{k} → (p-gethash-deref ref k) / (p-gethash-deref-box …); multi-key
# $ref->{a,b} → (p-join |$;| (vector …)).
sub gen_hash_ref_access_form {
  my ($self, $node, $node_id, $kids) = @_;
  # The base is NOT an lvalue here — see gen_array_ref_access_form (#753).
  my $paren_scalar_base = $self->_is_paren_scalar_base($kids->[0]);
  # See gen_array_ref_access_form: `${ $h{k} }{b}` dereferences an element
  # place, so the element vivifies (#1241, _elem_container_form).
  my $ref = $paren_scalar_base
            ? $self->_gen_scalar_deref_base_form($kids->[0])
            : $self->_elem_container_form($kids->[0], q(%));
  my $key = $self->_subscript_form($kids->[1], 1);
  my $func = $self->_deref_elem_accessor('p-gethash-deref');
  return [$func, $ref, $key, $self->_strict_elem_marker($func, $kids)];
}

# The index/key operands of a slice node — children 1.. of $kids, each put in
# LIST context and lowered, in order (#387 family 17, s413: the loop the four
# slice emitters below each spelled).  The container (child 0) is lowered
# by the caller FIRST, as before.
sub _slice_index_forms {
  my ($self, $kids) = @_;
  my @forms;
  for my $i (1 .. $#$kids) {
    $self->expr_o->set_node_context($kids->[$i], LIST_CTX);
    push @forms, $self->gen_node_form($kids->[$i]);
  }
  return @forms;
}

# A slice whose CONTAINER is a scalar is a slice THROUGH A REFERENCE —
# `@$r[0,1]`, `@{$r}[1]`, `@$h{a,b}`, `@{$h}{a,b}` — and the reference has
# to be dereferenced before p-aslice/p-hslice index it.  The ELEMENT sibling
# has always done this (`$$r[1]` lowers to p-aref-deref, `$$h{k}` to
# p-gethash-deref); the slice emitters handed the raw box straight to the
# slice runtime, which then indexed the REFERENCE.  What that cost depends
# on how many box layers the ref carries, which is why it looked like it
# worked: `my $ao=[7,8,9]; @$ao[1]` is right, `my $r=\@named; @$r[0,1]` came
# back all-undef (SILENT WRONG) and every hash spelling DIED "Not a HASH
# reference" (probed vs perl 5.40.3, s426 — task #420's `"@$r[0,1]"` row).
# p-cast-@ / p-cast-% peel whichever layering is there and are the identity
# on a container that is already the aggregate.
#
# A bare Symbol/Magic naming the aggregate (`@a`, `%h`, `@-`, `@{name}`) IS
# the container; anything else in container position is a scalar value, and
# a scalar there can only be a reference.
# The BASE form of a slice's container, generated the way perl's
# vivification rule requires (task #720).  A slice is a SUBSCRIPTED
# dereference, and perl vivifies the base of one — in RVALUE position too:
# probed vs perl 5.40.3, `my @y = @{ $b{k} }[0,1]` leaves `$b{k}` an ARRAY
# ref while the BARE `@{ $b{k} }` leaves the key absent.  That is exactly the
# rule the `@` CAST emitter already applies to its own operand ("@ needs
# lvalue context so subscripts return boxes → p-cast-@ can autoviv"), and it
# is why the element sibling `@{ $hh{k} } = (5,6)` has always worked.
#
# The slice emitters generated their base in RVALUE context, so `$hh{k}`
# lowered to `p-gethash`, which for a MISSING key hands back a throwaway box;
# `p-cast-@` then autovivified into THAT box and every write through the
# slice went nowhere — silent wrong — while the hash spelling died outright
# in `p-cast-%`.  ONE helper, four callers (rule 11): a per-emitter bind
# would be the same three lines copied four times.
#
# A BARE aggregate container (`@a[0,1]`, `@h{x,y}`) is unaffected: no
# element access is generated, so `_elem_accessor` is never consulted.
#
# Each emitter keeps its OWN base rule (they differ — the two kv sites swap
# the sigil of a bare container, and the hash site renders bare containers as
# text) and hands it over as a thunk; what is shared, and belongs in exactly
# one place, is the lvalue binding.
sub _slice_base_form {
  my ($self, $gen) = @_;
  my $saved = $self->lvalue_context;
  $self->lvalue_context(1);
  my $form = eval { $gen->() };
  my $err  = $@;
  $self->lvalue_context($saved);
  die $err if $err;
  return $form;
}

sub _slice_container_form {
  my ($self, $kid_id, $form, $cast) = @_;
  my $node = $self->expr_o->get_a_node($kid_id);
  my $r = ref $node;
  if ($r eq 'PPI::Token::Symbol' || $r eq 'PPI::Token::Magic') {
    return $form if ($node->content // '') =~ /^[\@\%]/;
  }
  return _cast_form($cast, $form);
}

# @a[i,j] → (p-aslice @a i j), context-wrapped.
sub gen_array_slice_form {
  my ($self, $node, $node_id, $kids) = @_;
  return undef unless @$kids;  # empty SLICE normalized: text twin printed a trailing space (task #78)
  my $arr = $self->_slice_container_form($kids->[0],
              $self->_slice_base_form(sub {                             # #720
                $self->_paren_deref_base_form($kids->[0], 1)
                  // $self->gen_node_form($kids->[0]) }), 'p-cast-@');
  return $self->_slice_in_context_form(['p-aslice', $arr, $self->_slice_index_forms($kids)], $node_id);
}

# @h{a,b} → (p-hslice %h a b), context-wrapped (bare Symbol @→% sigil rewrite).
sub gen_hash_slice_form {
  my ($self, $node, $node_id, $kids) = @_;
  return undef unless @$kids;  # empty SLICE normalized: text twin printed a trailing space (task #78)
  my $hash_node = $self->expr_o->get_a_node($kids->[0]);
  # A Magic token is a bare container too (#3615): PPI hands `@_{…}` / `@+{…}`
  # / `@!{…}` over as PPI::Token::Magic, so the slice of `%_` read the ARRAY
  # `@_` ("Not a HASH reference" -- Text::CSV_PP's `local %_; @_{@hdr} = @$row`
  # filter-by-name path).  The element emitter's predicate, word for word.
  my $is_bare = ref($hash_node) eq 'PPI::Token::Symbol'
             || ref($hash_node) eq 'PPI::Token::Magic';
  my $hash = $is_bare ? $self->gen_node($kids->[0])
                      : $self->_slice_base_form(sub {                   # #612, #720
                          $self->_paren_deref_base_form($kids->[0], 1)
                            // $self->gen_node_form($kids->[0]) });
  # ONE swap helper (rule 11): _swap_elem_sigil also knows the PIPE-QUOTED
  # spelling (|@Ｘ| → |%Ｘ|), which this local copy did not — a non-ASCII hash
  # slice handed p-hslice the ARRAY of the same name and died "Not a HASH
  # reference" (#418).  The `$is_bare` guard stays: on a nested access's
  # already-generated text the unanchored swap would rewrite an index.
  # _bare_container_sym IS that swap plus the two re-render cases (a compound
  # %SPECIAL_VARS name, and a foreign-qualified runtime global — task #700:
  # `@foo::SIG{…}` swapped to `foo::%SIG`, the symbol INHERITED from :pcl, so
  # the slice read and WROTE main's %SIG).
  $hash = $self->_bare_container_sym($hash_node, $hash, q(%), q(@)) if $is_bare;
  $hash = $self->_slice_container_form($kids->[0], $hash, 'p-cast-%');
  return $self->_slice_in_context_form(['p-hslice', $hash, $self->_slice_index_forms($kids)], $node_id);
}

# %h{a,b} → (p-kv-hslice %h a b), context-wrapped exactly like @h{a,b} (#1923):
# a kv-slice is a LIST, so in scalar context it is its LAST element — the value
# of the last key, `my $x = %h{'a','b'}` is 2 — and PCL answered the COUNT
# (4: two key/value pairs) because this was the one slice emitter that did not
# go through _slice_in_context_form.  perl's own rule for @h{…} and %h{…} is the
# same one, so the two emitters use the same helper (rule 11).
sub gen_kv_hash_slice_form {
  my ($self, $node, $node_id, $kids) = @_;
  return undef unless @$kids;  # empty SLICE normalized: text twin printed a trailing space (task #78)
  my $hash = $self->_slice_container_form($kids->[0],
               $self->_slice_base_form(sub {                            # #612, #720
                 $self->_paren_deref_base_form($kids->[0], 1)
                   // $self->gen_node_form($kids->[0]) }), 'p-cast-%');
  return $self->_slice_in_context_form(
           ['p-kv-hslice', $hash, $self->_slice_index_forms($kids)], $node_id);
}

# %a[i,j] → (p-kv-aslice @a i j)  (%→@ sigil rewrite; $ref base derefed).
# Context-wrapped like @a[i,j] — see gen_kv_hash_slice_form (#1923).
sub gen_kv_array_slice_form {
  my ($self, $node, $node_id, $kids) = @_;
  return undef unless @$kids;  # empty SLICE normalized: text twin printed a trailing space (task #78)
  # The sigil swap is _bare_container_sym's (rule 11, #418 + #700): it knows
  # the pipe-quoted spelling a non-ASCII name carries, and re-renders the two
  # names whose aggregate spelling is a FORM rather than a symbol.
  # #612: a parenthesised base is lowered structurally (the sigil swap is a
  # rewrite of a BARE container's NAME and has nothing to swap here).
  my $arr = $self->_slice_base_form(sub {                               # #720
    $self->_paren_deref_base_form($kids->[0], 1)                        # #612
    // $self->_bare_container_sym($self->expr_o->get_a_node($kids->[0]),
                                  $self->gen_node($kids->[0]), q(@), q(%)) });
  # `(unbox $r)` stood here — the shape-blind half of _slice_container_form's
  # rule, right for a single-boxed anon ref and one layer short of \@named.
  my $arr_form = $self->_slice_container_form($kids->[0], $arr, 'p-cast-@');
  return $self->_slice_in_context_form(
           ['p-kv-aslice', $arr_form, $self->_slice_index_forms($kids)], $node_id);
}

# --- E2 form variants: progn + the small I/O nodes --------------------------

# #611 — the SCALAR_CTX counterpart of the LIST_CTX push-down in
# gen_progn_form / gen_tree_val_form.  `annotate_contexts` gives a progn's
# children LIST_CTX unconditionally (`child_context`: "progn (comma operator)
# forces list context"), and a tree_val's children inherit the parent's
# context, so a scalar context that arrives AFTER annotation never reached
# them.  The one producer of such a context is `_gen_scalar_deref_base_form`,
# which forces the base of a postfix `->` scalar at emit time — so through a
# TRANSPARENT paren layer (`((0,$h))->{k}`) the inner group still lowered as a
# list and the arrow dereferenced a `(vector …)`.
#
# It is an EXPLICIT annotation that licenses the push-down, never the
# `get_node_context` default: an UNannotated node also reads SCALAR_CTX, and
# forcing scalar on those changed three unrelated corpus files (a `do{}` block
# under `x`, an `@{…}` cast operand, a `return` in an if-body).  Hence
# get_node_context_raw.
#
# Only the LAST child moves: the comma operator in scalar context yields its
# last element; the earlier ones are evaluated for their effects.
sub _scalar_ctx_pushdown {
  my ($self, $node_id) = @_;
  my $raw = $self->expr_o->get_node_context_raw($node_id);
  return defined($raw) && $raw == SCALAR_CTX;
}

# The comma's operand FORMS, in order (#5460) -- both comma emitters
# (gen_progn_form, gen_tree_val_form's multi-child arm) build them here.  A
# non-last operand of a comma in SCALAR context is VOID at a NESTED position
# (PExpr::_comma_operand_context), where the dynamic *wantarray* may be an
# enclosing binding's -- a call binds it around its own argument list -- so
# its void wrap is EXPLICIT: the sub-body regime's licence to skip it
# (wa_void_active: "the ambient is already :void") holds for a STATEMENT only.
sub _comma_operand_forms {
  my ($self, $kids, $ctx) = @_;
  my $env = $self->environment;
  my @forms;
  for my $i (0 .. $#$kids) {
    if ($i < $#$kids && $ctx == SCALAR_CTX && $env) {
      local $env->{wa_void_active} = 0;
      push @forms, $self->gen_node_form($kids->[$i]);
    } else {
      push @forms, $self->gen_node_form($kids->[$i]);
    }
  }
  return @forms;
}

# THE EMPTY LIST `()` AS A VALUE, in its context -- the ONE answer for both
# empty-list nodes (a comma list and a parenthesised list; rule 11).  LIST is
# the empty vector.  INHERIT is a VALUED tail whose reader's context is the
# dynamic *wantarray* (a sub's last statement, `do`/`eval`'s, a `?:` arm or a
# comma kid inside one): the value of a bare `return;` (Parser2::
# _empty_value_form, #2680), the empty list in list context and undef
# otherwise.  Raw NIL there was ONE undef element in a list literal or `push`
# (#5884: `sub f { $_[0] ? "y" : () }` gave `(f(0), "z")` two elements).
# Anything else (scalar, void) is undef: `(progn)`.
sub _empty_list_form {
  my ($ctx) = @_;
  return ['vector'] if $ctx == LIST_CTX;
  return ['p-return-empty'] if $ctx == INHERIT_CTX;
  return ['progn'];
}

# Comma/list expression.  AST-level classification (_node_is_definitely_scalar),
# no generated-text inspection.  EMPTY () declines: the
# text emitter's "(vector )" / "(progn )" carry a trailing space a form cannot
# reproduce.
sub gen_progn_form {
  my ($self, $node, $node_id, $kids) = @_;
  my $ctx = $self->expr_o->get_node_context($node_id);
  # Empty comma-list: _empty_list_form, as gen_tree_val_form's empty ().
  return _empty_list_form($ctx) unless @$kids;
  if ($ctx == 1) {  # LIST_CTX
    $self->expr_o->set_node_context($_, 1) for @$kids;
  }
  elsif ($self->_scalar_ctx_pushdown($node_id)) {
    $self->expr_o->set_node_context($kids->[-1], SCALAR_CTX);
  }
  elsif ($ctx == INHERIT_CTX) {
    # #5125: an INHERIT comma list is a VALUED tail (a sub, `do`, `eval`
    # block's last statement): its value is the LAST element in the context
    # the value is read in, so the last kid INHERITS *wantarray* -- the
    # `p-comma` below then evaluates it in the context it is read in
    # (`my $r = do { 1, <$h> }` read the whole file: annotate_contexts gives
    # every comma kid LIST).  A ONE-kid layer passes the context on
    # as well (the transparent layer of #611): `sub t { $_[0] and 3, 4 }` is
    # progn(and($_[0], (3, 4))), and the `and` kept the layer's LIST, so its
    # right operand was a vector in scalar context too (ARRAY(0x1)).
    $self->expr_o->set_node_context($kids->[-1], INHERIT_CTX);
  }
  elsif ($ctx == VOID_CTX) {
    # #5460: a VOID comma is a statement whose value nobody reads -- every
    # operand is VOID, the last one included (it was LIST).
    $self->expr_o->set_node_context($kids->[-1], VOID_CTX);
  }
  my @forms = $self->_comma_operand_forms($kids, $ctx);
  if ($ctx == 1) {
    my $all_scalar = 1;
    for my $kid_id (@$kids) {
      unless ($self->_node_is_definitely_scalar($kid_id)) { $all_scalar = 0; last }
    }
    # NB: a real CL (list …) call — 'list' is CLForm's RESERVED headless-list
    # head, so emit it as a headless list whose first atom is the symbol `list`.
    return $all_scalar ? ['vector', @forms]
                       : ['p-flatten-args', ['list', 'list', @forms]];
  }
  if (@forms > 1 && $ctx == INHERIT_CTX) {
    # A sub's LIST value is the FLATTENED list (#3402), built exactly as the
    # LIST_CTX branch above builds one: a kid that is not provably one scalar
    # (an array -- `@_` is a Magic token, not a Symbol --, a call, a nested
    # expression) spreads the whole value through p-flatten-args.  The old
    # shape put a p-flatten MARKER (or a call's vector) in as ONE element, and
    # once the value was passed on as ARGUMENTS it stayed one element: an
    # ARRAY(0x..), or a marker printed into eval'd code (Type::Utils
    # `as "S", where {...}` gave parent => [..]).
    my $all_scalar = 1;
    for my $kid_id (@$kids) {
      unless ($self->_node_is_definitely_scalar($kid_id)) { $all_scalar = 0; last }
    }
    # The LIST arm only where the caller asks for a list (`eq t`): a valued
    # tail called in VOID context reads :void, and its value is nobody's --
    # the progn arm, with no vector built (#5460; the arm used to take :void
    # for a list, every operand LIST).  A VOID comma (a statement) has no
    # value at all and is the progn below.
    # Each operand is emitted ONCE (#6883): the two arms written out held
    # every operand twice, 2^depth copies of a nested one.
    return ['p-comma', ($all_scalar ? ':scalars' : ':flatten'), @forms];
  }
  return ['progn', @forms];
}

# `cmd` / qx{cmd} / <<`TAG` — WANTARRAY-SENSITIVE (task #731): list context
# splits the captured output into $/ records.  Bound to the node's static
# context exactly as `<FH>` is, and for the same reason — a backtick is a PPI
# node type, not a funcall, so `%WANTARRAY_SENSITIVE` (which gen_funcall_form
# reads, and which carries the NAMED `readpipe` spelling) never sees it.
sub gen_backtick_form {
  my ($self, $node, $node_id, $kids) = @_;
  my $call = ['p-backtick', $self->gen_node_form($kids->[0])];
  # A backtick is a PPI NODE type, not a funcall, so it needs the `use open`
  # wrapper of its own — perldoc open lists qx// and `` beside open() (#1222).
  $call = $self->_wrap_default_layers('p-backtick', $call, $node);
  my $ctx  = defined $node_id
             ? $self->expr_o->get_node_context($node_id) : INHERIT_CTX;
  return $self->_wrap_wantarray_ctx_form($call, $ctx);
}

# <FH> / <$fh> / <> — wantarray-sensitive, context-bound like the text emitter.
sub gen_readline_form {
  my ($self, $node, $node_id, $kids) = @_;
  my $call;
  if (@$kids) {
    my $fh = $self->gen_node($kids->[0]);
    # The bareword test is UNICODE word-shape, not ASCII: `use utf8` source has
    # real bareword filehandles like `<Fʜ>` (perl's own t/uni/readline.t).  It
    # asks about the perl NAME, so it looks through the #418 pipe-quoting the
    # leaf emitter already applied — the quoted token IS the spelling the
    # runtime agrees on, so it is passed through unchanged.
    $call = ['p-readline', _bareword_fh_p($fh) ? "'" . $self->_fh_sym($fh) : $fh];
  } else {
    $call = ['p-readline'];
  }
  my $ctx = defined $node_id
            ? $self->expr_o->get_node_context($node_id) : INHERIT_CTX;
  return $self->_wrap_wantarray_ctx_form($call, $ctx);
}

# Filehandle marker for the print/say/printf family: :fh 'NAME / :fh $fh / :fh
# nil (a bare marker string, rendered verbatim inside the parent call form).
sub gen_filehandle_form {
  my ($self, $node, $node_id, $kids) = @_;
  if (@$kids) {
    my $fh = $self->gen_node($kids->[0]);
    # Unicode word-shape, quoted spelling included — see gen_readline_form.
    return _bareword_fh_p($fh) ? ":fh '" . $self->_fh_sym($fh) : ":fh $fh";
  }
  return ':fh nil';
}

# Is TOKEN a bareword filehandle NAME, as opposed to `$fh` / an expression?
# TOKEN is already-emitted text, so the question is asked of the perl name
# underneath the #418 pipe-quoting a non-ASCII name carries (Pl::CLForm
# spells it; this only reads it back).  The shape is perl's own \w+ under
# `use utf8` — `<Fʜ>` in perl's t/uni/readline.t is a real bareword handle.
# A BAREWORD FILEHANDLE NAME, qualified or not (task #452).  The name is
# QUOTED into the call — `(p-readline (quote FH))`, `:fh (quote FH)` — because
# a handle is a name the runtime looks up, not a variable to read; anything
# else (a lexical `$fh`, an expression) is passed through as the form it is.
#
# THE `::` HALF WAS MISSING, and it cost a whole file each time: `main::FH2`
# failed this test, so `<main::FH2>` emitted `(p-readline main::FH2)` — a BARE
# CL symbol — and died at LOAD with "The variable FH2 is unbound".  The same
# predicate serves the print/say/printf `:fh` marker, so `print main::FH5 "x"`
# died the same way.  `readline(main::FH3)` was always right, because the
# BUILTIN path quotes the name itself: one spelling of one thing, answered
# three different ways by two predicates and a builtin.
#
# UNICODE word-shape, not ASCII: `use utf8` source has real bareword handles
# (perl's own t/uni/readline.t).  It asks about the perl NAME, so it looks
# through the #418 pipe-quoting the leaf emitter already applied.
# A LEADING `::` is main (task #4844): `print ::H`, `<::H>` -- _fh_sym spells it.
sub _bareword_fh_p {
  my ($tok) = @_;
  return Pl::CLForm::cl_unquote($tok) =~ /^(?:::)?[^\W\d]\w*(?:::[^\W\d]\w*)*$/ ? 1 : 0;
}

# The handle NAME a DUP open's SOURCE slot spells — as the quoted CL symbol
# every other bareword-handle site emits — or undef when this open's third
# argument is not one (task #594; see the call site for the mode gate).
#
# A DECLARED SUB IN THAT SLOT IS CALLED, probed 5.40.3: `sub SRC {"STDERR"}
# open(my $d, ">&", SRC)` dups STDERR, and it wins even when a handle of that
# name is open; any other word is the handle (Pl::Bareword's slot `dup').
sub _dup_source_handle {
  my ($self, $mode_id, $src_id) = @_;
  my $mode = $self->expr_o->get_a_node($mode_id);
  return undef unless ref($mode) && $mode->isa('PPI::Token::Quote')
                   && $mode->can('string');
  my $text = eval { $mode->string };
  return undef unless defined $text && index($text, '&') >= 0;
  my $word = $self->_bareword_arg_word($src_id);
  return undef unless $word;
  my $name = $word->content // '';
  return undef if $name eq '';
  return undef if $self->expr_o->word_kind($word, 'dup') eq 'call';
  return "'" . $self->_fh_sym($name);
}

# A bareword ARGUMENT node: a plain Word, or the one-child `funcall` wrapper
# the bareword classifier builds for a name it cannot place — the same two
# shapes the readline/select arm accepts, and for the same reason (whether a
# bareword arrives wrapped depends on what else the file declares).
sub _bareword_arg_word {
  my ($self, $id) = @_;
  my $n = $self->expr_o->get_a_node($id);
  return $n if ref($n) eq 'PPI::Token::Word';
  return undef unless $self->expr_o->is_internal_node_type($n)
                   && ($n->{type} // '') eq 'funcall';
  my $kids = $self->expr_o->get_node_children($id);
  return undef if @$kids != 1;
  my $w = $self->expr_o->get_a_node($kids->[0]);
  return ref($w) eq 'PPI::Token::Word' ? $w : undef;
}

# THE handle-NAME emitter (task #491).  Every site that turns a bareword
# filehandle NAME into a CL symbol goes through here, because a package-
# QUALIFIED name has two requirements an unqualified one does not:
#
#   (1) it must be READABLE — `(p-open Foo::H1 …)` is a read error, and the
#       error kills the WHOLE file, when no `package Foo` in the source made
#       the CL package exist.  A qualified CALL already registers its package
#       so the pre-pass emits `(pcl:p-defpackage :Foo)` at the top; a handle
#       name is the same fact about the same document, so it registers the
#       same way rather than growing a second mechanism (rule 11).
#   (2) it must KEEP its package.  `%p-fh-arg` re-interns an UNQUOTED bareword
#       symbol's name in the current package (that is how `open FH` and
#       `print FH` meet), which silently re-homes `P::FH2` opened from main
#       into main — so the `<P::FH2>` read, which quotes and keeps package P,
#       found nothing and returned empty.  A QUOTED designator falls through
#       `%p-fh-arg` untouched, so the reader's package choice survives.
#
# The name is CANONICALISED first (Pl::Environment::canon_filehandle_name), so
# the two spellings of one handle emit ONE symbol instead of two that have to
# find each other through %p-resolve-fh's by-name fallback: `open(main::FH,…)`
# and `print FH "x"` both emit `FH`.
#
# Unqualified names keep their unquoted spelling: byte-identical emission for
# every handle in every corpus, and `%p-fh-arg`'s re-intern is the identity
# there (the reader interned the same symbol in the same package).
sub _fh_sym {
  my ($self, $name) = @_;
  my $perl = Pl::CLForm::cl_unquote($name);
  # A PARTLY-quoted token (`|ＦＯＯ|::x`) is a CL SPELLING the caller already
  # built; naming it again would name a different symbol (CLForm's _already_cl
  # note).  cl_unquote only unwraps a WHOLE `|…|`, so "a pipe survived it" is
  # exactly that case.
  return $name if $perl eq $name && index($name, '|') >= 0;
  # A LEADING `::` names main (task #4844, perl's gv.c; the runtime's
  # %p-split-symbolic-name reads it the same way): `<::H>`, `readline(::H)`,
  # `close ::H` in any package are main's H.  As `::H` the reader took it for
  # a KEYWORD, and %p-fh-arg re-homed it in the CURRENT package.
  $perl = "main$perl" if $perl =~ /\A::[^\W\d]/;
  # AFTER A RUN-TIME `package X;` the reader is still the section's package
  # (#4085: `eval "package Foo; print OUT 'a'"`, `if (…) { package Foo; print
  # OUT … }`), so an unqualified symbol would be interned in the READER's
  # package -- main's OUT, not Foo::OUT.  Name the handle's perl package and
  # spell it as the reader must read it; outside such a region the reader IS
  # the current package and nothing below changes.
  my $env = $self->environment;
  my $here = $env ? ($env->current_package // 'main') : 'main';
  my $reader = $env ? ($env->reader_package // $here) : $here;
  if ($reader ne $here) {
    my ($pkg, $short) = $perl =~ /\A(.+)::([^:]+)\z/ ? ($1, $2)
                      : (Pl::Environment::fh_forced_main_name($perl) ? 'main' : $here,
                         $perl);
    return cl_sym($short) if $pkg eq $reader
                          || ($pkg eq 'main' && Pl::Environment::fh_forced_main_name($short));
    return Pl::CLForm::cl_whole_sym("${pkg}::${short}")
      if Pl::Environment::fh_forced_main_name($short);
    return $self->_fh_qualified_sym($pkg, $short);
  }
  else {
    # `main::FH` written in ANOTHER package is main's FH (task #4844), not the
    # current package's: the registry's canonical name collapses the qualifier
    # (it keys handles by spelling, not by glob), so the emitted symbol keeps
    # it -- `main::FH` reads as main's own symbol.  A forced-main name is main's
    # unqualified too, and canonicalises as before.
    my $main_q = $perl =~ /\Amain::([^:]+)\z/ && $here ne 'main'
              && !Pl::Environment::fh_forced_main_name($1);
    $perl = $env->canon_filehandle_name($perl) if $env && !$main_q;
  }
  if ($perl =~ /\A(.+)::([^:]+)\z/) {
    my ($pkg, $short) = ($1, $2);
    # `Foo::STDOUT` is NOT `STDOUT` (perl: it writes nothing and returns undef,
    # probed).  A CL symbol `|Foo|::|stdout|` would be, because %p-resolve-fh
    # falls back to find-symbol on the SHORT name in :pcl — which is where
    # exactly these eight handles live.  Spelling the whole perl name as ONE
    # pipe-quoted symbol keeps it out of that fallback and needs no package.
    return Pl::CLForm::cl_whole_sym($perl)
      if $pkg ne 'main' && Pl::Environment::fh_forced_main_name($short);
    return $self->_fh_qualified_sym($pkg, $short);
  }
  return cl_sym($perl);
}

# The CL spelling of handle $short of package $pkg, each half through its own
# rule: a MULTI-segment package (`Template::Perl`) is
# `|Template::Perl|::PERLOUT`, never a bare `Template::Perl::PERLOUT` (a
# reader error, "too many colons", that kills the whole file: #7001).
sub _fh_qualified_sym {
  my ($self, $pkg, $short) = @_;
  my $env = $self->environment;
  $env->add_referenced_package($pkg) if $env && $pkg ne 'main';
  return cl_pkg($pkg) . '::' . cl_sym($short);
}

# The designator for a slot the RUNTIME quotes itself (`%p-fh-arg`: open,
# close, eof, binmode, fileno, seek, tell …).  Sites that quote the name
# themselves (`<FH>`, the print `:fh` marker) call _fh_sym directly.
sub _fh_designator {
  my ($self, $name) = @_;
  my $sym = $self->_fh_sym($name);
  # The CANONICAL spelling decides, not the one written: `main::FH` canonicalises
  # to `FH` and must then emit exactly what a written `FH` emits.
  return Pl::CLForm::cl_unquote($sym) =~ /::/ ? "'$sym" : $sym;
}

# *glob{SLOT} → (p-glob-slot glob "SLOT") or computed (p-glob-slot glob EXPR).
sub gen_glob_slot_form {
  my ($self, $node, $node_id, $kids) = @_;
  my $glob = $self->gen_node_form($kids->[0]);
  if ($node->{slot_is_expr}) {
    return ['p-glob-slot', $glob, $self->gen_node_form($kids->[1])];
  }
  my $slot_name = uc($node->{slot_name} // 'SCALAR');
  return ['p-glob-slot', $glob, "\"$slot_name\""];
}






# #2030: an AGGREGATE LEAF -- a bare `@a` / `%h` (a Symbol, or a Magic token:
# `@_`, `%+`) or a cast of one (`@$r`, `@{EXPR}`, `%$h`, `%{EXPR}`) -- read
# where perl reads a SCALAR is its COUNT, `(p-scalar FORM)`: a core
# builtin's `$` slot (`sprintf(@arr)` formats with "2", `join(@s, …)`
# joins with the count), the bound operand of a match, and a hash element's
# KEY (`$h{@_}`, #5888 -- _hash_key_form).  The CONTEXT was
# already annotated (#2004); the leaf's emission ignored it, and the builtin
# received the vector.  Not a generic leaf rule: a `\@` reference slot (push,
# splice) inherits and must keep the container, and every consumer that
# counts by itself (`$n = @a`, `@a + 0`, `if (@a)`) keeps its own form -- the
# callers ask for a `$` slot.  Any other node: FORM unchanged.
# THE LEFT OPERAND OF `||` `//` `&&` `or` `and` IS ONE SCALAR (#5757; perlop:
# the left side is evaluated in boolean = scalar context and only the RIGHT
# operand inherits the operator's context -- child_context annotates exactly
# that).  When the left side decides (true for `||` / `//` / `or`, false for
# `&&` / `and`) it IS the operator's value, so where that value may be read
# as a LIST (the operator's own context LIST, or INHERIT: a valued tail) its
# SCALAR value is handed on: an aggregate is its COUNT (the one aggregate-leaf
# rule) and a list-valued builtin -- keys, values, grep, map ...
# (_child_is_list_expr) -- is read through `scalar`.  `my @k = (keys %h || 9)`
# is (2), `(grep {...} LIST) // 0` the count.  In a SCALAR or VOID context
# nothing is added: a scalar consumer reads the value as a scalar itself.  A
# sub call carries its own scalar bind, but a sub that returns the EMPTY list
# in scalar context has the value undef -- ONE value -- and only a FALSE left
# side is handed on (`&&` / `and`): `(k => (f() && 9), ...)` keeps its slot.
sub _short_circuit_left_form {
  my ($self, $kid, $form, $node_id, $op) = @_;
  my $ctx = defined $node_id ? $self->expr_o->get_node_context_raw($node_id) : undef;
  return $form if !defined $ctx || ($ctx != LIST_CTX && $ctx != INHERIT_CTX);
  my $counted = $self->_aggregate_leaf_count_form($kid, $form);
  return $counted if $counted ne $form;
  return ['p-scalar', $form] if $self->_child_is_list_expr($kid);
  return ['p-scalar', $form]
    if ($op eq '&&' || $op eq 'and')
    && ref $form eq 'ARRAY' && ($form->[0] // '') eq 'p-scalar-ctx';
  return $form;
}

sub _aggregate_leaf_count_form {
  my ($self, $node_id, $form) = @_;
  my $node = $self->expr_o->get_a_node($node_id);
  my $r = ref $node;
  my $leaf = ($r eq 'PPI::Token::Symbol' || $r eq 'PPI::Token::Magic')
           ? (($node->content() // '') =~ /^[\@%]/ ? 1 : 0) : 0;
  if (!$leaf && $self->expr_o->is_internal_node_type($node) && $node->{type} eq 'prefix_op') {
    my $kids = $self->expr_o->get_node_children($node_id);
    my $cast = @$kids ? $self->expr_o->get_a_node($kids->[0]) : undef;
    $leaf = (ref($cast) eq 'PPI::Token::Cast' && $cast->content() =~ /^[\@%]$/) ? 1 : 0;
  }
  return $leaf ? ['p-scalar', $form] : $form;
}

# Returns true only when a node is PROVABLY a single scalar (a number/string
# literal or a $-sigiled scalar/element).  Used to decide whether a list literal
# needs runtime flattening: a false answer just means "flatten to be safe"
# (always correct, slightly slower), so this must NEVER return true for anything
# that could yield a list at runtime.
sub _node_is_definitely_scalar {
  my ($self, $node_id) = @_;
  my $node = $self->expr_o->get_a_node($node_id);
  # Internal (non-leaf) nodes can produce lists (ranges, calls, nested (...),
  # ternaries, …) — treat them all as "not provably scalar".
  return 0 if $self->expr_o->is_internal_node_type($node);
  my $ref = ref($node);
  return 1 if $ref eq 'PPI::Token::Number'
           || $ref =~ /^PPI::Token::Quote\b/;       # 'str', "str"
  if ($ref eq 'PPI::Token::Symbol' || $ref eq 'PPI::Token::Magic') {
    return substr($node->content() // '', 0, 1) eq '$';  # $x, $a[0], $h{k}, $_
  }
  return 0;
}

# Returns true if a node (by ID) is a known list-returning expression.
# Used by gen_tree_val_form to decide whether to wrap in (vector ...) or not.
# Checks the AST structure — no string-matching on generated code.
sub _child_is_list_expr {
  my ($self, $node_id) = @_;
  my $node = $self->expr_o->get_a_node($node_id);

  # Array variable: @arr, @_  — already a vector
  if (ref($node) && $node->can('content')) {
    my $content = $node->content() // '';
    return 1 if $content =~ /^@/;
  }

  # Only internal (non-leaf) nodes below this point
  return 0 unless $self->expr_o->is_internal_node_type($node);

  my $type = $node->{type} // '';
  my $kids = $self->expr_o->get_node_children($node_id);

  # funcall: map, grep, sort, split, reverse, keys, values, each, etc.
  if ($type eq 'funcall' && @$kids >= 1) {
    my $func_node = $self->expr_o->get_a_node($kids->[0]);
    if (ref($func_node) && $func_node->can('content')) {
      my $fname = lc($func_node->content() // '');
      return 1 if $fname =~ /^(?:map|grep|sort|split|reverse|keys|values|each|unpack|readdir|localtime|caller|stat|lstat|getpwent|getgrent|getpwnam|getpwuid|getgrgid|getgrnam)$/;
    }
  }

  # tree_val (parenthesized expr): list if multiple children, or if single
  # child is itself list-returning.
  if ($type eq 'tree_val') {
    return 1 if @$kids > 1;
    return $self->_child_is_list_expr($kids->[0]) if @$kids == 1;
  }

  return 0;
}

# Returns true if the node is a list-generating expression for \(LIST) purposes:
# arrays, ranges, list-context functions (same as _child_is_list_expr but also
# covers the range operator .. since \(1..3) must spread into N scalar refs).
#
# MODE picks which of two nearly-identical questions is being asked, and they
# differ on exactly ONE shape — a hash:
#   default    "does this already EVALUATE to a vector, so a paren around it
#              needs no (vector …) wrapper?"  A hash evaluates to a hash-table,
#              which is NOT a vector: `(%h)` must keep its wrapper, and `(%h) =
#              LIST` must stay a LIST assignment (op/inc.t's chained
#              `my (%orig) = my (%inc) = …` breaks otherwise).
#   'spread'   "does `\(X)` distribute over more than one element?"  A hash
#              spreads into its 2N key/value scalars, so `\(%h)` is 2N scalar
#              refs and not one `\%h` (perl, probed).
# One function so the shared part cannot drift; the trailing-character test is
# what separates the VARIABLE `%h` / `%$r` / `%{…}` from the MODULUS operator,
# whose token content is exactly "%".
sub _is_list_node_for_refgen {
  my ($self, $node_id, $mode) = @_;
  return 1 if $self->_child_is_list_expr($node_id);
  my $node = $self->expr_o->get_a_node($node_id);
  if (($mode // '') eq 'spread' && ref($node) && $node->can('content')) {
    return 1 if ($node->content() // '') =~ /^\%[\w\$\{:]/;
  }
  return 1 if $self->_is_refgen_spread_node($node_id);
  return 0;
}

# True when applying `\` to this TERM yields ONE REF PER ELEMENT — perl's
# "a reference to a LIST of lvalues is a list of references" rule.  Exactly two
# shapes answer yes, and they are the whole set (probed against perl 5.40.3):
#   - the range operator, `\(1..3)` == (\1,\2,\3);
#   - a SLICE, which IS a list of lvalues: `\@A[0,1]` == (\$A[0], \$A[1]) and
#     likewise for `@h{…}` and the kv spellings `%h{…}` / `%a[…]` (#892).
# An array or hash VARIABLE is deliberately NOT here.  perlref's special case
# spreads `\(@foo)` only when the parenthesized list is exactly that one
# aggregate — `\@foo` and `\(@A, $x)` are ONE array ref plus one scalar ref
# (probed: `\(@A,$B[0])` is (ARRAY, SCALAR), `\(@A,@B)` is (ARRAY, ARRAY)) —
# so the whole-aggregate spread stays where it is, in the single-child arm of
# _is_list_node_for_refgen, and never reaches the multi-term walk.
# The GROUP NUMBER when FLAT is an emitted CAPTURE READ, else undef (#873).
# There are exactly two spellings and gen_symbol_form is the only source of
# either: $1..$20 are runtime defvars and go out as the bare symbol `$N`, while
# $21 and up have no defvar and go out as `(p-high-capture N)` (task #851).
# Reading a capture is fine everywhere; perl makes the VARIABLE read-only, so
# only a WRITE dies — hence the three write slots that ask this, and nothing on
# the read path.  Takes the FLAT text because the two call sites already have
# it (the `=` lowering's own $left_flat), and because that is how the sigil
# dispatch beside it reads its operand.
sub _capture_read_group {
  my ($self, $flat) = @_;
  return undef unless defined $flat && !ref $flat;
  return $1 if $flat =~ /^\$([1-9][0-9]*)\z/;
  return $1 if $flat =~ /^\(p-high-capture ([0-9]+)\)\z/;
  return undef;
}

my %REFGEN_SPREAD_TYPE =
  map { $_ => 1 } qw(slice_a_acc slice_h_acc kv_slice_h_acc kv_slice_a_acc);

sub _is_refgen_spread_node {
  my ($self, $node_id) = @_;
  return 0 unless defined $node_id;
  my $node = $self->expr_o->get_a_node($node_id);
  # Range operator .. — binary op stored as PPI::Token::Operator with children
  return 1 if ref($node) eq 'PPI::Token::Operator'
              && ($node->content() // '') eq '..';
  return 0 unless $self->expr_o->is_internal_node_type($node);
  return $REFGEN_SPREAD_TYPE{ $node->{type} // '' } ? 1 : 0;
}

# True when NODE_ID is `\( … )` — a refgen whose operand is a PARENTHESIZED
# list.  Only the assignment lowering cares: as an rvalue `\($x)` really is
# `\$x` (one ref either way, which is why gen_prefix_op_form collapses it),
# but as an LVALUE the parens are what make it a LIST assignment — perl's
# `\($x) = @_` aliases $x to $_[0], while `\$x = @_` is scalar context and
# dies "not a SCALAR reference".  The multi-element spelling keeps its
# list-ness on its own (it emits a (vector …)); this is the one-element case.
sub _is_backslash_paren_lvalue {
  my ($self, $node_id) = @_;
  return 0 unless defined $node_id;
  my $kids = $self->expr_o->get_node_children($node_id);
  return 0 unless $kids && @$kids == 2;
  my $op_node = $self->expr_o->get_a_node($kids->[0]);
  return 0 unless ref($op_node) && $op_node->can('content')
                  && ($op_node->content() // '') eq '\\';
  return $self->expr_o->node_tree->get_metadata($kids->[1], 'backslash_paren_list')
           ? 1 : 0;
}

# The target form inside a `\(LIST)` lvalue, or undef when LEFT is not one.
# `\(…)` in a non-single-scalar, non-multi-term spelling emits
# `(p-refgen-list X)` — wrapped in `(p-list-scalar …)` in scalar/void context,
# which a statement-level assignment always is.  Sibling of
# _is_backslash_paren_lvalue: that one answers "is the one-element scalar
# spelling a list assignment", this one hands back X so the `=` lowering can
# decide whether X is an lvalue at all (task #332).
sub _refgen_list_place_target {
  my ($form) = @_;
  return undef unless ref $form eq 'ARRAY' && @$form == 2 && !ref $form->[0];
  $form = $form->[1] if $form->[0] eq 'p-list-scalar';
  return undef unless ref $form eq 'ARRAY' && @$form == 2 && !ref $form->[0]
                   && $form->[0] eq 'p-refgen-list';
  return $form->[1];
}

# Form twin of _gen_backslash_multi_term (E2): same parts walk, same counter
# id, same token stream — but a CLForm, so the range-mix multi-term no longer
# declines to the text path.  Layout is the printer's (flat under to_flat,
# depth-indented under to_string), not the text twin's hand-rolled multiline
# let — the one deliberate byte change of the conversion.
# `\TERM` for ONE term of a refgen: the term generated in LVALUE context, so an
# element (`$a[0]`, `$_[0]`, `$h{k}`, `$r->[0]`) yields its own live box and a
# magic lvalue (substr / pos / vec / ...) its write-through cell -- the
# unparenthesised `\ELEM`'s rule, shared by the one-element `\(ELEM)` (#3862)
# and each element of `\(E1, E2, ...)` (#4086).  The caller owns the context.
sub _backslash_lvalue_form {
  my ($self, $id) = @_;
  # `\scalar($x)` is `\$x`: scalar() returns the operand's SV (#4685), the
  # rule the argument slots ask (_scalar_noop_operand); `\scalar($h{z})`
  # creates the element as `\$h{z}` does (probed 5.40.3).
  $id = $self->_scalar_noop_operand($id);
  my $saved_lv = $self->lvalue_context;
  $self->lvalue_context(1);
  my $form = $self->gen_node_form($id);
  $self->lvalue_context($saved_lv);
  my $sh = (ref($form) eq 'ARRAY' && !ref($form->[0])) ? $form->[0] : '';
  return [$MAGIC_LVALUE_BASE{$sh} . '-ref', @$form[1 .. $#$form]]
    if $MAGIC_LVALUE_BASE{$sh};
  return _backslash_of($form);
}

# The argument of a REFERENCE prototype slot is `\ARG`, built by the code
# `\EXPR` itself uses, for any argument whose sigil the slot TYPE names (`\$`,
# `\@`, `\%`, `\&`, `\*`, or a set `\[$@%]`).  A scalar slot takes every scalar
# PLACE: a variable, an element, `$$r`, `${"name"}`, `my $x`, a ternary of
# them (#6982; only a plain `$x` was right, the rest passed the VALUE).  A
# `&`-mention is the SUB SLOT (#1681).  Undef = the slot is no reference slot,
# or the argument is not of its kind (a compile error in perl): the caller
# passes the argument as an ordinary one.
sub _ref_slot_form {
  my ($self, $type, $kid) = @_;
  my ($set) = ($type // '') =~ /\A\\(?:\[(.*)\]|.)\z/s or return undef;
  $set //= substr($type, 1);
  if (index($set, '&') >= 0) {
    my $amp_ref = $self->_backslash_amp_ref_form($kid);
    return $amp_ref if defined $amp_ref;
  }
  my $sigil = $self->_place_sigil($kid);
  return undef if $sigil eq '&' || index($set, $sigil) < 0;
  return $self->_backslash_lvalue_form($kid);
}

# The sigil of the place node ID names: a variable's own, a dereference's cast,
# a declaration's variable; `$` for every other term (an element, a value).
sub _place_sigil {
  my ($self, $id) = @_;
  my $xo   = $self->expr_o;
  my $n    = $xo->get_a_node($id);
  my $kids = $xo->get_node_children($id) || [];
  return $n->content =~ /\A([\$\@%&*])/ ? $1 : '$'
    if !@$kids && (ref($n) eq 'PPI::Token::Symbol' || ref($n) eq 'PPI::Token::Magic');
  return '$' unless $xo->is_internal_node_type($n) && @$kids;
  my $type = $n->{type} // '';
  return $self->_place_sigil($kids->[0]) if $type eq 'tree_val' && @$kids == 1;
  my $head = $xo->get_a_node($kids->[0]);
  return $head->content =~ /\A([\$\@%&*])\z/ ? $1 : '$'
    if $type eq 'prefix_op' && ref($head) eq 'PPI::Token::Cast';
  return $self->_place_sigil($kids->[1])
    if $type eq 'funcall' && @$kids == 2 && ref($head) eq 'PPI::Token::Word'
       && $head->content =~ /\A(?:my|our|state|local)\z/;
  return '$';
}

sub _gen_backslash_multi_term_form {
  my ($self, $tv_kids) = @_;
  my $id = $g_refgen_count++;

  my @parts;  # each is ['single', FORM] or ['spread', FORM]
  for my $kid_id (@$tv_kids) {
    # A term that spreads: a range, and — since #892 — a SLICE.  `\($A[0],
    # @A[1,2])` is THREE scalar refs in perl, not two; the slice term was
    # taking the 'single' arm and collapsing to its last element.
    if ($self->_is_refgen_spread_node($kid_id)) {
      my $saved = $self->expr_o->get_node_context($kid_id);
      $self->expr_o->set_node_context($kid_id, LIST_CTX);
      my $kid_form = $self->place_form($self->_place_of($kid_id), 'item');
      $self->expr_o->set_node_context($kid_id, $saved);
      push @parts, ['spread', ['p-refgen-list', $kid_form]];
    } else {
      # An `&`-mention element is a CODE ref, not a call: `\(&foo, $x)` is
      # (CODE, SCALAR) in perl and calls nothing.  Same helper as the bare
      # `\&foo` and the one-element `\(&foo)`.
      my $amp_ref = $self->_backslash_amp_ref_form($kid_id);
      # Every other element is referenced IN PLACE -- the one-element
      # `\(ELEM)`'s rule, per element (#4086): `\($a[0], $h{k})` is refs to
      # the two slots, and a value read here pointed both refs at copies.
      push @parts, ['single', $amp_ref // $self->_backslash_lvalue_form($kid_id)];
    }
  }

  my $has_spread = grep { $_->[0] eq 'spread' } @parts;
  if (!$has_spread) {
    return ['vector', map { $_->[1] } @parts];
  }

  my $result_var = "|--pcl-bsl-r$id--|";
  my @stmts;
  for my $part (@parts) {
    if ($part->[0] eq 'spread') {
      # `p-vector-append` and not CL's `loop` written out: `loop`'s body is a
      # language of its own and the worst thing to leave in the IR (#1175,
      # family 5).  The macro binds its source once and needs no iter var.
      push @stmts, ['p-vector-append', $result_var, $part->[1]];
    } else {
      push @stmts, ['vector-push-extend', $part->[1], $result_var];
    }
  }
  return ['let',
          ['list', ['list', $result_var,
                    ['make-array', '4', ':adjustable', 't', ':fill-pointer', '0']]],
          @stmts,
          $result_var];
}


# E2 form variant of gen_tree_val.  Mirrors the text emitter branch-for-branch.
# The one text inspection — `$child =~ /\(p-=~\s/` in the single-child
# list-context branch (a regex match already returns captures in list context,
# so it is NOT re-wrapped in (vector …)) — is reproduced BYTE-EXACTLY via
# to_flat($child): the E2 invariant guarantees to_flat(gen_node_form(x)) equals
# gen_node(x) (corpus-verified every step), so grepping the flat rendering is
# identical to the text emitter's grep of $child.  (A pure AST walk cannot be
# sound here: a nested inline_lambda embeds a pre-generated `body_cl` string
# that may itself contain (p-=~; to_flat sees it, an AST walk would not.
# Structuring regex emission is a separate roadmap item — until then this
# single grep is the faithful bridge.)  Empty () now emits (vector)/(progn)
# — the text twin's trailing space, normalized away (task #78 E2.final).
# Does $form's text hold a match, `(p-=~ ...)`, at any depth (a string that
# spells one counts)?  Read off the form, and remembered for every form asked
# about, so that the parenthesised level around it reads only what it adds:
# printing the whole child for the question at every level made nested parens
# quadratic (#7572).  The entry holds its form, so an address is never another
# form's.  A FORM REWRITTEN IN PLACE makes the answers stale, at any depth below
# the form asked about: Pl::CLForm::rewrite is the one way to do it, it counts,
# and the answers are dropped.  (A fingerprint of the form beside its answer sees
# only an edit of the form itself; to see one further down it has to walk the
# levels again, which is the cost this memory is there to avoid: #9181.)
sub _holds_match_op {
  my ($self, $form) = @_;
  if (($self->{_match_op_at} // -1) != $Pl::CLForm::REWRITES) {
    $self->{_match_op_at}   = $Pl::CLForm::REWRITES;
    $self->{_match_op_seen} = {};
  }
  my $seen = $self->{_match_op_seen};
  my $answer = 0;
  my @todo = ($form);
  while (@todo) {
    my $f = pop @todo;
    next if !defined $f;
    if (!ref $f || Pl::CLForm::is_raw($f)) {
      $answer = 1 if (ref $f ? $$f : $f) =~ /\(p-=~\s/;
    } elsif (Pl::CLForm::is_raw_wrap($f)) {
      push @todo, Pl::CLForm::raw($f->{open}), @{ $f->{body} };
    } elsif (my $s = $seen->{ Scalar::Util::refaddr($f) }) {
      $answer = $s->[1];
    } else {
      $answer = 1 if @$f > 1 && $f->[0] eq 'p-=~';
      push @todo, @$f;
    }
    last if $answer;
  }
  $seen->{ Scalar::Util::refaddr($form) } = [$form, $answer] if ref $form;
  return $answer;
}

sub gen_tree_val_form {
  my ($self, $node, $node_id, $kids) = @_;

  my $ctx = $self->expr_o->get_node_context($node_id);

  # Empty (): _empty_list_form -- (vector) in list context, the bare-return
  # value in an INHERIT tail (#5884), (progn) otherwise.
  return _empty_list_form($ctx) unless @$kids;

  if (scalar(@$kids) == 1) {
    # SCALAR_CTX joins the push-down (#611): a single-child paren layer is
    # TRANSPARENT and collapses to its child's form, so a scalar context that
    # arrives after annotate_contexts (the emit-time override in
    # _gen_scalar_deref_base_form) has to reach the child or the inner group
    # still lowers as a list.  One child IS the last child.
    if ($ctx == LIST_CTX || $ctx == INHERIT_CTX) {
      $self->expr_o->set_node_context($kids->[0], $ctx);
    }
    elsif ($self->_scalar_ctx_pushdown($node_id)) {
      $self->expr_o->set_node_context($kids->[0], SCALAR_CTX);
    }
    my $child_is_list = ($ctx == LIST_CTX) && $self->_is_list_node_for_refgen($kids->[0]);
    my $child = $self->gen_node_form($kids->[0]);
    if ($ctx == LIST_CTX) {
      if ($self->_holds_match_op($child)) {
        return Pl::CLForm::ctx_bind('t', $child);
      }
      return $child_is_list ? $child : ['vector', $child];
    }
    return $child;
  }

  # Multi-child = the comma operator; in scalar context its value is the LAST
  # element, evaluated in scalar context (#611, same rule as gen_progn_form).
  $self->expr_o->set_node_context($kids->[-1], SCALAR_CTX)
    if $self->_scalar_ctx_pushdown($node_id);
  my @forms = $self->_comma_operand_forms($kids, $ctx);
  if ($ctx == LIST_CTX) {
    return ['vector', @forms];
  }
  if (@forms > 1 && $ctx == INHERIT_CTX) {
    return ['p-comma', ':flatten', @forms];   # one copy of each operand (#6883)
  }
  return ['progn', @forms];
}




# E2 form variant of gen_glob.  No operand-text dispatch: the pattern is
# generated as a form and the negated-char-class detection runs on its FLAT
# text (== v1's $pattern_str bytes) exactly like gen_glob, so the same globs
# get the same filter.  The remove-if filter is built structurally (its
# to_flat is byte-identical to the text template).  wantarray wrap via the
# form variant.
sub gen_glob_form {
  my ($self, $node, $node_id, $kids) = @_;

  my ($pattern_flat, $call);
  if (@$kids == 1) {
    my $pf = $self->gen_node_form($kids->[0]);
    $pattern_flat = Pl::CLForm::to_flat($pf);
    $call = ['p-glob', $pf];
  } elsif (@$kids > 1) {
    # PExpr hands an interpolated pattern over as ONE string node (#1292,
    # s543w); pieces joined here with the binary p-. were the bug.
    die "PCL internal: a glob node holds " . scalar(@$kids)
      . " pattern parts; the pattern is one string node (#1292)\n";
  } else {
    $pattern_flat = '"*"';
    $call = ['p-glob'];
  }

  # Negated character class [!chars]/[^chars] in a LITERAL pattern: SBCL's
  # pathname wildcards can't negate, so glob a ?-simplified pattern and filter.
  my $negated_chars;
  if ($pattern_flat =~ /^"([^"]*)"$/) {
    my $pat = $1;
    if ($pat =~ /\[([!\^])([^\]]+)\]/) {
      $negated_chars = $2;
      (my $simple_pat = $pat) =~ s/\[[!\^][^\]]+\]/?/g;
      $call = ['p-glob', qq{"$simple_pat"}];
    }
  }

  my $ctx = defined $node_id
            ? $self->expr_o->get_node_context($node_id) : INHERIT_CTX;

  if (defined $negated_chars) {
    my $filter = ['remove-if',
                  ['lambda', ['list', '--f--'],
                   ['let', ['list', ['list', '--name--',
                                     ['file-namestring', ['pathname', '--f--']]]],
                    ['and', ['>', ['length', '--name--'], '0'],
                            ['find', ['char', '--name--', '0'],
                                     qq{"$negated_chars"}]]]],
                  $call];
    return $self->_wrap_wantarray_ctx_form($filter, $ctx);
  }

  return $self->_wrap_wantarray_ctx_form($call, $ctx);
}



# (gen_anon_sub_form deleted #303/s392: the `anon_sub` node type reached this
# seam ZERO times over both populations — 111 corpus transpiles and the 138-file
# Pl/t gate.  PExpr still MAKES anon_sub nodes; Parser2 lowers them before the
# expression seam is asked.  `anon_sub` deliberately STAYS in %NAMED_TYPE so an
# arriving node hits gen_internal_node_text's rule-12 die instead of being
# lowered as a binary operator named "anon_sub" — ruled s391.)

# E2 form variant: \&foo → #'name atom.  A lambda_form is the do{}/anon-sub
# lambda the parser's embed_block answered with (structural, or v1's text as
# one raw form).  A node with neither was built by an analysis-only parse
# (PExpr `analysis_only`) — such a tree never reaches emission (rule 12).
sub gen_func_ref_form {
  my ($self, $node, $node_id, $kids) = @_;
  return $node->{lambda_form} if $node->{lambda_form};
  die "PCL internal: analysis-only func_ref reached emission\n"
    if !defined $node->{func_name};
  return "#'" . $node->{func_name};
}

# ── A LARGE CONSTANT LITERAL IS DATA (task #6154 face 1; ir-spec §2.4c) ────
# A list literal that initialises an aggregate -- `my %h = (...)`, `@a =
# (...)`, `our`, a plain assignment, an anonymous `[...]` / `{...}` (so
# `use constant T => {...}` and `return {...}` too) -- compiles to ONE call
# whose argument count is the element count, and SBCL's compile of such a call
# grows quadratically: a 3,000-pair table read 0.55 s, a 30,000-pair one 50 s
# (s550c), and its text passed the 64k run-form cap long before that.  When
# EVERY leaf is a compile-time constant (a string or number literal, an
# escaped literal, undef) and the tree is large, the literal goes out as
# (p-const-tree (quote SPEC)): SPEC is the same constructor tree in a closed
# keyword vocabulary (:vec, :aref, :href, :esc, :undef) and the runtime
# builds a FRESH aggregate from it at each evaluation through the same
# constructors the compiled form calls.  Quoted data costs the compiler
# nothing (the same 30,000 pairs: 0.04 s), and the run-form gate does not
# count it (Pl::CLForm::quoted_weight).
#
# ONE mechanism for every spelling: it is applied to the FORM a consumer
# builds, at the consumers that copy their list into a new aggregate (the
# hash / array assignments and the two anonymous constructors); a constructor
# nested in a larger literal is taken into the outer tree.  NOT applied to a
# list a consumer may alias -- a `foreach` list's literals are read-only
# (%p-ro-literal-list-form) -- nor to a call's arguments.
# Below the threshold the emission is unchanged, which keeps every ordinary
# program's text as it was; tests lower it with `local`.
our $CONST_TREE_MIN_CHARS = 16_000;

my $CONST_NUM_RX = qr/\A(?:[-+]?(?:\d+\.?\d*|\.\d+)(?:[eEdD][-+]?\d+)?|#[xXoObB][-+]?[0-9a-fA-F]+)\z/;
my $CONST_STR_RX = qr/\A"(?:[^"\\]|\\.)*"\z/s;

# (SPEC, WEIGHT) for a constant constructor tree, or () when FORM is not one.
# WEIGHT is the leaves' text length plus a little per node -- the same measure
# the run-form cap reads, so the threshold means what the cap means.
sub _const_tree_spec {
  my ($f) = @_;
  no warnings 'recursion';
  if (!ref $f) {
    return ($f, length($f) + 1) if $f =~ $CONST_STR_RX || $f =~ $CONST_NUM_RX;
    return ();
  }
  return () if ref $f ne 'ARRAY' || !@$f;
  my ($head, @args) = @$f;
  return () if ref $head;
  my $tag;
  if ($head eq 'vector') { $tag = ':vec' }
  elsif ($head eq 'make-p-box' && @args == 1 && ref $args[0] eq 'ARRAY') {
    my ($h2, @a2) = @{ $args[0] };
    if    ($h2 eq 'p-array-init') { $tag = ':aref'; @args = @a2 }
    elsif ($h2 eq 'p-hash')       { $tag = ':href'; @args = @a2 }
    elsif ($h2 eq 'make-array' && "@a2" eq '0 :adjustable t :fill-pointer 0') {
      return ([':aref'], 8);
    }
    else { return () }
  }
  elsif ($head eq 'p-esc' && @args == 1 && !ref $args[0] && $args[0] =~ $CONST_STR_RX) {
    return ([':esc', $args[0]], length($args[0]) + 8);
  }
  elsif ($head eq 'p-undef' && !@args) { return ([':undef'], 8) }
  elsif ($head eq 'p-const-tree' && @args == 1 && ref $args[0] eq 'ARRAY'
         && $args[0][0] eq 'quote') {
    # A nested literal already made data on its own: take its SPEC in.
    my $spec = $args[0][1];
    return ($spec, length(Pl::CLForm::to_flat($spec)));
  }
  else { return () }
  my ($w, @kids) = (8);
  for my $a (@args) {
    my ($s, $kw) = _const_tree_spec($a);
    return () if !defined $kw;
    push @kids, $s;
    $w += $kw;
  }
  return ([$tag, @kids], $w);
}

# FORM, or its data spelling when it is a large constant constructor tree.
sub _const_tree_form {
  my ($f) = @_;
  return $f if ref $f ne 'ARRAY'
    || !($f->[0] eq 'vector' || $f->[0] eq 'make-p-box');
  # The walk stops at the first leaf that is not a constant, so a literal
  # holding a variable or a call costs one step; a constant one nested in a
  # larger literal is walked again by the outer (depth is the cost factor).
  my ($spec, $w) = _const_tree_spec($f);
  return $f if !defined $w || $w < $CONST_TREE_MIN_CHARS;
  return ['p-const-tree', ['quote', $spec]];
}

# E2 form variant of gen_array_init: [ … ] → (make-p-box (p-array-init …)).
# Same list-context + tail_position handling as the text emitter (run once).
sub gen_array_init_form {
  my ($self, $node, $node_id, $kids) = @_;
  my $saved_tail = $self->environment ? $self->environment->tail_position : 0;
  $self->environment->tail_position(0) if $self->environment && $saved_tail;
  my @elements;
  for my $kid_id (@$kids) {
    my $saved_ctx = $self->expr_o->get_node_context($kid_id);
    $self->expr_o->set_node_context($kid_id, LIST_CTX);
    push @elements, $self->gen_node_form($kid_id);
    $self->expr_o->set_node_context($kid_id, $saved_ctx);
  }
  $self->environment->tail_position($saved_tail) if $self->environment && $saved_tail;
  return @elements
      ? _const_tree_form(['make-p-box', ['p-array-init', @elements]])
      : ['make-p-box', ['make-array', '0', ':adjustable', 't', ':fill-pointer', '0']];
}

# E2 form variant of gen_hash_init: { … } → (make-p-box (p-hash …)).  The
# EMPTY case declines (before any child generation): the text emitter emits
# "(p-hash )" with a trailing space that a form cannot reproduce; keeping it on
# the text path preserves v1's exact bytes for the rare empty-hash constructor.
sub gen_hash_init_form {
  my ($self, $node, $node_id, $kids) = @_;
  # Empty {} emits (p-hash) — the text twin printed "(p-hash )" (trailing
  # space from join-interpolation); normalized here per task #78 E2.final.
  my @pairs = map { $self->gen_node_form($_) } @$kids;
  return _const_tree_form(['make-p-box', ['p-hash', @pairs]]);
}

# The inline lambda for grep/map/sort/eval/do bodies (task #78 form emitter;
# since Phase A4 the ONLY one).  A Parser2-lowered body arrives as body_form
# (an arrayref of CLForms); a body v1 compiled to text (a block
# lower_embedded_block declined, or an expression inside a v1-routed
# statement) arrives as body_cl and rides as one raw form.  Sort comparators
# get the :p-return catch and the scalar-context *wantarray* bind; grep/map/
# eval bodies get neither (`return` inside them must propagate to the
# enclosing sub's catch).
#
# A sort comparator lambda inside a block-level `package X;` region binds the
# REGION's pair — X::$a / X::$b — because that is what the requalified body
# reads and what perl sets (Pl::PExpr::_sort_pair has the full reasoning).
# Those two symbols are defvar'd by the region's own entry forms, but those
# run INSIDE the enclosing top-level form, so they have NOT proclaimed the
# symbols special by the time this lambda is compiled (probed s380: a nested
# defvar leaves the parameter a plain LEXICAL).  The (declare (special …))
# below is what makes the binding dynamic, so a comparator that reads the
# GLOBAL — perl's `sort NAME LIST` shape, and the `${(caller)[0]."::a"}`
# symbolic shape Sort::Versions uses — sees the values.  The section's bare
# $a/$b need nothing: their defvars are top level.
sub gen_inline_lambda_form {
  my ($self, $node, $node_id, $kids) = @_;
  my @pair     = @{$node->{params} // []};
  my $params   = ['list', @pair];
  my $for_func = $node->{for_func} // '';
  # Form twin of _sort_pair_special_decl (see its comment): a region's
  # qualified pair must be declared special here or the parameter binding is
  # lexical and a comparator reading the global sees nothing.  Empty — hence
  # emission byte-identical — for the bare pair.
  my @spec     = grep { /::/ } @pair;
  my @decl     = @spec ? (['declare', ['special', @spec]]) : ();

  # Named comparator (sort NAME LIST) — form twin of the text branch:
  # $a/$b dynamic bindings, and a ($$)-prototype sub gets the pair as
  # arguments as well.  It is a PLAIN CALL: "the comparator has no body" is
  # answered where perl answers it, at the call itself (task #468 —
  # %p-call-of-undefined-sub: the sub's OWN package's AUTOLOAD, with
  # $AUTOLOAD set, else perl's die).  This branch used to wrap the call in a
  # THIRD copy of that dispatch (`handler-case` + `intern "PL-AUTOLOAD"` in
  # the package captured at lambda creation, citing [perl #30661]) whose
  # no-AUTOLOAD arm returned nil — so `sort nonexistent LIST` compared
  # everything EQUAL where perl dies, and the arm could never fire anyway
  # ("PL-AUTOLOAD" is not the symbol %pcl-cl-sub-name "AUTOLOAD" produces).
  # Deleted in task #501; perl's AUTOLOAD-for-a-sort-name behaviour is
  # probed and preserved by the one mechanism (Pl/t/sort-01.t).
  if ($for_func eq 'sort' && $node->{comparator_name}) {
    # The NAME is a sub's name by construction (perl: `sort SUBNAME LIST`),
    # so it is named as a CALL -- `sort hash @x` with a user `sub hash` (#1611).
    my $cl_func = $self->cl_name($node->{comparator_name}, 1);
    my $proto;
    if ($self->environment) {
      my $cname = $node->{comparator_name};
      $proto = $self->environment->get_prototype($cname)
            // $self->environment->get_prototype($cname =~ s/^:://r)
            // $self->environment->get_prototype($cname =~ s/.*:://r);
    }
    my $call = ($proto && $proto->{is_proto}
                && ($proto->{proto_string} // '') eq '$$')
             ? [$cl_func, @pair] : [$cl_func];
    # The NAME rides along (task #514): perl resolves a named comparator at
    # sort ENTRY and dies for a body-less one even when the list is empty or
    # one element long, so the check cannot live in the comparator body.  It
    # belongs to p-sort rather than to this form, because this form is an
    # ARGUMENT — evaluated BEFORE the list, whose own side effects perl runs
    # first (probed).
    return ['p-sort-named', "'$cl_func",
            ['p-sort-cmp', $params, @decl, Pl::CLForm::ctx_bind('nil', $call)]];
  }

  # Scalar comparator (sort $var LIST) — resolved at runtime by
  # p-sort-get-fn; *package* rebound to the value it has where the lambda is
  # built, so a symbolic READ inside the comparator body (${"name"} and its
  # siblings, which all consult *package*) sees the user's package rather than
  # p-sort's.  It is NOT what resolves a string COMPARATOR NAME any more: that
  # goes through %p-resolve-sub-symbol, which reads the Perl-level current
  # package (*pcl-current-package*, task #503) — this binding could not do that
  # job, because it captures *package* at CALL time, where the loader has long
  # since left the file's own (in-package …) and it reads MAIN.
  if ($for_func eq 'sort' && $node->{scalar_cmp}) {
    my $scalar = ($kids && @$kids) ? $self->gen_node_form($kids->[0]) : 'nil';
    return
      ['let', ['list', ['list', '|sort--pkg|', '*package*']],
        ['p-sort-cmp', $params, @decl,
          # TWO bindings, so this one stays a plain `let`: p-scalar-ctx names
          # the context bind alone and would drop the *package* rebind.
          ['let', ['list', ['list', '*wantarray*', 'nil'],
                           ['list', '*package*', '|sort--pkg|']],
            ['funcall', ['p-sort-get-fn', $scalar], @pair]]]];
  }

  # The body is ALWAYS forms since Phase B3 — the parser's embed_block answers
  # with structural forms or with v1's text as ONE raw form (E2's residue
  # rule); a node with no body was built by an analysis-only parse (PExpr
  # `analysis_only`), and such a tree never reaches emission (rule 12).
  my $bf = $node->{body_form}
    or die "PCL internal: analysis-only inline_lambda ($for_func) reached emission\n";
  if ($for_func eq 'sort') {
    return ['p-sort-cmp', $params, @decl,
            Pl::CLForm::ctx_bind('nil', @$bf)];
  }
  return ['lambda', $params, @$bf];
}


# Generate substitution s///
# Output: (p-subst :pat "pattern" :rep "replacement" :flags "gi" :tier :native)
#         :pat is the interpolation FORM when the pattern has a $var (and then
#              :tier is :dynamic — the pattern is a run-time string)
#         :rep is (lambda () <cl-expr>) when the replacement interpolates or /e
sub gen_substitution {
  my $self = shift;
  my $node = shift;
  return Pl::CLForm::to_flat($self->gen_substitution_form($node));
}

# Form-producing (E2-converted).  Never declines.  The /e (and interpolated)
# replacement body is compiled by _compile_subst_e_expr / _gen_interp_replacement
# — both still produce text, embedded as a raw atom inside the (lambda () …)
# form; structuring those bodies is the inline_lambda step (E2 last item).
sub gen_substitution_form {
  my $self = shift;
  my $node = shift;

  my ($match, $subst) = map { Pl::PExpr::TokenUtils::literal_section($node, $_) } 0, 1;
  my $mods  = $node->get_modifiers;
  # `use re '/FLAGS'` in force here ORs its default modifiers in (#4042) --
  # into a COPY: the hash is PPI's own.  The letters are single (PPI collapses
  # /xx), so the merged string becomes keys again.
  my $merged = _re_default_flags(_mod_letters($mods), $node);
  $mods = { map { ($_ => 1) } split //, $merged } if $merged ne _mod_letters($mods);
  $match = _named_char_pattern($match, $mods->{x} ? 1 : 0);   # \N{NAME} (#1494)

  my $letters = _mod_letters($mods);

  # perl takes the two DELIMITERS separately, and a single-quoted one turns
  # interpolation off for its half alone: `s{A}'[$x]'` has a dq-like pattern and
  # a literal replacement (probed).
  my ($mdelim, $rdelim) = _subst_delims($node);

  # Pattern: a string literal, or the interpolation form ("…"/$var/
  # (p-string-concat …)) evaluated to the pattern string at runtime.  The
  # TIER goes with it: a run-time pattern is `:dynamic`.
  my ($match_form, $tier);
  # Case escapes are applied where the literal is compiled (#3510) -- see
  # _regex_case_mod_pattern; the delimiter is the PATTERN half's opener.
  my $cm = $self->_regex_case_mod_pattern($match, $mdelim, $node, $mods->{x});
  $match = $cm->[0] if $cm && !ref $cm->[0];
  if ($cm && ref $cm->[0]) {
    ($match_form, $tier) = ($cm->[0], ':dynamic');
  } elsif (_delim_interpolates($mdelim) && _has_regex_interpolation($match, $mods->{x})) {
    $match_form = $self->_gen_interp_regex_pattern($match, $mods->{x}, $node);
    $tier = ':dynamic';
  } else {
    $match_form = _cl_string_literal_form($match);
    $tier = Pl::RegexTier::tier_keyword($match, $letters);
  }
  # The keyword form's fixed tail — one place, so the four returns below
  # cannot disagree about the slots (rule 11).
  my @tail = (':flags', _cl_string_literal_form($letters), ':tier', $tier);

  # s///e: replacement is Perl code — parse it and wrap in a lambda.
  # The body arrives as a CLForm (task #78); raw only inside declined subtrees.
  if ($mods->{e}) {
    # `s///ee` evaluates the replacement and then evaluates ITS RESULT as perl
    # code; each further `e` is one more round.  Probed 5.40.3:
    # `s/(\d)/'$1+1'/ee` on "3" gives 4 where `/e` gives the six characters
    # `$1+1`, and `s/(a)/$code/ee` with $code = '"X" . uc($1)' gives XA.  PPI's
    # get_modifiers collapses `ee` to `e => 1` (probed), so the COUNT is
    # subst_e_count's.  The extra rounds go
    # through _gen_eval_string_form, so each gets the capture alist and the
    # site's features a written-out `eval` would get, rather than a bare
    # (p-eval …) that could not see a lexical.
    # A here-doc the replacement introduces on the token's last line takes
    # its body from the lines after it (perl 5.18+); PPI keeps those lines
    # on the token (PPI §42, heredoc_lines), so the code is compiled with
    # them after it, as perl reads it.
    my @hd = $node->can('heredoc_lines') ? $node->heredoc_lines : ();
    $subst .= "\n" . join('', @hd) if @hd;
    my $body = $self->_compile_subst_e_expr($subst, [$node, Pl::PExpr::TokenUtils::text_lines_down($node, 1, $subst, 0), 1]);
    for (2 .. Pl::PExpr::TokenUtils::subst_e_count($node)) {
      $body = $self->_gen_eval_string_form($body);
    }
    $body = $self->_loc_saved($body);
    return ['p-subst', ':pat', $match_form, ':rep',
            ['lambda', ['list'], $body], @tail];
  }

  # A SINGLE-QUOTED replacement is literal text — no interpolation, no case
  # shifts, and no backrefs either: `s'(A)'$1'` writes the two characters `$1`
  # and `s'(A)'\1'` the two characters `\1` (probed).  It is emitted as a
  # LAMBDA returning a constant rather than as the string p-subst hands to
  # cl-ppcre, because that path is exactly the one that would read `$1`/`\1` as
  # a register reference.  Only `\'` and `\\` are unescaped, as in '…'.
  if (!_delim_interpolates($rdelim)) {
    return ['p-subst', ':pat', $match_form, ':rep',
            ['lambda', ['list'], _cl_string_literal_form(Pl::InterpScan::single_quoted_value($subst, q{'}, q{'}))],
            @tail];
  }

  # Replacement with variable interpolation (or a case-shift escape): wrap in a
  # lambda so $varname / the magics evaluate at match time and `\U…\E` reaches
  # the dq-string compiler.  A bare `$1`/`$2` replacement is deliberately NOT
  # routed here — it is served better by the runtime's native backref
  # substitution (no lambda call per match).  Widening this gate is its own
  # measured change (docs/interp-scan.md §wiring).
  if (_replacement_interpolates($subst) || !_template_reads_right($subst)) {
    return ['p-subst', ':pat', $match_form, ':rep',
            ['lambda', ['list'], $self->_gen_interp_replacement($subst, $node)],
            @tail];
  }

  # Normal case: the replacement is double-quoted context, so its escapes
  # (\n, \t, \x41, \x{263a}, …) are processed HERE, at transpile time — the
  # runtime only rewrites $N backrefs for cl-ppcre.  \1-\9 are kept as $1-$9
  # (perl reads both as backrefs in a replacement), and literal backslashes
  # are doubled because cl-ppcre's replacement parser treats \ specially.
  my $s = _unescape_subst_replacement($subst);
  # CL string literal escaping — through the one writer, so a replacement
  # holding a surrogate or an above-U+10FFFF code point is split out the same
  # way a dq literal's is (#419) instead of being written raw.
  return ['p-subst', ':pat', $match_form, ':rep',
          _cl_string_literal_form($s), @tail];
}

# THE body of one double-quoted escape (the text after its backslash) -- ONE
# copy, read by all three dq decoders: _take_dq_escape, _apply_case_escapes
# and StringInterpolation::unescape_string (through dq_escape_rx).  Its last
# alternative `.` runs under /s, so backslash-NEWLINE is an escape like any
# other unknown one: perl drops the backslash and keeps the newline (#2470).
our $DQ_ESCAPE_RX =
  qr/x\{[^}]*\}|x[0-9A-Fa-f]{1,2}|x|o\{[^}]*\}|N\{[^}]*\}|[0-7]{1,3}|c.|[ntreafd"\\\$\@]|./s;
sub dq_escape_rx { return $DQ_ESCAPE_RX }

# One dq-escape token starting at the backslash at position I of STR.
# Returns (processed-characters, source-length).
sub _take_dq_escape {
  my ($str, $i) = @_;
  my $rest = substr($str, $i + 1);
  if ($rest =~ /^($DQ_ESCAPE_RX)/) {
    my $tok = $1;
    return (_process_dq_escape($tok), 1 + length($tok));
  }
  return ('\\', 1);   # lone trailing backslash
}

# The digit of the `\N` back-reference that starts at the backslash at position
# I of an s/// replacement, or ''.  perl's lexer (toke.c scan_const): `\1`..`\9`
# is `$N` only when NO digit follows; `\12`, `\134` and `\1000` are the octal
# escapes of any dq string (Net::DNS writes `s/\134\134/\134/g`).
sub _subst_backref_digit {
  my ($str, $i) = @_;
  return substr($str, $i) =~ /^\\([1-9])(?![0-9])/ ? $1 : '';
}

# Escape-process a NON-interpolated s/// replacement (dq semantics).  \1-\9
# become $1-$9 so the runtime's $N → ppcre-\N rewrite picks them up; every
# literal backslash the escapes produce is doubled so cl-ppcre's replacement
# parser (where \ introduces a register) reads it as a literal.
sub _unescape_subst_replacement {
  my ($str) = @_;
  my $out = '';
  my $i = 0;
  while ($i < length($str)) {
    my $c = substr($str, $i, 1);
    if ($c eq '\\') {
      my $ref = _subst_backref_digit($str, $i);
      if ($ref ne '') {
        $out .= "\$$ref";
        $i += 2;
      } else {
        my ($chars, $len) = _take_dq_escape($str, $i);
        $chars =~ s/\\/\\\\/g;
        $out .= $chars;
        $i += $len;
      }
    } else {
      $out .= $c;
      $i++;
    }
  }
  return $out;
}

# May the runtime's own `$N` rewrite (perl-to-ppcre-replacement) have this
# replacement?  It reads the text AFTER the escapes are processed, so it takes a
# digit an escape made for more of the number (`$2\x{31}` as `$21`, #8331) and a
# `$` an escape made for a reference (`US\$1.00`).  WHERE A REFERENCE IS is the
# scanner's answer, over the text as written: the rewrite serves the
# replacements in which it finds the same numbers in the same order, every other
# one goes to the dq-string compiler, which asks the scanner itself.
sub _template_reads_right {
  my ($subst) = @_;
  return 1 if $subst =~ /\A[^\\[:^ascii:]]*\z/;    # no escape, plain ASCII: one text, one reading
  my $text = _subst_backrefs_to_dollars($subst);
  my @want = map { $_->{name} } @{ Pl::InterpScan::scan($text) };
  # (`\d`: the runtime's digit-char-p knows every decimal digit)
  my @read = _unescape_subst_replacement($subst) =~ /\$((?!0)\d+)/g;
  return "@want" eq "@read" ? 1 : 0;
}

# Build a CL expression that evaluates to the interpolated replacement string.
# Handles $varname, $1-$9 (Perl backreferences, available as CL dynamic vars in lambda context).
# s/// replacement (non-/e) -> CL, via the REAL double-quoted-string
# interpolator.
#
# It used to be a hand-rolled mini-interpolator (_gen_interp_replacement_simple,
# deleted #303/s393 — it was still the fallback here, entered ZERO times over
# corpus, Pl/t gate and full sweep) whose loop understood exactly \1..\9,
# $1..$9, ${name} and $name.  A SUBSCRIPT fell through as literal text, so
# `s/(a)/$h{$1}/g` emitted (p-string-concat $h "{" $1 "}") and produced the
# string "{a}" — plausible garbage, silently, for one of the most common
# idioms in Perl (`s/(\w+)/$map{$1}/g`).  Task #182.
#
# The fix is CLAUDE.md 11: `"$h{$1}"` in an ordinary string was already
# correct, so normalise into that path instead of teaching the copy new
# tricks.  The ONE thing a replacement has that a dq string does not is
# \1..\9 as backrefs, so those are rewritten to $1..$9 first.
# $site is the s/// token, the ORIGIN of the manufactured `"…"`: the lexical
# features (postderef_qq: `s/A/$r->$*/`) are read at its position (#5252,
# s543k), and the text is raw -- its delimiters are gone (literal_section) and
# a `\"` in it is an escape of the text, not the wrapper's delimiter (#8810).
sub _gen_interp_replacement {
  my ($self, $str, $site) = @_;

  my $norm = _subst_backrefs_to_dollars($str);
  # A replacement as read cannot end in a lone backslash (it would have escaped
  # the delimiter).
  my $trailing = ($norm =~ /(\\+)\z/) ? length($1) : 0;
  die "PCL internal: s/// replacement ends in an odd run of backslashes, "
    . "which cannot be quoted for the dq-string parser: '$str'\n"
    if $trailing % 2;
  my $form = eval {
    require PPI::Token::Quote::Double;
    require Pl::PExpr;
    my $fake = PPI::Token::Quote::Double->new(qq{"$norm"});
    my $outer = $self->expr_o;
    my $expr_o = Pl::PExpr->new(
      e => [$fake],
      ($self->environment ? (environment => $self->environment) : ()),
      (($outer && $outer->has_parser) ? (parser => $outer->parser) : ()),
    );
    my $id = $expr_o->str_interpol->parse_interpolated_string($expr_o, $fake, $site);
    $expr_o->annotate_contexts($id);          # (a code block's own calls: #6639)
    my $gen = Pl::ExprToCL->new(
      expr_o       => $expr_o,
      environment  => $self->environment,
      indent_level => $self->indent_level,
    );
    $gen->gen_node_form($id);
  };
  # Rule 12: the value flows onward AS THE REPLACEMENT STRING, so a miss here
  # is silent-wrong text in the output, not a lost effect.  The hand-rolled
  # mini-interpolator this used to fall back to (_gen_interp_replacement_simple)
  # was deleted in #303/s393 after all three of its entry routes measured ZERO
  # over all three populations — corpus, Pl/t gate, full sweep.  An EMPTY
  # replacement never reaches this sub at all: gen_subst_form only calls it
  # when _replacement_interpolates says so, and `s/x//` does not (probed s393,
  # it emits (p-subst "x" "")), so an empty form here is a parse miss too.
  die "PCL internal: s/// replacement did not lower as a dq string: '$str'"
    . ($@ ? " ($@)" : " (parser returned an empty form)\n")
    if !defined $form || (!ref $form && $form eq '');
  return $form;
}

# \1..\9 mean the same as $1..$9 in a replacement; the dq-string parser has no
# such rule.  An escaped backslash (\\) is consumed as a pair so that \\1 keeps
# its literal 1.
sub _subst_backrefs_to_dollars {
  my ($str) = @_;
  my $out = '';
  my $i = 0;
  while ($i < length($str)) {
    my $c = substr($str, $i, 1);
    if ($c eq '\\' && $i + 1 < length($str)) {
      my $ref = _subst_backref_digit($str, $i);
      $out .= $ref ne '' ? "\$$ref" : $c . substr($str, $i + 1, 1);
      $i += 2;
    } else {
      $out .= $c;
      $i++;
    }
  }
  return $out;
}


# Parse a s///e replacement string as Perl and return CL code.  AT is the
# replacement's place (Pl::Parser::fragment_doc).
sub _compile_subst_e_expr {
  my $self = shift;
  my ($expr, $at) = @_;

  my ($result, $err) = $self->_try_compile_subst_e($expr, $at);
  if (!defined $result) {
    # RETRY with any interpolation-block heredoc spliced in (task #342 piece
    # 2).  Only on a replacement that already failed, so every shape that
    # compiles today keeps its emission byte-for-byte.
    my ($flat, $front) = _splice_interp_heredocs($expr);
    ($result) = $self->_try_compile_subst_e($flat, [$at->[0], $at->[1] - $front, 1]) if defined $flat;
  }
  if (!defined $result) {
    # RETRY as `do { REPLACEMENT }` (task #3855).  perl compiles an /e
    # replacement as a BLOCK, so it may hold compound statements
    # (`if (...) { ... } else { ...; "x" }`) that the statement-by-statement
    # expression loop above cannot lower.  A `do` block is an ordinary
    # expression whose block the enclosing PARSER lowers -- the one route
    # every embedded block takes (#1026).  Only on a replacement that already
    # failed, so every shape that compiles today keeps its emission.
    my ($do_result) = $self->_try_compile_subst_e("do {$expr\n}", $at);
    $result = $do_result if defined $do_result;
  }
  # RULE 12 (task #342 piece 1): a replacement we could not compile must DIE,
  # not become nil.  `s/…/EXPR/e` REPLACES matched text with EXPR's value, so a
  # nil body is a value the program then consumes — it substituted the empty
  # string and carried on, rc 0, with only a warning on stderr nobody reads:
  #
  #     s|(?:)|"${\<<END}" … |e;      perl: the heredoc text
  #                                    PCL : "", exit 0   (before this)
  #
  # The same file could ALSO die from a different shape of the same construct
  # (base/lex.t did, rc 255), so one input path died and another silently
  # substituted nothing — that inconsistency was the bug.  Measured population
  # before the change: 7 sites in 2 files (t/op/taint.t 6, t/base/lex.t 1),
  # both of which already fail to transpile for other reasons, so no verdict
  # moved; what changed is that a future one cannot hide.
  if (!defined $result) {
    my $why = $err || "the replacement produced no form";
    $why =~ s/\s+\z//;
    die "PCL: cannot compile the s///e replacement '$expr': $why\n";
  }
  return $result;
}

# A heredoc OPENED INSIDE an interpolation block — `"${\<<END}"`, with the body
# on the lines after it (t/base/lex.t).  PPI lexes the whole `"${\<<END}"` as
# ONE Quote::Double token, so it never sees the opener, and the body and its
# terminator are left behind as loose code that the expression parser reads as
# `ok $test - heredoc END` and refuses.  perl gets this right because the
# interpolation block is compiled as code while the heredoc body follows the
# STATEMENT — and for an s///e replacement the statement IS the replacement
# text, so the body is already inside the string PCL was handed.
#
# The body is HOISTED into a `my` variable and the opener replaced by that
# variable, NOT spliced in as a literal where it stood: the opener sits inside
# the `"…"`, so a literal there would end the string at its own first quote
# (measured — `"${\"ok …"}"`, and the CL reader then choked).  A variable
# reference is quote-free, `${\ $v }` derefs it exactly as `${\ <<END}` did,
# and `_try_compile_subst_e` already turns a leading `my $v = …;` statement in
# a replacement into a `let` binding.  Returns the rewritten text and how many
# lines the hoisted bodies put in front of it, or () when there was nothing to
# splice.
sub _splice_interp_heredocs {
  my ($text) = @_;
  my @lines = split /\n/, $text, -1;
  my ($changed, $guard) = (0, 0);
  my @hoist;
  LINE: for (my $i = 0; $i < @lines; $i++) {
    # <<IDENT / <<"IDENT" / <<'IDENT', each optionally ~-indented.
    next unless $lines[$i] =~ /<<(~?)(?:"([^"\n]*)"|'([^'\n]*)'|([A-Za-z_]\w*))/;
    my ($tilde, $dq, $sq, $bare) = ($1, $2, $3, $4);
    my ($from, $len) = ($-[0], $+[0] - $-[0]);
    my $term = defined $sq ? $sq : defined $dq ? $dq : $bare;
    my $end;
    for my $j ($i + 1 .. $#lines) {
      my $l = $lines[$j];
      $l =~ s/^\s+// if $tilde;
      next if $l ne $term;
      $end = $j;
      last;
    }
    next if !defined $end;
    my @body = @lines[$i + 1 .. $end - 1];
    if ($tilde) {                       # <<~END strips the common indentation
      my $ind;
      for my $b (@body, $lines[$end]) {
        next if $b !~ /\S/;
        my ($w) = $b =~ /^(\s*)/;
        $ind = $w if !defined $ind || length($w) < length($ind);
      }
      if (defined $ind && length $ind) { s/^\Q$ind\E// for @body }
    }
    my $lit = join '', map { "$_\n" } @body;
    if (defined $sq) { $lit = Pl::InterpScan::single_quoted_source($lit) }
    else             { $lit =~ s/([\\"])/\\$1/g; $lit = "\"$lit\"" }
    my $var = '$__pcl_hd_' . scalar(@hoist);
    push @hoist, "my $var = $lit;";
    substr($lines[$i], $from, $len) = $var;
    splice @lines, $i + 1, $end - $i;
    $changed = 1;
    redo LINE if ++$guard < 20;         # a second opener on the same line
  }
  return () if !$changed;
  my $front = join('', map { "$_\n" } @hoist);
  return ($front . join("\n", @lines), $front =~ tr/\n//);
}

# One compile attempt.  Returns (FORM, undef) or (undef, WHY).
#
# `nil` is the ANSWER, not a failure, when the replacement parses to no
# statements at all — `s/o//eg` reaches here with an empty replacement and its
# CL is `nil` (measured: initialising this to undef instead made closure.t
# fail to transpile).  The rule-12 die is for a replacement that THREW.
sub _try_compile_subst_e {
  my ($self, $expr, $at) = @_;

  my $result = 'nil';
  eval {
    require PPI::Document;
    require Pl::PExpr;
    # Lazy: this file is loaded FROM Pl::Parser, so a compile-time
    # `use` would be circular; a runtime require is a %INC lookup once loaded.
    require Pl::Parser;
    my $doc = Pl::Parser::fragment_doc($expr, at => $at);

    # Significant (non-whitespace) top-level statements
    my @stmts = grep { !$_->isa('PPI::Token::Whitespace') } $doc->children;
    return unless @stmts;

    my @cl_parts;
    my @let_vars;  # variables declared with 'my' in the replacement
    my $many = 1 < grep { $_->isa('PPI::Statement') } @stmts;

    for my $stmt (@stmts) {
      # Tokens (e.g. PPI::Token::Whitespace) have no children — skip
      next unless $stmt->can('children');
      my @parts = grep {
        ref($_) ne 'PPI::Token::Whitespace' && ref($_) ne 'PPI::Token::Structure'
      } $stmt->children;
      next unless @parts;

      # Detect 'my $var' declarations and collect the variable for a let wrapper
      if (ref($parts[0]) eq 'PPI::Token::Word' && $parts[0]->content eq 'my'
          && @parts > 1 && ref($parts[1]) eq 'PPI::Token::Symbol') {
        push @let_vars, $parts[1]->content;
        # Drop the 'my' keyword — compile the rest as an assignment expression
        shift @parts;
      }

      # The replacement's embedded blocks (a `sub { … }`, a map/grep/sort
      # block) are compiled by the PARSER that is lowering the enclosing
      # statement -- the one route every other expression takes (#1026).
      # Without it an anon sub stays an `anon_sub` node no emitter takes.
      my $outer = $self->expr_o;
      my $expr_o = Pl::PExpr->new(
        e        => \@parts,
        full_PPI => $doc,
        ($self->environment ? (environment => $self->environment) : ()),
        (($outer && $outer->has_parser) ? (parser => $outer->parser) : ()),
      );
      my $node_id = $expr_o->parse_expr_to_tree(\@parts);
      $expr_o->annotate_contexts($node_id);
      my $gen = Pl::ExprToCL->new(
        expr_o       => $expr_o,
        environment  => $self->environment,
        indent_level => $self->indent_level,
      );
      # task #78: statements come back as CLForms (raw only for genuinely-
      # declining subtrees), assembled structurally below.
      my $f = $gen->gen_node_form($node_id);
      next if !defined $f || (!ref $f && $f eq '');
      # Of several statements each writes its line, as a block's do (#9200).
      if ($many && Pl::Passes::enabled('line-track')) {
        my (undef, $line) = $self->_src_location($stmt);
        push @cl_parts, ['p-line', $line] if $line;
      }
      push @cl_parts, $f;
    }

    return unless @cl_parts;

    my $body = @cl_parts == 1 ? $cl_parts[0] : ['progn', @cl_parts];
    if (@let_vars) {
      $result = ['let',
                 ['list', map { ['list', $_, ['make-p-box', 'nil']] } @let_vars],
                 $body];
    } else {
      $result = $body;
    }
  };
  return (undef, $@) if $@;
  return (undef, undef) if !defined $result;
  return ($result, undef);
}


# Generate transliteration tr/// or y///
# Output: (p-tr "from" "to" :c :d :s ...)
sub gen_transliteration {
  my $self = shift;
  my $node = shift;
  return Pl::CLForm::to_flat($self->gen_transliteration_form($node));
}

# Form-producing (E2-converted).  Never declines; pure (escape expansion only).
sub gen_transliteration_form {
  my $self = shift;
  my $node = shift;

  my ($from, $to) = map { Pl::PExpr::TokenUtils::literal_section($node, $_) } 0, 1;
  my $mods = $node->get_modifiers;

  # Process tr escape sequences to actual characters, then build safe CL
  # literals through the ONE string writer (a form, not its flat print — the
  # printed text is identical and the tree stays structural).  No `:tier`: a
  # transliteration needs no regex engine (ir-spec §10 regex row).
  return ['p-tr',
          ':from',  _cl_string_literal_form(_expand_tr_escapes($from)),
          ':to',    _cl_string_literal_form(_expand_tr_escapes($to)),
          ':flags', _cl_string_literal_form(_mod_letters($mods))];
}

# Process tr/// string escape sequences (no interpolation, but \xHH etc. apply)
# into the RUNTIME's list text (expand-tr-chars), where `-` between two
# characters is a RANGE and a backslash makes the next character LITERAL.
# perl's range operator is an UNESCAPED `-` of the source (toke.c scan_const):
# `\-`, `\x2d`, `\055`, `\N{U+2D}` are a literal dash, and `\\` is a literal
# backslash that can still end or start a range (`tr/a\\-c//` = a, \..c) --
# so a decoded `-` or `\` is written back ESCAPED, and an escape this table
# does not decode (`\-`, `\.`, `\]`: perl's "unknown \X is X") reaches the
# runtime as `\X` unchanged, which it reads as the literal X (#5021).
sub _expand_tr_escapes {
  my $str = shift;
  $str =~ s!\\(x\{[^}]*\}|x[0-9A-Fa-f]{1,2}|x|o\{[^}]*\}|N\{[^}]*\}|[0-7]{1,3}|c.|[ntraefbd"\\/])!
    _tr_list_char(_tr_one_char($1, _process_tr_escape($1)))
  !ge;
  return $str;
}

# A `\N{NAME}` in a tr/// list is ONE character: a named SEQUENCE is perl's
# compile error there (probed 5.40.3, its words below; task #1494).
sub _tr_one_char {
  my ($esc, $chars) = @_;
  die "\\$esc must not be a named sequence in transliteration operator\n"
    if length($chars) > 1 && $esc =~ /\AN\{/;
  return $chars;
}

# A DECODED escape as runtime list text: the two characters the list syntax
# gives a meaning (`-` range, `\` escape) are escaped, so they stay literal.
sub _tr_list_char {
  my $c = shift;
  $c =~ s/([\\-])/\\$1/g;
  return $c;
}

# tr/// escapes are the dq table WITHOUT the case markers (`\U` in tr is a
# plain U — perl-probed): the shared decoder alone.  (#387 family 44, s413:
# the two decoders were 19 EXACT lines apart; their only real difference was
# the `\b` bug, #393.)
sub _process_tr_escape { return _decode_escape($_[0]) }

# THE escape decoder shared by double-quoted context and tr/// (#387 family
# 44): \n \t \r \a \e \f \b, `\\`, `\"`, \cX, \x{…} \xHH \x, \o{…},
# \N{U+HHHH}, \NNN octal — and an unknown \X is X (which is also how `\$`,
# `\@`, `\/`, `\0` come out right).  A dq context adds its case markers on
# top (_process_dq_escape).
sub _decode_escape {
  my $esc = shift;
  return "\n" if $esc eq 'n';
  return "\t" if $esc eq 't';
  return "\r" if $esc eq 'r';
  return "\a" if $esc eq 'a';
  return "\e" if $esc eq 'e';
  return "\f" if $esc eq 'f';
  return "\b" if $esc eq 'b';
  return "\\" if $esc eq '\\';
  return '"'  if $esc eq '"';
  # \cX - control character
  if ($esc =~ /^c(.)$/) {
    return chr(ord(uc($1)) ^ 64);
  }
  # \x{HHHH} - hex with braces
  if ($esc =~ /^x\{([^}]*)\}$/) {
    return _hex_brace_escape($1);
  }
  # \xHH - hex 1-2 digits
  if ($esc =~ /^x([0-9A-Fa-f]{1,2})$/) {
    return chr(hex($1));
  }
  # \x alone - chr(0)
  return chr(0) if $esc eq 'x';
  # \o{OOO} - octal with braces
  if ($esc =~ /^o\{([^}]*)\}$/) {
    return _octal_brace_escape($1);
  }
  # \N{U+HHHH} - Unicode character by code point
  if ($esc =~ /^N\{U\+([0-9A-Fa-f]+)\}$/) {
    return chr(hex($1));
  }
  # \N{NAME} - a named character (or named sequence): resolved HERE, at
  # transpile time, by perl's own charnames (task #1494; charname_string)
  if ($esc =~ /^N\{(.*)\}$/s) {
    return charname_string($1);
  }
  # \NNN - octal digits (\0 included)
  if ($esc =~ /^([0-7]{1,3})$/) {
    return chr(oct($1));
  }
  # Unknown escape: \X → X (Perl drops the backslash)
  return $esc;
}

# ── \N{NAME}: THE NAMED-CHARACTER RESOLVER (task #1494, s543y) ──────────────
# perl resolves `\N{NAME}` when it COMPILES the literal -- a string, a here-doc,
# a pattern, an s/// replacement, a tr/// list -- through its core `charnames`
# (perl 5.16+ loads it with `:full :short` for any `\N{}` the program writes).
# The transpiler is a perl program, so it asks THE SAME module, at the same
# moment: every form perl accepts -- a full name, a name alias (`LINE FEED`,
# `LF`, `NBSP`), a named sequence (several characters), `:short`'s
# `script:name`, a script list's short name, `:loose`, a literal `:alias` --
# answers as perl's, from perl's Unicode tables, on every SBCL alike (ir-spec
# §3.2g).  The names in force are the unit's ($CHARNAMES, set by
# Pl::Parser2::parse from charnames_options): `:full :short`, widened by every
# `use charnames LIST` of the unit.  perl scopes the pragma lexically; the
# UNION is exact for a valid program -- a name one scope does not know is
# perl's own compile error there (rule 9) -- and inside the union the lookup
# ORDER is charnames' own.  An unknown name is perl's compile error, "Unknown
# charname 'NAME'": the transpile dies with it (a string eval's text: $@).
our $CHARNAMES;
my %CHARNAME_CACHE;
sub charname_string {
  my ($name) = @_;
  my $opt = $CHARNAMES // { words => [], alias => [] };
  my @words = (':full', ':short', grep { !/\A:(?:full|short)\z/ } @{ $opt->{words} });
  my $args = join(', ', map { Pl::InterpScan::single_quoted_source($_) } @words);
  $args .= ", ':alias' => { " . join(', ', map { "$_->[0] => $_->[1]" } @{ $opt->{alias} }) . ' }'
    if @{ $opt->{alias} };
  my $key = "$args\0$name";
  return $CHARNAME_CACHE{$key} if exists $CHARNAME_CACHE{$key};
  (my $trim = $name) =~ s/\A\s+|\s+\z//g;
  # A name is letters, digits, `_`, space, `-`, `:` and parentheses (charnames'
  # own grammar, aliases included); anything else is no name perl knows -- and
  # is never spliced into the code below.
  die "Unknown charname '$trim'\n" if $trim !~ /\A[\w \-:()]+\z/;
  my $str = eval "package Pl::ExprToCL::CharnamesScope; no warnings; "
               . "use charnames $args; \"\\N{$trim}\"";
  if (!defined $str) {
    (my $e = $@ // '') =~ s/ at \(eval \d+\).*//s;
    $e =~ s/\n.*//s;
    die(($e =~ /\S/ ? $e : "Unknown charname '$trim'") . "\n");
  }
  return $CHARNAME_CACHE{$key} = $str;
}

# The `use charnames` options of a DOCUMENT, for charname_string: the words of
# every `use charnames LIST` (script names, `:full` `:short` `:loose`) and the
# pairs of a literal `:alias => { NAME => "NAME" | CODE, ... }` (perl code
# text, each side a quoted string or a number).  A pair that is not two
# literals is not read: a name only it defines is then unknown (task #5644).
sub charnames_options {
  my ($doc) = @_;
  my (@words, @alias);
  for my $inc (@{ $doc->find('PPI::Statement::Include') || [] }) {
    next unless ($inc->module // '') eq 'charnames' && ($inc->type // 'use') eq 'use';
    my $after_alias = 0;
    for my $arg (grep { $_->significant } $inc->arguments) {
      if ($arg->isa('PPI::Token::Quote')) {
        my $s = $arg->string;
        $after_alias = $s eq ':alias';
        push @words, $s if !$after_alias;
      } elsif ($arg->isa('PPI::Token::QuoteLike::Words')) {
        push @words, $arg->literal;
      } elsif ($arg->isa('PPI::Structure::Constructor') && $after_alias) {
        my @t = grep { $_->significant } $arg->tokens;
        shift @t; pop @t;                                    # the braces
        while (@t >= 3) {
          my ($k, $op, $v) = splice(@t, 0, 3);
          shift @t if @t && $t[0]->isa('PPI::Token::Operator') && $t[0]->content eq ',';
          last unless $op->content eq '=>' || $op->content eq ',';
          my $text = sub { my ($s) = Pl::PExpr::TokenUtils::literal_value($_[0]);
                           return defined $s ? Pl::InterpScan::single_quoted_source($s) : undef };
          my $kp = $k->isa('PPI::Token::Quote') ? $text->($k)
                 : $k->isa('PPI::Token::Word')  ? Pl::InterpScan::single_quoted_source($k->content) : undef;
          my $vp = $v->isa('PPI::Token::Quote')  ? $text->($v)
                 : $v->isa('PPI::Token::Number') ? $v->content : undef;
          push @alias, [$kp, $vp] if defined $kp && defined $vp;
        }
        $after_alias = 0;
      }
    }
  }
  return { words => \@words, alias => \@alias };
}


# Helper: \x{HHHH} - parse hex with spaces/underscores, convert to chr
# Rules: spaces stripped, leading underscores stripped,
# single underscores between digits ok, double underscores stop parsing
sub _hex_brace_escape {
  my $inner = shift;
  $inner =~ s/\s//g;   # strip spaces
  $inner =~ s/^_+//;   # strip leading underscores
  return chr(0) if $inner eq '';  # \x{} = chr(0)
  # Parse: hex digits with optional single underscores between them
  my $hex = '';
  while ($inner =~ /\G([0-9A-Fa-f]+)(_(?=[0-9A-Fa-f]))?/gc) {
    $hex .= $1;
  }
  return chr(0) if $hex eq '';
  return chr(hex($hex));
}

# Helper: \o{OOO} - parse octal with spaces/underscores, convert to chr
sub _octal_brace_escape {
  my $inner = shift;
  $inner =~ s/\s//g;  # strip spaces
  return chr(0) if $inner eq '';
  # Parse: octal digits with optional single underscores between them
  my $oct = '';
  while ($inner =~ /\G([0-7]+)(_(?=[0-7]))?/gc) {
    $oct .= $1;
  }
  return chr(0) if $oct eq '';
  return chr(oct($oct));
}

# One escape of a double-quoted string: the shared decoder, with a
# case-changing escape (`\U` `\L` `\u` `\l` `\Q` `\F` `\E`) passed through as
# its two source characters.  Its callers hand it text in which a case escape
# was already split off (StringInterpolation's scan; a replacement with no case
# shift); a whole dq literal goes through _apply_case_escapes, which never
# re-reads decoded text (#2441).
sub _process_dq_escape {
  my $esc = shift;
  return "\\$esc" if $esc =~ /^[ULulQFE]$/;
  return _decode_escape($esc);
}

# Decode a double-quoted string's SOURCE text in ONE scan (task #2441): each
# `\X` escape is ONE unit, so an escaped backslash is literal text and the
# character after it is never re-read as an escape.  The case-changing escapes
# (`\U` `\L` `\u` `\l` `\Q` `\F` `\E`) are commands in that same token stream
# -- never in-band markers in decoded text, which is how `"C:\\Users"` used to
# print `C:SERS` (the decode turned `\\U` into `\U`, then a second pass over
# the decoded text read it as \U).  ir-spec §3.2g.
#
# UNICODE true = a `unicode_strings` site (task #2092, ir-spec §3.2h).  The
# fold is the compile-time twin of the runtime's %p-case-map and applies the
# SAME rule to the literal's decoded text: Unicode rules at a unicode_strings
# site; elsewhere (perl's /d) ASCII rules when the literal's chars 128-255
# all read as well-formed UTF-8 bytes (_looks_utf8_bytes), Unicode otherwise.
# (Not the transpiling perl's own flag: source text reaches here flagged or
# not by accident of how it was read, which folded raw bytes -- measured.)
sub _apply_case_escapes {
  my ($src, $unicode) = @_;
  my @tokens;   # [cmd => 'U'] or [text => '...'], in source order
  while ($src =~ /\G(?:\\([ULulQFE])|\\($DQ_ESCAPE_RX)|(\\|[^\\]+))/gc) {
    if (defined $1) {
      push @tokens, [cmd => $1];
    } else {
      my $text = defined $2 ? _decode_escape($2) : $3;
      if (@tokens && $tokens[-1][0] eq 'text') { $tokens[-1][1] .= $text }
      else { push @tokens, [text => $text] }
    }
  }
  # ONE verdict for the whole literal (perl's flag is per STRING).
  my $uni = $unicode
    || !_looks_utf8_bytes(join '', map { $_->[0] eq 'text' ? $_->[1] : () } @tokens);
  my $result  = '';
  my @modes   = ();     # stack: 'U', 'L', 'Q', 'F'
  my $pending = undef;  # 'u' or 'l' -- single-char transform for next char
  for my $tok (@tokens) {
    my ($kind, $val) = @$tok;
    if ($kind eq 'cmd') {
      if ($val eq 'E') {
        # \E cancels any pending single-char transform and pops ONE mode.
        $pending = undef;
        pop @modes;
      } elsif ($val eq 'u' || $val eq 'l') {
        $pending = $val;
      } else {
        # perl's toke.c: a \U \L \F while a U/L/F is open first closes modes
        # from the top until none is left (a \Q above it goes too), ir-spec §3.2g.
        pop @modes while $val ne 'Q' && grep { $_ ne 'Q' } @modes;
        push @modes, $val;
      }
    } elsif ($pending && length $val) {
      # The pending \u/\l applies to the FIRST character only, overriding the
      # current mode stack for that one char.
      $result .= _case_fold($pending eq 'u' ? 'U' : 'L', substr($val, 0, 1), $uni);
      $pending = undef;
      $result .= _apply_mode(\@modes, substr($val, 1), $uni) if length($val) > 1;
    } else {
      $result .= _apply_mode(\@modes, $val, $uni);
    }
  }
  return $result;
}

# Do TEXT's chars 128-255 all sit in well-formed UTF-8 sequences (and none is
# above 255)?  The Perl twin of the runtime's %p-bytes-look-utf8-p: shortest
# form, no surrogates, <= U+10FFFF, a truncated tail is NOT valid.
sub _looks_utf8_bytes {
  my ($text) = @_;
  return 0 if $text =~ /[^\x00-\xFF]/;
  return $text =~ /\A(?:[\x00-\x7F]
                      |[\xC2-\xDF][\x80-\xBF]
                      |\xE0[\xA0-\xBF][\x80-\xBF]
                      |[\xE1-\xEC\xEE\xEF][\x80-\xBF]{2}
                      |\xED[\x80-\x9F][\x80-\xBF]
                      |\xF0[\x90-\xBF][\x80-\xBF]{2}
                      |[\xF1-\xF3][\x80-\xBF]{3}
                      |\xF4[\x80-\x8F][\x80-\xBF]{2})*\z/x ? 1 : 0;
}

# One case mode (U, or L/F: fc ~ lc, #1036) over TEXT: Unicode rules when UNI
# (the flag is forced on a copy so the transpiling perl applies them), ASCII
# rules otherwise (chars 128-255 left alone).
sub _case_fold {
  my ($mode, $text, $uni) = @_;
  if ($uni) {
    utf8::upgrade($text);
    return $mode eq 'U' ? uc($text) : lc($text);
  }
  if ($mode eq 'U') { $text =~ tr/a-z/A-Z/ } else { $text =~ tr/A-Z/a-z/ }
  return $text;
}

# Apply the current mode stack to a piece of text
sub _apply_mode {
  my ($modes, $text, $uni) = @_;
  return $text unless @$modes && length($text);
  for my $mode (@$modes) {
    if ($mode eq 'U' || $mode eq 'L' || $mode eq 'F') { $text = _case_fold($mode, $text, $uni); }
    elsif ($mode eq 'Q') { $text = quotemeta($text); }
  }
  return $text;
}

# Convert Perl string with escapes to CL string
# Perl "\n" -> actual newline in CL string
# E2: form twin — identical body, the compound case returns the CLForm.
# The text entry is its exact flat print (all early cases are "…" atoms).
sub convert_perl_string {
  my $self = shift;
  return Pl::CLForm::to_flat($self->convert_perl_string_form(@_));
}
sub convert_perl_string_form {
  my ($self, $str) = @_;
  # One CL-literal writer for every quote form (#419): it does the
  # backslash/quote escaping, and splits out the code points that cannot go
  # into a UTF-8 source file or into a CL character at all.
  my $text = quote_text($str, sub { $self->_unicode_strings_here(undef) });
  return _cl_string_literal_form($text) if defined $text;
  # RULE 12 / the #138 family: the token's shape is not one this function
  # knows, and returning it AS-IS put RAW PERL TEXT into the emitted CL.
  # That only ever failed LOUDLY by accident — task #940's `ok /q*/,
  # "four";` emitted `q*/, "four";` verbatim inside a `(p-/ …)` and died at
  # LOAD because a comma happened to be there; other content would have READ
  # and run as garbage, which is worse than a drop.  Emit a form that READS
  # and dies where the value would have been used, naming the token: the same
  # shape p-unrepresentable-char uses for a code point CL cannot hold (#419).
  my $shown = length($str) > 60 ? substr($str, 0, 60) . '...' : $str;
  $shown =~ s/\n/\\n/g;
  return ['p-unparsable-quote', _cl_string_literal_form($shown)];
}

# The text a quote's SOURCE stands for, its escapes decoded; undef when the
# source is no quote.  UNICODE answers whether `unicode_strings' is in force
# where it stands, asked only for a case escape.
sub quote_text {
  my ($str, $unicode) = @_;

  # The operator, the two delimiters and what stands between them.
  my ($op, $open, $content, $close) =
      $str =~ /\A(['"])(.*)\1\z/s ? ($1 eq '"' ? 'qq' : 'q', $1, $2, $1)
    : $str =~ /\A(qq?)\s*(\S)(.*)(\S)\z/s ? ($1, $2, $3, $4)
    : return undef;
  my %closer = ('{' => '}', '(' => ')', '[' => ']', '<' => '>');
  return undef if $close ne ($closer{$open} // $open);
  return Pl::InterpScan::single_quoted_value($content, $open, $close) if $op eq 'q';
  $content = Pl::InterpScan::undelimit($content, $open, $close);

  # Escapes and the case-changing escapes, in ONE scan of the source (#2441)
  return _apply_case_escapes($content,
    $content =~ /\\[ULulF]/ && $unicode ? $unicode->() : 0);
}

# Build a CL string literal, escaping surrogate and non-character codepoints
# that can't be embedded in a UTF-8 source file.  The form twin returns a
# plain "…" atom, or ['concatenate', "'string", …] with ['string',
# ['code-char', N]] parts for the bad codepoints; the text entry is its
# exact flat print (E2: gen_leaf_form embeds the form, text callers keep
# their bytes).
#
# A code point ABOVE U+10FFFF is a third case and not an escaping problem at
# all: SBCL's char-code-limit is #x110000, so no CL character holds it and
# `(code-char N)` is NIL.  perl's own extended UTF-8 does hold it, and emitting
# it raw wrote the pre-2003 five/six-byte form — bytes SBCL's UTF-8 reader
# rejects, which killed the WHOLE FILE rather than the one expression (#419:
# t/re/pat.t's 1263 perl rows measured as 0).  Such a part becomes
# ['p-unrepresentable-char', N]: a form that READS, and dies where the value
# would have been used, naming the code point (docs/not-supported.md
# "Code points above U+10FFFF (perl's extended UTF-8)").
#
# The two classes are exact complements over the whole code-point range, so a
# character is either in a $SAFE_CHARS run or gets its own part:
#   $BAD_CHAR_RE  = surrogates | U+FFFE/U+FFFF | anything > U+10FFFF
#   $SAFE_CHARS   = everything else
our $BAD_CHAR_RE = qr/[\x{D800}-\x{DFFF}\x{FFFE}\x{FFFF}]|[^\x{0}-\x{10FFFF}]/;
our $SAFE_CHARS  = qr/[\x{0}-\x{D7FF}\x{E000}-\x{FFFD}\x{10000}-\x{10FFFF}]/;
use constant MAX_CL_CODEPOINT => 0x10FFFF;   # SBCL char-code-limit - 1

# PUBLIC (s435): the tree's ONE string-literal escaper, and the only code
# that renders the uni/ corpus's unrepresentable characters.  Named without
# the underscore because Pl/Parser.pm's drop form calls it across the module
# boundary -- it escapes the dropped statement's own source text.
sub cl_string_literal { Pl::CLForm::to_flat(_cl_string_literal_form(shift)) }

# THE SLOTS THAT ARE NOT EVALUATED (task #1212).  `p-let`'s `:perl` fact and
# `p-sub`'s `:prototype` sit inside a plist the macro READS as a literal list
# (ir-spec §2b.2a, §5.1); a `(p-esc …)` there would be a two-element sublist
# where a consumer expects a string, so those two slots keep the plain literal
# — a control character in them stays raw, as it always was, and is harmless
# because nothing line-oriented indexes a facts plist.  Named so the exception
# is visible at the call site instead of being a silent property of one writer.
sub cl_string_datum {
  my $content = shift;
  $content =~ s/\\/\\\\/g;
  $content =~ s/"/\\"/g;
  return qq{"$content"};
}

# ── THE CONTROL-CHARACTER RULE (task #1212; ir-spec §1, review §3.2) ──────
# A literal holding a character below 0x20 goes out as `(p-esc "…")`, whose
# payload spells those characters with the data form's escape alphabet
# (backslash-n / -t / -r / -uXXXX, backslash and quote doubled).  CL string
# syntax has no `\n`, so the alternative is a REAL newline inside the quotes,
# which is what made an emitted file non-line-oriented (a grep hit half a
# string, a diff split literals across hunks).  `p-esc` is a macro that
# decodes at macroexpansion time, so the compiled code holds the same constant
# and the run is unchanged.
#
# Emitted ONLY for content that needs it: without a control character the
# literal is exactly the string it always was, which is what keeps the
# flag-day's diff explainable file by file.
my %ESC_NAMED = ("\n" => 'n', "\t" => 't', "\r" => 'r');

sub _needs_esc { return $_[0] =~ /[\x00-\x1f]/ ? 1 : 0 }

# The payload of a `(p-esc …)` for CONTENT: the escape alphabet applied, then
# the ordinary CL-literal escaping of the result (so the reader hands `p-esc`
# the payload verbatim).  Order matters — the backslash doubling must happen
# BEFORE the control characters become backslash sequences, or their own
# backslashes would be doubled too.
sub _esc_payload {
  my ($content) = @_;
  $content =~ s/\\/\\\\/g;
  $content =~ s/([\x00-\x1f])/ $ESC_NAMED{$1} ? "\\$ESC_NAMED{$1}" : sprintf('\\u%04X', ord $1) /ge;
  # Now the CL-literal layer: the payload's own backslashes and quotes.
  $content =~ s/\\/\\\\/g;
  $content =~ s/"/\\"/g;
  return qq{"$content"};
}

# A safe RUN of characters as an emitted piece: `(p-esc …)` when it holds a
# control character, a plain literal otherwise.  Used for the whole literal
# and, in the #419 split below, for each safe run.
sub _string_piece {
  my ($safe) = @_;
  return ['p-esc', _esc_payload($safe)] if _needs_esc($safe);
  $safe =~ s/\\/\\\\/g;
  $safe =~ s/"/\\"/g;
  return qq{"$safe"};
}

sub _cl_string_literal_form {
  my $content = shift;
  # Characters invalid in UTF-8: surrogates U+D800-U+DFFF, and non-chars U+FFFE/U+FFFF
  # (and the pattern repeats at every 0x10000 boundary: U+1FFFE, U+1FFFF, etc.)
  if ($content !~ $BAD_CHAR_RE) {
    return _string_piece($content);
  }
  my @parts;
  while (length $content) {
    if ($content =~ /\A((?:$SAFE_CHARS)+)/s) {
      push @parts, _string_piece($1);
      $content = substr($content, length($1));
    } else {
      my $cp = ord(substr($content, 0, 1));
      # A bad code point is a bare INTEGER part: `p-literal-string` reads an
      # integer as a code point and a string as a piece.  The old spelling,
      # ['string', ['code-char', N]] inside a ['concatenate', "'string", …],
      # put four CL host names AND a quoted host type designator in the IR
      # (#1175 family 3; the `'string` is also one of #1176's three meanings).
      push @parts, $cp > MAX_CL_CODEPOINT
        ? ['p-unrepresentable-char', $cp]
        : $cp;
      $content = substr($content, 1);
    }
  }
  return @parts == 1 && !ref($parts[0]) && $parts[0] =~ /\A"/
         ? $parts[0]
         : ['p-literal-string', @parts];
}


1;
