# Shipped modules: how `use Module` is resolved

When a program says `use Foo` or `require Foo`, PCL usually does what perl
does: it finds `Foo.pm` on `@INC` and compiles it like any other Perl
source. A few modules cannot be loaded that way, mostly because their real
implementation is C (XS). For those, PCL ships a replacement written in
plain Perl, in [`lib/`](../lib). This page says how a module is resolved,
which replacements exist and why, and where a new one belongs.

## How `use Foo` is resolved

Checked in this order (`p-use` in `cl/pcl-runtime.lisp`):

1. **Lexical pragmas** (`strict`, `warnings`, `feature`, `utf8`, `integer`
   and a few more): nothing is loaded. PCL handles them in the compiler.
2. **`XSLoader`, `DynaLoader` and `Carp::Heavy`**: recorded in `%INC` as
   loaded, and nothing is run (`*p-xs-only-modules*`).
3. *(No step of its own since s555ae.)* `Test::More`, `Test::Simple`,
   `Test::Builder` and `Test::Builder::Module` are ordinary must-win
   replacements in `lib/` (step 4).  They are Perl over a Lisp kernel,
   `cl/pcl-test.lisp`, which `lib/Test/Builder.pm` loads
   (`docs/tap-assertion-audit.md` "The boundary").  The Test2 family runs as
   perl's own text.
4. **A replacement marked `# pcl-shim: must-win`** in its header is used
   without searching `@INC` at all. The marker is on the replacements whose
   real module cannot run under PCL: every XS module in the first table
   below, `Test::More`, and `Carp` and `Math::BigInt::Calc` (perl's own
   copies were measured failing under PCL: `croak` undefined, and a hang).
   So a `PERL5LIB` holding perl's real `List/Util.pm`, which a local::lib
   often does, cannot break a program.
   A version requirement the shim's `$VERSION` does not meet is held against
   the copy the shim displaced on `@INC`, whose literal version line is read,
   never run; when it meets the requirement the shim takes that version
   (#6711, ir-spec 9.0d), so a distribution that needs a newer dual-life
   module than perl's core copy loads where that copy is installed.
5. **Everything else** is looked up on `@INC`, which has perl's order: the
   `-I` directories, then `PERL5LIB`, then PCL's `lib/`, then perl's own
   library directories. A replacement in `lib/` therefore wins over the
   installed module of the same name, and a user's own `-I` copy wins over
   the replacement, as it would under perl. The file found is compiled and
   cached like the program itself ([`caching.md`](caching.md) §2).
6. **An XS module with no replacement** (its `.pm` is found, but it needs a
   compiled `.so`) fails the way a missing module fails in perl: with
   "Can't locate ...", which is what optional-XS wrappers on CPAN expect. The
   experimental XS bridge can build some real XS distributions; see
   [`STATUS.md`](STATUS.md#xs).

`pack`, `mro::` and `warnings::` functions are not loaded through `use` at
all: they are runtime extensions that load on first call
([`extensions.md`](extensions.md)).

## What is in `lib/`

As of 2026-10-17, `lib/` holds 39 modules (not counting the facts overlays). Each file's header comment says
in detail why it exists.

**The real module is XS; this one is plain Perl:**

| module | notes |
|---|---|
| `List::Util`, `Scalar::Util`, `Sub::Util` | the functions and prototypes, in Perl |
| `POSIX` | perl 5.40.3's export lists restricted to what the shim defines -- 694 of perl's 766 names (s543z, #5506): the C99 math functions through ONE runtime primitive, `builtin::libm(NAME, C-SIGNATURE, ARGS)` (libm's own bits; docs/ir-spec.md "Host libraries -- the C math library"), the classification macros in Perl, every constant with its x86_64 Linux / glibc value (one `use constant`), perl's `%reimpl` wrappers over core builtins, perl's C-specific refusals (`strcpy` & co. die at the import and the call with perl's advice); `strftime` normalises the fields by arithmetic and reads the zone only for `%z` `%Z` `%s` (s540e #4991).  The 72 names left out (the classes, the signal masks, sysconf, termios, raw descriptor I/O, process identity, locale-dependent strings, NaN payloads, `fesetround`) are listed in [`not-supported.md`](not-supported.md) ns-posix; the 47 builtin-named EXPORT_OK names (`time`, `abs`, ...) are pushed from a separate list, so the parser does not take them for subs every importer knows |
| `Fcntl`, `Socket` | constants and functions |
| `Cwd` | `cwd` and `getcwd` use PCL's built-ins; `abs_path` and `realpath` resolve symlinks in Perl |
| `Time::HiRes` | plain Perl over four small runtime primitives (a clock, a sleep, and their resolution) |
| `MIME::Base64` | the module in Perl over two runtime primitives (s540e, #4990): `builtin::base64_encode(BYTES, EOL)` / `builtin::base64_decode(STRING)` do the transform and the 76-column line shape; the shim keeps the prototypes, the `$eol` default, the croak, the length functions and the url variants |
| `Unicode::Normalize` | perl 5.40.3's 1.32 export lists over three runtime primitives (s552d, #6647): `builtin::unicode_normalize(FORM, STRING)` (SBCL's `sb-unicode:normalize-string`, Unicode 15.0 as perl's), `unicode_combining_class`, `unicode_composite`; `decompose` / `reorder` / `compose` / `composeContiguous` / `FCD` / `FCC` / `checkFCD` / `splitOnLastStarter` / the partial forms in Perl from perl's own definitions.  Differs: perl's MAYBE from `checkNFC` / `checkNFKC` / `checkFCC` is a definite YES / NO; `getComposite` and the `is*` properties die when called (not-supported.md ns-unicode-normalize) |
| `Clone` | `clone($ref [, $depth])` in Perl (#3826, s526w1): the walk of Clone.xs (deep copy, re-bless, CODE / GLOB / Regexp shared, cycles kept, depth limit), byte-identical output to the XS 0.47 on the guard program -- HTTP::Headers needs it |
| `Digest::MD5`, `Digest::SHA` | every digest, HMAC and the OO interface, byte-identical to the XS modules (#2947, s514a); written fresh; SHA in plain Perl, every 32-bit step masked, SHA-512 kept in 32-bit halves -- about 640x (SHA-256) and 2000x (SHA-512) slower than XS on 1 MB (s514a).  MD5's digest is the runtime's since s540e (#4988): `builtin::md5_digest` / `builtin::md5_update` over SBCL's `sb-md5` (the module cache already loads it), ~7 us per KB against 356 us in Perl; the shim keeps the API, the object as plain data and the padding; `context`, `getstate`/`putstate` and partial-byte `add_bits` die by name (see [`not-supported.md`](not-supported.md)) |
| `Storable` | perl's own binary format in both directions (#2948, s514a): `freeze`/`nfreeze`/`thaw`/`dclone`/`store`/`nstore`/`retrieve`/`*_fd`/`lock_*`; sharing, cycles, blessed, regexps, tied containers; byte-identical to perl for canonical structures except booleans and upgraded latin-1 strings.  Hooks (`STORABLE_freeze`), CODE and GLOB items die by name (see [`not-supported.md`](not-supported.md)).  `dclone` COPIES DIRECTLY since s540e (#4989) through `builtin::deep_copy` (an iterative walk: sharing, cycles, blessings, the canonical scalar forms a round trip gives); hooks, `$Storable::canonical`, CODE, globs, regexps, tied / magic / dual values and structures deeper than 1,000 levels keep freeze + thaw |
| `Encode`, `PerlIO::encoding` | `Encode` (task #2946): plain Perl over three runtime primitives -- `builtin::encode_octets` / `decode_octets` (string <-> octets through the codec table `:encoding(NAME)` layers use, stopping at the first failure and returning its position) and `builtin::encoding_known`.  Covered: `encode` `decode` `encode_utf8` `decode_utf8` `from_to` `is_utf8` `_utf8_on` `_utf8_off` `find_encoding` `find_mime_encoding` `clone_encoding` `define_encoding` `resolve_alias` `encodings` `perlio_ok`, the constants and tags, and every CHECK mode (FB_DEFAULT, FB_CROAK, FB_QUIET, FB_WARN, FB_PERLQQ, FB_HTMLCREF, FB_XMLCREF, LEAVE_SRC, STOP_AT_PARTIAL, a CODE ref) with perl's substitution and message rules; strict `UTF-8` (no surrogates, no noncharacters) vs lax `utf8`.  Encodings: whatever SBCL has a codec for -- UTF-8, UTF-16/32 (LE, BE, and the BOM forms, written in the shim), UCS-2, ASCII, ISO-8859-1..16, cp125x, the DOS code pages, KOI8-R/U, MacRoman, Shift_JIS, EUC-JP, GBK, cp932 (s539a, #4167).  Perl's own pure-Perl `Encode::Encoding` and `Encode::MIME::Name` are reused.  DIES `Unknown encoding 'NAME'`, and `resolve_alias` / `find_encoding` both answer undef (an encoding with no codec is not advertised, #4167): big5, euc-kr, cp949, iso-2022-*, the MIME-* encodings (see [`not-supported.md`](not-supported.md)).  NOT perl's: `is_utf8` is 1 for every string (no UTF-8 flag, #1389); a CHECK on a read-only literal does not die; a croak carries no location (#233); the in-place remainder is lost when the caller's variable is a raw slot (#3060); `utf8_upgrade` / `utf8_downgrade` / `is_8bit` / `is_16bit` are listed in `@EXPORT_OK` and, as in perl's Encode 3.x, not defined.  `PerlIO::encoding`: a stub with perl's `$fallback`; the layer itself is the runtime's |
| `File::Glob` | `bsd_glob` / `csh_glob`, the `GLOB_*` constants, `GLOB_ERROR`, `$DEFAULT_FLAGS`, the `:glob` / `:bsd_glob` / `:case` / `:nocase` / `:globally` tags (#3160, s514e): plain Perl over the ONE runtime glob engine `builtin::bsd_glob`, which is also CORE::glob's (csh flags: brace expansion, backslash quoting, case-insensitive order, `.`/`..`).  Flags: BRACE NOCASE MARK NOCHECK NOMAGIC QUOTE TILDE NOSORT ALPHASORT ERR; `GLOB_ALTDIRFUNC` and `GLOB_LIMIT` die by name.  `:bsd_glob` overrides the caller's `glob()` and `<*.c>`.  A facts overlay (`lib/PCL/Facts/File/Glob.pm`) carries the constants' `()` prototypes.  csh_glob's quotes and word splitting are perl's (#490, s556l).  NOT perl's: the per-call-site scalar iterator (#489).  `Compress::Zlib` and the IO::Compress family load since s517b (the Compress::Raw::Zlib shim, #3161) |
| `Compress::Raw::Zlib` | **TEMPORARY: libz via sb-alien until pclxs provides Compress::Raw::Zlib (USER s516).**  The module's API in Perl (#3161, s517b) -- `Compress::Raw::Zlib::Deflate` / `Inflate` -> `deflateStream` / `inflateStream` with `deflate` `flush` `deflateReset` `deflateParams` `deflateTune` `inflate` `inflateSync` `inflateReset` `set_Append` and the accessors, `_deflateInit` / `_inflateInit` (what Compress::Zlib calls), the Z_* status dualvars, `crc32` `adler32` `*_combine`, `zlib_version`, the constants and export lists, `-AppendOutput` `-ConsumeInput` `-LimitOutput` `-Bufsize` `-WindowBits` (zlib / raw / gzip / auto) `-Dictionary` -- over one `builtin::zlib_*` primitive per zlib function (docs/ir-spec.md "Host libraries"): zlib's own bytes, so output is byte-identical to perl's on the same libz.  Compress::Zlib, IO::Compress::Gzip / IO::Uncompress::Gunzip and IO::Zlib run unchanged over it; three facts overlays (`lib/PCL/Facts/IO/Compress/{Gzip,Zlib,Zip}/Constants.pm`) carry their constants' `()` prototypes.  What pclxs replaces: this whole file (the real XS module then loads) and the zlib primitives.  `InflateScan` dies by name; a box without libz dies at `use` ([`not-supported.md`](not-supported.md)) |
| `attributes` | perl's Perl half over the runtime's ONE sub-attribute record (#3162, s514e): `get` (lvalue, method, const -- never the prototype), `reftype`, `use attributes PKG, \&f, LIST` (prototype(...) sets the prototype registry; lvalue/method recorded), MODIFY_/FETCH_CODE_ATTRIBUTES, "Invalid CODE attribute".  A named sub's attributes travel as the p-sub `:attributes` fact, an anonymous sub's as a `__pcl_set_attributes` wrap; a non-builtin one goes through `attributes->import` as in perl.  Setting `lvalue` at run time is recorded and ANNOUNCED (the lowering does not change); variable attributes are not ([`not-supported.md`](not-supported.md)) |
| `Hash::Util` | the restricted-hash functions (#3163, s514e): `lock_keys` `unlock_keys` `lock_keys_plus` `lock_value` `unlock_value` `lock_hash` `unlock_hash`, the `_ref_` / `_hashref` / `_recurse` forms, `legal_keys` `hidden_keys` `all_keys` `hash_locked` `hash_unlocked` (and ref forms), `hv_store`.  A restricted hash is a HIDDEN TIE of the shim's own class (`builtin::hide_tie`; `tied` answers undef as in perl), so the element fast paths pay nothing; access to a restricted hash costs a method call.  `bucket_ratio` `num_buckets` `used_buckets` `bucket_info` `bucket_array` `bucket_stats` `hash_seed` `hash_value` `hash_traversal_mask` answer placeholders and announce ([`not-supported.md`](not-supported.md)) |
| `Hash::Util::FieldHash` | field hashes without XS (s552c, #6634): `fieldhash` `fieldhashes` `idhash` `idhashes` `id` `id_2obj` `register` as perl's -- a HIDDEN TIE of the shim's own class whose reference keys are stored under their `refaddr`, a field hash registering the object a store keys by.  The entries of a freed object are never deleted (PCL keeps no reference counts): [`not-supported.md`](not-supported.md) ns-fieldhash-no-gc |
| `B` | the parts of perl's interpreter-internals module CPAN code was measured to call (#3281, s518e): `perlstring` / `cstring` (pure Perl, byte-identical to perl over every byte value and wide strings -- generated code is eval'ed), `class`, `safename`, the `SVf_*` / `CVf_*` constants, and `svref_2object` answering from two runtime facts -- `builtin::sub_name` (the name a sub was DEFINED under, recorded at `p-sub` install) and `builtin::created_as_integer` beside `created_as_number`/`_string` (a scalar's SV class and IOK / NOK / POK / ROK `FLAGS`).  Every other function, constant and object method dies naming itself; `->XSUB` is 0 for every sub; an anonymous sub's package is not recorded.  `B::Deparse` (`lib/B/Deparse.pm`) dies at `require`.  See [`not-supported.md`](not-supported.md) "B" |
| `IO` | the XS half of `IO::Handle` and of `IO::Poll` (its `POLL*` bits and `_poll`, s552d); `blocking` is real since s552d (`builtin::blocking`, #2011); `sync` is fsync(2) since s555f (`builtin::fsync`, #7446); `ungetc` dies by name, since it needs a pushback PCL does not have |
| `indirect`, `multidimensional`, `bareword::filehandles` | the compile-time checks `no indirect;` and its two siblings turn on, three CPAN XS modules (#6842, s552i): nothing to do for the valid programs PCL compiles, so `import` and `unimport` are empty; they exist because `no MODULE` loads its module, as perl does |
| `mro` | C3 method resolution only, which is what PCL's object system always uses (see "`mro` pragma" in [`not-supported.md`](not-supported.md)) |
| `version` | version parsing in Perl |

**The real module is Perl, but PCL cannot run it unchanged:**

| module | why |
|---|---|
| `B::Hooks::EndOfScope` | a CPAN module, both implementations stand on what PCL does not have (s552c, #6634): the XS one on Variable::Magic, the pure-Perl one on `%^H` and field-hash garbage collection.  `on_scope_end` queues its block on the runtime's end-of-compile queue (`builtin::queue_end_of_compile`, docs/ir-spec.md 9.0a) -- the block runs when the FILE compiling at the time has compiled, not its innermost block ([`not-supported.md`](not-supported.md) ns-scope-end-is-unit-end); its `on_scope_end (&)` prototype is read from the shim itself (the prototype walk never skips a shim that declares a prototype, s552c #6645).  Must-win |
| `Carp` | the real one needs call-stack introspection PCL does not fully model. `croak` and `carp` keep the message but do not append " at FILE line N" |
| `constant` | reached only by an explicit `require constant` + a run-time `constant->import(...)` / `import constant LIST` (`use constant` is lowered by the compiler and never loads it, #1506): the real one installs its helper constants by storing a scalar ref into its own stash (perl's proto-constant-sub rule), which PCL does not model.  Installs `sub NAME () { VALUE }` into the caller -- `NAME => VALUE`, a list constant, the hash form; the 1.21+ name refinements are not there |
| `Config` | a fixed set of values for 64-bit Linux with SBCL |
| `Data::Dumper` | perl's own 2.189 file with the XS half written in Perl (s554v, #2955): `Dumper.xs` asks whether a value IS a string, the pure-Perl half decides by a regex, so a digit string (split fields, captures, `@ARGV`) printed bare where perl quotes it and an integer of ten characters (`Dumper(time)`) quoted where perl prints it bare.  `Dumpxs` runs the file's own walk with the XS rule (`_xs_scalar`), over `builtin::created_as_integer` / `created_as_string` and `builtin::used_as_number` (a string in a box that was read as a number: perl's IOK, bare); `Useperl` is 0 as in perl, and 1 keeps the pure-Perl rule.  Left: a RAW string used as a number, and integral floats (#7370).  Not must-win: a `-I` copy is used as it is |
| `diagnostics` | a no-op pragma (s545c, #5889): the real one compiles a ~1,100-arm sub generated from `perldiag.pod` through `eval STRING`, which exhausts SBCL's compiler heap.  Sets `$^W` as perl's import does, keeps `enable` / `disable`, accepts the flags; the explanations on STDERR are not printed ([`not-supported.md`](not-supported.md) `ns-diagnostics-explanations`) |
| `Errno` | the real one installs its constants through a symbol-table loop; these are the same constants, generated from perl |
| `English` | the real one aliases names with glob assignments PCL cannot compile |
| `File::Spec`, `File::Spec::Unix`, `File::Spec::Functions` | perl's shape since s555l (#7424): `File::Spec` is a thin class whose `@ISA` is `File::Spec::Unix`, and `lib/File/Spec/Unix.pm` holds every method, each calling the others through its invocant, so a subclass that overrides one is honoured (#4582).  The other platform classes are not shipped: `require File::Spec::Win32` (`Cygwin`, `OS2`, `Mac`, `Epoc`, `AmigaOS`) loads perl's own file and inherits this Unix class; `File::Spec::VMS` fails for want of `VMS::Filespec`, as under perl.  `canonpath` returns a path its six substitutions cannot touch (and such a path plus the one trailing slash `catdir` adds) at once (s540e, #4985) |
| `IO::Handle` | the real file with `autoflush`, `printflush` and `binmode` changed: the real `autoflush` restores the selected handle from a `DESTROY` method, which PCL never calls (see below) |
| `Package::Stash::PP` | a CPAN module (Package::Stash's pure-Perl backend): it aliases a scratch stash to the package's and reads globs back out of the stash hash, which PCL's stash views cannot do (ns-live-stash-hashes).  PCL's own implementation of the API in plain Perl over symbolic references (s552c, #6634); the real `Package::Stash` front and Module::Implementation still load and pick it.  What differs: [`not-supported.md`](not-supported.md) ns-package-stash-pp.  Must-win |
| `Try::Tiny` | the real one runs `finally` blocks from a `DESTROY` method; this one calls them directly at the same points |
| `Math::BigInt::Calc` | see below |
| `warnings` | the query and emit functions (`warnings::enabled` and the rest), with every category reported as enabled; `use warnings` itself is a pragma and never loads it |
| `Test::Builder` | perl's interface over PCL's TAP kernel (s555ae, #7671); perl's own is a front of the Test2 stack, 45 files at every start.  In a program that loads the Test2 stack it becomes perl's own.  Must-win |
| `Test::More`, `Test::Simple`, `Test::Builder::Module` | perl's interface over that `Test::Builder`; `use_ok`'s IMPORT-DIRECTIVE fact ("The import-directive fact" below; #4881) is in Test::More.  Must-win |
| `Test2::API`, `Test::Builder::Tester`, `Test::Tester` | perl's own files, loaded by the shim (`builtin::load_displaced`); the shim only puts the Test2 stack under Test::Builder first.  Must-win |

## Where a new replacement belongs

Prefer a `.pm` in `lib/` whenever the module can be written in Perl: it is
compiled like user code, there is no Lisp to maintain, and it follows the
project's layer rule (module behaviour lives in `lib/`, never in the
compiler or the runtime). When a module needs something no Perl can say (a
clock, a system call), split it: add the small primitive to the runtime,
and write the rest of the module in Perl on top of it. `Time::HiRes` is the
pattern to copy: four primitives in the runtime, everything else in
`lib/Time/HiRes.pm`.

Only a module that cannot be written in Perl at all belongs in Lisp, as an
extension loaded with `p-load-extension` ([`extensions.md`](extensions.md)).

A `lib/` replacement is an ordinary module as far as caching goes: a
script's dependency manifest covers it, so editing it re-transpiles the
programs that use it ([`caching.md`](caching.md) §2).

## Replacements that work around a gap in PCL

Most of `lib/` stands in for XS. Some files are instead near-verbatim copies
of the real pure-Perl module, patched only to avoid a place where PCL
behaves differently from perl. Each should be deleted once PCL closes the
gap:

| file | the gap | the patch | delete when |
|---|---|---|---|
| `lib/IO/Handle.pm` | PCL never calls `DESTROY`, so `SelectSaver` never restores the selected handle | `autoflush` and `printflush` save and restore the selection explicitly | `DESTROY` runs at scope exit |
| `lib/Try/Tiny.pm` | the same: `finally` blocks run from `DESTROY` | `finally` blocks are called directly | `DESTROY` runs at scope exit |
| `lib/charnames.pm` | perl's own `_charnames.pm` reads `unicore/Name.pl` with `do`, ONE 1.1 MB string literal, past PCL's limit for a top-level form, and keeps its options in a lexical `%^H` | every `\N{NAME}` is resolved by perl's own charnames at transpile time (ir-spec §3.2g); `import` keeps the options per calling file, and `viacode` / `vianame` / `string_vianame` read the same `unicore/Name.pl` from `@INC` as TEXT, at the first look-up (s556l, #5643; s543y, #1494) | PCL can load a form that large and has a lexical `%^H` |
| `lib/Math/BigInt/Calc.pm` | the real module detects the platform's integer size with loops that run until a product loses precision. PCL's integers never lose precision (see "Integers are unbounded" in [`not-supported.md`](not-supported.md)), so the loops never end and loading hangs | the two loops are replaced by the values perl computes on this platform (`BASE_LEN = 9`, `USE_INT = 1`), which are correct at any size because PCL's arithmetic is exact; the file's header has the details | PCL gains a native-precision mode, or Math::BigInt stops probing |

**General rule:** any CPAN module that probes the platform's numeric
precision with a loop (multiply until inexact, shift until zero) will hang
under PCL's unlimited-precision integers, and a patched copy in `lib/` is
the per-module way out.

## Facts overlays: `lib/PCL/Facts/` (task #2878)

**What it is.** Some modules install a sub, or give it a prototype, only by
RUNNING code at load time: a glob-assign loop over a list of names
(File::Path's `_IS_VMS`), a string `eval` that builds a sub (Capture::Tiny's
`capture`, Text::Wrap's `REGEXPS_USE_BYTES`), a computed export list
(`@EXPORT_OK = keys %api`).  A static parse cannot see any of it, so a later
bareword call is read wrong: `_IS_VMS + 1` as a list-operator call,
`capture { ... }` not as a block-form call.  A facts overlay supplies those
facts in advance, in perl's own syntax for them: FORWARD DECLARATIONS.  It
replaces nothing -- the real module still runs and installs the real sub, so
every VALUE stays the module's -- and it defines nothing at run time.

**Where it lives.** The overlay of module `Foo::Bar` is the module
`PCL::Facts::Foo::Bar`, i.e. the file `PCL/Facts/Foo/Bar.pm` under any root
of the search list (the program's `-I`, `PERL5LIB`, `use lib` dirs, PCL's own
`lib/`, perl's directories), found by the same resolver as every module,
first hit wins.  PCL's shipped overlays are in `lib/PCL/Facts/` (the
installer copies `lib/`); a test fixture keeps its own under its `-I` root
(`Pl/t/lib/PCL/Facts/`).  For a module's OWN unit the root the module was
found in is tried first.  A module without an overlay costs one failed
lookup.

**What it may contain** (anything else DIES naming the file and line -- an
overlay is declarations, never code):

    package Foo::Bar;                    # FIRST, the module's own name
    package Foo::Bar::Other;             # then any package its FILE declares (#3521);
                                         #   the declarations after it are recorded there
    sub NAME (PROTO);   sub NAME;        # forward declarations, no body
    sub NAME (PROTO) :pcl_import_directive;   # + the import-directive fact (below)
    our @EXPORT = qw(...);  our @EXPORT_OK = qw(...);
    our %EXPORT_TAGS = (tag => [qw(...)], ...);
    our $NAME :pcl_script_dir;  sub NAME :pcl_compile_time;   # the compile-time facts (below)
    1;                                   # plus comments and POD

**The readability rule.** Every declaration group carries a comment saying
what the real module does and why a static parse cannot see it:

    package File::Path;
    # File::Path installs these four at BEGIN time in a loop over a name list
    # (`*{"_IS_\U$_"} = $^O eq $_ ? sub () { 1 } : sub () { 0 }`), which a
    # static parse cannot see.  The declaration supplies the prototype; the
    # module supplies the value.
    sub _IS_VMS ();  sub _IS_MACOS ();  sub _IS_MSWIN32 ();  sub _IS_OS2 ();
    1;

**The merge rule.** `Pl::Parser::_extract_module_prototypes` reads the
overlay through the SAME walk that reads the module's source and merges the
two: an overlay prototype fills an ABSENCE; the export lists and tags are
UNIONED (an import list's `:tag` / `:DEFAULT` expands through them).  A
shim of PCL's `lib/` whose header says `# pcl-shim: no-parse-facts` is not
walked (a compile-time cost: `Carp`, `Data::Dumper`) and gets the overlay's
facts alone.  The skip is that file's own claim (its subs carry no prototype;
checked by `Pl/t/module-prototype-scan-01.t`), never a list of names: until
s556j a list of prefixes skipped a user's own `IO::Util` too (#8656).  The facts then reach call sites through the two
existing paths: a `use` registers them at its own position (#2871, so a call
ABOVE the `use` does not see them), and the module's own unit registers
them at its `package` statement.  The overlay's bytes (or "none") are part of
the prototype cache key, and a FOUND overlay is a dependency of every cached
walk, script manifest and module sidecar, so editing or deleting one
re-transpiles what it affects.  An absent overlay is deliberately not
recorded (it would put a `missing:` entry for every module into every
manifest, re-probed at every cached start-up), so a NEW overlay for a module
already in the cache takes effect at the next generation bump -- a shipped
overlay arrives with one -- or after the cache is cleared.

**The conflict rule.** If the module's source declares the same name with a
DIFFERENT prototype, the transpile dies naming both files -- on the `use`
path and when the module file itself is transpiled (its own unit; #2954
made that path fire, Pl/t/facts-overlay-01.t row 7): the overlay is
wrong (or the module changed under it) and must be fixed, never preferred.

**How to add one.** (1) Find the name: the #2610 detector
(`PCL_DETECT_TABLE=1 PCL_DETECT_LOG=FILE`, `detector-measurement-s513d.md`)
logs every call site whose parse a compile-time install contradicted, with
the installed prototype.  (2) Read the real module to see what installs it
and with which prototype.  (3) Write `lib/PCL/Facts/<Module/Path>.pm` with
the declaration and its comment; `tools/tag-license` it.  (4) Re-run the
detector: the name must be GONE from the log -- if it is still there as a
disagreement, the overlay's prototype is wrong.  Shipped today: File::Path,
Sub::Quote, Moo::_Utils, IO::Socket::UNIX, Text::Wrap, Capture::Tiny, File::Glob, Mojo::Util
(#6849: `steady_time ()`, installed by a call at load time),
IO::Compress::Base::Common (s515a, #3205; written while the prototype walk skipped
every `IO::` module by name -- since s556j it reads the real file, and the overlay
only agrees with it).

### The import-directive fact (task #4881, ruled s541)

**What it is.** A sub whose CALL imports from the module its first argument
names, as `use MODULE LIST` would -- Test::More's `use_ok`.  Run in a BEGIN
block (`BEGIN { use_ok('IO::Compress::Gzip::Constants') }`, 146 CPAN test
files) it imports at BEGIN time, so perl parses the rest of the file with
those imports: `GZIP_MIN_HEADER_SIZE + 1 .. N` is a `()` constant plus one.
A static parse that does not know this reads the constant as a list-operator
call that swallows `+ 1 .. N` (IO-Compress `cz-03zlib-v1.t`: four loops ran
once, 72 rows never emitted).

**How it is declared** (the DATA, with the module's declarations -- never a
name in `Pl/` or `cl/`, rule 9a): a forward declaration carrying the
attribute `:pcl_import_directive`, in a prototypes-only shim or a facts
overlay -- files only PCL reads, since perl rejects an unknown attribute
("Invalid CODE attribute"):

    sub use_ok ($;@) :pcl_import_directive;      # lib/Test/More.pm

In an overlay it may stand beside the module's own declaration of the same
sub: the fact is added to that record (it is not part of the prototype's
shape, so it is no conflict).  The fact travels with the prototype record
through every merge.

**The mechanism** (`Pl::Parser2::_import_directive_uses`, keyed on the fact):
a call, as a statement directly in a BEGIN block's body, of a sub whose
record carries it, with a LITERAL module name first, is `use MODULE LIST` at
that statement FOR THE PARSE FACTS ONLY -- prototypes, `()` constants,
block-form arguments, through the same merge a `use` takes.  Shapes:
`NAME('M', LIST)` alone or as the first operand of `||` / `or` / `&&` /
`and`, and the paren-less `NAME 'M', LIST;`.  Nothing is emitted from it: the
call still runs and loads the module.  Outside a BEGIN the call runs after
the parse, so it has no effect (perl sees no import there either); a
non-literal first argument has no effect and no die.  Guards:
`Pl/t/facts-overlay-01.t` rows 12-18 (a fixture module with its own
directive sub, `Pl/t/lib/DirectiveFix.pm` + its overlay, and the real
`BEGIN { use_ok(...) }` shape).

### The compile-time facts (task #3201, s556g)

**What they are.** perl runs `use lib LIST` before it parses the next line, so
the compiler has to know LIST to find the modules below it.  Two facts let it
compute the ordinary spellings (`Pl::IncDirs`), each declared in an overlay:

    our $Bin     :pcl_script_dir;        # lib/PCL/Facts/FindBin.pm
    our $RealBin :pcl_script_real_dir;   # ... with the symbolic links followed
    sub dirname  :pcl_compile_time;      # lib/PCL/Facts/File/Basename.pm

The first two say what a VARIABLE holds; the third says the compiler may RUN
the sub (or class method) in the host perl, because its answer depends on its
arguments and the working directory only.  `:pcl_compile_time` counts only in
an overlay PCL ships: a program's own overlay never makes the compiler run
code.  The name must reach the line as perl would see it: written in full, or
imported by a `use` above it and declared by nothing else.  Shipped: FindBin,
File::Basename, File::Spec, File::Spec::Functions, Cwd.

## Proposed, not built
## Proposed, not built

An earlier version of this page proposed a single provider table
(`*pcl-module-providers*`) and a `cl/modules/` directory for modules
written in Lisp. Neither was built: the one module it was meant for,
`Time::HiRes`, turned out to need only four primitives and is now plain
Perl, and Test::More is a must-win replacement (step 4 above). The proposal is
kept in [`history/shipped-modules-proposal.md`](history/shipped-modules-proposal.md).

## See also

- [`extensions.md`](extensions.md): the runtime extensions (`pack`, `mro`,
  `warnings`, XS) and `p-load-extension`.
- [`caching.md`](caching.md): how modules, including `lib/` replacements,
  are cached.
- `cl/pcl-runtime.lisp`: `p-use`, `*p-xs-only-modules*`, `p-load-extension`.
