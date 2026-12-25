# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# pcl-shim: must-win -- the real module is XS.  This shim is found BEFORE @INC is
# searched, so a PERL5LIB or -I copy of the real module cannot shadow it
# (task #2462, docs/ir-spec.md 9, docs/shipped-modules.md).
#
# POSIX, in plain Perl (task #1997, which folds #1613).
#
# This was a 45-name stub with an EMPTY @EXPORT, so `use POSIX;` exported
# nothing and `use POSIX qw(strftime)` died AT THE IMPORT -- the two commonest
# spellings in scripts.  Nearly all of POSIX's useful surface is arithmetic,
# string work or a core builtin in disguise, so it is written here (rule 9a);
# only what no Perl can say goes through the blessed `builtin::` seam (a signal
# name's number, an immediate exit).
#
# @EXPORT / @EXPORT_OK / %EXPORT_TAGS are perl 5.40.3's own lists RESTRICTED
# to what this file implements (s543z, #5506: read off perl 5.40.3's POSIX.pm
# and its export lists, so every exported name of perl's is either here or in
# docs/not-supported.md ns-posix), and a name that is not implemented stays LOUD
# -- Exporter's "not exported" at the `use`, or "Undefined subroutine" at the
# call.  Never a stub that answers a plausible value (CLAUDE.md rule 12).  The
# C-specific names perl itself refuses (strcpy, malloc, fopen, ...) are perl's
# refusals here too.
#
# NOT IMPLEMENTED, deliberately (see docs/not-supported.md ns-posix): the OO
# classes (SigSet, SigAction, Termios, %SIGRT) and the signal-mask calls, the
# tty/termios functions, sysconf/pathconf/fpathconf and their _SC_*/_PC_*
# names, the raw-descriptor I/O (open/creat/read/write/close/lseek/pipe),
# the process-identity and session calls (setuid/setgid/setsid/setpgid/nice/
# pause/times/uname/ttyname/mkfifo/lchown/abort), the locale-dependent string
# and multibyte functions, the NaN payload functions and fesetround.

package POSIX;
use strict;
use warnings;
use Exporter ();
use Fcntl ();

our $VERSION = '2.20';

sub _croak { require Carp; Carp::croak(@_) }
# perl's XS and %reimpl functions check their argument COUNT first.  The
# check reads `scalar(@_)`, never a bare `@_` operand: under PCL the bare
# array takes the comparison's overload path, ~45 ns a call -- a third of a
# floor() call (#5664).
sub _usage { require Carp; Carp::croak("Usage: POSIX::$_[0]") }
# a constant the platform does not define dies at the CALL, as perl's XS does
sub _no_macro { require Carp; Carp::croak($_[0]) }

# perl's C-specific names (its POSIX.pm %replacement): perl exports them, and
# both the import of one by name and a call of one DIE with perl's advice.
my %C_SPECIFIC = (
    L_tmpnam  => undef,            atexit    => 'END {}',
    atof      => undef,            atoi      => undef,
    atol      => undef,            bsearch   => \'not supplied',
    calloc    => undef,            clearerr  => 'IO::Handle::clearerr',
    div       => '/, % and int',   execl     => undef,
    execle    => undef,            execlp    => undef,
    execv     => undef,            execve    => undef,
    execvp    => undef,            fclose    => 'IO::Handle::close',
    fdopen    => 'IO::Handle::new_from_fd', feof => 'IO::Handle::eof',
    ferror    => 'IO::Handle::error', fflush => 'IO::Handle::flush',
    fgetc     => 'IO::Handle::getc', fgetpos => 'IO::Seekable::getpos',
    fgets     => 'IO::Handle::gets', fileno  => 'IO::Handle::fileno',
    fopen     => 'IO::File::open', fprintf   => 'printf',
    fputc     => 'print',          fputs     => 'print',
    fread     => 'read',           free      => undef,
    freopen   => 'open',           fscanf    => '<> and regular expressions',
    fseek     => 'IO::Seekable::seek', fsetpos => 'IO::Seekable::setpos',
    fsync     => 'IO::Handle::sync', ftell   => 'IO::Seekable::tell',
    fwrite    => 'print',          labs      => 'abs',
    ldiv      => '/, % and int',   longjmp   => 'die',
    malloc    => undef,            memchr    => 'index()',
    memcmp    => 'eq',             memcpy    => '=',
    memmove   => '=',              memset    => 'x',
    offsetof  => undef,            putc      => 'print',
    putchar   => 'print',          puts      => 'print',
    qsort     => 'sort',           rand      => \'non-portable, use Perl\'s rand instead',
    realloc   => undef,            scanf     => '<> and regular expressions',
    setbuf    => 'IO::Handle::setbuf', setjmp => 'eval {}',
    setvbuf   => 'IO::Handle::setvbuf', siglongjmp => 'die',
    sigsetjmp => 'eval {}',        srand     => \'not supplied; refer to Perl\'s srand documentation',
    sscanf    => 'regular expressions', strcat => '.=',
    strchr    => 'index()',        strcmp    => 'eq',
    strcpy    => '=',              strcspn   => 'regular expressions',
    strlen    => 'length',         strncat   => '.=',
    strncmp   => 'eq',             strncpy   => '=',
    strpbrk   => undef,            strrchr   => 'rindex()',
    strspn    => undef,            strtok    => undef,
    tmpfile   => 'IO::File::new_tmpfile', tmpnam => 'use File::Temp',
    ungetc    => 'IO::Handle::ungetc', vfprintf => undef,
    vprintf   => undef,            vsprintf  => undef,
);

sub _c_specific_message {
    my $how = $C_SPECIFIC{$_[0]};
    return "C-specific, stopped" if !defined $how;
    return $$how if ref $how;
    return "$how instead" if $how =~ /^use /;
    return "Use method $how() instead" if $how =~ /::/;
    return "C-specific: use $how instead";
}

{
    no strict 'refs';
    for my $name (keys %C_SPECIFIC) {
        # The CALLER's location, as perl's croak names it: a croak from this
        # anonymous sub would name this file (#5660), and caller is right here.
        *{"POSIX::$name"} = sub {
            my (undef, $file, $line) = caller;
            die "Unimplemented: POSIX::$name(): " . _c_specific_message($name)
              . " at $file line $line.\n";
        };
    }
}

# perl's POSIX::import: a tag may be spelled without its colon, the legacy
# `foo_h' form (`POSIX->import("locale_h")', t/run/locale.t) -- it is
# rewritten to `:foo_h' before Exporter sees it (#4169); a C-specific name in
# the list dies at the `use', after one warning per name (perl's order).
sub import {
    my $pkg = shift;
    s/^(?=\w+_h$)/:/ for my @list = @_;
    my @unimpl = sort grep { exists $C_SPECIFIC{$_} } @list;
    if (@unimpl) {
        warn "Unimplemented: POSIX::$_(): ", _c_specific_message($_) for @unimpl;
        _croak(sprintf("Unimplemented: %s", join(" ", map { "POSIX::$_()" } @unimpl)));
    }
    local $Exporter::ExportLevel = 1;
    Exporter::import($pkg, @list);
}

# ---------------------------------------------------------------- constants

# waitpid(2) flags
sub WNOHANG   () { 1 }
sub WUNTRACED () { 2 }

# Wait-status macros: arithmetic on the status WORD, exactly as <sys/wait.h>
# defines them, so they work on whatever `system`/`waitpid` put in $?.
sub WIFEXITED   ($) { ($_[0] & 0x7f) == 0 }
sub WEXITSTATUS ($) { ($_[0] >> 8) & 0xff }
sub WIFSIGNALED ($) { (($_[0] & 0x7f) + 1) >> 1 > 0 }
sub WTERMSIG    ($) { $_[0] & 0x7f }
sub WIFSTOPPED  ($) { ($_[0] & 0xff) == 0x7f }
sub WSTOPSIG    ($) { ($_[0] >> 8) & 0xff }

sub EXIT_SUCCESS () { 0 }
sub EXIT_FAILURE () { 1 }

# Floating-point limits
sub DBL_MAX     () { 1.7976931348623157e+308 }
sub DBL_MIN     () { 2.2250738585072014e-308 }
sub DBL_EPSILON () { 2.220446049250313e-16 }
sub DBL_DIG     () { 15 }
sub DBL_MANT_DIG () { 53 }
sub FLT_MAX     () { 3.4028234663852886e+38 }
sub FLT_MIN     () { 1.1754943508222875e-38 }
sub FLT_EPSILON () { 1.1920928955078125e-07 }
sub FLT_DIG     () { 6 }
sub LDBL_MAX    () { 1.1897314953572317e+4932 }
sub LDBL_MIN    () { 3.3621031431120935e-4932 }
sub LDBL_EPSILON () { 1.0842021724855044e-19 }

# Integer limits
sub CHAR_BIT  () { 8 }
sub CHAR_MAX  () { 127 }
sub CHAR_MIN  () { -128 }
sub SCHAR_MAX () { 127 }
sub SCHAR_MIN () { -128 }
sub UCHAR_MAX () { 255 }
sub SHRT_MAX  () { 32767 }
sub SHRT_MIN  () { -32768 }
sub USHRT_MAX () { 65535 }
sub INT_MAX   () { 2147483647 }
sub INT_MIN   () { -2147483648 }
sub UINT_MAX  () { 4294967295 }
sub LONG_MAX  () { 9223372036854775807 }
sub LONG_MIN  () { -9223372036854775808 }
sub ULONG_MAX () { 18446744073709551615 }

# Math constants
sub M_PI    () { 3.14159265358979323846 }
sub M_E     () { 2.71828182845904523536 }
sub M_SQRT2 () { 1.41421356237309504880 }
sub M_LN2   () { 0.69314718055994530942 }
sub M_LN10  () { 2.30258509299404568402 }
sub M_LOG2E () { 1.44269504088896340736 }
sub M_PI_2  () { 1.57079632679489661923 }
sub M_PI_4  () { 0.78539816339744830962 }

# seek(2) / open(2) / fcntl(2) flags.  These mirror lib/Fcntl.pm's values,
# which are Linux's; a portability note lives in docs/not-supported.md.
sub SEEK_SET () { 0 }
sub SEEK_CUR () { 1 }
sub SEEK_END () { 2 }
sub O_RDONLY () { 0 }
sub O_WRONLY () { 1 }
sub O_RDWR   () { 2 }
sub O_CREAT  () { 64 }
sub O_EXCL   () { 128 }
sub O_NOCTTY () { 256 }
sub O_TRUNC  () { 512 }
sub O_APPEND () { 1024 }
sub O_NONBLOCK () { 2048 }
sub F_GETFL  () { 3 }
sub F_SETFL  () { 4 }

# locale categories
sub LC_CTYPE    () { 0 }
sub LC_NUMERIC  () { 1 }
sub LC_TIME     () { 2 }
sub LC_COLLATE  () { 3 }
sub LC_MONETARY () { 4 }
sub LC_MESSAGES () { 5 }
sub LC_ALL      () { 6 }

# Error numbers.  These duplicate Errno's (which PCL also ships); both are
# Linux's numbers.
sub E2BIG () { 7 }        sub EACCES () { 13 }      sub EAGAIN () { 11 }
sub EBADF () { 9 }        sub EBUSY () { 16 }       sub ECHILD () { 10 }
sub EDOM () { 33 }        sub EEXIST () { 17 }      sub EFAULT () { 14 }
sub EFBIG () { 27 }       sub EINTR () { 4 }        sub EINVAL () { 22 }
sub EIO () { 5 }          sub EISDIR () { 21 }      sub EMFILE () { 24 }
sub EMLINK () { 31 }      sub ENFILE () { 23 }      sub ENODEV () { 19 }
sub ENOENT () { 2 }       sub ENOEXEC () { 8 }      sub ENOMEM () { 12 }
sub ENOSPC () { 28 }      sub ENOSYS () { 38 }      sub ENOTDIR () { 20 }
sub ENOTEMPTY () { 39 }   sub ENOTTY () { 25 }      sub ENXIO () { 6 }
sub EPERM () { 1 }        sub EPIPE () { 32 }       sub ERANGE () { 34 }
sub EROFS () { 30 }       sub ESPIPE () { 29 }      sub ESRCH () { 3 }
sub EWOULDBLOCK () { 11 } sub EXDEV () { 18 }

# ------------------------------------------- perl 5.40.3 constants (s543z)

# Every other constant perl 5.40.3 POSIX exports, with the value perl reports on
# x86_64 Linux / glibc (read off perl's POSIX on this platform, s543z; the
# errno, O_* and F_* numbers above are Linux's the same way).  The C99 float
# names: INFINITY / HUGE_VAL / Inf are +Inf, NAN / NaN a quiet NaN.
# ONE `use constant` statement, not ~330 subs: the transpile of this file is
# superlinear in its named subs (#5661), and a constant is a `()` term either way.
use constant {
    B0 => 0, B110 => 110, B1200 => 1200, B134 => 134, B150 => 150, B1800 => 1800, B19200 => 19200,
    B200 => 200, B2400 => 2400, B300 => 300, B38400 => 38400, B4800 => 4800, B50 => 50, B600 => 600,
    B75 => 75, B9600 => 9600, BRKINT => 2, BUFSIZ => 8192, BUS_ADRALN => 1, BUS_ADRERR => 2,
    BUS_OBJERR => 3, CLD_CONTINUED => 6, CLD_DUMPED => 3, CLD_EXITED => 1, CLD_KILLED => 2,
    CLD_STOPPED => 5, CLD_TRAPPED => 4, CLOCAL => 2048, CLOCKS_PER_SEC => 1000000, CREAD => 128,
    CS5 => 0, CS6 => 16, CS7 => 32, CS8 => 48, CSIZE => 48, CSTOPB => 64, DBL_MAX_10_EXP => 308,
    DBL_MAX_EXP => 1024, DBL_MIN_10_EXP => -307, DBL_MIN_EXP => -1021, EADDRINUSE => 98,
    EADDRNOTAVAIL => 99, EAFNOSUPPORT => 97, EAI_AGAIN => -3, EAI_BADFLAGS => -1, EAI_FAIL => -4,
    EAI_FAMILY => -6, EAI_MEMORY => -10, EAI_NONAME => -2, EAI_OVERFLOW => -12, EAI_SERVICE => -8,
    EAI_SOCKTYPE => -7, EAI_SYSTEM => -11, EALREADY => 114, EBADMSG => 74, ECANCELED => 125,
    ECHO => 8, ECHOE => 16, ECHOK => 32, ECHONL => 64, ECONNABORTED => 103, ECONNREFUSED => 111,
    ECONNRESET => 104, EDEADLK => 35, EDESTADDRREQ => 89, EDQUOT => 122, EHOSTDOWN => 112,
    EHOSTUNREACH => 113, EIDRM => 43, EILSEQ => 84, EINPROGRESS => 115, EISCONN => 106, ELOOP => 40,
    EMSGSIZE => 90, ENAMETOOLONG => 36, ENETDOWN => 100, ENETRESET => 102, ENETUNREACH => 101,
    ENOBUFS => 105, ENODATA => 61, ENOLCK => 37, ENOLINK => 67, ENOMSG => 42, ENOPROTOOPT => 92,
    ENOSR => 63, ENOSTR => 60, ENOTBLK => 15, ENOTCONN => 107, ENOTRECOVERABLE => 131,
    ENOTSOCK => 88, ENOTSUP => 95, EOF => -1, EOPNOTSUPP => 95, EOVERFLOW => 75, EOWNERDEAD => 130,
    EPFNOSUPPORT => 96, EPROTO => 71, EPROTONOSUPPORT => 93, EPROTOTYPE => 91, EREMOTE => 66,
    ERESTART => 85, ESHUTDOWN => 108, ESOCKTNOSUPPORT => 94, ESTALE => 116, ETIME => 62,
    ETIMEDOUT => 110, ETOOMANYREFS => 109, ETXTBSY => 26, EUSERS => 87, FD_CLOEXEC => 1,
    FE_DOWNWARD => 1024, FE_TONEAREST => 0, FE_TOWARDZERO => 3072, FE_UPWARD => 2048,
    FILENAME_MAX => 4096, FLT_MANT_DIG => 24, FLT_MAX_10_EXP => 38, FLT_MAX_EXP => 128,
    FLT_MIN_10_EXP => -37, FLT_MIN_EXP => -125, FLT_RADIX => 2, FLT_ROUNDS => 1, FPE_FLTDIV => 3,
    FPE_FLTINV => 7, FPE_FLTOVF => 4, FPE_FLTRES => 6, FPE_FLTSUB => 8, FPE_FLTUND => 5,
    FPE_INTDIV => 1, FPE_INTOVF => 2, FP_ILOGB0 => -2147483648, FP_ILOGBNAN => -2147483648,
    FP_INFINITE => 1, FP_NAN => 0, FP_NORMAL => 4, FP_SUBNORMAL => 3, FP_ZERO => 2, F_DUPFD => 0,
    F_GETFD => 1, F_GETLK => 5, F_RDLCK => 0, F_SETFD => 2, F_SETLK => 6, F_SETLKW => 7,
    F_UNLCK => 2, F_WRLCK => 1, HUGE_VAL => 9**9**9, HUPCL => 1024, ICANON => 2, ICRNL => 256,
    IEXTEN => 32768, IGNBRK => 1, IGNCR => 128, IGNPAR => 4, ILL_BADSTK => 8, ILL_COPROC => 7,
    ILL_ILLADR => 3, ILL_ILLOPC => 1, ILL_ILLOPN => 2, ILL_ILLTRP => 4, ILL_PRVOPC => 5,
    ILL_PRVREG => 6, INFINITY => 9**9**9, INLCR => 64, INPCK => 16, ISIG => 1, ISTRIP => 32,
    IXOFF => 4096, IXON => 1024, Inf => 9**9**9, LC_ADDRESS => 9, LC_IDENTIFICATION => 12,
    LC_MEASUREMENT => 11, LC_NAME => 8, LC_PAPER => 7, LC_TELEPHONE => 10, LDBL_DIG => 18,
    LDBL_MANT_DIG => 64, LDBL_MAX_10_EXP => 4932, LDBL_MAX_EXP => 16384, LDBL_MIN_10_EXP => -4931,
    LDBL_MIN_EXP => -16381, MAX_CANON => 255, MAX_INPUT => 255, MB_CUR_MAX => 6, MB_LEN_MAX => 16,
    MSG_CTRUNC => 8, MSG_DONTROUTE => 4, MSG_EOR => 128, MSG_OOB => 1, MSG_PEEK => 2,
    MSG_TRUNC => 32, MSG_WAITALL => 256, M_1_PI => 0.31830988618379069,
    M_2_PI => 0.63661977236758138, M_2_SQRTPI => 1.1283791670955126,
    M_LOG10E => 0.43429448190325182, M_SQRT1_2 => 0.70710678118654757, NAME_MAX => 255,
    NAN => builtin::nan(), NCCS => 32, NGROUPS_MAX => 65536, NOFLSH => 128, NULL => 0,
    NaN => builtin::nan(), OPOST => 1, O_ACCMODE => 3, PARENB => 256, PARMRK => 8, PARODD => 512,
    PATH_MAX => 4096, PIPE_BUF => 4096, POLL_ERR => 4, POLL_HUP => 6, POLL_IN => 1, POLL_MSG => 3,
    POLL_OUT => 2, POLL_PRI => 5, PRIO_PGRP => 1, PRIO_PROCESS => 0, PRIO_USER => 2,
    RAND_MAX => 2147483647, SA_NOCLDSTOP => 1, SA_NOCLDWAIT => 2, SA_NODEFER => 1073741824,
    SA_ONSTACK => 134217728, SA_RESETHAND => 2147483648, SA_RESTART => 268435456, SA_SIGINFO => 4,
    SEGV_ACCERR => 2, SEGV_MAPERR => 1, SIG_DFL => 0, SIG_ERR => -1, SIG_IGN => 1, SI_ASYNCIO => -4,
    SI_MESGQ => -3, SI_QUEUE => -1, SI_TIMER => -2, SI_USER => 0, SSIZE_MAX => 9223372036854775807,
    STDERR_FILENO => 2, STDIN_FILENO => 0, STDOUT_FILENO => 1, S_IRGRP => 32, S_IROTH => 4,
    S_IRUSR => 256, S_IRWXG => 56, S_IRWXO => 7, S_IRWXU => 448, S_ISGID => 1024, S_ISUID => 2048,
    S_IWGRP => 16, S_IWOTH => 2, S_IWUSR => 128, S_IXGRP => 8, S_IXOTH => 1, S_IXUSR => 64,
    TCIFLUSH => 0, TCIOFF => 2, TCIOFLUSH => 2, TCION => 3, TCOFLUSH => 1, TCOOFF => 0, TCOON => 1,
    TCSADRAIN => 1, TCSAFLUSH => 2, TCSANOW => 0, TMP_MAX => 238328, TOSTOP => 256, TRAP_BRKPT => 1,
    TRAP_TRACE => 2, VEOF => 4, VEOL => 11, VERASE => 2, VINTR => 0, VKILL => 3, VMIN => 6,
    VQUIT => 1, VSTART => 8, VSTOP => 9, VSUSP => 10, VTIME => 5, _POSIX_ARG_MAX => 4096,
    _POSIX_CHILD_MAX => 25, _POSIX_CHOWN_RESTRICTED => 0, _POSIX_JOB_CONTROL => 1,
    _POSIX_LINK_MAX => 8, _POSIX_MAX_CANON => 255, _POSIX_MAX_INPUT => 255, _POSIX_NAME_MAX => 14,
    _POSIX_NGROUPS_MAX => 8, _POSIX_NO_TRUNC => 1, _POSIX_OPEN_MAX => 20, _POSIX_PATH_MAX => 256,
    _POSIX_PIPE_BUF => 512, _POSIX_SAVED_IDS => 1, _POSIX_SSIZE_MAX => 32767,
    _POSIX_STREAM_MAX => 8, _POSIX_TZNAME_MAX => 6, _POSIX_VDISABLE => 0, _POSIX_VERSION => 200809,
};
# perl's XS dies at the CALL for these (the import succeeds): the platform does not define them.
sub ARG_MAX { _no_macro('Your vendor has not defined POSIX macro ARG_MAX, used') }
sub CHILD_MAX { _no_macro('Your vendor has not defined POSIX macro CHILD_MAX, used') }
sub CLK_TCK { _no_macro('Your vendor has not defined POSIX macro CLK_TCK, used') }
sub EOTHER { _no_macro('Your vendor has not defined POSIX macro EOTHER, used') }
sub EPROCLIM { _no_macro('Your vendor has not defined POSIX macro EPROCLIM, used') }
sub LC_SYNTAX { _no_macro('LC_SYNTAX is not a valid POSIX macro') }
sub LC_TOD { _no_macro('LC_TOD is not a valid POSIX macro') }
sub LINK_MAX { _no_macro('Your vendor has not defined POSIX macro LINK_MAX, used') }
sub NDEBUG { _no_macro('NDEBUG is not a valid POSIX macro') }
sub OPEN_MAX { _no_macro('Your vendor has not defined POSIX macro OPEN_MAX, used') }
sub STREAM_MAX { _no_macro('Your vendor has not defined POSIX macro STREAM_MAX, used') }
sub TZNAME_MAX { _no_macro('Your vendor has not defined POSIX macro TZNAME_MAX, used') }

# Signal numbers come from the RUNTIME's own table (the one kill() and %SIG
# read), never from literals here: a literal would freeze this machine's
# numbers into Perl source.  The forward declarations give each name its `()`
# prototype where the parser reads it, so `SIGINT + 0` is a TERM (s543z: it was
# SIGINT(+0, ...), the rest of the list swallowed).
sub SIGHUP ();  sub SIGINT ();  sub SIGQUIT ();  sub SIGILL ();  sub SIGTRAP ();
sub SIGABRT (); sub SIGBUS ();  sub SIGFPE ();   sub SIGKILL (); sub SIGUSR1 ();
sub SIGSEGV (); sub SIGUSR2 (); sub SIGPIPE ();  sub SIGALRM (); sub SIGTERM ();
sub SIGCHLD (); sub SIGCONT (); sub SIGSTOP ();  sub SIGTSTP (); sub SIGTTIN ();
sub SIGTTOU (); sub SIGURG ();  sub SIGXCPU ();  sub SIGXFSZ (); sub SIGVTALRM ();
sub SIGPROF (); sub SIGWINCH (); sub SIGIO ();   sub SIGSYS ();  sub SIGPOLL ();
sub SIGRTMIN (); sub SIGRTMAX ();
BEGIN {
    no strict 'refs';
    for my $name (qw(HUP INT QUIT ILL TRAP ABRT BUS FPE KILL USR1 SEGV USR2
                     PIPE ALRM TERM CHLD CONT STOP TSTP TTIN TTOU URG XCPU
                     XFSZ VTALRM PROF WINCH IO SYS POLL RTMIN RTMAX)) {
        my $n = builtin::signal_number($name);
        next if !defined $n;
        *{"POSIX::SIG$name"} = sub () { $n };
    }
}
sub SIG_BLOCK   () { 0 }
sub SIG_UNBLOCK () { 1 }
sub SIG_SETMASK () { 2 }

# ------------------------------------------------------------------- math

# The C math library's functions are libm's own (s543z, #5506): a Perl
# formula is not libm's last bit (log10(1000) must be exactly 3, expm1(1e-10)
# must not be 0, nearbyint / rint / remainder round half to EVEN, fmod is
# exact, fmax ignores a NaN), so each one calls its C function through the
# runtime's one generic seam, builtin::libm(NAME, C-SIGNATURE, ARGS).  No
# prototypes: perl's XS functions have none (`floor $x < 1` is
# floor($x < 1)); the argument COUNT is checked as perl's XS checks it.
# A `!` after the C-SIGNATURE marks a function with a POLE (C99 Annex F's
# divide-by-zero: log10(0), atanh(1), lgamma(-2), y0(0), ...): only that call
# runs with the divide-by-zero trap masked, which costs ten times the call
# (#5664).  The arguments are written out ($_[0], $_[1]), never @_: one
# value each, so the call compiles to a direct C call (ir-spec "Host
# libraries -- the C math library").
sub acos      { _usage('acos(x)') if scalar(@_) != 1;      builtin::libm('acos', 'd', $_[0]) }
sub asin      { _usage('asin(x)') if scalar(@_) != 1;      builtin::libm('asin', 'd', $_[0]) }
sub atan      { _usage('atan(x)') if scalar(@_) != 1;      builtin::libm('atan', 'd', $_[0]) }
sub cosh      { _usage('cosh(x)') if scalar(@_) != 1;      builtin::libm('cosh', 'd', $_[0]) }
sub sinh      { _usage('sinh(x)') if scalar(@_) != 1;      builtin::libm('sinh', 'd', $_[0]) }
sub tan       { _usage('tan(x)') if scalar(@_) != 1;       builtin::libm('tan', 'd', $_[0]) }
sub tanh      { _usage('tanh(x)') if scalar(@_) != 1;      builtin::libm('tanh', 'd', $_[0]) }
sub acosh     { _usage('acosh(x)') if scalar(@_) != 1;     builtin::libm('acosh', 'd', $_[0]) }
sub asinh     { _usage('asinh(x)') if scalar(@_) != 1;     builtin::libm('asinh', 'd', $_[0]) }
sub atanh     { _usage('atanh(x)') if scalar(@_) != 1;     builtin::libm('atanh', 'd!', $_[0]) }
sub cbrt      { _usage('cbrt(x)') if scalar(@_) != 1;      builtin::libm('cbrt', 'd', $_[0]) }
sub ceil      { _usage('ceil(x)') if scalar(@_) != 1;      builtin::libm('ceil', 'd', $_[0]) }
sub floor     { _usage('floor(x)') if scalar(@_) != 1;     builtin::libm('floor', 'd', $_[0]) }
sub erf       { _usage('erf(x)') if scalar(@_) != 1;       builtin::libm('erf', 'd', $_[0]) }
sub erfc      { _usage('erfc(x)') if scalar(@_) != 1;      builtin::libm('erfc', 'd', $_[0]) }
sub exp2      { _usage('exp2(x)') if scalar(@_) != 1;      builtin::libm('exp2', 'd', $_[0]) }
sub expm1     { _usage('expm1(x)') if scalar(@_) != 1;     builtin::libm('expm1', 'd', $_[0]) }
sub lgamma    { _usage('lgamma(x)') if scalar(@_) != 1;    builtin::libm('lgamma', 'd!', $_[0]) }
sub tgamma    { _usage('tgamma(x)') if scalar(@_) != 1;    builtin::libm('tgamma', 'd!', $_[0]) }
sub log1p     { _usage('log1p(x)') if scalar(@_) != 1;     builtin::libm('log1p', 'd!', $_[0]) }
sub log2      { _usage('log2(x)') if scalar(@_) != 1;      builtin::libm('log2', 'd!', $_[0]) }
sub log10     { _usage('log10(x)') if scalar(@_) != 1;     builtin::libm('log10', 'd!', $_[0]) }
sub logb      { _usage('logb(x)') if scalar(@_) != 1;      builtin::libm('logb', 'd!', $_[0]) }
sub nearbyint { _usage('nearbyint(x)') if scalar(@_) != 1; builtin::libm('nearbyint', 'd', $_[0]) }
sub rint      { _usage('rint(x)') if scalar(@_) != 1;      builtin::libm('rint', 'd', $_[0]) }
sub round     { _usage('round(x)') if scalar(@_) != 1;     builtin::libm('round', 'd', $_[0]) }
sub trunc     { _usage('trunc(x)') if scalar(@_) != 1;     builtin::libm('trunc', 'd', $_[0]) }
sub j0        { _usage('j0(x)') if scalar(@_) != 1;        builtin::libm('j0', 'd', $_[0]) }
sub j1        { _usage('j1(x)') if scalar(@_) != 1;        builtin::libm('j1', 'd', $_[0]) }
sub y0        { _usage('y0(x)') if scalar(@_) != 1;        builtin::libm('y0', 'd!', $_[0]) }
sub y1        { _usage('y1(x)') if scalar(@_) != 1;        builtin::libm('y1', 'd!', $_[0]) }
sub copysign  { _usage('copysign(x, y)') if scalar(@_) != 2;  builtin::libm('copysign', 'dd', $_[0], $_[1]) }
sub fdim      { _usage('fdim(x, y)') if scalar(@_) != 2;      builtin::libm('fdim', 'dd', $_[0], $_[1]) }
sub fmax      { _usage('fmax(x, y)') if scalar(@_) != 2;      builtin::libm('fmax', 'dd', $_[0], $_[1]) }
sub fmin      { _usage('fmin(x, y)') if scalar(@_) != 2;      builtin::libm('fmin', 'dd', $_[0], $_[1]) }
sub fmod      { _usage('fmod(x, y)') if scalar(@_) != 2;      builtin::libm('fmod', 'dd', $_[0], $_[1]) }
sub hypot     { _usage('hypot(x, y)') if scalar(@_) != 2;     builtin::libm('hypot', 'dd', $_[0], $_[1]) }
sub nextafter { _usage('nextafter(x, y)') if scalar(@_) != 2; builtin::libm('nextafter', 'dd', $_[0], $_[1]) }
# nexttoward(x, y) takes y as a long double; y is a double here, and for a
# double y it is exactly nextafter(x, y) (same target, same direction).
sub nexttoward { _usage('nexttoward(x, y)') if scalar(@_) != 2; builtin::libm('nextafter', 'dd', $_[0], $_[1]) }
sub remainder { _usage('remainder(x, y)') if scalar(@_) != 2; builtin::libm('remainder', 'dd', $_[0], $_[1]) }
sub fma       { _usage('fma(x, y, z)') if scalar(@_) != 3;    builtin::libm('fma', 'ddd', $_[0], $_[1], $_[2]) }
sub jn        { _usage('jn(x, y)') if scalar(@_) != 2;        builtin::libm('jn', 'id', $_[0], $_[1]) }
sub yn        { _usage('yn(x, y)') if scalar(@_) != 2;        builtin::libm('yn', 'id!', $_[0], $_[1]) }
sub ldexp     { _usage('ldexp(x, exp)') if scalar(@_) != 2;   builtin::libm('ldexp', 'di', $_[0], $_[1]) }
sub scalbn    { _usage('scalbn(x, y)') if scalar(@_) != 2;    builtin::libm('scalbn', 'di', $_[0], $_[1]) }
sub ilogb     { _usage('ilogb(x)') if scalar(@_) != 1;        builtin::libm('ilogb', 'i', $_[0]) }
sub lrint     { _usage('lrint(x)') if scalar(@_) != 1;        builtin::libm('lrint', 'l', $_[0]) }
sub lround    { _usage('lround(x)') if scalar(@_) != 1;       builtin::libm('lround', 'l', $_[0]) }
# (m, e) / (frac, int) / (r, q) in list context, the last of the two in scalar
sub frexp     { _usage('frexp(x)') if scalar(@_) != 1;        builtin::libm('frexp', 'frexp', $_[0]) }
sub modf      { _usage('modf(x)') if scalar(@_) != 1;         builtin::libm('modf', 'modf', $_[0]) }
sub remquo    { _usage('remquo(x, y)') if scalar(@_) != 2;    builtin::libm('remquo', 'remquo', $_[0], $_[1]) }
sub pow       { _usage('pow(x, exponent)') if scalar(@_) != 2; $_[0] ** $_[1] }
sub fabs      { _usage('fabs(x)') if scalar(@_) != 1;         CORE::abs($_[0]) }

# The C99 classification MACROS (no libm symbol): exact in Perl.  They answer
# C's int, 1 or 0; signbit reads the sign bit, so it is 1 for -0.0.
sub isnan      { _usage('isnan(x)') if scalar(@_) != 1;   $_[0] != $_[0] ? 1 : 0 }
sub isinf      { _usage('isinf(x)') if scalar(@_) != 1;   $_[0] == 9**9**9 ? 1 : $_[0] == -9**9**9 ? -1 : 0 }
sub isfinite   { _usage('isfinite(x)') if scalar(@_) != 1; ($_[0] == $_[0] && $_[0] != 9**9**9 && $_[0] != -9**9**9) ? 1 : 0 }
sub isnormal   { _usage('isnormal(x)') if scalar(@_) != 1; my $x = CORE::abs($_[0] + 0); ($x >= DBL_MIN() && $x != 9**9**9) ? 1 : 0 }
sub signbit    { _usage('signbit(x)') if scalar(@_) != 1; builtin::libm('copysign', 'dd', 1, $_[0]) < 0 ? 1 : 0 }
sub fpclassify {
    _usage('fpclassify(x)') if scalar(@_) != 1;
    my $x = $_[0] + 0;
    return FP_NAN() if $x != $x;
    my $a = CORE::abs($x);
    return FP_INFINITE() if $a == 9**9**9;
    return FP_ZERO() if $a == 0;
    return $a < DBL_MIN() ? FP_SUBNORMAL() : FP_NORMAL();
}
sub isgreater      { _usage('isgreater(x, y)') if scalar(@_) != 2;      $_[0] > $_[1] ? 1 : 0 }
sub isgreaterequal { _usage('isgreaterequal(x, y)') if scalar(@_) != 2; $_[0] >= $_[1] ? 1 : 0 }
sub isless         { _usage('isless(x, y)') if scalar(@_) != 2;         $_[0] < $_[1] ? 1 : 0 }
sub islessequal    { _usage('islessequal(x, y)') if scalar(@_) != 2;    $_[0] <= $_[1] ? 1 : 0 }
sub islessgreater  { _usage('islessgreater(x, y)') if scalar(@_) != 2;  ($_[0] < $_[1] || $_[0] > $_[1]) ? 1 : 0 }
sub isunordered    { _usage('isunordered(x, y)') if scalar(@_) != 2;    ($_[0] != $_[0] || $_[1] != $_[1]) ? 1 : 0 }
# nan(PAYLOAD): a quiet NaN.  The PAYLOAD is not stored (the payload family,
# getpayload / setpayload / issignaling, is not implemented: ns-posix).
sub nan        { _usage('nan(payload = 0)') if scalar(@_) > 1; builtin::nan() }
# the floating-point environment: PCL never changes the rounding mode, so it
# is FE_TONEAREST; fesetround is not implemented (ns-posix)
sub fegetround { _usage('fegetround()') if scalar(@_) != 0; FE_TONEAREST() }

# ------------------------------------------------------------------ string

# strtod/strtol answer TWO values in perl: the number, and how many characters
# were left UNPARSED (the stub always said 0, which is why nothing could use
# it to validate input).
sub strtod ($) {
    # C's strtod where it is not perl's reader: the string ends at a NUL, a
    # NaN is `nan' or `nan(...)', there is no `1.#INF'; UNPARSED counts bytes.
    my ($s) = ($_[0] // '') =~ /\A([^\0]*)/;
    my $c = $s =~ /\A(\s*[-+]?(?:nan(?:\(\w*\))?|[0-9]+\.?(?=#)))/ai ? $1 : $s;
    my ($num, $unread) = builtin::read_number($c);
    return $num if !wantarray;
    my $rest = substr($s, length($c) - $unread);
    utf8::encode($rest) if $rest =~ /[^\0-\xff]/;
    return ($num, length $rest);
}

sub strtol ($;$) {
    my ($s, $base) = @_;
    $base = 10 if !defined $base;
    $s = '' if !defined $s;
    $s =~ s/\A\s+//;
    my ($sign, $body) = (1, $s);
    if ($body =~ s/\A([+-])//) { $sign = -1 if $1 eq '-' }
    if (($base == 16 || $base == 0) && $body =~ /\A0[xX][0-9a-fA-F]/) { $body =~ s/\A0[xX]//; $base = 16 }
    elsif ($base == 0) { $base = $body =~ /\A0[0-7]/ ? 8 : 10 }
    my $digits = $base <= 10 ? "0-" . ($base - 1) : "0-9a-" . chr(ord('a') + $base - 11) . "A-" . chr(ord('A') + $base - 11);
    my $n = 0;
    my $taken = 0;
    while ($taken < length $body) {
        my $c = substr($body, $taken, 1);
        last if $c !~ /[$digits]/;
        $n = $n * $base + hex($c);
        $taken++;
    }
    return wantarray ? (0, length $s) : 0 if $taken == 0;
    my $unparsed = length($body) - $taken;
    return wantarray ? ($sign * $n, $unparsed) : $sign * $n;
}

sub strtoul ($;$) {
    my ($n, $u) = strtol(@_);
    $n = abs($n);
    return wantarray ? ($n, $u) : $n;
}

sub tolower ($) { lc($_[0]) }
sub toupper ($) { uc($_[0]) }

sub isalpha ($) { $_[0] =~ /\A[[:alpha:]]*\z/ ? 1 : 0 }
sub isdigit ($) { $_[0] =~ /\A[[:digit:]]*\z/ ? 1 : 0 }
sub isalnum ($) { $_[0] =~ /\A[[:alnum:]]*\z/ ? 1 : 0 }
sub isspace ($) { $_[0] =~ /\A[[:space:]]*\z/ ? 1 : 0 }
sub isupper ($) { $_[0] =~ /\A[[:upper:]]*\z/ ? 1 : 0 }
sub islower ($) { $_[0] =~ /\A[[:lower:]]*\z/ ? 1 : 0 }
sub isprint ($) { $_[0] =~ /\A[[:print:]]*\z/ ? 1 : 0 }
sub ispunct ($) { $_[0] =~ /\A[[:punct:]]*\z/ ? 1 : 0 }
sub isxdigit ($) { $_[0] =~ /\A[[:xdigit:]]*\z/ ? 1 : 0 }

# ------------------------------------------------------------------- time

my @DAY   = qw(Sunday Monday Tuesday Wednesday Thursday Friday Saturday);
my @MONTH = qw(January February March April May June July August September October November December);

# Days from the civil epoch (1970-01-01) for a proleptic Gregorian y/m/d.
# Howard Hinnant's days_from_civil: exact for any year, no table, no module.
sub _days_from_civil {
    my ($y, $m, $d) = @_;
    $y -= $m <= 2 ? 1 : 0;
    my $era = int(($y >= 0 ? $y : $y - 399) / 400);
    my $yoe = $y - $era * 400;
    my $doy = int((153 * ($m + ($m > 2 ? -3 : 9)) + 2) / 5) + $d - 1;
    my $doe = $yoe * 365 + int($yoe / 4) - int($yoe / 100) + $doy;
    return $era * 146097 + $doe - 719468;
}

sub _timegm_fields {
    my ($sec, $min, $hour, $mday, $mon, $year) = @_;
    return _days_from_civil($year + 1900, $mon + 1, $mday) * 86400
         + $hour * 3600 + $min * 60 + $sec;
}

# mktime: the fields are LOCAL time, normalised (perl lets `mday` be 32).
# Two passes settle the UTC offset across a DST boundary, which is what a C
# mktime does internally; no Time::Local dependency.
sub mktime {
    my @f = @_;
    my $gm = _timegm_fields(@f[0 .. 5]);
    my $t  = $gm;
    for (1 .. 2) {
        my @l = CORE::localtime($t);
        my $off = _timegm_fields(@l[0 .. 5]) - $t;
        $t = $gm - $off;
    }
    return $t;
}

sub difftime ($$) { $_[0] - $_[1] }

sub asctime { return _asctime_fields(@_) }
sub ctime ($) { return _asctime_fields(CORE::localtime($_[0])) }

# asctime does NOT normalise and does NOT compute the weekday: it prints the
# `wday` field it was GIVEN, which is 0 (Sunday) when the caller omits it —
# probed 5.40.3, `asctime(0,0,12,1,6,100)` is "Sun Jul  1 …" for a Saturday.
sub _asctime_fields {
    my ($sec, $min, $hour, $mday, $mon, $year, $wday) = @_;
    $wday = 0 if !defined $wday;
    return sprintf("%s %s %2d %02d:%02d:%02d %d\n",
                   substr($DAY[$wday % 7], 0, 3), substr($MONTH[$mon % 12], 0, 3),
                   $mday, $hour, $min, $sec, $year + 1900);
}

# strftime(fmt, sec, min, hour, mday, mon, year, [wday, yday, isdst]).
# perl NORMALISES the fields first (mini_mktime: arithmetic, no time zone), so
# strftime("%Y", 0,0,0,32,0,100) is 2000-02-01 and not an error; the
# wday/yday arguments are IGNORED, exactly as perl's are.
#
# s540e (#4991): the fields are normalised by ARITHMETIC -- the fields' epoch
# value as if they were UTC (`_timegm_fields`), broken down again by gmtime --
# so a format of field letters makes no time-zone call at all.  Only %z, %Z
# and %s read the zone, and they read it ONCE per call (`mktime` + one
# localtime, made the first time one of them is met).  Until s540e every call
# made three localtime calls (each a tzset), and the fields came out of
# localtime(mktime(...)), which shifts a time that falls in a DST gap: perl
# does not, and neither does this.  A parsed format is cached (literal runs
# and conversion letters), and each letter is ONE table lookup.
my (%STRF_PARSED, %STRF_SIMPLE, %STRF_ONE, @PAD2);
sub strftime {
    my ($fmt, @f) = @_;
    my @l = CORE::gmtime(_timegm_fields(@f[0 .. 5]));
    my $p = $STRF_PARSED{$fmt};
    if (!$p) {
        %STRF_PARSED = () if keys(%STRF_PARSED) >= 256;
        $p = $STRF_PARSED{$fmt} = _strf_parse($fmt);
    }
    my $out = $p->[0];
    my $z;
    for (my $j = 1; $j < @$p; $j += 2) {
        my $k = $p->[$j];
        my $one = $STRF_ONE{$k};
        $out .= ($one ? $one->(@l) : _strf_zone($k, $z ||= _strf_local(@f))) . $p->[$j + 1];
    }
    return $out;
}

%STRF_SIMPLE = (
    'n' => "\n", 't' => "\t", '%' => '%',
);

# A format as [LITERAL, LETTER, LITERAL, LETTER, ..., LITERAL]: `%n` `%t` `%%`
# fold into the literals; a `%` at the very end is the letter '' (which dies
# when the format is used, as an unknown letter does).
sub _strf_parse {
    my ($fmt) = @_;
    my @p = ('');
    my $i = 0;
    while ($i < length $fmt) {
        my $c = substr($fmt, $i++, 1);
        if ($c ne '%') { $p[-1] .= $c; next }
        my $k = substr($fmt, $i++, 1);
        $k = '' if !defined $k;
        if (exists $STRF_SIMPLE{$k}) { $p[-1] .= $STRF_SIMPLE{$k}; next }
        push @p, $k, '';
    }
    return \@p;
}

# The zone half of a call, made once: [t, localtime(t)] for the fields read
# as LOCAL time (perl's mktime).
sub _strf_local {
    my $t = mktime(@_[0 .. 5]);
    return [$t, CORE::localtime($t)];
}

@PAD2 = map { sprintf('%02d', $_) } 0 .. 99;
sub _p2 { my ($n) = @_; return ($n >= 0 && $n <= 99) ? $PAD2[$n] : sprintf('%02d', $n) }

# One entry per field letter: the broken-down fields in, the text out.
%STRF_ONE = (
    a => sub { substr($DAY[$_[6]], 0, 3) },
    A => sub { $DAY[$_[6]] },
    b => sub { substr($MONTH[$_[4]], 0, 3) },
    h => sub { substr($MONTH[$_[4]], 0, 3) },
    B => sub { $MONTH[$_[4]] },
    C => sub { _p2(int(($_[5] + 1900) / 100)) },
    d => sub { $PAD2[$_[3]] },
    e => sub { sprintf("%2d", $_[3]) },
    H => sub { $PAD2[$_[2]] },
    I => sub { $PAD2[$_[2] % 12 || 12] },
    j => sub { sprintf("%03d", $_[7] + 1) },
    k => sub { sprintf("%2d", $_[2]) },
    l => sub { sprintf("%2d", $_[2] % 12 || 12) },
    m => sub { $PAD2[$_[4] + 1] },
    M => sub { $PAD2[$_[1]] },
    p => sub { $_[2] < 12 ? 'AM' : 'PM' },
    P => sub { $_[2] < 12 ? 'am' : 'pm' },
    S => sub { $PAD2[$_[0]] },
    u => sub { $_[6] == 0 ? 7 : $_[6] },
    w => sub { $_[6] },
    y => sub { $PAD2[($_[5] + 1900) % 100] },
    Y => sub { $_[5] + 1900 },
    D => sub { "$PAD2[$_[4] + 1]/$PAD2[$_[3]]/$PAD2[($_[5] + 1900) % 100]" },
    F => sub { sprintf("%04d", $_[5] + 1900) . "-$PAD2[$_[4] + 1]-$PAD2[$_[3]]" },
    R => sub { "$PAD2[$_[2]]:$PAD2[$_[1]]" },
    T => sub { "$PAD2[$_[2]]:$PAD2[$_[1]]:$PAD2[$_[0]]" },
    r => sub { "$PAD2[$_[2] % 12 || 12]:$PAD2[$_[1]]:$PAD2[$_[0]] " . ($_[2] < 12 ? 'AM' : 'PM') },
    x => sub { "$PAD2[$_[4] + 1]/$PAD2[$_[3]]/$PAD2[($_[5] + 1900) % 100]" },
    X => sub { "$PAD2[$_[2]]:$PAD2[$_[1]]:$PAD2[$_[0]]" },
    c => sub { _asctime_fields(@_[0 .. 6]) =~ s/\n\z//r },
    U => sub { $PAD2[int(($_[7] + 7 - $_[6]) / 7)] },
    W => sub { $PAD2[int(($_[7] + 7 - ($_[6] == 0 ? 6 : $_[6] - 1)) / 7)] },
    V => sub { $PAD2[(_iso_week(@_))[1]] },
    G => sub { (_iso_week(@_))[0] },
    g => sub { _p2((_iso_week(@_))[0] % 100) },
);

# %z / %Z / %s need the zone (Z = [t, localtime(t)]); anything else is a
# conversion this strftime does not implement and it DIES naming the letter
# (CLAUDE.md rule 12 -- a format letter produces a VALUE the program consumes,
# so a silent literal would be the wrong answer, not a missing one).
sub _strf_zone {
    my ($k, $z) = @_;
    my ($t, @lt) = @$z;
    return $t if $k eq 's';
    if ($k eq 'z') {
        my $off = _timegm_fields(@lt[0 .. 5]) - $t;
        my $sign = $off < 0 ? '-' : '+';
        $off = abs($off);
        return sprintf("%s%02d%02d", $sign, int($off / 3600), int(($off % 3600) / 60));
    }
    if ($k eq 'Z') {
        my $off = _timegm_fields(@lt[0 .. 5]) - $t;
        return 'UTC' if $off == 0;
        my $sign = $off < 0 ? '-' : '+';
        $off = abs($off);
        return sprintf("UTC%s%02d%s", $sign, int($off / 3600),
                       ($off % 3600) ? sprintf(":%02d", int(($off % 3600) / 60)) : '');
    }
    require Carp;
    Carp::croak("POSIX::strftime: unimplemented conversion %$k");
}

# The ISO 8601 week-numbering year and week of broken-down fields, BY THE
# DEFINITION: a week (Monday..Sunday) belongs to the year of its THURSDAY, and
# is numbered by that Thursday's day of its year -- 0-based yday / 7, plus 1.
# (#5886: the old formula read the 0-based yday as the 1-based ordinal, one
# day short, so the late-December days of a 53-week year and the first days of
# a year starting on Thursday fell into the week before.)
sub _iso_week {
    my @l = @_;
    my ($yday, $wday, $year) = ($l[7], $l[6], $l[5] + 1900);
    my $thu = $yday - ($wday == 0 ? 7 : $wday) + 4;      # the Thursday's yday
    if ($thu < 0) { $year--; $thu += _days_in_year($year) }
    elsif ($thu >= _days_in_year($year)) { $thu -= _days_in_year($year); $year++ }
    return ($year, int($thu / 7) + 1);
}

sub _days_in_year {
    my ($y) = @_;
    return (($y % 4 == 0 && $y % 100 != 0) || $y % 400 == 0) ? 366 : 365;
}

sub tzset  { return }
sub tzname { return ('UTC', 'UTC') }
sub clock  { return (CORE::times())[0] }

# ------------------------------------------------------- errno and locale

# The argument COUNT is checked as perl's %reimpl checks it (s543z; ext/POSIX/t/usage.t).
sub errno    { _usage('errno()') if scalar(@_) != 0; return $! + 0 }
sub strerror { _usage('strerror(errno)') if scalar(@_) != 1; local $! = $_[0]; return "$!" }

# PCL has no locale machinery, so setlocale ANSWERS the locale the process was
# started in (what perl's own setlocale reports before any change) rather than
# pretending a change took effect.
sub setlocale {
    return $ENV{LC_ALL} || $ENV{LANG} || 'C';
}
sub localeconv {
    return { decimal_point => '.', thousands_sep => '', grouping => '',
             int_curr_symbol => '', currency_symbol => '', mon_decimal_point => '',
             mon_thousands_sep => '', positive_sign => '', negative_sign => '',
             int_frac_digits => 127, frac_digits => 127 };
}

# ------------------------------------------------------------ process / IO

sub _exit { builtin::exit_immediately(@_ ? $_[0] : 0) }
sub isatty  { _usage('isatty(filehandle)') if scalar(@_) != 1; return -t $_[0] ? 1 : 0 }
sub getpid  { _usage('getpid()') if scalar(@_) != 0; return $$ }
sub getppid { _usage('getppid()') if scalar(@_) != 0; return CORE::getppid() }
sub getcwd  { require Cwd; return Cwd::getcwd() }

# access(2): the mode bits are R_OK 4 / W_OK 2 / X_OK 1 / F_OK 0, and the
# question each asks is a core filetest.
sub F_OK () { 0 }
sub R_OK () { 4 }
sub W_OK () { 2 }
sub X_OK () { 1 }
# access(2) answers C's way, which perl passes straight through: "0 but true"
# on success (C returns 0) and undef on failure — NOT a boolean (probed 5.40.3).
sub access ($$) {
    my ($path, $mode) = @_;
    return undef if !-e $path;
    return undef if ($mode & R_OK) && !-r $path;
    return undef if ($mode & W_OK) && !-w $path;
    return undef if ($mode & X_OK) && !-x $path;
    return '0 but true';
}

# POSIX::dup returns a RAW fd that stays open, so the handle the core dup-open
# made is parked here (dropping it would close the fd).
our @_dup_keep;
sub dup {
    my $fd = shift;
    open(my $fh, ">&", $fd) or return undef;
    push @_dup_keep, $fh;
    return CORE::fileno($fh);
}

# dup2(2) (s552d, #6646): descriptor FD2 then names FD1's open file.  A handle
# PCL holds on FD2 reads and writes the new file from then on, as a perl handle
# does (its stream is the descriptor's).  perl's SysRet: FD2, "0 but true" for
# descriptor 0, undef with $! on failure.  core IO::Socket::IP imports it.
sub dup2 {
    _usage('dup2(fd1, fd2)') if scalar(@_) != 2;
    my $r = builtin::dup2($_[0], $_[1]);
    return undef if !defined $r;
    return $r == 0 ? '0 but true' : $r;
}

# ------------------------------------------- core builtins in disguise (s543z)

# perl's POSIX re-implements these over the core builtin of the same name (its
# %reimpl), checking the argument count first; the bodies are perl's own
# (POSIX.pm's %reimpl table, s543z).  Defining a sub named like
# a builtin in THIS package does not displace the builtin here (perl's rule:
# only an IMPORTED sub does), and every name of a builtin is EXPORT_OK only.
sub abs { _usage('abs(x)') if scalar(@_) != 1; CORE::abs($_[0]) }
sub alarm { _usage('alarm(seconds)') if scalar(@_) != 1; CORE::alarm($_[0]) }
sub assert { _usage('assert(expr)') if scalar(@_) != 1; _croak("Assertion failed") if !$_[0] }
sub atan2 { _usage('atan2(x, y)') if scalar(@_) != 2; CORE::atan2($_[0], $_[1]) }
sub chdir { _usage('chdir(directory)') if scalar(@_) != 1; CORE::chdir($_[0]) }
sub chmod { _usage('chmod(mode, filename)') if scalar(@_) != 2; CORE::chmod($_[0], $_[1]) }
sub chown { _usage('chown(uid, gid, filename)') if scalar(@_) != 3; CORE::chown($_[0], $_[1], $_[2]) }
sub closedir { _usage('closedir(dirhandle)') if scalar(@_) != 1; CORE::closedir($_[0]) }
sub cos { _usage('cos(x)') if scalar(@_) != 1; CORE::cos($_[0]) }
sub exit { _usage('exit(status)') if scalar(@_) != 1; CORE::exit($_[0]) }
sub exp { _usage('exp(x)') if scalar(@_) != 1; CORE::exp($_[0]) }
sub fcntl { _usage('fcntl(filehandle, cmd, arg)') if scalar(@_) != 3; CORE::fcntl($_[0], $_[1], $_[2]) }
sub fork { _usage('fork()') if scalar(@_) != 0; CORE::fork }
sub fstat { _usage('fstat(fd)') if scalar(@_) != 1; CORE::open my $dup, "<&", $_[0]; CORE::stat($dup) }
sub getc { _usage('getc(handle)') if scalar(@_) != 1; CORE::getc($_[0]) }
sub getchar { _usage('getchar()') if scalar(@_) != 0; CORE::getc(STDIN) }
sub getegid { _usage('getegid()') if scalar(@_) != 0; $) + 0 }
sub getenv { _usage('getenv(name)') if scalar(@_) != 1; $ENV{$_[0]} }
sub geteuid { _usage('geteuid()') if scalar(@_) != 0; $> + 0 }
sub getgid { _usage('getgid()') if scalar(@_) != 0; $( + 0 }
sub getgrgid { _usage('getgrgid(gid)') if scalar(@_) != 1; CORE::getgrgid($_[0]) }
sub getgrnam { _usage('getgrnam(name)') if scalar(@_) != 1; CORE::getgrnam($_[0]) }
sub getgroups { _usage('getgroups()') if scalar(@_) != 0; my %seen; grep !$seen{$_}++, split " ", $) }
sub getlogin { _usage('getlogin()') if scalar(@_) != 0; CORE::getlogin() }
sub getpgrp { _usage('getpgrp()') if scalar(@_) != 0; CORE::getpgrp }
sub getpwnam { _usage('getpwnam(name)') if scalar(@_) != 1; CORE::getpwnam($_[0]) }
sub getpwuid { _usage('getpwuid(uid)') if scalar(@_) != 1; CORE::getpwuid($_[0]) }
sub gets { _usage('gets()') if scalar(@_) != 0; scalar <STDIN> }
sub getuid { _usage('getuid()') if scalar(@_) != 0; $< }
sub gmtime { _usage('gmtime(time)') if scalar(@_) != 1; CORE::gmtime($_[0]) }
sub kill { _usage('kill(pid, sig)') if scalar(@_) != 2; CORE::kill $_[1], $_[0] }
sub link { _usage('link(oldfilename, newfilename)') if scalar(@_) != 2; CORE::link($_[0], $_[1]) }
sub localtime { _usage('localtime(time)') if scalar(@_) != 1; CORE::localtime($_[0]) }
sub log { _usage('log(x)') if scalar(@_) != 1; CORE::log($_[0]) }
sub mkdir { _usage('mkdir(directoryname, mode)') if scalar(@_) != 2; CORE::mkdir($_[0], $_[1]) }
sub opendir { _usage('opendir(directory)') if scalar(@_) != 1; my $dh; CORE::opendir($dh, $_[0]) ? $dh : undef }
sub raise { _usage('raise(sig)') if scalar(@_) != 1; CORE::kill $_[0], $$; }
sub readdir { _usage('readdir(dirhandle)') if scalar(@_) != 1; CORE::readdir($_[0]) }
sub remove { _usage('remove(filename)') if scalar(@_) != 1; (-d $_[0]) ? CORE::rmdir($_[0]) : CORE::unlink($_[0]) }
sub rename { _usage('rename(oldfilename, newfilename)') if scalar(@_) != 2; CORE::rename($_[0], $_[1]) }
sub rewind { _usage('rewind(filehandle)') if scalar(@_) != 1; CORE::seek($_[0],0,0) }
sub rewinddir { _usage('rewinddir(dirhandle)') if scalar(@_) != 1; CORE::rewinddir($_[0]) }
sub rmdir { _usage('rmdir(directoryname)') if scalar(@_) != 1; CORE::rmdir($_[0]) }
sub sin { _usage('sin(x)') if scalar(@_) != 1; CORE::sin($_[0]) }
sub sqrt { _usage('sqrt(x)') if scalar(@_) != 1; CORE::sqrt($_[0]) }
sub stat { _usage('stat(filename)') if scalar(@_) != 1; CORE::stat($_[0]) }
sub strstr { _usage('strstr(big, little)') if scalar(@_) != 2; CORE::index($_[0], $_[1]) }
sub system { _usage('system(command)') if scalar(@_) != 1; CORE::system($_[0]) }
sub time { _usage('time()') if scalar(@_) != 0; CORE::time }
sub umask { _usage('umask(mask)') if scalar(@_) != 1; CORE::umask($_[0]) }
sub unlink { _usage('unlink(filename)') if scalar(@_) != 1; CORE::unlink($_[0]) }
sub utime { _usage('utime(filename, atime, mtime)') if scalar(@_) != 3; CORE::utime($_[1], $_[2], $_[0]) }
sub wait { _usage('wait()') if scalar(@_) != 0; CORE::wait() }
sub waitpid { _usage('waitpid(pid, options)') if scalar(@_) != 2; CORE::waitpid($_[0], $_[1]) }

# The rest of perl's plain-Perl and stdio-shaped functions.
sub perror  { print STDERR "@_: " if @_; print STDERR $!, "\n" }
sub printf  { _usage('printf(pattern, args...)') if scalar(@_) < 1; CORE::printf STDOUT @_ }
sub sprintf { _usage('sprintf(pattern, args...)') if scalar(@_) == 0; CORE::sprintf(shift, @_) }
# sleep(3) answers the seconds NOT slept (0 unless a signal cut it short)
sub sleep   { _usage('sleep(seconds)') if scalar(@_) != 1; my $n = int($_[0]); my $slept = CORE::sleep($n); $n > $slept ? $n - $slept : 0 }
sub strtold { _usage('strtold(str)') if scalar(@_) != 1; strtod($_[0]) }
# ctermid / cuserid: glibc's controlling-terminal name, and the login name of
# the EFFECTIVE uid; L_ctermid / L_cuserid are glibc's buffer sizes.
sub L_ctermid () { 9 }
sub L_cuserid () { 9 }
sub ctermid { _usage('ctermid(s = 0)') if scalar(@_) > 1; '/dev/tty' }
sub cuserid { _usage('cuserid(s = 0)') if scalar(@_) > 1; scalar CORE::getpwuid($>) }
# names in perl's export list that are not a macro POSIX defines: perl's XS
# AUTOLOAD dies at the call
sub stdin  { _no_macro('stdin is not a valid POSIX macro') }
sub stdout { _no_macro('stdout is not a valid POSIX macro') }
sub stderr { _no_macro('stderr is not a valid POSIX macro') }
sub signal { _no_macro('signal is not a valid POSIX macro') }

# sys/stat.h's mode tests are Fcntl's (perl's POSIX imports them from Fcntl)
sub S_ISBLK  { Fcntl::S_ISBLK($_[0]) }
sub S_ISCHR  { Fcntl::S_ISCHR($_[0]) }
sub S_ISDIR  { Fcntl::S_ISDIR($_[0]) }
sub S_ISFIFO { Fcntl::S_ISFIFO($_[0]) }
sub S_ISLNK  { Fcntl::S_ISLNK($_[0]) }
sub S_ISREG  { Fcntl::S_ISREG($_[0]) }
sub S_ISSOCK { Fcntl::S_ISSOCK($_[0]) }

# ----------------------------------------------------------------- exports

# perl 5.40.3's own lists RESTRICTED to what is above (perl's
# @EXPORT, @EXPORT_OK and %EXPORT_TAGS, each name kept when it is defined here;
# s543z, #5506).  Names that are also perl
# BUILTINS are not in perl's @EXPORT (they are EXPORT_OK), and that matters
# here: an imported sub named like a builtin DISPLACES it (task #1870).  The
# lists are LITERAL so the parser reads them (Pl::Parser::module_import_sets).
our @EXPORT = qw(
    ARG_MAX B0 B110 B1200 B134 B150 B1800 B19200 B200 B2400 B300 B38400 B4800 B50 B600 B75 B9600
    BRKINT BUFSIZ CHAR_BIT CHAR_MAX CHAR_MIN CHILD_MAX CLK_TCK CLOCAL CLOCKS_PER_SEC CREAD CS5 CS6
    CS7 CS8 CSIZE CSTOPB DBL_DIG DBL_EPSILON DBL_MANT_DIG DBL_MAX DBL_MAX_10_EXP DBL_MAX_EXP DBL_MIN
    DBL_MIN_10_EXP DBL_MIN_EXP E2BIG EACCES EADDRINUSE EADDRNOTAVAIL EAFNOSUPPORT EAGAIN EALREADY
    EBADF EBADMSG EBUSY ECANCELED ECHILD ECHO ECHOE ECHOK ECHONL ECONNABORTED ECONNREFUSED
    ECONNRESET EDEADLK EDESTADDRREQ EDOM EDQUOT EEXIST EFAULT EFBIG EHOSTDOWN EHOSTUNREACH EIDRM
    EILSEQ EINPROGRESS EINTR EINVAL EIO EISCONN EISDIR ELOOP EMFILE EMLINK EMSGSIZE ENAMETOOLONG
    ENETDOWN ENETRESET ENETUNREACH ENFILE ENOBUFS ENODATA ENODEV ENOENT ENOEXEC ENOLCK ENOLINK
    ENOMEM ENOMSG ENOPROTOOPT ENOSPC ENOSR ENOSTR ENOSYS ENOTBLK ENOTCONN ENOTDIR ENOTEMPTY
    ENOTRECOVERABLE ENOTSOCK ENOTSUP ENOTTY ENXIO EOF EOPNOTSUPP EOTHER EOVERFLOW EOWNERDEAD EPERM
    EPFNOSUPPORT EPIPE EPROCLIM EPROTO EPROTONOSUPPORT EPROTOTYPE ERANGE EREMOTE ERESTART EROFS
    ESHUTDOWN ESOCKTNOSUPPORT ESPIPE ESRCH ESTALE ETIME ETIMEDOUT ETOOMANYREFS ETXTBSY EUSERS
    EWOULDBLOCK EXDEV EXIT_FAILURE EXIT_SUCCESS FD_CLOEXEC FILENAME_MAX FLT_DIG FLT_EPSILON
    FLT_MANT_DIG FLT_MAX FLT_MAX_10_EXP FLT_MAX_EXP FLT_MIN FLT_MIN_10_EXP FLT_MIN_EXP FLT_RADIX
    FLT_ROUNDS FP_ILOGB0 FP_ILOGBNAN FP_INFINITE FP_NAN FP_NORMAL FP_SUBNORMAL FP_ZERO F_DUPFD
    F_GETFD F_GETFL F_GETLK F_OK F_RDLCK F_SETFD F_SETFL F_SETLK F_SETLKW F_UNLCK F_WRLCK HUGE_VAL
    HUPCL ICANON ICRNL IEXTEN IGNBRK IGNCR IGNPAR INFINITY INLCR INPCK INT_MAX INT_MIN ISIG ISTRIP
    IXOFF IXON LC_ADDRESS LC_ALL LC_COLLATE LC_CTYPE LC_IDENTIFICATION LC_MEASUREMENT LC_MESSAGES
    LC_MONETARY LC_NAME LC_NUMERIC LC_PAPER LC_SYNTAX LC_TELEPHONE LC_TIME LC_TOD LDBL_DIG
    LDBL_EPSILON LDBL_MANT_DIG LDBL_MAX LDBL_MAX_10_EXP LDBL_MAX_EXP LDBL_MIN LDBL_MIN_10_EXP
    LDBL_MIN_EXP LINK_MAX LONG_MAX LONG_MIN L_ctermid L_cuserid MAX_CANON MAX_INPUT MB_CUR_MAX
    MB_LEN_MAX M_1_PI M_2_PI M_2_SQRTPI M_E M_LN10 M_LN2 M_LOG10E M_LOG2E M_PI M_PI_2 M_PI_4
    M_SQRT1_2 M_SQRT2 NAME_MAX NAN NCCS NDEBUG NGROUPS_MAX NOFLSH NULL OPEN_MAX OPOST O_ACCMODE
    O_APPEND O_CREAT O_EXCL O_NOCTTY O_NONBLOCK O_RDONLY O_RDWR O_TRUNC O_WRONLY PARENB PARMRK
    PARODD PATH_MAX PIPE_BUF RAND_MAX R_OK SA_NOCLDSTOP SA_NOCLDWAIT SA_NODEFER SA_ONSTACK
    SA_RESETHAND SA_RESTART SA_SIGINFO SCHAR_MAX SCHAR_MIN SEEK_CUR SEEK_END SEEK_SET SHRT_MAX
    SHRT_MIN SIGABRT SIGALRM SIGBUS SIGCHLD SIGCONT SIGFPE SIGHUP SIGILL SIGINT SIGKILL SIGPIPE
    SIGPOLL SIGPROF SIGQUIT SIGRTMAX SIGRTMIN SIGSEGV SIGSTOP SIGSYS SIGTERM SIGTRAP SIGTSTP SIGTTIN
    SIGTTOU SIGURG SIGUSR1 SIGUSR2 SIGVTALRM SIGXCPU SIGXFSZ SIG_BLOCK SIG_DFL SIG_ERR SIG_IGN
    SIG_SETMASK SIG_UNBLOCK SSIZE_MAX STDERR_FILENO STDIN_FILENO STDOUT_FILENO STREAM_MAX S_IRGRP
    S_IROTH S_IRUSR S_IRWXG S_IRWXO S_IRWXU S_ISBLK S_ISCHR S_ISDIR S_ISFIFO S_ISGID S_ISLNK S_ISREG
    S_ISSOCK S_ISUID S_IWGRP S_IWOTH S_IWUSR S_IXGRP S_IXOTH S_IXUSR TCIFLUSH TCIOFF TCIOFLUSH TCION
    TCOFLUSH TCOOFF TCOON TCSADRAIN TCSAFLUSH TCSANOW TMP_MAX TOSTOP TZNAME_MAX UCHAR_MAX UINT_MAX
    ULONG_MAX USHRT_MAX VEOF VEOL VERASE VINTR VKILL VMIN VQUIT VSTART VSTOP VSUSP VTIME WEXITSTATUS
    WIFEXITED WIFSIGNALED WIFSTOPPED WNOHANG WSTOPSIG WTERMSIG WUNTRACED W_OK X_OK _POSIX_ARG_MAX
    _POSIX_CHILD_MAX _POSIX_CHOWN_RESTRICTED _POSIX_JOB_CONTROL _POSIX_LINK_MAX _POSIX_MAX_CANON
    _POSIX_MAX_INPUT _POSIX_NAME_MAX _POSIX_NGROUPS_MAX _POSIX_NO_TRUNC _POSIX_OPEN_MAX
    _POSIX_PATH_MAX _POSIX_PIPE_BUF _POSIX_SAVED_IDS _POSIX_SSIZE_MAX _POSIX_STREAM_MAX
    _POSIX_TZNAME_MAX _POSIX_VDISABLE _POSIX_VERSION _exit access acos asctime asin assert atan
    atexit atof atoi atol bsearch calloc ceil clearerr clock cosh ctermid ctime cuserid difftime div
    dup dup2 errno execl execle execlp execv execve execvp fabs fclose fdopen feof ferror fflush fgetc
    fgetpos fgets floor fmod fopen fprintf fputc fputs fread free freopen frexp fscanf fseek fsetpos
    fstat fsync ftell fwrite getchar getcwd getegid getenv geteuid getgid getgroups getpid gets
    getuid isatty labs ldexp ldiv localeconv log10 longjmp malloc memchr memcmp memcpy memmove
    memset mktime modf offsetof perror pow putc putchar puts qsort raise realloc remove rewind scanf
    setbuf setjmp setlocale setvbuf siglongjmp signal sigsetjmp sinh sscanf stderr stdin stdout
    strcat strchr strcmp strcpy strcspn strerror strftime strlen strncat strncmp strncpy strpbrk
    strrchr strspn strstr strtod strtok strtol strtoul tan tanh tmpfile tmpnam tzname tzset ungetc
    vfprintf vprintf vsprintf
);

our @EXPORT_OK = qw(
    BUS_ADRALN BUS_ADRERR BUS_OBJERR CLD_CONTINUED CLD_DUMPED CLD_EXITED CLD_KILLED CLD_STOPPED
    CLD_TRAPPED EAI_AGAIN EAI_BADFLAGS EAI_FAIL EAI_FAMILY EAI_MEMORY EAI_NONAME EAI_OVERFLOW
    EAI_SERVICE EAI_SOCKTYPE EAI_SYSTEM FE_DOWNWARD FE_TONEAREST FE_TOWARDZERO FE_UPWARD FPE_FLTDIV
    FPE_FLTINV FPE_FLTOVF FPE_FLTRES FPE_FLTSUB FPE_FLTUND FPE_INTDIV FPE_INTOVF ILL_BADSTK
    ILL_COPROC ILL_ILLADR ILL_ILLOPC ILL_ILLOPN ILL_ILLTRP ILL_PRVOPC ILL_PRVREG Inf L_tmpnam
    MSG_CTRUNC MSG_DONTROUTE MSG_EOR MSG_OOB MSG_PEEK MSG_TRUNC MSG_WAITALL NaN POLL_ERR POLL_HUP
    POLL_IN POLL_MSG POLL_OUT POLL_PRI PRIO_PGRP PRIO_PROCESS PRIO_USER SEGV_ACCERR SEGV_MAPERR
    SI_ASYNCIO SI_MESGQ SI_QUEUE SI_TIMER SI_USER TRAP_BRKPT TRAP_TRACE acosh asinh atanh cbrt
    copysign erf erfc exp2 expm1 fdim fegetround fma fmax fmin fpclassify hypot ilogb isfinite
    isgreater isgreaterequal isinf isless islessequal islessgreater isnan isnormal isunordered j0 j1
    jn lgamma log1p log2 logb lrint lround nan nearbyint nextafter nexttoward remainder remquo rint
    round scalbn signbit strtold tgamma trunc y0 y1 yn
);

# perl's EXPORT_OK names that are also perl BUILTINS, kept OUT of the literal list
# above (s543z): the parser reads that list as SUBS every importer knows
# (Pl::Parser's export_names), and a known sub `time` made `time - $t0` parse as
# time(-$t0) after any `use POSIX`.  Exporter still has them, so `use POSIX
# qw(time)` imports -- and overrides the builtin -- as in perl.
my @BUILTIN_NAMED = qw(
    abs alarm atan2 chdir chmod chown closedir cos exit exp fcntl fileno fork getc getgrgid getgrnam
    getlogin getpgrp getppid getpwnam getpwuid gmtime kill link localtime log mkdir opendir printf
    rand readdir rename rewinddir rmdir sin sleep sprintf sqrt srand stat system time umask unlink
    utime wait waitpid
);
push @EXPORT_OK, @BUILTIN_NAMED;

our %EXPORT_TAGS = (
    assert_h => [qw(
        NDEBUG assert
    )],
    ctype_h => [],
    dirent_h => [],
    errno_h => [qw(
        E2BIG EACCES EADDRINUSE EADDRNOTAVAIL EAFNOSUPPORT EAGAIN EALREADY EBADF EBADMSG EBUSY
        ECANCELED ECHILD ECONNABORTED ECONNREFUSED ECONNRESET EDEADLK EDESTADDRREQ EDOM EDQUOT
        EEXIST EFAULT EFBIG EHOSTDOWN EHOSTUNREACH EIDRM EILSEQ EINPROGRESS EINTR EINVAL EIO EISCONN
        EISDIR ELOOP EMFILE EMLINK EMSGSIZE ENAMETOOLONG ENETDOWN ENETRESET ENETUNREACH ENFILE
        ENOBUFS ENODATA ENODEV ENOENT ENOEXEC ENOLCK ENOLINK ENOMEM ENOMSG ENOPROTOOPT ENOSPC ENOSR
        ENOSTR ENOSYS ENOTBLK ENOTCONN ENOTDIR ENOTEMPTY ENOTRECOVERABLE ENOTSOCK ENOTSUP ENOTTY
        ENXIO EOPNOTSUPP EOTHER EOVERFLOW EOWNERDEAD EPERM EPFNOSUPPORT EPIPE EPROCLIM EPROTO
        EPROTONOSUPPORT EPROTOTYPE ERANGE EREMOTE ERESTART EROFS ESHUTDOWN ESOCKTNOSUPPORT ESPIPE
        ESRCH ESTALE ETIME ETIMEDOUT ETOOMANYREFS ETXTBSY EUSERS EWOULDBLOCK EXDEV errno
    )],
    fcntl_h => [qw(
        FD_CLOEXEC F_DUPFD F_GETFD F_GETFL F_GETLK F_RDLCK F_SETFD F_SETFL F_SETLK F_SETLKW F_UNLCK
        F_WRLCK O_ACCMODE O_APPEND O_CREAT O_EXCL O_NOCTTY O_NONBLOCK O_RDONLY O_RDWR O_TRUNC
        O_WRONLY SEEK_CUR SEEK_END SEEK_SET S_IRGRP S_IROTH S_IRUSR S_IRWXG S_IRWXO S_IRWXU S_ISBLK
        S_ISCHR S_ISDIR S_ISFIFO S_ISGID S_ISLNK S_ISREG S_ISSOCK S_ISUID S_IWGRP S_IWOTH S_IWUSR
    )],
    fenv_h => [qw(
        FE_DOWNWARD FE_TONEAREST FE_TOWARDZERO FE_UPWARD fegetround
    )],
    float_h => [qw(
        DBL_DIG DBL_EPSILON DBL_MANT_DIG DBL_MAX DBL_MAX_10_EXP DBL_MAX_EXP DBL_MIN DBL_MIN_10_EXP
        DBL_MIN_EXP FLT_DIG FLT_EPSILON FLT_MANT_DIG FLT_MAX FLT_MAX_10_EXP FLT_MAX_EXP FLT_MIN
        FLT_MIN_10_EXP FLT_MIN_EXP FLT_RADIX FLT_ROUNDS LDBL_DIG LDBL_EPSILON LDBL_MANT_DIG LDBL_MAX
        LDBL_MAX_10_EXP LDBL_MAX_EXP LDBL_MIN LDBL_MIN_10_EXP LDBL_MIN_EXP
    )],
    grp_h => [],
    limits_h => [qw(
        ARG_MAX CHAR_BIT CHAR_MAX CHAR_MIN CHILD_MAX INT_MAX INT_MIN LINK_MAX LONG_MAX LONG_MIN
        MAX_CANON MAX_INPUT MB_LEN_MAX NAME_MAX NGROUPS_MAX OPEN_MAX PATH_MAX PIPE_BUF SCHAR_MAX
        SCHAR_MIN SHRT_MAX SHRT_MIN SSIZE_MAX STREAM_MAX TZNAME_MAX UCHAR_MAX UINT_MAX ULONG_MAX
        USHRT_MAX _POSIX_ARG_MAX _POSIX_CHILD_MAX _POSIX_LINK_MAX _POSIX_MAX_CANON _POSIX_MAX_INPUT
        _POSIX_NAME_MAX _POSIX_NGROUPS_MAX _POSIX_OPEN_MAX _POSIX_PATH_MAX _POSIX_PIPE_BUF
        _POSIX_SSIZE_MAX _POSIX_STREAM_MAX _POSIX_TZNAME_MAX
    )],
    locale_h => [qw(
        LC_ADDRESS LC_ALL LC_COLLATE LC_CTYPE LC_IDENTIFICATION LC_MEASUREMENT LC_MESSAGES
        LC_MONETARY LC_NAME LC_NUMERIC LC_PAPER LC_SYNTAX LC_TELEPHONE LC_TIME LC_TOD NULL
        localeconv setlocale
    )],
    math_h => [qw(
        FP_ILOGB0 FP_ILOGBNAN FP_INFINITE FP_NAN FP_NORMAL FP_SUBNORMAL FP_ZERO HUGE_VAL INFINITY
        M_1_PI M_2_PI M_2_SQRTPI M_E M_LN10 M_LN2 M_LOG10E M_LOG2E M_PI M_PI_2 M_PI_4 M_SQRT1_2
        M_SQRT2 NAN acos asin atan ceil cosh fabs floor fmod frexp ldexp log10 modf pow sinh tan
        tanh
    )],
    math_h_c99 => [qw(
        FP_ILOGB0 FP_ILOGBNAN FP_INFINITE FP_NAN FP_NORMAL FP_SUBNORMAL FP_ZERO HUGE_VAL INFINITY
        Inf M_1_PI M_2_PI M_2_SQRTPI M_E M_LN10 M_LN2 M_LOG10E M_LOG2E M_PI M_PI_2 M_PI_4 M_SQRT1_2
        M_SQRT2 NAN NaN acos acosh asin asinh atan atanh cbrt ceil copysign cosh erf erfc exp2 expm1
        fabs fdim floor fma fmax fmin fmod fpclassify frexp hypot ilogb isfinite isgreater
        isgreaterequal isinf isless islessequal islessgreater isnan isnormal isunordered j0 j1 jn
        ldexp lgamma log10 log1p log2 logb lrint lround modf nan nearbyint nextafter nexttoward pow
        remainder remquo rint round scalbn signbit sinh tan tanh tgamma trunc y0 y1 yn
    )],
    nan_payload => [],
    netdb_h => [qw(
        EAI_AGAIN EAI_BADFLAGS EAI_FAIL EAI_FAMILY EAI_MEMORY EAI_NONAME EAI_OVERFLOW EAI_SERVICE
        EAI_SOCKTYPE EAI_SYSTEM
    )],
    pwd_h => [],
    setjmp_h => [qw(
        longjmp setjmp siglongjmp sigsetjmp
    )],
    signal_h => [qw(
        SA_NOCLDSTOP SA_NOCLDWAIT SA_NODEFER SA_ONSTACK SA_RESETHAND SA_RESTART SA_SIGINFO SIGABRT
        SIGALRM SIGBUS SIGCHLD SIGCONT SIGFPE SIGHUP SIGILL SIGINT SIGKILL SIGPIPE SIGPOLL SIGPROF
        SIGQUIT SIGRTMAX SIGRTMIN SIGSEGV SIGSTOP SIGSYS SIGTERM SIGTRAP SIGTSTP SIGTTIN SIGTTOU
        SIGURG SIGUSR1 SIGUSR2 SIGVTALRM SIGXCPU SIGXFSZ SIG_BLOCK SIG_DFL SIG_ERR SIG_IGN
        SIG_SETMASK SIG_UNBLOCK raise signal
    )],
    signal_h_si_code => [qw(
        BUS_ADRALN BUS_ADRERR BUS_OBJERR CLD_CONTINUED CLD_DUMPED CLD_EXITED CLD_KILLED CLD_STOPPED
        CLD_TRAPPED FPE_FLTDIV FPE_FLTINV FPE_FLTOVF FPE_FLTRES FPE_FLTSUB FPE_FLTUND FPE_INTDIV
        FPE_INTOVF ILL_BADSTK ILL_COPROC ILL_ILLADR ILL_ILLOPC ILL_ILLOPN ILL_ILLTRP ILL_PRVOPC
        ILL_PRVREG POLL_ERR POLL_HUP POLL_IN POLL_MSG POLL_OUT POLL_PRI SEGV_ACCERR SEGV_MAPERR
        SI_ASYNCIO SI_MESGQ SI_QUEUE SI_TIMER SI_USER TRAP_BRKPT TRAP_TRACE
    )],
    stdarg_h => [],
    stddef_h => [qw(
        NULL offsetof
    )],
    stdio_h => [qw(
        BUFSIZ EOF FILENAME_MAX L_ctermid L_cuserid NULL SEEK_CUR SEEK_END SEEK_SET STREAM_MAX
        TMP_MAX clearerr fclose fdopen feof ferror fflush fgetc fgetpos fgets fopen fprintf fputc
        fputs fread freopen fscanf fseek fsetpos ftell fwrite getchar gets perror putc putchar puts
        remove rewind scanf setbuf setvbuf sscanf stderr stdin stdout tmpfile tmpnam ungetc vfprintf
        vprintf vsprintf
    )],
    stdlib_h => [qw(
        EXIT_FAILURE EXIT_SUCCESS MB_CUR_MAX NULL RAND_MAX atexit atof atoi atol bsearch calloc div
        free getenv labs ldiv malloc qsort realloc strtod strtol strtoul
    )],
    stdlib_h_c99 => [qw(
        EXIT_FAILURE EXIT_SUCCESS MB_CUR_MAX NULL RAND_MAX atexit atof atoi atol bsearch calloc div
        free getenv labs ldiv malloc qsort realloc strtod strtol strtold strtoul
    )],
    string_h => [qw(
        NULL memchr memcmp memcpy memmove memset strcat strchr strcmp strcpy strcspn strerror strlen
        strncat strncmp strncpy strpbrk strrchr strspn strstr strtok
    )],
    sys_resource_h => [qw(
        PRIO_PGRP PRIO_PROCESS PRIO_USER
    )],
    sys_socket_h => [qw(
        MSG_CTRUNC MSG_DONTROUTE MSG_EOR MSG_OOB MSG_PEEK MSG_TRUNC MSG_WAITALL
    )],
    sys_stat_h => [qw(
        S_IRGRP S_IROTH S_IRUSR S_IRWXG S_IRWXO S_IRWXU S_ISBLK S_ISCHR S_ISDIR S_ISFIFO S_ISGID
        S_ISLNK S_ISREG S_ISSOCK S_ISUID S_IWGRP S_IWOTH S_IWUSR S_IXGRP S_IXOTH S_IXUSR fstat
    )],
    sys_times_h => [],
    sys_types_h => [],
    sys_utsname_h => [],
    sys_wait_h => [qw(
        WEXITSTATUS WIFEXITED WIFSIGNALED WIFSTOPPED WNOHANG WSTOPSIG WTERMSIG WUNTRACED
    )],
    termios_h => [qw(
        B0 B110 B1200 B134 B150 B1800 B19200 B200 B2400 B300 B38400 B4800 B50 B600 B75 B9600 BRKINT
        CLOCAL CREAD CS5 CS6 CS7 CS8 CSIZE CSTOPB ECHO ECHOE ECHOK ECHONL HUPCL ICANON ICRNL IEXTEN
        IGNBRK IGNCR IGNPAR INLCR INPCK ISIG ISTRIP IXOFF IXON NCCS NOFLSH OPOST PARENB PARMRK
        PARODD TCIFLUSH TCIOFF TCIOFLUSH TCION TCOFLUSH TCOOFF TCOON TCSADRAIN TCSAFLUSH TCSANOW
        TOSTOP VEOF VEOL VERASE VINTR VKILL VMIN VQUIT VSTART VSTOP VSUSP VTIME
    )],
    time_h => [qw(
        CLK_TCK CLOCKS_PER_SEC NULL asctime clock ctime difftime mktime strftime tzname tzset
    )],
    unistd_h => [qw(
        F_OK NULL R_OK SEEK_CUR SEEK_END SEEK_SET STDERR_FILENO STDIN_FILENO STDOUT_FILENO W_OK X_OK
        _POSIX_CHOWN_RESTRICTED _POSIX_JOB_CONTROL _POSIX_NO_TRUNC _POSIX_SAVED_IDS _POSIX_VDISABLE
        _POSIX_VERSION _exit access ctermid cuserid dup dup2 execl execle execlp execv execve execvp
        fsync getcwd getegid geteuid getgid getgroups getpid getuid isatty
    )],
    utime_h => [],
);

1;
