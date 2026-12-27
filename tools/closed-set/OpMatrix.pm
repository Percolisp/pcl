# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

package OpMatrix;
# OpMatrix.pm -- the lists behind op-matrix.pl and op-alias.pl: perl's
# operators x operand values x contexts (batch s556m, task #8539; the study
# with twenty operators is s556p4's, docs/details-plan-s556.md section 5).
#
# THE LISTS WERE WRITTEN BEFORE THE FIRST RUN and are not edited to make a
# cell agree.  perl is the filter: what `perl -c' rejects is never compared.
use strict;
use warnings;
use Digest::MD5 qw(md5_hex);
use File::Spec;
use ClosedSet;

# d() breaks a run of more than eleven digits: ClosedSet.pm masks those as an
# address, and here they are 64-bit results.  ls() leaves out the runner's own
# files, which a cell run alone finds beside it.
my $PRE = <<'EOP';
use strict; no warnings; use feature qw(bitwise say fc isa);
use constant KON => 'N2';
package PlainC; sub hi { return 'hi' }
package OvO; use overload '0+' => sub { 7 }, '""' => sub { 'ov7' }, 'bool' => sub { 1 }, fallback => 1; sub hi { return 'hi' }
package TieS; sub TIESCALAR { my ($c, $v) = @_; return bless [$v], $c } sub FETCH { return $_[0][0] } sub STORE { $_[0][0] = $_[1]; return }
package main;
sub d { my ($v) = @_; return 'U' if !defined $v; return 'REF:' . ref($v) if ref $v; my $s = "$v"; $s =~ s/([^ -~])/sprintf '\\x{%x}', ord $1/ge; $s =~ s/(\d{11})(?=\d)/$1_/g if $s !~ /0x/; return "'$s'" }
sub l { return scalar(@_) . ':' . join(',', map { d($_) } @_) }
sub mkf { open my $o, '>', 'f.txt' or die 'mkf'; print $o "line1\nline2\n"; close $o; return }
sub ls { opendir my $q, '.' or return '?'; my @n = sort grep { !/^\.|^[pq]\.(?:out|err|rc)\z/ } readdir $q; closedir $q; return join(',', map { d($_) } @n) }
sub clk { return defined $_[0] ? 'CLOCK' : undef }
sub er { my ($e) = @_; $e =~ s/ at \S+ line \d+\.\n\z/ at F/ if !ref $e; return d($e) }
EOP

# ------------------------------------------------------- the operand VALUES
# name => [ set-up, expression, what is read back afterwards, close ]; V = the
# variable of that operand.  `ref' = a plain reference: its number and the
# digits of its text are an address (a ruled representation), so a slot of
# kind `n' below does not get it (`reset' reads the digits as names).
my @POOL = (
  [ undef   => 'my V;',                              'V', 'V' ],
  [ empty   => q{my V = '';},                        'V', 'V' ],
  [ zero    => q{my V = '0';},                       'V', 'V' ],
  [ zero0   => q{my V = '0.0';},                     'V', 'V' ],
  [ zbt     => q{my V = '0 but true';},              'V', 'V' ],
  [ lead    => q{my V = ' 12abc';},                  'V', 'V' ],
  [ e21     => q{my V = 1e21;},                      'V', 'V' ],
  [ negz    => q{my V = -0.0;},                      'V', 'V' ],
  [ nan     => q{my V = 9**9**9; V = V - V;},        'V', 'V' ],
  [ inf     => q{my V = 9**9**9;},                   'V', 'V' ],
  [ uvmax   => q{my V = 18446744073709551615;},      'V', 'V' ],
  [ big     => q{my V = '18446744073709551617';},    'V', 'V' ],
  [ wide    => q{my V = "\x{263a}b";},               'V', 'V' ],
  [ bytes   => q{my V = "\xe9\xff";},                'V', 'V' ],
  [ aref    => q{my V = [1, 2];},                    'V', 'V' ],
  [ href    => q{my V = {a => 1};},                  'V', 'V' ],
  [ cref    => q{my V = sub { 7 };},                 'V', 'V' ],
  [ sref    => q{my V = \(my $o = 's');},            'V', 'V' ],
  [ regex   => q{my V = qr/a.c/;},                   'V', 'V' ],
  [ fh      => q{mkf(); open my V, '<', 'f.txt' or die;}, 'V', 'V' ],
  [ dh      => q{opendir my V, '.' or die;},         'V', 'V' ],
  [ object  => q{my V = bless {}, 'PlainC';},        'V', 'V' ],
  [ overl   => q{my V = bless [], 'OvO';},           'V', 'V' ],
  [ tied    => q{tie my V, 'TieS', '5';},            'V', 'V' ],
  [ magic   => q{'ab12' =~ /(\d+)/;},                '$1', '$1' ],
  [ const   => '',                                   'KON', 'KON' ],
  [ topic   => q[for (my V = 'A3') {],               '$_', 'V', '}' ],
  [ int3    => q{my V = 3;},                         'V', 'V' ],
  [ negf    => q{my V = -3.7;},                      'V', 'V' ],
  [ fname   => q{mkf(); my V = 'f.txt';},            'V', 'V' ],
);
my %REFS = map { $_ => 1 } qw(aref href cref sref regex fh dh object);
my %KIND = (fh => 'GLOB', dh => 'GLOB');      # the two whose text opens with one word
my %VAL  = map { $_->[0] => $_ } @POOL;

# ------------------------------------------------------------ the CONTEXTS
# E = the operator's expression; $R gets what the context saw.
my @CTX = (
  [ void   => 'E; $R = "-";' ],
  [ scalar => 'my $r = E; $R = d($r);' ],
  [ list   => 'my @r = E; $R = l(@r);' ],
  [ bool   => '$R = (E) ? "T" : "F";' ],
  [ string => '$R = d("<@{[ E ]}>");' ],
  [ lvalue => 'E = "w"; $R = "-";' ],
  [ local  => 'local E = "w"; $R = "-";' ],
);
my $ALIAS = [ alias => 'for (E) { $R .= d($_); $_ = "w" }' ];

# ----------------------------------------------------------- the OPERATORS
# op :: slots :: expression :: word :: set-up :: shown :: flags
#   slots  one letter an operand: s any value, n no plain reference, o any,
#          but not two references of one kind in one cell (their order is that
#          of two addresses)
#   word   N=EXPR: slot N gets one more value, a legal word of that slot
#   shown  read after the operator, beside the operands
#   flags  ClosedSet.pm's; `undigits' = digits, only where an operand is undef
my $OPS = <<'EOT';
scalar      :: s    :: scalar(?1)
gelem       :: ss   :: *{+?1}{+?2}                      :: 2='IO'
rv2gv       :: s    :: *{+?1}
rv2sv       :: s    :: ${+?1}
av2arylen   :: s    :: $#{+?1}
rv2cv       :: s    :: \&{+?1}
prototype   :: s    :: prototype(?1)                    :: 1='CORE::push'
refgen      :: ss   :: \(?1, ?2)
srefgen     :: s    :: (\ ?1)
ref         :: s    :: ref(?1)
bless       :: ss   :: bless(?1, ?2)
backtick    :: n    :: qx{?1}                           :: 1='echo a; echo b'
glob        :: s    :: glob(?1)                         :: 1='*.txt'
readline    :: s    :: readline(?1)
match       :: ss   :: (?1 =~ /?2/)
qr          :: s    :: qr/?1/
subst       :: sss  :: (?1 =~ s/?2/?3/)
trans       :: n    :: (?1 =~ tr/a-c0-5/A-C5-9/)
transr      :: n    :: (?1 =~ tr/a-c0-5/A-C5-9/r)
sassign     :: ss   :: (?1 = ?2)
aassign     :: ss   :: ((?1, $p) = (?2, 5))             :: :: my $p; :: d($p)
chop        :: ss   :: chop(?1, ?2)
chomp       :: ss   :: chomp(?1, ?2)                    :: 1="line\n"
defined     :: s    :: defined(?1)
undef       :: s    :: undef(?1)
study       :: s    :: study(?1)
pos         :: s    :: pos(?1)
preinc      :: n    :: (++?1)
predec      :: n    :: (--?1)
postinc     :: n    :: (?1++)
postdec     :: n    :: (?1--)
pow         :: nn   :: (?1 ** ?2)
multiply    :: nn   :: (?1 * ?2)
divide      :: nn   :: (?1 / ?2)
modulo      :: nn   :: (?1 % ?2)
repeat      :: sn   :: (?1 x ?2)
add         :: nn   :: (?1 + ?2)
subtract    :: nn   :: (?1 - ?2)
concat      :: ss   :: (?1 . ?2)
stringify   :: s    :: "?1"
left_shift  :: nn   :: (?1 << ?2)
right_shift :: nn   :: (?1 >> ?2)
lt          :: nn   :: (?1 < ?2)
gt          :: nn   :: (?1 > ?2)
le          :: nn   :: (?1 <= ?2)
ge          :: nn   :: (?1 >= ?2)
eq          :: ss   :: (?1 == ?2)
ne          :: ss   :: (?1 != ?2)
ncmp        :: nn   :: (?1 <=> ?2)
slt         :: oo   :: (?1 lt ?2)
sgt         :: oo   :: (?1 gt ?2)
sle         :: oo   :: (?1 le ?2)
sge         :: oo   :: (?1 ge ?2)
seq         :: ss   :: (?1 eq ?2)
sne         :: ss   :: (?1 ne ?2)
scmp        :: oo   :: (?1 cmp ?2)
bit_and     :: nn   :: (?1 & ?2)
bit_xor     :: nn   :: (?1 ^ ?2)
bit_or      :: nn   :: (?1 | ?2)
sbit_and    :: nn   :: (?1 &. ?2)
sbit_xor    :: nn   :: (?1 ^. ?2)
sbit_or     :: nn   :: (?1 |. ?2)
negate      :: n    :: (-(?1))
not         :: s    :: (!?1)
complement  :: n    :: (~?1)
scomplement :: n    :: (~. ?1)
atan2       :: nn   :: atan2(?1, ?2)
sin         :: n    :: sin(?1)
cos         :: n    :: cos(?1)
rand        :: n    :: rand(?1) :: :: :: :: digits
srand       :: n    :: srand(?1) :: :: :: :: undigits
exp         :: n    :: exp(?1)
log         :: n    :: log(?1)
sqrt        :: n    :: sqrt(?1)
int         :: n    :: int(?1)
hex         :: n    :: hex(?1)
oct         :: n    :: oct(?1)
abs         :: n    :: abs(?1)
length      :: n    :: length(?1)
substr      :: nnns :: substr(?1, ?2, ?3, ?4)
vec         :: nnn  :: vec(?1, ?2, ?3)                  :: 3=8
index       :: nnn  :: index(?1, ?2, ?3)
rindex      :: nnn  :: rindex(?1, ?2, ?3)
sprintf     :: sn   :: sprintf(?1, ?2)                  :: 1='%s|%d'
ord         :: s    :: ord(?1)
chr         :: n    :: chr(?1)
crypt       :: nn   :: crypt(?1, ?2)                    :: 2='ab'
ucfirst     :: s    :: ucfirst(?1)
lcfirst     :: s    :: lcfirst(?1)
uc          :: n    :: uc(?1)
lc          :: s    :: lc(?1)
quotemeta   :: s    :: quotemeta(?1)
rv2av       :: s    :: @{+?1}
aelem       :: sn   :: ?1->[?2]
aslice      :: sn   :: @{+?1}[?2, 1]
kvaslice    :: sn   :: %{+?1}[?2, 1]
aeach       :: s    :: each(@{+?1})
avalues     :: s    :: values(@{+?1})
akeys       :: s    :: keys(@{+?1})
each        :: s    :: each(%{+?1})
values      :: s    :: values(%{+?1})
keys        :: s    :: keys(%{+?1})
delete      :: ss   :: delete(?1->{+?2})                :: 2='a'
exists      :: ss   :: exists(?1->{+?2})                :: 2='a'
rv2hv       :: s    :: %{+?1}
helem       :: ss   :: ?1->{+?2}                        :: 2='a'
hslice      :: ss   :: @{+?1}{+?2, 'a'}
kvhslice    :: ss   :: %{+?1}{+?2, 'a'}
unpack      :: nn   :: unpack(?1, ?2)                   :: 1='A2 C'
pack        :: sn   :: pack(?1, ?2)                     :: 1='NA*'
split       :: snn  :: split(?1, ?2, ?3)                :: 1='b'
join        :: ss   :: join(?1, ?2, 'm')
lslice      :: ssn  :: (?1, ?2)[?3]
anonlist    :: ss   :: @{[?1, ?2]}
anonhash    :: ss   :: %{+{?1, ?2}}
splice      :: nns  :: splice(@q, ?1, ?2, ?3)           :: :: my @q = (1 .. 5); :: l(@q)
push        :: ss   :: push(@{+?1}, ?2)
pop         :: s    :: pop(@{+?1})
shift       :: s    :: shift(@{+?1})
unshift     :: ss   :: unshift(@{+?1}, ?2)
sort        :: oo   :: sort(?1, ?2)
reverse     :: nn   :: reverse(?1, ?2)
grepstart   :: ss   :: grep({ $_ } ?1, ?2)
mapstart    :: ss   :: map({ $_ } ?1, ?2)
flip        :: ss   :: scalar((?1) .. (?2))
flop        :: nn   :: ((?1) .. (?2))
and         :: ss   :: (?1 && ?2)
or          :: ss   :: (?1 || ?2)
xor         :: ss   :: (?1 xor ?2)
dor         :: ss   :: (?1 // ?2)
cond_expr   :: sss  :: (?1 ? ?2 : ?3)
andassign   :: ss   :: (?1 &&= ?2)
orassign    :: ss   :: (?1 ||= ?2)
dorassign   :: ss   :: (?1 //= ?2)
caller      :: n    :: caller(?1)
warn        :: s    :: warn(?1)
die         :: s    :: die(?1)                          :: ::  :: er($err)
reset       :: n    :: reset(?1)
method      :: ss   :: ?1->${\ ?2}()                    :: 2='hi'
open        :: sss  :: open(?1, ?2, ?3)                 :: 2='<'
close       :: s    :: close(?1)
pipe_op     :: ss   :: pipe(?1, ?2)
fileno      :: s    :: fileno(?1)
umask       :: n    :: umask(?1)
binmode     :: ss   :: binmode(?1, ?2)                  :: 2=':raw'
tie         :: sss  :: tie(?1, ?2, ?3)                  :: 2='TieS'
untie       :: s    :: untie(?1)
tied        :: s    :: tied(?1)
sselect     :: nnn  :: select(?1, ?2, ?3, 0)
select      :: s    :: select(?1)
getc        :: s    :: getc(?1)
read        :: ssnn :: read(?1, ?2, ?3, ?4)
prtf        :: sn   :: printf(?1, ?2)                   :: 1='%s|%d'
print       :: s    :: print(?1)
say         :: s    :: say(?1)
sysopen     :: ssnn :: sysopen(?1, ?2, ?3, ?4)          :: 3=66
sysseek     :: snn  :: sysseek(?1, ?2, ?3)
sysread     :: ssnn :: sysread(?1, ?2, ?3, ?4)
syswrite    :: snnn :: syswrite(?1, ?2, ?3, ?4)         :: 1=OUT
eof         :: s    :: eof(?1)
tell        :: s    :: tell(?1)
seek        :: snn  :: seek(?1, ?2, ?3)
truncate    :: sn   :: truncate(?1, ?2)                 :: 1=OUT
lstat       :: s    :: lstat(?1) :: :: :: :: digits
stat        :: s    :: stat(?1) :: :: :: :: digits
ftrread     :: s    :: (-R ?1)
ftrwrite    :: s    :: (-W ?1)
ftrexec     :: s    :: (-X ?1)
fteread     :: s    :: (-r ?1)
ftewrite    :: s    :: (-w ?1)
fteexec     :: s    :: (-x ?1)
ftis        :: s    :: (-e ?1)
ftsize      :: s    :: (-s ?1)
ftmtime     :: s    :: clk(-M ?1)
ftatime     :: s    :: clk(-A ?1)
ftctime     :: s    :: clk(-C ?1)
ftrowned    :: s    :: (-O ?1)
fteowned    :: s    :: (-o ?1)
ftzero      :: s    :: (-z ?1)
ftsock      :: s    :: (-S ?1)
ftchr       :: s    :: (-c ?1)
ftblk       :: s    :: (-b ?1)
ftfile      :: s    :: (-f ?1)
ftdir       :: s    :: (-d ?1)
ftpipe      :: s    :: (-p ?1)
ftsuid      :: s    :: (-u ?1)
ftsgid      :: s    :: (-g ?1)
ftsvtx      :: s    :: (-k ?1)
ftlink      :: s    :: (-l ?1)
fttty       :: s    :: (-t ?1)
fttext      :: s    :: (-T ?1)
ftbinary    :: s    :: (-B ?1)
chdir       :: s    :: chdir(?1)                        :: 1='.'
chown       :: nns  :: chown(?1, ?2, ?3)
unlink      :: s    :: unlink(?1)
chmod       :: ns   :: chmod(?1, ?2)
utime       :: nns  :: utime(?1, ?2, ?3)
rename      :: ss   :: rename(?1, ?2)
link        :: ss   :: link(?1, ?2)
symlink     :: ss   :: symlink(?1, ?2)
readlink    :: s    :: readlink(?1)
mkdir       :: sn   :: mkdir(?1, ?2)
rmdir       :: s    :: rmdir(?1)
open_dir    :: ss   :: opendir(?1, ?2)                  :: 2='.'
readdir     :: s    :: readdir(?1)
telldir     :: s    :: telldir(?1) :: :: :: :: digits
seekdir     :: sn   :: seekdir(?1, ?2)
rewinddir   :: s    :: rewinddir(?1)
closedir    :: s    :: closedir(?1)
getpgrp     :: n    :: getpgrp(?1) :: :: :: :: digits
getpriority :: nn   :: getpriority(?1, ?2)
localtime   :: n    :: localtime(?1) :: :: :: :: undigits
gmtime      :: n    :: gmtime(?1) :: :: :: :: undigits
require     :: n    :: require(?1)
dofile      :: n    :: do(?1)
entereval   :: n    :: eval(?1)                         :: 1='3 + 4'
gpbyname    :: n    :: getprotobyname(?1)               :: 1='tcp'
gpbynumber  :: n    :: getprotobynumber(?1)
gsbyname    :: nn   :: getservbyname(?1, ?2)            :: 1='http'
gsbyport    :: nn   :: getservbyport(?1, ?2)            :: 1=80
gpwnam      :: n    :: getpwnam(?1)                     :: 1='root'
gpwuid      :: n    :: getpwuid(?1)
ggrnam      :: n    :: getgrnam(?1)                     :: 1='root'
ggrgid      :: n    :: getgrgid(?1)
lock        :: s    :: lock(?1)
fc          :: s    :: fc(?1)
isa         :: ss   :: (?1 isa (?2))                    :: 2='PlainC'
cmpchain_and :: nnn :: (?1 < ?2 < ?3)
is_bool     :: s    :: builtin::is_bool(?1)
is_weak     :: s    :: builtin::is_weak(?1)
weaken      :: s    :: builtin::weaken(?1)
unweaken    :: s    :: builtin::unweaken(?1)
blessed     :: s    :: builtin::blessed(?1)
refaddr     :: s    :: builtin::refaddr(?1) :: :: :: :: digits
reftype     :: s    :: builtin::reftype(?1)
ceil        :: n    :: builtin::ceil(?1)
floor       :: n    :: builtin::floor(?1)
is_tainted  :: s    :: builtin::is_tainted(?1)
EOT

# The operators of regen/opcodes that take an operand and are not in the
# list, with the reason (the study's: no fixture, or a ruling).
our %LEFT_OUT = (
  (map { $_ => 'a process, a wait, or the state of the system' }
     qw(exit exec system kill waitpid sleep alarm chroot syscall flock fcntl ioctl setpgrp setpriority)),
  (map { $_ => 'sockets' } qw(accept bind connect listen recv send ssockopt gsockopt shutdown socket sockpair getpeername getsockname)),
  (map { $_ => 'SysV IPC' } qw(msgctl msgget msgrcv msgsnd semctl semget semop shmctl shmget shmread shmwrite)),
  (map { $_ => 'network names' } qw(shostent snetent sprotoent sservent ghbyname ghbyaddr gnbyname gnbyaddr)),
  (map { $_ => 'DBM files' } qw(dbmopen dbmclose)),
  (map { $_ => 'format' } qw(formline)),
  (map { $_ => 'ruled out whole (docs/not-supported.md)' } qw(smartmatch refassign lvrefslice lvavref)),
);

my @OPS;
sub ops {
  return @OPS if @OPS;
  for my $l (split /\n/, $OPS) {
    my @f = map { s{^\s+|\s+$}{}gr } split / ::(?= )/, $l, -1;
    my ($op, $slots, $expr, $word, $setup, $show, $flags) = @f;
    die "OpMatrix: bad line: $l\n" if !defined $expr || $slots !~ /^[sno]+\z/;
    my %in = map { $_ => 1 } $expr =~ /\?([1-4])/g;
    die "OpMatrix: $op has " . length($slots) . " slots and other operands: $expr\n" if join('', sort keys %in) ne join('', 1 .. length $slots);
    my @w;
    if (length($word // '')) {
      my ($n, $v) = $word =~ /^([1-4])=(.+)\z/ or die "OpMatrix: $op: $word\n";
      $w[$n - 1] = [ word => $v eq 'OUT' ? q{open my V, '>', 'o.txt' or die;} : "my V = $v;", 'V', 'V' ];
    }
    push @OPS, { op => $op, slots => [ split //, $slots ], expr => $expr, word => \@w,
                 setup => $setup // '', show => $show // '', flags => $flags // '' };
  }
  return @OPS;
}

# The values of slot I (0 ..) of an operator.
sub pool {
  my ($o, $i) = @_;
  my $n = $o->{slots}[$i] eq 'n';
  return grep { defined } (grep { !$n || !$REFS{ $_->[0] } } @POOL), $o->{word}[$i];
}

# One cell's program text.  VALS = one pool entry a slot.
sub body {
  my ($o, $ctx, @vals) = @_;
  my ($e, $open, $close, $show) = ($o->{expr}, "$o->{setup} ", '', '');
  my @var = qw($x $y $z $t);
  for my $i (0 .. $#vals) {
    my (undef, $su, $ex, $sh, $cl) = @{ $vals[$i] };
    s/\bV\b/$var[$i]/g for $su, $ex, $sh;
    my $n = $i + 1;
    $e =~ s/\?$n/$ex/g;
    $open .= "$su ";
    $close = ($cl // '') . $close;
    $show .= " . ' $n=' . d($sh)";
  }
  $show .= " . ' then=' . $o->{show}" if length $o->{show};
  (my $c = $ctx->[1]) =~ s/\bE\b/$e/;
  return "$open\nmy \$R = ''; my \$ok = eval { $c 1 }; my \$err = \$@;\n"
       . "print STDOUT (\$ok ? 'ok ' : 'DIES ', 'R=', \$R$show, ' ls=', ls(), \"\\n\");\n$close";
}

# COL is the cell's column for run-all (the context, or op-alias.pl's value);
# the id holds the operator, every value and the context.
sub _cell {
  my ($set, $col, $o, $ctx, @vals) = @_;
  my @names = map { $_->[0] } @vals;
  my $fl = $o->{flags};
  if ($fl eq 'undigits') { $fl = (grep { $_ eq 'undef' } @names) ? 'digits' : '' }
  my $id = join '.', $o->{op}, @names, $ctx->[0];
  return ClosedSet::cell(id => $id, set => $set, name => $o->{op}, shape => $col,
                         flags => $fl, key => $o->{op}, pre => $PRE, body => body($o, $ctx, @vals));
}

# Does perl compile the operator in this context, with plain operands?
sub _takes {
  my ($o, $ctx) = @_;
  my $src = "$PRE\{\n" . body($o, $ctx, map { $o->{word}[$_] // $VAL{int3} } 0 .. $#{ $o->{slots} }) . "\n}\n";
  my $pid = open(my $p, '|-');
  die "fork: $!" if !defined $pid;
  if (!$pid) {
    open STDOUT, '>', File::Spec->devnull; open STDERR, '>&', \*STDOUT;
    exec $^X, '-c', '-';
  }
  print $p $src;
  return close($p) ? 1 : 0;
}

# The rows of the cover: [ value a slot ..., context ].
#   one operand     every value in every context
#   two             every pair of values; the context runs along the
#                   diagonals, so every value meets every context
#   three, four     the lines of the affine plane over GF(p), p the first
#                   prime that holds the longest list: (i, j) gives the
#                   columns i, j, i+j, i+2j and the context i+3j, and any two
#                   of those columns show every pair
sub cover {
  my ($o, @ctx) = @_;
  my @p = map { [ pool($o, $_) ] } 0 .. $#{ $o->{slots} };
  my $c = @ctx;
  my @rows;
  if (@p == 1) { @rows = map { my $v = $_; map { [ $v, $_ ] } @ctx } @{ $p[0] } }
  elsif (@p == 2) {
    for my $i (0 .. $#{ $p[0] }) {
      for my $j (0 .. $#{ $p[1] }) { push @rows, [ $p[0][$i], $p[1][$j], $ctx[($i + $j) % $c] ] }
    }
  }
  else {
    my $max = (sort { $b <=> $a } map { scalar @$_ } @p)[0];
    my ($q) = grep { my $n = $_; !grep { $n % $_ == 0 } 2 .. $n - 1 } $max .. 2 * $max;
    for my $i (0 .. $q - 1) {
      for my $j (0 .. $q - 1) {
        my @l = ($i, $j, ($i + $j) % $q, ($i + 2 * $j) % $q);
        push @rows, [ (map { $p[$_][ $l[$_] % @{ $p[$_] } ] } 0 .. $#p), $ctx[ (($i + 3 * $j) % $q) % $c ] ];
      }
    }
  }
  my %seen;
  return grep { my @n = map { $_->[0] } @$_; !$seen{"@n"}++ && !_one_kind($o, @n) && !_huge($o, @n) } @rows;
}

# two references of one kind in the `o' slots
sub _one_kind {
  my ($o, @names) = @_;
  return 0 if !grep { $_ eq 'o' } @{ $o->{slots} };
  my ($a, $b) = map { $REFS{$_} ? $KIND{$_} // $_ : '' } @names[0, 1];
  return length $a && $a eq $b;
}

# a range of strings that would have more than about a million items
sub _huge {
  my ($o, @names) = @_;
  return $o->{op} eq "flop" && $names[0] =~ /^(?:topic|const|overl|magic)\z/ && $names[1] =~ /^(?:zbt|lead|e21|uvmax|big|fname)\z/;
}

# The cells of the operators NAMES (default: all) for op-matrix.pl.
sub matrix_cells {
  my %want = map { $_ => 1 } @_;
  my @c;
  for my $o (grep { !@_ || $want{ $_->{op} } } ops()) {
    my @ctx = grep { _takes($o, $_) } @CTX;
    push @c, map { my @r = @$_; my $cx = pop @r; _cell('op-matrix', $cx->[0], $o, $cx, @r) } cover($o, @ctx);
  }
  return \@c;
}

# What stands in run-all: a FIXED sixteenth of the matrix, by a hash of the
# cell's id, and of every operator at least three cells (the lowest hashes).
# The whole table is op-matrix.pl's `leg'.
sub standing_cells {
  my (%by, %h);
  for my $c (@{ matrix_cells() }) { $h{ $c->{id} } = md5_hex($c->{id}); push @{ $by{ $c->{name} } }, $c }
  my @c;
  for my $o (ops()) {
    my @l = sort { $h{ $a->{id} } cmp $h{ $b->{id} } } @{ $by{ $o->{op} } };
    push @c, grep { $_ } @l[0 .. 2], grep { hex(substr($h{ $_->{id} }, 0, 7)) % 16 == 0 } @l[3 .. $#l];
  }
  return \@c;
}

# SOLO: two cells whose answer under PCL depends on the other cells of their
# batch (is the undefined `my' kept raw or in a box?); each runs in a file of its own.
my %SOLO = map { $_ => 1 } qw(utime.undef.undef.undef.alias aslice.undef.undef.alias);

# op-alias.pl: the operator's result as a `foreach' item that is written.  It
# asks one question (is the item a copy, a variable, or read-only?), so each
# operator gets eight plain values, the same in every slot, and once more with
# its legal word.
sub alias_cells {
  my @c;
  for my $o (ops()) {
    next if !_takes($o, $ALIAS);
    for my $v (map { $VAL{$_} } qw(int3 undef empty fname aref href fh object)) {
      my @v = map { $o->{slots}[$_] eq 'n' && $REFS{ $v->[0] } ? undef : $v } 0 .. $#{ $o->{slots} };
      next if grep { !defined } @v;
      push @c, _cell('op-alias', $v->[0], $o, $ALIAS, @v) if !_one_kind($o, map { $_->[0] } @v);
      next if !grep { defined } @{ $o->{word} };
      push @c, _cell('op-alias', 'word', $o, $ALIAS, map { $o->{word}[$_] // $v[$_] } 0 .. $#v);
    }
  }
  $_->{flags} = join ',', grep { length } $_->{flags}, 'solo' for grep { $SOLO{ $_->{id} } } @c;
  my %seen;
  return [ grep { !$seen{ $_->{id} }++ } @c ];
}

1;
