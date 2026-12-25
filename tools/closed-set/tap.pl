#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# tap.pl -- closed-set table (batch s555ae, #7671): Test::More's functions and
# Test::Builder's methods, by the ROUTE a program reaches them on.
#
# ROWS:    the names of @Test::More::EXPORT, Test::Simple's `ok', the public
#          methods of Test::Builder, the state of a whole run (`run'), what is
#          loaded (`stash').
# COLUMNS: the route (a named call, `&ok;' over the live @_, a call through
#          `\&ok', a glob alias, the full name, a package that imported
#          nothing, an import list, `use Test::More ()', an import at run
#          time, a program's own sub, `local *NAME', a redefinition of the
#          Test::More sub) and, for the methods, the kind of call.
# ANSWER:  the TAP text, the diagnostics (flag `err': STDERR is compared too),
#          the value returned, defined / can / prototype, the exit status.
#
#   perl tools/closed-set/tap.pl run DIR [--jobs N]
#
# The whole-run cells (`solo') are programs of their own: a plan, an END
# ending and an exit status belong to one process.
use strict;
use warnings;
use FindBin;
use lib $FindBin::Bin, "$FindBin::Bin/../lib";
use ClosedSet;

# What every cell can say.  `ret' shows a value and its definedness.
my $SAY = <<'EOP';
BEGIN { $| = 1 }
sub ret { print "ret ", join(",", map { defined($_) ? "[$_]" : "undef" } @_), "\n" }
{ package Foo; sub new { my $c = shift; return bless [@_], $c } sub bar { 1 } }
{ package Num; use overload "==" => sub { $_[0][0] == $_[1][0] }, "eq" => sub { "$_[0][0]" eq "$_[1][0]" }, "<" => sub { 1 }, '""' => sub { "N" . $_[0][0] }, "0+" => sub { 7 }, fallback => 1; sub new { bless [$_[1]], $_[0] } }
EOP

# NAME => [ arguments that pass, arguments that fail ]; undef = no such side
my @FN = (
  [ok         => '1, "n"',                      '0, "n"'],
  [is         => '"a", "a", "n"',               '"a", "b", "n"'],
  [isnt       => '"a", "b", "n"',               '"a", "a", "n"'],
  [like       => '"abc", qr/b/, "n"',           '"abc", qr/x/, "n"'],
  [unlike     => '"abc", qr/x/, "n"',           '"abc", qr/b/, "n"'],
  [is_deeply  => '[1, {a => 2}], [1, {a => 2}], "n"', '[1, {a => 2}], [1, {a => 3}], "n"'],
  [cmp_ok     => '2, "<", 3, "n"',              '3, "<", 2, "n"'],
  [pass       => '"n"',                         undef],
  [fail       => undef,                         '"n"'],
  [eq_array   => '[1, [2]], [1, [2]]',          '[1], [2]'],
  [eq_hash    => '{a => [1]}, {a => [1]}',      '{a => 1}, {a => 2}'],
  [eq_set     => '[1, 2], [2, 1]',              '[1, 2], [2, 2]'],
  [can_ok     => '"Foo", "bar", "new"',         '"Foo", "nope"'],
  [isa_ok     => '[], "ARRAY"',                 '{}, "ARRAY"'],
  [new_ok     => '"Foo", [1]',                  '"Nope"'],
  [use_ok     => '"Text::Tabs"',                '"No::Such::Module"'],
  [require_ok => '"Text::Tabs"',                '"No::Such::Module"'],
  [diag       => '"a\nb", undef, "c"',          undef],
  [note       => '"a\nb", undef, "c"',          undef],
  [explain    => '[1, {a => undef}], "s"',      undef],
  [subtest    => '"s", sub { ok(1, "in"); }',   '"s", sub { ok(0, "in"); }'],
);
# the ones that leave a block, or the program: a call form of their own
my @LEAVE = (
  [skip      => 'SKIP: { %s; print "not reached\n" }', '"why", 2'],
  [todo_skip => 'TODO: { %s; print "not reached\n" }', '"why", 2'],
);
my @ENDS = (
  [plan         => 'tests => 1'],
  [done_testing => '1'],
  [BAIL_OUT     => '"stop"'],
);

# the messages of a load that fails name @INC and the program's file
my $TIDY = q[local $SIG{__WARN__} = sub { my $m = shift; $m =~ s/ at .*//s; print "warn $m\n" };];

sub cells {
  my (@c, %n);
  my $add = sub {
    my ($name, $shape, $key, $pre, $body, $flags) = @_;
    my $id = "$name-$shape";
    $id =~ s/([^\w-])/sprintf "%02x", ord $1/ge;
    die "tap.pl: two cells $id\n" if $n{$id}++;
    push @c, ClosedSet::cell(id => $id, set => 'tap', name => $name, shape => $shape,
                             flags => join(',', 'err', $flags // ()), key => $key,
                             pre => $pre, body => "$body\n");
  };
  my $full = "$SAY" . "use Test::More;\n";
  # what a package sees of a NAME
  my $sees = sub {
    my ($pkg, $f) = @_;
    return qq[ret(defined &{"${pkg}::$f"} ? 1 : 0, $pkg->can("$f") ? 1 : 0, exists &{"${pkg}::$f"} ? 1 : 0);];
  };
  for my $r (@FN) {
    my ($f, @side) = @$r;
    for my $s (0, 1) {
      my $args = $side[$s];
      next if !defined $args;
      my $w = $s ? '_fail' : '';
      # a message that quotes @INC is not the route's to answer
      my $x = $f =~ /^(?:use|require)_ok/ && $s ? 'loaderr' : undef;
      my $q = $x ? "my \$e = ''; { local *STDERR; open STDERR, '>', \\\$e; }" : '';
      next if $x;
      $add->($f, "named$w", 'full', $full, "ret($f($args));");
      $add->($f, "scalar$w", 'full', $full, "ret(scalar($f($args)));");
      $add->($f, "amp_live$w", 'full', $full, "sub h%N% { &$f } ret(h%N%($args));");
      $add->($f, "amp_args$w", 'full', $full, "ret(&$f($args));");
      $add->($f, "array$w", 'full', $full, "my \@a = ($args); my \$r = \\&$f; ret(\$r->(\@a));");
      $add->($f, "fq$w", 'full', $full, "ret(Test::More::$f($args));");
      $add->($f, "alias$w", 'full', $full, "BEGIN { no strict 'refs'; *{\"my%N%\"} = \\&$f } my \@a = ($args); ret(my%N%(\@a));");
      $add->($f, "in_sub$w", 'full', $full, "sub t%N% { local \$Test::Builder::Level = \$Test::Builder::Level + 1; $f($args) }\nret(t%N%());");
    }
    my $args = $side[0] // $side[1];
    $add->($f, 'other_pkg', 'full', $full, "package Oth%N%; $TIDY eval { main::ret($f($args)); 1 } or print 'E ', \$@ =~ /^(.*?) called/, \"\\n\"; package main;");
    $add->($f, 'other_sees', 'full', $full, "{ package Oth%N%; our \$x = 1 } " . $sees->('Oth%N%', $f));
    $add->($f, 'main_sees', 'full', $full, $sees->('main', $f) . $sees->('Test::More', $f));
    $add->($f, 'proto', 'full', $full, "ret(prototype(\"Test::More::$f\"), prototype(\\&$f));");
    $add->($f, 'local_glob', 'full', $full, "{ no warnings; local *$f = sub { print \"loc\\n\"; 5 }; ret($f($args)); }\nret($f($args));");
    $add->($f, 'redefine', 'full', $full, "{ no warnings; *Test::More::$f = sub { print \"new\\n\"; 5 }; } ret($f($args)); ret(Test::More::$f($args));");
    $add->($f, 'undef_glob', 'full', $full, "{ no strict 'refs'; undef *{\"main::$f\"}; } " . $sees->('main', $f) . $sees->('Test::More', $f));
    $add->($f, 'late_import', 'late', "${SAY}use Test::More ();\n", "{ package L%N%; $TIDY Test::More->import; my \$f = L%N%->can('$f'); main::ret(\$f ? 1 : 0); main::ret(\$f->($args)) if \$f; }");
    $add->($f, 'empty_list', 'late', "${SAY}use Test::More ();\n", $sees->('main', $f));
    $add->($f, 'list_other', 'lista', "${SAY}use Test::More import => ['plan'];\n", $sees->('main', $f));
    $add->($f, 'own_before', "own_$f", "${SAY}sub $f { print \"own\\n\"; 6 }\nuse Test::More ();\n", "ret($f($args)); ret(Test::More->can('$f') ? 1 : 0);");
    $add->($f, 'own_import', "oimp_$f", "${SAY}BEGIN { package Mine; \$INC{'Mine.pm'} = 1; our \@ISA = 'Exporter'; require Exporter; our \@EXPORT = '$f'; sub $f { print \"mine\\n\"; 6 } }\nuse Test::More; BEGIN { no warnings; Mine->import }\n", "no warnings; ret($f($args));");
  }
  for my $r (@LEAVE) {
    my ($f, $form, $args) = @$r;
    my $call = sub { return sprintf($form, $_[0]) };
    $add->($f, 'named', 'full', $full, $call->("$f($args)"));
    $add->($f, 'amp_args', 'full', $full, $call->("&$f($args)"));
    $add->($f, 'ref', 'full', $full, "my \$r = \\&$f; " . $call->("\$r->($args)"));
    $add->($f, 'fq', 'full', $full, $call->("Test::More::$f($args)"));
    $add->($f, 'proto', 'full', $full, "ret(prototype(\"Test::More::$f\"));");
    $add->($f, 'main_sees', 'full', $full, $sees->('main', $f) . $sees->('Test::More', $f));
    $add->($f, 'other_sees', 'full', $full, "{ package Oth%N%; our \$x = 1 } " . $sees->('Oth%N%', $f));
    $add->($f, 'local_glob', 'full', $full, "{ no warnings; local *$f = sub { print \"loc\\n\" }; $f($args); }\n" . $call->("$f($args)"));
  }
  for my $r (@ENDS) {
    my ($f, $args) = @$r;
    $add->($f, 'named', 'full', $full, "ret($f($args));", 'solo');
    $add->($f, 'fq', 'full', $full, "ret(Test::More::$f($args));", 'solo');
    $add->($f, 'ref', 'full', $full, "my \$r = \\&$f; ret(\$r->($args));", 'solo');
    $add->($f, 'proto', 'full', $full, "ret(prototype(\"Test::More::$f\"));");
    $add->($f, 'main_sees', 'full', $full, $sees->('main', $f) . $sees->('Test::More', $f));
    $add->($f, 'other_sees', 'full', $full, "{ package Oth%N%; our \$x = 1 } " . $sees->('Oth%N%', $f));
  }
  # ---- the exporting itself
  $add->('todo', 'main_sees', 'full', $full, $sees->('main', 'todo'));
  $add->('$TODO', 'main', 'full', $full, 'TODO: { local $TODO = "later"; ok(0, "n"); is(1, 2, "m"); ok(1, "p"); }', undef);
  $add->('$TODO', 'fq', 'full', $full, 'TODO: { local $main::TODO = "later"; ok(0, "n"); }');
  $add->('$TODO', 'other_pkg', 'full', $full, '{ package T%N%; Test::More->import; our $TODO; TODO: { local $TODO = "mine"; ok(0, "n"); } }');
  $add->('$TODO', 'subtest', 'full', $full, 'TODO: { local $TODO = "later"; subtest "s" => sub { ok(0, "in") }; }');
  my $simple = "${SAY}use Test::Simple;\n";
  $add->('simple_ok', 'pass', 'simple', $simple, 'ret(ok(1, "n")); ret(prototype("Test::Simple::ok"));');
  $add->('simple_ok', 'fail', 'simple', $simple, 'ret(ok(0, "n"));');
  $add->('simple_ok', 'sees', 'simple', $simple, $sees->('main', 'ok') . $sees->('main', 'is') . $sees->('Test::Simple', 'ok') . $sees->('Test::Simple', 'is'));

  # ---- cmp_ok by operator, plain and overloaded operands (#7562)
  for my $op (qw(== != < <= > >= <=> eq ne lt le gt ge cmp && || and or xor + =~ !~ ~~~)) {
    my $b = $op =~ /~/ ? 'qr/2/' : '3';
    $add->("cmp_ok $op", 'plain', 'full', $full, "$TIDY ret(cmp_ok(2, '$op', $b, 'n')); ret(cmp_ok(3, '$op', 2, 'm'));") if $op ne '~~~';
    $add->("cmp_ok $op", 'undef', 'full', $full, "$TIDY ret(cmp_ok(undef, '$op', $b, 'n'));") if $op ne '~~~';
    $add->("cmp_ok $op", 'object', 'full', $full, "$TIDY ret(cmp_ok(Num->new(2), '$op', Num->new(2), 'n'));") if $op !~ /~/;
    $add->("cmp_ok $op", 'syntax', 'full', $full, "eval { ret(cmp_ok(1, '=', 1, 'n')); 1 } or print 'E ', \$@;") if $op eq '~~~';
  }

  # ---- Test::Builder's public methods
  my $tb = "${full}my \$tb = Test::Builder->new;\n";
  my @M = (
    [new => 'ret(ref($tb), $tb == Test::Builder->new ? 1 : 0, $tb == Test::More->builder ? 1 : 0);'],
    [create => 'my $b = Test::Builder->create; ret($b == $tb ? 1 : 0); $b->ok(1, "b"); $tb->ok(1, "t"); $b->ok(1, "b2"); ret($b->current_test, $tb->current_test); $b->no_ending(1);'],
    [ok => 'ret($tb->ok(1, "n"), $tb->ok(0, "m"));'],
    [ok_in_sub => 'sub mok%N% { $tb->ok($_[0], $_[1]) } mok%N%(0, "x");'],
    [is_eq => 'ret($tb->is_eq("a", "a", "n"), $tb->is_eq("a", "b", "n"), $tb->is_eq(undef, undef, "n"), $tb->is_eq("a", undef, "n"));'],
    [isnt_eq => 'ret($tb->isnt_eq("a", "b", "n"), $tb->isnt_eq("a", "a", "n"));'],
    [is_num => 'ret($tb->is_num(1, "1.0", "n"), $tb->is_num(1, 2, "n"), $tb->is_num(undef, 1, "n"));'],
    [isnt_num => 'ret($tb->isnt_num(1, 2, "n"), $tb->isnt_num(1, 1, "n"));'],
    [like => 'ret($tb->like("abc", "/b/", "n"), $tb->like("abc", qr/x/, "n"), $tb->like("abc", "b", "n"));'],
    [like_posix => 'ret($tb->like("abc def", "/c[[:space:]]d/", "n"), $tb->like("abc", "/^[[:alpha:]]+\$/", "m"));'],
    [unlike => 'ret($tb->unlike("abc", "/x/", "n"), $tb->unlike("abc", qr/b/, "n"));'],
    [cmp_ok => 'ret($tb->cmp_ok(1, "<", 2, "n"), $tb->cmp_ok(1, ">", 2, "n"));'],
    [diag => 'ret($tb->diag("a", undef), $tb->diag(), $tb->diag("x\n"));'],
    [note => 'ret($tb->note("a", undef), $tb->note(), $tb->note("x\n"));'],
    [explain => 'ret($tb->explain("s", [1]));'],
    [skip => 'ret($tb->skip("why"), $tb->skip("why", "name"));'],
    [todo_skip => 'ret($tb->todo_skip("why"));'],
    [maybe_regex => 'ret($tb->maybe_regex("/a/i"), $tb->maybe_regex("m,b,"), $tb->maybe_regex("c"), $tb->maybe_regex(qr/d/), $tb->maybe_regex(undef));'],
    [is_fh => 'ret(map { $_ ? 1 : 0 } $tb->is_fh(\*STDOUT), $tb->is_fh(*STDOUT), $tb->is_fh("STDOUT"), $tb->is_fh(undef));'],
    [level => 'ret($tb->level); $tb->level(2); ret($tb->level, $Test::Builder::Level);'],
    [use_numbers => 'ret($tb->use_numbers); $tb->use_numbers(0); ok(1, "n"); ok(1); $tb->use_numbers(1); ok(1, "m"); ret($tb->use_numbers);'],
    [no_diag => 'ret($tb->no_diag); $tb->no_diag(1); diag("x"); ok(0, "n"); $tb->no_diag(0); diag("y");'],
    [no_ending => 'ret($tb->no_ending ? 1 : 0); $tb->no_ending(1); ret($tb->no_ending ? 1 : 0);'],
    [no_header => 'ret($tb->no_header); ret($tb->no_header(1));'],
    [output => 'my $o = ""; my $was = $tb->output; $tb->output(\$o); ok(1, "n"); note("x"); $tb->output($was); ret($o); ok(1, "m");'],
    [failure_output => 'my $o = ""; $tb->failure_output(\$o); ok(0, "n"); diag("x"); $tb->reset_outputs; ret($o); diag("y");'],
    [todo_output => 'my $o = ""; $tb->todo_output(\$o); { local $TODO = "t"; ok(0, "n"); } $tb->reset_outputs; ret($o);'],
    [current_test => 'ok(1); ret($tb->current_test); $tb->current_test(5); ok(1, "six"); ret($tb->current_test); $tb->current_test(2); ok(1, "three"); ret(scalar(my @d = $tb->details));'],
    [is_passing => 'ret($tb->is_passing); ok(0); ret($tb->is_passing ? 1 : 0); $tb->is_passing(1); ret($tb->is_passing ? 1 : 0);'],
    [summary => 'ok(1); ok(0); ret($tb->summary); ret(scalar($tb->summary));'],
    [details => 'ok(1, "n"); { local $TODO = "t"; ok(0, "m"); } SKIP: { skip "w", 1 } for my $d ($tb->details) { ret(map { "$_=" . (defined $d->{$_} ? $d->{$_} : "undef") } sort keys %$d) }'],
    [find_TODO => 'local $TODO = "f"; ret($tb->find_TODO("main")); ret($tb->find_TODO("main", 1, "g"), $TODO);'],
    [todo => 'ret($tb->todo); { local $TODO = "f"; ret($tb->todo); ret($tb->todo("main")); }'],
    [in_todo => 'ret($tb->in_todo); { local $TODO = "f"; ret($tb->in_todo); }'],
    [todo_start => '$tb->todo_start("w"); ok(0, "n"); ret($tb->in_todo, $tb->todo); $tb->todo_start("x"); ok(0, "m"); $tb->todo_end; ok(0, "k"); $tb->todo_end; ret($tb->in_todo); ok(1, "l"); eval { $tb->todo_end; 1 } or print "E $@";'],
    [exported_to => 'ret($tb->exported_to); $tb->exported_to("X"); ret($tb->exported_to);'],
    [has_plan => 'ret($tb->has_plan);'],
    [expected_tests => 'ret($tb->expected_tests);'],
    [name => 'ret($tb->name eq $0 ? 1 : 0);'],
    [parent => 'ret($tb->parent); subtest s => sub { ret(defined $tb->parent ? 1 : 0); ok 1 };'],
    [child => 'my $k = $tb->child("kid"); $k->plan(tests => 1); $k->ok(1, "in"); $k->finalize; ok(1, "after");'],
    [child_fail => 'my $k = $tb->child("kid"); $k->ok(0, "in"); $k->done_testing; $k->finalize; ok(1, "after");'],
    [subtest => 'ret($tb->subtest("s", sub { ok(1, "in"); $tb->ok(1, "in2"); })); ret($tb->subtest("f", sub { ok(0) }));'],
    [caller => 'sub c%N% { $tb->caller } my @c = c%N%(); ret(@c[0, 2]);'],
    [carp => 'sub w%N% { $tb->carp("cc") } w%N%();'],
    [croak => 'sub k%N% { $tb->croak("dd") } eval { k%N%() }; print "E $@";'],
    [reset => 'ok(1); $tb->reset; ret($tb->current_test, $tb->has_plan); ok(1, "again");'],
    [reset_outputs => 'ret($tb->reset_outputs);'],
    [no_log_results => '$tb->no_log_results; ok(1); ret($tb->summary);'],
    [can => 'ret(map { "$_=" . (Test::Builder->can($_) ? 1 : 0) } qw(new create reset plan ok is_eq child finalize subtest name BAILOUT context ctx carp croak coordinate_forks));'],
    [can_first => 'ret(map { Test::Builder->can($_) ? 1 : 0 } qw(subtest child finalize reset todo_start todo_end details summary find_TODO is_fh no_such_method)); my $m = $tb->can("subtest"); $tb->$m("s", sub { ok(1) }); ret($m == Test::Builder->can("subtest") ? 1 : 0);'],
    [defined_first => 'ret(map { defined &{"Test::Builder::$_"} ? 1 : 0 } qw(subtest child finalize reset todo_start todo_end details summary find_TODO is_fh no_such_method));'],
  );
  for my $r (@M) { $add->("tb $r->[0]", 'method', 'tb', $tb, $r->[1]) }

  # ---- what a load leaves behind
  my %S = (
    inc     => 'ret(map { exists $INC{$_} ? 1 : 0 } qw(Test/More.pm Test/Builder.pm Test/Builder/Module.pm Exporter.pm));',
    inc_file => 'ret(map { -f ($INC{$_} // "") ? 1 : 0 } qw(Test/More.pm Test/Builder.pm Test/Builder/Module.pm));',
    version => 'ret($Test::More::VERSION, $Test::Builder::VERSION, $Test::Builder::Module::VERSION, Test::More->VERSION);',
    isa     => 'ret(@Test::More::ISA); ret(Test::More->isa("Exporter") ? 1 : 0);',
    export  => 'ret(sort @Test::More::EXPORT);',
    export_todo => 'ret(\$main::TODO == \$Test::More::TODO ? 1 : 0);',
    stash   => 'ret(grep { defined &{"Test::More::$_"} } sort grep { !/^_/ } keys %Test::More::);',
    main_stash => 'ret(sort grep { defined &{"main::$_"} && !/^(?:cs_cell|ret|h_\d+|t_\d+|my_\d+)\z/ } grep { !/::/ } keys %main::);',
    builder => 'ret(ref(Test::More->builder), ref(Test::Builder::Module->builder));',
  );
  for my $k (sort keys %S) { $add->('stash', $k, 'stash', $full, $S{$k}) }
  $add->('stash', 'inc_builder_only', 'tbonly', "${SAY}use Test::Builder;\n", 'ret(map { exists $INC{$_} ? 1 : 0 } qw(Test/More.pm Test/Builder.pm Test/Builder/Module.pm)); ret(Test::Builder->new->ok(1, "n")); ' . $sees->('main', 'ok'));
  $add->('stash', 'module', 'tbmod', "${SAY}BEGIN { package My::Is; \$INC{'My/Is.pm'} = 1; require Test::Builder::Module; our \@ISA = 'Test::Builder::Module'; our \@EXPORT = 'same'; sub same { My::Is->builder->ok(\$_[0] eq \$_[1], \$_[2]) } }\nuse My::Is; use Test::More;\n", 'ret(same(1, 1, "n")); same(1, 2, "m"); ok(1, "k");');

  # ---- whole runs: the plan, the ending, the status
  my %RUN = (
    plan_ok        => 'use Test::More tests => 2; ok 1; ok 1, "b";',
    plan_short     => 'use Test::More tests => 3; ok 1; ok 1, "b";',
    plan_long      => 'use Test::More tests => 1; ok 1; ok 1, "b";',
    plan_fail      => 'use Test::More tests => 2; ok 0; ok 1, "b";',
    plan_none_run  => 'use Test::More tests => 2;',
    no_plan        => 'use Test::More "no_plan"; ok 1; ok 1;',
    no_plan_fail   => 'use Test::More "no_plan"; ok 1; ok 0, "x";',
    forgot         => 'use Test::More; ok 1;',
    nothing        => 'use Test::More; print "hi\n";',
    done           => 'use Test::More; ok 1; done_testing;',
    done_n         => 'use Test::More; ok 1; done_testing(1);',
    done_wrong     => 'use Test::More; ok 1; done_testing(2);',
    done_twice     => "use Test::More; ok 1; done_testing;\ndone_testing;",
    done_plan      => 'use Test::More tests => 1; ok 1; done_testing;',
    done_none      => 'use Test::More; done_testing;',
    skip_all       => 'use Test::More skip_all => "no way"; ok 1;',
    skip_all_none  => 'use Test::More; plan "skip_all"; ok 1;',
    plan_twice     => 'use Test::More tests => 1; eval { plan tests => 2; 1 } or print "E $@"; ok 1;',
    plan_bad       => 'use Test::More; eval { plan foo => 2; 1 } or print "E $@"; eval { plan tests => "x"; 1 } or print "E $@"; eval { plan tests => 0; 1 } or print "E $@"; ok 1; done_testing;',
    bail           => 'use Test::More tests => 3; ok 1; BAIL_OUT("why"); ok 1;',
    bail_method    => 'use Test::More; Test::More->builder->BAIL_OUT("why");',
    die_mid        => "use Test::More tests => 3; ok 1;\ndie \"x\\n\";",
    die_first      => "use Test::More tests => 3;\ndie \"x\\n\";",
    exit_mid       => 'use Test::More tests => 2; ok 1; ok 1; exit 5;',
    many_fail      => 'use Test::More; ok 0 for 1 .. 3; done_testing;',
    end_block      => 'use Test::More; END { ok 1, "in end"; done_testing } ok 1;',
    end_before     => 'END { print "mine\n" } use Test::More; ok 1; done_testing;',
    fork           => 'use Test::More; my $p = fork; if (!$p) { exit 0 } waitpid $p, 0; is $?, 0; done_testing;',
    list           => 'use Test::More tests => 1, import => ["is"]; is 1, 1; print defined &ok ? 1 : 0, "\n";',
    list_qw        => 'use Test::More; use Test::More import => [qw(!fail)]; ok 1; done_testing;',
    simple_plan    => 'use Test::Simple tests => 2; ok(1); ok(0, "n");',
    require_import => 'BEGIN { require Test::More; Test::More->import(tests => 1); } ok(1, "n");',
    require_late   => 'require Test::More; Test::More->import(tests => 1); ok(1, "n");',
    bundle_more    => 'use Test2::Bundle::More; ok(1, "n"); is(1, 1, "m"); done_testing();',
    subtest_skip   => 'use Test::More; subtest s => sub { plan skip_all => "w"; ok 1 }; done_testing;',
    subtest_plan   => 'use Test::More; subtest s => sub { plan tests => 2; ok 1 }; done_testing;',
    subtest_empty  => 'use Test::More; subtest s => sub { 1 }; done_testing;',
    subtest_die    => 'use Test::More; eval { subtest s => sub { ok 1; die "x\n" }; 1 } or print "E $@"; done_testing;',
    subtest_todo   => 'use Test::More; subtest s => sub { local $TODO = "t"; ok 0, "n" }; done_testing;',
    subtest_done   => "use Test::More; subtest s => sub { ok 1; done_testing };\nsubtest u => sub { plan \"no_plan\"; ok 1 }; done_testing;",
    no_ending      => 'use Test::More tests => 3; ok 1; Test::More->builder->no_ending(1);',
    reset_plan     => 'use Test::More; my $t = Test::More->builder; $t->plan(tests => 1); ok 1; $t->reset; $t->plan(tests => 2); ok 1; ok 1;',
    create_own     => 'use Test::More tests => 1; my $b = Test::Builder->create; $b->plan(tests => 3); $b->ok(1, "b"); $b->no_ending(1); ok 1, "t";',
    v0_beside      => 'BEGIN { $ENV{T2_RAND_SEED} = "20250101" } use Test2::V0; use Test::Builder; my $t = Test::Builder->new; ok 1, "v0"; $t->ok(1, "tb"); is(1, 1, "v0 is"); done_testing;',
    v0_after       => 'BEGIN { $ENV{T2_RAND_SEED} = "20250101" } use Test::Builder; use Test2::V0; my $t = Test::Builder->new; ok 1, "v0"; $t->ok(1, "tb"); done_testing;',
    v0_tb_fail     => "BEGIN { \$ENV{T2_RAND_SEED} = '20250101' } use Test2::V0; use Test::Builder; my \$t = Test::Builder->new; \$t->ok(0, 'tb'); ok 1, 'v0'; done_testing;",
    v0_tb_only     => 'BEGIN { $ENV{T2_RAND_SEED} = "20250101" } use Test2::V0; use Test::Builder; my $t = Test::Builder->new; $t->ok(1, "tb"); $t->done_testing;',
    v0_subtests    => 'BEGIN { $ENV{T2_RAND_SEED} = "20250101" } use Test2::V0; use Test::Builder; my $t = Test::Builder->new; subtest a => sub { $t->ok(1, "in a"); ok 1, "v0 in a" }; $t->subtest(b => sub { ok 1, "v0 in b"; $t->ok(1, "in b") }); done_testing;',
    tester         => "use Test::Builder::Tester tests => 1; use Test::More;\ntest_out('not ok 1 - foo'); test_fail(+1);\nfail('foo');\ntest_test('fail works');",
    tester_check   => 'use Test::Tester; use Test::More; check_test(sub { ok(1, "x") }, { ok => 1, name => "x" }, "ok works"); done_testing;',
  );
  for my $k (sort keys %RUN) { $add->('run', $k, 'run', "BEGIN { \$| = 1 }\n", "1; }\n$RUN{$k}\n{ 1;",
      $RUN{$k} =~ /Test2::V0|Test::Builder::Tester|Test::Tester/ ? 'solo,cached' : 'solo') }
  return \@c;
}

# The first use of the Test2 stack compiles 45 files, which takes minutes on a
# busy machine and is no cell's business: it is done here, once.
if (($ARGV[0] // '') eq 'gen') {
  my $pcl = ClosedSet::pcl_root() . '/pcl';
  for my $use ('use Test2::V0; use Test::Builder;', 'use Test::Builder::Tester;', 'use Test::Tester;') {
    system('timeout', '900', 'sh', '-c', 'exec "$0" -e "$1" >/dev/null 2>&1 </dev/null', $pcl, $use);
  }
}
ClosedSet::cli('tap', \&cells);
