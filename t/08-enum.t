#! /usr/bin/env perl
use FindBin;
use lib "$FindBin::RealBin/lib";
use Test2WithExplain;
use v5.20;

use CodeGen::Cpppp::Enum;

subtest values_init => sub {
   my $e= CodeGen::Cpppp::Enum->new(values => [qw(
      One
      Two
      Three
   )]);
   is( [$e->values],
      [
         [ One => 0 ],
         [ Two => 1 ],
         [ Three => 2 ],
      ],
      'Start at 0'
   );
   $e->values([ One => 1 ], 'Two', 'Three');
   is( [$e->values],
      [
         [ One => 1 ],
         [ Two => 2 ],
         [ Three => 3 ],
      ],
      'Start from 1'
   );
   $e->values('Zero','One',[ Four => 4 ],'Five');
   is( [$e->values],
      [
         [ Zero => 0 ],
         [ One => 1 ],
         [ Four => 4 ],
         [ Five => 5 ],
      ],
      'Reset middle of list'
   );
};

subtest increment_expressions => sub {
   my $e= CodeGen::Cpppp::Enum->new;
   $e->values([
      A => '((65 + 0))',
      qw( B C )
   ]);
   is( [$e->values],
      [
         [ A => '((65 + 0))' ],
         [ B => '((65 + 1))' ],
         [ C => '((65 + 2))' ],
      ],
      'Simple addition in parens'
   );
   $e->values([
      A => 'X -  2',
      qw( B C D )
   ]);
   is( [$e->values],
      [
         [ A => 'X -  2' ],
         [ B => 'X + -1' ],
         [ C => 'X +  0' ],
         [ D => 'X +  1' ],
      ],
      'Increment from subtraction'
   );
};

subtest generate_macros => sub {
   my $e= CodeGen::Cpppp::Enum->new(
      values => [qw( A B C )],
      prefix => 'THING_',
   );
   is( [ $e->_generate_declaration_macros({}) ],
      [ "#define THING_A 0",
        "#define THING_B 1",
        "#define THING_C 2", ]
   );
};

subtest generate_table => sub {
   my $e= CodeGen::Cpppp::Enum->new(
      values => [qw( A B C XX )],
      prefix => 'THING_',
   );
   is( [ $e->_generate_enum_table({}) ],
      [ "const struct { const char *name; const int value; }",
        "   thing_value_table[] = {",
        '      { "THING_A",  THING_A },',
        '      { "THING_B",  THING_B },',
        '      { "THING_C",  THING_C },',
        '      { "THING_XX", THING_XX }',
        "   };",
      ]
   );
};

subtest generate_value_lookup => sub {
   my $e= CodeGen::Cpppp::Enum->new(
      values => [qw( A B C XX )],
      prefix => 'THING_',
   );
   is( [ $e->_generate_lookup_by_value_switch({}) ],
      [ 'switch (value) {',
        'case THING_A:  return thing_value_table[0].name;',
        'case THING_B:  return thing_value_table[1].name;',
        'case THING_C:  return thing_value_table[2].name;',
        'case THING_XX: return thing_value_table[3].name;',
        'default: return NULL;',
        '}',
      ],
   );
};

subtest generate_name_lookup => sub {
   my $e= CodeGen::Cpppp::Enum->new(
      values => [qw( A B C XX )],
      prefix => 'THING_',
   );
   is( [ $e->_generate_lookup_by_name_switch({}) ],
      [ 'int test_el= 0;',
        'switch (len) {',
        'case 7: {',
        "   if (str[6] < 'B') {",
        "      test_el= 0;",
        "   } else if (str[6] < 'C') {",
        "      test_el= 1;",
        "   } else {",
        "      test_el= 2;",
        "   }",
        "} if (0)",
        "case 8: {",
        "   test_el= 3;",
        "}",
        "   if (memcmp(str, thing_value_table[test_el].name, len) == 0) {",
        "      if (value_out) *value_out= thing_value_table[test_el].value;",
        "   } else",
        "default:",
        "   test_el= -1;",
        '}',
      ]
   );
};

subtest generate_caseless_name_lookup => sub {
   my $e= CodeGen::Cpppp::Enum->new(
      values => [qw( A B XX )],
      prefix => 'THING_',
   );
   is( [ $e->_generate_lookup_by_name_switch({ caseless => 1 }) ],
      [ 'int test_el= 0;',
        'char test_el_buf[8];',
        'size_t test_el_pos;',
        'for (test_el_pos= 0; test_el_pos < len && test_el_pos < 8; test_el_pos++)',
        '   test_el_buf[test_el_pos]= toupper((unsigned char) str[test_el_pos]);',
        'switch (len) {',
        'case 7: {',
        "   if (test_el_buf[6] < 'B') {",
        "      test_el= 0;",
        "   } else {",
        "      test_el= 1;",
        "   }",
        "} if (0)",
        "case 8: {",
        "   test_el= 2;",
        "}",
        "   if (memcmp(test_el_buf, thing_value_table[test_el].name, len) == 0) {",
        "      if (value_out) *value_out= thing_value_table[test_el].value;",
        "   } else",
        "default:",
        "   test_el= -1;",
        '}',
      ],
      'uppercase names'
   );
   my @code= CodeGen::Cpppp::Enum->new(values => [qw( thing_a thing_b )])
      ->_generate_lookup_by_name_switch({ caseless => 1 });
   like( \@code, bag {
         item match qr/test_el_buf\[test_el_pos\]= tolower\(/;
         item match qr/if \(memcmp\(test_el_buf, /;
         etc;
      }, 'lowercase names' );
   @code= CodeGen::Cpppp::Enum->new(values => [qw( Thing_A Thing_B )])
      ->_generate_lookup_by_name_switch({ caseless => 1 });
   like( \@code, bag {
         item match qr/test_el_buf\[test_el_pos\]= tolower\(/;
         item match qr/^\s+if \(test_el_buf\[6\] < 'b'\) \{/;
         item match qr/if \(test_el_buf\[test_el_pos\] != tolower\(\(unsigned char\) \(thing_value_table\[test_el\]\.name\)\[test_el_pos\]\)\) break;/;
         item match qr/if \(test_el_pos == len\) \{/;
         etc;
      }, 'mixed case names' );
   ok( !(grep /memcmp/, @code), 'no memcmp for mixed case names' );
};

subtest longest_common_prefix => sub {
   my sub lcp { CodeGen::Cpppp::Enum->new(values => [@_])->longest_common_prefix }
   is( lcp(qw( A_B_1 A_B_2 A_B_4 )), 'A_B_' );
   is( lcp(qw( A_B_1 A_C_2 )), 'A_' );
   is( lcp(qw( A_B_1 B_C_2 )), '' );
   is( lcp(qw( AB_1 AC_2 )), '' );
   # Without a prefix attribute, the names are the complete names
   my $e= CodeGen::Cpppp::Enum->new(values => [qw( MY_THING_A MY_THING_B )]);
   is( [ $e->_generate_declaration_macros({}) ],
      [ "#define MY_THING_A 0",
        "#define MY_THING_B 1", ] );
   is( $e->value_table_var, 'my_thing_value_table' );
};

subtest ambiguous_names => sub {
   my $e= CodeGen::Cpppp::Enum->new(values => [ [ Foo => 1 ], [ FOO => 2 ], [ Bar => 3 ] ]);
   ok( eval { $e->generate_lookup_by_name; 1 }, 'case-sensitive is fine' )
      or diag $@;
   like( dies { $e->generate_lookup_by_name(caseless => 1) },
      qr/'FOO'.*ambiguous with 'Foo'/, 'caseless collision with different values' );
   $e->values([ Foo => 1 ], [ FOO => 1 ], [ Bar => 3 ]);
   my $code= $e->generate_lookup_by_name(caseless => 1);
   like( $code, qr/test_el= 0;/, 'alias with same value allowed, first one wins' );
   unlike( $code, qr/test_el= 1;/, 'second alias not in the decision tree' );

   $e= CodeGen::Cpppp::Enum->new(prefix => 'X_', values => [ [ A => 1 ], [ X_A => 2 ] ]);
   # names are X_A and X_X_A; without prefix, A and X_A
   like( dies { $e->generate_lookup_by_name(prefixless => 1) },
      qr/ambiguous/, 'prefixless collision with different values' );
};

done_testing;
