#! /usr/bin/env perl
use FindBin;
use lib "$FindBin::RealBin/lib";
use Test2WithExplain;
use v5.20;
use warnings;
use File::Temp;
use CodeGen::Cpppp;
use CodeGen::Cpppp::Template 'create_template';

# A reusable template around ::Enum.  Constructing it emits the declarations
# to the public section and the tables and functions to the private section.
# The 'parse_inline' method emits a lookup wherever the caller is writing.
our $enum_api= create_template(<<'C', __FILE__, __LINE__+1);
## param @values;
## param $prefix;
## use CodeGen::Cpppp::Enum;
## my $enum= CodeGen::Cpppp::Enum->new(
##    values => \@values, (defined $prefix? (prefix => $prefix) : ())
## );
## my $sym= $enum->symbol_prefix;
## section PUBLIC;
${{ $enum->generate_declaration }}
extern const char * ${sym}name(int value);
extern bool ${sym}parse(const char *str, size_t len, int *value_out);

## section PRIVATE;
${{ $enum->generate_static_tables }}

const char * ${sym}name(int value) {
    ${{ $enum->generate_lookup_by_value }}
}

bool ${sym}parse(const char *str, size_t len, int *value_out) {
    ${{ $enum->generate_lookup_by_name }}
}

## section CALLER;
## sub parse_inline($str, $len, %opts) {
${{ $enum->generate_lookup_by_name(return => 0, str_ptr => $str, len_var => $len, %opts) }}
## }
C

our $main= create_template(<<'C', __FILE__, __LINE__+1);
## section PUBLIC;
#include <stdbool.h>
#include <stddef.h>
#include <string.h>
#include <ctype.h>
#include <stdio.h>
## section CALLER;
## my $color= template($main::enum_api,
##    values => [qw( COLOR_RED COLOR_GREEN COLOR_BLUE COLOR_DARK_BLUE )]);
## my $mode= template($main::enum_api, prefix => 'MODE_',
##    values => [ [ OFF => 0 ], 'ON', [ AUTO => 10 ], 'MANUAL' ]);
## my $shape= template($main::enum_api,
##    values => [qw( Shape_Circle Shape_Square Shape_Tri )]);
int shape_of(const char *s, size_t n) {
  int shape= -1;
  ${{ $shape->parse_inline('s', 'n', value_var => 'shape', caseless => 1, prefixless => 1) }}
  return shape;
}

int configure(const char *color_str, const char *mode_str) {
  int color= -1, mode= -1;
  size_t color_len= strcspn(color_str, ";"), mode_len= strlen(mode_str);
  ${{ $color->parse_inline('color_str', 'color_len', idx_var => 'color_idx',
        value_var => 'color', caseless => 1, prefixless => 1) }}
  if (color_idx < 0)
    return -1;
  if (color != COLOR_RED) {
    ${{ $mode->parse_inline('mode_str', 'mode_len', idx_var => 'mode_idx', value_var => 'mode') }}
    if (mode_idx < 0)
      return -2;
  }
  return color * 100 + mode;
}

#define CHECK(expr) if (!(expr)) { printf("FAIL: %s\n", #expr); fail= 1; }
int main() {
  int fail= 0, v= -1;
  CHECK(color_parse("COLOR_RED", 9, &v) && v == COLOR_RED);
  CHECK(color_parse("COLOR_DARK_BLUE", 15, &v) && v == 3);
  CHECK(color_parse("COLOR_BLUE", 10, NULL));
  CHECK(!color_parse("RED", 3, &v));
  /* strings are delimited by length, not NUL */
  CHECK(color_parse("COLOR_REDxyz", 9, &v) && v == COLOR_RED);
  CHECK(!color_parse("COLOR_RED", 8, &v));
  CHECK(!color_parse("COLOR_REX", 9, &v));
  CHECK(!color_parse("", 0, &v));
  CHECK(strcmp(color_name(COLOR_GREEN), "COLOR_GREEN") == 0);
  CHECK(color_name(99) == NULL);
  CHECK(mode_parse("MODE_AUTO", 9, &v) && v == 10);
  CHECK(strcmp(mode_name(11), "MODE_MANUAL") == 0);
  CHECK(configure("dark_blue", "MODE_ON") == 301);
  CHECK(configure("Color_Green", "MODE_MANUAL") == 111);
  CHECK(configure("RED", "bogus") == -1);
  CHECK(configure("gReEn;blue", "MODE_OFF") == 100);
  /* mixed-case names, caseless */
  CHECK(shape_of("SHAPE_SQUARE", 12) == Shape_Square);
  CHECK(shape_of("shape_circle_x", 12) == Shape_Circle);
  CHECK(shape_of("tRI", 3) == Shape_Tri);
  CHECK(shape_of("circus", 6) == -1);
  CHECK(shape_of("Shape_Circle", 11) == -1);
  CHECK(shape_of("a string much longer than any name", 34) == -1);
  CHECK(shape_parse("Shape_Tri", 9, &v) && v == 2);
  CHECK(!shape_parse("shape_tri", 9, &v));
  CHECK(configure("purple", "MODE_ON") == -1);
  CHECK(configure("blue", "on") == -2);
  if (!fail) printf("PASS\n");
  return fail;
}
C

my $out= CodeGen::Cpppp->new->new_template($main)->output;

is( $out->get('public'), <<'C', 'public section' );
#include <stdbool.h>
#include <stddef.h>
#include <string.h>
#include <ctype.h>
#include <stdio.h>
#define COLOR_RED       0
#define COLOR_GREEN     1
#define COLOR_BLUE      2
#define COLOR_DARK_BLUE 3
extern const char * color_name(int value);
extern bool color_parse(const char *str, size_t len, int *value_out);

#define MODE_OFF    0
#define MODE_ON     1
#define MODE_AUTO   10
#define MODE_MANUAL 11
extern const char * mode_name(int value);
extern bool mode_parse(const char *str, size_t len, int *value_out);

#define Shape_Circle 0
#define Shape_Square 1
#define Shape_Tri    2
extern const char * shape_name(int value);
extern bool shape_parse(const char *str, size_t len, int *value_out);

C

my $private= $out->get('private');
note $private;

# The functions of the enum template, using its 4-space indent
like( $private, qr/^\Q
const char * mode_name(int value) {
    switch (value) {
    case MODE_OFF:    return mode_value_table[0].name;
    case MODE_ON:     return mode_value_table[1].name;
    case MODE_AUTO:   return mode_value_table[2].name;
    case MODE_MANUAL: return mode_value_table[3].name;
    default: return NULL;
    }
}
\E/m, 'lookup by value, in function of nested template' );

# The lookup of the enum template emitted into a nested block of 'configure',
# using the 2-space indent of the main template.
like( $private, qr/^\Q  if (color != COLOR_RED) {
    int mode_idx= 0;
    switch (mode_len) {
    case 7: {
      mode_idx= 1;
    } if (0)
    case 8: {
      mode_idx= 0;
    } if (0)
    case 9: {
      mode_idx= 2;
    } if (0)
    case 11: {
      mode_idx= 3;
    }
      if (memcmp(mode_str, mode_value_table[mode_idx].name, mode_len) == 0) {
        mode= mode_value_table[mode_idx].value;
      } else
    default:
      mode_idx= -1;
    }
    if (mode_idx < 0)
      return -2;
  }
\E/m, 'inline lookup by name, in function of main template' );

# Does it compile, and work?
my ($cc)= grep { system("$_ --version >/dev/null 2>&1") == 0 } $ENV{CC} || (), 'cc', 'gcc';
SKIP: {
   skip "No C compiler", 2 unless $cc;
   my $dir= File::Temp->newdir;
   open my $fh, '>', "$dir/test.c" or die "open: $!";
   print $fh $out->get;
   close $fh or die "close: $!";
   my $compile= `$cc -Wall -Werror -o $dir/test $dir/test.c 2>&1`;
   is( $?, 0, 'compiled' ) or diag $compile;
   is( scalar `$dir/test`, "PASS\n", 'C tests passed' );
}

done_testing;
