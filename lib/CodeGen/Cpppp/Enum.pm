package CodeGen::Cpppp::Enum;

# VERSION
# ABSTRACT: Helper for enumerations and generating related utility functions

use v5.20;
use warnings;
use Carp;
use experimental 'signatures', 'lexical_subs', 'postderef';
use Scalar::Util 'looks_like_number';
use List::Util 'any', 'min', 'max';
BEGIN { *uniqstr= List::Util->can('uniqstr') // sub { my %seen; grep !$seen{$_}++, @_ } }
use CodeGen::Cpppp::CParser;

=head1 SYNOPSIS

  ## my $enum= CodeGen::Cpppp::Enum->new(
  ##   prefix => 'MYENUM_', type => 'int', values => q(
  ##     VAL_1      1
  ##     VAL_2
  ##     ALT_VAL
  ##     SOME_VAL
  ##     OTHER_VAL  1<<10
  ##     NONE       -1
  ## ));
  ## section PUBLIC;
  
  ${{ $enum->generate_declaration }}
  
  extern const char * myenum_name(int value);
  extern bool myenum_parse(const char *str, size_t len, int *value_out);
  
  ## section PRIVATE;

  ${{ $enum->generate_static_tables }}

  const char * myenum_name(int value) {
    ${{ $enum->generate_lookup_by_value }}
  }
  
  bool myenum_parse(const char *str, size_t len, int *value_out) {
    ${{ $enum->generate_lookup_by_name }}
  }

=head1 DESCRIPTION

This utility module helps you generate C code for enumerations.

First, you create an instance of this object and load it with a list of enum
values.  These can come from a supplied list, or you can parse a header to find
them.  This module supports multiple names with the same value, but not
multiple values with the same name.

Next, you can generate the definition of the enum as either C<#define> macros or
a C++ C<< enum { ... } >> syntax.

This also can generate code that looks up the name by the value, or parses a
name to get the value.  The header would generally look like:

  #define EXAMPLE_1 1
  #define EXAMPLE_2 2
  
  // Returns true if found a match
  extern bool example_parse(const char *ch, int len, int *value_out);
  extern const char *example_name(int enum_val);

There are several implementations to choose from, and a sensible one will be
chosen by default based on the patterns in your enum values.

=head1 CONSTRUCTOR

=head2 new

Standard constructor.  Pass values for any of the non-readonly attributes below.

=cut

sub new {
   # function may be called as a class method, or exported function
   my $class= !ref $_[0] && $_[0]->isa(__PACKAGE__)? shift : __PACKAGE__;
   # list of attributes, or hashref of attributes, or arrayref of values attribute
   my %attrs= @_ != 1? @_
      : ref $_[0] eq 'HASH'? %{$_[0]}
      : ref $_[0] eq 'ARRAY'? ( values => $_[0] )
      : croak "Expected attribute list, hashref of attributes, or arrayref of values";
   my $self= bless {}, $class;
   # apply num_format first because it affects set_values
   $self->num_format(delete $attrs{num_format})
      if exists $attrs{num_format};
   my @unknown= grep !$self->can($_), keys %attrs;
   croak 'Unknown attributes provided to Enum constructor: '.join(', ', sort @unknown)
      if @unknown;
   $self->$_($attrs{$_}) for keys %attrs;
   return $self;
}

=head1 ATTRIBUTES

=head2 prefix

String to be prefixed onto each name of the enum.  You may then optionally
allow name lookups that match strings without the prefix as well as ones that
include it.
If you do not set this attribute, it defaults to L</longest_common_prefix>.

=head2 longest_common_prefix

Compares all the names in L</values>, splitting them on "_", looking for the
longest prefix shared by all of them.  This either returns a string ending with
"_", or an empty string.

  enum([qw( A_B_1 A_B_2 A_B_4 )])->longest_common_prefix;  # "A_B_"
  enum([qw( A_B_1 A_C_2       )])->longest_common_prefix;  # "A_"
  enum([qw( A_B_1 B_C_2       )])->longest_common_prefix;  # ""

=head2 type

Defaults to 'int'.

=head2 values

Returns a list of C<< [ $name, $value ] >>.  You can initialize it with a list
or arrayref containing C<$name> or C<< [ $name, $value ] >>.  Any element
without a value will get the next sequential value from the previous entry,
starting from 0.

=head2 value_table_var

C Variable name of the constant which holds the official list of enum values.

=head2 indent

Set to a literal string to use for each level of indent in generated code.

=head2 num_format

Controls formatting of integers, as decimal or hex.  Can be any single
placeholder known to sprintf, like '%d', '%x', or '%X'.

=head2 max_waste_ratio

Permissible ratio of empty lookup table elements vs. populated elements.
If there would be more empty cells than that, a different algorithm will be
chosen.  The default is 2, meaning that the table must be at least 1/3
populated.

=cut

sub prefix($self, @val) {
   if (@val) { $self->{prefix}= $val[0]; return $self }
   $self->{prefix} // $self->longest_common_prefix;
}

sub longest_common_prefix($self) {
   my $prefix;
   for (@{$self->{values} || []}) {
      if (!defined $prefix) {
         # everything up to the final '_'
         ($prefix)= ($_->[0] =~ /^(.*_|)/);
      }
      else {
         # remove one '_'-delimited word at a time until it matches
         while (substr($_->[0], 0, length $prefix) ne $prefix) {
            ($prefix)= ($prefix =~ /^(.*_|)./);
         }
      }
      last unless length $prefix;
   }
   return $prefix // '';
}

sub macro_prefix($self, @val) {
   if (@val) { $self->{macro_prefix}= $val[0]; return $self }
   $self->{macro_prefix} // uc($self->prefix);
}

sub symbol_prefix($self, @val) {
   if (@val) { $self->{symbol_prefix}= $val[0]; return $self }
   $self->{symbol_prefix} // lc($self->prefix);
}

sub type($self, @val) {
   if (@val) { $self->{type}= $val[0]; return $self; }
   $self->{type} // 'int';
}

sub values($self, @val) {
   return $self->set_values(@val) if @val;
   @{ $self->{values} // [] }
}

sub set_values($self, @spec) {
   my @values;
   for (@spec == 1 && ref $spec[0]? @{$spec[0]} : @spec) {
      if ('ARRAY' eq ref) {
         push @values, [ @$_ ];
      } elsif (/^\w+$/) {
         push @values, [ $_ ];
      } else {
         defined $values[-1] or croak "Got an enum value '$_' before a name";
         defined $values[-1][1] and croak "'$_' is not a valid enum name";
         $values[-1][1]= $_;
      }
   }
   # Fill in missing values with next sequential integer
   my $prev= $values[0][1] //= 0;
   for (@values[1..$#values]) {
      if (!defined $_->[1]) {
         my ($base, $ofs, $fmt)= $self->_parse_value_expr($prev);
         $_->[1]= sprintf $fmt, $ofs+1;
      }
      $prev= $_->[1];
   }
   $self->{values}= \@values;
   $self->{_analysis}= undef;
   $self;
}

sub value_table_var($self, @val) {
   if (@val) {
      $self->{value_table_var}= $val[0];
      return $self;
   }
   $self->{value_table_var} // $self->symbol_prefix . 'value_table';
}

sub indent($self, @val) {
   if (@val) {
      $self->{indent}= $val[0];
      return $self;
   }
   $self->{indent} // '   ';
}

# An indent configured on this object takes priority, followed by the indent of
# the template that is currently interpolating a value, if any.
sub _current_indent($self) {
   no warnings 'once';
   $self->{indent} // $CodeGen::Cpppp::indent // '   ';
}

sub num_format($self, @val) {
   if (@val) {
      $self->{num_format}= $val[0];
      $self->{_analysis}= undef;
      return $self;
   }
   $self->{num_format} // '%d';
}

sub max_waste_factor($self, @val) {
   if (@val) {
      $self->{max_waste_factor}= $val[0];
      $self->{_analysis}= undef;
      return $self;
   }
   $self->{max_waste_factor} // 2;
}

=head2 algorithm

One of 'bsearch', 'hashtable', 'switch'.

For each, the enum is stored in an array of string/value pairs (unless the
values match the array index, then they get omitted).  If this happens to be
the sorted order of the names or sorted order of the values, those
optimizations are taken into account.  Otherwise, the algorithm operates as
follows:

=over

=item bsearch

Secondary arrays of integers are built that refer back to the enum array.
These arrays are searched during name or value lookups using the C library
C<bsearch> function.  This results in the least space usage.

=item hashtable

Hash tables will be built that refer back to the enum array.  Hash function
constants will be chosen to provide the fewest number of collisions possible.
This results in good performance without much added code.

=item switch

The lookup functions will be built using a combination of C 'switch' statements
and binary character-comparison 'if' statements.  This results in the absolute
fastest performance, but may generate a fair amount of parsing code.

=back

=cut

our %_algorithm= map +( $_ => 1 ), qw( bsearch hashtable switch );
sub algorithm($self, @val) {
   if (@val) {
      !defined $val[0] or $_algorithm{$val[0]}
         or croak "Unknown parse_design '$val[0]', expected one of ".join(', ', keys %_algorithm);
      $self->{algorithm}= $val[0];
      return $self;
   }
   $self->{algorithm}
}

sub _parse_value_expr($self, $val) {
   # Make the common case fast
   return '', +$val, '%d'
      if $val =~ /^[-+]?(?:0|[1-9][0-9]*)\Z/;
   # else need to parse the expression
   my @tokens= CodeGen::Cpppp::CParser->tokenize($val);
   my $type_pattern= join '', map $_->type, @tokens;
   # Recognize patterns where a +N occurs at the end of the expression
   # Else, the whole value is the expression and will get '+N' appended.
   return $val, 0, "($val+".($self->{num_format}//'%d').")"
      unless $type_pattern =~ /(^|[-+])integer\W*$/;
   my $context= $1;
   # walk backward to last 'integer' token
   my $i= $#tokens;
   $i-- while $tokens[$i]->type ne 'integer';
   # could be start of string, -N, +N, EXPR-N, EXPR+N, or EXPR OP -N
   my $fmt_str= $val;
   my ($pos, $pos2)= ($tokens[$i]->src_pos, $tokens[$i]->src_pos+$tokens[$i]->src_len);
   my $n= $tokens[$i]->value;
   # If start of string or preceeded by '+', nothing to do.
   # If preceeded by '-', need to convert that to '+' in format string
   if ($context eq '-') {
      $n= -$n;
      $pos= $tokens[$i-1]->src_pos + 1;
      substr($fmt_str, $tokens[$i-1]->src_pos, 1, '+');
   }
   my $num_str= substr($val, $tokens[$i]->src_pos, $tokens[$i]->src_len);
   my $notation= $self->{num_format}
      // $num_str =~ /^-?0x[0-9A-F]+$/? 'X'
       : $num_str =~ /^-?0x[0-9a-f]+$/? 'x'
       : $num_str =~ /^-?0[0-9]+/? 'o'
       : 'd';
   substr($fmt_str, $pos, $pos2-$pos, '%'.($pos2-$pos).$notation);
   # The "base" is everying to the left of the number minus the number of "("
   #  to match the number of ")" to the right of the number
   my $rparen= grep $_->type eq ')', @tokens[$i..$#tokens];
   shift @tokens while $tokens[0]->type eq '(' && $rparen--;
   my $base= substr($val, $tokens[0]->src_pos, $pos-$tokens[0]->src_pos);
   return ($base, $n, $fmt_str);
}

=head2 is_symbolic

True if one if your values is an expression instead of a constant integer.
In this case, only the switch algorithm can be used for lookups.

=head2 is_sequential

Read-only, calculated by whether all the values have adjacent numeric values.

=head2 is_sequentialish

Read-only, calculated by whether all the values can be stored in an array at
the offset of their numeric value without wasting more than C<max_waste_factor>
elements.

=cut

sub is_symbolic($self) {
   $self->_analysis->{base_expr} ne '';
}

sub is_sequential($self) {
   $self->_analysis->{is_seq}
}

sub is_nearly_sequential($self) {
   $self->_analysis->{is_nearly_seq}
}

sub _analysis($self) {
   $self->{_analysis} //= do {
      my @vals= map +[ $_->[0], $self->_parse_value_expr($_->[1]) ], $self->values;
      my $base_expr= $vals[0][1];
      my %seen_ofs= ( $vals[0][2] => 1 );
      for (@vals[1..$#vals]) {
         # Can't be sequential unless they share a symbolic base expression
         $base_expr= undef, last
            unless $_->[1] eq $base_expr;
         $seen_ofs{$_->[2]}++;
      }
      my %info= (
         vals => \@vals
      );
      if (defined $base_expr) {
         # Find the min/max
         my ($min, $max)= (min(keys %seen_ofs), max(keys %seen_ofs));
         # Is it sequential?
         my ($is_seq, $is_nearly_seq, $gap);
         # don't iterate unless the range is reasonable
         if (($max - $min - @vals) <= $self->max_waste_factor * @vals) {
            $gap= 0;
            for ($min .. $max) {
               $gap++ unless $seen_ofs{$_};
            }
            $is_seq= $gap == 0;
            $is_nearly_seq= $gap <= $self->max_waste_factor * ($max-$min+1-$gap);
         }
         $info{is_seq}= $is_seq;
         $info{is_nearly_seq}= $is_nearly_seq;
         $info{gap}= $gap;
         $info{min}= $min;
         $info{max}= $max;
         $info{base_expr}= $base_expr;
      }
      \%info
   };
}

=head2 generate_declaration

  @code_lines= $enum->generate_declaration(%options);

Return either a list of C<< #define NAME ... >> or the lines of a C++ 
C<< enum Foo { ... } >>.

=cut

sub generate_declaration($self, %options) {
   return join "\n", $self->_generate_declaration_macros(\%options);
}

# Returns a list of [ $full_name, $short_name, $value_expr ] for each value.
# If the user specified a prefix, the names in ->values are the short names.
# Otherwise the names in ->values are the full names, and the short names are
# found by removing the longest common prefix.
sub _names($self) {
   my @vals= $self->values;
   if (defined $self->{prefix} || defined $self->{macro_prefix}) {
      my $prefix= $self->macro_prefix;
      return map [ $prefix.$_->[0], $_->[0], $_->[1] ], @vals;
   } else {
      my $n= length $self->longest_common_prefix;
      return map [ $_->[0], substr($_->[0], $n), $_->[1] ], @vals;
   }
}

sub _generate_declaration_macros($self, $options) {
   my @names= $self->_names;
   my $name_width= max map length($_->[0]), @names;
   return map sprintf("#define %-${name_width}s %s", $_->[0], $_->[2]), @names;
}

=head2 generate_static_tables

  @code_lines= $enum->generate_static_tables(%options);

Return lines of code that declare the tables needed for the lookups.  This
always includes a table in the same order as the declaration of the enum values,
but may also include additional hash tables or lookup tables to represent the
values in alphabetical order.

=cut

sub generate_static_tables($self, %options) {
   return join "\n", _generate_enum_table($self, \%options);
}

sub _generate_enum_table($self, $options) {
   my @names= map $_->[0], $self->_names;
   my $name_width= max map length, @names;
   my $indent= $self->_current_indent;
   my $fmt= $indent.$indent.'{ "%s",%*s %s },';
   my @code= (
      "const struct { const char *name; const ".$self->type." value; }",
      $indent . $self->value_table_var . "[] = {",
      (map sprintf($fmt, $_, $name_width-length, '', $_), @names),
      $indent . '};'
   );
   substr($code[-2], -1, 1, ''); # remove trailing comma
   return @code;
}

=head2 generate_lookup_by_value

  @code_lines= $enum->generate_lookup_by_value(%options);

Return lines of code that return a C<< const char * >> of the name associated 
with a value.  The variable holding the value is named 'value' by default, and
the implementation returns NULL if this value does not have a name.

=cut

sub generate_lookup_by_value($self, %options) {
   return join "\n", $self->_generate_lookup_by_value_switch(\%options);
}

sub _generate_lookup_by_value_switch($self, $options) {
   my @names= $self->_names;
   my $name_width= max map length($_->[0]), @names;
   my $val_variable= 'value';
   my $enum_table= $self->value_table_var;
   # Generate a switch() table to look them up
   my @code= "switch ($val_variable) {";
   my $fmt=  "case %s:%*s return ${enum_table}[%d].name;";
   # A value can only appear in the switch once.  When several names share a
   # value, the first name is the one returned.
   my %seen;
   for (0..$#names) {
      next if $seen{$names[$_][2]}++;
      push @code, sprintf($fmt, $names[$_][0], $name_width - length($names[$_][0]), '', $_);
   }
   push @code, 'default: return NULL;', '}';
   return @code;
}

=head2 generate_lookup_by_name

  @code_lines= $enum->generate_lookup_by_name(%options);

Return lines of code that take a name in a variable C<str>, C<len> bytes long,
and store the enum value for that name into a variable C<value_out> and then
return true (if found) or false if not found.

The code declares a variable C<test_el> which holds the index of the matching
row of the value table, or -1 if there was no match.  The string does not need
to be NUL-terminated.  The code uses C<memcmp> from C<string.h>, and with the
C<caseless> option, C<toupper> or C<tolower> from C<ctype.h> and the type
C<size_t>.

Options:

=over

=item return

Pass a false value to omit the final C<return> statement, so that the code can
be placed in the middle of a function.  Your code can then test whether
C<< test_el >= 0 >>.

=item idx_var

Name of the variable to declare for the index of the matching row.  Default
C<test_el>.  You need to change this in order to use more than one lookup in
the same C scope.

=item value_var

Name of a variable which receives the enum value on a successful match.
The default is to store the value to C<*value_out> if that pointer is not NULL.

=item caseless

Match names case-insensitively.  It is an error if two names differ only by
case, unless they have the same value.  The string is first copied to a buffer
while converting it to the case of the enum's names, so the lookup is most
efficient when the names are entirely upper case or entirely lower case.

=item prefixless

Also match names which lack the L</prefix>.  It is an error if a name without
its prefix is the same as some other name, unless they have the same value.

=item str_ptr

Name of the variable holding the string.  Default C<str>.

=item len_var

Name of the variable holding the length of the string.  Default C<len>.

=back

=cut

sub generate_lookup_by_name($self, %options) {
   my @code= $self->_generate_lookup_by_name_switch(\%options);
   push @code, 'return '.($options{idx_var} // 'test_el').' >= 0;'
      if $options{return} // 1;
   return join "\n", @code;
}

sub _generate_lookup_by_name_switch($self, $options) {
   my @names= $self->_names;
   my $caseless= $options->{caseless};
   my $prefixless= $options->{prefixless};
   my $indent= $self->_current_indent;
   my $len_var= $options->{len_var} // 'len';
   my $str_ptr= $options->{str_ptr} // 'str';
   my $enum_table= $self->value_table_var;
   my $idx_var= $options->{idx_var} // 'test_el';
   my ($ofs_var, $pos_var, $buf_var)= map $idx_var.$_, qw( _ofs _pos _buf );
   # For caseless matching, the input gets copied to a buffer in a single case
   # so that each character is only converted once.  If the names of the enum
   # are entirely one case, convert to that so the buffer can be compared to
   # the name with memcmp.  Else convert to lowercase and compare to the name
   # one character at a time.  These match C's tolower/toupper in the C locale.
   my ($norm, $c_norm, $names_are_normalized);
   if ($caseless) {
      my $all_names= join '', map $_->[0], @names;
      if ($all_names !~ /[a-z]/) {
         ($norm, $c_norm, $names_are_normalized)= (sub { $_[0] =~ tr/a-z/A-Z/r }, 'toupper', 1);
      } else {
         ($norm, $c_norm, $names_are_normalized)= (sub { $_[0] =~ tr/A-Z/a-z/r }, 'tolower', $all_names !~ /[A-Z]/);
      }
   }
   my $value_var= $options->{value_var};
   # Each element of the search set is [ $string, $table_idx, $offset_within_table_name ]
   my (@search_set, %seen, $have_ofs);
   for (0..$#names) {
      push @search_set, [ $names[$_][0], $_, 0 ];
   }
   if ($prefixless) {
      for (0..$#names) {
         my $ofs= length($names[$_][0]) - length($names[$_][1]);
         push @search_set, [ $names[$_][1], $_, $ofs ]
            if $ofs && length $names[$_][1];
      }
   }
   # A string can only resolve to one element.  If two strings are the same
   # (after ignoring case or prefix) then that is only allowed if they are
   # aliases for the same value, and then the first one wins.
   @search_set= grep {
      my $prev= $seen{$norm? $norm->($_->[0]) : $_->[0]} //= $_;
      croak "Name '$_->[0]' (for $names[$_->[1]][0]) is ambiguous with '$prev->[0]'"
         . " (for $names[$prev->[1]][0]), and they have different values"
         if $names[$prev->[1]][2] ne $names[$_->[1]][2];
      $prev == $_
   } @search_set;
   $have_ofs= grep $_->[2], @search_set;
   my %by_len;
   for (@search_set) {
      push @{ $by_len{length $_->[0]} }, $_;
   }
   my @lengths= sort { $a <=> $b } keys %by_len;
   my @code= (
      "int $idx_var= 0".($have_ofs? ", $ofs_var= 0" : '').";",
      ($caseless? (
         "char ${buf_var}[$lengths[-1]];",
         "size_t $pos_var;",
         "for ($pos_var= 0; $pos_var < $len_var && $pos_var < $lengths[-1]; $pos_var++)",
         "${indent}${buf_var}[$pos_var]= $c_norm((unsigned char) ${str_ptr}[$pos_var]);",
      ) : ()),
      "switch ($len_var) {",
   );
   # Generate one binary decision tree for each string length.  Each 'case' is
   # a block which is followed by 'if (0)' so that when the block finishes,
   # execution skips over the remaining 'case' blocks and lands on the string
   # comparison which follows the last one.
   for (@lengths) {
      my @split_expr= $self->_binary_split($by_len{$_}, $norm, $caseless? $buf_var : $str_ptr, $idx_var);
      push @code,
         "case $_: {",
         (map "$indent$_", @split_expr),
         ($_ == $lengths[-1]? "}" : "} if (0)");
   }
   # The decision tree only chose the one element which could match.
   # Now verify the whole string.  The 'else' of that comparison is the same
   # code as an unknown length.  The length of the name in the table is already
   # known to equal the length of the string, so the comparison never needs to
   # read the byte following the string, and the string does not need to be
   # NUL-terminated.
   my $name_expr= "${enum_table}[$idx_var].name".($have_ofs? " + $ofs_var" : '');
   push @code, !$caseless? (
      "${indent}if (memcmp($str_ptr, $name_expr, $len_var) == 0) {",
   ) : $names_are_normalized? (
      "${indent}if (memcmp($buf_var, $name_expr, $len_var) == 0) {",
   ) : (
      # There isn't a portable caseless comparison function, so use a loop.
      "${indent}for ($pos_var= 0; $pos_var < $len_var; $pos_var++)",
      "${indent}${indent}if (${buf_var}[$pos_var]"
         ." != $c_norm((unsigned char) (${name_expr})[$pos_var])) break;",
      "${indent}if ($pos_var == $len_var) {",
   );
   push @code,
      (defined $value_var
         ? "${indent}${indent}$value_var= ${enum_table}[$idx_var].value;"
         : "${indent}${indent}if (value_out) *value_out= ${enum_table}[$idx_var].value;"
      ),
      "${indent}} else",
      "default:",
      "${indent}$idx_var= -1;",
      "}";
   return @code;
}

# $vals is a list of [ $string, $table_idx, $offset ] all having the same length
# of string.  $norm is an optional coderef that normalizes the case of a string,
# when the characters of $str_var have been normalized the same way.
sub _binary_split($self, $vals, $norm, $str_var, $idx_var='test_el') {
   # Stop at length 1
   return "$idx_var= $vals->[0][1];".($vals->[0][2]? " ${idx_var}_ofs= $vals->[0][2];" : '')
      if @$vals == 1;
   # Find a character comparison that splits the list roughly in half.
   my $goal= .5 * scalar @$vals;
   # Test every possible character and keep track of the best.
   my ($best_i, $best_ch, $best_less);
   for (my $i= 0; $i < length $vals->[0][0]; ++$i) {
      my @chars= map substr($_->[0], $i, 1), @$vals;
      @chars= map $norm->($_), @chars if $norm;
      for my $ch (uniqstr @chars) {
         my @less= map $vals->[$_], grep $chars[$_] lt $ch, 0..$#chars;
         ($best_i, $best_ch, $best_less)= ($i, $ch, \@less)
            if !defined $best_i || abs($goal - @less) < abs($goal - @$best_less);
      }
   }
   # Binary split the things less than the pivot character
   my @less_src= $self->_binary_split($best_less, $norm, $str_var, $idx_var);
   # Binary split the things greater-or-equal to the pivot character
   my %less= map +($_->[0] => 1), @$best_less;
   my @ge_src= $self->_binary_split([ grep !$less{$_->[0]}, @$vals ], $norm, $str_var, $idx_var);
   my $indent= $self->_current_indent;
   return (
      "if (${str_var}[$best_i] < '$best_ch') {",
      (map $indent.$_, @less_src),
      (@ge_src > 1
         # combine "else { if"
         ? ( '} else '.$ge_src[0], @ge_src[1..$#ge_src] )
         # else { statement }
         : ( '} else {', (map $indent.$_, @ge_src), '}' )
      )
   );
}

1;
