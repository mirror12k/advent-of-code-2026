use strict;
use warnings;

use feature qw/ say state /;
use Data::Dumper;

sub mulp { my ($a, $b) = @_; return [ map { $a->[$_] * $b } 0 .. $#$a ]; }
sub muleq { my ($a, $b) = @_; return [ map { $a->[$_] eq '=' ? $a->[$_] : $a->[$_] * $b } 0 .. $#$a ]; }
sub addeq { my ($a, $b) = @_; return [ map { $a->[$_] eq '=' ? $a->[$_] : $a->[$_] + $b->[$_] } 0 .. $#$a ]; }

sub addp_inplace { my ($a, $b) = @_; $a->[$_] += $b->[$_] foreach 0 .. $#$a; return $a }
sub mulp_inplace { my ($a, $b) = @_; $a->[$_] *= $b foreach 0 .. $#$a; return $a }
sub muleq_inplace { my ($a, $b) = @_; $a->[$_] *= $b foreach grep $a->[$_] ne '=', 0 .. $#$a; return $a }
sub addeq_inplace { my ($a, $b) = @_; $a->[$_] += $b->[$_] foreach grep $a->[$_] ne '=', 0 .. $#$a; return $a }


# *day7_p2_equations = cached_single_arg(sub {
#     my ($s) = @_;
#     if ($s =~ /^(\w+) is at (-?\d+),(-?\d+)$/) {
#         return [
#             "$1 = $2 px + $3 py"
#         ];
#     }
#     if ($s =~ /^(\w+) is ([+\-]?\d+),([+\-]?\d+) from (\w+)$/) {
#         return [
#             "$1 = $2 px + $3 py + $4",
#             "$4 = -$2 px - $3 py + $1"
#         ];
#     }
#     if ($s =~ /^(\w+) is between (\w+) and (\w+)$/) {
#         return [
#             # 2 <- $1 -> $3: 2 = 1 + (1-3), 3 = 1 + (1-2)
#             "2 $1 = $2 + $3",
#             "$2 = 2 $1 - $3",
#             "$3 = 2 $1 - $2"
#         ];
#     }
#     ...;
# });

sub simplify_equation { s/-\s*-/+/gr =~ s/(\-\s*\+|\+\s*\-)/-/gr =~ s/\+\s*\+/+/gr =~ s/(^|=)\s*\+/$1/gr
    =~ s/\s*([+\-])\s*/$1/gr =~ s/-/+-/gr }
sub convert_expression_to_matrix_row {
    my ($columns, $expression) = @_;
    my @row = (0) x @$columns;
    my %idx = map { $columns->[$_] => $_ } 0 .. $#$columns;
    foreach (grep $_, split /\+/, $expression) {
        die "wat: $_ / $expression" unless /^(-?(?:\s*\d+)?)\s*(\w+)$/;
        # say "1: $1";
        $row[$idx{$2}] = $1 eq '' ? 1 :
                $1 eq '-' ? -1 : int($1 =~ y/ //dr);
    }
    \@row
}
sub convert_equation_to_matrix {
    my ($columns, $unsolvables, $eq) = @_;
    timecheck;
    my %idx = map { $columns->[$_] => $_ } 0 .. $#$columns;
    my ($left, $right) = map convert_expression_to_matrix_row($columns, $_), split /\s*=\s*/, $eq;
    # warn "@$left, @$right";

    foreach my $i (0 .. $#$columns - @$unsolvables) {
        $left->[$i] -= $right->[$i];
        $right->[$i] = 0;
    }
    foreach my $i (1 + $#$columns - @$unsolvables .. $#$columns) {
        $right->[$i] -= $left->[$i];
        $left->[$i] = 0;
    }

    return [ @$left, '=', @$right ];
}
sub build_equation_matrix {
    my ($unsolvables, @eqs) = @_;
    my @unsolve = @$unsolvables;
    my @symbols = maskout $unsolvables, [ uniq map /[a-z]+/gi, @eqs ];
    @symbols = sort @symbols;
    # @symbols
    my @columns = (@symbols, @unsolve);

    return \@columns, [ map convert_equation_to_matrix(\@columns, $unsolvables, $_), @eqs ];
}


sub string_equation_matrix {
    my ($matrix) = @_;
    join "\n", map { '[' . join ('', map { $_ eq '=' ? "    $_" : sprintf "% 6d", $_ } @$_) . ']' } @$matrix;
}
sub string_expression {
    my ($columns, $exp) = @_;
    # say "debug:", Dumper $exp;
    join (' + ', map $exp->[$_] . $columns->[$_], grep $exp->[$_] != 0, 0 .. $#$exp) or '0';
}
sub string_equation {
    my ($columns, $eq) = @_;
    # say "debug:", join ',', 0 .. $#$columns;
    # say "debug:", join ',', @$columns + 1 ..  @$columns + 1 + $#$columns;
    string_expression($columns, [ @$eq[0 .. $#$columns] ])
            . ' = ' . string_expression($columns, [ @$eq[@$columns + 1 ..  @$columns + 1 + $#$columns] ]);
    # my @prefixes = (@$columns, '=', @$columns);
    # join ' + ', map "$prefixes[$_]", grep $eq->[$_] != 0, 0 .. $#$eq;
}
sub represent_equation_matrix {
    my ($columns, $matrix) = @_;
    return join "\n", map string_equation($columns, $_), @$matrix;
}


sub diagonalize_matrix {
    my ($columns, $matrix) = @_;
    my $i = 0;
    my $swap_i = 0;
    my $max = $#$matrix;
    my $max_i = int($#{$matrix->[0]} / 2 - 1);
    while ($i < $max_i) {
        # move the next row to be diagonalized up to the correct diagonal location
        my $first_avail = first sub { $matrix->[$_][$i] != 0 }, $swap_i .. $max;
        if (defined $first_avail) {
            timecheck 40;
            # warn "first_avail: $first_avail";
            my $swap = $matrix->[$swap_i];
            my $row = $matrix->[$first_avail];
            $matrix->[$swap_i] = $row;
            $matrix->[$first_avail] = $swap;
        
            muleq_inplace($row, 1 / $row->[$i]);
            # $matrix->[$swap_i] = $row;
        
            foreach my $k (0 .. $swap_i - 1, $swap_i + 1 .. $max) {
                if ($matrix->[$k][$i] != 0) {
                    addeq_inplace($matrix->[$k], muleq($row, -$matrix->[$k][$i]));
                }
            }
            # say "swapped $swap_i and $first_avail";
            # say represent_equation_matrix $columns, $matrix;
            # say string_equation_matrix $matrix;
            $swap_i++;
        }

        $i++;
    }
}

1;