#!/usr/bin/env perl
use v5.44;
use List::Util qw(any);

sub parse_input ($filename) {
    open my $fh, '<', $filename or die "can't open $filename: $!\n";
    map {
        chomp;
        my @cells = split //;
        [ grep { $cells[$_] eq '#' } 0 .. $#cells ];
    } grep { /\S/ } <$fh>;
}

sub part1 (@grid) {
    my $count = 0;
    for my ($y1, $row1) (indexed @grid) {
        for my ($i, $x1) (indexed @$row1) {
            for my $x2 (@$row1[$i + 1 .. $#$row1]) {
                my $y2 = $y1 + $x2 - $x1;
                next if $y2 > $#grid;
                my $row2 = $grid[$y2];
                $count++ if (any { $_ == $x1 } @$row2)
                         && (any { $_ == $x2 } @$row2);
            }
        }
    }
    return $count;
}


sub part2 (@grid) {
    # storing only tree positions sounded smart for part one, but is not great
    # to look up rotation candidates. Here is an array of hash keys to help!
    my @tree_at = map { +{ map { $_ => 1 } @$_ } } @grid;
    my $count = 0;
    for my ($y1, $row1) (indexed @grid) {
        for my $x1 (@$row1) {
            for my $y2 ($y1 .. $#grid) {
                my $dy = $y2 - $y1;
                for my $x2 ($grid[$y2]->@*) {
                    my $dx = $x2 - $x1;
                    next if $dx <= 0; # keep only edges pointing right
                    last if $y2 + $dx > $#grid;
                    $count++ if $tree_at[$y2 + $dx]{$x2 - $dy}
                             && $tree_at[$y1 + $dx]{$x1 - $dy};
                }
            }
        }
    }
    return $count;
}

sub main ($file = 'input') {
    my @program = parse_input($file);
    say "Part 1: ", part1(@program);
    say "Part 2: ", part2(@program);
}

main(@ARGV) unless caller;

1;
