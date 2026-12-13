#!/usr/bin/env perl
use v5.42;
use Test::More;

require "./main.pl";  ## no critic (Modules::RequireBarewordIncludes)

my %cases = (
    part1 => [
        example1 => 6,
    ],
);

for my $part (sort keys %cases) {
    my $solve = \&{$part};
    for my ($file, $expected) ($cases{$part}->@*) {
        is $solve->(parse_input($file)), $expected, "$part $file";
    }
}

is part2(parse_input('example1'), {1 => [11, 20], 2 => [10, 22], 3 => [12, 20]}, 7),
    '12,22', 'part2 example1';

done_testing;
