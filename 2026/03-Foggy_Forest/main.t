#!/usr/bin/env perl
use v5.44;
use Test::More;

require "./main.pl";  ## no critic (Modules::RequireBarewordIncludes)

my %cases = (
    part1 => [
        example1 => 1,
        example2 => 5,
        example3 => 30,
    ],
    part2 => [
        example1 => 1,
        example4 => 1,
        example5 => 1,
        example6 => 1,
        example7 => 6,
        example8 => 196,
    ],
);

for my $part (sort keys %cases) {
    my $solve = \&{$part};
    for my ($file, $expected) ($cases{$part}->@*) {
        is $solve->(parse_input($file)), $expected, "$part $file";
    }
}

done_testing;
