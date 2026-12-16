#!/usr/bin/env perl
use v5.42;
use Test::More;

require "./main.pl";  ## no critic (Modules::RequireBarewordIncludes)

my %cases = (
    part1 => [
        example1 => 290521,
        example2 => 50104,
        example3 => 50104,
        example4 => 1853455,
    ],
    part2 => [
        example1 => 662985,
        example4 => 2663193,
    ],
);

for my $part (sort keys %cases) {
    my $solve = \&{$part};
    for my ($file, $expected) ($cases{$part}->@*) {
        is $solve->(parse_input($file)), $expected, "$part $file";
    }
}

done_testing;
