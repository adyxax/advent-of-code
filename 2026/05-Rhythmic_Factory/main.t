#!/usr/bin/env perl
use v5.42;
use Test::More;

require "./main.pl";  ## no critic (Modules::RequireBarewordIncludes)

my %cases = (
    part1 => [
        example1 => 4268,
    ],
    part2 => [
        example1 => 35332647,
    ],
);

for my $part (sort keys %cases) {
    my $solve = \&{$part};
    for my ($file, $expected) ($cases{$part}->@*) {
        is $solve->(parse_input($file)), $expected, "$part $file";
    }
}

done_testing;
