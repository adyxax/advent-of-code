#!/usr/bin/env perl
use v5.44;
use Test::More;

require "./main.pl";  ## no critic (Modules::RequireBarewordIncludes)

my %cases = (
    part1 => [
        example1 => 16,
    ],
    part2 => [
        example2 => 16,
    ],
);

for my $part (sort keys %cases) {
    my $solve = \&{$part};
    for my ($file, $expected) ($cases{$part}->@*) {
        is $solve->($file), $expected, "$part $file";
    }
}

done_testing;
