use v5.44;
use Test::More;

require "./main.pl";  ## no critic (Modules::RequireBarewordIncludes)

my @example1 = parse_input("example1");
is part1(@example1), 16, 'part 1 example';
my @example2 = parse_input("example2");
is part2(@example2), 32, 'part 2 example';

done_testing;
