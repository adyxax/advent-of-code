#!/usr/bin/env perl
use v5.44;

sub parse_input ($filename) {
    open my $fh, '<', $filename or die "can't open $filename: $!\n";
    my $line = <$fh>;
    chomp $line;
    $line =~ tr/roygbv/012345/;
    my @program = split //, $line;
    return @program;
}

sub step ($instruction, $position) {
    my $delta = $instruction - $position % 6;
    $position += $delta + ($delta <= 0 ? 6 : 0);
}

sub part1 (@program) {
    my $position = 0;
    for my $instruction (@program) {
        $position = step($instruction, $position);
    }
    return $position;
}

sub part2 (@program) {
    my @sorted = ( # reverse sort but with the 0s in front
        (grep { $_ == 0 } @program),
        sort { $b <=> $a } grep { $_ != 0 } @program,
    );
    my $position = 0;
    for my $instruction (@sorted) {
        $position = step($instruction, $position);
    }
    return $position;
}

sub main ($file = 'input') {
    my @program = parse_input($file);
    say "Part 1: ", part1(@program);
    say "Part 2: ", part2(@program);
}

main(@ARGV) unless caller;

1;
