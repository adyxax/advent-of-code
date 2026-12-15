#!/usr/bin/env perl
use v5.42;

sub parse_input ($filename) {
    open my $fh, '<', $filename or die "can't open $filename: $!\n";
    my $text = do { local $/; <$fh> };
    my ($seed)   = $text =~ /^Seed: (\S+)/m       or die;
    my ($start)  = $text =~ /^Password start: (\d+)/m  or die;
    my ($length) = $text =~ /^Password length: (\d+)/m or die;
    return { seed => $seed, start => $start, length => $length };
}

sub extend($pass, $min_length) {
    for (my $n = 1; length($pass) < $min_length; $n++) {
        $pass .= reverse substr($pass, $n - 1, $n);
    }
    return $pass
}

sub part1 ($input) {
    my $pass = extend($input->{seed}, $input->{start} + $input->{length});
    return substr($pass, $input->{start} - 1, $input->{length});
}

# Compute the smallest N with L + N(N+1)/2 > p
sub step_of ($L, $p) {
    my ($lo, $hi) = (1, 1);
    $hi *= 2 while $L + $hi * ($hi + 1) / 2 <= $p;  # find an upper bound
    while ($lo < $hi) {
        my $mid = ($lo + $hi) >> 1;
        if ($L + $mid * ($mid + 1) / 2 > $p) {
            $hi = $mid;
        } else {
            $lo = $mid + 1;
        }
    }
    return $lo;
}

# Trace each position back to the seed
#
# After step N, the string has L + N(N+1)/2 letters, so position p was added by
# the step N where L + N(N-1)/2 <= p < L + N(N+1)/2.
# The offset of position p in that block is i = p - (L + N(N-1)/2).
# Since the block is the reverse of offsets, N-1..2N-2, p is a copy of position 2N-2 -i.
# We repeat until p < L and read the letter from the seed.
sub char_at ($seed, $p) {
    my $L = length $seed;
    while ($p >= $L) {
        my $n = step_of($L, $p);
        my $i = $p - ($L + ($n - 1) * $n / 2);  # offset in the block
        $p = 2 * $n - 2 - $i;
    }
    return substr $seed, $p, 1;
}

sub part2 ($input) {
    return join '', map { char_at($input->{seed}, $_) } (100000000000000 + $input->{start} - 1) .. (100000000000000 + $input->{start} + $input->{length} - 2);
}

sub main ($file = 'input') {
    my $input = parse_input($file);
    say "Part 1: ", part1($input);
    say "Part 2: ", part2($input);
}

main(@ARGV) unless caller;

1;
