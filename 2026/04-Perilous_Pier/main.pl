#!/usr/bin/env perl
use v5.44;

sub parse_input_part1 ($filename) {
    open my $fh, '<', $filename or die "can't open $filename: $!\n";
    my @input;
    while (my $line = <$fh>) {
        chomp $line;
        my %letters;  # index => letter
        for my ($i, $c) (indexed split //, $line) {
            $letters{$i} = $c;
        }
        push @input, \%letters;
    }
    return @input;
}

sub parse_input_part2 ($filename) {
    open my $fh, '<', $filename or die "can't open $filename: $!\n";
    my $text = do { local $/; <$fh> };  # slurp the whole file
    $text =~ tr/\r\n//d;
    my %letters;  # index => letter
    for my ($i, $c) (indexed split //, $text) {
        $letters{$i} = $c;
    }
    return \%letters;
}

sub valid ($repeat, $len, $letters) {
    for (my $i = 0; $i < $len; $i++) {
        my $c = $letters->{$i};
        next if $c eq '?';
        for (my $j = $i % $repeat; $j < $len; $j += $repeat) {
            next if $letters->{$j} eq $c;
            return 0 if $letters->{$j} ne '?';
            $letters->{$j} = $c;
        }
    }
    return 1;
}

sub part1 ($file) {
    my @input = parse_input_part1($file);
    my $count;
    for my $letters (@input) {
        my $len = keys %{$letters};
        my $repeat;
        for ($repeat = 1; $repeat < $len; $repeat++) {
            last if valid($repeat, $len, { $letters->%* });
        }
        $count += $repeat;
    }
    return $count;
}

sub part2 ($file) {
    my $letters = parse_input_part2($file);
    my $len = keys %{$letters};
    my $repeat;
    for ($repeat = 1; $repeat < $len; $repeat++) {
        last if valid($repeat, $len, { $letters->%* });
    }
    return $repeat;
}

sub main ($file = 'input') {
    say "Part 1: ", part1($file);
    say "Part 2: ", part2($file);
}

main(@ARGV) unless caller;

1;
