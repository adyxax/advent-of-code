#!/usr/bin/env perl
use v5.42;

sub parse_input ($filename) {
    open my $fh, '<', $filename or die "can't open $filename: $!\n";
    my %input;
    while (my $line = <$fh>) {
        chomp $line;
        next unless $line;
        if ($line =~ /^(\w+) is at (-?\d+),(-?\d+)$/) {
            push $input{$1}->@*, { type => 'at', x => $2, y => $3 };
        } elsif ($line =~ /^(\w+) is between (\w+) and (\w+)$/) {
            push $input{$1}->@*, { type => 'between', a => $2, b => $3 };
        } elsif ($line =~ /^(\w+) is ([+-]\d+),([+-]\d+) from (\w+)$/) {
            push $input{$1}->@*, { type => 'from', dx => $2 + 0, dy => $3 + 0, from => $4 };
        } else {
            die "can't parse line: $line\n";
        }
    }
    return \%input;
}

sub resolve ($input, $cache, $pos) {
    return $cache->{$pos} if $cache->{$pos};
    my $p = $input->{$pos}[0];
    if ($p->{'type'} eq 'at') {
        $cache->{$pos} = { x => $p->{x}, y => $p->{y}};
    } elsif ($p->{'type'} eq 'between') {
        my $a = resolve($input, $cache, $p->{a});
        my $b = resolve($input, $cache, $p->{b});
        $cache->{$pos} = { x => ($a->{x} + $b->{x}) / 2, y => ($a->{y} + $b->{y}) / 2};
    } elsif ($p->{'type'} eq 'from') {
        my $f = resolve($input, $cache, $p->{from});
        $cache->{$pos} = { x => $f->{x} + $p->{dx}, y => $f->{y} + $p->{dy}};
    } else {
        die "unknown type: $p->{'type'}\n";
    }
    return $cache->{$pos};
}

sub part1 ($input) {
    my %cache;
    my $res = resolve($input, \%cache, 'SHOVEL');
    return join ',', $res->{x}, $res->{y};
}

sub part2 ($input) {
}

sub main ($file = 'input') {
    my $input = parse_input($file);
    say "Part 1: ", part1($input);
    say "Part 2: ", part2($input);
}

main(@ARGV) unless caller;

1;
