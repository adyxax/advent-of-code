#!/usr/bin/env perl
use v5.42;
use List::Util qw(sum0);

sub make_op ($tok) {
    if (my ($n) = $tok =~ /^(\d+)$/) { # plain value
        return sub ($v) { 0 + ($v . $n) };
    }
    if (my ($n) = $tok =~ /^\*(\d+)$/) { # multiply
        return sub ($v) { $v * $n };
    }
    if (my ($n) = $tok =~ /^\/(\d+)$/) { # divide
        return sub ($v) { int($v / $n) };
    }
    if (my ($from, $to) = $tok =~ /^(\d+)->(\d+)$/) { # replace
        return sub ($v) { 0 + ($v =~ s/\Q$from\E/$to/gr) };
    }
    if ($tok eq 'oct') {        # octal
        return sub ($v) { sprintf '%o', $v };
    }
    if ($tok eq 'bksp') {       # backspace
        return sub ($v) { length $v > 1 ? 0 + substr($v, 0, -1) : 0 };
    }
    die "unknown token: [$tok]\n";
}

sub parse_input ($filename) {
    open my $fh, '<', $filename or die "can't open $filename: $!\n";
    my $line = <$fh>;
    chomp $line;
    return map { make_op($_) } $line =~ /\[([^\]]+)\]/g;
}

sub part1 (@buttons) {
    my %numbers;
    for my $a (@buttons) {
        my $ra = $a->(0);
        for my $b (@buttons) {
            my $rb = $b->($ra);
            for my $c (@buttons) {
                my $rc = $c->($rb);
                $numbers{0 + $rc} = 1;
            }
        }
    }
    return sum0 keys %numbers;
}

sub part2 (@buttons) {
    my %seen  = (0 => 1);
    my @queue = (0);
    while (defined(my $v = shift @queue)) {
        for my $button (@buttons) {
            my $next = 0 + $button->($v);
            next if $next > 9999;   # more than four digits: button does nothing
            next if $seen{$next}++;
            push @queue, $next;
        }
    }
    return sum0 keys %seen;
}

sub main ($file = 'input') {
    my @buttons = parse_input($file);
    say "Part 1: ", part1(@buttons);
    say "Part 2: ", part2(@buttons);
}

main(@ARGV) unless caller;

1;
