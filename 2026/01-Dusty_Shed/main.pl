#!/usr/bin/env perl
use v5.44;
use experimental 'class';
use List::Util qw(head product tail);

use constant EXPECTED_1 => 186276;
use constant EXPECTED_2 => 193050;

class Entry {
    field $id :param :reader;
    field $count :reader = 1;
    method increment { $count++; return $self }
}

sub parse_input ($filename) {
    open my $fh, '<', $filename or die "can't open $filename: $!\n";
    my @ids;
    while (my $line = <$fh>) {
        $line = trim($line);
        next if $line eq '';
        die "$filename:$.: not a number: '$line'\n" unless $line =~ /^\d+\z/;
        push @ids, $line;
    }

    my @entries;
    for my $id (sort { $a <=> $b } @ids) {
        if (@entries && $entries[-1]->id == $id) {
            $entries[-1]->increment;
        } else {
            push @entries, Entry->new(id => $id);
        }
    }
    my @sorted = sort { $a->count <=> $b->count } @entries;
    return @sorted;
}

sub product_of_ids (@entries) {
    return product(map { $_->id } @entries);
}

sub compute1 (@entries) {
    product_of_ids(tail 3, @entries);
}

sub compute2 (@entries) {
    product_of_ids(head 3, @entries);
}

my @example = parse_input('example');
my $c1 = compute1(@example);
die "example1 failed with $c1, expected ${\ EXPECTED_1}" unless $c1 == EXPECTED_1;
my $c2 = compute2(@example);
die "example2 failed with $c2, expected ${\ EXPECTED_2}" unless $c2 == EXPECTED_2;
my @input = parse_input('input');
say 'first: ' . compute1(@input);
say 'second: ' . compute2(@input);
