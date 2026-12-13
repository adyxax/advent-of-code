#!/usr/bin/env perl
use v5.42;

sub parse_input ($filename) {
    open my $fh, '<', $filename or die "can't open $filename: $!\n";
    my %graph;
    while (my $line = <$fh>) {
        chomp $line;
        next unless $line;
        my ($id, $rest) = split /-/, $line;
        for my $other (split /,/, $rest) {
            $graph{$id}{$other} = 1;
            $graph{$other}{$id} = 1;
        }
    }
    return \%graph;
}

sub bfs ($graph, $start) {
    my %dist = ($start => 0);
    my @queue = ($start);
    while (defined(my $node = shift @queue)) {
        for my $next (keys $graph->{$node}->%*) {
            next if exists $dist{$next};
            $dist{$next} = $dist{$node} + 1;
            push @queue, $next;
        }
    }
    return \%dist;
}

sub part1 ($graph) {
    # corners are the only lights with exactly two connections
    my @corners = grep { keys $graph->{$_}->%* == 2 } keys %$graph;
    my @dists = map { bfs($graph, $_) } @corners;
    # the middle light is equidistant from all four corners
    for my $node (keys %$graph) {
        my $d = $dists[0]{$node};
        return $node unless grep { $_->{$node} != $d } @dists;
    }
    return;
}

my %ANCHORS = (1 => [47, 30], 2 => [29, 59], 3 => [56, 35]);

# The 8 rotations/reflections of the plane, as 2x2 matrices.
my @ORIENTATIONS = (
    [1, 0, 0, 1], [0, -1, 1, 0], [-1, 0, 0, -1], [0, 1, -1, 0],
    [-1, 0, 0, 1], [0, 1, 1, 0], [1, 0, 0, -1], [0, -1, -1, 0],
);

sub part2 ($graph, $anchors = \%ANCHORS, $target = 2026) {
    # First we assign local grid coordinates: one corner at (0,0), two adjacent
    # corners along the axes. Distances to those three corners pin down x and y.
    my @corners = grep { keys $graph->{$_}->%* == 2 } keys %$graph;
    # the first corner is arbitrarily placed as (0,0), and we compute the
    # distances to it
    my $d0 = bfs($graph, $corners[0]);
    # we take the distances to the other three corners and sort by distance to
    # the origin. The two closest are used to form the axis as (w,0) and (0,h).
    my ($ca, $cb) = sort { $d0->{$a} <=> $d0->{$b} } @corners[1 .. 3];
    my ($w, $h) = ($d0->{$ca}, $d0->{$cb});
    # we compute the distances to these two reference coordinates
    my ($da, $db) = (bfs($graph, $ca), bfs($graph, $cb));
    my %pos;
    # and use this to compute the coordinates of all the lamps on this grid
    for my $n (keys %$graph) {
        $pos{$n} = [($d0->{$n} - $da->{$n} + $w) / 2, ($d0->{$n} - $db->{$n} + $h) / 2];
    }
    for my $m (@ORIENTATIONS) {
        # for each orientation, we compute the transformation function
        my $f = sub ($p) { [$m->[0] * $p->[0] + $m->[1] * $p->[1], $m->[2] * $p->[0] + $m->[3] * $p->[1]] };
        # translation is fixed by light 1
        my $p1 = $f->($pos{1});
        my @t  = ($anchors->{1}[0] - $p1->[0], $anchors->{1}[1] - $p1->[1]);
        # then we check if the other anchors match
        my $ok = 1;
        for my $id (keys %$anchors) {
            my $p = $f->($pos{$id});
            $ok = 0 if $p->[0] + $t[0] != $anchors->{$id}[0] || $p->[1] + $t[1] != $anchors->{$id}[1];
        }
        next unless $ok;
        # when all three anchors match we have the right orientation and just
        # need to transform the target's coordinate, then translate them.
        my $p = $f->($pos{$target});
        return join ',', $p->[0] + $t[0], $p->[1] + $t[1];
    }
    return;
}

sub main ($file = 'input') {
    my $graph = parse_input($file);
    say "Part 1: ", part1($graph);
    say "Part 2: ", part2($graph);
}

main(@ARGV) unless caller;

1;
