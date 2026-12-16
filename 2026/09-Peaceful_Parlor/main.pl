#!/usr/bin/env perl
use v5.42;

use constant { UP => 0, RIGHT => 1, DOWN => 2, LEFT => 3 };
my @DR = (-1, 0, 1, 0);  # row change, indexed by direction
my @DC = (0, 1, 0, -1);  # column change, indexed by direction
my %SHAPES = (
    '|' => [UP, DOWN],
    '-' => [RIGHT, LEFT],
    'F' => [RIGHT, DOWN],
    '7' => [DOWN, LEFT],
    'L' => [UP, RIGHT],
    'J' => [UP, LEFT],
);
my %COST = ('|' => 2, '-' => 3, 'F' => 5, '7' => 7, 'L' => 11, 'J' => 13);
# Bitmasks of the directions each shape connects to. It allows to answer "does
# shape $s connect in direction $k?" using a bit test: $MASK{$s} & (1 << $k).
my %MASK = map { my $m = 0; $m |= 1 << $_ for $SHAPES{$_}->@*; ($_ => $m) } keys %SHAPES;

sub parse_input ($filename) {
    open my $fh, '<', $filename or die "can't open $filename: $!\n";
    my @grid;
    while (my $line = <$fh>) {
        chomp $line;
        next unless length $line;
        push @grid, [split //, $line];
    }
    return \@grid;
}

sub solve ($grid) {
    my $H = @$grid;          # height of the grid
    my $W = $grid->[0]->@*;  # width of the grid
    # have each `.` cell hold a set of candidate shapes
    my @wip;
    for my $r (0 .. $H - 1) {
        for my $c (0 .. $W - 1) {
            my $t = $grid->[$r][$c];
            if ($t eq '#') {
                $wip[$r][$c] = undef;
            } elsif ($t eq '.') {
                $wip[$r][$c] = [keys %SHAPES];
            } else {
                $wip[$r][$c] = [$t];
            }
        }
    }
    # Repeat until nothing changes
    my $changed = 1;
    while ($changed) {
        $changed = 0;
        for my $r (0 .. $H - 1) {
            for my $c (0 .. $W - 1) {
                my $d = $wip[$r][$c] or next;
                next if @$d <= 1;
                # for each direction, which edge states can the neighbour support?
                my (@can_on, @can_off);
                for my $k (UP .. LEFT) {
                    my ($nr, $nc) = ($r + $DR[$k], $c + $DC[$k]);
                    my $nd = ($nr >= 0 && $nr < $H && $nc >= 0 && $nc < $W) ? $wip[$nr][$nc] : undef;
                    if (!$nd) { ($can_on[$k], $can_off[$k]) = (0, 1); next }  # simply incompatible?
                    my $back = 1 << (($k + 2) % 4);  # compute the opposite direction
                    for my $s (@$nd) {  # check compatibility
                        if ($MASK{$s} & $back) { $can_on[$k] = 1 } else { $can_off[$k] = 1 }
                    }
                }
                # filter out the incompatible shapes
                my @keep = grep {
                    my $m = $MASK{$_};
                    my $ok = 1;
                    for my $k (UP .. LEFT) {
                        if   ($m & (1 << $k)) { $ok = 0 unless $can_on[$k] }
                        else                  { $ok = 0 unless $can_off[$k] }
                    }
                    $ok;
                } @$d;
                # register the eventual change
                if (@keep != @$d) { $wip[$r][$c] = \@keep; $changed = 1 }
            }
        }
    }
    return \@wip;
}

sub part1 ($input) {
    my $dom = solve($input);
    my $total = 0;
    for my $r (0 .. $#$dom) {
        for my $c (0 .. $dom->[$r]->$#*) {
            my $d = $dom->[$r][$c] or next;
            next unless @$d == 1;
            $total += $COST{$d->[0]} * (1 + $r + 1000 * $c);
        }
    }
    return $total;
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
