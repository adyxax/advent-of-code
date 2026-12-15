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

# Treat every fact as a linear equation on positions (coefficients for x and y):
#   S at x,y           =>   N         = (x, y)
#   S between A and B  =>  2N - A - B = 0
#   S is +d from P     =>   N - P     = d
# The system is then solved with Gaussian elimination.
sub solve ($input, $target) {
    my @eqs;
    for my ($name, $facts) ($input->%*) {
        for my $f ($facts->@*) {
            my (%c, @rhs);  # (coefficients, right hand side)
            if ($f->{type} eq 'at') {
                %c = ($name => 1);
                @rhs = ($f->{x}, $f->{y});
            } elsif ($f->{type} eq 'between') {
                %c = ($name => 2);
                $c{$f->{a}} = -1;
                $c{$f->{b}} = -1;
                @rhs = (0, 0);
            } elsif ($f->{type} eq 'from') {
                %c = ($name => 1);
                $c{$f->{from}} = -1;
                @rhs = ($f->{dx}, $f->{dy});
            }
            push @eqs, { c => { map { $_ => $c{$_} } keys %c },
                         x => $rhs[0], y => $rhs[1] };
        }
    }

    # $e -= $k * $p
    my $sub = sub ($e, $k, $p) {
        $e->{c}{$_} = ($e->{c}{$_} // 0) - $k * $p->{c}{$_} for keys $p->{c}->%*;
        $e->{x} -= $k * $p->{x};
        $e->{y} -= $k * $p->{y};
        delete $e->{c}->@{ grep { $e->{c}{$_} eq 0 } keys $e->{c}->%* };
    };

    my %pivot;
    for my $e (@eqs) {
        # remove every existing pivot variable from the new equation
        for my $v (keys $e->{c}->%*) {
            $sub->($e, $e->{c}{$v}, $pivot{$v}) if $pivot{$v} && exists $e->{c}{$v};
        }
        # if there are no coefficient left
        if (!keys $e->{c}->%*) {
            die "inconsistent facts\n" unless $e->{x} eq 0 && $e->{y} eq 0;
            next;    # redundant equation 0 == 0
        }
        # choose a variable and scale the row so that its coefficient is 1
        my ($v) = sort keys $e->{c}->%*;
        my $k = $e->{c}{$v};
        $_ /= $k for values $e->{c}->%*, $e->{x}, $e->{y};
        # remove that variable from every older pivot row
        for my $p (values %pivot) {
            $sub->($p, $p->{c}{$v}, $e) if exists $p->{c}{$v};
        }
        $pivot{$v} = $e;
    }
    return $pivot{$target};
}

sub part2 ($input) {
    my $res = solve($input, 'X') // die "X is not determined by the facts\n";
    return join ',', $res->{x}, $res->{y};
}

sub main ($file = 'input') {
    my $input = parse_input($file);
    say "Part 1: ", part1($input);
    say "Part 2: ", part2($input);
}

main(@ARGV) unless caller;

1;
