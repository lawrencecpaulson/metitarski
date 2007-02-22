#!/usr/bin/perl -w
# Created by Joe Hurd, December 2002

use IO::Handle;
STDOUT->autoflush(1);

(scalar @ARGV == 0) or die "Usage: $0 <prover-results >omega-corpus\n";

$mintime  = 1.0;
$maxvars  = 20;
$eqn      = "";
$state    = "outside";
$fastest  = "---";
$slowest  = "---";
$problem  = "";
@problems = ();
$prob     = "unknown";
$probi    = "unknown";

while ($line = <STDIN>) {
    chomp $line;

    if ($state eq "outside") {
        if ($line =~ /^OMEGA: /) {
            $state = "inside";
            $eqns = 0;
            $vars = "unknown";
        }
        elsif ($line =~ /^Problem: ((\w|[\'\-\.])+)$/) {
            $prob = $1;
            $prob =~ s/\.tptp$//;
            $probi = 0;
        }
    }

    if ($state eq "inside") {
        if ($line eq "") {
            $problem =~ s/time = ([0-9.]+)/Problem $prob($probi), vars = $vars, eqns = $eqns, time = $1/
                or die;
            $time = $1;

            (0 < $eqns) or die;
            ($vars ne "unknown") or die;
            if ($mintime <= $time and $vars <= $maxvars) {
                ++$probi;
                $num = scalar @problems;
                if ($num == 0 or $slowest < $time) { $slowest = $time; }
                if ($num == 0 or $time < $fastest) { $fastest = $time; }
                push @problems, [$time, $problem];
            }

            $state = "outside";
            $problem = "";
        }
        else {
            $problem .= $line . "\n";

            if ($line =~ /^\[/ or $eqn ne "") {
                $eqn = $eqn . $line;
                if ($eqn =~ /\]$/) {
                    ++$eqns;
                    $vars = 1;
                    while ($eqn =~ s/\[(~?\d+), */\[/) { ++$vars; }
                    $eqn = "";
                }
            }
        }
    }
}

$num = scalar @problems;
print STDOUT
'# Corpus of linear arithmetic problems fed to the Omega library by the
# Metis first-order prover (to enforce term ordering constraints).
# Please contact joe.hurd@cl.cam.ac.uk for more details.
#
# Number of problems = ' . $num . ', slowest = ' . $slowest .
's, fastest = ' . $fastest . 's.
# Created at ' . `date '+%H:%M:%S on %A %d %B %Y.'`;

for $p (sort { $$b[0] <=> $$a[0]; } @problems) {
    print STDOUT ("\n" . $$p[1]);
}
