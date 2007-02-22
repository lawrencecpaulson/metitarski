#!/usr/bin/perl -w
# Created by Joe Hurd, November 2002

use IO::Handle;
use File::Basename;
STDOUT->autoflush(1);

$ME = basename $0;

sub usage {
    $message = "$ME: " . $_[0] . "\n" .
'
Usage: ' . $ME . ' [-t] graph.ps results-table...

  --title TITLE               Set the title
  -t, --maxtime MAX           Manually set the maximum time
  --                          No more options
  --?, -h, --help             Display this help and exit

Graphs the cumulative number of problems solved against the time taken.

The result tables can be generated using the report script.
';

    die $message;
}

sub make_points {
    (scalar @_ == 2) or die;
    my ($report, $data) = @_;
    my ($i, $curr, $freq, $time, $line, $name, $probs);

    $name = basename $report;
    @times = ();
    $probs = 0;
    open INPUT, $report or die "couldn't open results-table $report: $!\n";
    while ($line = <INPUT>) {
        chomp $line;
        if ($line =~ /^\# name: (.*)$/) { $name = $1; }
        next if ($line =~ /^\#/);
        $line =~ /^[^ ]+ [^ ]+ [^ ]+ ([^ ]+) ([^ ]+)$/
            or die "weird result line: $line\n";
        push @times, $2 if ($1 eq "yes");
        ++$probs;
    }
    close INPUT;

    @times = sort { $a <=> $b; } @times;

#    print STDOUT ("times = " . (join " ", @times) . "\n");

    open OUTPUT, ">$data"
        or die "couldn't open datafile $data for writing: $!\n";
    $curr = 0;
    $freq = 0;
    print OUTPUT "0 0\n";
    for ($i = 0; $i < scalar @times; ++$i) {
        ++$freq;
        $time = 0.005 + $times[$i];
        if ($curr + 0.0025 < $time) {
            print OUTPUT "$freq $curr\n";
            $curr = $time;
        }
    }
    close OUTPUT;

    return ($name, $freq, $probs);
}

@options = ();
$title = "";
$maxtime = 0;

while (0 < scalar @ARGV and $ARGV[0] =~ /^-./) {
    if ($ARGV[0] eq "-t" or $ARGV[0] eq "--maxtime") {
        push @options, shift @ARGV;

        (0 < scalar @ARGV) or
            usage "last argument a -t (or --maxtime) option";
        $maxtime = $ARGV[0];
        push @options, shift @ARGV;
    }
    elsif ($ARGV[0] eq "--title") {
        push @options, shift @ARGV;
        (0 < scalar @ARGV) or usage "last argument a --title option";
        $title = $ARGV[0];
        push @options, shift @ARGV;
    }
    elsif ($ARGV[0] eq "--") {
        push @options, shift @ARGV;
        last;
    }
    elsif ($ARGV[0] eq "-?" or $ARGV[0] eq "-h" or $ARGV[0] eq "--help") {
        usage "help information:";
    }
    else {
        usage "unrecognized argument: $ARGV[0]";
    }
}

(2 <= scalar @ARGV) or usage "too few arguments";

$output = shift @ARGV;
($output =~ /\.ps$/) or usage "$0: $output not a .ps file.";

$problems = 0;
@graphs = ();
for ($i = 0; 0 < scalar @ARGV; ++$i) {
    my $report = shift @ARGV;
    my $tmpfile = "/tmp/graph.$i.$$";
    my ($name, $solved, $probs) = make_points $report, $tmpfile;
    if ($probs > $problems) { $problems = $probs; }
    push @graphs, [$solved, $name, $tmpfile];
}

@graphs = sort { ${$b}[0] <=> ${$a}[0] } @graphs;

my $plotting = '
set terminal postscript portrait mono
set size 1.5,0.75
set key top left Right nobox
set grid
set xlabel "Number of proofs found"
set ylabel "CPU time in seconds" ' .
"\nset xrange [0:$problems]" .
(($maxtime == 0) ? "" : "\nset yrange [0:$maxtime]") .
(($title eq "") ? "" : "\nset title \"$title\"") . '
plot ';

for ($i = 0; $i < scalar @graphs; ++$i) {
    my $name = ${$graphs[$i]}[1];
    my $tmpfile = ${$graphs[$i]}[2];
    $plotting .= ", " unless ($i == 0);
    $plotting .= "\"$tmpfile\" title \"$name\" with linespoints";
}

my $command = "echo '$plotting' | gnuplot >$output";

#print STDOUT "$command\n";

(system ($command) == 0) or die;

for ($i = 0; $i < scalar @graphs; ++$i) {
    my $tmpfile = ${$graphs[$i]}[2];
    unlink $tmpfile or die "$0: couldn't unlink tmpfile $tmpfile: $!\n";
}

