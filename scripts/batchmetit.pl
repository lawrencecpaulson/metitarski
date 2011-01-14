#!/usr/bin/perl -w
use strict;
use Getopt::Long;

my $timelim=60;  #processor time limit
my $maxthreads = 2;
my $testing = 0; 
GetOptions ('time=i' => \$timelim, 'threads=i' => \$maxthreads, 'testing' => \$testing)
  or die "usage: [--time=i] [--threads=i] [--testing]\n";

my $count = 0; 

foreach my $max_splits (1500,3000) {
  foreach my $atom_weight (0,400,2500) {
    my $cmd = "runmetit.pl --time $timelim --threa $maxthreads --options \"--cases $max_splits+$atom_weight\"";
    print "$cmd\n";
    system $cmd unless $testing;
  }
}
