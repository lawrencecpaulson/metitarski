#!/usr/bin/perl -w
#Runs Metis+RCF on a list of files.
#Example:
# env OPTS="--time 10" runrcf.pl [-t seconds] *.p

use strict;
use Getopt::Long;

$SIG{'HUP'} = 'IGNORE';

my $timelim=60;  #processor time limit
my $stdout = 0;
GetOptions ('time=i' => \$timelim, 'stdout' => \$stdout)
  or die "usage: [--time=i] [--stdout] <files>\n";

my $options=$ENV{'OPTS'};

if (not(defined($options)))
   {$options=" --time $timelim"};

my $current_date = localtime;
my ($sec,$min,$hour,$mday,$mon,$year) = localtime; 
my $yyyymmdd = sprintf "%4d-%02d-%02d", $year+1900, $mon+1, $mday;

unless ($stdout) {
  open LOGFILE, ">STATUS-RCF-$yyyymmdd-$timelim.log" or die "can't open the log file: $!";
  select LOGFILE;
}

chomp (my $version=`metisrcf -v`);
print "$version called on $current_date with options $options\n";

my $nproblems=0;  #total number of problems
my $nproved=0;    #number proved
my $starttime = time;

@ARGV = glob "*.tptp" if (@ARGV == 0); #no filenames given?  Default is all .tptp files
@ARGV = sort {lc $a cmp lc $b} @ARGV;  #ignore case

open STDERR, ">/dev/null";  #suppress standard error!

foreach my $file (@ARGV) {
  my @prooflines = `ulimit -t $timelim; metisrcf $file`;
  my ($probname)=split(/\./, $file);   #problem name is filename minus extension
  my $outcome = "timed out";  my $cputime;
  foreach (@prooflines) {
      print $_;
      $outcome = "proved" if (/Theorem/);
      $outcome = "*satisfiable*" if (/CounterSatisfiable/);
      $outcome = "proved" if (/status Theorem/ || /status Unsatisfiable/);
      $outcome = "*satisfiable*" if (/status CounterSatisfiable/ || /status Satisfiable/);
      $cputime = "$1" if (/User:\s+([0-9:.]+)/);
  }
  print $probname, "; ", $outcome;
  printf ";%6.1f seconds", $cputime if ($outcome eq "proved");
  print "\n";
  $nproblems++;
  $nproved++ if ($outcome eq "proved")
}

printf "Proved %g problems out of %g or %2.0f percent\n", 
  $nproved, $nproblems, 100 * $nproved / $nproblems;

($sec,$min,$hour) = gmtime(time - $starttime);

printf "Elapsed time %d:%02d:%02d\n", $hour, $min, $sec;
