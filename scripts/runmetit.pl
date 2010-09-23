#!/usr/bin/perl -w
#Runs MetiTarski on a list of files.
#Example:
# env OPTS="--time 10" runmetit.pl [-t seconds] *.p

use strict;
use English;
use Getopt::Long;

$SIG{'HUP'} = 'IGNORE';

my $timelim=60;  #processor time limit
my $stdout = 0;
my $verbose = 0;
my $tstp = 0;
my $proofs = 0;
my $qlimit = 0;
my $maxweight = 0;
my $decimals=1;   #number of decimal places for runtimes
my ($suffix, $tptp);
GetOptions ('time=i' => \$timelim, 'decimals=i' => \$decimals, 'tptp=s' => \$tptp, 
            'qlimit=i' => \$qlimit, 'maxweight=i' => \$maxweight, 
            'stdout' => \$stdout, 'tstp' => \$tstp, 'proofs' => \$proofs, 
            'verbose=i' => \$verbose, 'suffix=s' => \$suffix)
  or die "usage: [--time=i] [--decimals=i] [--tptp=s] [--maxweight=i] [--stdout] [--tstp] [--proofs] [--verbose=i] [--suffix=s] <files>\n";

my $options=$ENV{'OPTS'};

if (not(defined($options)))
   {$options=" --time $timelim"};

my $current_date = localtime;
my ($sec,$min,$hour,$mday,$mon,$year) = localtime; 
my $yyyymmdd = sprintf "%4d-%02d-%02d", $year+1900, $mon+1, $mday;

my $switches = " --verbose $verbose";
$switches .= $tstp == 1 ? " --tstp" : "";
$switches .= $tstp + $proofs >= 1 ? " --show proof" : "";
$switches .= $qlimit == 0 ? "" : " --qlimit $qlimit";

if (defined($tptp)) {
  unless (-d $tptp) { die "Invalid TPTP directory $tptp\n" }
  $switches .= " --tptp $tptp";
};   

$switches .= " --maxweight $maxweight" if ($maxweight);

@ARGV = glob "*.tptp" if (@ARGV == 0); #no filenames given?  Default is all .tptp files
@ARGV = sort {lc $a cmp lc $b} @ARGV;  #ignore case

my $logfilename = "STATUS-Metit-$yyyymmdd-$timelim";
if (defined($suffix)) {
  $logfilename .= "-$suffix.log"
} else {
  $logfilename .= ".log"
};   

unless ($stdout) {
  open LOGFILE, ">$logfilename" or die "can't open the log file: $!";
  select LOGFILE;
}

#Create a separate copy of the executable, allowing this run to proceed undisturbed
chomp (my $metitpath=`which metit`);
my $metit="/tmp/metit$$";
system "/bin/cp", $metitpath, $metit;

chomp (my $hostname=`hostname -s`);
chomp (my $version=`$metit -v`);
print "$version run on host $hostname ($current_date) with $options $switches\n";
print "Session ", $suffix, "\n" if (defined($suffix));

my $nproblems=0;  #total number of problems
my $nproved=0;    #number proved
my $proofpresent=0;
my $cputime_fmt = ";%7.$decimals" . "f seconds";
my $maxweightUsed=0;
my $maxTime=0;
my $totalTime=0;

foreach my $file (@ARGV) {
  my (@pathcomps)=split(/\//, $file);   #components of pathname: last is filename
  my ($probname)=split(/\./, $pathcomps[-1]);   #problem name is filename minus extension
  my $outcome = "timed out";  my $cputime;  my $qepcadtime;
  open Metit, "ulimit -S -t $timelim; $metit $switches $file |" or die "unable to launch metit: $!";
  while (<Metit>) {
      print if ($verbose || /ERROR/);
      $outcome = "proved" if (/status Theorem/ || /status Unsatisfiable/);
      $outcome = "gave up" if (/status GaveUp/);
      $outcome = "*satisfiable*" if (/status CounterSatisfiable/ || /status Satisfiable/);
      $cputime = "$1" if (/Processor time:\s+([0-9:.]+)/);
      $qepcadtime = "$1" if (/\s+([0-9:.]+) \(QEPCAD\)/);
      $maxweightUsed = $1 if (/Maximum weight in proof search:\s+([0-9:.]+)/ and $1 > $maxweightUsed);
      if (/SZS output start CNFRefutation/) {
        $proofpresent=1;
        open TSTP, ">$probname.tstp" or die "can't open the proof output file: $!";
      }
      print TSTP "% " if (/SZS output/);   #Status lines must be commented out
      print TSTP if ($proofpresent);
      if (/SZS output end CNFRefutation/) {
        $proofpresent=0;
        close TSTP;
      }
  }
  close Metit;
  print $probname, "; ", $outcome;
  printf $cputime_fmt, $cputime if ($outcome eq "proved");
  printf "$cputime_fmt (QEPCAD)", $qepcadtime if (defined $cputime and $qepcadtime > 1 + $cputime/2);
  print "\n";
  $nproblems++;
  if ($outcome eq "proved") {
    $nproved++;
    $totalTime+=$cputime;
    $maxTime = $cputime if (defined $cputime and $cputime > $maxTime);
  }
}

print "Maximum weight in proof search: $maxweightUsed\n";
printf "Total cputime (for proofs): %7.1f\n", $totalTime;
printf "Maximum cputime: %7.1f\n", $maxTime;

printf "Proved %g problems out of %g or %2.0f percent\n", 
  $nproved, $nproblems, 100 * $nproved / $nproblems;

$sec = time - $BASETIME;
use integer;
$min  = $sec / 60;  $sec = $sec % 60;
$hour = $min / 60;  $min   = $min   % 60;
my $day  = $hour / 24; $hour  = $hour  % 24;

print "Elapsed time";
printf " %d days", $day if ($day > 0);
printf " %d:%02d:%02d\n", $hour, $min, $sec;
system "/bin/rm", $metit;

unless ($stdout) {
  system "/bin/chmod", "444", $logfilename;
}
