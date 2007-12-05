#!/usr/bin/perl -w
#Inputs:  1. A directory of problems in TPTP format (given by --indir <dir>)
#         2. The name of the output directory (given by --outdir <dir>)
#         3. Axiom files on the standard input (possibly more than one)
#Action: copy problems from indir to outdir, appending the axioms to each.

use strict;
use Getopt::Long;

my ($indir, $outdir);
my $replace = 0;

my $command = "addaxioms.pl @ARGV";

GetOptions ('indir=s' => \$indir, 'outdir=s' => \$outdir, 'replace' => \$replace) 
 and defined ($indir) and defined ($outdir)
 or die "usage: --indir <dir> --outdir <dir> --replace <axiom-file>\n";

unless (-d $indir) { die "invalid input directory $indir\n" }
unless (defined ($outdir)) { die "must specify the output directory, using --out <dir>\n" }
if ($indir eq $outdir) { die "the input and output directories must be different\n" }

my @axioms = ();

foreach my $axfile (@ARGV) {
  print "Reading axiom file $axfile\n";
  open AXFILE, "$axfile" or die "unable to open the input file $axfile: $!";
  @axioms = (@axioms,"%%%%AXIOMS FROM $axfile\n",<AXFILE>, "\n");   
  close AXFILE;
}

opendir INDIR, $indir or die "unable to open the directory $indir: $!";

mkdir "$outdir", 0755 or $replace or die "Can't make directory $outdir: $!\n";

foreach my $file (readdir INDIR) {
  my $filepath = "$indir/$file";
  next unless (-f $filepath and ($file =~ /\.p/ or $file =~ /\.tptp/));
  next if (substr($file,0,1) eq ".");
  print "Processing problem file $filepath\n";
  open INFILE, "$filepath" or die "unable to open the input file $filepath: $!";
  open OUTFILE, ">$outdir/$file";
  foreach (<INFILE>) {
    last if /%%%%AXIOMS/;  #removes any existing axioms added by this script
    print OUTFILE;
  }
  close INFILE;
  print OUTFILE "\n", @axioms;
  close OUTFILE;
}

open OUTFILE, ">$outdir/COMMAND.txt";
print OUTFILE $command, "\n";
close OUTFILE;
