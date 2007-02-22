#!/usr/bin/perl -w
# Created by Joe Hurd, November 2002

use File::Basename;

(2 <= scalar @ARGV) or die "Usage: $0 graph.ps raw-results-file...\n";

$output = shift @ARGV;

$command = "graph.pl $output";

@tmpfiles = ();
for ($i = 0; $i < scalar @ARGV; ++$i) {
    my $file = $ARGV[$i];
    my $name = basename $file;
    $name =~ s/\.[^\.]+$//;
    my $tmpfile = "/tmp/raw-graph.$i.$$";
    my $reader = ($file =~ /\.gz$/) ? "zcat" : "cat";
    my $read = "(echo '# name: $name' ; ($reader $file | report)) >$tmpfile";
    (system ($read) == 0) or die "$0: couldn't execute $read: $!\n";
    push @tmpfiles, $tmpfile;
    $command .= " $tmpfile";
}

(system ($command) == 0) or die "$0: couldn't execute $command: $!\n";

for $tmpfile (@tmpfiles) {
    unlink $tmpfile or die "$0: couldn't unlink tmpfile $tmpfile: $!\n";
}
