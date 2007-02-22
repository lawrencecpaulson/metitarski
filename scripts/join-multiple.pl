#!/usr/bin/perl

use IO::Handle;
use File::Basename;
STDOUT->autoflush(1);

$ME = basename $0;

sub usage {
    $message = "$ME: " . $_[0] . "\n" .
'
Usage: ' . $ME . ' dest_dir <summary-of-dirs

For each result filename in the source_dirs (such as m-7), this joins
together the files

  source_dir1/m-7 source_dir2/m-7.gz ... source_dirN/m-7

and puts the result file in dest_dir/m-7.gz

The summary of dirs can be generated using the multiple.pl script.
';

    die $message;
}

(0 < scalar @ARGV) or usage "too few arguments";
(scalar @ARGV < 2) or usage "too many arguments";

$dest_dir = $ARGV[0];
$line = <STDIN>; chomp $line; @source_dirs = split (/ /, $line);
$NUM = scalar @source_dirs;

die "$ME: bad destination directory: $dest_dir\n" unless (-d $dest_dir);

while ($line = <STDIN>) {
    chomp $line;

    if ($line eq "--") { next; }

    @stats = split (/ /, $line);
    $padding = shift @stats;
    $prover = shift @stats;
    pop @stats;

    print STDOUT "$padding $prover ";

    (scalar @stats == $NUM) or die "$ME: wrong number of status items.\n";

    $command = "(:";
    for ($i = 0; $i < $NUM; ++$i) {
        my $stat       = $stats[$i];
        my $source_dir = $source_dirs[$i];

        if ($stat =~ /--/) {
            print STDOUT ".";
        }
        elsif ($stat =~ /gzip/) {
            $command = $command . "; zcat $source_dir/$prover.gz";
            print STDOUT "=";
        }
        elsif ($stat =~ /text/) {
            $command = $command . "; cat $source_dir/$prover";
            print STDOUT "-";
        }
        else {
            die "$ME: weird status '$stat'.\n";
        }
    }
    print STDOUT "\n";

    $command = $command . ") | gzip -c >$dest_dir/$prover.gz";

#    print STDOUT "$command\n";

    (system ($command) == 0)
        or die "$ME: couldn't join files of type $prover: $!\n";
}
