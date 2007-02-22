#!/usr/bin/perl -w

use IO::Handle;
use File::Basename;
STDOUT->autoflush(1);

$ME      = basename $0;
$TMPFILE = "/tmp/$ME.$$";

sub usage {
    $message = "$ME: " . $_[0] . "\n" .
'
Usage: ' . $ME . ' <summary-of-dirs >ttest-crosstable

The summary of dirs can be generated using the multiple.pl script.
';

    die $message;
}

sub plusminus {
    my ($file1, $file2) = @_;

    $program = "compare $file1 $file2 | head -1";
    $output = `$program`;
    ($? == 0) or die "$ME: couldn't run $program: $!\n";

    ($output =~ /^\+(\d+) =\d+\(\d+\)\/\d+ -(\d+) /)
        or die "$ME: couldn't extract plus/minus: $file1 vs $file2,\n  output was: '$output'.\n";

    return ($1, $2);
}

(scalar @ARGV == 0) or usage "help information";

$line = <STDIN>;
@source_dirs = split (' ', $line);
$NUM = scalar @source_dirs;

while ($line = <STDIN>) {
    chomp $line;
    if ($line eq "--") { $line = "--> marker"; }
    push @lines, $line;
}

unshift (@lines, "--> header");

foreach $line1 (@lines) {
    @files1 = split (/ /, $line1);
    shift @files1;
    $prover1 = shift @files1;
    if ($prover1 eq "marker") { print STDOUT "--\n"; next; }
    if ($prover1 ne "header") { $number1 = pop @files1; }

    foreach $line2 (@lines) {
        @files2 = split (/ /, $line2);
        shift @files2;
        $prover2 = shift @files2;
        pop @files2;

        if ($prover1 eq "header") {
            if ($prover2 eq "header") { print STDOUT "| "; }
            elsif ($prover2 eq "marker") { print STDOUT "|"; }
            else { print STDOUT " $prover2"; }
            next;
        }

        if ($prover2 eq "marker") { next; }

        if ($prover2 eq "header") { print STDOUT "$prover1"; next; }

        if ($prover1 eq $prover2) { print STDOUT " **"; next; }

#        print STDOUT "Comparing $prover1 and $prover2: ";

        @cfiles = ();
        for ($i = 0; $i < $NUM; ++$i) {
            push (@cfiles, $i)
                unless ($files1[$i] =~ /--/ or $files2[$i] =~ /--/);
        }

        if (scalar(@cfiles) <= 3) {
            print STDOUT (" ?" . scalar(@cfiles));
            next;
        }

        (system ("echo " . scalar(@cfiles) . " >$TMPFILE") == 0)
            or die "$ME: couldn't write num to $TMPFILE: $!\n";

        my ($tot_plus, $tot_minus) = (0, 0);
        foreach $cfile (@cfiles) {
            $file1 =
                "$source_dirs[$cfile]/$prover1" .
                (($files1[$cfile] eq "gzip") ? ".gz" : "");
            $file2 =
                "$source_dirs[$cfile]/$prover2" .
                (($files2[$cfile] eq "gzip") ? ".gz" : "");

            my ($plus, $minus) = plusminus ($file1, $file2);

            (system ("echo $plus >>$TMPFILE") == 0)
                or die "$ME: couldn't write plus to $TMPFILE: $!\n";
       
            (system ("echo $minus >>$TMPFILE") == 0)
                or die "$ME: couldn't write minus to to $TMPFILE: $!\n";

            $tot_plus += $plus;
            $tot_minus += $minus;
        }

        my $program = "ttest $TMPFILE | grep '^Confidence in\\\|^One tailed'";
        my @output = `$program`;
        ($? == 0) or die "$ME: couldn't run '$program': $!\n";
        
        if ($output[0] =~ /distr 2 being greater/) {
            $output[1] =~ /^One tailed test: ([0-9\.]+)%/
                or die "$ME: couldn't extract confidence.\n";
#            $conf = 100.0 - $1;
            $conf = $1;
            printf STDOUT " %.1f%%", $conf;
        }
        else {
            print STDOUT " --";
        }
        print STDOUT "(+$tot_minus/-$tot_plus)";

        unlink $TMPFILE or die "$ME: couldn't delete $TMPFILE: $!\n";

#        print STDOUT (" " . scalar(@cfiles));

#        print STDOUT (scalar(@cfiles) . " files in common.");

#        print STDOUT "\n";
    }

    if ($prover1 eq "header") { print STDOUT " total|\n"; }
    else { print STDOUT " $number1\n"; }
}
