#!/usr/bin/perl

sub usage {
    $message =
'Usage: tptp-problems.pl TPTP-problem-path >unsatisfiable-problems
Lists the unsatisfiable problems in the given TPTP problem path.
';
    die $message;
}

sub read_status {
    my ($file) = @_;

    open (INPUTFILE, $file);

    while ($line = <INPUTFILE>) {
        if ($line =~ /^% *Status *: *([A-Za-z]*)/) {
            close INPUTFILE;
            return $1;
        }
    }

    die "tptp-problems.pl: couldn't read status of problem file $file\n";
}

(scalar(@ARGV) == 1) or usage;

open (INPUTFILES, "find $ARGV[0] -type f -name \"*.tptp\" |")
    or die "tptp-problems.pl: couldn't find from path $ARGV[0]: $!\n";

while ($file = <INPUTFILES>) {
    chomp($file);

    $status = read_status $file;

    if ($status eq "unsatisfiable") {
        print STDOUT "$file\n";
    }
    elsif ($status eq "satisfiable" or $status eq "unknown" or
           $status eq "open" or $status eq "theorem") {
    }
    else {
        die "tptp-problems.pl: $file has weird status: '$status'\n";
    }
}

close INPUTFILES;
