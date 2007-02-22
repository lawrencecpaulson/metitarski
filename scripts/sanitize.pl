#!/usr/bin/perl

use IO::Handle;

STDOUT->autoflush(1);

$state = "outside";

while ($line = <STDIN>) {
    if ($line =~ /^start-of-results$/) {
        $state = "inside";
    }
    elsif ($line =~ /^end-of-results$/) {
        $state = "outside";
    }
    elsif ($state eq "inside") {
        ($line =~ s/^- //);
        print STDOUT $line;
    }
}

if ($state eq "inside") {
    print STDERR "$0: warning: EOF inside result block\n";
}
