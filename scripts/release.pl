#!/usr/bin/perl -w

use IO::Handle;
STDOUT->autoflush(1);

sub usage { die "Usage: $0 {pre|post} file ..."; }

sub pre {
    (scalar @_ == 1) or die;
    my ($line) = @_;

    if ($line =~ /Metis .* \([last ]*release \d+\)/) {
        $line =~ s/\(.*release \d+\)/\(release $DATESTAMP\)/ or die;
    }

    return $line;
}

sub post {
    (scalar @_ == 1) or die;
    my ($line) = @_;

    if ($line =~ /^val version_string =/) {
        $line =~ s/\(release /\(last release / or die;
    }

    return $line;
}

sub munge {
    (scalar @_ == 1) or die;
    my ($file) = @_;

    print STDOUT "$file --> $TEMPFILE";
    (system ("cp $file $TEMPFILE") == 0) or die "\n$0: copy failed: $!\n";

    open (INPUT, "$TEMPFILE");
    open (OUTPUT, ">$file");
    while ($line = <INPUT>) {
        chomp $line;
        $line = &{$expand} ($line);
        print OUTPUT "$line\n";
    }
    close INPUT;
    close OUTPUT;

    print STDOUT " ==> $file\n";
}

$DATESTAMP = `date '+%Y%m%d'`; chomp $DATESTAMP;
$TEMPFILE = "/tmp/release.$$";

(0 < scalar(@ARGV)) or usage ();
@files = @ARGV;
$mode = shift @files;

if ($mode eq "pre") { $expand = \&pre; }
elsif ($mode eq "post") { $expand = \&post; }
else { usage (); }

foreach $file (@files) { munge ($file); }
