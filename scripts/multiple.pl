#!/usr/bin/perl -w

use IO::Handle;
use File::Basename;
STDOUT->autoflush(1);

$ME    = basename $0;
@TYPES = ("c", "m", "r", "x", "z");

sub usage {
    $message = "$ME: " . $_[0] . "\n" .
'
Usage: ' . $ME . ' [-th] source_dirs...

  -t, --type TYPE                 Only consider type TYPE of provers
  --                              No more options
  --?, -h, --help                 Display this help and exit

For each result filename in the source_dirs, this prints a table
that lists which result files are present in which source directory.

Allowed types are "m" (meson), "r" (resolution), "c" (combinations),
"x" (others), and "all". The default type is "all".
';

    die $message;
}

sub provertype {
    $p = $_[0];

#   if ($p =~ /^r?o?q?m?d?$/) { return "c"; }
#   if ($p =~ /^m....$/) { return "m"; }
#   if ($p =~ /^rs?[1-5]\+?$/) { return "r"; }
    if ($p =~ /\./) { return "z"; }
    if ($p eq "marker") { return "--"; }
    return "x";
}

sub find {
    my ($x, @l) = @_;

    for ($i = 0; $i < scalar @l; ++$i) {
        if ($l[$i] eq $x) {
            return $i;
        }
    }

    die "find: $x in @l";
}

sub proverwise {
    find ((provertype $a), @TYPES) <=> find ((provertype $b), @TYPES)
        or
    $a cmp $b;
}

sub problemwise {
    $a =~ /^(\d+) [->]+ ((\w|[-])+) / or die "$a"; $a1 = $1; $a2 = $2;
    $b =~ /^(\d+) [->]+ ((\w|[-])+) / or die "$b"; $b1 = $1; $b2 = $2;
    if ($a1 != $b1) { $b1 <=> $a1; } else { $a2 cmp $b2; }
}

@options = ();
$TYPE = "all";

while (0 < scalar(@ARGV) and $ARGV[0] =~ /^-./) {
    if ($ARGV[0] eq "-t" or $ARGV[0] eq "--type") {
        push @options, shift @ARGV;

        (0 < scalar(@ARGV)) or usage "last argument a -t (or --type) option";
        $TYPE = $ARGV[0]; unless ($TYPE eq "all") { find ($TYPE, @TYPES); }
        push @options, shift @ARGV;
    }
    elsif ($ARGV[0] eq "--") {
        push @options, shift @ARGV;
        last;
    }
    elsif ($ARGV[0] eq "-?" or $ARGV[0] eq "-h" or $ARGV[0] eq "--help") {
        usage "help information:";
    }
    else {
        usage "unrecognized argument: $ARGV[0]";
    }
}

###############################################################################
# First get our hands on the source directories
###############################################################################

(1 <= scalar(@ARGV)) or usage "no source directories";

for ($i = 0; $i < scalar(@ARGV); ++$i) {
    $ARGV[$i] =~ /(.*[^\/])\/?/
        or die "$ME: weird source directory `$ARGV[$i]'\n";
    $source_dir = $1;
    (-d $source_dir) or die "multiple.pl: $source_dir not a directory\n";
    $source_dirs[$i] = $source_dir;
}

###############################################################################
# Next find out which provers live in the source directories
###############################################################################

$command = "(:";
foreach $source_dir (@source_dirs) {
    $command = $command . "; ls -1 $source_dir";
}
$command = $command . ")";

chomp (@provers = `$command | sed 's/\.gz\$//' | sort -u`);
($? == 0) or die "$ME: couldn't ls results/tptp-0: $!\n";

@provers = sort proverwise @provers;

@p = ();
$maxlen = 0;
foreach $prover (@provers) {
    if ($TYPE eq "all" or $TYPE eq provertype $prover) {
        push @p, $prover;
        if (length $prover > $maxlen) {
            $maxlen = length $prover;
        }
    }
}
@provers = @p;

push @provers, "marker";

#print STDOUT "\@provers = @provers\n";

###############################################################################
# Print a summary line for each prover                        
###############################################################################

print STDOUT (join (' ', @source_dirs) . "\n");

$lasttype = "--";

foreach $prover (@provers) {

    # If we've reached the end of a prover type, then print a summary

    if ($lasttype ne provertype $prover) {
        @outputlines = sort problemwise @outputlines;
        foreach $outputline (@outputlines) {
            $outputline =~ /^(\d+) (.*)$/ or die;
            print STDOUT "$2 $1\n";
        }
        @outputlines = ();
        $lasttype = provertype $prover;
        if ($prover eq "marker") { next; } else { print STDOUT "--\n"; }
    }

    # Make the name of the prover line up with the others

    $output = "> $prover";

    $len = length $prover;
    for ($i = 0; $i < $maxlen - $len; ++$i) {
        $output = "-" . $output;
    }

    # Find out how many problems this prover completed

    $proved = 0;

    foreach $source_dir (@source_dirs) {
        $access = "none";

        if (-f "$source_dir/$prover") {
            $good = "text";
            $access = "cat $source_dir/$prover";
        }
        elsif (-f "$source_dir/$prover.gz") {
            $good = "gzip";
            $access = "zcat $source_dir/$prover.gz";
        }

        if ($access eq "none") {
            $result = "----";
        }
        else {
            @W = ('unexpected end', '==exiting', 'SUCCESSFULLY PROVED', 'BUG_EXN');
            $WARNINGS = join '\|', @W;
            open (SCAN, "($access | grep -i \"$WARNINGS\") 2>&1 | ")
                or die "$ME: couldn't get hold of the file";
            $result = "---X";
            while ($line = <SCAN>) {
#                print $line;
                if ($line =~ /$W[0]/i and $result ne "---B") {$result = "---+";}
                if ($line =~ /$W[1]/i and $result eq "---X") {$result = $good;}
                if ($line =~ /$W[2]/) { ++$proved; }
                if ($line =~ /$W[3]/i) { $result = "---B"; }
            }
            close SCAN;
        }

        $output = $output . " $result";
    }

    $output = "$proved " . $output;
#    print STDOUT "$output\n";

    push @outputlines, $output;
}

print STDOUT "--\n";
