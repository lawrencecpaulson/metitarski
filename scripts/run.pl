#!/usr/bin/perl -w

# subroutines

sub usage {
    $message = "run.pl: " . $_[0] . "\n" .
'Usage: run.pl [-stoxu] problem-dir...

  -t, --time SECONDS       Time limit for each problem
  -s, --skip NUM           Skip the first NUM tests (useful for resuming)
  -o, --only NUM           Only do NUM tests (useful for repeating)
  -x, --existing           Use existing run program
  -u, --uncompressed       Do NOT compress the result files
  --                       No more options
  --help                   Display this help and exit

where results directory = results/problem-dir
The default time limit is 60 seconds; if SECONDS is - then there is no limit.
';
    die $message;
}

sub goodbye {
    my @files = @_;

    for $file (@files) {
        unlink $file or die "run.pl: couldn't delete temp file $file: $!\n";
    }
}

sub run {
    print STDOUT "$output/$prover";
    if ($prover !~ /[rm]/) {
        print STDOUT ": no provers.\n";
    }
    elsif (0 < $skip) {
        --$skip;
        print STDOUT ": skipped.\n";
    }
    elsif (--$only < 0) {
        print STDOUT ": skipped.\n";
    }
    else {
        print STDOUT ": executing.\n";
        $maxtime = 2 * $time;
        $command =
            "(find $input -name '*.tptp' | time scripts/wprove -e bin/run $maxtime 90 --time $time " . join (" ", @options) . " --) 2>&1 " . (($compress eq "yes") ? "| gzip -c " : "") . "| cat >$output/$prover" . (($compress eq "yes") ? ".gz" : "");

#        print STDOUT "$command\n";
        (system ($command) == 0)
            or die "$0: problem running test $output/$prover: $!\n";
    }
}

sub next_param {
    ++$param;
    &{$parameter[$param]} ();
    --$param;
}

sub resolution {
    next_param ();
    
    push @options, "-r"; $prover = $prover . "r";
    next_param ();
    pop @options eq "-r" or die; ($prover =~ s/r$//) or die;
}

sub resolution_termorder {
    if ($prover =~ /r/) {
        for ($i = 3; 0 <= $i; --$i) {
            for ($j = 0; $j <= ((0 < $i) ? 3 : 0); ++$j) {
                $prover = "$prover$j$i";
                push @options, "-ro";
                push @options, "$j";
                push @options, "-rp";
                push @options, "$i";
                next_param ();
                pop @options eq "$i" or die;
                pop @options eq "-rp" or die;
                pop @options eq "$j" or die;
                pop @options eq "-ro" or die;
                ($prover =~ s/..$//) or die;
            }
        }
    }
    else {
        next_param ();
    }
}

sub meson {
    next_param ();
    
    push @options, "-m"; $prover = $prover . "m";
    next_param ();
    pop @options eq "-m" or die; ($prover =~ s/m$//) or die;
}

sub delta {
    next_param ();

    push @options, "-d"; $prover = $prover . "d";
    next_param ();
    pop @options eq "-d" or die; ($prover =~ s/d$//) or die;
}

sub meson_delta {
    next_param ();
    
    push @options, "-m"; $prover = $prover . "m";
    push @options, "-d";
    next_param ();
    pop @options eq "-d" or die;
    pop @options eq "-m" or die; ($prover =~ s/m$//) or die;
}

sub meson_state {
    die;
    $prover = $prover . "-";
    $state_sml = "false";
    next_param ();
    ($prover =~ s/-$//) or die;
    
    $prover = $prover . "s";
    $state_sml = "true";
    next_param ();
    ($prover =~ s/s$//) or die;
}

sub meson_cache {
    die;
    $prover = $prover . "-";
    $cache_sml = "false";
    next_param ();
    ($prover =~ s/-$//) or die;
    
    $prover = $prover . "c";
    $cache_sml = "true";
    next_param ();
    ($prover =~ s/c$//) or die;
}

sub meson_divide {
    die;
    $prover = $prover . "-";
    $divide_sml = "false";
    next_param ();
    ($prover =~ s/-$//) or die;
    
    $prover = $prover . "d";
    $divide_sml = "true";
    next_param ();
    ($prover =~ s/d$//) or die;
}

sub meson_unit {
    die;
    $prover = $prover . "-";
    $unit_sml = "false";
    next_param ();
    ($prover =~ s/-$//) or die;
    
    $prover = $prover . "u";
    $unit_sml = "true";
    next_param ();
    ($prover =~ s/u$//) or die;
}

# the main body

(1 <= scalar @ARGV) or usage "too few arguments";

$time = "60";
$skip = 0;
$only = 1000000;
$existing = 0;
$compress = "yes";

while (0 < scalar(@ARGV) and $ARGV[0] =~ /^-./) {
    if ($ARGV[0] eq "-u" or $ARGV[0] eq "--uncompressed") {
        shift @ARGV;
        $compress = "no";
    }
    elsif ($ARGV[0] eq "-x" or $ARGV[0] eq "--existing") {
        shift @ARGV;
        $existing = 1;
    }
    elsif ($ARGV[0] eq "-s" or $ARGV[0] eq "--skip") {
        shift @ARGV;

        (0 < scalar(@ARGV)) or usage "last argument a -s (or --skip) option";
        $skip = shift @ARGV;
    }
    elsif ($ARGV[0] eq "-o" or $ARGV[0] eq "--only") {
        shift @ARGV;

        (0 < scalar(@ARGV)) or usage "last argument a -o (or --only) option";
        $only = shift @ARGV;
    }
    elsif ($ARGV[0] eq "-t" or $ARGV[0] eq "--time") {
        shift @ARGV;

        (0 < scalar(@ARGV)) or usage "last argument a -t (or --time) option";
        $time = shift @ARGV;
    }
    elsif ($ARGV[0] eq "--") {
        shift @ARGV;
        last;
    }
    elsif ($ARGV[0] eq "--help") {
        usage "help information:";
    }
    else {
        usage "unrecognized argument: $ARGV[0]";
    }
}

(0 < scalar(@ARGV)) or usage "no tests";

if ($existing) {
    (-x "bin/run")
        or die "run.pl: no executable bin/run\n";
}
else {
    (-x "bin/prove")
        or die "run.pl: no executable bin/prove\n";
    (system ("cp bin/prove bin/run") == 0)
        or die "run.pl: couldn't copy bin/prove to bin/run";
}

# The parameter menu

@parameter =
    ("dummy",
     \&resolution,
     \&resolution_termorder,
#     \&meson,
#     \&delta,
#     \&meson_delta,
#     \&meson_state,
#     \&meson_cache,
#     \&meson_divide,
#     \&meson_unit,
     \&run);

# running the tests

print STDOUT "\nrun.pl: starting.\n";

for $input (@ARGV) {
    die "run.pl: no such input directory: $input\n" unless (-d $input);

    @dirs = split (/\//, $input);
    do { $segment = pop @dirs; } while ($segment eq "");
    $output = "results/$segment";

    unless (-d $output) {
        print STDOUT "making directory $output: ";
        mkdir ($output, 0777) or
            die "run.pl: couldn't make results directory $output: $!\n";
        print STDOUT "done.\n";
    }
}

for $input (@ARGV) {
    die "run.pl: no such input directory: $input\n" unless (-d $input);

    @dirs = split (/\//, $input);
    do { $segment = pop @dirs; } while ($segment eq "");
    $output = "results/$segment";
    die "run.pl: no such output directory: $output\n" unless (-d $output);

    $line = `ls $input | wc --lines`;
    $line =~ /^ *(\d+) *$/ or die "weird output from wc --lines: $line\n";
    $problems = $1;
    die "no problem files in input directory $input" unless (0 < $problems);

    print STDOUT "\nrunning on segment '$segment', #problems = $problems.\n";
    @options = ();
    $prover = "";
    $param = 0;
    next_param ();
}

print STDOUT "\nrun.pl: all done.\n\n";

exit 0;
