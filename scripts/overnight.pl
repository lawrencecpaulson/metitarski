#!/usr/bin/perl -w

sub run {
    if ($skip == 0) {
        print STDOUT "$command\n";
        if ($testing == 0) { (system ($command) == 0) or die; }
    }
    else {
        print STDOUT "#$command\n";
        --$skip;
    }
}

sub provers {
    $command = "$PROGRAM -t $TIME    -r    -- $SETS &>tmp/r";  run ();
    $command = "$PROGRAM -t $TIME -m -r -d -- $SETS &>tmp/mr"; run ();
    $command = "$PROGRAM -t $TIME -m    -d -- $SETS &>tmp/m";  run ();
}

sub ordering {
    for ($t = 0; $t < 2; ++$t) {
        for ($l = 0; $l < 2; ++$l) {
            $p = "r";
            $command = "$PROGRAM -t $TIME -r";
            if ($l == 0) { $command .= " -rl"; $p .= "-"; }
            else         { $command .= "    "; $p .= "+"; }
            if ($t == 0) { $command .= " -rt"; $p .= "-"; }
            else         { $command .= "    "; $p .= "+"; }
            $command .= " -- $SETS &>tmp/$p";
            run ();
        }
    }
}

sub termorders {
    for ($i = 3; 0 <= $i; --$i) {
        for ($j = 0; $j <= ((0 < $i) ? 3 : 0); ++$j) {
            $p = "r$j$i";
            $command = "$PROGRAM -t $TIME -r -ro $j -rp $i";
            $command .= " -- $SETS &>tmp/$p";
            run ();
        }
    }
}

sub size_weights {
    for ($i = 0; $i < 3; ++$i) {
        for ($j = 0; $j < 3; ++$j) {
            $command = "$PROGRAM -t $TIME -r -rz $i -rn $j -- $SETS &>tmp/r.$i$j";
            run ();
        }
    }
}

sub meson_sort {
    for ($j = 0; $j < 2; ++$j) {
        for ($i = 0; $i < 3; ++$i) {
            $mr = ($j == 0) ? " -mr" : "";
            $mrf = ($j == 0) ? "r" : "";
            $command = "$PROGRAM -t $TIME -m -ml $i$mr -- $SETS &>tmp/m-$mrf$i";
            run ();
        }
    }
}

$PROGRAM = "prove";
#$PROGRAM = "wprove 650 90";
$TIME = 60;
#$SETS = "quick";
$SETS = "std puzzle hol";

$skip = 0;
$testing = 1;
if (0 < scalar @ARGV and $ARGV[0] eq "go") { shift @ARGV; $testing = 0; }
if (0 < scalar @ARGV) { $SETS = join (" ", @ARGV); }

#provers ();
#ordering ();
#termorders ();
#size_weights ();
meson_sort ();
