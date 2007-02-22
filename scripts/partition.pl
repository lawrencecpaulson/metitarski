#!/usr/bin/perl -w

use File::Basename;

$seed = (time ^ $$) % 100000;
$ME = basename $0;
$sections = 10;

sub usage {
    $message = "$ME: " . $_[0] . "\n" .
'
Usage: ' . $ME . ' [-ns] DIR

  -n, --num NUM                   The number of directories to split into.
  -s, --seed SEED                 Seed for the random splitting.
  --                              No more options
  --help                          Display this help and exit

Randomly partitions input filenames into NUM directories, called DIR-n
(where n ranges from 0 to NUM-1).

The default number of sections is 10.
';
    die $message;
}

(1 <= scalar(@ARGV)) or usage "too few arguments";

@options = ();

while (0 < scalar(@ARGV) and $ARGV[0] =~ /^-./) {
    if ($ARGV[0] eq "-n" or $ARGV[0] eq "--num") {
        push @options, shift @ARGV;

        (0 < scalar(@ARGV)) or usage "last argument a -n (or --num) option";
        $sections = $ARGV[0];
        push @options, shift @ARGV;
    }
    elsif ($ARGV[0] eq "-s" or $ARGV[0] eq "--seed") {
        push @options, shift @ARGV;

        (0 < scalar(@ARGV)) or usage "last argument a -s (or --seed) option";
        $seed = $ARGV[0];
        push @options, shift @ARGV;
    }
    elsif ($ARGV[0] eq "--") {
        push @options, shift @ARGV;
        last;
    }
    elsif ($ARGV[0] eq "--help") {
        usage "help information:";
    }
    else {
        usage "unrecognized argument: $ARGV[0]";
    }
}

if (scalar(@options) == 0) {
    print STDOUT 'No options.';
}
else {
    print STDOUT "Options were: @options";
}
print STDOUT "\n";

srand $seed;
print STDOUT "Seed: $seed.\n";

print STDOUT "Number of sections: $sections.\n";

if (scalar(@ARGV) == 0) {
    usage 'missing directory name';
}
elsif (scalar(@ARGV) == 1) {
    $dirname = $ARGV[0];
    print STDOUT "Directory stem: $dirname\n";
}
else {
    usage 'more than 1 directory name';
}

(0 < $sections) or usage "number of sections must be positive";

while ($filename = <STDIN>) {
    chomp $filename;
    push @filenames, $filename;
}

$N = scalar @filenames;
print STDOUT "Total filenames: $N.\n";

($sections <= $N)
    or die "$ME: fewer filenames ($N) than sections ($sections).\n";

$rota = 0;
for ($i = 0; $i < $N; ++$i) {
    $alloc[$i] = $rota;
    ++$rota;
    if ($rota == $sections) {
        $rota = 0;
    }
}

for ($i = $N - 1; 0 < $i; --$i) {
    $choice = int(rand ($i + 1));
    $t = $alloc[$i];
    $alloc[$i] = $alloc[$choice];
    $alloc[$choice] = $t;
}

for ($section = 0; $section < $sections; ++$section) {
    mkdir "$dirname-$section", 0777
        or die "couldn't mkdir $dirname-$section: $!\n";
}

for ($i = 0; $i < $N; ++$i) {
    $oldname = $filenames[$i];
    $oldbase = basename $oldname;
    $newname = "$dirname-$alloc[$i]/$oldbase";
    if ($oldname !~ /^\//) { $oldname = "../" . $oldname; }

    symlink $oldname, $newname
        or die "couldn't symlink $oldname,$newname: $!\n";
}
