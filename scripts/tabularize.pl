#!/usr/bin/perl

use IO::Handle;
use File::Basename;
STDOUT->autoflush(1);

$ME = basename $0;
$HLINE = '%\noalign{\smallskip}
\hline
%\noalign{\smallskip}
';
$SPACER = '@{\kern5pt}';
$DOCHEADER = '\documentclass{article}
\usepackage{lscape}
\begin{document}
';
$DOCFOOTER = '\end{document}
';
$LSHEADER = '\begin{landscape}
';
$LSFOOTER = '\end{landscape}
';

sub usage {
    $message = "$ME: " . $_[0] . "\n" .
'
Usage: ' . $ME . ' [-dl] <ttest-crosstable

  -d, --document                  Generate a complete LaTeX document
  -l, --landscape                 Display table in landscape mode
  -s, --size SIZE                 Use LaTeX fontsize SIZE
  --                              No more options
  --?, -h, --help                 Display this help and exit

Converts a ttest-crosstable to LaTeX format.

The ttest-crosstable can be generated using the ttest-multiple.pl script.
';

    die $message;
}

sub texize {
    $c = $_[0];

    if ($c =~ /\+$/) {
        $c =~ s/\+$/\${}^+\$/ or die;
    }
    
    if ($c =~ /^\?(\d)$/) {
        $c = "?\${}_$1\$";
    }

    if ($c =~ /^([.0-9]+)%\(\+(\d+)\/-\d+\)$/) {
        $c = "\$\\stackrel{+$2}{$1\\%}\$";
    }

    if ($c =~ /^--\(\+(\d+)\/-\d+\)$/) {
        $c = "\$\\stackrel{+$1}{\\insignificant}\$";
    }

    if ($c =~ /^\*\*$/) {
        $c = "\$*\$";
    }

    if ($c =~ /-/) { $c =~ s/-/{-}/g; }

    return $c;
}

@options = ();
$document = 0;
$landscape = 0;
$fontsize = "normalsize";

while (0 < scalar @ARGV and $ARGV[0] =~ /^-./) {
    if ($ARGV[0] eq "-d" or $ARGV[0] eq "--document") {
        push @options, shift @ARGV;

        $document = 1;
    }
    elsif ($ARGV[0] eq "-l" or $ARGV[0] eq "--landscape") {
        push @options, shift @ARGV;

        $landscape = 1;
    }
    elsif ($ARGV[0] eq "-s" or $ARGV[0] eq "--size") {
        push @options, shift @ARGV;

        (0 < scalar @ARGV) or usage "last argument a -s (or --size) option";
        $fontsize = $ARGV[0];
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

(scalar @ARGV == 0) or die;

$month = `date +"%B %Y"`;
$optionl = join (" ", @options);
print STDOUT "% Created by Joe Hurd using $ME $optionl, $month";

$line = <STDIN>;

$template = $line;
chomp $template;
$template =~ s/[^| ]//g;
$template =~ s/ /l/;
$template =~ s/ ([^ ]+)$/r\1/;
$template =~ s/ /c/g;
$template =~ s/(.)/\1J/g;
$template =~ s/\|J/\|/g;
$template =~ s/J\|/\|/g;
$template =~ s/J/$SPACER/g;

if ($document) { print STDOUT $DOCHEADER; }

if ($landscape) { print STDOUT $LSHEADER; }

print STDOUT "\\begin{$fontsize}\n";

print STDOUT '\begin{center}
\newcommand{\insignificant}{\rule{0mm}{1.5mm}\rule[0.75mm]{6mm}{0.25mm}}
\begin{tabular}';
print STDOUT "{$template}\n";
print STDOUT $HLINE;

$first = 1;
$line =~ s/\|//g;
$line =~ s/ //;

do {
    chomp $line;

    if ($line eq "--") {
        print STDOUT $HLINE;
    }
    else {
        @cols = split (/ /, $line);
        
        $col = shift @cols;
        $col = texize $col;
        
        print STDOUT "\\textbf{$col}";
        
        foreach $col (@cols) {
            $col = texize $col;
            
            if ($first) {
                print STDOUT " & \\textbf{$col}";
            }
            else {
                print STDOUT " & $col";
            }
        }
        
        print STDOUT " \\\\\n";
        
        if ($first) {
            $first = 0;
        }
    }
} while ($line = <STDIN>);

print STDOUT '\end{tabular}
\end{center}
';

print STDOUT "\\end{$fontsize}\n";

if ($landscape) { print STDOUT $LSFOOTER; }

if ($document) { print STDOUT $DOCFOOTER; }
