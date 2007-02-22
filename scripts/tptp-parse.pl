#!/usr/bin/perl -w

sub usage {
    $message =
'Usage: tptp-parse.pl TPTP-problems-path >problem-file.sml
Creates one SML problem file, suitable to be fed to the metis prover,
from the unsatisfiable problems in the given TPTP problem path.
';
    die $message;
}

(scalar(@ARGV) == 1) or usage;

$program = '
app load ["PP", "Term1", "Tptp1"];

open Useful Term1;

fun pp_sml_term pp fm =
  (PP.begin_block pp PP.INCONSISTENT 0;
   pp_formula pp fm;
   PP.end_block pp);

fun process name goal = print ("{name = \"" ^ name ^ "\",\n goal = `\n" ^ PP.pp_to_string 75 pp_sml_term goal ^ "`},\n");
';

$month = `date +"%B %Y"`;
chomp($month);
print STDOUT ('(*
  TPTP problems classified as "unsatisfiable" in
    ' . $ARGV[0] . '
  Created by Joe Hurd using tptp-parse.pl, ' . $month . '.
*)
');

open (INPUTFILES, "tptp-problems.pl $ARGV[0] |")
    or die "tptp-parse.pl: error running tptp-problems.pl: $!\n";

while ($file = <INPUTFILES>) {
    chomp($file);

    ($file =~ /([^\/]*)\.tptp$/) or
        die "tptp-problems.pl: bad TPTP problem filename: $file\n";
    $problem = $1;

    $problem_text =
        `echo '$program (process "$problem" o Tptp1.prettify_cnf o Tptp1.read_cnf) \"$file\";' | mosml -quietdec -I src/basic -I src/fol`;
    ($? == 0)
        or die "tptp-parse.pl: couldn't run mosml on problem $problem: $!\n";

    unless ($problem_text =~ /^\! Out_of_memory$/m) {
        print STDOUT "$problem_text";

        ($problem_text =~ /\`.*\`/s)
            or die "tptp-parse.pl: couldn't parse problem $problem.\n";
    }
}

close INPUTFILES;

