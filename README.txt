Please note that this software is in a rudimentary state! Hints and bugfixes welcomed.

THIS VERSION requires QEPCAD B version 1.49 (released 29-02-2008) or later, which can be
obtained from
	http://www.cs.usna.edu/~qepcad/B/QEPCAD.html

To build, you need Poly/ML. The Makefile probably will require modification to
work on your system. It needs to locate Poly/ML and furthermore its libraries
unless they have been installed centrally. Tips on how to make this portable are
requested.

Directory scripts contains Perl scripts that are necessary in order to generate
and run problem sets.

Directory tptp contains axiom and problem files. The problem files use the
"include" directive to insert axioms relevant to the functions mentioned in
those problems. In order to expand these directives, you must change to
directory tptp and invoke the addaxioms script. Example, to generate the
problems of directory "include1", type

	addaxioms.pl --in Problems --outdir include1

You can add further axiom files to all problems by naming them in this command.

To run MetiTarski on an individual problem, use the binary executable, metit. 
here is an example:

	 metit --verbose 0 --show proof atan-problem-15.tptp 

Here we see two options being given. The first suppresses all prover output
apart from the final result. The second requests the prover to display the final proof.
The default value of "verbose" is 1, whilst 2 presents more detail.

To run MetiTarski on a problem directory, use the Perl script runmetit. 

	runmetit.pl --time 10 --proofs

The option --time limits the processor time in seconds, but the time limit  
applies independently to the parent (Metis) process and child (QEPCAD) process.
Therefore, each run can take up to double the specified time. The option --proofs
produces proofs as new files having the same names as the original problems.
Other options are documented in the script itself.

Problem syntax uses TPTP format extended with infix notation for arithmetic formulas.
Decimal notation is accepted: a decimal such as 1.23 abbreviates the fraction 123/100.
To express a floating point number, write an expression such as 1.8*10^-18.
Unfortunately, the parser is rudimentary and you may find it difficult to diagnose
syntax errors.

You will naturally want to try it on your own problems. You have to convert them
to MetiTarski syntax and insert the relevant "include" directives. Use the
supplied problems as examples. I hope you will share any new problems, whether
MetiTarski can solve them or not.

Lawrence C Paulson and Behzad Akbarpour
Computer Laboratory, University of Cambridge
