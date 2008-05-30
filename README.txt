MetiTarski release 0.6  29-05-2008

Please note that this software is in a rudimentary state! Hints and bugfixes welcomed.

THIS VERSION requires QEPCAD B version 1.49 (released 29-02-2008), which can be obtained from
		http://www.cs.usna.edu/~qepcad/B/QEPCAD.html

To build, you need Poly/ML. The Makefile probably will require modification to work on your
system. It needs to locate Poly/ML and furthermore its libraries unless they have been installed
centrally. Tips on how to make this portable are requested.

Directory scripts contains Perl scripts that are necessary in order to generate and run problem 
sets.

Directory tptp contains axiom and problem files. The problem files use the "include" directive 
to insert axioms relevant to the functions mentioned in those problems. In order to expand
these directives, you must change to directory tptp and invoke the addaxioms script. Example,
to generate the problems of directory "include1", type

	addaxioms.pl --in Problems --outdir include1

You can add further axiom files to all problems by naming them in this command.

To run Metitarski on a problem directory, use the script runrcf. 

	runrcf.pl --time 10

The --time switch  limits the processor time in seconds, but the time limit  
applies independently to the parent (Metis) process and child (QEPCAD) process.
Therefore, each run can take up to double the specified time.

You will naturally want to try it on your own problems. You have to convert them to clause form
manually and insert the relevant "include" directives. Use the supplied problems as examples.
I hope you will share any new problems, whether MetiTarski can solve them or not.

Lawrence C Paulson
Computer Laboratory, University of Cambridge
