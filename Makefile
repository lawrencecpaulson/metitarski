###############################################################################
# MAKEFILE FOR THE METIS FIRST-ORDER PROVER
# Copyright (c) 2001-2004 Joe Hurd, distributed under the GNU GPL version 2
###############################################################################

.PHONY: all build test clean 

all: build test

# Compiling ML programs: source files

##The RCF files
RCFSRC = rcf-jrh/lib.sml	\
         rcf-jrh/rat.sml	\
         rcf-jrh/intro.sml	\
         rcf-jrh/formulas.sml	\
         rcf-jrh/prop.sml	\
         rcf-jrh/fol.sml	\
         rcf-jrh/skolem.sml	\
         rcf-jrh/order.sml	\
         rcf-jrh/qelim.sml	\
         rcf-jrh/cooper.sml	\
         rcf-jrh/complex.sml	\
         rcf-jrh/real.sml	\
         rcf-jrh/loadme.sml	

#The Metis files
MSRC = src07/Portable.sig  src07/PortablePolyML.sml  src07/PortableSmlNJ.sml	\
       src07/PP.sig src07/PP.sml	\
       src07/Random.sig src07/Random.sml	\
       src07/Useful.sig src07/Useful.sml	\
       src07/Lazy.sig src07/Lazy.sml	\
       src07/Set.sig src07/RandomSet.sml src07/Set.sml	\
       src07/Ordered.sig src07/Ordered.sml	\
       src07/ElementSet.sig src07/ElementSet.sml	\
       src07/Map.sig src07/RandomMap.sml src07/Map.sml	\
       src07/KeyMap.sig src07/KeyMap.sml	\
       src07/Sharing.sig src07/Sharing.sml	\
       src07/Stream.sig src07/Stream.sml	\
       src07/Heap.sig src07/Heap.sml	\
       src07/Parser.sig src07/Parser.sml	\
       src07/Options.sig src07/Options.sml	\
       src07/Name.sig src07/Name.sml	\
       src07/Term.sig src07/Term.sml	\
       src07/Subst.sig src07/Subst.sml	\
       src07/Atom.sig src07/Atom.sml	\
       src07/Formula.sig src07/Formula.sml	\
       src07/Literal.sig src07/Literal.sml	\
       src07/Thm.sig src07/Thm.sml	\
       src07/Proof.sig src07/Proof.sml	\
       src07/Rule.sig src07/Rule.sml	\
       src07/Normalize.sig src07/Normalize.sml	\
       src07/Model.sig src07/Model.sml	\
       src07/Problem.sig src07/Problem.sml	\
       src07/Poly.sig  src07/Poly.sml	\
       src07/TermNet.sig src07/TermNet.sml	\
       src07/AtomNet.sig src07/AtomNet.sml	\
       src07/LiteralNet.sig src07/LiteralNet.sml	\
       src07/Subsume.sig src07/Subsume.sml	\
       src07/KnuthBendixOrder.sig src07/KnuthBendixOrder.sml	\
       src07/Rewrite.sig src07/Rewrite.sml	\
       src07/Units.sig src07/Units.sml	\
       src07/Clause.sig src07/Clause.sml	\
       src07/Active.sig src07/Active.sml	\
       src07/Waiting.sig src07/Waiting.sml	\
       src07/Resolution.sig src07/Resolution.sml	\
       src07/Tptp.sig src07/Tptp.sml	\
       src07/metis.sml load07.ML


build: $(RCFSRC) $(SRC)
	echo 'use"load07.ML"; cd".."; PolyML.export("metisrcf",metis);' | /usr/groups/theory/isabelle/polyml5/bin/./poly
	cc -o metisrcf metisrcf.o -L /usr/groups/theory/isabelle/polyml5/lib -lpolymain -lpolyml
	mv metisrcf $(HOME)/bin

#Version for computers where Poly/ML is installed centrally
buildx: $(RCFSRC) $(SRC)
	echo 'use"load07.ML"; cd".."; PolyML.export("metisrcf",metis);' | poly
	cc -o metisrcf metisrcf.o -lpolymain -lpolyml
	mv -f metisrcf $(HOME)/bin

clean:
	rm *.o

test:
