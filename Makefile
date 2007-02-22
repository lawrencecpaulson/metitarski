###############################################################################
# MAKEFILE FOR THE METIS FIRST-ORDER PROVER
# Copyright (c) 2001-2004 Joe Hurd, distributed under the GNU GPL version 2
###############################################################################

.PHONY: all build obj apps test clean world native profile links lines tarball prerelease postrelease release

TEMP = metis.tgz t t.sml benchmark* mlmon.out \
       bin/selftest bin/metis bin/imetis

all: build test

build: obj apps

obj:
	cd src     ; $(MAKE)
	cd scripts ; $(MAKE)

apps: bin/imetis

test:
	cd test    ; $(MAKE)

clean:
	rm -f $(TEMP)
	cd src     ; $(MAKE) clean
	cd scripts ; $(MAKE) clean
	cd test    ; $(MAKE) clean

world: clean all

# Compiling ML programs: source files

PRE = src/pre/Binaryset.sig     src/pre/Binaryset.sml         \
      src/pre/Binarymap.sig     src/pre/Binarymap.sml         \
      src/pre/Intset.sig        src/pre/Intset.sml            \
      src/pre/Intmap.sig        src/pre/Intmap.sml            \
      src/pre/Patricia.sig      src/pre/Patricia.sml          \
      src/pre/PP.sig            src/pre/PP.sml                \
      src/pre/Susp.sig          src/pre/Susp.sml              \
      src/pre/Random.sig        src/pre/Random.sml            \
      src/pre/MD5.sig           src/pre/MD5.sml               \
      src/pre/Mosml2mlton.sml                                 \
      src/omega/Arbnum.sig      src/omega/Arbnum.sml          \
      src/omega/Arbint.sig      src/omega/Arbint.sml          \
      src/omega/Omegaint.sig    src/omega/Omegaint-mlton.sml  \
      src/omega/Omega.sig       src/omega/Omega.sml

SRC = src/basic/Portable.sig    src/basic/Portable-mlton.sml  \
      src/basic/Useful.sig      src/basic/Useful.sml          \
      src/basic/Stream.sig      src/basic/Stream.sml          \
      src/basic/Heap.sig        src/basic/Heap.sml            \
      src/basic/Multiset.sig    src/basic/Multiset.sml        \
      src/basic/Parser.sig      src/basic/Parser.sml          \
      src/basic/Options.sig     src/basic/Options.sml         \
      src/fol/Term.sig          src/fol/Term.sml              \
      src/fol/Subst.sig         src/fol/Subst.sml             \
      src/fol/Kernel.sig        src/fol/Kernel.sml            \
      src/fol/Match.sig         src/fol/Match.sml             \
      src/fol/Termnet.sig       src/fol/Termnet.sml           \
      src/fol/Literalnet.sig    src/fol/Literalnet.sml        \
      src/fol/Subsume.sig       src/fol/Subsume.sml           \
      src/fol/Canon.sig         src/fol/Canon.sml             \
      src/fol/Tptp.sig          src/fol/Tptp.sml              \
      src/fol/Thm.sig           src/fol/Thm.sml               \
      src/fol/Rewrite.sig       src/fol/Rewrite.sml           \
      src/fol/Units.sig         src/fol/Units.sml             \
      src/fol/Termorder.sig     src/fol/Termorder.sml         \
      src/fol/Model.sig         src/fol/Model.sml             \
      src/fol/Problem.sig       src/fol/Problem.sml           \
      src/metis/Meter.sig       src/metis/Meter.sml           \
      src/metis/Solver.sig      src/metis/Solver.sml          \
      src/metis/Meson.sig       src/metis/Meson.sml           \
      src/metis/Clause.sig      src/metis/Clause.sml          \
      src/metis/Clauseset.sig   src/metis/Clauseset.sml       \
      src/metis/Support.sig     src/metis/Support.sml         \
      src/metis/Resolution.sig  src/metis/Resolution.sml      \
      src/metis/Metis.sig       src/metis/Metis.sml

SELFTEST = test/test.sml

PROVER = src/app/metis.sml

# Compiling using Moscow ML

MOSMLC = mosmlc -standalone -I src/pre -I src/basic -I src/omega -I src/fol -I src/metis

bin/imetis: $(PRE) $(SRC) $(PROVER)
	$(MOSMLC) -o bin/imetis -toplevel $(PROVER)

# Compiling using MLton

MLPREP = scripts/milton.pl

MOSML2MLTON = scripts/mosml2mlton.pl

MLTON = mlton -basis 1997 -verbose 1

bin/selftest: $(PRE) $(SRC) $(SELFTEST)
	@$(MLPREP) $(PRE) $(SRC) $(SELFTEST) | $(MOSML2MLTON) >t.sml
	$(MLTON) t.sml
	mv t bin/selftest
	rm t.sml

bin/metis: $(PRE) $(SRC) $(PROVER)
	@$(MLPREP) $(PRE) $(SRC) $(PROVER) | $(MOSML2MLTON) >t.sml
	$(MLTON) t.sml
	mv t bin/metis
	rm t.sml

native: bin/selftest bin/metis
	cd test ; $(MAKE) native

# Profiling using MLton

DROP = <|MLtonRusage\\.|Basis1997\\.|Vector\\.|Intset\\.|General\\.|Binarymap\\.|List\\.|Random\\.|Useful\\.|Stream\\.|Subst\\.|Match\\.|Kernel\\.|Termorder\\.one_var|Solver\\.|Clauseset\\.ofilt|[^ ]+\\.[^ ]+\\.

KEEP = <main>

benchmark: $(PRE) $(SRC) $(PROVER)
	@$(MLPREP) $^ | $(MOSML2MLTON) >benchmark.sml
	$(MLTON) -profile time -profile-stack true benchmark.sml

benchmark.tab: mlmon.out
	mlprof -keep '(and (and (thresh-stack 1) (from "Solver.solve ")) (or (not "$(DROP)") "$(KEEP)"))' -split '.*' benchmark mlmon.out >benchmark.tab

benchmark-a4.ps: benchmark.ps
	psresize -pa4 -H100cm -W20cm benchmark.ps benchmark-a4.ps

benchmark.ps: benchmark.dot
	dot -Tps benchmark.dot >benchmark.ps

profile: benchmark.tab benchmark.ps

# Everything below this point is for development use only.

RELEASE_DIR = carp:web/software/metis
RELEASE_STAMP = src/app/metis.sml doc/index.html doc/download.html

links:
	rm -f src/pre src/basic src/omega src/fol \
              scripts/mosml2mlton.pl scripts/milton.pl
	ln -s ../../basic/src/pre src/pre
	ln -s ../../basic/src/basic src/basic
	ln -s ../../omega/src/omega src/omega
	ln -s ../../fol/src/fol src/fol
	ln -s $(HOME)/bin/mosml2mlton.pl scripts/mosml2mlton.pl
	ln -s $(HOME)/bin/milton.pl scripts/milton.pl

lines:
	@echo
	@echo -n 'Metis standalone prover '
	@$(HOME)/bin/mllines.pl $(SRC) $(PROVER)
	@echo

tarball: links clean
	cd .. ; tar cvzhf metis/metis.tgz metis --exclude metis/metis.tgz --exclude metis/doc/TODO --exclude CVS --exclude .cvsignore --exclude metis/src/pre/mosmllex --exclude metis/results --exclude metis/tmp --exclude metis/bin/run --exclude metis/log --exclude metis/bin/casc-metis --exclude metis/casc

prerelease:
	scripts/release.pl pre $(RELEASE_STAMP)

postrelease:
	scripts/release.pl post $(RELEASE_STAMP)

release: prerelease tarball lines bin/metis postrelease
	rm -f $(RELEASE_DIR)/*
	scp doc/*.html doc/*.txt doc/*.jpg doc/*.ps.gz $(RELEASE_DIR)
	scp metis.tgz $(RELEASE_DIR)/metis-src.tar.gz
	scp bin/metis $(RELEASE_DIR)/metis-bin
