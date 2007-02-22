###############################################################################
# MAKEFILE FOR THE METIS FIRST-ORDER PROVER
# Copyright (c) 2001-2004 Joe Hurd, distributed under the GNU GPL version 2
###############################################################################

MOSMLHOME=$(HOME)/ptr/mosml
MOSMLTOOLS=camlrunm $(MOSMLHOME)/tools
MOSMLC=mosmlc -c -q -I ../pre -I ../basic -I ../fol -I ../omega
MOSMLL=mosmlc
MOSMLLEX=mosmllex
MOSMLYACC=mosmlyac

TARGETS = Meter.uo Solver.uo Meson.uo Clause.uo Clauseset.uo \
          Support.uo Resolution.uo Metis.uo

UNITS= -structure Meter Solver Meson Clause Clauseset \
                  Support Resolution Metis

.SUFFIXES :
.SUFFIXES : .sig .sml .ui .uo

all: $(TARGETS)

clean:
	rm -f *.ui
	rm -f *.uo
	rm -f Makefile.bak
	rm -fr .HOLMK

world: clean all

# These rules are only needed if UNITS is undefined or empty

.sig.ui:
	$(MOSMLC) $<

.sml.uo:
	$(MOSMLC) $<

depend: 
	rm -f Makefile.bak
	mv Makefile Makefile.bak
	$(MOSMLTOOLS)/cutdeps < Makefile.bak > Makefile
	$(MOSMLTOOLS)/mosmldep $(UNITS) >> Makefile

### DO NOT DELETE THIS LINE
Meter.ui: Meter.sig 
	$(MOSMLC) -structure Meter.sig 
Meter.uo: Meter.sml Meter.ui 
	$(MOSMLC) -structure Meter.sml 
Solver.ui: Solver.sig Meter.ui 
	$(MOSMLC) -structure Meter.ui Solver.sig 
Solver.uo: Solver.sml Solver.ui Meter.ui 
	$(MOSMLC) -structure Meter.ui Solver.sml 
Meson.ui: Meson.sig Solver.ui 
	$(MOSMLC) -structure Solver.ui Meter.ui Meson.sig 
Meson.uo: Meson.sml Meson.ui Solver.ui 
	$(MOSMLC) -structure Solver.ui Meter.ui Meson.sml 
Clause.ui: Clause.sig Meson.ui 
	$(MOSMLC) -structure Meson.ui Solver.ui Meter.ui Clause.sig 
Clause.uo: Clause.sml Clause.ui Meson.ui 
	$(MOSMLC) -structure Meson.ui Solver.ui Meter.ui \
    Clause.sml 
Clauseset.ui: Clauseset.sig Clause.ui 
	$(MOSMLC) -structure Clause.ui Meson.ui Solver.ui Meter.ui \
    Clauseset.sig 
Clauseset.uo: Clauseset.sml Clauseset.ui Clause.ui 
	$(MOSMLC) -structure Clause.ui Meson.ui \
    Solver.ui Meter.ui Clauseset.sml 
Support.ui: Support.sig Clauseset.ui 
	$(MOSMLC) -structure Clauseset.ui Clause.ui Meson.ui \
    Solver.ui Meter.ui Support.sig 
Support.uo: Support.sml Support.ui Clauseset.ui 
	$(MOSMLC) -structure Clauseset.ui Clause.ui \
    Meson.ui Solver.ui Meter.ui Support.sml 
Resolution.ui: Resolution.sig Support.ui 
	$(MOSMLC) -structure Support.ui Clauseset.ui Clause.ui \
    Meson.ui Solver.ui Meter.ui Resolution.sig 
Resolution.uo: Resolution.sml Resolution.ui Support.ui 
	$(MOSMLC) -structure Support.ui \
    Clauseset.ui Clause.ui Meson.ui Solver.ui Meter.ui Resolution.sml 
Metis.ui: Metis.sig Resolution.ui 
	$(MOSMLC) -structure Resolution.ui Support.ui Clauseset.ui \
    Clause.ui Meson.ui Solver.ui Meter.ui Metis.sig 
Metis.uo: Metis.sml Metis.ui Resolution.ui 
	$(MOSMLC) -structure Resolution.ui Support.ui \
    Clauseset.ui Clause.ui Meson.ui Solver.ui Meter.ui Metis.sml 
