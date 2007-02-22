###############################################################################
# MOSML MAKEFILE
# Copyright (c) 2001-2004 Joe Hurd, distributed under the GNU GPL version 2
###############################################################################

MOSMLHOME=$(HOME)/ptr/mosml
MOSMLTOOLS=camlrunm $(MOSMLHOME)/tools
MOSMLC=mosmlc -c
MOSMLL=mosmlc
MOSMLLEX=mosmllex
MOSMLYACC=mosmlyac

TARGETS = Gc.uo VectorSlice.uo Patricia.uo

UNITS = -structure Gc VectorSlice Patricia

.SUFFIXES :
.SUFFIXES : .sig .sml .ui .uo

all: $(TARGETS)

clean:
	rm -f *.ui
	rm -f *.uo
	rm -f Makefile.bak
	rm -fr .HOLMK

world: clean all

# these rules are only needed if UNITS is undefined or empty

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
Gc.ui: Gc.sig 
	$(MOSMLC) -structure Gc.sig 
Gc.uo: Gc.sml Gc.ui 
	$(MOSMLC) -structure Gc.sml 
VectorSlice.ui: VectorSlice.sig Gc.ui 
	$(MOSMLC) -structure Gc.ui VectorSlice.sig 
VectorSlice.uo: VectorSlice.sml VectorSlice.ui Gc.ui 
	$(MOSMLC) -structure Gc.ui VectorSlice.sml 
Patricia.ui: Patricia.sig VectorSlice.ui 
	$(MOSMLC) -structure VectorSlice.ui Gc.ui Patricia.sig 
Patricia.uo: Patricia.sml Patricia.ui VectorSlice.ui 
	$(MOSMLC) -structure VectorSlice.ui Gc.ui \
    Patricia.sml 
