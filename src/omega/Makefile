# Unix Makefile stub for separate compilation with Moscow ML.  

MOSMLHOME=$(HOME)/ptr/mosml
MOSMLTOOLS=camlrunm $(MOSMLHOME)/tools
MOSMLC=mosmlc -c -I ../pre -I ../basic
MOSMLL=mosmlc
MOSMLLEX=mosmllex
MOSMLYACC=mosmlyac

TARGETS = Arbnum.uo Arbint.uo Omegaint.uo Omega.uo

UNITS = -structure Arbnum Arbint Omegaint Omega

.SUFFIXES :
.SUFFIXES : .sig .sml .ui .uo

all: $(TARGETS)

clean:
	rm -f *.ui
	rm -f *.uo
	rm -f Makefile.bak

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
Arbnum.ui: Arbnum.sig 
	$(MOSMLC) -structure Arbnum.sig 
Arbnum.uo: Arbnum.sml Arbnum.ui 
	$(MOSMLC) -structure Arbnum.sml 
Arbint.ui: Arbint.sig Arbnum.ui 
	$(MOSMLC) -structure Arbnum.ui Arbint.sig 
Arbint.uo: Arbint.sml Arbint.ui Arbnum.ui 
	$(MOSMLC) -structure Arbnum.ui Arbint.sml 
Omegaint.ui: Omegaint.sig Arbint.ui 
	$(MOSMLC) -structure Arbint.ui Arbnum.ui Omegaint.sig 
Omegaint.uo: Omegaint.sml Omegaint.ui Arbint.ui 
	$(MOSMLC) -structure Arbint.ui Arbnum.ui \
    Omegaint.sml 
Omega.ui: Omega.sig Omegaint.ui 
	$(MOSMLC) -structure Omegaint.ui Arbint.ui Arbnum.ui Omega.sig 
Omega.uo: Omega.sml Omega.ui Omegaint.ui 
	$(MOSMLC) -structure Omegaint.ui Arbint.ui Arbnum.ui \
    Omega.sml 
