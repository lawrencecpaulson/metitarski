###############################################################################
# MOSML MAKEFILE
# Copyright (c) 2002-2004 Joe Hurd, distributed under the GNU GPL version 2
###############################################################################

MOSMLHOME=$(HOME)/ptr/mosml
MOSMLTOOLS=camlrunm $(MOSMLHOME)/tools
MOSMLC=mosmlc -c -q -I ../pre -I ../basic -I ../omega
MOSMLL=mosmlc
MOSMLLEX=mosmllex
MOSMLYACC=mosmlyac

TARGETS= Term.uo Subst.uo Canon.uo Problem.uo Tptp.uo \
         Kernel.uo Match.uo Termnet.uo \
         Literalnet.uo Subsume.uo Tptp.uo Thm.uo Rewrite.uo \
         Units.uo Termorder.uo Completion.uo Model.uo

UNITS= -structure Term Subst Canon Problem Tptp \
                  Kernel Match Termnet \
                  Literalnet Subsume Thm Rewrite \
                  Units Termorder Completion Model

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
Term.ui: Term.sig 
	$(MOSMLC) -structure Term.sig 
Term.uo: Term.sml Term.ui 
	$(MOSMLC) -structure Term.sml 
Subst.ui: Subst.sig Term.ui 
	$(MOSMLC) -structure Term.ui Subst.sig 
Subst.uo: Subst.sml Subst.ui Term.ui 
	$(MOSMLC) -structure Term.ui Subst.sml 
Canon.ui: Canon.sig Subst.ui 
	$(MOSMLC) -structure Subst.ui Term.ui Canon.sig 
Canon.uo: Canon.sml Canon.ui Subst.ui 
	$(MOSMLC) -structure Subst.ui Term.ui Canon.sml 
Problem.ui: Problem.sig Canon.ui 
	$(MOSMLC) -structure Canon.ui Subst.ui Term.ui Problem.sig 
Problem.uo: Problem.sml Problem.ui Canon.ui 
	$(MOSMLC) -structure Canon.ui Subst.ui Term.ui \
    Problem.sml 
Tptp.ui: Tptp.sig Problem.ui 
	$(MOSMLC) -structure Problem.ui Canon.ui Subst.ui Term.ui Tptp.sig 
Tptp.uo: Tptp.sml Tptp.ui Problem.ui 
	$(MOSMLC) -structure Problem.ui Canon.ui Subst.ui Term.ui \
    Tptp.sml 
Kernel.ui: Kernel.sig Tptp.ui 
	$(MOSMLC) -structure Tptp.ui Problem.ui Canon.ui Subst.ui Term.ui \
    Kernel.sig 
Kernel.uo: Kernel.sml Kernel.ui Tptp.ui 
	$(MOSMLC) -structure Tptp.ui Problem.ui Canon.ui \
    Subst.ui Term.ui Kernel.sml 
Match.ui: Match.sig Kernel.ui 
	$(MOSMLC) -structure Kernel.ui Tptp.ui Problem.ui Canon.ui \
    Subst.ui Term.ui Match.sig 
Match.uo: Match.sml Match.ui Kernel.ui 
	$(MOSMLC) -structure Kernel.ui Tptp.ui Problem.ui \
    Canon.ui Subst.ui Term.ui Match.sml 
Termnet.ui: Termnet.sig Match.ui 
	$(MOSMLC) -structure Match.ui Kernel.ui Tptp.ui Problem.ui \
    Canon.ui Subst.ui Term.ui Termnet.sig 
Termnet.uo: Termnet.sml Termnet.ui Match.ui 
	$(MOSMLC) -structure Match.ui Kernel.ui Tptp.ui \
    Problem.ui Canon.ui Subst.ui Term.ui Termnet.sml 
Literalnet.ui: Literalnet.sig Termnet.ui 
	$(MOSMLC) -structure Termnet.ui Match.ui Kernel.ui \
    Tptp.ui Problem.ui Canon.ui Subst.ui Term.ui Literalnet.sig 
Literalnet.uo: Literalnet.sml Literalnet.ui Termnet.ui 
	$(MOSMLC) -structure Termnet.ui Match.ui \
    Kernel.ui Tptp.ui Problem.ui Canon.ui Subst.ui Term.ui Literalnet.sml 
Subsume.ui: Subsume.sig Literalnet.ui 
	$(MOSMLC) -structure Literalnet.ui Termnet.ui Match.ui \
    Kernel.ui Tptp.ui Problem.ui Canon.ui Subst.ui Term.ui Subsume.sig 
Subsume.uo: Subsume.sml Subsume.ui Literalnet.ui 
	$(MOSMLC) -structure Literalnet.ui Termnet.ui \
    Match.ui Kernel.ui Tptp.ui Problem.ui Canon.ui Subst.ui Term.ui \
    Subsume.sml 
Thm.ui: Thm.sig Subsume.ui 
	$(MOSMLC) -structure Subsume.ui Literalnet.ui Termnet.ui Match.ui \
    Kernel.ui Tptp.ui Problem.ui Canon.ui Subst.ui Term.ui Thm.sig 
Thm.uo: Thm.sml Thm.ui Subsume.ui 
	$(MOSMLC) -structure Subsume.ui Literalnet.ui Termnet.ui \
    Match.ui Kernel.ui Tptp.ui Problem.ui Canon.ui Subst.ui Term.ui Thm.sml 
Rewrite.ui: Rewrite.sig Thm.ui 
	$(MOSMLC) -structure Thm.ui Subsume.ui Literalnet.ui Termnet.ui \
    Match.ui Kernel.ui Tptp.ui Problem.ui Canon.ui Subst.ui Term.ui \
    Rewrite.sig 
Rewrite.uo: Rewrite.sml Rewrite.ui Thm.ui 
	$(MOSMLC) -structure Thm.ui Subsume.ui Literalnet.ui \
    Termnet.ui Match.ui Kernel.ui Tptp.ui Problem.ui Canon.ui Subst.ui \
    Term.ui Rewrite.sml 
Units.ui: Units.sig Rewrite.ui 
	$(MOSMLC) -structure Rewrite.ui Thm.ui Subsume.ui Literalnet.ui \
    Termnet.ui Match.ui Kernel.ui Tptp.ui Problem.ui Canon.ui Subst.ui \
    Term.ui Units.sig 
Units.uo: Units.sml Units.ui Rewrite.ui 
	$(MOSMLC) -structure Rewrite.ui Thm.ui Subsume.ui \
    Literalnet.ui Termnet.ui Match.ui Kernel.ui Tptp.ui Problem.ui Canon.ui \
    Subst.ui Term.ui Units.sml 
Termorder.ui: Termorder.sig Units.ui 
	$(MOSMLC) -structure Units.ui Rewrite.ui Thm.ui Subsume.ui \
    Literalnet.ui Termnet.ui Match.ui Kernel.ui Tptp.ui Problem.ui Canon.ui \
    Subst.ui Term.ui Termorder.sig 
Termorder.uo: Termorder.sml Termorder.ui Units.ui 
	$(MOSMLC) -structure Units.ui Rewrite.ui \
    Thm.ui Subsume.ui Literalnet.ui Termnet.ui Match.ui Kernel.ui Tptp.ui \
    Problem.ui Canon.ui Subst.ui Term.ui Termorder.sml 
Completion.ui: Completion.sig Termorder.ui 
	$(MOSMLC) -structure Termorder.ui Units.ui Rewrite.ui \
    Thm.ui Subsume.ui Literalnet.ui Termnet.ui Match.ui Kernel.ui Tptp.ui \
    Problem.ui Canon.ui Subst.ui Term.ui Completion.sig 
Completion.uo: Completion.sml Completion.ui Termorder.ui 
	$(MOSMLC) -structure Termorder.ui \
    Units.ui Rewrite.ui Thm.ui Subsume.ui Literalnet.ui Termnet.ui Match.ui \
    Kernel.ui Tptp.ui Problem.ui Canon.ui Subst.ui Term.ui Completion.sml 
Model.ui: Model.sig Completion.ui 
	$(MOSMLC) -structure Completion.ui Termorder.ui Units.ui \
    Rewrite.ui Thm.ui Subsume.ui Literalnet.ui Termnet.ui Match.ui \
    Kernel.ui Tptp.ui Problem.ui Canon.ui Subst.ui Term.ui Model.sig 
Model.uo: Model.sml Model.ui Completion.ui 
	$(MOSMLC) -structure Completion.ui Termorder.ui \
    Units.ui Rewrite.ui Thm.ui Subsume.ui Literalnet.ui Termnet.ui Match.ui \
    Kernel.ui Tptp.ui Problem.ui Canon.ui Subst.ui Term.ui Model.sml 
