###############################################################################
# MOSML MAKEFILE
# Copyright (c) 2001-2004 Joe Hurd, distributed under the GNU GPL version 2
###############################################################################

MOSMLHOME = $(HOME)/ptr/mosml
MOSMLTOOLS = camlrunm $(MOSMLHOME)/tools
MOSMLC = mosmlc -c
MOSMLL = mosmlc
MOSMLLEX = mosmllex
MOSMLYACC = mosmlyac
HACK = perl -p -e ' $$_ =~ s/ [^ ]*\.ui//g; $$_ =~ s/^(([^ ]*\.)uo:.*)$$/\1\2ui/; '

TARGETS = Portable.uo Useful.uo Queue.uo Stream.uo Heap.uo Multiset.uo Html.uo \
          Stringmap.uo Stringset.uo Parser.uo Image.uo Sharing.uo Options.uo \
          Hashcons.uo

UNITS = -structure Portable Useful Queue Stream Heap Multiset Html \
                   Stringmap Stringset Parser Image Sharing Options \
                   Hashcons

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
	$(MOSMLTOOLS)/mosmldep $(UNITS) | $(HACK) >> Makefile

### DO NOT DELETE THIS LINE
Portable.ui: Portable.sig 
	$(MOSMLC) -structure Portable.sig 
Portable.uo: Portable.sml Portable.ui
	$(MOSMLC) -structure Portable.sml 
Useful.ui: Useful.sig 
	$(MOSMLC) -structure Useful.sig 
Useful.uo: Useful.sml Useful.ui
	$(MOSMLC) -structure Useful.sml 
Queue.ui: Queue.sig 
	$(MOSMLC) -structure Queue.sig 
Queue.uo: Queue.sml Queue.ui
	$(MOSMLC) -structure Queue.sml 
Stream.ui: Stream.sig 
	$(MOSMLC) -structure Stream.sig 
Stream.uo: Stream.sml Stream.ui
	$(MOSMLC) -structure \
    Stream.sml 
Heap.ui: Heap.sig 
	$(MOSMLC) -structure \
    Heap.sig 
Heap.uo: Heap.sml Heap.ui
	$(MOSMLC) -structure \
    Heap.sml 
Multiset.ui: Multiset.sig 
	$(MOSMLC) -structure \
    Multiset.sig 
Multiset.uo: Multiset.sml Multiset.ui
	$(MOSMLC) -structure \
    Multiset.sml 
Html.ui: Html.sig 
	$(MOSMLC) -structure \
    Html.sig 
Html.uo: Html.sml Html.ui
	$(MOSMLC) -structure \
    Html.sml 
Stringmap.ui: Stringmap.sig 
	$(MOSMLC) -structure \
    Stringmap.sig 
Stringmap.uo: Stringmap.sml Stringmap.ui
	$(MOSMLC) -structure \
    Stringmap.sml 
Stringset.ui: Stringset.sig 
	$(MOSMLC) -structure \
    Stringset.sig 
Stringset.uo: Stringset.sml Stringset.ui
	$(MOSMLC) -structure \
    \
    Stringset.sml 
Parser.ui: Parser.sig 
	$(MOSMLC) -structure \
    Parser.sig 
Parser.uo: Parser.sml Parser.ui
	$(MOSMLC) -structure \
    \
    Parser.sml 
Image.ui: Image.sig 
	$(MOSMLC) -structure \
    Image.sig 
Image.uo: Image.sml Image.ui
	$(MOSMLC) -structure \
    \
    Image.sml 
Sharing.ui: Sharing.sig 
	$(MOSMLC) -structure \
    \
    Sharing.sig 
Sharing.uo: Sharing.sml Sharing.ui
	$(MOSMLC) -structure \
    \
    Sharing.sml 
Options.ui: Options.sig 
	$(MOSMLC) -structure \
    \
    Options.sig 
Options.uo: Options.sml Options.ui
	$(MOSMLC) -structure \
    \
    Options.sml 
Hashcons.ui: Hashcons.sig 
	$(MOSMLC) -structure \
    \
    Hashcons.sig 
Hashcons.uo: Hashcons.sml Hashcons.ui
	$(MOSMLC) -structure \
    \
    Hashcons.sml 
