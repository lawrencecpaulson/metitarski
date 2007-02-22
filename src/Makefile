###############################################################################
# MAKEFILE FOR THE METIS FIRST-ORDER PROVER
# Copyright (c) 2001-2004 Joe Hurd, distributed under the GNU GPL version 2
###############################################################################

.PHONY: all clean world

all:
	cd pre   ; $(MAKE)
	cd basic ; $(MAKE)
	cd omega ; $(MAKE)
	cd fol   ; $(MAKE)
	cd metis ; $(MAKE)

clean:
	cd pre   ; $(MAKE) clean
	cd basic ; $(MAKE) clean
	cd omega ; $(MAKE) clean
	cd fol   ; $(MAKE) clean
	cd metis ; $(MAKE) clean
	cd app   ; $(MAKE) clean

world: clean all
