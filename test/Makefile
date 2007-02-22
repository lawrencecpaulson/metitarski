###############################################################################
# MAKEFILE FOR THE METIS FIRST-ORDER PROVER
# Copyright (c) 2001-2004 Joe Hurd, distributed under the GNU GPL version 2
###############################################################################

MOSML=mosml -quietdec -I ../src/pre -I ../src/basic -I ../src/fol -I ../src/omega -I ../src/metis

TMPFILE1=/tmp/test-make-file1
TMPFILE2=/tmp/test-make-file2

all: result diff

clean:
	rm -f result native-result

world: clean all

diff:
	@grep -v 'User: ' <result.ok >$(TMPFILE1)
	@grep -v 'User: ' <result >$(TMPFILE2)
	@diff -c $(TMPFILE1) $(TMPFILE2)
	@rm -f $(TMPFILE1) $(TMPFILE2)

result: test.sml ../src/metis
	rm -f result
	$(MOSML) <test.sml 2>&1 | tee result

native: native-result native-diff

native-diff:
	@grep -v 'User: ' <result.ok >$(TMPFILE1)
	@grep -v 'User: ' <native-result >$(TMPFILE2)
	@diff -c $(TMPFILE1) $(TMPFILE2)
	@rm -f $(TMPFILE1) $(TMPFILE2)

native-result: ../bin/selftest
	rm -f native-result
	(../bin/selftest ; echo) | tee native-result
