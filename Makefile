# Makefile for MUMPS for OSX, Solaris and linux (uses gnumake)
# see BSDmakefile for the various BSDs
# Copyright (c) Raymond Douglas Newman, 1999 - 2016
# with help from Sam Habiel

OSTYPE	= linux
CC	= gcc -g
LIBS	= -lm -lcrypt

EXTRA   = -O -fsigned-char -Wall -Iinclude -Imv1api -D_FILE_OFFSET_BITS=64 #-DNDEBUG=1 -DMV1_DLMALLOC=1
ifeq ($(MAKECMDGOALS),test)
EXTRA   = -O0 -g -fsigned-char -Wall -Iinclude -Imv1api -D_FILE_OFFSET_BITS=64
endif

ifeq ($(findstring solaris,$(OSTYPE)),solaris)
LIBS    = -lcrypt -lnsl -lsocket -lm
endif

ifeq ($(OSTYPE),linux)
LIBS   += -lrt
endif


ifeq ($(OSTYPE),darwin)
LIBS  = -lm
LIBS  += -framework CoreServices -framework DirectoryService -framework Security
EXTRA += -Wno-deprecated-declarations

endif

SUBDIRS=compile database init mv1api runtime seqio symbol util xcall

RM=rm -f

PROG    = mumps

COMOBJS	= 	compile/dollar.o \
		compile/eval.o \
		compile/localvar.o \
		compile/parse.o \
		compile/routine.o \
 		database/db_buffer.o \
		database/db_daemon.o \
		database/db_get.o \
		database/db_ic.o \
		database/db_kill.o \
		database/db_locate.o \
		database/db_locbuf.o \
		database/db_rbuf.o \
		database/db_tp.o \
		database/db_main.o \
		database/db_mount.o \
		database/db_rekey.o \
		database/db_set.o \
		database/db_uci.o \
		database/db_util.o \
		database/db_view.o \
		database/dgp.o \
		database/dgp_main.o \
		database/dgp_pipe.o \
		database/dgp_tp.o \
		database/dgp_link.o \
		database/dgp_sender.o \
		init/init_create.o \
		init/init_run.o \
		init/init_start.o \
		runtime/runtime_attn.o \
		runtime/runtime_buildmvar.o \
		runtime/runtime_debug.o \
		runtime/runtime_func.o \
		runtime/runtime_math.o \
		runtime/runtime_pattern.o \
		runtime/runtime_run.o \
		runtime/runtime_tp.o \
		runtime/runtime_ssvn.o \
		runtime/runtime_util.o \
		runtime/runtime_vars.o \
		runtime/dlmalloc.o \
		runtime/decnumber.o \
		seqio/SQ_Util.o \
		seqio/SQ_Signal.o \
		seqio/SQ_Device.o \
		seqio/SQ_File.o \
		seqio/SQ_Pipe.o \
		seqio/SQ_Seqio.o \
		seqio/SQ_Socket.o \
		seqio/SQ_Tcpip.o \
		symbol/symbol_new.o \
		symbol/symbol_util.o \
		util/util_key.o \
		util/util_lock.o \
		util/util_memory.o \
		util/util_routine.o \
                util/util_rwlock.o \
                util/util_usync.o \
		util/util_share.o \
		util/util_strerror.o \
		util/util_bswap.o \
		util/util_rle.o \
		util/util_trantab.o \
		xcall/xcall.o

LIBOBJS =       mv1api/mv1api_connect.o \
		mv1api/mv1api_glb.o \
		mv1api/mv1api_var.o

OBJS =          ${COMOBJS} \
		init/mumps.o

.c.o:
	${CC} ${EXTRA} -c $< -o $@

all: ${PROG} api_test

${PROG}: ${OBJS}
	${CC} ${EXTRA} -o ${PROG} ${OBJS} ${LIBS}
	rm -f darwin.rpath

darwin.rpath: ${PROG}
	install_name_tool -add_rpath /usr/local/lib ${PROG}
	touch darwin.rpath

libmv1api.a: ${COMOBJS} ${LIBOBJS}
	${AR} cru $@ ${COMOBJS} ${LIBOBJS}

test: ${OBJS}
	${CC} ${EXTRA} -o ${PROG} ${OBJS} ${LIBS}

api_test: api_test.o libmv1api.a
	${CC} ${EXTRA} -o $@ api_test.o libmv1api.a ${LIBS}

clean:
	rm -f ${OBJS} ${PROG} ${PROG}.core
	rm -f ${LIBOBJS} libmv1api.a api_test.o api_test
	rm -f tests/database-io tests/database-lock tests/database-ring tests/symbol-tree tests/symbol-benchmark tests/shared-memory-address

# Everything in one go; rebuilds from clean, see tests/test-all.py.
# make test-all [NANOMSG=prefix] [STABLE=/path/to/stable/mumps] [ONLY="..."]
NANOMSG ?= /usr/local
.PHONY: test-all
test-all:
	+MAKE='$(MAKE)' BASE_EXTRA='$(EXTRA)' BASE_LIBS='$(LIBS)' NANOMSG='$(NANOMSG)' \
	STABLE='$(STABLE)' ONLY='$(ONLY)' python3 tests/test-all.py

# Database regression uses disposable databases (including concurrent jobs).
.PHONY: test-database
test-database: ${PROG} libmv1api.a test-shared-memory
	${CC} ${EXTRA} -o tests/database-io tests/database-io.c libmv1api.a ${LIBS}
	./tests/database-io
	${CC} ${EXTRA} -o tests/database-lock tests/database-lock.c libmv1api.a ${LIBS}
	./tests/database-lock
	${CC} ${EXTRA} -o tests/database-ring tests/database-ring.c libmv1api.a ${LIBS}
	./tests/database-ring off
	./tests/database-ring on
	./tests/database-ring scan
	python3 tests/database-scan.py
	python3 tests/database-regression.py
	python3 tests/database-single-user.py
	python3 tests/database-local-buffer.py
	python3 tests/database-backup.py

# The API attaches while its requested address is already occupied.
.PHONY: test-shared-memory
test-shared-memory: ${PROG} libmv1api.a
	${CC} ${EXTRA} -o tests/shared-memory-address tests/shared-memory-address.c libmv1api.a ${LIBS}
	python3 tests/shared-memory-address.py

# Process-local symbol table regression; no database required for the C test.
.PHONY: test-symbol
test-symbol: ${PROG} libmv1api.a
	${CC} ${EXTRA} -o tests/symbol-tree tests/symbol-tree.c libmv1api.a ${LIBS}
	./tests/symbol-tree
	python3 tests/symbol-regression.py

.PHONY: benchmark-symbol
benchmark-symbol: libmv1api.a
	${CC} ${EXTRA} -o tests/symbol-benchmark tests/symbol-benchmark.c libmv1api.a ${LIBS}
	./tests/symbol-benchmark

# Documented language extension regressions; disposable database only.
.PHONY: test-extensions
test-extensions: ${PROG} libmv1api.a
	${CC} ${EXTRA} -o tests/extension-values tests/extension-values.c libmv1api.a ${LIBS}
	./tests/extension-values
	python3 tests/extensions-regression.py

# Compare this CSV against the same benchmark linked to the baseline library.
.PHONY: benchmark-bitvector
benchmark-bitvector: libmv1api.a
	${CC} ${EXTRA} -o tests/bitvector-benchmark tests/bitvector-benchmark.c libmv1api.a ${LIBS}
	./tests/bitvector-benchmark
