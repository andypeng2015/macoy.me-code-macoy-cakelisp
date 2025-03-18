#!/bin/sh

CAKELISP_PROFILE_BIN=bin/cakelisp_profile
CC=g++
LINK=g++
TRACYDIR=/media/macoy/Preserve/dev/ut-select/Dependencies/tracy

# Optional: define -DPROFILE_LINEAR_ALLOCATOR to use a linear allocator instead of malloc

mkdir -p bin
$CC -g -c -O3 \
	-DPROFILE -DTRACY_ENABLE \
	src/Tokenizer.cpp \
	src/Evaluator.cpp \
	src/Utilities.cpp \
	src/FileUtilities.cpp \
	src/Converters.cpp \
	src/Writer.cpp \
	src/Generators.cpp \
	src/GeneratorHelpers.cpp \
	src/RunProcess.c \
	src/RunProcessHelpers.cpp \
	src/OutputPreambles.cpp \
	src/DynamicLoader.cpp \
	src/ModuleManager.cpp \
	src/Logging.cpp \
	src/Build.cpp \
	src/Metadata.cpp \
	src/Main.cpp \
	-DUNIX \
	-I$TRACYDIR/public \
	-I$TRACYDIR/public/tracy \
	$TRACYDIR/public/TracyClient.cpp  || exit $?
# Need -ldl for dynamic loading, --export-dynamic to let compile-time functions resolve to
# Cakelisp symbols
$LINK -o $CAKELISP_PROFILE_BIN *.o -ldl -pthread -Wl,--export-dynamic || exit $?
rm *.o
echo "Cakelisp successfully built. Use ./bin/cakelisp_profile to build your files"
