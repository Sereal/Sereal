#!/bin/sh
# Build the Objective-C port and its tests from the command line, then run them.
# usage: build.sh OUTDIR
# On macOS this needs only the Xcode command line tools. On Linux it needs a
# clang-built GNUstep (libobjc2 + gnustep-base); set GNUSTEP_SH to its
# GNUstep.sh if gnustep-config is not on PATH. Both need zlib; libzstd is used
# when pkg-config or a test compile with $CPPFLAGS and $LDFLAGS finds it.
set -e
OUT=${1:?usage: build.sh OUTDIR}
HERE=$(cd "$(dirname "$0")" && pwd)
SRC=$HERE/..
if [ "$(uname)" = Darwin ]; then
    FLAGS="-fobjc-arc -fblocks -Wall"
    LIBS="-framework Foundation -lz"
else
    if [ -n "$GNUSTEP_SH" ]; then . "$GNUSTEP_SH"; fi
    FLAGS="$(gnustep-config --objc-flags) -fobjc-arc -fblocks -Wall"
    LIBS="$(gnustep-config --base-libs) -lz"
fi
mkdir -p "$OUT"
# zstd is optional: without it the decoder reports zstd documents as unsupported.
# Set SRL_ZSTD=no to build without it even when it is installed.
if [ "$SRL_ZSTD" != no ]; then
    if pkg-config --exists libzstd 2>/dev/null; then
        FLAGS="$FLAGS -DSRL_HAVE_ZSTD $(pkg-config --cflags libzstd)"
        LIBS="$LIBS $(pkg-config --libs libzstd)"
    elif printf '#include <zstd.h>\nint main(void) { return ZSTD_versionNumber() == 0; }\n' |
            clang $CPPFLAGS -x c - $LDFLAGS -lzstd -o "$OUT/zstd_probe" 2>/dev/null; then
        FLAGS="$FLAGS -DSRL_HAVE_ZSTD $CPPFLAGS"
        LIBS="$LIBS $LDFLAGS -lzstd"
    fi
fi
case "$FLAGS" in
    *SRL_HAVE_ZSTD*) echo "zstd: yes" ;;
    *) echo "zstd: no" ;;
esac
for f in SrlDecoder SrlEncoder SrlObject SrlAdditions Sereal; do
    clang $FLAGS -I"$SRC/Sereal" -I"$SRC" -I"$SRC/snappy" -c "$SRC/Sereal/$f.m" -o "$OUT/$f.o"
done
for f in csnappy_compress csnappy_decompress; do
    clang -O2 -Wall -I"$SRC/snappy" -c "$SRC/snappy/$f.c" -o "$OUT/$f.o"
done
clang $FLAGS -I"$HERE" -I"$SRC/Sereal" -I"$SRC" -c "$SRC/SerealTest/SerealTest.m" -o "$OUT/SerealTest.o"
clang $FLAGS -I"$HERE" -c "$HERE/run_tests.m" -o "$OUT/run_tests.o"
OBJS=""
for f in SrlDecoder SrlEncoder SrlObject SrlAdditions Sereal csnappy_compress csnappy_decompress SerealTest run_tests; do
    OBJS="$OBJS $OUT/$f.o"
done
clang $OBJS -o "$OUT/run_tests" $LIBS
cd "$SRC" && "$OUT/run_tests"
