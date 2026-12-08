#!/bin/bash
# Convenience runner: generates a seed corpus (if missing) and starts the fuzzer.
# Any extra args are passed through to libFuzzer (e.g. -max_total_time=300).
set -euo pipefail
HERE=$(cd "$(dirname "$0")" && pwd)
STAGE="$HERE/stage_asan"
ARCH=$(perl -MConfig -e 'print $Config{archname}')
# The shared ASan runtime is libclang_rt.asan-<arch>.so in the per-target
# layout clang uses since about version 15, libclang_rt.asan.so before that.
# -print-file-name echoes a name it cannot find, so keep the first that
# resolves to a path.
RT=
for name in "libclang_rt.asan-$(uname -m).so" libclang_rt.asan.so; do
    RT=$(${CLANG:-clang} -print-file-name="$name")
    [ -e "$RT" ] && break
done
[ -e "$RT" ] || { echo "cannot find clang's shared ASan runtime" >&2; exit 1; }
RTDIR=$(dirname "$RT")

export PERL5LIB="$STAGE/lib/perl5/$ARCH:$STAGE/lib/perl5${PERL5LIB:+:$PERL5LIB}"
export LD_LIBRARY_PATH="$RTDIR${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
# allocator_may_return_null=1: a document may legitimately DECLARE a huge
# uncompressed/preallocation size; with max_uncompressed_size unset the decoder
# calls Newx under PL_nomemok and croaks on NULL. Letting the allocator return
# NULL keeps that a clean croak instead of an ASan abort, so fuzzing explores the
# real parse paths. Runaway is still bounded by -rss_limit_mb / -malloc_limit_mb.
export ASAN_OPTIONS="${ASAN_OPTIONS:-detect_leaks=0:allocator_may_return_null=1:abort_on_error=1}"

if [ ! -d "$HERE/corpus" ] || [ -z "$(ls -A "$HERE/corpus" 2>/dev/null)" ]; then
    echo ">> Generating seed corpus (needs Sereal::Encoder installed or in PERL5LIB)"
    perl "$HERE/gen_seeds.pl" "$HERE/corpus"
fi
mkdir -p "$HERE/corpus_run"
# ASan must be the first library loaded. Some toolchains link libstdc++
# ahead of it, so preload it for the fuzzer, not for this script.
LD_PRELOAD="$RT${LD_PRELOAD:+:$LD_PRELOAD}" exec "$HERE/fuzz_decode" -detect_leaks=0 -rss_limit_mb=2560 -malloc_limit_mb=2048 \
    "$@" "$HERE/corpus_run" "$HERE/corpus"
