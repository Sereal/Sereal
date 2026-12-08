#ifndef SRL_COMMON_H_
#define SRL_COMMON_H_

#include "srl_inline.h"
#include <string.h>
#include <float.h>

/* Legacy quadmath packets use the host byte order for their complete
 * binary128 payload. Reversing its bytes on a big-endian host normalizes
 * that payload for the portable converter. This operation is symmetric,
 * and callers provide separate source and destination storage. FLOAT and
 * DOUBLE use the layout-aware helpers in srl_float.h because their word
 * order need not follow integer byte order. */
SRL_STATIC_INLINE void
srl_copy_little_endian(U8 *dst, const U8 *src, STRLEN len)
{
#if BYTEORDER == 0x4321 || BYTEORDER == 0x87654321
    STRLEN i;
    for (i = 0; i < len; i++)
        dst[i] = src[len - 1 - i];
#else
    memcpy(dst, src, len);
#endif
}

#define SRL_UNKNOWN_OPTION_POLICY_WARN   0
#define SRL_UNKNOWN_OPTION_POLICY_DIE    1
#define SRL_UNKNOWN_OPTION_POLICY_IGNORE 2

SRL_STATIC_INLINE U8
srl_parse_unknown_option_policy(pTHX_ const char *policy, STRLEN len,
                                const char *source)
{
    if (len == sizeof("warn") - 1 && memEQ(policy, "warn", len))
        return SRL_UNKNOWN_OPTION_POLICY_WARN;
    if (len == sizeof("die") - 1 && memEQ(policy, "die", len))
        return SRL_UNKNOWN_OPTION_POLICY_DIE;
    if (len == sizeof("ignore") - 1 && memEQ(policy, "ignore", len))
        return SRL_UNKNOWN_OPTION_POLICY_IGNORE;
    croak("Invalid %s; expected 'warn', 'die', or 'ignore'", source);
    return SRL_UNKNOWN_OPTION_POLICY_WARN; /* not reached */
}

SRL_STATIC_INLINE U8
srl_get_unknown_option_policy(pTHX_ SV *option_value, const char *module_policy_var)
{
    SV *value = option_value;
    STRLEN len;
    const char *policy;

    if (value && SvGMAGICAL(value))
        SvGETMAGIC(value);
    if (value && SvOK(value)) {
        policy = SvPVbyte(value, len);
        return srl_parse_unknown_option_policy(aTHX_ policy, len, "unknown_option_policy");
    }

    value = get_sv(module_policy_var, 0);
    if (value && SvGMAGICAL(value))
        SvGETMAGIC(value);
    if (value && SvOK(value)) {
        policy = SvPVbyte(value, len);
        return srl_parse_unknown_option_policy(aTHX_ policy, len, module_policy_var);
    }

    value = get_sv("Sereal::UnknownOptionPolicy", 0);
    if (value && SvGMAGICAL(value))
        SvGETMAGIC(value);
    if (value && SvOK(value)) {
        policy = SvPVbyte(value, len);
        return srl_parse_unknown_option_policy(aTHX_ policy, len, "$Sereal::UnknownOptionPolicy");
    }

    return SRL_UNKNOWN_OPTION_POLICY_WARN;
}

/* Constructors collect unknown names during their option loop, then resolve
 * the policy once all supplied options (including the policy itself) are read. */
SRL_STATIC_INLINE void
srl_handle_unknown_option_keys(pTHX_ AV *keys, SV *policy_value,
                                const char *module, const char *module_policy_var)
{
    U8 policy = srl_get_unknown_option_policy(aTHX_ policy_value, module_policy_var);
    if (keys && av_len(keys) >= 0 && policy != SRL_UNKNOWN_OPTION_POLICY_IGNORE) {
        SV *key_list = sv_2mortal(newSVpvs(""));
        SSize_t i;
        for (i = 0; i <= av_len(keys); i++) {
            SV **key = av_fetch(keys, i, 0);
            if (i)
                sv_catpvs(key_list, ", ");
            sv_catpvs(key_list, "'");
            sv_catsv(key_list, *key);
            sv_catpvs(key_list, "'");
        }
        if (policy == SRL_UNKNOWN_OPTION_POLICY_DIE)
            croak("Unknown option keys passed to %s: %s", module, SvPV_nolen(key_list));
        warn("Unknown option keys passed to %s: %s", module, SvPV_nolen(key_list));
    }
}

/* inspired by JSON::XS code */
#if __GNUC__ >= 3
# define expect(expr,value) __builtin_expect((expr), (value))
#else
# define expect(expr,value) (expr)
#endif

#define expect_false(expr) expect((expr) != 0, 0)
#define expect_true(expr)  expect((expr) != 0, 1)

#define HAS_LONG_FLOAT (sizeof(NV) > sizeof(double))

#if defined(_M_IX86) || defined(_M_X64) || defined(__i386__) || defined(__i386) || defined(__i486__) || defined(__i486) || defined(i386) || defined(__ia64__) || defined(__x86_64__) || defined(__x86_64)
/* SRL_X86_OR_X64_CPU is only used to help set the below macros. */
#define SRL_X86_OR_X64_CPU
#endif

#ifndef SRL_USE_ALIGNED_LOADS_AND_STORES

#ifdef __hpux
/* HP-UX runs on Itanium but has strict alignment so we check it first. */
#define SRL_USE_ALIGNED_LOADS_AND_STORES 1
#elif defined(SRL_X86_OR_X64_CPU)
/* Set SRL_USE_ALIGNED_LOADS_AND_STORES to 0 on CPU's that permit efficient integer loads and stores from unaligned addresses. */
#define SRL_USE_ALIGNED_LOADS_AND_STORES 0
#else
/* When in doubt use aligned loads and stores */
#define SRL_USE_ALIGNED_LOADS_AND_STORES 1
#endif

#endif


/* In x86 one can try to enforce strict alignment in runtime.
 *
 * Setting the CPU flag bit 18 (called "AC", aligment check) in
 * the "EFLAGS" (user-settable) causes unaligned access traps but
 * only iff the system register CR0 (only system-settable, usually done
 * (or not) during kernel boot) has the same bit set (there called "AM",
 * alignment mask).  If both flags are not set, the strict alignment
 * traps (silently) do not happen.
 *
 * The Linux kernel and the Solarix x86 set the "AM".  The Windows and
 * OS X do not.  The *BSD behavior is unknown, though suspecting they do.
 *
 * http://en.wikipedia.org/wiki/Control_register
 * http://en.wikipedia.org/wiki/FLAGS_register_(computing)
 */
#ifdef SRL_X86_OR_X64_CPU
#  if defined(__x86_64__) || defined(__x86_64)
#    define SRL_TRY_ENABLE_STRICT_ALIGN() asm("pushf\norl $0x40000, (%rsp)\npopf")
#  elif defined(__i386__) || defined(__i386)
#    define SRL_TRY_ENABLE_STRICT_ALIGN() asm("pushf\norl $0x40000, (%esp)\npopf")
#  endif
#else
#  define SRL_TRY_ENABLE_STRICT_ALIGN() (void)0
#endif

/* define constant for other code to use in preallocations or buffer space
 * assertions */
#define SRL_MAX_VARINT_LENGTH 11


/* perl 5.25 op_sibling renaming related compat macros. Should probably
 * live in ppport or so. */

#ifndef OpSIBLING
# define OpSIBLING(op) ((op)->op_sibling)
#endif

#ifndef OpHAS_SIBLING
# define OpHAS_SIBLING(op) ((op)->op_sibling != NULL)
#endif

/* This is completely opting out, sigh */
#ifndef op_parent
# undef OpLASTSIB_set
# undef OpMORESIB_set
# define op_parent(op) NULL
# define OpMORESIB_set(op, sib) ((op)->op_sibling = (sib))
# define OpLASTSIB_set(op, parent) ((op)->op_sibling = NULL)
#endif


/* Scale a default recursion limit to the stack of the calling thread.
 *
 * The encoder and decoder recurse once or more per nesting level, so a
 * depth limit only prevents a crash when the stack can hold that many
 * levels. Elsewhere the default stack (8 MB on Linux and macOS) holds the
 * default limits, but a stock Windows perl.exe reserves 1 MB, which an
 * MSVC Debug build exhausts after one to two thousand levels.
 *
 * On Windows, measure the thread's reserved stack and cap the limit at
 * what it can hold, assuming SRL_STACK_BYTES_PER_LEVEL bytes per level and
 * keeping SRL_STACK_RESERVE bytes for the caller and for callbacks. Only
 * defaults go through here: an explicit max_recursion_depth is the
 * caller's to size.
 *
 * An object may be used from threads with different stacks, for example
 * one created in the main thread and cloned into a thread started with a
 * small stack_size, so the limit is checked again on each call. Only the
 * stack base, read from the thread information block, is compared; the
 * VirtualQuery call that sizes the stack runs when it changes. */
#ifndef SRL_STACK_BYTES_PER_LEVEL
#   define SRL_STACK_BYTES_PER_LEVEL 1024
#endif
#ifndef SRL_STACK_RESERVE
#   define SRL_STACK_RESERVE (128 * 1024)
#endif
#define SRL_STACK_MIN_DEPTH 64

#if defined(_WIN32) && !defined(__CYGWIN__)
/* perl.h has included <windows.h> through win32.h */

static UV
srl_stack_limited_depth(UV depth)
{
    MEMORY_BASIC_INFORMATION mbi;
    NT_TIB *tib = (NT_TIB *)NtCurrentTeb();
    char *top, *bottom;
    UV size, fits;

    /* StackBase is the top of the stack; the reservation's allocation base
     * is its bottom, however much of it is committed so far. */
    if (!tib || !VirtualQuery((LPCVOID)&mbi, &mbi, sizeof(mbi)))
        return depth;
    top = (char *)tib->StackBase;
    bottom = (char *)mbi.AllocationBase;
    if (top <= bottom)
        return depth;
    size = (UV)(top - bottom);
    if (size <= SRL_STACK_RESERVE)
        return SRL_STACK_MIN_DEPTH < depth ? SRL_STACK_MIN_DEPTH : depth;
    fits = (size - SRL_STACK_RESERVE) / SRL_STACK_BYTES_PER_LEVEL;
    if (fits < SRL_STACK_MIN_DEPTH)
        fits = SRL_STACK_MIN_DEPTH;
    return fits < depth ? fits : depth;
}

/* Set *limit from default_depth for the calling thread's stack, unless
 * default_depth is 0 (an explicit limit) or *stack_base shows the limit
 * was already computed for this stack. */
static void
srl_refresh_stack_limit(UV default_depth, void **stack_base, UV *limit)
{
    NT_TIB *tib = (NT_TIB *)NtCurrentTeb();
    void *base = tib ? tib->StackBase : NULL;

    if (!default_depth || (base && base == *stack_base))
        return;
    *limit = srl_stack_limited_depth(default_depth);
    *stack_base = base;
}
#else
#define srl_stack_limited_depth(depth) (depth)
#define srl_refresh_stack_limit(default_depth, stack_base, limit) ((void)0)
#endif

#endif
