/* Must be defined before including Perl header files or we slow down by 2x! */
#define PERL_NO_GET_CONTEXT

#define NEED_newSV_type
#include "EXTERN.h"
#include "perl.h"
#include "XSUB.h"

#include "ppport.h"

#include "srl_common.h"
#include "srl_decoder.h"
#include "srl_protocol.h"
#include "srl_siphash.h"

/* new() marks its handle; a blessed integer from elsewhere is not one. */
static MGVTBL srl_handle_vtbl;
static int
srl_is_handle(SV *sv)
{
    MAGIC *mg;
    if (SvTYPE(sv) < SVt_PVMG)
        return 0;
    for (mg = SvMAGIC(sv); mg; mg = mg->mg_moremagic)
        if (mg->mg_type == PERL_MAGIC_ext && mg->mg_virtual == &srl_handle_vtbl)
            return 1;
    return 0;
}
#define SRL_IS_HANDLE(sv) srl_is_handle(sv)

#ifndef GvCV_set
# define GvCV_set(gv, cv) (GvCV(gv) = (cv))
#endif

#ifndef PERL_ARGS_ASSERT_CROAK_XS_USAGE
#define PERL_ARGS_ASSERT_CROAK_XS_USAGE assert(cv); assert(params)

/* prototype to pass -Wmissing-prototypes */
STATIC void
S_croak_xs_usage(pTHX_ const CV *const cv, const char *const params);

STATIC void
S_croak_xs_usage(pTHX_ const CV *const cv, const char *const params)
{
    const GV *const gv = CvGV(cv);

    PERL_ARGS_ASSERT_CROAK_XS_USAGE;

    if (gv) {
        const char *const gvname = GvNAME(gv);
        const HV *const stash = GvSTASH(gv);
        const char *const hvname = stash ? HvNAME(stash) : NULL;

        if (hvname)
            Perl_croak_nocontext("Usage: %s::%s(%s)", hvname, gvname, params);
        else
            Perl_croak_nocontext("Usage: %s(%s)", gvname, params);
    } else {
        /* Pants. I don't think that it should be possible to get here. */
        Perl_croak_nocontext("Usage: CODE(0x%"UVxf")(%s)", PTR2UV(cv), params);
    }
}

#ifdef PERL_IMPLICIT_CONTEXT
#define croak_xs_usage(a,b)     S_croak_xs_usage(aTHX_ a,b)
#else
#define croak_xs_usage          S_croak_xs_usage
#endif

#endif


#if defined(cv_set_call_checker) && defined(XopENTRY_set)
# define USE_CUSTOM_OPS 1
#else
# define USE_CUSTOM_OPS 0
#endif

#define OPOPT_DO_BODY       (1<<0)
#define OPOPT_DO_HEADER     (1<<1)
#define OPOPT_OFFSET        (1<<2)
#define OPOPT_OUTARG_BODY   (1<<3)
#define OPOPT_OUTARG_HEADER (1<<4)
#define OPOPT_LOOKS_LIKE    (1<<5)
#define OPOPT_CHECKSUM      (1<<6)
#define OPOPT_VALIDATE_CHECKSUM (1<<7)

static void
THX_pp1_checksum(pTHX_ U8 opopt, U8 arity)
{
    const int validate = (opopt & OPOPT_VALIDATE_CHECKSUM) != 0;
    const int want_result = GIMME_V != G_VOID;
    SV *src, *key = NULL, *offset_sv = NULL, *result;
    UV offset;
    dSP;
    if (arity == 3 || (!validate && arity == 2))
        offset_sv = POPs;
    if (validate && arity >= 2)
        key = POPs;
    src = POPs;
    PUTBACK;
    offset = offset_sv ? SvUV(offset_sv) : 0;
    result = validate
        ? boolSV(srl_validate_sereal_checksum(aTHX_ src, key, offset))
        : sv_2mortal(srl_get_sereal_checksum(aTHX_ src, offset));
    SPAGAIN;
    if (want_result)
        XPUSHs(result);
    PUTBACK;
}

#define pp1_sereal_decode(opopt) THX_pp1_sereal_decode(aTHX_ opopt)
static void
THX_pp1_sereal_decode(pTHX_ U8 opopt)
{
    bool need_retvalue = GIMME_V != G_VOID;
    SV *decoder_ref_sv, *decoder_sv, *src_sv;
    UV offset;
    SV *body_into, *header_into;
    srl_decoder_t *decoder;
    char *stash_name;
    SV *retvalue = NULL;
    dSP;

    header_into = expect_false(opopt & OPOPT_OUTARG_HEADER)
                  ? POPs
                  : expect_false(opopt & OPOPT_DO_HEADER) ? sv_newmortal() : NULL;
    body_into = expect_false(opopt & OPOPT_OUTARG_BODY)
                ? POPs
                : expect_true(opopt & OPOPT_DO_BODY) ? sv_newmortal() : NULL;

    offset = expect_false(opopt & OPOPT_OFFSET) ? SvUVx(POPs) : 0;
    src_sv = POPs;
    decoder_ref_sv = POPs;
    PUTBACK;

    if (!expect_true(
          decoder_ref_sv &&
          SvROK(decoder_ref_sv) &&
          (decoder_sv = SvRV(decoder_ref_sv)) &&
          SvOBJECT(decoder_sv) &&
          (stash_name = HvNAME(SvSTASH(decoder_sv))) &&
          !strcmp(stash_name, "Sereal::Decoder") &&
          SRL_IS_HANDLE(decoder_sv)
       ))
    {
        croak("handle is not a Sereal::Decoder handle");
    }

    decoder = (srl_decoder_t *)SvIV(decoder_sv);

    /* The decode needs its own scope. srl_begin_decoding() registers a
     * savestack destructor holding a raw srl_decoder_t *, and perl unwinds the
     * savestack at the end of the enclosing *scope* but runs FREETMPS at the end
     * of the enclosing *statement* -- statement first. So without this, a
     * decoder released before the scope ended, as in
     * sereal_decode_with_object(Sereal::Decoder->new, $doc), was freed by
     * DESTROY and the destructor then ran on freed memory.
     *
     * No SAVETMPS/FREETMPS: body_into, header_into and srl_begin_decoding()'s
     * copy of a utf8 source are mortal and must survive. */
    ENTER;
    /* A callback may clear the variable holding this handle. Retain its
     * referent, which owns the C decoder, until decode cleanup has run. */
    SAVEFREESV(SvREFCNT_inc(decoder_sv));
    if (expect_true(opopt & OPOPT_DO_BODY)) {
        if (opopt & OPOPT_DO_HEADER) {
             srl_decode_all_into(aTHX_ decoder, src_sv, header_into,
                                 body_into, offset);
        } else {
            srl_decode_into(aTHX_ decoder, src_sv, body_into, offset);
        }
    } else {
        srl_decode_header_into(aTHX_ decoder, src_sv, header_into, offset);
    }

    /* Take our own references to the outputs before LEAVE. The decode holds
     * caller-supplied outputs on the savestack, and a THAW callback may have
     * dropped their other owner, so LEAVE can release their last reference.
     * The return value must not depend on it. */
    if (expect_true(need_retvalue)) {
        if (expect_true(opopt & OPOPT_DO_BODY)) {
            if (opopt & OPOPT_DO_HEADER) {
                AV *retav = newAV();
                retvalue = sv_2mortal(newRV_noinc((SV*)retav));
                av_extend(retav, 1);
                av_store(retav, 0, SvREFCNT_inc(header_into));
                av_store(retav, 1, SvREFCNT_inc(body_into));
            } else {
                retvalue = sv_2mortal(SvREFCNT_inc_simple_NN(body_into));
            }
        } else {
            retvalue = sv_2mortal(SvREFCNT_inc_simple_NN(header_into));
        }
    }
    LEAVE;

    if (expect_true(need_retvalue)) {
        SPAGAIN;
        XPUSHs(retvalue);
        PUTBACK;
    }
}

#define pp1_looks_like_sereal() THX_pp1_looks_like_sereal(aTHX)
static void
THX_pp1_looks_like_sereal(pTHX)
{
    dSP;
    SV *data= TOPs;
    /* Should this be SvPOK()? Or better yet, check if it's *really* a string pointer: SvPOKp(data). After all
       the serialization format is a string and anything otherwise would not look sereal. */
    if ( SvOK(data) ) {
        STRLEN len;
        char *strdata= SvPV(data, len);
        IV ret= srl_validate_header_version_pv_len(aTHX_ strdata, len);
        if ( ret < 0 ) {
            SETs(&PL_sv_no);
        } else {
            SETs(sv_2mortal(newSViv(ret & SRL_PROTOCOL_VERSION_MASK)));
        }
    } else {
        SETs(&PL_sv_no);
    }
}

#if USE_CUSTOM_OPS

/* Custom ops bypass the XSUB compatibility wrapper. Keep their arguments
 * alive and give their results stack references on RC-stack Perls. */
#ifdef PERL_RC_STACK
# define SRL_PP(name, nargs) XSPP_wrapped(name, nargs, 0)
#else
# define SRL_PP(name, nargs) static OP *name(pTHX)
#endif

SRL_PP(THX_pp_sereal_decode,
       2 + !!(PL_op->op_private & OPOPT_OFFSET)
         + !!(PL_op->op_private & OPOPT_OUTARG_BODY)
         + !!(PL_op->op_private & OPOPT_OUTARG_HEADER))
{
    pp1_sereal_decode(PL_op->op_private);
    return NORMAL;
}

SRL_PP(THX_pp_looks_like_sereal, 1)
{
    pp1_looks_like_sereal();
    return NORMAL;
}

/* These two must not compile to the same code. Custom op names are looked
 * up by pp address, and MSVC Release links with /OPT:ICF, which merges
 * identical functions into one address; both ops then reported the name
 * registered last. Each one fixes its own validate bit, which op_private
 * already carries, so the bodies differ without changing what they do. */
SRL_PP(THX_pp_get_sereal_checksum, PL_op->op_private & 3)
{
    THX_pp1_checksum(aTHX_ (U8)(PL_op->op_private & ~OPOPT_VALIDATE_CHECKSUM),
                     PL_op->op_private & 3);
    return NORMAL;
}

SRL_PP(THX_pp_validate_sereal_checksum, PL_op->op_private & 3)
{
    THX_pp1_checksum(aTHX_ (U8)(PL_op->op_private | OPOPT_VALIDATE_CHECKSUM),
                     PL_op->op_private & 3);
    return NORMAL;
}

static OP *
THX_ck_entersub_args_sereal_decoder(pTHX_ OP *entersubop, GV *namegv, SV *ckobj)
{

   /* pull apart a standard entersub op tree */

    CV *cv = (CV*)ckobj;
    I32 cv_private = CvXSUBANY(cv).any_i32;
    U8 opopt = cv_private & 0xff;
    U8 min_arity = (cv_private >> 8) & 0xff;
    U8 max_arity = (cv_private >> 16) & 0xff;
    OP *pushop, *firstargop, *cvop, *lastargop, *argop, *newop;
    int arity;

    /* Walk the OP structure under the "entersub" to validate that we
     * can use the custom OP implementation. */

    entersubop = ck_entersub_args_proto(entersubop, namegv, (SV*)cv);
    pushop = cUNOPx(entersubop)->op_first;
    if ( ! OpHAS_SIBLING(pushop) )
        pushop = cUNOPx(pushop)->op_first;
    firstargop = OpSIBLING(pushop);

    for (cvop = firstargop; OpHAS_SIBLING(cvop); cvop = OpSIBLING(cvop)) ;

    lastargop = pushop;
    for (
        arity = 0, lastargop = pushop, argop = firstargop;
        argop != cvop;
        lastargop = argop, argop = OpSIBLING(argop)
    ){
        arity++;
    }

    if (expect_false(arity < min_arity || arity > max_arity))
        return entersubop;

    /* If we get here, we can replace the entersub with a suitable
     * custom OP. */

    if (opopt & OPOPT_CHECKSUM) {
        opopt |= arity;
    } else {
    if (arity > min_arity && (opopt & OPOPT_DO_BODY)) {
        opopt |= OPOPT_OUTARG_BODY;
        min_arity++;
    }

    if (arity > min_arity)
        opopt |= OPOPT_OUTARG_HEADER;
    }

#ifdef op_sibling_splice
    /* op_sibling_splice is new in 5.31 and we have to do things differenly */
    PERL_UNUSED_VAR(lastargop); /* only the older-perl branch needs it */

    /* cut out all ops between the pushmark and the RV2CV */
    op_sibling_splice(NULL, pushop, arity, NULL);
    /* then throw everything else out */
    op_free(entersubop);
    newop = newUNOP(OP_NULL, 0, NULL);

#else

    OpMORESIB_set(pushop, cvop);
    OpLASTSIB_set(lastargop, op_parent(lastargop));
    op_free(entersubop);
    newop = newUNOP(OP_NULL, 0, firstargop);

#endif

    newop->op_type    = OP_CUSTOM;
    newop->op_private = opopt;
    newop->op_ppaddr = opopt & OPOPT_CHECKSUM
        ? (opopt & OPOPT_VALIDATE_CHECKSUM ? THX_pp_validate_sereal_checksum : THX_pp_get_sereal_checksum)
        : (opopt & OPOPT_LOOKS_LIKE ? THX_pp_looks_like_sereal : THX_pp_sereal_decode);

#ifdef op_sibling_splice

    /* attach the spliced-out args as children of the custom op, while
     * deleting the stub op created by newUNOP() */
    op_free(op_sibling_splice(newop, NULL, 1, firstargop));

#endif

    return newop;
}

#endif /* USE_CUSTOM_OPS */

static void
THX_xsfunc_checksum(pTHX_ CV *cv)
{
    dMARK;
    dSP;
    SSize_t arity = SP - MARK;
    I32 cv_private = CvXSUBANY(cv).any_i32;
    U8 opopt = cv_private & 0xff;
    U8 max_arity = (cv_private >> 16) & 0xff;
    if (arity < 1 || arity > max_arity)
        croak_xs_usage(cv, opopt & OPOPT_VALIDATE_CHECKSUM ? "packet [, key [, offset]]" : "packet [, offset]");
    THX_pp1_checksum(aTHX_ opopt, (U8)arity);
}

static void
THX_xsfunc_sereal_decode(pTHX_ CV *cv)
{
    dMARK;
    dSP;
    SSize_t arity = SP - MARK;
    I32 cv_private = CvXSUBANY(cv).any_i32;
    U8 opopt = cv_private & 0xff;
    U8 min_arity = (cv_private >> 8) & 0xff;
    U8 max_arity = (cv_private >> 16) & 0xff;

    if (arity < min_arity || arity > max_arity)
        croak("bad Sereal decoder usage");
    if (arity > min_arity && (opopt & OPOPT_DO_BODY)) {
        opopt |= OPOPT_OUTARG_BODY;
        min_arity++;
    }
    if (arity > min_arity)
        opopt |= OPOPT_OUTARG_HEADER;

    pp1_sereal_decode(opopt);
}

static void
THX_xsfunc_looks_like_sereal(pTHX_ CV *cv)
{
    dMARK;
    dSP;
    SSize_t arity = SP - MARK;
    I32 cv_private = CvXSUBANY(cv).any_i32;
    U8 max_arity = (cv_private >> 16) & 0xff;

    if (arity < 1 || arity > max_arity)
        croak_xs_usage(cv, max_arity == 1 ? "data" : "[invocant,] data");
    if(arity == 2) {
        SV *data = POPs;
        SETs(data);
        PUTBACK;
    }
    pp1_looks_like_sereal();
}

#define MY_CXT_KEY "Sereal::Decoder::_stash" XS_VERSION

typedef struct {
    sv_with_hash options[SRL_DEC_OPT_COUNT];
    U8 known_option_heads[SRL_OPTION_INDEX_BUCKETS];
    U8 known_option_next[SRL_DEC_OPT_COUNT];
} my_cxt_t;

START_MY_CXT

static void
srl_init_my_cxt(pTHX)
{
    dMY_CXT;
    Zero(MY_CXT.known_option_heads, SRL_OPTION_INDEX_BUCKETS, U8);
    Zero(MY_CXT.known_option_next, SRL_DEC_OPT_COUNT, U8);
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_ALIAS_SMALLINT,             SRL_DEC_OPT_STR_ALIAS_SMALLINT             );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_ALIAS_VARINT_UNDER,         SRL_DEC_OPT_STR_ALIAS_VARINT_UNDER         );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_DESTRUCTIVE_INCREMENTAL,    SRL_DEC_OPT_STR_DESTRUCTIVE_INCREMENTAL    );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_MAX_NUM_HASH_ENTRIES,       SRL_DEC_OPT_STR_MAX_NUM_HASH_ENTRIES       );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_MAX_RECURSION_DEPTH,        SRL_DEC_OPT_STR_MAX_RECURSION_DEPTH        );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_NO_BLESS_OBJECTS,           SRL_DEC_OPT_STR_NO_BLESS_OBJECTS           );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_REFUSE_OBJECTS,             SRL_DEC_OPT_STR_REFUSE_OBJECTS             );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_REFUSE_SNAPPY,              SRL_DEC_OPT_STR_REFUSE_SNAPPY              );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_REFUSE_ZLIB,                SRL_DEC_OPT_STR_REFUSE_ZLIB                );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_SET_READONLY,               SRL_DEC_OPT_STR_SET_READONLY               );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_SET_READONLY_SCALARS,       SRL_DEC_OPT_STR_SET_READONLY_SCALARS       );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_USE_UNDEF,                  SRL_DEC_OPT_STR_USE_UNDEF                  );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_VALIDATE_UTF8,              SRL_DEC_OPT_STR_VALIDATE_UTF8              );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_REFUSE_ZSTD,                SRL_DEC_OPT_STR_REFUSE_ZSTD                );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_MAX_NUM_ARRAY_ENTRIES,      SRL_DEC_OPT_STR_MAX_NUM_ARRAY_ENTRIES      );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_MAX_STRING_LENGTH,          SRL_DEC_OPT_STR_MAX_STRING_LENGTH          );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_MAX_UNCOMPRESSED_SIZE,      SRL_DEC_OPT_STR_MAX_UNCOMPRESSED_SIZE      );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_NO_THAW_OBJECTS,            SRL_DEC_OPT_STR_NO_THAW_OBJECTS            );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_THAW_ALLOW_CLASSES,         SRL_DEC_OPT_STR_THAW_ALLOW_CLASSES         );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_ALLOWED_CLASSES,            SRL_DEC_OPT_STR_ALLOWED_CLASSES            );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_PARANOID,                   SRL_DEC_OPT_STR_PARANOID                   );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_ALLOW_CLASSES,              SRL_DEC_OPT_STR_ALLOW_CLASSES              );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_TRACK_CLASSES,              SRL_DEC_OPT_STR_TRACK_CLASSES              );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_THAW_DENY_ACTION,           SRL_DEC_OPT_STR_THAW_DENY_ACTION           );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_CHECKSUM_KEY_V1,            SRL_DEC_OPT_STR_CHECKSUM_KEY_V1            );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_CHECKSUM_KEY_V2,            SRL_DEC_OPT_STR_CHECKSUM_KEY_V2            );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_CHECKSUM_KEY_V3,            SRL_DEC_OPT_STR_CHECKSUM_KEY_V3            );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_CHECKSUM_POLICY,            SRL_DEC_OPT_STR_CHECKSUM_POLICY            );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_UNDEF_DEADLY_POLICY,        SRL_DEC_OPT_STR_UNDEF_DEADLY_POLICY        );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_UNKNOWN_OPTION_POLICY,      SRL_DEC_OPT_STR_UNKNOWN_OPTION_POLICY      );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_CHECKSUM_KEY,               SRL_DEC_OPT_STR_CHECKSUM_KEY               );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_CHECKSUM_MODE,              SRL_DEC_OPT_STR_CHECKSUM_MODE              );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_LEGACY_FLOAT_BYTEORDER,     SRL_DEC_OPT_STR_LEGACY_FLOAT_BYTEORDER     );
    SRL_INIT_OPTION( SRL_DEC_OPT_IDX_ALLOW_UNKNOWN_LONG_DOUBLE,  SRL_DEC_OPT_STR_ALLOW_UNKNOWN_LONG_DOUBLE  );
}


MODULE = Sereal::Decoder        PACKAGE = Sereal::Decoder
PROTOTYPES: DISABLE

SV *
prepare_checksum_key(key = NULL, opt_key = NULL)
    SV *key;
    SV *opt_key;
  PREINIT:
    STRLEN key_len = 0;
    STRLEN opt_key_len = 0;
    const U8 *key_bytes = (const U8 *)"";
    const U8 *opt_key_bytes = (const U8 *)"";
    U8 digest[16];
  CODE:
    if (key && SvOK(key))
        key_bytes = (const U8 *)SvPVbyte(key, key_len);
    if (opt_key && SvOK(opt_key)) {
        opt_key_bytes = (const U8 *)SvPVbyte(opt_key, opt_key_len);
    }
    srl_siphash_prepare_key(key_bytes, (size_t)key_len,
                            opt_key_bytes, (size_t)opt_key_len, digest);
    RETVAL = newSVpvn((const char *)digest, sizeof(digest));
  OUTPUT: RETVAL

SV *
siphash24(data, key = NULL)
    SV *data;
    SV *key;
  PREINIT:
    STRLEN data_len;
    STRLEN key_len;
    const U8 *data_bytes;
    const U8 *key_bytes;
    srl_siphash_ctx sip;
    srl_u64 digest;
    U8 digest_bytes[8];
    unsigned int i;
    static const U8 zero_key[16] = { 0 };
  CODE:
    data_bytes = (const U8 *)SvPVbyte(data, data_len);
    if (key == NULL) {
      key_bytes = zero_key;
    }
    else {
      key_bytes = (const U8 *)SvPVbyte(key, key_len);
      if (key_len != 16)
        croak("siphash24 key must be exactly 16 bytes");
    }
    srl_siphash_init_rounds(&sip, key_bytes, 2, 4, 0);
    srl_siphash_update(&sip, data_bytes, (size_t)data_len);
    digest = srl_siphash_final64(&sip);
    for (i = 0; i < 8; i++)
      digest_bytes[i] = (U8)(digest >> (8 * i));
    RETVAL = newSVpvn((const char *)digest_bytes, sizeof(digest_bytes));
  OUTPUT: RETVAL

SV *
siphash24_128(data, key = NULL)
    SV *data;
    SV *key;
  PREINIT:
    STRLEN data_len;
    STRLEN key_len;
    const U8 *data_bytes;
    const U8 *key_bytes;
    srl_siphash_ctx sip;
    U8 digest[16];
    static const U8 zero_key[16] = { 0 };
  CODE:
    data_bytes = (const U8 *)SvPVbyte(data, data_len);
    if (key == NULL) {
      key_bytes = zero_key;
    }
    else {
      key_bytes = (const U8 *)SvPVbyte(key, key_len);
      if (key_len != 16)
        croak("siphash24_128 key must be exactly 16 bytes");
    }
    srl_siphash_init_rounds(&sip, key_bytes, 2, 4, 1);
    srl_siphash_update(&sip, data_bytes, (size_t)data_len);
    srl_siphash_final128(&sip, digest);
    RETVAL = newSVpvn((const char *)digest, sizeof(digest));
  OUTPUT: RETVAL

SV *
siphash36_128(data, key = NULL)
    SV *data;
    SV *key;
  PREINIT:
    STRLEN data_len;
    STRLEN key_len;
    const U8 *data_bytes;
    const U8 *key_bytes;
    srl_siphash_ctx sip;
    U8 digest[16];
    static const U8 zero_key[16] = { 0 };
  CODE:
    data_bytes = (const U8 *)SvPVbyte(data, data_len);
    if (key == NULL) {
      key_bytes = zero_key;
    }
    else {
      key_bytes = (const U8 *)SvPVbyte(key, key_len);
      if (key_len != 16)
        croak("siphash36_128 key must be exactly 16 bytes");
    }
    srl_siphash_init_rounds(&sip, key_bytes, 3, 6, 1);
    srl_siphash_update(&sip, data_bytes, (size_t)data_len);
    srl_siphash_final128(&sip, digest);
    RETVAL = newSVpvn((const char *)digest, sizeof(digest));
  OUTPUT: RETVAL

BOOT:
{
    struct {
        char const *name_suffix;
        U8 opopt;
    } const funcs_to_install[] = {
        { "",                           OPOPT_DO_BODY },
        { "_only_header",               OPOPT_DO_HEADER },
        { "_with_header",               (OPOPT_DO_BODY|OPOPT_DO_HEADER) },
        { "_with_offset",               (OPOPT_DO_BODY|OPOPT_OFFSET) },
        { "_only_header_with_offset",   (OPOPT_DO_HEADER|OPOPT_OFFSET) },
        { "_with_header_and_offset",    (OPOPT_DO_BODY|OPOPT_DO_HEADER|OPOPT_OFFSET) },
         /*012345678901234567890123*/
    }, *fti;
    int i;
    {
        MY_CXT_INIT;
        srl_init_my_cxt(aTHX);
    }
#if USE_CUSTOM_OPS
    {
        /* Perl borrows this descriptor; it must outlive every interpreter. */
        static const XOP xop = {
            XOPf_xop_name | XOPf_xop_desc | XOPf_xop_class,
            "sereal_decode_with_object", "sereal_decode_with_object", OA_UNOP
        };
        Perl_custom_op_register(aTHX_ THX_pp_sereal_decode, &xop);
    }
#endif /* USE_CUSTOM_OPS */
    for (i = sizeof(funcs_to_install)/sizeof(*fti); i--; ) {
#       define LONG_CLASS_FMT "Sereal::Decoder::sereal_decode%s_with_object"
        char name[sizeof(LONG_CLASS_FMT)+24];
        char proto[7], *p = proto;
        U8 opopt;
        I32 cv_private;
        GV *gv;
        CV *cv;

        fti = &funcs_to_install[i];
        opopt = fti->opopt;
        /*
         * The cv_private value incorporates flags describing the operation to be
         * performed by the sub and precomputed arity limits.  0x020200 corresponds
         * to min_arity=2 and max_arity=2.  The various additions to cv_private
         * increment one or both of these sub-values.

         * The six subs created there share a single C body function, and are
         * differentiated only by the option flags in cv_private.  The custom ops
         * likewise share one op_ppaddr function, and the operations they perform
         * are differentiated by the same flags, stored in op_private.
         */
        cv_private = opopt | 0x020200;

        /* Yes, the subs have prototypes.  The protoypes have no effect when the
         * subs are used as methods, so there's no break of compatibility for those
         * using the documented API.  There is a change that could be detected by
         * code such as "Sereal::Decoder::decode($dec, @v)", that uses the methods
         * directly in an undocumented way.
         *
         * The prototype, specifically the putting of argument expressions into
         * scalar context, is required in order to be able to resolve arity at
         * compile time.  If this wasn't done, there would have to be a pushmark
         * op preceding the argument ops, and pp_sereal_decode() would need the
         * same code as xsfunc_sereal_decode() to check arity and resolve the
         * optional-parameter flags.
         */
        *p++ = '$';
        *p++ = '$';

        if (opopt & OPOPT_OFFSET) {
            *p++ = '$';
            cv_private += 0x010100;
        }
        *p++ = ';';
        if (opopt & OPOPT_DO_BODY) {
            *p++ = '$';
            cv_private += 0x010000;
        }
        if (opopt & OPOPT_DO_HEADER) {
            *p++ = '$';
            cv_private += 0x010000;
        }
        *p = 0;
        /* setup the name of the sub */
        sprintf(name, LONG_CLASS_FMT, fti->name_suffix);
        cv = newXSproto_portable(name, THX_xsfunc_sereal_decode, __FILE__,
                proto);
        CvXSUBANY(cv).any_i32 = cv_private;
#if USE_CUSTOM_OPS
        cv_set_call_checker(cv, THX_ck_entersub_args_sereal_decoder, (SV*)cv);
#endif /* USE_CUSTOM_OPS */
        sprintf(name, "Sereal::Decoder::decode%s", fti->name_suffix);
        gv = gv_fetchpv(name, GV_ADDMULTI, SVt_PVCV);
        GvCV_set(gv, cv);
    }
}

BOOT:
{
#if USE_CUSTOM_OPS
    {
        static const XOP xop = {
            XOPf_xop_name | XOPf_xop_desc | XOPf_xop_class,
            "scalar_looks_like_sereal", "scalar_looks_like_sereal", OA_UNOP
        };
        Perl_custom_op_register(aTHX_ THX_pp_looks_like_sereal, &xop);
    }
#endif /* USE_CUSTOM_OPS */
    {
        CV *cv;
        cv = newXSproto_portable("Sereal::Decoder::scalar_looks_like_sereal", THX_xsfunc_looks_like_sereal, __FILE__, "$");
        CvXSUBANY(cv).any_i32 = 0x010100 | OPOPT_LOOKS_LIKE;
#if USE_CUSTOM_OPS
        cv_set_call_checker(cv, THX_ck_entersub_args_sereal_decoder, (SV*)cv);
#endif /* USE_CUSTOM_OPS */
        cv = newXS("Sereal::Decoder::looks_like_sereal", THX_xsfunc_looks_like_sereal, __FILE__);
        CvXSUBANY(cv).any_i32 = 0x020100 | OPOPT_LOOKS_LIKE;
    }
}

BOOT:
{
    int checksum_i;
    for (checksum_i = 0; checksum_i < 2; checksum_i++) {
        const char *name = checksum_i ? "Sereal::Decoder::validate_sereal_checksum"
                                     : "Sereal::Decoder::get_sereal_checksum";
        CV *cv = newXSproto_portable(name, THX_xsfunc_checksum, __FILE__, checksum_i ? "$;$$" : "$;$");
        CvXSUBANY(cv).any_i32 = OPOPT_CHECKSUM
            | (checksum_i ? OPOPT_VALIDATE_CHECKSUM | 0x030100 : 0x020100);
#if USE_CUSTOM_OPS
        {
            static const XOP xops[2] = {
                { XOPf_xop_name | XOPf_xop_desc | XOPf_xop_class,
                  "get_sereal_checksum", "get_sereal_checksum", OA_UNOP },
                { XOPf_xop_name | XOPf_xop_desc | XOPf_xop_class,
                  "validate_sereal_checksum", "validate_sereal_checksum", OA_UNOP }
            };
            Perl_custom_op_register(aTHX_ checksum_i ? THX_pp_validate_sereal_checksum : THX_pp_get_sereal_checksum, &xops[checksum_i]);
        }
        cv_set_call_checker(cv, THX_ck_entersub_args_sereal_decoder, (SV*)cv);
#endif
    }
}

srl_decoder_t *
new(CLASS, opt = NULL)
    char *CLASS;
    HV *opt;
  PREINIT:
    dMY_CXT;
  CODE:
    RETVAL = srl_build_decoder_struct(aTHX_ opt, MY_CXT.options,
                                      MY_CXT.known_option_heads, MY_CXT.known_option_next);
    RETVAL->flags |= SRL_F_DECODER_REUSE;
  OUTPUT: RETVAL

void
DESTROY(dec)
    srl_decoder_t *dec;
  CODE:
    srl_destroy_decoder(aTHX_ dec);

void
decode_sereal(src, opt = NULL, into = NULL)
    SV *src;
    SV *opt;
    SV *into;
  PREINIT:
    dMY_CXT;
    srl_decoder_t *dec= NULL;
  PPCODE:
    if (SvROK(src))
        croak("We can't decode a reference as Sereal!");
    /* Support no opt at all, undef, hashref */
    if (opt != NULL) {
        SvGETMAGIC(opt);
        if (!SvOK(opt))
            opt = NULL;
        else if (SvROK(opt) && SvTYPE(SvRV(opt)) == SVt_PVHV)
            opt = (SV *)SvRV(opt);
        else
            croak("Options are neither undef nor hash reference");
    }
    dec = srl_build_decoder_struct(aTHX_ (HV *)opt, MY_CXT.options,
                                   MY_CXT.known_option_heads, MY_CXT.known_option_next);
    ST(0)= srl_decode_into(aTHX_ dec, src, into, 0);
    XSRETURN(1);

AV *
decode_sereal_with_header_data(src, opt = NULL, body_into = NULL, header_into = NULL)
    SV *src;
    SV *opt;
    SV *body_into;
    SV *header_into;
  PREINIT:
    dMY_CXT;
    srl_decoder_t *dec= NULL;
  CODE:
    /* Support no opt at all, undef, hashref */
    if (opt != NULL) {
        SvGETMAGIC(opt);
        if (!SvOK(opt))
            opt = NULL;
        else if (SvROK(opt) && SvTYPE(SvRV(opt)) == SVt_PVHV)
            opt = (SV *)SvRV(opt);
        else
            croak("Options are neither undef nor hash reference");
    }
    dec = srl_build_decoder_struct(aTHX_ (HV *)opt, MY_CXT.options,
                                   MY_CXT.known_option_heads, MY_CXT.known_option_next);
    if (body_into == NULL)
      body_into = sv_newmortal();
    if (header_into == NULL)
      header_into = sv_newmortal();
    srl_decode_all_into(aTHX_ dec, src, header_into, body_into, 0);
    RETVAL = newAV();
    sv_2mortal((SV *)RETVAL);
    av_extend(RETVAL, 1);
    av_store(RETVAL, 0, SvREFCNT_inc(header_into));
    av_store(RETVAL, 1, SvREFCNT_inc(body_into));
  OUTPUT: RETVAL

UV
bytes_consumed(dec)
    srl_decoder_t *dec;
  CODE:
    RETVAL = dec->bytes_consumed;
  OUTPUT: RETVAL

U32
flags(dec)
    srl_decoder_t *dec;
  CODE:
    RETVAL = dec->flags;
  OUTPUT: RETVAL

SV*
regexp_internals_type()
  CODE:
    RETVAL = newSVpvs(REGEXP_TYPE);
  OUTPUT: RETVAL

#if defined(USE_ITHREADS) && defined(MY_CXT_KEY)
void
CLONE(...)
  CODE:
    MY_CXT_CLONE;
    srl_init_my_cxt(aTHX);

#endif
