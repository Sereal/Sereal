/* Must be defined before including Perl header files or we slow down by 2x! */
#define PERL_NO_GET_CONTEXT

#include "EXTERN.h"
#include "perl.h"
#include "XSUB.h"

#define NEED_newSV_type_GLOBAL
#include "ppport.h"

#include "srl_encoder.h"
#include "srl_buffer.h"
#include "srl_common.h"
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

/* Generated code for exposing C constants to Perl */
#include "srl_inthash.h"

#ifndef GvCV_set
# define GvCV_set(gv, cv) (GvCV(gv) = (cv))
#endif

#if defined(cv_set_call_checker) && defined(XopENTRY_set)
# define USE_CUSTOM_OPS 1
#else
# define USE_CUSTOM_OPS 0
#endif

#define pp1_sereal_encode_with_object(has_hdr) THX_pp1_sereal_encode_with_object(aTHX_ has_hdr)
static void
THX_pp1_sereal_encode_with_object(pTHX_ U8 has_hdr)
{
  SV *encoder_ref_sv, *encoder_sv, *body_sv, *header_sv;
  srl_encoder_t *enc;
  char *stash_name;
  SV *ret_sv;
  dSP;

  header_sv = has_hdr ? POPs : NULL;
  body_sv = POPs;
  PUTBACK;

  encoder_ref_sv = TOPs;

  if (!expect_true(
        encoder_ref_sv &&
        SvROK(encoder_ref_sv) &&
        (encoder_sv = SvRV(encoder_ref_sv)) &&
        SvOBJECT(encoder_sv) &&
        (stash_name= HvNAME(SvSTASH(encoder_sv))) &&
        !strcmp(stash_name, "Sereal::Encoder") &&
        SRL_IS_HANDLE(encoder_sv)
     ))
  {
    croak("handle is not a Sereal::Encoder handle");
  }
  /* we should never have an IV smaller than a PTR */
  enc= INT2PTR(srl_encoder_t *,SvIV(encoder_sv));
  /* The encode needs its own scope, for the reason spelled out in
   * Decoder.xs's THX_pp1_sereal_decode(): srl_prepare_encoder()'s savestack
   * destructor holds a raw srl_encoder_t *, and it used to outlive an encoder
   * that was released at the end of the statement rather than the scope.
   *
   * No SAVETMPS/FREETMPS: ret_sv is mortal. LEAVE precedes the SPAGAIN so the
   * stack pointer is resynced afterwards. */
  ENTER;
  /* User code may clear the variable containing the encoder while it runs.
   * Keep the owner alive until the encode cleanup hook has finished. */
  SAVEFREESV(SvREFCNT_inc(encoder_sv));

  if (header_sv && !SvOK(header_sv))
    header_sv = NULL;

  /* We always copy the string since we might reuse the string buffer. That
   * means we already have to do a malloc and we might as well use the
   * opportunity to allocate only as much memory as we really need to hold
   * the output. */

  ret_sv= srl_dump_data_structure_mortal_sv(aTHX_ enc, body_sv, header_sv, SRL_ENC_SV_COPY_ALWAYS);
  LEAVE;
  SPAGAIN;
  TOPs = ret_sv;
}

#if USE_CUSTOM_OPS

#ifdef PERL_RC_STACK
/* Custom ops bypass the XSUB wrapper, so balance their stack references. */
XSPP_wrapped(THX_pp_sereal_encode_with_object, 2 + !!PL_op->op_private, 0)
#else
static OP *
THX_pp_sereal_encode_with_object(pTHX)
#endif
{
  pp1_sereal_encode_with_object(PL_op->op_private);
  return NORMAL;
}

static OP *
THX_ck_entersub_args_sereal_encode_with_object(pTHX_ OP *entersubop, GV *namegv, SV *ckobj)
{
  OP *pushop, *firstargop, *cvop, *lastargop, *argop, *newop;
  int arity;

  /* Walk the OP structure under the "entersub" to validate that we
   * can use the custom OP implementation. */

  entersubop = ck_entersub_args_proto(entersubop, namegv, ckobj);
  pushop = cUNOPx(entersubop)->op_first;
  if (!OpHAS_SIBLING(pushop))
    pushop = cUNOPx(pushop)->op_first;
  firstargop = OpSIBLING(pushop);

  for (cvop = firstargop; OpHAS_SIBLING(cvop); cvop = OpSIBLING(cvop)) ;

  for (arity = 0, lastargop = pushop, argop = firstargop; argop != cvop;
       lastargop = argop, argop = OpSIBLING(argop))
  {
    arity++;
  }

  if (expect_false(arity < 2 || arity > 3))
    return entersubop;

  /* If we get here, we can replace the entersub with a suitable
   * sereal_encode_with_object custom OP. */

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
  newop->op_private = arity == 3;
  newop->op_ppaddr = THX_pp_sereal_encode_with_object;

#ifdef op_sibling_splice

  /* attach the spliced-out args as children of the custom op, while
   * deleting the stub op created by newUNOP() */
  op_free(op_sibling_splice(newop, NULL, 1, firstargop));

#endif

  return newop;
}

#endif /* USE_CUSTOM_OPS */

static void
THX_xsfunc_sereal_encode_with_object(pTHX_ CV *cv)
{
  dMARK;
  dSP;
  SSize_t arity = SP - MARK;
  PERL_UNUSED_ARG(cv);
  if (arity < 2 || arity > 3)
    croak("bad Sereal encoder usage");
  pp1_sereal_encode_with_object(arity == 3);
}

#define MY_CXT_KEY "Sereal::Encoder::_stash" XS_VERSION

typedef struct {
    sv_with_hash options[SRL_ENC_OPT_COUNT];
    U8 known_option_heads[SRL_OPTION_INDEX_BUCKETS];
    U8 known_option_next[SRL_ENC_OPT_COUNT];
} my_cxt_t;

START_MY_CXT

static void
srl_init_my_cxt(pTHX)
{
    dMY_CXT;
    Zero(MY_CXT.known_option_heads, SRL_OPTION_INDEX_BUCKETS, U8);
    Zero(MY_CXT.known_option_next, SRL_ENC_OPT_COUNT, U8);
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_ALIASED_DEDUPE_STRINGS,   SRL_ENC_OPT_STR_ALIASED_DEDUPE_STRINGS );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_CANONICAL,                SRL_ENC_OPT_STR_CANONICAL              );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_CANONICAL_REFS,           SRL_ENC_OPT_STR_CANONICAL_REFS         );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_COMPRESS,                 SRL_ENC_OPT_STR_COMPRESS               );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_COMPRESS_LEVEL,           SRL_ENC_OPT_STR_COMPRESS_LEVEL         );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_COMPRESS_THRESHOLD,       SRL_ENC_OPT_STR_COMPRESS_THRESHOLD     );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_CROAK_ON_BLESS,           SRL_ENC_OPT_STR_CROAK_ON_BLESS         );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_DEDUPE_STRINGS,           SRL_ENC_OPT_STR_DEDUPE_STRINGS         );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_FREEZE_CALLBACKS,         SRL_ENC_OPT_STR_FREEZE_CALLBACKS       );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_MAX_RECURSION_DEPTH,      SRL_ENC_OPT_STR_MAX_RECURSION_DEPTH    );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_NO_BLESS_OBJECTS,         SRL_ENC_OPT_STR_NO_BLESS_OBJECTS       );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_NO_SHARED_HASHKEYS,       SRL_ENC_OPT_STR_NO_SHARED_HASHKEYS     );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_PROTOCOL_VERSION,         SRL_ENC_OPT_STR_PROTOCOL_VERSION       );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_SNAPPY,                   SRL_ENC_OPT_STR_SNAPPY                 );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_SNAPPY_INCR,              SRL_ENC_OPT_STR_SNAPPY_INCR            );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_SNAPPY_THRESHOLD,         SRL_ENC_OPT_STR_SNAPPY_THRESHOLD       );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_SORT_KEYS,                SRL_ENC_OPT_STR_SORT_KEYS              );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_STRINGIFY_UNKNOWN,        SRL_ENC_OPT_STR_STRINGIFY_UNKNOWN      );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_UNDEF_UNKNOWN,            SRL_ENC_OPT_STR_UNDEF_UNKNOWN          );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_USE_PROTOCOL_V1,          SRL_ENC_OPT_STR_USE_PROTOCOL_V1        );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_WARN_UNKNOWN,             SRL_ENC_OPT_STR_WARN_UNKNOWN           );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_USE_STANDARD_DOUBLE,      SRL_ENC_OPT_STR_USE_STANDARD_DOUBLE    );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_FREEZE_ALLOW_CLASSES,     SRL_ENC_OPT_STR_FREEZE_ALLOW_CLASSES   );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_FREEZE_DENY_ACTION,       SRL_ENC_OPT_STR_FREEZE_DENY_ACTION     );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_CHECKSUM_KEY_V1,          SRL_ENC_OPT_STR_CHECKSUM_KEY_V1        );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_CHECKSUM_KEY_V2,          SRL_ENC_OPT_STR_CHECKSUM_KEY_V2        );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_CHECKSUM_KEY_V3,          SRL_ENC_OPT_STR_CHECKSUM_KEY_V3        );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_CHECKSUM_POLICY,          SRL_ENC_OPT_STR_CHECKSUM_POLICY        );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_UNKNOWN_OPTION_POLICY,    SRL_ENC_OPT_STR_UNKNOWN_OPTION_POLICY  );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_CHECKSUM_KEY,             SRL_ENC_OPT_STR_CHECKSUM_KEY           );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_CHECKSUM_MODE,            SRL_ENC_OPT_STR_CHECKSUM_MODE          );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_FLOAT_TYPE,               SRL_ENC_OPT_STR_FLOAT_TYPE             );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_ALLOW_CLASSES,            SRL_ENC_OPT_STR_ALLOW_CLASSES          );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_TRACK_CLASSES,            SRL_ENC_OPT_STR_TRACK_CLASSES          );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_REFUSE_OBJECTS,           SRL_ENC_OPT_STR_REFUSE_OBJECTS         );
    SRL_INIT_OPTION( SRL_ENC_OPT_IDX_PARANOID,                 SRL_ENC_OPT_STR_PARANOID               );
}

MODULE = Sereal::Encoder        PACKAGE = Sereal::Encoder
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
  {
  MY_CXT_INIT;
  srl_init_my_cxt(aTHX);
  }
#if USE_CUSTOM_OPS
  {
    /* Perl borrows this descriptor; it must outlive every interpreter. */
    static const XOP xop = {
      XOPf_xop_name | XOPf_xop_desc | XOPf_xop_class,
      "sereal_encode_with_object", "sereal_encode_with_object", OA_UNOP
    };
    Perl_custom_op_register(aTHX_ THX_pp_sereal_encode_with_object, &xop);
  }
#endif /* USE_CUSTOM_OPS */
  {
    GV *gv;
    CV *cv = newXSproto_portable("Sereal::Encoder::sereal_encode_with_object",
                THX_xsfunc_sereal_encode_with_object, __FILE__, "$$;$");
#if USE_CUSTOM_OPS
    cv_set_call_checker(cv, THX_ck_entersub_args_sereal_encode_with_object, (SV*)cv);
#endif /* USE_CUSTOM_OPS */
    gv = gv_fetchpv("Sereal::Encoder::encode", GV_ADDMULTI, SVt_PVCV);
    GvCV_set(gv, cv);
  }
}

srl_encoder_t *
new(CLASS, opt = NULL)
    char *CLASS;
    HV *opt;
  PREINIT:
    dMY_CXT;
  CODE:
    RETVAL = srl_build_encoder_struct(aTHX_ opt, MY_CXT.options,
                                      MY_CXT.known_option_heads, MY_CXT.known_option_next);
    RETVAL->flags |= SRL_F_REUSE_ENCODER;
  OUTPUT: RETVAL

void
DESTROY(enc)
    srl_encoder_t *enc;
  CODE:
    srl_destroy_encoder(aTHX_ enc);

U32
flags(enc)
    srl_encoder_t *enc;
  CODE:
    RETVAL = enc->flags;
  OUTPUT: RETVAL

# The per-run SRL_OF_* flags, as opposed to the persistent options in flags().
# Undocumented, like flags(); tests use it to assert the encoder is not left
# marked in-use once an encode has returned.
U32
operational_flags(enc)
    srl_encoder_t *enc;
  CODE:
    RETVAL = enc->operational_flags;
  OUTPUT: RETVAL

void
encode_sereal(src, opt = NULL)
    SV *src;
    HV *opt;
  PREINIT:
    srl_encoder_t *enc;
    dMY_CXT;
  PPCODE:
    enc = srl_build_encoder_struct(aTHX_ opt, MY_CXT.options,
                                   MY_CXT.known_option_heads, MY_CXT.known_option_next);
    assert(enc != NULL);
    /* Avoid copy by stealing string buffer if it is not too large.
     * This makes sense in the functional interface since the string
     * buffer isn't ever going to be reused. */
    ST(0) = srl_dump_data_structure_mortal_sv(aTHX_ enc, src, NULL, SRL_ENC_SV_REUSE_MAYBE);
    XSRETURN(1);

void
encode_sereal_with_header_data(src, hdr_user_data_src, opt = NULL)
    SV *src;
    SV *hdr_user_data_src;
    HV *opt;
  PREINIT:
    srl_encoder_t *enc;
    dMY_CXT;
  PPCODE:
    if (!SvOK(hdr_user_data_src))
      hdr_user_data_src = NULL;
    enc = srl_build_encoder_struct(aTHX_ opt, MY_CXT.options,
                                   MY_CXT.known_option_heads, MY_CXT.known_option_next);
    assert(enc != NULL);
    /* Avoid copy by stealing string buffer if it is not too large.
     * This makes sense in the functional interface since the string
     * buffer isn't ever going to be reused. */
    ST(0) = srl_dump_data_structure_mortal_sv(aTHX_ enc, src, hdr_user_data_src, SRL_ENC_SV_REUSE_MAYBE);
    XSRETURN(1);

#if defined(USE_ITHREADS) && defined(MY_CXT_KEY)
void
CLONE(...)
  CODE:
    MY_CXT_CLONE;
    srl_init_my_cxt(aTHX);

#endif

MODULE = Sereal::Encoder        PACKAGE = Sereal::Encoder::_ptabletest

void
test()
  PREINIT:
    SRL_INTHASH_t *tbl;
    SRL_INTHASH_ITER_t iter;
    SRL_INTHASH_ENTRY_t *ent;
    UV i, n = 20;
    char *check[20];
    char fail[5] = "not ";
    char noop[1] = "";
  CODE:
    tbl = srl_inthash_new();
    for (i = 0; i < (UV)n; ++i) {
      srl_inthash_store(tbl, 1000+i, INT2PTR(void *, (1000+i)));
      check[i] = fail;
    }
    for (i = 0; i < (UV)n; ++i) {
      const UV res = PTR2UV(srl_inthash_fetch(tbl, 1000+i));
      printf("%sok %u - fetch %u\n", (res == (UV)(1000+i)) ? noop : fail, (unsigned int)(1+i), (unsigned int)(i+1));
    }
    srl_inthash_iter_init(tbl, &iter);
    while ( NULL != (ent = srl_inthash_iter_next(&iter)) ) {
      const UV res = (PTR2UV(ent->value)) - 1000;
      if (res < 20)
        check[res] = noop;
      else
        abort();
    }
    for (i = 0; i < (UV)n; ++i) {
      printf("%sok %u - iter %u\n", check[i], (unsigned int)(21+i), (unsigned int)(i+1));
    }
    for (i = 0; i < (UV)n; ++i)
      srl_inthash_delete(tbl, 1000+i, NULL);
    printf("%sok 41 - delete empties the table\n",
           srl_inthash_count(tbl) == 0 ? noop : fail);
    /* Use the table as a long-lived set: keep 512 keys live while storing
     * and deleting many distinct ones. Deletion leaves no tombstones, so
     * the index must stay the size it reached with 512 live keys. */
    {
      U32 max_before = 0;
      for (i = 0; i < 100000; ++i) {
        srl_inthash_store(tbl, 5000+i, INT2PTR(void *, 1));
        if (i >= 512)
          srl_inthash_delete(tbl, 5000+i-512, NULL);
        if (i == 512)
          max_before = tbl->mask;
      }
      printf("%sok 42 - store/delete churn keeps the item count\n",
             srl_inthash_count(tbl) == 512 ? noop : fail);
      printf("%sok 43 - store/delete churn does not grow the table\n",
             tbl->mask == max_before ? noop : fail);
    }
    srl_inthash_clear(tbl);
    /* Decoder offsets start at 0, so key 0 must be an ordinary key. */
    srl_inthash_store(tbl, 0, INT2PTR(void *, 7));
    printf("%sok 44 - key 0 is stored and fetched\n",
           srl_inthash_find(tbl, 0) && PTR2UV(srl_inthash_fetch(tbl, 0)) == 7
           ? noop : fail);
    {
      bool first, second;
      (void)srl_inthash_lvalue(tbl, 42, &first);
      (void)srl_inthash_lvalue(tbl, 42, &second);
      printf("%sok 45 - lvalue reports a new key once\n",
             first && !second ? noop : fail);
    }
    /* The encoder deletes nothing while walking, but the table allows
     * deleting the entry returned last; check the walk still sees every
     * entry once. */
    {
      UV seen = 0;
      srl_inthash_clear(tbl);
      for (i = 0; i < 100; ++i)
        srl_inthash_store(tbl, 2*i + 1, INT2PTR(void *, i));
      srl_inthash_iter_init(tbl, &iter);
      while ( NULL != (ent = srl_inthash_iter_next(&iter)) ) {
        seen++;
        if (PTR2UV(ent->value) & 1)
          srl_inthash_delete(tbl, ent->key, NULL);
      }
      printf("%sok 46 - deleting during a walk visits each entry once\n",
             seen == 100 && srl_inthash_count(tbl) == 50 ? noop : fail);
    }
    srl_inthash_clear(tbl);
    srl_inthash_store(tbl, 99, INT2PTR(void *, 3));
    printf("%sok 47 - a cleared table is reusable\n",
           srl_inthash_count(tbl) == 1 && PTR2UV(srl_inthash_fetch(tbl, 99)) == 3
           && !srl_inthash_find(tbl, 2*7 + 1) ? noop : fail);
    /* A reused Encoder or Decoder must not keep the memory of one large
     * document forever: after a run of small uses the arrays are freed. */
    {
      UV round;
      for (i = 0; i < 100000; ++i)
        srl_inthash_store(tbl, 8*i, INT2PTR(void *, 1));
      srl_inthash_clear(tbl);
      for (round = 0; round < 8; ++round) {
        for (i = 0; i < 10; ++i)
          srl_inthash_store(tbl, 8*i, INT2PTR(void *, 1));
        srl_inthash_clear(tbl);
      }
      printf("%sok 48 - small uses after a large one free the index\n",
             tbl->index == NULL ? noop : fail);
    }
    srl_inthash_free(tbl);
