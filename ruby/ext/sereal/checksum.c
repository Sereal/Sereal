#include "checksum.h"

/* Keep the SipHash header identical to Perl/shared/srl_siphash.h so the
 * standalone gem can use the same implementation as the Perl modules. */
#define U64TYPE uint64_t
typedef uint8_t U8;
#define SRL_STATIC_INLINE static inline
#define SRL_CHECKSUM_VERSION_SIPHASH_2_4_64  0
#define SRL_CHECKSUM_VERSION_SIPHASH_2_4_128 1
#define SRL_CHECKSUM_VERSION_SIPHASH_3_6_128 2
#include "srl_siphash.h"

s_checksum_policy s_parse_checksum_policy(VALUE value) {
    static const struct {
        const char *name;
        s_checksum_policy policy;
    } names[] = {
        {"die", S_POLICY_DIE},
        {"allow_unsigned", S_POLICY_DIE},
        {"verify_if_available", S_POLICY_VERIFY_IF_AVAILABLE},
        {"ignore", S_POLICY_IGNORE},
        {"ignore_warn", S_POLICY_IGNORE_WARN},
        {"require", S_POLICY_REQUIRE_V1},
        {"require_key", S_POLICY_REQUIRE_V1},
        {"require_v1", S_POLICY_REQUIRE_V1},
        {"require_v2", S_POLICY_REQUIRE_V2},
        {"require_v3", S_POLICY_REQUIRE_V3}
    };
    if (value == Qundef || NIL_P(value))
        return S_POLICY_DIE;
    if (SYMBOL_P(value))
        value = rb_sym_to_s(value);
    if (TYPE(value) != T_STRING)
        rb_raise(rb_eArgError,"checksum_policy must be a string or symbol");
    const char *input = RSTRING_PTR(value);
    size_t len = RSTRING_LEN(value);
    for (size_t i = 0; i < sizeof(names) / sizeof(*names); i++) {
        const char *name = names[i].name;
        if (len != strlen(name))
            continue;
        size_t j = 0;
        while (j < len && (input[j] == '-' ? '_' : input[j]) == name[j])
            j++;
        if (j == len)
            return names[i].policy;
    }
    rb_raise(rb_eArgError,"unknown checksum_policy");
}

unsigned int s_required_checksum_mode(s_checksum_policy policy) {
    switch (policy) {
        case S_POLICY_REQUIRE_V1: return 1;
        case S_POLICY_REQUIRE_V2: return 2;
        case S_POLICY_REQUIRE_V3: return 3;
        default: return 0;
    }
}

int s_copy_checksum_key(VALUE key, u8 out[16]) {
    if (key == Qundef || NIL_P(key))
        return 0;
    if (TYPE(key) != T_STRING || RSTRING_LEN(key) != 16)
        rb_raise(rb_eArgError,"checksum_key must be a 16-byte string");
    memcpy(out,RSTRING_PTR(key),16);
    return 1;
}

size_t s_checksum_length(u8 type) {
    return srl_checksum_tag_length(type);
}

void s_checksum(const u8 key[16], u8 type, const u8 *packet, size_t length,
                size_t tag_start, u8 out[16]) {
    size_t tag_end = tag_start + s_checksum_length(type);
    srl_siphash_ctx ctx;
    srl_siphash_init(&ctx,key,type);
    srl_siphash_update(&ctx,packet,tag_start);
    srl_siphash_update(&ctx,packet + tag_end,length - tag_end);
    if (type == SRL_CHECKSUM_VERSION_SIPHASH_2_4_64) {
        u64 word = srl_siphash_final64(&ctx);
        for (unsigned int i = 0; i < 8; i++)
            out[i] = (u8) (word >> (8 * i));
    } else {
        srl_siphash_final128(&ctx,out);
    }
}

VALUE s_prepare_checksum_key(int argc, VALUE *argv, VALUE self) {
    VALUE secret, salt;
    rb_scan_args(argc,argv,"02",&secret,&salt);
    if (argc >= 1)
        Check_Type(secret,T_STRING);
    if (argc >= 2)
        Check_Type(salt,T_STRING);
    u8 key[16];
    srl_siphash_prepare_key(argc >= 1 ? (const u8 *) RSTRING_PTR(secret) : NULL,
                            argc >= 1 ? RSTRING_LEN(secret) : 0,
                            argc >= 2 ? (const u8 *) RSTRING_PTR(salt) : NULL,
                            argc >= 2 ? RSTRING_LEN(salt) : 0,key);
    return rb_str_new((const char *) key,sizeof(key));
}
