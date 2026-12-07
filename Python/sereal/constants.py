SRL_MAGIC_STRING_HIGHBIT            = "=\xF3rl"
SRL_MAGIC_STRING_HIGHBIT_UINT_LE    = '0x6c72f33d'
SRL_MAGIC_STRING_UINT_LE            = '0x6c72733d'

SRL_ENCODING_RAW                    = 0
SRL_ENCODING_SNAPPY                 = 1
SRL_ENCODING_SNAPPY_INCREMENTAL     = 2
SRL_ENCODING_ZLIB                   = 3
SRL_ENCODING_ZSTD                   = 4

SRL_TRACK_BIT                       = 128
SRL_SHORT_BINARY_LEN                = 31

SRL_TYPE_POS_0                      = 0
SRL_NEG_16                          = 16
SRL_TYPE_VARINT                     = 32
SRL_TYPE_ZIGZAG                     = 33
SRL_TYPE_FLOAT                      = 34
SRL_TYPE_DOUBLE                     = 35
SRL_TYPE_LONG_DOUBLE                = 36
SRL_TYPE_UNDEF                      = 37
SRL_TYPE_BINARY                     = 38
SRL_TYPE_STR_UTF8                   = 39
SRL_TYPE_REFN                       = 40
SRL_TYPE_REFP                       = 41
SRL_TYPE_HASH                       = 42
SRL_TYPE_ARRAY                      = 43
SRL_TYPE_OBJECT                     = 44
SRL_TYPE_OBJECTV                    = 45
SRL_TYPE_ALIAS                      = 46
SRL_TYPE_COPY                       = 47
SRL_TYPE_WEAKEN                     = 48
SRL_TYPE_REGEXP                     = 49
SRL_TYPE_OBJECT_FREEZE              = 50
SRL_TYPE_OBJECTV_FREEZE             = 51
SRL_TYPE_NO                         = 52
SRL_TYPE_YES                        = 53
SRL_TYPE_FLOAT_128                  = 56
SRL_TYPE_CANONICAL_UNDEF            = 57
SRL_TYPE_FALSE                      = 58
SRL_TYPE_TRUE                       = 59
SRL_TYPE_NEG_VARINT                 = 60
SRL_TYPE_EXTEND                     = 62
SRL_TYPE_PAD                        = 63
SRL_TYPE_ARRAYREF_0                 = 64
SRL_TYPE_HASHREF_0                  = 80
SRL_TYPE_SHORT_BINARY_0             = 96

SRL_EXT_DECLARE                     = 1
SRL_EXT_VSTRING_BINARY              = 38
SRL_EXT_VSTRING_UTF8                = 39
SRL_EXT_UNDEF_DEADLY                = 255

SETTING_BIN_MODE_CLASSIC = 'bin_mode_classic'
SETTING_MAX_UNCOMPRESSED_SIZE = 'max_uncompressed_size'

# nesting depth at which decoding stops with an SrlError; each level costs
# about three Python frames, so this stays below the default recursion limit
SRL_MAX_RECURSION_DEPTH = 200
# default cap on decompressed body size (256 MiB, matching Perl's paranoid limit)
SRL_MAX_UNCOMPRESSED_SIZE = 256 * 1024 * 1024
