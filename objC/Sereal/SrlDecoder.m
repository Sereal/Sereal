//
//  SrlDecoder.m
//  Sereal
//
//  Created by Andrea Guzzo on 8/8/13.
//  Copyright (c) 2013 Andrea Guzzo. All rights reserved.
//

#import "SrlDecoder.h"
#import "SrlObject.h"

#include "srl_protocol.h"
#include "csnappy.h"

#include <ctype.h>
#include <float.h>
#include <math.h>
#include <zlib.h>
#ifdef SRL_HAVE_ZSTD
#include <zstd.h>
#endif

@interface SrlDecoder ()
- (void)warn:(NSString *)message;
@end

typedef struct __srl_decoder_t {
    char    *hdr;
    ssize_t  len;
    ssize_t *ofx;
    ssize_t  bdy;
    ssize_t  vst; // first position a back-reference may point to
    BOOL     cpy;
    BOOL     b2s;
    unsigned char ver; // protocol version
    unsigned char ldsz; // payload size a v7 LONG_DOUBLE declaration allows, 0 without one
    void *td; // tracking dictionary, owned through ARC bridging
    __unsafe_unretained SrlDecoder *owner; // receives warnings; outlives the decode
    NSUInteger depth;
    NSUInteger maxdepth;
} srl_decoder_t;

typedef id (^srl_decoder)(srl_decoder_t *);

static srl_decoder decoders[128];

// lower than the Perl decoder's 10000: each level costs ~100-300 bytes of C stack, so 10000
// levels overflow the 512KB stack of a secondary thread, which kills the process uncatchably
#define SRL_DEFAULT_MAX_RECURSION_DEPTH 1000

// the largest body a compressed document may expand to unless the caller allows more, as in the other ports
#define SRL_DEFAULT_MAX_UNCOMPRESSED_SIZE (256 * 1024 * 1024)

#define ADVANCE_OFFSET(__dec, __size) {\
    *__dec->ofx += __size;\
    if (*__dec->ofx >= __dec->len) {\
        @throw [NSException exceptionWithName:@"BufferOverrun"\
                                       reason:[NSString stringWithFormat:@"%s (%s:%d) : %@",\
                                                __FUNCTION__, __FILE__, __LINE__, @"Buffer overrun (truncated?)"]\
                                     userInfo:nil];\
    }\
}

// throws unless __size more bytes follow the current offset
#define CHECK_REMAINING(__dec, __size) {\
    if ((__size) < 0 || (unsigned long long)(__size) > (unsigned long long)(__dec->len - *__dec->ofx - 1)) {\
        @throw [NSException exceptionWithName:@"BufferOverrun"\
                                       reason:[NSString stringWithFormat:@"%s (%s:%d) : %@",\
                                                __FUNCTION__, __FILE__, __LINE__, @"Buffer overrun (truncated?)"]\
                                     userInfo:nil];\
    }\
}

static long long read_varint(srl_decoder_t *dec)
{
    unsigned lshift = 0;
    int maxbits = sizeof(long long) * 8;

    ADVANCE_OFFSET(dec, 1);
    unsigned long long number = 0;
    while (*dec->ofx < dec->len) {
        number |= ((unsigned long long)(dec->hdr[*dec->ofx] & 0x7f)) << lshift;
        lshift += 7;
        if (!(dec->hdr[*dec->ofx] & 0x80))
            break;
        if (lshift >= maxbits) {
            @throw [NSException exceptionWithName:@"VarintOverflow"
                                           reason:@"Varint is bigger than possible representation on this architecture"
                                         userInfo:nil];
            break;
        }
        ADVANCE_OFFSET(dec, 1);
    }
    return number;
}

static id srl_decode(srl_decoder_t *dec)
{
    NSMutableDictionary *trackingDictionary = (__bridge NSMutableDictionary *)(dec->td);

    id obj = nil;
    if (++dec->depth > dec->maxdepth)
        @throw [NSException exceptionWithName:@"RecursionLimit"
                                       reason:[NSString stringWithFormat:@"Reached recursion limit (%lu) during deserialization", (unsigned long)dec->maxdepth]
                                     userInfo:nil];
    ADVANCE_OFFSET(dec, 1);
    // NOTE: the tracking flag will be ignored if we are decoding a copy command
    BOOL track = (dec->hdr[*dec->ofx] & SRL_HDR_TRACK_FLAG && !dec->cpy);
    ssize_t ofx = *dec->ofx;
    unsigned char hdr = dec->hdr[*dec->ofx] & ~SRL_HDR_TRACK_FLAG;
    srl_decoder decoder = decoders[hdr];
    if (decoder) {
        obj = decoder(dec);
        if (obj && track)
            [trackingDictionary setObject:obj forKey:[NSNumber numberWithLongLong:ofx]];
    } else {
        @throw [NSException exceptionWithName:@"DecodeError"
                                       reason:[NSString stringWithFormat:@"Can't decode: Unknown header %02x", hdr]
                                     userInfo:nil];
    }
    dec->depth--;
    return obj;
}

// reads the offset of a COPY/OBJECTV/OBJECTV_FREEZE tag sitting at __tag and returns the
// position the copy decoder starts from; the target must be inside the body and precede the tag
static ssize_t read_backref_offset(srl_decoder_t *dec, ssize_t tag)
{
    unsigned long long ofs = read_varint(dec);
    if (ofs == 0 || ofs >= (unsigned long long)(tag - dec->bdy)
        || dec->bdy + (ssize_t)ofs < dec->vst)
        @throw [NSException exceptionWithName:@"BadOffset"
                                       reason:[NSString stringWithFormat:@"Offset %llu to copied data does not precede its tag", ofs]
                                     userInfo:nil];
    return dec->bdy + (ssize_t)ofs - 1;
}

// the copied item must end before the tag that refers to it
#define COPY_DECODER(__src, __ofx, __tag) \
{\
    .hdr = __src->hdr,\
    .len = __tag,\
    .ofx = &__ofx,\
    .bdy = __src->bdy,\
    .vst = __src->vst,\
    .cpy = YES,\
    .b2s = __src->b2s,\
    .ver = __src->ver,\
    .ldsz = __src->ldsz,\
    .depth = __src->depth,\
    .maxdepth = __src->maxdepth\
}\

#define DOCUMENT_ERROR(...) \
    @throw [NSException exceptionWithName:@"DecodeError" reason:[NSString stringWithFormat:__VA_ARGS__] userInfo:nil]

#define REQUIRE_VERSION(__dec, __version, __tag) {\
    if ((__dec)->ver < (__version))\
        @throw [NSException exceptionWithName:@"DecodeError"\
                                       reason:[NSString stringWithFormat:@"%s requires protocol version %d", __tag, __version]\
                                     userInfo:nil];\
}

// copies an n byte floating point payload to dst in host byte order: protocol version 7 fixes
// the wire order to little endian, older versions carry the producer's native order
static void read_float_payload(srl_decoder_t *dec, void *dst, size_t n)
{
    CHECK_REMAINING(dec, (ssize_t)n);
    memcpy(dst, dec->hdr + *dec->ofx + 1, n);
    *dec->ofx += n;
#if defined(__BYTE_ORDER__) && __BYTE_ORDER__ == __ORDER_BIG_ENDIAN__
    if (dec->ver >= 7) {
        unsigned char *b = dst;
        for (size_t i = 0; i < n / 2; i++) {
            unsigned char t = b[i];
            b[i] = b[n - 1 - i];
            b[n - 1 - i] = t;
        }
    }
#endif
}

// rounds an IEEE binary128 value, in host byte order, to the nearest double
static double binary128_to_double(const unsigned char *b)
{
    uint64_t lo, hi;
#if defined(__BYTE_ORDER__) && __BYTE_ORDER__ == __ORDER_BIG_ENDIAN__
    memcpy(&hi, b, 8);
    memcpy(&lo, b + 8, 8);
#else
    memcpy(&lo, b, 8);
    memcpy(&hi, b + 8, 8);
#endif
    int exponent = (int)((hi >> 48) & 0x7fff);
    uint64_t fraction = hi & 0xffffffffffffULL;
    double value;
    if (exponent == 0x7fff) {
        value = (fraction | lo) ? NAN : INFINITY;
    } else {
        // keep the top 53 of the 113 significand bits, rounding to nearest even
        uint64_t significand = ((exponent ? 1ULL << 48 : 0) | fraction) << 4 | lo >> 60;
        uint64_t rest = lo & ((1ULL << 60) - 1);
        if (rest > 1ULL << 59 || (rest == 1ULL << 59 && (significand & 1)))
            significand++;
        value = ldexp((double)significand, (exponent ? exponent : 1) - 16383 - 112 + 60);
    }
    return (hi >> 63) ? -value : value;
}

// a v-string: the spelling v?[0-9_]*(\.[0-9][0-9_]*)* decodes to one character per component,
// whose code point is the component's digits; UTF-8 marks spellings with a component above 127
static id decode_vstring(srl_decoder_t *dec, BOOL utf8)
{
    long long length = read_varint(dec);
    CHECK_REMAINING(dec, length);
    const unsigned char *spelling = (const unsigned char *)dec->hdr + *dec->ofx + 1;
    *dec->ofx += length;

    NSMutableData *bytes = [NSMutableData data];
    NSMutableString *string = [NSMutableString string];
    BOOL wide = NO, valid = length > 0;
    long long i = (length && spelling[0] == 'v') ? 1 : 0;
    while (valid) {
        uint64_t value = 0;
        for (; i < length && (isdigit(spelling[i]) || spelling[i] == '_'); i++) {
            if (spelling[i] != '_')
                value = value * 10 + (spelling[i] - '0'); // wraps like Perl's
        }
        if (value > 0x10ffff) {
            valid = NO;
            break;
        }
        if (value > 127)
            wide = YES;
        unsigned char byte = (unsigned char)value;
        [bytes appendBytes:&byte length:1];
        if (value > 0xffff) {
            unichar pair[2] = { 0xd800 + ((value - 0x10000) >> 10), 0xdc00 + ((value - 0x10000) & 0x3ff) };
            [string appendString:[NSString stringWithCharacters:pair length:2]];
        } else {
            unichar c = (unichar)value;
            [string appendString:[NSString stringWithCharacters:&c length:1]];
        }
        if (i == length)
            break;
        // every later component follows a dot and starts with a digit
        if (spelling[i] != '.' || i + 1 == length || !isdigit(spelling[i + 1]))
            valid = NO;
        i++;
    }
    if (!valid || wide != utf8)
        @throw [NSException exceptionWithName:@"DecodeError"
                                       reason:[NSString stringWithFormat:@"Invalid v-string %@",
                                               [[NSString alloc] initWithBytes:spelling length:length encoding:NSISOLatin1StringEncoding]]
                                     userInfo:nil];
    // the same value as a string written before protocol version 6
    if (utf8 || dec->b2s)
        return string;
    return bytes;
}

static inline void fill_array(NSMutableArray *array, int items, srl_decoder_t *dec)
{
    for (int i = 0; i < items; i++) {
        id obj = srl_decode(dec);
        [array addObject:obj];
    }
}

static inline void fill_dictionary(NSMutableDictionary *dict, int items, srl_decoder_t *dec)
{
    for (int i = 0; i < items; i++) {
        id key = srl_decode(dec);
        id value = srl_decode(dec);
        if (value)
            [dict setObject:value forKey:key];
    }
}

static void create_decoders_lookup()
{
    memset(decoders, 0, sizeof(decoders));

    for (int i = 0; i < SRL_HDR_VARINT; i++) {
        decoders[i] = ^id (srl_decoder_t *dec) {
            char hdr = dec->hdr[*dec->ofx];
            int val = hdr & 0x0f;
            NSNumber *number = [NSNumber numberWithInt:(hdr < 16) ? val : (val - 16)];

            return number;
        };
    }
    
    decoders[SRL_HDR_VARINT] = ^id (srl_decoder_t *dec) {
        unsigned long long varint = read_varint(dec);
        NSNumber *number = [NSNumber numberWithUnsignedLongLong:varint];
        return number;
    };
    
    decoders[SRL_HDR_ZIGZAG] = ^id (srl_decoder_t *dec) {
        long long varint = read_varint(dec);
        varint = (varint >> 1) ^ -(varint & 0x01); // -(1 + (varint >> 1)); // unzigzag
        NSNumber *number = [NSNumber numberWithLongLong:varint];
        return number;
    };
    
    decoders[SRL_HDR_FLOAT] = ^id (srl_decoder_t *dec) {
        float flNumber;
        read_float_payload(dec, &flNumber, sizeof(float));
        NSNumber *number = [NSNumber numberWithFloat:flNumber];
        return number;
    };
    
    decoders[SRL_HDR_DOUBLE] = ^id (srl_decoder_t *dec) {
        double dNumber;
        read_float_payload(dec, &dNumber, sizeof(double));
        NSNumber *number = [NSNumber numberWithDouble:dNumber];
        return number;
    };
    
    decoders[SRL_HDR_LONG_DOUBLE] = ^id (srl_decoder_t *dec) {
        long double ldNumber;
        // v7 keeps the native layout, but only after a declaration showed it matches ours
        if (dec->ver >= 7 && dec->ldsz != sizeof(long double))
            @throw [NSException exceptionWithName:@"DecodeError" reason:@"LONG_DOUBLE requires a declaration" userInfo:nil];
        CHECK_REMAINING(dec, sizeof(long double));
        memcpy(&ldNumber, dec->hdr + *dec->ofx + 1, sizeof(long double));
        *dec->ofx += sizeof(long double);
        NSNumber *number = [NSNumber numberWithDouble:ldNumber];
        return number;
    };
    
    decoders[SRL_HDR_UNDEF] = ^id (srl_decoder_t *dec) {
        return [NSNull null];
    };
    
    decoders[SRL_HDR_BINARY] = ^id (srl_decoder_t *dec) {
        long long bytes = read_varint(dec);
        CHECK_REMAINING(dec, bytes);
        NSData *data = [NSData dataWithBytes:(dec->hdr + *dec->ofx + 1) length:bytes];
        *dec->ofx += bytes;
        if (dec->b2s) {
            NSString *string = [[NSString alloc] initWithData:data encoding:NSISOLatin1StringEncoding];
            if (string && strlen(string.UTF8String) == bytes)
                return string;
        }
        return data;
    };
    
    decoders[SRL_HDR_STR_UTF8] = ^id (srl_decoder_t *dec) {
        long long bytes = read_varint(dec);
        CHECK_REMAINING(dec, bytes);
        NSString *str = [[NSString alloc] initWithBytes:dec->hdr + *dec->ofx + 1
                                                 length:bytes
                                               encoding:NSUTF8StringEncoding];
        *dec->ofx += bytes;
        return str;
    };
    
    decoders[SRL_HDR_REFN] = ^id (srl_decoder_t *dec) {
        id obj = srl_decode(dec);
        return obj;
    };
    
    decoders[SRL_HDR_REFP] = ^id (srl_decoder_t *dec) {
        NSMutableDictionary *trackingDictionary = (__bridge NSMutableDictionary *)(dec->td);
        long long offset = read_varint(dec) + dec->bdy;
        if (offset >= *dec->ofx)
            @throw [NSException exceptionWithName:@"BadRefp"
                                           reason:@"Offset to reference data is past the current offset"
                                         userInfo:nil];

        id obj = offset < dec->vst ? nil : [trackingDictionary objectForKey:[NSNumber numberWithLongLong:offset]];
        if (!obj)
            @throw [NSException exceptionWithName:@"BadRefp"
                                           reason:[NSString stringWithFormat:@"No tracked item at offset %lld", offset - dec->bdy]
                                         userInfo:nil];
        return obj;
    };
    
    decoders[SRL_HDR_ALIAS] = decoders[SRL_HDR_REFP];
    
    decoders[SRL_HDR_WEAKEN] = ^id (srl_decoder_t *dec) {
        // TODO - implement
        return srl_decode(dec);
    };
    
    decoders[SRL_HDR_COPY] = ^id (srl_decoder_t *dec) {
        if (dec->cpy) {
            // TODO - we are already inside a copy ... we need to throw an exception
            @throw [NSException exceptionWithName:@"nested_copy" reason:@"Can't nest COPY headers" userInfo:nil];
        }
        ssize_t tag = *dec->ofx;
        ssize_t offset = read_backref_offset(dec, tag);
        // in every protocol version a COPY may only repeat a string
        unsigned char target = dec->hdr[offset + 1] & ~SRL_HDR_TRACK_FLAG;
        if (target != SRL_HDR_BINARY && target != SRL_HDR_STR_UTF8 && target < SRL_HDR_SHORT_BINARY_LOW)
            @throw [NSException exceptionWithName:@"BadCopy"
                                           reason:[NSString stringWithFormat:@"COPY target tag %02x is not a string", target]
                                         userInfo:nil];
        srl_decoder_t copy_dec = COPY_DECODER(dec, offset, tag);
        return srl_decode(&copy_dec);
    };
    
    decoders[SRL_HDR_HASH] = ^id (srl_decoder_t *dec) {
        long long count = read_varint(dec);
        // every element takes at least one byte, so a larger count can't be satisfied
        CHECK_REMAINING(dec, count);
        NSMutableDictionary *dict = [[NSMutableDictionary alloc] initWithCapacity:count];
        fill_dictionary(dict, (int)count, dec);
        return dict;
    };
    
    decoders[SRL_HDR_ARRAY] = ^id (srl_decoder_t *dec) {
        long long count = read_varint(dec);
        // every element takes at least one byte, so a larger count can't be satisfied
        CHECK_REMAINING(dec, count);
        NSMutableArray *array = [[NSMutableArray alloc] initWithCapacity:count];
        fill_array(array, (int)count, dec);
        return array;
    };
    
    decoders[SRL_HDR_OBJECT_FREEZE] = ^id (srl_decoder_t *dec) {
        NSString *className = srl_decode(dec);
        id object = srl_decode(dec);
        if ([object isKindOfClass:[NSData class]]) {
            id unarchivedObject = nil;
            @try {
                // NSArchiver's format is what the encoder writes for objects
                // Sereal cannot represent; Apple deprecated it in macOS 10.13
                // but keyed archives would not read existing documents.
#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wdeprecated-declarations"
                unarchivedObject = [NSUnarchiver unarchiveObjectWithData:object];
#pragma clang diagnostic pop
            }
            @catch (NSException *exception) {
                [dec->owner warn:[NSString stringWithFormat:@"Can't unarchive data for object of type: %@", className]];
            }
            @finally {
                return unarchivedObject;
            }
            
        }
        // TODO - Error Messages
        return NULL;
    };
    
    decoders[SRL_HDR_OBJECTV_FREEZE] = ^id (srl_decoder_t *dec) {
        if (dec->cpy)
            @throw [NSException exceptionWithName:@"nested_copy" reason:@"Can't nest OBJECTV_FREEZE inside COPY headers" userInfo:nil];
        ssize_t tag = *dec->ofx;
        ssize_t offset = read_backref_offset(dec, tag);
        srl_decoder_t copy_dec = COPY_DECODER(dec, offset, tag);
        NSString *className = srl_decode(&copy_dec);
        id object = srl_decode(dec);
        if ([object isKindOfClass:[NSData class]]) {
            id unarchivedObject = nil;
            @try {
                // NSArchiver's format is what the encoder writes for objects
                // Sereal cannot represent; Apple deprecated it in macOS 10.13
                // but keyed archives would not read existing documents.
#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wdeprecated-declarations"
                unarchivedObject = [NSUnarchiver unarchiveObjectWithData:object];
#pragma clang diagnostic pop
            }
            @catch (NSException *exception) {
                [dec->owner warn:[NSString stringWithFormat:@"Can't unarchive data for object of type: %@", className]];
            }
            @finally {
                return unarchivedObject;
            }
            
        }
        // TODO - Error Messages
        return NULL;
    };
    
    decoders[SRL_HDR_OBJECT] = ^id (srl_decoder_t *dec) {
        NSString *className = srl_decode(dec);
        id object = srl_decode(dec);
        return [SrlObject srlObject:className data:object];
    };
    
    decoders[SRL_HDR_OBJECTV] = ^id (srl_decoder_t *dec) {
        if (dec->cpy)
            @throw [NSException exceptionWithName:@"nested_copy" reason:@"Can't nest OBJECTV inside COPY headers" userInfo:nil];
        ssize_t tag = *dec->ofx;
        ssize_t offset = read_backref_offset(dec, tag);
        srl_decoder_t copy_dec = COPY_DECODER(dec, offset, tag);
        NSString *className = srl_decode(&copy_dec);
        id object = srl_decode(dec);
        return [SrlObject srlObject:className data:object];
    };
    
    decoders[SRL_HDR_REGEXP] = ^id (srl_decoder_t *dec) {
        id patternVal = srl_decode(dec);
        id modifiersVal = srl_decode(dec);
        NSString *pattern = nil;
        NSString *modifiers = nil;
        if ([patternVal isKindOfClass:[NSString class]]) {
            pattern = patternVal;
        } else if ([patternVal isKindOfClass:[NSData class]]) {
            pattern = [[NSString alloc] initWithBytes:[(NSData *)patternVal bytes]
                                               length:[(NSData *)patternVal length]
                                             encoding:NSUTF8StringEncoding];
        } else {
            @throw [NSException exceptionWithName:@"BadRegexpData"
                                           reason:@"Bad regexp pattern"
                                         userInfo:nil];
        }
        
        if ([modifiersVal isKindOfClass:[NSString class]]) {
            modifiers = modifiersVal;
        } else if ([modifiersVal isKindOfClass:[NSData class]]) {
            modifiers = [[NSString alloc] initWithBytes:[(NSData *)modifiersVal bytes]
                                                 length:[(NSData *)modifiersVal length]
                                               encoding:NSUTF8StringEncoding];
        } else {
            @throw [NSException exceptionWithName:@"BadRegexpData"
                                           reason:@"Bad regexp modifiers"
                                         userInfo:nil];
        }
        
        return [NSString stringWithFormat:@"/%@/%@", pattern, modifiers];
    };
    
    decoders[SRL_HDR_FALSE] = ^id (srl_decoder_t *dec) {
        return [NSNumber numberWithBool:NO];
    };
    
    decoders[SRL_HDR_TRUE] = ^id (srl_decoder_t *dec) {
        return [NSNumber numberWithBool:YES];
    };
    
    decoders[SRL_HDR_PAD] = ^id (srl_decoder_t *dec) {
        return srl_decode(dec);
    };

    decoders[SRL_HDR_CANONICAL_UNDEF] = ^id (srl_decoder_t *dec) {
        REQUIRE_VERSION(dec, 3, "CANONICAL_UNDEF");
        return [NSNull null];
    };

    decoders[SRL_HDR_NO] = ^id (srl_decoder_t *dec) {
        REQUIRE_VERSION(dec, 5, "NO");
        return [NSNumber numberWithBool:NO];
    };

    decoders[SRL_HDR_YES] = ^id (srl_decoder_t *dec) {
        REQUIRE_VERSION(dec, 5, "YES");
        return [NSNumber numberWithBool:YES];
    };

    decoders[SRL_HDR_FLOAT_128] = ^id (srl_decoder_t *dec) {
        REQUIRE_VERSION(dec, 5, "FLOAT_128");
        unsigned char bytes[16];
        read_float_payload(dec, bytes, sizeof bytes);
        return [NSNumber numberWithDouble:binary128_to_double(bytes)];
    };

    decoders[SRL_HDR_NEG_VARINT] = ^id (srl_decoder_t *dec) {
        REQUIRE_VERSION(dec, 6, "NEG_VARINT");
        unsigned long long magnitude = read_varint(dec);
        if (magnitude == 0 || magnitude > 1ULL << 63)
            @throw [NSException exceptionWithName:@"DecodeError"
                                           reason:[NSString stringWithFormat:@"Invalid NEG_VARINT magnitude %llu", magnitude]
                                         userInfo:nil];
        return [NSNumber numberWithLongLong:magnitude == 1ULL << 63 ? LLONG_MIN : -(long long)magnitude];
    };

    decoders[SRL_HDR_EXTEND] = ^id (srl_decoder_t *dec) {
        REQUIRE_VERSION(dec, 6, "EXTEND");
        ADVANCE_OFFSET(dec, 1);
        unsigned char ext = dec->hdr[*dec->ofx];
        switch (ext) {
            case SRL_EXT_UNDEF_DEADLY:
                return [NSNull null];
            case SRL_EXT_VSTRING_BINARY:
            case SRL_EXT_VSTRING_UTF8:
                return decode_vstring(dec, ext == SRL_EXT_VSTRING_UTF8);
            case SRL_EXT_DECLARE:
                REQUIRE_VERSION(dec, 7, "DECLARE");
                @throw [NSException exceptionWithName:@"DecodeError" reason:@"Declaration outside document prefix" userInfo:nil];
            default:
                @throw [NSException exceptionWithName:@"DecodeError"
                                               reason:[NSString stringWithFormat:@"Unknown extended tag ID %u", ext]
                                             userInfo:nil];
        }
    };
    
    for (int i = SRL_HDR_ARRAYREF; i <= SRL_HDR_ARRAYREF+SRL_MASK_ARRAYREF_COUNT; i++) {
        decoders[i] = ^id (srl_decoder_t *dec) {
            int nItems = dec->hdr[*dec->ofx]&SRL_MASK_ARRAYREF_COUNT;
            NSMutableArray *array = [[NSMutableArray alloc] initWithCapacity:nItems];
            fill_array(array, nItems, dec);
            return array;
        };
    }
    
    for (int i = SRL_HDR_HASHREF; i <= SRL_HDR_HASHREF+SRL_MASK_HASHREF_COUNT; i++) {
        decoders[i] = ^id (srl_decoder_t *dec) {
            int nItems = dec->hdr[*dec->ofx]&SRL_MASK_HASHREF_COUNT;
            NSMutableDictionary *dict = [[NSMutableDictionary alloc] initWithCapacity:nItems];
            fill_dictionary(dict, nItems, dec);
            return dict;
        };
    }
    
    for (int i = SRL_HDR_SHORT_BINARY; i <= SRL_HDR_SHORT_BINARY+SRL_MASK_SHORT_BINARY_LEN; i++) {
        decoders[i] = ^id (srl_decoder_t *dec) {
            int nBytes = dec->hdr[*dec->ofx]&SRL_MASK_SHORT_BINARY_LEN;
            if (dec->len < *dec->ofx + nBytes + 1) {
                @throw [NSException exceptionWithName:@"BadBinaryData"
                                               reason:@"Buffer shorter than declared length"
                                             userInfo:nil];
            }
            ADVANCE_OFFSET(dec, 1);
            NSData *data = [NSData dataWithBytes:(dec->hdr + *dec->ofx) length:nBytes];
            ADVANCE_OFFSET(dec, nBytes - 1);
            if (dec->b2s) {
                NSString *string = [[NSString alloc] initWithData:data encoding:NSISOLatin1StringEncoding];
                if (string && strlen(string.UTF8String) == nBytes)
                    return string;
            }
            return data;
        };
    }
}

static NSError *decode_error(NSString *errorMessage)
{
    return [NSError errorWithDomain:@"SrlDecoder"
                               code:-1
                           userInfo:[NSDictionary dictionaryWithObject:errorMessage
                                                                forKey:NSLocalizedDescriptionKey]];
}

typedef struct {
    BOOL b2s;
    NSUInteger maxdepth;
    NSUInteger maxusize;
    __unsafe_unretained SrlDecoder *owner; // receives warnings
} srl_options_t;

// allocates the buffer a compressed body of ulen bytes expands into, after header_len zeroed bytes
// that keep version 1 offsets, which count from the start of the document, pointing the right way
static char *alloc_body(const srl_options_t *opt, ssize_t header_len, unsigned long long ulen,
                        const char *compression, char **uncompressed)
{
    if (opt->maxusize && ulen > opt->maxusize)
        DOCUMENT_ERROR(@"The %s body would expand to %llu bytes, more than the allowed maximum of %lu",
                       compression, ulen, (unsigned long)opt->maxusize);
    if (ulen > (unsigned long long)SSIZE_MAX - header_len)
        DOCUMENT_ERROR(@"The %s body is impossibly large", compression);
    char *body = *uncompressed = malloc(header_len + ulen);
    if (!body)
        DOCUMENT_ERROR(@"Can't allocate %llu bytes to decompress the %s body", ulen, compression);
    memset(body, 0, header_len);
    return body;
}

#define SRL_DECL_LONG_DOUBLE    1
#define SRL_LD_BINARY64         1
#define SRL_LD_X87              2
#define SRL_LD_BINARY128        3
#define SRL_LD_BIG_ENDIAN       0x80

// the v7 LONG_DOUBLE format ID of this build's long double, 0 if it isn't one we can identify
static unsigned char native_long_double_format(void)
{
    const long double sample = -0.1L;
    const unsigned char *b = (const unsigned char *)&sample;
    if (sizeof(long double) == 8 && LDBL_MANT_DIG == 53) {
        if (b[0] == 0x9a && b[7] == 0xbf)
            return SRL_LD_BINARY64;
        if (b[0] == 0xbf && b[7] == 0x9a)
            return SRL_LD_BINARY64 | SRL_LD_BIG_ENDIAN;
    } else if (sizeof(long double) == 16 && LDBL_MANT_DIG == 113) {
        if (b[0] == 0x9a && b[15] == 0xbf)
            return SRL_LD_BINARY128;
        if (b[0] == 0xbf && b[15] == 0x9a)
            return SRL_LD_BINARY128 | SRL_LD_BIG_ENDIAN;
    } else if ((sizeof(long double) == 12 || sizeof(long double) == 16) && LDBL_MANT_DIG == 64) {
        if (b[0] == 0xcd && b[9] == 0xbf)
            return SRL_LD_X87;
        if (b[0] == 0xbf && b[9] == 0xcd)
            return SRL_LD_X87 | SRL_LD_BIG_ENDIAN;
    }
    return 0;
}

// reads the declarations that may open a v7 body; like Perl, a LONG_DOUBLE declaration has to
// describe our own long double exactly, and opaque or unknown layouts are refused
static void read_declarations(srl_decoder_t *dec)
{
    ssize_t *index = dec->ofx;
    while (*index + 2 < dec->len && (unsigned char)dec->hdr[*index + 1] == SRL_HDR_EXTEND
           && dec->hdr[*index + 2] == SRL_EXT_DECLARE) {
        *index += 2;
        long long length = read_varint(dec);
        CHECK_REMAINING(dec, length);
        srl_decoder_t declaration = *dec;
        declaration.len = *index + length + 1;
        unsigned long long kind = read_varint(&declaration);
        if (kind != SRL_DECL_LONG_DOUBLE)
            DOCUMENT_ERROR(@"Unknown declaration kind %llu", kind);
        if (dec->ldsz)
            DOCUMENT_ERROR(@"Duplicate LONG_DOUBLE declaration");
        if (declaration.len - *index - 1 != 2)
            DOCUMENT_ERROR(@"Invalid LONG_DOUBLE declaration length");
        unsigned char format = dec->hdr[*index + 1];
        unsigned char size = dec->hdr[*index + 2];
        unsigned char native = native_long_double_format();
        if (!native || format != native || size != sizeof(long double))
            DOCUMENT_ERROR(@"LONG_DOUBLE format mismatch (packet format %u, size %u; reader format %u, size %zu)",
                           format, size, native, sizeof(long double));
        dec->ldsz = size;
        *index += 2;
    }
}

// decodes the single value that starts at buf[start], after any v7 declarations if it is a
// document body; body offsets count from buf[bdy + 1] (version 2 and later) or from buf[0]
// (version 1); with must_end the value has to end at buf[end - 1]
static id decode_value(const srl_options_t *opt, char *buf, ssize_t start, ssize_t end, ssize_t bdy,
                       unsigned char version, BOOL body, BOOL must_end)
{
    ssize_t index = start - 1;
    srl_decoder_t dec = {
        .hdr = buf,
        .len = end,
        .ofx = &index,
        .bdy = bdy,
        .vst = start,
        .cpy = NO,
        .b2s = opt->b2s,
        .ver = version,
        .maxdepth = opt->maxdepth,
        .owner = opt->owner,
        .td  = (__bridge_retained void *)[[NSMutableDictionary alloc] init]
    };
    id object = nil;
    @try {
        if (body && version >= 7) {
            read_declarations(&dec);
            // back-references may not point into the declarations
            dec.vst = index + 1;
        }
        if (index + 1 >= end)
            DOCUMENT_ERROR(@"Document body is empty");
        object = srl_decode(&dec);
        if (must_end && index != end - 1)
            DOCUMENT_ERROR(@"%zd trailing bytes after the document body", end - 1 - index);
    }
    @finally {
        (void)(__bridge_transfer id)dec.td;
    }
    return object;
}

/* Keyed checksums (protocol version 6): checksum type 0 is SipHash-2-4 with a 64 bit tag, type 1
 * SipHash-2-4-128 and type 2 SipHash-3-6-128, all with a 16 byte key. The 128 bit variants use
 * the SipHash-128 convention: v1 ^= 0xee after loading the key, v2 ^= 0xee before the first and
 * v1 ^= 0xdd before the second finalization. */

#define SRL_CHECKSUM_KEY_LENGTH 16

typedef struct {
    uint64_t v0, v1, v2, v3;
    uint64_t total;
    unsigned char tail[8];
    unsigned tail_len, crounds, frounds;
} srl_siphash_t;

static inline uint64_t siphash_rotl(uint64_t x, unsigned b)
{
    return (x << b) | (x >> (64 - b));
}

static inline uint64_t siphash_load(const unsigned char *p)
{
    uint64_t v = 0;
    for (int i = 7; i >= 0; i--)
        v = v << 8 | p[i];
    return v;
}

static void siphash_rounds(srl_siphash_t *h, unsigned n)
{
    while (n--) {
        h->v0 += h->v1; h->v1 = siphash_rotl(h->v1, 13); h->v1 ^= h->v0; h->v0 = siphash_rotl(h->v0, 32);
        h->v2 += h->v3; h->v3 = siphash_rotl(h->v3, 16); h->v3 ^= h->v2;
        h->v0 += h->v3; h->v3 = siphash_rotl(h->v3, 21); h->v3 ^= h->v0;
        h->v2 += h->v1; h->v1 = siphash_rotl(h->v1, 17); h->v1 ^= h->v2; h->v2 = siphash_rotl(h->v2, 32);
    }
}

static void siphash_compress(srl_siphash_t *h, uint64_t m)
{
    h->v3 ^= m;
    siphash_rounds(h, h->crounds);
    h->v0 ^= m;
}

static void siphash_init(srl_siphash_t *h, const unsigned char *key, unsigned crounds, unsigned frounds, BOOL wide)
{
    uint64_t k0 = siphash_load(key), k1 = siphash_load(key + 8);
    h->v0 = 0x736f6d6570736575ULL ^ k0;
    h->v1 = 0x646f72616e646f6dULL ^ k1;
    h->v2 = 0x6c7967656e657261ULL ^ k0;
    h->v3 = 0x7465646279746573ULL ^ k1;
    if (wide)
        h->v1 ^= 0xee;
    h->total = 0;
    h->tail_len = 0;
    h->crounds = crounds;
    h->frounds = frounds;
}

static void siphash_update(srl_siphash_t *h, const unsigned char *data, size_t len)
{
    size_t i = 0;
    h->total += len;
    if (h->tail_len) {
        while (i < len && h->tail_len < 8)
            h->tail[h->tail_len++] = data[i++];
        if (h->tail_len < 8)
            return;
        siphash_compress(h, siphash_load(h->tail));
        h->tail_len = 0;
    }
    for (; len - i >= 8; i += 8)
        siphash_compress(h, siphash_load(data + i));
    while (i < len)
        h->tail[h->tail_len++] = data[i++];
}

// writes the 8 or 16 byte little-endian tag
static void siphash_final(srl_siphash_t *h, unsigned char *out, BOOL wide)
{
    uint64_t b = (h->total & 0xff) << 56;
    for (unsigned i = 0; i < h->tail_len; i++)
        b |= (uint64_t)h->tail[i] << (8 * i);
    siphash_compress(h, b);
    h->v2 ^= wide ? 0xee : 0xff;
    for (int half = 0; half < (wide ? 2 : 1); half++) {
        if (half)
            h->v1 ^= 0xdd;
        siphash_rounds(h, h->frounds);
        uint64_t word = h->v0 ^ h->v1 ^ h->v2 ^ h->v3;
        for (int i = 0; i < 8; i++)
            out[8 * half + i] = (unsigned char)(word >> (8 * i));
    }
}

// 0 for a checksum type this decoder can't verify
static size_t checksum_tag_length(unsigned char type)
{
    return type == 0 ? 8 : (type == 1 || type == 2) ? 16 : 0;
}

static void siphash_init_type(srl_siphash_t *h, const unsigned char *key, unsigned char type)
{
    siphash_init(h, key, type == 2 ? 3 : 2, type == 2 ? 6 : 4, type != 0);
}

// checksum policies, as in Perl
enum {
    SRL_CHECKSUM_VERIFY_IF_AVAILABLE,
    SRL_CHECKSUM_DIE,
    SRL_CHECKSUM_IGNORE,
    SRL_CHECKSUM_IGNORE_WARN,
    SRL_CHECKSUM_REQUIRE,
    SRL_CHECKSUM_REQUIRE_V2,
    SRL_CHECKSUM_REQUIRE_V3,
};

static int checksum_required_mode(int policy)
{
    return policy == SRL_CHECKSUM_REQUIRE ? 1 : policy == SRL_CHECKSUM_REQUIRE_V2 ? 2
         : policy == SRL_CHECKSUM_REQUIRE_V3 ? 3 : 0;
}

static BOOL checksum_policy_is_strict(int policy)
{
    return policy == SRL_CHECKSUM_DIE || checksum_required_mode(policy);
}

// hyphens and underscores are interchangeable in policy names
static int parse_checksum_policy(NSString *name)
{
    if (!name)
        return SRL_CHECKSUM_VERIFY_IF_AVAILABLE;
    NSString *n = [name stringByReplacingOccurrencesOfString:@"-" withString:@"_"];
    NSDictionary *policies = @{
        @"verify_if_available": @(SRL_CHECKSUM_VERIFY_IF_AVAILABLE),
        @"die": @(SRL_CHECKSUM_DIE),
        @"allow_unsigned": @(SRL_CHECKSUM_DIE),
        @"require_key": @(SRL_CHECKSUM_REQUIRE),
        @"require": @(SRL_CHECKSUM_REQUIRE),
        @"require_v1": @(SRL_CHECKSUM_REQUIRE),
        @"require_v2": @(SRL_CHECKSUM_REQUIRE_V2),
        @"require_v3": @(SRL_CHECKSUM_REQUIRE_V3),
        @"ignore": @(SRL_CHECKSUM_IGNORE),
        @"ignore_warn": @(SRL_CHECKSUM_IGNORE_WARN),
    };
    NSNumber *policy = [policies objectForKey:n];
    if (!policy)
        DOCUMENT_ERROR(@"Unknown checksumPolicy '%@'", name);
    return [policy intValue];
}

@implementation SrlDecoder

@synthesize error;
@synthesize maxRecursionDepth;
@synthesize maxUncompressedSize;
@synthesize checksumKey;
@synthesize checksumPolicy;
@synthesize warningHandler;

+ (NSData *)prepareChecksumKey:(NSData *)key optionalKey:(NSData *)optionalKey
{
    unsigned char intermediate[16], out[16];
    srl_siphash_t h;
    siphash_init(&h, (const unsigned char *)"Call me Ishmael.", 2, 4, YES);
    siphash_update(&h, (const unsigned char *)"Out damned spot!", 16);
    siphash_update(&h, optionalKey.bytes, optionalKey.length);
    siphash_final(&h, intermediate, YES);
    siphash_init(&h, intermediate, 2, 4, YES);
    siphash_update(&h, (const unsigned char *)"Luke, I am your father.", 23);
    siphash_update(&h, key.bytes, key.length);
    siphash_final(&h, out, YES);
    return [NSData dataWithBytes:out length:sizeof out];
}

- (void)warn:(NSString *)message
{
    if (self.warningHandler)
        self.warningHandler(message);
    else
        NSLog(@"SrlDecoder: %@", message);
}

// parses checksumPolicy and copies the key, padded or cut to 16 bytes, into key; the strict
// policies take only an exact 16 byte key, and the require policies need one, as in Perl
- (int)checksumSettings:(unsigned char *)key
{
    int policy = parse_checksum_policy(self.checksumPolicy);
    NSData *k = self.checksumKey;
    memset(key, 0, SRL_CHECKSUM_KEY_LENGTH);
    if (!k) {
        if (checksum_required_mode(policy))
            DOCUMENT_ERROR(@"checksumPolicy '%@' requires a checksumKey", self.checksumPolicy);
        return policy;
    }
    if (k.length != SRL_CHECKSUM_KEY_LENGTH) {
        if (checksum_policy_is_strict(policy))
            DOCUMENT_ERROR(@"checksumKey must be exactly %d bytes", SRL_CHECKSUM_KEY_LENGTH);
        [self warn:[NSString stringWithFormat:@"checksumKey is %@ than 16 bytes; use prepareChecksumKey:optionalKey: to normalize it",
                    k.length < SRL_CHECKSUM_KEY_LENGTH ? @"shorter" : @"longer"]];
    }
    memcpy(key, k.bytes, MIN(k.length, (NSUInteger)SRL_CHECKSUM_KEY_LENGTH));
    return policy;
}

// verifies the checksum envelope before anything in the document is interpreted
- (void)applyChecksumPolicy:(int)policy type:(unsigned char)type key:(const unsigned char *)key
                      bytes:(const unsigned char *)bytes tag:(ssize_t)tag tagLength:(size_t)tagLength
              payloadLength:(ssize_t)payloadLength payload:(ssize_t)payload end:(ssize_t)end
{
    BOOL strict = checksum_policy_is_strict(policy);
    int minimum = checksum_required_mode(policy);
    BOOL known = checksum_tag_length(type) != 0;
    BOOL hasKey = known && self.checksumKey;
    if (strict && !known)
        DOCUMENT_ERROR(@"Unsupported Sereal checksum type %u", type);
    if (minimum && type + 1 < minimum)
        DOCUMENT_ERROR(@"checksumPolicy '%@' requires checksum mode v%d or higher", self.checksumPolicy, minimum);
    if (strict && !hasKey)
        DOCUMENT_ERROR(@"Checksummed Sereal document requires a checksumKey");
    if (policy == SRL_CHECKSUM_IGNORE_WARN)
        [self warn:@"Ignoring Sereal checksum authentication by request"];
    else if (policy == SRL_CHECKSUM_VERIFY_IF_AVAILABLE && !hasKey)
        [self warn:@"Decoding checksummed Sereal document without authentication: no matching checksum key is configured"];
    if (!hasKey || !(policy == SRL_CHECKSUM_VERIFY_IF_AVAILABLE || strict))
        return;

    unsigned char actual[16];
    unsigned char mismatch = 0;
    srl_siphash_t h;
    siphash_init_type(&h, key, type);
    siphash_update(&h, bytes, tag);
    siphash_update(&h, bytes + payloadLength, end - payloadLength);
    siphash_final(&h, actual, type != 0);
    for (size_t i = 0; i < tagLength; i++)
        mismatch |= actual[i] ^ bytes[tag + i];
    if (mismatch)
        DOCUMENT_ERROR(@"Sereal packet checksum verification failed");
}

- (id)init
{
    self = [super init];
    if (self) {
        maxRecursionDepth = SRL_DEFAULT_MAX_RECURSION_DEPTH;
        maxUncompressedSize = SRL_DEFAULT_MAX_UNCOMPRESSED_SIZE;
    }
    return self;
}

+ (void)initialize
{
    create_decoders_lookup();
}

- (id)decode:(NSData *)someData error:(NSError **)err
{
    return [self decode:someData header:NULL error:err];
}

- (id)decode:(NSData *)someData
{
    return [self decode:someData header:NULL error:NULL];
}

- (id)decode:(NSData *)someData header:(id *)header error:(NSError **)err
{
    id object = nil;
    char *uncompressed = NULL;

    error = nil;
    if (header)
        *header = nil;
    @try {
        object = [self decodeDocument:someData header:header buffer:&uncompressed];
    }
    @catch (NSException *exception) {
        object = nil;
        if (header)
            *header = nil;
        error = decode_error([NSString stringWithFormat:@"Can't decode: %@", exception]);
    }
    @finally {
        free(uncompressed);
    }
    if (err)
        *err = error;
    return object;
}

// throws on malformed input; a decompressed body is left in *uncompressed for the caller to free
- (id)decodeDocument:(NSData *)someData header:(id *)header buffer:(char **)uncompressed
{
    srl_options_t opt = { .b2s = self.binaryStrings, .maxdepth = self.maxRecursionDepth,
                          .maxusize = self.maxUncompressedSize, .owner = self };
    char *bytes = (char *)[someData bytes];
    ssize_t total = someData.length;
    ssize_t index = 0;
    srl_decoder_t hdr = { .hdr = bytes, .len = total, .ofx = &index };
    unsigned char key[SRL_CHECKSUM_KEY_LENGTH];
    int policy = [self checksumSettings:key];

    if (total < SRL_MAGIC_STRLEN + 2)
        DOCUMENT_ERROR(@"Buffer too short");
    uint32_t magic;
    memcpy(&magic, bytes, sizeof magic); /* bytes need not be aligned */
    magic = NSSwapLittleIntToHost(magic);
    if (magic == SRL_MAGIC_STRING_HIGHBIT_UTF8_UINT_LE)
        DOCUMENT_ERROR(@"Bad Sereal header: the document seems to have been accidentally UTF-8 encoded");
    if (magic != SRL_MAGIC_STRING_UINT_LE && magic != SRL_MAGIC_STRING_HIGHBIT_UINT_LE)
        DOCUMENT_ERROR(@"Bad SRL Magic");

    index = SRL_MAGIC_STRLEN;
    unsigned char vtype = (unsigned char)bytes[index];
    unsigned char version = vtype & SRL_PROTOCOL_VERSION_MASK;
    unsigned char type = vtype & SRL_PROTOCOL_ENCODING_MASK;
    if (version < 1 || version > SRL_PROTOCOL_MAX_VERSION)
        DOCUMENT_ERROR(@"Unsupported Sereal protocol version %u", version);
    if ((version < 3) != (magic == SRL_MAGIC_STRING_UINT_LE))
        DOCUMENT_ERROR(@"Bad SRL Magic for protocol version %u", version);

    // from version 6 the high bit of the type marks a keyed checksum envelope around the payload
    BOOL protected = (type & SRL_PROTOCOL_ENCODING_CHECKSUM) != 0;
    type &= ~SRL_PROTOCOL_ENCODING_CHECKSUM;
    if (protected && version < 6)
        DOCUMENT_ERROR(@"Checksummed Sereal documents require protocol version 6 or later");
    if (!protected && checksum_required_mode(policy))
        DOCUMENT_ERROR(@"checksumPolicy '%@' requires a checksummed document", self.checksumPolicy);

    BOOL supported = type == SRL_PROTOCOL_ENCODING_RAW || type == SRL_PROTOCOL_ENCODING_SNAPPY_INCREMENTAL
        // its body runs to the end of the document, or of the protected payload
        || (type == SRL_PROTOCOL_ENCODING_SNAPPY && (version == 1 || protected))
        || (type == SRL_PROTOCOL_ENCODING_ZLIB && version >= 3)
        || (type == SRL_PROTOCOL_ENCODING_ZSTD && version >= 4);
    if (!supported)
        DOCUMENT_ERROR(@"Sereal document type %u is not supported for protocol version %u",
                       vtype >> SRL_PROTOCOL_VERSION_BITS, version);

    // header suffix: opaque in version 1, an 8 bit field and optional user data after that
    ssize_t suffixSize = (ssize_t)read_varint(&hdr);
    CHECK_REMAINING((&hdr), suffixSize);
    ssize_t suffixStart = index + 1;
    index += suffixSize;
    // the protected payload, or the rest of the document
    ssize_t end = total;

    if (protected) {
        // <type> <tag length> <tag> <payload length> <payload>; the tag covers everything but itself
        ADVANCE_OFFSET((&hdr), 1);
        unsigned char ctype = (unsigned char)bytes[index];
        unsigned long long tagLength = read_varint(&hdr);
        size_t expected = checksum_tag_length(ctype);
        CHECK_REMAINING((&hdr), (ssize_t)tagLength);
        if (expected && tagLength != expected)
            DOCUMENT_ERROR(@"Invalid checksum length %llu for checksum type %u", tagLength, ctype);
        ssize_t tagStart = index + 1;
        index += tagLength;
        ssize_t payloadLengthStart = index + 1;
        ssize_t payloadLength = (ssize_t)read_varint(&hdr);
        CHECK_REMAINING((&hdr), payloadLength);
        ssize_t payload = index + 1;
        end = hdr.len = payload + payloadLength;
        [self applyChecksumPolicy:policy type:ctype key:key bytes:(const unsigned char *)bytes tag:tagStart
                     tagLength:(size_t)tagLength payloadLength:payloadLengthStart payload:payload end:end];
    }

    if (header && version >= 2 && suffixSize > 0 && (bytes[suffixStart] & SRL_PROTOCOL_HDR_USER_DATA))
        *header = decode_value(&opt, bytes, suffixStart + 1, suffixStart + suffixSize, suffixStart, version, NO, NO);

    // version 1 offsets count from the start of the document, as if a decompressed body directly
    // followed the header; the header bytes are left zeroed, nothing reads them
    ssize_t headerLength = index + 1;
    char *body = bytes;
    ssize_t bodyStart = headerLength;
    ssize_t bodyEnd = end;
    if (type == SRL_PROTOCOL_ENCODING_SNAPPY || type == SRL_PROTOCOL_ENCODING_SNAPPY_INCREMENTAL) {
        ssize_t blen = end - index - 1;
        if (type == SRL_PROTOCOL_ENCODING_SNAPPY_INCREMENTAL) {
            blen = (ssize_t)read_varint(&hdr);
            CHECK_REMAINING((&hdr), blen);
        }
        if (!blen || blen > UINT32_MAX)
            DOCUMENT_ERROR(@"Can't read the length for the compressed buffer");
        uint32_t ulen = 0;
        index++;
        int hlen = csnappy_get_uncompressed_length(bytes + index, (uint32_t)blen, &ulen);
        if (hlen < 0)
            DOCUMENT_ERROR(@"Malformed csnappy header");
        body = alloc_body(&opt, headerLength, ulen, "Snappy", uncompressed);

        uint32_t olen = ulen;
        int ret = csnappy_decompress_noheader(bytes + index + hlen, (uint32_t)blen - hlen, body + headerLength, &olen);
        if (ret != CSNAPPY_E_OK || olen != ulen)
            DOCUMENT_ERROR(@"csnappy_decompress returned %d after %u of %u bytes", ret, olen, ulen);
        index += blen - 1;
        bodyEnd = headerLength + ulen;
    } else if (type == SRL_PROTOCOL_ENCODING_ZLIB) {
        unsigned long long ulen = read_varint(&hdr);
        ssize_t clen = (ssize_t)read_varint(&hdr);
        CHECK_REMAINING((&hdr), clen);
        // a DEFLATE copy emits at most 258 bytes and costs at least two bits
        if (!clen || ulen / 1032 >= (unsigned long long)clen || ulen != (uLongf)ulen || clen != (uLong)clen)
            DOCUMENT_ERROR(@"Impossible zlib body lengths: %llu bytes from %zd", ulen, clen);
        body = alloc_body(&opt, headerLength, ulen, "zlib", uncompressed);
        uLongf dlen = (uLongf)ulen;
        int ret = uncompress((Bytef *)body + headerLength, &dlen, (const Bytef *)bytes + index + 1, (uLong)clen);
        if (ret != Z_OK || dlen != ulen)
            DOCUMENT_ERROR(@"zlib decompression failed with error %d after %lu of %llu bytes", ret, (unsigned long)dlen, ulen);
        index += clen;
        bodyEnd = headerLength + ulen;
    } else if (type == SRL_PROTOCOL_ENCODING_ZSTD) {
#ifdef SRL_HAVE_ZSTD
        ssize_t clen = (ssize_t)read_varint(&hdr);
        CHECK_REMAINING((&hdr), clen);
        const char *src = bytes + index + 1;
        // the spec requires the frame to state the body length; it sizes the output buffer
        unsigned long long ulen = ZSTD_getFrameContentSize(src, clen);
        if (ulen == ZSTD_CONTENTSIZE_UNKNOWN || ulen == ZSTD_CONTENTSIZE_ERROR)
            DOCUMENT_ERROR(@"Zstd frame without a content size");
        size_t flen = ZSTD_findFrameCompressedSize(src, clen);
        if (ZSTD_isError(flen) || flen != (size_t)clen)
            DOCUMENT_ERROR(@"Zstd body is not exactly one frame");
        body = alloc_body(&opt, headerLength, ulen, "Zstd", uncompressed);
        size_t ret = ZSTD_decompress(body + headerLength, (size_t)ulen, src, clen);
        if (ZSTD_isError(ret) || ret != ulen)
            DOCUMENT_ERROR(@"Zstd decompression failed: %s", ZSTD_isError(ret) ? ZSTD_getErrorName(ret) : "size mismatch");
        index += clen;
        bodyEnd = headerLength + ulen;
#else
        DOCUMENT_ERROR(@"zstd not supported in this build");
#endif
    }

    // a checksummed payload has to hold exactly the compression framing, or the body
    if (protected && body != bytes && index != end - 1)
        DOCUMENT_ERROR(@"Checksummed payload has %zd bytes after the compressed body", end - 1 - index);
    return decode_value(&opt, body, bodyStart, bodyEnd, version >= 2 ? bodyStart - 1 : 0, version, YES, protected);
}

@end
