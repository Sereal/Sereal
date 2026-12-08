//
//  SerealTest.m
//  SerealTest
//
//  Created by Andrea Guzzo on 8/15/13.
//  Copyright (c) 2013 Andrea Guzzo. All rights reserved.
//

#import "SerealTest.h"
#import "Sereal.h"
#import "SrlObject.h"
#import "SrlEncoder.h"
#import "SrlDecoder.h"
#import <Foundation/Foundation.h>
#import "SrlFixtures.h"

#include <float.h>

static Sereal *sereal = nil;

static NSData *fixture(NSString *name)
{
    for (size_t i = 0; i < sizeof(srl_fixtures) / sizeof(srl_fixtures[0]); i++) {
        if ([name isEqualToString:[NSString stringWithUTF8String:srl_fixtures[i].name]])
            return [NSData dataWithBytes:srl_fixtures[i].bytes length:srl_fixtures[i].length];
    }
    return nil;
}

// the structure make_fixtures.pl encodes, as a decoder with binaryStrings set returns it
static NSDictionary *fixture_value(int version)
{
    NSString *dup = @"CIAO CIAO CIAO CIAO";
    NSMutableString *lng = [NSMutableString string];
    for (int i = 0; i < 16; i++)
        [lng appendString:@"abcd"];
    return @{
        @"int": @1,
        @"neg": @-70000,
        @"str": @"hello",
        @"utf8": @"caf\u00e9 \u263a",
        @"arr": @[@1, @2, @3],
        @"float": @1.5,
        @"undef": [NSNull null],
        @"dup": @[dup, dup],
        // Perl writes booleans as YES and NO from version 5; before that as 1 and ""
        @"yes": version >= 5 ? @YES : @1,
        @"no": version >= 5 ? @NO : @"",
        // the v-string v1.2.3; versions before 6 write only its value
        @"v": [NSString stringWithFormat:@"%C%C%C", (unichar)1, (unichar)2, (unichar)3],
        @"long": lng,
    };
}

/* encoded buffer generated from perl running:
 ---
 use Sereal::Encoder qw(encode_sereal);
 
 
 my $encoder = Sereal::Encoder->new({ snappy => 0, snappy_threshold => 0 });
 $hash = { a => 1, b => [2,3,4,5], c => undef, d => "CIAO" };
 
 my $out = $encoder->encode([$hash, { %$hash, c => "kakka", m => qr/some\s+regexp\s+pattern/i }, $encoder]);
 print $out;
 ---
 */
static char encoded_test[] = {
    0x3d, 0x73, 0x72, 0x6c, 0x22, 0x00, 0xf2, 0x00, 0x73, 0xf0, 0x40, 0x43, 0x28, 0x2a, 0x04, 0x61,
    0x63, 0x25, 0x61, 0x61, 0x01, 0x61, 0x62, 0x28, 0xab, 0x04, 0x02, 0x03, 0x04, 0x05, 0x61, 0x64,
    0x64, 0x43, 0x49, 0x41, 0x4f, 0x28, 0x2a, 0x05, 0x2f, 0x05, 0x65, 0x6b, 0x61, 0x6b, 0x6b, 0x61,
    0x2f, 0x08, 0x01, 0x2f, 0x0b, 0x29, 0x0e, 0x61, 0x6d, 0x2c, 0x66, 0x52, 0x65, 0x67, 0x65, 0x78,
    0x70, 0x28, 0x31, 0x77, 0x73, 0x6f, 0x6d, 0x65, 0x5c, 0x73, 0x2b, 0x72, 0x05, 0x10, 0x34, 0x5c,
    0x73, 0x2b, 0x70, 0x61, 0x74, 0x74, 0x65, 0x72, 0x6e, 0x61, 0x69, 0x2f, 0x14, 0x05, 0x3f, 0x64,
    0x2c, 0x6f, 0x53, 0x65, 0x72, 0x65, 0x61, 0x6c, 0x3a, 0x3a, 0x45, 0x6e, 0x63, 0x6f, 0x64, 0x65,
    0x72, 0x28, 0x20, 0xd0, 0xe4, 0x85, 0xc6, 0x8c, 0xf4, 0x1f
};

@implementation SerealTest

// malformed packets must come back as nil plus an error, never as an exception or a crash
- (void)assertRejects:(const char *)bytes length:(size_t)length what:(NSString *)what
{
    NSData *data = [NSData dataWithBytes:bytes length:length];
    SrlDecoder *decoder = [[SrlDecoder alloc] init];
    decoder.warningHandler = ^(NSString *message) {};
    NSError *err = nil;
    id obj = nil;
    STAssertNoThrow(obj = [decoder decode:data error:&err], @"decoder threw on %@", what);
    STAssertNil(obj, @"decoder accepted %@", what);
    STAssertNotNil(err, @"no error reported for %@", what);
}

#define ASSERT_REJECTS(__packet, __what) [self assertRejects:(__packet) length:sizeof(__packet) - 1 what:(__what)]

- (void)testTruncatedValues
{
    // BINARY / STR_UTF8 declaring 1000 bytes with only 2 present
    ASSERT_REJECTS("=srl\x02\x00\x26\xe8\x07" "ab", @"a truncated BINARY");
    ASSERT_REJECTS("=srl\x02\x00\x27\xe8\x07" "ab", @"a truncated STR_UTF8");
    // FLOAT / DOUBLE / LONG_DOUBLE with one or two payload bytes
    ASSERT_REJECTS("=srl\x02\x00\x3f\x22\x01", @"a truncated FLOAT");
    ASSERT_REJECTS("=srl\x02\x00\x3f\x23\x01", @"a truncated DOUBLE");
    ASSERT_REJECTS("=srl\x02\x00\x3f\x24\x01\x02", @"a truncated LONG_DOUBLE");
}

- (void)testTruncatedHeader
{
    ASSERT_REJECTS("=sr", @"a packet shorter than the magic");
    ASSERT_REJECTS("=SRL\x02\x00\x01", @"a bad magic");
    // header suffix varint missing or cut short
    ASSERT_REJECTS("=srl\x02", @"a packet without a header suffix length");
    ASSERT_REJECTS("=srl\x02\x80", @"a truncated header suffix length");
    // snappy packet without the compressed length varint
    ASSERT_REJECTS("=srl\x22\x00", @"a snappy packet without a length");
}

- (void)testBadOffsets
{
    // COPY / OBJECTV / OBJECTV_FREEZE offsets far past the end, and ones that wrap to before the body
    ASSERT_REJECTS("=srl\x02\x00\x2f\xa0\x8d\x06", @"a COPY past the end");
    ASSERT_REJECTS("=srl\x02\x00\x2f\x80\x80\xc0\xff\xff\xff\xff\xff\xff\x01", @"a COPY before the body");
    ASSERT_REJECTS("=srl\x02\x00\x2d\xa0\x8d\x06\x01", @"an OBJECTV past the end");
    ASSERT_REJECTS("=srl\x02\x00\x2d\x80\x80\xc0\xff\xff\xff\xff\xff\xff\x01\x01", @"an OBJECTV before the body");
    ASSERT_REJECTS("=srl\x02\x00\x33\x80\x80\xc0\xff\xff\xff\xff\xff\xff\x01\x01", @"an OBJECTV_FREEZE before the body");
    // [COPY -> body offset 4, "ab"]: a COPY whose target follows it
    ASSERT_REJECTS("=srl\x02\x00\x42\x2f\x04\x62" "ab", @"a forward COPY");
    // [ "ab", COPY -> body offset 2 ]: offset 2 is the "ab" tag, but body offset 0 is not a tag
    ASSERT_REJECTS("=srl\x02\x00\x42\x62" "ab" "\x2f\x00", @"a COPY to body offset 0");
    // header suffix length past the end, or wrapping negative
    ASSERT_REJECTS("=srl\x02\xa0\x8d\x06\x01", @"a header suffix past the end");
    ASSERT_REJECTS("=srl\x02\x80\x80\xc0\xff\xff\xff\xff\xff\xff\x01\x01", @"a negative header suffix length");
}

- (void)testRecursionLimits
{
    // [ "ab", OBJECTV("ab") 1, OBJECTV(-> the first OBJECTV) 1 ]: an OBJECTV inside an OBJECTV's class name
    ASSERT_REJECTS("=srl\x02\x00\x43\x62" "ab" "\x2d\x02\x01\x2d\x05\x01", @"an OBJECTV nested in an OBJECTV");
    // { "ab" => OBJECTV_FREEZE("ab") "", "cd" => OBJECTV(-> the OBJECTV_FREEZE) 1 }
    ASSERT_REJECTS("=srl\x02\x00\x52\x62" "ab" "\x33\x02\x60\x62" "cd" "\x2d\x05\x01", @"an OBJECTV_FREEZE nested in an OBJECTV");

    // 100000 nested REFN tags around an integer, far deeper than the default limit
    NSMutableData *deep = [NSMutableData dataWithBytes:"=srl\x02\x00" length:6];
    [deep increaseLengthBy:100000];
    memset((char *)deep.mutableBytes + 6, 0x28, 100000);
    [deep appendBytes:"\x01" length:1];
    [self assertRejects:deep.bytes length:deep.length what:@"100000 nested references"];

    // the limit is configurable: 20 levels pass with the default and fail with a limit of 10
    NSMutableData *shallow = [NSMutableData dataWithBytes:"=srl\x02\x00" length:6];
    [shallow increaseLengthBy:19];
    memset((char *)shallow.mutableBytes + 6, 0x28, 19);
    [shallow appendBytes:"\x01" length:1];
    SrlDecoder *decoder = [[SrlDecoder alloc] init];
    NSError *err = nil;
    STAssertEqualObjects([decoder decode:shallow error:&err], @1, @"20 nested levels should decode");
    decoder.maxRecursionDepth = 10;
    STAssertNil([decoder decode:shallow error:&err], @"20 nested levels should exceed a limit of 10");
    STAssertNotNil(err, @"no error reported for exceeding the recursion limit");
}

- (void)testBadSnappy
{
    // compressed length longer than the packet
    ASSERT_REJECTS("=srl\x22\x00\xa0\x8d\x06\x05\x10" "abcde", @"a snappy length past the end");
    // zero compressed length
    ASSERT_REJECTS("=srl\x22\x00\x00", @"a zero snappy length");
    // snappy stream declares 64 bytes but its single literal produces 5
    ASSERT_REJECTS("=srl\x22\x00\x07\x40\x10" "abcde", @"a snappy stream shorter than its declared length");
    // snappy stream declares ~4GB
    ASSERT_REJECTS("=srl\x22\x00\x07\xf0\xff\xff\xff\x0f\x04" "a", @"a snappy stream with a huge declared length");
    // malformed snappy length header
    ASSERT_REJECTS("=srl\x22\x00\x06\xff\xff\xff\xff\xff\xff", @"a malformed snappy header");
    // literal "\x64\x00", then a copy with one of its two offset bytes; the
    // missing byte must not come from csnappy's scratch buffer
    ASSERT_REJECTS("=srl\x22\x00\x06\x05\x04\x64\x00\x0a\x01", @"a snappy copy with a truncated offset");
}

- (void)testHugeCounts
{
    // ARRAY / HASH declaring 2^32-1 elements in a 13-byte packet
    ASSERT_REJECTS("=srl\x02\x00\x2b\xff\xff\xff\xff\x0f\x01", @"an ARRAY count past the end");
    ASSERT_REJECTS("=srl\x02\x00\x2a\xff\xff\xff\xff\x0f\x01", @"a HASH count past the end");
}

// decodes the Perl fixture packet called name and compares it to the value make_fixtures.pl encoded
- (void)assertFixture:(NSString *)name version:(int)version decoder:(SrlDecoder *)decoder
{
    NSData *data = fixture(name);
    STAssertNotNil(data, @"no fixture %@", name);
    if (!data)
        return;
    decoder.binaryStrings = YES;
    NSError *err = nil;
    id header = nil;
    id obj = [decoder decode:data header:&header error:&err];
    STAssertNil(err, @"%@: %@", name, err);
    STAssertEqualObjects(obj, fixture_value(version), @"%@ decoded to the wrong value", name);
    if ([name rangeOfString:@"header"].location != NSNotFound)
        STAssertEqualObjects(header, (@{@"route": @"objc", @"n": @7}), @"%@ has the wrong header", name);
    else
        STAssertNil(header, @"%@ should have no header", name);
}

- (void)assertFixture:(NSString *)name version:(int)version
{
    [self assertFixture:name version:version decoder:[[SrlDecoder alloc] init]];
}

- (void)testPerlRawFixtures
{
    for (int v = 1; v <= 7; v++)
        [self assertFixture:[NSString stringWithFormat:@"raw_v%d", v] version:v];
    for (int v = 2; v <= 7; v++)
        [self assertFixture:[NSString stringWithFormat:@"header_v%d", v] version:v];
}

- (void)testPerlSnappyFixtures
{
    [self assertFixture:@"snappy_v1" version:1];
    [self assertFixture:@"snappy_incr_v1" version:1];
    // non-incremental Snappy, document type 1, ended with protocol version 1
    NSMutableData *v2 = [fixture(@"snappy_v1") mutableCopy];
    ((unsigned char *)v2.mutableBytes)[4] = 0x12;
    [self assertRejects:v2.bytes length:v2.length what:@"non-incremental Snappy in version 2"];
    for (int v = 2; v <= 7; v++)
        [self assertFixture:[NSString stringWithFormat:@"snappy_v%d", v] version:v];
}

- (void)testVersions
{
    // the magic has to match the version: "=srl" for 1 and 2, "=\xF3rl" from 3 on
    ASSERT_REJECTS("=srl\x03\x00\x01", @"version 3 with the old magic");
    ASSERT_REJECTS("=\xF3rl\x02\x00\x01", @"version 2 with the new magic");
    ASSERT_REJECTS("=\xC3\xB3rl\x03\x00\x01", @"a UTF-8 encoded magic");
    ASSERT_REJECTS("=\xF3rl\x08\x00\x01", @"version 8");
    ASSERT_REJECTS("=srl\x00\x00\x01", @"version 0");
    // document types 5 to 7 are reserved
    ASSERT_REJECTS("=\xF3rl\x57\x00\x01", @"document type 5");
    ASSERT_REJECTS("=\xF3rl\x77\x00\x01", @"document type 7");

    SrlDecoder *decoder = [[SrlDecoder alloc] init];
    NSError *err = nil;
    NSData *v3 = [NSData dataWithBytes:"=\xF3rl\x03\x00\x05" length:7];
    STAssertEqualObjects([decoder decode:v3 error:&err], @5, @"a version 3 document should decode: %@", err);
    // header user data is decoded only on request, and only from version 2
    id header = @"unset";
    NSData *v2 = [NSData dataWithBytes:"=srl\x02\x02\x01\x07\x05" length:9];
    STAssertEqualObjects([decoder decode:v2 header:&header error:&err], @5, @"no body with header data: %@", err);
    STAssertEqualObjects(header, @7, @"wrong header data");
    NSData *v1 = [NSData dataWithBytes:"=srl\x01\x02\x01\x07\x05" length:9];
    STAssertEqualObjects([decoder decode:v1 header:&header error:&err], @5, @"no version 1 body: %@", err);
    STAssertNil(header, @"version 1 header suffix is opaque");
}

- (id)decodeBytes:(const char *)bytes length:(size_t)length
{
    SrlDecoder *decoder = [[SrlDecoder alloc] init];
    NSError *err = nil;
    id obj = [decoder decode:[NSData dataWithBytes:bytes length:length] error:&err];
    STAssertNil(err, @"%@", err);
    return obj;
}

#define DECODE(__packet) [self decodeBytes:(__packet) length:sizeof(__packet) - 1]

- (void)testNewTags
{
    STAssertEqualObjects(DECODE("=\xF3rl\x03\x00\x39"), [NSNull null], @"CANONICAL_UNDEF");
    STAssertEqualObjects(DECODE("=\xF3rl\x05\x00\x35"), @YES, @"YES");
    STAssertEqualObjects(DECODE("=\xF3rl\x05\x00\x34"), @NO, @"NO");
    STAssertEqualObjects(DECODE("=\xF3rl\x05\x00\x38\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x80\xff\xbf"),
                         @-1.5, @"FLOAT_128");
    STAssertEqualObjects(DECODE("=\xF3rl\x06\x00\x3c\xf0\xa2\x04"), @-70000, @"NEG_VARINT");
    STAssertEqualObjects(DECODE("=\xF3rl\x06\x00\x3c\x80\x80\x80\x80\x80\x80\x80\x80\x80\x01"),
                         [NSNumber numberWithLongLong:LLONG_MIN], @"the smallest NEG_VARINT");
    STAssertEqualObjects(DECODE("=\xF3rl\x06\x00\x3e\xff"), [NSNull null], @"UNDEF_DEADLY");
    NSString *wide = [NSString stringWithFormat:@"%C%C", (unichar)0x263a, (unichar)5];
    STAssertEqualObjects(DECODE("=\xF3rl\x06\x00\x3e\x27\x08" "9_786.05"), wide, @"a UTF-8 v-string");
    STAssertEqualObjects(DECODE("=\xF3rl\x06\x00\x3e\x26\x04" "v1.2"),
                         [NSData dataWithBytes:"\x01\x02" length:2], @"a binary v-string");

    // tags newer than the document's protocol version
    ASSERT_REJECTS("=srl\x02\x00\x39", @"CANONICAL_UNDEF in version 2");
    ASSERT_REJECTS("=\xF3rl\x04\x00\x35", @"YES in version 4");
    ASSERT_REJECTS("=\xF3rl\x04\x00\x38\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x80\xff\xbf",
                   @"FLOAT_128 in version 4");
    ASSERT_REJECTS("=\xF3rl\x05\x00\x3c\x05", @"NEG_VARINT in version 5");
    ASSERT_REJECTS("=\xF3rl\x05\x00\x3e\xff", @"EXTEND in version 5");
    // malformed new tags
    ASSERT_REJECTS("=\xF3rl\x06\x00\x36", @"RESERVED_0");
    ASSERT_REJECTS("=\xF3rl\x06\x00\x37", @"RESERVED_1");
    ASSERT_REJECTS("=\xF3rl\x06\x00\x3c\x00", @"a zero NEG_VARINT");
    ASSERT_REJECTS("=\xF3rl\x06\x00\x3c\x81\x80\x80\x80\x80\x80\x80\x80\x80\x01", @"a NEG_VARINT past 2**63");
    ASSERT_REJECTS("=\xF3rl\x06\x00\x3e\x02", @"an unknown extended tag");
    ASSERT_REJECTS("=\xF3rl\x06\x00\x3e\x01\x03\x01\x02\x08", @"DECLARE in version 6");
    ASSERT_REJECTS("=\xF3rl\x06\x00\x3e\x26\x00", @"an empty v-string");
    ASSERT_REJECTS("=\xF3rl\x06\x00\x3e\x26\x03" "1.a", @"a v-string with a letter");
    ASSERT_REJECTS("=\xF3rl\x06\x00\x3e\x26\x03" "1._", @"a v-string component starting with _");
    ASSERT_REJECTS("=\xF3rl\x06\x00\x3e\x26\x03" "300", @"a binary v-string above 127");
    ASSERT_REJECTS("=\xF3rl\x06\x00\x3e\x27\x03" "1.2", @"a UTF-8 v-string below 128");
}

// a v7 document: a LONG_DOUBLE declaration of format with the size of our long double, then body
static NSData *declared(unsigned char format, const char *body, size_t length)
{
    NSMutableData *data = [NSMutableData dataWithBytes:"=\xF3rl\x07\x00\x3e\x01\x03\x01" length:10];
    unsigned char descriptor[2] = { format, sizeof(long double) };
    [data appendBytes:descriptor length:2];
    [data appendBytes:body length:length];
    return data;
}

- (void)testDeclarations
{
    // the format ID of this build's long double, on a little-endian host
    unsigned char format = LDBL_MANT_DIG == 53 ? 1 : LDBL_MANT_DIG == 64 ? 2 : LDBL_MANT_DIG == 113 ? 3 : 127;
    NSMutableData *value = [NSMutableData dataWithBytes:"\x24" length:1];
    long double number = 2.5L;
    [value appendBytes:&number length:sizeof number];

    SrlDecoder *decoder = [[SrlDecoder alloc] init];
    NSError *err = nil;
    STAssertEqualObjects([decoder decode:declared(format, value.bytes, value.length) error:&err], @2.5,
                         @"a declared LONG_DOUBLE should decode: %@", err);
    STAssertEqualObjects([decoder decode:declared(format, "\x05", 1) error:&err], @5,
                         @"a declaration with no LONG_DOUBLE after it should decode: %@", err);
    STAssertEqualObjects(DECODE("=\xF3rl\x07\x00\x22\x00\x00\xc0\x3f"), @1.5, @"a v7 FLOAT is little endian");

    NSData *bad[] = {
        // a LONG_DOUBLE without a declaration
        [NSData dataWithBytes:"=\xF3rl\x07\x00\x24" length:7],
        // opaque and unknown layouts, and a format that is not ours
        declared(127, value.bytes, value.length),
        declared(5, value.bytes, value.length),
        declared(format ^ 0x80, value.bytes, value.length),
        // a second declaration
        declared(format, "\x3e\x01\x03\x01\x01\x08\x05", 7),
        // an unknown kind
        [NSData dataWithBytes:"=\xF3rl\x07\x00\x3e\x01\x03\x02\x01\x08\x05" length:13],
        // a descriptor of the wrong length, and a payload length past the end
        [NSData dataWithBytes:"=\xF3rl\x07\x00\x3e\x01\x04\x01\x01\x08\x00\x05" length:14],
        [NSData dataWithBytes:"=\xF3rl\x07\x00\x3e\x01\x09\x01\x01\x08" length:12],
        // declarations after value decoding started, or tracked
        [NSData dataWithBytes:"=\xF3rl\x07\x00\x41\x3e\x01\x03\x01\x01\x08\x05" length:14],
        [NSData dataWithBytes:"=\xF3rl\x07\x00\xbe\x01\x03\x01\x01\x08\x05" length:13],
        // only declarations, no value
        declared(format, "", 0),
        // [REFP, COPY] back into the declaration
        declared(format, "\x41\x29\x01", 3),
        declared(format, "\x41\x2f\x01", 3),
    };
    for (size_t i = 0; i < sizeof bad / sizeof bad[0]; i++)
        [self assertRejects:bad[i].bytes length:bad[i].length what:[NSString stringWithFormat:@"bad declaration %zu", i]];
}

- (void)testCopyTargets
{
    // [ "ab", COPY ], [ "\u00e9", COPY ] and [ BINARY "ab", COPY ], with and without the track flag
    STAssertEqualObjects(DECODE("=srl\x02\x00\x42\x62" "ab" "\x2f\x02"),
                         (@[[NSData dataWithBytes:"ab" length:2], [NSData dataWithBytes:"ab" length:2]]), @"a COPY of a SHORT_BINARY");
    STAssertEqualObjects(DECODE("=srl\x02\x00\x42\xa7\x02\xc3\xa9\x2f\x02"), (@[@"\u00e9", @"\u00e9"]), @"a COPY of a STR_UTF8");
    STAssertEqualObjects(DECODE("=srl\x02\x00\x42\x26\x02" "ab" "\x2f\x02"),
                         (@[[NSData dataWithBytes:"ab" length:2], [NSData dataWithBytes:"ab" length:2]]), @"a COPY of a BINARY");
    // [ [1], COPY ] in every version, [ "ab", COPY, COPY of the COPY ], [ 1, COPY ], [ \"ab", COPY of the REFN ]
    ASSERT_REJECTS("=srl\x01\x00\x42\x41\x01\x2f\x07", @"a version 1 COPY of an array");
    ASSERT_REJECTS("=srl\x02\x00\x42\x41\x01\x2f\x02", @"a version 2 COPY of an array");
    ASSERT_REJECTS("=\xF3rl\x07\x00\x42\x41\x01\x2f\x02", @"a version 7 COPY of an array");
    ASSERT_REJECTS("=srl\x02\x00\x43\x62" "ab" "\x2f\x02\x2f\x05", @"a COPY of a COPY");
    ASSERT_REJECTS("=srl\x02\x00\x42\x01\x2f\x02", @"a COPY of an integer");
    ASSERT_REJECTS("=srl\x02\x00\x42\x28\x62" "ab" "\x2f\x02", @"a COPY of a reference");
}

- (void)testPerlZlibFixtures
{
    for (int v = 3; v <= 7; v++)
        [self assertFixture:[NSString stringWithFormat:@"zlib_v%d", v] version:v];
    // zlib arrived in protocol version 3
    ASSERT_REJECTS("=srl\x32\x00\x01\x09\x78\x9c\x63\x04\x00\x00\x02\x00\x02", @"zlib in version 2");
    // a 1GB body, over the default limit, and one that no 9 byte stream can produce
    ASSERT_REJECTS("=\xF3rl\x33\x00\x80\x80\x80\x80\x04\x09\x78\x9c\x63\x04\x00\x00\x02\x00\x02", @"an oversized zlib body");
    ASSERT_REJECTS("=\xF3rl\x33\x00\x80\x80\x01\x09\x78\x9c\x63\x04\x00\x00\x02\x00\x02", @"an impossible zlib body");
    // the stream holds the one byte body \x01, but the header claims 2, or the stream is cut short
    STAssertEqualObjects(DECODE("=\xF3rl\x33\x00\x01\x09\x78\x9c\x63\x04\x00\x00\x02\x00\x02"), @1, @"a minimal zlib body");
    ASSERT_REJECTS("=\xF3rl\x33\x00\x02\x09\x78\x9c\x63\x04\x00\x00\x02\x00\x02", @"a zlib body shorter than declared");
    ASSERT_REJECTS("=\xF3rl\x33\x00\x01\x05\x78\x9c\x63\x04\x00", @"a truncated zlib stream");
    ASSERT_REJECTS("=\xF3rl\x33\x00\x01\x09\x78\x9c\x63\x04", @"a zlib length past the end");
}

- (void)testPerlZstdFixtures
{
    for (int v = 4; v <= 7; v++) {
        NSString *name = [NSString stringWithFormat:@"zstd_v%d", v];
#ifdef SRL_HAVE_ZSTD
        [self assertFixture:name version:v];
#else
        NSError *err = nil;
        STAssertNil([[[SrlDecoder alloc] init] decode:fixture(name) error:&err], @"%@ decoded without zstd", name);
        STAssertTrue([[err localizedDescription] rangeOfString:@"zstd not supported in this build"].location != NSNotFound,
                     @"%@: unexpected error %@", name, err);
#endif
    }
    NSMutableData *v3 = [fixture(@"zstd_v4") mutableCopy];
    ((unsigned char *)v3.mutableBytes)[4] = 0x43;
    [self assertRejects:v3.bytes length:v3.length what:@"zstd in version 3"];
#ifdef SRL_HAVE_ZSTD
    // a frame of the one byte body \x01 without a content size, then with one, and with a second frame after it
    ASSERT_REJECTS("=\xF3rl\x44\x00\x0a\x28\xb5\x2f\xfd\x00\x48\x09\x00\x00\x01", @"a zstd frame without a content size");
    STAssertEqualObjects(DECODE("=\xF3rl\x44\x00\x0a\x28\xb5\x2f\xfd\x20\x01\x09\x00\x00\x01"), @1, @"a minimal zstd body");
    ASSERT_REJECTS("=\xF3rl\x44\x00\x14\x28\xb5\x2f\xfd\x20\x01\x09\x00\x00\x01\x28\xb5\x2f\xfd\x20\x01\x09\x00\x00\x01",
                   @"two zstd frames");
#endif
}

static NSData *checksum_key(void)
{
    return [NSData dataWithBytes:"\x00\x01\x02\x03\x04\x05\x06\x07\x08\x09\x0a\x0b\x0c\x0d\x0e\x0f" length:16];
}

static NSData *hex(const char *string)
{
    NSMutableData *data = [NSMutableData data];
    for (; string[0] && string[1]; string += 2) {
        unsigned int byte;
        sscanf(string, "%2x", &byte);
        unsigned char b = byte;
        [data appendBytes:&b length:1];
    }
    return data;
}

- (SrlDecoder *)checksumDecoder:(NSString *)policy key:(NSData *)key warnings:(NSMutableArray *)warnings
{
    SrlDecoder *decoder = [[SrlDecoder alloc] init];
    decoder.checksumPolicy = policy;
    decoder.checksumKey = key;
    decoder.warningHandler = ^(NSString *message) { [warnings addObject:message]; };
    return decoder;
}

- (void)testPerlChecksumFixtures
{
    NSMutableArray *names = [NSMutableArray array];
    for (int v = 6; v <= 7; v++) {
        for (int mode = 1; mode <= 3; mode++)
            [names addObject:[NSString stringWithFormat:@"checksum%d_v%d", mode, v]];
        [names addObject:[NSString stringWithFormat:@"checksum_snappy_v%d", v]];
        [names addObject:[NSString stringWithFormat:@"checksum_zlib_v%d", v]];
#ifdef SRL_HAVE_ZSTD
        [names addObject:[NSString stringWithFormat:@"checksum_zstd_v%d", v]];
#endif
        [names addObject:[NSString stringWithFormat:@"checksum_header_v%d", v]];
    }
    NSMutableArray *warnings = [NSMutableArray array];
    for (NSString *name in names) {
        int version = [[name substringFromIndex:name.length - 1] intValue];
        // verified with the key under every policy that verifies
        for (NSString *policy in @[@"verify-if-available", @"die", @"require_key"])
            [self assertFixture:name version:version decoder:[self checksumDecoder:policy key:checksum_key() warnings:warnings]];
        STAssertEqualObjects(warnings, @[], @"%@ warned with a key", name);
        // without a key the default policy warns and decodes, as Perl does
        [self assertFixture:name version:version decoder:[self checksumDecoder:nil key:nil warnings:warnings]];
        STAssertTrue(warnings.count == 1, @"%@ should warn once without a key: %@", name, warnings);
        [warnings removeAllObjects];
    }
}

- (void)testChecksumPolicies
{
    NSMutableArray *warnings = [NSMutableArray array];
    NSData *good = fixture(@"checksum3_v7");
    // a flipped tag byte, and a flipped payload byte (part of the "abcd" string)
    NSMutableData *badTag = [good mutableCopy];
    ((unsigned char *)badTag.mutableBytes)[10] ^= 1;
    NSMutableData *badPayload = [good mutableCopy];
    ((unsigned char *)badPayload.mutableBytes)[good.length - 10] ^= 1;
    NSData *wrongKey = [SrlDecoder prepareChecksumKey:[@"objc" dataUsingEncoding:NSUTF8StringEncoding] optionalKey:nil];
    NSError *err = nil;

    STAssertEqualObjects(wrongKey, hex("8adde0bb692995d1455f0bf95384af29"), @"prepareChecksumKey differs from Perl");
    STAssertEqualObjects([SrlDecoder prepareChecksumKey:[@"objc" dataUsingEncoding:NSUTF8StringEncoding]
                                            optionalKey:[@"salt" dataUsingEncoding:NSUTF8StringEncoding]],
                         hex("2f6bba75e037dc3a383b14c3b1ac5c3f"), @"prepareChecksumKey with an optional key differs from Perl");

    struct { NSString *policy; NSData *key; NSData *data; BOOL decodes; int warnings; } cases[] = {
        // a mismatch is always an error when the tag is verified
        { nil, checksum_key(), badTag, NO, 0 },
        { nil, checksum_key(), badPayload, NO, 0 },
        { nil, wrongKey, good, NO, 0 },
        { @"die", wrongKey, good, NO, 0 },
        // verify-if-available without a key cannot notice the damage
        { nil, nil, badTag, YES, 1 },
        { @"verify_if_available", nil, badTag, YES, 1 },
        // die and allow_unsigned need a key for checksummed documents, but accept unprotected ones
        { @"die", nil, good, NO, 0 },
        { @"allow-unsigned", nil, fixture(@"raw_v7"), YES, 0 },
        // the require policies need a key and reject unprotected documents and weaker modes
        { @"require_key", nil, good, NO, 0 },
        { @"require-key", checksum_key(), fixture(@"raw_v7"), NO, 0 },
        { @"require_v1", checksum_key(), fixture(@"checksum1_v7"), YES, 0 },
        { @"require_v2", checksum_key(), fixture(@"checksum1_v7"), NO, 0 },
        { @"require_v2", checksum_key(), fixture(@"checksum2_v7"), YES, 0 },
        { @"require_v3", checksum_key(), fixture(@"checksum2_v6"), NO, 0 },
        { @"require_v3", checksum_key(), good, YES, 0 },
        // ignore skips verification, even with a key
        { @"ignore", checksum_key(), badTag, YES, 0 },
        { @"ignore-warn", checksum_key(), badTag, YES, 1 },
        { @"ignore_warn", checksum_key(), fixture(@"raw_v7"), YES, 0 },
        // strict policies take only 16 byte keys; the others pad and warn
        { @"die", [NSData dataWithBytes:"short" length:5], good, NO, 0 },
        { nil, [NSData dataWithBytes:"short" length:5], good, NO, 1 },
        { @"no-such-policy", checksum_key(), good, NO, 0 },
    };
    for (size_t i = 0; i < sizeof cases / sizeof cases[0]; i++) {
        [warnings removeAllObjects];
        SrlDecoder *decoder = [self checksumDecoder:cases[i].policy key:cases[i].key warnings:warnings];
        id obj = [decoder decode:cases[i].data error:&err];
        if (cases[i].decodes)
            STAssertNotNil(obj, @"case %zu (%@) should decode: %@", i, cases[i].policy, err);
        else
            STAssertNil(obj, @"case %zu (%@) should be rejected", i, cases[i].policy);
        STAssertTrue((int)warnings.count == cases[i].warnings, @"case %zu (%@) warned %@", i, cases[i].policy, warnings);
    }

    // checksummed types before version 6, and the envelope's framing
    ASSERT_REJECTS("=\xF3rl\x85\x00\x00\x08\x00\x00\x00\x00\x00\x00\x00\x00\x01\x01", @"a checksum in version 5");
    ASSERT_REJECTS("=\xF3rl\x86\x00\x00\x07\x00\x00\x00\x00\x00\x00\x00\x01\x01", @"a checksum of the wrong length");
    ASSERT_REJECTS("=\xF3rl\x86\x00\x00\x08\x00\x00\x00\x00\x00\x00\x00\x00\x05\x01", @"a payload length past the end");
    ASSERT_REJECTS("=\xF3rl\x86\x00\x00\x30\x00\x00\x00", @"a checksum length past the end");
    // the payload must end with the body; bytes after the payload are not part of the document
    ASSERT_REJECTS("=\xF3rl\x86\x00\x00\x08\x00\x00\x00\x00\x00\x00\x00\x00\x02\x01\x01", @"a payload with trailing bytes");
    NSMutableData *trailing = [good mutableCopy];
    [trailing appendBytes:"\x01" length:1];
    STAssertNotNil([[self checksumDecoder:nil key:checksum_key() warnings:warnings] decode:trailing error:&err],
                   @"bytes after the payload should be ignored: %@", err);
    // non-incremental Snappy is valid in a checksummed document, which bounds it
    NSData *snappy = hex("3df3726c96000008000000000000000003010001");
    STAssertEqualObjects([[self checksumDecoder:@"ignore" key:nil warnings:warnings] decode:snappy error:&err], @1,
                         @"checksummed non-incremental Snappy: %@", err);
}

- (void)testRepeatedStrings
{
    // repeated string and data instances must not become REFP tags, which Perl reads as references
    NSString *s = @"CIAO CIAO CIAO CIAO";
    NSString *t = @"ab";
    NSData *d = [NSData dataWithBytes:"abcdefgh" length:8];
    NSData *data = [@[s, s, t, t, d, d] encodeSrl];
    const char expected[] = "=srl\x02\x00\x46"
        "\x27\x13" "CIAO CIAO CIAO CIAO" "\x2f\x02"
        "\x27\x02" "ab" "\x27\x02" "ab"
        "\x68" "abcdefgh" "\x2f\x21";
    STAssertEqualObjects(data, [NSData dataWithBytes:expected length:sizeof expected - 1], @"unexpected encoding %@", data);
}

- (void)testPerlFrozenObjects
{
    // [Pt->new(x => 5), Pt->new(x => 6)] from Perl with freeze_callbacks, where
    // Pt's FREEZE returns ($self->{x}, "y"): OBJECT_FREEZE, then OBJECTV_FREEZE
    const char packet[] = "=\xf3rl\x03\x00\x42\x32\x62" "Pt" "\x28\x2b\x02\x05\x61" "y"
        "\x33\x03\x28\x2b\x02\x06\x61" "y";
    SrlDecoder *decoder = [[SrlDecoder alloc] init];
    decoder.binaryStrings = YES;
    NSError *err = nil;
    NSArray *objs = [decoder decode:[NSData dataWithBytes:packet length:sizeof packet - 1] error:&err];
    STAssertNil(err, @"Perl frozen objects refused: %@", err);
    STAssertTrue([objs count] == 2, @"expected two objects, got %@", objs);
    for (NSUInteger i = 0; i < [objs count]; i++) {
        SrlObject *obj = [objs objectAtIndex:i];
        STAssertTrue([obj isKindOfClass:[SrlObject class]] && obj.frozen, @"object %lu is not a frozen SrlObject: %@", (unsigned long)i, obj);
        STAssertEqualObjects(obj.className, @"Pt", @"wrong class name");
        NSArray *values = obj.objData;
        STAssertTrue([values count] == 2 && [[values objectAtIndex:0] intValue] == (int)(5 + i), @"wrong FREEZE values %@", values);
    }
    // written back as frozen objects, so the writer's THAW can rebuild them
    SrlEncoder *encoder = [[SrlEncoder alloc] init];
    encoder.binaryStrings = YES;
    NSData *encoded = [encoder encode:objs];
    NSData *args = hex("282b0205");
    STAssertTrue([encoded rangeOfData:args options:0 range:NSMakeRange(0, encoded.length)].location != NSNotFound,
                 @"FREEZE arguments should use REFN followed by ARRAY: %@", encoded);
    NSArray *again = [decoder decode:encoded error:&err];
    STAssertNil(err, @"re-encoded frozen objects refused: %@", err);
    STAssertTrue([[again objectAtIndex:1] isKindOfClass:[SrlObject class]] && ((SrlObject *)[again objectAtIndex:1]).frozen,
                 @"frozen flag lost in a round trip: %@", again);
}

- (void)testUncompressedSizeLimit
{
    NSData *data = fixture(@"snappy_v7");
    SrlDecoder *decoder = [[SrlDecoder alloc] init];
    NSError *err = nil;
    STAssertTrue(decoder.maxUncompressedSize == 256 * 1024 * 1024, @"the default limit should be 256MB");
    decoder.maxUncompressedSize = 64;
    STAssertNil([decoder decode:data error:&err], @"a body over the limit should be refused");
    STAssertNotNil(err, @"no error reported for a body over the limit");
    decoder.maxUncompressedSize = 0;
    STAssertNotNil([decoder decode:data error:&err], @"no limit should decode the body: %@", err);
}

- (void)setUp
{
    [super setUp];
    sereal = [[Sereal alloc] init];
    // Set-up code here.
}

- (void)tearDown
{
    // Tear-down code here.
    
    [super tearDown];
}

- (void)testEncoding
{
    NSDate *date = [NSDate date];
    NSDictionary *dict = [NSDictionary dictionaryWithObjectsAndKeys:
                          @"CIAO", @"key",
                          @"1", @"key2",
                          [@"CIAO" mutableCopy], @"copy",
                          @"CIAO", @"refp",
                          date, @"date",
                          [NSArray arrayWithObjects:@"BLAH", @"DIOKANE", date, nil], @"array",
                          nil];
    NSData *data = [dict encodeSrl];//[sereal encode:dict];

    STAssertNotNil(data, @"Can't encode a simple structure");
}

- (void)testDecoding
{
    NSData *data = [NSData dataWithBytesNoCopy:encoded_test length:sizeof(encoded_test) freeWhenDone:NO];
    
    [NSData setPerlCompatible:YES]; // sereal.perlCompatible = YES;
    id obj = [data decodeSrl]; // [sereal decode:data];
    [NSData setPerlCompatible:NO]; // sereal.perlCompatible = NO;

    STAssertNotNil(obj, @"Can't decode a simple message");
    STAssertTrue([obj isKindOfClass:[NSArray class]], @"Decoded object is not an array");
    STAssertTrue([obj count] == 3, @"Array count doesn't match");
    STAssertTrue([[obj objectAtIndex:2] isKindOfClass:[SrlObject class]], @"Last element is not an SrlObject");
    NSDictionary *dict1 = [obj objectAtIndex:0];
    STAssertTrue([dict1 isKindOfClass:[NSDictionary class]], @"Decoded object is not a dictionary");

    NSDictionary *dict2 = [obj objectAtIndex:1];
    STAssertTrue([dict2 isKindOfClass:[NSDictionary class]], @"Decoded object is not a dictionary");
    
    NSArray *ar1 = [dict1 objectForKey:@"b"];
    STAssertTrue([ar1 isKindOfClass:[NSArray class]], @"Decoded object is not an array");

    NSArray *ar2 = [dict2 objectForKey:@"b"];
    STAssertTrue([ar2 isKindOfClass:[NSArray class]], @"Decoded object is not an array");
    
    STAssertTrue(ar1 == ar2, @"The two arrays are not the same instance");
    
    STAssertTrue([dict1 objectForKey:@"c"] == [NSNull null], @"'c' is not null in the first dictionary");
    
    STAssertTrue([[dict2 objectForKey:@"c"] isEqual:@"kakka"], @"'c' is not what expected in the second dictionary");
}

- (void)testFacadeOptionsReadBack
{
    // binaryStrings had a setter but no getter, so it, and perlCompatible
    // which reads it, always read back as NO
    Sereal *sereal = [[Sereal alloc] init];
    sereal.perlCompatible = YES;
    STAssertTrue(sereal.binaryStrings, @"binaryStrings does not read back");
    STAssertTrue(sereal.perlCompatible, @"perlCompatible does not read back");
    STAssertTrue(sereal.decoder.binaryStrings && sereal.encoder.binaryStrings, @"binaryStrings not passed on");
    sereal.binaryStrings = NO;
    STAssertFalse(sereal.perlCompatible, @"perlCompatible ignores binaryStrings");
}

- (void)testRoundTrip
{
    NSDate *date = [NSDate date];
    /* long enough that neither Apple nor GNUstep stores it inside the
     * pointer, where equal strings are always the same instance */
    NSString *ciao = @"CIAO CIAO CIAO CIAO";
    char bytes[6] = { 'a', 'b', 'c', 'd', 'e', 'f' };
    NSData *dataref = [NSData dataWithBytes:bytes length:6];
    NSDictionary *dict = [NSDictionary dictionaryWithObjectsAndKeys:
                          ciao, @"key",
                          @"1", @"key2",
                          [ciao mutableCopy], @"copy",
                          ciao, @"refp",
                          date, @"date",
                          dataref, @"data1",
                          dataref, @"data2",
                          [dataref mutableCopy], @"data3",
                          [NSNumber numberWithFloat:34.5], @"float",
                          [NSNumber numberWithDouble:45.7], @"double",
                          [NSArray arrayWithObjects:@"BLAH", @"DIOKANE", date, nil], @"array",
                          [NSArray arrayWithObjects:@-17, @-16, @-15, @-14, @-13, @-12, @-11, @-10, @-9, @-8, @-7, @-6, @-5, @-4, @-3, @-2, @-1,
                           @0, @1, @2, @3, @4, @5, @6, @7, @8, @9, @10, @11, @12, @13, @14, @15, @16, @17, nil], @"array2",
                          nil];
    NSData *data = [dict encodeSrl];//[sereal encode:dict];
    
    id obj = [data decodeSrl];//[sereal decode:data];

    STAssertTrue([obj isKindOfClass:[NSDictionary class]], @"Didn't get back a dictionary");
    STAssertTrue([obj count] == [dict count], @"Didn't get the same amount of items in the decoded dictionary");

    NSString *ciaostr = [obj objectForKey:@"key"];
    STAssertEqualObjects(ciaostr, ciao, @"Didn't get the same value for 'key'");
    // a repeated string is a COPY of the first, not a reference to it
    NSString *ciaoref = [obj objectForKey:@"refp"];
    STAssertEqualObjects(ciaostr, ciaoref, @"Didn't get the same value for 'refp'");

    NSString *ciaocopy = [obj objectForKey:@"copy"];
    STAssertFalse(ciaostr == ciaocopy, @"Got the same instance for 'copy'");
    STAssertEqualObjects(ciaostr, ciaocopy, @"Didn't get the same value for 'copy'");
    
    id dateObj = [obj objectForKey:@"date"];
    STAssertTrue([dateObj isKindOfClass:[NSDate class]], @"Can't get back an object for 'date'");
    STAssertEqualObjects(dateObj, date, @"Date objects differ");
    
    id arrayObj = [obj objectForKey:@"array"];
    STAssertTrue([arrayObj isKindOfClass:[NSArray class]], @"Can't get back an array object");
    STAssertTrue([arrayObj count] == 3, @"Didn't get the same amount of items inside the array object");
    
    id dateRef = [arrayObj lastObject];
    STAssertTrue([dateRef isKindOfClass:[NSDate class]], @"Can't get a date object as last element of the array");
    STAssertTrue(dateRef == dateObj, @"Didn't get the same instance for second date object (should be a refp)");

    
    id floatObj = [obj objectForKey:@"float"];
    STAssertTrue([floatObj isKindOfClass:[NSNumber class]], @"Can't get a number for 'float'");
    /* GNUstep keeps every float NSNumber as a double */
    STAssertTrue(strcmp([floatObj objCType], [[NSNumber numberWithFloat:0.5] objCType]) == 0, @"Can't get a float back");
    STAssertTrue(34.5 == [floatObj floatValue], @"Can't get the correct float value back");
    
    id doubleObj = [obj objectForKey:@"double"];
    STAssertTrue([doubleObj isKindOfClass:[NSNumber class]], @"Can't get a number for 'double'");
    STAssertTrue(strcmp([doubleObj objCType], @encode(double)) == 0, @"Can't get a double back");
    STAssertTrue(45.7 == [doubleObj doubleValue], @"Can't get the correct double value back");

    NSArray *array2 = [obj objectForKey:@"array2"];
    STAssertTrue([array2 isKindOfClass:[NSArray class]], @"Can't get back an array object");
    STAssertTrue([array2 count] == 35, @"Didn't get the same amount of items inside the array object");
    for (int i = -17; i <= 17; i++) {
        NSNumber *num = [array2 objectAtIndex:(i + 17)];
        STAssertTrue([num isKindOfClass:[NSNumber class]], @"Can't get a number from array2");
        STAssertTrue([num intValue] == i, @"Wrong number found in array2");
    }
    
    NSData *data1 = [obj objectForKey:@"data1"];
    STAssertTrue([data1 isKindOfClass:[NSData class]], @"Can't get back a NSData object");

    NSData *data2 = [obj objectForKey:@"data2"];
    STAssertTrue([data2 isKindOfClass:[NSData class]], @"Can't get back a NSData object");
    STAssertEqualObjects(data1, data2, @"NSData objects differ");
    
    NSData *data3 = [obj objectForKey:@"data3"];
    STAssertTrue([data3 isKindOfClass:[NSData class]], @"Can't get back a NSData object");
    STAssertTrue(data1 != data3, @"NSData objects are not the same instances");
    STAssertEqualObjects(data1, data3, @"NSData objects differ");

    // TODO - test encoding/decoding of SrlObjects VS native objects
}

//- (void)testProcessEvents
//{
//    NSError *err = nil;
//    sereal.perlCompatible = YES;
//    NSString *eventsDir = @"/Users/xant/src/events";
//    NSFileManager *fm = [NSFileManager defaultManager];
//    NSArray *files = [fm contentsOfDirectoryAtPath:eventsDir error:&err];
//    if (!files && err) {
//        STFail(@"Can't open eventsDir %@ : %@",eventsDir, err);
//    }
//    for (NSString *fName in files) {
////        if (![fName isEqualToString:@"test_000816.in"])
////            continue;
//        NSString *fullPath = [NSString stringWithFormat:@"%@/%@", eventsDir, fName];
//        if (![fullPath hasSuffix:@".in"])
//            continue;
//        NSData *data = [fm contentsAtPath:fullPath];
//        id obj = [sereal decode:data error:&err];
//        if (!obj && err) {
//            STFail(@"Can't decode: %@", err);
//        }
//        NSData *encodedData = [sereal encode:obj error:&err];
//        if (!encodedData && err) {
//            STFail(@"Can't encode: %@", err);
//        }
//        
//        NSString *newFileName = [fName stringByReplacingCharactersInRange:NSMakeRange(fName.length - 3, 3) withString:@".out"];
//        [encodedData writeToFile:[NSString stringWithFormat:@"%@/%@", eventsDir, newFileName] atomically:YES];
//    }
//}
@end
