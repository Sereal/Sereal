//
//  SrlDecoder.h
//  Sereal
//
//  Created by Andrea Guzzo on 8/8/13.
//  Copyright (c) 2013 Andrea Guzzo. All rights reserved.
//

#import <Foundation/Foundation.h>

@interface SrlDecoder : NSObject

- (id)decode:(NSData *)someData;
- (id)decode:(NSData *)someData error:(NSError **)err;
// also decodes the user data in the header suffix (protocol version 2 and later) into *header,
// which is nil when the document has none; Perl's decode_with_header
- (id)decode:(NSData *)someData header:(id *)header error:(NSError **)err;

@property (nonatomic, readonly) NSError *error;

// assume binary/shortbinary contains strings (perl compatibility)
@property (nonatomic, assign) BOOL binaryStrings;

// nesting depth past which decoding fails (default 1000, which fits a 512KB thread stack)
@property (nonatomic, assign) NSUInteger maxRecursionDepth;

// largest body a compressed document may expand to, in bytes; 0 means no limit (default 256MB)
@property (nonatomic, assign) NSUInteger maxUncompressedSize;

// key that verifies the keyed checksums of protocol version 6 and later; the document selects the
// algorithm. It should be 16 bytes: prepareChecksumKey:optionalKey: derives one from any secret,
// as Perl's prepare_checksum_key does
@property (nonatomic, copy) NSData *checksumKey;

// what to do with checksums, with Perl's policy names (hyphens and underscores are interchangeable):
// verify-if-available (the default, used for nil) verifies when a key is set and otherwise warns
// and decodes without authentication; die (allow_unsigned) rejects checksummed documents it can't
// verify; require_key (require, require_v1), require_v2 and require_v3 also reject unprotected
// documents and those below the given checksum mode; ignore and ignore-warn skip verification
@property (nonatomic, copy) NSString *checksumPolicy;

// receives warnings, such as a checksum that could not be verified; nil logs them with NSLog
@property (nonatomic, copy) void (^warningHandler)(NSString *message);

+ (NSData *)prepareChecksumKey:(NSData *)key optionalKey:(NSData *)optionalKey;
@end
