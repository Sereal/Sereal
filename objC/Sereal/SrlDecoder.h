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
@end
