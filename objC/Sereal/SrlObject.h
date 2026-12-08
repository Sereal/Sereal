//
//  SrlObject.h
//  Sereal
//
//  Created by xant on 8/10/13.
//  Copyright (c) 2013 Andrea Guzzo. All rights reserved.
//

#import <Foundation/Foundation.h>

@interface SrlObject : NSObject <NSCopying>

+ (id)srlObject:(NSString *)className data:(id)data;
+ (id)srlObject:(NSString *)className data:(id)data frozen:(BOOL)frozen;
- (id)initWithName:(NSString *)className data:(id)data;
- (id)initWithName:(NSString *)className data:(id)data frozen:(BOOL)frozen;

@property (nonatomic, readonly) NSString *className;
@property (nonatomic, readonly) id objData;
// YES for an object a FREEZE method serialized (Perl's FREEZE/THAW): objData
// holds the array of values FREEZE returned, and the encoder writes it back
// as a frozen object for the writer's THAW to rebuild
@property (nonatomic, readonly) BOOL frozen;

@end
