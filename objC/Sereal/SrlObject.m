//
//  SrlObject.m
//  Sereal
//
//  Created by xant on 8/10/13.
//  Copyright (c) 2013 Andrea Guzzo. All rights reserved.
//

#import "SrlObject.h"

@interface SrlObject ()
@end

@implementation SrlObject
@synthesize className, objData, frozen;

+ (id)srlObject:(NSString *)name data:(id)data
{
    SrlObject *obj = [[self alloc] initWithName:name data:data];
    return obj;
}

+ (id)srlObject:(NSString *)name data:(id)data frozen:(BOOL)isFrozen
{
    return [[self alloc] initWithName:name data:data frozen:isFrozen];
}

- (id)initWithName:(NSString *)name data:(id)data
{
    return [self initWithName:name data:data frozen:NO];
}

- (id)initWithName:(NSString *)name data:(id)data frozen:(BOOL)isFrozen
{
    self = [super init];
    if (self) {
        className = name;
        objData = data;
        frozen = isFrozen;
    }
    return self;
}

- (NSString *)description
{
    return [NSString stringWithFormat:@"%@ : %@", self.className, self.objData];
}

- (id)copyWithZone:(NSZone *)zone
{
    return [SrlObject srlObject:self.className data:self.objData frozen:self.frozen];
}

- (id)valueForUndefinedKey:(NSString *)key
{
    return [self.objData valueForKey:key];
}

- (void)setValue:(id)value forUndefinedKey:(NSString *)key
{
    [self.objData setValue:value forKey:key];
}

- (BOOL)respondsToSelector:(SEL)aSelector
{
    BOOL ret = [super respondsToSelector:aSelector];
    if (!ret)
        ret = [self.objData respondsToSelector:aSelector];
    return ret;
}
@end
