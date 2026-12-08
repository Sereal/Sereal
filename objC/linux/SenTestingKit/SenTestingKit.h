/* A minimal stand-in for Apple's retired SenTestingKit, so SerealTest.m
 * runs unchanged with GNUstep on Linux. Only what SerealTest.m uses. */
#import <Foundation/Foundation.h>

@interface SenTestCase : NSObject
- (void)setUp;
- (void)tearDown;
- (void)failWithMessage:(NSString *)message file:(const char *)file line:(int)line;
@end

#define ST_FAIL(fmt, ...) \
    [self failWithMessage:[NSString stringWithFormat:(fmt), ##__VA_ARGS__] file:__FILE__ line:__LINE__]

#define STFail(fmt, ...) ST_FAIL(fmt, ##__VA_ARGS__)
#define STAssertTrue(expr, fmt, ...) \
    do { if (!(expr)) ST_FAIL(@"(%s) is false: " fmt, #expr, ##__VA_ARGS__); } while (0)
#define STAssertFalse(expr, fmt, ...) \
    do { if ((expr)) ST_FAIL(@"(%s) is true: " fmt, #expr, ##__VA_ARGS__); } while (0)
#define STAssertNil(expr, fmt, ...) \
    do { if ((expr) != nil) ST_FAIL(@"(%s) is not nil: " fmt, #expr, ##__VA_ARGS__); } while (0)
#define STAssertNotNil(expr, fmt, ...) \
    do { if ((expr) == nil) ST_FAIL(@"(%s) is nil: " fmt, #expr, ##__VA_ARGS__); } while (0)
#define STAssertEqualObjects(a, b, fmt, ...) \
    do { id a_ = (a), b_ = (b); \
         if (!(a_ == b_ || [a_ isEqual:b_])) \
             ST_FAIL(@"%@ != %@: " fmt, a_, b_, ##__VA_ARGS__); } while (0)
#define STAssertEquals(a, b, fmt, ...) \
    do { if (!((a) == (b))) ST_FAIL(@"(%s) != (%s): " fmt, #a, #b, ##__VA_ARGS__); } while (0)
#define STAssertNoThrow(expr, fmt, ...) \
    do { @try { (void)(expr); } \
         @catch (id e_) { ST_FAIL(@"threw %@: " fmt, e_, ##__VA_ARGS__); } } while (0)
