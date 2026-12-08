/* Run every -test... method of every SenTestCase subclass, as SenTestingKit
 * would, and exit non-zero on any failure. */
#import "SenTestingKit/SenTestingKit.h"
#import <objc/runtime.h>
#import <objc/message.h>

static int failures = 0, tests = 0;

@implementation SenTestCase
- (void)setUp {}
- (void)tearDown {}
- (void)failWithMessage:(NSString *)message file:(const char *)file line:(int)line
{
    failures++;
    fprintf(stderr, "not ok: %s:%d: %s\n", file, line, [message UTF8String]);
}
@end

int main(void)
{
    @autoreleasepool {
        int n = objc_getClassList(NULL, 0);
        Class *classes = (__unsafe_unretained Class *)calloc(n, sizeof(Class));
        objc_getClassList(classes, n);
        for (int c = 0; c < n; c++) {
            Class cls = classes[c];
            if (cls == [SenTestCase class] || class_getSuperclass(cls) != [SenTestCase class])
                continue;
            unsigned int m = 0;
            Method *methods = class_copyMethodList(cls, &m);
            for (unsigned int i = 0; i < m; i++) {
                const char *name = sel_getName(method_getName(methods[i]));
                if (strncmp(name, "test", 4) != 0 || strchr(name, ':'))
                    continue;
                int before = failures;
                SenTestCase *t = [[cls alloc] init];
                [t setUp];
                @try {
                    ((void (*)(id, SEL))objc_msgSend)(t, method_getName(methods[i]));
                } @catch (id e) {
                    failures++;
                    fprintf(stderr, "not ok: %s threw %s\n", name, [[e description] UTF8String]);
                }
                [t tearDown];
                tests++;
                printf("%s %s %s\n", failures == before ? "ok" : "not ok", class_getName(cls), name);
            }
            free(methods);
        }
        free(classes);
        printf("# %d tests, %d failures\n", tests, failures);
    }
    return failures ? 1 : 0;
}
