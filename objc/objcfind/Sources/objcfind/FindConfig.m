#import "FindConfig.h"

@implementation FindConfig

+ (NSString*) getXFindConfigDir {
    NSString *xfindConfigDir = [[[NSProcessInfo processInfo] environment] objectForKey:@"XFIND_CONFIG_DIR"];
    if (xfindConfigDir == nil || xfindConfigDir.length == 0) {
        NSString *defaultConfigDir = [[[NSProcessInfo processInfo] environment] objectForKey:@"XDG_CONFIG_HOME"];
        if (defaultConfigDir == nil || defaultConfigDir.length == 0) {
            NSString *homePath = [[[NSProcessInfo processInfo] environment] objectForKey:@"HOME"];
            xfindConfigDir = [NSString pathWithComponents:@[homePath, @".config", @"xfind"]];
        } else {
            xfindConfigDir = [NSString pathWithComponents:@[defaultConfigDir, @"xfind"]];
        }
    }
    return xfindConfigDir;
}

+ (NSString*) getXFindPath {
    NSString *xfindPath = [[[NSProcessInfo processInfo] environment] objectForKey:@"XFIND_PATH"];
    if (xfindPath == nil) {
        NSString *homePath = [[[NSProcessInfo processInfo] environment] objectForKey:@"HOME"];
        xfindPath = [NSString pathWithComponents:@[homePath, @"src", @"xfind"]];
    }
    return xfindPath;
}

- (instancetype) init {
    self = [super init];
    if (self) {
        NSString *xFindPath = [FindConfig getXFindPath];
        self.xfindPath = xFindPath;
        NSString *sharedPath = [NSString pathWithComponents:@[xFindPath, @"shared"]];
        self.fileTypesPath = [NSString pathWithComponents:@[sharedPath, @"filetypes.json"]];
        self.findOptionsPath = [NSString pathWithComponents:@[sharedPath, @"findoptions.json"]];
        self.defaultFindSettingsPath = [NSString pathWithComponents:@[[FindConfig getXFindConfigDir], @"settings.json"]];
    }
    return self;
}

@end
