// Loads the screensaver the way macOS does, runs two copies (as with two
// displays), stops and restarts one, and saves pictures of them.
#define GL_SILENCE_DEPRECATION
#import <ScreenSaver/ScreenSaver.h>
#import <OpenGL/gl3.h>

static int frames, failed;

static void run(NSArray<ScreenSaverView *> *views, double seconds) {
  NSDate *end = [NSDate dateWithTimeIntervalSinceNow:seconds];
  while (end.timeIntervalSinceNow > 0) {
    @autoreleasepool {
      for (ScreenSaverView *view in views) { [view animateOneFrame]; frames++; }
      [NSRunLoop.currentRunLoop runUntilDate:[NSDate dateWithTimeIntervalSinceNow:0.005]];
    }
  }
}

// Whether what was drawn has changed since the last call for the same view
static BOOL changed(ScreenSaverView *view, unsigned *last) {
  NSOpenGLView *gl = view.subviews.firstObject;
  [gl.openGLContext makeCurrentContext];
  glReadBuffer(GL_FRONT);
  static unsigned pixels[480 * 300];
  glReadPixels(0, 0, 480, 300, GL_RGBA, GL_UNSIGNED_BYTE, pixels);
  glReadBuffer(GL_BACK);
  unsigned hash = 0;
  for (int i = 0; i < 480 * 300; i++) hash = hash * 31 + pixels[i];
  BOOL result = hash != *last;
  *last = hash;
  return result;
}

static BOOL save(NSWindow *window, NSString *path) {
  CGImageRef image = CGWindowListCreateImage(CGRectNull, kCGWindowListOptionIncludingWindow,
    (CGWindowID)window.windowNumber, kCGWindowImageBoundsIgnoreFraming);
  if (!image) return NO;
  NSBitmapImageRep *rep = [[NSBitmapImageRep alloc] initWithCGImage:image];
  CGImageRelease(image);
  return [[rep representationUsingType:NSBitmapImageFileTypePNG properties:@{}] writeToFile:path atomically:YES];
}

int main(int argc, char **argv) {
  @autoreleasepool {
    [NSApplication sharedApplication];
    NSApp.activationPolicy = NSApplicationActivationPolicyAccessory;
    NSBundle *bundle = [NSBundle bundleWithPath:@(argv[1])];
    NSError *error;
    if (![bundle loadAndReturnError:&error]) { NSLog(@"FAIL: %@", error); return 1; }
    NSMutableArray *views = [NSMutableArray array], *windows = [NSMutableArray array];
    for (int i = 0; i < 2; i++) {
      NSRect frame = NSMakeRect(40 + i * 500, 100, 480, 300);
      ScreenSaverView *view = [[bundle.principalClass alloc] initWithFrame:NSMakeRect(0, 0, 480, 300) isPreview:i == 1];
      if (!view) { NSLog(@"FAIL: no view"); return 1; }
      NSWindow *window = [[NSWindow alloc] initWithContentRect:frame styleMask:NSWindowStyleMaskBorderless
        backing:NSBackingStoreBuffered defer:NO];
      window.releasedWhenClosed = NO;
      window.contentView = view;
      [window orderFront:nil];
      [views addObject:view];
      [windows addObject:window];
      [view startAnimation];
    }
    unsigned hashes[2] = {0, 0};
    for (int second = 1; second <= 9; second++) {
      run(views, 1);
      for (int i = 0; i < 2; i++)
        if (!changed(views[i], &hashes[i])) { printf("FAIL: copy %d is frozen at %d s\n", i, second); failed = 1; }
      for (int i = 0; i < 2; i++)
        if (!save(windows[i], [NSString stringWithFormat:@"%s/saver-%d-%d.png", argv[2], i, second])) NSLog(@"FAIL: no picture");
    }
    printf("frames drawn: %d\n", frames);
    [views[0] stopAnimation];
    run(@[views[1]], 1);
    [views[0] startAnimation];
    run(views, 2);
    save(windows[0], [NSString stringWithFormat:@"%s/saver-restarted.png", argv[2]]);
    for (ScreenSaverView *view in views) [view stopAnimation];
    if (!failed) printf("ok: %s\n", NSStringFromClass(bundle.principalClass).UTF8String);
  }
  return failed;
}
