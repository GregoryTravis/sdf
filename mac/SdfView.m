// The screensaver: gives the Haskell code (Saver.hs) a view to draw infinity in.
#define GL_SILENCE_DEPRECATION
#import <ScreenSaver/ScreenSaver.h>
#import <OpenGL/gl3.h>
#include "Rts.h"

void *sdf_start(void);
void sdf_frame(void *player, double now, int width, int height);
void sdf_stop(void *player);

static void startHaskell(void) {
  static dispatch_once_t once;
  dispatch_once(&once, ^{
    // This is a guest in someone else's process: leave its signals alone, and do
    // not run a timer. It is never shut down, since it could not be restarted.
    RtsConfig config = defaultRtsConfig;
    config.rts_opts_enabled = RtsOptsAll;
    config.rts_opts = "--install-signal-handlers=no -V0";
    static char *args[] = { "sdf", NULL };
    int argc = 1;
    char **argv = args;
    hs_init_ghc(&argc, &argv, config);
  });
}

@interface SdfView : ScreenSaverView
@end

@implementation SdfView {
  NSOpenGLView *_gl;
  void *_player;
}

- (instancetype)initWithFrame:(NSRect)frame isPreview:(BOOL)isPreview {
  self = [super initWithFrame:frame isPreview:isPreview];
  if (self) {
    self.animationTimeInterval = 1.0 / 60;
    NSOpenGLPixelFormatAttribute attributes[] = {
      NSOpenGLPFAOpenGLProfile, NSOpenGLProfileVersion3_2Core,
      NSOpenGLPFADoubleBuffer, NSOpenGLPFAColorSize, 24, NSOpenGLPFAAccelerated,
      NSOpenGLPFAAllowOfflineRenderers, 0 };
    NSOpenGLPixelFormat *format = [[NSOpenGLPixelFormat alloc] initWithAttributes:attributes];
    _gl = [[NSOpenGLView alloc] initWithFrame:self.bounds pixelFormat:format];
    _gl.autoresizingMask = NSViewWidthSizable | NSViewHeightSizable;
    _gl.wantsBestResolutionOpenGLSurface = YES;
    [self addSubview:_gl];
  }
  return self;
}

- (void)animateOneFrame {
  if (!_gl.openGLContext || !self.window) return;
  [_gl.openGLContext makeCurrentContext];
  if (!_player) {
    startHaskell();
    int swapInterval = 1;
    [_gl.openGLContext setValues:&swapInterval forParameter:NSOpenGLContextParameterSwapInterval];
    _player = sdf_start();
  }
  NSSize size = [_gl convertRectToBacking:_gl.bounds].size;
  sdf_frame(_player, NSProcessInfo.processInfo.systemUptime, (int)size.width, (int)size.height);
  [_gl.openGLContext flushBuffer];
}

- (void)stopAnimation {
  [super stopAnimation];
  [self releasePlayer];
}

- (void)releasePlayer {
  if (!_player) return;
  [_gl.openGLContext makeCurrentContext];
  sdf_stop(_player);
  _player = NULL;
}

- (void)dealloc {
  [self releasePlayer];
}

- (BOOL)hasConfigureSheet {
  return NO;
}

@end
