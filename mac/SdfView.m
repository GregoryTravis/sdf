// The screensaver: infinity, as in native/Player.hs and web/render.js.
//
// On Apple silicon, macOS runs screensavers in an arm64e process, which refuses to
// load the arm64 code that GHC makes. So this file does the drawing, compiled for
// arm64e, and the shaders come from running a Haskell program (Generator.hs).
#define GL_SILENCE_DEPRECATION
#import <ScreenSaver/ScreenSaver.h>
#import <OpenGL/gl3.h>

// src/Infinity.hs has the same two numbers.
static const double playDuration = 5, transitionDuration = 2;
static const double stepDuration = playDuration + transitionDuration;

static GLuint compileShader(GLenum type, NSString *source) {
  GLuint shader = glCreateShader(type);
  const char *text = source.UTF8String;
  glShaderSource(shader, 1, &text, NULL);
  glCompileShader(shader);
  GLint ok; // Asking makes the driver finish now
  glGetShaderiv(shader, GL_COMPILE_STATUS, &ok);
  if (!ok) {
    char log[2048] = "";
    glGetShaderInfoLog(shader, sizeof log, NULL, log);
    NSLog(@"sdf: %s", log);
  }
  return shader;
}

@interface SdfView : ScreenSaverView
@end

@implementation SdfView {
  NSOpenGLView *_gl;
  dispatch_queue_t _queue;
  GLuint _vertexArray, _vertexBuffer;
  GLuint _one, _two;          // The current shape, and the next once it is ready
  double _start;              // When the current shape started
  // The next shape on its way to being ready. Each stage takes long enough to
  // notice, so they are done one at a time, some frames apart.
  NSString *_source;
  GLuint _fragmentShader, _linked;
  BOOL _generating;
  int _frames;
}

- (instancetype)initWithFrame:(NSRect)frame isPreview:(BOOL)isPreview {
  self = [super initWithFrame:frame isPreview:isPreview];
  if (self) {
    self.animationTimeInterval = 1.0 / 60;
    _queue = dispatch_queue_create("org.sdf.generator", DISPATCH_QUEUE_SERIAL);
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

// Fetch the next shader, without holding up the animation.
- (void)generate {
  _generating = YES;
  NSURL *program = [[NSBundle bundleForClass:SdfView.class] URLForAuxiliaryExecutable:@"generator"];
  __weak SdfView *weakSelf = self;
  dispatch_async(_queue, ^{
    NSTask *task = [NSTask new];
    NSPipe *pipe = [NSPipe pipe];
    task.executableURL = program;
    task.standardOutput = pipe;
    NSError *error;
    NSString *source;
    if ([task launchAndReturnError:&error]) {
      NSData *data = [pipe.fileHandleForReading readDataToEndOfFile];
      [task waitUntilExit];
      if (task.terminationStatus == 0) source = [[NSString alloc] initWithData:data encoding:NSUTF8StringEncoding];
    }
    if (!source.length) {
      NSLog(@"sdf: could not run the generator: %@", error);
      [NSThread sleepForTimeInterval:1];
    }
    dispatch_async(dispatch_get_main_queue(), ^{
      SdfView *view = weakSelf;
      if (!view) return;
      view->_generating = NO;
      view->_source = source;
    });
  });
}

// Do one stage of preparing the next shape.
- (void)advance {
  if (_two || _generating) return;
  if (_linked) {
    // The driver finishes compiling when it is first used
    [self draw:_linked width:16 height:16 opacity:0 time:0];
    _two = _linked;
    _linked = 0;
  } else if (_fragmentShader) {
    GLuint vertexShader = compileShader(GL_VERTEX_SHADER,
      @"#version 330 core\nlayout(location = 0) in vec4 position;\nvoid main() { gl_Position = position; }\n");
    GLuint program = glCreateProgram();
    glAttachShader(program, vertexShader);
    glAttachShader(program, _fragmentShader);
    glLinkProgram(program);
    GLint ok;
    glGetProgramiv(program, GL_LINK_STATUS, &ok);
    glDeleteShader(vertexShader);
    glDeleteShader(_fragmentShader);
    _fragmentShader = 0;
    if (ok) _linked = program;
    else glDeleteProgram(program);
  } else if (_source) {
    _fragmentShader = compileShader(GL_FRAGMENT_SHADER, _source);
    _source = nil;
  } else {
    [self generate];
  }
}

- (void)draw:(GLuint)program width:(int)width height:(int)height opacity:(double)opacity time:(double)time {
  // Always blending, even if opaque, because the driver compiles the shader again
  // when that changes.
  glEnable(GL_BLEND);
  glBlendColor(0, 0, 0, opacity);
  glBlendFunc(GL_CONSTANT_ALPHA, GL_ONE_MINUS_CONSTANT_ALPHA);
  glViewport(0, 0, width, height);
  glUseProgram(program);
  glUniform2f(glGetUniformLocation(program, "resolution"), width, height);
  glUniform1f(glGetUniformLocation(program, "time"), time);
  glBindVertexArray(_vertexArray);
  glDrawArrays(GL_TRIANGLES, 0, 3);
}

- (void)setUp {
  int swapInterval = 1;
  [_gl.openGLContext setValues:&swapInterval forParameter:NSOpenGLContextParameterSwapInterval];
  const float triangle[] = { -1, -1, 3, -1, -1, 3 };
  glGenVertexArrays(1, &_vertexArray);
  glGenBuffers(1, &_vertexBuffer);
  glBindVertexArray(_vertexArray);
  glBindBuffer(GL_ARRAY_BUFFER, _vertexBuffer);
  glBufferData(GL_ARRAY_BUFFER, sizeof triangle, triangle, GL_STATIC_DRAW);
  glEnableVertexAttribArray(0);
  glVertexAttribPointer(0, 2, GL_FLOAT, GL_FALSE, 0, NULL);
}

- (void)animateOneFrame {
  if (!_gl.openGLContext || !self.window) return;
  [_gl.openGLContext makeCurrentContext];
  if (!_vertexArray) [self setUp];
  double now = NSProcessInfo.processInfo.systemUptime;
  double t = now - _start;
  // At first there is nothing to look at, so do not take it slowly
  if (!_one || ++_frames % 20 == 0) [self advance];
  if (_two && (!_one || t >= stepDuration)) {
    // Normally exactly one step later; after a pause, start afresh.
    _start = _one && t < 2 * stepDuration ? _start + stepDuration : now;
    if (_one) glDeleteProgram(_one);
    _one = _two;
    _two = 0;
    t = now - _start;
  }
  NSSize size = [_gl convertRectToBacking:_gl.bounds].size;
  if (_one) {
    [self draw:_one width:size.width height:size.height opacity:1 time:t];
    double x = MIN(1, (t - playDuration) / transitionDuration);
    if (_two && x > 0)
      [self draw:_two width:size.width height:size.height opacity:x * x * (3 - 2 * x) time:t - stepDuration];
  } else {
    glClearColor(0, 0, 0, 1);
    glClear(GL_COLOR_BUFFER_BIT);
  }
  [_gl.openGLContext flushBuffer];
}

- (void)stopAnimation {
  [super stopAnimation];
  [self cleanUp];
}

- (void)dealloc {
  [self cleanUp];
}

- (void)cleanUp {
  if (!_vertexArray) return;
  [_gl.openGLContext makeCurrentContext];
  glDeleteProgram(_one);
  glDeleteProgram(_two);
  glDeleteProgram(_linked);
  glDeleteShader(_fragmentShader);
  glDeleteBuffers(1, &_vertexBuffer);
  glDeleteVertexArrays(1, &_vertexArray);
  _one = _two = _linked = _fragmentShader = _vertexArray = _vertexBuffer = 0;
  _source = nil;
}

- (BOOL)hasConfigureSheet {
  return NO;
}

@end
