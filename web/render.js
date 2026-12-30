// Plays shaders on a canvas. Shared by the server's pages and the Android app.
import * as twgl from './twgl-full.module.js';

// src/Infinity.hs has the same two numbers.
const playDuration = 5.0;
const transitionDuration = 2.0;
const stepDuration = playDuration + transitionDuration;

const vertexShader = `#version 300 es
layout(location = 0) in vec4 position;
void main() { gl_Position = position; }`;

const nextFrame = () => new Promise(requestAnimationFrame);

// Resolves to a program, without blocking the animation where the browser can
// compile in the background.
async function compile(gl, fragmentShader) {
  const parallel = gl.getExtension('KHR_parallel_shader_compile');
  const program = gl.createProgram();
  const shaders = [[gl.VERTEX_SHADER, vertexShader], [gl.FRAGMENT_SHADER, fragmentShader]].map(([type, source]) => {
    const shader = gl.createShader(type);
    gl.shaderSource(shader, source.trim());
    gl.compileShader(shader);
    gl.attachShader(program, shader);
    return shader;
  });
  gl.linkProgram(program);
  while (parallel && !gl.isContextLost() && !gl.getProgramParameter(program, parallel.COMPLETION_STATUS_KHR)) {
    await nextFrame();
  }
  const ok = gl.getProgramParameter(program, gl.LINK_STATUS);
  const log = ok ? '' : shaders.map(s => gl.getShaderInfoLog(s)).join('\n') + gl.getProgramInfoLog(program);
  shaders.forEach(s => gl.deleteShader(s));
  if (!ok) {
    gl.deleteProgram(program);
    throw new Error('Shader failed: ' + log);
  }
  return twgl.createProgramInfoFromProgram(gl, program);
}

// Calls frame(seconds) every frame; it returns the layers to draw, each a
// program, its uniforms, and how opaque it is.
// With `adaptive`, starts at full device resolution and lowers it if slow.
function start(canvas, gl, { adaptive = false } = {}, frame) {
  const bufferInfo = twgl.createBufferInfoFromArrays(gl, { position: { numComponents: 2, data: [-1, -1, 3, -1, -1, 3] } });
  gl.enable(gl.BLEND);
  gl.blendFunc(gl.CONSTANT_ALPHA, gl.ONE_MINUS_CONSTANT_ALPHA);
  let scale = adaptive ? Math.min(window.devicePixelRatio, 2) : 1;
  let stopped = false, last, slow = 0;
  function render(ms) {
    if (stopped) return;
    if (adaptive && last !== undefined) {
      const took = ms - last;
      // Ignore big gaps, which are the app being in the background.
      slow = took > 24 && took < 1000 ? slow + 1 : Math.max(0, slow - 1);
      if (slow > 20 && scale > 0.5) { scale = Math.max(0.5, scale * 0.8); slow = 0; }
    }
    last = ms;
    twgl.resizeCanvasToDisplaySize(canvas, scale);
    gl.viewport(0, 0, canvas.width, canvas.height);
    for (const { program, uniforms, opacity } of frame(ms / 1000)) {
      gl.blendColor(0, 0, 0, opacity);
      gl.useProgram(program.program);
      twgl.setBuffersAndAttributes(gl, program, bufferInfo);
      twgl.setUniforms(program, { resolution: [canvas.width, canvas.height], ...uniforms });
      twgl.drawBufferInfo(gl, bufferInfo);
    }
    requestAnimationFrame(render);
  }
  requestAnimationFrame(render);
  return () => { stopped = true; };
}

// The pages show the canvas opaque, whatever alpha the shaders produce.
const getContext = (canvas) => canvas.getContext('webgl2', { alpha: false });

// Both of these resolve to a function that stops the animation.

export async function playSingle(canvas, shader, options) {
  const gl = getContext(canvas);
  const program = await compile(gl, shader);
  let mx = 0, my = 0, t0;
  const move = (e) => {
    mx = e.offsetX * canvas.width / canvas.clientWidth;
    my = e.offsetY * canvas.height / canvas.clientHeight;
  };
  canvas.addEventListener('pointerdown', move);
  canvas.addEventListener('pointermove', move);
  const stop = start(canvas, gl, options, (now) => {
    t0 ??= now;
    return [{ program, uniforms: { time: now - t0, mx, my }, opacity: 1 }];
  });
  return () => {
    stop();
    canvas.removeEventListener('pointerdown', move);
    canvas.removeEventListener('pointermove', move);
    gl.deleteProgram(program.program);
  };
}

export async function playInfinity(canvas, getShader, options) {
  const gl = getContext(canvas);
  let stopped = false;

  async function newShape() {
    for (;;) {
      try {
        return await compile(gl, await getShader());
      } catch (e) {
        if (stopped || gl.isContextLost()) throw e;
        console.error(e);
      }
    }
  }

  // Fades from shape `one` to shape `two`, which is ready well before it is needed.
  let one = await newShape(), two, stepStart;
  const prepare = () => newShape().then(shape => { two = shape; }, console.error);
  prepare();
  const stop = start(canvas, gl, options, (now) => {
    stepStart ??= now;
    if (now - stepStart >= stepDuration && two) {
      gl.deleteProgram(one.program);
      one = two;
      two = undefined;
      // Normally exactly one step later; after a pause, start afresh.
      stepStart = now - stepStart < 2 * stepDuration ? stepStart + stepDuration : now;
      prepare();
    }
    const t = now - stepStart;
    const x = Math.min(1, Math.max(0, (t - playDuration) / transitionDuration));
    const layers = [{ program: one, uniforms: { time: t }, opacity: 1 }];
    // Also once when it is new, invisibly, as the first time is slow.
    if (two && (x > 0 || !two.drawn)) {
      two.drawn = true;
      layers.push({ program: two, uniforms: { time: t - stepDuration }, opacity: x * x * (3 - 2 * x) });
    }
    return layers;
  });
  return () => {
    stopped = true;
    stop();
    gl.deleteProgram(one.program);
    if (two) gl.deleteProgram(two.program);
  };
}
