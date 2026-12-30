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

// Calls frame(seconds) every frame; it returns the program and uniforms to draw.
// With `adaptive`, starts at full device resolution and lowers it if slow.
function start(canvas, gl, { adaptive = false } = {}, frame) {
  const bufferInfo = twgl.createBufferInfoFromArrays(gl, { position: { numComponents: 2, data: [-1, -1, 3, -1, -1, 3] } });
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
    const { program, uniforms } = frame(ms / 1000);
    gl.useProgram(program.program);
    twgl.setBuffersAndAttributes(gl, program, bufferInfo);
    twgl.setUniforms(program, { resolution: [canvas.width, canvas.height], ...uniforms });
    twgl.drawBufferInfo(gl, bufferInfo);
    requestAnimationFrame(render);
  }
  requestAnimationFrame(render);
  return () => { stopped = true; };
}

// Both of these resolve to a function that stops the animation.

export async function playSingle(canvas, fragmentShader, options) {
  const gl = canvas.getContext('webgl2');
  const program = await compile(gl, fragmentShader);
  let mx = 0, my = 0, t0;
  const move = (e) => {
    mx = e.offsetX * canvas.width / canvas.clientWidth;
    my = e.offsetY * canvas.height / canvas.clientHeight;
  };
  canvas.addEventListener('pointerdown', move);
  canvas.addEventListener('pointermove', move);
  const stop = start(canvas, gl, options, (now) => {
    t0 ??= now;
    return { program, uniforms: { time: now - t0, mx, my } };
  });
  return () => {
    stop();
    canvas.removeEventListener('pointerdown', move);
    canvas.removeEventListener('pointermove', move);
    gl.deleteProgram(program.program);
  };
}

export async function playInfinity(canvas, template, getFunction, options) {
  const gl = canvas.getContext('webgl2');
  let stopped = false;

  // Resolves to the shader that blends from `one` to a new shape.
  async function blendFrom(one) {
    for (;;) {
      const two = await getFunction();
      const functions = `vec4 one(vec2 uv, float time) {\n${one}}\nvec4 two(vec2 uv, float time) {\n${two}}\n`;
      try {
        return { program: await compile(gl, template.replace('FUNCTIONS_HERE', () => functions)), two };
      } catch (e) {
        if (stopped || gl.isContextLost()) throw e;
        console.error(e);
      }
    }
  }

  let current = await blendFrom(await getFunction());
  let next, stepStart;
  // Prepared a whole step ahead, so it is ready when it is needed.
  const prepare = () => { blendFrom(current.two).then(n => { next = n; }, console.error); };
  prepare();
  const stop = start(canvas, gl, options, (now) => {
    stepStart ??= now;
    if (now - stepStart >= stepDuration && next) {
      gl.deleteProgram(current.program.program);
      current = next;
      next = undefined;
      // Normally exactly one step later; after a pause, start afresh.
      stepStart = now - stepStart < 2 * stepDuration ? stepStart + stepDuration : now;
      prepare();
    }
    const t = now - stepStart;
    const x = Math.min(1, Math.max(0, (t - playDuration) / transitionDuration));
    return {
      program: current.program,
      uniforms: { oneTime: t, twoTime: t - stepDuration, blend: x * x * (3 - 2 * x) },
    };
  });
  return () => { stopped = true; stop(); };
}
