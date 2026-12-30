// Loads the Haskell generator (app/wasm/Main.hs, compiled to WebAssembly).
import { WASI, OpenFile, File, ConsoleStdout } from './wasi/index.js';
import jsffi from './jsffi.js';

export async function loadGenerator() {
  const log = ConsoleStdout.lineBuffered(line => console.log(line));
  const wasi = new WASI([], [], [new OpenFile(new File([])), log, log]);
  const exports = {};
  const bytes = await (await fetch('./sdf.wasm')).arrayBuffer();
  const { instance } = await WebAssembly.instantiate(bytes, {
    wasi_snapshot_preview1: wasi.wasiImport,
    ghc_wasm_jsffi: jsffi(exports),
  });
  Object.assign(exports, instance.exports);
  wasi.initialize(instance);
  exports.hs_init(0, 0);
  // routeNames(), single(name) and infinity(), all returning promises of strings
  return exports;
}
