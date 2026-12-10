// Starter lekeplassen: app.wasm er paragrafene og Miso-siden, bygget med
// wasm-GHC. ghc_wasm_jsffi.js er generert i par med binæren (post-link.mjs).
// WASI-shimen er vendored (vendor/wasi/ = dist-filene fra
// @bjorn3/browser_wasi_shim@0.3.0), så siden ikke avhenger av et CDN.
//
// Dynamisk import: en feilet statisk import ville drept modulen før
// try/catch rakk å vise en melding.

// Koreografitjenesten kjører i en egen Web Worker (koreografi-worker.js),
// startet første gang siden kaller den. Siden kaller
// globalThis.koreografi.kjor(json) og får et løfte om svaret som JSON-tekst,
// og globalThis.koreografi.tidslinjen() for tidslinjen, hentet én gang.
globalThis.koreografi = (() => {
  let worker = null;
  let neste = 0;
  const venter = new Map();
  const start = () => {
    worker = new Worker("koreografi-worker.js", { type: "module" });
    worker.onmessage = (e) => {
      const { id, svar, feil } = e.data;
      const v = venter.get(id);
      venter.delete(id);
      if (v) (feil === undefined ? v.ok(svar) : v.nei(new Error(feil)));
    };
    worker.onerror = (e) => {
      for (const v of venter.values()) v.nei(new Error(e.message ?? "koreografitjenesten feilet"));
      venter.clear();
      worker = null;
    };
  };
  const send = (melding) => {
    if (worker === null) start();
    const id = neste++;
    return new Promise((ok, nei) => {
      venter.set(id, { ok, nei });
      worker.postMessage({ id, ...melding });
    });
  };
  let tidslinjen = null;
  return {
    kjor(foresporsel) {
      return send({ foresporsel });
    },
    // Tidslinjen er den samme for alle saker; et løfte som feilet, hentes på nytt.
    tidslinjen() {
      if (tidslinjen === null) {
        tidslinjen = send({ tidslinje: true });
        tidslinjen.catch(() => { tidslinjen = null; });
      }
      return tidslinjen;
    },
  };
})();

try {
  const { WASI, OpenFile, File, ConsoleStdout } = await import("./vendor/wasi/index.js");
  const jsffi = (await import("./ghc_wasm_jsffi.js")).default;
  const wasi = new WASI([], ["GHCRTS=-H64m"], [
    new OpenFile(new File([])),
    ConsoleStdout.lineBuffered((msg) => console.log(`[wasm] ${msg}`)),
    ConsoleStdout.lineBuffered((msg) => console.warn(`[wasm] ${msg}`)),
  ], { debug: false });
  const exports = {};
  const { instance } = await WebAssembly.instantiateStreaming(fetch("app.wasm"), {
    wasi_snapshot_preview1: wasi.wasiImport,
    ghc_wasm_jsffi: jsffi(exports),
  });
  Object.assign(exports, instance.exports);
  wasi.initialize(instance);
  await exports.hs_start();
} catch (e) {
  console.error("Paragrafene kunne ikke lastes:", e);
  document.body.insertAdjacentHTML(
    "afterbegin",
    '<p class="lastefeil">Paragrafene kunne ikke lastes. Last siden på nytt.</p>',
  );
}
