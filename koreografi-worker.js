// Koreografitjenesten i en Web Worker: koreografi.wasm er
// koreografi-tjeneste, bygget med wasm-GHC; koreografi_jsffi.js er generert i
// par med binæren (post-link.mjs). Siden sender forespørselen som JSON-tekst
// og får svaret som JSON-tekst; ingenting regnes her.
//
// Meldingen inn: { id, foresporsel } for en sak, { id, forlop } for saken over
// hele stønadsperioden, { id, tilbakekreving } for to forløp holdt mot
// hverandre etter § 13, eller { id, tidslinje: true } for tidslinjen, den
// samme for alle saker. Ut: { id, svar } eller { id, feil },
// der svaret er JSON-tekst.

const klar = (async () => {
  const { WASI, OpenFile, File, ConsoleStdout } = await import("./vendor/wasi/index.js");
  const jsffi = (await import("./koreografi_jsffi.js")).default;
  const wasi = new WASI([], ["GHCRTS=-H64m"], [
    new OpenFile(new File([])),
    ConsoleStdout.lineBuffered((msg) => console.log(`[koreografi] ${msg}`)),
    ConsoleStdout.lineBuffered((msg) => console.warn(`[koreografi] ${msg}`)),
  ], { debug: false });
  const exports = {};
  const { instance } = await WebAssembly.instantiateStreaming(fetch("koreografi.wasm"), {
    wasi_snapshot_preview1: wasi.wasiImport,
    ghc_wasm_jsffi: jsffi(exports),
  });
  Object.assign(exports, instance.exports);
  wasi.initialize(instance);
  return exports;
})();

self.onmessage = async (e) => {
  const { id, foresporsel, forlop, tilbakekreving, tidslinje } = e.data;
  try {
    const tjenesten = await klar;
    const svar =
      tidslinje === true ? tjenesten.tidslinjen()
      : forlop !== undefined ? tjenesten.kjorForlopet(forlop)
      : tilbakekreving !== undefined ? tjenesten.kjorTilbakekrevingen(tilbakekreving)
      : tjenesten.kjor(foresporsel);
    self.postMessage({ id, svar });
  } catch (err) {
    self.postMessage({ id, feil: String(err?.message ?? err) });
  }
};
