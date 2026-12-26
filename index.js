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
// globalThis.koreografi.kjorForlopet(json) for saken over hele
// stønadsperioden, globalThis.koreografi.kjorTilbakekrevingen(json) for to
// forløp holdt mot hverandre etter § 13, og globalThis.koreografi.tidslinjen() for tidslinjen,
// hentet én gang.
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
    kjorForlopet(forlop) {
      return send({ forlop });
    },
    kjorTilbakekrevingen(tilbakekreving) {
      return send({ tilbakekreving });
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

// Loven som graf står i en ramme (lovgraf/index.html) som lages første gang
// visningen velges, og står skjult etterpå. Rammen får vite når den skjules
// og vises, så grafen står stille mens den er skjult og tegnes på nytt når
// den vises. globalThis.lovgrafen.saken(json) sender saken fra koreografien
// til grafen, som viser det saken brukte; det venter til rammen sier at
// grafen er klar.
// Et årstall som tastes i et datofelt, overskriver det som stod der, i alle
// datofeltene: virkningsdatoen og skjemaene, i paragrafene og i koreografien.
//
// Miso skriver value til hvert felt ved hver oppdatering, også uendret
// (miso.js, diffProps), og siden oppdateres for hvert tastetrykk, av og til
// med en verdi som er ett tastetrykk gammel. Chrome glemmer da sifrene som er
// tastet i årstallet, og «2025» ble til år 0005 eller 0025. Mens et datofelt
// har fokus, er det derfor feltet som gjelder, og siden skriver ikke til det.
//
// Chrome husker selv sifrene i årstallet en stund, opp til seks, så et nytt
// årstall tastet like etter ble lagt til det forrige («252007»). Når et nytt
// årstall har fått fire sifre, er det ferdig: feltet tømmes og får datoen
// igjen, som får Chrome til å glemme sifrene, så det neste overskriver. Den
// samme verdien skrevet på nytt er ikke nok.
(() => {
  const value = Object.getOwnPropertyDescriptor(HTMLInputElement.prototype, "value");
  Object.defineProperty(HTMLInputElement.prototype, "value", {
    ...value,
    set(v) {
      if (this.type === "date" && this === document.activeElement) return;
      value.set.call(this, v);
    },
  });
  // Årstallet i feltet før tastetrykket: lest når feltet får fokus, og etter
  // hvert tastetrykk. Bare et årstall som nettopp ble ferdig, tømmer
  // sifrene; ellers ville sifrene i dagen og måneden også bli glemt.
  const aarstallet = (dato) => dato.split("-")[0];
  const forrige = new WeakMap();
  const erDatofelt = (felt) => felt instanceof HTMLInputElement && felt.type === "date";
  document.addEventListener(
    "focusin",
    (e) => {
      if (erDatofelt(e.target)) forrige.set(e.target, aarstallet(value.get.call(e.target)));
    },
    true,
  );
  document.addEventListener(
    "input",
    (e) => {
      const felt = e.target;
      if (!erDatofelt(felt)) return;
      const dato = value.get.call(felt);
      const nyttAarstall = aarstallet(dato) !== forrige.get(felt);
      forrige.set(felt, aarstallet(dato));
      if (!nyttAarstall || !/^[1-9]\d{3}-/.test(dato)) return;
      value.set.call(felt, "");
      value.set.call(felt, dato);
    },
    true,
  );
})();

globalThis.lovgrafen = (() => {
  let saken = null;
  const ramma = () => document.querySelector(".lovgraf iframe");
  const vist = () => {
    const r = ramma();
    return r !== null && !r.closest("[hidden]");
  };
  const send = (melding) => ramma()?.contentWindow?.postMessage(melding, location.origin);
  let sist = null;
  const sjekk = () => {
    const v = vist();
    if (v !== sist) { sist = v; send({ lovgraf: v ? "vist" : "skjult" }); }
  };
  addEventListener("message", (e) => {
    if (e.origin !== location.origin || e.source !== ramma()?.contentWindow || e.data?.lovgraf !== "klar") return;
    sist = null;
    sjekk();
    if (saken !== null) send({ lovgraf: "saken", sak: saken });
  });
  new MutationObserver(sjekk).observe(document.documentElement, {
    subtree: true, childList: true, attributes: true, attributeFilter: ["hidden"],
  });
  return {
    saken(json) {
      saken = JSON.parse(json);
      send({ lovgraf: "saken", sak: saken });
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

// Endringslinja bytter versjon med ← og →, og går til første og siste med
// Home og End, mens den har fokus (Main.hs, versjonetter). Tastene skal da
// ikke også rulle siden. Miso kan bare hindre standardhandlingen for alle
// taster, også Tab, så det gjøres her for disse fire. Datofeltet ligger
// utenfor linja og beholder sine egne piltaster.
document.addEventListener("keydown", (e) => {
  if (["ArrowLeft", "ArrowRight", "Home", "End"].includes(e.key) && e.target instanceof Element && e.target.closest(".endringslinja")) {
    e.preventDefault();
  }
});
