// Startzeit-Vergleich zweier Offline-Ordner (sicrcpp-offline), abwechselnd, auf einem ruhigen Rechner.
//   npm install playwright-core            (einmal, im Ordner dieses Skripts oder im aktuellen Ordner)
//   node vergleich.mjs <ordnerA> <ordnerB> [kalt=5] [warm=3]
// Braucht R (Rscript im PATH, sonst RSCRIPT=<pfad> setzen) und Chrome oder Edge (PW_CHANNEL=chrome|msedge;
// chromium = von Playwright installierter Browser).
// Je Runde und Ordner: neues Browserprofil, ein kalter Start, dann <warm> Starts mit demselben Profil. Jeder Start
// misst die Zeit bis „Bereit“ und bis zum Ende des Beispiellaufs (?auto=1). Nach dem kalten Start misst ein Lauf mit
// library(dplyr), wie lange das Laden bei Bedarf dauert (ohne dplyr im Ordner: „fehlt“). Ergebnis: Tabelle auf der
// Konsole und alle Rohwerte in vergleich-<zeit>.json.
import { spawn, execFileSync } from 'node:child_process';
import fs from 'node:fs'; import os from 'node:os'; import path from 'node:path';
import { createRequire } from 'node:module';
// playwright-core neben diesem Skript oder im aktuellen Ordner.
const pw = () => { try { return createRequire(import.meta.url)('playwright-core'); }
  catch { return createRequire(path.join(process.cwd(), 'x.js'))('playwright-core'); } };
const { chromium } = pw();

const [a, b, kaltArg, warmArg] = process.argv.slice(2);
if (!a || !b) { console.error('node vergleich.mjs <ordnerA> <ordnerB> [kalt=5] [warm=3]'); process.exit(2); }
const KALT = +(kaltArg || 5), WARM = +(warmArg || 3);
const ordner = [a, b].map((o) => path.resolve(o));
for (const o of ordner) if (!fs.existsSync(path.join(o, 'start.R'))) { console.error(`kein start.R in ${o}`); process.exit(2); }

const rscript = () => {
  if (process.env.RSCRIPT) return process.env.RSCRIPT;
  if (process.platform === 'win32') {
    for (const basis of ['C:\\Program Files\\R', path.join(os.homedir(), 'AppData\\Local\\Programs\\R')]) {
      try {
        const v = fs.readdirSync(basis).filter((d) => /^R-/.test(d)).sort().pop();
        if (v) return path.join(basis, v, 'bin', 'Rscript.exe');
      } catch {}
    }
  }
  return 'Rscript';
};
const RS = rscript();
const rVersion = execFileSync(RS, ['-e', 'cat(R.version.string)']).toString();
const kanal = process.env.PW_CHANNEL || (process.platform === 'win32' ? 'msedge' : 'chrome');

const median = (x) => { const s = x.filter(Number.isFinite).sort((p, q) => p - q); const n = s.length;
  return n ? (n % 2 ? s[(n - 1) / 2] : (s[n / 2 - 1] + s[n / 2]) / 2) : NaN; };
const f1 = (x) => (Number.isFinite(x) ? x.toFixed(1) : '–');

async function start(ctx, dir) {
  const r = spawn(RS, [path.join(dir, 'start.R'), '--kein-browser'], { cwd: dir });
  let url = '';
  await new Promise((ok, nein) => {
    const t = setTimeout(() => nein(new Error('start.R hat keine Adresse ausgegeben')), 60000);
    r.stdout.on('data', (d) => { const m = String(d).match(/http:\/\/127\S+/); if (m) { url = m[0]; clearTimeout(t); ok(); } });
  });
  const p = await ctx.newPage();
  const t0 = Date.now(); await p.goto(url + '?auto=1');
  await p.waitForFunction(() => /\n(DONE|ERROR)\n$/.test(document.getElementById('out').textContent), null,
    { timeout: 900000 });
  const lauf = (Date.now() - t0) / 1000;
  const bereit = await p.evaluate(() => window.__bereit);
  const ok = /\nDONE\n$/.test(await p.textContent('#out'));
  return { p, r, bereit, lauf, ok };
}
async function stopp({ p, r }) { await p.close(); r.kill(); await new Promise((ok) => r.on('exit', ok)); }

async function dplyrLauf(p) {
  await p.evaluate(() => { document.getElementById('status').className = '';
    document.querySelector('.CodeMirror').CodeMirror.setValue('library(dplyr)\ncat("ABRUF", nrow(tibble(a = 1:3) %>% '
      + 'filter(a > 1)), "\\n")\n'); });
  const t0 = Date.now(); await p.keyboard.press('Control+Enter');
  await p.waitForFunction(() => ['ok', 'fehler'].includes(document.getElementById('status').className), null,
    { timeout: 600000 });
  const s = (Date.now() - t0) / 1000;
  return (await p.textContent('#out')).includes('ABRUF 2') ? s : 'fehlt';
}

const roh = [];
for (let runde = 1; runde <= KALT; runde++) {
  // Reihenfolge je Runde tauschen, damit keiner der beiden immer zuerst startet.
  for (const i of runde % 2 ? [0, 1] : [1, 0]) {
    const profil = fs.mkdtempSync(path.join(os.tmpdir(), 'vergleich-'));
    const ctx = await chromium.launchPersistentContext(profil, kanal === 'chromium' ? {} : { channel: kanal });
    await ctx.addInitScript(() => { const t0 = performance.now(); new MutationObserver(() => {
      const s = document.getElementById('status');
      if (!window.__bereit && s && /^Bereit \(Start/.test(s.textContent)) window.__bereit = (performance.now() - t0) / 1000;
    }).observe(document, { subtree: true, childList: true, characterData: true }); });
    for (let j = 0; j <= WARM; j++) {
      const s = await start(ctx, ordner[i]);
      const zeile = { ordner: 'AB'[i], runde, art: j ? 'warm' : 'kalt', bereit: s.bereit, lauf: s.lauf, ok: s.ok,
        last: os.loadavg()[0] };
      if (!j) zeile.dplyr = await dplyrLauf(s.p);
      roh.push(zeile); console.log(JSON.stringify(zeile));
      await stopp(s);
    }
    await ctx.close(); fs.rmSync(profil, { recursive: true, force: true });
  }
}

const info = { cpu: os.cpus()[0]?.model, kerne: os.cpus().length, ram_gb: +(os.totalmem() / 2 ** 30).toFixed(1),
  os: `${os.type()} ${os.release()}`, r: rVersion, browser: kanal, node: process.version, A: ordner[0], B: ordner[1],
  kalt: KALT, warm: WARM };
const datei = `vergleich-${new Date().toISOString().replace(/[:.]/g, '-')}.json`;
fs.writeFileSync(datei, JSON.stringify({ info, roh }, null, 1));
const w = (o, art, k) => roh.filter((z) => z.ordner === o && z.art === art).map((z) => z[k]);
console.log(`\n${info.cpu}, ${info.kerne} Threads, ${info.ram_gb} GB, ${info.os}, ${info.r}, ${kanal}`);
console.log('Median in s           |     A |     B');
for (const [name, art, k] of [['Bereit, kalt', 'kalt', 'bereit'], ['Bereit, warm', 'warm', 'bereit'],
  ['Lauf fertig, kalt', 'kalt', 'lauf'], ['Lauf fertig, warm', 'warm', 'lauf'], ['library(dplyr), 1. Mal', 'kalt', 'dplyr']]) {
  const m = (o) => { const x = w(o, art, k); return x.every((v) => v === 'fehlt') ? 'fehlt' : f1(median(x)); };
  console.log(`${name.padEnd(22)}| ${String(m('A')).padStart(5)} | ${String(m('B')).padStart(5)}`);
}
console.log(`Fehlläufe: ${roh.filter((z) => !z.ok).length}; Rohwerte: ${datei}`);
