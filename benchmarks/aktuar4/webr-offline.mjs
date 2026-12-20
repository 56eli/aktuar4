// node benchmarks/aktuar4/webr-offline.mjs <sicrcpp-offline.zip> <n> [ausgabeordner]
// Entpackt das Offline-Zip in einen leeren Ordner, setzt in app/beispiel.R n und eine Zeitmessung nur um sicr(),
// startet start.R, ruft die Seite mit ?auto=1 in Chromium headless auf (jede Anfrage außer 127.0.0.1 wird
// abgebrochen) und gibt die sicr()-Zeit und die Gesamtzeit des Skripts („Fertig in“) aus. Mit [ausgabeordner]
// legt es dort sim_result.rds ab, zum Vergleich mit der Rechnung in R.
import { spawn, execFileSync } from 'node:child_process'; import fs from 'node:fs'; import os from 'node:os';
import path from 'node:path'; import { createRequire } from 'node:module';
const [zip, n, ausgabe] = process.argv.slice(2);
const { chromium } = createRequire('/usr/local/lib/node_modules/')('playwright');
const ziel = fs.mkdtempSync(path.join(os.tmpdir(), 'sicr-offline-'));
execFileSync('unzip', ['-q', path.resolve(zip), '-d', ziel]);
const ordner = path.join(ziel, 'sicrcpp-offline'), skript = path.join(ordner, 'app', 'beispiel.R');
const alt = fs.readFileSync(skript, 'utf8');
// n steht in einer eigenen Variablen: Die Seite ersetzt „sicr(n = <Zahl>“ durch ihr Eingabefeld (Standard 100).
const neu = alt.replace('sim_result <- sicr(n = 100,',
    `n_messung <- ${Number(n)}L\nt0 <- proc.time()[["elapsed"]]\nsim_result <- sicr(n = n_messung,`)
  .replace('progress = TRUE, summary = FALSE)\n',
    'progress = TRUE, summary = FALSE)\ncat("SICRZEIT", round(proc.time()[["elapsed"]] - t0, 2), "SICRN", n_messung, "\\n")\n');
if (!neu.includes('SICRZEIT') || !neu.includes('t0 <-')) throw new Error('beispiel.R hat sich geändert: Aufruf nicht gefunden');
fs.writeFileSync(skript, neu);
const r = spawn('Rscript', [path.join(ordner, 'start.R'), '--kein-browser'], { stdio: ['ignore', 'pipe', 'inherit'] });
const url = await new Promise((ok, nein) => {
  let puffer = '';
  r.stdout.on('data', (d) => { puffer += d; const m = puffer.match(/http:\/\/127\.0\.0\.1:\d+\/\S+/); if (m) ok(m[0]); });
  r.on('exit', (c) => nein(new Error('start.R endete mit ' + c)));
});
const b = await chromium.launch();
try {
  const p = await b.newPage(); const aussen = [];
  await p.route('**/*', (q) => { const u = new URL(q.request().url()); if (u.hostname === '127.0.0.1') return q.continue(); aussen.push(u.href); return q.abort(); });
  p.on('pageerror', (e) => console.log('seitenfehler:', e.message));
  await p.goto(url + '?auto=1');
  await p.waitForFunction(() => /\n(DONE|ERROR)\n$/.test(document.getElementById('out').textContent), null, { timeout: 7200000 });
  const text = await p.textContent('#out');
  const sz = (text.match(/SICRZEIT ([\d.]+)/) || [])[1], fertig = (text.match(/Fertig in ([^\n·]+?)\s*(?:·|\n)/) || [])[1];
  const nLauf = Number((text.match(/SICRN (\d+)/) || [])[1]);
  if (/\nDONE\n$/.test(text) && nLauf !== Number(n)) throw new Error(`gerechnet mit n = ${nLauf}, verlangt ${n}`);
  const cpp = (text.match(/engine_cpp_calls=(\d+)/) || [])[1], ende = /\nDONE\n$/.test(text) ? 'DONE' : 'ERROR';
  console.log(`offline n=${n} ${ende} sicr() ${sz} s | Fertig in ${fertig} | engine_cpp_calls ${cpp} | Anfragen nach außen ${aussen.length} | ${new Date().toISOString()}`);
  if (ende !== 'DONE') console.log(text.split('\n').slice(-30).join('\n'));
  if (ausgabe) {
    const dateien = await p.evaluate(() => window.__ergebnis);
    fs.mkdirSync(ausgabe, { recursive: true });
    fs.writeFileSync(path.join(ausgabe, 'sim_result.rds'), Buffer.from(dateien['sim_result.rds'], 'base64'));
  }
} finally { await b.close(); r.kill(); fs.rmSync(ziel, { recursive: true, force: true }); }
