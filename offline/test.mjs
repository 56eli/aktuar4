// node offline/test.mjs <ordner sicrcpp-offline> <ausgabeordner>
// Startet <ordner>/start.R mit Rscript, öffnet die Seite mit ?auto=1 in Chromium, bricht jede Anfrage ab, die
// nicht an 127.0.0.1 geht (= offline), wartet auf DONE/ERROR und legt die Ergebnisdateien im Ausgabeordner ab.
// Exit 1, wenn die Seite nicht mit DONE endet, der C++-Kern nicht lief, eine Anfrage nach außen ging, der Editor
// fehlt, der sicr()-Fortschritt nicht bis n/n ankam, die Laufzeit nicht als m:ss.mmm dasteht oder ein Fehler im
// Skript (mit Strg+Enter gestartet) nicht mit Zeile und auf Deutsch gemeldet wird.
// PW_MODULE: Ordner mit node_modules (Standard: global), PW_PAKET: playwright oder playwright-core,
// PW_CHANNEL: z. B. chrome (Browser des CI-Rechners).
import { spawn } from 'node:child_process'; import fs from 'node:fs'; import path from 'node:path';
import { createRequire } from 'node:module';
const [ordner, ausgabe] = process.argv.slice(2).map((p) => path.resolve(p));
const { chromium } = createRequire(process.env.PW_MODULE || '/usr/local/lib/node_modules/')(process.env.PW_PAKET || 'playwright');
const r = spawn('Rscript', [path.join(ordner, 'start.R'), '--kein-browser'], { stdio: ['ignore', 'pipe', 'inherit'] });
const url = await new Promise((ok, nein) => {
  let puffer = '';
  r.stdout.on('data', (d) => { puffer += d; const m = puffer.match(/http:\/\/127\.0\.0\.1:\d+\/\S+/); if (m) ok(m[0]); });
  r.on('exit', (c) => nein(new Error('start.R endete mit ' + c)));
});
let ok = false;
const b = await chromium.launch(process.env.PW_CHANNEL ? { channel: process.env.PW_CHANNEL } : {});
try {
  const p = await b.newPage(); const aussen = [];
  await p.route('**/*', (q) => { const u = new URL(q.request().url()); if (u.hostname === '127.0.0.1') return q.continue(); aussen.push(u.href); return q.abort(); });
  p.on('console', (m) => console.log('konsole:', m.text()));
  p.on('pageerror', (e) => console.log('seitenfehler:', e.message));
  p.on('requestfailed', (q) => console.log('anfrage fehlgeschlagen:', q.url(), q.failure()?.errorText));
  const t0 = Date.now();
  await p.goto(url + '?auto=1');
  try {
    await p.waitForFunction(() => /\n(DONE|ERROR)\n$/.test(document.getElementById('out').textContent), null, { timeout: 900000 });
  } catch (e) {
    console.log('ZEITÜBERSCHREITUNG; status:', await p.textContent('#status'), '\nausgabe:', await p.textContent('#out'));
    throw e;
  }
  const text = await p.textContent('#out');
  fs.mkdirSync(ausgabe, { recursive: true }); fs.writeFileSync(path.join(ausgabe, 'ausgabe.txt'), text);
  // Bei Erfolg reicht das Ende; bei einem Fehler die ganze Ausgabe, damit der auslösende Befehl sichtbar ist.
  console.log(/\nDONE\n$/.test(text) ? text.split('\n').slice(-25).join('\n') : text);
  console.log('status:', await p.textContent('#status'), `(${((Date.now() - t0) / 1000).toFixed(1)} s ab Seitenaufruf)`);
  const cpp = Number((text.match(/engine_cpp_calls=(\d+)/) || [])[1] || 0);
  const dateien = await p.evaluate(() => window.__ergebnis);
  for (const [n, b64] of Object.entries(dateien)) fs.writeFileSync(path.join(ausgabe, n), Buffer.from(b64, 'base64'));
  console.log('ergebnis:', Object.keys(dateien).join(', '), '| anfragen nach außen:', aussen.length, aussen.slice(0, 3));
  // Seite: Editor geladen (app/cm/), sicr()-Fortschritt kam am Balken an, Laufzeit als m:ss.mmm.
  const editor = await p.evaluate(() => !!document.querySelector('.CodeMirror'));
  const f = await p.evaluate(() => window.__fortschritt);
  const zeit = (text.match(/Fertig in (\d+:\d\d\.\d{3})/) || [])[1];
  console.log('editor:', editor, '| laufzeit:', zeit, '| fortschritt:', f.meldungen, 'meldungen, letzte', f.letzte,
    `, erste ${f.erste_ms == null ? '-' : ((f.ende_ms - f.erste_ms) / 1000).toFixed(2)} s vor Laufende`);
  // Was man sieht: Balken voll mit „100 von 100“, Statuspille mit der Laufzeit.
  const balken = await p.evaluate(() => document.querySelector('#laufbalken > div').style.width === '100%'
    && /100 von 100 Realisierungen/.test(document.getElementById('laufinfo').textContent));
  const pille = /^Fertig in \d+:\d\d\.\d{3} · /.test(await p.textContent('#status'));
  console.log('balken:', balken, '| statuspille:', pille);
  // Bildschirmfotos nach dem Lauf, hell und dunkel, zum Ansehen im Artefakt.
  await p.setViewportSize({ width: 1440, height: 1000 });
  await p.screenshot({ path: path.join(ausgabe, 'seite-hell.png'), fullPage: true });
  await p.emulateMedia({ colorScheme: 'dark' });
  await p.screenshot({ path: path.join(ausgabe, 'seite-dunkel.png'), fullPage: true });
  await p.emulateMedia({ colorScheme: 'light' });
  // Fehlerpfad, gestartet mit Strg+Enter: Fehler mit Zeile auf Deutsch, Zeile im Editor markiert.
  await p.evaluate(() => document.querySelector('.CodeMirror').CodeMirror.setValue('x <- 1\nprint(gibtsnicht)\n'));
  await p.keyboard.press('Control+Enter');
  await p.waitForFunction(() => document.getElementById('status').className === 'fehler', null, { timeout: 120000 });
  const fehler = (await p.textContent('#out')).includes('Fehler in Zeile 2: Das Objekt „gibtsnicht“ gibt es nicht')
    && (await p.textContent('#out')).includes('(R meldet: ')
    && await p.evaluate(() => !!document.querySelector('.zeile-fehler'));
  console.log('fehlerpfad:', fehler, '|', (await p.textContent('#status')));
  // Syntaxfehler am Skriptende: R meldet Zeile 3, gezeigt und markiert wird die letzte Zeile (1).
  await p.evaluate(() => { document.getElementById('status').className = '';
    document.querySelector('.CodeMirror').CodeMirror.setValue('x <- c(1,\n'); });
  await p.keyboard.press('Control+Enter');
  await p.waitForFunction(() => document.getElementById('status').className === 'fehler', null, { timeout: 120000 });
  const syntaxStatus = await p.textContent('#status'), syntaxAus = await p.textContent('#out');
  const syntax = /^Fehler in Zeile 1, nach \d+:\d\d\.\d{3}$/.test(syntaxStatus) && syntaxAus.includes('Fehler in Zeile 1: ')
    && /Abgebrochen nach \d+:\d\d\.\d{3}/.test(syntaxAus) && await p.evaluate(() => !!document.querySelector('.zeile-fehler'));
  console.log('syntaxfehler:', syntax, '|', syntaxStatus);
  ok = fehler && syntax && balken && pille && /\nDONE\n$/.test(text) && cpp > 0 && aussen.length === 0 && 'sim_result.rds' in dateien
    && editor && !!zeit && f.meldungen > 0 && /^(\d+)\/\1$/.test(f.letzte || '')
    // live: die erste Meldung kam mindestens 0,5 s vor Laufende an (gemessen 1,4–1,7 s), nicht gesammelt am Ende.
    && f.erste_ms != null && f.ende_ms - f.erste_ms > 500;
} finally { await b.close(); r.kill(); }
process.exit(ok ? 0 : 1);
