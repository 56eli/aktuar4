// node benchmarks/aktuar4/webr-seite.mjs <ordner mit bin/emscripten/> <n>
// Misst pages/rechner.html (webR, Chromium headless) mit den Beispieldaten, Schwelle 400000, Rückversicherung und
// Renten, Seed 12345. Gibt die von der Seite gemessene sicr()-Zeit und „Brutto gesamt“ aus.
// <ordner>: das CI-Artefakt paket-wasm. webR selbst lädt die Seite von webr.r-wasm.org.
import http from 'node:http';
import fs from 'node:fs';
import path from 'node:path';
import { createRequire } from 'node:module';

const { chromium } = createRequire('/usr/local/lib/node_modules/')('playwright');
const pageSource = path.join(path.dirname(new URL(import.meta.url).pathname), '..', '..', 'pages', 'rechner.html');
const [repoRoot, nArg] = process.argv.slice(2).map(String);
const types = { '.html': 'text/html; charset=utf-8', '.tgz': 'application/gzip', '.gz': 'application/gzip',
  '.rds': 'application/octet-stream', '.js': 'text/javascript', '.json': 'application/json' };
const srv = http.createServer((req, res) => {
  const urlPath = decodeURIComponent(req.url.split('?')[0]);
  const file = urlPath === '/rechner.html' ? pageSource : path.join(repoRoot, urlPath);
  const rel = path.relative(repoRoot, file);
  if (file !== pageSource && (rel.startsWith('..') || !fs.existsSync(file) || fs.statSync(file).isDirectory())) {
    res.writeHead(404); res.end(); return;
  }
  res.writeHead(200, { 'Content-Type': types[path.extname(file)] || 'application/octet-stream' });
  fs.createReadStream(file).pipe(res);
});
await new Promise((ok) => srv.listen(0, '127.0.0.1', ok));
const base = `http://127.0.0.1:${srv.address().port}`;
const browser = await chromium.launch();
try {
  const page = await browser.newPage();
  page.on('pageerror', (e) => console.log('seitenfehler:', e.message));
  await page.goto(`${base}/rechner.html`);
  await page.waitForFunction(() => !document.getElementById('rechnen').disabled, null, { timeout: 600000 });
  await page.fill('#n', nArg);
  await page.fill('#seed', '12345');
  await page.fill('#threshold', '400000');
  await page.check('#reinsurance');
  await page.check('#renten');
  const t0 = Date.now();
  await page.click('#rechnen');
  await page.waitForFunction(() => document.getElementById('rechnen').disabled, null, { timeout: 15000 });
  await page.waitForFunction(() => !document.getElementById('rechnen').disabled, null, { timeout: 7200000 });
  const klick = (Date.now() - t0) / 1000;
  const r = await page.evaluate(() => {
    const err = document.getElementById('fehler');
    const rows = [...document.querySelectorAll('#ergebnis tbody tr')];
    const b = rows.find((x) => x.querySelector('th')?.textContent.trim() === 'Brutto gesamt');
    return { fehler: err && !err.hidden ? err.textContent.trim() : '',
      wall: document.getElementById('walltime').textContent.trim(),
      brutto: b ? b.querySelector('td')?.textContent.trim() : null };
  });
  console.log(`seite n=${nArg} ${r.wall} | Klick bis fertig ${klick.toFixed(1)} s | Brutto ${r.brutto} | fehler '${r.fehler}' | ${new Date().toISOString()}`);
} finally {
  await browser.close();
  srv.close();
}
