// Testet pages/rechner.html in Chromium: Live-Zähler, CSV-Fehlerprüfung und
// gleiches Ergebnis mit CSV aus claims_data_xmpl. Aufruf:
//   node bench/webr/test-rechner.mjs <repo_dir>
// <repo_dir> enthält bin/emscripten/contrib/4.6/{PACKAGES,sicrcpp_1.1.1.tgz}.
import http from 'node:http';
import fs from 'node:fs';
import path from 'node:path';
import { fileURLToPath } from 'node:url';
import { createRequire } from 'node:module';

const { chromium } = createRequire('/usr/local/lib/node_modules/')('playwright');
const scriptDir = path.dirname(fileURLToPath(import.meta.url));
const pageSource = path.resolve(scriptDir, '../../pages/rechner.html');
const repoArg = process.argv[2];
if (!repoArg) {
  console.error('Aufruf: node bench/webr/test-rechner.mjs <repo_dir>');
  process.exit(1);
}
const repoRoot = path.resolve(repoArg);

const types = {
  '.html': 'text/html; charset=utf-8',
  '.csv': 'text/csv; charset=utf-8',
  '.js': 'text/javascript',
  '.json': 'application/json',
  '.rds': 'application/octet-stream',
  '.tgz': 'application/gzip',
  '.gz': 'application/gzip'
};

function parseDe(text) {
  let s = String(text).replace(/[^\d,.-]/g, '');
  if (s.includes(',') && s.includes('.')) s = s.replace(/\./g, '').replace(',', '.');
  else if (s.includes(',')) s = s.replace(',', '.');
  return Number(s);
}

async function bruttoText(page) {
  return await page.evaluate(() => {
    const rows = [...document.querySelectorAll('#ergebnis tbody tr')];
    const row = rows.find((r) => r.querySelector('th')?.textContent.trim() === 'Brutto gesamt');
    return row ? row.querySelector('td')?.textContent.trim() ?? null : null;
  });
}

async function clickAndWait(page) {
  await page.click('#rechnen');
  await page.waitForFunction(() => document.getElementById('rechnen').disabled, null, { timeout: 15000 });
  await page.waitForFunction(() => !document.getElementById('rechnen').disabled, null, { timeout: 900000 });
  const err = await page.evaluate(() => {
    const el = document.getElementById('fehler');
    return el && !el.hidden ? el.textContent.trim() : '';
  });
  if (err) throw new Error('Seitenfehler: ' + err);
}

async function main() {
  if (!fs.existsSync(pageSource)) throw new Error('Seite nicht gefunden: ' + pageSource);
  const binSrc = path.join(repoRoot, 'bin');
  if (!fs.existsSync(binSrc)) throw new Error('bin/ nicht gefunden in ' + repoRoot);

  const tempBase = process.env.TMPDIR ? path.resolve(process.env.TMPDIR) : path.resolve(process.cwd(), '.scratch');
  fs.mkdirSync(tempBase, { recursive: true });
  const tmp = fs.mkdtempSync(path.join(tempBase, 'rechner-test-'));
  fs.copyFileSync(pageSource, path.join(tmp, 'rechner.html'));
  fs.cpSync(binSrc, path.join(tmp, 'bin'), { recursive: true });

  const srv = http.createServer((req, res) => {
    const urlPath = decodeURIComponent(req.url.split('?')[0]);
    const file = path.join(tmp, urlPath);
    const rel = path.relative(tmp, file);
    if (rel.startsWith('..') || path.isAbsolute(rel) || !fs.existsSync(file) || fs.statSync(file).isDirectory()) {
      res.writeHead(404);
      res.end();
      return;
    }
    res.writeHead(200, { 'Content-Type': types[path.extname(file)] || 'application/octet-stream' });
    fs.createReadStream(file).pipe(res);
  });
  await new Promise((resolve) => srv.listen(0, '127.0.0.1', resolve));
  const base = `http://127.0.0.1:${srv.address().port}`;

  let browser;
  let failed = false;
  let passedBrutto = null;
  try {
    browser = await chromium.launch();
    const page = await browser.newPage();
    page.on('pageerror', (e) => console.log('pageerror:', e.message));
    page.on('console', (m) => {
      if (m.type() === 'error') console.log('console.error:', m.text());
    });

    await page.goto(`${base}/rechner.html`);
    await page.waitForFunction(
      () => (document.getElementById('status')?.textContent || '').trim().endsWith('Bereit'),
      null,
      { timeout: 900000 }
    );
    console.log('Bereit:', await page.textContent('#status'));

    // a) Lauf mit n=200, Live-Zähler, Ergebnis und 6 Schrittzeiten.
    try {
      await page.fill('#n', '200');
      await page.fill('#seed', '12345');
      await page.fill('#threshold', '400000');
      await page.check('#reinsurance');
      await page.check('#renten');
      await page.evaluate(() => {
        const el = document.getElementById('counter');
        window.__counterSeen = [];
        const record = () => {
          const t = el.textContent.trim();
          if (window.__counterSeen[window.__counterSeen.length - 1] !== t) window.__counterSeen.push(t);
        };
        window.__counterObserver = new MutationObserver(record);
        window.__counterObserver.observe(el, { childList: true, characterData: true, subtree: true });
        window.__counterPoll = setInterval(record, 10);
      });
      await clickAndWait(page);
      const info = await page.evaluate(() => {
        clearInterval(window.__counterPoll);
        window.__counterObserver?.disconnect();
        return {
          seen: window.__counterSeen,
          final: document.getElementById('counter').textContent.trim(),
          maxCounterSeen: window.__rechner.maxCounterSeen,
          n: window.__rechner.n,
          lastCounterBeforeDone: window.__rechner.lastCounterBeforeDone
        };
      });
      const liveSeen = info.seen.some((t) => {
        const m = /^(\d+)\s+von\s+(\d+)$/.exec(t);
        return m && Number(m[1]) > 0 && Number(m[1]) < Number(m[2]);
      });
      if (!liveSeen) throw new Error('Live-Zähler zeigte keinen Zwischenwert: ' + JSON.stringify(info.seen));
      if (!(info.lastCounterBeforeDone > 0 && info.lastCounterBeforeDone < 200)) {
        throw new Error('lastCounterBeforeDone nicht live: ' + info.lastCounterBeforeDone);
      }
      if (info.final !== '200 von 200') throw new Error('Endstand Zähler: ' + info.final);
      if (info.n !== 200) throw new Error('window.__rechner.n = ' + info.n);

      const text = await bruttoText(page);
      if (text === null) throw new Error('Brutto gesamt fehlt');
      const val = parseDe(text);
      if (!(val > 0)) throw new Error('Brutto gesamt nicht > 0: ' + text);
      passedBrutto = val;
      const nSteps = await page.evaluate(() => document.querySelectorAll('#zeiten tbody tr').length);
      if (nSteps !== 6) throw new Error('Schrittzeilen: ' + nSteps + ' statt 6');
      console.log('a: OK, Brutto gesamt =', text);
    } catch (e) {
      failed = true;
      console.error('a: FAIL –', e.message);
    }

    // b) CSV mit einer umbenannten Spalte muss deutschen Fehler zeigen und Ergebnis unverändert lassen.
    let exampleCsv = null;
    try {
      exampleCsv = await page.evaluate(() => window.__rechner.exampleCsv());
      if (!exampleCsv || !exampleCsv.includes('"Claim_id"')) throw new Error('exampleCsv unerwartet');
      const before = await page.evaluate(() => document.getElementById('ergebnis').innerHTML);
      const bad = exampleCsv.replace('"Claim_id"', '"Claim_id_umbenannt"');
      await page.setInputFiles('#csv', {
        name: 'umbenannt.csv',
        mimeType: 'text/csv',
        buffer: Buffer.from(bad, 'utf8')
      });
      await page.waitForFunction(
        () => document.getElementById('csv').dataset.state === 'error',
        null,
        { timeout: 120000 }
      );
      const err = await page.evaluate(() => {
        const el = document.getElementById('fehler');
        return { hidden: el.hidden, text: el.textContent.trim() };
      });
      if (err.hidden || !/Fehlende Spalten/.test(err.text) || !/Zusätzliche Spalten/.test(err.text)) {
        throw new Error('Fehlermeldung unvollständig: ' + JSON.stringify(err));
      }
      if (!err.text.includes('Claim_id') || !err.text.includes('Claim_id_umbenannt')) {
        throw new Error('Spaltennamen fehlen im Fehler: ' + err.text);
      }
      await page.click('#rechnen');
      await page.waitForTimeout(300);
      const after = await page.evaluate(() => document.getElementById('ergebnis').innerHTML);
      if (after !== before) throw new Error('#ergebnis wurde trotz CSV-Fehler geändert');
      const still = await page.evaluate(() => {
        const el = document.getElementById('fehler');
        return el.hidden ? '' : el.textContent.trim();
      });
      if (!still) throw new Error('CSV-Fehler verschwand beim Rechnen');
      console.log('b: OK,', err.text);
    } catch (e) {
      failed = true;
      console.error('b: FAIL –', e.message);
    }

    // c) CSV aus claims_data_xmpl muss dasselbe Brutto gesamt liefern.
    try {
      if (!exampleCsv) throw new Error('keine Beispiel-CSV verfügbar');
      await page.setInputFiles('#csv', {
        name: 'claims.csv',
        mimeType: 'text/csv',
        buffer: Buffer.from(exampleCsv, 'utf8')
      });
      await page.waitForFunction(
        () => document.getElementById('csv').dataset.state === 'ok',
        null,
        { timeout: 120000 }
      );
      await page.waitForFunction(() => document.getElementById('fehler').hidden, null, { timeout: 30000 });
      await page.fill('#n', '200');
      await page.fill('#seed', '12345');
      await page.fill('#threshold', '400000');
      await clickAndWait(page);
      const text = await bruttoText(page);
      if (text === null) throw new Error('Brutto gesamt fehlt');
      const val = parseDe(text);
      if (passedBrutto === null) throw new Error('Vergleichswert aus a fehlt');
      const tol = 1e-6 * Math.max(1, Math.abs(passedBrutto));
      if (!(Math.abs(val - passedBrutto) <= tol)) {
        throw new Error(`Brutto gesamt weicht ab: ${text} vs ${passedBrutto}`);
      }
      console.log('c: OK, Brutto gesamt =', text);
    } catch (e) {
      failed = true;
      console.error('c: FAIL –', e.message);
    }
  } catch (e) {
    failed = true;
    console.error('setup: FAIL –', e.message);
  } finally {
    if (browser) await browser.close().catch(() => {});
    await new Promise((resolve) => srv.close(resolve));
    fs.rmSync(tmp, { recursive: true, force: true });
  }
  process.exitCode = failed ? 1 : 0;
}

await main();
