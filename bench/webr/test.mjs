// Aufruf: node bench/webr/test.mjs <ordner>, der index.html, run.R und repo/ enthält
// (repo/ = Artefakt webr-repo: gh run download <id> -n webr-repo -D <ordner>/repo). Gibt das Seitenprotokoll aus.
import http from 'node:http'; import fs from 'node:fs'; import path from 'node:path';
import { createRequire } from 'node:module';
const { chromium } = createRequire('/usr/local/lib/node_modules/')('playwright');
const root = path.resolve(process.argv[2]);
const types = { '.html': 'text/html', '.R': 'text/plain', '.gz': 'application/gzip', '.tgz': 'application/gzip' };
const srv = http.createServer((q, r) => {
  const f = path.join(root, decodeURIComponent(q.url.split('?')[0]));
  if (!f.startsWith(root) || !fs.existsSync(f) || fs.statSync(f).isDirectory()) { r.writeHead(404); return r.end(); }
  r.writeHead(200, { 'Content-Type': types[path.extname(f)] || 'application/octet-stream' }); fs.createReadStream(f).pipe(r);
}).listen(0, async () => {
  const b = await chromium.launch(); const p = await b.newPage();
  p.on('console', (m) => console.log(m.text()));
  await p.goto(`http://localhost:${srv.address().port}/index.html`);
  await p.waitForFunction(() => /DONE|ERROR/.test(document.getElementById('out').textContent), null, { timeout: 900000 });
  await b.close(); srv.close();
});
