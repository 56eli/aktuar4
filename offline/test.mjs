// node offline/test.mjs <ordner sicrcpp-offline> <ausgabeordner>
// Startet <ordner>/start.R mit Rscript, öffnet die Seite in Chromium (erst ohne ?auto für die Startfotos, dann mit
// ?auto=1), bricht jede Anfrage ab, die nicht an 127.0.0.1 geht (= offline), wartet auf DONE/ERROR und legt die
// Ergebnisdateien im Ausgabeordner ab. Prüft zusätzlich eigene Eingabedateien, Spalten-/Uploadprüfung, Stopp,
// Verlauf, Tabellenkopie, Skript öffnen, Datenschutzhinweis und Downloadnamen.
// Exit 1, wenn eine der Prüfungen (Start, default, Formular, eigene Eingaben, Uploadcheck, Stopp, Verlauf,
// Kopieren, Skript öffnen, Datenschutz, Downloadname) fehlschlägt, eine Anfrage nach außen ging oder ein Fehler
// nicht mit Zeile und auf Deutsch gemeldet wird.
// PW_MODULE: Ordner mit node_modules (Standard: global), PW_PAKET: playwright oder playwright-core,
// PW_CHANNEL: z. B. chrome (Browser des CI-Rechners).
import { spawn, spawnSync } from 'node:child_process'; import fs from 'node:fs'; import path from 'node:path';
import crypto from 'node:crypto';
import { createRequire } from 'node:module'; import { fileURLToPath } from 'node:url';
const [ordner, ausgabe] = process.argv.slice(2).map((p) => path.resolve(p));
const testdaten = path.resolve(path.dirname(fileURLToPath(import.meta.url)), 'testdaten');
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
  const kontext = await b.newContext({ viewport: { width: 1440, height: 900 }, deviceScaleFactor: 2,
    colorScheme: 'light', acceptDownloads: true });
  const p = await kontext.newPage(); const aussen = [];
  await p.route('**/*', (q) => { const u = new URL(q.request().url()); if (u.hostname === '127.0.0.1') return q.continue(); aussen.push(u.href); return q.abort(); });
  p.on('console', (m) => console.log('konsole:', m.text()));
  p.on('pageerror', (e) => console.log('seitenfehler:', e.message));
  p.on('requestfailed', (q) => console.log('anfrage fehlgeschlagen:', q.url(), q.failure()?.errorText));
  const bild = (name, opts = {}) => p.screenshot({ path: path.join(ausgabe, name), timeout: 60000, ...opts });
  const skriptText = () => p.evaluate(() => {
    const cm = document.querySelector('.CodeMirror');
    return cm && cm.CodeMirror ? cm.CodeMirror.getValue() : document.getElementById('skript').value;
  });
  const ohneEndLeer = (s) => s.replace(/[ \t]+$/gm, '').replace(/\s+$/, '');
  const dauerMuster = '\\d+,\\d s|\\d+ min \\d+ s';
  const dauerRegex = new RegExp('(?:' + dauerMuster + ')');
  const leseBrutto = () => p.evaluate(() => {
    const tr = [...document.querySelectorAll('#kennzahlen-body tr')].find((x) => x.dataset.kennzahl === 'brutto');
    const text = tr ? tr.querySelector('td').textContent.trim() : '';
    const zahl = Number(text.replace(/\./g, '').replace(',', '.'));
    return { text, zahl };
  });
  fs.mkdirSync(ausgabe, { recursive: true });

  // Erst ohne ?auto: Startbilder vor dem ersten Lauf, Skript aus Einstellungen und Custom-Pfad prüfen.
  await p.goto(url, { waitUntil: 'domcontentloaded', timeout: 120000 });
  await p.waitForFunction(() => !document.getElementById('los').disabled, null, { timeout: 300000 });
  const beispielText = await p.evaluate(() => fetch('beispiel.R').then((r) => r.text()));
  const startSkript = await skriptText();
  const beispielGleich = ohneEndLeer(startSkript) === ohneEndLeer(beispielText);
  console.log('beispiel.R:', beispielGleich);
  const umbrechenVorher = await p.evaluate(() => document.querySelector('.CodeMirror').CodeMirror.getOption('lineWrapping'));
  await p.click('#umbrechen');
  const umbrechenAus = await p.evaluate(() => document.querySelector('.CodeMirror').CodeMirror.getOption('lineWrapping'));
  await p.click('#umbrechen');
  const umbrechenWieder = await p.evaluate(() => document.querySelector('.CodeMirror').CodeMirror.getOption('lineWrapping'));
  const umbrechenOk = umbrechenVorher === true && umbrechenAus === false && umbrechenWieder === true;
  console.log('umbrechen:', umbrechenOk);
  await p.selectOption('#thema', 'hell'); await bild('start-hell.png');
  await p.selectOption('#thema', 'dunkel'); await bild('start-dunkel.png');
  await p.selectOption('#thema', 'hell');
  await p.uncheck('#renten');
  const rentenAus = (await skriptText()).includes('active_annuities = NULL');
  console.log('renten aus:', rentenAus);
  await p.check('#renten');
  await p.locator('.CodeMirror').click();
  await p.keyboard.type('#x');
  await p.waitForFunction(() => !document.getElementById('custom-hinweis').hidden, null, { timeout: 5000 });
  const customAktiv = await p.evaluate(() => !document.getElementById('custom-hinweis').hidden && document.getElementById('n').disabled);
  await p.click('#neu-erzeugen');
  const wiederFrei = await p.evaluate(() => document.getElementById('custom-hinweis').hidden && !document.getElementById('n').disabled);
  console.log('custom-hinweis:', customAktiv, '| neu erzeugt frei:', wiederFrei);

  // Jetzt der eigentliche Testlauf mit ?auto=1.
  const t0 = Date.now();
  await p.goto(url + '?auto=1', { waitUntil: 'domcontentloaded', timeout: 120000 });
  try {
    await p.waitForFunction(() => /\n(DONE|ERROR)\n$/.test(document.getElementById('out').textContent), null, { timeout: 900000 });
  } catch (e) {
    console.log('ZEITÜBERSCHREITUNG; status:', await p.textContent('#status'), '\nausgabe:', await p.textContent('#out'));
    throw e;
  }
  const text = await p.textContent('#out');
  fs.writeFileSync(path.join(ausgabe, 'ausgabe.txt'), text);
  // Bei Erfolg reicht das Ende; bei einem Fehler die ganze Ausgabe, damit der auslösende Befehl sichtbar ist.
  console.log(/\nDONE\n$/.test(text) ? text.split('\n').slice(-25).join('\n') : text);
  console.log('status:', await p.textContent('#status'), `(${((Date.now() - t0) / 1000).toFixed(1)} s ab Seitenaufruf)`);
  const cpp = Number((text.match(/engine_cpp_calls=(\d+)/) || [])[1] || 0);
  const dateien = await p.evaluate(() => window.__ergebnis);
  for (const [n, b64] of Object.entries(dateien)) fs.writeFileSync(path.join(ausgabe, n), Buffer.from(b64, 'base64'));
  console.log('ergebnis:', Object.keys(dateien).join(', '), '| anfragen nach außen:', aussen.length, aussen.slice(0, 3));
  // Seite: Editor geladen (app/cm/), sicr()-Fortschritt kam am Balken an, Laufzeit auf Deutsch.
  const editor = await p.evaluate(() => !!document.querySelector('.CodeMirror'));
  const f = await p.evaluate(() => window.__fortschritt);
  const laufzeit = (text.match(new RegExp('Fertig in (' + dauerMuster + ')')) || [])[1];
  console.log('editor:', editor, '| laufzeit:', laufzeit, '| fortschritt:', f.meldungen, 'meldungen, letzte', f.letzte,
    `, erste ${f.erste_ms == null ? '-' : ((f.ende_ms - f.erste_ms) / 1000).toFixed(2)} s vor Laufende`);
  // Was man sieht: Balken voll mit „100 von 100“, Statuspille mit der Laufzeit.
  const balken = await p.evaluate(() => document.querySelector('#laufbalken > div').style.width === '100%'
    && /100 von 100 Realisierungen/.test(document.getElementById('laufinfo').textContent));
  const pille = new RegExp('^Fertig in (?:' + dauerMuster + ') · ').test(await p.textContent('#status'));
  const ergebnisSichtbar = await p.locator('#ansicht-ergebnis').isVisible();
  console.log('balken:', balken, '| statuspille:', pille, '| ergebnis-tab:', ergebnisSichtbar);

  // Bildschirmfotos nach dem Lauf: Ergebnis hell/dunkel, Dateien, Handy (390×844, ganze Seite).
  await p.selectOption('#thema', 'hell'); await bild('ergebnis-hell.png');
  await p.selectOption('#thema', 'dunkel'); await bild('ergebnis-dunkel.png');
  await p.selectOption('#thema', 'hell');
  await p.locator('.tab[data-ziel="ansicht-dateien"]').click();
  await bild('dateien-hell.png');
  await p.locator('.tab[data-ziel="ansicht-ergebnis"]').click();
  await p.setViewportSize({ width: 390, height: 844 });
  await bild('handy.png', { fullPage: true });
  await p.setViewportSize({ width: 1440, height: 900 });

  // Formularpfad: n = 37 eintippen, Berechnen klicken, Ergebnis (Brutto > 0) prüfen.
  await p.fill('#n', '37');
  await p.click('#los');
  await p.waitForFunction(() => {
    const f = window.__fortschritt;
    return f && f.letzte === '37/37' && document.getElementById('status').className === 'ok'
      && /^Fertig in /.test(document.getElementById('status').textContent)
      && !document.getElementById('los').disabled;
  }, null, { timeout: 300000 });
  const formF = await p.evaluate(() => window.__fortschritt);
  const brutto = await leseBrutto();
  const bruttoDefault37 = brutto.text;
  const formOk = formF.letzte === '37/37' && Number.isFinite(brutto.zahl) && brutto.zahl > 0;
  console.log('formular:', formOk, '| fortschritt:', formF.letzte, '| brutto:', brutto.text);

  // Fehlerpfad, gestartet mit Strg+Enter: Fehler mit Zeile auf Deutsch, Zeile im Editor markiert.
  await p.selectOption('#thema', 'hell');
  await p.evaluate(() => document.querySelector('.CodeMirror').CodeMirror.setValue('x <- 1\nprint(gibtsnicht)\n'));
  await p.keyboard.press('Control+Enter');
  await p.waitForFunction(() => document.getElementById('status').className === 'fehler', null, { timeout: 120000 });
  const fehler = (await p.textContent('#out')).includes('Fehler in Zeile 2: Das Objekt „gibtsnicht“ gibt es nicht')
    && (await p.textContent('#out')).includes('(R meldet: ')
    && await p.evaluate(() => !!document.querySelector('.zeile-fehler'));
  console.log('fehlerpfad:', fehler, '|', (await p.textContent('#status')));
  await bild('fehler-hell.png');
  // Syntaxfehler am Skriptende: R meldet Zeile 3, gezeigt und markiert wird die letzte Zeile (1).
  await p.evaluate(() => { document.getElementById('status').className = '';
    document.querySelector('.CodeMirror').CodeMirror.setValue('x <- c(1,\n'); });
  await p.keyboard.press('Control+Enter');
  await p.waitForFunction(() => document.getElementById('status').className === 'fehler', null, { timeout: 120000 });
  const syntaxStatus = await p.textContent('#status'), syntaxAus = await p.textContent('#out');
  const syntax = new RegExp('^Fehler in Zeile 1, nach (?:' + dauerMuster + ')$').test(syntaxStatus)
    && syntaxAus.includes('Fehler in Zeile 1: ')
    && new RegExp('Abgebrochen nach (?:' + dauerMuster + ')').test(syntaxAus)
    && await p.evaluate(() => !!document.querySelector('.zeile-fehler'));
  console.log('syntaxfehler:', syntax, '|', syntaxStatus);
  // dplyr und tidyr liegen im Repo, werden aber erst geladen, wenn ein Skript sie nennt.
  // Vorher nicht installiert; der Name ist zerlegt, damit diese Prüfung selbst nichts nachlädt.
  await p.evaluate(() => { document.getElementById('status').className = '';
    document.querySelector('.CodeMirror').CodeMirror.setValue('cat("VOR", nzchar(system.file(package = paste0("dpl", '
      + '"yr"))), "\\n")\n'); });
  await p.keyboard.press('Control+Enter');
  await p.waitForFunction(() => ['ok', 'fehler'].includes(document.getElementById('status').className), null,
    { timeout: 120000 });
  const vorAbruf = !(await p.textContent('#out')).includes('VOR FALSE');
  await p.evaluate(() => { document.getElementById('status').className = '';
    document.querySelector('.CodeMirror').CodeMirror.setValue('library(dplyr)\nx <- tidyr::pivot_longer('
      + 'tibble(a = 1, b = 2), everything()) %>% mutate(w = value * 2)\ncat("ABRUF", sum(x$w), "\\n")\n'); });
  await p.keyboard.press('Control+Enter');
  await p.waitForFunction(() => ['ok', 'fehler'].includes(document.getElementById('status').className), null,
    { timeout: 300000 });
  const abrufStatus = await p.textContent('#status');
  const abruf = !vorAbruf && abrufStatus.startsWith('Fertig') && (await p.textContent('#out')).includes('ABRUF 6');
  console.log('dplyr auf abruf:', abruf, '| vorher geladen:', vorAbruf, '|', abrufStatus);

  // (a) Eigene Eingabe: exposure.csv hochladen, für Exposure wählen, n = 37 rechnen.
  await p.click('#beispiel');
  await p.locator('#hochladen').setInputFiles(path.join(testdaten, 'exposure.csv'));
  await p.waitForFunction(() => [...document.getElementById('exposure').options]
    .some((o) => o.value === 'exposure.csv'), null, { timeout: 30000 });
  await p.selectOption('#exposure', 'exposure.csv');
  await p.fill('#n', '37');
  await p.waitForFunction(() => /Noch Beispieldaten:/.test(document.getElementById('eigen-hinweis').textContent), null, { timeout: 5000 });
  const eigenerSkript = await skriptText();
  const warnung = await p.textContent('#eigen-hinweis');
  const warnungSichtbar = await p.locator('#eigen-hinweis').isVisible();
  const warnungAndere = ['Schadendaten', 'Indizes', 'Rückversicherung', 'Aktive Renten', 'Rentenpool', 'Sterbetafel', 'Altersverschiebung']
    .every((x) => warnung.includes(x)) && !warnung.includes('Exposure');
  const leseZeile = eigenerSkript.includes('exposure <- read.csv2("daten/exposure.csv", check.names = FALSE)');
  const exposureVar = /\bexposure\s*=\s*exposure\b/.test(eigenerSkript);
  const keinXmpl = !eigenerSkript.includes('exposure_xmpl');
  console.log('(a) skript:', leseZeile, exposureVar, keinXmpl, '| warnung:', warnungSichtbar, warnung);
  await p.selectOption('#thema', 'hell');
  await p.click('#los');
  await p.waitForFunction(() => {
    const f = window.__fortschritt;
    return f && f.letzte === '37/37' && document.getElementById('status').className === 'ok'
      && /^Fertig in /.test(document.getElementById('status').textContent) && !document.getElementById('los').disabled;
  }, null, { timeout: 300000 });
  const bruttoEigen = await leseBrutto();
  await bild('eingaben-hell.png');
  const aOk = leseZeile && exposureVar && keinXmpl && warnungSichtbar && warnungAndere
    && bruttoEigen.text === bruttoDefault37;
  console.log('(a) eigener Input:', aOk, '| brutto eigen:', bruttoEigen.text, 'default:', bruttoDefault37);

  // (b) Uploadkontrolle: exposure_kaputt.csv fehlt die Spalte Exposure.
  await p.locator('#hochladen').setInputFiles(path.join(testdaten, 'exposure_kaputt.csv'));
  await p.waitForFunction(() => [...document.getElementById('exposure').options]
    .some((o) => o.value === 'exposure_kaputt.csv'), null, { timeout: 30000 });
  await p.selectOption('#exposure', 'exposure_kaputt.csv');
  await p.locator('.tab[data-ziel="ansicht-daten"]').click();
  await p.waitForFunction(() => /Fehlt:\s*Exposure/.test(document.getElementById('dateien').textContent), null, { timeout: 30000 });
  const datenText = await p.textContent('#dateien');
  const fehltRot = await p.evaluate(() => {
    const el = [...document.querySelectorAll('#dateien .datei-pruefzeile')].find((x) => /Fehlt:\s*Exposure/.test(x.textContent));
    return !!el && el.classList.contains('fehler');
  });
  const fehltStatus = /Warnung: Fehlende Spalten/.test(await p.textContent('#status'));
  const bOk = /Fehlt:\s*Exposure/.test(datenText) && fehltRot && fehltStatus;
  console.log('(b) upload check:', bOk, '| status:', await p.textContent('#status'));
  await p.selectOption('#thema', 'hell'); await bild('daten-hell.png');

  // (c) Stopp: n = 5000 starten, nach 2 s abbrechen (wie ein Mensch, der sich vertippt hat), dann n = 10 erfolgreich.
  await p.click('#beispiel');
  await p.locator('.tab[data-ziel="ansicht-einstellungen"]').click();
  await p.fill('#n', '5000');
  await p.selectOption('#thema', 'hell');
  await p.click('#los');
  await p.waitForFunction(() => document.getElementById('los').textContent.trim() === 'Stopp', null, { timeout: 5000 });
  await p.waitForTimeout(2000);
  const stoppT0 = Date.now();
  await p.click('#los');
  let stoppAbgebrochen = true;
  try {
    await p.waitForFunction(() => {
      const s = document.getElementById('status').textContent;
      return /Abgebrochen/.test(s) && !document.getElementById('los').disabled
        && document.getElementById('los').textContent.includes('Berechnen');
    }, null, { timeout: 90000 });
  } catch (e) {
    stoppAbgebrochen = false;
    console.log('(c) stopp fehlgeschlagen:', await p.textContent('#status'));
  }
  const stoppAus = await p.textContent('#out');
  const stoppStatus = await p.textContent('#status');
  const stoppDauer = (Date.now() - stoppT0) / 1000;
  const stoppErgebnis = (await p.textContent('#ergebnis-leer')).trim();
  await bild('stopp-hell.png');
  let naechsterOk = false;
  if (stoppAbgebrochen) {
    await p.fill('#n', '10');
    await p.click('#los');
    await p.waitForFunction(() => {
      const f = window.__fortschritt;
      return f && f.letzte === '10/10' && document.getElementById('status').className === 'ok'
        && /^Fertig in /.test(document.getElementById('status').textContent) && !document.getElementById('los').disabled;
    }, null, { timeout: 300000 });
    naechsterOk = (await p.evaluate(() => window.__fortschritt.letzte)) === '10/10';
  }
  const cOk = stoppAbgebrochen && /Abgebrochen/.test(stoppStatus) && /Abgebrochen nach/.test(stoppAus) && naechsterOk && stoppDauer < 90 && stoppErgebnis === 'Abgebrochen.';
  console.log('(c) stopp:', cOk, '| status:', stoppStatus, '| ergebnis:', stoppErgebnis, '| stopp bis bereit:', stoppDauer.toFixed(1), 's | danach 10/10:', naechsterOk);
  if (!stoppAbgebrochen) { console.log('(c) stopp: false'); throw new Error('(c) Stopp fehlgeschlagen'); }

  // (h) Downloadname der Excel-Datei.
  await p.locator('.tab[data-ziel="ansicht-dateien"]').click();
  await p.waitForFunction(() => { const b = document.getElementById('excel-download'); return b && !b.hidden; }, null, { timeout: 10000 });
  const [download] = await Promise.all([p.waitForEvent('download'), p.click('#excel-download')]);
  const downloadDatei = download.suggestedFilename();
  const hOk = /^sicr_\d{4}-\d{2}-\d{2}_\d{4}_n\d+_/.test(downloadDatei);
  console.log('(h) download:', hOk, downloadDatei);
  await download.cancel().catch(() => {});

  // (e) Tabelle kopieren.
  await kontext.grantPermissions(['clipboard-read', 'clipboard-write'], { origin: new URL(url).origin });
  await p.locator('.tab[data-ziel="ansicht-ergebnis"]').click();
  await p.waitForFunction(() => !document.getElementById('ergebnis-kennzahlen').hidden, null, { timeout: 5000 });
  await p.click('#tabelle-kopieren');
  const clipboard = await p.evaluate(() => navigator.clipboard.readText());
  const kopiertText = await p.textContent('#tabelle-kopieren');
  const eOk = clipboard.startsWith('Kennzahl\tWert') && clipboard.includes('Netto') && kopiertText === 'Kopiert';
  console.log('(e) kopieren:', eOk, '|', clipboard.split('\n')[0]);

  // (d) Verlauf vor dem Neuladen da, danach leer; nichts davon im localStorage.
  await p.locator('.tab[data-ziel="ansicht-verlauf"]').click();
  await p.waitForFunction(() => document.querySelectorAll('#verlauf-body tr').length >= 2, null, { timeout: 5000 });
  const verlaufVor = await p.evaluate(() => {
    const rows = [...document.querySelectorAll('#verlauf-body tr')];
    const erste = rows[0];
    return { anzahl: rows.length, text: erste ? erste.textContent : '', n: erste ? erste.dataset.n : '',
      netto: erste ? erste.dataset.netto : '' };
  });
  await p.selectOption('#thema', 'hell'); await bild('verlauf-hell.png');
  const nettoAnzeige = Number(verlaufVor.netto).toLocaleString('de-DE', { minimumFractionDigits: 2, maximumFractionDigits: 2 });
  const textOk = verlaufVor.text.includes('10') && verlaufVor.text.includes(nettoAnzeige)
    && new RegExp(dauerMuster).test(verlaufVor.text);
  const dVorOk = verlaufVor.anzahl >= 2 && verlaufVor.n === '10' && Number.isFinite(Number(verlaufVor.netto))
    && Number(verlaufVor.netto) !== 0 && textOk;
  // Verlauf und Skript bleiben nur im Arbeitsspeicher. Einträge, wie ältere Fassungen sie im localStorage ablegten,
  // werden beim Laden gelöscht und nicht übernommen.
  await p.evaluate(() => {
    localStorage.setItem('sicr-verlauf', JSON.stringify([{ n: 99, netto: 1 }]));
    localStorage.setItem('sicr-skript', '# alt gemerkt');
  });
  await p.goto(url, { waitUntil: 'domcontentloaded', timeout: 120000 });
  await p.waitForFunction(() => !document.getElementById('los').disabled, null, { timeout: 300000 });
  await p.locator('.tab[data-ziel="ansicht-verlauf"]').click();
  const verlaufNach = await p.evaluate(() => ({
    anzahl: document.querySelectorAll('#verlauf-body tr').length,
    gespeichert: ['sicr-verlauf', 'sicr-skript'].filter((k) => localStorage.getItem(k) !== null),
    altesSkript: document.querySelector('.CodeMirror')?.CodeMirror?.getValue().includes('# alt gemerkt') ?? true,
  }));
  const dOk = dVorOk && verlaufNach.anzahl === 0 && verlaufNach.gespeichert.length === 0 && !verlaufNach.altesSkript;
  console.log('(d) verlauf:', dOk, '| vor:', verlaufVor.anzahl, 'nach:', verlaufNach.anzahl, '| gespeichert:',
    verlaufNach.gespeichert.join(',') || '-', '| altes skript:', verlaufNach.altesSkript);

  // (g) Datenschutz: kein Merken mehr. Hinweis da (lokal: kein Internet), kein Merken-Schalter, Dateien nach dem
  // Neuladen weg, und eine IndexedDB älterer Fassungen wird beim Laden gelöscht.
  await p.locator('.tab[data-ziel="ansicht-daten"]').click();
  const hinweisG = await p.textContent('#datenschutz');
  const gHinweis = /keinen ausgehenden Datenverkehr/.test(hinweisG) && /Internetverbindung ist nicht erforderlich/.test(hinweisG)
    && /0\.6\.1/.test(hinweisG) && (await p.locator('#dateien-merken, #gemerkte-loeschen').count()) === 0;
  await p.locator('#hochladen').setInputFiles(path.join(testdaten, 'exposure.csv'));
  await p.waitForFunction(() => document.getElementById('dateien').textContent.includes('exposure.csv'), null, { timeout: 30000 });
  await p.evaluate(() => new Promise((ok, nein) => {
    const req = indexedDB.open('sicr-offline-dateien', 1);
    req.onupgradeneeded = () => req.result.createObjectStore('dateien', { keyPath: 'name' });
    // Ein Eintrag wie von älteren Fassungen: käme das Merken zurück, stünde gemerkt.csv nach dem Neuladen in der Liste.
    req.onsuccess = () => {
      const tx = req.result.transaction('dateien', 'readwrite');
      tx.objectStore('dateien').put({ name: 'gemerkt.csv', bytes: new TextEncoder().encode('a;b\n1;2\n'), groesse: 8, semikolon: true });
      tx.oncomplete = () => { req.result.close(); localStorage.setItem('sicr-dateien-merken', '1'); ok(); };
      tx.onerror = () => nein(tx.error);
    };
    req.onerror = () => nein(req.error);
  }));
  await p.goto(url, { waitUntil: 'domcontentloaded', timeout: 120000 });
  await p.waitForFunction(() => !document.getElementById('los').disabled, null, { timeout: 300000 });
  await p.locator('.tab[data-ziel="ansicht-daten"]').click();
  const gWeg = (await p.locator('#dateien tr:not(.datei-details)').count()) === 0
    && !/exposure\.csv|gemerkt\.csv/.test(await p.textContent('#dateien'));
  const gAltDb = await p.evaluate(async () => !(await indexedDB.databases()).some((d) => d.name === 'sicr-offline-dateien')
    && localStorage.getItem('sicr-dateien-merken') === null);
  const gOk = gHinweis && gWeg && gAltDb;
  console.log('(g) datenschutz:', gOk, '| hinweis:', gHinweis, '| weg:', gWeg, '| alte DB gelöscht:', gAltDb);
  // Die folgenden Prüfungen (Protokoll mit SHA-256) brauchen exposure.csv wieder.
  await p.locator('#hochladen').setInputFiles(path.join(testdaten, 'exposure.csv'));
  await p.waitForFunction(() => document.getElementById('dateien').textContent.includes('exposure.csv'), null, { timeout: 30000 });

  // (f) Skript öffnen: Datei laden, Editorinhalt und Custom-Hinweis.
  const testSkriptPfad = path.join(ausgabe, 'test-oeffnen.R');
  const testSkriptInhalt = 'x <- 1\ncat("hallo")\n';
  fs.writeFileSync(testSkriptPfad, testSkriptInhalt);
  await p.locator('#skript-datei').setInputFiles(testSkriptPfad);
  await p.waitForFunction(() => !document.getElementById('custom-hinweis').hidden, null, { timeout: 5000 });
  const editorText = await skriptText();
  const customSichtbar = await p.locator('#custom-hinweis').isVisible();
  const fOk = editorText === testSkriptInhalt && customSichtbar;
  console.log('(f) skript öffnen:', fOk);

  // ---- Neue Funktionen: Zerlegung, Protokoll, Vergleich, Plausibilität, Excel, Grafik ----
  const parseDE = (t) => Number(String(t).replace(/\s/g, '').replace(/\./g, '').replace(',', '.'));
  const warteLauf = async (ziel) => p.waitForFunction((n) => {
    const f = window.__fortschritt;
    return f && f.letzte === `${n}/${n}` && document.getElementById('status').className === 'ok'
      && /^Fertig in /.test(document.getElementById('status').textContent)
      && !document.getElementById('los').disabled;
  }, ziel, { timeout: 300000 });
  const leseNettoKennzahl = () => p.evaluate(() => {
    const tr = document.querySelector('#kennzahlen-body tr[data-kennzahl="netto"]');
    return tr ? { text: tr.querySelector('td').textContent.trim(), wert: Number(tr.dataset.wert) } : null;
  });

  // (i)+(j): Standardlauf n = 37 mit Beispieldaten (hochgeladene Datei bleibt unzugeordnet).
  await p.click('#beispiel');
  await p.locator('.tab[data-ziel="ansicht-einstellungen"]').click();
  await p.selectOption('#thema', 'hell');
  await p.fill('#n', '37');
  const statusVor37 = await p.textContent('#status');
  const lBeispielOk = !/Warnung: Plausibilität/.test(statusVor37);
  await p.click('#los');
  await warteLauf(37);
  const kennNetto = await leseNettoKennzahl();
  const keineWarnung37 = !/Warnung: Plausibilität/.test(await p.textContent('#status'));

  await p.click('#ergebnis-wahl [data-ansicht="anfalljahr"]');
  await p.waitForFunction(() => !document.getElementById('ansicht-anfalljahr').hidden
    && document.querySelectorAll('#anfalljahr-body tr').length > 0, null, { timeout: 5000 });
  const anf = await p.evaluate(() => [...document.querySelectorAll('#anfalljahr-body tr')].map((tr) => ({
    label: tr.dataset.label, summe: tr.classList.contains('summe'), netto: Number(tr.dataset.netto),
    zellen: [...tr.querySelectorAll('td')].map((td) => td.textContent.trim()) })));
  const anfDaten = anf.filter((r) => !r.summe);
  const anfSumme = anf.find((r) => r.summe);
  const anfSummeNetto = anfDaten.reduce((sum, r) => sum + r.netto, 0);
  const anfOk = !!kennNetto && anfDaten.length > 5 && !!anfSumme
    && Math.abs(anfSumme.netto - kennNetto.wert) < 0.005
    && Math.abs(anfSummeNetto - kennNetto.wert) < 0.005
    && Math.abs(parseDE(anfSumme.zellen[2]) - parseDE(kennNetto.text)) < 0.005;
  await p.selectOption('#thema', 'hell');
  await p.evaluate(() => { document.getElementById('ansicht-ergebnis').scrollTop = 0; });
  await bild('anfalljahr-hell.png');

  await p.click('#ergebnis-wahl [data-ansicht="zahlungsjahr"]');
  await p.waitForFunction(() => !document.getElementById('ansicht-zahlungsjahr').hidden
    && document.querySelectorAll('#zahlungsjahr-chart svg rect.netto-balken').length >= 5, null, { timeout: 5000 });
  const zahl = await p.evaluate(() => ({
    rows: [...document.querySelectorAll('#zahlungsjahr-body tr')].map((tr) => ({
      label: tr.dataset.label, summe: tr.classList.contains('summe'), netto: Number(tr.dataset.netto),
      zellen: [...tr.querySelectorAll('td')].map((td) => td.textContent.trim()) })),
    balken: document.querySelectorAll('#zahlungsjahr-chart svg rect.netto-balken').length,
    svg: !!document.querySelector('#zahlungsjahr-chart svg') }));
  const zahlDaten = zahl.rows.filter((r) => !r.summe);
  const zahlSumme = zahl.rows.find((r) => r.summe);
  const zahlSummeNetto = zahlDaten.reduce((sum, r) => sum + r.netto, 0);
  const zahlOk = !!kennNetto && zahlDaten.length > 0 && !!zahlSumme
    && Math.abs(zahlSumme.netto - kennNetto.wert) < 0.005
    && Math.abs(zahlSummeNetto - kennNetto.wert) < 0.005
    && Math.abs(parseDE(zahlSumme.zellen[2]) - parseDE(kennNetto.text)) < 0.005;
  const chartOk = zahl.svg && zahl.balken >= 5;
  const iOk = anfOk && zahlOk && chartOk && lBeispielOk && keineWarnung37;
  console.log('(i) zerlegung:', iOk, '| anfalljahr:', anfOk, anfDaten.length, 'zeilen, summe', anfSumme && anfSumme.zellen[2],
    '| kennzahl', kennNetto && kennNetto.text, '| zahlungsjahr:', zahlOk, zahlDaten.length, 'jahre, summe',
    zahlSumme && zahlSumme.zellen[2], '| chart:', chartOk, zahl.balken, 'balken');
  await p.evaluate(() => { document.getElementById('ansicht-ergebnis').scrollTop = 0; });
  await bild('zahlungsjahr-hell.png');

  const [dlProt] = await Promise.all([p.waitForEvent('download'), p.click('#protokoll-download')]);
  const protName = dlProt.suggestedFilename();
  const protText = fs.readFileSync(await dlProt.path(), 'utf8');
  const exposureHash = crypto.createHash('sha256').update(fs.readFileSync(path.join(testdaten, 'exposure.csv'))).digest('hex');
  const jOk = /_n37_protokoll\.txt$/.test(protName) && protText.includes('SHA-256')
    && protText.includes(exposureHash) && protText.includes('n = 37')
    && protText.includes('Netto') && protText.includes('exposure.csv');
  console.log('(j) protokoll:', jOk, '|', protName, '| sha:', protText.includes(exposureHash));
  await dlProt.cancel().catch(() => {});

  // (k): zweiter Lauf mit anderem n, beide im Verlauf wählen, Differenz B−A prüfen.
  await p.locator('.tab[data-ziel="ansicht-einstellungen"]').click();
  await p.fill('#n', '12');
  await p.click('#los');
  await warteLauf(12);
  await p.locator('.tab[data-ziel="ansicht-verlauf"]').click();
  await p.waitForFunction(() => document.querySelectorAll('#verlauf-body tr').length >= 2, null, { timeout: 5000 });
  const histZwei = await p.evaluate(() => [...document.querySelectorAll('#verlauf-body tr')].slice(0, 2).map((tr) => ({
    n: Number(tr.dataset.n), netto: Number(tr.dataset.netto) })));
  await p.locator('#verlauf-body tr').nth(0).locator('input.verlauf-wahl').check();
  await p.locator('#verlauf-body tr').nth(1).locator('input.verlauf-wahl').check();
  await p.waitForFunction(() => !document.getElementById('vergleich').hidden
    && document.querySelector('#vergleich-body tr[data-kennzahl="netto"]'), null, { timeout: 5000 });
  const vergleich = await p.evaluate(() => {
    const tr = document.querySelector('#vergleich-body tr[data-kennzahl="netto"]');
    return { a: Number(tr.dataset.a), b: Number(tr.dataset.b), diff: Number(tr.dataset.diff),
      diffText: tr.children[3].textContent.trim(), pctText: tr.children[4].textContent.trim(),
      einstellungen: [...document.querySelectorAll('#vergleich-einstellungen tbody tr')]
        .map((r) => r.textContent) };
  });
  const erwarteteDifferenz = histZwei[0].netto - histZwei[1].netto;
  const kOk = histZwei.length === 2 && histZwei[0].n !== histZwei[1].n
    && Math.abs(vergleich.diff - erwarteteDifferenz) < 0.005
    && Math.abs(vergleich.b - vergleich.a - erwarteteDifferenz) < 0.005
    && Math.abs(parseDE(vergleich.diffText) - erwarteteDifferenz) < 0.015
    && vergleich.einstellungen.some((x) => /Realisationen n/.test(x));
  console.log('(k) vergleich:', kOk, '| n:', histZwei.map((x) => x.n).join(','),
    '| B−A:', vergleich.diffText, '| erwartet:', erwarteteDifferenz.toFixed(2), '| diff:', vergleich.einstellungen.length, 'Zeilen');
  // Nach geöffnetem Skript (f) und neuen Läufen (j, k) darf nichts davon im localStorage stehen.
  const nichtsGespeichert = await p.evaluate(() => Object.keys(localStorage).filter((k) => /verlauf|skript|datei/i.test(k)));
  const oOk = nichtsGespeichert.length === 0;
  console.log('(o) nichts gespeichert:', oOk, '|', nichtsGespeichert.join(',') || '-');
  await p.selectOption('#thema', 'hell');
  await p.evaluate(() => { document.getElementById('ansicht-verlauf').scrollTop = 0; });
  await bild('vergleich-hell.png');

  // (l): Fixture mit doppelter Zeile und negativer Zahlung; Fundstellen mit Zeilennummern.
  await p.click('#beispiel');
  await p.locator('#hochladen').setInputFiles(path.join(testdaten, 'schaeden_doppelt.csv'));
  await p.waitForFunction(() => [...document.getElementById('schadendaten').options]
    .some((o) => o.value === 'schaeden_doppelt.csv'), null, { timeout: 30000 });
  await p.selectOption('#schadendaten', 'schaeden_doppelt.csv');
  await p.locator('.tab[data-ziel="ansicht-daten"]').click();
  await p.waitForFunction(() => {
    const t = document.getElementById('dateien').textContent;
    return /Doppelte/.test(t) && /Negative Cl_payment_cal/.test(t)
      && /Zeilen 100, 2001/.test(t) && /Zeilen 50/.test(t);
  }, null, { timeout: 30000 });
  const datenL = await p.textContent('#dateien');
  const plausiZeilen = await p.evaluate(() => [...document.querySelectorAll('#dateien .datei-pruefzeile.warn')]
    .map((e) => e.textContent));
  const statusL = await p.textContent('#status');
  const lOk = lBeispielOk && /Doppelte/.test(datenL) && /Zeilen 100, 2001/.test(datenL)
    && /Negative Cl_payment_cal/.test(datenL) && /Zeilen 50/.test(datenL)
    && plausiZeilen.some((x) => /Doppelte.*Zeilen 100, 2001/.test(x))
    && plausiZeilen.some((x) => /Negative Cl_payment_cal.*Zeilen 50/.test(x))
    && /Warnung: Plausibilität/.test(statusL);
  console.log('(l) plausi:', lOk, '| status:', statusL, '|', plausiZeilen.length, 'Warnzeilen');
  await p.selectOption('#thema', 'hell');
  await p.locator('#dateien .datei-pruefzeile.warn').first().scrollIntoViewIfNeeded();
  await bild('plausi-hell.png');
  await p.click('#beispiel');

  // (m)+(n): Lauf n = 10, Grafik und vollständige Excel-Datei.
  await p.locator('.tab[data-ziel="ansicht-einstellungen"]').click();
  await p.fill('#n', '10');
  await p.selectOption('#thema', 'hell');
  await p.click('#los');
  await warteLauf(10);

  await p.locator('.tab[data-ziel="ansicht-plots"]').click();
  await p.waitForFunction(() => {
    const img = document.querySelector('#bilder img');
    const note = document.getElementById('grafik-hinweis');
    return (img && img.naturalWidth > 0) || (note && note.textContent.trim().length > 0);
  }, null, { timeout: 60000 });
  const grafik = await p.evaluate(() => {
    const img = document.querySelector('#bilder img');
    const note = document.getElementById('grafik-hinweis');
    if (img && img.naturalWidth > 0) return { art: 'bild', w: img.naturalWidth, h: img.naturalHeight,
      download: !document.getElementById('plots-aktionen').hidden };
    if (note) return { art: 'hinweis', text: note.textContent.trim() };
    return { art: 'keins' };
  });
  const nOk = (grafik.art === 'bild' && grafik.w > 0 && grafik.download)
    || (grafik.art === 'hinweis' && /ggplot2|Abhängigkeit/.test(grafik.text));
  console.log('(n) grafik:', nOk, '|', grafik.art, grafik.w || '', grafik.h || '', grafik.text || '');
  await p.selectOption('#thema', 'hell');
  await p.evaluate(() => { document.getElementById('ansicht-plots').scrollTop = 0; });
  await bild('grafik-hell.png');

  await p.locator('.tab[data-ziel="ansicht-ergebnis"]').click();
  await p.waitForFunction(() => !document.getElementById('ergebnis-kennzahlen').hidden
    && !document.getElementById('excel-vollstaendig').disabled, null, { timeout: 5000 });
  const [dlX] = await Promise.all([
    p.waitForEvent('download', { timeout: 180000 }),
    p.click('#excel-vollstaendig')
  ]);
  const xlsxName = dlX.suggestedFilename();
  const xlsxPfad = path.join(ausgabe, 'sicr_vollstaendig.xlsx');
  await dlX.saveAs(xlsxPfad);
  let sheetXml = '';
  try {
    const uz = spawnSync('unzip', ['-p', xlsxPfad, 'xl/workbook.xml'], { encoding: 'utf8' });
    if (uz.status === 0) sheetXml = uz.stdout;
  } catch {}
  const sheetNames = [...sheetXml.matchAll(/<sheet[^>]*name="([^"]+)"/g)].map((m) => m[1]);
  const mOk = /_sicr_vollstaendig\.xlsx$/.test(xlsxName) && fs.statSync(xlsxPfad).size > 0
    && ['Kennzahlen', 'Anfalljahr', 'Zahlungsjahr', 'Protokoll'].every((n) => sheetNames.includes(n));
  console.log('(m) excel vollstaendig:', mOk, '|', xlsxName, '| sheets:', sheetNames.join(', '));

  ok = fehler && syntax && abruf && balken && pille && /\nDONE\n$/.test(text) && cpp > 0 && aussen.length === 0 && 'sim_result.rds' in dateien
    && editor && !!laufzeit && f.meldungen > 0 && /^(\d+)\/\1$/.test(f.letzte || '')
    // live: die erste Meldung kam mindestens 0,5 s vor Laufende an (gemessen 1,4–1,7 s), nicht gesammelt am Ende.
    && f.erste_ms != null && f.ende_ms - f.erste_ms > 500
    && beispielGleich && rentenAus && customAktiv && wiederFrei && formOk && ergebnisSichtbar && umbrechenOk
    && aOk && bOk && cOk && dOk && eOk && fOk && gOk && hOk
    && iOk && jOk && kOk && lOk && mOk && nOk && oOk;
} finally { await b.close(); r.kill(); }
process.exit(ok ? 0 : 1);
