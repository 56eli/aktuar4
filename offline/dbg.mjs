// Temporär: Schritte einzeln messen, um den Hänger zu finden.
import { spawn } from 'node:child_process'; import { createRequire } from 'node:module';
const { chromium } = createRequire(process.env.PW_MODULE)(process.env.PW_PAKET);
const r = spawn('Rscript', [process.argv[2] + '/start.R', '--kein-browser'], { stdio: ['ignore', 'pipe', 'inherit'] });
const url = await new Promise((ok) => { let b = ''; r.stdout.on('data', (d) => { b += d; const m = b.match(/http:\/\/127\.0\.0\.1:\d+\/\S+/); if (m) ok(m[0]); }); });
const b = await chromium.launch({ channel: process.env.PW_CHANNEL }); const p = await b.newPage();
const T0 = Date.now(); const t = () => ((Date.now() - T0) / 1000).toFixed(1);
p.on('console', (m) => m.text() && !/PACKAGES.rds/.test(m.text()) && console.log(t(), 'k:', m.text().slice(0, 300)));
await p.addInitScript(() => { window.__dbg = true; });
await p.goto(url);
await p.waitForFunction(() => /Bereit|nicht starten/.test(document.getElementById('status').textContent), null, { timeout: 600000 });
console.log(t(), 'status', await p.textContent('#status'));
const step = async (label, code, opts = {}) => { const s0 = Date.now(); const res = await Promise.race([
  p.evaluate(async ([code, opts]) => { try { const w = window.dbg(); const sh = await new w.Shelter(); const r = await sh.captureR(code, opts); const o = r.output.map(x => x.type + ':' + x.data).slice(-6).join(' | '); await sh.purge(); return o; } catch (e) { return 'FEHLER ' + e; } }, [code, opts]),
  new Promise((ok) => setTimeout(() => ok('HÄNGT'), 180000))]); console.log(label, ((Date.now() - s0) / 1000).toFixed(1) + 's', res); return res; };
await step('plain', 'print(1+1)');
await step('graphics', 'print(1+1)', { captureGraphics: { width: 800, height: 500 } });
await step('source', 'writeLines("x <- 1+1\\nx", "/tmp/a.R"); source("/tmp/a.R", echo = TRUE, max.deparse.length = Inf, spaced = FALSE)');
await step('engine', 'sicrcpp_or_sicr <- sicr:::.sicr_engine_stats$cpp; sicrcpp_or_sicr');
await step('prepare', 'st <- system.time(ecd <- prepare_data(claims_data = claims_data_xmpl, indices = indices_xmpl, threshold = 400000, first_orig_year = 1989, last_orig_year = 2023, expected_year_of_growing_large = 3, reserve_classes = c(1, 200001, 400001, 700001, 1400001), pool_of_annuities = pool_of_annuities_xmpl)); print(st); dim(ecd)');
await step('pools', 'st <- system.time(pools <- generate_pools(extended_claims_data = ecd, reserve_classes = c(1, 200001, 400001, 700001, 1400001), years_for_pools = 2014:2023, start_of_tail = 17, end_of_tail = 50, lower_outlier_limit = -Inf, upper_outlier_limit = Inf, pool_of_annuities = pool_of_annuities_xmpl)); print(st)');
await step('lists', 'lcl <- generate_claims_list(ecd, 1989, 2023); hist <- generate_history_per_claim(ecd, "Cl_payment_cal", 1989, 2023); dim(hist)');
await step('sicr n=2', 'print(system.time(s <- sicr(n = 2, large_claims_list = lcl, first_orig_year = 1989, last_orig_year = 2023, pools = pools, indices = indices_xmpl, history = hist, exposure = exposure_xmpl, years_for_ibnr_pools = 2014:2023, active_annuities = active_annuities_xmpl, age_shift = age_shift_xmpl, mortality = mortality_xmpl, reinsurance = reinsurance_xmpl, seed = 12345, progress = FALSE, summary = FALSE))); sicr:::.sicr_engine_stats$cpp');
await step('xlsx', 'wb <- openxlsx2::wb_workbook(); wb <- openxlsx2::wb_add_worksheet(wb, "a"); wb <- openxlsx2::wb_add_data(wb, x = data.frame(a = 1)); print(system.time(openxlsx2::wb_save(wb, "/tmp/a.xlsx"))); file.size("/tmp/a.xlsx")');
const lauf = async (label, code) => { const s0 = Date.now(); const res = await Promise.race([
  p.evaluate((c) => window.dbgRun(c), code), new Promise((ok) => setTimeout(() => ok('HÄNGT'), 180000))]);
  console.log('lauf', label, ((Date.now() - s0) / 1000).toFixed(1) + 's', res, '| status:', await p.textContent('#status'), '| out:', (await p.textContent('#out')).slice(-300).replace(/\n/g, ' / ')); };
await lauf('print', 'print(1)');
await lauf('fehler', 'stop("absichtlich")');
await lauf('datei', 'dir.create("ergebnis"); writeLines("a", "ergebnis/a.txt")');
await lauf('beispiel', await p.evaluate(async () => (await fetch('beispiel.R')).text()));
await b.close(); r.kill(); process.exit(0);
