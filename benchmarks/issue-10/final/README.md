# Issue #10, Schritt 5 — Abschluss: Gesamtbenchmark, Legacy-1.1.1-Vergleich und Zusammenfassung

Dieses Verzeichnis enthält die versionierten Nachweise für den Abschluss der
Geschwindigkeits-Roadmap (Issue #10): die reproduzierbare Gesamtmessung, den
bitgleichen Vergleich gegen Legacy `sicr` 1.1.1 und gegen den Ausgangsstand
`45ac75f`, die Rohdaten und die PR-übergreifende Übersicht. Es ist reines
Verifikationswerkzeug und kein Paketcode; Schritt 5 ändert keine R-Dateien,
Exporte, Parameter, Imports oder Abhängigkeiten.

## Bezugsstände und Umgebung

- **Legacy `sicr` 1.1.1:** Upstream `dskowasch/sicr` Commit
  `c0ad2ade80dad83b1d6faec1bd4e34bd20233c92` ("Fixed bug in excel output",
  2026-06-25). Der Upstream-Commit ist erreichbar; sein Git-Baum
  (`23b4c33576200e37f9d0f99e5b7750974cec8848`) ist identisch mit dem
  importierten Legacy-Baseline im Repo (`8401485` / Merge PR #2 `0787099`).
  `diff -rq` über die ausgepackten Bäume ergibt 0 Unterschiede; beide
  Quellen sind also bytegleich. Der in der Issue-Beschreibung genannte
  Commit `c0ad2ad` ist im Repo `56eli/aktuar3` selbst nicht vorhanden, wohl
  aber upstream bei `dskowasch/sicr`; er wurde als Legacy-Baseline verwendet.
- **Ausgangsstand Issue #10:** `45ac75f790ab8805edd55f63645898b24ed41179`
  (Merge PR #9).
- **Abschlussstand:** `d71de5a04d127132b3790b6e3a36f3c8f945a9e6`
  (Merge PR #14). Der Abschluss-PR ändert nur `benchmarks/issue-10/final/`
  und `README.md`; der R-Paketcode ist mit `d71de5a` identisch.
- **Umgebung:** R 4.3.3 (aarch64, Shared Box), `sicr` 1.1.1
  (Versionsnummer bleibt in allen Ständen 1.1.1), Abhängigkeiten aus
  `/tmp/opencode/Rlib`. Die Shared Box ist lastabhängig; absolute Zeiten
  streuen, deshalb werden Median und Minimum gemeinsam und alle Einzelwerte
  roh ausgewiesen. Es werden keine Prozentwerte ohne Messung behauptet.

## Protokoll der Abschlussmessung (`measure.R`)

- **Gepaarte Alternativmessung:** 9 Runden. Je Runde laufen `legacy`
  (`c0ad2ad`), `baseline` (`45ac75f`) und `after` (`d71de5a`) in getrennten
  R-Prozessen; die Label-Reihenfolge rotiert über die Runden, ebenso die
  Szenario-Reihenfolge innerhalb eines Worker-Prozesses. Dieselbe
  Paketversion kann nicht doppelt im selben Prozess geladen werden.
- **Seeds:** `set.seed(12345)` vor jedem Zeitblock; die Szenarien mit
  `_seed42` im Namen verwenden `set.seed(42)`. `sicr()`/`sicr_series()`
  erhalten den Seed zusätzlich als Argument.
- **Warmlauf und Batch:** je Szenario ein Aufwärm-Aufruf, dann `gc()`; pro
  Messwert wird ein Batch ausgeführt und durch die Batchgröße geteilt.
- **Szenarien:** `sicr()` mit `full`, `minimal` (ohne Zusatzbausteine),
  `noann`, `n = 1/5`, `detailed_export = TRUE/FALSE`, Seeds 12345 und 42;
  `sicr_series()` `full`/`minimal`, Default- und Detailspalten; die
  Datenfunktionen `prepare_data()`, `generate_pools()`,
  `generate_history_per_claim()`, `pools2matrix()` (intern),
  `prepare_ibnr()`, `claims_data_ok()`, `filter_large_claims()`,
  `attach_future_annuities()` jeweils voll/minimal; die Annuitäten-Helfer
  `generate_annuity_payments()` (aktiv und Pool/zukünftig),
  `generate_annuity_probabilities()`, `roll_out_annuity()` (beide
  `stop.at`-Modi), `roll_out_active_annuities()`,
  `generate_annuities_prediction()`; die XL-Helfer
  `generate_xl_indices_per_claim()`, `xl_cashflow()` (`future`/`total`).
- **Rohdaten:** `legacy.txt`, `baseline.txt` und `after.txt` enthalten je
  Szenario Batch, Median, Minimum und alle 9 Einzelwerte.
- **Reproduktion:** siehe Abschnitt „Reproduktion“ unten.

## Ergebnis der Abschlussmessung (Sekunden je Aufruf; 9 gepaarte Runden)

| Szenario | Legacy Med | 45ac75f Med | After Med | ΔMed vs Legacy | ΔMed vs 45ac75f | After Min | ΔMin vs Legacy | ΔMin vs 45ac75f |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| `sicr_full_n5` | 1.105000 | 0.344000 | 0.223000 | −79.8 % | −35.2 % | 0.217000 | −78.8 % | −14.2 % |
| `sicr_full_n1_detailed` | 0.349000 | 0.126000 | 0.102500 | −70.6 % | −18.7 % | 0.087000 | −73.1 % | −20.2 % |
| `sicr_full_n5_detailed_seed42` | 1.075000 | 0.337000 | 0.263000 | −75.5 % | −22.0 % | 0.244000 | −74.3 % | −16.4 % |
| `sicr_minimal_n1` | 0.238000 | 0.054300 | 0.026300 | −88.9 % | −51.6 % | 0.024100 | −88.8 % | −48.6 % |
| `sicr_minimal_n5` | 0.429500 | 0.112500 | 0.069000 | −83.9 % | −38.7 % | 0.066000 | −84.2 % | −35.0 % |
| `sicr_minimal_n1_seed42` | 0.259900 | 0.053200 | 0.027300 | −89.5 % | −48.7 % | 0.024100 | −87.3 % | −51.1 % |
| `sicr_noann_n5` | 0.893000 | 0.229000 | 0.177000 | −80.2 % | −22.7 % | 0.166000 | −78.6 % | −21.3 % |
| `sicr_noann_n1_detailed_seed42` | 0.297600 | 0.153200 | 0.123000 | −58.7 % | −19.7 % | 0.091200 | −66.2 % | −22.3 % |
| `sicr_series_full_n5` | 1.761000 | 0.732000 | 0.400000 | −77.3 % | −45.4 % | 0.325000 | −80.4 % | −45.7 % |
| `sicr_series_minimal_n5` | 1.259000 | 0.394000 | 0.120000 | −90.5 % | −69.5 % | 0.108000 | −87.6 % | −66.3 % |
| `sicr_series_full_n5_detail` | 2.018000 | 0.805000 | 0.649000 | −67.8 % | −19.4 % | 0.556000 | −70.4 % | −9.6 % |
| `sicr_series_minimal_n5_seed42` | 1.261000 | 0.384000 | 0.121000 | −90.4 % | −68.5 % | 0.112000 | −90.0 % | −57.4 % |

Hinweise: `sicr_full_n1` steht wegen der Einordnung als Nebenmessung in der zweiten Tabelle; `ΔMed`/`ΔMin` sind die Änderung des Abschlussstands gegenüber dem jeweiligen Bezugsstand (negative Werte = schneller). Alle Rohwerte je Runde und Label stehen in `legacy.txt`, `baseline.txt`, `after.txt`. Bei kleinen Funktionen mit Batch-Auflösung im Mikrosekundenbereich (z. B. `roll_out_annuity`) sind absolute Mediane mit Vorsicht zu lesen; dort zeigen die Rohdaten die Streuung.

| Szenario | Legacy Med | 45ac75f Med | After Med | ΔMed vs Legacy | ΔMed vs 45ac75f | After Min | ΔMin vs Legacy | ΔMin vs 45ac75f |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| `sicr_full_n1` | 0.377000 | 0.098667 | 0.082333 | −78.2 % | −16.6 % | 0.079000 | −76.3 % | −16.3 % |
| `prepare_data_full` | 0.342000 | 0.210000 | 0.104000 | −69.6 % | −50.5 % | 0.098000 | −69.8 % | −52.0 % |
| `prepare_data_minimal` | 0.104800 | 0.062400 | 0.020400 | −80.5 % | −67.3 % | 0.018900 | −80.6 % | −67.9 % |
| `generate_pools_full` | 0.092600 | 0.017500 | 0.017800 | −80.8 % | +1.7 % | 0.016700 | −80.8 % | −1.8 % |
| `generate_pools_minimal` | 0.021000 | 0.018900 | 0.018900 | −10.0 % | +0.0 % | 0.018300 | −10.7 % | +0.0 % |
| `generate_history_per_claim_full` | 0.040450 | 0.007200 | 0.007150 | −82.3 % | −0.7 % | 0.006750 | −82.4 % | +4.7 % |
| `generate_history_per_claim_minimal` | 0.001960 | 0.000640 | 0.000640 | −67.3 % | +0.0 % | 0.000620 | −67.7 % | +0.0 % |
| `pools2matrix_full` | 0.014300 | 0.011700 | 0.005750 | −59.8 % | −50.9 % | 0.005150 | −54.8 % | −48.8 % |
| `pools2matrix_minimal` | 0.010050 | 0.008500 | 0.001700 | −83.1 % | −80.0 % | 0.001650 | −83.1 % | −80.2 % |
| `prepare_ibnr_full` | 0.017050 | 0.001750 | 0.001750 | −89.7 % | +0.0 % | 0.001700 | −89.8 % | −2.9 % |
| `prepare_ibnr_minimal` | 0.016200 | 0.001400 | 0.001350 | −91.7 % | −3.6 % | 0.001300 | −91.6 % | −3.7 % |
| `claims_data_ok_49000` | 0.057700 | 0.064300 | 0.006100 | −89.4 % | −90.5 % | 0.005900 | −89.2 % | −89.2 % |
| `claims_data_ok_995` | 0.001490 | 0.001430 | 0.000500 | −66.4 % | −65.0 % | 0.000490 | −65.0 % | −65.2 % |
| `filter_large_claims_full` | 0.041800 | 0.039400 | 0.008200 | −80.4 % | −79.2 % | 0.007800 | −78.6 % | −78.6 % |
| `filter_large_claims_minimal` | 0.018850 | 0.018400 | 0.000700 | −96.3 % | −96.2 % | 0.000650 | −96.3 % | −96.3 % |
| `attach_future_annuities_full` | 0.034500 | 0.035200 | 0.006700 | −80.6 % | −81.0 % | 0.006400 | −81.0 % | −80.7 % |
| `attach_future_annuities_minimal` | 0.023450 | 0.023800 | 0.001000 | −95.7 % | −95.8 % | 0.000950 | −95.6 % | −95.7 % |
| `generate_annuity_payments_active` | 0.002000 | 0.000450 | 0.000450 | −77.5 % | +0.0 % | 0.000400 | −79.5 % | +0.0 % |
| `generate_annuity_payments_pool_future` | 0.001450 | 0.000700 | 0.000700 | −51.7 % | +0.0 % | 0.000650 | −53.6 % | +0.0 % |
| `generate_annuity_probabilities` | 0.006000 | 0.001750 | 0.001800 | −70.0 % | +2.9 % | 0.001700 | −71.2 % | +0.0 % |
| `roll_out_annuity_random` | 0.000260 | 0.000280 | 0.000260 | +0.0 % | −7.1 % | 0.000260 | +8.3 % | +0.0 % |
| `roll_out_annuity_end` | 0.000020 | 0.000040 | 0.000040 | +100.0 % | +0.0 % | 0.000020 | +0.0 % | +0.0 % |
| `roll_out_active_annuities` | 0.001150 | 0.001150 | 0.001150 | +0.0 % | +0.0 % | 0.001150 | +0.0 % | +4.5 % |
| `generate_annuities_prediction` | 0.002100 | 0.000900 | 0.000900 | −57.1 % | +0.0 % | 0.000850 | −58.5 % | +0.0 % |
| `generate_xl_indices_per_claim` | 0.003300 | 0.002100 | 0.002200 | −33.3 % | +4.8 % | 0.002100 | −34.4 % | +0.0 % |
| `xl_cashflow_future` | 0.047000 | 0.052800 | 0.052800 | +12.3 % | +0.0 % | 0.049400 | +11.8 % | −0.8 % |
| `xl_cashflow_total` | 0.048800 | 0.053200 | 0.050400 | +3.3 % | −5.3 % | 0.048600 | +9.0 % | −2.0 % |

In der zweiten Tabelle sind die Funktionen außerhalb der Hauptsimulation zusammengefasst; `sicr_full_n1` ist die Nebenmessung aus Schritt 2. Mehrere unveränderte Helfer liegen gegenüber `45ac75f` erwartungsgemäß im Rauschen (0.0 % bzw. einzelne Ausreißer); gegenüber Legacy 1.1.1 sind die meisten dieser Helfer deutlich schneller (die Änderungen aus Issue #1 lagen bereits vor `45ac75f`). `xl_cashflow` ist gegenüber `45ac75f` praktisch unverändert (Median +0.0 % bei `future`, −5.3 % bei `total`; Minima 0.049800 s zu 0.049400 s bzw. 0.049600 s zu 0.048600 s). Gegenüber Legacy 1.1.1 ist `xl_cashflow` gemessen langsamer: `future` Median +12.3 % / Minimum +11.8 % (Minima 0.044200 s Legacy zu 0.049400 s Abschlussstand), `total` Median +3.3 % / Minimum +9.0 % (0.044600 s zu 0.048600 s). Da Median und Minimum in dieselbe Richtung zeigen, wird diese Abweichung als gemessen berichtet und nicht als Rauschen; sie tritt bereits am Ausgangsstand `45ac75f` auf (`future` Median +12.3 % / Minimum +12.7 % gegenüber Legacy, `total` +9.0 % / +11.2 %) und stammt daher nicht aus den Schritten 1–4.

## PR-übergreifende Übersicht (PR #11 – #14)

Die folgenden Werte stammen aus den versionierten Einzelmessungen der
jeweiligen PRs unter `benchmarks/issue-10/step-1/` bis
`benchmarks/issue-10/step-4/`. Jede Stufe vergleicht gegen den damaligen
`main`-Stand (also kumulativ mit den vorherigen Schritten); die
Prozentangaben dürfen daher nicht addiert werden. Der Gesamtgewinn steht
ausschließlich in der Abschlussmessung oben.

| PR / Schritt | Baseline → After | Hauptszenario | Änderung Median | Änderung Minimum | Nachweis |
|---|---|---|---:|---:|---|
| PR #11 / Schritt 1 | `45ac75f` → `5e54679` | `claims_data_ok()` 49 000 Zeilen | −87,7 % | −87,7 % | `benchmarks/issue-10/step-1/` |
| PR #11 / Schritt 1 | `45ac75f` → `5e54679` | `pools2matrix()` voll | −34,6 % | −35,2 % | `benchmarks/issue-10/step-1/` |
| PR #11 / Schritt 1 | `45ac75f` → `5e54679` | `prepare_data()` voll | −19,9 % | −20,4 % | `benchmarks/issue-10/step-1/` |
| PR #12 / Schritt 2 | `21e34bb` → `617f514` | `sicr full n=5` | −5,4 % | −8,0 % | `benchmarks/issue-10/step-2/` |
| PR #12 / Schritt 2 | `21e34bb` → `617f514` | `sicr minimal n=1` | −54,7 % | −54,2 % | `benchmarks/issue-10/step-2/` |
| PR #12 / Schritt 2 | `21e34bb` → `617f514` | `sicr noann n=5` | −17,6 % | −18,3 % | `benchmarks/issue-10/step-2/` |
| PR #12 / Schritt 2 | `21e34bb` → `617f514` | `sicr full n=1 detailed` | −14,3 % | −15,3 % | `benchmarks/issue-10/step-2/` |
| PR #13 / Schritt 3 | `6810d19` → `302ef32` | `sicr_series full n=5` | −50,2 % | −50,3 % | `benchmarks/issue-10/step-3/` |
| PR #13 / Schritt 3 | `6810d19` → `302ef32` | `sicr_series minimal n=5` | −24,2 % | −27,5 % | `benchmarks/issue-10/step-3/` |
| PR #14 / Schritt 4 | `e579544` → `21a071f` | `prepare_data()` voll | −37,2 % | −39,2 % | `benchmarks/issue-10/step-4/` |
| PR #14 / Schritt 4 | `e579544` → `21a071f` | `prepare_data()` minimal | −67,7 % | −69,4 % | `benchmarks/issue-10/step-4/` |
| PR #14 / Schritt 4 | `e579544` → `21a071f` | `filter_large_claims()` voll | −85,0 % | −84,8 % | `benchmarks/issue-10/step-4/` |
| PR #14 / Schritt 4 | `e579544` → `21a071f` | `attach_future_annuities()` voll | −81,1 % | −80,7 % | `benchmarks/issue-10/step-4/` |

Die Shared-Box-Streuung ist in den Rohdaten der jeweiligen `step-*/`
Verzeichnisse sichtbar (Ausreißer einzelner Runden); wo Median und Minimum
in dieselbe Richtung zeigen, wird der Gewinn als belastbar berichtet, sonst
ausdrücklich nicht. Detailspalten-Pfade in Schritt 3 bleiben unverändert
(`detailed_export = TRUE`); `sicr full n=1` und `sicr_series full n=5`
lagen in Schritt 2 im Rauschen und werden dort nicht als Gewinn beansprucht.

## Bitgleicher Legacy- und Baseline-Vergleich (`compare.R`)

`compare.R` führt 82 Szenarien deterministisch aus und schreibt je Szenario
Golden-Hashes (`serialize(..., version = 2L)`, MD5) für:

- das vollständige Ergebnis (Werte, Attribute, Dimnames, Klassen),
- `.Random.seed` nach dem Aufruf (RNG-Ziehungsstrom),
- die Konsolenausgabe,
- Warnungen (Anzahl, Texte, Klassen, `conditionCall`) und
- Fehler (Hash, Text, `conditionCall`, Klasse).

Die Szenarien umfassen alle oben genannten Funktionen, `sicr()` mit
`full`/`minimal`/`noann` × `n = 1/5` × `detailed_export = TRUE/FALSE` ×
Seeds 12345/42 sowie `sicr_series()` mit Default-, Detail-, Nicht-Detail-,
leeren und doppelten `columns`, `drop_ibnr_claims`, Warnungsfällen
(`pools`-Attribut, `>5` Annuitäten, Geburtsjahr-Warnung, ungültiges
`xl_cashflow`-`output`) und Fehlerfällen (ungültige Spalten, fehlende
Indizes, fehlende Reinsurance-Zeile).

**Ergebnis (`compare-summary.txt`, Rohdaten `compare-*.tsv`):**

- `compare-baseline.tsv` gegen `compare-final.tsv`: **IDENTISCH** in allen
  82 Szenarien und allen Spalten (0 Unterschiede).
- `compare-legacy.tsv` gegen `compare-final.tsv`: **82/82 identisch** in
  Ergebnis-, `.Random.seed`-, Ausgabe-, Warnungs-Text/Klassen/Anzahl- und
  Fehlerfeldern. Zwei Abweichungen gibt es ausschließlich im
  `warning_call_hash` zweier interner Warnungen:
  `generate_annuity_probabilities()` (Geburtsjahr-Warnung: Legacy-Warnung
  entsteht in einer internen Closure, heute direkt in der Funktion) und
  `xl_cashflow()` bei ungültigem `output` (Legacy warnt in `xl_cashflow`,
  heute im internen `.xl_cashflow_reference`). `warning_text_hash`
  (enthält Warnungstext und Klassen), `warning_count`, `warning_messages`
  und alle übrigen Felder sind identisch; die Warnungstexte, Klassen und Anzahl sind also
  bitgleich, nur der aufgezeichnete Aufrufkontext (`conditionCall`) der
  beiden internen Warnungen spiegelt die Refaktorierung wider. Die Tests für die
  `sicr()`/`sicr_series()`-Setup-Warnungen und -Fehler prüfen den
  `conditionCall` weiterhin explizit und sind grün.

Die volle `tests/testthat`-Suite läuft auf dem Abschlussstand mit
`[ FAIL 0 | WARN 0 | SKIP 0 | PASS 602 ]` (R 4.3.3, 22,5 s).

## Verbleibende Hotspots / nächste Schritte

Die Abschlussmessung und die Profilierung (`profile-after.txt`) zeigen folgende verbleibende Punkte. Sie wurden in Schritt 5 bewusst nicht als Codeänderung versteckt, sondern als mögliche Folge-Issues dokumentiert:

1. **Datenvorbereitung (`prepare_data()` voll, Median 0.104000 s).** Die im Issue als Folgekandidaten genannten Helfer dominieren weiterhin (fünf Zeitblöcke, finale Bibliothek, `profile-after.txt`): `add_indexed_columns()` 0.030280 s, `reduce_data()` 0.025880 s, `add_missing_years()` 0.017500 s und `add_columns()` 0.016560 s; hinzu kommen `claims_data_ok()` 0.006100 s, `filter_large_claims()` 0.008200 s und `attach_future_annuities()` 0.006700 s. Ein exakter Basis-R-Schnellpfad für die vier noch dplyr-/Basis-R-lastigen Helfer ist ein sinnvoller Folge-Issue-Schritt.
2. **`sicr full n=5` (Median 0.223000 s).** Das Profil (5 Aufrufe) zeigt `.sicr_simulate()` mit 82.5 % Gesamtzeit (davon 18.3 % self); darin entfallen 32.1 % Gesamtzeit auf `.xl_cashflow_internal()`, 13.1 % auf `inc2cum()` und 13.1 % auf `sample_next_year()`. Die in Issue #10 bereits geprüfte Optimierung von `.xl_cashflow_internal()` (Indexprüfungen cachen plus `rowSums`/`colSums`-Scan) lag in den damaligen gepaarten Messungen zwischen −2.1 % und +2.4 % und wurde nicht aufgenommen; `inc2cum()` hat keine bitgleiche Alternative (Long-double-`cumsum`). Ein neuer Anlauf lohnt nur mit einer exakten Variante, die in mehreren gepaarten Läufen robust ≥ 1 % bringt.
3. **`sicr minimal n=1` (Median 0.026300 s).** Rund 22–24 % der Profilzeit entfallen auf `pools2matrix()` bzw. die Allokation der vorallokierten Sample-Matrix (`matrix` 24.7 % self). Die Schritt-1-Optimierung hat `pools2matrix()` voll bereits von 0.011700 s auf 0.005750 s (Median) gesenkt; eine weitere Reduktion wäre wegen der bitgleichen Matrixstruktur ein eigener Folgeschritt.
4. **XL-Einzelpfad:** `xl_cashflow()` mit nur einer aktiven Zeile nutzt absichtlich den exakten Referenzpfad (Profil: `.xl_cashflow_reference` 70 % bei synthetischen Einzelzeilen). Das ist der konservative Fallback und kein Regressionsbefund; die Standardmessung `xl_cashflow_future` liegt gegenüber `45ac75f` bei +0.0 % im Median.

## Reproduktion

```sh
# Quellen und Bibliotheken bauen (aus dem Repo-Wurzelverzeichnis)
mkdir -p /tmp/opencode/aktuar3-issue10-s5-legacy-src \
         /tmp/opencode/aktuar3-issue10-s5-legacy-lib \
         /tmp/opencode/aktuar3-issue10-s5-base-src \
         /tmp/opencode/aktuar3-issue10-s5-base-lib \
         /tmp/opencode/aktuar3-issue10-s5-final-src \
         /tmp/opencode/aktuar3-issue10-s5-final-lib
git clone --bare https://github.com/dskowasch/sicr.git /tmp/opencode/sicr-upstream.git
git --git-dir=/tmp/opencode/sicr-upstream.git archive c0ad2ade80dad83b1d6faec1bd4e34bd20233c92 | \
  tar -x -C /tmp/opencode/aktuar3-issue10-s5-legacy-src
git archive 45ac75f790ab8805edd55f63645898b24ed41179 | \
  tar -x -C /tmp/opencode/aktuar3-issue10-s5-base-src
git archive d71de5a04d127132b3790b6e3a36f3c8f945a9e6 | \
  tar -x -C /tmp/opencode/aktuar3-issue10-s5-final-src
R_LIBS_USER=/tmp/opencode/Rlib R CMD INSTALL --library=/tmp/opencode/aktuar3-issue10-s5-legacy-lib \
  /tmp/opencode/aktuar3-issue10-s5-legacy-src
R_LIBS_USER=/tmp/opencode/Rlib R CMD INSTALL --library=/tmp/opencode/aktuar3-issue10-s5-base-lib \
  /tmp/opencode/aktuar3-issue10-s5-base-src
R_LIBS_USER=/tmp/opencode/Rlib R CMD INSTALL --library=/tmp/opencode/aktuar3-issue10-s5-final-lib \
  /tmp/opencode/aktuar3-issue10-s5-final-src

# Gepaarte Gesamtmessung (schreibt legacy.txt, baseline.txt, after.txt)
R_LIBS_USER=/tmp/opencode/Rlib \
  Rscript benchmarks/issue-10/final/measure.R \
    --legacy-lib=/tmp/opencode/aktuar3-issue10-s5-legacy-lib \
    --baseline-lib=/tmp/opencode/aktuar3-issue10-s5-base-lib \
    --after-lib=/tmp/opencode/aktuar3-issue10-s5-final-lib \
    --reps=9 --outdir=benchmarks/issue-10/final

# Bitgleiche Hashes und Vergleich
R_LIBS_USER=/tmp/opencode/Rlib Rscript benchmarks/issue-10/final/compare.R \
  --lib=/tmp/opencode/aktuar3-issue10-s5-legacy-lib \
  --out=benchmarks/issue-10/final/compare-legacy.tsv
R_LIBS_USER=/tmp/opencode/Rlib Rscript benchmarks/issue-10/final/compare.R \
  --lib=/tmp/opencode/aktuar3-issue10-s5-base-lib \
  --out=benchmarks/issue-10/final/compare-baseline.tsv
R_LIBS_USER=/tmp/opencode/Rlib Rscript benchmarks/issue-10/final/compare.R \
  --lib=/tmp/opencode/aktuar3-issue10-s5-final-lib \
  --out=benchmarks/issue-10/final/compare-final.tsv
R_LIBS_USER=/tmp/opencode/Rlib Rscript benchmarks/issue-10/final/compare.R \
  --reference=benchmarks/issue-10/final/compare-final.tsv \
  --candidate-legacy=benchmarks/issue-10/final/compare-legacy.tsv \
  --candidate-baseline=benchmarks/issue-10/final/compare-baseline.tsv \
  --out=benchmarks/issue-10/final/compare-summary.txt
```
