# Issue #10, Schritt 4 — Basis-R-Schnellpfade für `filter_large_claims()` und `attach_future_annuities()`

Dieses Verzeichnis enthält die versionierte, reproduzierbare Messung für
Schritt 4 der Geschwindigkeits-Roadmap (Issue #10). Es ist reines
Verifikationswerkzeug und kein Paketcode.

## Protokoll

- **Baseline:** `origin/main` `e57954415b2d4748c45d5d2040d9d5f5e67cb173`
  (Merge PR #13, enthält die Schritte 1–3), frisch aus dem Repository in
  eine eigene Bibliothek installiert. Die Messung weist damit den isolierten
  Effekt von Schritt 4 aus; der Kandidat ändert nur `R/data_functions.R`
  (`filter_large_claims()` und `attach_future_annuities()`), Tests und diesen
  Benchmark.
- **Kandidat:** dieser PR-Branch, in eine weitere Bibliothek installiert.
- **Gepaarte Alternativmessung:** 9 Runden; je Runde laufen Baseline und
  After je Szenario abwechselnd in getrennten R-Prozessen, die Reihenfolge
  wird pro Runde und Szenario vertauscht. Jedes Szenario startet einen
  eigenen Prozess, damit Heap-/GC-Zustand vorheriger Szenarien die Messung
  nicht verzerrt; Datenaufbau und Prozessstart liegen außerhalb der
  Zeitmessung.
- **Fester Seed:** `set.seed(12345)` vor jedem Zeitblock. Die gemessenen
  Funktionen sind deterministisch und verbrauchen keinen RNG.
- **Warmlauf und Batch:** je Szenario ein Aufwärm-Aufruf, dann `gc()` vor der
  Messung; pro Messwert wird ein Batch ausgeführt und durch die Batchgröße
  geteilt (`prepare_data_full` 1, `prepare_data_minimal` 10,
  `filter_large_claims_full` 5, `filter_large_claims_minimal` 20,
  `attach_future_annuities_full` 10, `attach_future_annuities_minimal` 20).
- **Szenarien:**
  - `prepare_data_full`: vollständiges Beispiel (`claims_data_xmpl`,
    `pool_of_annuities_xmpl`).
  - `prepare_data_minimal`: Minimalbeispiel (`minimal_claims_data_xmpl`,
    `minimal_pool_of_annuities_xmpl`).
  - `filter_large_claims_full` / `_minimal`: `filter_large_claims()` isoliert
    auf dem jeweils bis `add_indexed_columns()` vorbereiteten Datensatz.
  - `attach_future_annuities_full` / `_minimal`: `attach_future_annuities()`
    isoliert auf dem bis `add_classes()` vorbereiteten Datensatz.
  - `generate_pools()` wird hier nicht separat gemessen, da es die beiden in
    Schritt 4 geänderten Funktionen nicht aufruft und unverändert bleibt; der
    Durchgriff von `prepare_data()` wird über die `prepare_data_*`-Szenarien
    erfasst.
- **Rohdaten:** `baseline.txt` und `after.txt` enthalten alle 9 Einzelwerte
  je Szenario, Median und Minimum.
- **Umgebung:** R 4.3.3 (aarch64, Shared Box), `sicr` 1.1.1,
  Abhängigkeiten aus `/tmp/opencode/Rlib`. Die Shared Box ist lastabhängig;
  einzelne Ausreißer stehen in den Rohdaten (z. B. `prepare_data_full`
  Baseline 0.210 s, After 0.196 s), daher sind Median und Minimum
  gemeinsam ausgewiesen.

## Ergebnisse (Sekunden je Aufruf; 9 gepaarte Runden)

| Szenario | Baseline Median | After Median | Änderung Median | Baseline Min | After Min | Änderung Min |
|---|---:|---:|---:|---:|---:|---:|
| `prepare_data()` voll | 0.183000 | 0.115000 | −37.2 % | 0.176000 | 0.107000 | −39.2 % |
| `prepare_data()` minimal | 0.060600 | 0.019600 | −67.7 % | 0.059400 | 0.018200 | −69.4 % |
| `filter_large_claims()` voll | 0.060200 | 0.009000 | −85.0 % | 0.058000 | 0.008800 | −84.8 % |
| `filter_large_claims()` minimal | 0.019450 | 0.000750 | −96.1 % | 0.017950 | 0.000650 | −96.4 % |
| `attach_future_annuities()` voll | 0.041300 | 0.007800 | −81.1 % | 0.037300 | 0.007200 | −80.7 % |
| `attach_future_annuities()` minimal | 0.025350 | 0.001000 | −96.1 % | 0.022600 | 0.000900 | −96.0 % |

Das Hauptszenario `prepare_data()` voll sinkt in Median und Minimum um
37.2 % bzw. 39.2 %; im Minimalbeispiel sind es 67.7 % bzw. 69.4 %. Das
übertrifft das Ziel eines messbaren `prepare_data()`-Gewinns deutlich, weil
die beiden isolierten Hotspots `filter_large_claims()` und
`attach_future_annuities()` im Standardfall fast vollständig entfallen
(Median −85 % / −96 % bzw. −81 % / −96 %). Die absoluten Audit-Prototypwerte
aus dem Issue werden nicht als eigene Messung beansprucht; hier zählen nur
die eigenen gepaarten Messwerte.

## Reproduktion

```sh
# Baseline-Quelle aus e579544 und Kandidat in getrennte Bibliotheken bauen
mkdir -p /tmp/opencode/aktuar3-issue10-s4-base-src \
         /tmp/opencode/aktuar3-issue10-s4-base-lib \
         /tmp/opencode/aktuar3-issue10-s4-cand-lib
git archive e57954415b2d4748c45d5d2040d9d5f5e67cb173 | \
  tar -x -C /tmp/opencode/aktuar3-issue10-s4-base-src
R_LIBS_USER=/tmp/opencode/Rlib R CMD INSTALL \
  --library=/tmp/opencode/aktuar3-issue10-s4-base-lib \
  /tmp/opencode/aktuar3-issue10-s4-base-src
R_LIBS_USER=/tmp/opencode/Rlib R CMD INSTALL \
  --library=/tmp/opencode/aktuar3-issue10-s4-cand-lib .

# Gepaarte Messung: schreibt baseline.txt und after.txt in dieses Verzeichnis
R_LIBS_USER=/tmp/opencode/Rlib \
  Rscript benchmarks/issue-10/step-4/measure.R \
    --baseline-lib=/tmp/opencode/aktuar3-issue10-s4-base-lib \
    --after-lib=/tmp/opencode/aktuar3-issue10-s4-cand-lib \
    --outdir=benchmarks/issue-10/step-4 --reps=9
```

Tests und Can-fail-Nachweise sind im PR beschrieben; die
Golden-/Attribut-/Typnachweise der vollen `tests/testthat`-Suite bleiben
bitgleich zur Baseline.
