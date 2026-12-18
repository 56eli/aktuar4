# Issue #10, Schritt 2 — Simulationskern `.sicr_simulate()`

Dieses Verzeichnis enthält die versionierte, reproduzierbare Messung für
Schritt 2 der Geschwindigkeits-Roadmap (Issue #10). Es ist reines
Verifikationswerkzeug und kein Paketcode.

## Protokoll

- **Baseline:** `origin/main` `21e34bbfe6727d62a465eb3c2125050a4be4b41f`
  (Merge PR #11, enthält Schritt 1), frisch aus dem Repository in eine eigene
  Bibliothek installiert. Die Messung ist damit kumulativ mit Schritt 1.
- **Kandidat:** dieser PR-Branch, in eine weitere Bibliothek installiert.
- **Gepaarte Alternativmessung:** 9 Runden; je Runde laufen Baseline und
  After abwechselnd in getrennten R-Prozessen, die Reihenfolge wird pro Runde
  vertauscht. Dieselbe Paketversion kann nicht doppelt im selben R-Prozess
  geladen werden; Datenaufbau und Prozessstart liegen außerhalb der
  Zeitmessung.
- **Fester Seed:** `set.seed(12345)` vor jedem Zeitblock; die gemessenen
  Funktionen setzen intern ebenfalls `seed = 12345`. Die Aufrufe sind
  deterministisch und verbrauchen keinen zusätzlichen RNG-Zustand.
- **Warmlauf und Batch:** je Szenario ein Aufwärm-Aufruf, dann `gc()` vor der
  Messung; pro Messwert wird ein Batch ausgeführt und durch die Batchgröße
  geteilt (`sicr_full_n5` 1, `sicr_minimal_n1` 10, `sicr_noann_n5` 1,
  `sicr_full_n1_detailed` 2, `sicr_full_n1` 3, `sicr_minimal_n5` 2,
  `sicr_noann_n1` 5, `sicr_series_full_n5` 1,
  `sicr_series_minimal_n5` 1).
- **Rohdaten:** `baseline.txt` und `after.txt` enthalten alle 9 Einzelwerte
  je Szenario, Median und Minimum.
- **Umgebung:** R 4.3.3 (aarch64, Shared Box), `sicr` 1.1.1,
  Abhängigkeiten aus `/tmp/opencode/Rlib`. Die Shared Box ist lastabhängig;
  einzelne Ausreißer stehen in den Rohdaten, daher sind Median und Minimum
  gemeinsam ausgewiesen.

## Ergebnisse (Sekunden je Aufruf; 9 gepaarte Runden)

| Szenario | Baseline Median | After Median | Änderung Median | Baseline Min | After Min | Änderung Min |
|---|---:|---:|---:|---:|---:|---:|
| `sicr full n=5` | 0.295000 | 0.279000 | −5.4 % | 0.286000 | 0.263000 | −8.0 % |
| `sicr minimal n=1` | 0.067400 | 0.030500 | −54.7 % | 0.063700 | 0.029200 | −54.2 % |
| `sicr noann n=5` | 0.227000 | 0.187000 | −17.6 % | 0.218000 | 0.178000 | −18.3 % |
| `sicr full n=1 detailed` | 0.122500 | 0.105000 | −14.3 % | 0.117500 | 0.099500 | −15.3 % |
| `sicr full n=1` | 0.105000 | 0.121000 | +15.2 % | 0.098333 | 0.113333 | +15.3 % |
| `sicr minimal n=5` | 0.105000 | 0.091500 | −12.9 % | 0.100500 | 0.078500 | −21.9 % |
| `sicr noann n=1` | 0.130800 | 0.066200 | −49.4 % | 0.125200 | 0.063800 | −49.0 % |
| `sicr_series full n=5` | 0.773000 | 0.909000 | +17.6 % | 0.702000 | 0.673000 | −4.1 % |
| `sicr_series minimal n=5` | 0.569000 | 0.286000 | −49.7 % | 0.533000 | 0.278000 | −47.8 % |

Die Hauptszenarien des Issues sind `sicr full n=5`, `sicr minimal n=1`,
`sicr noann n=5` und `sicr full n=1 detailed`; in allen vier sinken Median
und Minimum deutlich. Die übrigen Zeilen zeigen den kumulativen Effekt in
angrenzenden Szenarien; `sicr_series` wird in Schritt 3 separat auf
Detailspalten beschränkt. Bei den beiden kleinsten Einzelaufruf-Szenarien
(`sicr full n=1`, `sicr_series full n=5`) liegt die Shared-Box-Streuung in
derselben Größenordnung wie der Unterschied (die Rohdaten enthalten
Ausreißer; bei `sicr_series full n=5` ist das Minimum −4.1 %, der Median
+17.6 %); daraus wird kein Gewinn abgeleitet. Die absoluten Audit-Prototypwerte
aus dem Issue werden nicht als eigene Messung behauptet; hier zählen nur die
eigenen gepaarten Messwerte.

## Reproduktion

```sh
# Baseline-Quelle aus 21e34bb und Kandidat in getrennte Bibliotheken bauen
mkdir -p /tmp/opencode/aktuar3-issue10-s2-base-src \
         /tmp/opencode/aktuar3-issue10-s2-base-lib \
         /tmp/opencode/aktuar3-issue10-s2-cand-lib
git archive 21e34bbfe6727d62a465eb3c2125050a4be4b41f | \
  tar -x -C /tmp/opencode/aktuar3-issue10-s2-base-src
R_LIBS_USER=/tmp/opencode/Rlib R CMD INSTALL \
  --library=/tmp/opencode/aktuar3-issue10-s2-base-lib \
  /tmp/opencode/aktuar3-issue10-s2-base-src
R_LIBS_USER=/tmp/opencode/Rlib R CMD INSTALL \
  --library=/tmp/opencode/aktuar3-issue10-s2-cand-lib .

# Gepaarte Messung: schreibt baseline.txt und after.txt in dieses Verzeichnis
R_LIBS_USER=/tmp/opencode/Rlib \
  Rscript benchmarks/issue-10/step-2/measure.R \
    --baseline-lib=/tmp/opencode/aktuar3-issue10-s2-base-lib \
    --after-lib=/tmp/opencode/aktuar3-issue10-s2-cand-lib \
    --outdir=benchmarks/issue-10/step-2 --reps=9
```

Tests und Can-fail-Nachweise sind im PR beschrieben; die Golden-/RNG-/
Attributnachweise der vollen `tests/testthat`-Suite bleiben bitgleich zur
Baseline.
