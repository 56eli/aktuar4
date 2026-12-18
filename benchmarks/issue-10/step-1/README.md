# Issue #10, Schritt 1 — Datenpfad-Basis (`claims_data_ok()`, `pools2matrix()`)

Dieses Verzeichnis enthält die versionierte, reproduzierbare Messung für
Schritt 1 der Geschwindigkeits-Roadmap (Issue #10). Es ist reines
Verifikationswerkzeug und kein Paketcode.

## Protokoll

- **Baseline:** `origin/main` `45ac75f790ab8805edd55f63645898b24ed41179`
  (Merge PR #9), frisch aus dem Repository in eine eigene Bibliothek
  installiert.
- **Kandidat:** dieser PR-Branch, in eine weitere Bibliothek installiert.
- **Gepaarte Alternativmessung:** 9 Runden; je Runde laufen Baseline und
  After abwechselnd in getrennten R-Prozessen, die Reihenfolge wird pro Runde
  vertauscht. Dieselbe Paketversion kann nicht doppelt im selben R-Prozess
  geladen werden; Start und Datenaufbau liegen außerhalb der Zeitmessung.
- **Fester Seed:** `set.seed(12345)` vor jedem Zeitblock. Die gemessenen
  Funktionen sind deterministisch und verbrauchen keinen RNG.
- **Warmlauf und Batch:** je Szenario ein Aufwärm-Aufruf vor der Messung; pro
  Messwert wird ein Batch ausgeführt und durch die Batchgröße geteilt
  (`claims_data_ok` 49 000 Zeilen: 10, `claims_data_ok` 995 Zeilen: 100,
  `pools2matrix` voll/minimal: je 20, `prepare_data` voll: 1,
  `prepare_data` minimal: 10).
- **Rohdaten:** `baseline.txt` und `after.txt` enthalten alle 9 Einzelwerte
  je Szenario, Median und Minimum.
- **Umgebung:** R 4.3.3 (aarch64, Shared Box), `sicr` 1.1.1,
  Abhängigkeiten aus `/tmp/opencode/Rlib`. Die Shared Box ist lastabhängig;
  einzelne Ausreißer stehen in den Rohdaten, daher sind Median und Minimum
  gemeinsam ausgewiesen.

## Ergebnisse (Sekunden je Aufruf; 9 gepaarte Runden)

| Szenario | Baseline Median | After Median | Änderung Median | Baseline Min | After Min | Änderung Min |
|---|---:|---:|---:|---:|---:|---:|
| `claims_data_ok()` 49 000 Zeilen | 0.056000 | 0.006900 | −87.7 % | 0.054600 | 0.006700 | −87.7 % |
| `claims_data_ok()` 995 Zeilen | 0.001390 | 0.000490 | −64.7 % | 0.001370 | 0.000480 | −65.0 % |
| `pools2matrix()` voll | 0.013600 | 0.008900 | −34.6 % | 0.013350 | 0.008650 | −35.2 % |
| `pools2matrix()` minimal | 0.008350 | 0.001700 | −79.6 % | 0.008250 | 0.001650 | −80.0 % |
| `prepare_data()` voll | 0.221000 | 0.177000 | −19.9 % | 0.211000 | 0.168000 | −20.4 % |
| `prepare_data()` minimal | 0.059900 | 0.058600 | −2.2 % | 0.056900 | 0.056500 | −0.7 % |

Der Gewinn bei `claims_data_ok()` stammt aus dem exakten Schlüssel-Schnellpfad
für den Standardfall; `pools2matrix()` profitiert vom spaltenweisen
Blockaufbau in die vorallokierte Matrix statt wiederholter
`as.matrix.data.frame()`-Aufrufe. `prepare_data()` voll enthält den
Validierungsgewinn; im minimalen Beispiel ist der Anteil von
`claims_data_ok()` klein, der Unterschied liegt dort im Rauschen (die
Minima unterscheiden sich um 0.0004 s). Die absoluten Audit-Prototypwerte
aus dem Issue werden nicht behauptet; hier zählen nur die eigenen gepaarten
Messwerte.

## Reproduktion

```sh
# Baseline-Quelle aus 45ac75f und Kandidat in getrennte Bibliotheken bauen
mkdir -p /tmp/opencode/aktuar3-issue10-s1-base-src \
         /tmp/opencode/aktuar3-issue10-s1-base-lib \
         /tmp/opencode/aktuar3-issue10-s1-cand-lib
git archive 45ac75f790ab8805edd55f63645898b24ed41179 | \
  tar -x -C /tmp/opencode/aktuar3-issue10-s1-base-src
R_LIBS_USER=/tmp/opencode/Rlib R CMD INSTALL \
  --library=/tmp/opencode/aktuar3-issue10-s1-base-lib \
  /tmp/opencode/aktuar3-issue10-s1-base-src
R_LIBS_USER=/tmp/opencode/Rlib R CMD INSTALL \
  --library=/tmp/opencode/aktuar3-issue10-s1-cand-lib .

# Gepaarte Messung: schreibt baseline.txt und after.txt in dieses Verzeichnis
R_LIBS_USER=/tmp/opencode/Rlib \
  Rscript benchmarks/issue-10/step-1/measure.R \
    --baseline-lib=/tmp/opencode/aktuar3-issue10-s1-base-lib \
    --after-lib=/tmp/opencode/aktuar3-issue10-s1-cand-lib \
    --outdir=benchmarks/issue-10/step-1 --reps=9
```

Tests und Can-fail-Nachweise sind im PR beschrieben; die
Golden-/RNG-/Attributnachweise der vollen `tests/testthat`-Suite bleiben
bitgleich zur Baseline.
