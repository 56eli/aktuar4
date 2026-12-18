# Issue #10, Schritt 3 — `sicr_series()` nur bei Bedarf `detailed_export = TRUE`

Dieses Verzeichnis enthält die versionierte, reproduzierbare Messung für
Schritt 3 der Geschwindigkeits-Roadmap (Issue #10). Es ist reines
Verifikationswerkzeug und kein Paketcode.

## Protokoll

- **Baseline:** `origin/main` `6810d1906daba205aa2aa7d93e8d8b09d7493365`
  (Merge PR #12, enthält die Schritte 1 und 2), frisch aus dem Repository in
  eine eigene Bibliothek installiert. Die Messung weist damit den isolierten
  Effekt von Schritt 3 aus; der Kandidat ändert nur `R/plots.R`
  (`detailed_export`-Wahl in `sicr_series()`), Tests und diesen Benchmark.
- **Kandidat:** dieser PR-Branch, in eine weitere Bibliothek installiert.
- **Gepaarte Alternativmessung:** 9 Runden; je Runde laufen Baseline und
  After je Szenario abwechselnd in getrennten R-Prozessen, die Reihenfolge
  wird pro Runde und Szenario vertauscht. Jedes Szenario startet einen
  eigenen Prozess, damit Heap-/GC-Zustand vorheriger Szenarien die Messung
  nicht verzerrt; Datenaufbau und Prozessstart liegen außerhalb der
  Zeitmessung.
- **Fester Seed:** `set.seed(12345)` vor jedem Zeitblock; die gemessenen
  Funktionen setzen intern ebenfalls `seed = 12345`.
- **Warmlauf:** je Szenario ein Aufwärm-Aufruf, dann `gc()` vor der Messung;
  Batchgröße 1 je Szenario.
- **Szenarien:**
  - `sicr_series_full_n5`: vollständiges Beispiel (`full`), `n = 5`,
    Default-Spalten (`Claim_payments`).
  - `sicr_series_minimal_n5`: Minimalbeispiel (`minimal`), `n = 5`,
    Default-Spalten.
  - `sicr_series_full_n5_detail`: `full`, `n = 5`, `columns =
    c("Claim_payments", "Reserve_class", "Dev_year",
    "Future_annuities_index1", ..., "Future_annuities_index5",
    "Random_sampling_index")`.
  - `sicr_series_minimal_n5_detail`: `minimal`, `n = 5`, `columns =
    c("Claim_payments", "Reserve_class", "Dev_year",
    "Random_sampling_index")`.
  - `sicr_series_full_n5_non_detail`: `full`, `n = 5`, mehrere
    Nicht-Detailspalten (`Gross_sum`, `Reinsurance_sum`, `Claim_payments`,
    `Reinsurance_xl`, `Reinsurance_quota_share`).
- **Rohdaten:** `baseline.txt` und `after.txt` enthalten alle 9 Einzelwerte
  je Szenario, Median und Minimum.
- **Umgebung:** R 4.3.3 (aarch64, Shared Box), `sicr` 1.1.1,
  Abhängigkeiten aus `/tmp/opencode/Rlib`. Die Shared Box ist lastabhängig;
  einzelne Ausreißer stehen in den Rohdaten, daher sind Median und Minimum
  gemeinsam ausgewiesen.

## Ergebnisse (Sekunden je Aufruf; 9 gepaarte Runden)

| Szenario | Baseline Median | After Median | Änderung Median | Baseline Min | After Min | Änderung Min |
|---|---:|---:|---:|---:|---:|---:|
| `sicr_series full n=5` | 0.741000 | 0.369000 | −50.2 % | 0.723000 | 0.359000 | −50.3 % |
| `sicr_series minimal n=5` | 0.207000 | 0.157000 | −24.2 % | 0.204000 | 0.148000 | −27.5 % |
| `sicr_series full n=5 detail` | 0.684000 | 0.687000 | +0.4 % | 0.673000 | 0.669000 | −0.6 % |
| `sicr_series minimal n=5 detail` | 0.257000 | 0.262000 | +1.9 % | 0.250000 | 0.250000 | +0.0 % |
| `sicr_series full n=5 non-detail` | 0.799000 | 0.435000 | −45.6 % | 0.767000 | 0.422000 | −45.0 % |

Die beiden Hauptszenarien `sicr_series full n=5` und `sicr_series minimal n=5`
sinken in Median und Minimum deutlich; der Pfad mit mehreren
Nicht-Detailspalten zeigt denselben Effekt. Bei den beiden Detailspalten-
Szenarien bleibt `detailed_export = TRUE`; die Unterschiede liegen in der
Shared-Box-Streuung (Median +0.4 % bzw. +1.9 %, Minimum −0.6 % bzw. 0.0 %),
daraus wird kein Gewinn oder Verlust abgeleitet. Die absoluten
Audit-Prototypwerte aus dem Issue werden nicht als eigene Messung behauptet;
hier zählen nur die eigenen gepaarten Messwerte.

## Reproduktion

```sh
# Baseline-Quelle aus 6810d19 und Kandidat in getrennte Bibliotheken bauen
mkdir -p /tmp/opencode/aktuar3-issue10-s3-base-src \
         /tmp/opencode/aktuar3-issue10-s3-base-lib \
         /tmp/opencode/aktuar3-issue10-s3-cand-lib
git archive 6810d1906daba205aa2aa7d93e8d8b09d7493365 | \
  tar -x -C /tmp/opencode/aktuar3-issue10-s3-base-src
R_LIBS_USER=/tmp/opencode/Rlib R CMD INSTALL \
  --library=/tmp/opencode/aktuar3-issue10-s3-base-lib \
  /tmp/opencode/aktuar3-issue10-s3-base-src
R_LIBS_USER=/tmp/opencode/Rlib R CMD INSTALL \
  --library=/tmp/opencode/aktuar3-issue10-s3-cand-lib .

# Gepaarte Messung: schreibt baseline.txt und after.txt in dieses Verzeichnis
R_LIBS_USER=/tmp/opencode/Rlib \
  Rscript benchmarks/issue-10/step-3/measure.R \
    --baseline-lib=/tmp/opencode/aktuar3-issue10-s3-base-lib \
    --after-lib=/tmp/opencode/aktuar3-issue10-s3-cand-lib \
    --outdir=benchmarks/issue-10/step-3 --reps=9
```
