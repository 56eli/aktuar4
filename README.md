# aktuar4: sicr mit C++-Simulationskern

aktuar4 baut auf [aktuar3](https://github.com/56eli/aktuar3) auf (optimiertes R, bitgleich zu sicr 1.1.1) und
schreibt die Simulationsschleife von `sicr()` in C++ neu. Arbeitsauftrag:
[aktuar3#16](https://github.com/56eli/aktuar3/issues/16). Der C++-Kern nutzt den Zufallszahlengenerator von R:
gleicher Seed, gleiche simulierte Schadenverläufe; Ergebnisse weichen nur in der Rundung ab (Toleranz statt
Bitgleichheit).

Der C++-Kern ist Standard. `options(sicr.engine = "r")` schaltet auf die unveränderte R-Rechnung von aktuar3
zurück. Fälle, die der Kern nicht abdeckt (`detailed_export = TRUE` oder ungewöhnliche Eingaben), rechnet sicr
automatisch in R.

## Installation

Das Paket heißt `sicrcpp`, damit es neben dem originalen `sicr` installiert sein kann; die Funktionen heißen
gleich (`sicr()`, `add_sicr_worksheet()` …). Windows mit R 4.5 oder 4.6 bekommt ein fertiges Binärpaket ohne
Rtools, andere Systeme bauen aus dem Quellpaket und brauchen einen C++-Compiler:

```r
install.packages("sicrcpp", repos = c("https://56eli.github.io/aktuar4", getOption("repos")))
library(sicrcpp)
```

## Messung: Legacy sicr, aktuar3 und aktuar4 im Vergleich

Gerechnet wurde `sicr()` mit dem vollen Beispieldatensatz des Pakets: bekannte Großschäden, aktive und künftige
Renten, IBNR, XL- und Quotenrückversicherung, Seed 12345. Gemessen am 18.12.2026 (UTC) auf br1 (2 Kerne ARM Neoverse-N1,
R 4.3.3), jeder Lauf einzeln auf einem Kern.

| Simulationen | Legacy sicr 1.1.1 | aktuar3 (optimiertes R) | aktuar4 (C++) |
|---:|---:|---:|---:|
| 1.000 | 2 Min. 53 s | 53 s | 4,2 s |
| 10.000 | 28 Min. 30 s | 8 Min. 5 s | 38 s |
| je Simulation (bei 10.000) | 171 ms | 48 ms | 3,8 ms |

aktuar4 ist damit etwa **45-mal schneller als Legacy sicr** und etwa **13-mal schneller als aktuar3**.

**Ergebnisse:** Alle drei Varianten liefern bei gleichem Seed dieselben Werte:

| | 1.000 Simulationen | 10.000 Simulationen |
|---|---:|---:|
| Brutto-Best-Estimate | 124.307.245,65 € | 124.430.536,13 € |
| Rückversicherung (Best Estimate) | 47.391.505,07 € | 47.397.332,16 € |
| Standardfehler brutto / XL | 0,20 % / 0,80 % | 0,06 % / 0,26 % |

- **Legacy und aktuar3** sind bitgleich.
- **aktuar4** weicht davon in keiner Summe um einen Cent ab. Die größte Abweichung in einer einzelnen Zelle der
  Ausgabe beträgt 6·10⁻¹⁶ des größten Werts, also reine Rundung.
- **Größenordnung der Rundung:** Der Unterschied zwischen 1.000 und 10.000 Simulationen (0,1 % brutto) ist
  Zufallsschwankung der Simulation. Er ist um viele Größenordnungen größer als die Rundung des C++-Kerns.

**Warum der C++-Kern gleich rechnet:** Er zieht die Zufallszahlen aus dem Generator von R, in derselben
Reihenfolge wie die R-Rechnung. Der Zustand `.Random.seed` nach dem Lauf ist bei beiden gleich; die Tests prüfen das.

**Abweichung durch Rundung:** Ergebnisse dürfen von der R-Rechnung abweichen, solange es nur Rundung ist.

- **Schwelle:** Der Eigentümer hält eine Abweichung von 1 € je 10.000 € für akzeptabel (relativ 10⁻⁴).
- **Tests:** Sie verlangen eine viel engere Toleranz von 10⁻¹². Das ist keine fachliche Anforderung. So fallen
  echte Fehler auf, etwa eine falsche Formel oder eine verschobene Zufallszahl.

**Einordnung der Messung:**
- Die Zeiten enthalten die Datenaufbereitung in `sicr()` und die Ausgabe der Zusammenfassung.
- Bei kleinen Läufen überwiegt dieser feste Anteil: Bei 20 Simulationen braucht aktuar4 16 ms je Simulation.

Skripte und Rohdaten liegen in [`benchmarks/aktuar4/`](benchmarks/aktuar4/):
- `run.R`: ein Lauf.
- `plan.sh`: alle sechs Läufe.
- `compare.R`: der Vergleich der Ausgaben.
- `out/`: Zeiten, Zusammenfassungen und Vergleich.

Mikrovergleich je Baustein: `Rscript bench/engine.R 100`.


# sicr

sicr is an R package to implement the stochastic individual claims reserving which was first published by Dirk 
Skowasch and Torsten Grabarz (see 08.03.2022 on <https://www.qx-club.de/ARCHIV/>). 
It is based on the paper of 
[Murphy & McLennan](<https://www.casact.org/sites/default/files/database/forum_06fforum_209.pdf>) but extends it in 
some areas for better applicability under Solvency II. 

## Installation

This version is the package `sicrcpp` (see „Installation“ above); the original `sicr` is at
[dskowasch/sicr](https://github.com/dskowasch/sicr).

```s
install.packages("sicrcpp", repos = c("https://56eli.github.io/aktuar4", getOption("repos")))
```

## Get started

The sicr package [vignette](https://dskowasch.github.io/sicr/articles/sicr.html) describes the usage in
detail with a complete example.

## Geschwindigkeitsgewinne (Issue #10, Abschluss)

Die Geschwindigkeitsarbeiten aus Issue #10 wurden in den PRs #11–#14 (Schritte 1–4) umgesetzt und in
Schritt 5 mit einer reproduzierbaren Gesamtmessung abgeschlossen. Die Messung und die bitgleichen
Golden-/RNG-/Attributnachweise gegen Legacy `sicr` 1.1.1 und den Ausgangsstand `45ac75f` stehen unter
[`benchmarks/issue-10/final/`](benchmarks/issue-10/final/README.md); die Einzelmessungen der Schritte
1–4 unter `benchmarks/issue-10/step-1/` bis `benchmarks/issue-10/step-4/`.

Kurzfassung der Änderungen:

- **PR #11 (Schritt 1):** Schnellpfad für die Schlüsselprüfung in `claims_data_ok()` und Blockaufbau in
  `pools2matrix()`.
- **PR #12 (Schritt 2):** schmale Akkumulatoren und schlankerer Ausgabezusammenbau in `.sicr_simulate()`.
- **PR #13 (Schritt 3):** `sicr_series()` fordert `detailed_export = TRUE` nur noch an, wenn
  Detailspalten angefragt sind.
- **PR #14 (Schritt 4):** Basis-R-Schnellpfade für `filter_large_claims()` und
  `attach_future_annuities()`.

Gemessene Mediane der Abschlussmessung (Sekunden je Aufruf, 9 gepaarte Runden, Seeds 12345/42, R 4.3.3,
Shared Box; Streuung und Minima in den Rohdaten):

| Szenario | Legacy `sicr` 1.1.1 (Median) | Ausgangsstand `45ac75f` (Median) | Abschlussstand (Median) | Δ vs. Legacy | Δ vs. `45ac75f` |
|---|---:|---:|---:|---:|---:|
| `sicr_full_n5` | 1.105000 s | 0.344000 s | 0.223000 s | −79.8 % | −35.2 % |
| `sicr_minimal_n1` | 0.238000 s | 0.054300 s | 0.026300 s | −88.9 % | −51.6 % |
| `sicr_noann_n5` | 0.893000 s | 0.229000 s | 0.177000 s | −80.2 % | −22.7 % |
| `sicr_full_n1_detailed` | 0.349000 s | 0.126000 s | 0.102500 s | −70.6 % | −18.7 % |
| `sicr_series_full_n5` | 1.761000 s | 0.732000 s | 0.400000 s | −77.3 % | −45.4 % |
| `sicr_series_minimal_n5` | 1.259000 s | 0.394000 s | 0.120000 s | −90.5 % | −69.5 % |
| `prepare_data_full` | 0.342000 s | 0.210000 s | 0.104000 s | −69.6 % | −50.5 % |
| `prepare_data_minimal` | 0.104800 s | 0.062400 s | 0.020400 s | −80.5 % | −67.3 % |

Die Messung ist gepaart und alternierend angelegt; einzelne Werte streuen auf der Shared Box (alle
Rohwerte in `benchmarks/issue-10/final/*.txt`). Wo Median und Minimum in dieselbe Richtung zeigen, ist
der Gewinn belastbar; Prozentwerte werden nur aus den versionierten Messungen abgeleitet und nicht
addiert.

**Verlustfreiheit:** Der Vergleich über 82 Szenarien (`benchmarks/issue-10/final/compare.R`) zeigt
bitgleiche Werte, Attribute, Dimnames, Klassen, `set.seed()`-RNG-Ströme sowie Warnungs- und
Fehlertexte gegen Legacy `sicr` 1.1.1 und gegen `45ac75f` (bei Legacy abgesehen von zwei rein internen
`conditionCall`-Pfaden, die in der Abschluss-README dokumentiert sind). Die volle
`tests/testthat`-Suite läuft auf dem Abschlussstand mit `602 PASS / 0 FAIL / 0 WARN / 0 SKIP`.


