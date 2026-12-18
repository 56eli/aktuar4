# aktuar4: sicr mit C++-Simulationskern

aktuar4 baut auf [aktuar3](https://github.com/56eli/aktuar3) auf (optimiertes R, bitgleich zu sicr 1.1.1) und
schreibt die Simulationsschleife von `sicr()` in C++ neu. Arbeitsauftrag:
[aktuar3#16](https://github.com/56eli/aktuar3/issues/16). Der C++-Kern nutzt den Zufallszahlengenerator von R:
gleicher Seed, gleiche simulierte Schadenverläufe; Ergebnisse weichen nur in der Rundung ab (Toleranz statt
Bitgleichheit).

Stand: Import von aktuar3 `f5a48ed` mit voller Historie; der C++-Kern folgt in den nächsten PRs.


# sicr

sicr is an R package to implement the stochastic individual claims reserving which was first published by Dirk 
Skowasch and Torsten Grabarz (see 08.03.2022 on <https://www.qx-club.de/ARCHIV/>). 
It is based on the paper of 
[Murphy & McLennan](<https://www.casact.org/sites/default/files/database/forum_06fforum_209.pdf>) but extends it in 
some areas for better applicability under Solvency II. 

## Installation

You can install the package via the Github repository:

```s
# install.package("remotes") # In case you have not installed it.
remotes::install_github("dskowasch/sicr", dependencies = TRUE)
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


