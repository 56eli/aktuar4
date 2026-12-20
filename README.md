# aktuar4: sicr mit C++-Simulationskern

**Status: ruht seit 2026-12-19,** weil [aktuar3](https://github.com/56eli/aktuar3) Vorrang hat. Paketquelle, Rechner-Seite
und Releases kommen weiter von hier und sind aktuell; wo es weitergeht, steht in der Roadmap unter „Wiederaufnahme“.
Wie die aktuar-Repositories zusammenhängen: [Projektkarte](doku/PROJEKTKARTE.md). Was als Nächstes kommt:
[Roadmap](doku/ROADMAP.md). Abgeglichen am 2026-12-20 (UTC) mit `main` `f76a4dd`; das neueste Release ist v1.1.1.2.

aktuar4 ist [sicr](https://github.com/dskowasch/sicr) 1.1.1 (Commit `c0ad2ad`, stochastische
Einzelschadenreservierung) auf Basis von [aktuar3](https://github.com/56eli/aktuar3) im Stand `f5a48ed` (schnelles R,
bitgleich zu sicr 1.1.1). Die Simulationsschleife von `sicr()` ist in C++ neu geschrieben. Gleicher Seed, gleiche
Schadenverläufe; die Ergebnisse weichen nur in der Rundung ab. `options(sicr.engine = "r")` schaltet auf die R-Rechnung
von aktuar3 zurück. Das Paket heißt `sicrcpp`, damit es neben dem Original installiert sein kann; die Funktionen
heißen gleich.

**Version und Release:** [v1.1.1.2](https://github.com/56eli/aktuar4/releases/tag/v1.1.1.2) (2026-12-20 UTC): wie
v1.1.1.1, dazu der Datenschutzhinweis und keine im Browser gespeicherten Dateien, Skripte oder Verläufe
([Datenschutz](doku/DATENSCHUTZ.md)). Die ersten drei Stellen sind die sicr-Version, die vierte zählt die Builds von aktuar4. Das Release enthält
das Quellpaket, Windows-Binärpakete für R 4.5 und 4.6 und `sicrcpp-offline.zip` (rund 80 MB, entpackt rund 91 MB).

## Geschwindigkeit

`sicr()` auf dem vollen Beispieldatensatz, Seed 12345, auf br1 (2 Kerne ARM). Je Spalte: Repository, Commit, Messtag
(UTC).

| Simulationen | sicr 1.1.1 `c0ad2ad` (18.12.) | aktuar3 `f5a48ed` (18.12.) | aktuar3 `main` `1d95502` (19.12.) | aktuar4 v1.1.1.1 `b37191b` in R (19.12.) | aktuar4 v1.1.1.1 `b37191b` im Browser (webR, 19.12.) |
|---:|---:|---:|---:|---:|---:|
| 1.000 | 2 Min. 53 s | 53 s | 29 s | 3,3 s | 29,8 s |
| 10.000 | 28 Min. 30 s | 8 Min. 5 s | 5 Min. 1 s | 29 s | 4 Min. 58 s |

- **aktuar3 `f5a48ed`** ist der Stand, den aktuar4 als R-Rechnung enthält. **aktuar3 `main`** ist die Arbeit aus
  [aktuar3#18](https://github.com/56eli/aktuar3/issues/18) seither, nur R, ein Kern.
- **In R (C++):** das Paket in einem installierten R, so wie es auf dem Arbeits-PC laufen soll. Bei 10.000
  Simulationen etwa 60-mal schneller als sicr 1.1.1 und etwa 10-mal schneller als aktuar3 `main`.
- **Im Browser:** derselbe C++-Kern als WebAssembly in webR, gemessen mit dem Offline-Zip aus dem Release. Der
  [Rechner](https://56eli.github.io/aktuar4/rechner/) ist dieselbe Seite. Etwa 10-mal langsamer als in R und damit
  etwa so schnell wie aktuar3 `main` in R.
- **Ergebnisse:** Alle Varianten liefern dieselben Summen auf den Cent. Der Browser liefert `identical()` dasselbe
  `sim_result` wie aktuar4 in R.
- **Start im Browser** (Offline-Zip, gemessen auf einem Ryzen 5 2400G, #22): „Bereit“ nach 5,4 s, das erste
  Ergebnis des Beispiellaufs (100 Simulationen) nach 18,5 s, das erste `library(dplyr)` dauert 1,6 s.

Details: [doku/MESSUNG.md](doku/MESSUNG.md).

## Was der C++-Kern ersetzt

Jede Rechenfunktion in [`src/sim_kern.cpp`](src/sim_kern.cpp) ersetzt eine R-Funktion aus sicr 1.1.1 und heißt wie sie;
`sicr_sim_known_cpp` ersetzt die Simulationsschleife.
Zeit für 1.000 Simulationen, voller Beispieldatensatz, Seed 12345, ein Lauf auf br1 am 2026-12-19 (UTC), Stand `866d170`
(`src/` ist bis v1.1.1.1 unverändert):

| C++-Funktion | ersetzt in sicr 1.1.1 | rechnet | R | C++ | Faktor |
|---|---|---|---:|---:|---:|
| `sample_next_year` | [`sample_next_year`](https://github.com/dskowasch/sicr/blob/c0ad2ad/R/sicr.R#L167) | nächstes Jahr der bekannten Großschäden: Pool-Zeile ziehen, Zahlung indexieren, Reserveklasse fortschreiben | 9,87 s | 1,234 s | 8× |
| `roll_out_active_annuities` | [`roll_out_active_annuities`](https://github.com/dskowasch/sicr/blob/c0ad2ad/R/annuity_functions.R#L277) | Todesjahr je laufender Rente würfeln, Zahlungen je Schaden summieren | 2,38 s | 0,027 s | 88× |
| `roll_out_annuity` | [`roll_out_annuity`](https://github.com/dskowasch/sicr/blob/c0ad2ad/R/annuity_functions.R#L209), Aufruf [R/sicr.R:479](https://github.com/dskowasch/sicr/blob/c0ad2ad/R/sicr.R#L479) | künftige Renten würfeln und ihre Zahlungen in die Zukunft schreiben | 1,82 s¹ | 0,148 s | 12× |
| `xl_cashflow` (bekannte Schäden) | [`xl_cashflow`](https://github.com/dskowasch/sicr/blob/c0ad2ad/R/reinsurance.R#L255) | XL-Anteile mit Priorität, Limit und Quote | 16,59 s | 0,289 s | 57× |
| `sample_ibnr` mit `xl_cashflow` (IBNR) | [`sample_ibnr`](https://github.com/dskowasch/sicr/blob/c0ad2ad/R/sicr.R#L204), XL-Aufruf [R/sicr.R:252](https://github.com/dskowasch/sicr/blob/c0ad2ad/R/sicr.R#L252) | IBNR-Schäden aus historischen Schäden ziehen, indexieren, XL-Anteil | 5,13 s | 0,102 s | 50× |
| `sicr_sim_known_cpp` | die Simulationsschleife in [`sicr()`](https://github.com/dskowasch/sicr/blob/c0ad2ad/R/sicr.R#L424-L532) | ruft die Funktionen oben je Realisation auf und summiert die Ergebnisse | 53,75 s | 2,86 s | 19× |

R-Zeiten: Gesamtzeit der R-Funktion laut `Rprof` mit `options(sicr.engine = "r")`. C++-Zeiten: Zeitmessung je Schritt
im Kern. Die letzte Zeile ist der ganze `sicr()`-Aufruf; im C++-Lauf entfallen davon 0,88 s auf das Summieren der
Realisationen. ¹ Ohne die R-Schleife um `roll_out_annuity`, die `Rprof` keiner Funktion zuordnet.

## Drei Wege zum Rechnen

| Weg | Wo | Gut zu wissen |
|---|---|---|
| R-Paket installieren | [Paketquelle](https://56eli.github.io/aktuar4/), [neuestes Release](https://github.com/56eli/aktuar4/releases/latest) | Schnellster Weg. Windows (R 4.5/4.6) bekommt ein fertiges Binärpaket ohne Rtools. Es enthält eine DLL; auf verwalteten Rechnern muss die IT sie freigeben. |
| Im Browser | [Rechner](https://56eli.github.io/aktuar4/rechner/) | Nichts zu installieren. Dieselbe Seite wie im Offline-Zip: R-Skript, eigene Dateien, Excel-Ausgabe. Aus dem Internet kommt nur das Programm ([webR](https://github.com/r-wasm/webr) 0.6.1 mit R-Paketen und Editor); die Seite sendet keine Daten ([Datenschutz](doku/DATENSCHUTZ.md)). |
| Offline | [sicrcpp-offline.zip](https://56eli.github.io/aktuar4/offline/sicrcpp-offline.zip) | Eigene Daten, ohne Installation, ohne DLL und ohne Internet; startet aus R oder RStudio im Browser. Anleitung: `LIESMICH.txt` im Zip. |

So sieht der Rechner aus (Ergebnis nach einem Lauf; weitere Ansichten in [`doku/bilder/`](doku/bilder/)):

![Rechner: Skript links, Ergebnis rechts](doku/bilder/ergebnis-hell.png)

```r
install.packages("sicrcpp", repos = c("https://56eli.github.io/aktuar4", getOption("repos")))
library(sicrcpp)
```

Benutzung wie im Original: [Vignette von sicr](https://dskowasch.github.io/sicr/articles/sicr.html).
Die Geschwindigkeitsarbeit in reinem R (Schritte 1–5) ist in
[aktuar3](https://github.com/56eli/aktuar3/blob/main/doku/GESCHWINDIGKEIT.md) beschrieben, die dritte Runde in
[aktuar3#18](https://github.com/56eli/aktuar3/issues/18).
