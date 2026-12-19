# aktuar4: sicr mit C++-Simulationskern

**Status: aktiv.** Hier wird entwickelt; Paketquelle, Rechner-Seite und Releases kommen von hier.
Wie die aktuar-Repositories zusammenhängen: [Projektkarte](doku/PROJEKTKARTE.md). Was als Nächstes kommt:
[Roadmap](doku/ROADMAP.md). Abgeglichen am 2026-12-19 mit `main` `adea0d5`.

aktuar4 ist [sicr](https://github.com/dskowasch/sicr) 1.1.1 (Commit `c0ad2ad`, stochastische
Einzelschadenreservierung) auf Basis von [aktuar3](https://github.com/56eli/aktuar3) (schnelles R, bitgleich zu
sicr 1.1.1). Die Simulationsschleife von `sicr()` ist in C++ neu geschrieben. Gleicher Seed, gleiche Schadenverläufe;
die Ergebnisse weichen nur in der Rundung ab. `options(sicr.engine = "r")` schaltet auf die R-Rechnung von aktuar3
zurück. Das Paket heißt `sicrcpp`, damit es neben dem Original installiert sein kann; die Funktionen heißen gleich.

## Geschwindigkeit

`sicr()` auf dem vollen Beispieldatensatz, Seed 12345, gemessen am 18.12.2026:

| Simulationen | sicr 1.1.1 | aktuar3 (R) | aktuar4 (C++) |
|---:|---:|---:|---:|
| 1.000 | 2 Min. 53 s | 53 s | 4,2 s |
| 10.000 | 28 Min. 30 s | 8 Min. 5 s | 38 s |

Alle drei liefern dieselben Summen auf den Cent. Details: [doku/MESSUNG.md](doku/MESSUNG.md).

## Drei Wege zum Rechnen

| Weg | Wo | Gut zu wissen |
|---|---|---|
| R-Paket installieren | [Paketquelle](https://56eli.github.io/aktuar4/), [Release v1.1.1](https://github.com/56eli/aktuar4/releases/tag/v1.1.1) | Schnellster Weg. Windows (R 4.5/4.6) bekommt ein fertiges Binärpaket ohne Rtools. Es enthält eine DLL; auf verwalteten Rechnern muss die IT sie freigeben. |
| Im Browser | [Rechner-Seite](https://56eli.github.io/aktuar4/rechner.html) | Nichts zu installieren; C++-Kern als WebAssembly (webR), lädt webR aus dem Internet. Beispieldaten oder eine eigene Schaden-CSV; die Daten bleiben im Browser. |
| Offline | [sicrcpp-offline.zip](https://56eli.github.io/aktuar4/offline/sicrcpp-offline.zip) | Eigene Daten, ohne Installation und ohne DLL; startet aus R oder RStudio im Browser. Anleitung: `LIESMICH.txt` im Zip. |

```r
install.packages("sicrcpp", repos = c("https://56eli.github.io/aktuar4", getOption("repos")))
library(sicrcpp)
```

Benutzung wie im Original: [Vignette von sicr](https://dskowasch.github.io/sicr/articles/sicr.html).
Die Geschwindigkeitsarbeit in reinem R (Schritte 1–5) ist in
[aktuar3](https://github.com/56eli/aktuar3/blob/main/doku/GESCHWINDIGKEIT.md) beschrieben.
