[← README](../README.md)

# Messung: Legacy sicr, aktuar3 und aktuar4 im Vergleich

Gerechnet wurde `sicr()` mit dem vollen Beispieldatensatz des Pakets: bekannte Großschäden, aktive und künftige
Renten, IBNR, XL- und Quotenrückversicherung, Seed 12345. Gemessen auf br1 (2 Kerne ARM Neoverse-N1, R 4.3.3),
jeder Lauf einzeln, nacheinander. Gemessene Stände (Messtag UTC):

| Spalte | Repository und Stand | Messtag |
|---|---|---|
| Legacy sicr 1.1.1 | [dskowasch/sicr](https://github.com/dskowasch/sicr) `c0ad2ad` | 18.12.2026 |
| aktuar3 `f5a48ed` | aktuar3 `f5a48ed`, der Stand, den aktuar4 als R-Rechnung enthält | 18.12.2026 |
| aktuar3 `main` | aktuar3 `1d95502` (nach #29), Arbeit aus [aktuar3#18](https://github.com/56eli/aktuar3/issues/18), nur R, ein Kern | 19.12.2026 |
| aktuar4 in R | aktuar4 v1.1.1.1 `b37191b`, Paket aus dem Quellcode installiert | 19.12.2026 |
| aktuar4 im Browser | `sicrcpp-offline.zip` aus dem Release v1.1.1.1, Chromium headless | 19.12.2026 |

| Simulationen | Legacy sicr 1.1.1 | aktuar3 `f5a48ed` | aktuar3 `main` | aktuar4 in R (C++) | aktuar4 im Browser (webR) |
|---:|---:|---:|---:|---:|---:|
| 1.000 | 2 Min. 53 s | 53 s | 29 s | 3,3 s | 29,8 s |
| 10.000 | 28 Min. 30 s | 8 Min. 5 s | 5 Min. 1 s | 29 s | 4 Min. 58 s |
| je Simulation (bei 10.000) | 171 ms | 48 ms | 30 ms | 2,9 ms | 30 ms |

- **Wiederholungen:** aktuar4 in R lief dreimal mit 1.000 (3,0 / 3,5 / 3,3 s) und zweimal mit 10.000 Simulationen
  (29,2 / 28,5 s); aktuar3 `main` zweimal mit 1.000 (29,2 / 28,2 s) und einmal mit 10.000. Die Tabelle nennt den
  Median.
- **Last:** Während der Läufe in R lag die Last bei 1,8–3,1, weil andere Arbeit auf br1 lief. Die Läufe im Browser
  liefen bei Last 0,95 und 1,4 ohne andere R-Prozesse. Ein erster Versuch unter fremder Last brauchte 34,1 s und 6 Min. 1 s; beide
  Versuche stehen in `out/webr.txt`.
- **Browser gegen `470def5`:** Am Morgen des 19.12. brauchte das Offline-Zip von `470def5` 28,7 s und 4 Min. 37 s.
  v1.1.1.1 ist damit 4–8 % langsamer; die Ursache ist nicht untersucht.
- **Gegenprobe aktuar4:** Der Stand `470def5` vom Morgen des 19.12. brauchte 3,0 s und 28,7 s. Die Ausgabe von
  v1.1.1.1 ist mit seiner `identical()`.

aktuar4 in R ist bei 10.000 Simulationen etwa **60-mal schneller als Legacy sicr**, etwa **17-mal schneller als
aktuar3 `f5a48ed`** und etwa **10-mal schneller als aktuar3 `main`**.

**Browser:** Der Browser rechnet mit demselben C++-Kern, übersetzt nach WebAssembly und ausgeführt in webR (R im
Browser). Der Rechner auf Pages ist dieselbe Seite wie das Offline-Zip. Etwa 10-mal langsamer als aktuar4 in R
und damit etwa so schnell wie aktuar3 `main` in R. Unterschiede zur Messung in R:

- Der Browser ruft `sicr()` mit `progress = TRUE, summary = FALSE` auf, die Messung in R mit `progress = FALSE,
  summary = TRUE`.
- Die Zeit misst nur `sicr()`, ohne Laden von webR und ohne Datenaufbereitung davor. Das ganze Beispielskript im
  Offline-Zip (mit Aggregation und Excel-Datei) braucht 34 s bei 1.000 und 5 Min. 2 s bei 10.000 Simulationen.
- Die Seite setzt seit dem Arbeitsbereich (#20) die Zahl in `sicr(n = …` auf ihr Eingabefeld. Das Messskript
  `webr-offline.mjs` übergibt n deshalb in einer eigenen Variablen und bricht ab, wenn eine andere Zahl gerechnet
  wurde. Ältere Läufe in `out/webr.txt` (Stand `470def5`, vor #20) sind davon nicht betroffen; ihr `sim_result`
  ist mit dem Lauf in R `identical()`.
- Ein Lauf am 18.12.2026 mit älterem Stand brauchte in R 4,2 s und 38 s; die Ausgabe war dieselbe.

**Ergebnisse:** Alle Varianten liefern bei gleichem Seed dieselben Werte:

| | 1.000 Simulationen | 10.000 Simulationen |
|---|---:|---:|
| Brutto-Best-Estimate | 124.307.245,65 € | 124.430.536,13 € |
| Rückversicherung (Best Estimate) | 47.391.505,07 € | 47.397.332,16 € |
| Standardfehler brutto / XL | 0,20 % / 0,80 % | 0,06 % / 0,26 % |

- **Legacy und aktuar3 `f5a48ed`** sind bitgleich.
- **aktuar3 `main`:** Die Zusammenfassungen sind dieselben wie bei Legacy. Einzelne Zellen der Ausgabe weichen um
  höchstens 5·10⁻¹⁶ des größten Werts ab, also reine Rundung.
- **Browser:** `sim_result` ist bei 1.000 und 10.000 Simulationen bitgleich mit aktuar4 in R (`identical()`). CI
  vergleicht es bei jedem Build mit 100 Simulationen.
- **aktuar4** weicht davon in keiner Summe um einen Cent ab. Die größte Abweichung in einer einzelnen Zelle der
  Ausgabe beträgt 6·10⁻¹⁶ des größten Werts, also reine Rundung.
- **Größenordnung der Rundung:** Der Unterschied zwischen 1.000 und 10.000 Simulationen (0,1 % brutto) ist
  Zufallsschwankung der Simulation. Er ist um viele Größenordnungen größer als die Rundung des C++-Kerns.

**Warum der C++-Kern gleich rechnet:** Er zieht die Zufallszahlen aus dem Generator von R, in derselben
Reihenfolge wie die R-Rechnung. Der Zustand `.Random.seed` nach dem Lauf ist bei beiden gleich; die Tests prüfen das.

**Abweichung durch Rundung:** Ergebnisse dürfen von der R-Rechnung abweichen, solange es nur Rundung ist.

- **Schwelle:** fachlich zulässig ist eine relative Abweichung von 10⁻⁴.
- **Tests:** Sie verlangen eine viel engere Toleranz von 10⁻¹². Das ist keine fachliche Anforderung. So fallen
  echte Fehler auf, etwa eine falsche Formel oder eine verschobene Zufallszahl.

**Einordnung der Messung:**
- Die Zeiten enthalten die Datenaufbereitung in `sicr()` und die Ausgabe der Zusammenfassung.
- Bei kleinen Läufen überwiegt dieser feste Anteil: Bei 20 Simulationen braucht aktuar4 16 ms je Simulation.

**Start im Offline-Zip:** Gemessen am 19.12.2026 auf br1, Chromium headless, Seite mit `?auto=1` (der
Beispiellauf mit 100 Simulationen beginnt sofort bei „Bereit“). Je Variante 6 Kaltstarts mit leerem Browserprofil,
abwechselnd alt und neu, Median:

| | Stand `091ade0` | Stand mit festem Port, ohne dplyr/tidyr |
|---|---:|---:|
| bis „Bereit“, erster Start | 19,4 s | 13,0 s |
| bis „Bereit“, 2. und 3. Start (je 4) | 16,8–26,0 s | 5,5–7,1 s |
| bis zum Ergebnis des ersten Laufs, erster Start | 31,3 s | 30,5 s |
| Paketdateien im Ordner | 33 | 22 (heute wieder 33, siehe unten) |

- **Weitere Starts:** `start.R` nutzt jetzt immer Port 27353 und schickt ETag-Kopfzeilen. Der Browser nimmt die
  Pakete dann aus seinem Cache. Vorher bekam jeder Start einen neuen Port, also war jeder Start ein Kaltstart.
- **Erster Lauf:** ggplot2 und openxlsx2 lädt die Seite nach „Bereit“ im Hintergrund. Ein sofort gestarteter Lauf
  wartet darauf; deshalb sinkt die Zeit bis zum ersten Ergebnis weniger als die Zeit bis „Bereit“.
- Der Rechner war während der Messung durch andere Arbeit belastet (Last 0,6–4); die Einzelwerte streuen um einige
  Sekunden.

**dplyr und tidyr bei Bedarf:** Seit #22 liegen dplyr, tidyr und ihre Abhängigkeiten wieder im Ordner (33
Paketdateien; der entpackte Ordner hat 91,4 MB statt 86,9 MB, das Zip 79,8 MB). Die Seite installiert sie erst, wenn ein Skript sie nennt. Gemessen am
19.12.2026 mit [`benchmarks/start/vergleich.mjs`](../benchmarks/start/vergleich.mjs) auf einem ruhigen Rechner
(AMD Ryzen 5 2400G, 8 Threads, 15,6 GB, Linux, Chrome), je 5 Kaltstarts und 15 weitere Starts, abwechselnd,
Median:

| | ohne dplyr/tidyr (`277d60e`) | mit, bei Bedarf (#22) |
|---|---:|---:|
| bis „Bereit“, erster Start | 5,5 s | 5,4 s |
| bis „Bereit“, weitere Starts | 5,2 s | 5,3 s |
| bis zum Ergebnis, erster Start | 19,2 s | 18,5 s |
| bis zum Ergebnis, weitere Starts | 18,6 s | 19,0 s |
| erstes `library(dplyr)` | – | 1,6 s |

Skripte und Rohdaten liegen in [`benchmarks/aktuar4/`](../benchmarks/aktuar4/):
- `run.R`: ein Lauf in R.
- `plan.sh`: alle sechs Läufe in R.
- `compare.R`: der Vergleich der Ausgaben.
- `webr-offline.mjs`: ein Lauf des Offline-Zips `sicrcpp-offline.zip`. Aufruf:
  `node webr-offline.mjs <zip> <n> [ausgabeordner]`; mit Ordner legt es `sim_result.rds` zum Vergleich ab.
- Die Zeilen `seite` in `out/webr.txt` maßen die alte Rechner-Seite `pages/rechner.html` (Stand `9f735db`, Skript
  `webr-seite.mjs` dort). Seither ist der Rechner unter `/rechner/` derselbe Ordner wie im Offline-Zip.
- `out/`: Zeiten, Zusammenfassungen und Vergleich; `times.txt` für R, `webr.txt` für Browser und Offline-Zip.

Mikrovergleich je Baustein: `Rscript bench/engine.R 100`.

