[← README](../README.md)

# Messung: Legacy sicr, aktuar3 und aktuar4 im Vergleich

Gerechnet wurde `sicr()` mit dem vollen Beispieldatensatz des Pakets: bekannte Großschäden, aktive und künftige
Renten, IBNR, XL- und Quotenrückversicherung, Seed 12345. Gemessen auf br1 (2 Kerne ARM Neoverse-N1, R 4.3.3),
jeder Lauf einzeln, nacheinander:

- Legacy sicr 1.1.1 und aktuar3 am 18.12.2026.
- aktuar4 am 19.12.2026, Stand `470def5`: in R, im Browser und im Offline-Zip.

| Simulationen | Legacy sicr 1.1.1 | aktuar3 (optimiertes R) | aktuar4 in R (C++) | aktuar4 im Browser (webR) | aktuar4 Offline-Zip (webR) |
|---:|---:|---:|---:|---:|---:|
| 1.000 | 2 Min. 53 s | 53 s | 3,0 s | 28,5 s | 28,7 s |
| 10.000 | 28 Min. 30 s | 8 Min. 5 s | 29 s | 4 Min. 36 s | 4 Min. 37 s |
| je Simulation (bei 10.000) | 171 ms | 48 ms | 2,9 ms | 28 ms | 28 ms |

aktuar4 in R ist damit etwa **60-mal schneller als Legacy sicr** und etwa **17-mal schneller als aktuar3**.

**Browser und Offline-Zip:** Beide rechnen mit demselben C++-Kern, übersetzt nach WebAssembly und ausgeführt in
webR (R im Browser, Chromium headless). Das ist etwa 10-mal langsamer als aktuar4 in R. Es bleibt etwa 6-mal
schneller als Legacy sicr und knapp 2-mal schneller als aktuar3. Unterschiede zur Messung in R:

- Beide rufen `sicr()` mit `progress = TRUE, summary = FALSE` auf, die Messung in R mit `progress = FALSE,
  summary = TRUE`.
- Die Zeit misst nur `sicr()`, ohne Laden von webR und ohne Datenaufbereitung davor. Das ganze Beispielskript im
  Offline-Zip (mit Aggregation und Excel-Datei) braucht 33 s bei 1.000 und 4 Min. 41 s bei 10.000 Simulationen.
- Ein Lauf am 18.12.2026 mit älterem Stand brauchte in R 4,2 s und 38 s; die Ausgabe war dieselbe.

**Ergebnisse:** Alle drei Varianten liefern bei gleichem Seed dieselben Werte:

| | 1.000 Simulationen | 10.000 Simulationen |
|---|---:|---:|
| Brutto-Best-Estimate | 124.307.245,65 € | 124.430.536,13 € |
| Rückversicherung (Best Estimate) | 47.391.505,07 € | 47.397.332,16 € |
| Standardfehler brutto / XL | 0,20 % / 0,80 % | 0,06 % / 0,26 % |

- **Legacy und aktuar3** sind bitgleich.
- **Browser:** „Brutto gesamt“ ist bei 1.000 und 10.000 Simulationen auf den Cent gleich.
- **Offline-Zip:** `sim_result` ist bei 1.000 Simulationen bitgleich mit aktuar4 in R (`identical()`). CI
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
Paketdateien, 91,4 MB statt 86,9 MB). Die Seite installiert sie erst, wenn ein Skript sie nennt. Gemessen am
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
- Die Spalte „im Browser“ maß die alte Rechner-Seite `pages/rechner.html` (Stand `9f735db`, Skript
  `webr-seite.mjs` dort). Seither ist der Rechner unter `/rechner/` derselbe Ordner wie im Offline-Zip.
- `webr-offline.mjs`: ein Lauf des Offline-Zips `sicrcpp-offline.zip`.
- `out/`: Zeiten, Zusammenfassungen und Vergleich; `times.txt` für R, `webr.txt` für Browser und Offline-Zip.

Mikrovergleich je Baustein: `Rscript bench/engine.R 100`.

