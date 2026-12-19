[← README](../README.md)

# Roadmap

Stand 2026-12-19 (UTC). Schwerpunkt: Geschwindigkeit von sicr und der C++-Kern auf dem Arbeitsrechner des
sicr-Owners. Übersicht der Repositories: [Projektkarte](PROJEKTKARTE.md).

| # | Vorhaben | Stand | Wo |
|---|---|---|---|
| 1 | **C++-Kern auf dem Arbeitsrechner des sicr-Owners.** Das Windows-Binärpaket enthält eine DLL, die die Anwendungssteuerung blockiert; es wartet auf die Freigabe durch die IT. Bis dahin: Rechner und Offline-Zip (dieselbe Seite, C++-Kern als WebAssembly). | wartet auf IT | [Release v1.1.1](https://github.com/56eli/aktuar4/releases/tag/v1.1.1), [Rechner](https://56eli.github.io/aktuar4/rechner/), [Offline-Zip](https://56eli.github.io/aktuar4/offline/sicrcpp-offline.zip) |
| 2 | aktuar5 und aktuar6 in aktuar4 aufnehmen | nachdem der sicr-Owner sie angesehen hat | [Projektkarte](PROJEKTKARTE.md) |
| 3 | Offline-Beispiel mit oder ohne Fortschrittsbalken (`progress = TRUE` kostet im CI 6,6 s statt 3,6 s) | Entscheidung offen | [#7](https://github.com/56eli/aktuar4/issues/7) |

Zurückgestellt (Priorität gesunken, 2026-12-18): [aktuar2](https://github.com/56eli/aktuar2) und der Dienst
[tanjaki.duckdns.org/sicr](https://tanjaki.duckdns.org/sicr/).

Erledigt (Auswahl): C++-Kern und Messung ([MESSUNG.md](MESSUNG.md)); Windows-Binärpakete für R 4.5/4.6;
Paketquelle auf GitHub Pages; Offline-Zip (#9, #13); Rechner-Seite mit Live-Fortschritt (#14); Offline-Seite im
RStudio-Stil, der Rechner ist derselbe Ordner wie das Offline-Zip und lädt webR aus demselben Artefakt statt vom
CDN (#20); Release v1.1.1; schlankere R-Hülle um den C++-Kern (#17); Zuordnungstabelle C++ → R im [README](../README.md#was-der-c-kern-ersetzt).
