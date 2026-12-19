[← README](../README.md)

# Roadmap

Stand 2026-12-19 (UTC). Schwerpunkt: Geschwindigkeit von sicr und der C++-Kern auf dem Arbeitsrechner des
sicr-Owners. Übersicht der Repositories: [Projektkarte](PROJEKTKARTE.md).

| # | Vorhaben | Stand | Wo |
|---|---|---|---|
| 1 | **C++-Kern auf dem Arbeitsrechner des sicr-Owners.** Das Windows-Binärpaket enthält eine DLL, die die Anwendungssteuerung blockiert; es wartet auf die Freigabe durch die IT. Bis dahin: Rechner-Seite und Offline-Zip (gleicher C++-Kern als WebAssembly). | wartet auf IT | [Release v1.1.1](https://github.com/56eli/aktuar4/releases/tag/v1.1.1), [Rechner](https://56eli.github.io/aktuar4/rechner.html), [Offline-Zip](https://56eli.github.io/aktuar4/offline/sicrcpp-offline.zip) |
| 2 | Schlankere R-Hülle um den C++-Kern: doppelte Berechnung von `.sicr_ibnr_cpp_data` entfernen, Vorprüfungen zusammenfassen | offen | [#3](https://github.com/56eli/aktuar4/issues/3), Schritt 4 |
| 3 | Zuordnungstabelle im README: je C++-Funktion die ersetzte R-Funktion in sicr `c0ad2ad`, was sie rechnet, gemessener Gewinn | offen | [#3](https://github.com/56eli/aktuar4/issues/3), Schritt 5 |
| 4 | aktuar5 und aktuar6 in aktuar4 aufnehmen | nachdem der sicr-Owner sie angesehen hat | [Projektkarte](PROJEKTKARTE.md) |
| 5 | Integrität von webR: die Rechner-Seite lädt webR vom CDN ohne Prüfsumme | offen | Review zu #14 |
| 6 | Offline-Beispiel mit oder ohne Fortschrittsbalken (`progress = TRUE` kostet im CI 6,6 s statt 3,6 s) | Entscheidung offen | [#7](https://github.com/56eli/aktuar4/issues/7) |

Zurückgestellt (Priorität gesunken, 2026-12-18): [aktuar2](https://github.com/56eli/aktuar2) und der Dienst
[tanjaki.duckdns.org/sicr](https://tanjaki.duckdns.org/sicr/).

Erledigt (Auswahl): C++-Kern und Messung ([MESSUNG.md](MESSUNG.md)); Windows-Binärpakete für R 4.5/4.6;
Paketquelle auf GitHub Pages; Offline-Zip (#9, #13); Rechner-Seite mit Live-Fortschritt (#14); Release v1.1.1.
