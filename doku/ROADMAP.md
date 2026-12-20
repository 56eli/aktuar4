[← README](../README.md)

# Roadmap

Stand 2026-12-20 (UTC). **aktuar4 ruht**, weil [aktuar3](https://github.com/56eli/aktuar3) Vorrang hat. Paketquelle,
Rechner, Offline-Zip und das [neueste Release](https://github.com/56eli/aktuar4/releases/latest) entsprechen `main`.
Übersicht der Repositories: [Projektkarte](PROJEKTKARTE.md).

## Wiederaufnahme

1. **R-Engine aus aktuar3 nachziehen.** aktuar4 enthält aktuar3 im Stand des Imports; die Arbeit aus
   [aktuar3#18](https://github.com/56eli/aktuar3/issues/18) (z. B. Punkte 8 und 15, `cores` in `sicr_series()`) fehlt.
   Seit [aktuar3#26](https://github.com/56eli/aktuar3/issues/26) darf aktuar3 den Zufallsstrom einmalig ändern, wenn
   die Ergebnisse bei großer Simulationszahl nachweislich konvergieren; der C++-Kern zieht in derselben Reihenfolge
   wie die R-Engine und muss dann mitziehen.
2. Danach neu messen (`benchmarks/start/vergleich.mjs`, auf dem Ryzen des Owners statt auf br1) und
   [MESSUNG.md](MESSUNG.md) nachführen.
3. Release: Version in `DESCRIPTION` erhöhen (vierte Stelle; die ersten drei bleiben die sicr-Version), Tag
   `v<Version>` auf `main` setzen; der Workflow baut das Release.

## Vorhaben

| # | Vorhaben | Stand | Wo |
|---|---|---|---|
| 1 | **C++-Kern auf dem Arbeitsrechner des sicr-Owners.** Das Windows-Binärpaket enthält eine DLL, die die Anwendungssteuerung blockiert; es wartet auf die Freigabe durch die IT. Bis dahin: Rechner und Offline-Zip (dieselbe Seite, C++-Kern als WebAssembly). | wartet auf IT | [neuestes Release](https://github.com/56eli/aktuar4/releases/latest), [Rechner](https://56eli.github.io/aktuar4/rechner/), [Offline-Zip](https://56eli.github.io/aktuar4/offline/sicrcpp-offline.zip) |
| 2 | Offline-Beispiel mit oder ohne Fortschrittsbalken (`progress = TRUE` kostet im CI 6,6 s statt 3,6 s) | Entscheidung offen | [#7](https://github.com/56eli/aktuar4/issues/7) |

Zurückgestellt (Priorität gesunken, 2026-12-18): [aktuar2](https://github.com/56eli/aktuar2) und der Dienst
[tanjaki.duckdns.org/sicr](https://tanjaki.duckdns.org/sicr/).

Erledigt (Auswahl): C++-Kern und Messung ([MESSUNG.md](MESSUNG.md)); Windows-Binärpakete für R 4.5/4.6;
Paketquelle auf GitHub Pages; Offline-Zip (#9, #13); Rechner-Seite mit Live-Fortschritt (#14); Offline-Seite im
RStudio-Stil, der Rechner ist derselbe Ordner wie das Offline-Zip und lädt webR aus demselben Artefakt statt vom
CDN (#20); Release v1.1.1; aktuar5 und aktuar6 in aktuar4 aufgenommen, die Repos geleert ([Projektkarte](PROJEKTKARTE.md));
Datenschutzhinweis statt Merken von Dateien ([DATENSCHUTZ.md](DATENSCHUTZ.md)); schlankere R-Hülle um den C++-Kern (#17); Zuordnungstabelle C++ → R im [README](../README.md#was-der-c-kern-ersetzt).
