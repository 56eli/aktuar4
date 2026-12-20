[← README](../README.md)

# Projektkarte: die aktuar-Repositories

Ziel des Projekts: [sicr](https://github.com/dskowasch/sicr) 1.1.1 (Commit `c0ad2ad`) schneller machen, ohne die
Ergebnisse zu ändern, und den schnellen C++-Kern auf den Arbeitsrechner des sicr-Owners bringen. Was als Nächstes
kommt, steht in der [Roadmap](ROADMAP.md).

Abgeglichen am 2026-12-20 (UTC). Jede Zeile nennt den Stand, mit dem sie abgeglichen ist; jedes README trägt
denselben Stempel und verweist hierher.

| Repo | Rolle | Status | Live | Abgeglichen mit |
|---|---|---|---|---|
| [aktuar1](https://github.com/56eli/aktuar1) | Zwei unabhängige Umsetzungen der Methode (cl1, oc1) im Vergleich mit sicr 1.1.1 | abgeschlossen | [Vergleichsseite](https://56eli.github.io/aktuar1/) | `main` `115b325` |
| [aktuar2](https://github.com/56eli/aktuar2) | Audit von sicr 1.1.1 und Weiterentwicklung der Methode (M1–M8) | ruht, Priorität gesunken | [Rechner](https://56eli.github.io/aktuar2/) | `main` `e8363ef` |
| [aktuar3](https://github.com/56eli/aktuar3) | sicr 1.1.1 in schnellerem R; Grundlage von aktuar4 | **aktiv**: Geschwindigkeit Runde 3 ([#18](https://github.com/56eli/aktuar3/issues/18)), eigene Session | – | `main` `1d95502` |
| **aktuar4** | Entwicklung: C++-Kern `sicrcpp`, Paketquelle, Rechner (= Offline-Zip-Seite), Offline-Zip, Releases | ruht seit 2026-12-19 (UTC); Seiten aktuell; hat aktuar5 und aktuar6 aufgenommen | [Paketquelle](https://56eli.github.io/aktuar4/), [Rechner](https://56eli.github.io/aktuar4/rechner/), [neuestes Release](https://github.com/56eli/aktuar4/releases/latest) | `main` `b1428ad`; Release v1.1.1.1 = `b37191b` |
| [aktuar5](https://github.com/56eli/aktuar5) | Auslieferung: Paket aus aktuar4 (Stand `0eaf56e`) zum lokalen Installieren | in aktuar4 aufgegangen (Paketquelle und Release); geleert, das README verweist auf den Rechner | – | letzter Stand mit Inhalt: `cl1/standalone` `f90f332` |
| [aktuar6](https://github.com/56eli/aktuar6) | Auslieferung: Offline-Zip, gebaut aus aktuar5 | in aktuar4 aufgegangen (Offline-Zip); geleert, das README verweist auf das Offline-Zip von aktuar4 | – | letzter Stand mit Inhalt: `cl1/offline` `90ab133` |
| `/sicr` in botrunner | Geschützter Dienst tanjaki.duckdns.org/sicr: sicr 1.1.1 per webR mit aktuar2-Diagnosen | ruht, Priorität gesunken | [tanjaki.duckdns.org/sicr](https://tanjaki.duckdns.org/sicr/) | – |

## Wie sie zusammenhängen

- sicr 1.1.1 → **aktuar3** (schnelles R) → **aktuar4** (C++-Kern). aktuar4 rechnet mit `options(sicr.engine = "r")`
  wie aktuar3.
- **aktuar5** (Kopie des Pakets) und **aktuar6** (Offline-Zip daraus) waren Übergangslösungen. Der sicr-Owner hat sie
  angesehen; seit 2026-12-20 (UTC) sind sie in aktuar4 aufgegangen, das neuer ist, und bis auf ein README geleert (zur
  Wiederverwendung; der alte Inhalt bleibt in der Git-Historie): Paket mit
  Windows-Binärpaketen über [Paketquelle](https://56eli.github.io/aktuar4/) und
  [Release](https://github.com/56eli/aktuar4/releases/latest), Offline-Zip seit aktuar4 #9/#13. Den einzigen Fix aus
  aktuar5 (aktuar5#1, Excel-Ausgabe ohne lange `%>%`-Kette) hat aktuar4 seit `7902847`.
- **aktuar1** und **aktuar2** prüfen die Methode selbst; ihre Ergebnisse fließen nicht in den Code von aktuar3/4.
- **`/sicr`** nutzt sicr 1.1.1 und Diagnosen aus aktuar2, nicht den C++-Kern.
