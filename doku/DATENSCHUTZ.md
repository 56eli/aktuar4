[← README](../README.md)

# Datenschutz: was der Rechner lädt und sendet

Gerechnet wird im Browser. Eigene Dateien, Skripte und Ergebnisse verlassen den PC nicht; die Seite sendet nichts.
Eingelesene Dateien, das Skript und der Verlauf der Läufe liegen nur im Arbeitsspeicher des Browsers und sind nach
dem Neuladen weg. Bis Release v1.1.1.1 (ab v1.1.1.2 nicht mehr) speicherte die Seite auf Wunsch Dateien (IndexedDB) und immer ein selbst
bearbeitetes Skript und die letzten 50 Läufe (`localStorage`); was eine ältere Fassung dort abgelegt hat, löscht die
Seite beim Laden. Im lokalen Browserspeicher (`localStorage`) liegen nur noch: Farbschema, Aufteilung der Fenster,
Umbrechen im Editor und die gemessene Rechenzeit je Realisation. Der Hinweis auf der Seite nennt das; löschen lässt es
sich über die Browsereinstellungen.

| Weg | Was aus dem Internet kommt |
|---|---|
| [Rechner](https://56eli.github.io/aktuar4/rechner/) | Nur das Programm: [webR](https://github.com/r-wasm/webr) in der festen Version 0.6.1 (in `.github/workflows/webr.yml`, `WEBR`) mit den R-Paketen und dem Editor (CodeMirror 5), alles von `56eli.github.io` und nur als Download. webR lädt einzelne eigene Dateien auch nach „Bereit“ noch nach. |
| Offline-Zip | Nichts. Alles kommt aus dem entpackten Ordner, ausgeliefert von `start.R` an `127.0.0.1`. |

![Hinweis im Tab „Daten“ (GitHub Pages)](bilder/datenschutz.png)

## Messung

**Rechner**, 2026-12-20 (UTC), Chromium über Playwright auf br1, Stand der Seite: v1.1.1.1. Seite geladen bis
„Bereit“, dann das Beispielskript berechnet; aufgezeichnet wurde jede Anfrage der Seite:

| Phase | Anfragen | Ziel | Art |
|---|---:|---|---|
| Laden bis „Bereit“ | 37 | `56eli.github.io` | 36 GET, 1 HEAD |
| Berechnen | 6 | `56eli.github.io` | GET (webR-Dateien unter `webr/vfs/`) |

Keine Anfrage ging an einen anderen Server, keine hatte einen Inhalt (kein POST, kein Upload).

**Offline-Zip:** `offline/test.mjs` bricht jede Anfrage ab, die nicht an `127.0.0.1` geht, und schlägt fehl, wenn es
eine gab. Der Test läuft in jedem Build (`.github/workflows/webr.yml`, Schritt „Offline testen“). Er prüft auch, dass der Verlauf
nach dem Neuladen leer ist und alte `localStorage`-Einträge für Verlauf und Skript gelöscht werden, sowie den
Datenschutzhinweis, dass es keinen Schalter zum Merken mehr gibt, dass Dateien nach dem Neuladen weg sind und dass
die IndexedDB älterer Fassungen samt einem dort abgelegten Eintrag gelöscht und nicht wiederhergestellt wird.
