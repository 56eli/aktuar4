# sicrcpp offline starten: in RStudio diese Datei öffnen und „Source“ klicken, oder in R: source("<Ordner>/start.R").
# Liefert den Ordner app/ über R's eingebauten Hilfe-Server aus (nur Basis-R, kein Zusatzpaket, keine DLL) und
# öffnet ihn im Browser. Gerechnet wird im Browser (webR, C++-Kern als WebAssembly); die Daten bleiben am Rechner.
# Rscript start.R --kein-browser: nur Adresse ausgeben und laufen lassen (für Tests).

local({
  # Ordner dieser Datei: bei Rscript aus --file=, bei source() aus dem Aufrufrahmen.
  ordner <- NULL
  datei <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  if (length(datei)) ordner <- dirname(normalizePath(datei[1]))
  for (i in rev(seq_len(sys.nframe()))) {
    if (is.null(ordner) && !is.null(sys.frame(i)$ofile)) ordner <- dirname(normalizePath(sys.frame(i)$ofile))
  }
  if (is.null(ordner)) ordner <- getwd()
  app <- file.path(ordner, "app")
  if (!file.exists(file.path(app, "index.html"))) stop("app/index.html fehlt neben start.R: ", app)
  app <- normalizePath(app, winslash = "/")

  # .mjs muss als JavaScript kommen, sonst lädt der Browser das Modul nicht; .wasm als application/wasm.
  typen <- c(html = "text/html; charset=utf-8", mjs = "text/javascript", js = "text/javascript",
    wasm = "application/wasm", json = "application/json", css = "text/css", R = "text/plain; charset=utf-8")
  ausliefern <- function(path, query, body, headers) {
    rel <- utils::URLdecode(sub("^/custom/sicrcpp/?", "", path))
    if (!nzchar(rel)) rel <- "index.html"
    # Nur Dateien unter app/ ausliefern: Backslash wie Slash behandeln (Windows), Pfad auflösen, dann prüfen.
    f <- normalizePath(file.path(app, gsub("\\\\", "/", rel)), winslash = "/", mustWork = FALSE)
    if (!startsWith(f, paste0(app, "/")) || !file.exists(f) || dir.exists(f)) {
      return(list(payload = "nicht gefunden", "content-type" = "text/plain", headers = NULL, 404L))
    }
    ext <- tools::file_ext(f)
    typ <- if (ext %in% names(typen)) typen[[ext]] else "application/octet-stream"
    # ETag + no-cache: der Browser fragt jedes Mal nach, lädt aber nur Geändertes neu (304). So bleiben
    # R.wasm und die Pakete im Cache und kompiliert, und ein neues Zip wird trotzdem nie aus altem Cache gelesen.
    etag <- sprintf('"%.0f-%.0f"', file.size(f), as.numeric(file.mtime(f)))
    kopf <- c(paste("ETag:", etag), "Cache-Control: no-cache")
    anfrage <- if (is.raw(headers)) rawToChar(headers) else ""
    inm <- regmatches(anfrage, regexpr("(?im)^if-none-match:[^\r\n]*", anfrage, perl = TRUE))
    if (length(inm) && grepl(etag, inm, fixed = TRUE)) {
      return(list(payload = "", "content-type" = typ, headers = kopf, 304L))
    }
    list(file = f, "content-type" = typ, headers = kopf)
  }

  # Fester Port zuerst: der Browser bindet Cache und gemerkte Dateien an Adresse samt Port; ein neuer Port je
  # Start hieße jedes Mal Kaltstart und vergessene Dateien. Ist er belegt, nimmt R einen der Zufallsports dahinter.
  # Läuft der Hilfe-Server schon (etwa in RStudio), bleibt es bei dessen Port.
  alt <- options(help.ports = c(27353L, as.integer(10000 + 22000 * stats::runif(10))))
  port <- suppressMessages(tools::startDynamicHelp(NA))
  options(alt)
  assign("sicrcpp", ausliefern, envir = tools:::.httpd.handlers.env)
  url <- sprintf("http://127.0.0.1:%d/custom/sicrcpp/index.html", port)
  cat("sicrcpp offline läuft unter", url, "\n")
  flush(stdout())

  if (!"--kein-browser" %in% commandArgs(TRUE)) {
    # shell.exec öffnet den Standardbrowser, auch in RStudio (browseURL zeigte dort ggf. den Hilfe-Bereich).
    if (.Platform$OS.type == "windows") shell.exec(url) else utils::browseURL(url)
  }
  if (interactive()) {
    cat("Die Seite funktioniert, solange diese R-Sitzung offen ist.\n")
  } else {
    cat("Zum Beenden dieses Fenster schließen.\n")
    repeat Sys.sleep(1)
  }
})
