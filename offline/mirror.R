# Rscript offline/mirror.R <eigenes contrib> <ziel-contrib> <quell-contrib-url>
# Legt ein webR-Paketverzeichnis an: das eigene wasm-Paket plus alle seine Abhängigkeiten (Depends, Imports,
# rekursiv) aus dem Quellverzeichnis, dazu die Extras, damit webR offline installieren kann. Basis-Pakete bringt
# webR selbst mit. Extras: zip (openxlsx2 braucht es zum Speichern, führt es aber nur unter Suggests) sowie dplyr
# und tidyr für eigene Skripte; die Seite installiert diese beiden erst, wenn ein Skript sie nennt.
a <- commandArgs(TRUE)
eigen <- normalizePath(a[1]); ziel <- a[2]; quelle <- sub("/$", "", a[3])
dir.create(ziel, recursive = TRUE, showWarnings = FALSE)
paket <- read.dcf(file.path(eigen, "PACKAGES"))[1, "Package"]
# Nur der Duplikat-Filter: der R_version-Filter würde gegen das R des CI-Rechners prüfen, nicht gegen webR.
info <- available.packages(contriburl = c(paste0("file://", eigen), quelle), filters = "duplicates")
basis <- rownames(installed.packages(priority = "base"))
extras <- c("zip", "dplyr", "tidyr")
deps <- unique(unlist(tools::package_dependencies(c(paket, extras), db = info, which = c("Depends", "Imports"),
  recursive = TRUE)))
deps <- c(deps, extras)
deps <- setdiff(deps, c(basis, "R"))
fehlt <- setdiff(deps, rownames(info))
if (length(fehlt)) stop("nicht im Quellverzeichnis: ", paste(fehlt, collapse = ", "))
alle <- c(paket, sort(deps))
for (p in alle) {
  datei <- paste0(p, "_", info[p, "Version"], ".tgz")
  von <- paste0(sub("^file://", "", info[p, "Repository"]), "/", datei)
  if (startsWith(info[p, "Repository"], "file://")) file.copy(von, file.path(ziel, datei), overwrite = TRUE)
  else utils::download.file(von, file.path(ziel, datei), mode = "wb", quiet = TRUE)
}
felder <- intersect(c("Package", "Version", "Priority", "Depends", "Imports", "LinkingTo", "License"), colnames(info))
write.dcf(info[alle, felder, drop = FALSE], file.path(ziel, "PACKAGES"))
gz <- gzfile(file.path(ziel, "PACKAGES.gz"), "w"); write.dcf(info[alle, felder, drop = FALSE], gz); close(gz)
groesse <- sum(file.size(file.path(ziel, paste0(alle, "_", info[alle, "Version"], ".tgz"))))
cat(sprintf("%d Pakete, %.1f MB: %s\n", length(alle), groesse / 1e6, paste(alle, collapse = " ")))
