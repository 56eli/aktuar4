# Rscript offline/vergleich.R <ausgabeordner des Tests>
# Rechnet app/beispiel.R nativ (installiertes sicr, C++-Kern) und vergleicht sim_result mit dem Ergebnis aus dem
# Browser. Schwelle: mittlere relative Abweichung 1e-12 (Projektregel für Tests); die größte wird mit ausgegeben.
aus <- normalizePath(commandArgs(TRUE)[1])
skript <- normalizePath(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))), "app", "beispiel.R"))
wd <- tempfile(); dir.create(wd); setwd(wd)
options(sicr.engine = "cpp")
source(skript, echo = FALSE)
nativ <- readRDS(file.path(wd, "ergebnis", "sim_result.rds"))
browser <- readRDS(file.path(aus, "sim_result.rds"))
stopifnot(identical(dim(nativ), dim(browser)), identical(dimnames(nativ), dimnames(browser)))
rel <- abs(as.numeric(browser) - as.numeric(nativ)) / pmax(abs(as.numeric(nativ)), 1)
cat(sprintf("werte=%d mittel_rel=%.3e max_rel=%.3e\n", length(rel), mean(rel), max(rel)))
if (!(mean(rel) <= 1e-12)) stop("Browser und nativ weichen ab: mittel_rel=", mean(rel))
