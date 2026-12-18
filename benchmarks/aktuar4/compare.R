# Compares the saved sicr() outputs of legacy, aktuar3 and aktuar4 per n and output layer.
# Usage: Rscript compare.R [out_dir]   (out_dir holds <label>-n<n>.rds from run.R)
o <- commandArgs(TRUE)[1]; if (is.na(o)) o <- "/srv/cl1/aktuar4-runs/out"
for (n in c(1000, 10000)) {
  a <- readRDS(sprintf("%s/legacy-n%d.rds", o, n))
  b <- readRDS(sprintf("%s/ak3-n%d.rds", o, n))
  c <- readRDS(sprintf("%s/ak4-n%d.rds", o, n))
  cat(sprintf("n = %d: legacy == aktuar3 bitgleich: %s; max. Zellabweichung aktuar4 (relativ zum groessten Wert): %.2e\n",
              n, identical(as.vector(a), as.vector(b)), max(abs(c - a)) / max(abs(a))))
  for (k in seq_len(dim(a)[3])) {
    cat(sprintf("  %-28s legacy %17.2f  aktuar4 %17.2f  rel. Abw. %.1e\n", dimnames(a)[[3]][k],
                sum(a[, , k]), sum(c[, , k]), abs(sum(c[, , k]) - sum(a[, , k])) / abs(sum(a[, , k]))))
  }
}
