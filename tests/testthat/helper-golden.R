# Stable, exact hash of an R object (including attributes) for golden tests.
# Reference hashes in the tests were captured from sicr 1.1.1 (commit 07870997)
# on R 4.3.3 with serialize(..., version = 2L).
golden_hash <- function(x) {
   path <- tempfile()
   on.exit(unlink(path), add = TRUE)
   writeBin(serialize(x, NULL, version = 2L), path)
   unname(tools::md5sum(path))
}
