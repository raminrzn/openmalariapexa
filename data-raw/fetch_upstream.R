# Fetches the OpenMalaria files this package bundles, all from tag
# schema-49.0 (commit 2d76fffad2432f35229f03e4cb6aee3bdc705ef6), and records
# their SHA-256 in inst/extdata/upstream_files.csv.
#
#  - inst/scenarios/: four test scenarios from test/ and the example scenario
#    from the Ubuntu 24.04 release tarball (all GPL-2.0-or-later);
#  - inst/reference/: the expected outputs (output*.txt, ctsout*.txt) for the
#    four test scenarios from test/expected/, gzipped;
#  - inst/extdata/measures.csv: survey measure names and codes, read from
#    model/mon/OutputMeasures.h.
#
# Run from the package root: Rscript data-raw/fetch_upstream.R
tag <- "schema-49.0"
raw <- paste0("https://raw.githubusercontent.com/OpenMalaria-Org/openmalaria/", tag, "/")
tests <- c(no_interventions = "NoInterv", irs = "IRS30", itns = "2ITNs", base_model_gvi = "ModelNameNoOverrides")
rec <- list()
get <- function(url, dest, gz = FALSE) {
  tmp <- tempfile()
  utils::download.file(url, tmp, mode = "wb", quiet = TRUE)
  sha <- digest::digest(file = tmp, algo = "sha256")
  if (gz) {
    con <- gzfile(dest, "wb"); writeBin(readBin(tmp, "raw", file.size(tmp)), con); close(con)
  } else file.copy(tmp, dest, overwrite = TRUE)
  rec[[length(rec) + 1]] <<- data.frame(file = sub("^inst/", "", dest), source = url, sha256 = sha,
                                        bytes = file.size(tmp))
}
for (id in tests) {
  get(paste0(raw, "test/scenario", id, ".xml"), file.path("inst/scenarios", paste0("scenario", id, ".xml")))
  get(paste0(raw, "test/expected/output", id, ".txt"),
      file.path("inst/reference", paste0("output", id, ".txt.gz")), gz = TRUE)
  # Not every test has continuous output.
  tryCatch(get(paste0(raw, "test/expected/ctsout", id, ".txt"),
               file.path("inst/reference", paste0("ctsout", id, ".txt.gz")), gz = TRUE),
           error = function(e) message("no ctsout for ", id), warning = function(w) message("no ctsout for ", id))
}
# Example scenario from the release tarball (its SHA-256 is pinned in R/engine.R).
rel <- "https://github.com/OpenMalaria-Org/openmalaria/releases/download/schema-49.0/openMalaria-ubuntu-24.04.tar.gz"
tgz <- tempfile(fileext = ".tar.gz"); utils::download.file(rel, tgz, mode = "wb", quiet = TRUE)
stopifnot(digest::digest(file = tgz, algo = "sha256") == "dad61523125fe4a5ae4584277b2a266a3c92d38e0cabf100219d133928e743ee")
ex <- tempfile(); utils::untar(tgz, files = "openMalaria-ubuntu-24.04/example_scenario.xml", exdir = ex)
f <- file.path(ex, "openMalaria-ubuntu-24.04/example_scenario.xml")
file.copy(f, "inst/scenarios/example_scenario.xml", overwrite = TRUE)
rec[[length(rec) + 1]] <- data.frame(file = "scenarios/example_scenario.xml",
                                     source = paste0(rel, " (example_scenario.xml)"),
                                     sha256 = digest::digest(file = f, algo = "sha256"), bytes = file.size(f))
# Survey measures.
h <- tempfile(); utils::download.file(paste0(raw, "model/mon/OutputMeasures.h"), h, quiet = TRUE)
txt <- paste(readLines(h, warn = FALSE), collapse = "\n")
m <- regmatches(txt, gregexpr('namedOutMeasures\\["(\\w+)"\\]\\s*=\\s*OutMeasure::(\\w+)\\(\\s*(\\d+)', txt))[[1]]
parts <- regmatches(m, regexec('namedOutMeasures\\["(\\w+)"\\]\\s*=\\s*OutMeasure::(\\w+)\\(\\s*(\\d+)', m))
meas <- data.frame(name = vapply(parts, `[`, "", 2), kind = vapply(parts, `[`, "", 3),
                   code = as.integer(vapply(parts, `[`, "", 4)))
utils::write.csv(meas, "inst/extdata/measures.csv", row.names = FALSE)
rec[[length(rec) + 1]] <- data.frame(file = "extdata/measures.csv",
                                     source = paste0(raw, "model/mon/OutputMeasures.h (parsed)"),
                                     sha256 = digest::digest(file = h, algo = "sha256"), bytes = file.size(h))
utils::write.csv(do.call(rbind, rec), "inst/extdata/upstream_files.csv", row.names = FALSE)
cat(nrow(meas), "measures;", length(rec), "files\n")
