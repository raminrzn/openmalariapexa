# Same rule as OpenMalaria's util/approxEqual.py: a and b agree when
# |a - b| < max(1e-6 * max(|a|, |b|), 1e-6).
.om_approx_same <- function(a, b, rel = 1e-6, abs = 1e-6) {
  same <- a == b
  same[is.na(same)] <- FALSE
  tol <- pmax(rel * pmax(base::abs(a), base::abs(b)), abs)
  same | (!is.na(a) & !is.na(b) & base::abs(a - b) < tol)
}

.om_read_output <- function(lines) {
  if (!length(lines)) return(data.frame(survey = numeric(0), group = numeric(0), code = numeric(0), value = numeric(0)))
  p <- strsplit(lines, "\t", fixed = TRUE)
  data.frame(survey = as.numeric(vapply(p, `[`, "", 1)), group = as.numeric(vapply(p, `[`, "", 2)),
             code = as.numeric(vapply(p, `[`, "", 3)), value = as.numeric(vapply(p, `[`, "", 4)))
}

# As util/compareOutput.py: entries are matched on (measure, survey, group);
# the test passes when none is missing and none differs.
.om_compare_output <- function(got, expected) {
  a <- .om_read_output(got)
  b <- .om_read_output(expected)
  ka <- paste(a$code, a$survey, a$group)
  kb <- paste(b$code, b$survey, b$group)
  m <- match(kb, ka)
  va <- a$value[m]
  vb <- b$value
  diff <- !is.na(m) & !.om_approx_same(va, vb)
  list(identical_file = identical(got, expected), expected_rows = nrow(b), output_rows = nrow(a),
       missing_from_output = sum(is.na(m)), extra_in_output = sum(!ka %in% kb),
       differing = sum(diff),
       max_abs_difference = if (any(!is.na(m))) max(base::abs(va - vb), na.rm = TRUE) else NA,
       pass = !anyNA(m) && all(ka %in% kb) && !any(diff))
}

# As util/compareCtsout.py: the files pass when identical, or when they have
# the same columns and every column sum agrees.
.om_compare_ctsout <- function(got, expected) {
  if (is.null(got)) return(list(pass = FALSE, note = "no ctsout.txt written"))
  if (identical(got, expected)) return(list(identical_file = TRUE, pass = TRUE))
  sums <- function(lines) {
    if (identical(trimws(strsplit(lines[1], "\t")[[1]]), c("##", "##"))) lines <- lines[-1]
    titles <- trimws(strsplit(lines[1], "\t")[[1]])
    v <- do.call(rbind, lapply(strsplit(lines[-1], "\t"), as.numeric))
    list(titles = titles, sums = colSums(v))
  }
  a <- sums(got)
  b <- sums(expected)
  same_titles <- identical(a$titles, b$titles)
  list(identical_file = FALSE, same_columns = same_titles,
       pass = same_titles && all(.om_approx_same(a$sums, b$sums)))
}

#' Check the engine against OpenMalaria's reference outputs
#'
#' Runs the bundled repository test scenarios unchanged (fixed seeds) and
#' compares the outputs with the expected outputs in the OpenMalaria
#' repository at tag schema-49.0, using the same tolerance as the
#' repository's own test scripts (relative or absolute difference below
#' 1e-6). It also runs the baseline scenario with a different seed to show
#' that the seed changes the result.
#'
#' @param scenarios Bundled scenarios to check.
#' @param seed_check If `TRUE`, also rerun `no_interventions` with seed 2.
#' @return A list with one row per scenario and the seed check.
#' @export
openmalaria_validate <- function(scenarios = c("no_interventions", "irs", "itns", "base_model_gvi"),
                                 seed_check = TRUE) {
  seed_check <- .om_flag(seed_check, "seed_check")
  scenarios <- as.character(unlist(scenarios))
  bad <- setdiff(scenarios, .om_scenarios$scenario[!is.na(.om_scenarios$reference)])
  if (length(bad)) stop("No reference output for: ", paste(bad, collapse = ", "), call. = FALSE)
  engine <- openmalaria_engine()
  ref <- function(kind, id) {
    f <- system.file("reference", paste0(kind, id, ".txt.gz"), package = "openmalariapexa")
    if (!nzchar(f)) return(NULL)
    con <- gzfile(f, "rt"); on.exit(close(con))
    readLines(con, warn = FALSE)
  }
  rows <- lapply(scenarios, function(s) {
    id <- .om_scenarios$reference[.om_scenarios$scenario == s]
    r <- tryCatch(.om_run_xml(.om_scenario_xml(s), engine = engine), error = function(e) e)
    if (inherits(r, "error")) return(list(scenario = s, pass = FALSE, error = conditionMessage(r)))
    out <- .om_compare_output(r$output_file, ref("output", id))
    cts_ref <- ref("ctsout", id)
    cts <- if (is.null(cts_ref)) NULL else .om_compare_ctsout(r$ctsout_file, cts_ref)
    list(scenario = s, reference = paste0("test/expected/output", id, ".txt"),
         run_seconds = r$seconds, output = out, ctsout = cts,
         pass = out$pass && (is.null(cts) || cts$pass))
  })
  seed <- NULL
  if (seed_check) {
    x <- .om_prepare_xml(.om_scenario_xml("no_interventions"), seed = 2)
    r <- .om_run_xml(x, engine = engine)
    cmp <- .om_compare_output(r$output_file, ref("output", "NoInterv"))
    seed <- list(scenario = "no_interventions", seed = 2, rows_differing_from_seed_1 = cmp$differing,
                 rows = cmp$expected_rows, changes_with_seed = cmp$differing > 0)
  }
  list(engine = list(version = .om_engine_info$version, commit = .om_engine_info$commit,
                     release_sha256 = .om_engine_files$release$sha256),
       tolerance = "relative or absolute difference below 1e-6 (util/compareOutput.py, util/compareCtsout.py)",
       all_pass = all(vapply(rows, function(x) isTRUE(x$pass), logical(1))),
       scenarios = rows, seed_check = seed)
}
