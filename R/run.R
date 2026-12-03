.om_measures <- function() {
  utils::read.csv(system.file("extdata", "measures.csv", package = "openmalariapexa", mustWork = TRUE),
                  stringsAsFactors = FALSE)
}

.om_max_full_rows <- 50000L
.om_max_survey_rows <- 5000L

# Writes the scenario into a fresh folder with the resource files and schema,
# runs the engine and returns the raw output and log.
.om_run_xml <- function(xml, timeout_seconds = 1800, engine = openmalaria_engine()) {
  wd <- tempfile("om-run-")
  dir.create(wd)
  on.exit(unlink(wd, recursive = TRUE))
  for (f in c("densities.csv", "autoRegressionParameters.csv"))
    if (file.exists(file.path(engine$bindir, f))) file.copy(file.path(engine$bindir, f), wd)
  xsd <- file.path(engine$bindir, "scenario_49.xsd")
  file.copy(xsd, file.path(wd, "scenario_49.xsd"))
  file.copy(xsd, file.path(wd, "scenario_current.xsd"))
  con <- file(file.path(wd, "scenario.xml"), "wb")
  writeBin(charToRaw(enc2utf8(as.vector(xml))), con)
  close(con)
  t0 <- Sys.time()
  r <- .om_exec(engine, wd, c("--scenario", "scenario.xml", "--resource-path", wd,
                              "--output", "output.txt", "--ctsout", "ctsout.txt"), timeout_seconds)
  secs <- as.numeric(Sys.time() - t0, units = "secs")
  log <- r$log[nzchar(trimws(r$log))]
  if (!r$started) stop("The engine could not be started: the server refused to create a process (",
                       r$why, "). Try again later.", call. = FALSE)
  if (r$status == 124L) stop("The run was stopped after ", timeout_seconds, " seconds.", call. = FALSE)
  if (r$status != 0L || !file.exists(file.path(wd, "output.txt")))
    stop("OpenMalaria stopped with status ", r$status, ": ",
         paste(utils::tail(log, 8), collapse = " | "), call. = FALSE)
  lines <- readLines(file.path(wd, "output.txt"), warn = FALSE)
  cts <- file.path(wd, "ctsout.txt")
  list(output = .om_read_output(lines), output_file = lines,
       ctsout_file = if (file.exists(cts)) readLines(cts, warn = FALSE) else NULL,
       seconds = secs, messages = utils::tail(log, 20))
}

#' Run an OpenMalaria scenario
#'
#' Runs the OpenMalaria individual-based malaria simulator (schema 49) on a
#' bundled scenario or on a scenario supplied as XML, and returns the survey
#' outputs.
#'
#' @param scenario Name of a bundled scenario; see [openmalaria_scenarios()].
#'   Ignored when `scenario_xml` is given.
#' @param scenario_xml A complete OpenMalaria schema-49 scenario as one string.
#' @param seed Optional random seed (sets `computationParameters/@iseed`).
#' @param pop_size Optional simulated population size (sets
#'   `demography/@popSize`), at most 100,000.
#' @param annual_eir Optional annual entomological inoculation rate (sets
#'   `entomology/@scaledAnnualEIR`, which rescales the scenario's seasonal
#'   EIR to this annual total).
#' @param remove_interventions If `TRUE`, replaces the scenario's
#'   `<interventions>` block with an empty one (case management in
#'   `<healthSystem>` is kept), to give a no-intervention comparison.
#' @param output `"totals"` (each measure summed over all age groups and the
#'   selected surveys, and the mean per survey), `"by_survey"` (one row per
#'   survey, each measure summed over age groups) or `"full"` (every row of
#'   the engine's output: survey, group, measure, value).
#' @param measures Optional measure names (e.g. `"nUncomp"`) or codes to keep.
#' @param surveys Optional first and last survey number to keep.
#' @param timeout_seconds Time limit for the engine run.
#' @return A list with the engine and scenario details, run time, and results.
#' @export
openmalaria_run <- function(scenario = "example", scenario_xml = NULL, seed = NULL, pop_size = NULL,
                            annual_eir = NULL, remove_interventions = FALSE,
                            output = c("totals", "by_survey", "full"), measures = NULL,
                            surveys = NULL, timeout_seconds = 1800) {
  output <- match.arg(output)
  whole <- function(x, name, lo, hi) {
    if (is.null(x)) return(NULL)
    x <- suppressWarnings(as.numeric(x))
    if (length(x) != 1L || is.na(x) || x != round(x) || x < lo || x > hi)
      stop(name, " must be a whole number from ", lo, " to ", format(hi, big.mark = ","), ".", call. = FALSE)
    x
  }
  seed <- whole(seed, "seed", 0, 2147483647)
  pop_size <- whole(pop_size, "pop_size", 1, .om_max_pop)
  if (!is.null(annual_eir)) {
    annual_eir <- suppressWarnings(as.numeric(annual_eir))
    if (length(annual_eir) != 1L || is.na(annual_eir) || annual_eir <= 0 || annual_eir > 5000)
      stop("annual_eir must be a number above 0 and at most 5000 infectious bites per person per year.", call. = FALSE)
  }
  remove_interventions <- .om_flag(remove_interventions, "remove_interventions")
  timeout_seconds <- whole(timeout_seconds, "timeout_seconds", 1, 3600)
  if (!is.null(surveys)) {
    surveys <- suppressWarnings(as.numeric(unlist(surveys)))
    if (length(surveys) != 2L || anyNA(surveys) || surveys[1] < 1 || surveys[2] < surveys[1])
      stop("surveys must be two numbers: the first and last survey to keep.", call. = FALSE)
  }
  user_xml <- !is.null(scenario_xml)
  xml <- if (user_xml) scenario_xml else .om_scenario_xml(scenario)
  xml <- .om_prepare_xml(xml, seed = seed, pop_size = pop_size, annual_eir = annual_eir,
                         remove_interventions = remove_interventions)
  tab <- .om_measures()
  if (!is.null(measures)) {
    measures <- as.character(unlist(measures))
    num <- suppressWarnings(as.numeric(measures))
    codes <- ifelse(is.na(num), tab$code[match(measures, tab$name)], num)
    if (anyNA(codes)) stop("Unknown measure(s): ", paste(measures[is.na(codes)], collapse = ", "),
                           ". See openmalaria_measures().", call. = FALSE)
  }
  run <- .om_run_xml(xml, timeout_seconds)
  d <- run$output
  n_surveys_all <- length(unique(d$survey))
  if (!is.null(measures)) d <- d[d$code %in% codes, , drop = FALSE]
  if (!is.null(surveys)) d <- d[d$survey >= surveys[1] & d$survey <= surveys[2], , drop = FALSE]
  d$measure <- tab$name[match(d$code, tab$code)]
  d$measure[is.na(d$measure)] <- paste0("code_", d$code[is.na(d$measure)])
  n_surv <- length(unique(d$survey))
  meas_order <- unique(d[order(d$code), c("code", "measure")])
  results <- switch(output,
    totals = {
      s <- tapply(d$value, d$code, sum)
      data.frame(measure = meas_order$measure, code = meas_order$code,
                 sum = as.numeric(s[as.character(meas_order$code)]),
                 mean_per_survey = as.numeric(s[as.character(meas_order$code)]) / n_surv,
                 stringsAsFactors = FALSE)
    },
    by_survey = {
      if (n_surv > .om_max_survey_rows)
        stop("The run has ", n_surv, " surveys; by_survey returns at most ", .om_max_survey_rows,
             ". Use 'surveys' to select a range.", call. = FALSE)
      agg <- stats::aggregate(value ~ survey + measure, data = d, FUN = sum)
      w <- stats::reshape(agg, idvar = "survey", timevar = "measure", direction = "wide")
      names(w) <- sub("^value\\.", "", names(w))
      w <- w[order(w$survey), c("survey", intersect(meas_order$measure, names(w))), drop = FALSE]
      rownames(w) <- NULL
      w
    },
    full = {
      if (nrow(d) > .om_max_full_rows)
        stop("The output has ", nrow(d), " rows; full output returns at most ", .om_max_full_rows,
             ". Use 'measures' or 'surveys' to select fewer.", call. = FALSE)
      d <- d[order(d$code, d$survey, d$group), c("survey", "group", "measure", "code", "value")]
      rownames(d) <- NULL
      d
    })
  sc_name <- if (user_xml) "user supplied" else scenario
  list(
    engine = list(name = "OpenMalaria", version = .om_engine_info$version, commit = .om_engine_info$commit,
                  release_sha256 = .om_engine_files$release$sha256, source = .om_engine_info$source,
                  licence = .om_engine_info$licence),
    scenario = list(name = sc_name,
                    description = if (user_xml) NULL else .om_scenarios$description[.om_scenarios$scenario == scenario],
                    seed = attr(xml, "seed"), pop_size = attr(xml, "pop_size"),
                    annual_eir = annual_eir, remove_interventions = remove_interventions),
    run_seconds = run$seconds,
    n_surveys = n_surveys_all,
    surveys_kept = if (is.null(surveys)) c(1, n_surveys_all) else surveys,
    output = output,
    results = results,
    engine_messages = run$messages,
    notes = c(
      "One stochastic run; the same seed and scenario give the same output. Use several seeds to see run-to-run variation.",
      "Survey numbers count the reported surveys in time order, as set by <surveyTime> in the scenario.",
      "Group is the age group in the scenario's <monitoring><ageGroup> (or the vector species, drug or genotype for those measures); totals and by_survey sum over groups.",
      "Measure names and codes: https://github.com/OpenMalaria-Org/openmalaria/wiki/MonitoringOptions"))
}

#' OpenMalaria survey measures
#'
#' @return A data frame of measure names, codes and kinds, from
#'   `model/mon/OutputMeasures.h` at OpenMalaria tag schema-49.0.
#' @export
openmalaria_measures <- function() {
  m <- .om_measures()
  m[m$kind != "obsolete", ]
}

.om_flag <- function(x, name) {
  if (is.logical(x) && length(x) == 1L && !is.na(x)) return(x)
  v <- tolower(trimws(as.character(x)))
  if (length(v) == 1L && v %in% c("true", "yes", "1")) return(TRUE)
  if (length(v) == 1L && v %in% c("false", "no", "0")) return(FALSE)
  stop(name, " must be true or false.", call. = FALSE)
}
