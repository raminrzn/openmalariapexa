.om_vars <- c("action", "scenario", "scenario_xml", "seed", "pop_size", "annual_eir",
              "remove_interventions", "output", "measures", "surveys", "timeout_seconds")
.om_alias <- c(xml = "scenario_xml", scenario_text = "scenario_xml", iseed = "seed",
               popsize = "pop_size", population = "pop_size", population_size = "pop_size",
               eir = "annual_eir", scaled_annual_eir = "annual_eir", no_interventions = "remove_interventions",
               measure = "measures", survey_range = "surveys", timeout = "timeout_seconds")

#' OpenMalaria (ModelsCloud entry point)
#'
#' `action` selects what to do: `"run"` (default) runs a scenario with
#' [openmalaria_run()]; `"validate"` runs [openmalaria_validate()];
#' `"scenarios"` lists the bundled scenarios; `"measures"` lists the survey
#' measures. An error is returned as `list(error = message)`.
#'
#' @param ... The input fields as named arguments, or one unnamed list.
#' @param model_input Named list of inputs; see [openmalaria_run()].
#' @return See [openmalaria_run()].
#' @export
model_run <- function(..., model_input = NULL) {
  dots <- list(...)
  if (is.null(model_input) && length(dots) == 1L && is.null(names(dots)) && is.list(dots[[1]])) {
    model_input <- dots[[1]]
    dots <- list()
  }
  args <- .om_normalize(model_input, dots, .om_vars, .om_alias)
  if (is.null(args)) args <- list()
  action <- if (is.null(args$action)) "run" else tolower(as.character(args$action))
  args$action <- NULL
  if (!is.null(args$scenario)) args$scenario <- as.character(args$scenario)
  if (!is.null(args$output)) args$output <- as.character(args$output)
  # Errors are returned as {"error": message}: the platform otherwise reports
  # only "status code 400", which hides problems in the scenario XML.
  tryCatch(switch(action,
                  run = do.call(openmalaria_run, args),
                  validate = openmalaria_validate(),
                  scenarios = openmalaria_scenarios(),
                  measures = openmalaria_measures(),
                  stop("Unknown action '", action, "'. Use run, validate, scenarios or measures.", call. = FALSE)),
           error = function(e) list(error = conditionMessage(e)))
}

#' Example inputs
#' @param n Optional number of rows.
#' @param ... Ignored.
#' @export
get_sample_input <- function(n = NULL, ...) {
  rows <- list(get_default_input(),
               list(scenario = "example", remove_interventions = TRUE),
               list(scenario = "example", seed = 2, measures = c("nUncomp", "nSevere", "nPatent"),
                    surveys = c(367, 1461), output = "totals"),
               list(action = "validate"))
  if (!is.null(n)) rows <- utils::head(rows, n)
  rows
}

#' Default input: the release example scenario
#' @param ... Ignored.
#' @export
get_default_input <- function(...) {
  list(scenario = "example")
}
