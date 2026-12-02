# Bundled scenarios (inst/scenarios). All come from OpenMalaria tag
# schema-49.0; see inst/extdata/upstream_files.csv for sources and SHA-256.
.om_scenarios <- data.frame(
  scenario = c("example", "no_interventions", "irs", "itns", "base_model_gvi"),
  file = c("example_scenario.xml", "scenarioNoInterv.xml", "scenarioIRS30.xml",
           "scenario2ITNs.xml", "scenarioModelNameNoOverrides.xml"),
  reference = c(NA, "NoInterv", "IRS30", "2ITNs", "ModelNameNoOverrides"),
  description = c(
    paste("Release example scenario: built-in calibrated 'base' model; Ifakara demography,",
          "2,000 people; Namawala entomology scaled to an annual EIR of 20; a generic vector",
          "intervention (GVI) at 70% coverage from 2005-01-01; DecisionTree5Day case",
          "management; surveys every 5 days, 2000-2020."),
    paste("Repository test scenario (baseline): no interventions; Ifakara demography,",
          "100 people; Namawala entomology; quarterly surveys over 20 years."),
    paste("Repository test scenario (intervention): Rachuonyo demography, 979 people;",
          "Nyanza entomology; IRS raised in steps from 5.8% to 69.3% coverage, nets for",
          "infants at 67.7% coverage, mass drug administration to a sub-population."),
    paste("Repository test scenario (intervention): as 'irs' with a second ITN type",
          "deployed at 50% coverage."),
    paste("Repository test scenario: the release example scenario with 10 people",
          "(built-in 'base' model).")),
  stringsAsFactors = FALSE)

#' Bundled OpenMalaria scenarios
#'
#' @return A data frame with the scenario name, file, whether a repository
#'   reference output exists, and a short description.
#' @export
openmalaria_scenarios <- function() {
  out <- .om_scenarios
  out$reference_output <- !is.na(out$reference)
  out[, c("scenario", "description", "reference_output")]
}

.om_scenario_xml <- function(scenario) {
  i <- match(scenario, .om_scenarios$scenario)
  if (is.na(i)) stop("Unknown scenario '", scenario, "'. Use one of: ",
                     paste(.om_scenarios$scenario, collapse = ", "), ".", call. = FALSE)
  f <- system.file("scenarios", .om_scenarios$file[i], package = "openmalariapexa", mustWork = TRUE)
  paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}

.om_max_pop <- 100000L
.om_max_xml_bytes <- 2e6

# Checks a schema-49 scenario and applies the optional overrides by editing
# single attributes, so the rest of the scenario is left exactly as given.
.om_prepare_xml <- function(xml, seed = NULL, pop_size = NULL, annual_eir = NULL,
                            remove_interventions = FALSE) {
  if (!is.character(xml) || length(xml) != 1L || !nzchar(xml)) stop("scenario_xml must be one string.", call. = FALSE)
  if (nchar(xml, type = "bytes") > .om_max_xml_bytes) stop("scenario_xml is larger than 2 MB.", call. = FALSE)
  if (grepl("<!DOCTYPE|<!ENTITY", xml, ignore.case = TRUE))
    stop("scenario_xml must not contain a DOCTYPE or ENTITY declaration.", call. = FALSE)
  if (!grepl("<om:scenario\\b", xml)) stop("scenario_xml is not an OpenMalaria scenario (no <om:scenario> element).", call. = FALSE)
  ver <- regmatches(xml, regexpr('schemaVersion="[0-9]+"', xml))
  if (!length(ver) || ver != 'schemaVersion="49"')
    stop("This service runs OpenMalaria schema version 49; the scenario has ",
         if (length(ver)) ver else "no schemaVersion", ". Update it to schema 49 first.", call. = FALSE)
  # The schema file is supplied as scenario_49.xsd.
  xml <- sub('(xsi:schemaLocation="[^"]*?)[^"/ ]*\\.xsd"', '\\1scenario_49.xsd"', xml, perl = TRUE)
  set_attr <- function(xml, element, attr, value, add = FALSE) {
    value <- format(value, scientific = FALSE, trim = TRUE, digits = 15)
    tag_re <- paste0("<", element, "\\b[^>]*>")
    pos <- regexpr(tag_re, xml, perl = TRUE)
    if (pos < 0) stop("The scenario has no <", element, "> element, so ", attr, " cannot be set.", call. = FALSE)
    tag <- regmatches(xml, pos)
    attr_re <- paste0("\\b", attr, '="[^"]*"')
    new <- if (grepl(attr_re, tag, perl = TRUE)) {
      sub(attr_re, paste0(attr, '="', value, '"'), tag, perl = TRUE)
    } else if (add) {
      sub(paste0("^<", element), paste0("<", element, " ", attr, '="', value, '"'), tag)
    } else stop("The <", element, "> element has no ", attr, " attribute.", call. = FALSE)
    regmatches(xml, pos) <- new
    xml
  }
  if (!is.null(seed)) xml <- set_attr(xml, "computationParameters", "iseed", seed, add = TRUE)
  if (!is.null(pop_size)) xml <- set_attr(xml, "demography", "popSize", pop_size)
  if (!is.null(annual_eir)) xml <- set_attr(xml, "entomology", "scaledAnnualEIR", annual_eir, add = TRUE)
  if (isTRUE(remove_interventions)) {
    xml <- sub("<interventions\\b[^>]*/>", '<interventions name="No interventions"/>', xml, perl = TRUE)
    xml <- sub("(?s)<interventions\\b[^>]*>.*?</interventions>", '<interventions name="No interventions"/>',
               xml, perl = TRUE)
  }
  pop <- regmatches(xml, regexpr('<demography\\b[^>]*\\bpopSize="[0-9]+"', xml, perl = TRUE))
  pop <- as.numeric(sub('.*popSize="([0-9]+)"', "\\1", pop))
  if (!length(pop)) stop("The scenario has no <demography popSize=...>.", call. = FALSE)
  if (pop > .om_max_pop) stop("popSize is ", format(pop, big.mark = ",", scientific = FALSE),
                             "; this service allows at most ",
                             format(.om_max_pop, big.mark = ",", scientific = FALSE), ".", call. = FALSE)
  attr(xml, "pop_size") <- pop
  seed_now <- regmatches(xml, regexpr('<computationParameters\\b[^>]*\\biseed="[^"]*"', xml, perl = TRUE))
  attr(xml, "seed") <- if (length(seed_now)) as.numeric(sub('.*iseed="([^"]*)"', "\\1", seed_now)) else NA
  xml
}
