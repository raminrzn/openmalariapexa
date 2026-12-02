xml_of <- function(s) openmalariapexa:::.om_scenario_xml(s)
prep <- openmalariapexa:::.om_prepare_xml
attr_of <- function(xml, element, attr) {
  tag <- regmatches(xml, regexpr(paste0("<", element, "\\b[^>]*>"), xml, perl = TRUE))
  sub(paste0('.*\\b', attr, '="([^"]*)".*'), "\\1", tag)
}

test_that("bundled files match the upstream files recorded with their SHA-256", {
  rec <- utils::read.csv(system.file("extdata", "upstream_files.csv", package = "openmalariapexa"))
  for (i in seq_len(nrow(rec))) {
    f <- system.file(rec$file[i], package = "openmalariapexa")
    expect_true(nzchar(f), info = rec$file[i])
    if (grepl("\\.gz$", f)) {
      tmp <- tempfile(); con <- gzfile(f, "rb")
      writeBin(readBin(con, "raw", 1e8), tmp); close(con)
      expect_identical(digest::digest(file = tmp, algo = "sha256"), rec$sha256[i], info = rec$file[i])
    } else if (grepl("\\.xml$", f)) {
      expect_identical(digest::digest(file = f, algo = "sha256"), rec$sha256[i], info = rec$file[i])
    }
  }
})

test_that("scenarios are listed and unknown names are refused", {
  s <- openmalaria_scenarios()
  expect_setequal(s$scenario, c("example", "no_interventions", "irs", "itns", "base_model_gvi"))
  expect_error(xml_of("nope"), "Unknown scenario")
})

test_that("overrides change only the named attribute", {
  x <- xml_of("example")
  y <- prep(x, seed = 7, pop_size = 100000, annual_eir = 35.5)
  expect_identical(attr_of(y, "computationParameters", "iseed"), "7")
  expect_identical(attr_of(y, "demography", "popSize"), "100000")
  expect_identical(attr_of(y, "entomology", "scaledAnnualEIR"), "35.5")
  expect_equal(attr(y, "seed"), 7)
  expect_equal(attr(y, "pop_size"), 100000)
  # Everything else is unchanged.
  strip <- function(z) gsub('(iseed|popSize|scaledAnnualEIR)="[^"]*"', "", as.vector(z))
  expect_identical(strip(y), strip(prep(x)))
  # NoInterv has no scaledAnnualEIR: it is added.
  z <- prep(xml_of("no_interventions"), annual_eir = 10)
  expect_identical(attr_of(z, "entomology", "scaledAnnualEIR"), "10")
  expect_match(attr_of(z, "entomology", "name"), "Namawala")
})

test_that("the schema location points at scenario_49.xsd", {
  y <- prep(xml_of("no_interventions"))
  expect_match(y, 'xsi:schemaLocation="http://openmalaria.org/schema/scenario_49 scenario_49.xsd"', fixed = TRUE)
})

test_that("remove_interventions empties the interventions block only", {
  x <- xml_of("irs")
  y <- prep(x, remove_interventions = TRUE)
  expect_match(y, '<interventions name="No interventions"/>', fixed = TRUE)
  expect_false(grepl("<deploy ", y))
  expect_match(y, "<healthSystem>", fixed = TRUE)
  expect_match(y, "</entomology>", fixed = TRUE)
  # Already empty: unchanged apart from the name.
  z <- prep(xml_of("no_interventions"), remove_interventions = TRUE)
  expect_identical(as.vector(z), as.vector(prep(xml_of("no_interventions"))))
})

test_that("bad scenarios are refused", {
  x <- xml_of("example")
  expect_error(prep(sub('schemaVersion="49"', 'schemaVersion="48"', x)), "schema version 49")
  expect_error(prep(paste('<!DOCTYPE x [<!ENTITY e SYSTEM "file:///etc/passwd">]>', x)), "DOCTYPE")
  expect_error(prep("<foo/>"), "not an OpenMalaria scenario")
  expect_error(prep(sub('popSize="2000"', 'popSize="200000"', x)), "at most 100,000")
  expect_error(openmalaria_run(seed = -1), "seed must be")
  expect_error(openmalaria_run(pop_size = 1.5), "pop_size must be")
  expect_error(openmalaria_run(annual_eir = 0), "annual_eir must be")
  expect_error(openmalaria_run(surveys = c(5, 2)), "surveys must be")
  expect_error(openmalaria_run(measures = "notAMeasure", scenario = "example"), "Unknown measure|Linux")
})
