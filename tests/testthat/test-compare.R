ref_lines <- function(kind, id) {
  con <- gzfile(system.file("reference", paste0(kind, id, ".txt.gz"), package = "openmalariapexa"), "rt")
  on.exit(close(con))
  readLines(con)
}
cmp_out <- openmalariapexa:::.om_compare_output
cmp_cts <- openmalariapexa:::.om_compare_ctsout

test_that("an output compared with itself passes", {
  e <- ref_lines("output", "NoInterv")
  r <- cmp_out(e, e)
  expect_true(r$pass)
  expect_true(r$identical_file)
  expect_equal(r$expected_rows, length(e))
})

test_that("differences are judged as util/compareOutput.py does", {
  e <- ref_lines("output", "IRS30")
  p <- strsplit(e, "\t")
  v <- as.numeric(vapply(p, `[`, "", 4))
  i <- which(v > 10)[1]
  small <- e; small[i] <- paste(c(p[[i]][1:3], format(v[i] * (1 + 5e-7), digits = 15)), collapse = "\t")
  big <- e; big[i] <- paste(c(p[[i]][1:3], format(v[i] * 1.001, digits = 15)), collapse = "\t")
  expect_true(cmp_out(small, e)$pass)
  expect_false(cmp_out(small, e)$identical_file)
  expect_false(cmp_out(big, e)$pass)
  expect_equal(cmp_out(big, e)$differing, 1)
  expect_false(cmp_out(e[-1], e)$pass)
  expect_equal(cmp_out(e[-1], e)$missing_from_output, 1)
  # Row order does not matter.
  expect_true(cmp_out(rev(e), e)$pass)
})

test_that("ctsout is compared by column sums", {
  e <- ref_lines("ctsout", "2ITNs")
  expect_true(cmp_cts(e, e)$pass)
  hdr <- which(!grepl("^[0-9.eE+-]+(\t[0-9.eE+-]+)*$", e))
  body <- setdiff(seq_along(e), hdr)
  shifted <- e
  shifted[body[2]] <- paste(as.numeric(strsplit(e[body[2]], "\t")[[1]]) * 1.01, collapse = "\t")
  expect_false(cmp_cts(shifted, e)$pass)
  expect_false(cmp_cts(NULL, e)$pass)
})

test_that("measure names and codes are read from OutputMeasures.h", {
  m <- openmalariapexa:::.om_measures()
  expect_false(anyDuplicated(m$code) > 0)
  expect_equal(m$code[match(c("nHost", "nPatent", "nUncomp", "nSevere", "nDirDeaths", "simulatedEIR"), m$name)],
               c(0, 3, 14, 15, 19, 36))
  expect_false(any(openmalaria_measures()$kind == "obsolete"))
})

test_that("the entry point dispatches actions", {
  expect_setequal(model_run(action = "scenarios")$scenario,
                  c("example", "no_interventions", "irs", "itns", "base_model_gvi"))
  expect_true("nUncomp" %in% model_run(list(action = "measures"))$name)
  expect_match(model_run(action = "fly")$error, "Unknown action")
  expect_match(model_run(scenario = "nope")$error, "Unknown scenario")
})
