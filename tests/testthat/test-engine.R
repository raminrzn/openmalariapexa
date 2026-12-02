# Runs the real engine; needs Linux x86-64 and internet access, so it only
# runs when OPENMALARIAPEXA_ENGINE_TESTS=true.
test_that("the engine reproduces the repository's reference outputs", {
  skip_if_not(identical(Sys.getenv("OPENMALARIAPEXA_ENGINE_TESTS"), "true"))
  v <- openmalaria_validate()
  expect_true(v$all_pass)
  expect_true(v$seed_check$changes_with_seed)
})

test_that("off Linux the engine is refused with a clear message", {
  skip_if(identical(Sys.info()[["sysname"]], "Linux"))
  expect_error(openmalaria_engine(), "Linux x86-64")
})
