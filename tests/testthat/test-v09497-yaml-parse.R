# v0.9.497: every YAML file shipped in inst/ must parse. The readings file of
# the CPCS 1967 key had unescaped double quotes inside a double-quoted string
# (0.9.495), so yaml::read_yaml() stopped on it.

test_that("every YAML file in the installed package parses", {
  skip_if_not_installed("yaml")
  root <- system.file(package = "soilKey")
  files <- list.files(root, pattern = "[.]ya?ml$", recursive = TRUE,
                      full.names = TRUE)
  expect_gt(length(files), 0)
  for (f in files) {
    res <- tryCatch({ yaml::read_yaml(f); NULL },
                    error = function(e) conditionMessage(e))
    expect_null(res, label = basename(dirname(f)))
  }
})

test_that("the CPCS 1967 readings file reads with its 54 readings", {
  f <- system.file("rules", "cpcs1967", "readings.yaml", package = "soilKey")
  expect_true(nzchar(f))
  y <- yaml::read_yaml(f)
  expect_length(y$readings, 54)
})
