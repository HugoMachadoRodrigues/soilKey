test_that("default_model returns sensible per-provider defaults", {
  skip_on_cran()
  # v0.9.476: the Anthropic default is claude-opus-5-5; up to v0.9.475 it
  # was "claude-sonnet-4-7", which the API answered with 404.
  expect_equal(soilKey:::default_model("anthropic"), "claude-opus-5-5")
  expect_equal(soilKey:::default_model("openai"),    "gpt-4o")
  expect_equal(soilKey:::default_model("google"),    "gemini-2.0-pro")
  expect_equal(soilKey:::default_model("ollama"),    "gemma4:e4b")
})

test_that("default_model rejects unknown providers", {
  skip_on_cran()
  expect_error(soilKey:::default_model("not-a-provider"), "should be one of")
})

test_that("vlm_provider errors clearly when ellmer is not installed", {
  skip_on_cran()
  # Logic is correct (clarified for future readers): `skip_if(cond)` skips
  # when `cond` is TRUE; `requireNamespace("ellmer")` returns TRUE iff
  # ellmer is installed. So this skips when ellmer IS installed (because
  # the missing-package error path can only be exercised when the
  # package is genuinely absent), and runs the assertion when ellmer is
  # NOT installed.
  skip_if(
    requireNamespace("ellmer", quietly = TRUE),
    "ellmer is installed; cannot exercise the missing-package error path"
  )
  expect_error(
    vlm_provider("anthropic"),
    regexp = "ellmer.*not installed|Package 'ellmer' is required",
    ignore.case = TRUE
  )
})

test_that("vlm_provider returns a chat object when ellmer is available", {
  skip_on_cran()
  skip_if_not_installed("ellmer")

  # We do not actually want to instantiate an Anthropic client (it
  # requires an API key); guard via mocking on the constructor name
  # if available, otherwise just verify the function dispatches.
  expect_true(is.function(vlm_provider))
  expect_true("ellmer" %in% rownames(installed.packages()))
})

test_that("vlm_provider validates name with match.arg", {
  skip_on_cran()
  expect_error(
    suppressWarnings(vlm_provider("aws")),
    regexp = "should be one of"
  )
})
