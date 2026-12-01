# v0.9.470: plot_key_path() and plot_profile(), moved from the book.

test_that("plot_key_path() draws the path of any key as a ggplot", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  p <- make_ferralsol_canonical()
  for (f in list(classify_wrb2022, classify_usda, classify_sibcs, classify_fao1988,
                 classify_cssc3)) {
    g <- plot_key_path(f(p, on_missing = "silent"), title = "path")
    expect_s3_class(g, "ggplot")
    expect_silent(ggplot2::ggplot_build(g))
  }
})

test_that("the rows of the path fold long runs of failures and mark the open tests", {
  skip_on_cran()
  r <- classify_wrb2022(make_ferralsol_canonical(), on_missing = "silent")
  k <- key_trace_table(r)
  rows <- soilKey:::.key_path_rows(r, fold_after = 100L)
  expect_equal(nrow(rows), nrow(k))
  expect_equal(sum(rows$status == "undecided"), sum(k$status == "undecided"))
  u <- soilKey:::.key_path_rows(classify_usda(make_ferralsol_canonical(), on_missing = "silent"),
                                fold_after = 1L)
  expect_true(any(u$status == "ruled out"))
  expect_true(nrow(u) < nrow(key_trace_table(
    classify_usda(make_ferralsol_canonical(), on_missing = "silent"))))
  # a class that passes and is selected is drawn once, as selected
  expect_false(any(duplicated(paste(u$phase, u$code)[u$status %in% c("passed", "selected")])))
})

test_that("plot_key_path() says so when there is no trace", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  expect_error(plot_key_path(list()), "trace")
})

test_that("plot_profile() draws a profile, colours recorded or not, and restores par()", {
  skip_on_cran()
  skip_if_not_installed("aqp")
  f <- tempfile(fileext = ".pdf")
  grDevices::pdf(f)
  on.exit({grDevices::dev.off(); unlink(f)})
  before <- graphics::par("mar")
  expect_null(plot_profile(make_ferralsol_canonical(), label = "Ferralsol"))
  expect_equal(graphics::par("mar"), before)
  p <- make_ferralsol_canonical()
  p$horizons$munsell_hue_moist[2] <- NA
  expect_null(plot_profile(p))
  p$horizons$munsell_hue_moist[] <- NA
  expect_null(plot_profile(p))
  expect_error(plot_profile(1), "PedonRecord")
})

test_that("a recorded colour with no RGB value is grey and the others keep theirs", {
  skip_on_cran()
  skip_if_not_installed("aqp")
  p <- make_ferralsol_canonical()
  p$horizons$munsell_hue_moist[2] <- "99ZZ"
  h <- p$horizons
  expect_true(is.na(suppressWarnings(
    aqp::munsell2rgb(h$munsell_hue_moist[2], h$munsell_value_moist[2],
                     h$munsell_chroma_moist[2]))))
  drawn <- NULL
  testthat::local_mocked_bindings(
    plotSPC = function(x, ...) { drawn <<- aqp::horizons(x); invisible(NULL) },
    .package = "aqp")
  f <- tempfile(fileext = ".pdf")
  grDevices::pdf(f)
  on.exit({grDevices::dev.off(); unlink(f)})
  suppressWarnings(plot_profile(p))
  ord <- order(drawn$top_cm)
  expect_equal(drawn$soil_colour[ord][2], "#bdbdbd")
  valid <- aqp::munsell2rgb(h$munsell_hue_moist[-2], h$munsell_value_moist[-2],
                            h$munsell_chroma_moist[-2])
  expect_equal(drawn$soil_colour[ord][-2], valid)
  expect_false("#bdbdbd" %in% valid)
})
