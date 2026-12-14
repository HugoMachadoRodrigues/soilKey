# v0.9.515 (Hugo, 2026-12-14, MATH_FINDINGS items 4 and 18).
#   item 4  -- harmonize_to_gsm(): a text column gives a slice a class only
#              when the horizons that record a value cover more than half of
#              the slice (the part the profile reaches); otherwise NA. Among
#              the recorded parts the class is the thickness-weighted mode.
#   item 18 -- the provenance note of a prediction by models passed in by the
#              user says "user model"; the interval stays a fixed-width
#              normal interval from RMSE_CV.

# ---- item 4: harmonize_to_gsm(), categorical mode ---------------------------

test_that("item 4: a slice gets a class only when recorded values cover most of it", {
  mb <- .modal_by_overlap
  # the finding: Bt2 enters the 100-200 cm slice by 5 cm with common clay
  # films, the C fills the next 45 cm with nothing recorded
  expect_identical(mb(c("common", NA), c(60, 105), c(105, 150), c(100, 200)),
                   NA_character_)
  # two values over 30 cm each and 40 cm with nothing recorded: 60 of 100 cm
  # recorded, a tie between the two goes to the uppermost (the v0.9.499 rule
  # gave NA, the leading 30 cm not exceeding the 40 cm not recorded)
  expect_identical(mb(c("x", "y", NA), c(0, 30, 60), c(30, 60, 100), c(0, 100)), "x")
  expect_identical(mb(c("y", "x", NA), c(0, 30, 60), c(30, 60, 100), c(0, 100)), "y")
  # the mode is weighted by thickness among the recorded parts
  expect_identical(mb(c("x", "y", NA), c(0, 20, 60), c(20, 60, 100), c(0, 100)), "y")
  # exactly half recorded: NA (more than half is needed)
  expect_identical(mb(c("x", NA), c(0, 10), c(10, 20), c(0, 20)), NA_character_)
  expect_identical(mb(c("x", NA), c(0, 11), c(11, 20), c(0, 20)), "x")
  # empty strings count as not recorded
  expect_identical(mb(c("x", ""), c(0, 9), c(9, 20), c(0, 20)), NA_character_)
  # depth below the deepest horizon is not counted (40 of 50 cm recorded)
  expect_identical(mb(c("C", NA), c(100, 140), c(140, 150), c(100, 200)), "C")
  # nor depth above the uppermost horizon
  expect_identical(mb(c("A", NA), c(10, 25), c(25, 30), c(0, 30)), "A")
  # a gap between horizons counts as depth with no value (20 of 50 cm)
  expect_identical(mb(c("x", "x"), c(0, 40), c(10, 50), c(0, 50)), NA_character_)
  # one value per slice, slice by slice (a: 10 of 15 cm; then 0 of 15)
  expect_identical(mb(c("a", NA, "b"), c(0, 10, 30), c(10, 30, 60), c(0, 15, 30, 60)),
                   c("a", NA_character_, "b"))
})

test_that("item 4: the field profile of the preparation chapter", {
  skip_if_not_installed("mpspline2")
  horizons <- data.frame(designation = c("Ap", "E", "Bt1", "Bt2", "C"),
    top_cm = c(0, 18, 35, 60, 105), bottom_cm = c(18, 35, 60, 105, 150),
    munsell_hue_moist = c("10YR", "10YR", "7.5YR", "7.5YR", "10YR"),
    munsell_value_moist = c(3, 5, 4, 4, 5), munsell_chroma_moist = c(3, 3, 4, 4, 4),
    sand_pct = c(45, 47, 33, 34, 44), silt_pct = c(37, 38, 32, 33, 36),
    clay_pct = c(18, 15, 35, 33, 20), oc_pct = c(1.4, 0.5, 0.4, 0.3, 0.1),
    ph_h2o = c(6.2, 6.3, 6.5, 6.8, 7.2), cec_cmol = c(14, 9, 22, 20, 12),
    bs_pct = c(75, 72, 82, 88, 95), clay_films_amount = c(NA, NA, "common", "common", NA),
    structure_type = c("granular", "platy", "subangular blocky", "subangular blocky", "massive"))
  field <- PedonRecord$new(site = list(id = "my-profile", country = "CH", lat = 47.1, lon = 8.4),
                           horizons = horizons)
  sl <- harmonize_to_gsm(list(field), verbose = FALSE)[[1]]$horizons
  expect_identical(sl$clay_films_amount,
                   c(NA, NA, NA, "common", "common", NA))
  expect_identical(sl$designation, c("Ap", "Ap", "E", "Bt1", "Bt2", "C"))
  expect_identical(sl$structure_type[6], "massive")

  # the clay films recorded only in the Bt1: the 60-100 cm slice (Bt2 with
  # nothing recorded) is NA, the 30-60 cm one keeps "common" (25 of 30 cm)
  horizons$clay_films_amount <- c(NA, NA, "common", NA, NA)
  f2 <- PedonRecord$new(site = list(id = "my-profile-2"), horizons = horizons)
  s2 <- harmonize_to_gsm(list(f2), verbose = FALSE)[[1]]$horizons
  expect_identical(s2$clay_films_amount, c(NA, NA, NA, "common", NA, NA))
})

# ---- item 18: spectra --------------------------------------------------------

.v515_lib <- function(n = 80L, source_label = NULL) {
  set.seed(515)
  wl <- seq(400, 2400, by = 20)
  X <- matrix(stats::runif(n * length(wl), 0.1, 0.6), n,
              dimnames = list(paste0("s", seq_len(n)), wl))
  clay <- seq(5, 60, length.out = n)
  X[, 30] <- X[, 30] + clay / 200
  meta <- data.frame(id = rownames(X), clay_pct = clay + stats::rnorm(n))
  args <- list(X, meta, verbose = FALSE)
  if (!is.null(source_label)) args$source_label <- source_label
  do.call(read_spectral_library, args)
}

.v515_pedon <- function(lib) {
  PedonRecord$new(site = list(id = "v515-spec"),
                  horizons = data.frame(top_cm = c(0, 20), bottom_cm = c(20, 50),
                                        clay_pct = NA_real_),
                  spectra = list(vnir = unname(lib$Xr[1:2, , drop = FALSE])))
}

.v515_notes <- function(p)
  p$provenance$notes[p$provenance$source == "predicted_spectra"]

test_that("item 18: the model label says the model is the user's", {
  lab <- .spectral_model_label
  expect_identical(lab(list(clay_pct = list(library_source = "OSSL ICRAF-ISRIC")), "clay_pct"),
                   "user model trained on OSSL ICRAF-ISRIC")
  m <- list(clay_pct = list()); attr(m, "library_source") <- "OSSL v1.2 europe"
  expect_identical(lab(m, "clay_pct"), "user model trained on OSSL v1.2 europe")
  expect_identical(lab(list(clay_pct = list(library_source = "user library")), "clay_pct"),
                   "user model")
  expect_identical(lab(list(clay_pct = list()), "clay_pct"), "user model")
  expect_identical(lab(list(clay_pct = "not a list"), "clay_pct"), "user model")
})

test_that("item 18: notes of predictions by models passed in", {
  skip_on_cran()
  skip_if_not_installed("pls")
  lib <- .v515_lib(source_label = "OSSL ICRAF-ISRIC")
  m <- train_pls_from_ossl(lib, properties = "clay_pct", ncomp_max = 4L,
                           verbose = FALSE)
  p <- predict_from_spectra(.v515_pedon(lib), models = m, verbose = FALSE)
  notes <- .v515_notes(p)
  expect_length(notes, 2L)
  expect_true(all(grepl("^user model trained on OSSL ICRAF-ISRIC/pretrained; PI95=\\[",
                        notes)))
  expect_false(any(grepl("^OSSL", notes)))
  expect_false(any(grepl("global", notes)))

  # trained on a library with no label, or with no record of its library
  m2 <- train_pls_from_ossl(.v515_lib(), properties = "clay_pct",
                            ncomp_max = 4L, verbose = FALSE)
  p2 <- predict_from_spectra(.v515_pedon(lib), models = m2, verbose = FALSE)
  expect_true(all(grepl("^user model/pretrained; PI95=", .v515_notes(p2))))
  m3 <- m2; m3$clay_pct$library_source <- NULL; attr(m3, "library_source") <- NULL
  p3 <- fill_from_spectra(.v515_pedon(lib), method = "pretrained", ossl_models = m3,
                          properties = "clay_pct", verbose = FALSE)
  expect_true(all(grepl("^user model/pretrained; PI95=", .v515_notes(p3))))

})

test_that("v0.9.515: synthetic predictor survives a seed near integer.max", {
  f <- get(".predict_synthetic", envir = asNamespace("soilKey"))
  testthat::local_mocked_bindings(
    .seed_from_matrix = function(X) .Machine$integer.max - 5L,
    .package = "soilKey")
  X <- matrix(runif(20), nrow = 2)
  expect_no_error(f(X, c("clay_pct", "sand_pct"), "global", 5L, "mbl"))
})
