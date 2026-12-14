# v0.9.499 (Hugo, 2026-12-09): items 9 and 10 (RP part) of the decisions of
# 2026-12-09, and the CSSC readings C2 and C3.
#   item 9  -- the provenance note of a spectral prediction names the library
#              or models that produced it; the fixed-width interval of the
#              PLS models is documented.
#   item 10 -- RP 2008: an Ae whose clay is not recorded is no longer dropped
#              silently from the poorest E or Ae of the contrast index.

# ---- item 9: spectra ---------------------------------------------------------

.v499_lib <- function(n = 80L, source_label = NULL) {
  set.seed(499)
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

.v499_pedon <- function(lib) {
  PedonRecord$new(site = list(id = "v499-spec"),
                  horizons = data.frame(top_cm = c(0, 20), bottom_cm = c(20, 50),
                                        clay_pct = NA_real_),
                  spectra = list(vnir = unname(lib$Xr[1:2, , drop = FALSE])))
}

.v499_notes <- function(p)
  p$provenance$notes[p$provenance$source == "predicted_spectra"]

test_that("item 9: read_spectral_library() records its source label", {
  expect_identical(.v499_lib()$metadata$source, "user library")
  expect_identical(.v499_lib(source_label = "OSSL ICRAF-ISRIC")$metadata$source,
                   "OSSL ICRAF-ISRIC")
  expect_error(.v499_lib(source_label = ""), "source_label")
})

test_that("item 9: the label comes from the library's metadata", {
  lab <- .spectral_source_label
  expect_identical(lab(list(source = "OSSL v1.2", region = "europe")), "OSSL v1.2 europe")
  # a subset cached before 0.9.499 has the OSSL version but no source
  expect_identical(lab(list(ossl_version = "1.2", region = "global")), "OSSL v1.2 global")
  expect_identical(lab(list(source = "read_spectral_library")), "user library")
  expect_identical(lab(NULL), "user library")
  expect_identical(lab(list(source = "my lab", region = NA_character_)), "my lab")
  data(ossl_demo_sa, envir = environment(), package = "soilKey")
  expect_identical(lab(ossl_demo_sa$metadata),
                   "soilKey synthetic demo ossl_demo_sa south_america")
})

test_that("item 9: pretrained models carry their library into the note", {
  skip_on_cran()
  skip_if_not_installed("pls")
  lib <- .v499_lib(source_label = "OSSL ICRAF-ISRIC")
  m <- train_pls_from_ossl(lib, properties = "clay_pct", ncomp_max = 4L,
                           verbose = FALSE)
  expect_identical(attr(m, "library_source"), "OSSL ICRAF-ISRIC")
  expect_identical(m$clay_pct$library_source, "OSSL ICRAF-ISRIC")
  p <- predict_from_spectra(.v499_pedon(lib), models = m, verbose = FALSE)
  notes <- .v499_notes(p)
  expect_length(notes, 2L)
  expect_true(all(grepl("^user model trained on OSSL ICRAF-ISRIC/pretrained; PI95=\\[", notes)))
  # neither "OSSL/" nor the region argument of fill_from_spectra()
  expect_false(any(grepl("^OSSL/|/global", notes)))

  # a user's library with no label
  m2 <- train_pls_from_ossl(.v499_lib(), properties = "clay_pct",
                            ncomp_max = 4L, verbose = FALSE)
  p2 <- predict_from_spectra(.v499_pedon(lib), models = m2, verbose = FALSE)
  # v0.9.515 (Hugo, 2026-12-14, MATH_FINDINGS item 18): models passed in are
  # labelled as the user's model.
  expect_true(all(grepl("^user model/pretrained; PI95=", .v499_notes(p2))))

  # models with no record of their library (another source, or older)
  m3 <- m2; m3$clay_pct$library_source <- NULL; attr(m3, "library_source") <- NULL
  p3 <- predict_from_spectra(.v499_pedon(lib), models = m3, verbose = FALSE)
  expect_true(all(grepl("^user model/pretrained; PI95=", .v499_notes(p3))))
})

test_that("item 9: the PLS interval has the same width for every sample", {
  skip_on_cran()
  skip_if_not_installed("pls")
  lib <- .v499_lib()
  m <- train_pls_from_ossl(lib, properties = "clay_pct", ncomp_max = 4L,
                           verbose = FALSE)
  Xp <- preprocess_spectra(lib$Xr[1:10, ], method = m$clay_pct$preprocess)
  pr <- predict(m$clay_pct, Xp)
  w <- pr$pi95_high - pr$pi95_low
  expect_equal(w, rep(2 * 1.96 * m$clay_pct$rmse_train, 10))
  # validation = "none": no interval, a neutral confidence
  mn <- train_pls_from_ossl(lib, properties = "clay_pct", ncomp_max = 4L,
                            validation = "none", verbose = FALSE)
  prn <- predict(mn$clay_pct, Xp)
  expect_true(all(is.na(prn$pi95_low)))
  expect_equal(pi_to_confidence(prn$pi95_low, prn$pi95_high, prn$value),
               rep(0.5, 10))
})

test_that("item 9: the synthetic placeholder keeps its SYNTHETIC/<method>/<region> note", {
  skip_on_cran()
  p <- suppressWarnings(fill_from_spectra(make_synthetic_pedon_with_spectra(3L),
                                          method = "pretrained", region = "europe",
                                          properties = "clay_pct", verbose = FALSE,
                                          overwrite = TRUE))
  expect_true(all(grepl("^SYNTHETIC/pretrained/europe; PI95=", .v499_notes(p))))
})

# ---- item 10: RP 2008, an Ae with no clay -------------------------------------

.v499_rp <- function(ae_clay, e_clay = 17, bt_clay = 26) {
  p <- make_rp2008_example("neoluvisols")   # A 0-20, E 20-45, BT 45-100, C
  h <- data.table::copy(p$horizons)
  h$designation[1] <- "Ae"
  h$clay_pct[1:3] <- c(ae_clay, e_clay, bt_clay)
  q <- p$clone(deep = TRUE)
  q$horizons <- h
  q
}

test_that("item 10: an Ae clay not recorded leaves the index undecided when it could change the band", {
  # recorded: the Ae decides the poorest layer as before
  expect_true(isTRUE(luvic_contrast_rp(.v499_rp(15), "neo")$passed))       # 26/15 = 1.73
  expect_true(isTRUE(luvic_contrast_rp(.v499_rp(12), "typique")$passed))   # 26/12 = 2.17
  # not recorded: E 17, BT 26 gives 1.53, but a poorer Ae could give > 1.8
  q <- .v499_rp(NA)
  for (lv in c("neo", "typique", "dernique")) {
    r <- luvic_contrast_rp(q, lv)
    expect_true(is.na(r$passed), info = lv)
    expect_true("clay_pct" %in% r$missing, info = lv)
    expect_match(r$notes, "Ae with no clay recorded", info = lv)
  }
  # a lower Ae clay only raises the index: "luvic" (at least 1.3) holds and
  # "flat" (under 1.3) fails whatever it is
  expect_true(isTRUE(luvic_contrast_rp(q, "luvic")$passed))
  expect_true(isFALSE(luvic_contrast_rp(q, "flat")$passed))
})

test_that("item 10: a flat contrast with an Ae of unknown clay may still be a neoluvisol", {
  q <- .v499_rp(NA, e_clay = 20, bt_clay = 22)        # index 1.1 on the E alone
  expect_true(is.na(luvic_contrast_rp(q, "flat")$passed))
  expect_true(is.na(luvic_contrast_rp(q, "luvic")$passed))
  expect_true(isTRUE(luvic_contrast_rp(.v499_rp(21, e_clay = 20, bt_clay = 22), "flat")$passed))
})

test_that("item 10: outside the 10-30 % band the Ae clay does not matter", {
  # E under 10 %: the BT is read by points, not by the index
  q <- .v499_rp(NA, e_clay = 8, bt_clay = 20)
  expect_true(isTRUE(luvic_contrast_rp(q, "typique")$passed))   # 12 points more
  expect_true(isFALSE(luvic_contrast_rp(q, "neo")$passed))
})

# ---- CSSC readings C2 and C3 (text only) -------------------------------------

test_that("CSSC readings record the Rego '(Bm)' of Ch 5 and the moist value of criterion 3", {
  y <- yaml::read_yaml(system.file("rules", "cssc3", "readings.yaml", package = "soilKey"))
  rd <- setNames(vapply(y$readings, `[[`, "", "reading"),
                 vapply(y$readings, `[[`, "", "topic"))
  expect_match(rd[["Chernozemic subgroups"]], "'(Bm)'", fixed = TRUE)
  expect_match(rd[["Chernozemic subgroups"]], "Bm, Btj or Bt", fixed = TRUE)
  expect_match(rd[["Chernozemic A colour contrast with the parent material"]],
               "read on the moist value", fixed = TRUE)
})
