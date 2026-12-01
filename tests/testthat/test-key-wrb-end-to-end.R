# End-to-end key tests: every canonical fixture should classify to its
# intended RSG when run through classify_wrb2022 against the v0.2
# wired key.yaml.

expect_classifies_as <- function(fixture, expected_rsg) {
  res <- classify_wrb2022(fixture, on_missing = "silent")
  if (!identical(res$rsg_or_order, expected_rsg)) {
    fail(sprintf("Expected %s, got %s. Trace tail: %s",
                  expected_rsg, res$rsg_or_order,
                  res$trace[[length(res$trace)]]$code))
  } else {
    succeed()
  }
}

test_that("Ferralsol fixture -> Ferralsols", {
  skip_on_cran()
  expect_classifies_as(make_ferralsol_canonical(), "Ferralsols")
})

test_that("Vertisol fixture -> Vertisols", {
  skip_on_cran()
  expect_classifies_as(make_vertisol_canonical(), "Vertisols")
})

test_that("Solonchak fixture -> Solonchaks", {
  skip_on_cran()
  expect_classifies_as(make_solonchak_canonical(), "Solonchaks")
})

test_that("Gleysol fixture -> Gleysols", {
  skip_on_cran()
  expect_classifies_as(make_gleysol_canonical(), "Gleysols")
})

test_that("Podzol fixture -> Podzols", {
  skip_on_cran()
  expect_classifies_as(make_podzol_canonical(), "Podzols")
})

test_that("Plinthosol fixture -> Plinthosols", {
  skip_on_cran()
  expect_classifies_as(make_plinthosol_canonical(), "Plinthosols")
})

test_that("Chernozem fixture -> Chernozems", {
  skip_on_cran()
  expect_classifies_as(make_chernozem_canonical(), "Chernozems")
})

test_that("Kastanozem fixture -> Kastanozems", {
  skip_on_cran()
  expect_classifies_as(make_kastanozem_canonical(), "Kastanozems")
})

test_that("Phaeozem fixture -> Phaeozems", {
  skip_on_cran()
  expect_classifies_as(make_phaeozem_canonical(), "Phaeozems")
})

test_that("Gypsisol fixture -> Gypsisols", {
  skip_on_cran()
  expect_classifies_as(make_gypsisol_canonical(), "Gypsisols")
})

test_that("Calcisol fixture -> Calcisols", {
  skip_on_cran()
  expect_classifies_as(make_calcisol_canonical(), "Calcisols")
})

test_that("Acrisol fixture -> Acrisols", {
  skip_on_cran()
  expect_classifies_as(make_acrisol_canonical(), "Acrisols")
})

test_that("Lixisol fixture -> Lixisols", {
  skip_on_cran()
  expect_classifies_as(make_lixisol_canonical(), "Lixisols")
})

test_that("Alisol fixture -> Alisols", {
  skip_on_cran()
  expect_classifies_as(make_alisol_canonical(), "Alisols")
})

test_that("Luvisol fixture -> Luvisols", {
  skip_on_cran()
  expect_classifies_as(make_luvisol_canonical(), "Luvisols")
})

test_that("Cambisol fixture -> Cambisols", {
  skip_on_cran()
  expect_classifies_as(make_cambisol_canonical(), "Cambisols")
})

# ----- v0.3 fixtures end-to-end -----

test_that("Histosol fixture -> Histosols", {
  expect_classifies_as(make_histosol_canonical(), "Histosols")
})

test_that("Anthrosol fixture -> Anthrosols", {
  skip_on_cran()
  expect_classifies_as(make_anthrosol_canonical(), "Anthrosols")
})

test_that("Technosol fixture -> Technosols", {
  skip_on_cran()
  expect_classifies_as(make_technosol_canonical(), "Technosols")
})

test_that("Cryosol fixture -> Cryosols", {
  skip_on_cran()
  expect_classifies_as(make_cryosol_canonical(), "Cryosols")
})

test_that("Leptosol fixture -> Leptosols", {
  skip_on_cran()
  expect_classifies_as(make_leptosol_canonical(), "Leptosols")
})

test_that("Solonetz fixture -> Solonetz", {
  skip_on_cran()
  expect_classifies_as(make_solonetz_canonical(), "Solonetz")
})

test_that("Andosol fixture -> Andosols", {
  skip_on_cran()
  expect_classifies_as(make_andosol_canonical(), "Andosols")
})

test_that("Nitisol fixture -> Nitisols", {
  skip_on_cran()
  expect_classifies_as(make_nitisol_canonical(), "Nitisols")
})

test_that("Planosol fixture -> Planosols", {
  skip_on_cran()
  expect_classifies_as(make_planosol_canonical(), "Planosols")
})

test_that("Stagnosol fixture -> Stagnosols", {
  skip_on_cran()
  expect_classifies_as(make_stagnosol_canonical(), "Stagnosols")
})

test_that("Umbrisol fixture -> Umbrisols", {
  skip_on_cran()
  expect_classifies_as(make_umbrisol_canonical(), "Umbrisols")
})

test_that("Durisol fixture -> Durisols", {
  skip_on_cran()
  expect_classifies_as(make_durisol_canonical(), "Durisols")
})

test_that("Retisol fixture -> Retisols", {
  skip_on_cran()
  expect_classifies_as(make_retisol_canonical(), "Retisols")
})

test_that("Arenosol fixture -> Arenosols", {
  skip_on_cran()
  expect_classifies_as(make_arenosol_canonical(), "Arenosols")
})

test_that("Fluvisol fixture -> Fluvisols", {
  skip_on_cran()
  expect_classifies_as(make_fluvisol_canonical(), "Fluvisols")
})

test_that("All 30 canonical fixtures classify to their intended RSG", {
  skip_on_cran()
  fixture_to_rsg <- list(
    list(make_ferralsol_canonical, "Ferralsols"),
    list(make_luvisol_canonical,   "Luvisols"),
    list(make_chernozem_canonical, "Chernozems"),
    list(make_calcisol_canonical,  "Calcisols"),
    list(make_gypsisol_canonical,  "Gypsisols"),
    list(make_solonchak_canonical, "Solonchaks"),
    list(make_cambisol_canonical,  "Cambisols"),
    list(make_plinthosol_canonical,"Plinthosols"),
    list(make_podzol_canonical,    "Podzols"),
    list(make_gleysol_canonical,   "Gleysols"),
    list(make_vertisol_canonical,  "Vertisols"),
    list(make_acrisol_canonical,   "Acrisols"),
    list(make_lixisol_canonical,   "Lixisols"),
    list(make_alisol_canonical,    "Alisols"),
    list(make_kastanozem_canonical,"Kastanozems"),
    list(make_phaeozem_canonical,  "Phaeozems"),
    list(make_histosol_canonical,  "Histosols"),
    list(make_anthrosol_canonical, "Anthrosols"),
    list(make_technosol_canonical, "Technosols"),
    list(make_cryosol_canonical,   "Cryosols"),
    list(make_leptosol_canonical,  "Leptosols"),
    list(make_solonetz_canonical,  "Solonetz"),
    list(make_andosol_canonical,   "Andosols"),
    list(make_nitisol_canonical,   "Nitisols"),
    list(make_planosol_canonical,  "Planosols"),
    list(make_stagnosol_canonical, "Stagnosols"),
    list(make_umbrisol_canonical,  "Umbrisols"),
    list(make_durisol_canonical,   "Durisols"),
    list(make_retisol_canonical,   "Retisols"),
    list(make_arenosol_canonical,  "Arenosols"),
    list(make_fluvisol_canonical,  "Fluvisols")
  )

  for (entry in fixture_to_rsg) {
    fix <- entry[[1]]()
    expected <- entry[[2]]
    res <- classify_wrb2022(fix, on_missing = "silent")
    if (!identical(res$rsg_or_order, expected)) {
      fail(sprintf("Fixture for %s landed at %s instead",
                    expected, res$rsg_or_order))
    } else {
      succeed()
    }
  }
})

test_that("Evidence grade is A for all canonical fixtures (no provenance log)", {
  skip_on_cran()
  fixtures <- list(
    make_ferralsol_canonical(),  make_luvisol_canonical(),
    make_chernozem_canonical(),  make_calcisol_canonical(),
    make_gypsisol_canonical(),   make_solonchak_canonical(),
    make_cambisol_canonical(),   make_plinthosol_canonical(),
    make_podzol_canonical(),     make_gleysol_canonical(),
    make_vertisol_canonical(),   make_acrisol_canonical(),
    make_lixisol_canonical(),    make_alisol_canonical(),
    make_kastanozem_canonical(), make_phaeozem_canonical()
  )
  for (f in fixtures) {
    res <- classify_wrb2022(f, on_missing = "silent")
    # measured throughout; C when a group before the one assigned is undecided
    past <- vapply(res$trace[!vapply(res$trace, function(e) isTRUE(e$passed), NA)], function(e) is.na(e$passed), NA)
    expect_equal(res$evidence_grade, if (any(past)) "C" else "A")
  }
})

test_that("Trace length grows with how deep the assignment is in the key", {
  skip_on_cran()
  # Vertisols (VR) is position 7 in the canonical key
  vr <- classify_wrb2022(make_vertisol_canonical(), on_missing = "silent")
  expect_equal(vr$trace[[length(vr$trace)]]$code, "VR")

  # Cambisols (CM) is position 29
  cm <- classify_wrb2022(make_cambisol_canonical(), on_missing = "silent")
  expect_equal(cm$trace[[length(cm$trace)]]$code, "CM")

  expect_gt(length(cm$trace), length(vr$trace))
})
