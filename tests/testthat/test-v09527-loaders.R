# v0.9.527: "NULL" text in the FEBR export; NASIS percentages without a value.

test_that("load_febr_pedons() reads the word NULL as missing", {
  f <- withr::local_tempfile(fileext = ".txt")
  num <- c("argila", "silte", "areia", "ph", "carbono", "ctc", "dsi", "ce")
  head <- c("dataset_id", "observacao_id", "observacao_data", "pais_id",
            "coord_x", "coord_y", "taxon_sibcs", "taxon_wrb", "taxon_st",
            "camada_nome", "profund_sup", "profund_inf", num)
  row <- function(id, taxon, name, top, bottom)
    paste(c("ctb0001", id, "\"NULL\"", "BR", "-47,1", "-15,2", taxon,
            "\"NULL\"", "\"NULL\"", name, top, bottom,
            "350", "150", "500", "5,2", "12", "6,1", "", ""), collapse = ";")
  writeLines(c(paste(head, collapse = ";"),
               row("P1", "\"LATOSSOLO VERMELHO\"", "\"A\"", 0, 20),
               row("P1", "\"LATOSSOLO VERMELHO\"", "\"NULL\"", 20, 80),
               row("P2", "\"NULL\"", "\"A\"", 0, 20)), f)
  p <- load_febr_pedons(f, verbose = FALSE)
  expect_length(p, 1L)
  expect_identical(p[[1]]$horizons$designation, c("A", NA))
  expect_equal(p[[1]]$horizons$clay_pct, c(35, 35))
  expect_true(is.na(p[[1]]$site$reference_wrb))
  expect_length(load_febr_pedons(f, require_classification = "any",
                                 verbose = FALSE), 1L)
})

test_that(".pvsf_amount() gives the class of the largest percentage, silently", {
  amount <- soilKey:::.pvsf_amount
  expect_silent(none <- amount(c(NA_real_, NA_real_)))
  expect_identical(none, "common")
  expect_identical(amount(numeric(0)), "common")
  expect_identical(vapply(c(0, 4.9, 5, 24.9, 25, 49, 50, 100), amount, ""),
                   c("few", "few", "common", "common", "many", "many",
                     "continuous", "continuous"))
  expect_identical(amount(c(2, NA, 30)), "many")
})

test_that("a fragipan known only from the field record is read from its x layers", {
  pan <- function(designation, bs) {
    p <- PedonRecord$new(
      site = list(id = "pan", nasis_diagnostic_features = "Fragipan"),
      horizons = data.frame(
        designation = designation, top_cm = c(0, 20, 60, 100, 150),
        bottom_cm = c(20, 60, 100, 150, 200), bs_pct = bs))
    p
  }
  bs <- c(20, 20, 20, 60, 60)
  p <- pan(c("Ap", "Bt", "Btx", "BC", "C"), bs)
  fr <- soilKey:::fragipan_usda(p, max_top_cm = Inf)
  expect_true(fr$passed)
  expect_length(fr$layers, 0L)
  expect_identical(soilKey:::.fragipan_layers_usda(p, fr), 3L)
  expect_no_warning(ultisol_usda(p))
  # no x in any designation: the pan has no known top, and nothing is assumed
  q <- pan(c("Ap", "Bt1", "Bt2", "BC", "C"), bs)
  frq <- soilKey:::fragipan_usda(q, max_top_cm = Inf)
  expect_identical(soilKey:::.fragipan_layers_usda(q, frq), integer(0))
  expect_no_warning(ultisol_usda(q))
  expect_true(is.na(soilKey:::.ultisol_bs_item(q, numeric(0), fragipan = TRUE)$low))
  # no fragipan at all
  expect_identical(soilKey:::.fragipan_layers_usda(p, list(passed = FALSE, layers = 3L)), integer(0))
})

test_that("the Sapropel example records the smell of sulfide in its layer", {
  p <- make_oebs2011_example("sapropel")
  expect_null(p$site$sulfide_odour)
  expect_identical(p$horizons$sulfide_odour, c(TRUE, NA))
  expect_match(classify_oebs2011(p, on_missing = "silent")$name, "Sapropel")
})
