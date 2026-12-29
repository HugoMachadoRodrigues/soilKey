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
