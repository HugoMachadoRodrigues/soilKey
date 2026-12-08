# v0.9.494: fixes found while writing the exercises of the book.

test_that("VLM: plain-string attributes (boundary distinctness) are kept", {
  u <- soilKey:::unpack_vlm_attr("diffuse")
  expect_equal(u$value, "diffuse")
  expect_true(is.na(u$confidence))
  expect_null(soilKey:::unpack_vlm_attr(NA_character_))
  expect_null(soilKey:::unpack_vlm_attr(NULL))
  expect_equal(soilKey:::unpack_vlm_attr(list(value = 3, confidence = 0.8))$value, 3)
})

test_that("classify_all() forwards local rules and names unused arguments", {
  skip_on_cran()
  p <- make_ferralsol_canonical()
  r <- load_rules("wrb2022")
  expect_silent(classify_all(p, systems = "wrb2022", on_missing = "silent", rules = r))
  expect_warning(classify_all(p, systems = "wrb2022", on_missing = "silent", foo = 1),
                 "not used: foo")
  expect_error(classify_all(p, systems = c("wrb2022", "usda"), on_missing = "silent",
                            rules = r), "name the rule sets")
})

test_that("validate(): a coordinate not recorded is no error", {
  p <- make_ferralsol_canonical()
  p$site$lat <- NA_real_
  expect_no_error(p$validate())
  p$horizons$oc_pct[1] <- -1
  v <- p$validate()
  expect_true(any(grepl("outside \\[0,60\\]", unlist(v))))
})

test_that("harmonize_to_gsm() carries the base saturation by default", {
  expect_true("bs_pct" %in% eval(formals(harmonize_to_gsm)$attributes))
})

test_that("read_pedon_csv(): decimal commas with sep = ';'", {
  f <- tempfile(fileext = ".csv")
  writeLines(c("top_cm;bottom_cm;designation;clay_pct;oc_pct",
               "0;20;A;25,5;1,4", "20;60;Bw;30,1;0,6"), f)
  p <- read_pedon_csv(f, sep = ";")
  expect_equal(p$horizons$clay_pct, c(25.5, 30.1))
  expect_warning(read_pedon_csv(f, sep = ";", dec = "."), "not read as numbers")
})

test_that("sandy loam or finer is decided from fewer fractions", {
  f <- soilKey:::is_sandy_loam_or_finer
  expect_true(f(NA, NA, 35))
  expect_true(f(NA, 40, NA))
  expect_false(f(85, NA, 5))      # silt 10: 10 + 10 < 30
  expect_true(is.na(f(NA, NA, 5)))
})

test_that("WRB aluminium: KCl-extractable Al is read where al_cmol is not", {
  p <- make_acrisol_canonical()
  h <- p$horizons
  st1 <- soilKey:::.wrb_al_gt_bases(transform(h, al_cmol = NA_real_, al_kcl_cmol = 5,
                                             al_sat_pct = NA_real_))
  expect_true(all(st1$source[!is.na(st1$source)] == "cations"))
})

test_that("mollic 6a: 'not cemented' is read as not cemented", {
  expect_true(grepl(soilKey:::.WRB_NOT_MODERATELY_CEMENTED, "not cemented"))
  expect_true(grepl(soilKey:::.WRB_NOT_MODERATELY_CEMENTED, "weakly cemented"))
  expect_false(grepl(soilKey:::.WRB_NOT_MODERATELY_CEMENTED, "strongly cemented"))
})

test_that("Acrisols: the trace asks only for the CEC when only the CEC is missing", {
  skip_on_cran()
  p <- make_acrisol_canonical(); p$horizons$cec_cmol <- NA
  tt <- key_trace_table(classify_wrb2022(p, on_missing = "silent"))
  m <- tt$missing[tt$code == "AC"]
  expect_match(m, "cec_cmol")
  expect_false(grepl("clay_pct", m))
})
