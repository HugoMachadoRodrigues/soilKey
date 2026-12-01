# Audit of the Canadian key: the NPDB reader and its labels (F1 to F23).

.dep <- function(u, l, m, sx = NA) soilKey:::.npdb_depths(u, l, m, rep(1L, length(u)), seq_along(u), sx)

test_that("depths: litter upward, typing errors, missing tops, zero thickness", {
  # a litter recorded upward
  d <- .dep(c(5, 0, 15, 50), c(0, 15, 50, NA), c("LFH", "A", "B", "C"))
  expect_equal(d$top, c(-5, 0, 15, 50)); expect_equal(d$bottom, c(0, 15, 50, NA))
  # an organic layer below the top with reversed depths is a typing error
  d <- .dep(c(0, 95, 105), c(95, 10, 130), c("O", "O", "C"))
  expect_equal(d$top, c(0, 95, 105)); expect_equal(d$bottom, c(95, 105, 130))
  # reversed depths that follow the layer above are exchanged
  d <- .dep(c(0, 60), c(20, 20), c("A", "C"))
  expect_equal(d$top, c(0, 20)); expect_equal(d$bottom, c(20, 60))
  # a deepest layer with no possible bottom stays open
  d <- .dep(c(0, 15, 65), c(15, 65, 0), c("A", "B", "C"))
  expect_equal(d$top, c(0, 15, 65)); expect_equal(d$bottom, c(15, 65, NA))
  # a missing top comes from above only when its own bottom is deeper
  d <- .dep(c(0, NA, NA), c(20, 40, 11), c("A", "B", "B"))
  expect_equal(d$top, c(0, 20, NA))
  # no thickness: the next layer; rock keeps it
  d <- .dep(c(0, 10, 30), c(10, 10, 60), c("A", "B", "C"))
  expect_equal(d$bottom, c(10, 30, 60))
  expect_equal(.dep(c(0, 30), c(30, 30), c("A", "R"))$bottom, c(30, 30))
  # tops only
  expect_equal(.dep(c(0, 25, 65), c(NA, NA, NA), c("O", "O", "A"))$bottom, c(25, 65, NA))
  # a mineral layer above the datum keeps its depths; a deep minus is a sign
  expect_equal(.dep(c(-20, 0), c(0, 8), c("A", "A"))$top, c(-20, 0))
  expect_equal(.dep(c(0, -40), c(40, 80), c("A", "C"))$top, c(0, 40))
  # LH typed in the suffix column
  expect_equal(.dep(c(4, 0), c(0, 13), c(NA, "A"), c("LH", "e"))$top, c(-4, 0))
})

test_that("a dataset with something else in a column is not read", {
  b <- list(ca = rep(10, 30), mg = rep(4, 30), k = rep(1, 30), na = rep(1, 30))
  cec <- rep(20, 30)                                   # 80 %
  bs <- soilKey:::.npdb_base_saturation
  wrong <- c(rep(30, 30), 45)                          # disagrees on 30 of 30
  b1 <- lapply(b, c, NA)
  expect_true(is.na(bs(wrong, b1, c(cec, NA), rep(4L, 31))[31]))
  expect_equal(bs(c(rep(78, 30), 45), b1, c(cec, NA), rep(5L, 31))[31], 45)
  # too few horizons to tell
  expect_equal(bs(c(rep(30, 5), 45), lapply(b, function(v) c(v[1:5], NA)), c(cec[1:5], NA), rep(6L, 6))[6], 45)
  # cations in percent of the CEC
  pct <- soilKey:::.npdb_cations_in_pct
  cat5 <- list(ca = rep(60, 25), mg = rep(20, 25), k = rep(4, 25), na = rep(1, 25))
  expect_true(all(pct(cat5, rep(15, 25), rep(21L, 25))))
  expect_false(any(pct(cat5, rep(30, 25), rep(21L, 25))))
  expect_false(any(pct(lapply(cat5, `[`, 1:10), rep(15, 10), rep(21L, 10))))
  # N that does not follow the organic C
  set.seed(1); oc <- stats::runif(200, 0.5, 8)
  ok <- soilKey:::.npdb_clean_n(oc / 12, oc, 1:200, rep(1L, 200))
  expect_equal(ok, oc / 12)
  off <- soilKey:::.npdb_clean_n(sample(oc) / 12, oc, 1:200, rep(2L, 200))
  expect_true(all(is.na(off)))
  # pedons in g/kg and in percent in one dataset are valid
  oc <- c(seq(0.5, 0.99, 0.01), seq(1, 1.49, 0.01))
  mixed <- c(10 * oc[1:50], oc[51:100]) / 12
  expect_equal(soilKey:::.npdb_clean_n(mixed, oc, rep(1:2, each = 50), rep(3L, 100)), oc / 12)
})

test_that("hue 010 is 10", {
  m <- soilKey:::.npdb_munsell(c("010yr3020", "025y 4020", "050yr3020"))
  expect_identical(m$hue, c("10YR", "2.5Y", "5YR"))
})

test_that("labels: typing errors, orders that disagree, Cryosols of earlier editions", {
  skip_on_cran()
  rules <- load_rules("cssc3")
  ref <- function(o, g, s) soilKey:::.npdb_reference(o, g, s, rules)
  expect_identical(ref("podzol", "humo-ferric", "gleyed orstein")$subgroup, "Gleyed Ortstein Humo-Ferric Podzol")
  expect_identical(ref("solonetz", "solod", "gray gleyed")$subgroup, "Gleyed Gray Solod")
  expect_true(is.na(ref("brunisol", "humo-ferric", "orthic")$order))
  expect_true(is.na(ref("podzol", "sombric", "orthic")$order))
  expect_identical(ref("chernozem", "rego", "cumulic")$order, "Chernozemic")
  e <- ref("cryosol", "turbic", "brunisolic")
  expect_true(is.na(e$subgroup))
  expect_identical(e$subgroup_either, c("Brunisolic Eutric Turbic Cryosol", "Brunisolic Dystric Turbic Cryosol"))
  expect_null(ref("cryosol", "static", "rego")$subgroup_either)
})

test_that("the benchmark accepts either name of an earlier Cryosol", {
  skip_on_cran()
  p <- make_cssc3_example("cryosolic")          # Brunisolic Dystric Turbic Cryosol
  p$site$reference_cssc_order <- "Cryosolic"
  p$site$reference_cssc_subgroup_either <- c("Brunisolic Eutric Turbic Cryosol", "Brunisolic Dystric Turbic Cryosol")
  b <- benchmark_npdb(list(p), level = "subgroup", verbose = FALSE)
  expect_equal(b$accuracy, 1); expect_identical(b$n_compared, 1L)
  expect_match(b$predictions$reference, " or ")
})

test_that("a month with no temperature leaves both indices undecided", {
  skip_on_cran()
  nm <- data.frame(id = 1, lat = 52)
  for (v in soilKey:::.aafc_normals_vars())
    nm[[v]] <- if (startsWith(v, "ta")) 8 else if (startsWith(v, "tn")) 4 else if (startsWith(v, "tx")) 14 else 50
  expect_false(is.na(npdb_soil_climate(nm)$cmi_hargreaves))
  nm$ta_m06 <- NA_real_
  expect_true(is.na(npdb_soil_climate(nm)$cmi_hargreaves))
})

test_that("load_npdb_pedons reads TX_PHASE_1 where CSSC_SBGRP is empty", {
  skip_on_cran()
  d <- file.path(tempdir(), "npdb-tx"); dir.create(d, showWarnings = FALSE)
  w <- function(f, x) writeBin(charToRaw(paste0(paste(x, collapse = "\r\n"), "\r\n")), file.path(d, f))
  w("Info.csv", c("OID_,PROVINCE,DATASET_ID,PEDON_ID,CSSC_ORDER,CSSC_GTGRP,CSSC_SBGRP,TX_PHASE_1,DD_LAT_N,DD_LONG_N",
                  "1,quebec,4,1,luvisol,gray, ,orthic,46,-71", "2,quebec,28,2,regosol,regosol,gleyed, ,46,-71"))
  w("Horizons.csv", c("OID_,PEDON_ID,LAYER_ID,U_DEPTH,L_DEPTH,HZN_MAS,HZN_SUF,HZN_MOD,HZN_LIT",
                      "1,1,1,0,10,A,e, , ", "2,1,2,10,50,B,t, , ", "3,2,1,0,60,C,g, , "))
  p <- load_npdb_pedons(d, verbose = FALSE)
  expect_identical(p[["1"]]$site$reference_cssc_subgroup, "Orthic Gray Luvisol")
  expect_identical(p[["1"]]$site$reference_cssc_subgroup_source, "TX_PHASE_1")
  expect_identical(p[["2"]]$site$reference_cssc_subgroup_source, "CSSC_SBGRP")
})

test_that("a dataset in percent of the CEC: base saturation without CEC, and samples", {
  skip_on_cran()
  d <- file.path(tempdir(), "npdb-pct"); dir.create(d, showWarnings = FALSE)
  w <- function(f, x) writeBin(charToRaw(paste0(paste(x, collapse = "\r\n"), "\r\n")), file.path(d, f))
  k <- 1:25
  w("Info.csv", c("OID_,PROVINCE,DATASET_ID,PEDON_ID,CSSC_ORDER,CSSC_GTGRP,CSSC_SBGRP,DD_LAT_N,DD_LONG_N",
                  sprintf("%d,pei,21,%d,podzol,humo-ferric,orthic,46,-63", k, k)))
  w("Horizons.csv", c("OID_,PEDON_ID,LAYER_ID,U_DEPTH,L_DEPTH,HZN_MAS,HZN_SUF,HZN_MOD,HZN_LIT",
                      sprintf("%d,%d,1,0,20,A,p, , ", k, k)))
  w("Chemical.csv", c("OID_,PEDON_ID,LAYER_ID,EXCH_CA,EXCH_MG,EXCH_K,EXCH_NA,EXCH_H,CEC,BASE_SATN",
                      sprintf("%d,%d,1,60,20,4,1,15,%s,%s", k, k, ifelse(k == 1, " ", "15"),
                              ifelse(k <= 2, "30", "85"))))
  p <- load_npdb_pedons(d, verbose = FALSE)
  expect_equal(p[["2"]]$horizons$ca_cmol, 9)
  expect_equal(p[["2"]]$horizons$bs_pct, 85)
  expect_true(is.na(p[["1"]]$horizons$ca_cmol))
  expect_equal(p[["1"]]$horizons$bs_pct, 85)
  # a sample reads the same values as the whole
  q <- load_npdb_pedons(d, max_n = 5, seed = 1, verbose = FALSE)
  expect_length(q, 5L)
  for (i in names(q)) expect_equal(q[[i]]$horizons$ca_cmol, p[[i]]$horizons$ca_cmol)
})
