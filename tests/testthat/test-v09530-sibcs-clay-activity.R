# v0.9.530 (Hugo, 2026-12-31): the clay activity of the SiBCS (CEC * 100 /
# clay) exactly on a printed limit: 8, 17, 20, 27 or 40 cmolc/kg of clay.

# A profile whose B (50 cm in two layers) has the CEC and clay given.
.v530_p <- function(cec, clay, bases = 0.2, b = c("Bi1", "Bi2")) {
  h <- data.table::data.table(
    designation = c("A", b, "C"),
    top_cm = c(0, 20, 60, 110), bottom_cm = c(20, 60, 110, 150),
    clay_pct = clay, silt_pct = (100 - clay) / 2, sand_pct = (100 - clay) / 2,
    cec_cmol = cec, ca_cmol = bases, mg_cmol = bases, k_cmol = 0.1, na_cmol = 0)
  PedonRecord$new(site = list(id = "v530", country = "BR"),
                  horizons = soilKey:::ensure_horizon_schema(h))
}

# Every CEC and clay of one decimal, the clay in `from`-95 %, on the limit.
.v530_pairs <- function(limit, from = 20) {
  clay10 <- (from * 10):950
  on <- (limit * clay10) %% 100 == 0
  data.frame(cec = limit * clay10[on] / 1000, clay = clay10[on] / 10)
}

test_that("18.9 cmolc over 70 % clay is an activity of 27: high, not low", {
  expect_lt(18.9 * 100 / 70, 27)
  on <- .v530_p(18.9, 70)
  expect_true(atividade_argila_alta(on)$passed)
  expect_false(atividade_argila_baixa(on)$passed)
  under <- .v530_p(18.8, 70)
  expect_false(atividade_argila_alta(under)$passed)
  expect_true(atividade_argila_baixa(under)$passed)
})

test_that("the activity of a named section reads the limit in the same way", {
  h <- .v530_p(18.9, 70)$horizons
  holds <- soilKey:::.sibcs_ta_holds
  expect_true(all(holds(h, 2:3, 27, high = TRUE)))
  expect_false(any(holds(h, 2:3, 27, high = FALSE)))
  h <- .v530_p(18.8, 70)$horizons
  expect_false(any(holds(h, 2:3, 27, high = TRUE)))
  expect_true(all(holds(h, 2:3, 27, high = FALSE)))
  h$cec_cmol <- NA_real_
  expect_true(all(is.na(holds(h, 2:3, 27, high = TRUE))))
})

test_that("no CEC and clay exactly on 27 is read as low", {
  pr <- .v530_pairs(27)
  expect_gt(sum(pr$cec * 100 / pr$clay < 27), 0L)
  for (i in seq_len(nrow(pr))) {
    p <- .v530_p(pr$cec[i], pr$clay[i])
    expect_true(atividade_argila_alta(p)$passed, info = paste(pr$cec[i], "/", pr$clay[i]))
    expect_false(atividade_argila_baixa(p)$passed)
  }
})

test_that("the family opens the class above at 8, 17, 27 and 40", {
  fam <- function(cec, clay) soilKey:::familia_atividade_argila(.v530_p(cec, clay))$value
  cls <- c("Tmb", "Tmob", "Tm", "Tmoa", "Tma")
  lim <- c(8, 17, 27, 40)
  for (k in seq_along(lim)) {
    pr <- .v530_pairs(lim[k])
    under <- pr$cec * 100 / pr$clay < lim[k]
    expect_gt(sum(under), 0L)
    # every pair that is stored under the limit, and two that are not
    for (i in c(which(under), utils::head(which(!under), 2))) {
      expect_identical(fam(pr$cec[i], pr$clay[i]), cls[k + 1L],
                       info = paste(pr$cec[i], "/", pr$clay[i]))
      expect_identical(fam(pr$cec[i] - 0.1, pr$clay[i]), cls[k])
    }
  }
})

test_that("the carater luvissolico reads its limit of 20 in the same way", {
  cl <- soilKey:::carater_luvissolico
  expect_identical(eval(formals(cl)$min_ta), 20)
  pr <- .v530_pairs(20)
  under <- which(pr$cec * 100 / pr$clay < 20)
  expect_gt(length(under), 0L)
  for (i in utils::head(under, 5)) {
    expect_true(cl(.v530_p(pr$cec[i], pr$clay[i], bases = 8))$passed)
    expect_false(cl(.v530_p(pr$cec[i] - 0.1, pr$clay[i], bases = 8))$passed)
  }
})

test_that("the latossolico of the Cambissolos begins at 17, that included", {
  expect_lt(5.1 * 100 / 30, 17)
  camb <- soilKey:::carater_latossolico_camb
  bw <- c("Bw1", "Bw2")
  expect_true(camb(.v530_p(5.1, 30, b = bw))$passed)
  expect_false(isTRUE(camb(.v530_p(5.0, 30, b = bw))$passed))
})
