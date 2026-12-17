# v0.9.494: the B latossolico has no layer of a B textural (SiBCS 2018,
# Cap 2, p. 59). When the data leave the B textural undecided, the B
# latossolico passes only if it also passes without any B layer that could be
# textural; otherwise it is undecided on what the B textural lacks. The
# missing list of the B textural names only what each sub-horizon lacks.

test_that("B latossolico: an undecided B textural leaves it undecided", {
  skip_on_cran()
  lat <- make_latossolo_canonical()
  expect_true(isTRUE(B_latossolico(lat)$passed))
  expect_match(classify_sibcs(lat, on_missing = "silent")$name, "^Latossolos")
  # A and AB at 34 % clay over a B at 55-60 %: the textural ratio holds, the
  # abrupt change needs the distinctness of the transition
  p <- lat$clone(deep = TRUE)
  # v0.9.524: the canonical profile records diffuse boundaries; here they are
  # taken away, so the transition is unknown
  p$horizons$boundary_distinctness <- NA_character_
  p$horizons$clay_pct[1:2] <- 34
  p$horizons$sand_pct[1:2] <- 100 - 34 - p$horizons$silt_pct[1:2]
  expect_true(is.na(B_textural(p)$passed))
  bl <- B_latossolico(p)
  expect_true(is.na(bl$passed))
  expect_true("boundary_distinctness" %in% bl$missing)
  r <- classify_sibcs(p, on_missing = "silent")
  expect_true(is.na(r$trace$ordens$L$passed))
  # recorded as clear, the B textural holds and the Latossolos fail
  q <- p$clone(deep = TRUE); q$horizons$boundary_distinctness <- "clear"
  expect_true(isTRUE(B_textural(q)$passed))
  expect_false(isTRUE(B_latossolico(q)$passed))
  # recorded as diffuse, there is no abrupt change and the Latossolos stand
  d <- p$clone(deep = TRUE); d$horizons$boundary_distinctness <- "diffuse"
  expect_false(B_textural(d)$passed)
  expect_true(isTRUE(B_latossolico(d)$passed))
})
