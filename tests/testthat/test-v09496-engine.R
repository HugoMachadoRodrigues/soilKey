# v0.9.496 (Hugo, 2026-12-08): two items of the shared engine left open by
# the national audits: the undecided classes of every level in $ambiguities
# (ASC audit C1, classify_hierarchical()), and the mark of a class passed on
# an open reading in key_trace_table() (CST audit, display row).

.amb_codes <- function(r)
  vapply(r$ambiguities, function(a) paste0(a$level, ":", a$rsg_code), "")

test_that("ASC: undecided classes below the order are in $ambiguities with their level (C1)", {
  r <- classify_asc3(make_asc3_example("hydrosols"), on_missing = "silent")
  expect_true(length(r$ambiguities) > 0L)
  lv <- vapply(r$ambiguities, function(a) a$level, "")
  expect_true(all(lv %in% c("orders", "suborders", "great_groups", "subgroups", "families")))
  expect_true(any(lv == "subgroups"))
  # every undecided class tested before an assigned one is listed, and only those
  expect_setequal(.amb_codes(r), r$provisional_because)
  # the shape of the USDA key: rsg_code, rsg_name, reason, level
  a <- r$ambiguities[[1L]]
  expect_true(all(c("rsg_code", "rsg_name", "reason", "level") %in% names(a)))
  expect_match(a$reason, "^Indeterminate")
  # the name and grade do not change: the grade was already C (0.9.487)
  expect_equal(r$evidence_grade, "C")
})

test_that("NZSC, CST and ZA: undecided groups, subgroups and families are listed (C1)", {
  r <- classify_nzsc4(make_nzsc4_example("melanic"), on_missing = "silent")
  expect_setequal(.amb_codes(r), r$provisional_because)
  expect_true(all(vapply(r$ambiguities, function(a) a$level, "") == "groups"))
  r <- classify_cst2001(make_cst2001_example("F1"), on_missing = "silent")
  expect_true("subgroups:F1.2.1" %in% .amb_codes(r))
  r <- classify_za1991(make_za1991_example("buried"), on_missing = "silent")
  expect_true(any(vapply(r$ambiguities, function(a) a$level, "") == "families"))
})

test_that("no class of the top level passed: the candidates keep their entries, now with the level", {
  r <- classify_za1991(make_za1991_example("undecided"), on_missing = "silent")
  expect_setequal(.amb_codes(r), c("forms:Cv", "forms:Hu"))
})

test_that("a result with no undecided class has no ambiguities", {
  r <- classify_ka5(make_ka5_example("KV"), on_missing = "silent")
  if (!length(r$provisional_because)) expect_length(r$ambiguities, 0L)
  r <- classify_hscs2024(make_hscs2024_example("peat"), on_missing = "silent")
  if (!length(r$provisional_because)) expect_length(r$ambiguities, 0L)
})

test_that(".hier_ambiguities(): main levels stop at the class assigned; a walk counts its kept codes only", {
  e <- function(code, passed, missing = character(0))
    list(code = code, name = paste("Class", code), passed = passed, missing = missing)
  tr <- list(
    orders = list(A = e("A", FALSE), B = e("B", NA, "clay_pct"), C = e("C", TRUE)),
    "suborders, as a Rudosol" = list(X = e("X", NA, "ph_h2o"), Y = e("Y", NA, "oc_pct"), Z = e("Z", TRUE)),
    subgroups = list(S1 = e("S1", NA), S2 = e("S2", FALSE)))
  a <- .hier_ambiguities(tr, c("orders", "subgroups"), list(orders = "C"), from_codes = "Y")
  got <- vapply(a, function(x) paste0(x$level, ":", x$rsg_code), "")
  # in the order of the trace; X not kept; S1 listed (no subgroup assigned)
  expect_equal(got, c("orders:B", "suborders, as a Rudosol:Y", "subgroups:S1"))
  expect_match(a[[1L]]$reason, "clay_pct")
  expect_match(a[[3L]]$reason, "could not be evaluated")
})

test_that("CST: a class passed on an open reading is marked in the trace (J3.1.1 without the Childs test)", {
  p <- make_cst2001_example("J3.1.1")
  p$horizons$childs_test <- NA
  r <- classify_cst2001(p, on_missing = "silent")
  expect_equal(r$levels$code[1L], "I")
  expect_true(any(r$candidates$kind %in% "alternative"))
  tt <- key_trace_table(r)
  row <- tt[tt$phase == "orders" & tt$code == "I", ]
  expect_equal(nrow(row), 1L)
  expect_equal(row$status, "passed")
  expect_match(row$name, "provisional: passed on an open reading", fixed = TRUE)
  # the classes below it passed on their own tests: no mark
  expect_false(any(grepl("open reading", tt$name[tt$phase %in% c("suborders", "groups", "subgroups")])))
  # print() still runs over the marked row
  expect_no_error(suppressMessages(utils::capture.output(print(r))))
})

test_that("CST: the example with the Childs test has no mark", {
  r <- classify_cst2001(make_cst2001_example("J3.1.1"), on_missing = "silent")
  tt <- key_trace_table(r)
  expect_false(any(grepl("open reading", tt$name, fixed = TRUE)))
})
