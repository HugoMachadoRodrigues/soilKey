# v0.9.499 (Hugo, 2026-12-09): items 7, 8, 10 (engine part) and 14 of the
# decisions of that day.
#   7  ASC: the missing lists of the Vertic and base-status tests name only
#      what leaves them open; the engine drops from the other ASC lists the
#      attributes recorded on every horizon (or on the site).
#   8  classify_hierarchical(): a level that stops with no class and nothing
#      undecided is recorded in $provisional_because ("<level>:none") and
#      $ambiguities; the grade is unchanged.
#   10 the rule engine refuses a tests block with two combinators, and a test
#      entry that names two tests.
#   14 ASC base status split between classes: the class of the
#      thickness-weighted base status of the window.

.asc499 <- function() make_asc3_example("chromosols")

# ---- item 7 -------------------------------------------------------------------

test_that("item 7: the Vertic subgroups list only what the profile lacks", {
  skip_on_cran()
  r <- classify_asc3(.asc499(), on_missing = "silent")
  amb <- Filter(function(a) a$rsg_code %in% c("BB", "EX"), r$ambiguities)
  expect_length(amb, 2L)
  for (a in amb) expect_identical(a$reason, "Indeterminate -- missing 1 attribute(s): slickensides")
  expect_identical(r$missing_data, "slickensides")
  # with neither lab clay nor field texture in the B, both are named
  p <- .asc499()
  p$horizons$clay_pct[3:5] <- NA
  p$horizons$field_texture[3:5] <- NA
  m <- vertic_b_asc(p)$missing
  expect_true(all(c("clay_pct", "field_texture", "slickensides") %in% m))
  expect_false("designation" %in% m)
  # lenticular peds recorded where clayeyness is open: clay is needed for
  # that row, slickensides are not
  p <- .asc499()
  p$horizons$slickensides[3:5] <- c("none", "none", NA)
  p$horizons$structure_type[5] <- "lenticular"
  p$horizons$clay_pct[5] <- NA; p$horizons$field_texture[5] <- NA
  v <- vertic_b_asc(p)
  expect_true(is.na(v$passed))
  expect_identical(sort(v$missing), c("clay_pct", "field_texture"))
})

test_that("item 7: base status names the missing cation, or the carbonate record", {
  skip_on_cran()
  p <- .asc499()
  # B21t eutrophic over a B22t whose Ca is not recorded: Eutrophic undecided,
  # and only Ca is missing
  p$horizons$ca_cmol[4] <- NA
  p$horizons$mg_cmol[4] <- 1.5; p$horizons$k_cmol[4] <- 0.3
  b <- base_status_asc(p, "eutrophic", "b2t")
  expect_true(is.na(b$passed))
  expect_identical(b$missing, "ca_cmol")
  # the base status decides Eutrophic, the calcareous test does not: the
  # carbonate record is named, not the cations
  p <- .asc499()
  p$horizons$ph_h2o[3:5] <- NA
  b <- base_status_asc(p, "eutrophic", "b2t")
  expect_true(is.na(b$passed))
  expect_true(all(c("effervescence_class", "caco3_pct", "ph_h2o") %in% b$missing))
  expect_false(any(c("ca_cmol", "mg_cmol", "k_cmol", "na_cmol", "clay_pct") %in% b$missing))
})

test_that("item 7: ASC lists drop the attributes recorded on every horizon", {
  skip_on_cran()
  for (o in c("chromosols", "sodosols", "kurosols", "dermosols", "kandosols", "vertosols", "hydrosols")) {
    p <- make_asc3_example(o)
    h <- p$horizons
    rec <- names(h)[vapply(h, function(v) all(!is.na(v) & nzchar(trimws(as.character(v)))), NA)]
    rec <- setdiff(rec, "designation")
    r <- classify_asc3(p, on_missing = "silent")
    expect_false(any(r$missing_data %in% rec), info = o)
    for (a in r$ambiguities) {
      m <- if (grepl("missing [0-9]+ attribute", a$reason)) strsplit(sub(".*attribute\\(s\\): ", "", a$reason), ", ")[[1]] else character(0)
      expect_false(any(m %in% rec), info = paste(o, a$rsg_code))
    }
  }
  # the filter itself: a list emptied by it is marked, and its ambiguity says
  # the recorded values do not decide the test
  p <- .asc499()
  tr <- list(great_groups = list(XX = list(code = "XX", name = "X", passed = NA,
                                           missing = c("clay_pct", "ph_h2o")),
                                 YY = list(code = "YY", name = "Y", passed = NA,
                                           missing = c("slickensides", "designation"))))
  f <- .hier_filter_recorded(tr, p)
  expect_identical(f$great_groups$XX$missing, character(0))
  expect_true(isTRUE(f$great_groups$XX$recorded_undecided))
  expect_identical(f$great_groups$YY$missing, c("slickensides", "designation"))
  u <- .usda_undecided_by_level(f, list(great_groups = NULL))
  expect_match(u$ambiguities[[1]]$reason, "recorded values do not decide it")
  # only systems that ask for it (registry `missing_filter: recorded`)
  expect_identical(.system_get("asc3")$missing_filter, "recorded")
  expect_null(.system_get("cssc3")$missing_filter)
})

# ---- item 8 -------------------------------------------------------------------

.T499 <- list(all_of = list(list(entisol_usda = list())))
.F499 <- list(all_of = list(list(gelisol_usda = list())))
.N499 <- list(all_of = list(list(no_such_diagnostic_v09499 = list())))
.tx499 <- function(code, tests) list(code = code, name = paste("Class", code), tests = tests)

test_that("item 8: a level that stops with nothing undecided is recorded", {
  skip_on_cran()
  p <- make_ferralsol_canonical()
  rules <- list(orders = list(.tx499("A", .F499), .tx499("B", .T499)),
                suborders = list(B = list(.tx499("BA", .F499), .tx499("BB", .F499))))
  r0 <- classify_hierarchical("usda", p, rules = list(orders = rules$orders), on_missing = "silent")
  r <- classify_hierarchical("usda", p, rules = rules, on_missing = "silent")
  expect_identical(r$name, "Class B")
  expect_identical(r$provisional_because, "suborders:none")
  stop_amb <- Filter(function(a) isTRUE(a$stop), r$ambiguities)
  expect_length(stop_amb, 1L)
  expect_identical(stop_amb[[1]]$level, "suborders")
  expect_identical(stop_amb[[1]]$rsg_code, "none")
  expect_match(stop_amb[[1]]$reason, "No class of the suborders list under B passed and none was left undecided")
  # the grade is not lowered by the stop
  expect_identical(r$evidence_grade, r0$evidence_grade)
  expect_false(any(grepl("^Provisional: ", r$warnings)))
  expect_true(any(grepl("No class of the suborders list under B passed", r$warnings)))
  # a level with undecided classes is not a stop: its classes are listed
  rules$suborders$B <- list(.tx499("BA", .N499), .tx499("BB", .F499))
  r <- classify_hierarchical("usda", p, rules = rules, on_missing = "silent")
  expect_identical(r$provisional_because, "suborders:BA")
  expect_length(Filter(function(a) isTRUE(a$stop), r$ambiguities), 0L)
  # the national report names the stop
  rules$suborders$B <- list(.tx499("BA", .F499))
  r <- classify_hierarchical("usda", p, rules = rules, on_missing = "silent")
  pd <- .provisional_detail(r)
  expect_identical(pd$code, "none")
  expect_match(pd$name, "the name stops at the level above")
})

test_that("item 8: the CSSC and FAO wrappers keep the stop entry", {
  skip_on_cran()
  res <- ClassificationResult$new(system = "x", name = "y",
                                  ambiguities = list(list(rsg_code = "A", reason = "r", level = "orders"),
                                                     .hier_stop_entry("great_groups", "stop")))
  expect_length(.hier_stop_ambiguities(res), 1L)
  expect_identical(.hier_stop_ambiguities(res)[[1]]$level, "great_groups")
})

test_that("item 8: the KIDPR notes still see a stop as nothing undecided", {
  skip_on_cran()
  p <- make_kidpr2008_example("CA")
  h <- p$horizons[-c(2, 3), ]
  h$bottom_cm[1] <- 45
  p$horizons <- h
  r <- classify_kidpr2008(p, on_missing = "silent")
  expect_identical(r$provisional_because, "divisions:none")
  expect_true(any(grepl("not provided by the Field Guide", r$warnings)))
})

test_that("item 8 follow-up: a stop is decided in the benchmarks and the print", {
  skip_on_cran()
  # v0.9.499 (Hugo, 2026-12-09, item 8 follow-up): a level that stops is a
  # final name; KA5's "classes:none" (p. 288) stays provisional
  expect_identical(.hier_undecided(c("great_groups:none", "suborders:BA")), "suborders:BA")
  expect_identical(.hier_undecided("classes:none"), "classes:none")
  expect_identical(.hier_undecided(NULL), character(0))
  p <- make_ferralsol_canonical()
  rules <- list(orders = list(.tx499("A", .F499), .tx499("B", .T499)),
                suborders = list(B = list(.tx499("BA", .F499))))
  r <- classify_hierarchical("usda", p, rules = rules, on_missing = "silent")
  out <- paste(cli::cli_fmt(r$print()), collapse = "\n")
  expect_match(out, "Stops: no class passed at suborders")
  expect_false(grepl("Provisional:", out))
  # benchmark_natsoil() reads the stop as decided
  q <- make_asc3_example("vertosols")
  q$site$reference_asc_order <- "VE"
  b <- with_mocked_bindings(benchmark_natsoil(list(q), verbose = FALSE),
                            classify_asc3 = function(...) r, .package = "soilKey")
  expect_identical(as.character(unname(b$results$provisional_suborder)), "")
  expect_identical(as.character(unname(b$results$provisional)), "")
})

# ---- item 14 ------------------------------------------------------------------

test_that("item 14: a B2t split between base-status classes takes the weighted mean", {
  skip_on_cran()
  p <- .asc499()
  # B21t (25 cm) eutrophic, base status 37.9; B22t (25 cm) mesotrophic, 8.75:
  # no class covers the major part; the weighted mean, 23.3, is eutrophic
  p$horizons$ca_cmol[4] <- 2; p$horizons$mg_cmol[4] <- 1.5; p$horizons$k_cmol[4] <- 0.3
  v <- vapply(c("dystrophic", "mesotrophic", "eutrophic"), function(k) base_status_asc(p, k, "b2t")$passed, NA)
  expect_identical(unname(v), c(FALSE, FALSE, TRUE))
  b <- base_status_asc(p, "eutrophic", "b2t")
  expect_true(isTRUE(b$evidence$split_by_mean))
  expect_match(b$notes, "thickness-weighted base status")
  r <- classify_asc3(p, on_missing = "silent")
  expect_match(r$name, "Eutrophic, Red Chromosol")
  # a B21t of base status 20: the mean, 14.4, is mesotrophic
  p$horizons$ca_cmol[3] <- 5; p$horizons$mg_cmol[3] <- 2.5
  v <- vapply(c("dystrophic", "mesotrophic", "eutrophic"), function(k) base_status_asc(p, k, "b2t")$passed, NA)
  expect_identical(unname(v), c(FALSE, TRUE, FALSE))
  # a horizon of the window with no base status at all: undecided, and its
  # cations named
  p <- .asc499()
  p$horizons$ca_cmol[4] <- 2; p$horizons$mg_cmol[4] <- 1.5; p$horizons$k_cmol[4] <- 0.3
  p$horizons$clay_pct[4] <- NA; p$horizons$field_texture[4] <- NA
  b <- base_status_asc(p, "eutrophic", "b2t")
  expect_true(is.na(b$passed))
  expect_true(all(c("clay_pct", "field_texture") %in% b$missing))
  # one class over the major part: unchanged, no mean
  b <- base_status_asc(.asc499(), "eutrophic", "b2t")
  expect_true(isTRUE(b$passed))
  expect_false(isTRUE(b$evidence$split_by_mean))
})

test_that("item 14: the B2 window (Dermosols, Ferrosols, Kandosols) too", {
  skip_on_cran()
  x <- list(b2 = c(FALSE, TRUE, TRUE), any_known = TRUE, maybe_b2 = c(FALSE, FALSE, FALSE),
            thick = c(10, 20, 20), h = data.frame(top_cm = c(0, 10, 30), bottom_cm = c(10, 30, 50)))
  bs <- list(lo = c(NA, 30, 8), hi = c(NA, 30, 8))
  expect_true(.asc_base_status_by_mean(NULL, x, bs, "b2", "eutrophic"))
  expect_false(.asc_base_status_by_mean(NULL, x, bs, "b2", "mesotrophic"))
  # a cation not recorded in one row: the upper bound is open
  bs$hi[3] <- Inf
  expect_false(.asc_base_status_by_mean(NULL, x, bs, "b2", "dystrophic"))
  expect_true(.asc_base_status_by_mean(NULL, x, bs, "b2", "eutrophic"))
  bs$lo[3] <- 2; bs$lo[2] <- 9
  expect_true(is.na(.asc_base_status_by_mean(NULL, x, bs, "b2", "mesotrophic")))
  # a row with no base status: undecided
  bs <- list(lo = c(NA, 30, NA), hi = c(NA, 30, NA))
  expect_true(is.na(.asc_base_status_by_mean(NULL, x, bs, "b2", "eutrophic")))
})

# ---- item 10 ------------------------------------------------------------------

test_that("item 10: two combinators in a block, or two tests in an entry, are errors", {
  skip_on_cran()
  p <- make_ferralsol_canonical()
  expect_error(evaluate_rsg_tests(p, list(any_of = list(list(entisol_usda = list())),
                                          all_of = list(list(gelisol_usda = list())))),
               "more than one combinator")
  expect_error(evaluate_rsg_tests(p, list(default = TRUE, all_of = list(list(gelisol_usda = list())))),
               "more than one combinator")
  # nested: an entry holding two combinators
  expect_error(evaluate_rsg_tests(p, list(all_of = list(list(any_of = list(list(entisol_usda = list())),
                                                             none_of = list(list(gelisol_usda = list())))))),
               "more than one test")
  # an entry naming two tests
  expect_error(evaluate_rsg_tests(p, list(all_of = list(list(entisol_usda = list(), gelisol_usda = list())))),
               "more than one test")
  # one combinator per block still works
  expect_true(isTRUE(evaluate_rsg_tests(p, list(all_of = list(list(entisol_usda = list()))))$passed))
  # the validator reports both
  m <- .collect_mixed_blocks(list(tests = list(all_of = list(list(a = list(), b = list())))))
  expect_length(m, 1L)
  expect_match(m, "a \\+ b")
  expect_length(.collect_mixed_blocks(list(tests = list(any_of = list(list(a = list())), all_of = list()))), 1L)
})
