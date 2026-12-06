# v0.9.487: a name reached past an undecided class holds only if that class
# fails, so it is inferred by elimination: the evidence grade is at most C.

.T7 <- list(all_of = list(list(entisol_usda = list())))
.F7 <- list(all_of = list(list(gelisol_usda = list())))
.N7 <- list(all_of = list(list(no_such_diagnostic_v09487 = list())))
.tx7 <- function(code, tests) list(code = code, name = paste("Class", code), tests = tests)

test_that("past an undecided order the grade is C and a warning says why", {
  p <- make_andosol_canonical()   # grade A from its data
  expect_identical(soilKey:::compute_evidence_grade(p, NULL), "A")
  rules <- list(orders = list(.tx7("A", .N7), .tx7("B", .T7)))
  r <- soilKey:::classify_hierarchical("usda", p, rules = rules, on_missing = "silent")
  expect_identical(r$rsg_or_order, "Class B")
  expect_identical(r$evidence_grade, "C")
  expect_true(any(grepl("past 1 undecided class", r$warnings)))
})

test_that("with no undecided class before it the grade is kept", {
  p <- make_andosol_canonical()
  rules <- list(orders = list(.tx7("A", .F7), .tx7("B", .T7)))
  r <- soilKey:::classify_hierarchical("usda", p, rules = rules, on_missing = "silent")
  expect_identical(r$evidence_grade, "A")
  expect_false(any(grepl("undecided class", r$warnings)))
})

test_that("past an undecided suborder the grade is C as well", {
  p <- make_andosol_canonical()
  rules <- list(orders = list(.tx7("B", .T7)),
                suborders = list(B = list(.tx7("BA", .N7), .tx7("BB", .T7))))
  r <- soilKey:::classify_hierarchical("usda", p, rules = rules, on_missing = "silent")
  expect_identical(r$evidence_grade, "C")
})
