# v0.9.523 (Hugo, 2026-12-16): the report's Provisional list of a WRB result
# names each undecided reference soil group and what it lacked.

test_that("WRB provisional entries carry the group name and missing attributes", {
  w <- classify_wrb2022(make_ferralsol_canonical(), on_missing = "silent")
  skip_if(length(w$provisional_because) == 0L, "no undecided group")
  pd <- soilKey:::.provisional_detail(w)
  expect_equal(nrow(pd), length(w$provisional_because))
  expect_true(all(nzchar(pd$name)))
  vr <- pd[pd$code == "VR", ]
  expect_equal(vr$name, "Vertisols")
  expect_match(vr$missing, "slickensides")
})

test_that("USDA provisional entries are still looked up by level", {
  u <- classify_usda(make_ferralsol_canonical(), on_missing = "silent")
  skip_if(length(u$provisional_because) == 0L, "no undecided class")
  pd <- soilKey:::.provisional_detail(u)
  expect_true(all(nzchar(pd$name) | pd$code == "none"))
})
