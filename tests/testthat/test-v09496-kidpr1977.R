# v0.9.496 (Hugo, 2026-12-08, Russia audit C7): the local names of ISIS are
# read into the site (reference_local), and the correlation of chapter 6 of
# the Field Guide of 2008 (pp. 139-161) is read the other way round, from a
# unit of 1977 to the types of 2008 that name it. The profile below is made up
# in the shape the ISIS GraphQL service returns; no ISRIC data is stored.

.v09496_profile <- function(local = NULL) {
  list(profileCode = "XX496", countryCode = "XX", profileId = 1L,
       geog = list(latitude = 55, longitude = 37),
       localClassifications = local,
       layers = list(
         list(layerNumber = 1L, upperDepth = 0L, lowerDepth = 20L, layerName = "Ah",
              clay = list("20"), orgc = list("20")),
         list(layerNumber = 2L, upperDepth = 20L, lowerDepth = 80L, layerName = "Bt",
              clay = list("35"))))
}

test_that("the local name ISIS gives is kept on the site, as written", {
  skip_on_cran()
  loc <- list(list(profileId = 1L, classificationName = "Made-up forest soil", commonName = NULL,
                   note = "a description, not read", systemName = NULL, publicationYear = NULL))
  s <- isis_profile_to_pedon(.v09496_profile(loc))$site
  expect_identical(s$reference_local, "Made-up forest soil")
  # ISIS records neither system nor year: nothing is made up for them
  expect_null(s$reference_local_system)
  expect_null(s$reference_local_edition)
  expect_null(s$reference_local_common)
  loc[[1]]$commonName <- "made-up common name"
  loc[[1]]$systemName <- "Made-up system"
  loc[[1]]$publicationYear <- 1977L
  s <- isis_profile_to_pedon(.v09496_profile(loc))$site
  expect_identical(s$reference_local_common, "made-up common name")
  expect_identical(s$reference_local_system, "Made-up system")
  expect_identical(s$reference_local_edition, "1977")
  # none, or an empty name: no field
  expect_null(isis_profile_to_pedon(.v09496_profile())$site$reference_local)
  loc[[1]]$classificationName <- "  "
  expect_null(isis_profile_to_pedon(.v09496_profile(loc))$site$reference_local)
  # read_isis asks ISIS for them
  expect_match(.isis_profile_fields(), "localClassifications(first: 20) { classificationName", fixed = TRUE)
})

test_that("no key reads the local name", {
  skip_on_cran()
  loc <- list(list(classificationName = "Typical Chernozem"))
  a <- suppressWarnings(classify_kidpr2008(isis_profile_to_pedon(.v09496_profile()), on_missing = "silent"))
  b <- suppressWarnings(classify_kidpr2008(isis_profile_to_pedon(.v09496_profile(loc)), on_missing = "silent"))
  expect_identical(a$name, b$name)
  expect_identical(a$levels, b$levels)
})

test_that("a unit of 1977 gives the types of 2008 whose row names it (chapter 6)", {
  skip_on_cran()
  podz <- "подзолистые"
  # the podzolic subtype of the podzolic type: CA01, CB07, CB09 in full (pp. 140, 142)
  x <- .kidpr_c77_types_of(podz, in_type = podz, level = "subtype")
  expect_true(all(c("[CA01]", "[CB07]", "[CB09]") %in% x$type))
  expect_true(all(x$extent[x$type %in% c("[CA01]", "[CB07]", "[CB09]")] == "full"))
  # and partly where the table says the soils were not distinguished (CD06)
  expect_false(x$distinguished[x$type == "[CD06]"])
  expect_identical(x$extent[x$type == "[CD06]"], "partly")
  # the dark chestnut subtype, written with a hyphen as in the 1977 book: CI03
  # (mostly) and CI13 (partly), p. 147
  dk <- "тёмно-каштановые"
  y <- .kidpr_c77_types_of(dk)
  expect_setequal(y$type, c("[CI03]", "[CI13]"))
  expect_identical(y$extent[y$type == "[CI03]"], "mostly")
  # a unit the table does not print gives no row
  z <- .kidpr_c77_types_of("иллювиально-гумусовые")
  expect_identical(nrow(z), 0L)
  expect_named(z, c("type", "row", "page", "name", "level", "in_type", "extent", "distinguished"))
  # the type filter: the typical subtype of chernozems is CI01 and, partly, CI11
  ty <- .kidpr_c77_types_of("типичные",
                            in_type = "черноземы")
  expect_setequal(ty$type, c("[CI01]", "[CI11]"))
})
