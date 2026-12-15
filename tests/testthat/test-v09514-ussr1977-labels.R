# v0.9.514 (Hugo, 2026-12-14, roadmap item 16): names of the Soviet
# classification of 1977 are read to their type and subtype, with the types
# of 2008 from chapter 6 of the Field Guide of 2008, read the other way round.
# No WRB (decision D5).

test_that("the classes of 1977 are installed: 72 types, 185 subtypes, pages", {
  y <- yaml::read_yaml(system.file("rules", "ussr1977", "classes.yaml", package = "soilKey"))
  expect_length(y$types, 72L)
  expect_identical(sum(lengths(lapply(y$types, `[[`, "subtypes"))), 185L)
  pg <- vapply(y$types, function(t) as.integer(t$page), integer(1))
  expect_true(all(pg >= 11L & pg <= 211L))
  expect_true(all(diff(pg) >= 0L))
  nm <- vapply(y$types, `[[`, "", "name")
  expect_false(anyDuplicated(nm) > 0L)
  expect_false(any(grepl("почвы", nm)))
})

test_that("a type and subtype of 1977 give the types of 2008 the table names", {
  x <- translate_ussr1977_label("черноземы типичные")
  expect_identical(x$status, "read")
  expect_identical(x$level, "subtype")
  expect_identical(x$type_1977, "черноземы")
  expect_identical(x$subtype_1977, "черноземы типичные")
  # CI01 and, partly, CI11 (p. 145), as .kidpr_c77_types_of() gives them
  expect_identical(x$kidpr2008_types, "[CI01]; [CI11]")
  expect_identical(x$kidpr2008_extent, "[CI01] full; [CI11] partly")
  expect_identical(x$correspondence_level, "subtype")
  cr <- attr(x, "correspondence")[[1]]
  expect_setequal(cr$type, c("[CI01]", "[CI11]"))
})

test_that("facies, use and genus words are read and reported, other words returned", {
  x <- translate_ussr1977_label(c(
    "Дерново-подзолистые умеренно холодные промерзающие освоенные почвы",
    "черноземы обыкновенные мицелярно-карбонатные"))
  expect_identical(x$type_1977[1], "подзолистые")
  expect_identical(x$subtype_1977[1], "дерново-подзолистые")
  expect_identical(x$facies[1], "умеренно холодные промерзающие")
  expect_identical(x$use[1], "освоенные")
  expect_true(is.na(x$other_words[1]))
  # a word of later maps is not read, and is given back as written
  expect_identical(x$subtype_1977[2], "черноземы обыкновенные")
  expect_identical(x$other_words[2], "мицелярно-карбонатные")
})

test_that("the cultivated podzolic type is chosen only with its own word", {
  x <- translate_ussr1977_label(c("дерново-подзолистые", "дерново-подзолистые культурные",
                                  "подзолистые культурные"))
  expect_identical(x$type_1977, c("подзолистые", "подзолистые культурные", "подзолистые культурные"))
  expect_identical(x$subtype_1977[1:2], c("дерново-подзолистые", "дерново-подзолистые"))
  expect_identical(x$level[3], "type")
})

test_that("synonyms of the book, spelling variants and the floodplain soils are flagged (D6)", {
  x <- translate_ussr1977_label(c("буроземы", "глее-подзолистые", "темнокаштановые", "пойменные кислые"))
  expect_identical(x$status[1], "read_synonym")
  expect_identical(x$type_1977[1], "бурые лесные")
  expect_match(x$flags[1], "synonym_book")
  expect_match(x$notes[1], "p. 62", fixed = TRUE)
  expect_identical(x$subtype_1977[2], "глееподзолистые")
  expect_match(x$flags[2], "spelling_variant")
  expect_identical(x$subtype_1977[3], "темно-каштановые")
  expect_identical(x$kidpr2008_extent[3], "[CI03] mostly; [CI13] partly")
  # soilKey's reading: the alluvial group, narrowed by "kislye" to two types
  expect_identical(x$level[4], "group")
  expect_identical(x$group_1977[4], "аллювиальные")
  expect_match(x$flags[4], "synonym_soilkey")
  expect_false(grepl("spelling_variant", x$flags[4]))
  expect_match(x$notes[4], "аллювиальные дерновые кислые; аллювиальные луговые кислые", fixed = TRUE)
  expect_false(is.na(x$kidpr2008_types[4]))
})

test_that("a type of 1977 with no row in the table of 2008 is read with no type of 2008 (D2)", {
  x <- translate_ussr1977_label(c("сероземы темные", "орошаемые сероземы", "такыры", "красноземы"))
  expect_true(all(x$status == "read"))
  expect_true(all(is.na(x$kidpr2008_types)))
  expect_true(all(grepl("does not name it", x$notes)))
  expect_false(any(grepl("wrb", names(x), ignore.case = TRUE)))
})

test_that("the solonetz are found by subtype and species; a group by its types", {
  x <- translate_ussr1977_label(c("солонцы черноземные", "солонцы"))
  expect_identical(x$type_1977[1], "солонцы автоморфные")
  expect_identical(x$correspondence_level[1], "lower units of the subtype")
  expect_false(is.na(x$kidpr2008_types[1]))
  expect_identical(x$level[2], "group")
  expect_identical(x$correspondence_level[2], "group (its types)")
})

test_that("a name of 2004/2008 that is not of 1977 is read as that type (D1)", {
  x <- translate_ussr1977_label("подбуры")
  expect_identical(x$status, "read_2008")
  expect_identical(x$level, "type_2008")
  expect_false(is.na(x$kidpr2008_types))
  expect_match(x$notes, "not a name of 1977", fixed = TRUE)
  y <- translate_ussr1977_label(c("абракадабра", NA, ""))
  expect_identical(y$status, rep("not_read", 3L))
})

test_that("the label can come from the site of a pedon", {
  p <- suppressWarnings(PedonRecord$new(site = list(id = "u77", reference_ussr1977 = "серые лесные"),
                       horizons = data.frame(top_cm = 0, bottom_cm = 20)))
  x <- suppressWarnings(translate_ussr1977_label(pedon = p))
  expect_identical(x$type_1977, "серые лесные")
  expect_error(translate_ussr1977_label(), "Give `label`")
  expect_identical(nrow(translate_ussr1977_label(character(0))), 0L)
})

test_that("v0.9.520: a subtype the table writes short inside its type is found", {
  x <- translate_ussr1977_label(c(
    "луговато-черноземные",
    "собственно аллювиальные дерновые кислые"))
  expect_true(grepl("[CI01] mostly", x$kidpr2008_extent[1], fixed = TRUE))
  expect_identical(x$correspondence_level, rep("subtype (written short in the table)", 2))
  expect_identical(x$kidpr2008_types[2], "[BA01]")
})

test_that("v0.9.520: the rows of the label's use form are added", {
  x <- translate_ussr1977_label(c(
    "дерново-подзолистые освоенные",
    "дерново-подзолистые"))
  t1 <- strsplit(x$kidpr2008_types[1], "; ", fixed = TRUE)[[1]]
  t2 <- strsplit(x$kidpr2008_types[2], "; ", fixed = TRUE)[[1]]
  expect_true(all(c("[CA17]", "[CB15]", "[CD10]") %in% t1))
  expect_false("[CA17]" %in% t2)
  expect_true(all(t2 %in% t1))
  expect_identical(x$correspondence_level[1], "subtype and its use form")
  expect_true(grepl("the table names the use form", x$notes[1], fixed = TRUE))
})
