# v0.9.507 (Hugo, 2026-12-09, cn_genetic items 1-12): the label reader of
# the genetic soil classification of China (GB/T 17296-2009). Synthetic
# labels only; Chinese names written with \u escapes.

tr <- function(...) translate_cn_genetic_label(...)

test_that("the tables: counts of Table 1, Annex A and the correspondence", {
  t <- .cng_tables()
  expect_equal(nrow(t$codes), 4207L)
  expect_equal(as.vector(table(factor(t$codes$level, levels = .CNG_LEVELS))),
               c(12L, 30L, 60L, 229L, 639L, 3237L))
  # Annex A: 2 + 64 + 130 new, 7 + 2 deleted, 13 + 18 cancelled,
  # 2 + 12 + 18 moved, 4 + 98 renamed
  expect_equal(as.vector(table(factor(t$annex$table, levels = paste0("A.", 1:12)))),
               c(2L, 64L, 130L, 7L, 2L, 13L, 18L, 2L, 12L, 18L, 4L, 98L))
  expect_equal(nrow(t$corr), 60L)
  # item 4: no candidate guessed
  expect_true(all(t$corr$wrb2022_candidates == "" & t$corr$cst2001_candidates == ""))
  expect_true(all(t$corr$source == "none yet"))
  # item 9: no unmapped glyph left
  expect_false(any(grepl("?", t$codes$name_zh, fixed = TRUE)))
  # item 6: English for the 102 upper classes and 203 composed subgroups
  expect_equal(sum(t$codes$name_en_source == "working"), 102L)
  expect_equal(sum(t$codes$name_en_source == "composed"), 203L)
  expect_true(all(t$codes$name_en[t$codes$level %in% c("family", "species")] == ""))
})

test_that("round trip: every code to its name and back (item 3)", {
  t <- .cng_tables()
  x <- tr(t$codes$code)
  expect_true(all(x$status == "read"))
  expect_true(all(x$code == t$codes$code))
  # names back to the same code, except homonyms, the duplicate code and the
  # zero-padded copies of classes not subdivided
  keep <- !t$codes$homonym & !t$codes$duplicate_code & !t$codes$not_subdivided &
    !t$codes$name_zh %in% t$codes$name_zh[t$codes$not_subdivided]
  y <- tr(t$codes$name_zh[keep])
  expect_equal(y$code, t$codes$code[keep])
})

test_that("lineage at six levels: L1111111", {
  x <- tr("L1111111")
  expect_equal(x$status, "read")
  expect_equal(x$level, "species")
  expect_equal(x$order_code, "L")
  expect_equal(x$order_zh, "\u4eba\u4e3a\u571f")
  expect_equal(x$suborder_code, "L1")
  expect_equal(x$great_group_zh, "\u6c34\u7a3b\u571f")
  expect_equal(x$great_group_en, "Paddy soils")
  expect_equal(x$subgroup_code, "L111")
  expect_equal(x$subgroup_zh, "\u6f74\u80b2\u6c34\u7a3b\u571f")
  expect_equal(x$family_code, "L11111")
  expect_equal(x$family_zh, "\u6f6e\u6ce5\u7530")
  expect_equal(x$species_code, "L1111111")
  expect_equal(x$correspondence_source, "none yet")
  expect_true(is.na(x$wrb2022_candidates) && is.na(x$cst2001_candidates))
})

test_that("truncated codes, zero padding, 99 and user extensions (item 10)", {
  x <- tr(c("L111", "K20", "M41000", "L1111199", "L1111145", "L119", "L11199", "Z1", "L11111111"))
  expect_equal(x$status[1:2], c("read", "read"))
  expect_equal(x$level[1], "subgroup")
  expect_true(is.na(x$family_code[1]))
  expect_match(x$flags[2], "not_subdivided")
  expect_equal(x$name_zh[2], "\u78b1\u571f")
  expect_equal(x$level[3], "family")
  expect_match(x$flags[3], "not_subdivided")
  expect_equal(x$name_zh[4], "\u5176\u4ed6\u6f6e\u6ce5\u7530")
  expect_match(x$flags[4], "other_99")
  expect_equal(x$status[5], "user_extension")
  expect_equal(x$level[5], "family")
  expect_equal(x$code[5], "L11111")
  expect_true(is.na(x$species_code[5]))
  expect_equal(x$status[6:9], rep("not_read", 4))
})

test_that("a 99 code the standard does not print is the catch-all", {
  t <- .cng_tables()
  fam <- t$codes$code[t$codes$level == "family"]
  no99 <- fam[!paste0(fam, "99") %in% t$codes$code & !grepl("00$", fam)][1]
  skip_if(is.na(no99))
  x <- tr(paste0(no99, "99"))
  expect_equal(x$status, "read")
  expect_match(x$flags, "other_99_not_printed")
  expect_true(startsWith(x$name_zh, "\u5176\u4ed6"))
})

test_that("homonyms give every candidate; level resolves them (item 5)", {
  h <- tr("\u8910\u7ea2\u571f")
  expect_equal(h$status, "ambiguous")
  expect_true(h$ambiguous)
  expect_equal(h$n_candidates, 2L)
  expect_setequal(strsplit(h$code, "; ")[[1]], c("C112", "C2111411"))
  expect_true(is.na(h$great_group_code))   # C11 vs C21: not picked
  expect_equal(h$order_code, "C")          # shared
  cands <- attr(h, "candidates")[[1]]
  expect_setequal(cands$great_group_code, c("C11", "C21"))
  s <- tr("\u8910\u7ea2\u571f", level = "species")
  expect_equal(s$status, "read")
  expect_equal(s$code, "C2111411")
  g <- tr("\u8910\u7ea2\u571f", level = "subgroup")
  expect_equal(g$code, "C112")
})

test_that("the duplicate code C2131122 gives both species (item 5)", {
  x <- tr("C2131122")
  expect_equal(x$status, "read")
  expect_equal(x$n_candidates, 2L)
  expect_match(x$flags, "duplicate_code")
  expect_match(x$species_zh, " / ", fixed = TRUE)
  expect_equal(x$subgroup_code, "C213")
})

test_that("a name of a class not subdivided is the highest class", {
  x <- tr("\u9ec4\u7ef5\u571f")    # G11 and its padded copy G110
  expect_equal(x$status, "read")
  expect_equal(x$code, "G11")
  expect_match(x$notes, "G110")
  y <- tr("\u9ec4\u7ef5\u571f", level = "subgroup")
  expect_equal(y$code, "G110")
})

test_that("2000 codes through Annex A (item 7)", {
  x <- tr(c("H2121519", "L1123311", "B3220013", "L1151127", "A1230000", "L11229", "A1131111", "A11"),
          edition = "2000")
  # A.8: moved to another great group
  expect_equal(x$code[1], "G1311316")
  expect_equal(x$great_group_code[1], "G13")
  expect_match(x$flags[1], "moved_2000_2009")
  # A.10: moved to another family
  expect_equal(x$code[2], "L1121122")
  expect_equal(x$code[3], "B3221211")
  # A.5 and A.4: deleted, no target; only the classes above
  expect_equal(x$status[4], "deleted_in_2009")
  expect_equal(x$family_code[4], "L11511")
  expect_true(is.na(x$species_code[4]))
  expect_match(x$notes[4], "L1151112")
  expect_equal(x$status[6], "deleted_in_2009")
  expect_equal(x$subgroup_code[6], "L112")
  # A.7: code cancelled
  expect_equal(x$status[5], "code_cancelled")
  expect_equal(x$subgroup_code[5], "A123")
  # A.3: a 2009 code given as 2000
  expect_match(x$flags[7], "new_in_2009")
  # unchanged
  expect_equal(x$status[8], "read")
  # a 2000 code read as 2009 says so
  y <- tr("H2121519")
  expect_match(y$notes, "2000 code of Annex A")
  z <- tr("H2121519", edition = "unknown")
  expect_match(z$notes, "edition not given")
})

test_that("2000 names renamed in 2009 (Tables A.11, A.12)", {
  x <- tr("\u9ec4\u6591\u9752\u7d2b\u6ce5")         # 2000 name of L1151112
  expect_equal(x$code, "L1151112")
  expect_match(x$flags, "name_2000")
  y <- tr("\u71e5\u8910\u6ce5\u571f")               # 2000 name of family C21611
  expect_equal(y$code, "C21611")
})

test_that("spelling variants: explicit list, flagged (item 8)", {
  x <- tr(c("\u77f3\u7070\u571f",                    # G21 without (yan)
            "\u9ec3\u58e4",                          # huang rang, traditional
            "\u7845\u8d28\u7c97\u9aa8\u571f",        # G254 without yan
            "\u6f6e\u6ce5\u7530\u571f\u5c5e",        # family + tushu
            "\uff2c\uff11\uff11\uff11",              # full-width code
            "\u77f3\u7070\uff08\u5ca9\uff09\u571f")) # full-width brackets
  expect_equal(x$status, c("read_variant", "read_variant", "read_variant", "read_variant",
                           "read", "read"))
  expect_equal(x$code, c("G21", "A21", "G254", "L11111", "L111", "G21"))
  expect_true(all(grepl("variant", x$flags[1:4])))
  # no generic tolerance: a one-character slip is not read
  expect_equal(tr("\u7816\u7ea2\u58e5")$status, "not_read")
  # sha for the sha of the standard (measured variant)
  s <- tr("\u6f6e\u6ce5\u6c99\u7530")   # family L11112 written with the water-radical sha
  expect_equal(s$code, "L11112")
  expect_equal(s$status, "read_variant")
})

test_that("the misprint, the corrected glyphs and the uncertain species (item 9)", {
  x <- tr(c("A1221499", "C215", "A1351414", "G11014"))
  expect_equal(x$name_zh[1], "\u5176\u4ed6\u7845\u8d28\u9ec4\u8272\u8d64\u7ea2\u58e4")
  expect_match(x$flags[1], "misprint")
  expect_equal(x$name_zh[2], "\u587f\u571f")
  expect_match(x$flags[2], "glyph_corrected")
  expect_match(x$flags[3], "uncertain")
  expect_equal(x$name_zh[4], "\u9ec4\u58a1\u571f")
  # the family name alone reads the family, not the misprinted species
  expect_equal(tr("\u7845\u8d28\u9ec4\u8272\u8d64\u7ea2\u58e4")$code, "A12214")
})

test_that("English names: working upper classes, composed subgroups (item 6)", {
  x <- tr(c("A", "A11", "A111", "L111", "H215", "A132", "L11111"))
  expect_equal(x$name_en[1:5], c("Ferralitic soils", "Latosols", "Typic Latosols",
                                 "Waterloggogenic paddy soils", "Salinized fluvo-aquic soils"))
  expect_true(is.na(x$name_en[6]))   # not a modifier + great group
  expect_true(is.na(x$name_en[7]))   # families keep the Chinese
})

test_that("hints from the subgroup name (item 2)", {
  x <- tr(c("H215", "L114", "A111"))
  expect_match(x$name_hints[1], "Salic")
  expect_match(x$name_hints[2], "Gleyic")
  expect_true(is.na(x$name_hints[3]))
})

test_that("unreadable labels and bad arguments", {
  x <- tr(c(NA, "", "Haplic latored soil"))
  expect_equal(x$status, rep("not_read", 3))
  expect_error(tr("A11", edition = "1998"), "Unknown edition")
  expect_error(tr(c("A11", "B11"), edition = c("2009", "2000", "2009")), "one value")
})

test_that("with a pedon: site columns read; empty correspondence is not tested (item 3)", {
  skip_on_cran()
  p <- make_cst2001_example("K3")
  p$site$reference_cn_genetic_code <- "A1311111"
  p$site$reference_cn_genetic_edition <- "2009"
  x <- translate_cn_genetic_label(pedon = p)
  expect_equal(x$code, "A1311111")
  expect_false(is.na(x$soilkey_cst2001))
  expect_equal(x$compatible_cst2001, "not tested")
  expect_equal(x$compatible_wrb2022, "not tested")
})

test_that("a declared genetic notation stays the Chinese horizon notation of the CST (follow-up c)", {
  # the column is a horizon notation, not a class label
  expect_equal(.cst_notation(list(designation_system = "genetic")), "chinese")
  expect_equal(.cst_notation(list(designation_system = "GSC")), "chinese")
  # a genetic label in the site is read by the label reader only
  p <- make_cst2001_example("K3")
  r0 <- classify_cst2001(p, on_missing = "silent")$name
  p$site$reference_cn_genetic <- "\u7816\u7ea2\u58e4"
  expect_equal(classify_cst2001(p, on_missing = "silent")$name, r0)
  expect_equal(translate_cn_genetic_label(pedon = p)$code, "A11")
})

test_that("Second Survey names through the Third Survey norm (addendum)", {
  t <- .cng_tables()
  expect_equal(nrow(t$aliases), 49L)
  # no alias is itself a name of the standard
  expect_false(any(t$aliases$alias %in% t$codes$name_zh))
  # every target code is in the standard with its name
  tc <- unlist(strsplit(t$aliases$target_codes, ";", fixed = TRUE))
  expect_true(all(tc %in% t$codes$code))
  x <- tr(c("\u9ad8\u5c71\u8349\u7538\u571f",          # gaoshan caodian tu (Table 4)
            "\u8910\u6f6e\u571f",                          # he chao tu (Table 5)
            "\u5ca9\u6027\u571f",                          # yanxing tu (Table 3, conditional)
            "\u83dc\u56ed\u571f",                          # caiyuan tu (no target)
            "\u6cb3\u6de4\u571f",                          # heyu tu: alias and 2000 name
            "\u9ecf\u78d0\u9ec4\u68d5\u58e4"))           # nianpan huangzong rang (Table 1)
  expect_equal(x$status, c("read_alias", "read_alias", "ambiguous", "not_read", "ambiguous", "read_alias"))
  expect_equal(x$code[1], "M11")
  expect_equal(x$code[2], "H213")
  expect_setequal(strsplit(x$code[3], "; ")[[1]], c("G23", "G21"))
  expect_setequal(strsplit(x$code[5], "; ")[[1]], c("L1111114", "G132"))
  expect_equal(x$code[6], "B12")
  expect_match(x$flags[1], "alias_third_survey")
  expect_match(x$notes[1], "alias (Third Survey norm, table 4, p. 29)", fixed = TRUE)
  expect_match(x$notes[4], "Third Survey norm, table 3", fixed = TRUE)
  # with a level, only the old names of that level: hong tu is an old great
  # group (Table 3), not a soil species
  expect_equal(tr("\u7ea2\u571f")$code, "G12")
  expect_equal(tr("\u7ea2\u571f", level = "species")$status, "not_read")
})
