# v0.9.508 (Hugo, 2026-12-09, sk_mksp items 1-10): the label reader of the
# Slovak soil classification MKSP 2014 (and its 2000 edition). Synthetic
# labels only; Slovak letters written with \u escapes.

tr <- function(...) translate_sk_mksp_label(...)

test_that("the tables: counts of SF 2017 Table 1 and of MKSP 2000 (items 2, 6)", {
  t <- .skm_tables()
  expect_equal(as.vector(table(factor(t$cls$level, c("group", "type", "subtype", "variety")))),
               c(14L, 24L, 141L, 67L))
  expect_equal(as.vector(table(factor(t$m00$level, c("group", "type", "subtype")))),
               c(10L, 21L, 116L))
  expect_equal(sum(t$m00$change == "subtype_not_in_2014"), 12L)
  # the new types have no code (item 5)
  nt <- t$cls[t$cls$level == "type" & t$cls$new_in_2014 == "TRUE", ]
  expect_setequal(nt$type_sk, c("Umbrizem", "Hortizem", "Technozem"))
  expect_true(all(nt$code_2000 == ""))
  # every class has a correspondence row, and every row its 2022 columns
  expect_true(all(t$cls$class_id %in% t$wrb$class_id))
  named <- nzchar(t$wrb$wrb2015)
  expect_true(all(nzchar(t$wrb$wrb2022_rsg[named])))
  expect_false(any(nzchar(t$wrb$wrb2022_rsg[!named])))
  expect_equal(sum(t$wrb$source == "sf2017_prose"), 3L)
  # no subtype name read the same way twice within a type (item 10)
  s <- t$cls[t$cls$level == "subtype", ]
  expect_false(any(duplicated(paste(s$type_key, s$sub_stem))))
  v <- t$cls[t$cls$level == "variety", ]
  expect_false(any(duplicated(paste(v$type_key, v$var_stem))))
})

test_that("round trip: every 2014 type and subtype name, with and without diacritics", {
  t <- .skm_tables()
  s <- t$cls[t$cls$level %in% c("type", "subtype"), ]
  lab <- trimws(paste(s$type_sk, s$subtype_sk))
  x <- tr(lab)
  expect_true(all(x$status == "read"))
  expect_equal(x$class_id, s$class_id)
  y <- tr(.skm_ascii(lab))
  expect_equal(y$class_id, s$class_id)
  g <- t$cls[t$cls$level == "group", ]
  z <- tr(g$group_sk)
  expect_equal(z$class_id, g$class_id)
})

test_that("every MKSP 2000 code and name is read to its 2014 reading (items 5, 6)", {
  t <- .skm_tables()
  m <- t$m00[t$m00$level != "group", ]
  x <- tr(m$code_2000, edition = "2000")
  expect_true(all(x$status %in% c("read_2000", "subtype_not_in_2014")))
  expect_equal(x$class_id, gsub(";", "; ", m$candidates_2014, fixed = TRUE))
  y <- tr(trimws(paste(m$type_sk, m$subtype_sk)), edition = "2000")
  expect_equal(y$class_id, x$class_id)
  expect_equal(x$status == "subtype_not_in_2014", m$change == "subtype_not_in_2014")
})

test_that("a 2014 name: type, subtype and mandatory variety (item 4)", {
  x <- tr("Kambizem mod\u00e1lna nas\u00fdten\u00e1")
  expect_equal(x$status, "read")
  expect_equal(x$level, "subtype")
  expect_equal(x$class_id, "kambizem.modalna; kambizem.v.nasytena")
  expect_equal(x$variety_sk, "nas\u00fdten\u00e1")
  expect_equal(x$correspondence_level, "variety")
  expect_equal(x$wrb2022_names, "Eutric Cambisol")
  # gender endings: Ranker (m.), Slanisko (n.)
  expect_equal(tr(c("Ranker modalny", "Ranker modalna", "Slanisko modalne"))$class_id,
               c("ranker.modalny", "ranker.modalny", "slanisko.modalne"))
  # a variety printed "-": the subtype's proposal is used, with a note
  y <- tr("\u010cernozem mod\u00e1lna nas\u00fdten\u00e1")
  expect_equal(y$correspondence_level, "subtype")
  expect_match(y$notes, "no WRB name proposed for cernozem.v.nasytena")
  # a subtype printed "-": the type's
  z <- tr("Organozem kultizemn\u00e1")
  expect_equal(z$correspondence_level, "type")
  expect_equal(z$wrb2022_rsg, "Histosols; Planosols; Gleysols")
  # Umbrizem varieties are all "-": the subtype, else the type
  expect_equal(tr("Umbrizem dystrick\u00e1")$correspondence_level, "type")
})

test_that("alternatives stay alternatives, with their conditions (items 3, 4)", {
  x <- tr("Regozem modalna")
  expect_equal(x$n_alternatives, 2L)
  expect_equal(x$wrb2022_rsg, "Arenosols; Regosols")
  expect_match(x$flags, "alternatives")
  cr <- attr(x, "correspondence")[[1]]
  expect_equal(cr$wrb2015, c("Arenosol (Ochric)", "Regosol (Ochric)"))
  expect_true(all(grepl("p. 58", cr$condition)))
  # Cernozem modalna: three names, Bathycalcic with the Phaeozem (item 7)
  y <- attr(tr("\u010cernozem mod\u00e1lna"), "correspondence")[[1]]
  expect_equal(y$wrb2015, c("Haplic Chernozem", "Haplic Phaeozem (Bathycalcic)", "Haplic Kastanozem"))
  # Pseudoglej modalny: Planosol, Stagnosol, Retisol
  expect_equal(tr("Pseudoglej modalny")$wrb2022_rsg, "Planosols; Stagnosols; Retisols")
  # prose candidates at the type: Fluvizem -> Calcisols, Regosols (p. 58)
  f <- tr("Fluvizem")
  expect_match(f$flags, "prose")
  expect_match(f$wrb2022_rsg, "Calcisols")
  expect_false(grepl("prose", tr("Glej")$flags))
  # the source is named
  expect_match(f$correspondence_source, "unofficial")
})

test_that("misprints of Table 1 and the unresolved 2015 qualifiers (items 3, 7)", {
  x <- tr(c("Ranker mod\u00e1lny", "Kambizem nenas\u00fdten\u00e1", "Andozem mod\u00e1lna"))
  expect_match(x$flags[1], "misprint_read")
  expect_equal(attr(x, "correspondence")[[1]]$wrb2015[1], "Hyperskeletic Leptosol")
  expect_equal(x$wrb2022_names[2], "Dystric Cambisol")
  expect_match(x$flags[2], "misprint_read")
  # Fulvic and Melanic have no 2022 reading
  expect_match(x$flags[3], "wrb2022_unresolved")
})

test_that("codes: case sensitive letters, ASCII type codes, extra letters (item 5)", {
  x <- tr(c("KMg", "KMG", "PGG", "PGg", "\u010cMm", "CMm", "KTc", "KT\u010d", "RMm ce s/ne2", "KMmr"))
  expect_equal(x$class_id[1:3], c("kambizem.pseudoglejova", "kambizem.glejova", "pseudoglej.glejovy"))
  # Pseudoglej has no letter g in 2000 (p. 36): just outside
  expect_equal(x$status[4], "not_read")
  expect_equal(x$class_id[5], "cernozem.modalna")
  expect_equal(x$class_id[6], "cernozem.modalna")
  expect_equal(x$class_id[7:8], c("kultizem.slancova", "kultizem.ciernicova"))
  expect_true(all(grepl("code_read_as_2000", x$flags[-4])))
  expect_match(x$notes[9], "not read: 'ce s/ne2'")
  expect_match(x$notes[10], "letters after the subtype not read: 'r'")
  # a word in capitals that is not a code is read as a name
  expect_equal(tr("GLEJ")$class_id, "glej")
  # edition 2000: no 2014 flag
  expect_false(grepl("code_read_as_2000", tr("KMg", edition = "2000")$flags))
})

test_that("2000 labels: removed subtypes, split and renamed groups (item 6)", {
  x <- tr(c("KMr", "Kambizem podzolov\u00e1", "antropick\u00fdch", "hned\u00fdch", "Smonica", "ANw"),
          edition = "2000")
  expect_equal(x$status, c("subtype_not_in_2014", "subtype_not_in_2014", "ambiguous",
                           "read_2000", "read_2000", "subtype_not_in_2014"))
  expect_equal(x$class_id, c("kambizem", "kambizem", "G13; G14", "G07", "smonica", "antrozem"))
  expect_match(x$flags[3], "group_split")
  expect_match(x$notes[5], "now in group G04")
  # a 2000 subtype written with edition 2014
  y <- tr("Kambizem rubifikovan\u00e1")
  expect_equal(y$status, "subtype_not_in_2014")
  expect_match(y$notes, "a name of MKSP 2000, not of MKSP 2014")
  # a 2014 class with edition 2000
  z <- tr("Umbrizem", edition = "2000")
  expect_equal(z$class_id, "umbrizem")
  expect_match(z$flags, "not_a_2000_name")
})

test_that("group name variant, edition unknown, recoding, not read (items 8, 10)", {
  h <- tr(c("hygromorfn\u00fdch", "hydromorfn\u00fdch"))
  expect_equal(h$class_id, c("G10", "G10"))
  expect_match(h$flags[2], "name_variant")
  u <- tr("Kambizem", edition = "unknown")
  expect_match(u$flags, "edition_not_given")
  r <- tr("\u00c8ernozem mod\u00e1lna")
  expect_equal(r$class_id, "cernozem.modalna")
  expect_match(r$flags, "recoded_cp1250")
  n <- tr(c("XX", "", NA, "Kambizem xyz"))
  expect_equal(n$status[1:3], rep("not_read", 3))
  expect_equal(n$class_id[4], "kambizem")
  expect_match(n$notes[4], "words not read: xyz")
  expect_error(tr("Kambizem", edition = "1991"), "Unknown edition")
  # a subtype written before the type (item 10)
  o <- tr(c("Hnedozemn\u00e1 \u010cernozem", "pseudoglejov\u00e1 kambizem"))
  expect_equal(o$class_id, c("cernozem.hnedozemna", "kambizem.pseudoglejova"))
  expect_true(all(grepl("word_order", o$flags)))
  # a 2000 subtype written before the type, edition 2014
  q <- tr("rubifikovan\u00e1 kambizem")
  expect_equal(q$status, "subtype_not_in_2014")
})

test_that("with a pedon: compatible, not compatible, not tested (item 3)", {
  lv <- make_luvisol_canonical()
  x <- tr(c("Hnedozem mod\u00e1lna", "Kambizem mod\u00e1lna", "Organozem kultizemn\u00e1", "XX"),
          pedon = lv)
  expect_equal(x$soilkey_wrb2022[1], "Luvisols")
  expect_equal(x$compatible_wrb2022, c("compatible", "not compatible", "not compatible", "not tested"))
  lv$site$reference_sk_mksp <- "HMm"
  lv$site$reference_sk_mksp_edition <- "2000"
  y <- tr(pedon = lv)
  expect_equal(y$class_id, "hnedozem.modalna")
  expect_equal(y$edition, "2000")
})

test_that("the reader's readings stay; the key of 0.9.521 is registered (item 1 superseded)", {
  # v0.9.521 (Hugo, 2026-12-15, sk_mksp key item 1): a provisional key of
  # the 2014 types with the 2000 criteria supersedes the "no key" reading of
  # 0.9.508 for the key; the label reader and its ten readings are unchanged
  reg <- .system_registry()
  ids <- if (is.data.frame(reg)) reg[[1]] else names(reg)
  expect_true("sk_mksp" %in% ids)
  expect_true(exists("classify_sk_mksp", envir = asNamespace("soilKey")))
  f <- system.file("rules", "sk_mksp", "readings.yaml", package = "soilKey")
  rd <- yaml::read_yaml(f)$readings
  expect_identical(sum(vapply(rd, function(r) identical(r$version, "0.9.508"), TRUE)), 10L)
  expect_match(rd[[1]]$reading, "Superseded for the key on 2026-12-15")
  expect_true(file.exists(system.file("rules", "sk_mksp", "system.yaml", package = "soilKey")))
})
