# v0.9.509: the Romanian soil taxonomy (SRTS 2012), classify_ro_srts2012():
# the registry entry, the twelve examples, and synthetic profiles just
# inside and just outside the decision points of the key (the reading sheet
# ro_srts2012, labels tier 1; items 1-30 decided by Hugo on 2026-12-09).
# No labelled Romanian profiles are held locally.

# A copy of a profile with some horizon columns (whole, or by row as a
# named list) and site values replaced.
srts_mod <- function(p, ..., site = NULL) {
  h <- data.table::copy(p$horizons)
  a <- list(...)
  for (n in names(a)) {
    v <- a[[n]]
    if (is.list(v)) for (i in names(v)) data.table::set(h, as.integer(i), n, v[[i]])
    else data.table::set(h, j = n, value = v)
  }
  s <- p$site
  if (!is.null(site)) s <- utils::modifyList(s, site)
  PedonRecord$new(site = s, horizons = h)
}

srts_codes <- function(p) {
  r <- classify_ro_srts2012(p, on_missing = "silent")
  lv <- r$levels
  list(class = lv$code[lv$level == "classes"][1L], type = lv$code[lv$level == "types"][1L],
       name = r$name, grade = r$evidence_grade, sub = r$qualifiers$subtype_code, res = r)
}

srts_ex <- make_ro_srts2012_example

test_that("the system is registered with order 22", {
  s <- soilkey_systems()
  expect_true("ro_srts2012" %in% s$id)
  reg <- .system_get("ro_srts2012")
  expect_identical(as.integer(reg$order), 22L)
  expect_identical(.system_resolve("srts"), "ro_srts2012")
  r <- classify_ro_srts2012(srts_ex("luvisoluri"), on_missing = "silent")
  expect_identical(r$system_id, "ro_srts2012")
  rd <- yaml::read_yaml(system.file("rules", "ro_srts2012", "readings.yaml", package = "soilKey"))$readings
  expect_identical(sum(vapply(rd, function(z) is.numeric(z$item), NA)), 30L)
  st <- yaml::read_yaml(system.file("rules", "ro_srts2012", "subtypes.yaml", package = "soilKey"))
  expect_length(st$types, 29L)
  expect_identical(sum(lengths(st$types)), 266L)
  expect_true(all(unlist(st$types) %in% names(st$qualifiers)))
  k <- yaml::read_yaml(system.file("rules", "ro_srts2012", "key.yaml", package = "soilKey"))$classes
  expect_identical(vapply(k, `[[`, "", "code"),
                   c("HIS", "ANT", "VER", "PRO", "SAL", "SPO", "AND", "HID", "CER", "UMB", "LUV", "CAM"))
  ty <- yaml::read_yaml(system.file("rules", "ro_srts2012", "types", "types.yaml", package = "soilKey"))$types
  expect_identical(sum(lengths(ty)), 29L)
  expect_setequal(names(st$types), unlist(lapply(ty, function(z) vapply(z, `[[`, "", "code"))))
})

test_that("each example keys to its class and type with nothing undecided", {
  want <- c(histisoluri = "HIS/TB", antrisoluri = "ANT/AT", vertisoluri = "VER/VS", protisoluri = "PRO/AS",
            salsodisoluri = "SAL/SC", spodisoluri = "SPO/PD", andisoluri = "AND/AN", hidrisoluri = "HID/GS",
            cernisoluri = "CER/CZ", umbrisoluri = "UMB/NS", luvisoluri = "LUV/LV", cambisoluri = "CAM/EC")
  for (k in names(want)) {
    r <- srts_codes(srts_ex(k))
    expect_identical(paste(r$class, r$type, sep = "/"), want[[k]], info = k)
    expect_identical(r$grade, "A", info = k)
    expect_length(r$res$ambiguities, 0L)
  }
})

test_that("the subtype is the set of qualifiers of the type's list, tipic when none applies (items 23, 24)", {
  r <- srts_codes(srts_ex("cernisoluri"))
  expect_identical(r$sub, "CZti")
  expect_identical(r$name, "Cernoziom tipic")
  st <- r$res$qualifiers$status
  expect_identical(st$id, c("ti", "ka", "fr", "rz", "pa", "cb", "ar", "gr", "vs", "gc", "sc", "ac", "al", "qq", "li"))
  expect_false(any(is.na(st$value)))
  r <- srts_codes(srts_ex("salsodisoluri"))
  expect_identical(r$name, "Solonceac proxicalcaric proxihiponatric")
  expect_identical(r$sub, "SCka-ac")
  expect_true(all(c("SCka", "SCac") %in% r$res$levels$code[r$res$levels$level == "subtypes"]))
  # a Faeoziom over a dark Bv: cambic, not calcaric or argic
  p <- srts_mod(srts_ex("cambisoluri"), designation = c("Am", "Bv1", "Bv2", "C"),
                oc_pct = list(`1` = 2.5), munsell_value_moist = list(`1` = 2, `2` = 3),
                munsell_chroma_moist = list(`1` = 2, `2` = 3), munsell_value_dry = list(`1` = 3),
                bs_pct = 80, sum_bases_cmol = list(`1` = 16), cec_ph82_cmol = list(`1` = 18),
                bottom_cm = list(`1` = 30), top_cm = list(`2` = 30))
  r <- srts_codes(p)
  expect_identical(c(r$class, r$type, r$sub), c("CER", "FZ", "FZcb"))
})

test_that("the colour of the Bv under an Am decides Cernisoluri against Cambisoluri (items 7, 8)", {
  base <- function(v, ch) srts_mod(srts_ex("cambisoluri"), designation = c("Am", "Bv1", "Bv2", "C"),
                                   oc_pct = list(`1` = 2.5), munsell_value_moist = list(`1` = 2, `2` = v),
                                   munsell_chroma_moist = list(`1` = 2, `2` = ch), munsell_value_dry = list(`1` = 3),
                                   bs_pct = 80, sum_bases_cmol = list(`1` = 16), cec_ph82_cmol = list(`1` = 18),
                                   bottom_cm = list(`1` = 30), top_cm = list(`2` = 30))
  expect_identical(srts_codes(base(3, 3))$class, "CER")
  expect_identical(srts_codes(base(4, 3))$class, "CAM")
  expect_identical(srts_codes(base(3, 4))$class, "CAM")
  # coatings on the ped faces suffice (item 8)
  p <- srts_mod(base(4, 4), coatings_value_moist = list(`2` = 3), coatings_chroma_moist = list(`2` = 2))
  expect_identical(srts_codes(p)$class, "CER")
  # the colour unrecorded leaves the class undecided
  r <- srts_codes(base(NA_real_, NA_real_))
  expect_identical(r$grade, "C")
})

test_that("a W within 50 cm makes the Hidrisoluri only when 50 cm thick (item 4)", {
  lv <- srts_ex("luvisoluri")
  thin <- srts_mod(lv, designation = c("Ao", "ElvW", "BtW", "Bt2", "C"), reduction_colours_pct = c(0, 60, 60, 0, 0),
                   redox_segregations_location = c(NA, "ped faces", "ped faces", NA, NA),
                   bottom_cm = list(`3` = 60), top_cm = list(`4` = 60))
  expect_identical(srts_codes(thin)$class, "LUV")
  thick <- srts_mod(lv, designation = c("Ao", "ElvW", "BtW", "BtW2", "C"), reduction_colours_pct = c(0, 60, 60, 60, 0),
                    redox_segregations_location = c(NA, "ped faces", "ped faces", "ped faces", NA))
  r <- srts_codes(thick)
  expect_identical(c(r$class, r$type), c("HID", "SG"))
})

test_that("Gr within 50 cm makes a Gleiosol; a Gox does not (item 11)", {
  hd <- srts_ex("hidrisoluri")
  r <- srts_codes(srts_mod(hd, designation = c("Am", "AG", "CG"), reduction_colours_pct = c(0, 60, 80), top_cm = c(0, 30, 45)))
  expect_identical(c(r$class, r$type), c("HID", "GS"))
  r <- srts_codes(srts_mod(hd, designation = c("Am", "AGox", "CGox"), reduction_colours_pct = c(0, 40, 40), top_cm = c(0, 30, 45)))
  expect_false(identical(r$class, "HID"))
})

test_that("rock within 25 cm makes a Litosol, within 4 cm no soil (item 9)", {
  rk <- function(d, des = c("Ao", "AC", "Bv", "R")) {
    srts_mod(srts_ex("umbrisoluri"), designation = des, top_cm = c(0, 10, d - 5, d),
             bottom_cm = c(10, d - 5, d, d + 20), munsell_value_moist = c(4, 4, 4, NA))
  }
  r <- srts_codes(rk(22))
  expect_identical(c(r$class, r$type), c("PRO", "LS"))
  r <- srts_codes(rk(30, c("Ao", "AC", "AC", "R")))
  expect_identical(c(r$class, r$type), c("PRO", "RS"))
  expect_true("li" %in% r$res$qualifiers$subtype)
  r <- classify_ro_srts2012(srts_mod(rk(22), top_cm = c(0, 1, 2, 3), bottom_cm = c(1, 2, 3, 40)), on_missing = "silent")
  expect_true(is.na(r$name))
  expect_true(any(grepl("ground without soil", r$warnings)))
})

test_that("an Es that is continuous makes the Podzol, otherwise the Prepodzol (item 18)", {
  sp <- srts_ex("spodisoluri")
  expect_identical(srts_codes(sp)$type, "PD")
  r <- srts_codes(srts_mod(sp, designation = c("Ao", "AE", "Bhs", "Bs", "C"),
                           munsell_value_moist = list(`2` = 4), munsell_value_dry = list(`2` = 5)))
  expect_identical(c(r$class, r$type), c("SPO", "EP"))
  r <- srts_codes(srts_mod(sp, boundary_topography = list(`2` = "broken")))
  expect_identical(r$type, "EP")
})

test_that("salts and sodium within 50 cm make the Salsodisoluri (item 13)", {
  sl <- srts_ex("salsodisoluri")
  expect_identical(srts_codes(sl)$class, "SAL")
  r <- srts_codes(srts_mod(sl, designation = c("A", "AC", "C"), ec_dS_m = c(2, 2, 2), esp_pct = c(3, 3, 3)))
  expect_false(identical(r$class, "SAL"))
  r <- srts_codes(srts_mod(sl, designation = c("A", "ACna", "C"), ec_dS_m = c(2, 2, 2), esp_pct = c(3, 25, 20)))
  expect_identical(c(r$class, r$type), c("SAL", "SN"))
})

test_that("erosion makes an Antrosol only when recorded as very strong (item 22)", {
  expect_identical(srts_codes(srts_ex("antrisoluri"))$sub, "ATer")
  r <- srts_codes(srts_mod(srts_ex("antrisoluri"), site = list(erosion_degree = "Eg1")))
  expect_false(identical(r$class, "ANT"))
  r <- srts_codes(srts_mod(srts_ex("antrisoluri"), site = list(erosion_degree = NA, anthropic_truncation = TRUE)))
  expect_identical(c(r$class, r$type, r$sub), c("ANT", "AT", "ATdc"))
  r <- srts_codes(srts_mod(srts_ex("antrisoluri"), site = list(erosion_degree = NA, mechanical_mixing_depth_cm = 60)))
  expect_identical(r$sub, "ATad")
})

test_that("the chroma of the Am decides Cernoziom against Kastanoziom", {
  cz <- srts_ex("cernisoluri")
  expect_identical(srts_codes(cz)$type, "CZ")
  r <- srts_codes(srts_mod(cz, munsell_chroma_moist = list(`1` = 3, `2` = 3), munsell_value_moist = list(`1` = 3),
                           munsell_chroma_dry = list(`1` = 3, `2` = 3)))
  expect_identical(c(r$class, r$type), c("CER", "KZ"))
  # no Cca and no secondary carbonates: Faeoziom
  r <- srts_codes(srts_mod(cz, designation = c("Am", "AC", "C", "C2"), caco3_pct = 0, secondary_carbonates_pct = 0))
  expect_identical(r$type, "FZ")
})

test_that("a Bzy under a dark A makes the Vertosol, otherwise the Pelosol", {
  vs <- srts_ex("vertisoluri")
  expect_identical(srts_codes(vs)$type, "VS")
  r <- srts_codes(srts_mod(vs, munsell_chroma_moist = 3, munsell_value_moist = 4, munsell_chroma_dry = 3, munsell_value_dry = 5))
  expect_identical(c(r$class, r$type), c("VER", "PE"))
})

test_that("clay CEC above 24 and V below 53 % make the Alosol (item 16)", {
  al <- function(cec) srts_mod(srts_ex("luvisoluri"), cec_cmol = c(12, 10, cec, cec, 15), clay_pct = c(18, 17, 32, 32, 24),
                               bs_pct = c(40, 38, 40, 40, 60), sum_bases_cmol = NA_real_, cec_ph82_cmol = NA_real_)
  expect_identical(srts_codes(al(8))$type, "AL")     # 25 me/100 g clay
  expect_identical(srts_codes(al(7.36))$type, "LV")  # 23 me/100 g clay
  r <- srts_codes(al(8))
  expect_true(any(grepl("bs_pct", r$res$warnings)))  # V read from pH 7 (item 6)
})

test_that("the Romanian notation is read only when declared or shown by two of its symbols (item 26)", {
  nd <- function(d, ds = NULL) {
    p <- srts_ex("hidrisoluri")
    s <- p$site
    s$designation_system <- ds
    srts_mod(PedonRecord$new(site = s, horizons = p$horizons), designation = d)
  }
  x <- .srts_x(nd(c("Am", "AGox", "CGr")))
  expect_false(x$srts)
  x <- .srts_x(nd(c("Am", "Cca", "CGox")))
  expect_true(x$srts)
  x <- .srts_x(nd(c("Ah", "Bw", "Cg"), ds = "srts"))
  expect_true(x$srts)
  x <- .srts_x(nd(c("Am", "Cca", "CGox"), ds = "wrb"))
  expect_false(x$srts)
  # the country declares nothing
  p <- nd(c("Ah", "Bw", "Cg"))
  expect_false(.srts_x(p)$srts)
  # the declared notation is a notation of today for the other keys
  expect_identical(.desg_declared_notation(list(designation_system = "ro_srts2012")), "present")
  expect_identical(.desg_declared_notation(list(designation_system = "Romanian")), "present")
})

test_that("missing data leave the class undecided, not met", {
  p <- srts_ex("luvisoluri")
  r <- srts_codes(srts_mod(p, clay_pct = NA_real_, clay_films_amount = NA_character_,
                           designation = c("A", "E", "B1", "B2", "C")))
  expect_true(identical(r$grade, "C") || is.na(r$class))
})

test_that("the package code of the key is ASCII", {
  skip_if_not(dir.exists(test_path("..", "..", "R")))
  for (f in c("designation-srts.R", "diagnostics-srts.R", "key-srts.R", "srts-subtypes.R")) {
    txt <- readLines(test_path("..", "..", "R", f), encoding = "UTF-8", warn = FALSE)
    expect_false(any(grepl("[^\\x01-\\x7F]", txt, perl = TRUE)), info = f)
  }
})

test_that("without segregable organic matter recorded the Umbrisoluri key to Nigrosol, with a note (item 20, p. 87)", {
  u <- srts_ex("umbrisoluri")
  expect_identical(srts_codes(u)$type, "NS")  # a mull is recorded
  r <- srts_codes(srts_mod(u, site = list(humus_form = NA)))
  expect_identical(c(r$class, r$type), c("UMB", "NS"))
  expect_identical(r$grade, "A")
  expect_length(r$res$ambiguities, 0L)
  expect_true(any(grepl("Segregable organic matter not recorded", r$res$warnings)))
  expect_identical(srts_codes(srts_mod(u, site = list(humus_form = "moder")))$type, "HS")
})

test_that("decisions resting on numbers the text does not give cap the grade at C (R4, R7)", {
  # R4: artefacts between 0 and 100 % decide the anthropogenic material
  r <- srts_codes(srts_mod(srts_ex("cambisoluri"), artefacts_pct = c(10, 5, 0, 0)))
  expect_identical(c(r$class, r$grade), c("CAM", "C"))
  expect_true(any(grepl("reading R4", r$res$warnings)))
  # R7: the slope decides clinogleic
  cm <- srts_mod(srts_ex("cambisoluri"), designation = c("Ao", "Bvw", "BvGox", "CGox"),
                 reduction_colours_pct = c(0, 30, 30, 30),
                 redox_segregations_location = c(NA, "ped faces", "within peds", "within peds"),
                 site = list(slope_pct = 8, groundwater_kind = NA))
  r <- srts_codes(cm)
  expect_identical(c(r$class, r$type), c("CAM", "EC"))
  expect_true("cl" %in% r$res$qualifiers$subtype)
  expect_identical(r$grade, "C")
  expect_true(any(grepl("reading R7", r$res$warnings)))
  expect_identical(srts_codes(srts_ex("cambisoluri"))$grade, "A")
})

test_that("an andic qualifier resting on the proxy caps the grade at C (reading R6, Hugo's rules)", {
  cm <- srts_ex("cambisoluri")
  r <- srts_codes(cm)
  expect_identical(r$grade, "A")
  p <- srts_mod(cm, al_ox_pct = c(0.6, 0.8, 0.7, 0.3), fe_ox_pct = c(0.6, 0.6, 0.6, 0.3))
  r <- srts_codes(p)
  expect_true("an" %in% r$res$qualifiers$subtype)
  expect_true(isTRUE(r$res$qualifiers$andic_proxy))
  expect_identical(r$grade, "C")
  expect_true(any(grepl("andic qualifier rests on the proxy", r$res$warnings)))
})
