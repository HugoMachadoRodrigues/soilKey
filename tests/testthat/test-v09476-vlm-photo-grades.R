# v0.9.476: the findings of the chapter "Photographs and documents" of the
# book Keying Soils with R, run against soilKey 0.9.474.
#   1. default_model("anthropic") named a model that does not exist (404);
#   2. ellmer's default output cap (4096) cut the JSON of a whole profile and
#      the extractor spent all its retries on the same cut;
#   3. a photo band coloured one horizon only;
#   4. the horizon schema had no water-dispersible clay;
#   5. extracted_vlm was graded below inferred_prior although it outranks it.


# ---- 1 and 2: the Anthropic provider -----------------------------------------

test_that("the Anthropic provider gets a model that exists and a 32000 cap", {
  skip_on_cran()
  expect_equal(soilKey:::default_model("anthropic"), "claude-opus-5-5")
  p <- soilKey:::.vlm_anthropic_params(NULL)
  expect_equal(p$max_tokens, 32000L)
  # a cap the caller set is kept, and so are the other parameters
  p <- soilKey:::.vlm_anthropic_params(list(max_tokens = 1000, temperature = 0))
  expect_equal(p$max_tokens, 1000)
  expect_equal(p$temperature, 0)
  p <- soilKey:::.vlm_anthropic_params(list(temperature = 0))
  expect_equal(p$max_tokens, 32000L)
})

test_that("vlm_provider() hands the cap to ellmer without calling the API", {
  skip_on_cran()
  skip_if_not_installed("ellmer")
  skip_if_not_installed("withr")
  withr::local_envvar(ANTHROPIC_API_KEY = "sk-test")
  ch <- vlm_provider("anthropic")
  m <- ch$get_model_object()
  expect_equal(m@name, "claude-opus-5-5")
  expect_equal(m@params$max_tokens, 32000L)
  ch <- vlm_provider("anthropic", model = "claude-sonnet-5-5",
                     params = ellmer::params(max_tokens = 16000))
  expect_equal(ch$get_model_object()@params$max_tokens, 16000)
})

test_that("a response cut at the cap stops at once, without retries", {
  skip_on_cran()
  cut <- '{"horizons":[{"top_cm":0,"bottom_cm":15,"designation":"A","clay_pct":{"value":50,'
  mock <- MockVLMProvider$new(responses = list(cut, cut, cut, cut))
  pr <- PedonRecord$new(site = list(id = "cut"))
  err <- tryCatch(
    extract_horizons_from_pdf(pr, provider = mock, pdf_text = "A 0-15 cm; clay 500 g/kg"),
    error = function(e) e)
  expect_s3_class(err, "soilKey_vlm_truncated")
  expect_match(conditionMessage(err), "output cap")
  expect_equal(mock$call_count, 1L)   # up to v0.9.475: 4 calls
})

test_that("truncation is read from the provider's finish reason or the text", {
  skip_on_cran()
  tr <- soilKey:::response_truncated
  plain <- new.env()
  expect_true(tr(plain, '{"a": [1, 2'))
  expect_true(tr(plain, 'Here it is: {"a": "abc'))
  expect_true(tr(plain, '<think>still thinking'))
  expect_false(tr(plain, 'no json here'))
  expect_false(tr(plain, '{"a": 1} and some prose'))
  skip_if_not_installed("ellmer")
  chat <- new.env()
  chat$last_turn <- function() ellmer::AssistantTurn(finish_reason = "max_tokens")
  expect_true(tr(chat, "{}"))
  chat$last_turn <- function() ellmer::AssistantTurn(finish_reason = "success")
  expect_false(tr(chat, "not json"))
})

test_that("an invalid but complete response is still retried", {
  skip_on_cran()
  good <- '{"horizons":[{"top_cm":0,"bottom_cm":15,"designation":"A"}]}'
  mock <- MockVLMProvider$new(responses = list("Sorry, here goes.", good))
  pr <- extract_horizons_from_pdf(PedonRecord$new(site = list(id = "retry")),
                                  provider = mock, pdf_text = "A 0-15 cm")
  expect_equal(mock$call_count, 2L)
  expect_equal(attr(pr, "vlm_extraction")$attempts, 2L)
})


# ---- 4: water-dispersible clay ----------------------------------------------

test_that("water-dispersible clay is in the schema and reaches the pedon", {
  skip_on_cran()
  sch <- jsonlite::fromJSON(system.file("schemas", "horizon.json",
                                        package = "soilKey"),
                            simplifyVector = FALSE)
  props <- sch$properties$horizons$items$properties
  expect_true("water_dispersible_clay_pct" %in% names(props))
  ans <- paste0(
    '{"horizons":[{"top_cm":0,"bottom_cm":15,"designation":"A",',
    '"clay_pct":{"value":50,"confidence":0.95},',
    '"water_dispersible_clay_pct":{"value":20,"confidence":0.95,',
    '"source_quote":"Water-dispersible clay 200 g/kg"}}]}')
  pr <- extract_horizons_from_pdf(PedonRecord$new(site = list(id = "wdc")),
                                  provider = MockVLMProvider$new(responses = list(ans)),
                                  pdf_text = "A 0-15 cm")
  expect_equal(pr$horizons$water_dispersible_clay_pct, 20)
  expect_true(any(pr$provenance$attribute == "water_dispersible_clay_pct"))
  prompt <- paste(readLines(system.file("prompts", "extract_horizons.md",
                                        package = "soilKey")), collapse = "\n")
  expect_match(prompt, "water_dispersible_clay_pct", fixed = TRUE)
})


# ---- 3: photo bands, horizon by horizon -------------------------------------

.clarion <- function() {
  PedonRecord$new(
    site = list(id = "Clarion"),
    horizons = data.frame(
      designation = c("Ap", "A1", "A2", "Bw1", "Bw2", "C1", "C2"),
      top_cm      = c(0, 18, 30, 46, 66, 91, 132),
      bottom_cm   = c(18, 30, 46, 66, 91, 132, 152)))
}

.clarion_answer <- paste0(
  '{"horizons":[',
  '{"top_cm":0,"bottom_cm":45,"designation":"A","munsell_moist":',
  '{"hue":"10YR","value":3,"chroma":2,"confidence":0.3}},',
  '{"top_cm":45,"bottom_cm":115,"designation":"B","munsell_moist":',
  '{"hue":"5YR","value":4,"chroma":4,"confidence":0.3}}]}')

.png <- function() {
  f <- tempfile(fileext = ".png")
  grDevices::png(f, width = 60, height = 120)
  graphics::par(mar = c(0, 0, 0, 0)); graphics::plot.new()
  grDevices::dev.off()
  f
}

test_that("each horizon takes the colour of the band over most of it", {
  skip_on_cran()
  # The book's Clarion photograph: two bands over seven described horizons.
  # Up to v0.9.475 only the Ap and the Bw1 got a colour.
  pr <- extract_munsell_from_photo(
    .clarion(), .png(),
    MockVLMProvider$new(responses = list(.clarion_answer)))
  h <- pr$horizons
  expect_equal(nrow(h), 7L)
  expect_equal(h$munsell_hue_moist,
               c("10YR", "10YR", "10YR", "5YR", "5YR", "5YR", NA))
  # the designations stay the surveyor's
  expect_equal(h$designation, c("Ap", "A1", "A2", "Bw1", "Bw2", "C1", "C2"))
  # C1 (91-132) lies 24 of 41 cm in the 45-115 band: confidence 0.3 * 24/41
  pv <- pr$provenance[pr$provenance$horizon_idx == 6L &
                        pr$provenance$attribute == "munsell_hue_moist", ]
  expect_equal(pv$confidence, 0.3 * 24 / 41)
  expect_match(pv$notes, "photo band 45-115 cm covers 59% of the horizon")
  # A2 (30-46) lies 15 of 16 cm in the 0-45 band and takes its colour
  pv <- pr$provenance[pr$provenance$horizon_idx == 3L &
                        pr$provenance$attribute == "munsell_hue_moist", ]
  expect_equal(pv$confidence, 0.3 * 15 / 16)
})

test_that("a horizon with no band over half of it stays without colour", {
  skip_on_cran()
  pr <- PedonRecord$new(site = list(id = "split"),
                        horizons = data.frame(designation = c("A", "B"),
                                              top_cm = c(0, 20),
                                              bottom_cm = c(20, 60)))
  # B (20-60) is split 15 / 15 / 10 by three bands: none covers half of it
  ans <- paste0('{"horizons":[',
    '{"top_cm":0,"bottom_cm":35,"munsell_moist":{"hue":"10YR","value":3,"chroma":2,"confidence":0.8}},',
    '{"top_cm":35,"bottom_cm":50,"munsell_moist":{"hue":"7.5YR","value":4,"chroma":4,"confidence":0.8}},',
    '{"top_cm":50,"bottom_cm":60,"munsell_moist":{"hue":"5YR","value":4,"chroma":6,"confidence":0.8}}]}')
  pr <- extract_munsell_from_photo(pr, .png(),
                                   MockVLMProvider$new(responses = list(ans)))
  expect_equal(pr$horizons$munsell_hue_moist, c("10YR", NA))
  expect_equal(nrow(pr$horizons), 2L)
})


# ---- 5: grades follow the authority order ------------------------------------

test_that("grade letters follow the authority order", {
  skip_on_cran()
  src <- c("measured", "predicted_spectra", "extracted_vlm",
           "inferred_prior", "user_assumed")
  g <- soilKey:::.source_to_grade(src)
  expect_equal(g, c("A", "B", "C", "D", "E"))
  # authority falls exactly as the grade letter rises
  expect_equal(order(-soilKey:::provenance_authority(src)), order(g))
})

test_that("a model reading below confidence 0.5 is graded D", {
  skip_on_cran()
  pg <- soilKey:::.provenance_grade
  expect_equal(pg(c("extracted_vlm", "extracted_vlm", "extracted_vlm"),
                  c(0.95, 0.3, NA)),
               c("C", "D", "C"))
  # confidence lowers nothing but a model reading
  expect_equal(pg(c("measured", "inferred_prior"), c(0.1, 0.9)), c("A", "D"))
})

test_that("a document read by the model grades C, a photo without a card D", {
  skip_on_cran()
  pr <- .clarion()
  pr <- extract_munsell_from_photo(pr, .png(),
                                   MockVLMProvider$new(responses = list(.clarion_answer)))
  expect_equal(soilKey:::compute_evidence_grade(pr), "D")
  pg <- compute_per_attribute_evidence_grade(pr)
  expect_true(all(pg$grade == "D"))

  ans <- paste0('{"horizons":[{"top_cm":0,"bottom_cm":15,"designation":"A",',
                '"clay_pct":{"value":50,"confidence":0.95}}]}')
  pd <- extract_horizons_from_pdf(PedonRecord$new(site = list(id = "doc")),
                                  provider = MockVLMProvider$new(responses = list(ans)),
                                  pdf_text = "A 0-15 cm")
  expect_equal(soilKey:::compute_evidence_grade(pd), "C")
})

test_that("a value a stronger source replaced no longer counts", {
  skip_on_cran()
  pr <- PedonRecord$new(site = list(id = "replaced"),
                        horizons = data.frame(designation = "A", top_cm = 0,
                                              bottom_cm = 20, clay_pct = NA_real_))
  pr$add_measurement(1, "clay_pct", 30, source = "inferred_prior", confidence = 0.6)
  expect_equal(soilKey:::compute_evidence_grade(pr), "D")
  pr$add_measurement(1, "clay_pct", 34, source = "measured")
  # up to v0.9.475 the replaced prior row kept the profile at C
  expect_equal(soilKey:::compute_evidence_grade(pr), "A")
  expect_equal(compute_per_attribute_evidence_grade(pr)$grade, "A")
  # a model reading replaces the prior and the grade goes up, not down
  pq <- PedonRecord$new(site = list(id = "up"),
                        horizons = data.frame(designation = "A", top_cm = 0,
                                              bottom_cm = 20, clay_pct = NA_real_))
  pq$add_measurement(1, "clay_pct", 30, source = "inferred_prior")
  pq$add_measurement(1, "clay_pct", 34, source = "extracted_vlm", confidence = 0.95)
  expect_equal(pq$horizons$clay_pct, 34)
  expect_equal(soilKey:::compute_evidence_grade(pq), "C")
})

test_that("a value written over a stronger one with overwrite = TRUE counts (v0.9.477)", {
  skip_on_cran()
  pr <- PedonRecord$new(site = list(id = "overwritten"),
                        horizons = data.frame(designation = "A", top_cm = 0,
                                              bottom_cm = 20, clay_pct = NA_real_))
  pr$add_measurement(1, "clay_pct", 34, source = "measured")
  # refused: a weaker source leaves the value and records no row
  pr$add_measurement(1, "clay_pct", 30, source = "predicted_spectra")
  expect_equal(pr$horizons$clay_pct, 34)
  expect_equal(soilKey:::compute_evidence_grade(pr), "A")
  # written: the prediction now holds the cell, and the grade says so
  pr$add_measurement(1, "clay_pct", 31, source = "predicted_spectra",
                     confidence = 0.7, overwrite = TRUE)
  expect_equal(pr$horizons$clay_pct, 31)
  expect_equal(soilKey:::compute_evidence_grade(pr), "B")
  expect_equal(compute_per_attribute_evidence_grade(pr)$grade, "B")
})
