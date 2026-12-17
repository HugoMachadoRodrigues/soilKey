# =============================================================================
# The national systems in the report (and in the Pro app).
#
# The results of the ordered national keys (classify_hierarchical(): Canada,
# Australia, New Zealand, Hungary) carry what the WRB, SiBCS and USDA results
# do not: the class assigned at each level ($levels), the classes left
# undecided before the assigned one ($provisional_because) and, for Hungary,
# every subtype and variety property of the type's table with its verdict
# ($qualifiers$status). The helpers below read those fields for the HTML and
# PDF reports; the Pro app calls the same ones, so the two say the same thing.
# A WRB, SiBCS or USDA result has no $levels; since 0.9.495 (USDA) and
# 0.9.522 (WRB, Hugo, 2026-12-16) a name reached past undecided classes
# lists them in $provisional_because, and its card shows them.
# =============================================================================

# The systems a report runs on a PedonRecord: registry ids in registry order.
# NULL gives the three that a report has always run.
.report_system_ids <- function(systems = NULL) {
  if (is.null(systems)) systems <- c("wrb2022", "sibcs", "usda")
  ids <- .system_resolve(as.character(systems), several.ok = TRUE)
  .system_ids()[.system_ids() %in% ids]
}

# Run one system other than WRB, SiBCS and USDA on a pedon for the report, as
# classify_all() calls it: on_missing = "silent" (the report lists the missing
# data itself) and the options its registry entry takes from classify_all()
# (the Australian family follows include_family).
.report_classify_other <- function(id, pedon, include_family = FALSE,
                                   specifiers = FALSE) {
  sys  <- .system_get(id)
  fn   <- get(sys$classifier, envir = asNamespace("soilKey"), mode = "function")
  vals <- list(include_family = include_family, specifiers = specifiers,
               include_familia = TRUE)
  opts <- unlist(sys$classify_all_options)
  args <- c(list(pedon, on_missing = "silent"),
            stats::setNames(lapply(unname(opts), function(v) vals[[v]]), names(opts)))
  do.call(fn, args)
}

# The warnings of a result as a report lists them: those stored in the
# result, less the CST correlation warning when the national section already
# shows the correlation (v0.9.398: in a Portuguese report it would repeat the
# section in English). The result's own warnings are unchanged.
.report_warnings <- function(res) {
  w <- as.character(res$warnings %||% character())
  if (length(w) && length(tryCatch(.cst_correlation_lines(res), error = function(e) NULL)))
    w <- w[!startsWith(w, .CST_CORRELATION_NOTE)]
  w
}

# Is the result's system marked experimental in the registry?
.result_is_experimental <- function(res) {
  id <- res$system_id
  if (is.null(id) || length(id) != 1L || is.na(id)) return(FALSE)
  e <- tryCatch(.system_get(id), error = function(e) NULL)
  identical(e$status, "experimental")
}

# A level id ("great_groups", "subtype") as a label of the report language.
.report_level_label <- function(level) {
  vapply(level, function(l) {
    key <- paste0("report.level_", l)
    v <- .report_msg(key)
    if (identical(v, key)) gsub("_", " ", l, fixed = TRUE) else v
  }, character(1), USE.NAMES = FALSE)
}

# The text before the provisional classes: an attachment system (a result
# with candidates, v0.9.346) ranks its references, it does not test them
# before one.
.provisional_intro_key <- function(res) {
  if (is.data.frame(res$candidates) && nrow(res$candidates) > 0L &&
      !.is_alternative_candidates(res$candidates)) "report.provisional_intro_attachment"
  else "report.provisional_intro"
}

# The classes left undecided before the assigned one, one row each: the level,
# the code, the class name (from the trace) and the attributes it lacked.
# Entries read "<level>:<code>", or "<level>:<class>/<code>" for a list taken
# from another class of the top level (traced as "<level>, as a <class>").
# NULL when there are none.
.provisional_detail <- function(res) {
  pb <- as.character(res$provisional_because %||% character(0))
  if (!length(pb)) return(NULL)
  tt <- tryCatch(.flatten_key_trace(res$trace), error = function(e) NULL)
  # v0.9.495 (Hugo, 2026-12-08, Russia audit C5): an entry of a profile keyed
  # inside the key ("original_soil:divisions:CR", the original soil of a
  # chemozem) is looked up in that profile's own trace, so the report shows
  # the class's name and missing attributes instead of the raw code
  sub_tt <- list()
  for (nm in names(res$trace %||% list())) {
    o <- res$trace[[nm]]
    if (is.list(o) && is.list(o$original) && length(o$original$trace))
      sub_tt[["original_soil"]] <- tryCatch(.flatten_key_trace(o$original$trace), error = function(e) NULL)
  }
  rows <- lapply(seq_along(pb), function(i) {
    parts <- strsplit(pb[i], ":", fixed = TRUE)[[1L]]
    src <- tt
    if (length(parts) >= 3L && !is.null(sub_tt[[parts[1L]]])) {
      src <- sub_tt[[parts[1L]]]
      lvl <- parts[length(parts) - 1L]
    } else lvl <- parts[1L]
    code <- sub("^.*/", "", parts[length(parts)])
    if (length(parts) < 3L || is.null(sub_tt[[parts[1L]]]))
      code <- sub("^.*/", "", sub("^[^:]*:", "", pb[i]))
    hit <- if (!is.null(src) && nrow(src))
      which(src$code == code &
              (src$phase == lvl | startsWith(src$phase, paste0(lvl, ", as a "))))
    else integer(0)
    # v0.9.523 (Hugo, 2026-12-16, WRB provisional flag): a one-level key
    # (WRB 2022, "rsgs:<code>") has a trace with no phase, so the class is
    # looked up by its code among the rows without one
    if (!length(hit) && !is.null(src) && nrow(src))
      hit <- which(src$code == code & (is.na(src$phase) | !nzchar(src$phase)))
    # v0.9.499 (Hugo, 2026-12-09, item 8): "<level>:none", a level that
    # stops with no class and nothing undecided
    if (identical(code, "none") && !length(hit))
      return(data.frame(level = parts[1L], code = code, name = .report_msg("report.stop"),
                        missing = "", stringsAsFactors = FALSE))
    data.frame(level = parts[1L], code = code,
               name = if (length(hit)) src$name[hit[1]] else "",
               missing = if (length(hit)) src$missing[hit[1]] else "",
               stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

# v0.9.495: the alternative of a provisional reading ($candidates of kind
# "alternative": the class reached if the reading of instead_of fails).
.alternative_lines <- function(res) {
  cd <- res$candidates
  if (!.is_alternative_candidates(cd)) return(NULL)
  sprintf(.report_msg("report.alternative_line"), cd$instead_of, cd$code, cd$name)
}

# v0.9.495 (Hugo, 2026-12-08, Japan audit C8): the soil phases of the
# Japanese systems (temperature, man-made, forest; SCSJ 2017 chapter V, CSCJ
# 2011), in English with the basis; they never change the class. NULL for a
# result without them, and for the FAO-Unesco phases (status column), which
# have their own section.
.jp_phase_lines <- function(res) {
  ph <- tryCatch(res$phases, error = function(e) NULL)
  if (!is.data.frame(ph) || !nrow(ph) || "status" %in% names(ph) || !"name" %in% names(ph)) return(NULL)
  bs <- if ("basis" %in% names(ph)) ph$basis else NA_character_
  sprintf("%s (%s)%s", ph$name, ph$kind %||% "",
          ifelse(is.na(bs) | !nzchar(bs), "", paste0(": ", bs)))
}

# The Hungarian subtype and variety properties to show: those the name
# carries and those the key could not decide, with the attributes that would
# decide them. NULL for a result without $qualifiers$status.
.hscs_property_table <- function(res) {
  st <- res$qualifiers$status
  if (!is.data.frame(st) || !nrow(st)) return(NULL)
  keep <- (st$named %in% TRUE) | is.na(st$passed)
  st <- st[keep, , drop = FALSE]
  if (!nrow(st)) return(NULL)
  cat <- tryCatch(.hscs_properties_rules()$properties, error = function(e) list())
  cname <- vapply(st$id, function(i) cat[[i]]$name %||% i, character(1), USE.NAMES = FALSE)
  cen   <- vapply(st$id, function(i) cat[[i]]$en %||% NA_character_, character(1),
                  USE.NAMES = FALSE)
  data.frame(
    level   = st$level,
    id      = st$id,
    label   = ifelse(st$named %in% TRUE & !is.na(st$label), st$label, cname),
    name_en = cen,
    status  = ifelse(st$named %in% TRUE, "named", "undecided"),
    missing = ifelse(st$named %in% TRUE, "", st$missing %||% ""),
    stringsAsFactors = FALSE)
}


# The 1977 analogue of a Russian soil (classify_kidpr2008(),
# qualifiers$analogue_1977): one line per row of chapter 6 that stands for
# its type ("Name of 2004 (formula), p. 140: the analogue"), or the line
# that chapter 6 has no row for it. NULL for a result without it.
.kidpr_1977_lines <- function(res) {
  a <- tryCatch(res$qualifiers$analogue_1977, error = function(e) NULL)
  if (!is.list(a) || is.null(a$status)) return(NULL)
  if (identical(a$status, "no_row"))
    return(sprintf("Chapter 6 of the Field Guide has no row for the type %s.", a$type))
  vapply(a$rows, function(r) sprintf("%s (%s), p. %d: %s.", r$name_2004, r$formula_2004, r$page, r$summary),
         character(1))
}


# Markdown marks a Russian formula writes (the alluvial ~~, the ash " and
# the backtick some texts use for it) escaped for the PDF report, so that
# AU-C~~ is not struck through.
.md_escape_marks <- function(x) gsub("([~`*_])", "\\\\\\1", x)


# ---- HTML ---------------------------------------------------------------------

# The sections of a national result's card: the experimental note, the class
# at each level, the provisional classes, the Hungarian properties, the
# phases of the FAO-Unesco legend (v0.9.386) and its other edition (v0.9.391), the 1977 analogue of a Russian
# soil, the correspondences of the RP 2008 (the WRB
# 2006 of an RP result, the RP equivalents of a CPCS result). "" for a
# result that has none of them (WRB, SiBCS, USDA).
.html_national_sections <- function(res) {
  out <- character(0)
  if (.result_is_experimental(res))
    out <- c(out, sprintf('<p class="muted">%s</p>\n',
                          .html_escape(.report_msg("report.experimental_note"))))
  lv <- res$levels
  if (is.data.frame(lv) && nrow(lv)) {
    has_en <- "name_en" %in% names(lv)
    # v0.9.495 (Hugo, 2026-12-08, Japan audit C8): the names in the
    # system's own script (Japanese, Russian), as the print shows them
    has_nat <- "name_native" %in% names(lv) && any(!is.na(lv$name_native) & nzchar(lv$name_native))
    rows <- vapply(seq_len(nrow(lv)), function(i)
      sprintf("<tr><td>%s</td><td><code>%s</code></td><td>%s</td>%s%s</tr>",
              .html_escape(.report_level_label(lv$level[i])),
              .html_escape(lv$code[i]), .html_escape(lv$name[i]),
              if (has_en) sprintf("<td>%s</td>", .html_escape(lv$name_en[i])) else "",
              if (has_nat) sprintf("<td>%s</td>", .html_escape(ifelse(is.na(lv$name_native[i]), "", lv$name_native[i]))) else ""),
      character(1))
    out <- c(out, sprintf(
      "<h3>%s</h3><table><thead><tr><th>%s</th><th>%s</th><th>%s</th>%s%s</tr></thead><tbody>%s</tbody></table>\n",
      .html_escape(.report_msg("report.levels")),
      .html_escape(.report_msg("report.level")),
      .html_escape(.report_msg("report.code")),
      .html_escape(.report_msg("report.name")),
      if (has_en) sprintf("<th>%s</th>", .html_escape(.report_msg("report.name_en"))) else "",
      if (has_nat) sprintf("<th>%s</th>", .html_escape(.report_msg("report.name_native"))) else "",
      paste(rows, collapse = "\n")))
  }
  pd <- .provisional_detail(res)
  if (!is.null(pd)) {
    items <- vapply(seq_len(nrow(pd)), function(i)
      sprintf("<li>%s: <code>%s</code> %s%s</li>",
              .html_escape(.report_level_label(pd$level[i])),
              .html_escape(pd$code[i]),
              .html_escape(pd$name[i]),
              if (nzchar(pd$missing[i]))
                sprintf(' <span class="muted">(%s)</span>',
                        .html_escape(sprintf(.report_msg("report.needs"), pd$missing[i])))
              else ""),
      character(1))
    out <- c(out, sprintf("<h3>%s</h3><p>%s</p><ul>%s</ul>\n",
                          .html_escape(.report_msg("report.provisional")),
                          .html_escape(.report_msg(.provisional_intro_key(res))),
                          paste(items, collapse = "\n")))
  }
  # v0.9.495 (Hugo, 2026-12-08, China audit, report): the class the key
  # reaches if a provisional reading fails, as the print shows it
  alt <- .alternative_lines(res)
  if (!is.null(alt))
    out <- c(out, sprintf("<h3>%s</h3><ul>%s</ul>\n",
                          .html_escape(.report_msg("report.alternative")),
                          paste(sprintf("<li>%s</li>", .html_escape(alt)), collapse = "\n")))
  hp <- .hscs_property_table(res)
  if (!is.null(hp)) {
    rows <- vapply(seq_len(nrow(hp)), function(i)
      sprintf("<tr><td>%s</td><td>%s</td><td>%s</td><td>%s</td><td>%s</td></tr>",
              .html_escape(.report_level_label(hp$level[i])),
              .html_escape(hp$label[i]), .html_escape(hp$name_en[i]),
              .html_escape(.report_msg(paste0("report.prop_", hp$status[i]))),
              .html_escape(hp$missing[i])),
      character(1))
    out <- c(out, sprintf(
      "<h3>%s</h3><p class=\"muted\">%s</p><table><thead><tr><th>%s</th><th>%s</th><th>%s</th><th>%s</th><th>%s</th></tr></thead><tbody>%s</tbody></table>\n",
      .html_escape(.report_msg("report.hscs_properties")),
      .html_escape(.report_msg("report.hscs_properties_desc")),
      .html_escape(.report_msg("report.level")),
      .html_escape(.report_msg("report.property")),
      .html_escape(.report_msg("report.name_en")),
      .html_escape(.report_msg("report.status")),
      .html_escape(.report_msg("report.would_decide")),
      paste(rows, collapse = "\n")))
  }
  cstc <- .cst_correlation_lines(res)
  if (!is.null(cstc))
    out <- c(out, sprintf("<h3>%s</h3><p class=\"muted\">%s</p><ul>%s</ul>\n",
                          .html_escape(.report_msg("report.cst_correlation")),
                          .html_escape(.report_msg("report.cst_correlation_desc")),
                          paste(sprintf("<li>%s</li>", .html_escape(cstc)), collapse = "\n")))
  jph <- .jp_phase_lines(res)
  if (!is.null(jph))
    out <- c(out, sprintf("<h3>%s</h3><p class=\"muted\">%s</p><ul>%s</ul>\n",
                          .html_escape(.report_msg("report.phases")),
                          .html_escape(.report_msg("report.phases_desc")),
                          paste(sprintf("<li>%s</li>", .html_escape(jph)), collapse = "\n")))
  fph <- .fao_phase_lines(res)
  if (!is.null(fph))
    out <- c(out, sprintf("<h3>%s</h3><p class=\"muted\">%s</p><ul>%s</ul>\n",
                          .html_escape(.report_msg("report.fao_phases")),
                          .html_escape(.report_msg("report.fao_phases_desc")),
                          paste(sprintf("<li>%s</li>", .html_escape(fph)), collapse = "\n")))
  fel <- .fao_edition_lines(res)
  if (!is.null(fel))
    out <- c(out, sprintf("<h3>%s</h3><p class=\"muted\">%s</p><ul>%s</ul>\n",
                          .html_escape(.report_msg("report.fao_crosswalk")),
                          .html_escape(.report_msg("report.fao_crosswalk_desc")),
                          paste(sprintf("<li>%s</li>", .html_escape(fel)), collapse = "\n")))
  k77 <- .kidpr_1977_lines(res)
  if (!is.null(k77))
    out <- c(out, sprintf("<h3>%s</h3><p class=\"muted\">%s</p><ul>%s</ul>\n",
                          .html_escape(.report_msg("report.kidpr_1977")),
                          .html_escape(.report_msg("report.kidpr_1977_desc")),
                          paste(sprintf("<li>%s</li>", .html_escape(k77)), collapse = "\n")))
  cw <- .rp_crosswalk_lines(res)
  if (!is.null(cw))
    out <- c(out, sprintf("<h3>%s</h3><p class=\"muted\">%s</p><ul>%s</ul>\n",
                          .html_escape(.report_msg(paste0("report.rp_crosswalk_", cw$kind))),
                          .html_escape(.report_msg(paste0("report.rp_crosswalk_", cw$kind, "_desc"))),
                          paste(sprintf("<li>%s</li>", .html_escape(cw$lines)), collapse = "\n")))
  paste(out, collapse = "")
}


# ---- PDF (Rmd) ----------------------------------------------------------------

# The same sections as Markdown for the PDF report; "" for WRB, SiBCS, USDA.
.rmd_national_sections <- function(res) {
  md_cell <- function(x) gsub("|", "/", as.character(x %||% ""), fixed = TRUE)
  out <- character(0)
  if (.result_is_experimental(res))
    out <- c(out, sprintf("_%s_\n\n", .report_msg("report.experimental_note")))
  lv <- res$levels
  if (is.data.frame(lv) && nrow(lv)) {
    has_en <- "name_en" %in% names(lv)
    rows <- vapply(seq_len(nrow(lv)), function(i)
      sprintf("| %s | %s | %s |%s", md_cell(.report_level_label(lv$level[i])),
              md_cell(lv$code[i]), md_cell(lv$name[i]),
              if (has_en) sprintf(" %s |", md_cell(lv$name_en[i])) else ""),
      character(1))
    out <- c(out, sprintf("### %s\n\n", .report_msg("report.levels")),
             sprintf("| %s | %s | %s |%s\n", .report_msg("report.level"),
                     .report_msg("report.code"), .report_msg("report.name"),
                     if (has_en) sprintf(" %s |", .report_msg("report.name_en")) else ""),
             if (has_en) "|---|---|---|---|\n" else "|---|---|---|\n",
             paste(rows, collapse = "\n"), "\n\n")
  }
  pd <- .provisional_detail(res)
  if (!is.null(pd)) {
    items <- vapply(seq_len(nrow(pd)), function(i)
      sprintf("- %s: `%s` %s%s", .report_level_label(pd$level[i]), pd$code[i],
              pd$name[i],
              if (nzchar(pd$missing[i]))
                sprintf(" (%s)", sprintf(.report_msg("report.needs"), pd$missing[i]))
              else ""),
      character(1))
    out <- c(out, sprintf("### %s\n\n%s\n\n", .report_msg("report.provisional"),
                          .report_msg(.provisional_intro_key(res))),
             paste(items, collapse = "\n"), "\n\n")
  }
  alt <- .alternative_lines(res)
  if (!is.null(alt))
    out <- c(out, sprintf("### %s\n\n", .report_msg("report.alternative")),
             paste0("- ", .md_escape_marks(alt), collapse = "\n"), "\n\n")
  hp <- .hscs_property_table(res)
  if (!is.null(hp)) {
    rows <- vapply(seq_len(nrow(hp)), function(i)
      sprintf("| %s | %s | %s | %s | %s |", md_cell(.report_level_label(hp$level[i])),
              md_cell(hp$label[i]), md_cell(hp$name_en[i]),
              md_cell(.report_msg(paste0("report.prop_", hp$status[i]))),
              md_cell(hp$missing[i])),
      character(1))
    out <- c(out, sprintf("### %s\n\n%s\n\n", .report_msg("report.hscs_properties"),
                          .report_msg("report.hscs_properties_desc")),
             sprintf("| %s | %s | %s | %s | %s |\n", .report_msg("report.level"),
                     .report_msg("report.property"), .report_msg("report.name_en"),
                     .report_msg("report.status"), .report_msg("report.would_decide")),
             "|---|---|---|---|---|\n", paste(rows, collapse = "\n"), "\n\n")
  }
  cstc <- .cst_correlation_lines(res)
  if (!is.null(cstc))
    out <- c(out, sprintf("### %s\n\n%s\n\n", .report_msg("report.cst_correlation"),
                          .report_msg("report.cst_correlation_desc")),
             paste0("- ", .md_escape_marks(cstc), collapse = "\n"), "\n\n")
  jph <- .jp_phase_lines(res)
  if (!is.null(jph))
    out <- c(out, sprintf("### %s\n\n%s\n\n", .report_msg("report.phases"),
                          .report_msg("report.phases_desc")),
             paste0("- ", .md_escape_marks(jph), collapse = "\n"), "\n\n")
  fph <- .fao_phase_lines(res)
  if (!is.null(fph))
    out <- c(out, sprintf("### %s\n\n%s\n\n", .report_msg("report.fao_phases"),
                          .report_msg("report.fao_phases_desc")),
             paste0("- ", .md_escape_marks(fph), collapse = "\n"), "\n\n")
  fel <- .fao_edition_lines(res)
  if (!is.null(fel))
    out <- c(out, sprintf("### %s\n\n%s\n\n", .report_msg("report.fao_crosswalk"),
                          .report_msg("report.fao_crosswalk_desc")),
             paste0("- ", .md_escape_marks(fel), collapse = "\n"), "\n\n")
  k77 <- .kidpr_1977_lines(res)
  if (!is.null(k77))
    out <- c(out, sprintf("### %s\n\n%s\n\n", .report_msg("report.kidpr_1977"),
                          .report_msg("report.kidpr_1977_desc")),
             paste0("- ", .md_escape_marks(k77), collapse = "\n"), "\n\n")
  cw <- .rp_crosswalk_lines(res)
  if (!is.null(cw))
    out <- c(out, sprintf("### %s\n\n%s\n\n", .report_msg(paste0("report.rp_crosswalk_", cw$kind)),
                          .report_msg(paste0("report.rp_crosswalk_", cw$kind, "_desc"))),
             paste0("- ", .md_escape_marks(cw$lines), collapse = "\n"), "\n\n")
  paste(out, collapse = "")
}
