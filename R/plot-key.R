# =============================================================================
# v0.9.470 -- two figures of a classification: the profile as it was described
# (plot_profile()) and the path a key took through it (plot_key_path()). They
# come from the book "Keying Soils with R", where they recur in every chapter.
# =============================================================================

# Colours of the statuses a key can give a class.
.key_status_colours <- c(
  selected    = "#1b5e20",
  passed      = "#66bb6a",
  undecided   = "#f9a825",
  info        = "#90caf9",
  failed      = "#d9d9d9",
  `ruled out` = "#eeeeee"
)

# The rows of a key trace, with long runs of failed tests folded into one row.
# A key that tests a hundred classes before it settles is still read as a
# handful of decisions: what it ruled out, where it hesitated, where it stopped.
.key_path_rows <- function(result, fold_after = 4L) {
  kt <- key_trace_table(result)
  if (nrow(kt) == 0L)
    stop("plot_key_path(): the result has no key trace to draw.", call. = FALSE)
  kt$status <- as.character(kt$status)
  kt$status[kt$status == "indeterminate"] <- "undecided"
  # a class that passed and is then selected appears twice in a row: keep the
  # stronger mark
  nx <- c(kt$code[-1], NA)
  nxs <- c(kt$status[-1], NA)
  kt <- kt[!(kt$status == "passed" & !is.na(nx) & nx == kt$code &
               !is.na(nxs) & nxs == "selected"), ]
  kt$phase <- sub("_assigned$", "", kt$phase)
  out <- list()
  run <- integer()
  flush <- function() {
    if (length(run) > fold_after) {
      out[[length(out) + 1L]] <<- data.frame(
        phase = kt$phase[run[1]], code = "",
        label = sprintf("%d classes ruled out", length(run)),
        status = "ruled out", missing = "")
    } else if (length(run)) {
      out[[length(out) + 1L]] <<- data.frame(
        phase = kt$phase[run], code = kt$code[run],
        label = sprintf("%s  %s", kt$code[run], kt$name[run]),
        status = kt$status[run], missing = kt$missing[run])
    }
    run <<- integer()
  }
  for (i in seq_len(nrow(kt))) {
    if (kt$status[i] == "failed" &&
        (length(run) == 0L || kt$phase[run[1]] == kt$phase[i])) {
      run <- c(run, i)
    } else {
      flush()
      if (kt$status[i] == "failed") run <- i else
        out[[length(out) + 1L]] <- data.frame(
          phase = kt$phase[i], code = kt$code[i],
          label = sprintf("%s  %s", kt$code[i], kt$name[i]),
          status = kt$status[i], missing = kt$missing[i])
    }
  }
  flush()
  rows <- do.call(rbind, out)
  rows$step <- seq_len(nrow(rows))
  rows
}


#' Draw the path a key took through a profile
#'
#' Draws the trace of a classification as a column read from top to bottom:
#' the classes the key tested, in order, coloured by what it decided about
#' each. A class it could not rule out is amber, with the attributes that were
#' missing beside it. Long runs of classes that failed are folded into one row.
#'
#' Requires the suggested package \pkg{ggplot2}.
#'
#' @param result A \code{\link{ClassificationResult}}, from any of the
#'   \code{classify_*()} functions.
#' @param title Optional title of the figure.
#' @param fold_after A run of more than this many consecutive failed classes of
#'   the same level is folded into one row that counts them.
#' @return A \code{ggplot} object.
#' @seealso \code{\link{key_trace_table}} for the same path as a table,
#'   \code{\link{plot_profile}}.
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' res <- classify_wrb2022(make_ferralsol_canonical(), on_missing = "silent")
#' plot_key_path(res)
#' @export
plot_key_path <- function(result, title = NULL, fold_after = 4L) {
  if (!requireNamespace("ggplot2", quietly = TRUE))
    stop("Package 'ggplot2' is required for plot_key_path() -- install with ",
         "install.packages('ggplot2')", call. = FALSE)
  step <- status <- label <- note <- NULL # columns read inside aes()
  rows <- .key_path_rows(result, fold_after = fold_after)
  rows$status <- factor(rows$status, levels = names(.key_status_colours))
  short_needs <- function(m) {
    a <- trimws(strsplit(m, ",")[[1]])
    if (length(a) > 3L)
      paste0(paste(a[1:3], collapse = ", "), " +", length(a) - 3L, " more")
    else paste(a, collapse = ", ")
  }
  open <- rows$status == "undecided" & nzchar(rows$missing)
  rows$note <- ""
  if (any(open))
    rows$note[open] <- paste("needs", vapply(rows$missing[open], short_needs, ""))
  ggplot2::ggplot(rows, ggplot2::aes(y = step)) +
    ggplot2::geom_tile(ggplot2::aes(x = 0.5, fill = status),
                       width = 1, height = 0.86, colour = "white") +
    ggplot2::geom_text(ggplot2::aes(x = 0.03, label = label), hjust = 0,
                       size = 3.3,
                       colour = ifelse(rows$status == "selected", "white", "#212121")) +
    ggplot2::geom_text(ggplot2::aes(x = 1.04, label = note), hjust = 0,
                       size = 2.8, colour = "#8d6e00") +
    ggplot2::scale_y_reverse(breaks = NULL) +
    ggplot2::scale_x_continuous(limits = c(0, 2.5), breaks = NULL) +
    ggplot2::scale_fill_manual(values = .key_status_colours, drop = TRUE,
                               name = NULL) +
    ggplot2::labs(title = title, x = NULL, y = NULL) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(legend.position = "bottom",
                   panel.grid = ggplot2::element_blank(),
                   plot.title.position = "plot")
}


#' Draw a profile to depth in its Munsell colours
#'
#' Draws the horizons of one profile to depth, each in its moist Munsell
#' colour (grey when the colour is not recorded), with the designations on the
#' right and a depth axis. It is a base-graphics figure, drawn with
#' \code{aqp::plotSPC()}.
#'
#' Requires the suggested package \pkg{aqp}.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param label Optional title of the figure.
#' @param ... Further arguments passed to \code{aqp::plotSPC()}.
#' @return \code{NULL}, invisibly. Called for the figure it draws.
#' @seealso \code{\link{plot_key_path}}, \code{\link{PedonRecord}}.
#' @examplesIf requireNamespace("aqp", quietly = TRUE)
#' plot_profile(make_ferralsol_canonical(), label = "Ferralsol")
#' @export
plot_profile <- function(pedon, label = NULL, ...) {
  if (!requireNamespace("aqp", quietly = TRUE))
    stop("Package 'aqp' is required for plot_profile() -- install with ",
         "install.packages('aqp')", call. = FALSE)
  if (!inherits(pedon, "PedonRecord"))
    stop("plot_profile(): `pedon` must be a PedonRecord.", call. = FALSE)
  spc <- pedon$to_aqp()
  h <- aqp::horizons(spc)
  ok <- !is.na(h$munsell_hue_moist) & !is.na(h$munsell_value_moist) &
    !is.na(h$munsell_chroma_moist)
  h$soil_colour <- "#bdbdbd"
  if (any(ok)) {
    col <- aqp::munsell2rgb(h$munsell_hue_moist[ok], h$munsell_value_moist[ok],
                            h$munsell_chroma_moist[ok])
    h$soil_colour[ok] <- ifelse(is.na(col), "#bdbdbd", col)
  }
  aqp::horizons(spc) <- h[, c(aqp::idname(spc), aqp::hzidname(spc), "soil_colour")]
  # the depth axis sits in a right margin of its own, clear of the names
  op <- graphics::par(mar = c(0.5, 0, 2, 3.5))
  on.exit(graphics::par(op))
  aqp::plotSPC(spc, color = "soil_colour", name = "designation",
               cex.names = 0.9, width = 0.3, n = 1.5, x.idx.offset = 0.05,
               print.id = FALSE, depth.axis = list(line = -1, cex = 0.8),
               max.depth = max(h$bottom_cm, na.rm = TRUE), ...)
  if (!is.null(label)) graphics::title(label, line = 0.5, cex.main = 1)
  invisible(NULL)
}
