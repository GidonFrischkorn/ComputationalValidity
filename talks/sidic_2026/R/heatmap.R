# Validity heatmaps for the SIDIC 2026 deck (slides 8, 9 and the backups).
# Adapted from the Bern research talk (R/heatmap.R there): same layout, colour
# scale (orange -1 .. white 0 .. blue +1), tile and text sizes and row height.
#
# Differences from the Bern version:
#   - columns carry the model's own parameter names; tau is the time to peak
#     with its own sign (the manuscript's reading), not "suppression speed"
#   - both models are read from one file, data/validity_matrix.csv, written by
#     R/extract_validity_data.R (N = 100 simulated people, 100 trials per
#     condition, 250 replications; centre = median, range = 2.5 / 97.5 %)
#   - only the conflict parameter of each model (DMC: A, SSP: sd_0) is blue
#
# Needs wk_colors and theme_workshop() from _common.R.

library(ggplot2)

# APA style: no leading zero, typographic minus
fmt_r <- function(x) {
  s <- sub("^(-?)0\\.", "\\1.", sprintf("%.2f", x))
  sub("^-", "−", s)
}

# Columns, left to right: what any two-choice task has, then what the conflict
# manipulation adds. Keys are the genPar values of the package data.
dmc_params <- c(
  muc = "drift\nrate", b = "boundary", non_dec = "non-\ndecision\ntime",
  tau = "time\nto peak", A = "amplitude"
)
ssp_params <- c(
  p = "perceptual\ninput", b = "boundary", non_dec = "non-\ndecision\ntime",
  sd_0 = "spotlight\nwidth"
)
# Grey = not the conflict parameter; blue = the conflict parameter. Applied to
# the column labels only: the fill scale already means validity.
dmc_param_colors <- c(muc = "#5a6472", b = "#5a6472", non_dec = "#5a6472",
                      tau = "#5a6472", A = "#0028a5")
ssp_param_colors <- c(p = "#5a6472", b = "#5a6472", non_dec = "#5a6472",
                      sd_0 = "#0028a5")

all_scores <- c(rtdiff = "RT difference", accdiff = "accuracy difference",
                rtmean = "mean RT", accmean = "mean accuracy")

# Row height in inches is fixed; header row and margins on top.
heatmap_height <- function(n_rows) 1.5 + 1.05 * n_rows

# d: data frame with columns score, parameter, centre, lo, hi
# Build layers: rows = NULL draws the whole heatmap; rows = c(...) draws only
# the cells of those scores (character(0): none), so a slide can stack one PNG
# per click. Every layer keeps all text, transparent where hidden, and is drawn
# with draw_layer() so the layout does not move.
validity_heatmap <- function(d, scores, params, highlight = NULL,
                             show_range = TRUE, rows = NULL, header = TRUE,
                             row_labels = c("all", "rows", "none"),
                             param_colors = NULL) {
  row_labels <- match.arg(row_labels)
  d <- d[d$score %in% names(scores) & d$parameter %in% names(params), ]
  stopifnot(nrow(d) == length(scores) * length(params))
  d$hl <- d$score %in% highlight
  d$shown <- if (is.null(rows)) TRUE else d$score %in% rows
  d$score <- factor(d$score, levels = rev(names(scores)), labels = rev(scores))
  d$parameter <- factor(d$parameter, levels = names(params), labels = params)
  d$label <- fmt_r(d$centre)
  d$range <- paste0("[", fmt_r(d$lo), ", ", fmt_r(d$hi), "]")
  d$ink <- ifelse(abs(d$centre) > .55, "white", "#2d3748")

  cells <- d[d$shown, ]
  p <- ggplot(d, aes(parameter, score, fill = centre)) +
    geom_blank() +
    geom_tile(data = cells, color = "white", linewidth = 1.5) +
    geom_text(data = cells, aes(label = label, color = ink),
              size = if (show_range) 8.5 else 10,
              fontface = "bold", nudge_y = if (show_range) 0.1 else 0) +
    scale_color_identity() +
    scale_fill_gradient2(low = wk_colors[["orange"]], mid = "white",
                         high = wk_colors[["blue"]], midpoint = 0,
                         limits = c(-1, 1), guide = "none") +
    scale_x_discrete(position = "top") +
    labs(x = NULL, y = NULL) +
    theme_workshop(base_size = 22) +
    theme(panel.grid = element_blank(),
          axis.text.y = element_text(hjust = 1, size = 22),
          axis.text.x = element_text(size = 19))
  if (!is.null(param_colors)) {
    cols <- unname(param_colors[names(params)])
    p <- p + theme(axis.text.x = element_text(size = 17, colour = cols,
                                              face = "bold"))
  }
  if (show_range) {
    p <- p + geom_text(data = cells, aes(label = range, color = ink),
                       size = 4.6, nudge_y = -0.25)
  }
  if (any(cells$hl)) {
    p <- p + geom_tile(data = cells[cells$hl, ], fill = NA,
                       color = wk_colors[["orange"]], linewidth = 2.2)
  }
  if (!header) {
    p <- p + theme(axis.text.x = element_text(colour = "transparent"))
  }
  if (row_labels == "none") {
    p <- p + theme(axis.text.y = element_text(colour = "transparent"))
  } else if (row_labels == "rows") {
    keep <- unique(as.character(cells$score))
    p <- p + scale_y_discrete(labels = function(l) ifelse(l %in% keep, l, ""))
  }
  p
}

# Mean and difference scores of one model, in the heatmap's coding.
read_validity_matrix <- function(model, path = "data/validity_matrix.csv") {
  h <- read.csv(path)
  h <- h[h$model == model & h$indicator %in% c("mean", "difference"), ]
  stopifnot(nrow(h) > 0, all(h$n_reps == 250))
  data.frame(
    score = paste0(ifelse(h$measure == "RT", "rt", "acc"),
                   ifelse(h$indicator == "difference", "diff", "mean")),
    parameter = h$genPar,
    centre = h$median, lo = h$q025, hi = h$q975
  )
}

# One cell of the validity file, for the numbers quoted in text.
validity_cell <- function(model, genPar, measure, indicator,
                          path = "data/validity_matrix.csv") {
  h <- read.csv(path)
  v <- h$median[h$model == model & h$genPar == genPar & h$measure == measure &
                  h$indicator == indicator]
  stopifnot(length(v) == 1)
  v
}

scores_heatmap <- function(d, model = c("DMC", "SSP"), highlight = NULL,
                           show_range = FALSE, scores = all_scores, ...) {
  model <- match.arg(model)
  validity_heatmap(
    d, ...,
    scores = scores,
    params = if (model == "DMC") dmc_params else ssp_params,
    highlight = highlight, show_range = show_range,
    param_colors = if (model == "DMC") dmc_param_colors else ssp_param_colors
  )
}
