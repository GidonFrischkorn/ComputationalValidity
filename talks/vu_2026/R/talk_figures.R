# Figures for the SIDIC 2026 deck. draw_layer(), corr_icon() and dmc_figure()
# come from the Bern research talk (R/talk_figures.R there); dmc_figure() is
# relabelled, the others are unchanged. ssp_figure(), reliability_plot() and
# transfer_plot() are new.
# Needs wk_colors and theme_workshop() from _common.R and fmt_r() from
# R/heatmap.R.

library(ggplot2)

# Draw a build layer with the layout of the full figure: copies the gtable
# widths and heights of `full` into `layer`, so the panel sits at the same
# pixels in every layer even when some labels of the layer are blank.
draw_layer <- function(layer, full) {
  g <- ggplotGrob(layer)
  f <- ggplotGrob(full)
  g$widths <- f$widths
  g$heights <- f$heights
  grid::grid.newpage()
  grid::grid.draw(g)
}

# Slide 3: schematic correlation matrix (an icon, not data) --------------------
# Unchanged from the Bern deck. Diagonal = reliability, off-diagonal =
# correlation between tasks. Values are schematic but inside the published
# range: reliabilities from Rey-Mermet et al. (2018, Table 4), Draheim et al.
# (2021) and Hedge et al. (2018, Table 2); correlations within the -.27 to .22
# span of Rey-Mermet et al. (2018, Tables 5 and 8).
# layer: "all" the whole icon; "frame" the task names and caption only;
# "diagonal" / "offdiag" those cells only (text kept but transparent).
corr_icon <- function(layer = c("all", "frame", "diagonal", "offdiag")) {
  layer <- match.arg(layer)
  tasks <- c("Stroop", "flanker", "antisaccade", "stop-signal")
  r <- matrix(c(.75, -.20,  .13,  .21,
               -.20,  .50,  .06, -.17,
                .13,  .06,  .95,  .00,
                .21, -.17,  .00,  .70), 4, 4)
  d <- expand.grid(x = tasks, y = tasks)
  d$r <- as.vector(r)
  d$x <- factor(d$x, levels = tasks)
  d$y <- factor(d$y, levels = rev(tasks))
  diag <- as.character(d$x) == as.character(d$y)
  ramp <- function(x, cols, lo, hi) {
    f <- grDevices::colorRamp(cols, space = "Lab")
    grDevices::rgb(f(pmin(pmax((x - lo) / (hi - lo), 0), 1)), maxColorValue = 255)
  }
  d$fill <- ifelse(
    diag,
    ramp(d$r, c("#f0f2f5", wk_colors[["blue"]]), 0, 1),
    ramp(d$r, c("#e7b487", "#f0f2f5", "#8497d1"), -.40, .40)
  )
  cells <- switch(layer, all = d, frame = d[0, ], diagonal = d[diag, ],
                  offdiag = d[!diag, ])
  p <- ggplot(d, aes(x, y, fill = fill)) +
    geom_blank() +
    geom_tile(data = cells, color = "white", linewidth = 2) +
    scale_fill_identity(guide = "none") +
    scale_x_discrete(position = "top") +
    labs(x = NULL, y = NULL) +
    coord_equal(clip = "off") +
    theme_workshop(base_size = 26) +
    theme(panel.grid = element_blank(),
          axis.text.x = element_text(angle = 30, hjust = 0, vjust = 0),
          plot.margin = margin(10, 70, 10, 10),
          plot.caption = element_text(size = 16, color = wk_colors[["grey"]],
                                      hjust = 1)) +
    labs(caption = "schematic, not data")
  if (layer %in% c("diagonal", "offdiag")) {
    p <- p + theme(axis.text = element_text(colour = "transparent"),
                   plot.caption = element_text(colour = "transparent"))
  }
  p
}

# Slide 7, left: schematic diffusion model for conflict tasks ------------------
# Expected paths only (no noise), Ulrich et al. (2015): automatic activation
# E[X_a(t)] = A exp(-t/tau) (e t / ((a-1) tau))^(a-1) with shape a = 2, so it
# peaks at A when t = tau; controlled path mu_c t; congruent = controlled +
# automatic, incongruent = controlled - automatic. Values are illustrative.
# Colours: the amplitude A in blue and bold (the conflict parameter); the time
# to peak, boundary and controlled drift in grey.
dmc_figure <- function() {
  A <- .3; tau <- .12; muc <- 2.3; bound <- 1
  t <- seq(0, .62, by = .001)
  xa <- A * exp(-t / tau) * (exp(1) * t / tau)
  cong <- muc * t + xa; inc <- muc * t - xa
  rt_c <- t[which(cong >= bound)[1]]; rt_i <- t[which(inc >= bound)[1]]
  top <- rbind(data.frame(t = t[t <= rt_c], y = cong[t <= rt_c], cond = "congruent"),
               data.frame(t = t[t <= rt_i], y = inc[t <= rt_i], cond = "incongruent"))
  ctrl <- data.frame(t = t[muc * t <= bound], y = (muc * t)[muc * t <= bound])
  k <- 1.6; y0 <- -1.05
  bot <- rbind(data.frame(t = t, y = y0 + k * xa, cond = "congruent"),
               data.frame(t = t, y = y0 - k * xa, cond = "incongruent"))
  ink <- c(congruent = "#1a2340", incongruent = wk_colors[["orange"]])
  blue <- wk_colors[["blue"]]; grey <- "#5a6472"
  ggplot() +
    annotate("segment", x = 0, xend = .62, y = bound, yend = bound,
             colour = "#1a2340", linewidth = 1.4) +
    annotate("segment", x = 0, xend = .62, y = 0, yend = 0,
             colour = "#a8b8e0", linewidth = .8) +
    annotate("text", x = 0, y = bound + .14, label = "boundary",
             hjust = 0, size = 6.2, colour = grey) +
    geom_line(data = ctrl, aes(t, y), colour = grey, linewidth = 1.2,
              linetype = "22") +
    annotate("text", x = .49, y = .74, label = "controlled\ndrift",
             hjust = 0, size = 6, colour = grey, lineheight = .85) +
    geom_line(data = top, aes(t, y, colour = cond, linetype = cond),
              linewidth = 2.2) +
    annotate("segment", x = rt_c, xend = rt_i, y = bound + .24, yend = bound + .24,
             colour = "#1a2340", linewidth = 1,
             arrow = grid::arrow(ends = "both", length = grid::unit(.12, "in"),
                                 type = "closed")) +
    annotate("text", x = rt_i, y = bound + .40,
             label = "RT difference", hjust = 1, size = 7, colour = "#1a2340") +
    annotate("text", x = 0, y = .84, label = "congruent", hjust = 0,
             size = 7, colour = ink[["congruent"]]) +
    annotate("text", x = .30, y = .13, label = "incongruent", hjust = 0,
             size = 7, colour = ink[["incongruent"]]) +
    annotate("text", x = .62, y = -1.62, label = "time", hjust = 1, size = 6.2,
             colour = grey) +
    annotate("text", x = .62, y = y0 + k * A + .30,
             label = "automatic activation", hjust = 1, size = 6.2,
             colour = "#1a2340") +
    annotate("segment", x = 0, xend = .62, y = y0, yend = y0,
             colour = "#a8b8e0", linewidth = .8) +
    geom_line(data = bot, aes(t, y, colour = cond, linetype = cond),
              linewidth = 2.2) +
    # A: height of the peak
    annotate("segment", x = tau, xend = tau, y = y0, yend = y0 + k * A,
             colour = blue, linewidth = 1.2, linetype = "dotted") +
    annotate("segment", x = -.015, xend = -.015, y = y0, yend = y0 + k * A,
             colour = blue, linewidth = 1.6,
             arrow = grid::arrow(length = grid::unit(.1, "in"), type = "closed")) +
    annotate("text", x = tau + .025, y = y0 + k * A + .13, label = "amplitude",
             hjust = 0, size = 6.6, colour = blue, fontface = "bold") +
    # tau: time of the peak
    annotate("segment", x = 0, xend = tau, y = y0 - k * A - .18,
             yend = y0 - k * A - .18, colour = grey, linewidth = 1.4,
             arrow = grid::arrow(length = grid::unit(.1, "in"), type = "closed")) +
    annotate("text", x = tau + .025, y = y0 - k * A - .18, label = "time to peak",
             hjust = 0, size = 5.8, colour = grey) +
    scale_colour_manual(values = ink, guide = "none") +
    scale_linetype_manual(values = c(congruent = "solid", incongruent = "42"),
                          guide = "none") +
    coord_cartesian(xlim = c(-.07, .62), ylim = c(-1.95, 1.48), expand = FALSE,
                    clip = "off") +
    theme_void() +
    theme(plot.background = element_rect(fill = "transparent", colour = NA))
}

# Slide 7, right: schematic shrinking spotlight model --------------------------
# White et al. (2011): attention is a Gaussian centred on the target whose
# standard deviation shrinks linearly from sd_0; the drift is the sum of the
# perceptual input of each item weighted by its share of the spotlight. Two
# moments of one incongruent trial: at stimulus onset the spotlight covers the
# flankers, later it has narrowed onto the target. Schematic, not fitted; the
# widths 1.5 and 0.42 (in item spacings) are illustrative.
ssp_figure <- function() {
  blue <- wk_colors[["blue"]]; grey <- "#5a6472"; orange <- wk_colors[["orange"]]
  x <- seq(-2.9, 2.9, by = .01)
  spot <- function(sd, x0, y0, h) {
    data.frame(x = x + x0, y = y0 + h * exp(-x^2 / (2 * sd^2)))
  }
  # arrow glyphs as triangles: flankers point left, the target points right
  tri <- function(cx, cy, dir, id) {
    w <- .30; hh <- .15
    data.frame(x = cx + dir * c(-w, w, -w), y = cy + c(-hh, 0, hh), id = id)
  }
  row_of <- function(x0, y0, tag) {
    do.call(rbind, lapply(-2:2, function(i) {
      tri(x0 + i, y0, if (i == 0) 1 else -1, paste(tag, i))
    }))
  }
  x1 <- 0; x2 <- 7.4; ya <- 0
  arrows <- rbind(row_of(x1, ya, "on"), row_of(x2, ya, "late"))
  arrows$target <- grepl(" 0$", arrows$id)
  s1 <- spot(1.5, x1, .42, 1.25); s2 <- spot(.42, x2, .42, 1.25)
  ggplot() +
    geom_ribbon(data = s1, aes(x, ymin = .42, ymax = y), fill = "#a8b8e0", alpha = .55) +
    geom_line(data = s1, aes(x, y), colour = blue, linewidth = 1.6) +
    geom_ribbon(data = s2, aes(x, ymin = .42, ymax = y), fill = "#a8b8e0", alpha = .55) +
    geom_line(data = s2, aes(x, y), colour = blue, linewidth = 1.6) +
    geom_polygon(data = arrows[!arrows$target, ], aes(x, y, group = id), fill = "#1a2340") +
    geom_polygon(data = arrows[arrows$target, ], aes(x, y, group = id), fill = orange) +
    # width of the spotlight at onset: the conflict parameter
    annotate("segment", x = x1 - 1.5, xend = x1 + 1.5, y = 1.95, yend = 1.95,
             colour = blue, linewidth = 1.6,
             arrow = grid::arrow(ends = "both", length = grid::unit(.1, "in"),
                                 type = "closed")) +
    annotate("text", x = x1, y = 2.2, label = "spotlight width", size = 6.6,
             colour = blue, fontface = "bold") +
    annotate("text", x = x1, y = -.55, label = "stimulus onset", size = 6.2,
             colour = grey) +
    annotate("text", x = x2, y = -.55, label = "later", size = 6.2, colour = grey) +
    annotate("segment", x = 3.2, xend = 4.3, y = .95, yend = .95, colour = grey,
             linewidth = 1.2,
             arrow = grid::arrow(length = grid::unit(.12, "in"), type = "closed")) +
    annotate("text", x = 3.75, y = 1.22, label = "shrinks", size = 5.8, colour = grey) +
    coord_cartesian(xlim = c(-3.1, 10.5), ylim = c(-.8, 2.45), expand = FALSE,
                    clip = "off") +
    theme_void() +
    theme(plot.background = element_rect(fill = "transparent", colour = NA))
}

# Slide 10: reliability against validity for the conflict parameter -----------
# data/reliability_validity.csv (R/extract_validity_data.R): RT scores, N = 100,
# one point per replication, 50 / 100 / 200 trials per condition. Reliability =
# odd-even split-half, Spearman-Brown corrected, estimated in each sample.
# layer: "all" everything; build layers "frame" (axes only), "mean" (mean RT),
# "diff" (RT difference with its trial labels), "bound" (the sqrt(reliability)
# curve).
# Limits are fixed and text is kept (transparent) in every layer; draw the
# layers with draw_layer(layer, full).
reliability_plot <- function(layer = c("all", "frame", "mean", "diff", "bound"),
                             model = "DMC",
                             path = "data/reliability_validity.csv") {
  layer <- match.arg(layer)
  d <- read.csv(path)
  d <- d[d$model == model, ]
  stopifnot(nrow(d) == 250 * 3 * 2)
  blue <- wk_colors[["blue"]]; grey <- wk_colors[["grey"]]; ink <- "#2d3748"
  med <- aggregate(cbind(rec, reliability) ~ indicator + nTrials, data = d, FUN = median)
  md <- med[med$indicator == "difference", ]
  # fixed limits for every layer; no replication may fall outside them
  # (the lower x limit widens for the SSP, whose RT difference is less reliable)
  xlim <- c(min(.18, floor(min(d$reliability) * 10) / 10 - .02), 1.03)
  ylim <- c(-.5, 1.04)
  stopifnot(d$reliability > xlim[1], d$reliability < xlim[2],
            d$rec > ylim[1], d$rec < ylim[2])
  bound <- data.frame(x = seq(max(xlim[1], 0), 1, .005))
  bound$y <- sqrt(bound$x)
  show <- function(what) layer %in% c("all", what)
  p <- ggplot(d, aes(reliability, rec)) +
    geom_blank() +  # trains the scales in layers that draw no points
    geom_hline(yintercept = 0, linewidth = .4,
               color = if (layer %in% c("all", "frame")) grey else "transparent") +
    scale_x_continuous(breaks = c(.2, .4, .6, .8, 1),
                       labels = c(".2", ".4", ".6", ".8", "1")) +
    scale_y_continuous(breaks = c(0, .5, 1), labels = c("0", ".5", "1")) +
    coord_cartesian(xlim = xlim, ylim = ylim, expand = FALSE) +
    labs(x = "reliability (split-half)",
         y = if (model == "DMC") "validity for the amplitude"
             else "validity for the spotlight width") +
    theme_workshop(base_size = 24)
  if (show("mean")) {
    p <- p +
      geom_point(data = d[d$indicator == "mean", ], colour = grey, alpha = .35, size = 1.6) +
      annotate("text", x = .96, y = -.38, label = "mean RT", hjust = 1, size = 8,
               colour = grey, fontface = "bold")
  }
  if (show("diff")) {
    p <- p +
      geom_point(data = d[d$indicator == "difference", ], colour = blue, alpha = .3, size = 1.6) +
      geom_point(data = md, colour = "white", fill = blue, shape = 21, size = 5, stroke = 1.6) +
      geom_text(data = md, aes(label = paste(nTrials, "trials")), nudge_y = -.21,
                size = 5.6, colour = ink) +
      annotate("text", x = .22, y = .30, label = "RT difference", hjust = 0, size = 8,
               colour = blue, fontface = "bold")
  }
  if (show("bound")) {
    p <- p +
      geom_line(data = bound, aes(x, y), linetype = "dashed", color = ink, linewidth = .9) +
      annotate("text", x = .22, y = .93, label = "upper bound of validity: √ reliability",
               size = 5.8, hjust = 0, color = ink)
  }
  if (layer %in% c("mean", "diff", "bound")) {
    p <- p + theme(axis.text = element_text(colour = "transparent"),
                   axis.title = element_text(colour = "transparent"),
                   panel.grid = element_blank())
  }
  p
}

# Slide 11: one parameter shared across two tasks ------------------------------
# data/transfer.csv: DMC, N = 200 per replication, 100 trials per condition,
# 250 replications per panel. In each replication one parameter is correlated
# across two simulated tasks (shared = "A": the amplitude; "muc": the drift
# rate), all other parameters are independent. x = realised correlation of that
# parameter across the tasks, y = correlation of a score across the tasks,
# corrected for the split-half reliability of both scores (as in the
# manuscript's transfer figure). Lines are linear fits per score.
transfer_plot <- function(shared = c("A", "muc"), path = "data/transfer.csv") {
  shared <- match.arg(shared)
  d <- read.csv(path)
  d <- d[d$shared == shared, ]
  d$score <- paste0(ifelse(d$measure == "RT", "rt", "acc"),
                    ifelse(d$indicator == "difference", "diff", "mean"))
  d <- d[d$score %in% c("rtdiff", "rtmean", "accmean"), ]
  stopifnot(nrow(d) == 250 * 3)
  cols <- c(rtdiff = wk_colors[["blue"]], rtmean = wk_colors[["grey"]],
            accmean = "#1a2340")
  labs_end <- c(rtdiff = "RT difference", rtmean = "mean RT", accmean = "mean accuracy")
  # direct labels at the right end of each fitted line
  ends <- do.call(rbind, lapply(names(cols), function(s) {
    f <- stats::lm(score_cor_corrected ~ par_cor, data = d[d$score == s, ])
    data.frame(score = s, x = .92, y = unname(stats::predict(f, data.frame(par_cor = .92))))
  }))
  # keep the two flat lines apart where their ends nearly coincide
  o <- order(ends$y); gap <- .09
  for (i in seq_along(o)[-1]) {
    if (ends$y[o[i]] - ends$y[o[i - 1]] < gap) ends$y[o[i]] <- ends$y[o[i - 1]] + gap
  }
  ggplot(d, aes(par_cor, score_cor_corrected, colour = score)) +
    geom_hline(yintercept = 0, color = wk_colors[["grey"]], linewidth = .4) +
    annotate("segment", x = 0, xend = .92, y = 0, yend = .92, linetype = "dashed",
             colour = "#2d3748", linewidth = .8) +
    annotate("text", x = .56, y = .66, label = "full transfer", angle = 38,
             size = 5.4, colour = "#2d3748") +
    geom_point(alpha = .16, size = 1.4) +
    geom_smooth(method = "lm", formula = y ~ x, se = FALSE, linewidth = 2) +
    geom_text(data = ends, aes(x + .02, y, label = labs_end[score]), hjust = 0,
              size = 5.8, fontface = "bold") +
    scale_colour_manual(values = cols, guide = "none") +
    scale_x_continuous(breaks = c(0, .3, .6, .9), labels = c("0", ".3", ".6", ".9")) +
    scale_y_continuous(breaks = c(0, .3, .6, .9), labels = c("0", ".3", ".6", ".9")) +
    coord_cartesian(xlim = c(0, 1.46), ylim = c(-.25, 1), expand = FALSE, clip = "off") +
    labs(x = if (shared == "A") "correlation of the amplitude across tasks"
             else "correlation of the drift rate across tasks",
         y = "correlation of the measure\nacross tasks") +
    theme_workshop(base_size = 22) +
    theme(axis.title = element_text(size = 19),
          axis.title.x = element_text(hjust = 0))
}
