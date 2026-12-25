# Figures that are new in the VU 2026 deck. Sourced after _common.R (wk_colors,
# theme_workshop) and R/talk_figures.R (dmc_figure, draw_layer).
#
# Builds: a build step is a complete figure on an opaque white background, so
# the steps are stacked in an .r-stack and the latest one covers the earlier
# ones. No layer has to line up with another to the pixel.
#
# Part 1 data: R/extract_antisaccade_data.R (extract_antisaccade.log) and
# R/extract_parcor_sim.R. Part 2 data: R/sensitivity_sweep.R
# (sensitivity_sweep.log).

ink <- "#1a2340"; grey <- "#5a6472"; grey_l <- "#a3adb7"
# one colour per process, used in the design matrix, the equation, the time
# courses and the validity plot
proc_cols <- c(inhibition = "#dc6800", binding = "#0028a5", speed = "#1a2340",
               saccade = "#7d8794", bottomup = "#009E73")
opaque <- theme(plot.background = element_rect(fill = "white", colour = NA))

# Part 1 ----------------------------------------------------------------------

# Conditions x processes, Frischkorn & Oberauer (2025), Table 5, p. 12
# (Experiment 2; Table 1, p. 5, is the same without the colour-cue column).
# Top: what the participant sees (cue display, then where the target can
# appear). Bottom: which process a condition requires.
# cols: conditions shown so far (NULL = all).
as_conditions <- c(pro = "pro-\nsaccade", anti = "anti-\nsaccade",
                   random = "random\nsaccade", central = "central\ncue",
                   colour = "colour\ncue", no = "no\nsaccade")
as_processes <- c(inhibition = "inhibit the\nreflexive saccade",
                  binding = "translate cue\ninto target location",
                  bottomup = "bottom-up guidance\nby the cue",
                  saccade = "program and\nexecute a saccade",
                  speed = "identify the target\nbefore the mask")
as_required <- rbind(
  #            pro    anti   random central colour no
  inhibition = c(FALSE, TRUE,  TRUE,  FALSE, FALSE, FALSE),
  binding    = c(TRUE,  TRUE,  FALSE, FALSE, TRUE,  FALSE),
  bottomup   = c(TRUE,  FALSE, FALSE, FALSE, FALSE, TRUE),
  saccade    = c(TRUE,  TRUE,  TRUE,  TRUE,  TRUE,  FALSE),
  speed      = c(TRUE,  TRUE,  TRUE,  TRUE,  TRUE,  TRUE))
colnames(as_required) <- names(as_conditions)

as_design <- function(cols = NULL, matrix = TRUE) {
  conds <- names(as_conditions)
  if (is.null(cols)) cols <- conds
  shown <- conds %in% cols
  xi <- setNames(seq_along(conds), conds)
  # displays ------------------------------------------------------------------
  w <- .88; h <- .92; dx <- .28; dy <- .29; bw <- .15; bh <- .2
  y_cue <- 2.1; y_tgt <- .9
  boxes <- function(cx, cy) data.frame(x = cx + c(-dx, dx, 0, 0), y = cy + c(0, 0, dy, -dy),
                                       pos = c("left", "right", "top", "bottom"))
  scr <- expand.grid(cond = conds[shown], row = c("cue", "tgt"), stringsAsFactors = FALSE)
  scr$x <- xi[scr$cond]; scr$y <- ifelse(scr$row == "cue", y_cue, y_tgt)
  bx <- do.call(rbind, lapply(seq_len(nrow(scr)), function(i) {
    cbind(boxes(scr$x[i], scr$y[i]), cond = scr$cond[i], row = scr$row[i])
  }))
  tgt <- list(pro = "right", anti = "left", random = c("left", "top", "bottom"),
              central = c("left", "right", "top", "bottom"), colour = "top", no = character(0))
  bx$hot <- bx$row == "tgt" & mapply(function(cn, p) p %in% tgt[[cn]], bx$cond, bx$pos)
  cue_col <- "#b0358f"   # the colour cue
  hot <- wk_colors[["orange"]]
  peripheral <- intersect(c("pro", "anti", "random"), conds[shown])
  central_cue <- intersect(c("central", "no"), conds[shown])
  illu <- ggplot() +
    annotate("rect", xmin = scr$x - w / 2, xmax = scr$x + w / 2, ymin = scr$y - h / 2,
             ymax = scr$y + h / 2, fill = "white", colour = "#7d8794", linewidth = .9) +
    geom_rect(data = bx, aes(xmin = x - bw / 2, xmax = x + bw / 2, ymin = y - bh / 2, ymax = y + bh / 2),
              fill = ifelse(bx$hot, "#fbe3cf", "white"),
              colour = ifelse(bx$hot, hot, grey), linewidth = ifelse(bx$hot, 1.6, .7)) +
    annotate("text", x = xi[peripheral], y = y_cue, label = "+", size = 7, fontface = "bold", colour = ink) +
    annotate("point", x = xi[peripheral] + dx, y = y_cue, size = 3.6, colour = ink) +
    annotate("point", x = xi[central_cue], y = y_cue, size = 4.6, colour = ink) +
    { if ("colour" %in% cols) annotate("point", x = xi[["colour"]], y = y_cue, size = 4.6, colour = cue_col) } +
    { if ("no" %in% cols) annotate("text", x = xi[["no"]], y = y_tgt, label = "X", size = 7.5,
                                    fontface = "bold", colour = hot) } +
    annotate("segment", x = xi[cols], xend = xi[cols], y = y_cue - h / 2 - .03, yend = y_tgt + h / 2 + .05,
             colour = "#7d8794", linewidth = .7,
             arrow = grid::arrow(length = grid::unit(.06, "in"), type = "closed")) +
    annotate("text", x = xi[cols], y = y_cue + h / 2 + .34, label = as_conditions[cols], size = 5.6,
             lineheight = .9, colour = ifelse(cols == "anti", hot, ink),
             fontface = ifelse(cols == "anti", "bold", "plain")) +
    annotate("text", x = .44, y = c(y_cue, y_tgt), label = c("cue", "target"), hjust = 1, size = 5.4,
             colour = ink) +
    coord_cartesian(xlim = c(.48, 6.52), ylim = c(.42, 3.12), expand = FALSE, clip = "off") +
    theme_void() + theme(plot.margin = margin(0, 8, 0, 4))
  # matrix --------------------------------------------------------------------
  d <- expand.grid(cond = conds, proc = names(as_processes), stringsAsFactors = FALSE)
  d$req <- mapply(function(p, cn) as_required[p, cn], d$proc, d$cond)
  d$fill <- ifelse(d$req, proc_cols[d$proc], "#eef1f8")
  d$x <- xi[d$cond]
  d$procf <- factor(d$proc, levels = rev(names(as_processes)), labels = rev(as_processes))
  vis <- d[d$cond %in% cols & matrix, ]
  mat <- ggplot(d, aes(x, procf)) +
    geom_blank() +
    geom_tile(data = vis, aes(fill = fill), colour = "white", linewidth = 2.5, width = 1, height = 1) +
    scale_fill_identity() +
    scale_y_discrete(expand = expansion(add = .04)) +
    coord_cartesian(xlim = c(.48, 6.52), expand = FALSE, clip = "off") +
    labs(x = NULL, y = NULL) +
    theme_workshop(base_size = 19) +
    theme(panel.grid = element_blank(), axis.text.x = element_blank(),
          axis.text.y = element_text(size = 14.5, hjust = 1, lineheight = .9,
                                     colour = if (matrix) proc_cols[rev(names(as_processes))] else "white",
                                     face = "bold"),
          plot.margin = margin(4, 8, 4, 4))
  patchwork::wrap_plots(illu, mat, ncol = 1, heights = c(2.5, 2.3)) +
    patchwork::plot_annotation(theme = opaque)
}

# Time course of the two processes that depend on the cue-target interval.
# Change in the log odds of a correct response relative to the central-cue
# baseline, from the population means of Experiment 2 (data/as_e2_parameters.csv
# = paper Table 7, p. 17): inhibition cost -InhibPro * exp(-rate * CTI),
# binding gain (B + dB) * CTI for a location cue, (B - dB) * CTI for the colour
# cue. step 1: inhibition; step 2: + binding.
as_time_course <- function(step = 2, path = "data/as_e2_parameters.csv") {
  p <- read.csv(path); m <- setNames(p$mean, p$parameter)
  t <- seq(0, .4, by = .005)
  d <- rbind(
    data.frame(t = t, y = -m[["InhibPro"]] * exp(-m[["InhibReac"]] * t), curve = "inhibition"),
    data.frame(t = t, y = (m[["bindingAct"]] + m[["arbBind"]]) * t, curve = "binding"),
    data.frame(t = t, y = (m[["bindingAct"]] - m[["arbBind"]]) * t, curve = "binding_colour"))
  keep <- if (step == 1) "inhibition" else unique(d$curve)
  lab <- data.frame(
    curve = c("inhibition", "binding", "binding_colour"),
    x = c(.405, .405, .405),
    y = c(-.19, (m[["bindingAct"]] + m[["arbBind"]]) * .4, (m[["bindingAct"]] - m[["arbBind"]]) * .4),
    label = c("activation of the\ncue location decays", "cue translated into\ntarget location",
              "same, arbitrary\ncolour mapping"))
  cols <- c(inhibition = proc_cols[["inhibition"]], binding = proc_cols[["binding"]],
            binding_colour = "#3353b7")
  ggplot(d[d$curve %in% keep, ], aes(t * 1000, y, colour = curve, linetype = curve)) +
    geom_hline(yintercept = 0, colour = grey, linetype = "22", linewidth = .9) +
    annotate("text", x = 396, y = .09, label = "dotted: baseline (central cue)", hjust = 1, size = 5.4,
             colour = grey) +
    geom_vline(xintercept = c(50, 400), colour = "#a8b8e0", linewidth = .6) +
    geom_line(linewidth = 2.2) +
    geom_text(data = lab[lab$curve %in% keep, ], aes(x * 1000, y, label = label), hjust = 0,
              size = 5.6, lineheight = .9, fontface = "bold") +
    scale_colour_manual(values = cols, guide = "none") +
    scale_linetype_manual(values = c(inhibition = "solid", binding = "solid", binding_colour = "42"),
                          guide = "none") +
    scale_x_continuous(breaks = c(0, 50, 200, 400)) +
    coord_cartesian(xlim = c(0, 400), ylim = c(-.45, 1.85), clip = "off") +
    labs(x = "cue-target interval (ms)", y = "change in log odds correct") +
    theme_workshop(base_size = 20) +
    theme(plot.margin = margin(8, 190, 6, 6)) + opaque
}

# Observed accuracy by condition and cue-target interval, Experiment 2
# (data/as_e2_descriptives.csv = paper Table 6, p. 14), with the posterior
# predictive means of the theoretical model (data/as_e2_predictions.csv = paper
# Figure 9). Colour codes the design: orange = a saccade to the cue must be
# inhibited; blue = the cue can be translated and nothing has to be inhibited;
# grey = neither.
as_accuracy <- function(blocks = NULL, pred = FALSE) {
  d <- read.csv("data/as_e2_descriptives.csv")
  all_blocks <- c("No", "Pro", "Anti", "Colour", "Central", "Random")
  if (is.null(blocks)) blocks <- all_blocks
  sty <- data.frame(
    Block = all_blocks,
    label = c("no saccade", "pro-saccade", "antisaccade", "colour cue", "central cue", "random saccade"),
    col = c(grey, proc_cols[["binding"]], proc_cols[["inhibition"]], "#3353b7", grey, "#b55400"),
    lty = c("42", "solid", "solid", "42", "solid", "42"),
    lw = c(1.4, 1.6, 2.6, 1.4, 1.4, 1.6),
    nudge = c(-.022, .022, 0, 0, .022, -.022))
  d <- merge(d, sty, by = "Block")
  d$x <- ifelse(d$CTI == 50, 1, 2)
  v <- d[d$Block %in% blocks, ]
  end <- v[v$CTI == 400, ]
  p <- ggplot(v, aes(x, mean, group = Block)) +
    geom_hline(yintercept = 1 / 3, colour = grey_l, linetype = "13", linewidth = .8) +
    annotate("text", x = .62, y = 1 / 3 + .028, label = "chance", hjust = 0, size = 5.2, colour = grey) +
    geom_line(aes(colour = col, linetype = lty, linewidth = lw)) +
    geom_linerange(aes(ymin = mean - se, ymax = mean + se, colour = col), linewidth = 1) +
    geom_point(aes(colour = col), size = 3.6) +
    geom_text(data = end, aes(x = 2.14, y = mean + nudge, label = label, colour = col), hjust = 0,
              size = 6, fontface = ifelse(end$Block == "Anti", "bold", "plain")) +
    scale_colour_identity() + scale_linetype_identity() + scale_linewidth_identity() +
    scale_x_continuous(breaks = 1:2, labels = c("50 ms", "400 ms")) +
    scale_y_continuous(breaks = seq(.2, 1, .2)) +
    coord_cartesian(xlim = c(.62, 2.02), ylim = c(.27, 1), clip = "off") +
    labs(x = "cue-target interval", y = "proportion correct") +
    theme_workshop(base_size = 20) +
    theme(panel.grid.major.x = element_blank(), plot.margin = margin(8, 215, 6, 6)) + opaque
  if (pred) {
    pr <- merge(read.csv("data/as_e2_predictions.csv"), sty, by = "Block")
    # predictions sit outside the lines: left of the data at 50 ms, right at 400 ms
    pr$x <- ifelse(pr$CTI == 50, 1 - .07, 2 + .07)
    p <- p + geom_point(data = pr[pr$Block %in% blocks, ], aes(x, pred, colour = col),
                        shape = 5, size = 3.8, stroke = 1.6, inherit.aes = FALSE) +
      annotate("point", x = 1.12, y = .44, size = 3.6, colour = grey) +
      annotate("text", x = 1.16, y = .44, label = "observed", hjust = 0, size = 5.2, colour = grey) +
      annotate("point", x = 1.47, y = .44, shape = 5, size = 3.8, stroke = 1.6, colour = grey) +
      annotate("text", x = 1.51, y = .44, label = "model prediction", hjust = 0, size = 5.2, colour = grey)
  }
  p
}

# Validity of antisaccade accuracy for each process: correlation of the
# person-specific process estimate with observed proportion correct in the
# antisaccade block (data/as_e2_validity.csv = paper Figure 10; 1000 posterior
# draws, mean and 95 % interval). rows: processes shown so far (NULL = all).
# Bottom-up guidance is not part of the model for the antisaccade block and is
# drawn faded.
as_validity <- function(rows = NULL, cti = 50, path = "data/as_e2_validity.csv") {
  v <- read.csv(path)
  v <- v[v$Block == "Anti" & v$CTI == cti, ]
  ord <- c("bindingAct", "arbBind", "PercSpeed", "InhibReac", "saccReq", "capture")
  lab <- c(bindingAct = "translating cue into\ntarget location", arbBind = "… specific to\nlocation cues",
           PercSpeed = "identifying the target\n(perceptual speed)", InhibReac = "inhibition",
           saccReq = "saccade", capture = "bottom-up guidance")
  col <- c(bindingAct = proc_cols[["binding"]], arbBind = "#3353b7", PercSpeed = proc_cols[["speed"]],
           InhibReac = proc_cols[["inhibition"]], saccReq = proc_cols[["saccade"]],
           capture = proc_cols[["bottomup"]])
  v <- v[match(ord, v$process), ]
  v$lab <- factor(lab[v$process], levels = rev(lab[ord]))
  v$col <- col[v$process]
  v$share <- sprintf("%.0f %%", 100 * v$r2_of_mean)
  if (is.null(rows)) rows <- ord
  s <- v[v$process %in% rows, ]
  ggplot(v, aes(r, lab)) +
    geom_blank() +
    geom_vline(xintercept = 0, colour = grey, linewidth = .8) +
    geom_linerange(data = s, aes(xmin = r_lo, xmax = r_hi, colour = col), linewidth = 2.2,
                   alpha = ifelse(s$in_model, 1, .4)) +
    geom_point(data = s, aes(colour = col), size = 6, alpha = ifelse(s$in_model, 1, .4)) +
    geom_text(data = s, aes(x = .86, label = share, colour = col), hjust = 1, size = 7,
              fontface = "bold", alpha = ifelse(s$in_model, 1, .4)) +
    annotate("text", x = .86, y = 6.62, label = "share of\nvariance (r²)", hjust = 1, size = 5,
             colour = grey, lineheight = .9) +
    scale_colour_identity() +
    scale_x_continuous(breaks = seq(0, .8, .2), labels = fmt_r) +
    coord_cartesian(xlim = c(-.05, .88), ylim = c(.6, 6.4), clip = "off") +
    labs(x = "correlation with antisaccade accuracy", y = NULL) +
    theme_workshop(base_size = 20) +
    theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(lineheight = .9, colour = ink),
          plot.margin = margin(34, 10, 6, 6)) + opaque
}

# Backup: the same correlations for every condition and both intervals.
as_validity_all <- function(path = "data/as_e2_validity.csv") {
  v <- read.csv(path)
  lab <- c(PercSpeed = "perceptual speed", bindingAct = "binding strength", arbBind = "ΔB",
           InhibReac = "inhibition (reactive)", saccReq = "saccade", capture = "bottom-up guidance")
  v$lab <- factor(lab[v$process], levels = lab)
  v$Block <- factor(v$Block, levels = c("Anti", "Pro", "Colour", "Random", "Central", "No"),
                    labels = c("anti", "pro", "colour", "random", "central", "no"))
  ggplot(v, aes(Block, r, colour = factor(CTI), alpha = in_model)) +
    geom_hline(yintercept = 0, colour = grey, linewidth = .6) +
    geom_pointrange(aes(ymin = r_lo, ymax = r_hi), position = position_dodge(.55), size = .55,
                    linewidth = 1) +
    facet_wrap(~lab, nrow = 2) +
    scale_colour_manual(values = c(`50` = wk_colors[["orange"]], `400` = wk_colors[["blue"]]),
                        name = "cue-target interval (ms)") +
    scale_alpha_manual(values = c(`TRUE` = 1, `FALSE` = .3), guide = "none") +
    scale_y_continuous(labels = fmt_r) +
    labs(x = NULL, y = "correlation with accuracy in the condition") +
    theme_workshop(base_size = 15) +
    theme(legend.position = "top", panel.grid.major.x = element_blank(),
          axis.text.x = element_text(size = 11))
}

# Which process relates to working memory capacity and processing speed.
# Correlation of each covariate with each process as implied by the Bayesian
# GLM that includes the covariate (data/as_e2_covariates.csv, written by
# R/extract_covariate_correlations.R: per posterior draw
# r = b * SD(covariate) / sqrt(b^2 * Var(covariate) + SD(process)^2), posterior
# mean and 95 % CrI). Bayes factors: Frischkorn & Oberauer (2025), Table 10,
# p. 19, for the regression weight b, as printed there; r = 0 exactly when
# b = 0, so both express the same test. The extraction recomputes these Bayes
# factors from the archived fits, and the function stops if they disagree.
as_covariates <- function(path = "data/as_e2_covariates.csv") {
  d <- read.csv(path)
  ord <- c("bindingAct", "arbBind", "PercSpeed", "capture", "saccReq", "InhibReac")
  lab <- c(bindingAct = "translating cue into\ntarget location", arbBind = "… specific to\nlocation cues",
           PercSpeed = "perceptual speed", capture = "bottom-up guidance", saccReq = "saccade",
           InhibReac = "inhibition")
  col <- c(bindingAct = proc_cols[["binding"]], arbBind = "#3353b7", PercSpeed = proc_cols[["speed"]],
           capture = proc_cols[["bottomup"]], saccReq = proc_cols[["saccade"]],
           InhibReac = proc_cols[["inhibition"]])
  bf_print <- list(WMC = c("67.4", "0.46", "0.54", "0.48", "0.06", "0.36"),
                   PS = c("36,890", "1.70", "2.80", "0.14", "0.05", "0.50"))
  d <- do.call(rbind, lapply(c("WMC", "PS"), function(cv) {
    x <- d[d$covariate == cv, ]; x <- x[match(ord, x$process), ]
    x$bf <- bf_print[[cv]]
    x
  }))
  stopifnot(nrow(d) == 12, !anyNA(d$r),
            all(abs(log(d$bf10_b / as.numeric(gsub(",", "", d$bf)))) < .1))
  d$cov <- factor(c(WMC = "working memory capacity", PS = "processing speed")[d$covariate],
                  levels = c("working memory capacity", "processing speed"))
  d$lab <- factor(lab[d$process], levels = rev(lab[ord]))
  d$col <- col[d$process]
  head <- data.frame(cov = factor(rep(levels(d$cov), 2), levels = levels(d$cov)),
                     x = rep(c(.80, 1.12), each = 2), label = rep(c("italic(r)", "BF[10]"), each = 2))
  ggplot(d, aes(r, lab, colour = col)) +
    geom_vline(xintercept = 0, colour = grey, linewidth = .8) +
    geom_linerange(aes(xmin = r_lo, xmax = r_hi), linewidth = 2) +
    geom_point(size = 5) +
    geom_text(aes(x = .80, label = fmt_r(r)), hjust = 1, size = 6.2, fontface = "bold") +
    geom_text(aes(x = 1.12, label = bf), hjust = 1, size = 6.2, fontface = "bold") +
    geom_text(data = head, aes(x = x, y = 6.62, label = label), inherit.aes = FALSE, hjust = 1, size = 5,
              colour = grey, parse = TRUE) +
    facet_wrap(~cov) +
    scale_colour_identity() +
    scale_x_continuous(breaks = c(-.25, 0, .25, .5), labels = fmt_r) +
    coord_cartesian(xlim = c(-.36, 1.13), ylim = c(.6, 6.4), clip = "off") +
    labs(x = "correlation with the process", y = NULL) +
    theme_workshop(base_size = 19) +
    theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(lineheight = .9, colour = ink),
          strip.text = element_text(face = "bold", size = 19, margin = margin(b = 26)),
          panel.spacing.x = grid::unit(1.6, "lines"), plot.margin = margin(6, 10, 6, 6))
}

# Partial-correlation simulation (AntiSaccade/docs/SimulationPartialCorrelations.qmd,
# stored results extracted by R/extract_parcor_sim.R). Working memory shares
# only the binding ability with pro- and antisaccade accuracy, equally; no
# antisaccade-specific relation is simulated. y: share of 1000 simulated
# studies (N = 169) in which the partial correlation of antisaccade accuracy
# with working memory, controlling for prosaccade accuracy, is significant.
# The relation of working memory capacity (WMC) with pro- and antisaccade
# accuracy: what two earlier studies reported, the reanalysis with a binomial
# model, why the two analyses differ, and the simulation.
task_cols <- c(anti = proc_cols[["inhibition"]], pro = proc_cols[["binding"]])

# Reported results, read from the PDFs on 2026-12-03 (Zotero library):
# Unsworth, Miller & Robison (2023), Exp. 2: Table 5, p. 169 (r = .23 and .17,
# both p < .05) and text, p. 168 (partial r = .22 for antisaccade controlling
# for prosaccade; partial r = .09 for prosaccade controlling for antisaccade,
# p > .15). Hood, Hart, Marchak & Hutchison (2022), p. 1292: r = .323
# (p < .001) and r = .170 (p = .054); Trial Type x WMC, F(1, 127) = 4.269,
# p = .041.
prior_findings <- data.frame(
  study = rep(c("Unsworth et al. (2023), Exp. 2", "Hood et al. (2022)"), c(4, 2)),
  task = c("anti", "pro", "anti", "pro", "anti", "pro"),
  type = c("zero", "zero", "partial", "partial", "zero", "zero"),
  r = c(.23, .17, .22, .09, .323, .170),
  sig = c(TRUE, TRUE, TRUE, FALSE, TRUE, FALSE))

# step 1: correlations of each task with WMC; step 2: the partial correlations
# and the interaction test.
prior_findings_plot <- function(step = 2) {
  d <- prior_findings
  d$study <- factor(d$study, levels = unique(d$study))
  d$x <- ifelse(d$task == "anti", 1, 2) + ifelse(d$type == "zero", -.17, .17)
  d$lab <- sub("^0", "", formatC(d$r, format = "f", digits = 2))
  d$show <- d$type == "zero" | step >= 2
  d$shape <- ifelse(d$type == "zero", 21, 23)
  key <- data.frame(study = factor(levels(d$study)[1], levels = levels(d$study)),
                    x = c(.6, .6), y = c(.445, .405), shape = c(21, 23),
                    label = c("correlation with working memory capacity",
                              "controlling for accuracy in the other task"))
  note <- data.frame(study = factor(levels(d$study)[2], levels = levels(d$study)), x = 1.5, y = .425,
                     label = "task × working memory capacity:\nF(1, 127) = 4.27, p = .041")
  p <- ggplot(d[d$show, ], aes(x, r)) +
    geom_hline(yintercept = 0, colour = grey_l, linewidth = .7) +
    geom_segment(aes(xend = x, y = 0, yend = r, colour = task), linewidth = 1.6, alpha = .35) +
    geom_point(aes(colour = task, shape = shape, fill = ifelse(sig, task, "open")), size = 6.5, stroke = 2) +
    geom_text(aes(y = r + .035, label = ifelse(sig, lab, paste0(lab, "\nn.s.")), colour = task),
              size = 6.2, vjust = 0, lineheight = .85, fontface = "bold") +
    geom_point(data = key[seq_len(step), ], aes(x, y, shape = shape), size = 4.5, stroke = 1.6,
               colour = grey, fill = grey, inherit.aes = FALSE) +
    geom_text(data = key[seq_len(step), ], aes(x + .09, y, label = label), hjust = 0, size = 5.2,
              colour = grey, inherit.aes = FALSE) +
    facet_wrap(~study) +
    scale_shape_identity() +
    scale_colour_manual(values = task_cols, guide = "none") +
    scale_fill_manual(values = c(task_cols, open = "white"), guide = "none") +
    scale_x_continuous(breaks = 1:2, labels = c("antisaccade\naccuracy", "prosaccade\naccuracy")) +
    scale_y_continuous(breaks = seq(0, .4, .1), labels = function(x) sub("^0\\.", ".", sprintf("%.1f", x))) +
    coord_cartesian(xlim = c(.55, 2.45), ylim = c(0, .46)) +
    labs(x = NULL, y = "correlation") +
    theme_workshop(base_size = 20) +
    theme(panel.grid.major.x = element_blank(), strip.text = element_text(size = 19, face = "bold", colour = ink),
          panel.spacing = unit(2.2, "lines")) + opaque
  if (step >= 2) p <- p + geom_text(data = note, aes(x, y, label = label), size = 5.4, colour = ink,
                                    lineheight = .95, inherit.aes = FALSE)
  p
}

# Reanalysis with a binomial model and a logit link (Frischkorn & Oberauer,
# 2025, p. 21 and online supplement). Slopes of WMC per task and their
# difference: posterior means and 95 % CrI from the rendered reports
# (AntiSaccade/docs/Reanalysis_Unsworth.html and Reanalysis_Hood.html, model
# with one slope per task, read 2026-12-03). BF01 against the task x WMC
# interaction as printed in the paper: 6.46 to 14.55 (the rendered reports
# give 6.46 for Unsworth et al. and 14.41 for Hood et al.).
reanalysis <- data.frame(
  study = rep(c("Unsworth et al. (2023), Exp. 2", "Hood et al. (2022)"), each = 3),
  term = rep(c("anti", "pro", "diff"), 2),
  est = c(.24, .26, -.02, .19, .19, .00),
  lo = c(.08, .00, -.28, .10, .01, -.16),
  hi = c(.40, .53, .23, .28, .36, .16),
  bf01 = c(NA, NA, 6.46, NA, NA, 14.55))

# step 1: the slopes per task; step 2: their difference and the Bayes factor.
reanalysis_plot <- function(step = 2) {
  d <- reanalysis
  d$study <- factor(d$study, levels = unique(d$study))
  d$y <- c(anti = 3, pro = 2, diff = 0.8)[d$term]
  d$col <- c(anti = task_cols[["anti"]], pro = task_cols[["pro"]], diff = ink)[d$term]
  d$lab <- sprintf("%.2f [%.2f, %.2f]", d$est, d$lo, d$hi)
  v <- d[d$term != "diff" | step >= 2, ]
  bf <- d[d$term == "diff", ]
  bf$lab2 <- sprintf("BF[0][1] == %s", formatC(bf$bf01, format = "f", digits = 2))
  p <- ggplot(v, aes(est, y)) +
    geom_vline(xintercept = 0, colour = grey_l, linewidth = .8) +
    geom_linerange(aes(xmin = lo, xmax = hi, colour = col), linewidth = 2) +
    geom_point(aes(colour = col, shape = term != "diff"), size = 6) +
    # white label background so the interval text stays readable on the grid lines
    geom_label(aes(y = y + .38, label = lab, colour = col), size = 5.6, fill = "white",
               border.colour = NA, label.padding = unit(.1, "lines")) +
    facet_wrap(~study) +
    scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 18), guide = "none") +
    scale_colour_identity() +
    scale_y_continuous(breaks = c(3, 2, .8), limits = c(.2, 3.6),
                       labels = c("antisaccade", "prosaccade", "difference\nbetween tasks")) +
    scale_x_continuous(breaks = seq(-.2, .6, .2)) +
    coord_cartesian(xlim = c(-.33, .62)) +
    labs(x = "change in log odds of a correct response per SD of working memory capacity", y = NULL) +
    theme_workshop(base_size = 20) +
    theme(panel.grid.major.y = element_blank(), strip.text = element_text(size = 19, face = "bold", colour = ink),
          axis.text.y = element_text(colour = ink, size = 18), axis.title.x = element_text(size = 17),
          panel.spacing = unit(2.2, "lines")) + opaque
  if (step >= 2) p <- p + geom_text(data = bf, aes(x = .44, y = .8, label = lab2), parse = TRUE,
                                    size = 6.2, colour = ink, inherit.aes = FALSE)
  p
}

# Why the two analyses differ: the logit link. The same gain in ability (+1 on
# the logit scale) at the two levels estimated for the median person in the
# reanalysis of Unsworth et al. (2023): antisaccade 0.50, prosaccade 2.88 on
# the logit scale (.62 and .95). Bars: the binomial standard error of one
# person's proportion correct with 42 trials. Illustration computed here.
# step 1: curve and antisaccade; 2: prosaccade; 3: standard errors.
link_plot <- function(step = 3, gain = 1, n_trials = 42) {
  at <- data.frame(task = c("anti", "pro"), x0 = c(0.50, 2.88))
  at$x1 <- at$x0 + gain; at$p0 <- plogis(at$x0); at$p1 <- plogis(at$x1)
  at$se <- sqrt(at$p0 * (1 - at$p0) / n_trials)
  at$col <- task_cols[at$task]
  at$lab <- sprintf("%s: %s to %s\n+%.0f points", c("antisaccade", "prosaccade"),
                    sub("^0", "", sprintf("%.2f", at$p0)), sub("^0", "", sprintf("%.2f", at$p1)),
                    100 * (at$p1 - at$p0))
  at$selab <- sprintf("± %.1f points", 100 * at$se)
  v <- at[seq_len(min(step, 2)), ]
  curve <- data.frame(x = seq(-2.5, 5.5, .02)); curve$p <- plogis(curve$x)
  p <- ggplot(curve, aes(x, p)) +
    geom_hline(yintercept = 1, colour = grey_l, linetype = "13", linewidth = .8) +
    geom_line(colour = grey, linewidth = 1.6) +
    geom_segment(data = v, aes(x = x0, xend = x1, y = p0, yend = p0, colour = col), linewidth = 1.4,
                 arrow = arrow(length = unit(.14, "inches"), type = "closed")) +
    geom_segment(data = v, aes(x = x1, xend = x1, y = p0, yend = p1, colour = col), linewidth = 2.6) +
    geom_point(data = v, aes(x0, p0, colour = col), size = 5.5) +
    geom_point(data = v, aes(x1, p1, colour = col), size = 5.5, shape = 21, fill = "white", stroke = 2) +
    geom_text(data = v, aes(x = c(1.75, 3.05)[seq_len(nrow(v))], y = c(.70, .84)[seq_len(nrow(v))], label = lab, colour = col),
              hjust = 0, vjust = .5, size = 6, lineheight = .9, fontface = "bold") +
    annotate("text", x = 2.3, y = .30, hjust = 0, size = 5.4, colour = grey, lineheight = .9,
             label = sprintf("arrows: the same gain in ability\n(+%g on the logit scale)", gain)) +
    scale_colour_identity() +
    scale_x_continuous(breaks = seq(-2, 5, 1)) +
    scale_y_continuous(breaks = seq(0, 1, .2), labels = function(x) sub("^0\\.", ".", sprintf("%.1f", x))) +
    coord_cartesian(xlim = c(-2.5, 6.3), ylim = c(0, 1.02)) +
    labs(x = "ability on the logit scale (log odds of a correct response)", y = "proportion correct") +
    theme_workshop(base_size = 20) + theme(axis.title.x = element_text(size = 18)) + opaque
  if (step >= 3) {
    p <- p + geom_errorbar(data = at, aes(x = x0 - .28, ymin = p0 - se, ymax = pmin(p0 + se, 1), colour = col),
                           width = .16, linewidth = 1.3, inherit.aes = FALSE) +
      geom_text(data = at, aes(x = x0 - .42, y = p0, label = selab, colour = col), hjust = 1, size = 5.4,
                inherit.aes = FALSE) +
      annotate("text", x = 2.3, y = .13, hjust = 0, size = 5.4, colour = grey, lineheight = .9,
               label = sprintf("bars: standard error of one person's\nproportion correct with %d trials", n_trials))
  }
  p
}

# The simulation at three levels of the same simulated people
# (data/as_parcor_levels.csv, R/parcor_levels.R): partial correlation of each
# task with WMC, controlling for the other task. No task-specific relation
# with WMC was simulated. step 1: abilities; 2: true proportions; 3: observed
# proportions; 4: the values Unsworth et al. (2023, p. 168) reported.
parcor_levels_plot <- function(step = 4, pro = .95, n_trials = 42, path = "data/as_parcor_levels.csv") {
  d <- read.csv(path)
  d <- d[d$cell == "supplement" & abs(d$pro - pro) < 1e-6 & d$n_trials == n_trials, ]
  stopifnot(nrow(d) == 3)
  lev <- c(latent = "ability\n(logit scale)", true_prop = "true\nproportion",
           observed = sprintf("observed\nproportion\n(%d trials)", n_trials))
  long <- rbind(data.frame(level = d$level, task = "anti", r = d$par_anti),
                data.frame(level = d$level, task = "pro", r = d$par_pro))
  long$x <- match(long$level, names(lev))
  long$lab <- sub("^0", "", sprintf("%.2f", long$r))
  v <- long[long$x <= min(step, 3), ]
  pub <- data.frame(task = c("anti", "pro"), x = 4, r = c(.22, .09), lab = c(".22", ".09"))
  p <- ggplot(v, aes(x, r, colour = task, group = task)) +
    geom_hline(yintercept = 0, colour = grey_l, linewidth = .7) +
    geom_line(linewidth = 1.8) + geom_point(size = 6) +
    geom_text(aes(y = r + ifelse(task == "anti", .026, -.026), label = lab), size = 6.2, fontface = "bold") +
    annotate("text", x = .72, y = .335, hjust = 0, size = 5.6, fontface = "bold", colour = task_cols[["anti"]],
             label = "antisaccade, controlling for prosaccade") +
    annotate("text", x = .72, y = .05, hjust = 0, size = 5.6, fontface = "bold", colour = task_cols[["pro"]],
             label = "prosaccade, controlling for antisaccade") +
    scale_colour_manual(values = task_cols, guide = "none") +
    scale_x_continuous(breaks = 1:4, labels = c(unname(lev), "reported:\nUnsworth et al.,\n2023, Exp. 2")) +
    scale_y_continuous(breaks = seq(0, .3, .1), labels = function(x) sub("^0\\.", ".", sprintf("%.1f", x))) +
    coord_cartesian(xlim = c(.7, 4.3), ylim = c(0, .35)) +
    labs(x = NULL, y = "partial correlation with\nworking memory capacity") +
    theme_workshop(base_size = 20) +
    theme(panel.grid.major.x = element_blank(), axis.text.x = element_text(colour = ink, size = 16)) + opaque
  if (step >= 4) {
    p <- p + annotate("segment", x = 3.5, xend = 3.5, y = 0, yend = .35, colour = grey_l, linetype = "22", linewidth = .8) +
      geom_point(data = pub, aes(x, r, colour = task), shape = 23, fill = "white", size = 6, stroke = 2, inherit.aes = FALSE) +
      geom_text(data = pub, aes(x, r + ifelse(task == "anti", .026, -.026), label = lab, colour = task), size = 6.2,
                fontface = "bold", inherit.aes = FALSE)
  }
  p
}

# Part 2 ----------------------------------------------------------------------

par_labels <- c(A = "amplitude", tau = "time to peak", b = "boundary", muc = "drift rate",
                sigma = "noise", non_dec = "non-decision time",
                sd_0 = "spotlight width", p = "perceptual input")
par_cols <- c(A = "#0028a5", tau = "#3353b7", b = "#5a6472", muc = "#5a6472", sigma = "#1a2340",
              non_dec = "#a3adb7", sd_0 = "#0028a5", p = "#5a6472")

# The DMC schematic with one noisy sample path per condition on top of the
# expected paths (illustrative, seeded).
dmc_figure_noise <- function() {
  A <- .3; tau <- .12; muc <- 2.3; bound <- 1; dt <- .004
  t <- seq(0, .62, by = dt)
  xa <- A * exp(-t / tau) * (exp(1) * t / tau)
  paths <- withr::with_seed(11, {
    do.call(rbind, lapply(c("congruent", "incongruent"), function(cn) {
      mean_path <- muc * t + (if (cn == "congruent") 1 else -1) * xa
      x <- mean_path + c(0, cumsum(rnorm(length(t) - 1, 0, .4 * sqrt(dt))))
      stop_at <- which(x >= bound)[1]; if (is.na(stop_at)) stop_at <- length(t)
      data.frame(t = t[seq_len(stop_at)], y = pmin(x[seq_len(stop_at)], bound), cond = cn)
    }))
  })
  dmc_figure() +
    geom_path(data = paths, aes(t, y, group = cond),
              colour = ifelse(paths$cond == "congruent", "#1a2340", wk_colors[["orange"]]),
              linewidth = .7, alpha = .75) +
    annotate("text", x = .60, y = .40, label = "noise:\nsingle trials", hjust = 1, size = 5.8,
             colour = "#1a2340", lineheight = .9, fontface = "bold") + opaque
}

# One-step changes: percent change in a score when each parameter is raised by
# 10 % of its own value, the others at the midpoint of the simulated ranges
# (data/sens_onestep.csv).
onestep_bars <- function(model = "DMC", score = "rt_diff", pars = NULL, xlim = c(-9, 13.5),
                         path = "data/sens_onestep.csv") {
  d <- read.csv(path)
  d <- d[d$model == model & d$score == score & d$step > 0, ]
  d <- d[order(abs(d$change_pct)), ]
  d$lab <- factor(par_labels[d$par], levels = par_labels[d$par])
  if (is.null(pars)) pars <- d$par
  s <- d[d$par %in% pars, ]
  ggplot(d, aes(change_pct, lab)) +
    geom_blank() +
    geom_vline(xintercept = 0, colour = grey, linewidth = .8) +
    geom_col(data = s, aes(fill = par), width = .62) +
    geom_text(data = s, aes(x = change_pct + ifelse(change_pct >= 0, .5, -.5),
                            label = ifelse(abs(change_pct) < .05, "0 %", sprintf("%+.1f %%", change_pct)), colour = par),
              hjust = ifelse(s$change_pct >= 0, 0, 1), size = 6.6, fontface = "bold") +
    scale_fill_manual(values = par_cols, guide = "none") +
    scale_colour_manual(values = par_cols, guide = "none") +
    scale_x_continuous(labels = function(x) sprintf("%+.0f %%", x)) +
    coord_cartesian(xlim = xlim) +
    labs(x = "change in the RT difference per +10 % in the parameter", y = NULL) +
    theme_workshop(base_size = 20) +
    theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(colour = ink)) + opaque
}

# Sweeps: the predicted RT difference as each parameter moves across the range
# simulated in the paper, the others at the midpoint (data/sens_sweep.csv).
# Noise is fixed in the paper; its sweep (+-30 %) is an assumption and dashed.
# band: a grey band over the range of the RT difference along every parameter
# other than the conflict parameters (DMC: amplitude and time to peak; SSP:
# spotlight width), drawn once all of them are shown. It makes the two models
# comparable at a glance: a narrow band means the other parameters modulate
# the RT difference, a wide band that they change it substantially.
conflict_pars <- list(DMC = c("A", "tau"), SSP = "sd_0")
sweep_band <- function(model = "DMC", path = "data/sens_sweep.csv") {
  d <- read.csv(path); d <- d[d$model == model & !d$par %in% conflict_pars[[model]], ]
  range(d$rt_diff)
}
sweep_plot <- function(pars = NULL, model = "DMC", band = TRUE, path = "data/sens_sweep.csv") {
  d <- read.csv(path); d <- d[d$model == model, ]
  if (is.null(pars)) pars <- unique(d$par)
  s <- d[d$par %in% pars, ]
  end <- s[s$rel == 1, ]
  end$y <- end$rt_diff
  # labels that would collide are pushed apart, in the order of their values
  end <- end[order(end$y), ]
  for (i in seq_len(nrow(end))[-1]) if (end$y[i] - end$y[i - 1] < 9.5) end$y[i] <- end$y[i - 1] + 9.5
  others <- setdiff(unique(d$par), conflict_pars[[model]])
  show_band <- band && all(others %in% pars)
  bd <- sweep_band(model, path)
  ggplot(s, aes(rel, rt_diff, colour = par, group = par)) +
    (if (show_band) annotate("rect", xmin = 0, xmax = 1, ymin = bd[1], ymax = bd[2], fill = "#5a6472", alpha = .13)) +
    (if (show_band) annotate("text", x = .015, y = bd[2] + 5, hjust = 0, size = 5.4, colour = grey, fontface = "bold",
                             label = sprintf("other parameters: %.0f to %.0f ms", bd[1], bd[2]))) +
    geom_line(aes(linetype = par == "sigma", linewidth = par %in% c("A", "sd_0"))) +
    geom_text(data = end, aes(x = 1.02, y = y, label = sprintf("%s  %.0f ms", par_labels[par], rt_diff)),
              hjust = 0, size = 5.8, fontface = "bold") +
    scale_colour_manual(values = par_cols, guide = "none") +
    scale_linetype_manual(values = c(`FALSE` = "solid", `TRUE` = "42"), guide = "none") +
    scale_linewidth_manual(values = c(`FALSE` = 1.6, `TRUE` = 2.8), guide = "none") +
    scale_x_continuous(breaks = c(0, .5, 1), labels = c("lowest", "midpoint", "highest")) +
    coord_cartesian(xlim = c(0, 1), ylim = c(0, 142), clip = "off") +
    labs(x = "value of the parameter within its simulated range", y = "predicted RT difference (ms)") +
    theme_workshop(base_size = 20) +
    theme(plot.margin = margin(8, 250, 6, 6)) + opaque
}

# The sensitivity is not a constant: RT difference along the drift rate at
# three times to peak (data/sens_muc_by_tau.csv).
muc_tau_plot <- function(path = "data/sens_muc_by_tau.csv") {
  d <- read.csv(path)
  end <- d[d$rel == 1, ]
  ggplot(d, aes(value, rt_diff, group = tau, colour = factor(tau))) +
    geom_line(linewidth = 2) +
    geom_text(data = end, aes(x = 4.06, label = sprintf("time to peak %.0f ms", 1000 * tau)), hjust = 0,
              size = 5.6, fontface = "bold") +
    scale_colour_manual(values = c(`0.03` = "#a8b8e0", `0.07` = "#3353b7", `0.11` = "#0028a5"), guide = "none") +
    coord_cartesian(xlim = c(1.5, 4), ylim = c(0, 115), clip = "off") +
    labs(x = "drift rate", y = "predicted RT difference (ms)") +
    theme_workshop(base_size = 19) +
    theme(plot.margin = margin(8, 210, 6, 6))
}

# Sensitivity x spread against the simulated validity (data/sens_firstorder.csv):
# open = first-order prediction from the sweeps, filled = correlation across
# 5000 simulated people (noise-free scores).
firstorder_plot <- function(model = "DMC", score = "rt_diff", path = "data/sens_firstorder.csv") {
  d <- read.csv(path); d <- d[d$model == model & d$score == score, ]
  d <- d[order(-d$r_mc), ]
  d$lab <- factor(sub(" ", "\n", par_labels[d$par]), levels = sub(" ", "\n", par_labels[d$par]))
  ggplot(d, aes(lab)) +
    geom_hline(yintercept = 0, colour = grey, linewidth = .8) +
    geom_segment(aes(xend = lab, y = r_firstorder, yend = r_mc), colour = grey_l, linewidth = 1.2) +
    geom_point(aes(y = r_firstorder, colour = par), shape = 21, fill = "white", size = 6, stroke = 2) +
    geom_point(aes(y = r_mc, colour = par), size = 6) +
    geom_text(aes(y = r_mc, label = fmt_r(r_mc), colour = par), nudge_x = .34, size = 5.6,
              fontface = "bold") +
    annotate("point", x = 3.1, y = c(.92, .78), shape = c(21, 16), size = 5, stroke = 1.6, colour = grey,
             fill = "white") +
    annotate("text", x = 3.3, y = c(.92, .78), hjust = 0, size = 5.4, colour = grey,
             label = c("sensitivity × variability", "simulated people")) +
    scale_colour_manual(values = par_cols, guide = "none") +
    scale_y_continuous(labels = fmt_r, breaks = seq(-.2, 1, .2)) +
    coord_cartesian(ylim = c(-.22, 1)) +
    labs(x = NULL, y = "validity of the RT difference") +
    theme_workshop(base_size = 19) +
    theme(panel.grid.major.x = element_blank(), axis.text.x = element_text(colour = ink, size = 15))
}

# Validity belongs to a score in a population.
# left: observed-score validity of the RT difference for the amplitude and the
#   time to peak under three ranges of the amplitude (data/amplitude_ranges.csv,
#   250 replications, N = 100, 100 trials);
# right: noise-free validity when the noise differs between people
#   (data/sens_mc_validity.csv, 5000 simulated people).
population_plot <- function(panel = c("range", "noise")) {
  panel <- match.arg(panel)
  cols <- c(A = par_cols[["A"]], tau = par_cols[["tau"]], sigma = par_cols[["sigma"]])
  if (panel == "range") {
    a <- read.csv("data/amplitude_ranges.csv", check.names = FALSE)
    pick <- function(q) as.numeric(a[a$quantity == q, -1])
    d <- data.frame(x = rep(1:3, 2), par = rep(c("A", "tau"), each = 3),
                    r = c(pick("validity RT difference for A"), pick("validity RT difference for tau")))
    xl <- c(".015 – .400\n(paper)", ".05 – .35", ".10 – .32\n(fitted data)")
    xt <- "range of the amplitude across people"
  } else {
    v <- read.csv("data/sens_mc_validity.csv")
    v <- v[v$model == "DMC" & v$score == "rt_diff" & v$par %in% c("A", "tau", "sigma"), ]
    d <- data.frame(x = match(v$sigma_half, c(0, .1, .2, .3)), par = v$par, r = v$r)
    xl <- c("fixed\n(paper)", "± 10 %", "± 20 %", "± 30 %")
    xt <- "range of the noise across people"
  }
  end <- d[d$x == max(d$x), ]
  ggplot(d, aes(x, r, colour = par, group = par)) +
    geom_hline(yintercept = 0, colour = grey, linewidth = .8) +
    geom_line(linewidth = 1.8) + geom_point(size = 4.5) +
    geom_text(aes(label = fmt_r(r), y = r + ifelse(par == "tau" & panel == "range", -.075, .075)),
              size = 5.4, fontface = "bold") +
    geom_text(data = end, aes(x = max(d$x) + .18, label = par_labels[par]), hjust = 0, size = 5.8,
              fontface = "bold") +
    scale_colour_manual(values = cols, guide = "none") +
    scale_x_continuous(breaks = seq_along(xl), labels = xl) +
    scale_y_continuous(labels = fmt_r, breaks = seq(0, 1, .2)) +
    coord_cartesian(ylim = c(-.2, 1), xlim = c(.8, max(d$x) + .1), clip = "off") +
    labs(x = xt, y = "validity of the RT difference") +
    theme_workshop(base_size = 18) +
    theme(panel.grid.major.x = element_blank(), plot.margin = margin(8, 132, 6, 6))
}

# Ways to shrink the RT difference by 5 ms, and what else changes
# (data/sens_equal_effect.csv). The RT difference itself is not drawn: it
# changes by -5 ms in every row by construction. rows: mechanisms shown so far
# (NULL = all). The x-limits of each panel are shared between the two models, so
# the DMC and the SSP figure can be compared bar by bar.
equal_effect_rows <- list(
  DMC = c(A = "weaker distractor activation", tau = "faster time to peak", b = "more caution",
          sigma = "more noise", muc = "faster controlled processing"),
  SSP = c(sd_0 = "narrower spotlight", b = "less caution", sigma = "more noise",
          p = "weaker perceptual input"))
equal_effect_plot <- function(rows = NULL, model = "DMC", path = "data/sens_equal_effect.csv") {
  all_e <- read.csv(path); all_e <- all_e[all_e$reached, ]
  e <- all_e[all_e$model == model, ]
  what <- equal_effect_rows[[model]]; ord <- names(what)
  stopifnot(setequal(ord, e$par))
  e <- e[match(ord, e$par), ]
  # the label states the direction of the change: it must agree with the data
  dirn <- c(A = -1, tau = -1, sd_0 = -1, sigma = 1, muc = 1, p = -1, b = if (model == "DMC") 1 else -1)
  stopifnot(all(sign(e$change_pct) == dirn[e$par]))
  e$lab <- sprintf("%s\n%s %+.0f %%", what[e$par], par_labels[e$par], e$change_pct)
  cols <- c("accuracy difference\n(percentage points)" = "d_acc_diff", "mean RT\n(ms)" = "d_rt_mean",
            "mean accuracy\n(percentage points)" = "d_acc_mean")
  long <- do.call(rbind, lapply(names(cols), function(k)
    data.frame(par = e$par, lab = e$lab, score = k, d = e[[cols[[k]]]])))
  long$lab <- factor(long$lab, levels = rev(e$lab))
  long$score <- factor(long$score, levels = names(cols))
  if (is.null(rows)) rows <- ord
  s <- long[long$par %in% rows, ]
  lim <- do.call(rbind, lapply(names(cols), function(k) {
    m <- max(abs(all_e[[cols[[k]]]])) * 1.75
    data.frame(score = factor(k, levels = names(cols)), d = c(-m, m), lab = long$lab[1])
  }))
  ggplot(long, aes(d, lab)) +
    geom_blank(data = lim) +
    geom_vline(xintercept = 0, colour = grey, linewidth = .8) +
    geom_col(data = s, aes(fill = par), width = .6) +
    geom_text(data = s, aes(label = sprintf("%+.1f", d), colour = par,
                            hjust = ifelse(d >= 0, -.15, 1.15)), size = 5.4, fontface = "bold") +
    facet_wrap(~score, nrow = 1, scales = "free_x") +
    scale_y_discrete(limits = rev(e$lab)) +
    scale_fill_manual(values = par_cols, guide = "none") +
    scale_colour_manual(values = par_cols, guide = "none") +
    labs(x = "what else changes", y = NULL) +
    theme_workshop(base_size = 17) +
    theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_blank(),
          axis.text.x = element_blank(), axis.text.y = element_text(colour = ink, lineheight = .9, size = 15),
          strip.text = element_text(face = "bold", size = 15, lineheight = .9),
          panel.spacing.x = grid::unit(1.4, "lines")) +
    opaque
}
