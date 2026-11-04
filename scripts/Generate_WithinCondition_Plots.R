# Validity of the congruent and incongruent condition means next to the
# difference score, per generating parameter, both models (N = 100, 100 trials,
# 250 replications). Appendix figure of the manuscript.
# Outputs: figures/manuscript/DMC_SSP_WithinCondition.{png,pdf,tiff},
#          output/R1_within_condition.csv
suppressPackageStartupMessages({ library(data.table); library(ggplot2); library(patchwork) })
load_dt <- function(name) { load(file.path("data", paste0(name, ".rda"))); data.table(get(name)) }

theme_manuscript <- theme_bw(base_size = 12) +
  theme(panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
        strip.background = element_rect(fill = "white"),
        axis.title = element_text(size = 13, face = "bold"),
        strip.text = element_text(size = 11, face = "bold"),
        legend.position = "bottom")

prep <- function(m, pars, labels) {
  rec <- load_dt(paste0(m, "_recovery_parRecovery"))
  rec <- rec[SampleSize == "N = 100" & nTrials == "100" & measure %in% c("RT", "PC") &
             indicator %in% c("congruent", "incongruent", "difference") & genPar %in% pars]
  rec[, genPar := factor(genPar, levels = pars, labels = labels)]
  rec[, indicator := factor(indicator, levels = c("congruent", "incongruent", "difference"),
                            labels = c("Congruent", "Incongruent", "Difference"))]
  rec[, measure := factor(measure, levels = c("RT", "PC"), labels = c("Response time", "Accuracy"))]
  rec[]
}
dmc <- prep("dmc", c("muc", "b", "non_dec", "A", "tau"),
            c("Controlled~drift~(mu[c])", "Boundary~(b)", "Non-decision~time~(T[er])",
              "Amplitude~(A)", "Time~to~peak~(tau)"))
ssp <- prep("ssp", c("p", "b", "non_dec", "sd_0"),
            c("Perceptual~input~(P)", "Boundary~(b)", "Non-decision~time~(T[er])",
              "Initial~spotlight~width~(sd[0])"))

summ <- rbind(dmc[, .(model = "DMC", median_rec = round(median(rec), 3),
                      q25 = round(quantile(rec, .25), 3), q75 = round(quantile(rec, .75), 3)),
                  by = .(genPar, measure, indicator)],
              ssp[, .(model = "SSP", median_rec = round(median(rec), 3),
                      q25 = round(quantile(rec, .25), 3), q75 = round(quantile(rec, .75), 3)),
                  by = .(genPar, measure, indicator)])
fwrite(summ, "output/R1_within_condition.csv")
print(summ, nrows = 100)

panel <- function(d, title) {
  ggplot(d, aes(x = indicator, y = rec, fill = indicator)) +
    facet_grid(measure ~ genPar, labeller = labeller(genPar = label_parsed, measure = label_value)) +
    geom_hline(yintercept = 0, colour = "grey40") +
    geom_hline(yintercept = c(-.5, .5), linetype = "dotted", colour = "grey60") +
    geom_violin(alpha = .5, colour = NA, scale = "width") +
    geom_boxplot(width = .18, outlier.size = .4, fill = "white") +
    scale_fill_manual(values = c("#4477AA", "#CC6677", "#228833"), guide = "none") +
    coord_cartesian(ylim = c(-1, 1)) +
    labs(x = NULL, y = "Validity (correlation with parameter)", title = title) +
    theme_manuscript + theme(axis.text.x = element_text(angle = 30, hjust = 1))
}
fig <- panel(dmc, "DMC") / panel(ssp, "SSP") + plot_annotation(tag_levels = "A")
dir.create("figures/manuscript", showWarnings = FALSE, recursive = TRUE)
ggsave("figures/manuscript/DMC_SSP_WithinCondition.png", fig, width = 11, height = 9, dpi = 600)
ggsave("figures/manuscript/DMC_SSP_WithinCondition.pdf", fig, width = 11, height = 9)
ggsave("figures/manuscript/DMC_SSP_WithinCondition.tiff", fig, width = 11, height = 9, dpi = 600, compression = "lzw")
cat("saved figures/manuscript/DMC_SSP_WithinCondition.*\n")
