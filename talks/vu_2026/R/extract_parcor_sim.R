# VU 2026 talk, part 1: stored results of the partial-correlation simulation in
# the AntiSaccade repository (docs/SimulationPartialCorrelations.qmd; Frischkorn
# & Oberauer, 2025, p. 21 and footnote 8). Nothing is re-simulated here.
#
# Data-generating model: working memory capacity shares only the binding
# ability with pro- and antisaccade performance, with the same loading on both
# (b1 = .7, w = 1; loading on working memory b2 = .5); N = 169; antisaccade
# accuracy .60; prosaccade accuracy .90, .95 or .98; 42, 100 or 200 trials.
# Frequentist analysis: 1000 runs per cell. Binomial model: 150 runs per cell.
#
# Run from talks/vu_2026:  Rscript R/extract_parcor_sim.R > extract_parcor.log 2>&1; echo "EXIT $?" >> extract_parcor.log
# Output: data/as_parcor.csv (Bayes factors of the binomial model; the partial
# correlations at three levels come from R/parcor_levels.R)

docs <- "../../../AntiSaccade/docs"
f <- as.data.frame(readRDS(file.path(docs, "simulation_frequentists_results.rds")))
b <- as.data.frame(readRDS(file.path(docs, "simulation_bayesian_results.rds")))
stopifnot(nrow(f) == 9, nrow(b) == 9, all(f$REPLICATIONS == 1000), all(b$REPLICATIONS == 150),
          all(f$n_sub == 169), isTRUE(all.equal(f$diff_Anti_Pro, b$diff_Anti_Pro)),
          identical(f$n_trials, b$n_trials))
out <- data.frame(
  pro = round(plogis(f$diff_Anti_Pro + f$intercept_AntiSaccade), 2),
  anti = round(plogis(f$intercept_AntiSaccade), 2),
  n_trials = f$n_trials,
  r_anti_wmc = f$mean_r_AntiWMC, rpartial_anti_wmc = f$mean_rpar_AntiWMC,
  r_pro_wmc = f$mean_r_ProWMC, rpartial_pro_wmc = f$mean_rpar_ProWMC,
  edr_zero_anti = f$EDR_r_AntiWMC, edr_partial_anti = f$EDR_rpar_AntiWMC,
  edr_partial_pro = f$EDR_rpar_ProWMC,
  # binomial model: mean of log BF10 for the task x WMC interaction; its
  # exponential is the geometric mean of BF10, the inverse that of BF01
  logbf10_interaction = b$mean_BF_WMCTask,
  bf01_interaction_geomean = exp(-b$mean_BF_WMCTask),
  logbf10_wmc = b$mean_BF_WMC)
stopifnot(all(out$anti == .60), setequal(out$pro, c(.90, .95, .98)))
print(round(out, 3), row.names = FALSE)
cat("\nsignificant partial correlations, antisaccade x WMC controlling for prosaccade:",
    sprintf("%.1f %% to %.1f %%", 100 * min(out$edr_partial_anti), 100 * max(out$edr_partial_anti)), "\n")
cat("binomial model, geometric mean BF01 against the interaction:",
    sprintf("%.1f to %.1f", min(out$bf01_interaction_geomean), max(out$bf01_interaction_geomean)), "\n")
write.csv(out, "data/as_parcor.csv", row.names = FALSE)
cat("written: data/as_parcor.csv\n")
