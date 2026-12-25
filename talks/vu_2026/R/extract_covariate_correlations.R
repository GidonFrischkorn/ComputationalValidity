# VU 2026 talk, slide 13: correlations of working memory capacity (WMC) and
# processing speed (PS) with each process of the antisaccade model, Experiment 2
# of Frischkorn & Oberauer (2025, JEP:General, doi 10.1037/xge0001808).
#
# The paper (Table 10, p. 19) reports unstandardised regression weights of each
# covariate on each process parameter. This script expresses the same relations
# as correlations, in two ways:
#   (1) model-implied, from the Bayesian GLM with the covariate
#       (fit_E2_WMC_all, fit_E2_PS_all): process_i = a + b * x_i + u_i with
#       u_i ~ N(0, sd), so per posterior draw
#       r = b * sd(x) / sqrt(b^2 * var(x) + sd^2);
#   (2) from the extracted random effects of the final model without
#       covariates (fit_E2_th_final), correlated with the covariate per draw
#       (the paper's "preliminary estimate", Exp2_MethodsResults.qmd, tbl-covcorr).
# Bayes factors: Savage-Dickey density ratio at zero, posterior against the
# prior-only fit, as in the paper (bayestestR::bayesfactor_parameters), for the
# regression weight (reproduces Table 10) and for the model-implied correlation.
#
# Only AGGREGATED values are written: no participant-level value leaves this script.
# Needs the archive drive mounted. Run from talks/vu_2026, outside the sandbox:
#   Rscript R/extract_covariate_correlations.R > extract_covariates.log 2>&1; echo "EXIT $?" >> extract_covariates.log
# Output: data/as_e2_covariates.csv

suppressMessages({library(brms); library(posterior)})
arch <- "/Volumes/GFB BackUp/research-archive/AntiSaccade/docs/modelFits_E2"
stopifnot(dir.exists(arch))
cat("brms", as.character(packageVersion("brms")), " bayestestR", as.character(packageVersion("bayestestR")), "\n")

procs <- c("bindingAct", "arbBind", "PercSpeed", "capture", "saccReq", "InhibReac")
# Table 10, p. 19 (as entered by hand in R/vu_figures.R, as_covariates, on 2026-12-03)
table10 <- list(
  WMC = data.frame(process = procs, b = c(.68, .21, .12, .15, .04, .20),
                   bf = c(67.4, 0.46, 0.54, 0.48, 0.06, 0.36)),
  PS = data.frame(process = procs, b = c(1.03, .33, .17, .08, .03, -.31),
                  bf = c(36890, 1.70, 2.80, 0.14, 0.05, 0.50)))
cov_name <- c(WMC = "WMC", PS = "v")

implied_r <- function(b, s, sd_x) b * sd_x / sqrt(b^2 * sd_x^2 + s^2)
sd_bf <- function(post, prior) {
  x <- bayestestR::bayesfactor_parameters(posterior = post, prior = prior, null = 0, verbose = FALSE)
  exp(x$log_BF)
}
qs <- function(x) c(mean = mean(x), median = median(x), lo = unname(quantile(x, .025)), hi = unname(quantile(x, .975)))

out <- list(); covs <- list()
for (cv in names(cov_name)) {
  x <- cov_name[[cv]]
  fit <- readRDS(file.path(arch, sprintf("fit_E2_%s_all.rds", cv)))
  pri <- readRDS(file.path(arch, sprintf("fit_E2_%s_all_prior.rds", cv)))
  per <- unique(fit$data[c("ID", x)])
  stopifnot(!anyDuplicated(per$ID), !anyNA(per[[x]]))
  sd_x <- sd(per[[x]])
  covs[[cv]] <- setNames(per[[x]], as.character(per$ID))
  cat(sprintf("\n%s: %d draws, %d people with the covariate, mean %.3f, SD %.3f\n",
              cv, ndraws(fit), nrow(per), mean(per[[x]]), sd_x))
  vb <- sprintf("b_%s_%s", procs, x); vs <- sprintf("sd_ID__%s_Intercept", procs)
  dp <- as_draws_df(fit, variable = c(vb, vs)); dq <- as_draws_df(pri, variable = c(vb, vs))
  conv <- summarise_draws(dp, "rhat", "ess_bulk", "ess_tail")
  cat(sprintf("convergence of the %d parameters used: max Rhat %.4f, min bulk ESS %.0f, min tail ESS %.0f\n",
              nrow(conv), max(conv$rhat), min(conv$ess_bulk), min(conv$ess_tail)))
  np <- nuts_params(fit)
  cat("divergent transitions:", sum(np$Value[np$Parameter == "divergent__"]), "\n")
  rows <- lapply(seq_along(procs), function(k) {
    r_post <- implied_r(dp[[vb[k]]], dp[[vs[k]]], sd_x)
    r_prior <- implied_r(dq[[vb[k]]], dq[[vs[k]]], sd_x)
    data.frame(covariate = cv, process = procs[k], n = nrow(per), sd_x = sd_x,
               b = mean(dp[[vb[k]]]), b_lo = quantile(dp[[vb[k]]], .025), b_hi = quantile(dp[[vb[k]]], .975),
               sd_process = mean(dp[[vs[k]]]),
               r = mean(r_post), r_median = median(r_post),
               r_lo = quantile(r_post, .025), r_hi = quantile(r_post, .975),
               p_r_positive = mean(r_post > 0),
               bf10_b = sd_bf(dp[[vb[k]]], dq[[vb[k]]]), bf10_r = sd_bf(r_post, r_prior),
               prior_r_sd = sd(r_prior), row.names = NULL)
  })
  res <- do.call(rbind, rows)
  t10 <- table10[[cv]]
  res$b_table10 <- t10$b; res$bf10_table10 <- t10$bf
  # the regression weights must be the ones of Table 10
  stopifnot(all(abs(res$b - res$b_table10) < .006))
  cat("posterior means of the regression weights match Table 10 (p. 19)\n")
  out[[cv]] <- res
  rm(fit, pri, dp, dq); invisible(gc())
}
res <- do.call(rbind, out)

# (2) extracted random effects of the final model x covariate, per draw --------
fit_final <- readRDS(file.path(arch, "fit_E2_th_final.rds"))
re <- as_draws_matrix(fit_final, variable = "^r_ID__", regex = TRUE)
ids <- withr::with_seed(20261210, sample(nrow(re), 1000))
re <- unclass(re[ids, ])
proc <- sub("^r_ID__([A-Za-z]+)\\[.*$", "\\1", colnames(re))
pid <- sub("^r_ID__[A-Za-z]+\\[(.*),Intercept\\]$", "\\1", colnames(re))
pm <- ranef(fit_final)$ID[, "Estimate", ]            # people x processes, posterior means
rm(fit_final); invisible(gc())
res$r_ranef <- res$r_ranef_lo <- res$r_ranef_hi <- res$r_ranef_postmean <- NA_real_
for (i in seq_len(nrow(res))) {
  xv <- covs[[res$covariate[i]]]; p <- res$process[i]
  m <- re[, proc == p, drop = FALSE]
  m <- m[, match(names(xv), pid[proc == p]), drop = FALSE]
  stopifnot(!anyNA(m))
  r <- as.numeric(cor(t(m), xv))
  res$r_ranef[i] <- mean(r); res$r_ranef_lo[i] <- quantile(r, .025); res$r_ranef_hi[i] <- quantile(r, .975)
  res$r_ranef_postmean[i] <- cor(pm[names(xv), paste0(p, "_Intercept")], xv)
}

num <- vapply(res, is.numeric, logical(1))
show <- res; show[num] <- lapply(show[num], function(z) signif(z, 3))
cat("\nmodel-implied correlation (r, 95 % CrI), Bayes factors, and the random-effect correlations\n")
print(show[c("covariate", "process", "n", "b", "b_table10", "r", "r_lo", "r_hi", "p_r_positive")], row.names = FALSE)
print(show[c("covariate", "process", "bf10_b", "bf10_table10", "bf10_r", "prior_r_sd")], row.names = FALSE)
print(show[c("covariate", "process", "r", "r_ranef", "r_ranef_lo", "r_ranef_hi", "r_ranef_postmean")], row.names = FALSE)
write.csv(res, "data/as_e2_covariates.csv", row.names = FALSE)
cat("\nwritten: data/as_e2_covariates.csv\n")
