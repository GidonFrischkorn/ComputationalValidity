# VU 2026 talk, part 1: the partial-correlation simulation of Frischkorn &
# Oberauer (2025, p. 21, footnote 8), rerun with the generating model of the
# supplement (AntiSaccade/docs/SimulationPartialCorrelations.qmd, generate_data)
# and analysed at three levels of the same simulated people:
#   latent     the ability on the logit scale (theta)
#   true_prop  the true proportion correct, plogis(theta): the link only
#   observed   the observed proportion correct from n trials: link + trial noise
# New analysis for this talk; the paper reports the observed level only.
#
# Generating model: working memory capacity (WMC) shares only the binding
# ability with pro- and antisaccade performance, with the same loading on both
# (b1 = .7; loading of binding on WMC b2 = .5). No antisaccade-specific relation.
#
# Cells: the nine cells of the supplement (N = 169; antisaccade .60, SD .5 on
# the logit scale; prosaccade .90/.95/.98, SD .7; 42/100/200 trials), which
# must reproduce the stored results in data/as_parcor.csv at the observed level,
# and one cell with the means and SDs estimated in the reanalysis of Unsworth
# et al. (2023, Exp. 2; Reanalysis_Unsworth.html: antisaccade 0.50, SD 0.72;
# prosaccade 2.88, SD 1.19 on the logit scale; 42 trials).
#
# Run from talks/vu_2026:
#   Rscript R/parcor_levels.R > parcor_levels.log 2>&1; echo "EXIT $?" >> parcor_levels.log
# Output: data/as_parcor_levels.csv

n_sub <- 169; b1 <- .7; b2 <- .5; reps <- 5000

cells <- rbind(
  expand.grid(cell = "supplement", mu_pro = qlogis(c(.90, .95, .98)), mu_anti = qlogis(.60),
              sd_pro = .7, sd_anti = .5, n_trials = c(42, 100, 200), stringsAsFactors = FALSE),
  data.frame(cell = "unsworth_estimates", mu_pro = 2.88, mu_anti = 0.50,
             sd_pro = 1.19, sd_anti = 0.72, n_trials = 42))

pcor <- function(x, y, z) {
  rxy <- cor(x, y); rxz <- cor(x, z); ryz <- cor(y, z)
  (rxy - rxz * ryz) / sqrt((1 - rxz^2) * (1 - ryz^2))
}
p_r <- function(r, df) 2 * pt(-abs(r * sqrt(df / (1 - r^2))), df)

one_study <- function(k) {
  bind <- rnorm(n_sub)
  z_pro <- b1 * bind + sqrt(1 - b1^2) * rnorm(n_sub)
  z_anti <- b1 * bind + sqrt(1 - b1^2) * rnorm(n_sub)
  wmc <- b2 * bind + sqrt(1 - b2^2) * rnorm(n_sub)
  th_pro <- k$mu_pro + k$sd_pro * z_pro
  th_anti <- k$mu_anti + k$sd_anti * z_anti
  lev <- list(
    latent = list(pro = th_pro, anti = th_anti),
    true_prop = list(pro = plogis(th_pro), anti = plogis(th_anti)),
    observed = list(pro = rbinom(n_sub, k$n_trials, plogis(th_pro)) / k$n_trials,
                    anti = rbinom(n_sub, k$n_trials, plogis(th_anti)) / k$n_trials))
  out <- vapply(lev, function(l) {
    if (sd(l$pro) == 0 || sd(l$anti) == 0) return(rep(NA_real_, 6))
    pa <- pcor(l$anti, wmc, l$pro); pp <- pcor(l$pro, wmc, l$anti)
    c(r_anti = cor(l$anti, wmc), r_pro = cor(l$pro, wmc), par_anti = pa, par_pro = pp,
      sig_anti = p_r(pa, n_sub - 3) < .05, sig_pro = p_r(pp, n_sub - 3) < .05)
  }, numeric(6))
  c(out, rel_pro = cor(lev$observed$pro, lev$true_prop$pro)^2,
    rel_anti = cor(lev$observed$anti, lev$true_prop$anti)^2)
}

res <- withr::with_seed(20261203, lapply(seq_len(nrow(cells)), function(i) {
  k <- cells[i, ]
  sims <- t(replicate(reps, one_study(k)))
  colnames(sims) <- c(outer(c("r_anti", "r_pro", "par_anti", "par_pro", "sig_anti", "sig_pro"),
                            c("latent", "true_prop", "observed"), paste, sep = "."), "rel_pro", "rel_anti")
  dropped <- sum(!stats::complete.cases(sims))
  if (dropped > 0) cat("cell", i, ": studies without variance in a proportion, dropped:", dropped, "\n")
  sims <- sims[stats::complete.cases(sims), , drop = FALSE]
  do.call(rbind, lapply(c("latent", "true_prop", "observed"), function(l) {
    g <- function(v) sims[, paste(v, l, sep = ".")]
    data.frame(k, pro = round(plogis(k$mu_pro), 3), anti = round(plogis(k$mu_anti), 3), level = l,
               n_studies = nrow(sims),
               r_anti = mean(g("r_anti")), r_pro = mean(g("r_pro")),
               par_anti = mean(g("par_anti")), par_pro = mean(g("par_pro")),
               sig_anti = mean(g("sig_anti")), sig_pro = mean(g("sig_pro")),
               # the pattern of the published study: antisaccade partial
               # significant, prosaccade partial not
               pattern = mean(g("sig_anti") == 1 & g("sig_pro") == 0),
               reverse = mean(g("sig_anti") == 0 & g("sig_pro") == 1),
               rel_pro = mean(sims[, "rel_pro"]), rel_anti = mean(sims[, "rel_anti"]))
  }))
}))
out <- do.call(rbind, res)
rownames(out) <- NULL

# expected partial correlation at the latent level, from the loadings alone
r_tw <- b1 * b2; r_tt <- b1^2
expected <- (r_tw - r_tt * r_tw) / sqrt((1 - r_tt^2) * (1 - r_tw^2))
cat(sprintf("latent level, expected: r(task, WMC) = %.3f, r(pro, anti) = %.3f, partial r = %.3f in both directions\n",
            r_tw, r_tt, expected))

# check against the stored results of the supplement (observed level)
st <- read.csv("data/as_parcor.csv")
ob <- out[out$cell == "supplement" & out$level == "observed", ]
m <- merge(ob, st, by.x = c("pro", "n_trials"), by.y = c("pro", "n_trials"))
stopifnot(nrow(m) == 9)
dev <- c(par_anti = max(abs(m$par_anti - m$rpartial_anti_wmc)), par_pro = max(abs(m$par_pro - m$rpartial_pro_wmc)),
         sig_anti = max(abs(m$sig_anti - m$edr_partial_anti)), sig_pro = max(abs(m$sig_pro - m$edr_partial_pro)))
cat("largest deviation from the stored supplement results (observed level):\n"); print(round(dev, 3))
stopifnot(dev[["par_anti"]] < .01, dev[["par_pro"]] < .01, dev[["sig_anti"]] < .04, dev[["sig_pro"]] < .04)

num <- vapply(out, is.numeric, logical(1))
show <- out; show[num] <- round(show[num], 3)
print(show[, c("cell", "pro", "n_trials", "level", "r_anti", "r_pro", "par_anti", "par_pro",
               "sig_anti", "sig_pro", "pattern", "reverse", "rel_pro", "rel_anti")], row.names = FALSE)
write.csv(out, "data/as_parcor_levels.csv", row.names = FALSE)
cat("written: data/as_parcor_levels.csv\n")
