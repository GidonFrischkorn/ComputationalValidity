# VU 2026 talk, part 2: what CAN move a score, and what DOES move it across
# people. Model predictions from dRiftDM (kfe solver), no trial simulation, so
# every number here is a noise-free ("true score") prediction.
#
# Same model objects and parameter ranges as the paper's simulations
# (scripts/Simulation_DMC_Recovery.R, scripts/Simulation_SSP_Recovery.R); the
# ranges are re-read from those scripts and compared below. The reference point
# is the midpoint of every range. The diffusion constant sigma is fixed at 1 in
# the paper (dRiftDM's scaling constant, a solver setting and not a coef).
#
# Five parts:
#   1 one-step changes: every parameter moved by 10 % of its own value
#   2 sweeps: every parameter across its simulated range, the others at the
#     midpoint; sigma across +-30 %; drift rate at three times to peak
#   3 Monte Carlo over people: parameters drawn as in the paper (independent,
#     uniform), sigma fixed or varying by +-10/20/30 %; correlation of every
#     predicted score with every parameter
#   4 first-order check of "validity = sensitivity x spread"
#   5 equal effect: the change in each parameter that shrinks the RT difference
#     by 5 ms, and what the other scores do
#
# Run from talks/vu_2026:
#   Rscript R/sensitivity_sweep.R > sensitivity_sweep.log 2>&1; echo "EXIT $?" >> sensitivity_sweep.log
# Output: data/sens_onestep.csv, sens_sweep.csv, sens_muc_by_tau.csv,
#         sens_mc_validity.csv, sens_mc_draws.csv, sens_firstorder.csv,
#         sens_equal_effect.csv

suppressMessages(library(dRiftDM))
cat("dRiftDM", as.character(packageVersion("dRiftDM")), "\n")

# ranges ----------------------------------------------------------------------
limits <- list(
  DMC = data.frame(par = c("muc", "b", "non_dec", "tau", "A"),
                   min = c(1.5, .4, .15, .02, .015),
                   max = c(4.0, .8, .50, .12, .400)),
  SSP = data.frame(par = c("b", "non_dec", "p", "sd_0"),
                   min = c(.4, .15, 1, .5),
                   max = c(.8, .50, 4, 2.0))
)
# compare with the scripts that produced the package datasets
read_limits <- function(path) {
  l <- readLines(path)
  i <- grep("rbind\\(c\\(", l)[1]
  nums <- function(x) as.numeric(regmatches(x, gregexpr("[0-9]*\\.?[0-9]+", x))[[1]])
  list(min = nums(l[i]), max = nums(l[i + 1]))
}
for (m in names(limits)) {
  src <- read_limits(sprintf("../../scripts/Simulation_%s_Recovery.R", m))
  stopifnot(isTRUE(all.equal(src$min, limits[[m]]$min)),
            isTRUE(all.equal(src$max, limits[[m]]$max)))
}
cat("ranges match scripts/Simulation_{DMC,SSP}_Recovery.R\n")

models <- list(DMC = dmc_dm(var_non_dec = FALSE, var_start = FALSE),
               SSP = ssp_dm(var_non_dec = FALSE, var_start = FALSE))
for (m in names(models)) stopifnot(all(limits[[m]]$par %in% names(coef(models[[m]]))),
                                   prms_solve(models[[m]])[["sigma"]] == 1)
mid <- lapply(limits, function(l) setNames((l$min + l$max) / 2, l$par))
print(mid)

# scores as in R/get_descriptives.R: RT from correct responses, difference =
# incompatible - compatible (RT), compatible - incompatible (accuracy), mean =
# average of the two conditions. RT in ms, accuracy in percentage points.
predict_scores <- function(model, pars, sigma = 1) {
  mod <- models[[model]]
  prms_solve(mod)["sigma"] <- sigma
  cf <- coef(mod)
  stopifnot(all(names(pars) %in% names(cf)))
  cf[names(pars)] <- pars
  coef(mod) <- cf
  # Computed from the predicted first-passage densities. calc_stats(type =
  # "basic_stats") gives the same numbers (checked below) but stops when a
  # condition predicts no errors at all, which happens for about 3 % of the
  # people once sigma varies.
  pd <- pdfs(re_evaluate_model(mod))
  st <- lapply(pd$pdfs, function(x) {
    pc <- sum(x$pdf_u); pe <- sum(x$pdf_l)
    list(P_corr = pc / (pc + pe), Mean_corr = sum(pd$t_vec * x$pdf_u) / pc)
  })
  comp <- st$comp; inc <- st$incomp
  c(rt_diff = 1000 * (inc$Mean_corr - comp$Mean_corr),
    acc_diff = 100 * (comp$P_corr - inc$P_corr),
    rt_mean = 1000 * (inc$Mean_corr + comp$Mean_corr) / 2,
    acc_mean = 100 * (inc$P_corr + comp$P_corr) / 2)
}
scores <- c("rt_diff", "acc_diff", "rt_mean", "acc_mean")
# agreement with dRiftDM's own summary at the reference points
for (m in names(models)) {
  mod <- models[[m]]; cf <- coef(mod); cf[names(mid[[m]])] <- mid[[m]]; coef(mod) <- cf
  st <- as.data.frame(calc_stats(mod, type = "basic_stats"))
  ref <- c(rt_diff = 1000 * diff(st$Mean_corr[match(c("comp", "incomp"), st$Cond)]),
           acc_diff = -100 * diff(st$P_corr[match(c("comp", "incomp"), st$Cond)]),
           rt_mean = 1000 * mean(st$Mean_corr), acc_mean = 100 * mean(st$P_corr))
  stopifnot(isTRUE(all.equal(predict_scores(m, mid[[m]]), ref, tolerance = 1e-6)))
}
cat("predict_scores() agrees with calc_stats() at the reference points\n")

# 1 one-step changes ----------------------------------------------------------
onestep <- do.call(rbind, lapply(names(models), function(m) {
  base <- predict_scores(m, mid[[m]])
  pars <- c(limits[[m]]$par, "sigma")
  do.call(rbind, lapply(pars, function(p) {
    do.call(rbind, lapply(c(-.10, .10), function(step) {
      new <- if (p == "sigma") predict_scores(m, mid[[m]], sigma = 1 + step) else {
        x <- mid[[m]]; x[p] <- x[p] * (1 + step); predict_scores(m, x)
      }
      data.frame(model = m, par = p, step = step, score = scores,
                 base = unname(base[scores]), new = unname(new[scores]))
    }))
  }))
}))
onestep$change <- onestep$new - onestep$base
onestep$change_pct <- 100 * onestep$change / onestep$base
# non-decision time must leave both conflict effects and mean accuracy unchanged
chk <- onestep[onestep$par == "non_dec" & onestep$score != "rt_mean", ]
stopifnot(all(abs(chk$change) < .05))
cat("\n--- one-step changes (+-10 % of the parameter's own value) ---\n")
print(transform(onestep, base = round(base, 2), new = round(new, 2),
                change = round(change, 2), change_pct = round(change_pct, 1)),
      row.names = FALSE)
write.csv(onestep, "data/sens_onestep.csv", row.names = FALSE)

# 2 sweeps --------------------------------------------------------------------
n_grid <- 21
sweep_one <- function(m, p, lo, hi, fixed = NULL) {
  do.call(rbind, lapply(seq(lo, hi, length.out = n_grid), function(v) {
    x <- mid[[m]]; if (!is.null(fixed)) x[names(fixed)] <- fixed
    s <- if (p == "sigma") predict_scores(m, x, sigma = v) else { x[p] <- v; predict_scores(m, x) }
    data.frame(model = m, par = p, value = v, rel = (v - lo) / (hi - lo), t(s))
  }))
}
sweep <- do.call(rbind, lapply(names(models), function(m) {
  l <- limits[[m]]
  rbind(do.call(rbind, lapply(seq_len(nrow(l)), function(i) sweep_one(m, l$par[i], l$min[i], l$max[i]))),
        sweep_one(m, "sigma", .7, 1.3))
}))
write.csv(sweep, "data/sens_sweep.csv", row.names = FALSE)
cat("\n--- sweep: range of each predicted score along each parameter ---\n")
span <- do.call(rbind, lapply(split(sweep, list(sweep$model, sweep$par), drop = TRUE), function(d) {
  data.frame(model = d$model[1], par = d$par[1],
             rt_diff_from = d$rt_diff[1], rt_diff_to = d$rt_diff[n_grid],
             rt_diff_min = min(d$rt_diff), rt_diff_max = max(d$rt_diff),
             acc_diff_from = d$acc_diff[1], acc_diff_to = d$acc_diff[n_grid],
             rt_mean_from = d$rt_mean[1], rt_mean_to = d$rt_mean[n_grid])
}))
print(cbind(span[1:2], round(span[-(1:2)], 1)), row.names = FALSE)

# drift rate x time to peak, and x amplitude: the sensitivity is not a constant
l <- limits$DMC
muc_tau <- do.call(rbind, lapply(c(.03, .07, .11), function(tau) {
  cbind(sweep_one("DMC", "muc", 1.5, 4.0, fixed = c(tau = tau)), tau = tau)
}))
write.csv(muc_tau, "data/sens_muc_by_tau.csv", row.names = FALSE)
cat("\n--- RT difference along drift rate, by time to peak ---\n")
print(aggregate(rt_diff ~ tau, muc_tau, function(x) round(c(from = x[1], to = x[n_grid], min = min(x), max = max(x)), 1)))

# 3 Monte Carlo over people ---------------------------------------------------
n_people <- 5000
sigma_half <- c(0, .10, .20, .30)   # sigma ~ U(1 - h, 1 + h); h = 0: the paper
draws <- withr::with_seed(20261203, {
  lapply(names(models), function(m) {
    l <- limits[[m]]
    d <- as.data.frame(lapply(seq_len(nrow(l)), function(i) runif(n_people, l$min[i], l$max[i])))
    names(d) <- l$par
    d$u_sigma <- runif(n_people, -1, 1)
    d
  })
})
names(draws) <- names(models)
mc <- do.call(rbind, lapply(names(models), function(m) {
  d <- draws[[m]]; pars <- limits[[m]]$par
  do.call(rbind, lapply(sigma_half, function(h) {
    sig <- 1 + h * d$u_sigma
    s <- t(vapply(seq_len(n_people), function(i) {
      # guard only: no failure is expected now that the scores come from the
      # densities; any that occur are counted and dropped below
      tryCatch(predict_scores(m, unlist(d[i, pars]), sigma = sig[i]),
               error = function(e) setNames(rep(NA_real_, length(scores)), scores))
    }, numeric(length(scores))))
    # one column per parameter of either model (NA where a model lacks it), so
    # the two models stack
    all_pars <- unique(unlist(lapply(limits, `[[`, "par")))
    dp <- as.data.frame(lapply(setNames(all_pars, all_pars), function(p) {
      if (p %in% pars) d[[p]] else NA_real_
    }))
    cbind(data.frame(model = m, person = seq_len(n_people), sigma_half = h,
                     dp, sigma = sig), s)
  }))
}))
stopifnot(nrow(mc) == n_people * length(sigma_half) * 2)
# exclusion, applied once: a person whose prediction failed under any sigma
# condition is removed from all of them, so every condition has the same people
failed <- unique(mc[!complete.cases(mc[scores]), c("model", "person")])
cat("\nMonte Carlo: predictions failed for", nrow(failed), "of", 2 * n_people,
    "model x person cells (", paste(table(failed$model), names(table(failed$model)), collapse = ", "), ")\n")
if (nrow(failed) > 0) {
  cat("parameter region of the failures (DMC):\n")
  f <- merge(failed, mc[mc$sigma_half == 0, ])
  print(round(sapply(f[f$model == "DMC", limits$DMC$par], range), 3))
}
mc <- mc[!paste(mc$model, mc$person) %in% paste(failed$model, failed$person), ]
stopifnot(!anyNA(mc[scores]), nrow(failed) < .01 * n_people)
cat("people kept per model:\n"); print(table(mc$model[mc$sigma_half == 0]))
write.csv(mc, "data/sens_mc_draws.csv", row.names = FALSE)

validity <- do.call(rbind, lapply(split(mc, list(mc$model, mc$sigma_half)), function(d) {
  pars <- c(limits[[d$model[1]]]$par, if (d$sigma_half[1] > 0) "sigma")
  do.call(rbind, lapply(scores, function(s) {
    data.frame(model = d$model[1], sigma_half = d$sigma_half[1], score = s, par = pars,
               r = vapply(pars, function(p) cor(d[[s]], d[[p]]), numeric(1)),
               row.names = NULL)
  }))
}))
write.csv(validity, "data/sens_mc_validity.csv", row.names = FALSE)
cat("\n--- Monte Carlo: correlation of predicted scores with parameters (", n_people, "draws per model before exclusion) ---\n")
wide <- reshape(transform(validity, r = round(r, 3)), idvar = c("model", "sigma_half", "score"),
                timevar = "par", direction = "wide")
print(wide[order(wide$model, wide$score, wide$sigma_half), ], row.names = FALSE)

# anchor: with sigma fixed, the true-score validity of the RT difference for
# the amplitude should sit near the paper's reliability-corrected validity
# (.86 to .87, talks/sidic_2026 slide 10 notes), and the raw heatmap row's
# ordering A > tau > |others| should hold.
v0 <- validity[validity$model == "DMC" & validity$sigma_half == 0 & validity$score == "rt_diff", ]
r0 <- setNames(v0$r, v0$par)
cat("\nanchor, DMC RT difference, sigma fixed:\n"); print(round(r0, 3))
stopifnot(abs(r0[["A"]] - .87) < .04, r0[["tau"]] > .2,
          all(abs(r0[c("muc", "b", "non_dec")]) < .2))

# 4 first-order check: validity = sensitivity x spread ------------------------
# sensitivity x spread for parameter k: the SD of the score along k's sweep
# (others at the midpoint; uniform spacing = uniform distribution). Predicted
# validity: that SD over the root sum of squares across parameters. Exact only
# if the parameters act additively; the gap to the Monte Carlo value is the
# part that comes from their interactions.
pop_sd <- function(x) sqrt(mean((x - mean(x))^2))
first <- do.call(rbind, lapply(names(models), function(m) {
  sw <- sweep[sweep$model == m & sweep$par != "sigma", ]
  do.call(rbind, lapply(scores, function(s) {
    sds <- tapply(sw[[s]], sw$par, pop_sd)
    sgn <- tapply(seq_len(nrow(sw)), sw$par, function(i) sign(cor(sw$value[i], sw[[s]][i])))
    sgn[is.na(sgn)] <- 0
    v <- validity[validity$model == m & validity$sigma_half == 0 & validity$score == s, ]
    data.frame(model = m, score = s, par = names(sds), sd_along = as.numeric(sds),
               r_firstorder = as.numeric(sgn * sds / sqrt(sum(sds^2))),
               r_mc = v$r[match(names(sds), v$par)])
  }))
}))
write.csv(first, "data/sens_firstorder.csv", row.names = FALSE)
cat("\n--- first-order prediction vs Monte Carlo (sigma fixed) ---\n")
print(transform(first, sd_along = round(sd_along, 2), r_firstorder = round(r_firstorder, 3),
                r_mc = round(r_mc, 3)), row.names = FALSE)
# 5 equal effect: which change in each parameter shrinks the RT difference by
# the same amount, and what else changes with it --------------------------
# Target: the RT difference at the reference point minus 5 ms. The root is
# searched from the midpoint towards the end of the simulated range on the side
# where the RT difference falls (sigma: up to 1.3).
target_drop <- 5
equal <- do.call(rbind, lapply(names(models), function(m) {
  base <- predict_scores(m, mid[[m]])
  l <- limits[[m]]
  pars <- c(setdiff(l$par, "non_dec"), "sigma")
  do.call(rbind, lapply(pars, function(p) {
    start <- if (p == "sigma") 1 else mid[[m]][[p]]
    ends <- if (p == "sigma") c(.7, 1.3) else c(l$min[l$par == p], l$max[l$par == p])
    f <- function(v) {
      s <- if (p == "sigma") predict_scores(m, mid[[m]], sigma = v) else {
        x <- mid[[m]]; x[p] <- v; predict_scores(m, x)
      }
      s[["rt_diff"]] - (base[["rt_diff"]] - target_drop)
    }
    side <- ends[which.min(c(f(ends[1]), f(ends[2])))]
    if (f(side) > 0) {
      return(data.frame(model = m, par = p, start = start, value = NA, change_pct = NA,
                        reached = FALSE, t(base), t(setNames(rep(NA_real_, 4), paste0("d_", scores)))))
    }
    v <- uniroot(f, sort(c(start, side)), tol = 1e-6)$root
    new <- if (p == "sigma") predict_scores(m, mid[[m]], sigma = v) else {
      x <- mid[[m]]; x[p] <- v; predict_scores(m, x)
    }
    data.frame(model = m, par = p, start = start, value = v,
               change_pct = 100 * (v - start) / start, reached = TRUE, t(base),
               t(setNames(new - base, paste0("d_", scores))))
  }))
}))
stopifnot(all(abs(equal$d_rt_diff[equal$reached] + target_drop) < .01))
write.csv(equal, "data/sens_equal_effect.csv", row.names = FALSE)
cat("\n--- equal effect: parameter change that shrinks the RT difference by", target_drop, "ms ---\n")
print(cbind(equal[1:2], round(equal[c("start", "value", "change_pct")], 3), reached = equal$reached,
            round(equal[grep("^d_", names(equal))], 2)), row.names = FALSE)
cat("\nwritten: data/sens_*.csv\n")
