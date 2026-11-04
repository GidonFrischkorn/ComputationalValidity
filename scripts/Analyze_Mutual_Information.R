# Mutual information between every generating parameter and every indicator,
# next to the linear correlation (manuscript Supplement S1).
# Kraskov, Stoegbauer & Grassberger (2004) estimator (algorithm 1, k = 3) on the
# per-person values stored in the recovery runs (N = 100, 100 trials, condition 6
# of the 3 x 3 design, 250 replications). Null distribution: MI of independent
# pairs of the same size (5000 permutations); a pair "detects" dependence in a
# replication when its MI exceeds the null's 95th percentile.
# Output: output/R1_mi.csv (per pair), output/R1_mi_null.csv
suppressPackageStartupMessages({ library(data.table); library(RANN) })
set.seed(20261104)  # permutation null only; the simulation seeds are in the runs

ksg_mi <- function(x, y, k = 3) {
  n <- length(x)
  x <- rank(x, ties.method = "random") / n   # rank transform: MI is invariant, ties broken
  y <- rank(y, ties.method = "random") / n
  z <- cbind(x, y)
  # k-th neighbour distance in the joint space, max norm
  nn <- RANN::nn2(z, z, k = k + 1, treetype = "kd", searchtype = "standard")
  eps <- vapply(seq_len(n), function(i) {
    j <- nn$nn.idx[i, k + 1]; max(abs(z[i, ] - z[j, ]))
  }, numeric(1))
  nx <- vapply(seq_len(n), function(i) sum(abs(x - x[i]) < eps[i]) - 1, numeric(1))
  ny <- vapply(seq_len(n), function(i) sum(abs(y - y[i]) < eps[i]) - 1, numeric(1))
  digamma(k) + digamma(n) - mean(digamma(nx + 1) + digamma(ny + 1))
}

read_cond <- function(dir, prefix, cond) qs2::qd_read(file.path(dir, sprintf("%s-%d", prefix, cond)))

run_model <- function(model, dir, prefix, cond = 6) {
  x <- read_cond(dir, prefix, cond)
  stopifnot(x$condition$sample_size == 100, x$condition$nTrials == 100)
  pars <- setdiff(names(x$results[[1]]$genPars), c("ID", "AUC"))
  out <- rbindlist(lapply(seq_along(x$results), function(i) {
    r <- x$results[[i]]
    ind <- rbind(r$behavior, r$ezDM)
    ind[, key := paste(measure, indicator)]
    w <- dcast(ind, ID ~ key, value.var = "value")
    g <- r$genPars
    stopifnot(identical(w$ID, g$ID))
    rbindlist(lapply(pars, function(p) rbindlist(lapply(setdiff(names(w), "ID"), function(ki) {
      v <- w[[ki]]; ok <- is.finite(v)
      data.table(nRep = i, genPar = p, indicator = ki,
                 r = cor(g[[p]][ok], v[ok]),
                 mi = ksg_mi(g[[p]][ok], v[ok]))
    }))))
  }))
  out[, model := model]
  out[]
}

mi_dmc <- run_model("DMC", "output/Simulation_DMC_Recovery_relfix", "DMC_Recovery_relfix_Cond")
mi_ssp <- run_model("SSP", "output/Simulation_SSP_Recovery_relfix", "SSP_Recovery_relfix_Cond")
mi <- rbind(mi_dmc, mi_ssp)

null <- replicate(5000, ksg_mi(rnorm(100), rnorm(100)))
crit <- quantile(null, .95)
fwrite(data.table(q50 = median(null), q95 = crit, q99 = quantile(null, .99), n_perm = 5000), "output/R1_mi_null.csv")

summ <- mi[, .(n_rep = .N,
               r_median = round(median(r), 3), abs_r_median = round(median(abs(r)), 3),
               mi_median = round(median(mi), 3),
               share_mi_above_null = round(mean(mi > crit), 3)),
           by = .(model, genPar, indicator)]
summ[, c("measure", "score") := tstrsplit(indicator, " ")]
setorder(summ, model, measure, score, genPar)
fwrite(summ, "output/R1_mi.csv")

cat(sprintf("\nNull MI (independent, N = 100, k = 3): median %.3f, 95th %.3f\n", median(null), crit))
cat("\n== Pairs with |r| < .10 and MI above the null in more than half of the replications ==\n")
print(summ[abs_r_median < .10 & share_mi_above_null > .5], nrows = 100)
cat("\n== Rank correlation of |r| with MI across pairs ==\n")
print(summ[, .(spearman = round(cor(abs_r_median, mi_median, method = "spearman"), 3), n_pairs = .N), by = model])
cat("\n== Full table ==\n")
print(summ, nrows = 300)
