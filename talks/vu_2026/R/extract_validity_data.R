# Extract the numbers of the SIDIC 2026 deck from the ComputationalValidity
# package data (data/*.rda, the re-run of 2026-10-20 with the corrected
# split-half reliabilities) and check them against the tables the manuscript
# revision was written from (output/R1_numbers_table.csv,
# output/R1_reliability_table.csv, scripts/Summarize_Validity_Numbers.R).
#
# Writes four small CSVs into talks/sidic_2026/data/, so the deck renders
# without the package:
#   validity_matrix.csv        scores x parameters, DMC and SSP, N = 100,
#                              100 trials per condition, median and 2.5 / 97.5 %
#                              quantiles over 250 replications
#   reliability_validity.csv   RT scores, N = 100, one row per replication:
#                              split-half reliability and validity for the
#                              conflict parameter (DMC: A, SSP: sd_0)
#   reliability_summary.csv    median reliability per score and trial number,
#                              N = 100, both models
#   transfer.csv               DMC, N = 200, 100 trials: one row per replication
#                              and score, the realised correlation of one
#                              parameter across two tasks and the correlation
#                              of the score across the two tasks
#
# Usage (from talks/sidic_2026): Rscript R/extract_validity_data.R
# The script stops if a median differs from the R1 tables by more than .005.

pkg <- normalizePath(file.path("..", "..", "data"))
out <- normalizePath(file.path("..", "..", "output"))
load_df <- function(name) {
  e <- new.env()
  load(file.path(pkg, paste0(name, ".rda")), envir = e)
  as.data.frame(get(name, envir = e))
}
q <- function(x, p) unname(stats::quantile(x, p))

# ---- validity matrix --------------------------------------------------------
matrix_of <- function(name, model, pars) {
  d <- load_df(name)
  d <- d[d$genPar %in% pars & d$measure %in% c("RT", "PC") &
           d$SampleSize == "N = 100" & d$nTrials == "100", ]
  stopifnot(nrow(d) == length(pars) * 2 * 4 * 250)
  a <- aggregate(rec ~ genPar + measure + indicator, data = d,
                 FUN = function(x) c(median(x), q(x, .025), q(x, .975), length(x)))
  a <- do.call(data.frame, a)
  names(a) <- c("genPar", "measure", "indicator", "median", "q025", "q975", "n_reps")
  cbind(model = model, a)
}
vm <- rbind(
  matrix_of("dmc_recovery_parRecovery", "DMC", c("A", "tau", "muc", "b", "non_dec")),
  matrix_of("ssp_recovery_parRecovery", "SSP", c("sd_0", "p", "b", "non_dec"))
)
stopifnot(all(vm$n_reps == 250))
write.csv(vm, "data/validity_matrix.csv", row.names = FALSE)

# ---- reliability against validity for the conflict parameter ----------------
dmc_rec <- load_df("dmc_recovery_parRecovery")
dmc_rel <- load_df("dmc_recovery_reliability")
ssp_rec <- load_df("ssp_recovery_parRecovery")
ssp_rel <- load_df("ssp_recovery_reliability")
# The SSP reliability data carry the raw labels; bring them to the DMC coding.
ssp_rel$indicator <- c(comp = "congruent", incomp = "incongruent",
                       diff = "difference", mean = "mean")[ssp_rel$indicator]
ssp_rel$SampleSize <- paste("N =", ssp_rel$SampleSize)
ssp_rel$nTrials <- as.character(ssp_rel$nTrials)
stopifnot(!anyNA(ssp_rel$indicator))

relval_of <- function(rec, rel, model, par) {
  r <- rec[rec$genPar == par & rec$measure == "RT" &
             rec$indicator %in% c("difference", "mean") & rec$SampleSize == "N = 100",
           c("nRep", "nTrials", "indicator", "rec")]
  rr <- rel[rel$measure == "RT" & rel$indicator %in% c("difference", "mean") &
              rel$SampleSize == "N = 100", c("nRep", "nTrials", "indicator", "reliability")]
  r$nTrials <- as.character(r$nTrials); rr$nTrials <- as.character(rr$nTrials)
  m <- merge(r, rr, by = c("nRep", "nTrials", "indicator"))
  stopifnot(nrow(m) == nrow(r), nrow(m) == 250 * 3 * 2)
  cbind(model = model, genPar = par, m)
}
rv <- rbind(relval_of(dmc_rec, dmc_rel, "DMC", "A"),
            relval_of(ssp_rec, ssp_rel, "SSP", "sd_0"))
write.csv(rv, "data/reliability_validity.csv", row.names = FALSE)

rel_summary <- function(rel, model) {
  d <- rel[rel$measure %in% c("RT", "PC") & rel$indicator %in% c("difference", "mean") &
             rel$SampleSize == "N = 100", ]
  d$nTrials <- as.character(d$nTrials)
  a <- aggregate(reliability ~ measure + indicator + nTrials, data = d, FUN = median)
  cbind(model = model, a)
}
rs <- rbind(rel_summary(dmc_rel, "DMC"), rel_summary(ssp_rel, "SSP"))
write.csv(rs, "data/reliability_summary.csv", row.names = FALSE)

# ---- transfer: one parameter shared across two tasks ------------------------
cc <- load_df("dmc_correlation_recCorrs")
tr_of <- function(par) {
  d <- cc[cc$correlated_par == par & cc$measure %in% c("RT", "PC") &
            cc$indicator %in% c("difference", "mean") & cc$nTrials == "100", ]
  stopifnot(nrow(d) > 0, !anyNA(d[[paste0("emp_corr.", par)]]))
  data.frame(shared = par, nRep = d$nRep, measure = d$measure, indicator = d$indicator,
             par_cor = d[[paste0("emp_corr.", par)]],
             score_cor = d$correlation, score_cor_corrected = d$correlation_corrected)
}
tr <- rbind(tr_of("A"), tr_of("muc"))
write.csv(tr, "data/transfer.csv", row.names = FALSE)

# ---- backup tables, copied so the deck renders without output/ --------------
# bound_check.csv: share of replications in which the validity for the conflict
#   parameter exceeds sqrt(estimated split-half reliability)
#   (scripts/Check_Reliability_Bound.R).
# amplitude_ranges.csv: the DMC results under two narrower ranges of the
#   amplitude (sensitivity runs of 2026-10-20, not in the manuscript).
stopifnot(file.copy(file.path(out, "R1_exceedance.csv"), "data/bound_check.csv", overwrite = TRUE),
          file.copy(file.path(out, "amplitude_ranges_key.csv"), "data/amplitude_ranges.csv",
                    overwrite = TRUE))

# ---- check against the tables behind the manuscript revision ----------------
r1 <- read.csv(file.path(out, "R1_numbers_table.csv"))
chk <- merge(vm, r1[, c("model", "genPar", "measure", "indicator", "median_rec")],
             by = c("model", "genPar", "measure", "indicator"))
stopifnot(nrow(chk) == nrow(vm))
chk$diff <- abs(chk$median - chk$median_rec)
cat("validity matrix against R1_numbers_table.csv:", nrow(chk), "cells, largest difference",
    sprintf("%.4f", max(chk$diff)), "\n")
stopifnot(max(chk$diff) <= .005)

r1r <- read.csv(file.path(out, "R1_reliability_table.csv"))
r1r <- r1r[r1r$SampleSize == "N = 100", ]
r1r$nTrials <- as.character(r1r$nTrials)
chk2 <- merge(rs, r1r[, c("model", "measure", "indicator", "nTrials", "median_rel")],
              by = c("model", "measure", "indicator", "nTrials"))
stopifnot(nrow(chk2) == nrow(rs))
chk2$diff <- abs(chk2$reliability - chk2$median_rel)
cat("reliabilities against R1_reliability_table.csv:", nrow(chk2), "cells, largest difference",
    sprintf("%.4f", max(chk2$diff)), "\n")
stopifnot(max(chk2$diff) <= .005)

# ---- numbers quoted on the slides and in the notes --------------------------
r2 <- function(x) round(x, 2)
cat("\nvalidity matrix, mean and difference scores (median):\n")
print(xtabs(median ~ paste(model, measure, indicator) + genPar,
            data = transform(vm[vm$indicator %in% c("mean", "difference"), ], median = r2(median))))
cat("\nwithin conditions, conflict parameter:\n")
print(transform(vm[vm$genPar %in% c("A", "sd_0") & vm$indicator %in% c("congruent", "incongruent"),
                   c("model", "genPar", "measure", "indicator", "median")], median = r2(median)))
cat("\nmedian reliability, N = 100:\n")
print(xtabs(reliability ~ paste(model, measure, indicator) + nTrials,
            data = transform(rs, reliability = r2(reliability))))
cat("\nmedian validity for the conflict parameter, RT scores, N = 100:\n")
print(aggregate(rec ~ model + indicator + nTrials, data = rv, FUN = function(x) r2(median(x))))
cat("\ntransfer (DMC, N = 200, 100 trials), by realised parameter correlation:\n")
tr$bin <- cut(tr$par_cor, c(-1, .2, .4, .6, .8, 1))
print(aggregate(cbind(par_cor, score_cor, score_cor_corrected) ~ bin + measure + indicator + shared,
                data = tr, FUN = function(x) r2(median(x))))
cat("replications per shared parameter and score:\n")
print(table(tr$shared, paste(tr$measure, tr$indicator)))
cat("\nEXTRACT DONE\n")
