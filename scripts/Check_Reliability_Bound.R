# Share of replications in which the estimated validity |r| exceeds the square
# root of the ESTIMATED split-half reliability (the classical-test-theory bound
# holds for the true reliability). Per condition, both models, RT and PC
# difference scores, conflict parameter.
# Output: output/R1_exceedance.csv
suppressPackageStartupMessages(library(data.table))
load_dt <- function(name) { load(file.path("data", paste0(name, ".rda"))); data.table(get(name)) }

# The SSP reliability dataset is stored without factor recoding (numeric
# SampleSize/nTrials, indicator comp/diff/incomp); bring both models to the
# DMC coding before any join.
norm_rel <- function(r) {
  r <- copy(r)
  if (is.numeric(r$SampleSize)) r[, SampleSize := paste("N =", SampleSize)]
  r[, SampleSize := factor(as.character(SampleSize), levels = c("N = 25", "N = 50", "N = 100"))]
  r[, nTrials := factor(as.character(nTrials), levels = c("50", "100", "200"))]
  r[, indicator := as.character(indicator)]
  r[indicator == "comp", indicator := "congruent"][indicator == "incomp", indicator := "incongruent"][indicator == "diff", indicator := "difference"]
  r[, indicator := factor(indicator, levels = c("mean", "congruent", "incongruent", "difference"))]
  r[, measure := as.character(measure)]
  r[measure == "v", measure := "drift"][measure == "a", measure := "boundary"][measure == "t0", measure := "non_dec"]
  r[]
}

exceed <- rbindlist(lapply(c("dmc", "ssp"), function(m) {
  rec <- load_dt(paste0(m, "_recovery_parRecovery"))
  rel <- norm_rel(load_dt(paste0(m, "_recovery_reliability")))
  par <- if (m == "dmc") "A" else "sd_0"
  rec <- rec[genPar == par & measure %in% c("RT", "PC") & indicator == "difference",
             .(nRep, SampleSize, nTrials, measure, indicator, rec)]
  rel <- rel[measure %in% c("RT", "PC") & indicator == "difference",
             .(nRep, SampleSize, nTrials, measure, indicator, reliability)]
  rec[, `:=`(SampleSize = as.character(SampleSize), nTrials = as.character(nTrials), measure = as.character(measure), indicator = as.character(indicator))]
  rel[, `:=`(SampleSize = as.character(SampleSize), nTrials = as.character(nTrials), measure = as.character(measure), indicator = as.character(indicator))]
  d <- merge(rec, rel, by = c("nRep", "SampleSize", "nTrials", "measure", "indicator"))
  stopifnot(nrow(d) == nrow(rec))
  d[, .(n_rep = .N,
        share_above_rel     = round(mean(abs(rec) > reliability, na.rm = TRUE), 3),
        share_above_sqrtrel = round(mean(abs(rec) > sqrt(pmax(reliability, 0)), na.rm = TRUE), 3),
        median_rel = round(median(reliability, na.rm = TRUE), 3),
        median_rec = round(median(rec, na.rm = TRUE), 3)),
    by = .(measure, SampleSize, nTrials)][, `:=`(model = toupper(m), genPar = par)][]
}))
setorder(exceed, model, measure, SampleSize, nTrials)
fwrite(exceed, "output/R1_exceedance.csv")
print(exceed, nrows = 100)
