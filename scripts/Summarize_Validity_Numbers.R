# Recompute the validity and reliability numbers reported in the manuscript
# from the package datasets in data/: medians across the 250 replications at
# N = 100 / 100 trials per condition, as in the heatmap figures.
# Output: output/R1_numbers_table.csv, output/R1_reliability_table.csv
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

num <- rbindlist(lapply(c("dmc", "ssp"), function(m) {
  rec <- load_dt(paste0(m, "_recovery_parRecovery"))
  rec <- rec[SampleSize == "N = 100" & nTrials == "100"]
  rec[, .(median_rec = round(median(rec, na.rm = TRUE), 3),
          mean_rec   = round(mean(rec, na.rm = TRUE), 3),
          sd_rec     = round(sd(rec, na.rm = TRUE), 3),
          n_rep      = .N),
      by = .(genPar, measure, indicator)][, model := toupper(m)][]
}))

# values quoted in the manuscript text (NA = not quoted)
submitted <- fread(text = "
model,genPar,measure,indicator,submitted
DMC,A,RT,difference,0.78
DMC,tau,RT,difference,0.36
DMC,A,PC,difference,0.57
DMC,b,PC,difference,-0.54
DMC,non_dec,RT,mean,0.83
DMC,b,RT,mean,0.43
DMC,b,PC,mean,0.60
DMC,muc,PC,mean,0.58
SSP,sd_0,RT,difference,0.70
SSP,p,RT,difference,0.27
SSP,b,RT,difference,0.21
SSP,non_dec,RT,difference,0.00
SSP,p,PC,mean,0.59
SSP,b,PC,mean,0.55
SSP,sd_0,PC,mean,-0.43
SSP,non_dec,RT,mean,0.76
SSP,b,RT,mean,0.50
SSP,sd_0,PC,difference,0.72
SSP,b,PC,difference,-0.39
")
num <- merge(num, submitted, by = c("model", "genPar", "measure", "indicator"), all.x = TRUE)
num[, delta := round(median_rec - submitted, 3)]
setorder(num, model, measure, indicator, genPar)
fwrite(num, "output/R1_numbers_table.csv")

rel <- rbindlist(lapply(c("dmc", "ssp"), function(m) {
  r <- norm_rel(load_dt(paste0(m, "_recovery_reliability")))
  r[, .(median_rel = round(median(reliability, na.rm = TRUE), 3),
        q05 = round(quantile(reliability, .05, na.rm = TRUE), 3),
        q95 = round(quantile(reliability, .95, na.rm = TRUE), 3)),
    by = .(SampleSize, nTrials, measure, indicator)][, model := toupper(m)][]
}))
setorder(rel, model, measure, indicator, SampleSize, nTrials)
fwrite(rel, "output/R1_reliability_table.csv")

cat("\n== Quoted validities (median, N = 100 / 100 trials) ==\n")
print(num[!is.na(submitted)], nrows = 100)
cat("\n== Full validity matrix, behavioural indicators ==\n")
print(num[measure %in% c("RT", "PC") & indicator %in% c("difference", "mean"),
          .(model, genPar, measure, indicator, median_rec)], nrows = 100)
cat("\n== Reliability, N = 100, by trials ==\n")
print(rel[SampleSize == "N = 100" & measure %in% c("RT", "PC")], nrows = 100)
