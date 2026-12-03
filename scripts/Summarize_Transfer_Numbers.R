# Transfer of a cross-task parameter correlation to the indicator correlation,
# from the package datasets in data/: N = 200 and 100 trials per condition,
# simulations in which a single parameter is correlated across tasks.
# For each model x correlated parameter x indicator: the median realised
# parameter correlation, the median observed and reliability-corrected
# indicator correlation, and the product of the parameter correlation with the
# squared validity of the indicator for that parameter (validity = median over
# replications at N = 100 / 100 trials, as in the heatmap figures).
# Run from the project root after Summarize_Validity_Numbers.R.
# Output: output/R1_transfer_table.csv
suppressPackageStartupMessages(library(data.table))

load_dt <- function(name) { load(file.path("data", paste0(name, ".rda"))); data.table(get(name)) }

num <- fread("output/R1_numbers_table.csv")[, .(model, genPar, measure, indicator, validity = median_rec)]

single <- list(dmc = c("muc", "A", "tau"), ssp = c("p", "sd_0"))

tr <- rbindlist(lapply(names(single), function(m) {
  d <- load_dt(paste0(m, "_correlation_recCorrs"))
  n_all <- nrow(d)
  d <- d[SampleSize == "N = 200" & nTrials == "100" & as.character(correlated_par) %in% single[[m]]]
  cat(toupper(m), ": kept", nrow(d), "of", n_all, "rows (N = 200, 100 trials, one correlated parameter)\n")
  d[, correlated_par := as.character(correlated_par)]
  d[, measure := as.character(measure)][, indicator := as.character(indicator)]
  # realised and nominal correlation of the one parameter that is correlated
  for (p in single[[m]]) {
    d[correlated_par == p, rho := get(paste0("emp_corr.", p))]
    d[correlated_par == p, rho_nominal := get(paste0("true_corr.", p))]
  }
  d[, model := toupper(m)]
  d[, .(model, correlated_par, measure, indicator, nRep, rho, rho_nominal, correlation, correlation_corrected)]
}))

tr <- merge(tr, num, by.x = c("model", "correlated_par", "measure", "indicator"),
            by.y = c("model", "genPar", "measure", "indicator"), all.x = TRUE)

summarise_transfer <- function(d) {
  d[, .(n_rep         = .N,
        rho           = round(median(rho, na.rm = TRUE), 3),
        observed      = round(median(correlation, na.rm = TRUE), 3),
        corrected     = round(median(correlation_corrected, na.rm = TRUE), 3),
        validity      = round(validity[1], 3),
        product       = round(median(rho, na.rm = TRUE) * validity[1]^2, 3),
        # slope of a regression through the origin; the rule predicts validity^2
        slope_origin  = round(sum(correlation * rho, na.rm = TRUE) / sum(rho^2, na.rm = TRUE), 3),
        validity_sq   = round(validity[1]^2, 3)),
    by = .(model, correlated_par, measure, indicator)]
}

# all replications, whatever the nominal correlation
all_rho <- summarise_transfer(tr)[, band := "all"]
# replications with a realised parameter correlation between .50 and .70
mid_rho <- summarise_transfer(tr[rho >= .50 & rho <= .70])[, band := ".50-.70"]

out <- rbind(all_rho, mid_rho)
out[, miss := round(observed - product, 3)]
setorder(out, band, model, correlated_par, measure, indicator)
fwrite(out, "output/R1_transfer_table.csv")

cat("\n== Nominal parameter correlations in the design ==\n")
print(tr[, .(n = .N, rho_realised = round(median(rho, na.rm = TRUE), 3)),
         by = .(model, correlated_par, rho_nominal = round(rho_nominal, 2))][order(model, correlated_par, rho_nominal)], nrows = 200)
cat("\n== Transfer, behavioural indicators, all replications ==\n")
print(out[band == "all" & measure %in% c("RT", "PC") & indicator %in% c("difference", "mean")], nrows = 100)
cat("\n== Transfer, behavioural indicators, realised rho in [.50, .70] ==\n")
print(out[band == ".50-.70" & measure %in% c("RT", "PC") & indicator %in% c("difference", "mean")], nrows = 100)
