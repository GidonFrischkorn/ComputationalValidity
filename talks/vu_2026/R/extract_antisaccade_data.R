# VU 2026 talk, part 1: numbers behind the antisaccade slides, Experiment 2 of
# Frischkorn & Oberauer (2025, JEP:General, doi 10.1037/xge0001808).
#
# Reads the package data of the AntiSaccade repository and the archived brms
# fits, repeats the data preparation and the two model-based analyses of
# AntiSaccade/docs/Exp2_MethodsResults.qmd (posterior predictives: lines
# 886-907; validity: lines 1000-1061) and writes AGGREGATED tables only: no
# participant-level value leaves this script.
#
# Differences from the published analysis, both deliberate:
#   - posterior draws are subsampled with a fixed seed (the qmd draws without
#     one), 1000 draws for the predictions and for the validity correlations
#     (the qmd uses 100 for the latter);
#   - the validity table also carries the squared correlation.
#
# Needs the archive drive mounted. Run from talks/vu_2026, outside the sandbox:
#   Rscript R/extract_antisaccade_data.R > extract_antisaccade.log 2>&1; echo "EXIT $?" >> extract_antisaccade.log
# Output: data/as_e2_descriptives.csv, as_e2_predictions.csv,
#         as_e2_validity.csv, as_e2_parameters.csv

suppressMessages({library(brms); library(dplyr); library(posterior)})
repo <- "../../../AntiSaccade"
arch <- "/Volumes/GFB BackUp/research-archive/AntiSaccade/docs/modelFits_E2"
stopifnot(dir.exists(repo), dir.exists(arch))
cat("brms", as.character(packageVersion("brms")), "\n")
n_draws <- 1000

# data preparation: Exp2_MethodsResults.qmd, chunk load_data -------------------
load(file.path(repo, "data/Exp2_data.rda"))
data <- Exp2_data |> filter(CTI != 200)
n_total <- length(unique(data$ID))
data$CTI_num <- data$CTI / 1000
data$CTI <- as.factor(data$CTI)
data$FixDur_num <- (data$FixDur - mean(unique(data$FixDur))) / 1000

inhib_blocks <- c("Anti", "Random")
bind_blocks <- c("Pro", "Anti", "Colour")
bottomup_blocks <- c("No", "Pro")
saccade_blocks <- c("Pro", "Anti", "Random", "Central")
code_blocks <- function(d) {
  d$inhibition <- as.numeric(d$Block %in% inhib_blocks)
  d$binding <- as.numeric(d$Block %in% bind_blocks)
  d$bottomup <- as.numeric(d$Block %in% bottomup_blocks)
  d$saccade <- as.numeric(d$Block %in% saccade_blocks)
  d$bindArb <- ifelse(d$binding == 0, 0, ifelse(d$Block == "Colour", -1, 1))
  d
}
data <- code_blocks(data)
Block2Conds <- code_blocks(data.frame(Block = unique(data$Block)))

outlier_data <- data |>
  summarise(meanPC = mean(correct), nTrials = n(), .by = c(ID, Block, CTI)) |>
  mutate(meanPC_logit = logit_scaled(meanPC - (0.5 / nTrials)),
         zPC_logit = (meanPC_logit - mean(meanPC_logit)) / sd(meanPC_logit),
         .by = c(Block, CTI))
outlier_IDs <- unique(outlier_data$ID[which(outlier_data$zPC_logit <= qnorm(p = .01))])
data <- data |> filter(!ID %in% outlier_IDs)
n_sub <- length(unique(data$ID))
cat("participants:", n_total, "in the data,", length(outlier_IDs), "excluded as outliers,",
    n_sub, "analysed\n")
stopifnot(n_sub == 165)   # paper, p. 11: 165 analysed

# descriptives (paper Table 6) ------------------------------------------------
person <- data |> summarise(pC = mean(correct), .by = c(ID, Block, CTI_num))
rel <- data |>
  mutate(half = ifelse(seq_len(n()) %% 2 == 0, "even", "odd"), .by = c(ID, Block, CTI_num)) |>
  summarise(p = mean(correct), .by = c(ID, Block, CTI_num, half)) |>
  tidyr::pivot_wider(names_from = half, values_from = p) |>
  summarise(r_oddeven = cor(odd, even, use = "complete.obs"), .by = c(Block, CTI_num)) |>
  mutate(reliability = 2 * r_oddeven / (1 + r_oddeven))
desc <- person |>
  summarise(n = n(), mean = mean(pC), sd = sd(pC), se = sd(pC) / sqrt(n()),
            q10 = quantile(pC, .10), q25 = quantile(pC, .25), q75 = quantile(pC, .75),
            q90 = quantile(pC, .90), .by = c(Block, CTI_num)) |>
  left_join(rel, by = join_by(Block, CTI_num)) |>
  left_join(Block2Conds, by = join_by(Block)) |>
  mutate(CTI = round(CTI_num * 1000)) |>
  arrange(Block, CTI)
# Table 6, p. 14: M at CTI 50 / 400
table6 <- c(Anti = .63, Central = .61, Colour = .62, No = .94, Pro = .91, Random = .55,
            Anti = .85, Central = .61, Colour = .73, No = .94, Pro = .96, Random = .60)
chk <- desc |> arrange(CTI, Block)
stopifnot(identical(as.character(chk$Block), names(table6)),
          all(abs(chk$mean - table6) < .006))
cat("descriptives match Table 6 (p. 14)\n")
print(as.data.frame(desc |> mutate(across(where(is.numeric), \(x) round(x, 3)))), row.names = FALSE)
write.csv(desc, "data/as_e2_descriptives.csv", row.names = FALSE)

# posterior predictives of the theoretical model (paper Figure 9) -------------
fit_full <- readRDS(file.path(arch, "fit_E2_th_full.rds"))
cat("fit_E2_th_full: draws", ndraws(fit_full), "\n")
newdata <- expand.grid(ID = unique(fit_full$data$ID), nTrials = 1,
                       CTI_num = unique(fit_full$data$CTI_num),
                       FixDur_num = unique(fit_full$data$FixDur_num),
                       Block = Block2Conds$Block) |>
  left_join(Block2Conds, by = join_by(Block))
ids <- withr::with_seed(20261203, sample(ndraws(fit_full), n_draws))
ep <- posterior_epred(fit_full, newdata = newdata, draw_ids = ids)
stopifnot(ncol(ep) == nrow(newdata))
cell <- interaction(newdata$Block, round(newdata$CTI_num * 1000), drop = TRUE)
by_cell <- vapply(levels(cell), function(l) rowMeans(ep[, cell == l, drop = FALSE]), numeric(n_draws))
pred <- data.frame(cell = levels(cell), pred = colMeans(by_cell),
                   pred_lo = apply(by_cell, 2, quantile, .025),
                   pred_hi = apply(by_cell, 2, quantile, .975)) |>
  tidyr::separate(cell, c("Block", "CTI"), sep = "\\.", convert = TRUE) |>
  left_join(desc |> select(Block, CTI, observed = mean), by = join_by(Block, CTI))
cat("\nposterior predictive means vs observed, largest absolute gap:",
    round(max(abs(pred$pred - pred$observed)), 3), "\n")
print(pred |> mutate(across(where(is.numeric), \(x) round(x, 3))), row.names = FALSE)
write.csv(pred, "data/as_e2_predictions.csv", row.names = FALSE)

# parameters of the full model (paper Table 7) --------------------------------
fx <- as.data.frame(fixef(fit_full)); fx$parameter <- sub("_Intercept", "", rownames(fx))
ir <- fx$parameter == "InhibReac"
fx[ir, c("Estimate", "Q2.5", "Q97.5")] <- exp(fx[ir, c("Estimate", "Q2.5", "Q97.5")])
sdx <- as.data.frame(VarCorr(fit_full)$ID$sd); sdx$parameter <- sub("_Intercept", "", rownames(sdx))
pars <- merge(fx[c("parameter", "Estimate", "Q2.5", "Q97.5")],
              setNames(sdx[c("parameter", "Estimate", "Q2.5", "Q97.5")],
                       c("parameter", "sd", "sd_lo", "sd_hi")))
names(pars)[2:4] <- c("mean", "mean_lo", "mean_hi")
print(pars |> mutate(across(where(is.numeric), \(x) round(x, 2))), row.names = FALSE)
# Table 7, p. 17: posterior M
table7 <- c(PercSpeed = .59, capture = 2.19, saccReq = -.17, InhibPro = .34,
            InhibReac = 5.00, bindingAct = 2.76, arbBind = 1.58, goalMain = .10)
stopifnot(all(abs(pars$mean[match(names(table7), pars$parameter)] - table7) < .006))
cat("population means match Table 7 (p. 17)\n")
write.csv(pars, "data/as_e2_parameters.csv", row.names = FALSE)
rm(fit_full, ep); invisible(gc())

# validity: process x observed accuracy (paper Figure 10) ---------------------
fit_final <- readRDS(file.path(arch, "fit_E2_th_final.rds"))
cat("\nfit_E2_th_final: draws", ndraws(fit_final), "\n")
re <- as_draws_matrix(fit_final, variable = "^r_ID__", regex = TRUE)
ids <- withr::with_seed(20261204, sample(nrow(re), n_draws))
re <- re[ids, ]
vn <- colnames(re)
proc <- sub("^r_ID__([A-Za-z]+)\\[.*$", "\\1", vn)
pid <- sub("^r_ID__[A-Za-z]+\\[(.*),Intercept\\]$", "\\1", vn)
cat("random effects in the final model:", paste(unique(proc), collapse = ", "), "\n")
wide <- person |> mutate(cell = paste(Block, round(CTI_num * 1000), sep = ".")) |>
  select(ID, cell, pC) |> tidyr::pivot_wider(names_from = cell, values_from = pC)
stopifnot(setequal(as.character(wide$ID), unique(pid)))
labels <- c(PercSpeed = "perceptual speed", capture = "bottom-up guidance",
            saccReq = "saccade", InhibReac = "inhibition (reactive)",
            bindingAct = "binding strength", arbBind = "delta B")
involved <- list(PercSpeed = unique(as.character(data$Block)), capture = bottomup_blocks,
                 saccReq = saccade_blocks, InhibReac = inhib_blocks,
                 bindingAct = bind_blocks, arbBind = bind_blocks)
validity <- do.call(rbind, lapply(names(labels), function(p) {
  m <- re[, proc == p, drop = FALSE]
  m <- m[, match(as.character(wide$ID), pid[proc == p])]           # draws x people
  r <- cor(t(unclass(m)), as.matrix(wide[-1]), use = "pairwise.complete.obs")  # draws x cells
  data.frame(process = p, label = labels[[p]], cell = colnames(r),
             r = colMeans(r), r_lo = apply(r, 2, quantile, .025),
             r_hi = apply(r, 2, quantile, .975), r2_of_mean = colMeans(r)^2,
             row.names = NULL)
})) |>
  tidyr::separate(cell, c("Block", "CTI"), sep = "\\.", convert = TRUE)
validity$in_model <- mapply(function(p, b) b %in% involved[[p]], validity$process, validity$Block)
write.csv(validity, "data/as_e2_validity.csv", row.names = FALSE)
anti <- validity[validity$Block == "Anti", ]
cat("\nantisaccade block: correlation of each process with observed accuracy\n")
print(anti |> mutate(across(where(is.numeric), \(x) round(x, 3))), row.names = FALSE)
# p. 15, antisaccade at CTI 50: inhibition "about 10%", binding "approximately
# 30%", perceptual speed "approx. 25%" of the variance
a50 <- anti[anti$CTI == 50, ]; s <- setNames(a50$r2_of_mean, a50$process)
cat("\nshares at CTI 50 (squared mean correlation): inhibition", round(s[["InhibReac"]], 3),
    " binding", round(s[["bindingAct"]], 3), " perceptual speed", round(s[["PercSpeed"]], 3), "\n")
stopifnot(abs(s[["InhibReac"]] - .10) < .05, abs(s[["bindingAct"]] - .30) < .07,
          abs(s[["PercSpeed"]] - .25) < .07)
cat("shares agree with p. 15 within the stated tolerance\n")
cat("\nwritten: data/as_e2_*.csv\n")
