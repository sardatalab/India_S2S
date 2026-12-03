### Stage 1, resume: instead of rerunning 03_stage1_simulation.R, read the Stage 1
### simulations saved by an earlier run of the same exercise (resume_from in RUN_S2S.R).
### Used when a run stopped after Stage 1 had saved data/Simulations<yy>_match_<nsim1>.csv.
###
###   <earlier run>/data/Simulations<yy>_match_<nsim1>.csv  ─► simcons_match (the nsim1 simulations)
###   <earlier run>/tables/Simulations<yy>_R2_<nsim1>.csv    ─► r2 (Figure 7)
###   ─► 04_stage1_ensemble.R onwards, as in an uninterrupted run
###
### What is the same as an uninterrupted run: the matching-based ensemble (04) and everything
### after it (Stage 2 sets its own seed). What is not available: the prediction-based ("pred")
### simulations and the Lasso coefficients (Table 1), if the earlier run stopped before saving them.

prev <- file.path(output_path, exercise, resume_from)
f_match <- file.path(prev, "data", paste0("Simulations", yy, "_match_", nsim1, ".csv"))
if (!file.exists(f_match)) stop("resume_from: not found: ", f_match)
message("Stage 1 resumed from ", prev)

# Helper functions defined in 03 and used later (07, 08)
compute_r_squared <- function(actual, predicted) {
  ss_total <- sum((actual - mean(actual))^2)
  ss_residual <- sum((actual - predicted)^2)
  1 - (ss_residual / ss_total)
}
geometric_mean <- function(x, na.rm = TRUE) {
  if (na.rm) x <- x[!is.na(x)]
  if (any(x <= 0)) stop("All values must be positive to compute the geometric mean.")
  exp(mean(log(x)))
}
sim <- nsim1

# Matching-based simulations (drop the three ensemble columns 03 added before saving)
simcons_match <- data.table::fread(f_match, colClasses = list(character = "hhid"))
simcons_match <- as.data.frame(simcons_match)
simcons_match <- simcons_match[, !names(simcons_match) %in%
  c("mpce_sp_def_ind_mean", "mpce_sp_def_ind_median", "mpce_sp_def_ind_geom")]
n_sims <- sum(grepl("^mpce_sp_def_ind_[0-9]+$", names(simcons_match)))
if (n_sims != nsim1) stop("resume_from: ", n_sims, " simulations in the file, nsim1 = ", nsim1)
# same household order and type as in 03 (data.rec)
simcons_match <- simcons_match[match(data.rec$hhid, simcons_match$hhid), ]
if (anyNA(simcons_match$hhid)) stop("resume_from: households of the saved file differ from data.rec")

# Prediction-based simulations: use them if the earlier run saved them, otherwise the matching
# ones (only the "pred" output of 04, which nothing downstream uses, is then not a real pred ensemble)
f_pred <- file.path(prev, "data", paste0("Simulations", yy, "_pred_", nsim1, ".csv"))
if (file.exists(f_pred)) {
  simcons_pred <- as.data.frame(data.table::fread(f_pred, colClasses = list(character = "hhid")))
  simcons_pred <- simcons_pred[, !names(simcons_pred) %in%
    c("mpce_sp_def_ind_mean", "mpce_sp_def_ind_median", "mpce_sp_def_ind_geom")]
  simcons_pred <- simcons_pred[match(data.rec$hhid, simcons_pred$hhid), ]
} else {
  message("resume_from: no pred simulations saved; the pred ensemble (Imputed_PLFS_", yy,
          "_pred.dta) is a copy of the match ensemble")
  simcons_pred <- simcons_match
}

# R2 and model used (tables of the earlier run), copied to this run
for (f in c("_R2_", "_model_used_", "_coefficients_")) {
  src <- file.path(prev, "tables", paste0("Simulations", yy, f, nsim1, ".csv"))
  if (file.exists(src)) file.copy(src, file.path(run_path, "tables"), overwrite = TRUE)
}
r2 <- read.csv(file.path(prev, "tables", paste0("Simulations", yy, "_R2_", nsim1, ".csv")))$x
f_coef <- file.path(prev, "tables", paste0("Simulations", yy, "_coefficients_", nsim1, ".csv"))
coefs <- if (file.exists(f_coef)) {
  cf <- read.csv(f_coef, row.names = 1, check.names = FALSE)
  cf[, setdiff(names(cf), "coef"), drop = FALSE]      # 03 adds a "coef" column (row mean) before saving
} else NULL
if (is.null(coefs)) message("resume_from: no Lasso coefficients saved; Table 1 is skipped")

cat(paste("resumed:    Stage 1 simulations read from", prev), file = run_log,
    sep = "\n", append = TRUE)
