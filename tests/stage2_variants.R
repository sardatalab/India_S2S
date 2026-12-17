### =============================================================================
### Stage 2 diagnostic tests (T3, T4 and variants): CY2023 forward
### Reuses the Stage 1 of a finished run (no new Stage 1) and re-runs only Stage 2, under
### several matching variants, with few simulations. Each variant run gets its own folder,
### output/cy2023_forward/<date_time>_1000x<nsim>_<variant><part>, with its run_log.
###
###   part a: the ANCHOR YEAR as a test. The PLFS 2023 is split at random into two halves:
###           one half is the Stage 2 donor, the other half is imputed. The truth is known:
###           the Stage 1 consumption of the imputed half. A good Stage 2 reproduces it.
###   part b: 2024 and 2025, as in the baseline but with the variant (full donor).
###
###   V0  baseline matching: ymatch, hh_size, hhb_year; Euclidean; ratio x own abbreviated (part a only)
###   S1  standardized (scaled Euclidean) distance, same variables (scale only)
###   S2  S1 + log abbreviated consumption among the matching variables
###   S3  as S2, but the donor's imputed consumption is transferred (level), not the ratio
###   S5  rank matching (Code/07_stage2_btn.R): percentile of abbreviated consumption + size + age, median
###   S5o rank only, one representative simulation (08, use_stat = "representative")
###
###   -> checks/tests/stage2_variants_summary.csv (one row per variant x year x line):
###      mean of the single-simulation rates, rate of the per-household median, Gini, and the
###      benchmark: the truth (part a) or the PLFS-only endogenous-line rate (part b, from the baseline)
###
### HOW TO RUN: a fresh R session (Session > Restart R), then source this file. ~9 h.
### The parts a (~2 h) run first. If it is stopped, the variants already finished are kept.
### Diagnostic only: the baseline code path is unchanged when these options are not set.
### =============================================================================

#--- Settings of the exercise (sections 1-3 of RUN_S2S.R, nothing is run)
src <- readLines("C:/Users/wb587758/WBG_DEV/Github/India_S2S/RUN_S2S.R")
src <- sub('^exercise <- .*', 'exercise <- "cy2023_forward"', src)
eval(parse(text = src[1:(grep("^find_repo", src) - 1)]))          # (this clears the workspace, so the test settings come after)

#--- Inputs: the local mirror when it exists (tests/offline_mirror.R, "pull"), so the run survives P: dropping
.local_root <- "C:/Users/wb587758/S2S_local/IND"
if (dir.exists(file.path(.local_root, "harmonized"))) {
  s2s_root <- .local_root
  message("Reading inputs from the local mirror: ", s2s_root, " (push the runs to P: later with tests/offline_mirror.R)")
}

#--- Test settings
repo      <- "C:/Users/wb587758/WBG_DEV/Github/India_S2S"
stage1_run <- file.path(s2s_root, "output/cy2023_forward/2026-12-04_1506_1000x100")
review    <- "C:/Users/wb587758/OneDrive - WBG/IND/S2S/checks/tests"
nsim_test <- 20
output_root <- "C:/Users/wb587758/S2S_runs"        # test runs are written to the laptop (P: write errors); inputs still read from P:
run_only  <- c("S10a")   # 12-17: V10 on the CY2023 hold-out (then "S10b" for the forward, only if V10 passes the hold-outs)
# V0a ran on 12-07 (batch 2). V1a-V3a used Mahalanobis and failed in small donation cells
# (singular covariance); they are replaced by the S variants: Euclidean on standardized variables.
variants  <- list(
  V0a = list(part = "a", dist = "Euclidean", extra = character(0),            transfer = "ratio"),
  S1a = list(part = "a", dist = "Scaled",    extra = character(0),            transfer = "ratio"),
  S2a = list(part = "a", dist = "Scaled",    extra = "log_consumption_pc_adj", transfer = "ratio"),
  S3a = list(part = "a", dist = "Scaled",    extra = "log_consumption_pc_adj", transfer = "level"),
  S1b = list(part = "b", dist = "Scaled",    extra = character(0),            transfer = "ratio"),
  S2b = list(part = "b", dist = "Scaled",    extra = "log_consumption_pc_adj", transfer = "ratio"),
  S3b = list(part = "b", dist = "Scaled",    extra = "log_consumption_pc_adj", transfer = "level"),
  S4b  = list(part = "b", dist = "Mahalanobis", extra = character(0), transfer = "ratio", method = "btn", match = "level"),   # Bhutan method forward
  S5a  = list(part = "a", dist = "Mahalanobis", extra = character(0), transfer = "ratio", method = "btn", match = "rank"),
  S5b  = list(part = "b", dist = "Mahalanobis", extra = character(0), transfer = "ratio", method = "btn", match = "rank"),
  S5oa = list(part = "a", dist = "Mahalanobis", extra = character(0), transfer = "ratio", method = "btn", match = "rank", vars = "only", stat = "representative"),
  S5ob = list(part = "b", dist = "Mahalanobis", extra = character(0), transfer = "ratio", method = "btn", match = "rank", vars = "only", stat = "representative"),
  # V9 (12-16): tight rank match + household size, head's age and predicted-ratio rank; one representative simulation
  S8ba = list(part = "a", dist = "Euclidean", extra = character(0), transfer = "ratio", method = "btn", match = "rank", vars = "band", bandw = 3, stat = "representative"),
  # V10 (12-17): V9 within household-size groups 1-2, 3-4, 5-6, 7-8, 9+ (criteria in tests/stage2_two_anchors.R)
  S10a = list(part = "a", dist = "Euclidean", extra = character(0), transfer = "ratio", method = "btn", match = "rank", vars = "band", bandw = 3, class = "size_fine", stat = "representative"),
  S10b = list(part = "b", dist = "Euclidean", extra = character(0), transfer = "ratio", method = "btn", match = "rank", vars = "band", bandw = 3, class = "size_fine", stat = "representative"),
  S8bb = list(part = "b", dist = "Euclidean", extra = character(0), transfer = "ratio", method = "btn", match = "rank", vars = "band", bandw = 3, stat = "representative")
)
path <- repo
code <- function(f) source(file.path(path, "Code", f), chdir = TRUE, encoding = "UTF-8")
run_prep <- FALSE; run_s2s <- TRUE
X.mtc2_base <- X.mtc2
dir.create(review, recursive = TRUE, showWarnings = FALSE)
summary_file <- file.path(review, "stage2_variants_summary_v2.csv")   # v2 (12-11): + the ensemble used by 08

# PLFS-only (endogenous lines) benchmark of the baseline, for part b
only_plfs <- read.csv(file.path(stage1_run, "tables", "Poverty_trends_only_PLFS.csv"))

ppp <- function(w) w * (12/365) / cpi21 / icp21
lines_pov <- c(lic = lic, lmic = lmic, umic = umic)
rates <- function(w, wt) { k <- !is.na(w) & !is.na(wt)
  sapply(lines_pov, function(l) 100 * sum(wt[k] * (ppp(w[k]) < l)) / sum(wt[k])) }

if (exists("run_only")) variants <- variants[names(variants) %in% run_only]
for (v in names(variants)) {
  o <- variants[[v]]
  #--- settings of this variant
  run_label <- v
  test_note <- paste0("part ", o$part, "; dist ", o$dist, "; match ", paste(c(X.mtc2_base, o$extra), collapse = ","),
                      "; transfer ", o$transfer, "; Stage 1 from ", basename(stage1_run))
  nsim1 <- 1000; nsim2 <- nsim_test
  btn <- identical(o$method, "btn")
  s2_btn_match <- if (is.null(o$match)) "level" else o$match
  s2_btn_vars  <- if (is.null(o$vars)) "full" else o$vars
  s2_btn_class <- if (is.null(o$class)) "state_urban" else o$class
  s2_btn_bandw <- if (is.null(o$bandw)) 3 else o$bandw
  use_stat     <- if (is.null(o$stat)) "median" else o$stat
  if (btn) test_note <- paste0("part ", o$part, "; 07_stage2_btn.R, match on ", s2_btn_match, ", vars ", s2_btn_vars,
                               ", classes ", s2_btn_class, "; ensemble ", use_stat, "; Stage 1 from ", basename(stage1_run))
  s2_dist <- o$dist; s2_transfer <- o$transfer; X.mtc2 <- c(X.mtc2_base, o$extra)
  if (o$part == "a") { stage2_years <- anchor_year } else { stage2_years <- 2024:2025 }
  train_year <- stage2_years[1]
  if (exists("s2_receiver_keep")) rm(s2_receiver_keep)

  #--- run folder, logs, packages (01), and the Stage 1 of the baseline
  code("01_setup.R")
  file.copy(file.path(stage1_run, "data", paste0("Imputed_PLFS_", yy, "_match.dta")), file.path(run_path, "data"))
  compute_r_squared <- function(actual, predicted) {          # as in 03_stage1_simulation.R
    1 - sum((actual - predicted)^2) / sum((actual - mean(actual))^2)
  }

  #--- Stage 2
  code("06_stage2_clean.R")
  if (o$part == "a") {                                           # random halves: donors / imputed
    # split within each donation cell (income group x state x household type x sector), so that every
    # cell keeps donors; a cell with one household stays on the donor side
    set.seed(seed)
    cell <- interaction(plfs.don$flag6_income, plfs.don$state, plfs.don$hh_type, plfs.don$urban, drop = TRUE)
    rec_ids <- unlist(lapply(split(plfs.don$hhid, cell), function(h) h[sample.int(length(h), floor(length(h) / 2))]))
    s2_receiver_keep <- rec_ids
    don_ids <- setdiff(plfs.don$hhid, rec_ids)
    truth <- plfs.don[plfs.don$hhid %in% s2_receiver_keep, c("hhid", "mpce_sp_def_ind", "consumption_pc_adj", "pop_wgt")]
    plfs.don <- plfs.don[plfs.don$hhid %in% don_ids, ]
  }
  ok <- tryCatch({ code(if (btn) "07_stage2_btn.R" else "07_stage2_simulation.R"); code("08_stage2_ensemble.R"); TRUE },
                 error = function(e) {
                   msg <- paste0("Variant ", v, " FAILED: ", conditionMessage(e), " | in: ",
                                 paste(deparse(conditionCall(e)), collapse = " "))
                   message(msg); cat(msg, file = run_log, sep = "\n", append = TRUE); FALSE })

  #--- summary of this variant (an error here, e.g. a drive error, does not stop the batch)
  if (ok) try({
    for (y in stage2_years) {
      s <- readRDS(file.path(run_path, "data", paste0("Simulations_model_", use_mod, "_", y, ".rds")))
      if (o$part == "a") {
        d <- truth; names(d)[2] <- "truth"
      } else {
        d <- haven::read_dta(file.path(harmonized_path, sprintf(plfs_s2_file, y)))
        d <- data.frame(hhid = d$hhid, consumption_pc_adj = d$consumption_pc_adj, pop_wgt = d$weight * d$hh_size)
      }
      d$hhid <- as.character(d$hhid); s$hhid <- as.character(s$hhid)
      s <- s[match(d$hhid, s$hhid), ]
      M <- as.matrix(s[, 2:(nsim2 + 1)])
      keep <- rowSums(!is.na(M)) > 0 & !is.na(d$pop_wgt)
      d <- d[keep, ]; M <- M[keep, , drop = FALSE]
      med <- apply(M, 1, median, na.rm = TRUE)
      per_sim <- sapply(seq_len(ncol(M)), function(j) rates(M[, j], d$pop_wgt))
      gini_sim <- mean(sapply(seq_len(ncol(M)), function(j) { k <- !is.na(M[, j]); dineq::gini.wtd(M[k, j], d$pop_wgt[k]) }))
      ratio_med <- med / d$consumption_pc_adj
      wq <- function(x, w, p) { k <- !is.na(x); x <- x[k]; w <- w[k]; o2 <- order(x); cw <- cumsum(w[o2]) / sum(w)
                                x[o2][sapply(p, function(q) which(cw >= q)[1])] }
      iqr <- diff(wq(ratio_med, d$pop_wgt, c(.25, .75)))
      row <- data.frame(variant = v, part = o$part, dist = o$dist, extra = paste(o$extra, collapse = ","),
        transfer = o$transfer, year = y, line = names(lines_pov),
        mean_single_sim = rowMeans(per_sim), median_vector = rates(med, d$pop_wgt),
        gini_single_sim = 100 * gini_sim, gini_median = 100 * dineq::gini.wtd(med, d$pop_wgt),
        ratio_iqr_median = iqr)
      #ensemble actually used by 08 (use_stat): its household vector, as written by 08
      e <- haven::read_dta(file.path(run_path, "data", paste0("IND_", y, "_PLFS_imputed_ratio_", nsim2, "_", use_stat, ".dta")))
      ev <- as.numeric(e$mpce_sp_def_ind)[match(d$hhid, as.character(e$hhid))]
      row$ensemble <- use_stat; row$ensemble_vector <- rates(ev, d$pop_wgt)
      row$gini_ensemble <- { k <- !is.na(ev); 100 * dineq::gini.wtd(ev[k], d$pop_wgt[k]) }
      if (o$part == "a") {
        row$benchmark <- rates(d$truth, d$pop_wgt); row$benchmark_is <- "truth (Stage 1, held-out half)"
        row$gini_benchmark <- 100 * dineq::gini.wtd(d$truth, d$pop_wgt)
        row$corr_log_median_truth <- cor(log(med), log(d$truth), use = "complete.obs")
        row$ratio_iqr_benchmark <- diff(wq(d$truth / d$consumption_pc_adj, d$pop_wgt, c(.25, .75)))
      } else {
        row$benchmark <- sapply(names(lines_pov), function(l)
          only_plfs$endogenous[only_plfs$year == y & only_plfs$line == paste0("pov_", l)])
        row$benchmark_is <- "PLFS-only, endogenous lines (baseline)"
        row$gini_benchmark <- NA; row$corr_log_median_truth <- NA; row$ratio_iqr_benchmark <- NA
      }
      write.table(row, summary_file, sep = ",", row.names = FALSE,
                  col.names = !file.exists(summary_file), append = file.exists(summary_file))
      print(row[, c("variant", "year", "line", "mean_single_sim", "median_vector", "ensemble_vector", "benchmark")])
    }
  })
  try(cat(paste("finished:   ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), if (ok) "" else "(FAILED)"),
      file = run_log, sep = "\n", append = TRUE))
  while (sink.number() > 0) sink(); try(close(console_log), silent = TRUE)
  try(file.copy(file.path(run_path, c("tables", "logs", "run_log.txt")), {
    dd <- file.path(review, basename(run_path)); dir.create(dd, showWarnings = FALSE); dd }, recursive = TRUE))
  rm(list = intersect(ls(), c("plfs.don", "truth", "s2_receiver_keep", "pov_results")))
}
message("Stage 2 tests done: ", summary_file)
