### =============================================================================
### T5: does Stage 2 reproduce a REAL change over time? (FY2022 anchor -> PLFS 2023-24)
### Two HCES rounds a year apart exist (2022-23, 2023-24). Stage 2 is run from the FY2022
### anchor (Stage 1 of the reference run, no new Stage 1) forward to PLFS 2023-24, and
### compared with what the 2023-24 survey round says:
###   - Stage 1 FY2023: PLFS 2023-24 with consumption imputed from HCES 2023-24 (the like-for-like truth)
###   - HCES 2023-24 itself
###   - PLFS-only: endogenous lines fixed on PLFS 2022-23 to match HCES 2022-23, applied to 2023-24
###
###   part a: PLFS 2022-23, half imputed from the other half (Stage 2's own level error in 2022)
###   part f: PLFS 2023-24, imputed from the full PLFS 2022-23 donor
###   V0: published matching; S2: scaled Euclidean + log abbreviated consumption (see stage2_variants.R)
###   The change 2022 -> 2023 like for like = part f minus part a, against the truth's change.
###
###   -> checks/tests/stage2_fy_validation_summary.csv
### HOW TO RUN: first prep/00_master.do with exercise fy2022_t5 (Stata, minutes: builds the PLFS 2023-24
### file in 2022-23 prices); then a fresh R session and Source this file. ~4-5 h, written to the laptop.
### Diagnostic only: the baseline code path is unchanged when these options are not set.
### =============================================================================

#--- Settings of the exercise (sections 1-3 of RUN_S2S.R, nothing is run)
src <- readLines("C:/Users/wb587758/WBG_DEV/Github/India_S2S/RUN_S2S.R")
src <- sub('^exercise <- .*', 'exercise <- "fy2022_backcast"', src)
eval(parse(text = src[1:(grep("^find_repo", src) - 1)]))          # (this clears the workspace, so the test settings come after)

#--- Test settings
repo      <- "C:/Users/wb587758/WBG_DEV/Github/India_S2S"
stage1_run <- "P:/SARMD/SARDATABANK/S2S/IND/output/fy2022_backcast/2026-11-25_1555_1000x100"   # reference (bb198da)
fy23_run   <- "P:/SARMD/SARDATABANK/S2S/IND/output/fy2023/2026-11-29_1441_100x0"               # Stage 1 FY2023 (100 sims)
review    <- "C:/Users/wb587758/OneDrive - WBG/IND/S2S/checks/tests"
nsim_test <- 20
output_root <- "C:/Users/wb587758/S2S_runs"        # runs are written to the laptop; inputs read from P:
run_only  <- c("T5_V0a", "T5_S2a", "T5_V0f", "T5_S2f")
variants  <- list(
  T5_V0a = list(part = "a", dist = "Euclidean", extra = character(0),            transfer = "ratio"),
  T5_S2a = list(part = "a", dist = "Scaled",    extra = "log_consumption_pc_adj", transfer = "ratio"),
  T5_V0f = list(part = "f", dist = "Euclidean", extra = character(0),            transfer = "ratio"),
  T5_S2f = list(part = "f", dist = "Scaled",    extra = "log_consumption_pc_adj", transfer = "ratio")
)
path <- repo
code <- function(f) source(file.path(path, "Code", f), chdir = TRUE, encoding = "UTF-8")
run_prep <- FALSE; run_s2s <- TRUE
X.mtc2_base <- X.mtc2
dir.create(review, recursive = TRUE, showWarnings = FALSE)
summary_file <- file.path(review, "stage2_fy_validation_summary.csv")

# The PLFS 2023-24 Stage 2 file in 2022-23 prices (FY2022 folder, built with the FY2022 anchor CPI
# and spatial deflators)
# built by prep/00_master.do with exercise fy2022_t5 (in harmonized\FY2022_T5). The inputs of
# these runs are copied once to a local folder: the 2022-23 files of FY2022 plus this file.
src23 <- file.path(s2s_root, "harmonized", "FY2022_T5", sprintf(plfs_s2_file, 2023))
if (!file.exists(src23)) stop("Not found: ", src23, " (run prep/00_master.do with exercise fy2022_t5 first)")
t5_harm <- file.path(output_root, "harmonized_T5")
dir.create(t5_harm, recursive = TRUE, showWarnings = FALSE)
for (f in c(file.path(s2s_root, "harmonized", harmonized_folder, c(sprintf(plfs_s2_file, 2022), hces_file)), src23))
  if (!file.exists(file.path(t5_harm, basename(f)))) file.copy(f, t5_harm)
f23 <- file.path(t5_harm, sprintf(plfs_s2_file, 2023))
f22 <- file.path(t5_harm, sprintf(plfs_s2_file, 2022))
p22 <- haven::read_dta(f22); p23 <- haven::read_dta(f23)
w22 <- p22$weight * p22$hh_size; w23 <- p23$weight * p23$hh_size
message("PLFS 2023-24 file: ", nrow(p23), " households; mean abbreviated consumption 2023/2022 = ",
        round(weighted.mean(p23$consumption_pc_adj, w23, na.rm = TRUE) /
              weighted.mean(p22$consumption_pc_adj, w22, na.rm = TRUE), 4))
miss <- setdiff(names(p22), names(p23))
if (length(miss)) message("Variables in the 2022 file but not in 2023: ", paste(miss, collapse = ", "))

# Benchmarks for 2023-24
t22 <- read.csv(file.path(stage1_run, "tables", "table 2 poverty.csv"))
t23 <- read.csv(file.path(fy23_run, "tables", "table 2 poverty.csv"))
g23 <- read.csv(file.path(fy23_run, "tables", "table 2 gini.csv"))
bench_s1_23   <- 100 * unlist(t23[t23$survey == "PLFS", c("povlic", "povlmic", "povumic")])
bench_hces_23 <- 100 * unlist(t23[t23$survey == "HCES", c("povlic", "povlmic", "povumic")])
hces22        <- unlist(t22[t22$survey == "HCES", c("povlic", "povlmic", "povumic")])
# PLFS-only: lines on PLFS 2022-23 abbreviated consumption that reproduce the HCES 2022-23 rates
wq <- function(x, w, p) { k <- !is.na(x) & !is.na(w); x <- x[k]; w <- w[k]; o2 <- order(x); cw <- cumsum(w[o2]) / sum(w)
                          x[o2][sapply(p, function(q) which(cw >= q)[1])] }
endo <- wq(p22$consumption_pc_adj, w22, hces22)
k23 <- !is.na(p23$consumption_pc_adj) & !is.na(w23)
bench_only_23 <- sapply(endo, function(z) 100 * sum(w23[k23] * (p23$consumption_pc_adj[k23] < z)) / sum(w23[k23]))
message("Benchmarks 2023-24 ($3.00/$4.20/$8.30): Stage 1 FY2023 ", paste(round(bench_s1_23, 2), collapse = "/"),
        "; HCES ", paste(round(bench_hces_23, 2), collapse = "/"), "; PLFS-only ", paste(round(bench_only_23, 2), collapse = "/"))
rm(p22, p23)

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
  s2_dist <- o$dist; s2_transfer <- o$transfer; X.mtc2 <- c(X.mtc2_base, o$extra)
  if (o$part == "a") { stage2_years <- anchor_year } else { stage2_years <- 2023 }
  train_year <- stage2_years[1]
  if (exists("s2_receiver_keep")) rm(s2_receiver_keep)

  #--- run folder, logs, packages (01), and the Stage 1 of the baseline
  code("01_setup.R")
  harmonized_path <- t5_harm                                     # the local copies (see above)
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
  ok <- tryCatch({ code("07_stage2_simulation.R"); code("08_stage2_ensemble.R"); TRUE },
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
      if (o$part == "a") {
        row$benchmark <- rates(d$truth, d$pop_wgt); row$benchmark_is <- "truth (Stage 1, held-out half)"
        row$gini_benchmark <- 100 * dineq::gini.wtd(d$truth, d$pop_wgt)
        row$corr_log_median_truth <- cor(log(med), log(d$truth), use = "complete.obs")
        row$ratio_iqr_benchmark <- diff(wq(d$truth / d$consumption_pc_adj, d$pop_wgt, c(.25, .75)))
      } else {
        row$benchmark <- bench_s1_23; row$benchmark_is <- "Stage 1 FY2023 (PLFS 2023-24 imputed from HCES 2023-24)"
        row$gini_benchmark <- 100 * g23$gini[g23$survey == "PLFS"]; row$corr_log_median_truth <- NA
        row$ratio_iqr_benchmark <- NA
      }
      row$hces_2023 <- bench_hces_23; row$plfs_only_2023 <- bench_only_23
      write.table(row, summary_file, sep = ",", row.names = FALSE,
                  col.names = !file.exists(summary_file), append = file.exists(summary_file))
      print(row[, c("variant", "year", "line", "mean_single_sim", "median_vector", "benchmark")])
    }
  })
  try(cat(paste("finished:   ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), if (ok) "" else "(FAILED)"),
      file = run_log, sep = "\n", append = TRUE))
  while (sink.number() > 0) sink(); try(close(console_log), silent = TRUE)
  try(file.copy(file.path(run_path, c("tables", "logs", "run_log.txt")), {
    dd <- file.path(review, basename(run_path)); dir.create(dd, showWarnings = FALSE); dd }, recursive = TRUE))
  rm(list = intersect(ls(), c("plfs.don", "truth", "s2_receiver_keep", "pov_results")))
}
message("T5 done: ", summary_file)
