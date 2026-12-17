### =============================================================================
### T8: backcast from the HCES 2023-24 anchor, without HCES 2022-23
### Stage 2 runs from the FY2023 Stage 1 (no new Stage 1) to PLFS 2017-18 ... 2022-23, with
###   V0  published matching (ymatch, hh_size, hhb_year; Euclidean; ratio)
###   S3  scaled distance + log abbreviated consumption; the donor's level is transferred
###   S4  the Bhutan method (Option D of the Bhutan S2S), Code/07_stage2_btn.R: Mahalanobis on log
###       abbreviated consumption (clipped to the donor range), household size and head's age, within
###       state x urban; 90% donor samples; the donor's ratio x own abbreviated consumption
###   S5  as S4, but matching on the percentile of abbreviated consumption within year and cell
###       (rank) instead of its log level, so each point of the distribution keeps its movement
### and each year is compared with PLFS-only: endogenous lines fixed on PLFS 2023-24 so that its
### rates equal the HCES 2023-24 rates, then applied to each year's abbreviated consumption.
### The question: does S3 have the same slope as PLFS-only over six years? (S3 moved much less than
### PLFS-only in the one-year tests T6/T7.) HCES 2022-23 is not used; for 2022-23 the summary also
### lists its Stage 1 and HCES rates, for reference only.
###
### Needs: prep/00_master.do run once with exercise fy2023_backcast (-> harmonized\FY2023_BC)
### Output: checks/tests/stage2_backcast_fy2023_summary.csv (one row per variant x year x line)
### HOW TO RUN: set .run_only on the first line, fresh R session, Source.
### Diagnostic only: the baseline code path is unchanged when these options are not set.
### =============================================================================
.run_only <- c("S8br")   # 12-16: V9 (tight rank + size, age, predicted ratio), one representative simulation

#--- Settings of the fy2023 exercise (sections 1-3 of RUN_S2S.R, nothing is run). Names starting
#    with a dot survive the rm(list = ls()) of RUN_S2S.R.
src <- readLines("C:/Users/wb587758/WBG_DEV/Github/India_S2S/RUN_S2S.R")
src <- sub('^exercise <- .*', 'exercise <- "fy2023"', src)
eval(parse(text = src[1:(grep("^find_repo", src) - 1)]))

#--- Inputs: the local mirror when it exists (tests/offline_mirror.R, "pull"), so the run survives P: dropping
.local_root <- "C:/Users/wb587758/S2S_local/IND"
if (dir.exists(file.path(.local_root, "harmonized"))) {
  s2s_root <- .local_root
  message("Reading inputs from the local mirror: ", s2s_root, " (push the runs to P: later with tests/offline_mirror.R)")
}

#--- Test settings
repo        <- "C:/Users/wb587758/WBG_DEV/Github/India_S2S"
run23       <- file.path(s2s_root, "output/fy2023/2026-11-29_1441_100x0")               # Stage 1 FY2023 (100 sims)
run22       <- file.path(s2s_root, "output/fy2022_backcast/2026-11-25_1555_1000x100")   # for the 2022-23 reference rates only
target_years <- 2017:2022
bc_folder   <- "FY2023_BC"
review      <- "C:/Users/wb587758/OneDrive - WBG/IND/S2S/checks/tests"
nsim_test   <- 20
output_root <- "C:/Users/wb587758/S2S_runs"        # runs are written to the laptop; inputs read from P:
variants <- list(
  V0 = list(dist = "Euclidean", extra = character(0),            transfer = "ratio"),
  S3 = list(dist = "Scaled",    extra = "log_consumption_pc_adj", transfer = "level"),
  S4 = list(dist = "Mahalanobis", extra = character(0),          transfer = "ratio", method = "btn", match = "level"),
  S5 = list(dist = "Mahalanobis", extra = character(0),          transfer = "ratio", method = "btn", match = "rank"),
  # S5 variants (as in tests/stage2_two_anchors.R): o = percentile only; i = India's donation classes
  S5o  = list(dist = "Mahalanobis", extra = character(0), transfer = "ratio", method = "btn", match = "rank", vars = "only"),
  S5i  = list(dist = "Mahalanobis", extra = character(0), transfer = "ratio", method = "btn", match = "rank", class = "india"),
  S5oi = list(dist = "Mahalanobis", extra = character(0), transfer = "ratio", method = "btn", match = "rank", vars = "only", class = "india"),
  S5or = list(dist = "Mahalanobis", extra = character(0), transfer = "ratio", method = "btn", match = "rank", vars = "only", stat = "representative"),
  # V8 and V9 (12-16), with one representative simulation as V7: S8ar = V8 (within household-size groups); S8br = V9 (tight rank + covariates)
  S8ar = list(dist = "Mahalanobis", extra = character(0), transfer = "ratio", method = "btn", match = "rank", vars = "only", class = "size", stat = "representative"),
  S8br = list(dist = "Euclidean",   extra = character(0), transfer = "ratio", method = "btn", match = "rank", vars = "band", bandw = 3, stat = "representative"),
  # V10 (12-17): V9 within household-size groups 1-2, 3-4, 5-6, 7-8, 9+; run only if V10 passes the hold-outs
  S10r = list(dist = "Euclidean",   extra = character(0), transfer = "ratio", method = "btn", match = "rank", vars = "band", bandw = 3, class = "size_fine", stat = "representative")
)
variants <- variants[names(variants) %in% .run_only]
names(variants) <- paste0("BC_", names(variants))
path <- repo
code <- function(f) source(file.path(path, "Code", f), chdir = TRUE, encoding = "UTF-8")
run_prep <- FALSE; run_s2s <- TRUE
X.mtc2_base <- X.mtc2
dir.create(review, recursive = TRUE, showWarnings = FALSE)
summary_file <- file.path(review, "stage2_backcast_fy2023_summary_v2.csv")   # v2 (12-11): + the ensemble used by 08

# Inputs, copied once to a local folder: the FY2023 anchor files and the six PLFS files in FY2023 prices
src_t <- file.path(s2s_root, "harmonized", bc_folder, sprintf(plfs_s2_file, target_years))
if (!all(file.exists(src_t))) stop("Not found: ", paste(src_t[!file.exists(src_t)], collapse = ", "),
                                   " (run prep/00_master.do with exercise fy2023_backcast first)")
t_harm <- file.path(output_root, "harmonized_backcast_fy2023")
dir.create(t_harm, recursive = TRUE, showWarnings = FALSE)
for (f in c(file.path(s2s_root, "harmonized", harmonized_folder, c(sprintf(plfs_s2_file, anchor_year), hces_file)), src_t))
  if (!file.exists(file.path(t_harm, basename(f)))) file.copy(f, t_harm)

# PLFS-only benchmark: lines fixed on PLFS 2023-24 to match HCES 2023-24, applied to each year
tA <- read.csv(file.path(run23, "tables", "table 2 poverty.csv"))
hcesA <- unlist(tA[tA$survey == "HCES", c("povlic", "povlmic", "povumic")])
wq <- function(x, w, p) { k <- !is.na(x) & !is.na(w); x <- x[k]; w <- w[k]; o2 <- order(x); cw <- cumsum(w[o2]) / sum(w)
                          x[o2][sapply(p, function(q) which(cw >= q)[1])] }
pA <- haven::read_dta(file.path(t_harm, sprintf(plfs_s2_file, anchor_year)))
endo <- wq(pA$consumption_pc_adj, pA$weight * pA$hh_size, hcesA)
bench_only <- list(); abbr_ratio <- c()
for (y in target_years) {
  pT <- haven::read_dta(file.path(t_harm, sprintf(plfs_s2_file, y)))
  wT <- pT$weight * pT$hh_size; kT <- !is.na(pT$consumption_pc_adj) & !is.na(wT)
  bench_only[[as.character(y)]] <- sapply(endo, function(z) 100 * sum(wT[kT] * (pT$consumption_pc_adj[kT] < z)) / sum(wT[kT]))
  abbr_ratio[as.character(y)] <- weighted.mean(pT$consumption_pc_adj[kT], wT[kT]) /
                                 weighted.mean(pA$consumption_pc_adj, pA$weight * pA$hh_size, na.rm = TRUE)
  message("PLFS ", y, ": ", nrow(pT), " households; mean abbreviated consumption vs 2023 = ", round(abbr_ratio[as.character(y)], 4),
          "; PLFS-only ($3.00/$4.20/$8.30) ", paste(round(bench_only[[as.character(y)]], 2), collapse = "/"))
  miss <- setdiff(names(pA), names(pT))
  if (length(miss)) message("  variables in the anchor file but not in ", y, ": ", paste(miss, collapse = ", "))
}
rm(pA, pT)
t22 <- read.csv(file.path(run22, "tables", "table 2 poverty.csv"))   # reference only (uses HCES 2022-23)
ref22_s1   <- 100 * unlist(t22[t22$survey == "PLFS", c("povlic", "povlmic", "povumic")])
ref22_hces <- 100 * unlist(t22[t22$survey == "HCES", c("povlic", "povlmic", "povumic")])

ppp <- function(w) w * (12/365) / cpi21 / icp21
lines_pov <- c(lic = lic, lmic = lmic, umic = umic)
rates <- function(w, wt) { k <- !is.na(w) & !is.na(wt)
  sapply(lines_pov, function(l) 100 * sum(wt[k] * (ppp(w[k]) < l)) / sum(wt[k])) }

for (v in names(variants)) {
  o <- variants[[v]]
  #--- settings of this variant
  run_label <- v
  btn <- identical(o$method, "btn")
  s2_btn_match <- if (is.null(o$match)) "level" else o$match
  s2_btn_vars  <- if (is.null(o$vars)) "full" else o$vars
  s2_btn_class <- if (is.null(o$class)) "state_urban" else o$class
  s2_btn_bandw <- if (is.null(o$bandw)) 3 else o$bandw
  use_stat     <- if (is.null(o$stat)) "median" else o$stat
  test_note <- if (btn) paste0("T8 backcast from FY2023; Bhutan Opt D (Code/07_stage2_btn.R), match on ", s2_btn_match, ", vars ", s2_btn_vars, ", classes ", s2_btn_class, "; Stage 1 from ", basename(run23)) else paste0("T8 backcast from FY2023; dist ", o$dist, "; match ", paste(c(X.mtc2_base, o$extra), collapse = ","),
                      "; transfer ", o$transfer, "; Stage 1 from ", basename(run23))
  nsim2 <- nsim_test
  s2_dist <- o$dist; s2_transfer <- o$transfer; X.mtc2 <- c(X.mtc2_base, o$extra)
  stage2_years <- target_years
  train_year <- stage2_years[1]
  if (exists("s2_receiver_keep")) rm(s2_receiver_keep)

  #--- run folder, logs, packages (01), and the Stage 1 of FY2023
  code("01_setup.R")
  harmonized_path <- t_harm                                      # the local copies (see above)
  file.copy(file.path(run23, "data", paste0("Imputed_PLFS_", yy, "_match.dta")), file.path(run_path, "data"))
  compute_r_squared <- function(actual, predicted) {          # as in 03_stage1_simulation.R
    1 - sum((actual - predicted)^2) / sum((actual - mean(actual))^2)
  }

  #--- Stage 2
  code("06_stage2_clean.R")
  ok <- tryCatch({ code(if (btn) "07_stage2_btn.R" else "07_stage2_simulation.R"); code("08_stage2_ensemble.R"); TRUE },
                 error = function(e) {
                   msg <- paste0("Variant ", v, " FAILED: ", conditionMessage(e), " | in: ",
                                 paste(deparse(conditionCall(e)), collapse = " "))
                   message(msg); cat(msg, file = run_log, sep = "\n", append = TRUE); FALSE })

  #--- summary of this variant (an error here, e.g. a drive error, does not stop the batch)
  if (ok) try({
    for (y in stage2_years) {
      s <- readRDS(file.path(run_path, "data", paste0("Simulations_model_", use_mod, "_", y, ".rds")))
      d <- haven::read_dta(file.path(harmonized_path, sprintf(plfs_s2_file, y)))
      d <- data.frame(hhid = as.character(d$hhid), consumption_pc_adj = d$consumption_pc_adj, pop_wgt = d$weight * d$hh_size)
      s$hhid <- as.character(s$hhid)
      s <- s[match(d$hhid, s$hhid), ]
      M <- as.matrix(s[, 2:(nsim2 + 1)])
      keep <- rowSums(!is.na(M)) > 0 & !is.na(d$pop_wgt)
      d <- d[keep, ]; M <- M[keep, , drop = FALSE]
      med <- apply(M, 1, median, na.rm = TRUE)
      per_sim <- sapply(seq_len(ncol(M)), function(j) rates(M[, j], d$pop_wgt))
      gini_sim <- mean(sapply(seq_len(ncol(M)), function(j) { k <- !is.na(M[, j]); dineq::gini.wtd(M[k, j], d$pop_wgt[k]) }))
      row <- data.frame(variant = v, dist = o$dist, extra = paste(o$extra, collapse = ","), transfer = o$transfer,
        year = y, line = names(lines_pov),
        mean_single_sim = rowMeans(per_sim), median_vector = rates(med, d$pop_wgt),
        gini_single_sim = 100 * gini_sim, gini_median = 100 * dineq::gini.wtd(med, d$pop_wgt),
        plfs_only = bench_only[[as.character(y)]], abbr_mean_vs_2023 = abbr_ratio[as.character(y)],
        hces_2023 = 100 * hcesA,
        ref_2022_stage1 = if (y == 2022) ref22_s1 else NA, ref_2022_hces = if (y == 2022) ref22_hces else NA)
      #ensemble actually used by 08 (use_stat): its household vector, as written by 08
      e <- haven::read_dta(file.path(run_path, "data", paste0("IND_", y, "_PLFS_imputed_ratio_", nsim2, "_", use_stat, ".dta")))
      ev <- as.numeric(e$mpce_sp_def_ind)[match(d$hhid, as.character(e$hhid))]
      row$ensemble <- use_stat; row$ensemble_vector <- rates(ev, d$pop_wgt)
      row$gini_ensemble <- { k <- !is.na(ev); 100 * dineq::gini.wtd(ev[k], d$pop_wgt[k]) }
      write.table(row, summary_file, sep = ",", row.names = FALSE,
                  col.names = !file.exists(summary_file), append = file.exists(summary_file))
      print(row[, c("variant", "year", "line", "mean_single_sim", "median_vector", "ensemble_vector", "plfs_only")])
    }
  })
  try(cat(paste("finished:   ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), if (ok) "" else "(FAILED)"),
      file = run_log, sep = "\n", append = TRUE))
  while (sink.number() > 0) sink(); try(close(console_log), silent = TRUE)
  try(file.copy(file.path(run_path, c("tables", "logs", "run_log.txt")), {
    dd <- file.path(review, basename(run_path)); dir.create(dd, showWarnings = FALSE); dd }, recursive = TRUE))
  rm(list = intersect(ls(), c("plfs.don", "pov_results")))
}
message("T8 backcast from FY2023 done: ", summary_file)
