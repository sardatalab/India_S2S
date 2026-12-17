### =============================================================================
### Two-anchor validation of Stage 2 (T5 forward, T6 = S3, T7 backward)
### Two HCES rounds a year apart exist (2022-23 and 2023-24), each with a Stage 1 run. Stage 2 is
### run from one anchor (its Stage 1, no new Stage 1) to the PLFS round of the other year, and
### compared with what that other round says:
###   - its Stage 1: PLFS imputed from its own HCES (the like-for-like truth)
###   - its HCES
###   - PLFS-only: endogenous lines fixed on the anchor PLFS to match the anchor HCES
###
###   .dir = "forward":  FY2022 anchor -> PLFS 2023-24 (needs prep exercise fy2022_t5)
###   .dir = "backward": FY2023 anchor -> PLFS 2022-23 (needs prep exercise fy2023_t7)
###   part a: anchor PLFS, half imputed from the other half; part f: the other year, full donor
###   variants: V0 published; S2 scaled + log abbreviated, ratio; S3 scaled + log abbreviated, level;
###             S4 Bhutan Opt D (Code/07_stage2_btn.R); S5 as S4 matching on the within-year percentile
###   The change like for like = part f - part a, against the truth's change.
###
###   -> checks/tests/stage2_two_anchors_summary.csv
### HOW TO RUN: set .dir and .run_only on the first lines, fresh R session, Source. ~1-1.5 h per variant run.
### Diagnostic only: the baseline code path is unchanged when these options are not set.
### =============================================================================
.dir      <- "backward"                                   # "forward" or "backward"
.run_only <- c("S10a")   # 12-17: V10 on the 2023-24 hold-out; then .dir <- "forward" for the 2022-23 hold-out
# V10 (12-17) = V9 within household-size groups (1-2, 3-4, 5-6, 7-8, 9+). Written down BEFORE running:
#   adopt V10 only if (1) it passes all of V9's criteria (hold-out intervals include 0 at all three lines; trend kept
#   at $3.00 includes 100%; size and child gaps no larger than Stage 1's; profile gap no larger than V5's; state rank
#   correlation >= 0.95), (2) its $4.20 error is smaller than V9's in all three hold-outs (2023-24 -0.75, CY2023
#   -0.10, 2022-23 -1.34; single simulations), and (3) its trend kept at $3.00 is no further from 100% than V9's (106%).
#   Otherwise V9 stays and V10 goes to the annex as tested, not adopted. No further versions in this round.
# then: .dir <- "forward"; .run_only <- "S8ba"   # V9 on the 2022-23 hold-out (FY2022 Stage 1), a year V9 was not tuned on

#--- Settings of the exercise (sections 1-3 of RUN_S2S.R, nothing is run). Names starting with a
#    dot survive the rm(list = ls()) of RUN_S2S.R.
src <- readLines("C:/Users/wb587758/WBG_DEV/Github/India_S2S/RUN_S2S.R")
.ex <- if (.dir == "forward") "fy2022_backcast" else "fy2023"
src <- sub('^exercise <- .*', paste0('exercise <- "', .ex, '"'), src)
eval(parse(text = src[1:(grep("^find_repo", src) - 1)]))

#--- Test settings
repo      <- "C:/Users/wb587758/WBG_DEV/Github/India_S2S"
run22     <- "P:/SARMD/SARDATABANK/S2S/IND/output/fy2022_backcast/2026-11-25_1555_1000x100"   # reference (bb198da)
run23     <- "P:/SARMD/SARDATABANK/S2S/IND/output/fy2023/2026-11-29_1441_100x0"               # Stage 1 FY2023 (100 sims)
#--- Inputs: the local mirror when it exists (tests/offline_mirror.R, "pull"), so the run survives P: dropping
.local_root <- "C:/Users/wb587758/S2S_local/IND"
if (dir.exists(file.path(.local_root, "harmonized"))) {
  s2s_root <- .local_root
  .m22 <- file.path(s2s_root, "output/fy2022_backcast/2026-11-25_1555_1000x100")
  .m23 <- file.path(s2s_root, "output/fy2023/2026-11-29_1441_100x0")
  if (file.exists(file.path(.m22, "tables", "table 2 poverty.csv"))) run22 <- .m22   # otherwise P: as above
  if (file.exists(file.path(.m23, "tables", "table 2 poverty.csv"))) run23 <- .m23
  message("Reading inputs from the local mirror: ", s2s_root)
  # 01_setup.R only checks that the exercise's harmonized folder exists; this driver reads the harmonized files
  # from its own copies (t_harm), so an empty folder is enough when the mirror lacks it (e.g. FY2022)
  dir.create(file.path(s2s_root, "harmonized", harmonized_folder), recursive = TRUE, showWarnings = FALSE)
}
if (.dir == "forward") {
  target_year <- 2023; stage1_run <- run22; other_run <- run23; target_folder <- "FY2022_T5"; tag <- "F_"
} else {
  target_year <- 2022; stage1_run <- run23; other_run <- run22; target_folder <- "FY2023_T7"; tag <- "B_"
}
review    <- "C:/Users/wb587758/OneDrive - WBG/IND/S2S/checks/tests"
nsim_test <- 20
output_root <- "C:/Users/wb587758/S2S_runs"        # runs are written to the laptop; inputs read from P:
variants  <- list(
  V0a = list(part = "a", dist = "Euclidean", extra = character(0),            transfer = "ratio"),
  S2a = list(part = "a", dist = "Scaled",    extra = "log_consumption_pc_adj", transfer = "ratio"),
  S3a = list(part = "a", dist = "Scaled",    extra = "log_consumption_pc_adj", transfer = "level"),
  V0f = list(part = "f", dist = "Euclidean", extra = character(0),            transfer = "ratio"),
  S2f = list(part = "f", dist = "Scaled",    extra = "log_consumption_pc_adj", transfer = "ratio"),
  S3f = list(part = "f", dist = "Scaled",    extra = "log_consumption_pc_adj", transfer = "level"),
  S4a = list(part = "a", dist = "Mahalanobis", extra = character(0), transfer = "ratio", method = "btn", match = "level"),
  S5a = list(part = "a", dist = "Mahalanobis", extra = character(0), transfer = "ratio", method = "btn", match = "rank"),
  S4f = list(part = "f", dist = "Mahalanobis", extra = character(0), transfer = "ratio", method = "btn", match = "level"),
  S5f = list(part = "f", dist = "Mahalanobis", extra = character(0), transfer = "ratio", method = "btn", match = "rank"),
  # S5 variants: o = percentile only (no household size / age); i = India's donation classes
  S5oa  = list(part = "a", dist = "Mahalanobis", extra = character(0), transfer = "ratio", method = "btn", match = "rank", vars = "only"),
  S5ia  = list(part = "a", dist = "Mahalanobis", extra = character(0), transfer = "ratio", method = "btn", match = "rank", class = "india"),
  S5oia = list(part = "a", dist = "Mahalanobis", extra = character(0), transfer = "ratio", method = "btn", match = "rank", vars = "only", class = "india"),
  # V8 and V9 (12-16): V8 = percentile alone, within state x urban x household-size group; V9 = tight percentile
  # match (1 percentile point = 3 SD) + household size, head's age and the percentile of a predicted log ratio
  S8aa  = list(part = "a", dist = "Mahalanobis", extra = character(0), transfer = "ratio", method = "btn", match = "rank", vars = "only", class = "size"),
  S8ba  = list(part = "a", dist = "Euclidean",   extra = character(0), transfer = "ratio", method = "btn", match = "rank", vars = "band", bandw = 3),
  # V9 sensitivity to its one tuning setting (12-17): how many SD one percentile point of the short-answer rank counts for
  S8ba1 = list(part = "a", dist = "Euclidean",   extra = character(0), transfer = "ratio", method = "btn", match = "rank", vars = "band", bandw = 1),
  S8ba5 = list(part = "a", dist = "Euclidean",   extra = character(0), transfer = "ratio", method = "btn", match = "rank", vars = "band", bandw = 5),
  # V9 with the matched donor of each receiver saved (12-17; same draws as S8ba, diagnostic only)
  S8bai = list(part = "a", dist = "Euclidean",   extra = character(0), transfer = "ratio", method = "btn", match = "rank", vars = "band", bandw = 3, save_ids = TRUE),
  # V10 (12-17): V9 within household-size groups 1-2, 3-4, 5-6, 7-8, 9+ (criteria at the top of this file)
  S10a  = list(part = "a", dist = "Euclidean",   extra = character(0), transfer = "ratio", method = "btn", match = "rank", vars = "band", bandw = 3, class = "size_fine")
)
variants <- variants[names(variants) %in% .run_only]
names(variants) <- paste0(tag, names(variants))
path <- repo
code <- function(f) source(file.path(path, "Code", f), chdir = TRUE, encoding = "UTF-8")
run_prep <- FALSE; run_s2s <- TRUE
X.mtc2_base <- X.mtc2
dir.create(review, recursive = TRUE, showWarnings = FALSE)
summary_file <- file.path(review, "stage2_two_anchors_summary.csv")

# Inputs, copied once to a local folder: the anchor-year PLFS and HCES files, and the PLFS file of
# the other year in the anchor's prices (prep exercise fy2022_t5 or fy2023_t7)
src_t <- file.path(s2s_root, "harmonized", target_folder, sprintf(plfs_s2_file, target_year))
t_harm <- file.path(output_root, paste0("harmonized_", .dir))
if (!file.exists(src_t) && !file.exists(file.path(t_harm, basename(src_t)))) {
  src_p <- file.path("P:/SARMD/SARDATABANK/S2S/IND/harmonized", target_folder, sprintf(plfs_s2_file, target_year))
  if (file.exists(src_p)) src_t <- src_p else
    stop("Not found: ", src_t, " (run prep/00_master.do with exercise ",
         if (.dir == "forward") "fy2022_t5" else "fy2023_t7", " first)")
}
dir.create(t_harm, recursive = TRUE, showWarnings = FALSE)
for (f in c(file.path(s2s_root, "harmonized", harmonized_folder, c(sprintf(plfs_s2_file, anchor_year), hces_file)), src_t))
  if (!file.exists(file.path(t_harm, basename(f)))) file.copy(f, t_harm)
pA <- haven::read_dta(file.path(t_harm, sprintf(plfs_s2_file, anchor_year)))
pT <- haven::read_dta(file.path(t_harm, sprintf(plfs_s2_file, target_year)))
wA <- pA$weight * pA$hh_size; wT <- pT$weight * pT$hh_size
message("PLFS ", target_year, " file: ", nrow(pT), " households; mean abbreviated consumption ", target_year, "/", anchor_year, " = ",
        round(weighted.mean(pT$consumption_pc_adj, wT, na.rm = TRUE) / weighted.mean(pA$consumption_pc_adj, wA, na.rm = TRUE), 4))
miss <- setdiff(names(pA), names(pT))
if (length(miss)) message("Variables in the anchor file but not in the other year: ", paste(miss, collapse = ", "))

# Benchmarks for the other year
tA <- read.csv(file.path(stage1_run, "tables", "table 2 poverty.csv"))
tT <- read.csv(file.path(other_run, "tables", "table 2 poverty.csv"))
gT <- tryCatch(read.csv(file.path(other_run, "tables", "table 2 gini.csv")),   # used only by part f (other-year Gini)
               error = function(e) { message("table 2 gini.csv not found in ", other_run, ": other-year Gini left empty"); NULL })
bench_s1_T   <- 100 * unlist(tT[tT$survey == "PLFS", c("povlic", "povlmic", "povumic")])
bench_hces_T <- 100 * unlist(tT[tT$survey == "HCES", c("povlic", "povlmic", "povumic")])
hcesA        <- unlist(tA[tA$survey == "HCES", c("povlic", "povlmic", "povumic")])
wq <- function(x, w, p) { k <- !is.na(x) & !is.na(w); x <- x[k]; w <- w[k]; o2 <- order(x); cw <- cumsum(w[o2]) / sum(w)
                          x[o2][sapply(p, function(q) which(cw >= q)[1])] }
endo <- wq(pA$consumption_pc_adj, wA, hcesA)
kT <- !is.na(pT$consumption_pc_adj) & !is.na(wT)
bench_only_T <- sapply(endo, function(z) 100 * sum(wT[kT] * (pT$consumption_pc_adj[kT] < z)) / sum(wT[kT]))
message("Benchmarks ", target_year, " ($3.00/$4.20/$8.30): Stage 1 ", paste(round(bench_s1_T, 2), collapse = "/"),
        "; HCES ", paste(round(bench_hces_T, 2), collapse = "/"), "; PLFS-only ", paste(round(bench_only_T, 2), collapse = "/"))
rm(pA, pT)

ppp <- function(w) w * (12/365) / cpi21 / icp21
lines_pov <- c(lic = lic, lmic = lmic, umic = umic)
rates <- function(w, wt) { k <- !is.na(w) & !is.na(wt)
  sapply(lines_pov, function(l) 100 * sum(wt[k] * (ppp(w[k]) < l)) / sum(wt[k])) }

for (v in names(variants)) {
  o <- variants[[v]]
  #--- settings of this variant
  run_label <- v
  test_note <- paste0("part ", o$part, "; dist ", o$dist, "; match ", paste(c(X.mtc2_base, o$extra), collapse = ","),
                      "; transfer ", o$transfer, "; Stage 1 from ", basename(stage1_run))
  btn <- identical(o$method, "btn")
  s2_btn_match <- if (is.null(o$match)) "level" else o$match
  s2_btn_vars  <- if (is.null(o$vars)) "full" else o$vars
  s2_btn_class <- if (is.null(o$class)) "state_urban" else o$class
  s2_btn_bandw <- if (is.null(o$bandw)) 3 else o$bandw
  s2_btn_save_ids <- isTRUE(o$save_ids)
  if (btn) test_note <- paste0("part ", o$part, "; Bhutan Opt D (Code/07_stage2_btn.R), match on ", s2_btn_match, ", vars ", s2_btn_vars, ", classes ", s2_btn_class, "; Stage 1 from ", basename(stage1_run))
  nsim2 <- nsim_test
  s2_dist <- o$dist; s2_transfer <- o$transfer; X.mtc2 <- c(X.mtc2_base, o$extra)
  if (o$part == "a") { stage2_years <- anchor_year } else { stage2_years <- target_year }
  train_year <- stage2_years[1]
  if (exists("s2_receiver_keep")) rm(s2_receiver_keep)

  #--- run folder, logs, packages (01), and the Stage 1 of the baseline
  code("01_setup.R")
  harmonized_path <- t_harm                                      # the local copies (see above)
  s1_file <- file.path(stage1_run, "data", paste0("Imputed_PLFS_", yy, "_match.dta"))
  if (!file.exists(s1_file)) {                    # offline: the same Stage 1 file, copied by an earlier test run
    cand <- list.files(output_root, pattern = paste0("^Imputed_PLFS_", yy, "_match\\.dta$"), recursive = TRUE, full.names = TRUE)
    cand <- cand[grepl(paste0("/", if (.dir == "forward") "fy2022_backcast" else "fy2023", "/"), cand)]
    if (!length(cand)) stop("Stage 1 file not found: ", s1_file, " (and no copy under ", output_root, "; connect to P: or pull it with tests/offline_mirror.R)")
    s1_file <- cand[1]; message("Stage 1 file from an earlier test run: ", s1_file)
  }
  file.copy(s1_file, file.path(run_path, "data"))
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
      if (o$part == "a") {
        row$benchmark <- rates(d$truth, d$pop_wgt); row$benchmark_is <- "truth (Stage 1, held-out half)"
        row$gini_benchmark <- 100 * dineq::gini.wtd(d$truth, d$pop_wgt)
        row$corr_log_median_truth <- cor(log(med), log(d$truth), use = "complete.obs")
        row$ratio_iqr_benchmark <- diff(wq(d$truth / d$consumption_pc_adj, d$pop_wgt, c(.25, .75)))
      } else {
        row$benchmark <- bench_s1_T; row$benchmark_is <- paste0("Stage 1 of the ", target_year, " round (PLFS imputed from its own HCES)")
        row$gini_benchmark <- if (is.null(gT)) NA else 100 * gT$gini[gT$survey == "PLFS"]; row$corr_log_median_truth <- NA
        row$ratio_iqr_benchmark <- NA
      }
      row$direction <- .dir; row$hces_other_year <- bench_hces_T; row$plfs_only_other_year <- bench_only_T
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
message("Two-anchor tests done: ", summary_file)
