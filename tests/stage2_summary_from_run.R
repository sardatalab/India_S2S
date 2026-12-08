### Summary rows of tests/stage2_variants.R for a part-b variant run that saved its Stage 2
### simulations (data/Simulations_model_match_<year>.rds) but stopped before its summary
### (e.g. S2b on 12-08: P: failed while 08 was writing). Nothing is re-simulated.
### HOW TO RUN: fresh R session; set the two lines below; Source. A few minutes.

salvage_run     <- "P:/SARMD/SARDATABANK/S2S/IND/output/cy2023_forward/2026-12-07_2120_1000x20_S2b"
salvage_variant <- list(name = "S2b", dist = "Scaled", extra = "log_consumption_pc_adj", transfer = "ratio")

src <- readLines("C:/Users/wb587758/WBG_DEV/Github/India_S2S/RUN_S2S.R")
src <- sub('^exercise <- .*', 'exercise <- "cy2023_forward"', src)
keep_run <- salvage_run; keep_var <- salvage_variant
eval(parse(text = src[1:(grep("^find_repo", src) - 1)]))          # (clears the workspace)
salvage_run <- keep_run; salvage_variant <- keep_var
harmonized_path <- file.path(s2s_root, "harmonized", harmonized_folder)
stage1_run   <- file.path(s2s_root, "output/cy2023_forward/2026-12-04_1506_1000x100")
summary_file <- "C:/Users/wb587758/OneDrive - WBG/IND/S2S/checks/tests/stage2_variants_summary.csv"
only_plfs <- read.csv(file.path(stage1_run, "tables", "Poverty_trends_only_PLFS.csv"))
ppp <- function(w) w * (12/365) / cpi21 / icp21
lines_pov <- c(lic = lic, lmic = lmic, umic = umic)
rates <- function(w, wt) { k <- !is.na(w) & !is.na(wt)
  sapply(lines_pov, function(l) 100 * sum(wt[k] * (ppp(w[k]) < l)) / sum(wt[k])) }
wq <- function(x, w, p) { k <- !is.na(x); x <- x[k]; w <- w[k]; o2 <- order(x); cw <- cumsum(w[o2]) / sum(w)
                          x[o2][sapply(p, function(q) which(cw >= q)[1])] }

for (y in 2024:2025) {
  f <- file.path(salvage_run, "data", paste0("Simulations_model_", use_mod, "_", y, ".rds"))
  if (!file.exists(f)) { message("Not found: ", f); next }
  s <- readRDS(f)
  d <- haven::read_dta(file.path(harmonized_path, sprintf(plfs_s2_file, y)))
  d <- data.frame(hhid = as.character(d$hhid), consumption_pc_adj = d$consumption_pc_adj, pop_wgt = d$weight * d$hh_size)
  s$hhid <- as.character(s$hhid)
  s <- s[match(d$hhid, s$hhid), ]
  M <- as.matrix(s[, -1]); M <- M[, grepl("^mpce_sp_def_ind_[0-9]+$", colnames(M)), drop = FALSE]
  keep <- rowSums(!is.na(M)) > 0 & !is.na(d$pop_wgt)
  d <- d[keep, ]; M <- M[keep, , drop = FALSE]
  med <- apply(M, 1, median, na.rm = TRUE)
  per_sim <- sapply(seq_len(ncol(M)), function(j) rates(M[, j], d$pop_wgt))
  gini_sim <- mean(sapply(seq_len(ncol(M)), function(j) { k <- !is.na(M[, j]); dineq::gini.wtd(M[k, j], d$pop_wgt[k]) }))
  row <- data.frame(variant = salvage_variant$name, part = "b", dist = salvage_variant$dist,
    extra = salvage_variant$extra, transfer = salvage_variant$transfer, year = y, line = names(lines_pov),
    mean_single_sim = rowMeans(per_sim), median_vector = rates(med, d$pop_wgt),
    gini_single_sim = 100 * gini_sim, gini_median = 100 * dineq::gini.wtd(med, d$pop_wgt),
    ratio_iqr_median = diff(wq(med / d$consumption_pc_adj, d$pop_wgt, c(.25, .75))),
    benchmark = sapply(names(lines_pov), function(l)
      only_plfs$endogenous[only_plfs$year == y & only_plfs$line == paste0("pov_", l)]),
    benchmark_is = "PLFS-only, endogenous lines (baseline)",
    gini_benchmark = NA, corr_log_median_truth = NA, ratio_iqr_benchmark = NA)
  write.table(row, summary_file, sep = ",", row.names = FALSE,
              col.names = !file.exists(summary_file), append = file.exists(summary_file))
  print(row[, c("variant", "year", "line", "mean_single_sim", "median_vector", "benchmark")])
  message(y, ": ", ncol(M), " simulations, ", nrow(M), " households")
}
