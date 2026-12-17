### =============================================================================
### Where does V9's ~1% level gap come from? (12-17) No new imputation.
### In each hold-out, imputed welfare = donor's ratio x own short answer and the truth = own true ratio x own
### short answer, so the level gap is entirely in the ratio: log(r_imputed) - log(r_true).
### Checks, for the held-out receivers and the donor half of the same year:
###   1. total gap: weighted mean of log r_imputed (each simulation, averaged) minus that of log r_true
###   2. the same by decile of the short answer (rank within year x state x urban, as V9 matches)
###   3. donor pool: weighted vs UNWEIGHTED mean log ratio. Nearest-neighbour matching picks donors without
###      regard to their survey weight. If low-weight donors (households the PLFS over-samples, e.g. by its
###      education-based second stage) have higher ratios, the unweighted pool is too generous.
###   4. slope of log ratio on log weight among donors, within cell x decile (fixed effects): > 0 means
###      over-sampled households have higher ratios
###   5. random split check: weighted mean log ratio, donors vs receivers' truth (should be equal)
### Output (aggregates only): checks/tests/diag_level.csv. A few minutes.
### =============================================================================
library(haven)
repo        <- "C:/Users/wb587758/WBG_DEV/Github/India_S2S"
output_root <- "C:/Users/wb587758/S2S_runs"
review      <- "C:/Users/wb587758/OneDrive - WBG/IND/S2S/checks/tests"
local_root  <- "C:/Users/wb587758/S2S_local/IND"
settings <- function(ex) {
  src <- readLines(file.path(repo, "RUN_S2S.R"))
  src <- sub('^exercise <- .*', paste0('exercise <- "', ex, '"'), src)
  e <- new.env(); eval(parse(text = src[1:(grep("^find_repo", src) - 1)]), envir = e)
  if (dir.exists(file.path(local_root, "harmonized"))) e$s2s_root <- local_root
  e
}
find_run <- function(label, ex) {
  d <- list.dirs(file.path(output_root, ex), recursive = FALSE)
  d <- d[grepl(paste0("_", label, "$"), basename(d)) & dir.exists(file.path(d, "data"))]
  if (!length(d)) { message("  no run folder for ", label, " in ", ex); return(NA) }
  sort(d, decreasing = TRUE)[1]
}
wm <- function(x, w) { k <- is.finite(x) & !is.na(w); sum(w[k] * x[k]) / sum(w[k]) }
wpct <- function(x, w, g) { p <- numeric(length(x))
  for (idx in split(seq_along(x), g)) { o <- idx[order(x[idx])]; cw <- cumsum(w[o]); p[o] <- (cw - w[o] / 2) / sum(w[o]) }; p }

diag <- function(run, harm_file, tag, version) {
  if (is.na(run)) return(NULL)
  p <- read_dta(harm_file)
  P <- data.frame(hhid = as.character(p$hhid), a = as.numeric(p$consumption_pc_adj), wt = as.numeric(p$weight),
                  w = as.numeric(p$weight * p$hh_size), cell = paste(as.numeric(p$state), as.numeric(p$urban)))
  f1 <- list.files(file.path(run, "data"), pattern = "^Imputed_PLFS_.*_match\\.dta$", full.names = TRUE)[1]
  t1 <- read_dta(f1); P$y <- as.numeric(t1$mpce_sp_def_ind)[match(P$hhid, as.character(t1$hhid))]
  P <- P[!is.na(P$y) & !is.na(P$a) & P$a > 0 & !is.na(P$w), ]
  P$lr <- log(P$y / P$a)
  yr <- sub(".*_(\\d{4})\\.rds$", "\\1", list.files(file.path(run, "data"), pattern = "^Simulations_model_match_\\d{4}\\.rds$")[1])
  sim <- readRDS(file.path(run, "data", paste0("Simulations_model_match_", yr, ".rds"))); sim$hhid <- as.character(sim$hhid)
  M <- as.matrix(sim[, -1][sapply(sim[, -1], is.numeric)])
  R <- P[match(sim$hhid, P$hhid), ]; k <- !is.na(R$hhid); R <- R[k, ]; M <- M[k, , drop = FALSE]
  D <- P[!P$hhid %in% sim$hhid, ]                                   # the donor half
  R$dec <- pmin(floor(wpct(R$a, R$w, R$cell) * 10) + 1, 10); D$dec <- pmin(floor(wpct(D$a, D$w, D$cell) * 10) + 1, 10)
  lri <- log(M / R$a)                                              # imputed log ratios, one column per simulation
  gap_tot <- mean(apply(lri, 2, wm, w = R$w)) - wm(R$lr, R$w)
  gap_dec <- sapply(1:10, function(d) { i <- R$dec == d; mean(apply(lri[i, , drop = FALSE], 2, wm, w = R$w[i])) - wm(R$lr[i], R$w[i]) })
  fe <- interaction(D$cell, D$dec, drop = TRUE)
  slope <- unname(coef(lm(lr ~ log(wt) + fe, data = D))[2])
  data.frame(holdout = tag, version = version, run = basename(run),
             total_gap_pct = round(100 * gap_tot, 2),
             t(setNames(round(100 * gap_dec, 2), paste0("gap_dec", 1:10))),
             donor_meanlr_weighted = round(wm(D$lr, D$w), 4), donor_meanlr_unweighted = round(mean(D$lr), 4),
             donor_unweighted_minus_weighted_pct = round(100 * (mean(D$lr) - wm(D$lr, D$w)), 2),
             slope_logratio_on_logweight = round(slope, 4),
             split_check_donors_minus_receivers_pct = round(100 * (wm(D$lr, D$w) - wm(R$lr, R$w)), 2))
}
s23 <- settings("fy2023"); s22 <- settings("fy2022_backcast"); scy <- settings("cy2023_forward")
h23 <- file.path(output_root, "harmonized_backward", sprintf(s23$plfs_s2_file, 2023))
out <- rbind(
  diag(find_run("B_S8ba", "fy2023"), h23, "2023-24", "V9"),
  diag(find_run("B_S5oa", "fy2023"), h23, "2023-24", "V7"),
  diag(find_run("B_S5a",  "fy2023"), h23, "2023-24", "V5"),
  diag(find_run("S8ba", "cy2023_forward"), file.path(scy$s2s_root, "harmonized", scy$harmonized_folder, sprintf(scy$plfs_s2_file, 2023)), "CY2023", "V9"),
  diag(find_run("F_S8ba", "fy2022_backcast"), file.path(output_root, "harmonized_forward", sprintf(s22$plfs_s2_file, 2022)), "2022-23", "V9"))
write.csv(out, file.path(review, "diag_level.csv"), row.names = FALSE)
print(t(out[, -3]))
message("Read: if donor_unweighted_minus_weighted_pct is close to total_gap_pct and the slope is positive, the gap comes ",
        "from picking donors without their survey weights; the fix is to draw donors in proportion to their weight.")
