### =============================================================================
### Who was matched to whom in V9 (12-17, diagnostic only; V9 stays as it is)
### Reads the hold-out run B_S8bai (V9 with test option s2_btn_save_ids) and asks where the ~1% ratio gap
### (donor's ratio above the receiver's true ratio) comes from:
###   1. rank offset: donor's minus receiver's percentile of the short answer (percentile points). The ratio
###      falls with the short answer, so donors sitting below the receiver's rank bring higher ratios.
###      Contribution = local slope of log ratio on percentile (donors, within cell) x mean offset.
###   2. donor reuse: how many donors are used, and how much receiver weight the most-used 5% carry
###   3. size / age mismatch, and its contribution (slope of log ratio on size and age, donors, within cell x decile)
###   4. gap among near-exact rank matches (|offset| < 0.2 points) vs the rest
### Output (aggregates only): checks/tests/diag_match.csv and the console. A few minutes.
### =============================================================================
library(haven)
repo        <- "C:/Users/wb587758/WBG_DEV/Github/India_S2S"
output_root <- "C:/Users/wb587758/S2S_runs"
review      <- "C:/Users/wb587758/OneDrive - WBG/IND/S2S/checks/tests"
src <- readLines(file.path(repo, "RUN_S2S.R")); src <- sub('^exercise <- .*', 'exercise <- "fy2023"', src)
e <- new.env(); eval(parse(text = src[1:(grep("^find_repo", src) - 1)]), envir = e)
d <- list.dirs(file.path(output_root, "fy2023"), recursive = FALSE)
run <- sort(d[grepl("_B_S8bai$", basename(d))], decreasing = TRUE)[1]
if (is.na(run)) stop("Run B_S8bai not found: run tests/stage2_two_anchors.R with .run_only <- 'S8bai' first")
message("Run: ", run)
mt <- readRDS(file.path(run, "data", paste0("Matches_", e$anchor_year, ".rds")))
p <- read_dta(file.path(output_root, "harmonized_backward", sprintf(e$plfs_s2_file, e$anchor_year)))
P <- data.frame(hhid = as.character(p$hhid), a = as.numeric(p$consumption_pc_adj), w = as.numeric(p$weight * p$hh_size),
                cell = paste(as.numeric(p$state), as.numeric(p$urban)), size = as.numeric(p$hh_size), age = as.numeric(p$hh_head_age))
f1 <- list.files(file.path(run, "data"), pattern = "^Imputed_PLFS_.*_match\\.dta$", full.names = TRUE)[1]
t1 <- read_dta(f1); P$lr <- log(as.numeric(t1$mpce_sp_def_ind)[match(P$hhid, as.character(t1$hhid))] / P$a)
mt$rec_hhid <- as.character(mt$rec_hhid); mt$don_hhid <- as.character(mt$don_hhid)
ir <- match(mt$rec_hhid, P$hhid); id <- match(mt$don_hhid, P$hhid)
mt$w <- P$w[ir]; mt$cell <- P$cell[ir]
mt$lr_rec <- P$lr[ir]; mt$lr_don <- P$lr[id]
mt <- mt[is.finite(mt$lr_rec) & is.finite(mt$lr_don) & !is.na(mt$w), ]
wm <- function(x, w) sum(w * x) / sum(w)
mt$off <- 100 * (mt$don_pct - mt$rec_pct)
mt$dec <- pmin(floor(mt$rec_pct * 10) + 1, 10)

# local slopes among donors (all households of the donor half, from the matches' donor list)
D <- P[P$hhid %in% unique(mt$don_hhid) & is.finite(P$lr), ]
D$pct <- NA
for (idx in split(seq_len(nrow(D)), D$cell)) { o <- idx[order(D$a[idx])]; cw <- cumsum(D$w[o]); D$pct[o] <- (cw - D$w[o] / 2) / sum(D$w[o]) }
D$dec <- pmin(floor(D$pct * 10) + 1, 10)
b_pct <- coef(lm(lr ~ I(100 * pct) + factor(cell), data = D))[2]                      # per percentile point
fe <- interaction(D$cell, D$dec, drop = TRUE)
b_sz <- coef(lm(lr ~ size + age + fe, data = D))[c("size", "age")]

use <- table(mt$don_hhid); top <- names(sort(use, decreasing = TRUE))[seq_len(ceiling(0.05 * length(use)))]
near <- abs(mt$off) < 0.2
res <- data.frame(
  total_gap_pct = 100 * (wm(mt$lr_don, mt$w) - wm(mt$lr_rec, mt$w)),
  mean_rank_offset_pts = wm(mt$off, mt$w),
  slope_logratio_per_pct_pt = unname(b_pct),
  gap_from_rank_offset_pct = 100 * unname(b_pct) * wm(mt$off, mt$w),
  mean_size_diff = wm(mt$don_size - mt$rec_size, mt$w), mean_age_diff = wm(mt$don_age - mt$rec_age, mt$w),
  gap_from_size_age_pct = 100 * sum(b_sz * c(wm(mt$don_size - mt$rec_size, mt$w), wm(mt$don_age - mt$rec_age, mt$w))),
  mean_pred_pct_diff_pts = if (all(is.na(mt$don_pred_pct))) NA else 100 * wm(mt$don_pred_pct - mt$rec_pred_pct, mt$w),
  donors_used_share = length(use) / nrow(D), max_uses_per_sim = max(use) / max(mt$sim),
  weight_share_top5pct_donors = 100 * sum(mt$w[mt$don_hhid %in% top]) / sum(mt$w),
  gap_near_exact_rank_pct = 100 * (wm(mt$lr_don[near], mt$w[near]) - wm(mt$lr_rec[near], mt$w[near])),
  gap_other_pct = 100 * (wm(mt$lr_don[!near], mt$w[!near]) - wm(mt$lr_rec[!near], mt$w[!near])),
  share_near_exact = 100 * sum(mt$w[near]) / sum(mt$w))
by_dec <- sapply(1:10, function(k) { i <- mt$dec == k; c(gap = 100 * (wm(mt$lr_don[i], mt$w[i]) - wm(mt$lr_rec[i], mt$w[i])), offset = wm(mt$off[i], mt$w[i])) })
colnames(by_dec) <- paste0("dec", 1:10)
out <- cbind(res, t(setNames(round(by_dec["gap", ], 2), paste0("gap_dec", 1:10))), t(setNames(round(by_dec["offset", ], 3), paste0("offset_dec", 1:10))))
out <- as.data.frame(lapply(out, function(x) if (is.numeric(x)) round(x, 4) else x))
write.csv(out, file.path(review, "diag_match.csv"), row.names = FALSE)
print(t(out))
