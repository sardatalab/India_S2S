### =============================================================================
### Diagnostics for V9 near the $4.20 line (12-17). No new imputation: reads runs already made.
###
### A. Is the steep 2017-2022 fall at $4.20 a V9 error or a feature of the PLFS-only benchmark?
###    PLFS-only applies fixed lines to the short answer, whose distribution is wider than welfare (Gini ~28
###    vs ~22), so the same growth moves fewer people across a line. Growth-incidence benchmark: take the
###    growth of the short answer at each percentile p between the anchor (2023-24) and year y, apply it to
###    the anchor welfare (Stage 1) at the same percentile: Q_y(p) = Q_welfare,2023(p) x Q_abbr,y(p) / Q_abbr,2023(p).
###    Also a uniform benchmark (mean growth of the short answer applied to everyone).
###    Compared with V9 (BC_S8br) and PLFS-only, from stage2_backcast_fy2023_summary_v2.csv.
### B. Where does V9's level error come from? In each hold-out (2023-24, CY2023, 2022-23), the gap between
###    the version's and the truth's log welfare at each percentile 1-60, averaged over the 20 simulations,
###    with the percentile of each poverty line marked. V7 and V5 for comparison (2023-24).
### Output (aggregates only): checks/tests/diag420_growth.csv, diag420_local.csv, diag420_local.png
### HOW TO RUN: fresh R session, Source. A few minutes.
### =============================================================================
library(haven); library(ggplot2)
repo        <- "C:/Users/wb587758/WBG_DEV/Github/India_S2S"
output_root <- "C:/Users/wb587758/S2S_runs"
review      <- "C:/Users/wb587758/OneDrive - WBG/IND/S2S/checks/tests"
local_root  <- "C:/Users/wb587758/S2S_local/IND"

# settings of an exercise (sections 1-3 of RUN_S2S.R), in their own environment
settings <- function(ex) {
  src <- readLines(file.path(repo, "RUN_S2S.R"))
  src <- sub('^exercise <- .*', paste0('exercise <- "', ex, '"'), src)
  e <- new.env(); eval(parse(text = src[1:(grep("^find_repo", src) - 1)]), envir = e)
  if (dir.exists(file.path(local_root, "harmonized"))) e$s2s_root <- local_root
  e
}
wq <- function(x, w, p) { k <- !is.na(x) & !is.na(w) & w > 0; x <- x[k]; w <- w[k]; o <- order(x); cw <- cumsum(w[o]) / sum(w)
                          x[o][pmin(findInterval(p, cw) + 1, length(x))] }
share_below <- function(x, w, z) { k <- !is.na(x) & !is.na(w); 100 * sum(w[k] * (x[k] < z)) / sum(w[k]) }
find_run <- function(label, ex) {
  d <- list.dirs(file.path(output_root, ex), recursive = FALSE)
  d <- d[grepl(paste0("_", label, "$"), basename(d)) & dir.exists(file.path(d, "data"))]
  if (!length(d)) { message("  no run folder for ", label, " in ", ex); return(NA) }
  sort(d, decreasing = TRUE)[1]
}

#--- A. growth-incidence benchmark for the backcast ---------------------------
s23 <- settings("fy2023")
ppp23 <- function(w) w * (12/365) / s23$cpi21 / s23$icp21
lines23 <- c(lic = s23$lic, lmic = s23$lmic, umic = s23$umic)
harm_bc <- file.path(output_root, "harmonized_backcast_fy2023")
rdp <- function(y) { p <- read_dta(file.path(harm_bc, sprintf(s23$plfs_s2_file, y)))
  data.frame(hhid = as.character(p$hhid), a = as.numeric(p$consumption_pc_adj), w = as.numeric(p$weight * p$hh_size)) }
pA <- rdp(2023)
st1 <- read_dta(file.path(s23$s2s_root, "output/fy2023/2026-11-29_1441_100x0/data/Imputed_PLFS_23_match.dta"))
pA$y <- as.numeric(st1$mpce_sp_def_ind)[match(pA$hhid, as.character(st1$hhid))]
ps <- seq(0.0005, 0.9995, by = 0.001)
QyA <- wq(pA$y, pA$w, ps); QaA <- wq(pA$a, pA$w, ps)
bc <- read.csv(file.path(review, "stage2_backcast_fy2023_summary_v2.csv"))
bc <- bc[bc$variant == "BC_S8br", ]
growth <- do.call(rbind, lapply(2017:2022, function(y) {
  pT <- rdp(y)
  QaT <- wq(pT$a, pT$w, ps)
  Qimp <- QyA * QaT / QaA                                               # growth incidence applied at each percentile
  unif <- weighted.mean(pT$a, pT$w, na.rm = TRUE) / weighted.mean(pA$a, pA$w, na.rm = TRUE)
  do.call(rbind, lapply(names(lines23), function(l) {
    b <- bc[bc$year == y & bc$line == l, ]
    data.frame(year = y, line = l,
               growth_incidence = 100 * mean(ppp23(Qimp) < lines23[[l]]),
               uniform_growth = share_below(ppp23(pA$y * unif), pA$w, lines23[[l]]),
               v9 = if (nrow(b)) b$ensemble_vector else NA, plfs_only = if (nrow(b)) b$plfs_only else NA)
  }))
}))
anchor <- data.frame(year = 2023, line = names(lines23), growth_incidence = sapply(lines23, function(z) share_below(ppp23(pA$y), pA$w, z)),
                     uniform_growth = NA, v9 = NA, plfs_only = NA)
growth <- rbind(growth, anchor)
ch <- do.call(rbind, lapply(names(lines23), function(l) { g <- growth[growth$line == l, ]
  a <- g[g$year == 2017, ]; b <- g[g$year == 2022, ]
  data.frame(year = "change 2017-2022", line = l, growth_incidence = b$growth_incidence - a$growth_incidence,
             uniform_growth = b$uniform_growth - a$uniform_growth, v9 = b$v9 - a$v9, plfs_only = b$plfs_only - a$plfs_only) }))
growth <- rbind(growth, ch)
num <- sapply(growth, is.numeric); growth[num] <- lapply(growth[num], round, 2)
write.csv(growth, file.path(review, "diag420_growth.csv"), row.names = FALSE)
message("A. Growth-incidence benchmark (poverty %, 2017-2022 change in the last rows):"); print(growth)

#--- B. local error by percentile in the hold-outs -----------------------------
pl <- seq(0.01, 0.60, by = 0.01)
local_err <- function(run, harm_file, s, tag, version) {
  if (is.na(run)) return(NULL)
  sim <- readRDS(file.path(run, "data", paste0("Simulations_model_match_", s$anchor_year, ".rds"))); sim$hhid <- as.character(sim$hhid)
  M <- as.matrix(sim[, -1][sapply(sim[, -1], is.numeric)])
  f1 <- list.files(file.path(run, "data"), pattern = "^Imputed_PLFS_.*_match\\.dta$", full.names = TRUE)[1]
  t1 <- read_dta(f1); p <- read_dta(harm_file)
  w <- as.numeric(p$weight * p$hh_size)[match(sim$hhid, as.character(p$hhid))]
  tr <- as.numeric(t1$mpce_sp_def_ind)[match(sim$hhid, as.character(t1$hhid))]
  k <- !is.na(w) & !is.na(tr) & rowSums(!is.na(M)) > 0; w <- w[k]; tr <- tr[k]; M <- M[k, , drop = FALSE]
  qt <- wq(tr, w, pl)
  gap <- rowMeans(sapply(seq_len(ncol(M)), function(j) log(wq(M[, j], w, pl)) - log(qt)))
  ppp <- function(x) x * (12/365) / s$cpi21 / s$icp21
  pline <- sapply(c(s$lic, s$lmic, s$umic), function(z) share_below(ppp(tr), w, z))
  data.frame(holdout = tag, version = version, p = 100 * pl, log_gap = round(gap, 4),
             p_line_300 = round(pline[1], 1), p_line_420 = round(pline[2], 1))
}
s22 <- settings("fy2022_backcast"); scy <- settings("cy2023_forward")
loc <- rbind(
  local_err(find_run("B_S8ba", "fy2023"), file.path(output_root, "harmonized_backward", sprintf(s23$plfs_s2_file, 2023)), s23, "2023-24", "V9"),
  local_err(find_run("B_S5oa", "fy2023"), file.path(output_root, "harmonized_backward", sprintf(s23$plfs_s2_file, 2023)), s23, "2023-24", "V7"),
  local_err(find_run("B_S5a",  "fy2023"), file.path(output_root, "harmonized_backward", sprintf(s23$plfs_s2_file, 2023)), s23, "2023-24", "V5"),
  local_err(find_run("S8ba", "cy2023_forward"), file.path(scy$s2s_root, "harmonized", scy$harmonized_folder, sprintf(scy$plfs_s2_file, 2023)), scy, "CY2023", "V9"),
  local_err(find_run("F_S8ba", "fy2022_backcast"), file.path(output_root, "harmonized_forward", sprintf(s22$plfs_s2_file, 2022)), s22, "2022-23", "V9"))
write.csv(loc, file.path(review, "diag420_local.csv"), row.names = FALSE)
try({
  vl <- unique(loc[, c("holdout", "p_line_420")])
  g <- ggplot(loc, aes(p, 100 * log_gap, colour = version)) + geom_hline(yintercept = 0, colour = "grey50") +
    geom_vline(data = vl, aes(xintercept = p_line_420), linetype = 2, colour = "#B3261E") + geom_line(linewidth = 0.9) +
    facet_wrap(~ holdout, ncol = 3) + labs(x = "Percentile of welfare", y = "Version minus truth, log points x 100",
    title = "Where the level error sits: gap by percentile in each hold-out (dashed: $4.20 line)") + theme_minimal(base_size = 11)
  ggsave(file.path(review, "diag420_local.png"), g, width = 12, height = 4.5, dpi = 150)
})
message("B. Local gaps written: ", file.path(review, "diag420_local.csv"))
print(aggregate(log_gap ~ holdout + version, data = loc[loc$p >= 10 & loc$p <= 30, ], FUN = function(x) round(100 * mean(x), 2)))
