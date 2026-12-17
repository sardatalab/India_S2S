### =============================================================================
### Confidence intervals for the Stage 2 versions (V0, V3, V4, V5, V6, V7)
### Reads the runs already made (no new imputation) and combines, for each statistic,
###   - sampling variance: survey design of the PLFS (strata, PSU if the file has one), and
###   - imputation variance: the spread across the 20 Stage 2 simulations,
### with Rubin's rules: T = Ubar + (1 + 1/m) B; 95% interval with Rubin's degrees of freedom.
### Stage 1 is held fixed (its own uncertainty is not included).
###
### Checks covered (the numbers on the slides):
###   1. Hold-out 2023-24 (tests/stage2_two_anchors.R, backward part a): level error = version - truth,
###      truth = the held-out half's Stage 1 consumption, on the same households (paired).
###   2. Backcast 2017-18 .. 2022-23 (tests/stage2_backcast_fy2023.R): poverty by year, the 2017 -> 2022
###      change, and "trend kept" = version's change / PLFS-only's change (same households, so paired).
### For V7 (one representative simulation) it reports both the representative value (variance U + B,
### one imputation) and the multiple-imputation estimate over the 20 simulations.
###
### Output: checks/tests/stage2_ci_summary.csv. Aggregates only; microdata stay on this machine.
### HOW TO RUN: fresh R session, Source. Edit `runs` if a label points to the wrong run folder.
### =============================================================================

#--- Settings of the fy2023 exercise (sections 1-3 of RUN_S2S.R, nothing is run)
src <- readLines("C:/Users/wb587758/WBG_DEV/Github/India_S2S/RUN_S2S.R")
src <- sub('^exercise <- .*', 'exercise <- "fy2023"', src)
eval(parse(text = src[1:(grep("^find_repo", src) - 1)]))
.local_root <- "C:/Users/wb587758/S2S_local/IND"                  # local mirror, as in the drivers
if (dir.exists(file.path(.local_root, "harmonized"))) s2s_root <- .local_root
library(survey); library(haven)
options(survey.lonely.psu = "adjust")

output_root <- "C:/Users/wb587758/S2S_runs"
review      <- "C:/Users/wb587758/OneDrive - WBG/IND/S2S/checks/tests"
out_file    <- file.path(review, "stage2_ci_summary.csv")
harm_bc     <- file.path(output_root, "harmonized_backcast_fy2023")   # copies made by the backcast driver
harm_ho     <- file.path(output_root, "harmonized_backward")          # copies made by the two-anchor driver
years_bc    <- 2017:2022
lines_pov   <- c(lic = lic, lmic = lmic, umic = umic)
ppp <- function(w) w * (12/365) / cpi21 / icp21

# version name -> run label (the latest run folder whose name ends in _<label> is used)
runs <- list(
  holdout  = c(V0 = "B_V0a", V3 = "B_S3a", V4 = "B_S4a", V5 = "B_S5a", V6 = "B_S5ia", V7 = "B_S5oa", V8 = "B_S8aa", V9 = "B_S8ba", V9_bw1 = "B_S8ba1", V9_bw5 = "B_S8ba5", V10 = "B_S10a"),
  backcast = c(V0 = "BC_V0", V3 = "BC_S3", V4 = "BC_S4", V5 = "BC_S5", V7 = "BC_S5or", V8 = "BC_S8ar", V9 = "BC_S8br", V10 = "BC_S10r")
)

#--- helpers ------------------------------------------------------------------
all_runs <- unlist(lapply(list.dirs(output_root, recursive = FALSE), list.dirs, recursive = FALSE))
find_run <- function(label) {
  d <- all_runs[grepl(paste0("_", label, "$"), basename(all_runs)) & dir.exists(file.path(all_runs, "data"))]
  if (!length(d)) { message("  no run folder for ", label, " under ", output_root); return(NA) }
  d <- sort(d, decreasing = TRUE)[1]; message("  ", label, ": ", d); d
}
read_sims <- function(run, y) {
  s <- readRDS(file.path(run, "data", paste0("Simulations_model_", use_mod, "_", y, ".rds")))
  s$hhid <- as.character(s$hhid); s
}
read_plfs <- function(path, y) {
  p <- read_dta(file.path(path, sprintf(plfs_s2_file, y)))
  psu <- intersect(c("fsu", "FSU", "psu", "PSU", "fsu_no", "fsu_id"), names(p))[1]
  if (is.na(psu)) { if (!exists(".psu_warned")) message("  no PSU variable in the PLFS file: households used as PSUs (as 08 does)"); .psu_warned <<- TRUE }
  # PLFS: `strata` is the stratum code (cols 20-21), numbered within each state, and `psu` is the FSU
  # (prep/plfs/*_PLFS_to_PLFS.do). Strata are made unique as state x sector x stratum.
  st <- paste(as.numeric(p$state), as.numeric(p$urban), as.character(p$strata))
  data.frame(hhid = as.character(p$hhid), strata = st,
             psu = if (is.na(psu)) as.character(p$hhid) else paste(st, p[[psu]]),
             pop_wgt = p$weight * p$hh_size, abbr = p$consumption_pc_adj)
}
# design estimates of a set of 0/1 columns: estimates and full covariance
dmean <- function(d, cols) {
  des <- svydesign(ids = ~psu, strata = ~strata, weights = ~pop_wgt, data = d, nest = TRUE)
  est <- svymean(make.formula(cols), des, na.rm = TRUE)
  list(b = 100 * coef(est), V = 1e4 * vcov(est))
}
rubin <- function(q, u, label) {            # q, u: per-simulation estimates and within variances
  m <- length(q); qb <- mean(q); ub <- mean(u); B <- var(q); Tv <- ub + (1 + 1/m) * B
  nu <- if (B > 0) (m - 1) * (1 + ub / ((1 + 1/m) * B))^2 else Inf
  h <- qt(.975, nu) * sqrt(Tv)
  data.frame(estimate = qb, se = sqrt(Tv), lo = qb - h, hi = qb + h, m = m,
             se_sampling = sqrt(ub), se_imputation = sqrt((1 + 1/m) * B), stat = label)
}
single <- function(q, u, j, label) {        # one imputation (representative): variance U_j + B
  B <- var(q); s <- sqrt(u[j] + B)
  data.frame(estimate = q[j], se = s, lo = q[j] - 1.96 * s, hi = q[j] + 1.96 * s, m = 1,
             se_sampling = sqrt(u[j]), se_imputation = sqrt(B), stat = label)
}
rep_sim <- function(run, y) {
  f <- file.path(run, "data", paste0("representative_simulation_", y, ".csv"))
  if (file.exists(f)) { r <- read.csv(f); which(r$chosen) } else NA
}
out <- list()
add <- function(df, ...) out[[length(out) + 1]] <<- cbind(data.frame(...), df)

#--- 1. Hold-out 2023-24: level error, paired with the truth ----------------
message("Hold-out 2023-24")
pA <- read_plfs(harm_ho, anchor_year)
for (v in names(runs$holdout)) {
  run <- find_run(runs$holdout[[v]]); if (is.na(run)) next
  s <- read_sims(run, anchor_year); M <- as.matrix(s[, -1][sapply(s[, -1], is.numeric)]); m <- ncol(M)
  f1 <- list.files(file.path(run, "data"), pattern = "^Imputed_PLFS_.*_match\\.dta$", full.names = TRUE)
  if (length(f1) != 1) stop("Expected one Imputed_PLFS_*_match.dta in ", file.path(run, "data"), ", found ", length(f1))
  st1 <- read_dta(f1)
  if (!"mpce_sp_def_ind" %in% names(st1)) stop("Stage 1 welfare not found in ", basename(f1), ": ", paste(names(st1), collapse = ", "))
  d <- pA[match(s$hhid, pA$hhid), ]
  d$truth <- as.numeric(st1$mpce_sp_def_ind)[match(s$hhid, as.character(st1$hhid))]
  k <- !is.na(d$pop_wgt) & !is.na(d$truth) & rowSums(!is.na(M)) > 0; d <- d[k, ]; M <- M[k, , drop = FALSE]
  for (l in names(lines_pov)) {
    d$t <- as.numeric(ppp(d$truth) < lines_pov[[l]])
    cols <- paste0("e", seq_len(m))
    for (j in seq_len(m)) d[[cols[j]]] <- as.numeric(ppp(M[, j]) < lines_pov[[l]]) - d$t   # paired difference
    e <- dmean(d, cols); tr <- dmean(d, "t")
    add(rubin(e$b, diag(e$V), "level error, MI over simulations"), check = "holdout_2023", version = v, run = basename(run),
        year = anchor_year, line = l, truth = tr$b[1])
  }
}

#--- 2. Backcast: levels by year, change 2017 -> 2022, trend kept -----------
message("Backcast 2017-18 .. 2022-23")
tA <- read.csv(file.path(s2s_root, "output/fy2023/2026-11-29_1441_100x0", "tables", "table 2 poverty.csv"))
hcesA <- unlist(tA[tA$survey == "HCES", c("povlic", "povlmic", "povumic")])
pAbc <- read_plfs(harm_bc, anchor_year)
wq <- function(x, w, p) { k <- !is.na(x) & !is.na(w); x <- x[k]; w <- w[k]; o <- order(x); cw <- cumsum(w[o]) / sum(w)
                          x[o][sapply(p, function(q) which(cw >= q)[1])] }
endo <- setNames(wq(pAbc$abbr, pAbc$pop_wgt, hcesA), names(lines_pov))   # PLFS-only lines (held fixed)
plfs_y <- lapply(setNames(years_bc, years_bc), function(y) read_plfs(harm_bc, y))
# Uncertainty of the PLFS-only lines (12-17): they are estimated from the 2023-24 PLFS, so bootstrap its sampling
# units within strata (B = 200), recompute the lines (HCES rates held fixed) and the PLFS-only rate in each year
B_lines <- 200; set.seed(20261217)
d0 <- pAbc[!is.na(pAbc$abbr) & !is.na(pAbc$pop_wgt), ]
us <- unique(d0[, c("strata", "psu")]); us_by <- split(us$psu, us$strata)
endo_b <- t(sapply(seq_len(B_lines), function(b) {
  cnt <- unlist(unname(lapply(us_by, function(p) { s <- table(factor(sample(p, length(p), replace = TRUE), levels = p)); setNames(as.numeric(s), p) })))
  wq(d0$abbr, d0$pop_wgt * cnt[d0$psu], hcesA)
}))
colnames(endo_b) <- names(lines_pov)
po_line <- lapply(plfs_y, function(d) { k <- !is.na(d$abbr) & !is.na(d$pop_wgt); x <- d$abbr[k]; w <- d$pop_wgt[k]
  o <- order(x); x <- x[o]; cw <- cumsum(w[o]) / sum(w)
  sapply(names(lines_pov), function(l) 100 * c(0, cw)[findInterval(endo_b[, l], x, left.open = TRUE) + 1]) })
message("PLFS-only lines bootstrapped (", B_lines, " replicates): SD of the 2017 rate by line ",
        paste(round(apply(po_line[[1]], 2, sd), 2), collapse = " / "))
for (v in names(runs$backcast)) {
  run <- find_run(runs$backcast[[v]]); if (is.na(run)) next
  per <- list()                                    # per year and line: per-sim estimates, variances, cov with PLFS-only
  for (y in years_bc) {
    s <- read_sims(run, y); M <- as.matrix(s[, -1][sapply(s[, -1], is.numeric)]); m <- ncol(M)
    d <- plfs_y[[as.character(y)]]; M <- M[match(d$hhid, s$hhid), , drop = FALSE]
    k <- !is.na(d$pop_wgt) & rowSums(!is.na(M)) > 0; d <- d[k, ]; M <- M[k, , drop = FALSE]
    jr <- rep_sim(run, y)
    for (l in names(lines_pov)) {
      cols <- paste0("p", seq_len(m))
      for (j in seq_len(m)) d[[cols[j]]] <- as.numeric(ppp(M[, j]) < lines_pov[[l]])
      d$po <- as.numeric(d$abbr < endo[[l]])
      e <- dmean(d, c(cols, "po"))
      q <- e$b[cols]; u <- diag(e$V)[cols]; cpo <- e$V[cols, "po"]
      per[[paste(y, l)]] <- list(q = q, u = u, po = e$b["po"], upo = e$V["po", "po"], cpo = cpo)
      add(rubin(q, u, "poverty, MI over simulations"), check = "backcast_level", version = v, run = basename(run),
          year = y, line = l, truth = NA)
      if (!is.na(jr)) add(single(q, u, jr, "poverty, representative simulation"), check = "backcast_level", version = v,
                          run = basename(run), year = y, line = l, truth = NA)
      if (v == names(runs$backcast)[1]) {
        so <- sqrt(e$V["po", "po"])
        add(data.frame(estimate = e$b["po"], se = so, lo = e$b["po"] - 1.96 * so, hi = e$b["po"] + 1.96 * so, m = NA,
                       se_sampling = so, se_imputation = 0, stat = "PLFS-only (lines held fixed)"),
            check = "backcast_level", version = "PLFS-only", run = "", year = y, line = l, truth = NA)
        st <- sqrt(so^2 + var(po_line[[as.character(y)]][, l]))
        add(data.frame(estimate = e$b["po"], se = st, lo = e$b["po"] - 1.96 * st, hi = e$b["po"] + 1.96 * st, m = NA,
                       se_sampling = st, se_imputation = 0, stat = "PLFS-only (with line uncertainty)"),
            check = "backcast_level", version = "PLFS-only", run = "", year = y, line = l, truth = NA)
      }
    }
  }
  # change 2017 -> 2022 and trend kept; the two rounds are independent samples
  y0 <- min(years_bc); y1 <- max(years_bc)
  for (l in names(lines_pov)) {
    a <- per[[paste(y0, l)]]; b <- per[[paste(y1, l)]]
    dq <- b$q - a$q; ud <- b$u + a$u
    add(rubin(dq, ud, "change, MI over simulations"), check = "backcast_change", version = v, run = basename(run),
        year = paste(y0, y1, sep = "-"), line = l, truth = NA)
    dp <- b$po - a$po; up <- b$upo + a$upo; cdp <- b$cpo + a$cpo
    R <- 100 * dq / dp                                                  # trend kept, %
    uR <- 1e4 * (ud / dp^2 + dq^2 * up / dp^4 - 2 * dq * cdp / dp^3)    # delta method, with the covariance
    add(rubin(R, uR, "trend kept (%), MI over simulations"), check = "backcast_trend_kept", version = v,
        run = basename(run), year = paste(y0, y1, sep = "-"), line = l, truth = NA)
    vl <- var(po_line[[as.character(y1)]][, l] - po_line[[as.character(y0)]][, l])   # line uncertainty of PLFS-only's change
    add(rubin(R, uR + 1e4 * dq^2 * vl / dp^4, "trend kept (%), MI + PLFS-only line uncertainty"), check = "backcast_trend_kept",
        version = v, run = basename(run), year = paste(y0, y1, sep = "-"), line = l, truth = NA)
    jr0 <- rep_sim(run, y0); jr1 <- rep_sim(run, y1)
    if (!is.na(jr0) && !is.na(jr1)) {                                    # representative series: one draw per year
      Rr <- 100 * (b$q[jr1] - a$q[jr0]) / dp
      sR <- sqrt(uR[jr1] + var(R))
      add(data.frame(estimate = Rr, se = sR, lo = Rr - 1.96 * sR, hi = Rr + 1.96 * sR, m = 1, se_sampling = sqrt(uR[jr1]),
                     se_imputation = sd(R), stat = "trend kept (%), representative simulation"),
          check = "backcast_trend_kept", version = v, run = basename(run), year = paste(y0, y1, sep = "-"), line = l, truth = NA)
    }
  }
}

res <- do.call(rbind, out); row.names(res) <- NULL
num <- sapply(res, is.numeric); res[num] <- lapply(res[num], round, 3)
write.csv(res, out_file, row.names = FALSE)
message("Done: ", out_file)
print(res[res$line == "lic", c("check", "version", "year", "stat", "estimate", "lo", "hi", "se_sampling", "se_imputation")])
