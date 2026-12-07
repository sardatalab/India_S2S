### The checks of the July 2025 note that the run's figures do not already cover
### (Fernandez and Olivieri, "Evolution of Post-2011 Poverty in India"). They are computed from
### the files a finished run has saved, so nothing is re-simulated. Each check runs on its own:
### if one fails, the others still run.
###
###   A. Table A2  abbreviated consumption by PLFS round (mean, p25, p50, p75)
###   B. Figure 5  urban population share by PLFS round
###   C. Table C1  ratio (imputed / abbreviated consumption) by round: the anchor-year donor
###                vs each Stage 2 year ("the algorithm reproduces the ratio distribution")
###   D. Fig C1/C2 the Stage 2 ensemble with median (baseline), geometric mean, arithmetic mean
###   E. Fig C4    MI-style 95% precision intervals: T = W + (1 + 1/m) B, centred on the median rate
###   F. Annex D   S2S trend vs PLFS-only trend (endogenous lines), year by year: same direction?
###   G. Fig 1/2, 11  profile of the population and of the poor ($4.20) in HCES vs imputed PLFS,
###                anchor year (variables found in both files)
###
###   -> tables/note_check_A_abbr.csv ... note_check_G_profile.csv; a summary in the console and run_log
###
### Not covered here (they need new estimations or outside data): Fig C3 (bridge trained on
### abbreviated consumption), Fig C5 (one-shot imputation), Fig B2/Table B1 (XGBoost),
### Fig 15 and D3 (national accounts, unemployment, PIP).
### Called by RUN_S2S.R after Stage 2 when run_note_checks = TRUE. To run it on an earlier run, in a
### session where sections 1-3 of RUN_S2S.R have been run: run_path <- "<the run folder>", then source it.

if (!exists("run_path")) stop("Set run_path to the run folder (and run sections 1-3 of RUN_S2S.R)")
tab_out <- function(x, name) write.csv(x, file.path(run_path, "tables", paste0("note_check_", name, ".csv")),
                                       row.names = FALSE)
wq <- function(x, w, p) {                       # weighted quantile
  o <- order(x); x <- x[o]; w <- w[o]; cw <- cumsum(w) / sum(w)
  sapply(p, function(q) x[which(cw >= q)[1]])
}
wstats <- function(x, w) {
  k <- !is.na(x) & !is.na(w); x <- x[k]; w <- w[k]
  c(mean = sum(w * x) / sum(w), setNames(wq(x, w, c(.25, .5, .75)), c("p25", "p50", "p75")))
}
ppp <- function(w) w * (12/365) / cpi21 / icp21
geo <- function(x, na.rm = TRUE) { x <- x[!is.na(x) & x > 0]; exp(mean(log(x))) }
plfs_years <- sort(unique(c(anchor_year, stage2_years)))
read_plfs <- function(y) {
  d <- haven::read_dta(file.path(harmonized_path, sprintf(plfs_s2_file, y)))
  d$pop_wgt <- d$weight * d$hh_size
  d$hhid <- as.character(d$hhid)
  d
}
read_sims <- function(y) {
  s <- readRDS(file.path(run_path, "data", paste0("Simulations_model_", use_mod, "_", y, ".rds")))
  s$hhid <- as.character(s$hhid)
  s
}
summary_lines <- c()
check <- function(label, expr) {
  r <- tryCatch({ expr; "ok" }, error = function(e) paste("FAILED:", conditionMessage(e)))
  message("Note check ", label, ": ", r)
  summary_lines <<- c(summary_lines, paste0("  ", label, ": ", r))
}

#--- A and B: abbreviated consumption and urban share by round
check("A/B abbreviated consumption, urban share", {
  ab <- do.call(rbind, lapply(plfs_years, function(y) {
    d <- read_plfs(y)
    data.frame(year = y, t(wstats(d$consumption_pc_adj, d$pop_wgt)),
               urban_share = sum(d$pop_wgt * (d$urban == 1), na.rm = TRUE) / sum(d$pop_wgt, na.rm = TRUE))
  }))
  tab_out(ab, "A_abbr_B_urban")
  print(ab)
})

#--- C: ratio by round (anchor donor vs Stage 2 years, median ensemble)
check("C ratio by round", {
  imp <- haven::read_dta(file.path(run_path, "data", paste0("Imputed_PLFS_", yy, "_match.dta")))
  d0 <- read_plfs(anchor_year)
  d0 <- merge(d0, data.frame(hhid = as.character(imp$hhid), imp_s1 = imp$mpce_sp_def_ind), by = "hhid")
  rows <- list(data.frame(year = anchor_year, source = "anchor (Stage 1 donor)",
                          t(wstats(d0$imp_s1 / d0$consumption_pc_adj, d0$pop_wgt))))
  for (y in stage2_years) {
    d <- read_plfs(y); s <- read_sims(y)
    s$med <- apply(s[, 2:(nsim2 + 1)], 1, median, na.rm = TRUE)
    d <- merge(d, s[, c("hhid", "med")], by = "hhid")
    rows[[length(rows) + 1]] <- data.frame(year = y, source = "Stage 2 (median)",
                                           t(wstats(d$med / d$consumption_pc_adj, d$pop_wgt)))
  }
  rc <- do.call(rbind, rows); tab_out(rc, "C_ratio"); print(rc)
})

#--- D and E: ensemble alternatives; MI-style precision intervals
check("D/E ensembles and MI intervals", {
  lines_pov <- c(lic = lic, lmic = lmic, umic = umic)
  rows_d <- list(); rows_e <- list()
  for (y in stage2_years) {
    d <- read_plfs(y); s <- read_sims(y)
    s <- s[match(d$hhid, s$hhid), ]
    M <- as.matrix(s[, 2:(nsim2 + 1)])
    ok <- !is.na(d$pop_wgt) & rowSums(!is.na(M)) > 0
    d <- d[ok, ]; M <- M[ok, , drop = FALSE]
    for (st in c("median", "geometric_mean", "mean")) {
      w <- switch(st, median = apply(M, 1, median, na.rm = TRUE),
                  geometric_mean = apply(M, 1, geo), mean = rowMeans(M, na.rm = TRUE))
      k <- !is.na(w)
      rows_d[[length(rows_d) + 1]] <- data.frame(year = y, ensemble = st,
        t(sapply(lines_pov, function(l) 100 * sum(d$pop_wgt[k] * (ppp(w[k]) < l)) / sum(d$pop_wgt[k]))),
        gini = 100 * dineq::gini.wtd(w[k], d$pop_wgt[k]))
    }
    # MI-style variance, as in the note's Figure C4 (design as in 08: ids = ~hhid, strata = ~strata)
    dd <- data.frame(hhid = d$hhid, strata = d$strata, pop_wgt = d$pop_wgt, x1 = 0, x2 = 0, x3 = 0)
    des <- survey::svydesign(ids = ~hhid, strata = ~strata, weights = ~pop_wgt, data = dd)
    P <- V <- matrix(NA, ncol(M), 3)
    for (j in seq_len(ncol(M))) {
      x <- ppp(M[, j])
      des$variables$x1 <- as.numeric(x < lic); des$variables$x2 <- as.numeric(x < lmic)
      des$variables$x3 <- as.numeric(x < umic)
      e <- survey::svymean(~x1 + x2 + x3, des, na.rm = TRUE)
      P[j, ] <- coef(e); V[j, ] <- diag(vcov(e))
    }
    m <- ncol(M); W <- colMeans(V); B <- apply(P, 2, var); Tv <- W + (1 + 1/m) * B
    xm <- ppp(apply(M, 1, median, na.rm = TRUE))
    p50 <- sapply(lines_pov, function(l) sum(d$pop_wgt * (xm < l), na.rm = TRUE) / sum(d$pop_wgt[!is.na(xm)]))
    rows_e[[length(rows_e) + 1]] <- data.frame(year = y, line = names(lines_pov), rate_median = 100 * p50,
      mean_of_sim_rates = 100 * colMeans(P), se_design = 100 * sqrt(W), se_imputation = 100 * sqrt((1 + 1/m) * B),
      se_total = 100 * sqrt(Tv), ci_low = 100 * (p50 - 1.96 * sqrt(Tv)), ci_high = 100 * (p50 + 1.96 * sqrt(Tv)))
  }
  de <- do.call(rbind, rows_d); tab_out(de, "D_ensembles"); print(de)
  ee <- do.call(rbind, rows_e); tab_out(ee, "E_MI_intervals"); print(ee)
})

#--- F: S2S vs PLFS-only (endogenous lines), year-to-year direction
check("F S2S vs PLFS-only trend", {
  s2s <- read.csv(file.path(run_path, "tables", paste0("Poverty_trend_", use_mod, "_", use_stat, ".csv")))
  s2s <- subset(s2s, sect == "national")
  only <- read.csv(file.path(run_path, "tables", "Poverty_trends_only_PLFS.csv"))
  rows <- list()
  for (l in c("lic", "lmic", "umic")) {
    a <- s2s[order(s2s$year), c("year", paste0("pov", l))]; names(a)[2] <- "s2s"; a$s2s <- 100 * a$s2s
    b <- subset(only, line == paste0("pov_", l))[, c("year", "endogenous")]
    ab <- merge(a, b, by = "year"); ab <- ab[order(ab$year), ]
    n <- nrow(ab)
    rows[[l]] <- data.frame(line = l, from = ab$year[-n], to = ab$year[-1],
      s2s_change = diff(ab$s2s), plfs_only_change = diff(ab$endogenous),
      same_direction = sign(diff(ab$s2s)) == sign(diff(ab$endogenous)),
      gap_to = ab$s2s[-1] - ab$endogenous[-1])
  }
  ft <- do.call(rbind, rows); tab_out(ft, "F_trend_direction"); print(ft)
  summary_lines <<- c(summary_lines, paste0("    steps with opposite direction: ", sum(!ft$same_direction),
                                            " of ", nrow(ft)))
})

#--- G: profile of the population and of the poor, HCES vs imputed PLFS (anchor year)
check("G profile of the poor", {
  h <- haven::read_dta(file.path(harmonized_path, hces_file))
  imp <- haven::read_dta(file.path(run_path, "data", paste0("Imputed_PLFS_", yy, "_match.dta")))
  p <- haven::read_dta(file.path(harmonized_path, plfs_s1_file))      # Stage 1 receiver, as in 02
  p$hhid <- as.character(p$hhid); p$mpce_sp_def_ind <- NULL
  p <- merge(p, data.frame(hhid = as.character(imp$hhid), mpce_sp_def_ind = imp$mpce_sp_def_ind), by = "hhid")
  p$pop_wgt <- p$hhwt * p$hh_size
  vars <- intersect(names(h), names(p))
  vars <- vars[sapply(vars, function(v) is.numeric(h[[v]]) && is.numeric(p[[v]]))]
  vars <- setdiff(vars, c("hhid", "pop_wgt", "hhwt", "weight", "mpce_sp_def_ind", "state", "strata", "fsu",
                          "year", "month", grep("^state_", vars, value = TRUE)))
  prof <- function(d, sel) sapply(vars, function(v) { k <- sel & !is.na(d[[v]]) & !is.na(d$pop_wgt)
                                   sum(d$pop_wgt[k] * d[[v]][k]) / sum(d$pop_wgt[k]) })
  hp <- ppp(h$mpce_sp_def_ind) < lmic; pp <- ppp(p$mpce_sp_def_ind) < lmic
  g <- data.frame(variable = vars, hces_all = prof(h, rep(TRUE, nrow(h))), plfs_all = prof(p, rep(TRUE, nrow(p))),
                  hces_poor = prof(h, hp %in% TRUE), plfs_poor = prof(p, pp %in% TRUE))
  g$diff_all <- g$plfs_all - g$hces_all; g$diff_poor <- g$plfs_poor - g$hces_poor
  tab_out(g, "G_profile"); print(g)
})

cat(c("note checks (11_note_checks.R):", summary_lines), file = run_log, sep = "\n", append = TRUE)
message("Note checks done: tables/note_check_*.csv")
