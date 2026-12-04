### Convergence: how many simulations are enough?
### For subsets of m of the simulations of this run, recompute the estimate many times
### (random subsets, seeded) and compare its spread (Monte Carlo error) with the sampling error.
### Running more simulations adds little once the Monte Carlo error is small relative to the
### sampling error.
###
###   Stage 1: the ensemble picks, by state x sector, the simulation closest to the HCES
###            (Wasserstein). With m simulations it picks among m.  ─► PLFS anchor-year poverty, Gini
###   Stage 2: the ensemble is the per-household median (use_stat) across simulations. With m
###            simulations, the median of m.                                     ─► poverty, Gini of each Stage 2 year
###
###   ─► tables/convergence_detail.csv  (stage, year, measure, m: mean, MC sd, sampling se, ratio)
###      tables/convergence_summary.csv (smallest m with ratio < 1 and < 0.5)
###      figures/convergence.png
###
### Reading the ratio (Monte Carlo sd / sampling se): < 1 = the simulation noise is smaller than
### the survey's own sampling error; < 0.5 = it is small (it adds under 12% to the total error).
### Only m up to half the simulations run are evaluated: closer to the total, the subsets overlap
### too much and the spread is underestimated.
### Called by RUN_S2S.R after Stage 2 when run_convergence = TRUE. Uses objects of 02 and 04.

n_rep <- 20                              # random subsets per m
set.seed(seed)

lines_pov <- c(lic = lic, lmic = lmic, umic = umic)
pov_stats <- function(w, wt) {
  x <- w * (12/365) / cpi21 / icp21
  c(sapply(lines_pov, function(l) sum(wt * (x < l)) / sum(wt)),
    gini = dineq::gini.wtd(w, wt))
}
# the Stage 2 ensemble statistic of 08 (use_stat in RUN_S2S.R)
row_stat <- function(M) {
  if (use_stat == "median") {
    if (requireNamespace("matrixStats", quietly = TRUE)) matrixStats::rowMedians(M, na.rm = TRUE)
    else apply(M, 1, median, na.rm = TRUE)
  } else if (use_stat == "mean") rowMeans(M, na.rm = TRUE)
  else { M[M <= 0] <- NA; exp(rowMeans(log(M), na.rm = TRUE)) }
}
grid_m <- function(n, g) sort(unique(g[g <= floor(n / 2)]))

results <- list()

#===============================================================================
# Stage 1 (anchor year)
#===============================================================================
message("Convergence, Stage 1 ...")
keys <- names(sim_data_match)[vapply(sim_data_match, nrow, 1L) > 0]
# numbered simulations only (03 also adds the mean, median and geometric-mean vectors as columns)
sim_cols <- grep("^mpce_sp_def_ind_[0-9]+$", colnames(sim_data_match[[keys[1]]]))
n1 <- length(sim_cols)
# distance of every simulation to the HCES, by cell (as in 04)
D <- sapply(keys, function(k) {
  M <- sim_data_match[[k]][, sim_cols, drop = FALSE]
  apply(M, 2, function(p) transport::wasserstein1d(original_data[[k]], p))
})                                         # n1 x cells
# receiver weights (Stage 1 PLFS, as in 02)
rec1 <- haven::read_dta(file.path(harmonized_path, plfs_s1_file))
rec1 <- data.frame(hhid = as.character(rec1$hhid), pop_wgt = rec1$hh_size * rec1$hhwt)
hh_all <- unlist(hhid_match[keys], use.names = FALSE)
wt1 <- rec1$pop_wgt[match(as.character(hh_all), rec1$hhid)]

stage1_estimate <- function(S) {
  w <- unlist(lapply(seq_along(keys), function(i) {
    k <- keys[i]
    j <- S[which.min(D[S, i])]
    sim_data_match[[k]][, sim_cols[j]]
  }), use.names = FALSE)
  ok <- !is.na(w) & !is.na(wt1)
  pov_stats(w[ok], wt1[ok])
}
full1 <- stage1_estimate(seq_len(n1))
# sampling error with all simulations (design as in 05: ids = ~1, pop_wgt)
w_full <- unlist(lapply(seq_along(keys), function(i)
  sim_data_match[[keys[i]]][, sim_cols[which.min(D[, i])]]), use.names = FALSE)
d1 <- data.frame(w = w_full, wt = wt1)
d1 <- d1[!is.na(d1$w) & !is.na(d1$wt), ]
x1 <- d1$w * (12/365) / cpi21 / icp21
des1 <- survey::svydesign(ids = ~1, weights = ~wt,
                          data = data.frame(wt = d1$wt, lic = as.numeric(x1 < lic),
                                            lmic = as.numeric(x1 < lmic), umic = as.numeric(x1 < umic)))
se1 <- c(survey::SE(survey::svymean(~lic + lmic + umic, des1)), gini = NA)
names(se1) <- names(full1)

for (m in grid_m(n1, c(5, 10, 20, 50, 100, 200, 500))) {
  est <- t(replicate(n_rep, stage1_estimate(sample.int(n1, m))))
  results[[length(results) + 1]] <- data.frame(
    stage = 1, year = anchor_year, measure = colnames(est), m = m, n_sims_run = n1,
    mean = colMeans(est), mc_sd = apply(est, 2, sd), sampling_se = se1[colnames(est)],
    estimate_all_sims = full1[colnames(est)])
}

#===============================================================================
# Stage 2 (each Stage 2 year)
#===============================================================================
if (length(stage2_years) > 0) {
  for (year in stage2_years) {
    message("Convergence, Stage 2, ", year, " ...")
    df <- readRDS(file.path(run_path, "data", paste0("Simulations_model_", use_mod, "_", year, ".rds")))
    rec <- haven::read_dta(file.path(harmonized_path, sprintf(plfs_s2_file, year)))
    rec$pop_wgt <- rec$weight * rec$hh_size
    rec <- rec[match(as.character(df$hhid), as.character(rec$hhid)), ]
    M <- as.matrix(df[, 2:(nsim2 + 1)])
    ok <- !is.na(rec$pop_wgt)
    M <- M[ok, , drop = FALSE]
    rec <- rec[ok, ]
    n2 <- ncol(M)
    est_m <- function(S) {
      w <- row_stat(M[, S, drop = FALSE])
      k <- !is.na(w)
      pov_stats(w[k], rec$pop_wgt[k])
    }
    full2 <- est_m(seq_len(n2))
    # sampling error with all simulations (design as in 08)
    w <- row_stat(M)
    x <- w * (12/365) / cpi21 / icp21
    des2 <- survey::svydesign(ids = ~hhid, strata = ~strata, weights = ~pop_wgt,
                              data = data.frame(hhid = rec$hhid, strata = rec$strata, pop_wgt = rec$pop_wgt,
                                                lic = as.numeric(x < lic), lmic = as.numeric(x < lmic),
                                                umic = as.numeric(x < umic))[!is.na(w), ])
    se2 <- c(survey::SE(survey::svymean(~lic + lmic + umic, des2)), gini = NA)
    names(se2) <- names(full2)
    for (m in grid_m(n2, c(2, 5, 10, 20, 30, 50))) {
      est <- t(replicate(n_rep, est_m(sample.int(n2, m))))
      results[[length(results) + 1]] <- data.frame(
        stage = 2, year = year, measure = colnames(est), m = m, n_sims_run = n2,
        mean = colMeans(est), mc_sd = apply(est, 2, sd), sampling_se = se2[colnames(est)],
        estimate_all_sims = full2[colnames(est)])
    }
  }
}

#===============================================================================
# Tables and figure
#===============================================================================
conv <- do.call(rbind, results)
rownames(conv) <- NULL
conv$ratio <- conv$mc_sd / conv$sampling_se
write.csv(conv, file.path(run_path, "tables", "convergence_detail.csv"), row.names = FALSE)

first_m <- function(d, thr) {
  r <- d$m[!is.na(d$ratio) & d$ratio < thr]
  if (length(r)) min(r) else NA
}
summ <- do.call(rbind, lapply(split(conv, list(conv$stage, conv$year, conv$measure), drop = TRUE), function(d)
  data.frame(stage = d$stage[1], year = d$year[1], measure = d$measure[1], n_sims_run = d$n_sims_run[1],
             max_m_evaluated = max(d$m),
             m_ratio_below_1 = first_m(d, 1), m_ratio_below_0.5 = first_m(d, 0.5),
             mc_sd_at_20 = if (any(d$m == 20)) d$mc_sd[d$m == 20] else NA)))
summ <- summ[order(summ$stage, summ$year, summ$measure), ]
write.csv(summ, file.path(run_path, "tables", "convergence_summary.csv"), row.names = FALSE)

pov <- subset(conv, measure != "gini")
pov$line <- factor(pov$measure, levels = c("lic", "lmic", "umic"), labels = c("$3.00", "$4.20", "$8.30"))
p <- ggplot(pov, aes(x = m, y = ratio, colour = line)) +
  geom_hline(yintercept = 1, linetype = "dashed") +
  geom_hline(yintercept = 0.5, linetype = "dotted") +
  geom_line() + geom_point() +
  scale_x_log10() +
  facet_wrap(~ paste0("Stage ", stage, ": ", year)) +
  labs(x = "Number of simulations (log scale)", y = "Monte Carlo sd / sampling se",
       colour = "Poverty line",
       title = "How many simulations are enough?",
       subtitle = "Below 1: simulation noise smaller than sampling error; below 0.5: small") +
  theme_minimal(base_size = 10)
ggsave(file.path(run_path, "figures", "convergence.png"), p, width = 24, height = 14, units = "cm")

print(summ)
cat("convergence: tables/convergence_summary.csv", file = run_log, sep = "\n", append = TRUE)
message("Convergence done: tables/convergence_summary.csv, figures/convergence.png")
