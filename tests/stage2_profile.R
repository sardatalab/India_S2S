### =============================================================================
### Profile test for the Stage 2 versions: does each version's welfare for each household mimic HCES
### beyond the poverty rates? Reads the hold-out runs already made (2023-24, backward part a); no new
### imputation.
###
### For each version it compares the imputed welfare of the held-out households with
###   (a) the truth: their own Stage 1 welfare (Stage 2's error only), and
###   (b) HCES 2023-24 itself (total error, as in the published note's Stage 1 checks),
### using the note's validation checks plus three more:
###   note Fig 11  profile of the poor at $4.20 (radar):        stage2_profile_radar.png, _vars.csv
###   note Fig B1  poverty by state and state ranking ($4.20): stage2_profile_states.png, _states.csv
###   note Fig 9   mean log welfare by ventile
###   note Tab 2   poverty at the three lines and Gini
###   note Fig B3  correlation of imputed with abbreviated log consumption (too high = welfare is little
###                more than the short answer)
###   new          who is poor: share of the truly poor that the version also classifies as poor
###   new          rank fidelity: weighted Spearman between version and truth within state x sector
###   new          covariate structure: coefficients of log welfare on household characteristics
###                (with state effects), version vs truth
### Statistics are computed on each of the 20 simulations and averaged ("single"), and on the
### per-household median ("median", the published ensemble for V0-V6).
###
### Output (aggregates only): checks/tests/stage2_profile_summary.csv, _vars.csv, _states.csv, two PNGs.
### HOW TO RUN: fresh R session, Source. ~10-20 minutes.
### =============================================================================

src <- readLines("C:/Users/wb587758/WBG_DEV/Github/India_S2S/RUN_S2S.R")
src <- sub('^exercise <- .*', 'exercise <- "fy2023"', src)
eval(parse(text = src[1:(grep("^find_repo", src) - 1)]))
.local_root <- "C:/Users/wb587758/S2S_local/IND"
if (dir.exists(file.path(.local_root, "harmonized"))) s2s_root <- .local_root
library(haven); library(ggplot2)

output_root <- "C:/Users/wb587758/S2S_runs"
review      <- "C:/Users/wb587758/OneDrive - WBG/IND/S2S/checks/tests"
harm_ho     <- file.path(output_root, "harmonized_backward")      # copies made by the two-anchor driver
runs <- c(V0 = "B_V0a", V3 = "B_S3a", V4 = "B_S4a", V5 = "B_S5a", V6 = "B_S5ia", V7 = "B_S5oa", V8 = "B_S8aa", V9 = "B_S8ba", V10 = "B_S10a")
lines_pov <- c(lic = lic, lmic = lmic, umic = umic)
ppp <- function(w) w * (12/365) / cpi21 / icp21

#--- helpers ------------------------------------------------------------------
all_runs <- unlist(lapply(list.dirs(output_root, recursive = FALSE), list.dirs, recursive = FALSE))
find_run <- function(label) {
  d <- all_runs[grepl(paste0("_", label, "$"), basename(all_runs)) & dir.exists(file.path(all_runs, "data"))]
  if (!length(d)) { message("  no run folder for ", label); return(NA) }
  d <- sort(d, decreasing = TRUE)[1]; message("  ", label, ": ", d); d
}
wmean <- function(x, w) { k <- !is.na(x) & !is.na(w); sum(w[k] * x[k]) / sum(w[k]) }
wrank <- function(x, w) { o <- order(x); cw <- cumsum(w[o]); r <- numeric(length(x)); r[o] <- (cw - w[o] / 2) / sum(w); r }
wcor  <- function(x, y, w) { k <- !is.na(x) & !is.na(y) & !is.na(w); x <- x[k]; y <- y[k]; w <- w[k]
  mx <- sum(w * x) / sum(w); my <- sum(w * y) / sum(w)
  sum(w * (x - mx) * (y - my)) / sqrt(sum(w * (x - mx)^2) * sum(w * (y - my)^2)) }
wq <- function(x, w, p) { k <- !is.na(x) & !is.na(w); x <- x[k]; w <- w[k]; o <- order(x); cw <- cumsum(w[o]) / sum(w)
  x[o][sapply(p, function(q) which(cw >= q)[1])] }
gini <- function(x, w) { k <- !is.na(x) & !is.na(w); x <- x[k]; w <- w[k]; o <- order(x); x <- x[o]; w <- w[o]
  p <- cumsum(w) / sum(w); L <- cumsum(w * x) / sum(w * x); 100 * (1 - sum((p - c(0, head(p, -1))) * (L + c(0, head(L, -1))))) }
rates <- function(y, w) sapply(lines_pov, function(l) 100 * wmean(as.numeric(ppp(y) < l), w))
ventile_logmean <- function(y, w) { r <- wrank(y, w); v <- pmin(floor(r * 20) + 1, 20)
  sapply(1:20, function(k) wmean(log(y[v == k]), w[v == k])) }

#--- data: PLFS 2023-24 (receivers), HCES 2023-24 ------------------------------
P <- read_dta(file.path(harm_ho, sprintf(plfs_s2_file, anchor_year)))
P$hhid <- as.character(P$hhid); P$pop_wgt <- as.numeric(P$weight * P$hh_size)
pats <- c("^urban$", "^hh_size$", "^hh_head_male$", "^hh_head_(m|w|d|nm)$", "^hh_head_lit$", "^hh_head_educ0$",
          "^hh_head_educ_(pri|prc|sei|sec|ter)$", "^hh_head_(tribe|caste|back|other)$", "^hh_head_(hin|msl)$",
          "^hh_sh_female$", "^hh_sh_lit$", "^hh_sh_age", "^hh_head_wrk_", "^hh_head_ls_", "^flag3_spouse$",
          "^shr_(goodsvrs|clothing|durables)$", "^hhtype_[1-8]$", "^hh_head_age$")
vars <- unique(unlist(lapply(pats, function(p) grep(p, names(P), value = TRUE))))
vars <- vars[sapply(vars, function(v) is.numeric(P[[v]]))]
for (v in c(vars, "state", "consumption_pc_adj")) P[[v]] <- as.numeric(P[[v]])   # drop haven labels
message("Profile variables (", length(vars), "): ", paste(vars, collapse = ", "))
shares <- vars[sapply(vars, function(v) { x <- P[[v]][!is.na(P[[v]])]; length(x) && min(x) >= 0 && max(x) <= 1 })]
sdv <- sapply(vars, function(v) sqrt(wmean((P[[v]] - wmean(P[[v]], P$pop_wgt))^2, P$pop_wgt)))
reg_vars <- intersect(c("urban", "hh_size", "hh_head_male", "hh_head_age", "hh_head_lit", "hh_head_educ_pri", "hh_head_educ_prc",
                        "hh_head_educ_sei", "hh_head_educ_sec", "hh_head_educ_ter", "hh_head_tribe", "hh_head_caste", "hh_head_back",
                        "hh_head_hin", "hh_head_msl", "hh_sh_female", "hh_sh_age0_14", "hh_sh_age65plus", "hh_head_wrk_salreg",
                        "hh_head_wrk_salcas", "hh_head_wrk_self", paste0("hhtype_", 2:8)), vars)   # one left out per group

H <- tryCatch({
  h <- read_dta(file.path(harm_ho, hces_file))
  # HCES has state dummies state_1..state_37 (no state 26), as read in 02_stage1_clean.R
  sv <- setdiff(paste0("state_", 1:37), "state_26"); sv <- intersect(sv, names(h))
  st <- max.col(as.matrix(as.data.frame(lapply(h[sv], as.numeric))), ties.method = "first")
  st <- as.numeric(sub("state_", "", sv))[st]
  ur <- intersect(c("urban", "urb"), names(h))[1]
  data.frame(y = as.numeric(h$mpce_sp_def_ind), w = as.numeric(h$pop_wgt), state = st,
             urban = as.numeric(h[[ur]]), sapply(intersect(vars, names(h)), function(v) as.numeric(h[[v]])))
}, error = function(e) { message("HCES not read (", conditionMessage(e), "): comparisons with HCES skipped"); NULL })
if (!is.null(H)) H <- H[!is.na(H$y) & !is.na(H$w), ]

#--- the checks for one welfare vector ----------------------------------------
# d: receivers (profile variables, state, urban, pop_wgt, abbr, truth); y: welfare for each household
checks <- function(y, d, ref_y, ref_w, ref_d) {
  w <- d$pop_wgt
  poor <- ppp(y) < lmic; rpoor <- ppp(ref_y) < lmic
  prof <- sapply(vars, function(v) wmean(d[[v]][poor], w[poor]))
  rprof <- sapply(vars, function(v) if (v %in% names(ref_d)) wmean(ref_d[[v]][rpoor], ref_w[rpoor]) else NA)
  stp <- tapply(seq_along(y), d$state, function(i) 100 * wmean(as.numeric(poor[i]), w[i]))
  rst <- tapply(seq_along(ref_y), ref_d$state, function(i) 100 * wmean(as.numeric(rpoor[i]), ref_w[i]))
  s <- intersect(names(stp), names(rst))
  list(prof = prof, rprof = rprof, st = stp[s], rst = rst[s],
       stats = c(
         setNames(rates(y, w) - rates(ref_y, ref_w), paste0("pov_err_", names(lines_pov))),
         gini_err = gini(y, w) - gini(ref_y, ref_w),
         ventile_mae = mean(abs(ventile_logmean(y, w) - ventile_logmean(ref_y, ref_w))),
         profile_poor_mean_abs_std_diff = mean(abs(prof - rprof) / sdv, na.rm = TRUE),
         state_rank_corr = cor(stp[s], rst[s], method = "spearman"),
         state_pov_mae = mean(abs(stp[s] - rst[s]))))
}
# checks that need the same households (only against the truth)
paired <- function(y, d) {
  w <- d$pop_wgt; cell <- paste(d$state, d$urban)
  rv <- rt <- numeric(length(y))
  for (cl in unique(cell)) { i <- which(cell == cl); rv[i] <- wrank(y[i], w[i]); rt[i] <- wrank(d$truth[i], w[i]) }
  tp <- ppp(d$truth) < lmic; vp <- ppp(y) < lmic
  f <- as.formula(paste("log(yy) ~", paste(reg_vars, collapse = " + "), "+ factor(state)"))
  bv <- coef(lm(f, data = cbind(d, yy = y), weights = w))[reg_vars]
  bt <- coef(lm(f, data = cbind(d, yy = d$truth), weights = w))[reg_vars]
  list(b = bv, stats = c(
    rank_corr_within_cell = wcor(rv, rt, w),
    rank_corr_national = wcor(wrank(y, w), wrank(d$truth, w), w),
    poor_found_share = 100 * wmean(as.numeric(vp[tp]), w[tp]),            # truly poor also poor in the version
    poor_false_share = 100 * wmean(as.numeric(!tp[vp]), w[vp]),           # version's poor who are not truly poor
    corr_log_abbr = wcor(log(y), log(d$abbr), w),
    corr_log_abbr_truth = wcor(log(d$truth), log(d$abbr), w),
    coef_corr = cor(bv, bt, use = "complete.obs"),
    coef_mean_abs_diff = mean(abs(bv - bt), na.rm = TRUE)))
}

#--- run over versions ---------------------------------------------------------
summ <- list(); vtab <- list(); stab <- list()
for (v in names(runs)) {
  run <- find_run(runs[[v]]); if (is.na(run)) next
  s <- readRDS(file.path(run, "data", paste0("Simulations_model_", use_mod, "_", anchor_year, ".rds")))
  s$hhid <- as.character(s$hhid)
  M <- as.matrix(s[, -1][sapply(s[, -1], is.numeric)])
  f1 <- list.files(file.path(run, "data"), pattern = "^Imputed_PLFS_.*_match\\.dta$", full.names = TRUE)
  st1 <- read_dta(f1[1])
  d <- P[match(s$hhid, P$hhid), c("hhid", "state", "urban", "pop_wgt", "consumption_pc_adj", vars[!vars %in% "urban"])]
  d <- as.data.frame(lapply(d, function(x) if (is.numeric(x)) as.numeric(x) else x))
  names(d)[names(d) == "consumption_pc_adj"] <- "abbr"
  d$truth <- as.numeric(st1$mpce_sp_def_ind)[match(s$hhid, as.character(st1$hhid))]
  k <- !is.na(d$pop_wgt) & !is.na(d$truth) & rowSums(!is.na(M)) > 0 & d$abbr > 0
  d <- d[k, ]; M <- M[k, , drop = FALSE]; M[M <= 0] <- NA
  ens <- list(single = NULL, median = apply(M, 1, median, na.rm = TRUE))
  for (e in names(ens)) {
    ys <- if (e == "single") lapply(seq_len(ncol(M)), function(j) M[, j]) else list(ens$median)
    ys <- lapply(ys, function(y) { y[is.na(y)] <- ens$median[is.na(y)]; y })
    ct <- lapply(ys, checks, d = d, ref_y = d$truth, ref_w = d$pop_wgt, ref_d = d)
    pt <- lapply(ys, paired, d = d)
    ch <- if (!is.null(H)) lapply(ys, checks, d = d, ref_y = H$y, ref_w = H$w, ref_d = H) else NULL
    avg <- function(l, el) Reduce(`+`, lapply(l, `[[`, el)) / length(l)
    row <- data.frame(version = v, ensemble = e, run = basename(run), t(avg(ct, "stats")), t(avg(pt, "stats")))
    if (!is.null(ch)) { hs <- avg(ch, "stats"); names(hs) <- paste0("vsHCES_", names(hs)); row <- cbind(row, t(hs)) }
    summ[[length(summ) + 1]] <- row
    vtab[[length(vtab) + 1]] <- data.frame(version = v, ensemble = e, variable = vars, truth_poor = ct[[1]]$rprof,
      version_poor = avg(ct, "prof"), hces_poor = if (!is.null(ch)) ch[[1]]$rprof else NA,
      std_diff_vs_truth = (avg(ct, "prof") - ct[[1]]$rprof) / sdv)
    stab[[length(stab) + 1]] <- data.frame(version = v, ensemble = e, state = names(ct[[1]]$st),
      truth = ct[[1]]$rst, version_rate = avg(ct, "st"),
      hces = if (!is.null(ch)) ch[[1]]$rst[names(ct[[1]]$st)] else NA)
  }
  # reference row: the truth (Stage 1) against HCES, as in the note's Stage 1 checks
  if (v == names(runs)[1] && !is.null(H)) {
    r <- checks(d$truth, d, H$y, H$w, H); names(r$stats) <- paste0("vsHCES_", names(r$stats))
    summ[[length(summ) + 1]] <- data.frame(version = "Stage 1 (truth)", ensemble = "", run = "", t(r$stats))
  }
}
cols <- unique(unlist(lapply(summ, names)))
S <- do.call(rbind, lapply(summ, function(x) { x[setdiff(cols, names(x))] <- NA; x[cols] }))
num <- sapply(S, is.numeric); S[num] <- lapply(S[num], round, 3)
V <- do.call(rbind, vtab); ST <- do.call(rbind, stab)
write.csv(S, file.path(review, "stage2_profile_summary.csv"), row.names = FALSE)
write.csv(V, file.path(review, "stage2_profile_vars.csv"), row.names = FALSE)
write.csv(ST, file.path(review, "stage2_profile_states.csv"), row.names = FALSE)

#--- figures: radar of the poor ($4.20) and state rankings, single simulations ------
try({
  R <- subset(V, ensemble == "single" & variable %in% shares)
  R <- rbind(data.frame(version = R$version, variable = R$variable, value = 100 * R$truth_poor, series = "Truth (Stage 1)"),
             data.frame(version = R$version, variable = R$variable, value = 100 * R$version_poor, series = "Version"))
  R$variable <- factor(R$variable, levels = shares)
  g <- ggplot(R, aes(x = variable, y = value, group = series, colour = series, linetype = series)) +
    geom_polygon(fill = NA, linewidth = 0.7) + coord_polar() + facet_wrap(~ version, ncol = 3) +
    scale_colour_manual(values = c("Truth (Stage 1)" = "#E07B6A", "Version" = "#1BA3B8")) +
    labs(title = "Profile of the poor at $4.20, held-out PLFS 2023-24: truth vs each version", x = NULL, y = "%") +
    theme_minimal(base_size = 9) + theme(axis.text.x = element_text(size = 6), legend.position = "bottom")
  ggsave(file.path(review, "stage2_profile_radar.png"), g, width = 12, height = 9, dpi = 150)
  T2 <- subset(ST, ensemble == "single")
  T2 <- do.call(rbind, lapply(split(T2, T2$version), function(x) { x$truth_rank <- rank(-x$truth); x$version_rank <- rank(-x$version_rate); x }))
  g2 <- ggplot(T2, aes(truth_rank, version_rank)) + geom_abline(linetype = 2, colour = "grey60") + geom_point(colour = "#2457B3") +
    facet_wrap(~ version, ncol = 3) + labs(title = "State poverty ranking at $4.20 (1 = highest), truth vs each version",
    x = "Truth rank", y = "Version rank") + theme_minimal(base_size = 10)
  ggsave(file.path(review, "stage2_profile_states.png"), g2, width = 10, height = 7, dpi = 150)
})
message("Done: ", file.path(review, "stage2_profile_summary.csv"))
print(S[, intersect(c("version", "ensemble", "pov_err_lmic", "profile_poor_mean_abs_std_diff", "state_rank_corr",
                      "rank_corr_within_cell", "poor_found_share", "corr_log_abbr", "corr_log_abbr_truth", "coef_corr"), names(S))])
