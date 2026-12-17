### Stage 2, Bhutan "Option D" matching (test option s2_method = "btn"; tests/stage2_backcast_fy2023.R)
### The household-with-income step of the Bhutan S2S (02_simulation_income_Opt_D.R, Ivan Gachet / Jaime
### Fernandez, Mar-Apr 2026), applied to India with abbreviated consumption in place of labour income:
###   - donors: the anchor-year PLFS (plfs.don, 06_stage2_clean.R); in each simulation a 90% sample
###     of donors drawn within each state (Bhutan: within each district), without replacement
###   - matching variables: log(abbreviated consumption + 1), household size, and 2025 - head's age
###     (Bhutan builds hhb_year as 2025 - age in every file, so it works as the head's age)
###   - receivers' log abbreviated consumption clipped to the donor sample's [min, max] (national)
###   - Mahalanobis distance, random nearest neighbour hot deck (StatMatch RANDwNND, cut.don = "min")
###     within state x urban (Bhutan: district x urban)
###   - the receiver gets the donor's ratio x its own abbreviated consumption
###   - seed + simulation number in each simulation; median per household in 08 (use_stat)
### Differences forced by India's data (each logged in run_log):
###   - Bhutan falls back to urban-only classes when any district x urban cell has no donor. In India
###     some state x urban cells never have donors (e.g. rural Chandigarh), so that rule would always
###     match within urban/rural nationally: 50,000+ receivers per class, a distance matrix too large
###     for memory. Instead, receivers of a cell with no donors are matched within their state.
###   - Bhutan's no-labour-income group (XGBoost) has no counterpart: every PLFS household has
###     abbreviated consumption, so all households go through this step.
###   - If the Mahalanobis covariance of a cell is singular (very small cells), that cell is matched
###     with Euclidean distance on variables standardized with the donor sample's mean and sd.
### Option s2_btn_match (set by the test drivers):
###   "level" (default, S4): match on log abbreviated consumption, as Bhutan
###   "rank"  (S5): match on the household's weighted percentile of abbreviated consumption within its
###           year and state x urban cell (donors: within the simulation's donor sample). The receiver
###           still gets the donor's ratio x its own abbreviated consumption, so how much each point of
###           the distribution moved between years passes through one for one (the note's ratio
###           assumption), while the donor's ratio comes from the same point of the distribution.
### Options s2_btn_vars and s2_btn_class (S5 variants, 12-11):
###   s2_btn_vars  = "full" (default: the matching variable + household size + head's age, as Bhutan)
###                  or "only" (the matching variable alone)
###   s2_btn_class = "state_urban" (default, as Bhutan's district x urban)
###                  or "india" (07's classes: income information x state x household type);
###                  percentiles are computed within the same cells
### V8 and V9 options (12-16; run codes S8a* = V8, S8b* = V9): keep the short-answer rank match tight and add household information
###   s2_btn_class = "size": cells are state x urban x household-size group (1-2, 3-4, 5-6, 7+ members);
###                  percentiles of abbreviated consumption are computed within these cells (V8, with
###                  s2_btn_vars = "only"). Receivers of a cell without donors are matched within their
###                  state and size group, then within their state.
###   s2_btn_vars  = "band": Euclidean distance on (i) the percentile of abbreviated consumption, scaled so
###                  that one percentile point counts as s2_btn_bandw standard deviations (default 3), and
###                  (ii) household size, head's age and the percentile of a predicted log ratio, each in
###                  standard-deviation units (V9). So donors are, in effect, within a fraction of a
###                  percentile of the receiver, and size, age and predicted ratio choose among them.
###                  Predicted log ratio: weighted OLS of log(ratio) on household characteristics
###                  (education, caste, religion, demography, work, household type), fitted on the
###                  simulation's donor sample; its percentile is taken within year x cell, like the
###                  short-answer percentile, so it carries no level across years.
###   s2_btn_class = "size_fine" (V10, 12-17): as "size" but with groups 1-2, 3-4, 5-6, 7-8, 9+; combined with
###                  s2_btn_vars = "band" it is V9 within household-size groups. Why: in V9's matched pairs (B_S8bai)
###                  donors were 0.3 persons smaller than their receivers (large households matched downward), and
###                  smaller households have higher ratios, which explains its ~0.75% ratio gap.
### Test option s2_receiver_keep (anchor-year hold-out, tests/stage2_two_anchors.R part a) is honoured.
### Output: <run_path>/data/Simulations_model_match_<year>.rds, the same format as 07 (read by 08).

sim <- nsim2
btn_n.a  <- 0.9                                       # Bhutan's n.a (India uses 0.8)
if (!exists("s2_btn_match")) s2_btn_match <- "level"
if (!exists("s2_btn_vars"))  s2_btn_vars  <- "full"
if (!exists("s2_btn_class")) s2_btn_class <- "state_urban"
if (!exists("s2_btn_bandw")) s2_btn_bandw <- 3
if (!exists("s2_btn_save_ids")) s2_btn_save_ids <- FALSE   # test option (12-17): save who was matched to whom
btn_band <- s2_btn_vars == "band"
if (btn_band && s2_btn_match != "rank") stop("s2_btn_vars = 'band' needs s2_btn_match = 'rank'")
btn_vars <- if (btn_band) c("pa_w", "hh_size_z", "hhb_year_z", "pred_z") else
            c(if (s2_btn_match == "rank") "pct_abbr_btn" else "log_abbr_btn",
              if (s2_btn_vars == "full") c("hh_size", "hhb_year_btn"))
size_grp <- function(n) if (s2_btn_class == "size_fine")                     # V10 (12-17): finer groups at the top
  as.character(cut(as.numeric(n), c(0, 2, 4, 6, 8, Inf), labels = c("1-2", "3-4", "5-6", "7-8", "9+"))) else
  as.character(cut(as.numeric(n), c(0, 2, 4, 6, Inf), labels = c("1-2", "3-4", "5-6", "7+")))
btn_cell <- function(d) switch(s2_btn_class, india = paste(d$flag6_income, d$state, d$hh_type),
                               size = , size_fine = paste(d$state, d$urban, d$size_grp), paste(d$state, d$urban))
# V9: covariates of the predicted log ratio (those present in every PLFS round after 06's cleaning)
pred_vars <- c("hh_size", "hh_head_age", "hh_head_male", "hh_head_m", "hh_head_w", "hh_head_lit",
               "hh_head_educ_pri", "hh_head_educ_prc", "hh_head_educ_sei", "hh_head_educ_sec", "hh_head_educ_ter",
               "hh_head_tribe", "hh_head_caste", "hh_head_back", "hh_head_msl", "hh_head_chr", "hh_head_sik",
               "hh_sh_age0_14", "hh_sh_age65plus", "hh_sh_lit", "hh_head_wrk_salreg", "hh_head_wrk_salcas",
               "hh_head_wrk_self", "hh_sh_wrk_salreg", "hh_sh_wrk_salcas", "hh_sh_wrk_selfem")
# weighted mid-rank percentile of x within groups g (weights w)
wpct <- function(x, w, g) {
  p <- numeric(length(x))
  for (idx in split(seq_along(x), g)) {
    o <- idx[order(x[idx])]; cw <- cumsum(w[o])
    p[o] <- (cw - w[o] / 2) / sum(w[o])
  }
  p
}

don0 <- as.data.frame(plfs.don)
don0 <- don0[is.finite(don0$ratio) & !is.na(don0$consumption_pc_adj) & !is.na(don0$hh_head_age) & !is.na(don0$weight) & !is.na(don0$hh_size), ]
don0$hhb_year_btn <- 2025 - don0$hh_head_age
don0$log_abbr_btn <- log(don0$consumption_pc_adj + 1)
code_chr <- function(x) as.character(as.numeric(as.character(haven::zap_labels(x))))   # "4" for state 4, whatever the type
don0$state <- code_chr(don0$state); don0$urban <- code_chr(don0$urban)
don0$flag6_income <- code_chr(don0$flag6_income); don0$hh_type <- code_chr(don0$hh_type)
don0$size_grp <- size_grp(don0$hh_size)
if (btn_band) {
  pred_vars <- intersect(pred_vars, names(don0))
  for (pv in pred_vars) don0[[pv]] <- as.numeric(haven::zap_labels(don0[[pv]]))
  message("V9 predicted log ratio on: ", paste(pred_vars, collapse = ", "), " + household type")
}
# fill missing covariates with the donor sample's weighted mean (receivers and donors alike)
fill_na <- function(d, ref) { for (pv in pred_vars) { m <- weighted.mean(ref[[pv]], ref$weight * ref$hh_size, na.rm = TRUE)
                                                     d[[pv]][is.na(d[[pv]])] <- m }; d }

match_cell <- function(rec, don) {
  if (btn_band) return(list(ids = RANDwNND.hotdeck(data.rec = rec, data.don = don, match.vars = btn_vars,
                                                   dist.fun = "Euclidean", cut.don = "min")$mtc.ids, fallback = FALSE))
  out <- tryCatch(RANDwNND.hotdeck(data.rec = rec, data.don = don, match.vars = btn_vars,
                                   dist.fun = "Mahalanobis", cut.don = "min")$mtc.ids,
                  error = function(e) NULL)
  if (!is.null(out)) return(list(ids = out, fallback = FALSE))
  for (mv in btn_vars) {
    mu <- mean(don[[mv]]); sdv <- sd(don[[mv]]); if (is.na(sdv) || sdv == 0) sdv <- 1
    rec[[paste0(mv, "_z")]] <- (rec[[mv]] - mu) / sdv; don[[paste0(mv, "_z")]] <- (don[[mv]] - mu) / sdv
  }
  list(ids = RANDwNND.hotdeck(data.rec = rec, data.don = don, match.vars = paste0(btn_vars, "_z"),
                              dist.fun = "Euclidean", cut.don = "min")$mtc.ids, fallback = TRUE)
}

for (year in stage2_years) {
  rec0 <- read_dta(file.path(harmonized_path, sprintf(plfs_s2_file, year)))
  # as in 07 (na.omit of the receiver data): households with a missing weight or size are not imputed
  rec0 <- as.data.frame(subset(rec0, !is.na(consumption_pc_adj) & !is.na(hh_head_age) & !is.na(weight) & !is.na(hh_size)))
  rec0$hhb_year_btn <- 2025 - rec0$hh_head_age
  rec0$state <- code_chr(rec0$state); rec0$urban <- code_chr(rec0$urban)
  rec0$flag6_income <- code_chr(rec0$flag6_income); rec0$hh_type <- code_chr(rec0$hh_type)
  rec0$size_grp <- size_grp(rec0$hh_size)
  if (btn_band) {
    miss_v <- setdiff(pred_vars, names(rec0))
    if (length(miss_v)) stop("V9 covariates missing in PLFS ", year, ": ", paste(miss_v, collapse = ", "))
    for (pv in pred_vars) rec0[[pv]] <- as.numeric(haven::zap_labels(rec0[[pv]]))
  }
  if (exists("s2_receiver_keep") && length(s2_receiver_keep) > 0) rec0 <- rec0[rec0$hhid %in% s2_receiver_keep, ]
  rec0$pct_abbr_btn <- wpct(rec0$consumption_pc_adj, rec0$weight * rec0$hh_size, btn_cell(rec0))
  rownames(rec0) <- paste0("r", seq_len(nrow(rec0)))
  simcons <- data.frame(hhid = rec0$hhid)
  n_clip <- n_orphan <- n_fallback <- 0
  if (s2_btn_save_ids) matches <- list()

  for (j in seq_len(sim)) {
    set.seed(seed + j)
    message("[Stage 2, Bhutan Opt D] Year ", year, " simulation ", j, " of ", sim)
    train <- don0 |> group_by(state) |> sample_frac(btn_n.a) |> ungroup() |> as.data.frame()
    rownames(train) <- paste0("d", seq_len(nrow(train)))
    train$pct_abbr_btn <- wpct(train$consumption_pc_adj, train$weight * train$hh_size, btn_cell(train))
    don_range <- range(train$log_abbr_btn)
    recv <- rec0
    lraw <- log(recv$consumption_pc_adj + 1)
    recv$log_abbr_btn <- pmax(pmin(lraw, don_range[2]), don_range[1])
    n_clip <- n_clip + sum(lraw != recv$log_abbr_btn)

    if (btn_band) {                                    # V9: scaled match variables for this simulation
      train <- fill_na(train, train); recv <- fill_na(recv, train)
      f_pred <- as.formula(paste("log(ratio) ~", paste(pred_vars, collapse = " + "), "+ factor(hh_type)"))
      fit <- lm(f_pred, data = train, weights = train$weight * train$hh_size)
      recv$hh_type[!recv$hh_type %in% unique(train$hh_type)] <- names(which.max(table(train$hh_type)))
      train$pred_btn <- as.numeric(predict(fit, newdata = train)); recv$pred_btn <- as.numeric(predict(fit, newdata = recv))
      train$pred_pct <- wpct(train$pred_btn, train$weight * train$hh_size, btn_cell(train))
      recv$pred_pct  <- wpct(recv$pred_btn, recv$weight * recv$hh_size, btn_cell(recv))
      for (d_ in c("train", "recv")) {
        d <- get(d_)
        d$pa_w <- d$pct_abbr_btn * 100 * s2_btn_bandw                  # 1 percentile point = bandw SD
        d$hh_size_z  <- (d$hh_size - mean(train$hh_size)) / sd(train$hh_size)
        d$hhb_year_z <- (d$hhb_year_btn - mean(train$hhb_year_btn)) / sd(train$hhb_year_btn)
        d$pred_z <- d$pred_pct / sqrt(1/12)                            # a uniform percentile in SD units
        assign(d_, d)
      }
      rm(d, fit)
    }
    cell_r <- btn_cell(recv); cell_d <- btn_cell(train)
    ids <- list()
    for (k in unique(cell_r)) {
      rk <- recv[cell_r == k, , drop = FALSE]
      dk <- train[cell_d == k, , drop = FALSE]
      if (nrow(dk) == 0) {
        n_orphan <- n_orphan + nrow(rk)
        if (s2_btn_class %in% c("size", "size_fine")) dk <- train[train$state == rk$state[1] & train$size_grp == rk$size_grp[1], , drop = FALSE]
        if (nrow(dk) == 0) dk <- train[train$state == rk$state[1], , drop = FALSE]
        if (nrow(dk) == 0) dk <- train
      }
      m <- match_cell(rk, dk)
      if (m$fallback) n_fallback <- n_fallback + nrow(rk)
      ids[[k]] <- m$ids
    }
    mtc <- do.call(rbind, ids)
    mtc <- mtc[order(match(mtc[, 1], rownames(recv))), , drop = FALSE]
    fused <- create.fused(data.rec = recv, data.don = train, mtc.ids = mtc, z.vars = "ratio")
    if (s2_btn_save_ids) {                   # test option: receiver, donor and their matching variables (no welfare)
      ir <- match(mtc[, 1], rownames(recv)); id <- match(mtc[, 2], rownames(train))
      matches[[j]] <- data.frame(sim = j, rec_hhid = recv$hhid[ir], don_hhid = train$hhid[id],
        rec_pct = recv$pct_abbr_btn[ir], don_pct = train$pct_abbr_btn[id],
        rec_size = recv$hh_size[ir], don_size = train$hh_size[id],
        rec_age = recv$hh_head_age[ir], don_age = train$hh_head_age[id],
        rec_pred_pct = if (btn_band) recv$pred_pct[ir] else NA, don_pred_pct = if (btn_band) train$pred_pct[id] else NA)
    }
    fused$mpce_sp_def_ind <- fused$ratio * fused$consumption_pc_adj   # original (unclipped) scale
    col <- fused[, c("hhid", "mpce_sp_def_ind")]
    names(col)[2] <- paste0("mpce_sp_def_ind_", j)
    simcons <- merge(simcons, col, by = "hhid", all.x = TRUE)
    rm(train, recv, fused, col, mtc, ids)
  }
  saveRDS(simcons, file.path(run_path, "data", paste0("Simulations_model_match_", year, ".rds")))
  if (s2_btn_save_ids) saveRDS(do.call(rbind, matches), file.path(run_path, "data", paste0("Matches_", year, ".rds")))
  note <- sprintf(paste0("Bhutan Opt D (match on ", s2_btn_match, ", vars ", s2_btn_vars, if (btn_band) paste0(" (bandw ", s2_btn_bandw, ")"), ", classes ", s2_btn_class, "), %d: per simulation, on average %.1f receivers clipped, %.1f in cells without donors (matched within state), %.1f in cells matched with the Euclidean fallback"),
                  year, n_clip / sim, n_orphan / sim, n_fallback / sim)
  message(note); cat(note, file = run_log, sep = "\n", append = TRUE)
  rm(rec0, simcons)
}
rm(don0)
