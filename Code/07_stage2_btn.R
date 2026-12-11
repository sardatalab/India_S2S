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
### Test option s2_receiver_keep (anchor-year hold-out, tests/stage2_two_anchors.R part a) is honoured.
### Output: <run_path>/data/Simulations_model_match_<year>.rds, the same format as 07 (read by 08).

sim <- nsim2
btn_n.a  <- 0.9                                       # Bhutan's n.a (India uses 0.8)
if (!exists("s2_btn_match")) s2_btn_match <- "level"
if (!exists("s2_btn_vars"))  s2_btn_vars  <- "full"
if (!exists("s2_btn_class")) s2_btn_class <- "state_urban"
btn_vars <- c(if (s2_btn_match == "rank") "pct_abbr_btn" else "log_abbr_btn",
              if (s2_btn_vars == "full") c("hh_size", "hhb_year_btn"))
btn_cell <- function(d) if (s2_btn_class == "india") paste(d$flag6_income, d$state, d$hh_type) else paste(d$state, d$urban)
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

match_cell <- function(rec, don) {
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
  if (exists("s2_receiver_keep") && length(s2_receiver_keep) > 0) rec0 <- rec0[rec0$hhid %in% s2_receiver_keep, ]
  rec0$pct_abbr_btn <- wpct(rec0$consumption_pc_adj, rec0$weight * rec0$hh_size, btn_cell(rec0))
  rownames(rec0) <- paste0("r", seq_len(nrow(rec0)))
  simcons <- data.frame(hhid = rec0$hhid)
  n_clip <- n_orphan <- n_fallback <- 0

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

    cell_r <- btn_cell(recv); cell_d <- btn_cell(train)
    ids <- list()
    for (k in unique(cell_r)) {
      rk <- recv[cell_r == k, , drop = FALSE]
      dk <- train[cell_d == k, , drop = FALSE]
      if (nrow(dk) == 0) {
        n_orphan <- n_orphan + nrow(rk)
        dk <- train[train$state == rk$state[1], , drop = FALSE]
        if (nrow(dk) == 0) dk <- train
      }
      m <- match_cell(rk, dk)
      if (m$fallback) n_fallback <- n_fallback + nrow(rk)
      ids[[k]] <- m$ids
    }
    mtc <- do.call(rbind, ids)
    mtc <- mtc[order(match(mtc[, 1], rownames(recv))), , drop = FALSE]
    fused <- create.fused(data.rec = recv, data.don = train, mtc.ids = mtc, z.vars = "ratio")
    fused$mpce_sp_def_ind <- fused$ratio * fused$consumption_pc_adj   # original (unclipped) scale
    col <- fused[, c("hhid", "mpce_sp_def_ind")]
    names(col)[2] <- paste0("mpce_sp_def_ind_", j)
    simcons <- merge(simcons, col, by = "hhid", all.x = TRUE)
    rm(train, recv, fused, col, mtc, ids)
  }
  saveRDS(simcons, file.path(run_path, "data", paste0("Simulations_model_match_", year, ".rds")))
  note <- sprintf(paste0("Bhutan Opt D (match on ", s2_btn_match, ", vars ", s2_btn_vars, ", classes ", s2_btn_class, "), %d: per simulation, on average %.1f receivers clipped, %.1f in cells without donors (matched within state), %.1f in cells matched with the Euclidean fallback"),
                  year, n_clip / sim, n_orphan / sim, n_fallback / sim)
  message(note); cat(note, file = run_log, sep = "\n", append = TRUE)
  rm(rec0, simcons)
}
rm(don0)
