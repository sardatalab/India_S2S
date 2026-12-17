### =============================================================================
### Self-matching check for the CY forward runs (12-17)
### Question: can a CY2024 or CY2025 receiver find ITSELF among the CY2023 donors? That happens if the same
### household (same record, or the same household visited again in a later quarter) is in both files.
###   1. identical household identifiers (hhid) between CY2023 and CY2024 / CY2025
###   2. shared first-stage units (FSU, `psu`): share of CY2024 / CY2025 households whose FSU is also in CY2023
###   3. within shared FSUs, look-alike households: same sector, household size and head's sex, head's age
###      within 1 year (the same household revisited would look like this)
### Output (counts only): checks/tests/check_overlap_cy.csv and the console. ~1 minute.
### =============================================================================
src <- readLines("C:/Users/wb587758/WBG_DEV/Github/India_S2S/RUN_S2S.R")
src <- sub('^exercise <- .*', 'exercise <- "cy2023_forward"', src)
eval(parse(text = src[1:(grep("^find_repo", src) - 1)]))
.local_root <- "C:/Users/wb587758/S2S_local/IND"
if (dir.exists(file.path(.local_root, "harmonized"))) s2s_root <- .local_root
review <- "C:/Users/wb587758/OneDrive - WBG/IND/S2S/checks/tests"
rd <- function(y) {
  p <- haven::read_dta(file.path(s2s_root, "harmonized", harmonized_folder, sprintf(plfs_s2_file, y)))
  data.frame(hhid = as.character(p$hhid), psu = as.character(p$psu), urban = as.numeric(p$urban),
             size = as.numeric(p$hh_size), male = as.numeric(p$hh_head_male), age = as.numeric(p$hh_head_age),
             w = as.numeric(p$weight * p$hh_size))
}
d23 <- rd(2023)
out <- do.call(rbind, lapply(2024:2025, function(y) {
  d <- rd(y)
  same_id <- d$hhid %in% d23$hhid
  same_fsu <- d$psu %in% d23$psu
  key <- function(x) paste(x$psu, x$urban, x$size, x$male)
  k23 <- split(d23$age, key(d23))
  look <- mapply(function(kk, a) { v <- k23[[kk]]; !is.null(v) && any(abs(v - a) <= 1) }, key(d), d$age)
  data.frame(year = y, households = nrow(d),
             same_hhid = sum(same_id), same_hhid_pop_share = round(100 * sum(d$w[same_id]) / sum(d$w), 2),
             same_fsu = sum(same_fsu), same_fsu_pop_share = round(100 * sum(d$w[same_fsu]) / sum(d$w), 2),
             lookalike_in_same_fsu = sum(look), lookalike_pop_share = round(100 * sum(d$w[look]) / sum(d$w), 2))
}))
print(out)
write.csv(out, file.path(review, "check_overlap_cy.csv"), row.names = FALSE)
message("If same_hhid or lookalike shares are large, re-run the forward with each household excluded from its own donor pool.")
