    ### =============================================================================
### Offline mirror for the Stage 2 tests (12-11)
### The tests read their inputs from P: and fail if the drive drops (e.g. no internet/VPN).
###   .mode = "pull": copy, while P: is reachable, every input the tests need to a local mirror
###                   with the same folder structure (C:/Users/wb587758/S2S_local/IND). The test
###                   drivers read from the mirror when it exists, so they then run offline.
###   .mode = "push": copy the finished local test runs (C:/Users/wb587758/S2S_runs) to
###                   P:/.../output/<exercise>/, skipping runs already there.
### HOW TO RUN: set .mode, fresh R session, Source.
### =============================================================================
.mode <- "pull"                                       # "pull" (before going offline) or "push" (back online)

p_root     <- "P:/SARMD/SARDATABANK/S2S/IND"
local_root <- "C:/Users/wb587758/S2S_local/IND"
runs_local <- "C:/Users/wb587758/S2S_runs"

files <- c(
  "inputs/States.xlsx",
  # CY2023 forward (tests/stage2_variants.R)
  sprintf("harmonized/CY2023/IND_%d_PLFS_CY_s2s_PLFS_to_PLFS.dta", 2023:2025),
  "harmonized/CY2023/HCES23CY_s2s.dta",
  "output/cy2023_forward/2026-12-04_1506_1000x100/data/Imputed_PLFS_23_match.dta",
  "output/cy2023_forward/2026-12-04_1506_1000x100/tables/Poverty_trends_only_PLFS.csv",
  # backcast from FY2023 (tests/stage2_backcast_fy2023.R) and two anchors
  "harmonized/FY2023/IND_2023_PLFS_v01_M_v01_A_s2s_PLFS_to_PLFS.dta",
  "harmonized/FY2023/HCES23_s2s.dta",
  sprintf("harmonized/FY2023_BC/IND_%d_PLFS_v01_M_v01_A_s2s_PLFS_to_PLFS.dta", 2017:2022),
  "output/fy2023/2026-11-29_1441_100x0/data/Imputed_PLFS_23_match.dta",
  "output/fy2023/2026-11-29_1441_100x0/tables/table 2 poverty.csv",
  "output/fy2023/2026-11-29_1441_100x0/tables/table 2 gini.csv",
  "output/fy2022_backcast/2026-11-25_1555_1000x100/tables/table 2 poverty.csv",
  # two anchors, forward (FY2022 anchor, 2022-23 hold-out), added 12-17
  "output/fy2022_backcast/2026-11-25_1555_1000x100/tables/table 2 gini.csv",
  "output/fy2022_backcast/2026-11-25_1555_1000x100/data/Imputed_PLFS_22_match.dta",
  "harmonized/FY2022/IND_2022_PLFS_v01_M_v01_A_s2s_PLFS_to_PLFS.dta",
  "harmonized/FY2022/HCES22_s2s.dta",
  "harmonized/FY2022_T5/IND_2023_PLFS_v01_M_v01_A_s2s_PLFS_to_PLFS.dta"
)

if (.mode == "pull") {
  if (!dir.exists(p_root)) stop("P: is not reachable: connect first, then pull")
  for (f in files) {
    src <- file.path(p_root, f); dst <- file.path(local_root, f)
    dir.create(dirname(dst), recursive = TRUE, showWarnings = FALSE)
    if (!file.exists(src)) { message("NOT ON P: ", f); next }
    if (file.exists(dst) && file.size(dst) == file.size(src)) { message("ok (already local) ", f); next }
    ok <- file.copy(src, dst, overwrite = TRUE)
    message(if (ok) "copied " else "FAILED ", f)
  }
  dir.create(file.path(local_root, "inputs"), recursive = TRUE, showWarnings = FALSE)
  message("Mirror ready: ", local_root, ". The test drivers now read from it.")
}

if (.mode == "push") {
  if (!dir.exists(p_root)) stop("P: is not reachable yet")
  for (ex in list.dirs(runs_local, recursive = FALSE, full.names = FALSE)) {
    if (!grepl("^(cy2023_forward|fy2023|fy2022_backcast)$", ex)) next
    dest <- file.path(p_root, "output", ex); dir.create(dest, recursive = TRUE, showWarnings = FALSE)
    for (r in list.dirs(file.path(runs_local, ex), recursive = FALSE, full.names = FALSE)) {
      if (dir.exists(file.path(dest, r))) { message("already on P: ", ex, "/", r); next }
      ok <- file.copy(file.path(runs_local, ex, r), dest, recursive = TRUE)
      message(if (ok) "copied to P: " else "FAILED ", ex, "/", r)
    }
  }
}
