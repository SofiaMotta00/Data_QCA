# ---- Hybrid orientation to A1 / B1 ----------------------

# A1 target:
#   EXT_PRESSURE_PRO_EU = 0, TERR_DISP_A = 0, CIV_SOCIETY_DEM = 1
#   d_A1 = EU + Terr_A + (1 - CivDem)
#
# B1 target:
#   EXT_PRESSURE_PRO_RF = 0, TERR_DISP_B = 1, CIV_SOCIETY_AUT = 1
#   d_B1 = RF + (1 - Terr_B) + (1 - CivAut)

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
})

hybrids <- read_csv("hybrid_cases.csv", show_col_types = FALSE)

required_cols <- c(
  "CaseID","OUTA","EXT_PRESSURE_PRO_EU","TERR_DISP_A","CIV_SOCIETY_DEM",
  "OUTB","EXT_PRESSURE_PRO_RF","TERR_DISP_B","CIV_SOCIETY_AUT"
)
missing <- setdiff(required_cols, names(hybrids))
if (length(missing) > 0) stop("Missing required columns: ", paste(missing, collapse = ", "))

bin_cols <- c("EXT_PRESSURE_PRO_EU","TERR_DISP_A","CIV_SOCIETY_DEM",
              "EXT_PRESSURE_PRO_RF","TERR_DISP_B","CIV_SOCIETY_AUT",
              "OUTA","OUTB")
hybrids <- hybrids %>% mutate(across(all_of(bin_cols), ~as.numeric(.)))

out <- hybrids %>%
  mutate(
    d_A1 = EXT_PRESSURE_PRO_EU + TERR_DISP_A + (1 - CIV_SOCIETY_DEM),
    d_B1 = EXT_PRESSURE_PRO_RF + (1 - TERR_DISP_B) + (1 - CIV_SOCIETY_AUT),
    
    tilt = case_when(
      d_A1 < d_B1 ~ "Nearer A1",
      d_B1 < d_A1 ~ "Nearer B1",
      TRUE        ~ "Equidistant / Pivot"
    ),
    class = case_when(
      d_A1 == 1 & d_B1 > 1 ~ "A-leaner (1 step)",
      d_B1 == 1 & d_A1 > 1 ~ "B-leaner (1 step)",
      d_A1 == 1 & d_B1 == 1 ~ "Pivot (1 step to either)",
      d_A1 < d_B1 ~ paste0("A-inclined (", d_A1, " vs ", d_B1, " steps)"),
      d_B1 < d_A1 ~ paste0("B-inclined (", d_B1, " vs ", d_A1, " steps)"),
      TRUE ~ "Equidistant (same steps)"
    ),
    delta_steps = d_B1 - d_A1
  ) %>%
  # Build the explanatory “needs” strings row-by-row (so scalar `if` is fine)
  rowwise() %>%
  mutate(
    needs_for_A1 = paste(c(
      if (EXT_PRESSURE_PRO_EU == 1) "set EXT_PRESSURE_PRO_EU=0" else NULL,
      if (TERR_DISP_A == 1)         "set TERR_DISP_A=0"         else NULL,
      if (CIV_SOCIETY_DEM == 0)     "set CIV_SOCIETY_DEM=1"     else NULL
    ), collapse = "; "),
    needs_for_B1 = paste(c(
      if (EXT_PRESSURE_PRO_RF == 1) "set EXT_PRESSURE_PRO_RF=0" else NULL,
      if (TERR_DISP_B == 0)         "set TERR_DISP_B=1"         else NULL,
      if (CIV_SOCIETY_AUT == 0)     "set CIV_SOCIETY_AUT=1"     else NULL
    ), collapse = "; "),
    needs_for_A1 = ifelse(d_A1 == 0, "already at A1 target", needs_for_A1),
    needs_for_B1 = ifelse(d_B1 == 0, "already at B1 target", needs_for_B1)
  ) %>%
  ungroup() %>%
  select(
    CaseID,
    EXT_PRESSURE_PRO_EU, TERR_DISP_A, CIV_SOCIETY_DEM,
    EXT_PRESSURE_PRO_RF, TERR_DISP_B, CIV_SOCIETY_AUT,
    d_A1, d_B1, delta_steps, tilt, class,
    needs_for_A1, needs_for_B1
  ) %>%
  arrange(tilt, d_A1, d_B1, CaseID)

readr::write_csv(out, "hybrid_orientation_table.csv")
print(out, n = Inf)

