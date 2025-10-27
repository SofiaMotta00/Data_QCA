# ---------------------------------------------------------
# START SCRIPT: QCA Calibration - Outcome A (Democracy)
# ---------------------------------------------------------

setwd("~/QCA R/Master's Dissertation/Data_QCA")

library(dplyr)

# Load data
aggregated_data <- read.csv("aggregated_data.csv")

# ---------------------------------------------------------
# Calibration rules for OUTA (with grey zone: 4-5 = hybrids)
# ---------------------------------------------------------

calibrated_outA <- aggregated_data %>%
  mutate(
    # Outcome A (Democracy vs Other)
    OUTA = case_when(
      v2x_regime_amb %in% c(6, 7, 8, 9) ~ 1,                 # clear democracy
      v2x_regime_amb %in% c(0, 1, 2, 3, 4, 5) ~ 0,           # not democratic (incl. hybrids)
      TRUE ~ NA_real_
    ),
    
    # --- Condition 1_A: EXT_PRESSURE_PRO_EU ---
    # Use pre-computed TPI (1 = RF leverage present, 0 = absent)
    # 1 if (EU_Status == 2) AND (TPI == 0)
    # 0 if (EU_Status %in% {0,1}) OR (TPI == 1)
    # NA otherwise
    EXT_PRESSURE_PRO_EU = case_when(
      EU_Status == 2 & TPI == 0 ~ 1,
      EU_Status %in% c(0, 1) | TPI == 1 ~ 0,
      TRUE ~ NA_real_
    ),
    
    # Condition 2_A: TERR_DISP
    TERR_DISP = ifelse(Terr_Disputes == 1, 1, 0),
    
    # Condition 3_A: CIV_SOCIETY_DEM
    CIV_SOCIETY_DEM = case_when(
      v2x_cspart >= 0.65 & v2csanmvch_5 < 0.5 ~ 1,
      TRUE ~ 0
    )
  ) %>%
  select(CaseID, OUTA, EXT_PRESSURE_PRO_EU, TERR_DISP, CIV_SOCIETY_DEM)

# Save calibrated dataset
write.csv(calibrated_outA, "calibrated_OUTA.csv", row.names = FALSE)

# Quick checks
summary(calibrated_outA)
head(calibrated_outA)
# ---------------------------------------------------------
# END SCRIPT OUTA
# ---------------------------------------------------------

