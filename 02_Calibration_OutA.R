# ---------------------------------------------------------
# START SCRIPT: QCA Calibration - Outcome A (Democratisation)
# ---------------------------------------------------------

setwd("~/QCA R/Master's Dissertation/Data_QCA")

library(dplyr)

# Load data
aggregated_data <- read.csv("aggregated_data.csv")

# ---------------------------------------------------------
# Calibration rules for OUTA (with grey zone: 4–5 = hybrids)
# ---------------------------------------------------------

calibrated_outA <- aggregated_data %>%
  mutate(
    # Outcome A
    OUTA = case_when(
      v2x_regime_amb %in% c(6,7,8,9) ~ 1,   # clear democracy
      v2x_regime_amb %in% c(0,1,2,3,4,5) ~ 0,  # not democratic (includes hybrids)
      TRUE ~ NA_real_
    ),
    
    # Condition 1_A: EXT_PRESSURE
    EXT_PRESSURE = case_when(
      EU_Status >= 1 & (Military_Pres_RF + Political_Align_RF + Energy_Dep_RF) <= 1 ~ 1,
      TRUE ~ 0
    ),
    
    # Condition 2_A: TERR_DISP
    TERR_DISP = ifelse(Terr_Disputes == 1, 1, 0),
    
    # Condition 3_A: CIV_SOCIETY
    CIV_SOCIETY = case_when(
      v2x_cspart >= 0.65 & v2csanmvch_5 < 0.5 ~ 1,
      TRUE ~ 0
    ),
    
    # Condition 4_A: FREEDOMS
    FREEDOMS = case_when(
      v2x_civlib >= 0.65 & v2xel_frefair >= 0.65 & v2xme_altinf >= 0.65 ~ 1,
      TRUE ~ 0
    )
  ) %>%
  select(CaseID, OUTA, EXT_PRESSURE, TERR_DISP, CIV_SOCIETY, FREEDOMS)

# Save calibrated dataset
write.csv(calibrated_outA, "calibrated_OUTA.csv", row.names = FALSE)

# Quick check
summary(calibrated_outA)
head(calibrated_outA)

# ---------------------------------------------------------
# END SCRIPT OUTA
# ---------------------------------------------------------
