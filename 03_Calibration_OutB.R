# ---------------------------------------------------------
# START SCRIPT: QCA Calibration - Outcome B (Autocratisation)
# ---------------------------------------------------------

setwd("~/QCA R/Master's Dissertation/Data_QCA")

library(dplyr)

# Load data
aggregated_data <- read.csv("aggregated_data.csv")

# ---------------------------------------------------------
# Calibration rules for OUTB (with grey zone: 4–5 = hybrids)
# ---------------------------------------------------------

calibrated_outB <- aggregated_data %>%
  mutate(
    # Outcome B
    OUTB = case_when(
      v2x_regime_amb %in% c(0,1,2,3) ~ 1,   # clear autocracy
      v2x_regime_amb %in% c(4,5,6,7,8,9) ~ 0,  # not autocratic (includes hybrids)
      TRUE ~ NA_real_
    ),
    
    # Condition 1_B: EXT_PRESSURE_AUT
    EXT_PRESSURE_AUT = case_when(
      EU_Status < 1 ~ 1,
      EU_Status >= 1 & (Military_Pres_RF + Political_Align_RF + Energy_Dep_RF) >= 2 ~ 1,
      TRUE ~ 0
    ),
    
    # Condition 2_B: TERR_DISP
    TERR_DISP = ifelse(Terr_Disputes == 1, 1, 0),
    
    # Condition 3_B: CIV_SOCIETY (weak or illiberal)
    CIV_SOCIETY = case_when(
      v2x_cspart < 0.55 ~ 1,
      v2csanmvch_5 >= 0.5 ~ 1,
      TRUE ~ 0
    ),
    
    # Condition 4_B: FREEDOMS (suppressed liberties)
    FREEDOMS = case_when(
      ((v2x_civlib < 0.55) + (v2xel_frefair < 0.55) + (v2xme_altinf < 0.55)) >= 2 ~ 1,
      TRUE ~ 0
    )
  ) %>%
  select(CaseID, OUTB, EXT_PRESSURE_AUT, TERR_DISP, CIV_SOCIETY, FREEDOMS)

# Save calibrated dataset
write.csv(calibrated_outB, "calibrated_OUTB.csv", row.names = FALSE)

# Quick check
summary(calibrated_outB)
head(calibrated_outB)

# ---------------------------------------------------------
# END SCRIPT OUTB
# ---------------------------------------------------------

