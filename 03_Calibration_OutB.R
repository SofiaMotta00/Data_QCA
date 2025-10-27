# ---------------------------------------------------------
# START SCRIPT: QCA Calibration - Outcome B (Autocracy)
# ---------------------------------------------------------

setwd("~/QCA R/Master's Dissertation/Data_QCA")

library(dplyr)

# Load data
aggregated_data <- read.csv("aggregated_data.csv", stringsAsFactors = FALSE)

# Optional: light coercion to be safe if CSV typed as character
aggregated_data <- aggregated_data %>%
  mutate(
    EU_Status      = as.numeric(EU_Status),
    TPI            = as.numeric(TPI),            # Binary: 1 = strong RF leverage present; 0 = not
    Terr_Disputes  = as.numeric(Terr_Disputes),
    v2x_cspart     = as.numeric(v2x_cspart),
    v2csanmvch_5   = as.numeric(v2csanmvch_5),
    v2x_regime_amb = as.integer(v2x_regime_amb)
  )

# ---------------------------------------------------------
# Calibration rules for OUTB (with grey zone: 4–5 = hybrids)
# ---------------------------------------------------------

calibrated_outB <- aggregated_data %>%
  mutate(
    # Outcome B
    OUTB = case_when(
      v2x_regime_amb %in% c(0,1,2,3) ~ 1,   # closed/electoral autocracy (incl. lower-bound)
      v2x_regime_amb %in% c(4,5,6,7,8,9) ~ 0,
      TRUE ~ NA_real_
    ),
    
    # Condition 1_B: EXT_PRESSURE_PRO_RF (counter-liberal external leverage)
    # 1 iff no accession negotiations AND strong RF leverage present
    # i.e., EU_Status < 2  AND  TPI == 1
    EXT_PRESSURE_PRO_RF = ifelse(!is.na(EU_Status) & EU_Status < 2 & TPI == 1, 1, 0),
    
    
    # Condition 2_B: TERR_DISP (territorial dispute present)
    TERR_DISP = ifelse(Terr_Disputes == 1, 1, 0),
    
    # Condition 3_B: CIV_SOCIETY_AUT (weak/illiberal mobilisation)
    CIV_SOCIETY_AUT = ifelse(v2x_cspart < 0.55 | v2csanmvch_5 >= 0.5, 1, 0)
  ) %>%
  select(CaseID, OUTB, EXT_PRESSURE_PRO_RF, TERR_DISP, CIV_SOCIETY_AUT)

# Save calibrated dataset
write.csv(calibrated_outB, "calibrated_OUTB.csv", row.names = FALSE)

# Quick checks
print(lapply(calibrated_outB[, -1], function(x)
  if (is.numeric(x)) table(x, useNA = "ifany") else NULL))
summary(calibrated_outB)
head(calibrated_outB)

# ---------------------------------------------------------
# END SCRIPT OUTB
# ---------------------------------------------------------




