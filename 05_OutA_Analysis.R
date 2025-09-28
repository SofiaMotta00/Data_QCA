# ---------------------------------------------------------
# START SCRIPT: Necessity Analysis - Outcome A
# ---------------------------------------------------------

library(QCA)

# Load calibrated data for Outcome A
outA <- read.csv("calibrated_OUTA.csv")

# Test necessity of each single condition for OUTA
necA <- list(
  EXT_PRESSURE = pof("EXT_PRESSURE <- OUTA", data = outA),
  TERR_DISP    = pof("TERR_DISP <- OUTA", data = outA),
  CIV_SOCIETY  = pof("CIV_SOCIETY <- OUTA", data = outA),
  FREEDOMS     = pof("FREEDOMS <- OUTA", data = outA)
)

# Print results
print(necA)

# Optional: explore possible necessary conjunctions/disjunctions
superSubset(outA, outcome = "OUTA", incl.cut = 0.9, relation = "necessity")

# ---------------------------------------------------------
# END SCRIPT: Necessity Analysis - Outcome A
# ---------------------------------------------------------
