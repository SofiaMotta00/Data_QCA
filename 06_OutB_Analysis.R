# ---------------------------------------------------------
# START SCRIPT: Necessity Analysis - Outcome B
# ---------------------------------------------------------

library(QCA)

# Load calibrated data for Outcome B
outB <- read.csv("calibrated_OUTB.csv")

# Test necessity of each single condition for OUTB
necB <- list(
  EXT_PRESSURE_AUT = pof("EXT_PRESSURE_AUT <- OUTB", data = outB),
  TERR_DISP        = pof("TERR_DISP <- OUTB", data = outB),
  CIV_SOCIETY      = pof("CIV_SOCIETY <- OUTB", data = outB),
  FREEDOMS         = pof("FREEDOMS <- OUTB", data = outB)
)

# Print results
print(necB)

# Optional: explore possible necessary conjunctions/disjunctions
superSubset(outB, outcome = "OUTB", incl.cut = 0.9, relation = "necessity")

# ---------------------------------------------------------
# END SCRIPT: Necessity Analysis - Outcome B
# ---------------------------------------------------------
