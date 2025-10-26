# ---------------------------------------------------------
# START SCRIPT: Robustness Tests with retention() - Outcome B
# ---------------------------------------------------------

library(QCA)

set.seed(1234)  # reproducible corruption/deletion draws

# Load calibrated data for Outcome B
outB <- read.csv("calibrated_OUTB.csv", stringsAsFactors = FALSE)

# Define conditions (UPDATED)
conds <- c("EXT_PRESSURE_PRO_RF", "TERR_DISP", "CIV_SOCIETY_AUT")

# Loop through n.pert = 1, 2, 3 for both corruption and deletion
for (pert in 1:3) {
  
  # Corruption test
  ret_cor <- retention(outB,
                       outcome    = "OUTB",
                       conditions = conds,
                       incl.cut   = 0.80,
                       pri.cut    = 0.50,
                       n.cut      = 1,
                       type       = "corruption",
                       dependent  = TRUE,
                       n.pert     = pert)
  
  # Deletion test
  ret_del <- retention(outB,
                       outcome    = "OUTB",
                       conditions = conds,
                       incl.cut   = 0.80,
                       pri.cut    = 0.50,
                       n.cut      = 1,
                       type       = "deletion",
                       dependent  = TRUE,
                       n.pert     = pert)
  
  # Print results
  cat("\n--- Retention results for OUTB (n.pert =", pert, ") ---\n")
  cat("Corruption:", ret_cor, "\n")
  cat("Deletion:  ", ret_del, "\n")
}

# ---------------------------------------------------------
# END SCRIPT: Robustness Tests with retention() - Outcome B
# ---------------------------------------------------------


