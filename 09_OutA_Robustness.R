# ---------------------------------------------------------
# START SCRIPT: Robustness Tests with retention() - Outcome A
# ---------------------------------------------------------

library(QCA)

# Load calibrated data for Outcome A
outA <- read.csv("calibrated_OUTA.csv")

# Define conditions
conds <- c("EXT_PRESSURE", "TERR_DISP", "CIV_SOCIETY", "FREEDOMS")

# Loop through n.pert = 1, 2, 3 for both corruption and deletion
for (pert in 1:3) {
  
  # Corruption test
  ret_cor <- retention(outA,
                       outcome = "OUTA",
                       conditions = conds,
                       incl.cut = 0.8,
                       n.cut = 1,
                       type = "corruption",
                       dependent = TRUE,
                       n.pert = pert)
  
  # Deletion test
  ret_del <- retention(outA,
                       outcome = "OUTA",
                       conditions = conds,
                       incl.cut = 0.8,
                       n.cut = 1,
                       type = "deletion",
                       dependent = TRUE,
                       n.pert = pert)
  
  # Print results
  cat("\n--- Retention results (n.pert =", pert, ") ---\n")
  cat("Corruption:", ret_cor, "\n")
  cat("Deletion:  ", ret_del, "\n")
}

# ---------------------------------------------------------
# END SCRIPT: Robustness Tests with retention() - Outcome A
# ---------------------------------------------------------
