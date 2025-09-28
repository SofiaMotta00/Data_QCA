# ---------------------------------------------------------
# START SCRIPT: Truth Table - Outcome B (incl.cut = 0.8, CaseID labels)
# ---------------------------------------------------------

library(QCA)

# Load calibrated data for Outcome B
outB <- read.csv("calibrated_OUTB.csv")

# Replace rownames with CaseIDs (so truthTable shows them instead of numbers)
rownames(outB) <- outB$CaseID

# Truth table with incl.cut = 0.8
ttB_080 <- truthTable(outB,
                      outcome = "OUTB",
                      conditions = c("EXT_PRESSURE_AUT", "TERR_DISP", "CIV_SOCIETY", "FREEDOMS"),
                      incl.cut = 0.8,
                      n.cut = 1,
                      show.cases = TRUE)

cat("\n--- Truth Table for OUTB (incl.cut = 0.8, CaseIDs) ---\n")
print(ttB_080)

# ---------------------------------------------------------
# END SCRIPT: Truth Table - Outcome B (incl.cut = 0.8, CaseID labels)
# ---------------------------------------------------------

# ---------------------------------------------------------
# START SCRIPT: Minimisation - Outcome B (Complex, Parsimonious, Intermediate)
# ---------------------------------------------------------

library(QCA)

# Load calibrated data for Outcome B
outB <- read.csv("calibrated_OUTB.csv")
rownames(outB) <- outB$CaseID

# Recreate truth table (ensures consistent inputs)
ttB_080 <- truthTable(outB,
                      outcome    = "OUTB",
                      conditions = c("EXT_PRESSURE_AUT", "TERR_DISP", "CIV_SOCIETY", "FREEDOMS"),
                      incl.cut   = 0.8,
                      n.cut      = 1,
                      show.cases = TRUE)

# ---------------------------------------------------------
# 1. Complex (Conservative) solution — only observed configurations
# ---------------------------------------------------------
solB_complex <- minimize(ttB_080,
                         details     = TRUE,
                         show.cases  = TRUE)

cat("\n--- Complex (Conservative) Solution for OUTB ---\n")
print(solB_complex)

# ---------------------------------------------------------
# 2. Parsimonious solution — include all logical remainders ("?")
# ---------------------------------------------------------
solB_pars <- minimize(ttB_080,
                      include     = "?",
                      details     = TRUE,
                      show.cases  = TRUE)

cat("\n--- Parsimonious Solution for OUTB ---\n")
print(solB_pars)

# ---------------------------------------------------------
# 3. Intermediate solution — guided by directional expectations (E5)
#
# E5 expectation for autocratisation:
#   EXT_PRESSURE_AUT = 1  (counter-liberal leverage present)
#   TERR_DISP        = 1  (territorial dispute present)
#   CIV_SOCIETY      = 1  (weak/illiberal civil society present)
#   FREEDOMS         = 1  (suppressed freedoms present)
#
# Map to dir.exp in the same order as 'conditions' above:
# dir.exp = c(1, 1, 1, 1)
# ---------------------------------------------------------
solB_inter <- minimize(ttB_080,
                       include     = "?",
                       dir.exp     = c(1, 1, 1, 1),
                       details     = TRUE,
                       show.cases  = TRUE)

cat("\n--- Intermediate Solution for OUTB (with directional expectations E5) ---\n")
print(solB_inter)

# (Optional) Inspect prime-implicant charts if you want:
# cat("\nPI chart — Conservative:\n"); print(solB_complex$PIchart)
# cat("\nPI chart — Parsimonious:\n"); print(solB_pars$PIchart)
# cat("\nPI chart — Intermediate (C1P1):\n"); print(solB_inter$i.sol$C1P1$PIchart)

# ---------------------------------------------------------
# END SCRIPT: Minimisation - Outcome B (Complex, Parsimonious, Intermediate)
# ---------------------------------------------------------


# ---------------------------------------------------------
# START SCRIPT: Export Truth Table - Outcome B
# ---------------------------------------------------------

library(QCA)

# Load calibrated data for Outcome B
outB <- read.csv("calibrated_OUTB.csv")
rownames(outB) <- outB$CaseID

# Build truth table
ttB_080 <- truthTable(outB,
                      outcome = "OUTB",
                      conditions = c("EXT_PRESSURE_AUT", "TERR_DISP", "CIV_SOCIETY", "FREEDOMS"),
                      incl.cut = 0.8,
                      n.cut = 1,
                      show.cases = TRUE)

# Export truth table to CSV (Excel format)
write.csv(ttB_080$tt, "TruthTable_OUTB.csv", row.names = FALSE)

cat("\nTruth table for OUTB exported as 'TruthTable_OUTB.csv'\n")

# ---------------------------------------------------------
# END SCRIPT: Export Truth Table - Outcome B
# ---------------------------------------------------------

# ---------------------------------------------------------
# START SCRIPT: Export Solution Tables - Outcome B (fixed)
# ---------------------------------------------------------

library(QCA)
library(openxlsx)

# Load calibrated data
outB <- read.csv("calibrated_OUTB.csv")
rownames(outB) <- outB$CaseID

# Truth table
ttB_080 <- truthTable(outB,
                      outcome = "OUTB",
                      conditions = c("EXT_PRESSURE_AUT", "TERR_DISP", "CIV_SOCIETY", "FREEDOMS"),
                      incl.cut = 0.8,
                      n.cut = 1,
                      show.cases = TRUE)

# Run solutions
solB_complex <- minimize(ttB_080, details = TRUE, show.cases = TRUE)
solB_pars    <- minimize(ttB_080, include = "?", details = TRUE, show.cases = TRUE)
solB_inter   <- minimize(ttB_080, include = "?",
                         dir.exp = c("EXT_PRESSURE_AUT", "TERR_DISP", "CIV_SOCIETY", "FREEDOMS"),
                         details = TRUE, show.cases = TRUE)

# Function to turn a solution object into a data frame
solution_to_df <- function(sol) {
  data.frame(
    Solution = sol$solution,              # expression
    inclS = sol$IC$incl.cov$inclS,        # consistency
    PRI   = sol$IC$incl.cov$PRI,          # PRI consistency
    covS  = sol$IC$incl.cov$covS,         # raw coverage
    covU  = sol$IC$incl.cov$covU          # unique coverage
  )
}

# Extract as data frames
solB_complex_df <- solution_to_df(solB_complex)
solB_pars_df    <- solution_to_df(solB_pars)
solB_inter_df   <- solution_to_df(solB_inter)

# Export to Excel
wb <- createWorkbook()
addWorksheet(wb, "Complex Solution B")
addWorksheet(wb, "Parsimonious Solution B")
addWorksheet(wb, "Intermediate Solution B")

writeData(wb, "Complex Solution B", solB_complex_df)
writeData(wb, "Parsimonious Solution B", solB_pars_df)
writeData(wb, "Intermediate Solution B", solB_inter_df)

saveWorkbook(wb, "Solutions_OUTB.xlsx", overwrite = TRUE)

# ---------------------------------------------------------
# END SCRIPT: Export Solution Tables - Outcome B (fixed)
# ---------------------------------------------------------
