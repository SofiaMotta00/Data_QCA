# =========================================================
# START SCRIPT: Truth Table — Outcome A (incl.cut = 0.8, CaseID labels)
# =========================================================

library(QCA)

# --- Load calibrated data for Outcome A
outA <- read.csv("calibrated_OUTA.csv")

# --- Replace rownames with CaseIDs (so truthTable shows them instead of numbers)
rownames(outA) <- outA$CaseID

# --- Truth table with incl.cut = 0.8
ttA_080 <- truthTable(
  outA,
  outcome     = "OUTA",
  conditions  = c("EXT_PRESSURE", "TERR_DISP", "CIV_SOCIETY", "FREEDOMS"),
  incl.cut    = 0.8,
  n.cut       = 1,
  show.cases  = TRUE
)

cat("\n--- Truth Table for OUTA (incl.cut = 0.8, CaseIDs) ---\n")
print(ttA_080)

# =========================================================
# END SCRIPT: Truth Table — Outcome A (incl.cut = 0.8, CaseID labels)
# =========================================================
# ---------------------------------------------------------
# START SCRIPT: Minimisation - Outcome A (Complex, Parsimonious, Intermediate)
# ---------------------------------------------------------

library(QCA)

# Load calibrated data for Outcome A
outA <- read.csv("calibrated_OUTA.csv")

# Replace rownames with CaseIDs (so solutions show them instead of numbers)
rownames(outA) <- outA$CaseID

# Recreate truth table with incl.cut = 0.8
ttA_080 <- truthTable(outA,
                      outcome = "OUTA",
                      conditions = c("EXT_PRESSURE", "TERR_DISP", "CIV_SOCIETY", "FREEDOMS"),
                      incl.cut = 0.8,
                      n.cut = 1,
                      show.cases = TRUE)

# ---------------------------------------------------------
# 1. Complex (Conservative) solution
# ---------------------------------------------------------
solA_complex <- minimize(ttA_080,
                         details = TRUE,
                         show.cases = TRUE)

cat("\n--- Complex (Conservative) Solution for OUTA ---\n")
print(solA_complex)

# ---------------------------------------------------------
# 2. Parsimonious solution (includes all logical remainders)
# ---------------------------------------------------------
solA_pars <- minimize(ttA_080,
                      include = "?",
                      details = TRUE,
                      show.cases = TRUE)

cat("\n--- Parsimonious Solution for OUTA ---\n")
print(solA_pars)

# ---------------------------------------------------------
# 3. Intermediate solution (guided by directional expectations E1–E4)
# Directional expectations: 
# EXT_PRESSURE = 1 (positive effect expected)
# TERR_DISP = 0 (negative effect expected → ~TERR_DISP positive)
# CIV_SOCIETY = 1 (positive effect expected)
# FREEDOMS = 1 (positive effect expected)
# ---------------------------------------------------------
solA_inter <- minimize(ttA_080,
                       include = "?",
                       dir.exp = c(1, 0, 1, 1),
                       details = TRUE,
                       show.cases = TRUE)

cat("\n--- Intermediate Solution for OUTA (with directional expectations E1–E4) ---\n")
print(solA_inter)

# ---------------------------------------------------------
# END SCRIPT: Minimisation - Outcome A (Complex, Parsimonious, Intermediate)
# ---------------------------------------------------------
