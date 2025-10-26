# START SCRIPT: HYBRIDS

library(dplyr)

# Load both calibrated datasets
outA <- read.csv("calibrated_OUTA.csv")
outB <- read.csv("calibrated_OUTB.csv")

# Merge them by CaseID
merged <- merge(outA, outB, by = "CaseID", suffixes = c("_A", "_B"))

# Identify hybrids: OUTA == 0 and OUTB == 0
hybrids <- merged %>%
  filter(OUTA == 0 & OUTB == 0)

# Show them
print(hybrids)

# Count them
cat("Number of hybrids:", nrow(hybrids), "\n")

# Save to file
write.csv(hybrids, "hybrid_cases.csv", row.names = FALSE)

