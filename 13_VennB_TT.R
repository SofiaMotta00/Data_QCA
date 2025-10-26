# ---------------------------------------------------------
# START SCRIPT: Truth Table Venn Diagram Outcome B
# ---------------------------------------------------------

# 1) Set working directory (your path)
setwd("~/QCA R/Master's Dissertation/Data_QCA")

# 2) Parameters
incl_cut <- 0.80
n_cut    <- 1

# 3) Packages  (keep BOTH, as in your old script)
req_pkgs <- c("QCA", "venn")
new_pkgs <- req_pkgs[!(req_pkgs %in% installed.packages()[, "Package"])]
if (length(new_pkgs)) install.packages(new_pkgs, dependencies = TRUE)

library(QCA)
library(venn)

# 4) Output folders
base_dir <- file.path(getwd(), "Venn_B")          # main folder
out_dir  <- file.path(base_dir, "TruthTable_B")   # subfolder for truth-table Venns
dir.create(base_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(out_dir,  showWarnings = FALSE, recursive = TRUE)

# 5) Load calibrated crisp data (Outcome B)
# Expected columns: CaseID, OUTB, EXT_PRESSURE_PRO_RF, TERR_DISP, CIV_SOCIETY_AUT
dat <- read.csv("calibrated_OUTB.csv", stringsAsFactors = FALSE, check.names = FALSE)

# 6) Basic hygiene
names(dat) <- trimws(names(dat))
need_cols <- c("CaseID","OUTB","EXT_PRESSURE_PRO_RF","TERR_DISP","CIV_SOCIETY_AUT")
stopifnot(all(need_cols %in% names(dat)))
rownames(dat) <- trimws(dat$CaseID)

# set order around the Venn (edit if you prefer another order)
conds <- c("EXT_PRESSURE_PRO_RF", "TERR_DISP", "CIV_SOCIETY_AUT")
datB  <- dat[, c("OUTB", conds), drop = FALSE]

# Trim, coerce to integer 0/1
for (v in names(datB)) datB[[v]] <- trimws(as.character(datB[[v]]))
for (v in names(datB)) datB[[v]][datB[[v]] %in% c("", "NA", "NaN")] <- NA
datB[] <- lapply(datB, function(x) suppressWarnings(as.integer(x)))

# Validate: flag any non-binary or missing cells
bad_rows <- NULL
for (v in names(datB)) {
  idx <- which(!(datB[[v]] %in% c(0,1)))
  if (length(idx)) {
    bad_rows <- rbind(
      bad_rows,
      data.frame(CaseID = rownames(datB)[idx], Column = v, Value = dat[[v]][idx], stringsAsFactors = FALSE)
    )
  }
}
if (!is.null(bad_rows)) {
  bad_file <- file.path(out_dir, "NON_BINARY_or_MISSING_values_OUTB.csv")
  write.csv(bad_rows, bad_file, row.names = FALSE)
  stop(paste0("Non-binary/missing values detected. Please fix and re-run. See: ", bad_file))
}

# 7) Truth table for Outcome B (asymmetric; B-only)
ttB <- truthTable(
  datB,
  outcome    = "OUTB",
  conditions = conds,
  incl.cut   = incl_cut,
  n.cut      = n_cut,
  show.cases = TRUE
)

cat("\n--- Truth Table for OUTB (incl.cut = ", incl_cut, ", n.cut = ", n_cut, ") ---\n", sep = "")
print(ttB)

# Save truth-table artifacts
saveRDS(ttB, file = file.path(out_dir, "ttB_outcomeB_incl080_n1.rds"))
tt_df <- ttB$tt
tt_df$config <- apply(tt_df[, conds, drop = FALSE], 1, paste0, collapse = "")
tt_df$cases  <- vapply(tt_df$cases, function(x) paste(x, collapse = ";"), "")
tt_df <- tt_df[, c("config", conds, "OUT", "n", "incl", "PRI", "cases")]
write.csv(tt_df, file.path(out_dir, "ttB_outcomeB_incl080_n1.csv"), row.names = FALSE)

# 8) Truth-table Venn (keep same call signature as your old script)
png(file.path(out_dir, "venn_OUTB_tt_counts_opacity.png"),
    width = 2000, height = 1500, res = 200)
venn(ttB,
     counts  = TRUE,              # number of cases per configuration
     opacity = ttB$tt$incl,       # shade by inclusion (higher = less transparent)
     ilcs    = 0.8,
     sncs    = 1.0,
     borders = TRUE, box = TRUE)
dev.off()

# Optional variant: intersection IDs instead of counts
png(file.path(out_dir, "venn_OUTB_tt_ilabels.png"),
    width = 2000, height = 1500, res = 200)
venn(ttB, counts = FALSE, ilabels = TRUE, borders = TRUE, box = TRUE)
dev.off()

# 9) Reproducibility
sink(file.path(out_dir, "sessionInfo.txt")); print(sessionInfo()); sink()
cat("\nAll Outcome-B Venn outputs saved to: ", normalizePath(out_dir), "\n", sep = "")

# ---------------------------------------------------------
# END SCRIPT
# ---------------------------------------------------------
