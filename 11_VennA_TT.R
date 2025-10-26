# ---------------------------------------------------------
# START SCRIPT: Truth Table Venn Diagram — Outcome A (incl.cut = 0.80)
# ---------------------------------------------------------

# 1) Set working directory (your path)
setwd("~/QCA R/Master's Dissertation/Data_QCA")

# 2) Parameters
incl_cut <- 0.80
pri_cut  <- 0.50
n_cut    <- 1

# 3) Packages
req_pkgs <- c("QCA", "venn")
new_pkgs <- req_pkgs[!(req_pkgs %in% installed.packages()[, "Package"])]
if (length(new_pkgs)) install.packages(new_pkgs, dependencies = TRUE)

library(QCA)
library(venn)

# 4) Output folder
out_dir <- file.path(getwd(), "Venn_A")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# 5) Load calibrated crisp data
# Expected columns: CaseID, OUTA, EXT_PRESSURE_PRO_EU, TERR_DISP, CIV_SOCIETY_DEM
dat <- read.csv("calibrated_OUTA.csv", stringsAsFactors = FALSE, check.names = FALSE)

# 6) Basic hygiene
names(dat) <- trimws(names(dat))
stopifnot(all(c("CaseID","OUTA","EXT_PRESSURE_PRO_EU","TERR_DISP","CIV_SOCIETY_DEM") %in% names(dat)))
rownames(dat) <- trimws(dat$CaseID)

conds <- c("EXT_PRESSURE_PRO_EU", "TERR_DISP", "CIV_SOCIETY_DEM")
datA  <- dat[, c("OUTA", conds), drop = FALSE]

# Trim, clean to 0/1 integers
for (v in names(datA)) datA[[v]] <- trimws(as.character(datA[[v]]))
for (v in names(datA)) datA[[v]][datA[[v]] %in% c("", "NA", "NaN")] <- NA
datA[] <- lapply(datA, function(x) suppressWarnings(as.integer(x)))

# Validate: flag any non-binary or missing cells
bad_rows <- NULL
for (v in names(datA)) {
  idx <- which(!(datA[[v]] %in% c(0,1)))
  if (length(idx)) {
    bad_rows <- rbind(
      bad_rows,
      data.frame(CaseID = rownames(datA)[idx], Column = v, Value = dat[[v]][idx], stringsAsFactors = FALSE)
    )
  }
}
if (!is.null(bad_rows)) {
  bad_file <- file.path(out_dir, "NON_BINARY_or_MISSING_values_OUTA.csv")
  write.csv(bad_rows, bad_file, row.names = FALSE)
  stop(paste0("Non-binary/missing values detected. Please fix and re-run. See: ", bad_file))
}

# 7) Truth table for Outcome A (asymmetric; no reference to B)
ttA <- truthTable(
  datA,
  outcome    = "OUTA",
  conditions = conds,
  incl.cut   = incl_cut,
  pri.cut    = pri_cut,
  n.cut      = n_cut,
  show.cases = TRUE
)

cat("\n--- Truth Table for OUTA (incl.cut = ", incl_cut, ", n.cut = ", n_cut, ") ---\n", sep = "")
print(ttA)

# Save truth-table artifacts
saveRDS(ttA, file = file.path(out_dir, "ttA_outcomeA_incl080_n1.rds"))
tt_df <- ttA$tt
tt_df$config <- apply(tt_df[, conds, drop = FALSE], 1, paste0, collapse = "")
tt_df$cases  <- vapply(tt_df$cases, function(x) paste(x, collapse = ";"), "")
tt_df <- tt_df[, c("config", conds, "OUT", "n", "incl", "PRI", "cases")]
write.csv(tt_df, file.path(out_dir, "ttA_outcomeA_incl080_n1.csv"), row.names = FALSE)

# 8) Truth-table Venn (Dușa)
# Use inclusion as opacity (numeric-safe)
opacity_vals <- suppressWarnings(as.numeric(ttA$tt$incl))
opacity_vals[is.na(opacity_vals)] <- 0

png(file.path(out_dir, "venn_OUTA_tt_counts_opacity_080.png"),
    width = 2000, height = 1500, res = 200)
venn(ttA,
     counts  = TRUE,              # number of cases in each configuration
     opacity = opacity_vals,      # shade by inclusion (higher = less transparent)
     ilcs    = 0.8,
     sncs    = 1.0,
     borders = TRUE, box = TRUE)
dev.off()

# Optional variant: intersection IDs instead of counts
png(file.path(out_dir, "venn_OUTA_tt_ilabels_080.png"),
    width = 2000, height = 1500, res = 200)
venn(ttA, counts = FALSE, ilabels = TRUE, borders = TRUE, box = TRUE)
dev.off()

# 9) Reproducibility
sink(file.path(out_dir, "sessionInfo_080.txt")); print(sessionInfo()); sink()
cat("\nAll Outcome-A Venn outputs saved to: ", normalizePath(out_dir), "\n", sep = "")

# ---------------------------------------------------------
# END SCRIPT
# ---------------------------------------------------------
