# ---------------------------------------------------------
# START SCRIPT: Robustness Tests with retention() - Outcome A
# ---------------------------------------------------------

suppressPackageStartupMessages(library(QCA))

# --- Load calibrated data for Outcome A
outA <- read.csv("calibrated_OUTA.csv", stringsAsFactors = FALSE)

# --- Required columns check
required <- c("OUTA", "EXT_PRESSURE_PRO_EU", "TERR_DISP", "CIV_SOCIETY_DEM")
stopifnot(all(required %in% names(outA)))

# --- Conditions 
conds <- c("EXT_PRESSURE_PRO_EU", "TERR_DISP", "CIV_SOCIETY_DEM")

# --- Helper to run retention safely (returns NA if it fails)
safe_retention <- function(data, outcome, conditions, incl.cut, n.cut, type, dependent, n.pert) {
  res <- try(retention(
    data,
    outcome    = outcome,
    conditions = conditions,
    incl.cut   = incl.cut,
    n.cut      = n.cut,
    type       = type,       # "corruption" or "deletion"
    dependent  = dependent,  # TRUE per your setup
    n.pert     = n.pert
  ), silent = TRUE)
  if (inherits(res, "try-error")) return(NA_real_)
  as.numeric(res)
}

# --- Runner for a given inclusion cutoff; returns a data.frame and writes CSV
run_retention_block <- function(incl_cut, file_tag) {
  set.seed(2025)  # reproducibility for stochastic perturbations
  
  rows <- lapply(1:3, function(pert) {
    c_cor <- safe_retention(outA, "OUTA", conds, incl_cut, n.cut = 1,
                            type = "corruption", dependent = TRUE, n.pert = pert)
    c_del <- safe_retention(outA, "OUTA", conds, incl_cut, n.cut = 1,
                            type = "deletion",   dependent = TRUE, n.pert = pert)
    data.frame(
      n.pert     = pert,
      corruption = round(c_cor, 3),
      deletion   = round(c_del, 3),
      stringsAsFactors = FALSE
    )
  })
  
  df <- do.call(rbind, rows)
  
  # Console print
  cat(sprintf("\n--- Retention results (incl.cut = %.2f) ---\n", incl_cut))
  print(df, row.names = FALSE)
  
  # Save CSV
  out_csv <- sprintf("OUTA_retention_%s.csv", file_tag)
  write.csv(df, out_csv, row.names = FALSE)
  cat("[Saved]", normalizePath(out_csv), "\n")
  
  invisible(df)
}

# --- Run primary (0.80) and robustness (0.75)
res_080 <- run_retention_block(0.80, "080")
res_075 <- run_retention_block(0.75, "075")

# ---------------------------------------------------------
# END SCRIPT: Robustness Tests with retention() - Outcome A
# ---------------------------------------------------------
