# ---------------------------------------------------------
# START SCRIPT: Necessity Analysis (Presence) — Outcome A
# ---------------------------------------------------------

suppressPackageStartupMessages(library(QCA))
set.seed(2025)  # reproducibility for any stochastic internals

# --- Load calibrated data
outA <- read.csv("calibrated_OUTA.csv", stringsAsFactors = FALSE)

# --- Sanity checks
required_cols <- c("OUTA","EXT_PRESSURE_PRO_EU","TERR_DISP","CIV_SOCIETY_DEM")
stopifnot(all(required_cols %in% names(outA)))
conds <- c("EXT_PRESSURE_PRO_EU","TERR_DISP","CIV_SOCIETY_DEM")

# --- Helper to safely extract consistency/coverage from pof() objects
tidy_pof_necessity <- function(pof_obj, cond) {
  ic <- try(pof_obj$incl.cov, silent = TRUE)
  if (inherits(ic, "try-error") || is.null(ic)) {
    return(data.frame(condition = cond, consistency = NA_real_, coverage = NA_real_))
  }
  df <- as.data.frame(ic)
  grab <- function(primary, alt) {
    if (primary %in% names(df)) as.numeric(df[[primary]])
    else if (alt %in% names(df)) as.numeric(df[[alt]])
    else NA_real_
  }
  # QCA versions differ: inclN/covN (necessity) vs incl/cov.r
  cons <- grab("inclN", "incl")
  covr <- grab("covN",  "cov.r")
  data.frame(
    condition   = cond,
    consistency = round(cons, 3),
    coverage    = round(covr, 3),
    stringsAsFactors = FALSE
  )
}

# --- Single-condition necessity (presence)
nec_list <- lapply(conds, function(v) pof(sprintf("%s <- OUTA", v), data = outA))
names(nec_list) <- conds
nec_tbl <- do.call(rbind, Map(tidy_pof_necessity, nec_list, names(nec_list)))
nec_tbl$necessary_90 <- nec_tbl$consistency >= 0.90

# --- Save & print results
write.csv(nec_tbl, "OUTA_necessity_single.csv", row.names = FALSE)
cat("\n=== Necessity (Presence) — Single Conditions ===\n")
print(nec_tbl)

# --- Optional (comment in if you also want to test negations as necessary):
# neg_tbl <- do.call(rbind, lapply(conds, function(v) {
#   tidy_pof_necessity(pof(sprintf("~%s <- OUTA", v), data = outA), paste0("~", v))
# }))
# neg_tbl$necessary_90 <- neg_tbl$consistency >= 0.90
# write.csv(neg_tbl, "OUTA_necessity_single_NEGATIONS.csv", row.names = FALSE)

# --- Combinations potentially necessary for OUTA
#     Capture full output (all), and a filtered view at incl.cut = .90
sink("OUTA_superSubset_necessity_full.txt")
print(
  superSubset(
    outA,
    outcome  = "OUTA",
    relation = "necessity"   # explore broadly; no cut to see everything
  )
)
sink()

sink("OUTA_superSubset_necessity_90.txt")
print(
  superSubset(
    outA,
    outcome  = "OUTA",
    relation = "necessity",
    incl.cut = 0.90           # only conjunctions/disjunctions meeting ≥ .90
  )
)
sink()

# --- Plots: XY plots (membership OUTA on y, condition on x)
#     
if (!dir.exists("fig_outA_xy")) dir.create("fig_outA_xy")
for (v in conds) {
  png(sprintf("fig_outA_xy/XY_OUTA_vs_%s.png", v), width = 1000, height = 800, res = 120)
  XYplot(outA[[v]], outA$OUTA, xlab = v, ylab = "OUTA")
  dev.off()
}

# --- Reproducibility footer
sink("OUTA_sessionInfo.txt"); sessionInfo(); sink()

# ---------------------------------------------------------
# END SCRIPT: Necessity Analysis (Presence) — Outcome A
# ---------------------------------------------------------

# ---------------------------------------------------------
# START SCRIPT: Necessity Analysis (Absence) — Outcome A
# Auditable + export-ready (flags ≥ .90; plots; logs)
# ---------------------------------------------------------

suppressPackageStartupMessages(library(QCA))
set.seed(2025)

# --- Load calibrated data
outA <- read.csv("calibrated_OUTA.csv", stringsAsFactors = FALSE)

# --- Sanity checks
required_cols <- c("OUTA","EXT_PRESSURE_PRO_EU","TERR_DISP","CIV_SOCIETY_DEM")
stopifnot(all(required_cols %in% names(outA)))
conds <- c("EXT_PRESSURE_PRO_EU","TERR_DISP","CIV_SOCIETY_DEM")

# --- Helper to safely extract consistency/coverage from pof() objects (necessity)
tidy_pof_necessity <- function(pof_obj, cond_label) {
  ic <- try(pof_obj$incl.cov, silent = TRUE)
  if (inherits(ic, "try-error") || is.null(ic)) {
    return(data.frame(condition = cond_label, consistency = NA_real_, coverage = NA_real_))
  }
  df <- as.data.frame(ic)
  grab <- function(primary, alt) {
    if (primary %in% names(df)) as.numeric(df[[primary]])
    else if (alt %in% names(df)) as.numeric(df[[alt]])
    else NA_real_
  }
  # QCA versions differ: inclN/covN (necessity) vs incl/cov.r
  cons <- grab("inclN", "incl")
  covr <- grab("covN",  "cov.r")
  data.frame(
    condition   = cond_label,
    consistency = round(cons, 3),
    coverage    = round(covr,  3),
    stringsAsFactors = FALSE
  )
}

# --- Single-condition necessity of ABSENCE (~X <- OUTA)
nec_abs_list <- lapply(conds, function(v) pof(sprintf("~%s <- OUTA", v), data = outA))
names(nec_abs_list) <- paste0("~", conds)

nec_abs_tbl <- do.call(
  rbind,
  Map(tidy_pof_necessity, nec_abs_list, names(nec_abs_list))
)
nec_abs_tbl$necessary_90 <- nec_abs_tbl$consistency >= 0.90

# --- Save & print results
write.csv(nec_abs_tbl, "OUTA_necessity_single_ABSENCE.csv", row.names = FALSE)
cat("\n=== Necessity (Absence) — Single Conditions (~X <- OUTA) ===\n")
print(nec_abs_tbl)

# --- Combinations potentially necessary (including negations)
#     Capture a full exploratory run and the ≥ .90-filtered run.
sink("OUTA_superSubset_necessity_ABS_full.txt")
print(
  superSubset(
    outA,
    outcome  = "OUTA",
    relation = "necessity"   # exploratory (no cut)
  )
)
sink()

sink("OUTA_superSubset_necessity_ABS_90.txt")
print(
  superSubset(
    outA,
    outcome  = "OUTA",
    relation = "necessity",
    incl.cut = 0.90
  )
)
sink()

# --- Plots (negated condition vs OUTA)
#     For negated X, use membership 1 - X (works for crisp or fuzzy).
if (!dir.exists("fig_outA_xy_abs")) dir.create("fig_outA_xy_abs")
for (v in conds) {
  x_neg <- 1 - as.numeric(outA[[v]])
  png(sprintf("fig_outA_xy_abs/XY_OUTA_vs_not_%s.png", v), width = 1000, height = 800, res = 120)
  XYplot(x_neg, outA$OUTA, xlab = paste0("~", v), ylab = "OUTA")
  dev.off()
}

# --- Reproducibility footer
sink("OUTA_sessionInfo.txt", append = TRUE); sessionInfo(); sink()

# ---------------------------------------------------------
# END SCRIPT: Necessity Analysis (Absence) — Outcome A
# ---------------------------------------------------------



# ---------------------------------------------------------
# START SCRIPT: Export Necessity (Presence only) — Outcome A
# (updated: no FREEDOMS; new condition names)
# ---------------------------------------------------------

library(QCA)
library(dplyr)
library(officer)
library(flextable)

# --- Load data
outA <- read.csv("calibrated_OUTA.csv", stringsAsFactors = FALSE)

# --- Settings (ORDER MATTERS)
outcome <- "OUTA"
conds   <- c("EXT_PRESSURE_PRO_EU", "TERR_DISP", "CIV_SOCIETY_DEM")  # fixed order
outfile <- "OUTA_necessity_presence.docx"

# --- Preflight: check the columns exist
missing_cols <- setdiff(c(outcome, conds), names(outA))
if (length(missing_cols) > 0) {
  stop("Missing columns in calibrated_OUTA.csv: ", paste(missing_cols, collapse = ", "))
}

# --- Robust extractor: try structured slots, fallback to parsing printed output
parse_pof_nec <- function(term, outcome, data) {
  obj <- pof(paste0(term, " <- ", outcome), data = data)
  
  # Try structured extraction (if available in this QCA version)
  # Look for common field names used by QCA::pof necessity output
  possible_fields <- c("inclN", "InclN", "incl", "incl.n",
                       "RoN", "ron", "covN", "cov.n", "coverage")
  vals <- list()
  
  for (nm in possible_fields) {
    if (!is.null(obj[[nm]])) vals[[nm]] <- obj[[nm]]
  }
  
  # If we found the canonical trio, return directly
  if (length(intersect(names(vals), c("inclN","InclN"))) >= 1 &&
      length(intersect(names(vals), c("RoN","ron"))) >= 1 &&
      length(intersect(names(vals), c("covN","cov.n","coverage"))) >= 1) {
    
    inclN <- coalesce(vals$inclN, vals$InclN)
    RoN   <- coalesce(vals$RoN,   vals$ron)
    covN  <- coalesce(vals$covN,  vals$`cov.n`, vals$coverage)
    
    return(data.frame(Condition = term,
                      inclN = as.numeric(inclN)[1],
                      RoN   = as.numeric(RoN)[1],
                      covN  = as.numeric(covN)[1]))
  }
  
  # --- Fallback: parse printed output (version-agnostic)
  txt <- capture.output(print(obj))
  i <- which(grepl(term, txt, fixed = TRUE))[1]
  if (is.na(i)) { 
    cand <- grep("^\\s*\\d+\\s+.*\\d", txt)
    i <- cand[1]
  }
  if (is.na(i)) {
    return(data.frame(Condition=term, inclN=NA_real_, RoN=NA_real_, covN=NA_real_))
  }
  
  line <- txt[i]
  nums <- regmatches(line, gregexpr("[0-9]+\\.?[0-9]*", line))[[1]]
  if (length(nums) < 3) {
    return(data.frame(Condition=term, inclN=NA_real_, RoN=NA_real_, covN=NA_real_))
  }
  vals_num <- as.numeric(tail(nums, 3))
  data.frame(Condition=term, inclN=vals_num[1], RoN=vals_num[2], covN=vals_num[3])
}

# --- Compute (no sorting; keep the given order)
nec_presence_df <- do.call(rbind, lapply(conds, function(nm) parse_pof_nec(nm, outcome, outA))) |>
  mutate(across(c(inclN, RoN, covN), ~ round(.x, 3)),
         Condition = factor(Condition, levels = conds)) |>
  arrange(Condition) |>
  mutate(Condition = as.character(Condition))  # back to character for display

# --- Console check (fixed order)
cat("\n--- Necessity (Presence) — X <- OUTA (fixed order) ---\n")
print(nec_presence_df, row.names = FALSE)

# --- Word table
ft <- flextable(nec_presence_df) |> autofit() |> theme_vanilla()
ft <- align(ft, align = "center", part = "all")
ft <- align(ft, j = "Condition", align = "left", part = "body")
ft <- bold(ft, part = "header", bold = TRUE)

doc <- read_docx()
doc <- body_add_par(doc, "Outcome A — Necessity (Presence of conditions)", style = "heading 1")
doc <- body_add_par(doc, "X ← OUTA", style = "heading 2")
doc <- body_add_flextable(doc, ft)
doc <- body_add_par(doc,
                    "Notes: inclN = inclusion (necessity), RoN = relevance of necessity, covN = coverage.",
                    style = "Normal"
)

print(doc, target = outfile)
cat("Saved DOCX: ", normalizePath(outfile), "\n", sep = "")

# ---------------------------------------------------------
# END SCRIPT: Export Necessity (Presence only) — Outcome A
# ---------------------------------------------------------


# ---------------------------------------------------------
# START SCRIPT: Export Necessity (Absence only) — Outcome A
# (updated: no FREEDOMS; new condition names)
# ---------------------------------------------------------

library(QCA)
library(dplyr)
library(officer)
library(flextable)

# --- Load data
outA <- read.csv("calibrated_OUTA.csv", stringsAsFactors = FALSE)

# --- Settings (ORDER MATTERS)
outcome   <- "OUTA"
conds     <- c("EXT_PRESSURE_PRO_EU", "TERR_DISP", "CIV_SOCIETY_DEM")   # base order
neg_conds <- paste0("~", conds)                                          # negations in the same order
outfile   <- "OUTA_necessity_absence.docx"

# --- Preflight: check the columns exist (for non-negated names + outcome)
missing_cols <- setdiff(c(outcome, conds), names(outA))
if (length(missing_cols) > 0) {
  stop("Missing columns in calibrated_OUTA.csv: ", paste(missing_cols, collapse = ", "))
}

# --- Robust extractor: parse printed pof() output (tilde-safe)
parse_pof_nec <- function(term, outcome, data) {
  obj <- pof(paste0(term, " <- ", outcome), data = data)
  txt <- capture.output(print(obj))
  i <- which(grepl(term, txt, fixed = TRUE))[1]
  if (is.na(i)) { 
    cand <- grep("^\\s*\\d+\\s+.*\\d", txt)
    i <- cand[1]
  }
  if (is.na(i)) return(data.frame(Condition=term, inclN=NA_real_, RoN=NA_real_, covN=NA_real_))
  line <- txt[i]
  nums <- regmatches(line, gregexpr("[0-9]+\\.?[0-9]*", line))[[1]]
  if (length(nums) < 3) return(data.frame(Condition=term, inclN=NA_real_, RoN=NA_real_, covN=NA_real_))
  vals <- as.numeric(tail(nums, 3))
  data.frame(Condition=term, inclN=vals[1], RoN=vals[2], covN=vals[3])
}

# --- Compute (keep the given order)
nec_absence_df <- do.call(rbind, lapply(neg_conds, function(nm) parse_pof_nec(nm, outcome, outA))) |>
  mutate(across(c(inclN, RoN, covN), ~ round(.x, 3)),
         Condition = factor(Condition, levels = neg_conds)) |>
  arrange(Condition) |>
  mutate(Condition = as.character(Condition))  # back to character for display

# --- Console check (fixed order)
cat("\n--- Necessity (Absence) — ~X <- OUTA (fixed order) ---\n")
print(nec_absence_df, row.names = FALSE)

# --- Word table
ft <- flextable(nec_absence_df) |> autofit() |> theme_vanilla()
ft <- align(ft, align = "center", part = "all")
ft <- align(ft, j = "Condition", align = "left", part = "body")
ft <- bold(ft, part = "header", bold = TRUE)

doc <- read_docx()
doc <- body_add_par(doc, "Outcome A — Necessity (Absence of conditions)", style = "heading 1")
doc <- body_add_par(doc, "~X ← OUTA", style = "heading 2")
doc <- body_add_flextable(doc, ft)
doc <- body_add_par(doc,
                    "Notes: inclN = inclusion (necessity), RoN = relevance of necessity, covN = coverage. Crisp sets; analysis performed only for OUTA (not ~OUTA).",
                    style = "Normal"
)

print(doc, target = outfile)
cat("Saved DOCX: ", normalizePath(outfile), "\n", sep = "")

# ---------------------------------------------------------
# END SCRIPT: Export Necessity (Absence only) — Outcome A
# ---------------------------------------------------------


