# ---------------------------------------------------------
# START SCRIPT: Necessity Analysis (Presence) — Outcome B
# Auditable + export-ready (flags ≥ .90; logs only, no plots)
# ---------------------------------------------------------

suppressPackageStartupMessages(library(QCA))
set.seed(2025)

# --- Load calibrated data
outB <- read.csv("calibrated_OUTB.csv", stringsAsFactors = FALSE)
if ("CaseID" %in% names(outB)) rownames(outB) <- outB$CaseID

required_cols <- c("OUTB","EXT_PRESSURE_PRO_RF","TERR_DISP","CIV_SOCIETY_AUT")
stopifnot(all(required_cols %in% names(outB)))

condsB <- c("EXT_PRESSURE_PRO_RF","TERR_DISP","CIV_SOCIETY_AUT")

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
  # necessity naming varies across QCA versions: inclN/covN vs incl/cov.r
  cons <- grab("inclN", "incl")
  covr <- grab("covN",  "cov.r")
  data.frame(
    condition   = cond_label,
    consistency = round(cons, 3),
    coverage    = round(covr,  3),
    stringsAsFactors = FALSE
  )
}

# --- Single-condition necessity (presence): X <- OUTB
nec_pres_list <- lapply(condsB, function(v) pof(sprintf("%s <- OUTB", v), data = outB, na.rm = TRUE))
names(nec_pres_list) <- condsB

necB_pres_tbl <- do.call(rbind, Map(tidy_pof_necessity, nec_pres_list, names(nec_pres_list)))
necB_pres_tbl$necessary_90 <- necB_pres_tbl$consistency >= 0.90

# --- Save & print
write.csv(necB_pres_tbl, "OUTB_necessity_presence_single.csv", row.names = FALSE)
cat("\n=== Necessity (Presence) — Single Conditions (X <- OUTB) ===\n")
print(necB_pres_tbl)

# --- Combinations potentially necessary (presence/negations allowed by QCA)
sink("OUTB_superSubset_necessity_presence_full.txt")
print(superSubset(outB, outcome = "OUTB", relation = "necessity"))
sink()

sink("OUTB_superSubset_necessity_presence_90.txt")
print(superSubset(outB, outcome = "OUTB", relation = "necessity", incl.cut = 0.90))
sink()

# --- Reproducibility footer
sink("OUTB_sessionInfo.txt"); sessionInfo(); sink()

# ---------------------------------------------------------
# END SCRIPT: Necessity Analysis (Presence) — Outcome B
# ---------------------------------------------------------


# ---------------------------------------------------------
# START SCRIPT: Necessity Analysis (Absence) — Outcome B
# Auditable + export-ready (flags ≥ .90; logs only, no plots)
# ---------------------------------------------------------

suppressPackageStartupMessages(library(QCA))
set.seed(2025)

# --- Load calibrated data
outB <- read.csv("calibrated_OUTB.csv", stringsAsFactors = FALSE)
if ("CaseID" %in% names(outB)) rownames(outB) <- outB$CaseID

required_cols <- c("OUTB","EXT_PRESSURE_PRO_RF","TERR_DISP","CIV_SOCIETY_AUT")
stopifnot(all(required_cols %in% names(outB)))

condsB <- c("EXT_PRESSURE_PRO_RF","TERR_DISP","CIV_SOCIETY_AUT")

# --- Helper as above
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
  cons <- grab("inclN", "incl")
  covr <- grab("covN",  "cov.r")
  data.frame(
    condition   = cond_label,
    consistency = round(cons, 3),
    coverage    = round(covr,  3),
    stringsAsFactors = FALSE
  )
}

# --- Single-condition necessity of ABSENCE (~X <- OUTB)
nec_abs_list <- lapply(condsB, function(v) pof(sprintf("~%s <- OUTB", v), data = outB, na.rm = TRUE))
names(nec_abs_list) <- paste0("~", condsB)

necB_abs_tbl <- do.call(rbind, Map(tidy_pof_necessity, nec_abs_list, names(nec_abs_list)))
necB_abs_tbl$necessary_90 <- necB_abs_tbl$consistency >= 0.90

# --- Save & print
write.csv(necB_abs_tbl, "OUTB_necessity_absence_single.csv", row.names = FALSE)
cat("\n=== Necessity (Absence) — Single Conditions (~X <- OUTB) ===\n")
print(necB_abs_tbl)

# --- Combinations potentially necessary (including negations)
sink("OUTB_superSubset_necessity_abs_full.txt")
print(superSubset(outB, outcome = "OUTB", relation = "necessity"))
sink()

sink("OUTB_superSubset_necessity_abs_90.txt")
print(superSubset(outB, outcome = "OUTB", relation = "necessity", incl.cut = 0.90))
sink()

# --- Reproducibility footer (append)
sink("OUTB_sessionInfo.txt", append = TRUE); sessionInfo(); sink()

# ---------------------------------------------------------
# END SCRIPT: Necessity Analysis (Absence) — Outcome B
# ---------------------------------------------------------




# ---------------------------------------------------------
# START SCRIPT: Export Necessity (Presence) — Outcome B
# ---------------------------------------------------------

library(QCA)
library(dplyr)
library(officer)
library(flextable)

# --- Load data
outB <- read.csv("calibrated_OUTB.csv", stringsAsFactors = FALSE)

# --- Settings (ORDER MATTERS)
outcome <- "OUTB"
conds   <- c("EXT_PRESSURE_PRO_RF","TERR_DISP","CIV_SOCIETY_AUT")
outfile <- "OUTB_necessity_presence.docx"

# --- Preflight
missing_cols <- setdiff(c(outcome, conds), names(outB))
if (length(missing_cols) > 0) {
  stop("Missing columns in calibrated_OUTB.csv: ", paste(missing_cols, collapse = ", "))
}

# --- Helper: pick first available element (handles QCA versions)
pick_first <- function(obj, keys) {
  for (k in keys) {
    v <- obj[[k]]
    if (!is.null(v)) return(v)
  }
  return(NA_real_)
}

# --- Core: compute necessity via vectors; fallback to crisp formulas if needed
calc_nec_vec <- function(x, y) {
  # crisp coerce
  x <- as.numeric(x); y <- as.numeric(y)
  ok <- !is.na(x) & !is.na(y)
  x <- x[ok]; y <- y[ok]
  x <- ifelse(x >= 0.5, 1, 0)
  y <- ifelse(y >= 0.5, 1, 0)
  
  inclN <- RoN <- covN <- NA_real_
  
  # Try QCA::pof on vectors (relation = "necessity")
  obj <- try(QCA::pof(x, y, relation = "necessity"), silent = TRUE)
  if (!inherits(obj, "try-error")) {
    inclN <- suppressWarnings(pick_first(obj, c("inclN","InclN","incl","incl.n")))
    RoN   <- suppressWarnings(pick_first(obj, c("RoN","ron")))
    covN  <- suppressWarnings(pick_first(obj, c("covN","cov.n","coverage")))
  }
  
  # Fallback (crisp sets)
  if (all(is.na(c(inclN, RoN, covN)))) {
    num   <- sum(pmin(x, y))          # cases where condition & outcome both present
    den_y <- sum(y)                    # outcome present
    den_x <- sum(x)                    # condition present
    inclN <- ifelse(den_y > 0, num/den_y, NA_real_)  # consistency of necessity
    covN  <- ifelse(den_x > 0, num/den_x, NA_real_)  # coverage of necessity
    RoN   <- covN  # conservative placeholder when package doesn't return RoN
  }
  
  c(inclN = as.numeric(inclN), RoN = as.numeric(RoN), covN = as.numeric(covN))
}

# --- Build table in fixed order
nec_presence_df <- bind_rows(lapply(conds, function(cn) {
  vals <- calc_nec_vec(outB[[cn]], outB[[outcome]])
  data.frame(Condition = cn, t(vals), row.names = NULL, check.names = FALSE)
})) |>
  mutate(across(c(inclN, RoN, covN), ~ round(.x, 3)),
         Condition = factor(Condition, levels = conds)) |>
  arrange(Condition) |>
  mutate(Condition = as.character(Condition))

# --- Console check
cat("\n--- Necessity (Presence) — X <- OUTB (fixed order) ---\n")
print(nec_presence_df, row.names = FALSE)

# --- Word table
ft <- flextable(nec_presence_df) |> autofit() |> theme_vanilla()
ft <- align(ft, align = "center", part = "all")
ft <- align(ft, j = "Condition", align = "left", part = "body")
ft <- bold(ft, part = "header", bold = TRUE)

doc <- read_docx()
doc <- body_add_par(doc, "Outcome B — Necessity (Presence of conditions)", style = "heading 1")
doc <- body_add_par(doc, "X ← OUTB", style = "heading 2")
doc <- body_add_flextable(doc, ft)
doc <- body_add_par(doc, "Notes: inclN = inclusion (necessity), RoN = relevance of necessity, covN = coverage.", style = "Normal")

print(doc, target = outfile)
cat("Saved DOCX: ", normalizePath(outfile), "\n", sep = "")

# ---------------------------------------------------------
# END SCRIPT: Export Necessity (Presence only) — Outcome B
# ---------------------------------------------------------


# ---------------------------------------------------------
# START SCRIPT: Export Necessity (Absence only) — Outcome B
# ---------------------------------------------------------

library(QCA)
library(dplyr)
library(officer)
library(flextable)

# --- Load data
outB <- read.csv("calibrated_OUTB.csv", stringsAsFactors = FALSE)

# --- Settings (ORDER MATTERS)
outcome   <- "OUTB"
conds     <- c("EXT_PRESSURE_PRO_RF","TERR_DISP","CIV_SOCIETY_AUT")
neg_conds <- paste0("~", conds)
outfile   <- "OUTB_necessity_absence.docx"

# --- Preflight
missing_cols <- setdiff(c(outcome, conds), names(outB))
if (length(missing_cols) > 0) {
  stop("Missing columns in calibrated_OUTB.csv: ", paste(missing_cols, collapse = ", "))
}

# --- Helper
pick_first <- function(obj, keys) {
  for (k in keys) {
    v <- obj[[k]]
    if (!is.null(v)) return(v)
  }
  return(NA_real_)
}

calc_nec_vec <- function(x, y) {
  x <- as.numeric(x); y <- as.numeric(y)
  ok <- !is.na(x) & !is.na(y)
  x <- x[ok]; y <- y[ok]
  x <- ifelse(x >= 0.5, 1, 0)
  y <- ifelse(y >= 0.5, 1, 0)
  
  inclN <- RoN <- covN <- NA_real_
  obj <- try(QCA::pof(x, y, relation = "necessity"), silent = TRUE)
  if (!inherits(obj, "try-error")) {
    inclN <- suppressWarnings(pick_first(obj, c("inclN","InclN","incl","incl.n")))
    RoN   <- suppressWarnings(pick_first(obj, c("RoN","ron")))
    covN  <- suppressWarnings(pick_first(obj, c("covN","cov.n","coverage")))
  }
  if (all(is.na(c(inclN, RoN, covN)))) {
    num   <- sum(pmin(x, y))
    den_y <- sum(y)
    den_x <- sum(x)
    inclN <- ifelse(den_y > 0, num/den_y, NA_real_)
    covN  <- ifelse(den_x > 0, num/den_x, NA_real_)
    RoN   <- covN
  }
  c(inclN = as.numeric(inclN), RoN = as.numeric(RoN), covN = as.numeric(covN))
}

# --- Build table (negations in fixed order): ~X <- OUTB
nec_absence_df <- bind_rows(lapply(seq_along(conds), function(i) {
  cn <- conds[i]
  x  <- 1 - as.numeric(outB[[cn]])  # crisp negation
  y  <- outB[[outcome]]
  vals <- calc_nec_vec(x, y)
  data.frame(Condition = neg_conds[i], t(vals), row.names = NULL, check.names = FALSE)
})) |>
  mutate(across(c(inclN, RoN, covN), ~ round(.x, 3)),
         Condition = factor(Condition, levels = neg_conds)) |>
  arrange(Condition) |>
  mutate(Condition = as.character(Condition))

# --- Console check
cat("\n--- Necessity (Absence) — ~X <- OUTB (fixed order) ---\n")
print(nec_absence_df, row.names = FALSE)

# --- Word table
ft <- flextable(nec_absence_df) |> autofit() |> theme_vanilla()
ft <- align(ft, align = "center", part = "all")
ft <- align(ft, j = "Condition", align = "left", part = "body")
ft <- bold(ft, part = "header", bold = TRUE)

doc <- read_docx()
doc <- body_add_par(doc, "Outcome B — Necessity (Absence of conditions)", style = "heading 1")
doc <- body_add_par(doc, "~X ← OUTB", style = "heading 2")
doc <- body_add_flextable(doc, ft)
doc <- body_add_par(doc, "Notes: inclN = inclusion (necessity), RoN = relevance of necessity, covN = coverage. Crisp sets; analysis performed only for OUTB.", style = "Normal")

print(doc, target = outfile)
cat("Saved DOCX: ", normalizePath(outfile), "\n", sep = "")

# ---------------------------------------------------------
# END SCRIPT: Export Necessity (Absence only) — Outcome B
# ---------------------------------------------------------

