# ---------------------------------------------------------
# START SCRIPT: Minimisation — Outcome B (incl.cut = 0.80)
# ---------------------------------------------------------

suppressPackageStartupMessages(library(QCA))
set.seed(2025)  # reproducibility

# --- Load calibrated data for Outcome B
outB <- read.csv("calibrated_OUTB.csv", stringsAsFactors = FALSE)

# --- Sanity checks
required_cols <- c("CaseID","OUTB","EXT_PRESSURE_PRO_RF","TERR_DISP","CIV_SOCIETY_AUT")
stopifnot(all(required_cols %in% names(outB)))

# --- Use CaseID as row names (helps case-level diagnostics)
rownames(outB) <- outB$CaseID

# --- Model settings
conds   <- c("EXT_PRESSURE_PRO_RF","TERR_DISP","CIV_SOCIETY_AUT")
dir.exp <- c(1, 1, 1)  # Directional expectations for OUTB: EXT + , TERR + , CIV_AUT +

# --- Helper: print OUTB=0 cases that reduce inclusion in near-sufficient configs
print_contaminants <- function(tt_obj, data, conds, lo = 0.70, hi = 0.80) {
  tt_df <- tt_obj$tt
  num_cols <- unique(c(conds, "incl", "PRI", "n"))
  for (v in num_cols) if (v %in% names(tt_df)) tt_df[[v]] <- suppressWarnings(as.numeric(tt_df[[v]]))
  
  near <- subset(tt_df, incl >= lo & incl < hi)
  if (nrow(near) == 0L) {
    cat("\n[Diag] No configurations with", lo, "<= inclusion <", hi, "\n")
    return(invisible(NULL))
  }
  cat("\n[Diag] Configurations with", lo, "<= inclusion <", hi, "and the cases that reduce inclusion (OUTB=0):\n")
  
  for (i in seq_len(nrow(near))) {
    vals <- as.integer(near[i, conds, drop = TRUE])
    cfg  <- paste0(paste(conds, "=", vals, collapse = ", "))
    n_i    <- near$n[i]; incl_i <- near$incl[i]; PRI_i <- near$PRI[i]
    
    cases_str <- as.character(near$cases[i])
    cases <- if (is.na(cases_str) || cases_str == "") character(0) else trimws(unlist(strsplit(cases_str, ",")))
    in_data <- cases %in% rownames(data)
    zeros   <- cases[in_data & data[cases[in_data], "OUTB"] == 0]
    ones    <- cases[in_data & data[cases[in_data], "OUTB"] == 1]
    
    cat("-", cfg, " | n=", n_i, " incl=", round(incl_i,3), " PRI=", round(PRI_i,3), "\n", sep = "")
    if (length(zeros)) cat("   -> OUTB=0: ", paste(zeros, collapse = ", "), "\n", sep = "")
    if (length(ones))  cat("   -> OUTB=1: ", paste(ones,  collapse = ", "), "\n", sep = "")
  }
}

# --- Helper: extract coverage tables robustly across QCA versions
extract_cov <- function(sol, label){
  if (is.null(sol) || inherits(sol, "try-error")) return(list(terms=NULL, overall=NULL))
  ic <- sol$IC
  
  terms <- NULL
  if (!is.null(ic$inclcov)) {
    df <- as.data.frame(ic$inclcov)
    raw  <- if ("cov.r" %in% names(df)) df[,"cov.r"] else if ("cov" %in% names(df)) df[,"cov"] else NA
    uniq <- if ("cov.u" %in% names(df)) df[,"cov.u"] else NA
    incl <- if ("incl"  %in% names(df)) df[,"incl"]  else NA
    terms <- data.frame(
      solution_type = label,
      term          = if (!is.null(rownames(df))) rownames(df) else seq_len(nrow(df)),
      raw_coverage  = round(as.numeric(raw),  3),
      unique_cov    = round(as.numeric(uniq), 3),
      consistency   = round(as.numeric(incl), 3),
      stringsAsFactors = FALSE
    )
  }
  
  overall <- NULL
  if (!is.null(ic$overall)) {
    oc <- ic$overall
    oc_val <- if ("cov" %in% colnames(oc)) oc[,"cov"] else if ("coverage" %in% colnames(oc)) oc[,"coverage"] else NA
    overall <- data.frame(solution_type = label, solution_coverage = round(as.numeric(oc_val), 3))
  }
  list(terms = terms, overall = overall)
}

# --- Core runner: builds truth table, applies tie-break, minimises, exports coverage
run_min <- function(incl_cut) {
  # 1) Build PRI-gated truth table
  tt <- truthTable(
    outB,
    outcome    = "OUTB",
    conditions = conds,
    incl.cut   = incl_cut,
    pri.cut    = 0.70,   # PRI gate (pre-specified)
    n.cut      = 1,
    show.cases = TRUE
  )
  cat("\n--- Truth Table OUTB (incl.cut =", incl_cut, ", pri.cut = 0.70, n.cut = 1) ---\n")
  print(tt)
  
  # 2) Pre-specified tie-break ordering for auditing (eligible → PRI → incl → n)
  if (!is.null(tt$tt)) {
    # Coerce columns safely (QCA sometimes returns characters)
    numify <- function(x) suppressWarnings(as.numeric(x))
    if ("PRI"  %in% names(tt$tt)) tt$tt$PRI  <- numify(tt$tt$PRI)
    if ("incl" %in% names(tt$tt)) tt$tt$incl <- numify(tt$tt$incl)
    if ("n"    %in% names(tt$tt)) tt$tt$n    <- numify(tt$tt$n)
    
    # Eligibility flag (logical), used first in ordering
    tt$tt$eligible <- (!is.na(tt$tt$PRI) & tt$tt$PRI >= 0.70) &
      (!is.na(tt$tt$incl) & tt$tt$incl >= incl_cut)
    
    # Order WITHOUT unary minus; use decreasing=TRUE
    tt$tt <- tt$tt[order(tt$tt$eligible, tt$tt$PRI, tt$tt$incl, tt$tt$n, decreasing = TRUE), ]
  }
  
  # 3) Report contradictory rows, if any
  if (!is.null(tt$tt) && "OUT" %in% names(tt$tt)) {
    out_chr <- as.character(tt$tt$OUT)
    contr_rows <- which(out_chr %in% c("C","c","?"))
    if (length(contr_rows)) {
      cat("\n[Info] Contradictory rows present (ordered by eligibility, PRI, incl, n):\n")
      print(tt$tt[contr_rows, c(intersect(c(conds, "PRI","incl","n","cases","OUT"), names(tt$tt)))], row.names = FALSE)
    }
  }
  
  # 4) Proceed to minimisation only if there is at least one OUT=1 row
  out_col <- tt$tt$OUT
  has_any_out1 <- any(out_col == 1 | out_col == "1", na.rm = TRUE)
  if (!has_any_out1) {
    cat("\n[INFO] At incl.cut =", incl_cut, "no configuration is sufficient (no OUT=1 rows).\n")
    cat("      Max inclusion observed:", max(tt$tt$incl, na.rm = TRUE), "\n")
    print_contaminants(tt, outB, conds, lo = 0.70, hi = incl_cut)
    return(list(incl = incl_cut, tt = tt, complex = NULL, pars = NULL, inter = NULL))
  }
  
  # 5) Minimise: complex / parsimonious / intermediate (with directional expectations)
  sol_complex <- try(minimize(tt, details = TRUE, show.cases = TRUE), silent = TRUE)
  sol_pars    <- try(minimize(tt, include = "?", details = TRUE, show.cases = TRUE), silent = TRUE)
  sol_inter   <- try(minimize(tt, include = "?", dir.exp = dir.exp, details = TRUE, show.cases = TRUE), silent = TRUE)
  
  cat("\n--- Complex (Conservative) Solution for OUTB | incl.cut =", incl_cut, " ---\n"); print(sol_complex)
  cat("\n--- Parsimonious Solution for OUTB | incl.cut =", incl_cut, " ---\n");          print(sol_pars)
  cat("\n--- Intermediate Solution for OUTB (dir.exp = c(1,1,1)) | incl.cut =", incl_cut, " ---\n"); print(sol_inter)
  
  # 6) Coverage exports (per-term raw/unique + overall solution coverage)
  cov_c <- extract_cov(sol_complex, "complex")
  cov_p <- extract_cov(sol_pars,    "parsimonious")
  cov_i <- extract_cov(sol_inter,   "intermediate")
  
  cov_terms <- do.call(rbind, list(cov_c$terms, cov_p$terms, cov_i$terms))
  cov_sol   <- do.call(rbind, list(cov_c$overall, cov_p$overall, cov_i$overall))
  
  file_tag <- gsub("\\.", "", as.character(incl_cut))
  if (!is.null(cov_terms)) {
    cov_terms$substantive_flag <- ifelse(is.na(cov_terms$raw_coverage), NA,
                                         ifelse(cov_terms$raw_coverage < .20, "marginal",
                                                ifelse(cov_terms$raw_coverage > .50, "high", "moderate")))
    write.csv(cov_terms, sprintf("OUTB_coverage_terms_%s.csv", file_tag), row.names = FALSE)
  }
  if (!is.null(cov_sol)) {
    write.csv(cov_sol, sprintf("OUTB_coverage_solution_%s.csv", file_tag), row.names = FALSE)
  }
  if (!is.null(cov_sol))  { cat("\n[Saved] Solution coverage\n"); print(cov_sol) }
  if (!is.null(cov_terms)){ cat("\n[Saved] Term-level coverage\n"); print(cov_terms) }
  
  list(incl = incl_cut, tt = tt, complex = sol_complex, pars = sol_pars, inter = sol_inter)
}

# === Main run at 0.80 (no fallback)
res080 <- run_min(0.80)

# --- Export the truth table for audit
outfile_main <- sprintf("tt_OUTB_%s.csv", gsub("\\.", "", as.character(res080$incl)))
write.csv(res080$tt$tt, outfile_main, row.names = FALSE)
cat("[Saved] Truth table:", normalizePath(outfile_main), "\n")

# --- Reproducibility footer
sink("OUTB_sessionInfo.txt"); sessionInfo(); sink()

# ---------------------------------------------------------
# END SCRIPT: Minimisation — Outcome B (incl.cut = 0.80)
# ---------------------------------------------------------

# =========================================================
# EXPORT: Truth Table — OUTB (observed only) with footer settings
# =========================================================

suppressPackageStartupMessages({
  library(QCA)
  library(officer)
  library(flextable)
})

to_num <- function(x) suppressWarnings(as.numeric(gsub(",", ".", as.character(x))))

# 1) Build truth table
outB <- read.csv("calibrated_OUTB.csv", stringsAsFactors = FALSE)
if ("CaseID" %in% names(outB)) rownames(outB) <- outB$CaseID

conds_outB <- c("EXT_PRESSURE_PRO_RF","TERR_DISP","CIV_SOCIETY_AUT")

ttB_080 <- truthTable(
  outB,
  outcome    = "OUTB",
  conditions = conds_outB,
  incl.cut   = 0.80,
  pri.cut    = 0.70,   # PRI gate aligned with minimisation
  n.cut      = 1,
  show.cases = TRUE
)

# 2) Extract & keep observed rows with exact columns
dfB <- as.data.frame(ttB_080$tt, stringsAsFactors = FALSE)
wanted <- c("EXT_PRESSURE_PRO_RF","TERR_DISP","CIV_SOCIETY_AUT","OUT","n","incl","PRI","cases")
missing <- setdiff(wanted, names(dfB))
if (length(missing)) stop("Missing columns in truth table: ", paste(missing, collapse = ", "))

dfB$n_num <- to_num(dfB$n)
dfB_obs <- dfB[!is.na(dfB$n_num) & dfB$n_num > 0, wanted, drop = FALSE]

# 3) Rename External Pressure once, then use the new name everywhere
if ("EXT_PRESSURE_PRO_RF" %in% names(dfB_obs)) {
  names(dfB_obs)[names(dfB_obs) == "EXT_PRESSURE_PRO_RF"] <- "EXT_PRESSURE"
}

# 4) Coerce numerics & round (preserve OUT as character so 'C'/'?' are visible)
dfB_obs$OUT  <- as.character(dfB_obs$OUT)
dfB_obs$n    <- as.integer(to_num(dfB_obs$n))
dfB_obs$incl <- round(to_num(dfB_obs$incl), 3)
dfB_obs$PRI  <- round(to_num(dfB_obs$PRI),  3)

# 5) Eligibility flag + auditable ordering
incl_cut <- 0.80
pri_cut  <- 0.70
dfB_obs$eligible <- (!is.na(dfB_obs$PRI) & dfB_obs$PRI >= pri_cut) &
  (!is.na(dfB_obs$incl) & dfB_obs$incl >= incl_cut)

ord <- order(dfB_obs$eligible, dfB_obs$PRI, dfB_obs$incl, dfB_obs$n, decreasing = TRUE)
dfB_obs <- dfB_obs[ord, , drop = FALSE]

# Put eligibility first — use the NEW column name here
dfB_obs <- dfB_obs[, c("eligible","EXT_PRESSURE","TERR_DISP","CIV_SOCIETY_AUT","OUT","n","incl","PRI","cases")]

# 6) CSV
write.csv(dfB_obs, "Chapter3_OUTB_truth_table.csv", row.names = FALSE)

# 7) Word (.docx) with footer settings text and bold eligible rows
foot_line <- paste0(
  "Settings: incl.cut = ", sprintf("%.2f", incl_cut),
  ", pri.cut = ", sprintf("%.2f", pri_cut),
  ", n.cut = 1. Observed configurations only (n>0). ",
  "OUT=1 indicates configurations consistent with OUTB=1; 'C' marks contradictions. ",
  "Rows ordered by eligibility, then PRI, inclusion, and frequency (all descending)."
)

ft <- flextable(dfB_obs) |>
  autofit() |>
  align(align = "center", part = "all") |>
  align(j = "cases", align = "left", part = "body") |>
  width(j = "cases", width = 6) |>
  bold(i = dfB_obs$eligible, bold = TRUE, part = "body") |>
  add_footer_lines(values = foot_line) |>
  align(align = "left", part = "footer")

doc <- read_docx() |>
  body_add_par("Truth Table for OUTB (incl.cut = 0.80; pri.cut = 0.70) — observed configurations",
               style = "heading 1") |>
  body_add_flextable(ft)

print(doc, target = "Chapter3_OUTB_truth_table.docx")

cat("\nSaved:\n -", normalizePath("Chapter3_OUTB_truth_table.csv"),
    "\n -", normalizePath("Chapter3_OUTB_truth_table.docx"), "\n")
