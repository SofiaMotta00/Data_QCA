# ---------------------------------------------------------
# START SCRIPT: Solution-Term Venn Diagrams – Outcome B (modular)
# setup (wd, params)
# ---------------------------------------------------------

# 1) Set your working directory
setwd("~/QCA R/Master's Dissertation/Data_QCA")

# 2) Parameters
incl_cut   <- 0.80
n_cut      <- 1
conds      <- c("EXT_PRESSURE_AUT","TERR_DISP","CIV_SOCIETY","FREEDOMS")
snames_str <- paste(conds, collapse = ", ")
palette_models <- c("#a1d99b", "#fc9272", "#9ecae1", "#fdd0a2", "#bcbddc", "#c7e9c0", "#fdae6b")

# Output folders for solutions (mirrors TruthTable_B)
base_dir <- file.path(getwd(), "Venn_B")
dir.create(base_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(out_dir,  showWarnings = FALSE, recursive = TRUE)

cat("OK: setup loaded for Outcome B (solutions).\n")

# ---------------------------------------------------------
# packages
# ---------------------------------------------------------
req_pkgs <- c("QCA", "venn")
new_pkgs <- req_pkgs[!(req_pkgs %in% installed.packages()[, "Package"])]
if (length(new_pkgs)) install.packages(new_pkgs, dependencies = TRUE)

library(QCA)
library(venn)

cat("OK: packages loaded.\n")

# ---------------------------------------------------------
# output folders
# ---------------------------------------------------------
base_dir <- file.path(getwd(), "Venn_B")
sol_dir    <- file.path(base_dir, "Solutions_B")        # <- canonical
legacy_dir <- file.path(base_dir, "Venn_B_Solutions_")  # <- accidental
dir.create(base_dir, showWarnings = FALSE, recursive = TRUE)

cat("OK: folders ready at:\n  ", normalizePath(base_dir), "\n  ", normalizePath(sol_dir), "\n", sep = "")

# ---------------------------------------------------------
# load calibrated data (Outcome B) + strict coercion
# ---------------------------------------------------------
# Expected: CaseID, OUTB, EXT_PRESSURE_AUT, TERR_DISP, CIV_SOCIETY, FREEDOMS
raw <- read.csv("calibrated_OUTB.csv", stringsAsFactors = FALSE, check.names = FALSE)

conds <- c("EXT_PRESSURE_AUT","TERR_DISP","CIV_SOCIETY","FREEDOMS")
needed <- c("CaseID","OUTB",conds)
stopifnot(all(needed %in% names(raw)))

# Keep only needed columns in order, set rownames
dat <- raw[, needed, drop = FALSE]
rownames(dat) <- dat$CaseID

# 1) Trim any stray spaces (headers & values)
names(dat) <- trimws(names(dat))
for (v in c("OUTB", conds)) dat[[v]] <- trimws(as.character(dat[[v]]))

# 2) Treat blanks/NA-like strings as NA
for (v in c("OUTB", conds)) dat[[v]][dat[[v]] %in% c("", "NA", "NaN")] <- NA

# 3) Coerce to integer 0/1 (this is the key)
for (v in c("OUTB", conds)) dat[[v]] <- suppressWarnings(as.integer(dat[[v]]))

# 4) Validate strict 0/1 and no NAs
bad <- do.call(rbind, lapply(c("OUTB", conds), function(v){
  idx <- which(!(dat[[v]] %in% c(0,1)))
  if (length(idx)) data.frame(CaseID = rownames(dat)[idx], Column = v, Value = dat[[v]][idx])
}))
if (!is.null(bad)) {
  write.csv(bad, file.path(sol_dir, "NON_BINARY_or_MISSING_values_OUTB.csv"), row.names = FALSE)
  stop("Found non-binary/missing values. See Venn_B/Venn_B_Solutions_/NON_BINARY_or_MISSING_values_OUTB.csv")
}

# (Optional) sanity print
str(dat[, c("OUTB", conds)])
cat("OK: data loaded, trimmed, coerced to integer 0/1. Rows:", nrow(dat), "\n")


# ---------------------------------------------------------
#  truth table for B (using coerced dat)
# ---------------------------------------------------------
ttB_080 <- truthTable(dat,
                      outcome    = "OUTB",
                      conditions = conds,   # c("EXT_PRESSURE_AUT","TERR_DISP","CIV_SOCIETY","FREEDOMS")
                      incl.cut   = incl_cut,
                      n.cut      = n_cut,
                      show.cases = TRUE)

saveRDS(ttB_080, file.path(sol_dir, "ttB_outcomeB_incl080_n1.rds"))

cat("\n--- Truth Table OUTB (incl.cut=", incl_cut, ", n.cut=", n_cut, ") ---\n", sep = "")
print(ttB_080)
cat("OK: truth table computed & saved (Outcome B).\n")

# ---------------------------------------------------------
# compute three solutions for B (using ttB_080)
# ---------------------------------------------------------
# Conservative/Complex (observed configurations only)
solB_conservative <- minimize(ttB_080, include = "", details = TRUE, show.cases = TRUE)

# Parsimonious (uses all remainders)
solB_parsimonious <- minimize(ttB_080, include = "?", details = TRUE, show.cases = TRUE)

# Intermediate (directional expectations for autocratisation)
# Expect presence of counter-liberal leverage, territorial dispute, weak/illiberal CS, and suppressed freedoms:
# Order must match 'conds' = c(EXT_PRESSURE_AUT, TERR_DISP, CIV_SOCIETY, FREEDOMS)
solB_intermediate <- minimize(ttB_080, include = "?", dir.exp = c(1, 1, 1, 1),
                              details = TRUE, show.cases = TRUE)

# Save solutions
saveRDS(solB_conservative, file.path(sol_dir, "solB_conservative.rds"))
saveRDS(solB_parsimonious, file.path(sol_dir, "solB_parsimonious.rds"))
saveRDS(solB_intermediate, file.path(sol_dir, "solB_intermediate.rds"))

# Quick console summaries
cat("\nConservative terms (model 1):\n"); print(as.character(solB_conservative$solution[[1]]))
cat("\nParsimonious terms (model 1):\n"); print(as.character(solB_parsimonious$solution[[1]]))
cat("\nIntermediate terms (model 1):\n"); print(as.character(solB_intermediate$solution[[1]]))
cat("OK: solutions computed & saved (Outcome B).\n")


# ---------------------------------------------------------
# helpers (SOP-safe + explicit coverage, NA-safe) — Outcome B
# ---------------------------------------------------------

# SOP strings from a solution (model 1)
to_sop <- function(sol_obj, model_index = 1) {
  if (is.null(sol_obj$solution) || length(sol_obj$solution) < model_index)
    return(list(model_sop = NULL, term_sop = character(0)))
  term_sop <- trimws(as.character(sol_obj$solution[[model_index]]))
  term_sop <- term_sop[nzchar(term_sop)]
  model_sop <- if (length(term_sop)) paste(term_sop, collapse = " + ") else NULL
  list(model_sop = model_sop, term_sop = term_sop)
}

# Membership for a term (0/1, NA→0)
term_membership <- function(expr, data) {
  m <- compute(expr, data = data)
  m <- as.numeric(m)                # 0/1/NA -> numeric
  m[is.na(m)] <- 0                  # treat NA as 0 membership
  as.integer(m > 0)
}

# Explicit coverage for crisp sets, NA-safe
# raw  = sum(min(X,Y)) / sum(Y)
# uniq = same but excluding cases covered by any other term
compute_coverages <- function(terms, data, outcome = "OUTB") {
  y <- as.integer(as.numeric(data[[outcome]]) > 0)
  y[is.na(y)] <- 0
  den <- sum(y, na.rm = TRUE)
  if (den == 0 || length(terms) == 0)
    return(list(raw = rep(NA_real_, length(terms)),
                uniq = rep(NA_real_, length(terms))))
  
  # N x T membership matrix (0/1)
  M <- do.call(cbind, lapply(terms, term_membership, data = data))
  
  # raw coverage per term
  raw <- colSums((M == 1) & (matrix(y, nrow = length(y), ncol = ncol(M)) == 1), na.rm = TRUE) / den
  
  # unique coverage per term
  uniq <- numeric(ncol(M))
  if (ncol(M) == 1) {
    uniq <- raw
  } else {
    for (t in seq_len(ncol(M))) {
      others <- if (ncol(M) == 1) rep(FALSE, length(y)) else rowSums(M[, -t, drop = FALSE] == 1, na.rm = TRUE) > 0
      uniq[t] <- sum((M[, t] == 1) & (y == 1) & !others, na.rm = TRUE) / den
    }
  }
  list(raw = raw, uniq = uniq)
}

# Plot one term with subtitle (consistency from pof, coverage from explicit calc)
annotate_term <- function(expr, data, outvar, snames_str, outfile, raw_cov = NA, uniq_cov = NA) {
  expr <- trimws(as.character(expr)[1])
  if (!nzchar(expr)) {
    png(outfile, width = 2000, height = 1500, res = 200)
    venn(length(strsplit(snames_str, ",\\s*")[[1]]), ilabels = TRUE, borders = TRUE, box = TRUE)
    title(sub = "Empty term (skipped)", cex.sub = 1)
    dev.off()
    return(invisible(NULL))
  }
  
  fit <- tryCatch({
    mem <- term_membership(expr, data)
    y   <- as.integer(as.numeric(data[[outvar]]) > 0)
    y[is.na(y)] <- 0
    pof(mem, y, relation = "sufficiency")
  }, error = function(e) NULL)
  
  incl <- if (is.null(fit)) NA_real_ else suppressWarnings(as.numeric(fit$incl))[1]
  
  cap <- sprintf("%s\ncons=%s  cov.r=%s  cov.u=%s",
                 expr,
                 ifelse(is.na(incl), "NA", sprintf("%.3f", incl)),
                 ifelse(is.na(raw_cov), "NA", sprintf("%.3f", raw_cov)),
                 ifelse(is.na(uniq_cov), "NA", sprintf("%.3f", uniq_cov)))
  
  png(outfile, width = 2000, height = 1500, res = 200)
  venn(expr, snames = snames_str, ilabels = TRUE, zcolor = "#a1d99b", borders = TRUE, box = TRUE)
  title(sub = cap, cex.sub = 1)
  dev.off()
}

# Summary table for model 1 using explicit coverage
summarize_solution <- function(sol_obj, data, outvar = "OUTB") {
  terms <- to_sop(sol_obj, 1)$term_sop
  if (!length(terms)) return(NULL)
  covs <- compute_coverages(terms, data, outvar)
  do.call(rbind, lapply(seq_along(terms), function(i){
    expr <- terms[i]
    mem  <- term_membership(expr, data)
    y    <- as.integer(as.numeric(data[[outvar]]) > 0); y[is.na(y)] <- 0
    fit  <- tryCatch(pof(mem, y, relation = "sufficiency"), error = function(e) NULL)
    incl <- if (is.null(fit)) NA_real_ else suppressWarnings(as.numeric(fit$incl))[1]
    cases <- rownames(data)[mem == 1 & y == 1]
    data.frame(term_index      = i,
               expression       = expr,
               consistency      = ifelse(is.na(incl), NA, round(incl, 3)),
               raw_coverage     = round(covs$raw[i], 3),
               unique_coverage  = round(covs$uniq[i], 3),
               cases            = paste(cases, collapse=";"),
               stringsAsFactors = FALSE)
  }))
}

# Plot full model + per-term annotated
plot_model <- function(sol_obj, tag) {
  sop <- to_sop(sol_obj, 1)
  
  cat("\n---", toupper(tag), "MODEL 1 TERMS (Outcome B) ---\n")
  print(sop$term_sop)
  
  if (is.null(sop$model_sop) || !nzchar(sop$model_sop)) {
    message("No non-empty terms to plot for: ", tag)
    return(invisible(NULL))
  }
  
  cols <- paste(palette_models[seq_along(sop$term_sop)], collapse = ", ")
  
  # Full model
  png(file.path(sol_dir, sprintf("venn_OUTB_%s_model01.png", tag)),
      width = 2000, height = 1500, res = 200)
  venn(sop$model_sop, snames = snames_str, zcolor = cols, borders = TRUE, box = TRUE)
  title(sub = paste("Model 1 (", tag, ")", sep = ""), cex.sub = 1)
  dev.off()
  
  # Coverage values for per-term captions
  covs <- compute_coverages(sop$term_sop, dat, "OUTB")
  
  # Per-term annotated
  for (i in seq_along(sop$term_sop)) {
    annotate_term(
      expr = sop$term_sop[i],
      data = dat, outvar = "OUTB",
      snames_str = snames_str,
      outfile = file.path(sol_dir, sprintf("venn_OUTB_%s_model01_term%02d_annot.png", tag, i)),
      raw_cov = covs$raw[i], uniq_cov = covs$uniq[i]
    )
  }
  
  # Optional: save table
  tab <- summarize_solution(sol_obj, dat, "OUTB")
  # write.csv(tab, file.path(sol_dir, sprintf("summary_terms_%s_model01.csv", tag)), row.names = FALSE)
  
  print(tab)
  invisible(TRUE)
}

cat("OK: helpers ready (Outcome B; NA-safe explicit coverage).\n")
cat("Denominator (sum OUTB==1): ", sum(dat$OUTB == 1, na.rm = TRUE), "\n")
cat("Any NA in OUTB? ", any(is.na(dat$OUTB)), "\n")


# ---------------------------------------------------------
# run plots & END — Outcome B
# ---------------------------------------------------------

ok_pars <- plot_model(solB_parsimonious, "parsimonious")
ok_cons <- plot_model(solB_conservative, "conservative")
ok_int  <- plot_model(solB_intermediate, "intermediate")

# Reproducibility
sink(file.path(sol_dir, "sessionInfo_solutions.txt")); print(sessionInfo()); sink()

cat("\nDone. Outputs in:\n  ", normalizePath(sol_dir), "\n", sep = "")

# ------- EXTRA: write CSV summaries for each model -------
make_summary <- function(obj, tag) {
  tab <- summarize_solution(obj, dat, "OUTB")
  if (!is.null(tab)) {
    f <- file.path(sol_dir, sprintf("summary_terms_%s_model01.csv", tag))
    write.csv(tab, f, row.names = FALSE)
    cat("Saved:", normalizePath(f), "\n")
  } else {
    cat("No terms -> no table for", tag, "\n")
  }
}

make_summary(solB_parsimonious, "parsimonious")
make_summary(solB_conservative, "conservative")
make_summary(solB_intermediate, "intermediate")

check_terms <- function(obj, tag){
  s <- to_sop(obj, 1)$term_sop
  cat(sprintf("[%s] terms in model 1 = %d\n", tag, length(s)))
  print(s)
}
check_terms(solB_conservative, "conservative")
check_terms(solB_intermediate, "intermediate")
check_terms(solB_parsimonious, "parsimonious")
