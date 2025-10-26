# HYBRID csQCA on hybrid_cases.csv (crisp sets)
# Outcome: OUTH = 1 (hybrid: OUTA==0 & OUTB==0, else use OUTH if present)
# Conditions: EXT_DOM, TERR_DISP, MOB_DEM
# Cut-offs: incl.cut = .80, pri.cut = .50, n.cut = 1

library(QCA)

# ---- 0) Load ----
dat_raw <- read.csv("hybrid_cases.csv", stringsAsFactors = FALSE)

# If CaseID column is missing, inject your 11 IDs (in row order)
if (!"CaseID" %in% names(dat_raw)) {
  manual_ids <- c(
    "ALB_14_17","ALB_18_20","ALB_21_24",
    "BIH_14_17","BIH_18_20","BIH_21_24",
    "MDA_14_17","MKD_21_24",
    "MNE_14_17","MNE_18_20",
    "UKR_18_20"
  )
  if (nrow(dat_raw) != length(manual_ids)) {
    stop(sprintf("CaseID vector has %d entries but data has %d rows.",
                 length(manual_ids), nrow(dat_raw)))
  }
  dat_raw$CaseID <- manual_ids
}

cn  <- names(dat_raw); low <- tolower(cn)
pick <- function(p){ i <- grep(p, low, perl=TRUE); if(length(i)) cn[i[1]] else NA_character_ }

# ---- 1) Column mapping (robust to name variants) ----
# Force CaseID use
col_case <- "CaseID"

col_outa <- pick("^outa$|^outcome[_ ]?a")
col_outb <- pick("^outb$|^outcome[_ ]?b")
col_outh <- pick("^outh$|^outcome[_ ]?h$|^hybrid$")
col_terr <- pick("terr.*(disp|dispute)")                       # e.g., TERR_DISP or TERR_DISP_A
col_civ  <- pick("civ.*(soc|society).*(dem|pro)|^civ[_ ]?society[_ ]?dem$")
col_mob  <- pick("^mob[_ ]?dem$|^pro[_ ]?dem[_ ]?mobil")       # if you already have MOB_DEM
col_eu   <- pick("(ext|leverag).*eu|^ext_pressure_pro_eu$")
col_rf   <- pick("(ext|leverag).*(rf|rus|russia)|^ext_pressure_pro_rf$")
col_nodom<- pick("^no[_ ]?dom(inance)?$")

cat("Detected columns ->",
    "\n case:", col_case,
    "\n OUTA:", col_outa, " OUTB:", col_outb, " OUTH:", col_outh,
    "\n TERR_DISP:", col_terr,
    "\n CIV_SOCIETY_DEM:", col_civ, " MOB_DEM:", col_mob,
    "\n EU:", col_eu, " RF:", col_rf, " NO_DOM:", col_nodom, "\n\n")

# ---- 2) Build canonical frame ----
dat <- data.frame(
  case = dat_raw[[col_case]],
  stringsAsFactors = FALSE
)

# Outcome OUTH (derive if possible)
if (!is.na(col_outa) && !is.na(col_outb)) {
  OUTA <- suppressWarnings(as.numeric(dat_raw[[col_outa]]))
  OUTB <- suppressWarnings(as.numeric(dat_raw[[col_outb]]))
  dat$OUTA <- OUTA; dat$OUTB <- OUTB
  dat$OUTH <- as.numeric(OUTA == 0 & OUTB == 0)
} else if (!is.na(col_outh)) {
  dat$OUTH <- suppressWarnings(as.numeric(dat_raw[[col_outh]]))
} else {
  stop("Need OUTA & OUTB or OUTH in file. Found: ", paste(cn, collapse=", "))
}

# TERR_DISP (required)
if (is.na(col_terr)) stop("Need a TERR_DISP column (matched 'terr.*(disp|dispute)').")
dat$TERR_DISP <- suppressWarnings(as.numeric(dat_raw[[col_terr]]))

# MOB_DEM: prefer explicit MOB_DEM; else CIV_SOCIETY_DEM
if (!is.na(col_mob)) {
  dat$MOB_DEM <- suppressWarnings(as.numeric(dat_raw[[col_mob]]))
} else if (!is.na(col_civ)) {
  dat$MOB_DEM <- suppressWarnings(as.numeric(dat_raw[[col_civ]]))
} else {
  stop("Need MOB_DEM or CIV_SOCIETY_DEM in file.")
}

# EXT_DOM (1 if either EU or RF leverage present; else derive from NO_DOM)
if (!is.na(col_eu) && !is.na(col_rf)) {
  EU <- suppressWarnings(as.numeric(dat_raw[[col_eu]]))
  RF <- suppressWarnings(as.numeric(dat_raw[[col_rf]]))
  dat$EXT_DOM <- as.numeric((EU == 1) | (RF == 1))
} else if (!is.na(col_nodom)) {
  NO_DOM <- suppressWarnings(as.numeric(dat_raw[[col_nodom]]))
  dat$EXT_DOM <- as.numeric(1 - NO_DOM)
} else {
  stop("Need EU/RF leverage columns or NO_DOM to derive EXT_DOM.")
}

# ---- 3) Strict crisp checks + drop incomplete ----
strict01 <- function(x, nm){
  ux <- na.omit(unique(x))
  if (!all(ux %in% c(0,1))) stop(sprintf("Column %s has non-binary values: %s", nm, paste(ux, collapse=", ")))
  as.numeric(x)
}
req <- c("OUTH","EXT_DOM","TERR_DISP","MOB_DEM")
for (v in req) dat[[v]] <- suppressWarnings(as.numeric(dat[[v]]))
keep <- stats::complete.cases(dat[, req])
if (any(!keep)) {
  cat("Dropping", sum(!keep), "row(s) with NA in", paste(req, collapse=", "), ":\n")
  print(dat$case[!keep])
  dat <- dat[keep, , drop=FALSE]
}
for (v in req) dat[[v]] <- strict01(dat[[v]], v)

cat("Hybrid rows (OUTH=1): ", sum(dat$OUTH==1, na.rm=TRUE), "/", nrow(dat), "\n")

# ---- 4) Leverage type breakdown (for description) ----
has_eu_rf <- (!is.na(col_eu) && !is.na(col_rf))
if (has_eu_rf) {
  EU <- strict01(suppressWarnings(as.numeric(dat_raw[[col_eu]]))[keep], "EU")
  RF <- strict01(suppressWarnings(as.numeric(dat_raw[[col_rf]]))[keep], "RF")
  dat$LEV_TYPE <- ifelse(EU==1 & RF==0, "EU-only",
                         ifelse(EU==0 & RF==1, "RF-only",
                                ifelse(EU==1 & RF==1, "Both", "None")))
  dat$LEV_TYPE <- factor(dat$LEV_TYPE, levels=c("EU-only","RF-only","Both","None"))
}

# ---- 5) MODE SWITCH: descriptive (all OUTH=1) vs comparative (mixed) ----
all_pos <- all(dat$OUTH==1)
if (all_pos) {
  cat("\nNOTE: OUTH==1 for all rows → descriptive mode (no causal sufficiency claims).\n")
  
  conds <- c("EXT_DOM","TERR_DISP","MOB_DEM")
  tt <- truthTable(dat,
                   outcome    = "OUTH",
                   conditions = conds,
                   incl.cut   = 0.80,
                   pri.cut    = 0.50,
                   n.cut      = 1,
                   show.cases = TRUE,
                   complete   = TRUE)
  print(tt)
  cat("\n(Skipping minimisation: positive-only sample produces tautological sufficiency.)\n")
  
} else {
  cat("\nComparative mode: running QCA with OUTH in {0,1}.\n")
  conds <- c("EXT_DOM","TERR_DISP","MOB_DEM")
  tt <- truthTable(dat,
                   outcome    = "OUTH",
                   conditions = conds,
                   incl.cut   = 0.80,
                   pri.cut    = 0.50,
                   n.cut      = 1,
                   show.cases = TRUE,
                   complete   = TRUE)
  print(tt)
  sol_int <- minimize(tt, details = TRUE)
  sol_con <- minimize(tt, include = "", details = TRUE)
  cat("\n[Intermediate]"); print(sol_int$solution); if(!is.null(sol_int$coverage)) print(sol_int$coverage)
  cat("\n[Conservative]"); print(sol_con$solution); if(!is.null(sol_con$coverage)) print(sol_con$coverage)
}

# ---- 6) Descriptive “corridor” counts among hybrids ----
hyb <- dat$OUTH == 1
N <- sum(hyb, na.rm=TRUE)
corr_EXT <- sum(dat$EXT_DOM==1 & hyb, na.rm=TRUE)
corr_SD  <- sum(dat$TERR_DISP==1 & dat$MOB_DEM==1 & hyb, na.rm=TRUE)
corr_LPE <- sum(dat$TERR_DISP==0 & dat$MOB_DEM==0 & hyb, na.rm=TRUE)

cat("\nCorridor coverage among hybrids (overlapping):\n")
cat(sprintf("EXT_DOM: %d / %d (%.0f%%)\n", corr_EXT, N, 100*corr_EXT/N))
cat(sprintf("TERR_DISP * MOB_DEM: %d / %d (%.0f%%)\n", corr_SD, N, 100*corr_SD/N))
cat(sprintf("~TERR_DISP * ~MOB_DEM: %d / %d (%.0f%%)\n", corr_LPE, N, 100*corr_LPE/N))

# Mutually-exclusive bucket (for a quick map)
dat$bucket <- NA_character_
dat$bucket[dat$TERR_DISP==1 & dat$MOB_DEM==1] <- "Security–Contention"
dat$bucket[is.na(dat$bucket) & dat$EXT_DOM==1] <- "External Grip"
dat$bucket[is.na(dat$bucket) & dat$TERR_DISP==0 & dat$MOB_DEM==0] <- "Low-Pressure Equilibrium"
dat$bucket[is.na(dat$bucket)] <- "Other"
cat("\nBuckets among hybrids:\n"); print(table(dat$bucket[hyb]))

# ---- 7) Which leverage is which (EU-only / RF-only / Both / None) ----
if (has_eu_rf) {
  cat("\nLeverage type among hybrids:\n")
  print(table(dat$LEV_TYPE[hyb]))
  print(round(100 * prop.table(table(dat$LEV_TYPE[hyb])), 1))
  
  cat("\nCases by leverage type (hybrids only):\n")
  print(split(dat$case[hyb], dat$LEV_TYPE[hyb]))
  
  cat("\nCorridor × Leverage type (hybrids only):\n")
  print(table(dat$bucket[hyb], dat$LEV_TYPE[hyb]))
}

