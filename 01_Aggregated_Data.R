# 1) Load packages
library(readxl)
library(dplyr)
library(writexl)

# 2) Set your working directory
setwd("~/QCA R/Master's Dissertation/Data_QCA")

# 3) Import raw data
raw <- read_excel("QCA_Raw Data.xlsx", sheet = "Raw_Data", na = c("NA", "")) %>%
  mutate(
    # Ensure CB variables are numeric
    CB_AttDem     = as.numeric(CB_AttDem),
    CB_ACTSPET_1  = as.numeric(CB_ACTSPET_1),
    CB_PROTEST    = as.numeric(CB_PROTEST),
    CB_TRUNGOS    = as.numeric(CB_TRUNGOS),
    CB_FREESPK    = as.numeric(CB_FREESPK),
    CB_FAIRTRT    = as.numeric(CB_FAIRTRT),
    CB_CNTRDEM    = as.numeric(CB_CNTRDEM)
  )

# 4) Create PERIOD variable
raw <- raw %>%
  mutate(
    Period = case_when(
      Year %in% 2014:2017 ~ "14_17",
      Year %in% 2018:2020 ~ "18_20",
      Year %in% 2021:2024 ~ "21_24",
      TRUE ~ NA_character_
    )
  )

# 5) Map country names to ISO3 codes
iso_map <- c(
  "Albania" = "ALB",
  "Bosnia-Herzegovina" = "BIH",
  "Georgia" = "GEO",
  "Kosovo" = "XKX",
  "Moldova" = "MDA",
  "Montenegro" = "MNE",
  "North Macedonia" = "MKD",
  "Serbia" = "SRB",
  "Ukraine" = "UKR"
)

raw <- raw %>% mutate(ISO3 = iso_map[Country])

# optional: sanity check for unmapped countries or missing period
if (any(is.na(raw$ISO3))) {
  warning("Some Country values were not mapped to ISO3: ",
          paste(unique(raw$Country[is.na(raw$ISO3)]), collapse = ", "))
}
if (any(is.na(raw$Period))) {
  warning("Some rows have Year outside 2014–2024 and got Period = NA.")
}

# helper: modal value (ignores NAs)
mode_int <- function(x) {
  y <- x[!is.na(x)]
  if (length(y) == 0) return(NA_integer_)
  as.integer(names(which.max(table(y))))
}

# 6) Aggregate by ISO3 and Period
agg <- raw %>%
  group_by(ISO3, Period) %>%
  summarise(
    # --- V-Dem & FH indices: mean
    v2x_civlib     = mean(v2x_civlib, na.rm = TRUE),
    v2x_cspart     = mean(v2x_cspart, na.rm = TRUE),
    v2csanmvch_5   = mean(v2csanmvch_5, na.rm = TRUE),
    v2xel_frefair  = mean(v2xel_frefair, na.rm = TRUE),
    v2xme_altinf   = mean(v2xme_altinf, na.rm = TRUE),
    FH_Total       = mean(FH_Total, na.rm = TRUE),
    
    # --- Territorial disputes (any within period)
    Terr_Disputes  = as.integer(any(Terr_Disputes == 1, na.rm = TRUE)),
    
    # --- Third-party components (any within period)
    Military_Pres_RF   = as.integer(any(Military_Pres_RF == 1, na.rm = TRUE)),
    Political_Align_RF = as.integer(any(Political_Align_RF == 1, na.rm = TRUE)),
    Energy_Dep_RF      = as.integer(any(Energy_Dep_RF == 1, na.rm = TRUE)),
    
    # --- NATO / EU status (any within period)
    NATO       = as.integer(any(NATO == 1, na.rm = TRUE)),
    EU_Status  = as.integer(any(EU_Status == 1, na.rm = TRUE)),
    
    # --- CB survey data
    CB_AttDem    = mean(CB_AttDem, na.rm = TRUE),
    CB_ACTSPET_1 = mean(CB_ACTSPET_1, na.rm = TRUE),
    CB_PROTEST   = mean(CB_PROTEST, na.rm = TRUE),
    CB_TRUNGOS   = mean(CB_TRUNGOS, na.rm = TRUE),
    CB_FREESPK   = mean(CB_FREESPK, na.rm = TRUE),
    CB_FAIRTRT   = mean(CB_FAIRTRT, na.rm = TRUE),
    CB_CNTRDEM   = mean(CB_CNTRDEM, na.rm = TRUE),
    
    # --- Regime type (modal value per period)  << updated variable name
    v2x_regime_amb = mode_int(as.integer(v2x_regime_amb)),
    .groups = "drop"
  )

# 7) Create CaseID and order columns
agg <- agg %>%
  mutate(CaseID = paste0(ISO3, "_", Period)) %>%
  select(CaseID, everything(), -ISO3, -Period)

# 8) Export aggregated dataset
write.csv(agg, "aggregated_data.csv", row.names = FALSE)

# 9) (Optional check: see Georgia CB values)
agg %>%
  dplyr::filter(grepl("GEO", CaseID)) %>%
  select(CaseID, dplyr::starts_with("CB_"))
