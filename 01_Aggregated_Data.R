# 1) Packages
library(readxl)
library(dplyr)

# 2) Working directory
setwd("~/QCA R/Master's Dissertation/Data_QCA")

# 3) Import (these columns in Raw_Data):
# Country, Year, v2x_cspart, v2csanmvch_5, Terr_Disputes,
# Military_Pres_RF, Political_Align_RF, Energy_Exp_RF,
# EU_Status, v2x_regime_amb
raw <- read_excel("QCA_Raw Data.xlsx", sheet = "Raw_Data", na = c("NA", "")) %>%
  mutate(
    v2x_cspart     = as.numeric(v2x_cspart),
    v2csanmvch_5   = as.numeric(v2csanmvch_5),
    v2x_regime_amb = as.numeric(v2x_regime_amb)
  )

# 4) Periods
raw <- raw %>%
  mutate(
    Period = case_when(
      Year %in% 2014:2017 ~ "14_17",
      Year %in% 2018:2020 ~ "18_20",
      Year %in% 2021:2024 ~ "21_24",
      TRUE ~ NA_character_
    )
  )

# 5) ISO3 map (target case IDs)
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
raw <- raw %>%
  mutate(ISO3 = iso_map[Country]) %>%
  filter(!is.na(ISO3), !is.na(Period))

# 6) Helpers
mode_tie_recent <- function(x, year) {
  keep <- !is.na(x) & !is.na(year)
  if (!any(keep)) return(NA_integer_)
  x  <- as.integer(x[keep])
  yr <- year[keep]
  tab <- table(x)
  mx  <- max(tab)
  cands <- as.integer(names(tab)[tab == mx])
  if (length(cands) == 1) return(cands)
  ord <- order(yr, decreasing = TRUE)
  for (val in x[ord]) if (val %in% cands) return(as.integer(val))
  as.integer(cands[1])
}
last_non_na_by_year <- function(val, year) {
  idx <- which(!is.na(val) & !is.na(year))
  if (!length(idx)) return(NA_integer_)
  idx <- idx[which.max(year[idx])]
  as.integer(val[idx])
}

# 7) Aggregate by ISO3 & Period 
agg <- raw %>%
  group_by(ISO3, Period) %>%
  summarise(
    # Period means (V-Dem)
    v2x_cspart   = mean(v2x_cspart,   na.rm = TRUE),
    v2csanmvch_5 = mean(v2csanmvch_5, na.rm = TRUE),
    
    # Territorial disputes: present at any time within period
    Terr_Disputes      = as.integer(any(Terr_Disputes == 1, na.rm = TRUE)),
    
    # TPI subcomponents: present at any time within period
    Military_Pres_RF   = as.integer(any(Military_Pres_RF == 1, na.rm = TRUE)),
    Political_Align_RF = as.integer(any(Political_Align_RF == 1, na.rm = TRUE)),
    Energy_Exp_RF      = as.integer(any(Energy_Exp_RF == 1, na.rm = TRUE)),
    
    # EU status: keep 0/1/2 from the most recent year in the period
    EU_Status = last_non_na_by_year(EU_Status, Year),
    
    # Regime: modal per period; tie -> value from most recent year
    v2x_regime_amb = mode_tie_recent(v2x_regime_amb, Year),
    
    .groups = "drop"
  ) %>%
  # TPI = 1 if at least two sub-indicators are 1
  mutate(
    TPI = as.integer(Military_Pres_RF + Political_Align_RF + Energy_Exp_RF >= 2)
  ) %>%
  # Keep only requested columns
  select(ISO3, Period, v2x_cspart, v2csanmvch_5, Terr_Disputes, TPI, EU_Status, v2x_regime_amb)

# 8) CaseID + ordering exactly as requested
iso_order    <- c("ALB","BIH","GEO","MDA","MKD","MNE","SRB","UKR","XKX")
period_order <- c("14_17","18_20","21_24")

agg <- agg %>%
  mutate(
    ISO3   = factor(ISO3,   levels = iso_order),
    Period = factor(Period, levels = period_order),
    CaseID = paste0(as.character(ISO3), "_", as.character(Period))
  ) %>%
  arrange(ISO3, Period) %>%
  select(CaseID, v2x_cspart, v2csanmvch_5, Terr_Disputes, TPI, EU_Status, v2x_regime_amb)

# 9) Export
write.csv(agg, "aggregated_data.csv", row.names = FALSE)

# (Optional) Assert we have the 27 expected rows in the intended order
# stopifnot(nrow(agg) == 27)
# print(agg)
