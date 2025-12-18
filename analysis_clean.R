## ===============================
## 0. Libraries
## ===============================
library(readxl)

## ===============================
## 1. Load CDC PLACES / 500 Cities
## ===============================

# Post-expansion: PLACES 2023 release (tract-level)
df_post <- read.csv(
  "PLACES__Local_Data_for_Better_Health__Census_Tract_Data_2023_release.csv",
  stringsAsFactors = FALSE
)

# Pre-expansion: 500 Cities (2016 release)
df_pre <- read.csv(
  "500_Cities__Local_Data_for_Better_Health__2016_release.csv",
  stringsAsFactors = FALSE
)

# Standardize tract ID column name
names(df_post)[names(df_post) == "LocationName"] <- "TractFIPS"

## Keep only census-tract CHECKUP rows and essential columns
keep_vars <- c("StateAbbr", "TractFIPS", "Year", "Data_Value")

filter_df_pre <- function(d) {
  d[d$GeographicLevel == "Census Tract" & d$MeasureId == "CHECKUP", keep_vars]
}

filter_df_post <- function(d) {
  d[d$MeasureId == "CHECKUP", keep_vars]
}

df_pre_keep  <- filter_df_pre(df_pre)
df_post_keep <- filter_df_post(df_post)

## ===============================
## 2. Build tract-level panel (wide)
## ===============================

df_all <- rbind(df_pre_keep, df_post_keep)

wide <- reshape(
  df_all,
  idvar   = "TractFIPS",
  timevar = "Year",
  direction = "wide"
)

# Rename checkup columns
names(wide) <- sub("^Data_Value\\.", "checkup_", names(wide))

# Keep tracts with both 2014 and 2021 checkup data
wide <- wide[!is.na(wide$checkup_2014) & !is.na(wide$checkup_2021), ]

## ===============================
## 3. Merge HOLC and RUCA
## ===============================

# HOLC Historic Redlining Indicator (2010)
holc <- read_excel(
  "ICPSR_141121-V3/Historic-Redlining-Indicator-2010.xlsx/Historic Redlining Indicator 2010.xlsx"
)

# RUCA 2010 file (for geography context; not directly used in the final model,
# but kept in the dataframe)
ruca <- read.csv("ruca2010revised.csv", stringsAsFactors = FALSE)

# Merge wide panel with RUCA (keeps almost all tracts)
wide_ruca <- merge(
  wide, ruca,
  by.x = "TractFIPS",
  by.y = "tract_fips"
)

# Merge HOLC onto wide+RUCA (left join; missing HOLC for non-mapped tracts)
df <- merge(
  wide_ruca,
  holc,
  by.x = "TractFIPS",
  by.y = "GEOID10",
  all.x = TRUE
)

## ===============================
## 4. Merge Medicaid expansion (KFF)
## ===============================

kff <- read.csv("kff_expansion_states.csv", stringsAsFactors = FALSE)
kff <- kff[, c("Location", "Status.of.Medicaid.Expansion.Decision")]
names(kff) <- c("State", "ExpansionStatus")

# Binary treated indicator: 1 = expansion adopted
kff$treated <- ifelse(kff$ExpansionStatus == "Adopted", 1, 0)

# Map state names to abbreviations
state_lookup <- data.frame(State = state.name, StateAbbr = state.abb,
                           stringsAsFactors = FALSE)
state_lookup <- rbind(
  state_lookup,
  data.frame(State = "District of Columbia", StateAbbr = "DC",
             stringsAsFactors = FALSE)
)

kff <- merge(kff, state_lookup, by = "State", all.x = TRUE)

# Merge treated onto tract-level df (using 2014 state abbreviation)
df <- merge(
  df,
  kff[, c("StateAbbr", "treated")],
  by.x = "StateAbbr.2014",
  by.y = "StateAbbr",
  all.x = TRUE
)

## ===============================
## 5. Reshape to long (pre/post panel)
## ===============================

df_long <- reshape(
  df,
  varying = c("checkup_2014", "checkup_2021"),
  v.names = "checkup_rate",
  timevar = "year",
  times   = c(2014, 2021),
  direction = "long"
)

# Post-period indicator
df_long$post <- ifelse(df_long$year == 2021, 1, 0)

## ===============================
## 6. Construct redlined indicator
## ===============================
# INTERVAL2010: 1–4 for HOLC A–D where mapped; NA otherwise

df_long$INTERVAL2010 <- as.numeric(df_long$INTERVAL2010)

# Binary: 1 = historically redlined (C or D), 0 = not (A/B or no HOLC)
df_long$redlined <- ifelse(
  is.na(df_long$INTERVAL2010), 0,
  ifelse(df_long$INTERVAL2010 >= 3, 1, 0)
)

## ===============================
## 7. Restrict to expansion states & run final model
## ===============================

df_long_expansion_only <- df_long[df_long$treated == 1, ]

did_exp_ddd <- lm(checkup_rate ~ post * redlined,
                  data = df_long_expansion_only)

summary(did_exp_ddd)
