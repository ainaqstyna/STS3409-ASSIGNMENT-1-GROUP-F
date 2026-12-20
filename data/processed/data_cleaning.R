library(dplyr)
library(lubridate)

# 1. Load raw NASA GLDAS data
raw <- read.csv("GLDAS_compiled_daily_data.csv", stringsAsFactors = FALSE)

# 2. Check missing values & duplicates
cat("Missing values:", sum(is.na(raw)), "\n")
cat("Duplicate dates:", sum(duplicated(raw$Date)), "\n")

# 3. Clean, convert units, and filter to complete calendar years (1961-2014)
cleaned <- raw %>%
  mutate(Date = as.Date(Date)) %>%
  distinct(Date, .keep_all = TRUE) %>%
  arrange(Date) %>%
  mutate(
    Year     = year(Date),
    Month    = month(Date),
    Tair_C   = Tair_K - 273.15,
    Qair_gkg = Qair * 1000,
    Season   = case_when(
      Month %in% c(11, 12, 1, 2, 3) ~ "Northeast Monsoon",
      Month %in% c(5, 6, 7, 8, 9)   ~ "Southwest Monsoon",
      TRUE                          ~ "Inter-Monsoon"
    )
  ) %>%
  filter(Year >= 1961) # Drops partial 31-day year 1960 so annual maxima are unbiased

write.csv(cleaned, "cleaned_asean_climate.csv", row.names = FALSE)
cat("Saved cleaned_asean_climate.csv with", nrow(cleaned), "rows.\n")
