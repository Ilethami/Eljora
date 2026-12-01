# prepare_data.R
# Converts the raw 2024 FLEMMS microdata (rtf2.csv, rtf3.csv) into the seven
# normalized CSV files described in the dashboard README.
#
#   rtf2.csv  -> regional_literacy, basic_literacy_profile, literacy_levels,
#                functional_literacy_profile
#   rtf3.csv  -> regional_media, media_national_trend, media_platform_frequency
#
# member.csv, household.csv and rtf1.csv are not needed for any README table
# (see notes at the bottom).
#
# Put this file next to the BeyondBasicLiteracyDashboard folder, or change
# raw_dir / data_dir below.

library(readr)
library(dplyr)

raw_dir <- "BeyondBasicLiteracyDashboard/raw"
data_dir <- "BeyondBasicLiteracyDashboard/data"
dir.create(data_dir, showWarnings = FALSE, recursive = TRUE)

# ---------------------------------------------------------------------------
# Settings you may need to adjust (confirm against the FLEMMS 2024 codebook)
# ---------------------------------------------------------------------------

# Frequency codes used by the MM_* items in rtf3.csv.
# ASSUMPTION inferred from the data (people with INTERNET = 2 are mostly 1 on
# MM_SOCMED, and 4 is the most common answer for TV and social media):
#   0 = not applicable / no access, 1 = never, 2 = less than weekly,
#   3 = weekly, 4 = daily
freq_labels <- c(
  "0" = "Not applicable",
  "1" = "Never",
  "2" = "Less than weekly",
  "3" = "Weekly",
  "4" = "Daily"
)
# Codes counted as "exposed" when computing exposure rates.
exposed_codes <- c(2, 3, 4)

# Which MM_* items make up each exposure group.
mm_reading <- c("MM_PNPAPER", "MM_OLNPAPER", "MM_MAGAZINE", "MM_POSTERS")
mm_audiovisual <- c(
  "MM_TV",
  "MM_RADIO",
  "MM_MOVIES",
  "MM_VSTREAM",
  "MM_MSTREAM"
)

# Platform labels for media_platform_frequency.csv
platforms <- c(
  "Printed newspaper" = "MM_PNPAPER",
  "Online newspaper" = "MM_OLNPAPER",
  "Magazines" = "MM_MAGAZINE",
  "Posters" = "MM_POSTERS",
  "Television" = "MM_TV",
  "Radio" = "MM_RADIO",
  "Movies" = "MM_MOVIES",
  "Video streaming" = "MM_VSTREAM",
  "Music streaming" = "MM_MSTREAM",
  "Social media" = "MM_SOCMED"
)

# ---------------------------------------------------------------------------
# Lookups
# ---------------------------------------------------------------------------

# REG2 is the region code that reflects the Negros Island Region (code 18);
# REG is the older coding. The same names are used for both regional files so
# they join cleanly.
regions <- tibble::tribble(
  ~reg2 , ~region               ,
  "01"  , "Ilocos Region"       ,
  "02"  , "Cagayan Valley"      ,
  "03"  , "Central Luzon"       ,
  "04"  , "CALABARZON"          ,
  "05"  , "Bicol Region"        ,
  "06"  , "Western Visayas"     ,
  "07"  , "Central Visayas"     ,
  "08"  , "Eastern Visayas"     ,
  "09"  , "Zamboanga Peninsula" ,
  "10"  , "Northern Mindanao"   ,
  "11"  , "Davao Region"        ,
  "12"  , "SOCCSKSARGEN"        ,
  "13"  , "NCR"                 ,
  "14"  , "CAR"                 ,
  "16"  , "Caraga"              ,
  "17"  , "MIMAROPA"            ,
  "18"  , "NIR"                 ,
  "19"  , "BARMM"
)

sex_labels <- c("1" = "Male", "2" = "Female")

# Age groups follow the PSA publication style.
# Basic literacy (5 and over) and literacy levels:
basic_breaks <- c(5, 10, 15, 20, 25, 30, 40, 50, 60, Inf)
basic_labels <- c(
  "5-9",
  "10-14",
  "15-19",
  "20-24",
  "25-29",
  "30-39",
  "40-49",
  "50-59",
  "60+"
)
# Functional literacy (10 to 64):
func_breaks <- c(10, 15, 20, 25, 30, 40, 50, 60, 65)
func_labels <- c(
  "10-14",
  "15-19",
  "20-24",
  "25-29",
  "30-39",
  "40-49",
  "50-59",
  "60-64"
)

# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------

# Read only the needed columns, everything as text first so codes such as "01"
# keep their leading zero. Blank cells become NA.
read_survey <- function(file, keep) {
  read_csv(
    file.path(raw_dir, file),
    col_select = all_of(keep),
    col_types = cols(.default = col_character()),
    trim_ws = TRUE,
    progress = FALSE
  )
}

# Weighted percentage of rows where `code` is in `yes`, among rows where
# `code` is not missing.
pct_yes <- function(code, w, yes = 1) {
  ok <- !is.na(code)
  round(100 * sum(w[ok & code %in% yes]) / sum(w[ok]), 1)
}

# ---------------------------------------------------------------------------
# rtf2.csv : literacy
# ---------------------------------------------------------------------------

rtf2 <- read_survey(
  "rtf2.csv",
  c(
    "REG2",
    "SEX_F2",
    "AGE_F2",
    "BLITERATE",
    "FLITERATE",
    "LLEVEL5OVER",
    "RESP_RFACT_F2"
  )
) %>%
  transmute(
    reg2 = REG2,
    sex = unname(sex_labels[SEX_F2]),
    age = as.numeric(AGE_F2),
    blit = as.numeric(BLITERATE), # 1 = basic literate, 2 = not
    flit = as.numeric(FLITERATE), # 1 = functionally literate, 2 = not
    llevel = as.numeric(LLEVEL5OVER), # 0 illiterate, 1 low literate, 2 basic literate
    w = as.numeric(RESP_RFACT_F2)
  ) %>%
  left_join(regions, by = "reg2")

stopifnot(!any(is.na(rtf2$region))) # every REG2 code must be in the lookup

# --- regional_literacy.csv (Literacy Table 4, ages 10-64) -------------------
regional_literacy <- rtf2 %>%
  filter(age >= 10, age <= 64) %>%
  group_by(region) %>%
  summarise(
    basic_literacy_rate = pct_yes(blit, w),
    functional_literacy_rate = pct_yes(flit, w),
    .groups = "drop"
  )

# --- basic_literacy_profile.csv (Literacy Table 1, ages 5+) -----------------
basic_literacy_profile <- rtf2 %>%
  filter(!is.na(blit), age >= 5) %>%
  mutate(
    age_group = as.character(cut(
      age,
      basic_breaks,
      basic_labels,
      right = FALSE
    ))
  ) %>%
  group_by(region, sex, age_group) %>%
  summarise(basic_literacy_rate = pct_yes(blit, w), .groups = "drop")

# --- literacy_levels.csv (Literacy Table 2, population counts, ages 5+) -----
literacy_levels <- rtf2 %>%
  filter(!is.na(llevel), age >= 5) %>%
  mutate(
    age_group = as.character(cut(
      age,
      basic_breaks,
      basic_labels,
      right = FALSE
    ))
  ) %>%
  group_by(region, sex, age_group) %>%
  summarise(
    illiterate_population = round(sum(w[llevel == 0])),
    low_literate_population = round(sum(w[llevel == 1])),
    basic_literate_population = round(sum(w[llevel == 2])),
    .groups = "drop"
  )

# --- functional_literacy_profile.csv (Literacy Table 3, ages 10-64) ---------
functional_literacy_profile <- rtf2 %>%
  filter(!is.na(flit), age >= 10, age <= 64) %>%
  mutate(
    age_group = as.character(cut(age, func_breaks, func_labels, right = FALSE))
  ) %>%
  group_by(region, sex, age_group) %>%
  summarise(functional_literacy_rate = pct_yes(flit, w), .groups = "drop")

# ---------------------------------------------------------------------------
# rtf3.csv : mass media
# ---------------------------------------------------------------------------

rtf3 <- read_survey(
  "rtf3.csv",
  c(
    "REG2",
    "AGE_F3",
    "RESP_AGREE_F3",
    "INTERNET",
    "MM_SOCMED",
    mm_reading,
    mm_audiovisual,
    "RESP_RFACT_F3"
  )
) %>%
  filter(RESP_AGREE_F3 == "1") %>% # completed interviews only
  mutate(
    across(c(starts_with("MM_"), INTERNET, AGE_F3, RESP_RFACT_F3), as.numeric)
  ) %>%
  filter(AGE_F3 >= 10, AGE_F3 <= 64) %>%
  left_join(regions, by = c("REG2" = "reg2")) %>%
  mutate(
    w = RESP_RFACT_F3,
    reading = as.numeric(if_any(all_of(mm_reading), ~ .x %in% exposed_codes)),
    audiovis = as.numeric(if_any(
      all_of(mm_audiovisual),
      ~ .x %in% exposed_codes
    )),
    internet = as.numeric(INTERNET == 1)
  )

stopifnot(!any(is.na(rtf3$region)))

wmean_pct <- function(x, w) round(100 * sum(w * x) / sum(w), 1)

# --- regional_media.csv (Media Tables 2a-2c) --------------------------------
regional_media <- rtf3 %>%
  group_by(region) %>%
  summarise(
    reading_exposure_rate = wmean_pct(reading, w),
    audiovisual_exposure_rate = wmean_pct(audiovis, w),
    internet_exposure_rate = wmean_pct(internet, w),
    .groups = "drop"
  )

# --- media_national_trend.csv (Media Table 1) -------------------------------
# Only 2024 exists in these files. Add the 2019 rows by hand from the 2019
# FLEMMS publication, using the same media categories and age range.
media_national_trend <- tibble(
  year = 2024L,
  media_type = c("Reading materials", "Audiovisual", "Internet"),
  exposure_rate = c(
    wmean_pct(rtf3$reading, rtf3$w),
    wmean_pct(rtf3$audiovis, rtf3$w),
    wmean_pct(rtf3$internet, rtf3$w)
  )
)

# --- media_platform_frequency.csv (Media Table 3) ---------------------------
media_platform_frequency <- bind_rows(lapply(names(platforms), function(p) {
  code <- rtf3[[platforms[[p]]]]
  tot <- tapply(rtf3$w, code, sum) # weighted total per code
  tibble(
    platform = p,
    frequency = unname(freq_labels[names(tot)]),
    exposure_rate = round(100 * as.numeric(tot) / sum(tot), 1)
  )
}))

# ---------------------------------------------------------------------------
# Write everything (sorted by region so files are easy to compare)
# ---------------------------------------------------------------------------

write_out <- function(df, name) write_csv(df, file.path(data_dir, name))

write_out(arrange(regional_literacy, region), "regional_literacy.csv")
write_out(arrange(regional_media, region), "regional_media.csv")
write_out(
  arrange(basic_literacy_profile, region, sex, age_group),
  "basic_literacy_profile.csv"
)
write_out(
  arrange(literacy_levels, region, sex, age_group),
  "literacy_levels.csv"
)
write_out(
  arrange(functional_literacy_profile, region, sex, age_group),
  "functional_literacy_profile.csv"
)
write_out(media_national_trend, "media_national_trend.csv")
write_out(media_platform_frequency, "media_platform_frequency.csv")

# Quick checks against published PSA figures (2024 FLEMMS, ages 10-64):
#   national basic literacy about 93.1, functional literacy about 70.8
print(regional_literacy)
print(regional_media)

# ---------------------------------------------------------------------------
# Notes on the other raw files
# ---------------------------------------------------------------------------
# member.csv : its BASIC_LIT uses the OLD definition (read and write only);
#              its 5+ rate is about 95.1. The current PSA definition (read,
#              write with understanding, and compute) is BLITERATE in rtf2,
#              about 90.0 for ages 5+. That is why rtf2 is used above.
# household.csv, rtf1.csv : household characteristics and assets; no README
#              table uses them.
