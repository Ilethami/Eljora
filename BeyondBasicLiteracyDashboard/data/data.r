# data.r
# Converts the raw 2024 FLEMMS microdata into the eight CSV files read by the
# Beyond Basic Literacy dashboard:
#
#   regional_literacy.csv            Literacy Table 4  (ages 10-64)
#   basic_literacy_profile.csv       Literacy Table 1  (ages 5+)
#   literacy_levels.csv              Literacy Table 2  (ages 5+, people counts)
#   functional_literacy_profile.csv  Literacy Table 3  (ages 10-64)
#   regional_media.csv               Media Tables 2a-2c, three composite rates
#   regional_media_indicators.csv    Media Tables 2a-2c, all 13 indicators
#   media_national_trend.csv         Media Table 1     (2024 rows only)
#   media_platform_frequency.csv     Media Table 3     (one block per region)
#
# Every output file has two extra columns:
#   id          row number (1, 2, 3, ...) that identifies each record
#   population  estimated number of people the record describes, from the
#               member-level survey weights in member.csv (MEM_RFACT)
#
# Raw files used:
#   member.csv  region, sex, age and final weight of every household member
#               -> population columns
#   rtf2.csv    literacy answers (BLITERATE, FLITERATE, LLEVEL5OVER)
#   rtf3.csv    mass media and internet answers (MM_* items, INTERNET)
# household.csv and rtf1.csv hold household characteristics and assets; none of
# the eight tables uses them, so they are not read.
#
# Put this file next to the BeyondBasicLiteracyDashboard folder, or change
# raw_dir / data_dir below.

library(readr)
library(dplyr)

raw_dir <- "raw"
data_dir <- "data"
dir.create(data_dir, showWarnings = FALSE, recursive = TRUE)

# ---------------------------------------------------------------------------
# Settings (confirm against the FLEMMS 2024 codebook)
# ---------------------------------------------------------------------------

# Frequency codes of the MM_* items in rtf3.csv:
#   0 = not applicable (left out of every denominator)
#   1 = never, 2 = less than weekly, 3 = weekly, 4 = daily
# Exposure rate = weighted % answering 2-4 among those answering 1-4. This
# reproduces the published PSA regional figures.
freq_labels <- c("1" = "Never", "2" = "Less than weekly", "3" = "Weekly", "4" = "Daily")
exposed_codes <- 2:4

# The 13 indicators of Media Tables 2a (reading), 2b (audio/visual), 2c (internet)
indicators <- c(
  printed_newspaper      = "MM_PNPAPER",
  digital_newspaper      = "MM_OLNPAPER",
  printed_magazine       = "MM_MAGAZINE",
  posters                = "MM_POSTERS",
  television             = "MM_TV",
  radio                  = "MM_RADIO",
  movies                 = "MM_MOVIES",
  video_streaming        = "MM_VSTREAM",
  music_streaming        = "MM_MSTREAM",
  internet_work_research = "MM_WORK",
  internet_social_media  = "MM_SOCMED",
  internet_ecommerce     = "MM_ECOMMERCE",
  internet_gov_financial = "MM_GSERV"
)
indicator_labels <- c(
  printed_newspaper      = "Printed newspaper",
  digital_newspaper      = "Online/digital newspaper",
  printed_magazine       = "Printed magazine",
  posters                = "Posters",
  television             = "Television",
  radio                  = "Radio",
  movies                 = "Movies, plays and similar shows",
  video_streaming        = "Video streaming",
  music_streaming        = "Music streaming",
  internet_work_research = "Internet: work/research",
  internet_social_media  = "Internet: social media",
  internet_ecommerce     = "Internet: e-commerce",
  internet_gov_financial = "Internet: government/financial services"
)
reading_cols <- names(indicators)[1:4]
audiovisual_cols <- names(indicators)[5:9]

# REG2 is the region code that includes the Negros Island Region (code 18).
regions <- tibble::tribble(
  ~reg2, ~region,
  "01",  "Ilocos Region",
  "02",  "Cagayan Valley",
  "03",  "Central Luzon",
  "04",  "CALABARZON",
  "05",  "Bicol Region",
  "06",  "Western Visayas",
  "07",  "Central Visayas",
  "08",  "Eastern Visayas",
  "09",  "Zamboanga Peninsula",
  "10",  "Northern Mindanao",
  "11",  "Davao Region",
  "12",  "SOCCSKSARGEN",
  "13",  "NCR",
  "14",  "CAR",
  "16",  "Caraga",
  "17",  "MIMAROPA",
  "18",  "NIR",
  "19",  "BARMM"
)

sex_labels <- c("1" = "Male", "2" = "Female")

# Age groups (PSA publication style)
basic_breaks <- c(5, 10, 15, 20, 25, 30, 40, 50, 60, Inf)
basic_labels <- c("5-9", "10-14", "15-19", "20-24", "25-29", "30-39", "40-49", "50-59", "60+")
func_breaks <- c(10, 15, 20, 25, 30, 40, 50, 60, 65)
func_labels <- c("10-14", "15-19", "20-24", "25-29", "30-39", "40-49", "50-59", "60-64")

# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------

# Read only the needed columns as text (so codes such as "01" keep their
# leading zero). Column names are matched ignoring case and returned in
# upper case, so lower-case headers from the codebook also work.
read_survey <- function(file, keep) {
  path <- file.path(raw_dir, file)
  header <- names(read_csv(path,
    n_max = 0, col_types = cols(.default = col_character()),
    progress = FALSE
  ))
  wanted <- header[toupper(trimws(header)) %in% keep]
  missing <- setdiff(keep, toupper(trimws(wanted)))
  if (length(missing) > 0) {
    stop(file, " is missing column(s): ", paste(missing, collapse = ", "), call. = FALSE)
  }
  out <- read_csv(path,
    col_select = all_of(wanted),
    col_types = cols(.default = col_character()),
    trim_ws = TRUE, progress = FALSE
  )
  names(out) <- toupper(trimws(names(out)))
  out
}

age_group_of <- function(age, breaks, labels) {
  as.character(cut(age, breaks, labels, right = FALSE))
}

# Weighted percentage of rows where `code` is 1, among rows where it is not NA.
pct_yes <- function(code, w) {
  ok <- !is.na(code)
  round(100 * sum(w[ok & code == 1]) / sum(w[ok]), 1)
}

# Add the id column (1, 2, 3, ...) in front of a table.
add_id <- function(df) {
  df <- ungroup(df)
  bind_cols(tibble(id = seq_len(nrow(df))), df)
}

# Whole-number counts are written as integers so they never appear as 1e+05.
as_count <- function(x) as.integer(round(x))

write_out <- function(df, name) write_csv(add_id(df), file.path(data_dir, name))

# ---------------------------------------------------------------------------
# member.csv : population (final weights of all household members)
# ---------------------------------------------------------------------------

member <- read_survey("member.csv", c("REG2", "SEX", "AGE", "MEM_RFACT")) %>%
  transmute(
    reg2 = REG2,
    sex  = unname(sex_labels[SEX]),
    age  = as.numeric(AGE),
    pw   = as.numeric(MEM_RFACT)
  ) %>%
  left_join(regions, by = "reg2")

stopifnot(!any(is.na(member$region)))

# people aged 10-64 per region
pop_region <- member %>%
  filter(age >= 10, age <= 64) %>%
  group_by(region) %>%
  summarise(population = as_count(sum(pw)), .groups = "drop")

# people per region, sex and age group (ages 5+ and ages 10-64)
pop_basic_cells <- member %>%
  filter(age >= 5) %>%
  mutate(age_group = age_group_of(age, basic_breaks, basic_labels)) %>%
  group_by(region, sex, age_group) %>%
  summarise(population = as_count(sum(pw)), .groups = "drop")

pop_func_cells <- member %>%
  filter(age >= 10, age <= 64) %>%
  mutate(age_group = age_group_of(age, func_breaks, func_labels)) %>%
  group_by(region, sex, age_group) %>%
  summarise(population = as_count(sum(pw)), .groups = "drop")

# ---------------------------------------------------------------------------
# rtf2.csv : literacy
# ---------------------------------------------------------------------------

rtf2 <- read_survey(
  "rtf2.csv",
  c("REG2", "SEX_F2", "AGE_F2", "BLITERATE", "FLITERATE", "LLEVEL5OVER", "RESP_RFACT_F2")
) %>%
  transmute(
    reg2   = REG2,
    sex    = unname(sex_labels[SEX_F2]),
    age    = as.numeric(AGE_F2),
    blit   = as.numeric(BLITERATE), # 1 = basic literate, 2 = not
    flit   = as.numeric(FLITERATE), # 1 = functionally literate, 2 = not
    llevel = as.numeric(LLEVEL5OVER), # 0 illiterate, 1 low literate, 2 basic literate
    w      = as.numeric(RESP_RFACT_F2)
  ) %>%
  left_join(regions, by = "reg2")

stopifnot(!any(is.na(rtf2$region)))

# The interview weights should add up to the member population.
stopifnot(abs(sum(rtf2$w[rtf2$age >= 10 & rtf2$age <= 64]) - sum(pop_region$population)) < 1000)

# --- regional_literacy.csv (Literacy Table 4, ages 10-64) -------------------
regional_literacy <- rtf2 %>%
  filter(age >= 10, age <= 64) %>%
  group_by(region) %>%
  summarise(
    basic_literacy_rate = pct_yes(blit, w),
    functional_literacy_rate = pct_yes(flit, w),
    .groups = "drop"
  ) %>%
  left_join(pop_region, by = "region") %>%
  arrange(region)

# --- basic_literacy_profile.csv (Literacy Table 1, ages 5+) -----------------
basic_literacy_profile <- rtf2 %>%
  filter(!is.na(blit), age >= 5) %>%
  mutate(age_group = age_group_of(age, basic_breaks, basic_labels)) %>%
  group_by(region, sex, age_group) %>%
  summarise(basic_literacy_rate = pct_yes(blit, w), .groups = "drop") %>%
  left_join(pop_basic_cells, by = c("region", "sex", "age_group")) %>%
  arrange(region, sex, match(age_group, basic_labels))

# --- literacy_levels.csv (Literacy Table 2, people counts, ages 5+) ---------
literacy_levels <- rtf2 %>%
  filter(!is.na(llevel), age >= 5) %>%
  mutate(age_group = age_group_of(age, basic_breaks, basic_labels)) %>%
  group_by(region, sex, age_group) %>%
  summarise(
    illiterate_population = as_count(sum(w[llevel == 0])),
    low_literate_population = as_count(sum(w[llevel == 1])),
    basic_literate_population = as_count(sum(w[llevel == 2])),
    .groups = "drop"
  ) %>%
  left_join(pop_basic_cells, by = c("region", "sex", "age_group")) %>%
  arrange(region, sex, match(age_group, basic_labels))

# --- functional_literacy_profile.csv (Literacy Table 3, ages 10-64) ---------
functional_literacy_profile <- rtf2 %>%
  filter(!is.na(flit), age >= 10, age <= 64) %>%
  mutate(age_group = age_group_of(age, func_breaks, func_labels)) %>%
  group_by(region, sex, age_group) %>%
  summarise(functional_literacy_rate = pct_yes(flit, w), .groups = "drop") %>%
  left_join(pop_func_cells, by = c("region", "sex", "age_group")) %>%
  arrange(region, sex, match(age_group, func_labels))

# ---------------------------------------------------------------------------
# rtf3.csv : mass media (ages 10-64)
# ---------------------------------------------------------------------------

rtf3 <- read_survey(
  "rtf3.csv",
  c("REG2", "AGE_F3", "RESP_AGREE_F3", "INTERNET", unname(indicators), "RESP_RFACT_F3")
) %>%
  filter(RESP_AGREE_F3 == "1") %>% # completed interviews only
  mutate(across(-REG2, as.numeric)) %>%
  filter(AGE_F3 >= 10, AGE_F3 <= 64) %>%
  left_join(regions, by = c("REG2" = "reg2")) %>%
  rename(w = RESP_RFACT_F3)

stopifnot(!any(is.na(rtf3$region)))

# one column per indicator, named like the CSV column
for (nm in names(indicators)) rtf3[[nm]] <- rtf3[[indicators[[nm]]]]

# weighted % exposed among valid answers (codes 1-4) for one indicator
exposure_pct <- function(code, w) {
  ok <- code %in% 1:4
  round(100 * sum(w[ok & code %in% exposed_codes]) / sum(w[ok]), 1)
}

# composite: exposed to ANY of the listed indicators, among people with at
# least one valid answer in the group
group_pct <- function(df, cols) {
  valid <- Reduce(`|`, lapply(df[cols], function(x) x %in% 1:4))
  exposed <- Reduce(`|`, lapply(df[cols], function(x) x %in% exposed_codes))
  round(100 * sum(df$w[valid & exposed]) / sum(df$w[valid]), 1)
}

internet_pct <- function(df) {
  ok <- df$INTERNET %in% 1:2
  round(100 * sum(df$w[ok & df$INTERNET == 1]) / sum(df$w[ok]), 1)
}

# --- regional_media_indicators.csv (Media Tables 2a-2c, 13 indicators) ------
regional_media_indicators <- rtf3 %>%
  group_by(region) %>%
  summarise(across(all_of(names(indicators)), ~ exposure_pct(.x, w)), .groups = "drop") %>%
  left_join(pop_region, by = "region") %>%
  arrange(region)

# --- regional_media.csv (three composite rates) -----------------------------
regional_media <- bind_rows(lapply(split(rtf3, rtf3$region), function(d) {
  tibble(
    region                    = d$region[1],
    reading_exposure_rate     = group_pct(d, reading_cols),
    audiovisual_exposure_rate = group_pct(d, audiovisual_cols),
    internet_exposure_rate    = internet_pct(d)
  )
})) %>%
  left_join(pop_region, by = "region") %>%
  arrange(region)

# --- media_national_trend.csv (Media Table 1) --------------------------------
# Only 2024 exists in these files. Add the 2019 rows by hand from the 2019
# FLEMMS publication, using the same categories and age range.
media_national_trend <- tibble(
  year = 2024L,
  media_type = c("Reading materials", "Audiovisual", "Internet"),
  exposure_rate = c(
    group_pct(rtf3, reading_cols),
    group_pct(rtf3, audiovisual_cols),
    internet_pct(rtf3)
  ),
  population = sum(pop_region$population)
)

# --- media_platform_frequency.csv (Media Table 3, per region) ----------------
# exposure_rate = % of people in the region who answered never / less than
# weekly / weekly / daily; population = people in the region with a valid answer
# for that platform. Pooling regions with population weights gives the national
# percentages.
media_platform_frequency <- bind_rows(lapply(names(indicators), function(nm) {
  d <- rtf3[rtf3[[nm]] %in% 1:4, c("region", "w", nm)]
  names(d)[3] <- "code"
  d %>%
    group_by(region, code) %>%
    summarise(weight = sum(w), .groups = "drop") %>%
    group_by(region) %>%
    mutate(
      population    = as_count(sum(weight)),
      exposure_rate = round(100 * weight / sum(weight), 1)
    ) %>%
    ungroup() %>%
    transmute(
      region,
      platform  = unname(indicator_labels[[nm]]),
      frequency = unname(freq_labels[as.character(code)]),
      exposure_rate,
      population
    )
})) %>%
  arrange(region, match(platform, unname(indicator_labels)), match(frequency, unname(freq_labels)))

# ---------------------------------------------------------------------------
# Write the eight files
# ---------------------------------------------------------------------------

write_out(regional_literacy, "regional_literacy.csv")
write_out(regional_media, "regional_media.csv")
write_out(regional_media_indicators, "regional_media_indicators.csv")
write_out(basic_literacy_profile, "basic_literacy_profile.csv")
write_out(literacy_levels, "literacy_levels.csv")
write_out(functional_literacy_profile, "functional_literacy_profile.csv")
write_out(media_national_trend, "media_national_trend.csv")
write_out(media_platform_frequency, "media_platform_frequency.csv")

# Quick checks against published PSA figures (2024 FLEMMS, ages 10-64):
# the population-weighted national rates should be about 93.1 (basic) and
# 70.8 (functional).
cat(
  "Weighted national basic literacy:",
  round(weighted.mean(regional_literacy$basic_literacy_rate, regional_literacy$population), 1), "\n"
)
cat(
  "Weighted national functional literacy:",
  round(weighted.mean(regional_literacy$functional_literacy_rate, regional_literacy$population), 1), "\n"
)
print(regional_literacy)
