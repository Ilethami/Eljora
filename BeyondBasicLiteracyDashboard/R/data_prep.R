# Data preparation helpers for the Beyond Basic Literacy dashboard.
# The sample values generated below are simulated and are only for testing.

sample_region_names <- c(
  "NCR",
  "CAR",
  "Region I",
  "Region II",
  "Region III",
  "Region IV-A",
  "MIMAROPA",
  "Region V",
  "Region VI",
  "NIR",
  "Region VII",
  "Region VIII",
  "Region IX",
  "Region X",
  "Region XI",
  "Region XII",
  "Region XIII",
  "BARMM"
)

parse_numeric_column <- function(x) {
  cleaned <- gsub(",", "", as.character(x), fixed = TRUE)
  cleaned <- gsub("%", "", cleaned, fixed = TRUE)
  cleaned[cleaned %in% c("", "NA", "N/A", "—", "-")] <- NA_character_
  suppressWarnings(as.numeric(cleaned))
}

read_template_csv <- function(data_dir, filename, expected_columns) {
  path <- file.path(data_dir, filename)
  if (!file.exists(path)) {
    return(as.data.frame(stats::setNames(
      replicate(length(expected_columns), logical(0), simplify = FALSE),
      expected_columns
    )))
  }

  result <- utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
  missing_columns <- setdiff(expected_columns, names(result))
  if (length(missing_columns) > 0) {
    stop(
      paste0(
        "The file data/",
        filename,
        " is missing these required column(s): ",
        paste(missing_columns, collapse = ", "),
        ". Check data/README.md for the required format."
      ),
      call. = FALSE
    )
  }
  result
}

make_sample_data <- function() {
  set.seed(2024)
  regions <- sample_region_names
  index <- seq_along(regions)

  # Simulated regional indicators. These are intentionally fictional examples.
  basic <- pmin(
    99,
    pmax(82, 97.5 - (index - 1) * 0.43 + stats::rnorm(length(index), 0, 0.8))
  )
  functional <- pmin(
    basic - 3,
    pmax(52, basic - (13 + index * 0.35 + stats::rnorm(length(index), 0, 1.2)))
  )

  internet <- pmin(
    96,
    pmax(25, 31 + (basic - 82) * 3.1 + stats::rnorm(length(index), 0, 5))
  )
  reading <- pmin(
    95,
    pmax(20, 37 + (basic - 82) * 2.0 + stats::rnorm(length(index), 0, 5))
  )
  audiovisual <- pmin(
    99,
    pmax(35, 62 + (basic - 82) * 1.3 + stats::rnorm(length(index), 0, 4))
  )

  regional_literacy <- data.frame(
    region = regions,
    basic_literacy_rate = round(basic, 1),
    functional_literacy_rate = round(functional, 1),
    stringsAsFactors = FALSE
  )

  regional_media <- data.frame(
    region = regions,
    reading_exposure_rate = round(reading, 1),
    audiovisual_exposure_rate = round(audiovisual, 1),
    internet_exposure_rate = round(internet, 1),
    stringsAsFactors = FALSE
  )

  basic_ages <- c(
    "5-9",
    "10-14",
    "15-24",
    "25-34",
    "35-44",
    "45-54",
    "55-64",
    "65+"
  )
  detail_basic <- expand.grid(
    region = regions,
    sex = c("Female", "Male"),
    age_group = basic_ages,
    stringsAsFactors = FALSE
  )
  region_index <- match(detail_basic$region, regions)
  age_index <- match(detail_basic$age_group, basic_ages)
  sex_adjustment <- ifelse(detail_basic$sex == "Female", 0.4, -0.2)
  detail_basic$basic_literacy_rate <- round(
    pmin(
      99,
      pmax(
        40,
        basic[region_index] -
          (age_index - 1) * 1.4 +
          sex_adjustment +
          stats::rnorm(nrow(detail_basic), 0, 0.5)
      )
    ),
    1
  )

  functional_ages <- c("10-14", "15-24", "25-34", "35-44", "45-54", "55-64")
  detail_functional <- expand.grid(
    region = regions,
    sex = c("Female", "Male"),
    age_group = functional_ages,
    stringsAsFactors = FALSE
  )
  region_index <- match(detail_functional$region, regions)
  age_index <- match(detail_functional$age_group, functional_ages)
  sex_adjustment <- ifelse(detail_functional$sex == "Female", 0.6, -0.3)
  detail_functional$functional_literacy_rate <- round(
    pmin(
      96,
      pmax(
        25,
        functional[region_index] -
          (age_index - 1) * 1.1 +
          sex_adjustment +
          stats::rnorm(nrow(detail_functional), 0, 0.8)
      )
    ),
    1
  )

  detail_levels <- expand.grid(
    region = regions,
    sex = c("Female", "Male"),
    age_group = functional_ages,
    stringsAsFactors = FALSE
  )
  region_index <- match(detail_levels$region, regions)
  age_index <- match(detail_levels$age_group, functional_ages)
  total_population <- round(
    65000 + (region_index %% 5) * 12000 + age_index * 4500
  )
  basic_share <- pmin(
    0.94,
    pmax(0.56, basic[region_index] / 100 - age_index * 0.012)
  )
  low_share <- pmin(0.30, pmax(0.04, (1 - basic_share) * 0.48 + 0.09))
  illiterate_share <- pmax(0.01, 1 - basic_share - low_share)
  share_total <- basic_share + low_share + illiterate_share
  detail_levels$basic_literate_population <- round(
    total_population * basic_share / share_total
  )
  detail_levels$low_literate_population <- round(
    total_population * low_share / share_total
  )
  detail_levels$illiterate_population <- total_population -
    detail_levels$basic_literate_population -
    detail_levels$low_literate_population

  media_trends <- expand.grid(
    year = c(2019, 2024),
    media_type = c("Reading materials", "Audio/visual media", "Internet"),
    stringsAsFactors = FALSE
  )
  media_trends$exposure_rate <- c(52.0, 46.0, 79.0, 83.0, 48.0, 72.0)

  platforms <- c(
    "Television",
    "Radio",
    "Newspapers",
    "Social media",
    "Online video",
    "Online news"
  )
  frequencies <- c("Daily", "Weekly", "Monthly", "Rarely/Never")
  media_frequency <- expand.grid(
    platform = platforms,
    frequency = frequencies,
    stringsAsFactors = FALSE
  )
  frequency_matrix <- rbind(
    c(58, 22, 8, 12),
    c(27, 25, 15, 33),
    c(8, 17, 12, 63),
    c(68, 18, 6, 8),
    c(55, 23, 8, 14),
    c(31, 24, 12, 33)
  )
  media_frequency$exposure_rate <- as.vector(frequency_matrix)

  list(
    regional_literacy = regional_literacy,
    regional_media = regional_media,
    basic_profile = detail_basic,
    functional_profile = detail_functional,
    literacy_levels = detail_levels,
    media_trends = media_trends,
    media_frequency = media_frequency
  )
}

load_dashboard_data <- function(data_dir = "data", use_sample_data = TRUE) {
  if (isTRUE(use_sample_data)) {
    raw <- make_sample_data()
    is_sample <- TRUE
  } else {
    raw <- list(
      regional_literacy = read_template_csv(
        data_dir,
        "regional_literacy.csv",
        c("region", "basic_literacy_rate", "functional_literacy_rate")
      ),
      regional_media = read_template_csv(
        data_dir,
        "regional_media.csv",
        c(
          "region",
          "reading_exposure_rate",
          "audiovisual_exposure_rate",
          "internet_exposure_rate"
        )
      ),
      basic_profile = read_template_csv(
        data_dir,
        "basic_literacy_profile.csv",
        c("region", "sex", "age_group", "basic_literacy_rate")
      ),
      functional_profile = read_template_csv(
        data_dir,
        "functional_literacy_profile.csv",
        c("region", "sex", "age_group", "functional_literacy_rate")
      ),
      literacy_levels = read_template_csv(
        data_dir,
        "literacy_levels.csv",
        c(
          "region",
          "sex",
          "age_group",
          "illiterate_population",
          "low_literate_population",
          "basic_literate_population"
        )
      ),
      media_trends = read_template_csv(
        data_dir,
        "media_national_trend.csv",
        c("year", "media_type", "exposure_rate")
      ),
      media_frequency = read_template_csv(
        data_dir,
        "media_platform_frequency.csv",
        c("platform", "frequency", "exposure_rate")
      )
    )
    is_sample <- FALSE
  }

  # Convert numeric fields. Rates are expected to be 0-100 percentages.
  rate_columns <- list(
    regional_literacy = c("basic_literacy_rate", "functional_literacy_rate"),
    regional_media = c(
      "reading_exposure_rate",
      "audiovisual_exposure_rate",
      "internet_exposure_rate"
    ),
    basic_profile = "basic_literacy_rate",
    functional_profile = "functional_literacy_rate",
    media_trends = "exposure_rate",
    media_frequency = "exposure_rate"
  )

  for (dataset_name in names(rate_columns)) {
    dataset <- raw[[dataset_name]]
    for (column_name in rate_columns[[dataset_name]]) {
      if (column_name %in% names(dataset)) {
        dataset[[column_name]] <- parse_numeric_column(dataset[[column_name]])
      }
    }
    raw[[dataset_name]] <- dataset
  }

  if ("year" %in% names(raw$media_trends)) {
    raw$media_trends$year <- parse_numeric_column(raw$media_trends$year)
  }
  population_columns <- c(
    "illiterate_population",
    "low_literate_population",
    "basic_literate_population"
  )
  for (column_name in population_columns) {
    if (column_name %in% names(raw$literacy_levels)) {
      raw$literacy_levels[[
        column_name
      ]] <- parse_numeric_column(raw$literacy_levels[[column_name]])
    }
  }

  # Required regional tables are joined using the region name.
  if (nrow(raw$regional_literacy) == 0) {
    stop(
      "regional_literacy.csv has no data rows. Add the Table 4 regional rates, or set use_sample_data <- TRUE for the demo.",
      call. = FALSE
    )
  }
  if (nrow(raw$regional_media) == 0) {
    stop(
      "regional_media.csv has no data rows. Add the regional media rates, or set use_sample_data <- TRUE for the demo.",
      call. = FALSE
    )
  }

  regional <- merge(
    raw$regional_literacy,
    raw$regional_media,
    by = "region",
    all = TRUE
  )
  regional$region <- as.character(regional$region)

  # Ensure optional profile fields can be filtered safely.
  for (dataset_name in c(
    "basic_profile",
    "functional_profile",
    "literacy_levels"
  )) {
    dataset <- raw[[dataset_name]]
    for (column_name in c("region", "sex", "age_group")) {
      if (column_name %in% names(dataset)) {
        dataset[[column_name]] <- as.character(dataset[[column_name]])
      }
    }
    raw[[dataset_name]] <- dataset
  }

  if (nrow(raw$media_trends) > 0) {
    raw$media_trends$media_type <- as.character(raw$media_trends$media_type)
  }
  if (nrow(raw$media_frequency) > 0) {
    raw$media_frequency$platform <- as.character(raw$media_frequency$platform)
    raw$media_frequency$frequency <- as.character(raw$media_frequency$frequency)
  }

  list(
    regional = regional,
    basic_profile = raw$basic_profile,
    functional_profile = raw$functional_profile,
    literacy_levels = raw$literacy_levels,
    media_trends = raw$media_trends,
    media_frequency = raw$media_frequency,
    is_sample = is_sample
  )
}
