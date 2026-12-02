# Load the data-preparation functions and dashboard data.
source("R/data_prep.R")
library(shiny)
library(plotly)

# IMPORTANT:
# Keep TRUE while exploring this template. The values are SIMULATED examples,
# not official PSA statistics. After filling the CSV files in /data, change
# this to FALSE so the dashboard reads your actual data.
use_sample_data <- FALSE

dashboard_data <- load_dashboard_data(
    data_dir = "data",
    use_sample_data = use_sample_data
)

regional_data <- dashboard_data$regional
basic_profile <- dashboard_data$basic_profile
functional_profile <- dashboard_data$functional_profile
literacy_levels <- dashboard_data$literacy_levels
media_frequency <- dashboard_data$media_frequency

region_choices <- sort(unique(regional_data$region))
if (length(region_choices) == 0) {
    stop("No regional data were loaded. Check the CSV files in the data folder.")
}

age_values <- unique(c(
    as.character(basic_profile$age_group),
    as.character(functional_profile$age_group),
    as.character(literacy_levels$age_group)
))
age_values <- age_values[!is.na(age_values) & nzchar(age_values)]
age_order <- c("5-9", "10-14", "15-24", "25-34", "35-44", "45-54", "55-64", "65+")
age_choices <- c(age_order[age_order %in% age_values], sort(setdiff(age_values, age_order)))

media_labels <- c(
    reading_exposure_rate = "Reading exposure",
    audiovisual_exposure_rate = "Audio/visual exposure",
    internet_exposure_rate = "Internet platform exposure"
)

literacy_labels <- c(
    basic_literacy_rate = "Basic literacy rate",
    functional_literacy_rate = "Functional literacy rate"
)

format_rate <- function(x) {
    if (length(x) == 0 || !is.finite(x)) {
        return("N/A")
    }
    paste0(sprintf("%.1f", x), "%")
}

# ---- Correlation analysis data ---------------------------------------------
# Literacy: Literacy Table 4 (regional_literacy.csv), ages 10-64.
# Media: Media Tables 2a-2c (regional_media_indicators.csv), ages 10-64.
# Every indicator column found in that file is analysed, so the analysis follows
# the data. If the file is missing (or sample data are used), the composite
# media columns already loaded in regional_data are used instead.
literacy_cols <- intersect(names(literacy_labels), names(regional_data))

indicator_labels <- c(
    printed_newspaper = "Printed newspaper",
    digital_newspaper = "Online/digital newspaper",
    printed_magazine = "Printed magazine",
    posters = "Posters",
    television = "Television",
    radio = "Radio",
    movies = "Movies, plays and similar shows",
    video_streaming = "Video streaming",
    music_streaming = "Music streaming",
    internet_work_research = "Internet: work/research",
    internet_social_media = "Internet: social media",
    internet_ecommerce = "Internet: e-commerce",
    internet_gov_financial = "Internet: government/financial services"
)

indicator_groups <- c(
    printed_newspaper = "Reading (2a)",
    digital_newspaper = "Reading (2a)",
    printed_magazine = "Reading (2a)",
    posters = "Reading (2a)",
    television = "Audio/visual (2b)",
    radio = "Audio/visual (2b)",
    movies = "Audio/visual (2b)",
    video_streaming = "Audio/visual (2b)",
    music_streaming = "Audio/visual (2b)",
    internet_work_research = "Internet (2c)",
    internet_social_media = "Internet (2c)",
    internet_ecommerce = "Internet (2c)",
    internet_gov_financial = "Internet (2c)"
)

# Readable label for any column; unknown columns get a title-cased name.
label_for <- function(col) {
    if (col %in% names(indicator_labels)) {
        return(unname(indicator_labels[[col]]))
    }
    if (col %in% names(media_labels)) {
        return(unname(media_labels[[col]]))
    }
    if (col %in% names(literacy_labels)) {
        return(unname(literacy_labels[[col]]))
    }
    tools::toTitleCase(gsub("_", " ", col))
}

group_for <- function(col) {
    if (col %in% names(indicator_groups)) {
        return(unname(indicator_groups[[col]]))
    }
    if (col %in% names(media_labels)) {
        return("Composite")
    }
    "Other"
}

indicator_path <- file.path("data", "regional_media_indicators.csv")
indicator_data <- NULL
if (!use_sample_data && file.exists(indicator_path)) {
    indicator_data <- tryCatch(
        utils::read.csv(indicator_path, stringsAsFactors = FALSE, strip.white = TRUE),
        error = function(e) NULL
    )
}

if (!is.null(indicator_data) && nrow(indicator_data) > 0 && "region" %in% names(indicator_data)) {
    media_cols <- setdiff(names(indicator_data), "region")
    corr_data <- merge(
        as.data.frame(regional_data[, c("region", literacy_cols)]),
        indicator_data,
        by = "region"
    )
    unmatched_regions <- sort(union(
        setdiff(as.character(regional_data$region), as.character(indicator_data$region)),
        setdiff(as.character(indicator_data$region), as.character(regional_data$region))
    ))
} else {
    media_cols <- intersect(names(media_labels), names(regional_data))
    corr_data <- as.data.frame(regional_data[, c("region", literacy_cols, media_cols)])
    unmatched_regions <- character(0)
}

corr_data[media_cols] <- lapply(corr_data[media_cols], function(x) suppressWarnings(as.numeric(x)))
media_cols <- media_cols[vapply(corr_data[media_cols], function(x) any(is.finite(x)), logical(1))]

if (length(media_cols) == 0 || length(literacy_cols) == 0 || nrow(corr_data) < 3) {
    stop("Not enough matched regional data for the correlation analysis. Check regional_literacy.csv and regional_media_indicators.csv.")
}

# Spearman rank correlation for one pair of variables (complete pairs only).
spearman_one <- function(x, y) {
    ok <- stats::complete.cases(x, y)
    x <- x[ok]
    y <- y[ok]
    n <- length(x)
    empty <- data.frame(rho = NA_real_, p_value = NA_real_, n = n)
    if (n < 3 || length(unique(x)) < 2 || length(unique(y)) < 2) {
        return(empty)
    }
    test <- tryCatch(
        suppressWarnings(stats::cor.test(x, y, method = "spearman", exact = FALSE)),
        error = function(e) NULL
    )
    if (is.null(test)) {
        return(empty)
    }
    data.frame(rho = unname(test$estimate), p_value = test$p.value, n = n)
}

rho_strength <- function(rho) {
    a <- abs(rho)
    if (is.na(a)) "not available" else if (a < 0.20) "very weak" else if (a < 0.40) "weak" else if (a < 0.60) "moderate" else if (a < 0.80) "strong" else "very strong"
}

fmt_p <- function(p) {
    ifelse(is.na(p), "NA", ifelse(p < 0.001, "<0.001", sprintf("%.3f", p)))
}

# Every media indicator against every literacy outcome, using all matched regions.
correlation_grid <- do.call(rbind, lapply(literacy_cols, function(y_col) {
    do.call(rbind, lapply(media_cols, function(x_col) {
        cbind(
            data.frame(media = x_col, literacy = y_col, stringsAsFactors = FALSE),
            spearman_one(corr_data[[x_col]], corr_data[[y_col]])
        )
    }))
}))
# Many tests are run at once, so Holm-adjusted p-values are reported alongside.
correlation_grid$p_holm <- stats::p.adjust(correlation_grid$p_value, method = "holm")
n_tests <- sum(!is.na(correlation_grid$p_value))
