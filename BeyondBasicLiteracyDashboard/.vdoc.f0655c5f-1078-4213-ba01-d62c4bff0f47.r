# Apply the region selector to regional summaries.
selected_regions <- reactive({
    chosen <- input$regions
    if (is.null(chosen) || length(chosen) == 0) {
        region_choices
    } else {
        chosen
    }
})

filtered_regions <- reactive({
    dplyr::filter(regional_data, region %in% selected_regions())
})

# Apply region, sex, and age filters to detailed literacy datasets.
filter_profile <- function(data) {
    if (nrow(data) == 0) {
        return(data)
    }

    result <- data
    if (!is.null(input$regions) && length(input$regions) > 0) {
        result <- dplyr::filter(result, region %in% input$regions)
    }
    if (!is.null(input$sex_filter) && input$sex_filter != "All" && "sex" %in% names(result)) {
        result <- dplyr::filter(result, sex == input$sex_filter)
    }
    if (!is.null(input$age_filter) && input$age_filter != "All" && "age_group" %in% names(result)) {
        result <- dplyr::filter(result, age_group == input$age_filter)
    }
    result
}

# Look up the selected Spearman result (computed once from all matched regions).
correlation_result <- reactive({
    x_name <- input$media_variable
    y_name <- input$literacy_variable

    if (is.null(x_name) || is.null(y_name) ||
        !x_name %in% names(corr_data) || !y_name %in% names(corr_data)) {
        return(list(ok = FALSE, message = "Choose an available media and literacy variable."))
    }

    hit <- correlation_grid$media == x_name & correlation_grid$literacy == y_name
    row <- correlation_grid[hit, , drop = FALSE]

    if (nrow(row) == 0 || is.na(row$rho[1])) {
        return(list(ok = FALSE, message = "The correlation could not be calculated from the available data."))
    }

    rho <- row$rho[1]
    list(
        ok = TRUE,
        rho = rho,
        p_value = row$p_value[1],
        p_holm = row$p_holm[1],
        n = row$n[1],
        strength = rho_strength(rho),
        direction = if (rho > 0) "positive" else if (rho < 0) "negative" else "near-zero",
        x_label = label_for(x_name),
        y_label = label_for(y_name)
    )
})

# KPI cards. These are averages across the selected regions, not national
# population-weighted estimates.
output$kpi_basic <- renderUI({
    d <- filtered_regions()
    value <- mean(d$basic_literacy_rate, na.rm = TRUE)
    tags$div(
        class = "kpi-card kpi-blue",
        tags$div(class = "kpi-label", "Average basic literacy rate"),
        tags$div(class = "kpi-value", format_rate(value)),
        tags$div(class = "kpi-note", "Average of selected regional rates")
    )
})

output$kpi_functional <- renderUI({
    d <- filtered_regions()
    value <- mean(d$functional_literacy_rate, na.rm = TRUE)
    tags$div(
        class = "kpi-card kpi-teal",
        tags$div(class = "kpi-label", "Average functional literacy rate"),
        tags$div(class = "kpi-value", format_rate(value)),
        tags$div(class = "kpi-note", "Average of selected regional rates")
    )
})

output$kpi_gap <- renderUI({
    d <- filtered_regions()
    gap <- mean(d$basic_literacy_rate - d$functional_literacy_rate, na.rm = TRUE)
    tags$div(
        class = "kpi-card kpi-orange",
        tags$div(class = "kpi-label", "Average literacy gap"),
        tags$div(class = "kpi-value", if (is.finite(gap)) paste0(sprintf("%.1f", gap), " pp") else "N/A"),
        tags$div(class = "kpi-note", "Basic minus functional literacy")
    )
})

output$kpi_regions <- renderUI({
    d <- filtered_regions()
    tags$div(
        class = "kpi-card kpi-purple",
        tags$div(class = "kpi-label", "Regions included"),
        tags$div(class = "kpi-value", as.character(nrow(d))),
        tags$div(class = "kpi-note", "Based on the current region selection")
    )
})

# Home: literacy comparison.
output$home_literacy_chart <- renderPlotly({
    d <- filtered_regions()
    validate(need(nrow(d) > 0, "Select at least one region."))

    ordered_regions <- dplyr::arrange(d, functional_literacy_rate)$region
    plot_data <- d |>
        tidyr::pivot_longer(
            cols = c(basic_literacy_rate, functional_literacy_rate),
            names_to = "literacy_type",
            values_to = "rate"
        )
    plot_data$region <- factor(plot_data$region, levels = ordered_regions)
    plot_data$literacy_type <- factor(
        plot_data$literacy_type,
        levels = c("basic_literacy_rate", "functional_literacy_rate"),
        labels = c("Basic literacy", "Functional literacy")
    )

    p <- ggplot2::ggplot(
        plot_data,
        ggplot2::aes(
            x = region, y = rate, fill = literacy_type,
            text = paste0(region, "<br>", literacy_type, ": ", sprintf("%.1f%%", rate))
        )
    ) +
        ggplot2::geom_col(position = "dodge", width = 0.72) +
        ggplot2::coord_flip() +
        ggplot2::scale_fill_manual(values = c("Basic literacy" = "#277DA1", "Functional literacy" = "#43AA8B")) +
        ggplot2::scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20), expand = c(0, 0)) +
        ggplot2::labs(x = NULL, y = "Rate (%)", fill = NULL) +
        ggplot2::theme_minimal(base_size = 12) +
        ggplot2::theme(legend.position = "top", panel.grid.minor = ggplot2::element_blank())

    plotly::ggplotly(p, tooltip = "text")
})

# Home: media exposure comparison.
output$home_media_chart <- renderPlotly({
    d <- filtered_regions()
    validate(need(nrow(d) > 0, "Select at least one region."))

    media_cols <- intersect(names(media_labels), names(d))
    validate(need(length(media_cols) > 0, "No regional media indicators were found."))

    plot_data <- d |>
        tidyr::pivot_longer(
            cols = dplyr::all_of(media_cols),
            names_to = "media_type",
            values_to = "rate"
        )
    plot_data$media_type <- factor(
        plot_data$media_type,
        levels = media_cols,
        labels = unname(media_labels[media_cols])
    )

    p <- ggplot2::ggplot(
        plot_data,
        ggplot2::aes(
            x = region, y = rate, fill = media_type,
            text = paste0(region, "<br>", media_type, ": ", sprintf("%.1f%%", rate))
        )
    ) +
        ggplot2::geom_col(position = "dodge", width = 0.72) +
        ggplot2::coord_flip() +
        ggplot2::scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20), expand = c(0, 0)) +
        ggplot2::labs(x = NULL, y = "Exposure rate (%)", fill = NULL) +
        ggplot2::theme_minimal(base_size = 12) +
        ggplot2::theme(legend.position = "top", panel.grid.minor = ggplot2::element_blank())

    plotly::ggplotly(p, tooltip = "text")
})

# Scatter plot and correlation summary use all matched regions.
output$correlation_scatter <- renderPlotly({
    x_name <- input$media_variable
    y_name <- input$literacy_variable
    validate(need(
        !is.null(x_name) && !is.null(y_name) && x_name %in% names(corr_data) && y_name %in% names(corr_data),
        "Choose both variables."
    ))

    d <- data.frame(
        region = as.character(corr_data$region),
        x = as.numeric(corr_data[[x_name]]),
        y = as.numeric(corr_data[[y_name]]),
        stringsAsFactors = FALSE
    )
    d <- d[stats::complete.cases(d), , drop = FALSE]
    validate(need(nrow(d) >= 3, "At least three regions with complete data are needed to display the scatter plot."))

    x_label <- label_for(x_name)
    y_label <- label_for(y_name)
    d$hover <- paste0(
        d$region,
        "<br>", x_label, ": ", sprintf("%.1f%%", d$x),
        "<br>", y_label, ": ", sprintf("%.1f%%", d$y)
    )

    fit <- stats::lm(y ~ x, data = d)
    x_range <- range(d$x)
    fit_line <- data.frame(x = x_range, y = stats::predict(fit, data.frame(x = x_range)))

    plotly::plot_ly() |>
        plotly::add_trace(
            data = d, x = ~x, y = ~y,
            type = "scatter", mode = "markers+text",
            text = ~region, textposition = "top center",
            textfont = list(size = 10, color = "#42536a"),
            hovertext = ~hover, hoverinfo = "text",
            marker = list(size = 9, color = "#277DA1", opacity = 0.9),
            showlegend = FALSE
        ) |>
        plotly::add_lines(
            data = fit_line, x = ~x, y = ~y,
            line = list(color = "#E07A36", width = 2),
            hoverinfo = "skip", showlegend = FALSE
        ) |>
        plotly::layout(
            xaxis = list(title = paste0(x_label, " (%)"), zeroline = FALSE),
            yaxis = list(title = paste0(y_label, " (%)"), zeroline = FALSE),
            margin = list(t = 20)
        )
})

output$correlation_summary <- renderUI({
    result <- correlation_result()
    if (!isTRUE(result$ok)) {
        return(tags$p(result$message))
    }

    p_text <- paste0("p = ", fmt_p(result$p_value), "; Holm-adjusted p = ", fmt_p(result$p_holm))
    significance <- if (result$p_holm < 0.05) {
        paste0("Statistically significant at the 0.05 level, including after Holm adjustment across all ", n_tests, " tests.")
    } else if (result$p_value < 0.05) {
        paste0("Significant at the 0.05 level before adjustment, but not after Holm adjustment across all ", n_tests, " tests.")
    } else {
        "Not statistically significant at the 0.05 level."
    }

    tags$div(
        class = "correlation-card",
        tags$div(class = "kpi-label", "Spearman rank correlation"),
        tags$div(class = "correlation-value", sprintf("rho = %.3f", result$rho)),
        tags$p(paste0("A ", result$strength, " ", result$direction, " association.")),
        tags$p(paste0("N = ", result$n, " regions; ", p_text, ".")),
        tags$p(significance),
        if (length(unmatched_regions) > 0) {
            tags$p(paste0("Regions not matched between the literacy and media files: ", paste(unmatched_regions, collapse = ", "), "."))
        },
        tags$small("Correlation does not imply causation. Interpret this as a region-level association.")
    )
})

# Spearman rho for every media indicator and literacy outcome.
output$correlation_heatmap <- renderPlotly({
    z <- matrix(NA_real_, nrow = length(media_cols), ncol = length(literacy_cols))
    for (i in seq_along(media_cols)) {
        for (j in seq_along(literacy_cols)) {
            hit <- correlation_grid$media == media_cols[i] & correlation_grid$literacy == literacy_cols[j]
            z[i, j] <- correlation_grid$rho[hit][1]
        }
    }
    y_labels <- vapply(media_cols, label_for, character(1), USE.NAMES = FALSE)
    x_labels <- vapply(literacy_cols, label_for, character(1), USE.NAMES = FALSE)

    plotly::plot_ly(
        x = x_labels, y = y_labels, z = z, type = "heatmap",
        zmin = -1, zmax = 1,
        colorscale = list(c(0, "#D96C5F"), c(0.5, "#FFFFFF"), c(1, "#277DA1")),
        texttemplate = "%{z:.2f}",
        hovertemplate = "%{y}<br>%{x}<br>rho = %{z:.3f}<extra></extra>",
        colorbar = list(title = "rho")
    ) |>
        plotly::layout(
            xaxis = list(title = ""),
            yaxis = list(title = "", autorange = "reversed"),
            margin = list(l = 10)
        )
})

output$correlation_table <- renderTable(
    {
        out <- data.frame(
            Table = vapply(media_cols, group_for, character(1), USE.NAMES = FALSE),
            Indicator = vapply(media_cols, label_for, character(1), USE.NAMES = FALSE),
            stringsAsFactors = FALSE
        )
        for (l in literacy_cols) {
            sub <- correlation_grid[correlation_grid$literacy == l, , drop = FALSE]
            idx <- match(media_cols, sub$media)
            lab <- label_for(l)
            out[[paste0(lab, ": rho")]] <- ifelse(is.na(sub$rho[idx]), "NA", sprintf("%.3f", sub$rho[idx]))
            out[[paste0(lab, ": p")]] <- fmt_p(sub$p_value[idx])
            out[[paste0(lab, ": Holm p")]] <- fmt_p(sub$p_holm[idx])
        }
        out
    },
    striped = TRUE,
    spacing = "s",
    align = "l"
)

# Literacy Table 2: population composition.
output$literacy_distribution_chart <- renderPlotly({
    d <- filter_profile(literacy_levels)
    validate(need(nrow(d) > 0, "Add Literacy Table 2 records to data/literacy_levels.csv to display this chart."))

    level_cols <- c("illiterate_population", "low_literate_population", "basic_literate_population")
    validate(need(all(level_cols %in% names(d)), "Literacy Table 2 is missing one or more population columns."))

    plot_data <- d |>
        dplyr::group_by(age_group) |>
        dplyr::summarise(
            illiterate_population = sum(illiterate_population, na.rm = TRUE),
            low_literate_population = sum(low_literate_population, na.rm = TRUE),
            basic_literate_population = sum(basic_literate_population, na.rm = TRUE),
            .groups = "drop"
        ) |>
        tidyr::pivot_longer(
            cols = dplyr::all_of(level_cols),
            names_to = "literacy_level",
            values_to = "population"
        )
    age_order <- c(
        "5-9", "10-14", "15-19", "20-24",
        "25-29", "30-39", "40-49", "50-59",
        "60+"
    )

    plot_data$age_group <- factor(
        plot_data$age_group,
        levels = age_order
    )
    plot_data$literacy_level <- factor(
        plot_data$literacy_level,
        levels = level_cols,
        labels = c("Illiterate", "Low-literate", "Basic-literate")
    )

    p <- ggplot2::ggplot(plot_data, ggplot2::aes(
        x = age_group, y = population, fill = literacy_level,
        text = paste0(age_group, "<br>", literacy_level, ": ", scales::comma(population))
    )) +
        ggplot2::geom_col(position = "fill") +
        ggplot2::scale_y_continuous(labels = scales::label_percent()) +
        ggplot2::scale_fill_manual(values = c("Illiterate" = "#D96C5F", "Low-literate" = "#E9B44C", "Basic-literate" = "#43AA8B")) +
        ggplot2::labs(x = "Age group", y = "Share of population", fill = NULL) +
        ggplot2::theme_minimal(base_size = 12) +
        ggplot2::theme(legend.position = "top", panel.grid.minor = ggplot2::element_blank())
    plotly::ggplotly(p, tooltip = "text")
})

# Media Table 3: frequency distribution by platform.
output$media_frequency_chart <- renderPlotly({
    d <- media_frequency
    validate(need(nrow(d) > 0, "Add Media Table 3 records to data/media_platform_frequency.csv to display this chart."))
    p <- ggplot2::ggplot(d, ggplot2::aes(
        x = platform, y = exposure_rate, fill = frequency,
        text = paste0(platform, "<br>", frequency, ": ", sprintf("%.1f%%", exposure_rate))
    )) +
        ggplot2::geom_col(position = "fill") +
        ggplot2::scale_y_continuous(labels = scales::label_percent()) +
        ggplot2::labs(x = NULL, y = "Share within platform", fill = "Frequency") +
        ggplot2::theme_minimal(base_size = 12) +
        ggplot2::theme(legend.position = "top", axis.text.x = ggplot2::element_text(angle = 25, hjust = 1))
    plotly::ggplotly(p, tooltip = "text")
})

# Auto-generated summary to help the group interpret its selected results.
output$findings_and_recommendations <- renderUI({
    d <- filtered_regions()
    basic_avg <- mean(d$basic_literacy_rate, na.rm = TRUE)
    functional_avg <- mean(d$functional_literacy_rate, na.rm = TRUE)
    gap <- mean(d$basic_literacy_rate - d$functional_literacy_rate, na.rm = TRUE)
    result <- correlation_result()

    correlation_text <- if (isTRUE(result$ok)) {
        paste0(
            "Across all ", result$n, " matched regions, a ", result$strength, " ", result$direction,
            " Spearman association (rho = ", sprintf("%.3f", result$rho), ", p = ", fmt_p(result$p_value),
            ", Holm-adjusted p = ", fmt_p(result$p_holm), ") was observed between ", result$x_label,
            " and ", result$y_label, ". This is an association, not evidence of causation."
        )
    } else {
        result$message
    }

    tags$div(
        class = "findings-wrap",
        tags$h4("Descriptive findings for the selected regions"),
        tags$p(paste0("Average basic literacy: ", format_rate(basic_avg), ". Average functional literacy: ", format_rate(functional_avg), ". Average gap: ", if (is.finite(gap)) paste0(sprintf("%.1f", gap), " percentage points.") else "not available.")),
        tags$p(correlation_text),
        tags$h4("Recommendations to consider"),
        tags$ul(
            tags$li("Develop functional literacy programs that strengthen reading comprehension, critical thinking, and the practical application of information, particularly in regions with a large gap between basic and functional literacy."),
            tags$li("Expand access to books, libraries, newspapers, and digital reading materials, especially in regions with lower reading-oriented media exposure and literacy outcomes."),
            tags$li("Promote the educational use of digital media by encouraging online research, reading, and information gathering alongside responsible and productive internet use."),
            tags$li("Regularly monitor regional literacy and media exposure indicators to identify areas needing educational support and guide future research and interventions.")
        )
    )
})
