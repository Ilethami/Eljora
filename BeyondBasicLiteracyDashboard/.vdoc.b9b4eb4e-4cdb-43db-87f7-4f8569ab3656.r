includeCSS("styles.css")

selectizeInput(
    inputId = "regions",
    label = "Regions included",
    choices = region_choices,
    selected = region_choices,
    multiple = TRUE,
    options = list(placeholder = "Choose one or more regions")
)

selectInput(
    inputId = "sex_filter",
    label = "Sex (detailed literacy tables)",
    choices = c("All" = "All", "Female" = "Female", "Male" = "Male"),
    selected = "All",
    selectize = FALSE
)

selectInput(
    inputId = "age_filter",
    label = "Age group (detailed literacy tables)",
    choices = c("All" = "All", stats::setNames(age_choices, age_choices)),
    selected = "All",
    selectize = FALSE
)

hr()

p("The region selection affects the regional charts and KPIs. The correlation analysis always uses all matched regions. Sex and age filters apply to the detailed literacy profiles.", class = "sidebar-help")
