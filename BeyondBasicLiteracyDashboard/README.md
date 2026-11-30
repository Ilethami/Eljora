# Beyond Basic Literacy — Quarto + R Dashboard Template

A three-page Quarto Dashboard for exploring media exposure and literacy across Philippine regions.

## Dashboard pages

1. **Home** — regional-average KPI cards, basic vs. functional literacy, and regional media exposure.
2. **Regional Analysis** — region comparisons, an interactive media-versus-literacy scatter plot, Spearman correlation, and the Literacy Table 2 distribution.
3. **About** — project context, literacy profiles by age/sex, national media exposure trends, media-use frequency, findings, recommendations, and source/methodology notes.

The dashboard uses Quarto's Shiny integration. The filters and outputs update reactively, and Plotly charts provide hover details.

## 1. Install the tools

Install:

- R (a recent version, preferably R 4.4 or newer)
- Quarto
- R packages listed below

In the R console, run:

```r
install.packages(c(
  "shiny",
  "ggplot2",
  "dplyr",
  "tidyr",
  "plotly",
  "scales",
  "htmltools"
))
```

## 2. Open the project

Open the `BeyondBasicLiteracyDashboard` folder in RStudio or Positron. Make sure the working directory is the project folder (the folder containing `_quarto.yml`).

## 3. Run the template

In the RStudio/Positron Terminal, run:

```bash
quarto serve index.qmd
```

This starts the Shiny-powered dashboard locally. Stop the local server with `Esc` in the terminal.

## 4. Load your actual PSA data

Read `data/README.md` before preparing the CSV files. The template expects seven normalized CSV files in the `data` folder. The two core files are:

- `regional_literacy.csv` — Table 4 regional basic and functional literacy rates.
- `regional_media.csv` — regional reading, audio/visual, and internet exposure rates from Tables 2a–2c.

The remaining files support the detailed profiles and national media analyses.

Once the CSVs are ready, open `index.qmd` and change:

```r
use_sample_data <- TRUE
```

to:

```r
use_sample_data <- FALSE
```

Then run `quarto serve index.qmd` again.

**Do not submit the dashboard while simulated demo data are active.** The dashboard displays a warning while sample data are being used.

## 5. Before publishing

- Confirm that all CSVs contain the correct age groups, denominators, region labels, units, and population counts.
- Check that the regional literacy and media tables refer to compatible populations, especially the ages 10–64 focus of the correlation analysis.
- Verify the chart values against the original PSA tables.
- Update the About section with exact PSA references and your group's actual findings.
- Review the correlation result, number of regions, p-value, and limitations. Do not describe correlation as causation.
- Test every filter and chart in a browser.

## 6. Deploy to Posit Connect Cloud

This is an **interactive Quarto document with Shiny**, not a static HTML-only dashboard. Connect Cloud supports interactive Quarto documents with Shiny. Because the document requires a live server, it is treated as an application under the platform's plan entitlements.

With Quarto 1.9 or newer, you can publish from the project folder using:

```bash
quarto publish index.qmd
```

Choose **Posit Connect Cloud** when prompted, then authorize your account in the browser. Quarto records the published content identifier in `_publish.yml`. Run the same command again when you need to update the deployment.

You can also publish through Posit Publisher in Positron/VS Code or the RStudio publishing workflow. Follow the current Connect Cloud instructions for your chosen method. Test the deployed URL in a browser and confirm the three pages, filters, and charts work. Check access settings if your instructor needs to open the link without signing in.

Quarto and Posit documentation:

- Dashboard pages and layout: <https://quarto.org/docs/dashboards/layout.html>
- Shiny for R dashboards: <https://quarto.org/docs/dashboards/interactivity/shiny-r.html>
- Publish Quarto with R to Connect Cloud: <https://docs.posit.co/connect-cloud/how-to/r/quarto-r.html>
- Connect Cloud support for interactive Quarto: <https://docs.posit.co/connect-cloud/user/content/quarto.html>

## Project files

```text
BeyondBasicLiteracyDashboard/
├── _quarto.yml
├── index.qmd
├── styles.css
├── README.md
├── R/
│   └── data_prep.R
└── data/
    ├── README.md
    ├── regional_literacy.csv
    ├── regional_media.csv
    ├── basic_literacy_profile.csv
    ├── literacy_levels.csv
    ├── functional_literacy_profile.csv
    ├── media_national_trend.csv
    └── media_platform_frequency.csv
```
