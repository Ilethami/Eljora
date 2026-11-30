# Data folder: required CSV formats

The dashboard is configured to run first with **simulated demonstration data**. The sample numbers are fictional and must not be presented as PSA findings.

## Switch to your actual data

1. Prepare the CSV files listed below using the exact column names.
2. Put them in this `data` folder.
3. Use numeric percentages on a 0–100 scale. For example, enter `93.4`, not `0.934` or `93.4%`.
4. Use numeric population counts (no commas or text such as `persons`).
5. Make the region names identical in `regional_literacy.csv` and `regional_media.csv` so the files can be joined. Check spelling and regional naming carefully.
6. Open `index.qmd` and change `use_sample_data <- TRUE` to `use_sample_data <- FALSE`.
7. Run the dashboard and check the results against your original PSA tables before publishing.

## CSV templates and columns

### `regional_literacy.csv` — Literacy Table 4

One row per region for the ages 10–64 comparison.

```csv
region,basic_literacy_rate,functional_literacy_rate
NCR,93.4,78.2
```

The row above is only an example of formatting. Replace it with your actual data.

### `regional_media.csv` — Media Tables 2a–2c

One row per region. Put the corresponding exposure rate in each column.

```csv
region,reading_exposure_rate,audiovisual_exposure_rate,internet_exposure_rate
NCR,61.2,88.5,76.4
```

The row above is only an example of formatting. Replace it with your actual data.

### `basic_literacy_profile.csv` — Literacy Table 1

One row per region, sex, and age group.

```csv
region,sex,age_group,basic_literacy_rate
NCR,Female,15-24,99.1
```

### `literacy_levels.csv` — Literacy Table 2

One row per region, sex, and age group. These are population counts, not rates.

```csv
region,sex,age_group,illiterate_population,low_literate_population,basic_literate_population
NCR,Female,15-24,1200,3500,850000
```

### `functional_literacy_profile.csv` — Literacy Table 3

One row per region, sex, and age group (ages 10–64).

```csv
region,sex,age_group,functional_literacy_rate
NCR,Female,15-24,88.2
```

### `media_national_trend.csv` — Media Table 1

One row per year and media category. Ensure the 2019 and 2024 categories are comparable before interpreting change.

```csv
year,media_type,exposure_rate
2019,Reading materials,52.0
2024,Reading materials,58.0
```

### `media_platform_frequency.csv` — Media Table 3

One row per platform and frequency category. The percentages for each platform should follow the definition and denominator used in the source table.

```csv
platform,frequency,exposure_rate
Television,Daily,75.0
Television,Weekly,15.0
```

## Important data-cleaning notes

- These are **normalized input formats** designed for this dashboard. Your original PSA tables may have a different layout. Reshape them in Excel or R before saving them as CSV.
- Use the correct denominator and age range for every rate. Do not combine rates for different populations as though they were directly comparable.
- Table 4 is the main source for regional basic and functional literacy rates for ages 10–64. The regional media file should use the matching age range and region definitions when available.
- If you do not have a particular supporting table, leave its CSV with only the header row. The related chart will show a message asking for data.
- The dashboard joins the two regional summary files by the `region` field. It does not automatically reconcile alternate names such as `NIR` and `Negros Island Region`.
- Keep a separate copy of the original downloaded PSA tables. Cite the exact source, table number, page, URL, and access date in the About section of the dashboard.
