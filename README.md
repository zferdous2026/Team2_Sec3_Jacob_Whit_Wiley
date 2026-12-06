# Mining Metrics

### Team2_Sec3_Jacob_Whit_Wiley

Mining Metrics is a Shiny app that examines the relationship between coal mining and the economic conditions of U.S. counties. Each county is placed in one of three groups: counties with an active coal mine in 2024, counties with coal resources but no active mine, and counties with no recorded coal. The app compares these groups on unemployment, per-capita income, median household income, GDP per person, and mining's share of GDP.

**Research question:** Are counties with coal mines economically worse off than other counties?

## Contributors

-   **Joseph Elaal** – App Lead
-   **Whit Fletcher** – Data Lead
-   **Wiley Rothrock** – App Lead

## Structure

-   **app.R:** the Shiny app
-   **data:** the raw data from each source
-   **scripts:** the R scripts for cleaning the data (`cleaning.R`), making the analysis graphs (`analysis.R`), and making individual graphs and the map
-   **app_data:** the cleaned datasets used by the app
-   **analysis:** the saved graphs and county map
-   **www:** the team headshots shown in the app

## How to Run

1.  Open `Team2_Sec3_Jacob_Whit_Wiley.Rproj` in RStudio so the project folder is the working directory.
2.  Install the packages: `install.packages(c("shiny", "dplyr", "ggplot2", "leaflet", "sf", "tigris", "htmlwidgets"))`
3.  Run `scripts/cleaning.R` to rebuild the datasets in `app_data/` (already included, so this step is optional).
4.  Run `scripts/analysis.R` to recreate the graphs in `analysis/`.
5.  Open `app.R` and click **Run App**. The first launch downloads county boundaries from the Census Bureau.

## Data Description

The raw files in `data/` come from five public sources and are joined by each county's 5-digit FIPS code:

| File in `data/` | Source | What it provides | Years used |
|------------------|------------------|------------------|------------------|
| `CAINC1__ALL_AREAS_1969_2024.csv` | U.S. Bureau of Economic Analysis | Personal income, population, per-capita income | 2001–2023 |
| `GDP.csv` | U.S. Bureau of Economic Analysis (CAGDP2) | GDP by county and industry, including mining | 2001–2023 |
| `Unemployment2023.csv` | USDA Economic Research Service | Unemployment rate, median household income, rural-urban codes | 2001–2023 (income: 2022) |
| `eia_coal_2024.csv` | U.S. Energy Information Administration, Annual Coal Report, Table 2 | Active coal mines and coal production by county | 2024 |
| `USCoal.csv` | U.S. Geological Survey | Coal resource estimates by county | Assessed 1928–1978 |

## Metadata

| File in `app_data/` | Description | Rows × columns |
|------------------------|------------------------|------------------------|
| `panel_2023.csv` | One row per county, 2023 | 3,233 × 16 |
| `panel.csv` | One row per county per year, 2001–2023 | 74,359 × 16 |
| `counties.csv` | One row per county, with extra coal and rural-urban details | 3,233 × 22 |
| `panel.rds`, `counties.rds` | R versions of the panel (all columns) and county tables | — |

## Column Descriptions

`panel.csv` and `panel_2023.csv`:

| Column | Description | Units |
|------------------------|------------------------|------------------------|
| `fips` | 5-digit county FIPS code | Text |
| `state` | State abbreviation | Text |
| `county_name` | County name | Text |
| `year` | Year of the economic data | Year |
| `coal_status` | Active coal mine / Coal, no active mine / No coal | Category |
| `has_coal` | County has USGS coal resources | TRUE/FALSE |
| `has_coal_mine` | County had an active coal mine in 2024 | TRUE/FALSE |
| `coal_mines_2024` | Number of active coal mines, 2024 | Count |
| `coal_production_2024` | Coal produced, 2024 | Thousand short tons |
| `coal_tonnage_total` | Total USGS coal resource estimate | Tonnage as reported by USGS |
| `population` | County population | People |
| `unemployment_rate` | Unemployment rate | Percent |
| `per_capita_income` | Personal income per person | Dollars |
| `median_household_income_2022` | Median household income (2022 only) | Dollars |
| `gdp_per_capita` | GDP divided by population | Dollars |
| `mining_share_gdp` | Mining GDP ÷ total GDP | Proportion (0–1) |

## Use of AI/LLM Tools

We used Claude (Anthropic) at three stages of the project:

-   **Cleaning the data:** Claude helped write `scripts/cleaning.R`, which matches the five datasets by county FIPS code, removes state and national totals, handles suppressed and missing values, and matches the USGS coal counties to FIPS codes by name.
-   **Making graphs for analysis:** Claude helped write `scripts/analysis.R` and the standalone graph scripts.
-   **Building the app:** Claude helped write `app.R`, including the interactive map, county search and comparison tools, data table, and page design.

**How we checked it:** We read through the code to make sure we understood each step, ran every script ourselves to confirm it worked without errors, spot-checked values for individual counties against the original source files, made sure each graph matched the numbers in the data, and tested every tab and interactive feature in the app.
