# Philippine Youth Employment Analytics

## Project Overview

This project analyzes youth employment outcomes among Filipinos aged 15–24 using Philippine Statistics Authority (PSA) Labor Force Survey data and supporting socioeconomic and education indicators.

The study examines differences in employment outcomes according to age, sex, and educational attainment and explores how poverty context and education indicators relate to youth employment.

## Research Question

How can the Department of Labor and Employment (DOLE) better target youth-employment interventions by identifying differences in employment outcomes across age, sex, and educational attainment among Filipinos aged 15–24?

## Data Sources

- **PSA December 2025 Labor Force Survey:** Individual-level employment data for the youth population.
- **PSA 2023 Provincial Poverty Indicators:** Poverty context matched using province or municipality of work.
- **PSA OpenSTAT Tables 10.3a and 10.3b:** Junior High School and Senior High School net enrolment rates for school years 2018–2019 to 2022–2023.
- **PSA Quarterly Unemployed Persons Series:** National quarterly unemployment data used for forecasting.
- **PSA January 2026 Labor Force Survey:** Supporting comparison data.
- **World Bank WDI / ILOSTAT:** International youth unemployment benchmarks.

## Analysis and Methods

The project includes:

1. Data cleaning and preparation.
2. Descriptive statistical analysis.
3. Hypothesis testing.
4. Logistic regression analysis.
5. Linear regression analysis and diagnostic testing.
6. ANCOVA candidate models and slope-homogeneity testing.
7. Quarterly unemployment forecasting with 80% and 95% prediction intervals.
8. Junior High School and Senior High School enrolment analysis.

## Project Structure

```text
PC25_Milestone3/
├── data/
│   ├── raw/
│   └── processed/
├── results/
│   ├── figures/
│   └── tables/
├── scripts/
├── README.md
└── Youth_Employment_Analytics.Rmd
```

## Reproducibility

The analysis uses R and the following main packages:

- dplyr
- car
- forecast
- ggplot2
- Other supporting R packages used in the project scripts

The random seed used for the train/test split is `2027`.

Run the analysis scripts from the project root directory so that relative file paths work correctly.

## Important Limitations

- The analysis focuses on Filipinos aged 15–24 for the individual-level youth employment analysis.
- Poverty context is based on the province or municipality of work, not necessarily the respondent's residence or household poverty status.
- Education enrolment rates are contextual indicators and are not linked to individual Labor Force Survey respondents.
- The quarterly unemployed-persons forecast is national and should not be interpreted as youth-specific unless the source series explicitly measures youth unemployment.
- Survey-design specifications remain a limitation; conventional model results should not be presented as design-adjusted survey estimates.

## Outputs

The project generates:

- Processed datasets
- Statistical result tables
- Regression model outputs
- Diagnostic plots
- Quarterly forecast tables and figures
- Research report

## Author and Course

**Project:** Philippine Youth Employment Analytics  
**Course:** R Language / PC25  
**Institution:** [Insert institution name]  
**Date:** December 2026