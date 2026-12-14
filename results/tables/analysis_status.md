# Current Analysis Status

## Completed and reproducible

- D1-D2 work-location join: `scripts/04_acquire_join_d2_poverty.R`
- D4 January 2026 validation preparation: `scripts/05_prepare_d4_validation.R`
- D3 quarterly time-series preparation: `scripts/06_prepare_d3_timeseries.R`
- D5 World Bank/ILOSTAT benchmark preparation: `scripts/07_acquire_d5_world_bank_benchmark.R`
- Formal D1-D2 subset preparation: `scripts/08_prepare_d1_d2_work_location_subset.R`
- EDA, three association tests, and logistic classification: `scripts/09_core_analytics.R`
- Restricted work-location linear model and D3 forecast: `scripts/10_linear_and_forecast.R`
- ANCOVA diagnostic: `scripts/11_ancova.R`

## Do not present as final without revision

The first ANCOVA candidate uses usual hours worked as the outcome, sex as the grouping factor, and age as the covariate. Its group-by-age interaction has p = 0.0064, so the homogeneity-of-slopes condition fails. Do not report the adjusted means as a final ANCOVA conclusion.

The logistic model's 0.50 threshold predicted no unemployed cases in the holdout set. Its sensitivity is therefore zero. Select and justify an alternative threshold before treating it as a decision tool.

The education enrolment series remains contextual; it is not an individual-level D2 predictor.
