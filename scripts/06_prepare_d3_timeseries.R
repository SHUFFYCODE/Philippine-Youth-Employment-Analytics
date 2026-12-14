# D3: PSA national quarterly unemployment count, 2005-2025.
suppressPackageStartupMessages(library(dplyr))

raw_file <- "data/raw/d3_timeseries/psa_quarterly_unemployed_persons_philippines.csv"
d3 <- read.csv(raw_file, check.names = FALSE, na.strings = ".") |>
  rename(year = Year, month = Month, unemployed_thousands = `PHILIPPINES Total`) |>
  filter(month %in% c("January", "April", "July", "October")) |>
  mutate(
    quarter = match(month, c("January", "April", "July", "October")),
    date = as.Date(sprintf("%d-%02d-01", year, c(1, 4, 7, 10)[quarter]))
  ) |>
  arrange(date)

stopifnot(nrow(d3) >= 24, sum(!is.na(d3$unemployed_thousands)) >= 24)
write.csv(d3, "data/processed/d3_quarterly_unemployed_persons.csv", row.names = FALSE, na = "")

inventory <- data.frame(
  dataset = "D3",
  measure = "Unemployed persons, Philippines",
  frequency = "Quarterly (January, April, July, October)",
  observations = nrow(d3),
  non_missing_observations = sum(!is.na(d3$unemployed_thousands), na.rm = TRUE),
  unit = "Thousands of persons",
  source = "PSA OpenSTAT table 0271B3FREG4"
)
write.csv(inventory, "results/tables/d3_timeseries_inventory.csv", row.names = FALSE)
cat("D3 prepared:", nrow(d3), "quarterly observations.\n")
