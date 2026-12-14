# D4: January 2026 PSA LFS, matched to the D1 youth definition for validation.
suppressPackageStartupMessages(library(dplyr))

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
d4_raw <- read.csv("data/raw/d1_lfs/LFS PUF January 2026.CSV", check.names = FALSE)
stopifnot(all(c("PUFC05_AGE", "PUFNEWEMPSTAT", "PUFPWGTPRV") %in% names(d4_raw)))

d4_youth <- d4_raw |>
  mutate(
    employed = as.integer(PUFNEWEMPSTAT == 1),
    unemployed = as.integer(PUFNEWEMPSTAT == 2),
    in_labor_force = as.integer(PUFNEWEMPSTAT %in% c(1, 2))
  ) |>
  filter(PUFC05_AGE >= 15, PUFC05_AGE <= 24)

w_sum <- function(x) sum(x * d4_youth$PUFPWGTPRV, na.rm = TRUE)
population <- sum(d4_youth$PUFPWGTPRV, na.rm = TRUE)
labor_force <- w_sum(d4_youth$in_labor_force)
indicators <- data.frame(
  dataset = "D4: PSA January 2026 LFS",
  indicator = c("Youth population", "Youth labour-force participation rate", "Youth employment-to-population ratio", "Youth unemployment rate"),
  value = c(
    population,
    100 * labor_force / population,
    100 * w_sum(d4_youth$employed) / population,
    100 * w_sum(d4_youth$unemployed) / labor_force
  )
)

write.csv(d4_youth, "data/processed/d4_january_2026_youth_lfs.csv", row.names = FALSE, na = "")
write.csv(indicators, "results/tables/d4_validation_indicators.csv", row.names = FALSE)
cat("D4 validation dataset prepared. Youth records:", nrow(d4_youth), "\n")
