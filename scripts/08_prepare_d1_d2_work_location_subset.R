# Formal D1-D2 analysis subset.
# Scope: youth with a recorded province of work and a valid province-level D2
# poverty match. This is work-location context, never residence or individual poverty.
suppressPackageStartupMessages(library(dplyr))

d <- read.csv("data/processed/analysis_data.csv", check.names = FALSE)
stopifnot(all(c("work_province", "poverty_threshold_2023_php",
                "poverty_incidence_2023_pct", "PUFNEWEMPSTAT") %in% names(d)))

d1_d2_work_location <- d |>
  filter(!is.na(work_province),
         !is.na(poverty_threshold_2023_php),
         !is.na(poverty_incidence_2023_pct)) |>
  mutate(
    employed = as.integer(PUFNEWEMPSTAT == 1),
    unemployed = as.integer(PUFNEWEMPSTAT == 2),
    in_labor_force = as.integer(PUFNEWEMPSTAT %in% c(1, 2)),
    d2_context_scope = "Province of work; not residence or individual poverty"
  )

coverage <- data.frame(
  population = c("All D1 youth aged 15-24", "D1-D2 work-location subset", "Employed youth in D1-D2 subset"),
  records = c(nrow(d), nrow(d1_d2_work_location), sum(d1_d2_work_location$employed == 1)),
  note = c(
    "Main descriptive and logistic D1 analyses retain this full population.",
    "Use only for D2-linked supplementary analyses.",
    "Eligible population for a work-hours regression if hours are validated."
  )
)

write.csv(d1_d2_work_location,
          "data/processed/d1_d2_work_location_analysis_subset.csv",
          row.names = FALSE, na = "")
write.csv(coverage, "results/tables/d1_d2_work_location_coverage.csv", row.names = FALSE)
cat("Formal D1-D2 work-location subset prepared:", nrow(d1_d2_work_location), "records.\n")
