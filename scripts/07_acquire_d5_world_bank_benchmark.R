# D5: World Bank WDI / ILOSTAT national youth-unemployment benchmark.
# This external series is a comparison dataset, not a record-level D1 join.
suppressPackageStartupMessages({
  library(jsonlite)
  library(dplyr)
})

dir.create("data/raw/d5_world_bank", recursive = TRUE, showWarnings = FALSE)
indicators <- c(
  youth_unemployment_total = "SL.UEM.1524.ZS",
  youth_unemployment_female = "SL.UEM.1524.FE.ZS",
  youth_unemployment_male = "SL.UEM.1524.MA.ZS"
)

pull_indicator <- function(indicator, measure) {
  url <- paste0("https://api.worldbank.org/v2/country/PHL/indicator/", indicator,
                "?format=json&per_page=100")
  raw <- fromJSON(url, simplifyDataFrame = TRUE)
  data.frame(
    year = as.integer(raw[[2]]$date),
    measure = measure,
    indicator_code = indicator,
    value_pct = raw[[2]]$value,
    source = "World Bank WDI / ILOSTAT",
    stringsAsFactors = FALSE
  )
}

d5 <- bind_rows(Map(pull_indicator, unname(indicators), names(indicators))) |>
  filter(!is.na(value_pct)) |>
  arrange(measure, year)

write.csv(d5, "data/raw/d5_world_bank/world_bank_ilostat_youth_unemployment_philippines.csv", row.names = FALSE)
write.csv(d5, "data/processed/d5_world_bank_youth_unemployment_benchmark.csv", row.names = FALSE)

cat("D5 World Bank benchmark prepared:", nrow(d5), "observations across", length(unique(d5$measure)), "series.\n")
