# D2: PSA poverty indicators joined to D1 by province of work.
# This replaces the earlier education table as the formal D2 because it shares
# a location key with the LFS work-location field and contributes two variables.

suppressPackageStartupMessages({
  library(dplyr)
  library(httr)
  library(jsonlite)
})

dir.create("data/raw/d2_poverty", recursive = TRUE, showWarnings = FALSE)
dir.create("results/tables", recursive = TRUE, showWarnings = FALSE)

api_url <- "https://openstat.psa.gov.ph/PXWeb/api/v1/en/DB/1F/FY/0031F3DF020.px"
query <- list(
  query = list(
    list(code = "Geolocation", selection = list(filter = "all", values = "*")),
    list(code = "Parameters", selection = list(filter = "item", values = c("0", "1"))),
    list(code = "Year", selection = list(filter = "item", values = "2"))
  ),
  response = list(format = "csv")
)

raw_file <- "data/raw/d2_poverty/psa_poverty_2023_by_region_province.csv"
if (!file.exists(raw_file)) {
  response <- POST(api_url, body = query, encode = "json")
  stop_for_status(response)
  writeBin(content(response, "raw"), raw_file)
}

poverty_raw <- read.csv(raw_file, check.names = FALSE, stringsAsFactors = FALSE)
names(poverty_raw) <- c("geolocation", "poverty_threshold_2023_php", "poverty_incidence_2023_pct")

# Four dots identify province rows in the PSA OpenSTAT hierarchy.  NCR only
# publishes districts in this table and is therefore transparently unmatched.
poverty <- poverty_raw |>
  filter(substr(geolocation, 1, 4) == "....", substr(geolocation, 5, 5) != ".") |>
  mutate(
    province = substring(geolocation, 5),
    province = sub("\\s+(r[0-9],?\\s*)?[0-9a-z]+/.*$", "", province, perl = TRUE, ignore.case = TRUE),
    province = trimws(province),
    province_key = gsub("[^a-z]", "", tolower(province))
  ) |>
  transmute(
    poverty_province = province,
    province_key,
    poverty_threshold_2023_php,
    poverty_incidence_2023_pct
  )

# Decode the existing LFS work-location value set into a municipality-to-
# province crosswalk, retaining only labels with a province name.
dcf_file <- "data/raw/d1_lfs/PHL-PSA-LFS-2025-12-PUF/LFS_PUF_December_2025.dcf"
dcf_lines <- readLines(dcf_file, warn = FALSE)
value_lines <- dcf_lines[grepl("^Value=[0-9]+;[0-9]+\\s+", dcf_lines)]
location_lookup <- strcapture(
  "^Value=([0-9]+);[0-9]+\\s+(.+?) - ", value_lines,
  proto = data.frame(work_location_code = integer(), province = character())
) |>
  filter(!is.na(work_location_code), !is.na(province)) |>
  mutate(
    province_key = gsub("[^a-z]", "", tolower(province)),
    work_province = province
  ) |>
  select(work_location_code, work_province, province_key) |>
  distinct(work_location_code, .keep_all = TRUE)

d1 <- read.csv("data/processed/youth_clean.csv", check.names = FALSE)
analysis_data <- d1 |>
  left_join(location_lookup, by = c("PUFC11A_PROVMUN" = "work_location_code")) |>
  left_join(poverty, by = "province_key")

join_log <- data.frame(
  step = c("D1 youth records before location join", "After LFS location decode", "After D2 poverty join", "Complete D1-D2 analysis cases"),
  rows = c(nrow(d1), nrow(analysis_data), nrow(analysis_data), sum(!is.na(analysis_data$poverty_incidence_2023_pct))),
  detail = c(
    "Youth aged 15-24 in December 2025 LFS",
    paste(sum(!is.na(analysis_data$work_province)), "records decoded to a province of work"),
    paste(sum(!is.na(analysis_data$poverty_incidence_2023_pct)), "records matched to the PSA poverty table"),
    "Records with both D1 outcomes and D2 poverty predictors"
  )
)
unmatched <- analysis_data |>
  filter(!is.na(work_province), is.na(poverty_incidence_2023_pct)) |>
  count(work_province, sort = TRUE)

write.csv(poverty, "data/processed/d2_poverty_2023_province.csv", row.names = FALSE)
write.csv(analysis_data, "data/processed/analysis_data.csv", row.names = FALSE, na = "")
write.csv(join_log, "results/tables/d1_d2_join_log.csv", row.names = FALSE)
write.csv(unmatched, "results/tables/d1_d2_unmatched_provinces.csv", row.names = FALSE)

cat("D2 acquisition and D1-D2 join complete.\n",
    "D1 records:", nrow(d1), "\n",
    "Matched D1-D2 records:", sum(!is.na(analysis_data$poverty_incidence_2023_pct)), "\n",
    "Unmatched decoded provinces:", nrow(unmatched), "\n")
