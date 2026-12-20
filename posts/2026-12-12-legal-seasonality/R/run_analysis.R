# Run from the post directory. Uses the fixed snapshot without internet access.
suppressPackageStartupMessages(library(tidyverse))
source("R/clean_data.R")
source("R/analyse.R")
source("R/plots.R")
source("R/sitting_analysis.R")

snapshot <- readRDS("data/raw/parliament.rds")
# In GP XXII–XXVIII the new term always began in the election year.
election_years <- unique(lubridate::year(snapshot$period_dates$date_start))
stopifnot(!anyNA(election_years))
evidence <- readRDS("data/raw/vote-evidence.rds")
stopifnot(identical(attr(evidence, "snapshot_retrieved_at"), snapshot$retrieved_at))
tables <- build_tables(snapshot, evidence)
results <- analyse_seasonality(tables, snapshot)
government_bills <- readRDS("data/raw/government-bills.rds")
stopifnot(identical(attr(government_bills, "snapshot_retrieved_at"), snapshot$retrieved_at))
# Use the full calendar so months without submissions also contribute a zero.
bill_months <- results$monthly |>
  filter(full_year | year == 2026) |>
  select(year, month, rush_period, election_year, decisions) |>
  left_join(count(government_bills, year = year(date), month = month(date), name = "submitted"),
            by = c("year", "month"), relationship = "one-to-one") |>
  mutate(submitted = coalesce(submitted, 0L))
sitting_details <- readRDS("data/raw/sitting-details.rds")
stopifnot(identical(sitting_details$snapshot_retrieved_at, snapshot$retrieved_at))
sittings <- build_sitting_analysis(tables$meetings, tables$day_activity, sitting_details,
                                   results$first_year, results$last_year)

# Apply the same rules to 2026 while keeping it outside the historical summaries.
current_records <- build_sitting_records(tables$meetings, tables$day_activity,
                                         sitting_details, 2026L, 2026L)
current_months <- summarise_sitting_calendar(
  filter(current_records$floor_days, has_hours, date <= snapshot$as_of),
  current_records$by_sitting,
  filter(current_records$speeches, !is.na(duration_seconds)),
  c("year", "month")
)
sitting_plot_data <- bind_rows(filter(sittings$year_month, year < 2026), current_months) |>
  arrange(month, year)

# Published benchmarks cover only the federal-law subset.
federal_laws <- filter(results$legislation, decision_kind == "Federal legislation")
benchmark <- tribble(
  ~unit, ~id, ~published, ~source,
  "Legislative period", 22, 524L, "https://www.parlament.gv.at/dokument/archiv/01ParlTransparent07-06.pdf#page=14",
  "Legislative period", 24, 647L, "https://www.parlament.gv.at/aktuelles/pk/jahr_2013/pk0773",
  "Legislative period", 26, 207L, "https://www.parlament.gv.at/aktuelles/pk/jahr_2019/pk0957",
  "Legislative period", 27, 933L, "https://www.parlament.gv.at/aktuelles/pk/jahr_2024/pk1110",
  "Calendar year", 2003, 110L, "https://www.parlament.gv.at/dokument/archiv/01ParlTransparent07-06.pdf#page=14",
  "Calendar year", 2024, 140L, "https://www.parlament.gv.at/recherchieren/statistiken/parlament-in-zahlen/2024",
  "Calendar year", 2025, 108L, "https://www.parlament.gv.at/recherchieren/statistiken/parlament-in-zahlen/2025"
) |>
  left_join(
    bind_rows(
      count(federal_laws, id = legis_period, name = "reconstructed") |>
        mutate(unit = "Legislative period"),
      count(filter(federal_laws, year >= 2003, year <= results$last_year),
            id = year, name = "reconstructed") |>
        mutate(unit = "Calendar year")
    ),
    by = c("unit", "id"), relationship = "one-to-one"
  ) |>
  mutate(difference = reconstructed - published)

# Sourcing this file from Quarto only prepares the analysis objects.
if (sys.nframe() == 0L) {
  output <- "data/derived"
  dir.create(output, recursive = TRUE, showWarnings = FALSE)
  exports <- c(
    tables[c("meetings", "meeting_activity")],
    results[map_lgl(results, is.data.frame)],
    list(
      bill_months = bill_months,
      floor_days = sittings$floor_days,
      sitting_duration = sittings$floor_sittings,
      sitting_coverage = sittings$coverage,
      clock_coverage_by_month = sittings$clock_coverage_by_month,
      sitting_comparison = sittings$comparison,
      sitting_high_coverage = sittings$high_coverage,
      sitting_monthly = sittings$monthly,
      sitting_year_month = sitting_plot_data,
      sitting_speeches = sittings$by_sitting,
      speeches = sittings$contributions
    ),
    list(benchmark = benchmark, decision_audit = select(tables$decisions, item_id, title, item_url, decision_kind,
                                 date_list, date_stage, date_heading, vote_date, date_adopted, date_source,
                                 item_description, n_meetings))
  )
  iwalk(exports, ~ write_csv(.x, file.path(output, str_c(.y, ".csv"))))
  print(results$sensitivity, width = Inf)
}
