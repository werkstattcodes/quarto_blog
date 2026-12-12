# Run from the post directory. Uses the fixed snapshot without internet access.
suppressPackageStartupMessages(library(tidyverse))
source("R/clean_data.R")
source("R/analyse.R")
source("R/plots.R")

snapshot <- readRDS("data/raw/parliament.rds")
evidence <- readRDS("data/raw/vote-evidence.rds")
stopifnot(identical(attr(evidence, "snapshot_retrieved_at"), snapshot$retrieved_at))
tables <- build_tables(snapshot, evidence)
results <- analyse_seasonality(tables, snapshot)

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
      count(results$legislation, id = legis_period, name = "reconstructed") |>
        mutate(unit = "Legislative period"),
      count(filter(results$legislation, year >= 2003, year <= results$last_year),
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
    list(benchmark = benchmark, decision_audit = select(tables$decisions, item_id, title, item_url, decision_kind,
                                 date_list, date_stage, date_heading, vote_date, date_adopted, date_source,
                                 item_description, n_meetings))
  )
  iwalk(exports, ~ write_csv(.x, file.path(output, str_c(.y, ".csv"))))
  print(results$sensitivity, width = Inf)
}
