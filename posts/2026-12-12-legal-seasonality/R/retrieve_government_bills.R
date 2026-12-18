# Run from the post directory after retrieve_data.R.
suppressPackageStartupMessages({
  library(ParlAT)
  library(tidyverse)
})
snapshot <- readRDS("data/raw/parliament.rds")
periods <- as.integer(snapshot$period_dates$legis_period)
bills <- map(periods, function(period) {
  get_items(institution = "NR", legis_period = period, item = "RV", echo = FALSE) |>
    as_tibble() |>
    filter(type_doc == "RV", type_doc_long == "Regierungsvorlage: Bundes(verfassungs)gesetz") |>
    distinct(item_url, date, legis_period)
}) |> list_rbind()
stopifnot(!anyNA(bills$date), !anyNA(bills$item_url), !anyDuplicated(bills$item_url),
          all(as.character(as.roman(periods)) %in% bills$legis_period))
bills <- filter(bills, date <= snapshot$as_of)
attr(bills, "snapshot_retrieved_at") <- snapshot$retrieved_at
attr(bills, "retrieved_at") <- Sys.time()
temporary <- tempfile(tmpdir = "data/raw")
saveRDS(bills, temporary, compress = "xz")
stopifnot(file.rename(temporary, "data/raw/government-bills.rds"))
