# Run from the post directory. Optional argument: concurrent detail requests.
suppressPackageStartupMessages({
  library(ParlAT)
  library(tidyverse)
  library(httr2)
})
as_of <- as.Date(Sys.getenv("LEGAL_AS_OF", "2026-12-12"))
workers <- as.integer(first(commandArgs(trailingOnly = TRUE), default = "4"))
stopifnot(!is.na(as_of), !is.na(workers), workers >= 1L, workers <= 6L)

raw_dir <- "data/raw"
cache_dir <- file.path(raw_dir, "detail-cache")
dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)

periods <- 22:28
items <- map(periods, function(period) {
  message("Decisions, GP ", period)
  get_items(institution = "NR", legis_period = period, item = "BNR",
            type_doc = "BNR", echo = FALSE) |>
    as_tibble() |>
    filter(type_doc == "BNR") |>
    distinct()
}) |> list_rbind()
meetings <- map(periods, function(period) {
  message("Sittings, GP ", period)
  get_plenary_meetings(institution = "NR", legis_period = period,
                      meeting_and_activities = "meetings") |>
    filter(is.na(date) | date <= as_of)
}) |> list_rbind()
period_dates <- as_tibble(get_legis_periods(legis_period = periods)) |>
  select(legis_period, date_start, date_end)
stopifnot(!anyDuplicated(items$item_url), !anyNA(items$item_url),
          all(periods %in% as.integer(as.roman(items$legis_period))),
          all(periods %in% as.integer(meetings$legis_period)))

# Fetch the same official detail JSON that get_item_details() reads. The
# bounded batch keeps connections reusable and caches each successful record.
keys <- str_replace(str_extract(items$item_url, "[IVXLCDM]+/BNR/[0-9]+$"), "/BNR/", "-")
stopifnot(!anyNA(keys))
paths <- set_names(file.path(cache_dir, paste0(keys, ".rds")), items$item_url)
pending <- paths[!file.exists(paths)]
batches <- split(pending, ceiling(seq_along(pending) / 100))
walk2(batches, seq_along(batches), function(paths, batch) {
  message("Decision details, batch ", batch, "/", length(batches))
  urls <- names(paths)
  requests <- map(urls, ~ request(.x) |>
                    req_url_query(json = "TRUE") |>
                    req_user_agent("Legal Seasonality (werk.statt.codes)") |>
                    req_timeout(30) |>
                    req_retry(max_tries = 3))
  responses <- req_perform_parallel(requests, on_error = "continue",
                                    max_active = workers, progress = FALSE)
  walk(which(map_lgl(responses, ~ inherits(.x, "httr2_response"))), function(i) {
    content <- resp_body_json(responses[[i]], simplifyVector = TRUE)$content
    stopifnot(identical(content$doktyp, "BNR"),
              identical(content$zitation, str_c(basename(urls[i]), "/BNR")))
    stages <- as_tibble(content$stages) |>
      rename(any_of(c(stage_name = "text", stage_date = "date"))) |>
      select(any_of(c("stage_name", "stage_date")))
    result <- tibble(
      item_url = urls[i], item_description = content$description %||% NA_character_,
      stages = list(stages), references = list(content$reference)
    )
    temporary <- tempfile(tmpdir = cache_dir)
    saveRDS(result, temporary)
    stopifnot(file.rename(temporary, paths[i]))
  })
})
missing <- paths[!file.exists(paths)]
if (length(missing)) {
  stop(length(missing), " detail records missing. Retry to resume. First: ",
       names(missing)[1], call. = FALSE)
}
details <- map(unname(paths), readRDS) |>
  list_rbind() |>
  select(item_url, item_description, stages, references)

snapshot <- list(
  as_of = as_of,
  retrieved_at = Sys.time(),
  parlat_version = as.character(packageVersion("ParlAT")),
  parlat_sha = packageDescription("ParlAT")$RemoteSha,
  items = select(items, legis_period, date, item_url, subject, topics, keywords),
  meetings = select(meetings, legis_period, date, meeting_number, meeting_title,
                    meeting_type, session_type, meeting_url),
  period_dates = period_dates, details = details
)
temporary <- tempfile(tmpdir = raw_dir)
saveRDS(snapshot, temporary, compress = "xz")
stopifnot(file.rename(temporary, file.path(raw_dir, "parliament.rds")))
