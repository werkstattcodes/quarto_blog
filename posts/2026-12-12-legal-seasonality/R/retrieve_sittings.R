# Run from the post directory after retrieve_data.R.
suppressPackageStartupMessages({
  library(tidyverse)
  library(httr2)
})
snapshot <- readRDS("data/raw/parliament.rds")
requests_needed <- snapshot$meetings |>
  filter(!is.na(date), date >= as.Date("2004-01-01"), !is.na(meeting_number)) |>
  distinct(meeting_url) |>
  pull(meeting_url)
keys <- str_replace(str_extract(requests_needed, "[IVXLCDM]+/NRSITZ/[0-9]+$"), "/NRSITZ/", "-")
stopifnot(!anyNA(keys), !anyDuplicated(keys))
cache <- "data/raw/sitting-cache"
dir.create(cache, recursive = TRUE, showWarnings = FALSE)
paths <- set_names(file.path(cache, paste0(keys, ".rds")), requests_needed)

parse_sitting <- function(response, url) {
  # This is the official detail JSON returned for the URL used by
  # ParlAT::get_plenary_meeting_details(), fetched once per sitting.
  x <- resp_body_json(response, simplifyVector = TRUE)$content
  stopifnot(identical(first(x$ityp), "NRSITZ"))
  info <- as_tibble(x$info)
  if (all(c("starttime", "endtime", "state") %in% names(info))) {
    info <- info |>
      filter(!is.na(state)) |>
      select(starttime, endtime, state) |>
      distinct()
  }
  bounds <- tibble(meeting_url = url, start = first(info$starttime %||% character()),
                   end = first(info$endtime %||% character()), state = first(info$state %||% character()))
  stopifnot(nrow(info) <= 1L)

  debates <- x$past_debates
  # The endpoint wraps the debate table in a list in the observed series.
  if (!is.data.frame(debates)) {
    debates <- first(keep(debates %||% list(), is.data.frame))
  }
  speeches <- tibble(debate_id = integer(), speech_nr = integer(),
                     status = character(), speech_type = character(), duration = character())
  if (is.data.frame(debates) && nrow(debates)) {
    speeches <- map2(debates$speeches, debates$id, function(rows, id) {
      if (!is.matrix(rows) || !nrow(rows)) return(NULL)
      stopifnot(ncol(rows) >= 8L)
      tibble(debate_id = as.integer(id), speech_nr = as.integer(rows[, 1]),
             status = rows[, 2], speech_type = rows[, 6], duration = rows[, 8])
    }) |> list_rbind(ptype = speeches)
  }
  bounds$has_debate_log <- is.data.frame(debates) && nrow(debates) > 0
  list(bounds = bounds, speeches = mutate(speeches, meeting_url = url))
}

pending <- paths[!file.exists(paths)]
batches <- split(pending, ceiling(seq_along(pending) / 50L))
iwalk(batches, function(batch_paths, batch) {
  message("Sitting details, batch ", batch, "/", length(batches))
  urls <- names(batch_paths)
  requests <- map(urls, ~ request(.x) |>
                    req_url_query(json = "TRUE") |>
                    req_user_agent("Legal Seasonality (werk.statt.codes)") |>
                    req_timeout(45) |>
                    req_retry(max_tries = 3))
  responses <- req_perform_parallel(requests, on_error = "continue",
                                    max_active = 6, progress = FALSE)
  walk(which(map_lgl(responses, ~ inherits(.x, "httr2_response"))), function(i) {
    record <- parse_sitting(responses[[i]], urls[i])
    temporary <- tempfile(tmpdir = cache)
    saveRDS(record, temporary)
    stopifnot(file.rename(temporary, batch_paths[i]))
  })
})
missing <- paths[!file.exists(paths)]
if (length(missing)) {
  stop(length(missing), " sitting records missing. Retry to resume. First: ",
       names(missing)[1], call. = FALSE)
}
records <- map(unname(paths), readRDS)
activity <- list(
  snapshot_retrieved_at = snapshot$retrieved_at,
  retrieved_at = Sys.time(),
  bounds = map(records, "bounds") |> list_rbind(),
  speeches = map(records, "speeches") |> list_rbind()
)
temporary <- tempfile(tmpdir = "data/raw")
saveRDS(activity, temporary, compress = "xz")
stopifnot(file.rename(temporary, "data/raw/sitting-details.rds"))
