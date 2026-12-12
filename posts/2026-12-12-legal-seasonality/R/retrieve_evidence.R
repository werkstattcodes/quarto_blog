# Second retrieval pass for the historical vote-date and classification audit.
# Run after retrieve_data.R, from the post directory.
suppressPackageStartupMessages({
  library(tidyverse)
  library(httr2)
})
source("R/clean_data.R")
snapshot <- readRDS("data/raw/parliament.rds")
initial <- build_tables(snapshot)$decisions
related <- initial |>
  # Even a populated description can be truncated or use unfamiliar legal wording.
  filter(legis_period <= 24L | decision_kind == "Other or unclassified BNR" | is.na(n_meetings) |
           (!is.na(date_heading) & !is.na(date_stage) & date_heading != date_stage)) |>
  transmute(item_id, ref_path = map(references, ~ unique(.x$url))) |>
  unnest_longer(ref_path) |>
  filter(str_detect(ref_path, "^/gegenstand/[IVXLCDM]+/[A-Z-]+/[0-9]+$")) |>
  distinct()
cache_dir <- "data/raw/reference-cache"
dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)

fetch_refs <- function(ref_paths) {
  paths <- set_names(
    file.path(cache_dir, str_c(str_replace_all(str_remove(ref_paths, "^/gegenstand/"), "/", "-"), ".rds")),
    ref_paths
  )
  pending <- paths[!file.exists(paths)]
  batches <- split(pending, ceiling(seq_along(pending) / 100))
  walk2(batches, seq_along(batches), function(paths, batch) {
    message("Vote-history audit, batch ", batch, "/", length(batches))
    ref_paths <- names(paths)
    requests <- map(ref_paths, ~ request(str_c("https://www.parlament.gv.at", .x)) |>
                      req_url_query(json = "TRUE") |>
                      req_user_agent("Legal Seasonality (werk.statt.codes)") |>
                      req_timeout(30) |>
                      req_retry(max_tries = 3))
    responses <- req_perform_parallel(requests, on_error = "continue",
                                      max_active = 6, progress = FALSE)
    walk(which(map_lgl(responses, ~ inherits(.x, "httr2_response"))), function(i) {
      content <- resp_body_json(responses[[i]], simplifyVector = TRUE)$content
      timeline <- list_rbind(c(list(content$stages), content$phase$stages)) |>
        as_tibble() |>
        select(any_of(c("text", "date")))
      doc <- list(
        description = content$description %||% NA_character_,
        doc_type = content$doktyp %||% NA_character_,
        primary = content$reference$url[str_detect(content$reference$text %||% character(),
                                                    "^Hauptgegenstand")],
        timeline = timeline
      )
      temporary <- tempfile(tmpdir = cache_dir)
      saveRDS(doc, temporary)
      stopifnot(file.rename(temporary, paths[i]))
    })
  })
  missing <- paths[!file.exists(paths)]
  if (length(missing)) {
    stop(length(missing), " reference records missing. Retry to resume. First: ",
         names(missing)[1], call. = FALSE)
  }
  map(paths, readRDS)
}

refs <- fetch_refs(unique(related$ref_path))
# When the linked report contains only committee stages, follow its primary item.
secondary <- related |>
  mutate(ref_path = map(ref_path, ~ refs[[.x]]$primary)) |>
  unnest_longer(ref_path) |>
  filter(str_detect(ref_path, "^/gegenstand/[IVXLCDM]+/[A-Z-]+/[0-9]+$")) |>
  distinct()
refs <- c(refs, fetch_refs(setdiff(unique(secondary$ref_path), names(refs))))

evidence <- bind_rows(mutate(related, primary_link = TRUE),
                      mutate(secondary, primary_link = FALSE)) |>
  distinct(item_id, ref_path, .keep_all = TRUE) |>
  mutate(
    linked_description = map_chr(ref_path, ~ refs[[.x]]$description),
    linked_doc_type = map_chr(ref_path, ~ refs[[.x]]$doc_type),
    evidence = map2(ref_path, item_id, function(path, item_id) {
      timeline <- refs[[path]]$timeline
      if (!all(c("text", "date") %in% names(timeline))) return(tibble())
      # A proposal may have several related dossiers. Require the exact decision
      # citation in this timeline and a unique successful third reading.
      decision_path <- str_c("/gegenstand/", item_id)
      if (!any(str_detect(timeline$text, fixed(str_c(decision_path, "\""))), na.rm = TRUE)) {
        return(tibble())
      }
      timeline |>
        filter(str_detect(text, regex("dritter Lesung.*?>angenommen<", ignore_case = TRUE)),
               !str_detect(text, regex("nicht angenommen", ignore_case = TRUE))) |>
        transmute(vote_date = dmy(date, quiet = TRUE),
                  vote_meeting = as.integer(str_match(
                    text, "(?:NRSITZ/|\\b)([0-9]+)(?:\"|\\. Sitzung des Nationalrates)"
                  )[, 2])) |>
        distinct()
    })
  ) |>
  unnest(evidence, keep_empty = TRUE)
attr(evidence, "snapshot_retrieved_at") <- snapshot$retrieved_at
temporary <- tempfile(tmpdir = "data/raw")
saveRDS(evidence, temporary, compress = "xz")
stopifnot(file.rename(temporary, "data/raw/vote-evidence.rds"))
