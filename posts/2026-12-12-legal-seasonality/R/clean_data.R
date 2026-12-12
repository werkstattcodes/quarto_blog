german_months <- c(
  "Jänner", "Februar", "März", "April", "Mai", "Juni", "Juli",
  "August", "September", "Oktober", "November", "Dezember"
)
month_pattern <- str_c(c(german_months, "Januar"), collapse = "|")
german_month <- function(x) match(str_replace(x, "Januar", "Jänner"), german_months)

calendar_fields <- function(data, date_column) {
  mutate(data,
         year = year({{ date_column }}), month = month({{ date_column }}),
         month_label = month.abb[month], quarter = quarter({{ date_column }}),
         iso_year = isoyear({{ date_column }}), week = isoweek({{ date_column }}),
         week_start = floor_date({{ date_column }}, "week", week_start = 1),
         rush_period = case_when(
           month %in% 6:7 ~ "June–July",
           month %in% 11:12 ~ "November–December",
           TRUE ~ "Other months"
         ))
}

# Dates named in the decision heading can differ from the dossier's intake date.
heading_date <- function(description) {
  pattern <- str_c("(?i)Nationalrat(?:es|s)\\s*vom\\s+(\\d{1,2})\\.\\s*(",
                   month_pattern, ")\\s+(\\d{4})")
  parts <- str_match(description, pattern)
  month_name <- str_to_title(parts[, 3], locale = "de")
  make_date(as.integer(parts[, 4]), german_month(month_name), as.integer(parts[, 2]))
}

sitting_dates <- function(date, title) {
  heading <- str_extract(title, "(?<=\\bvom ).*$")
  pattern <- str_c("(\\d{1,2}\\.(?:(?:,\\s*|\\s+und\\s+)\\d{1,2}\\.)*)\\s+(",
                   month_pattern, ")\\b(?:\\s+(\\d{4}))?")
  groups <- str_match_all(heading, pattern)[[1]]
  days <- pmap(list(groups[, 2], german_month(groups[, 3]), as.integer(groups[, 4])),
               function(days, month, named_year) {
    make_date(coalesce(named_year, year(date)), month,
              as.integer(str_extract_all(days, "\\d+")[[1]]))
  })
  sort(unique(c(date, do.call(c, days))))
}

has_label <- function(labels, target) map_lgl(labels, ~ any(.x %in% target))

is_federal_text <- function(text) {
  plain <- text |> str_replace_all("<[^>]+>|&nbsp;", " ") |> str_squish()
  law <- "Bundes(?:-?verfassungs)?gesetz(?:es)?\\b"
  context <- paste0(
    "(?:^(?:ein\\s+)?|\\b(?:betreffend|über|Titeländerung:|Entwurf)\\s+",
    "(?:(?:ein(?:e[snmr]?)?|das|die|dem|den)\\s+)?|\\):\\s*)", law
  )
  str_detect(plain, regex(context, ignore_case = TRUE))
}

build_tables <- function(snapshot, evidence = NULL) {
  meetings <- snapshot$meetings |>
    filter(!is.na(meeting_number), !is.na(date), date <= snapshot$as_of) |>
    transmute(legis_period = as.integer(legis_period),
              meeting_number = as.integer(meeting_number),
              date, meeting_title, meeting_type, session_type, meeting_url) |>
    distinct() |>
    calendar_fields(date)
  stopifnot(!anyDuplicated(select(meetings, legis_period, meeting_number)))

  meeting_dates <- meetings |>
    transmute(legis_period, meeting_number, meeting_url, meeting_type,
              date = map2(date, meeting_title, sitting_dates)) |>
    unnest_longer(date) |>
    filter(date <= snapshot$as_of)
  sitting_days <- meeting_dates |>
    summarise(n_meetings = n(), meeting_numbers = str_c(sort(meeting_number), collapse = ", "),
              meeting_number = if (n() == 1L) first(meeting_number) else NA_integer_,
              has_regular = any(meeting_type == "S"),
              .by = c(legis_period, date)) |>
    calendar_fields(date)

  vote_evidence <- tibble(
    item_id = character(), vote_date = as.Date(character()),
    vote_meeting = integer(), linked_federal_text = logical(), linked_origin = character()
  )
  if (!is.null(evidence)) {
    vote_evidence <- evidence |>
      summarise(
        vote_date = if (n_distinct(vote_date, na.rm = TRUE) == 1L) {
          first(vote_date, na_rm = TRUE)
        } else as.Date(NA),
        vote_meeting = if (!is.na(vote_date) && n_distinct(vote_meeting, na.rm = TRUE) == 1L) {
          first(vote_meeting, na_rm = TRUE)
        } else NA_integer_,
        linked_federal_text = any(is_federal_text(linked_description), na.rm = TRUE),
        linked_origin = {
          codes <- intersect(linked_doc_type, c("RV", "A", "BUA", "GABR"))
          if (length(codes) == 1L) codes else NA_character_
        },
        .by = item_id
      )
  }
  known_sitting <- sitting_days |> transmute(legis_period, date, is_sitting = TRUE)

  decisions <- snapshot$items |>
    transmute(item_id = str_remove(item_url, ".*/gegenstand/"), item_url,
              legis_period = as.integer(as.roman(legis_period)),
              title = subject, date_list = date, topics, keywords) |>
    left_join(snapshot$details, by = "item_url", relationship = "one-to-one") |>
    left_join(vote_evidence, by = "item_id", relationship = "one-to-one") |>
    mutate(
      item_description = str_squish(item_description),
      date_heading = heading_date(item_description),
      date_stage = map_vec(stages, function(stages) {
        if (!all(c("stage_name", "stage_date") %in% names(stages))) return(as.Date(NA))
        dates <- stages$stage_date[str_detect(stages$stage_name, "Beschluss im Nationalrat")]
        dmy(first(dates), quiet = TRUE)
      })
    ) |>
    left_join(rename(known_sitting, heading_matches = is_sitting),
              by = c("legis_period", "date_heading" = "date"), relationship = "many-to-one") |>
    left_join(rename(known_sitting, stage_matches = is_sitting),
              by = c("legis_period", "date_stage" = "date"), relationship = "many-to-one") |>
    mutate(
      use_heading = !is.na(date_heading) &
        (coalesce(heading_matches, FALSE) | !coalesce(stage_matches, FALSE)),
      date_adopted = coalesce(vote_date, if_else(use_heading, date_heading, date_stage), date_list),
      date_source = case_when(
        !is.na(vote_date) ~ "Linked third-reading vote",
        use_heading ~ "Decision heading",
        !is.na(date_stage) ~ "Nationalrat stage",
        TRUE ~ "Dossier list"
      ),
      decision_kind = case_when(
        str_detect(item_description, regex("^Beharrungsbeschlu", ignore_case = TRUE)) ~ "Override vote",
        !is.na(vote_date) | is_federal_text(item_description) ~ "Federal legislation",
        is.na(item_description) & coalesce(linked_federal_text, FALSE) ~ "Federal legislation",
        TRUE ~ "Other or unclassified BNR"
      ),
      budget_core = map_lgl(keywords, ~ any(str_detect(.x, "^Bundeshaushalt"), na.rm = TRUE)) |
        str_detect(coalesce(title, ""),
                   regex("Bundesfinanz(?:gesetz|rahmen)|Budget(?:begleit|sanierungs|dienst|vollzug|überschreit)",
                         ignore_case = TRUE)),
      budget_broad = budget_core | has_label(topics, "Budget und Finanzen"),
      topic = map_chr(topics, ~ str_c(.x[!is.na(.x) & nzchar(.x)], collapse = " | ")) |>
        str_replace_all(c("Klima \\| Umwelt und Energie" = "Klima, Umwelt und Energie",
                          "Innovation \\| Technologie und Forschung" = "Innovation, Technologie und Forschung")),
      direct_origin = map_chr(references, function(ref) {
        paths <- ref$url %||% character()
        codes <- str_match(paths, "/(?:[IVXLCDM]+)/([A-Z-]+)/[0-9]+")[, 2]
        codes <- intersect(codes, c("RV", "A", "BUA", "GABR"))
        if (length(codes) == 1L) codes else NA_character_
      }),
      origin = recode_values(coalesce(linked_origin, direct_origin),
                             from = c("RV", "A", "BUA", "GABR"),
                             to = c("Government bill", "Parliamentary initiative",
                                    "Committee initiative", "Federal Council initiative"),
                             default = NA_character_)
    ) |>
    filter(is.na(date_adopted) | date_adopted <= snapshot$as_of) |>
    left_join(select(sitting_days, legis_period, date, meeting_number, n_meetings),
              by = c("legis_period", "date_adopted" = "date"), relationship = "many-to-one") |>
    left_join(
      transmute(meeting_dates, legis_period, date, vote_meeting = meeting_number, vote_link = TRUE),
      by = c("legis_period", "date_adopted" = "date", "vote_meeting"), relationship = "many-to-one"
    ) |>
    mutate(meeting_number = if_else(coalesce(vote_link, FALSE), vote_meeting, meeting_number)) |>
    calendar_fields(date_adopted)
  stopifnot(!anyDuplicated(decisions$item_id), !anyNA(decisions$date_adopted),
            !anyDuplicated(sitting_days$date))
  legislation <- decisions |>
    filter(decision_kind == "Federal legislation") |>
    select(item_id, item_url, legis_period, title, date_adopted, meeting_number,
           origin, topic, rush_period, year, month, month_label, quarter, iso_year, week,
           week_start, budget_core, budget_broad, date_source, date_list, n_meetings)

  day_activity <- sitting_days |>
    full_join(count(legislation, legis_period, date = date_adopted,
                    name = "n_legislative_decisions"),
              by = c("legis_period", "date"), relationship = "one-to-one") |>
    mutate(recorded_sitting = !is.na(n_meetings),
           n_legislative_decisions = coalesce(n_legislative_decisions, 0L)) |>
    calendar_fields(date)

  meeting_activity <- meetings |>
    left_join(
      count(filter(legislation, !is.na(meeting_number)), legis_period, meeting_number,
            name = "n_linked_decisions"),
      by = c("legis_period", "meeting_number"), relationship = "one-to-one"
    ) |>
    left_join(
      meeting_dates |>
        semi_join(filter(legislation, n_meetings > 1, is.na(meeting_number)),
                  by = c("legis_period", "date" = "date_adopted")) |>
        distinct(legis_period, meeting_number) |>
        mutate(ambiguous = TRUE),
      by = c("legis_period", "meeting_number"), relationship = "one-to-one"
    ) |>
    mutate(n_linked_decisions = coalesce(n_linked_decisions, 0L),
           n_legislative_decisions = if_else(coalesce(ambiguous, FALSE), NA_integer_,
                                             n_linked_decisions))

  list(legislation = legislation, decisions = decisions, meetings = meetings,
       day_activity = day_activity, meeting_activity = meeting_activity)
}
