vienna_tz <- "Europe/Vienna"

speech_seconds <- function(duration) {
  parts <- str_match(str_trim(duration), "^(?:(\\d+):)?(\\d+):([0-5]\\d)$")
  coalesce(as.integer(parts[, 2]), 0L) * 3600L +
    as.integer(parts[, 3]) * 60L + as.integer(parts[, 4])
}

compare_sitting_groups <- function(days_sample, speech_sample, timed_speeches) {
  label_group <- function(month) {
    case_when(month == 7 ~ "July", month == 12 ~ "December", TRUE ~ "Other months")
  }
  days_sample |>
    mutate(group = label_group(month)) |>
    summarise(
      n_days = n(), median_hours = median(floor_hours),
      decisions_per_hour = sum(n_legislative_decisions) / sum(floor_hours), .by = group
    ) |>
    left_join(
      speech_sample |>
        mutate(group = label_group(month)) |>
        summarise(n_sittings = n(), mean_contributions = mean(n_contributions), .by = group),
      by = "group", relationship = "one-to-one"
    ) |>
    left_join(
      timed_speeches |>
        mutate(group = label_group(month)) |>
        summarise(median_speech_minutes = median(duration_seconds) / 60, .by = group),
      by = "group", relationship = "one-to-one"
    ) |>
    arrange(match(group, c("July", "December", "Other months")))
}

summarise_sitting_calendar <- function(days, sittings, timed_speeches, keys) {
  full_join(
    summarise(days, n_days = n(), median_hours = median(floor_hours),
              decisions_per_hour = sum(n_legislative_decisions) / sum(floor_hours),
              .by = all_of(keys)),
    summarise(sittings, n_sittings = n(), mean_contributions = mean(n_contributions),
              .by = all_of(keys)),
    by = keys, relationship = "one-to-one"
  ) |>
    left_join(
      summarise(timed_speeches, median_speech_minutes = median(duration_seconds) / 60,
                .by = all_of(keys)),
      by = keys, relationship = "one-to-one"
    )
}

build_sitting_records <- function(meetings, day_activity, activity, first_year, last_year) {
  floor_sittings <- meetings |>
    filter(between(year, first_year, last_year), meeting_type %in% c("S", "SO")) |>
    left_join(activity$bounds, by = "meeting_url", relationship = "one-to-one") |>
    mutate(
      start = ymd_hms(start, tz = vienna_tz, quiet = TRUE),
      end = ymd_hms(end, tz = vienna_tz, quiet = TRUE),
      elapsed_hours = as.numeric(difftime(end, start, units = "hours")),
      title_dates = map2(date, meeting_title, sitting_dates),
      title_covered = pmap_lgl(
        list(title_dates, as.Date(start, tz = vienna_tz), as.Date(end - 1L, tz = vienna_tz)),
        function(dates, first_day, last_day) all(between(dates, first_day, last_day))
      ),
      has_clock = coalesce(state == "fertig" & as.Date(start, tz = vienna_tz) == date &
                             elapsed_hours > 0 & elapsed_hours <= 24 & title_covered, FALSE)
    )

  # Split overnight sittings at local midnight so floor hours and legislation
  # use the same calendar date. Intervals with missing clocks are kept for coverage.
  intervals <- floor_sittings |>
    filter(has_clock) |>
    transmute(legis_period, meeting_number, start, end,
              date = map2(as.Date(start, tz = vienna_tz), as.Date(end, tz = vienna_tz),
                          ~ seq(.x, .y, by = "day"))) |>
    unnest_longer(date) |>
    mutate(midnight = ymd(as.character(date), tz = vienna_tz),
           next_midnight = ymd(as.character(date + 1L), tz = vienna_tz),
           start = pmax(start, midnight), end = pmin(end, next_midnight)) |>
    filter(end > start) |>
    arrange(legis_period, date, start) |>
    mutate(
      # Count overlapping minutes once if registers share an opening/closing minute.
      seconds = pmax(0, as.numeric(end) -
                       pmax(as.numeric(start), lag(cummax(as.numeric(end)), default = -Inf))),
      .by = c(legis_period, date)
    ) |>
    summarise(floor_hours = sum(seconds) / 3600, .by = c(legis_period, date))

  floor_days <- floor_sittings |>
    transmute(legis_period, has_clock, date = title_dates) |>
    unnest_longer(date) |>
    summarise(all_clocks = all(has_clock), .by = c(legis_period, date)) |>
    full_join(intervals, by = c("legis_period", "date"), relationship = "one-to-one") |>
    left_join(select(day_activity, legis_period, date, n_legislative_decisions),
              by = c("legis_period", "date"), relationship = "one-to-one") |>
    mutate(has_hours = coalesce(all_clocks, TRUE) & !is.na(floor_hours),
           n_legislative_decisions = coalesce(n_legislative_decisions, 0L),
           floor_hours = if_else(has_hours, floor_hours, NA_real_)) |>
    calendar_fields(date) |>
    filter(between(year, first_year, last_year))

  speech_sittings <- floor_sittings |>
    filter(has_debate_log, state == "fertig") |>
    select(meeting_url, legis_period, meeting_number, date, year, month)
  speeches <- activity$speeches |>
    filter(status == "fertig") |>
    inner_join(speech_sittings, by = "meeting_url", relationship = "many-to-one") |>
    distinct(meeting_url, debate_id, speech_nr, .keep_all = TRUE) |>
    mutate(duration_seconds = speech_seconds(duration),
           duration_seconds = if_else(duration_seconds > 0L, duration_seconds, NA_integer_))

  by_sitting <- speech_sittings |>
    left_join(
      summarise(speeches, n_contributions = n(), n_timed = sum(!is.na(duration_seconds)),
                .by = meeting_url),
      by = "meeting_url", relationship = "one-to-one"
    ) |>
    mutate(across(c(n_contributions, n_timed), ~ coalesce(.x, 0L)))

  list(floor_sittings = floor_sittings, floor_days = floor_days,
       by_sitting = by_sitting, speeches = speeches)
}

build_sitting_analysis <- function(meetings, day_activity, activity, first_year, last_year) {
  records <- build_sitting_records(meetings, day_activity, activity, first_year, last_year)
  floor_sittings <- records$floor_sittings
  floor_days <- records$floor_days
  by_sitting <- records$by_sitting
  speeches <- records$speeches

  coverage <- full_join(
    summarise(floor_days, days_with_floor_sitting = n(), days_with_hours = sum(has_hours),
              .by = year),
    summarise(floor_sittings, floor_sittings = n(), .by = year),
    by = "year", relationship = "one-to-one"
  ) |>
    left_join(count(by_sitting, year, name = "sittings_with_debate_log"),
              by = "year", relationship = "one-to-one") |>
    mutate(sittings_with_debate_log = coalesce(sittings_with_debate_log, 0L)) |>
    arrange(year)

  clock_coverage_by_month <- floor_days |>
    summarise(eligible_days = n(), timed_days = sum(has_hours), .by = c(month, month_label)) |>
    arrange(month)

  # Repeat the comparison in years where both measures cover at least 95%
  # of the eligible sitting days and numbered floor sittings, respectively.
  years <- coverage |>
    filter(days_with_hours / days_with_floor_sitting >= .95,
           sittings_with_debate_log / floor_sittings >= .95) |>
    pull(year)
  days_sample <- filter(floor_days, has_hours)
  timed_speeches <- filter(speeches, !is.na(duration_seconds))

  monthly <- summarise_sitting_calendar(days_sample, by_sitting, timed_speeches, "month") |>
    arrange(month)
  year_month <- summarise_sitting_calendar(
    days_sample, by_sitting, timed_speeches, c("year", "month")
  ) |>
    arrange(month, year)

  comparison <- compare_sitting_groups(days_sample, by_sitting, timed_speeches)
  high_coverage <- compare_sitting_groups(
    filter(days_sample, year %in% years), filter(by_sitting, year %in% years),
    filter(timed_speeches, year %in% years)
  )
  stopifnot(length(years) > 0L,
            all(c("July", "December", "Other months") %in% comparison$group),
            !anyDuplicated(select(speeches, meeting_url, debate_id, speech_nr)))
  list(years = years, coverage = coverage, clock_coverage_by_month = clock_coverage_by_month,
       floor_days = floor_days,
       floor_sittings = select(floor_sittings, meeting_url, legis_period, meeting_number, date,
                               meeting_type, start, end, elapsed_hours, title_covered, has_clock, has_debate_log),
       contributions = speeches, by_sitting = by_sitting, monthly = monthly, year_month = year_month,
       comparison = comparison, high_coverage = high_coverage)
}
