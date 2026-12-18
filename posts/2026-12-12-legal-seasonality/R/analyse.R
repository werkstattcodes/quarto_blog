election_years <- c(2002, 2006, 2008, 2013, 2017, 2019, 2024)

add_year_flags <- function(data, first_year, last_year) {
  mutate(data,
         full_year = between(year, first_year, last_year),
         election_year = year %in% election_years,
         covid_2020_2021 = year %in% 2020:2021)
}

summarise_calendar <- function(legislation, day_activity, calendar, key) {
  counts <- legislation |>
    summarise(decisions = n(), matched_decisions = sum(!is.na(n_meetings)),
              .by = all_of(key))
  days <- day_activity |>
    filter(recorded_sitting) |>
    summarise(sitting_days = n_distinct(date), .by = all_of(key))

  calendar |>
    left_join(counts, by = key, relationship = "one-to-one") |>
    left_join(days, by = key, relationship = "one-to-one") |>
    mutate(across(c(decisions, matched_decisions, sitting_days), ~ coalesce(.x, 0L)),
           per_sitting_day = matched_decisions / na_if(sitting_days, 0L))
}

analyse_seasonality <- function(tables, snapshot) {
  # The XXII GP comparison with Parliament's published counts identifies 2003
  # as materially undercovered. Preserve its rows and expose it in sensitivity.
  first_year <- 2004L
  last_year <- year(snapshot$as_of + 1L) - 1L
  start <- min(snapshot$period_dates$date_start)
  end <- snapshot$as_of

  legislation <- add_year_flags(tables$legislation, first_year, last_year)
  days <- add_year_flags(tables$day_activity, first_year, last_year)
  calendar <- tibble(date = seq(start, end, by = "day")) |>
    calendar_fields(date) |>
    add_year_flags(first_year, last_year)

  monthly <- summarise_calendar(
    legislation, days, distinct(calendar, year, month, month_label, quarter,
                                rush_period, full_year, election_year, covid_2020_2021),
    c("year", "month")
  ) |>
    mutate(share_observed = decisions / na_if(sum(decisions), 0L),
           share_annual = if_else(full_year, share_observed, NA_real_), .by = year)
  weekly <- summarise_calendar(
    legislation, days, distinct(calendar, week_start, iso_year, week), "week_start"
  ) |>
    mutate(full_week = week_start >= start & week_start + 6L <= end)

  monthly_profile <- monthly |>
    filter(full_year) |>
    summarise(mean_share = mean(share_annual), mean_decisions = mean(decisions),
              decisions = sum(decisions), matched_decisions = sum(matched_decisions),
              mean_sitting_days = mean(sitting_days), sitting_days = sum(sitting_days),
              .by = c(month, month_label, rush_period)) |>
    mutate(per_sitting_day = matched_decisions / na_if(sitting_days, 0L),
           sitting_share = sitting_days / sum(sitting_days))

  scenarios <- list(
    "All decisions" = list(keep = rep(TRUE, nrow(legislation)), years = first_year:last_year),
    "Exclude core budget" = list(keep = !legislation$budget_core, years = first_year:last_year),
    "Exclude budget and finance topic" = list(keep = !legislation$budget_broad, years = first_year:last_year),
    "Exclude election years" = list(keep = rep(TRUE, nrow(legislation)),
                                    years = setdiff(first_year:last_year, election_years)),
    "Exclude 2020–2021" = list(keep = rep(TRUE, nrow(legislation)),
                              years = setdiff(first_year:last_year, 2020:2021)),
    "Include undercovered 2003" = list(keep = rep(TRUE, nrow(legislation)),
                                       years = 2003:last_year),
    "Since 2007" = list(keep = rep(TRUE, nrow(legislation)),
                        years = intersect(first_year:last_year, 2007:last_year))
  )
  sensitivity <- imap(scenarios, function(scenario, label) {
    sample <- filter(legislation, scenario$keep, year %in% scenario$years)
    sample_days <- filter(days, recorded_sitting, year %in% scenario$years)
    sample_months <- summarise_calendar(
      sample, sample_days, distinct(filter(monthly, year %in% scenario$years), year, month),
      c("year", "month")
    )
    sample_months |>
      summarise(
        annual = sum(decisions),
        summer = sum(decisions[month %in% 6:7]) / annual,
        year_end = sum(decisions[month %in% 11:12]) / annual,
        december_decisions = sum(decisions[month == 12]),
        december = december_decisions / annual,
        .by = year
      ) |>
      summarise(
        sample = label, years = n(), decisions = sum(annual),
        june_july = mean(summer), nov_dec = mean(year_end), december = mean(december),
        december_pooled_share = sum(december_decisions) / sum(annual),
        december_sitting_share = sum(sample_days$month == 12) / nrow(sample_days),
        december_rate = sum(sample_months$matched_decisions[sample_months$month == 12]) /
          sum(sample_months$sitting_days[sample_months$month == 12]),
        other_month_rate = sum(sample_months$matched_decisions[sample_months$month != 12]) /
          sum(sample_months$sitting_days[sample_months$month != 12])
      )
  }) |> list_rbind()

  # Anchor the windows to the sitting calendar, independent of how many bills passed.
  # Use weeks with a regular opening or continuation, then include every sitting
  # day in those weeks within the corresponding two-month band.
  recess_weeks <- days |>
    filter(year >= first_year, recorded_sitting, has_regular, rush_period != "Other months") |>
    distinct(year, rush_period, week_start) |>
    slice_max(week_start, n = 2, by = c(year, rush_period))
  recess_window <- days |>
    filter(year >= first_year, recorded_sitting) |>
    left_join(mutate(recess_weeks, in_window = TRUE),
              by = c("year", "rush_period", "week_start"), relationship = "many-to-one") |>
    mutate(window = if_else(coalesce(in_window, FALSE), rush_period, "Other sitting days")) |>
    summarise(sitting_days = n(), decisions = sum(n_legislative_decisions),
              .by = c(full_year, window)) |>
    mutate(share_days = sitting_days / sum(sitting_days),
           share_decisions = decisions / sum(decisions),
           per_sitting_day = decisions / sitting_days, .by = full_year)

  period_calendar <- snapshot$period_dates |>
    mutate(legis_period = as.integer(legis_period),
           observed_end = pmin(coalesce(date_end, end), end),
           date = map2(date_start, observed_end, ~ seq(.x, .y, by = "day"))) |>
    unnest_longer(date) |>
    calendar_fields(date)
  period_monthly <- summarise_calendar(
    legislation, days, distinct(period_calendar, legis_period, month, month_label, rush_period),
    c("legis_period", "month")
  ) |>
    mutate(share_period = decisions / sum(decisions), .by = legis_period)
  period_profile <- period_monthly |>
    summarise(
      decisions = sum(decisions), sitting_days = sum(sitting_days),
      per_sitting_day = sum(matched_decisions) / sitting_days,
      june_july = sum(share_period[month %in% 6:7]),
      nov_dec = sum(share_period[month %in% 11:12]),
      .by = legis_period
    ) |>
    left_join(snapshot$period_dates |> mutate(legis_period = as.integer(legis_period)),
              by = "legis_period", relationship = "one-to-one") |>
    mutate(ongoing = is.na(date_end) | date_end > end)

  busiest_days <- days |>
    filter(year >= first_year, recorded_sitting) |>
    arrange(desc(n_legislative_decisions), date) |>
    slice_head(n = 10)

  stopifnot(sum(monthly$decisions) == nrow(legislation),
            sum(weekly$decisions) == nrow(legislation),
            sum(period_monthly$decisions) == nrow(legislation),
            sum(days$n_legislative_decisions) == nrow(legislation),
            all(near(summarise(filter(monthly, full_year), total = sum(share_annual),
                               .by = year)$total, 1)))
  list(first_year = first_year, last_year = last_year, legislation = legislation,
       day_activity = days, monthly = monthly, weekly = weekly,
       monthly_profile = monthly_profile, sensitivity = sensitivity,
       recess_window = recess_window, recess_weeks = recess_weeks, period_monthly = period_monthly,
       period_profile = period_profile, busiest_days = busiest_days)
}
