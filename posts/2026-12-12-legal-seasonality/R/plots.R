plot_colours <- c(
  "June–July" = "#247974",
  "November–December" = "#9A452C",
  "Other months" = "#71869B"
)
percent <- scales::label_percent(accuracy = 1)
month_axis <- scale_x_continuous(breaks = 1:12, labels = month.abb)

seasonality_theme <- function() {
  theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      legend.position = "bottom",
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.caption = element_text(colour = "#4B5563", hjust = 0, size = 9, margin = margin(t = 8)),
      plot.title = element_text(face = "bold", colour = "#172A3C"),
      axis.text = element_text(colour = "#334155"),
      plot.background = element_rect(fill = "white", colour = NA),
      plot.margin = margin(11, 12, 8, 12)
    )
}

with_snapshot_note <- function(plot, note, key = NULL) {
  lines <- c(key, plot$labels$caption, note)
  plot + labs(caption = str_c(lines, collapse = "\n"))
}

year_marker <- function(data, mapping) {
  geom_point(data = data, mapping = mapping, inherit.aes = FALSE,
             shape = 23, fill = "#FFD044", colour = "#172A3C", size = 3.8, stroke = .8)
}

plot_monthly_cycle <- function(profile, current) {
  ggplot(profile, aes(month, mean_share, fill = rush_period)) +
    geom_col(width = 0.73) +
    year_marker(current, aes(month, share_observed)) +
    month_axis +
    scale_y_continuous(labels = percent, expand = expansion(mult = c(.065, .08))) +
    scale_fill_manual(values = plot_colours, guide = "none") +
    labs(x = NULL, y = "Share of decisions in the year") +
    seasonality_theme()
}

plot_monthly_heatmap <- function(monthly) {
  monthly <- monthly |>
    filter(full_year | year == 2026) |>
    mutate(year_label = str_c(year, case_when(
      election_year ~ " *", covid_2020_2021 ~ " †", !full_year ~ " ‡", TRUE ~ ""
    )), year_label = fct_rev(fct_inorder(year_label)))
  ggplot(monthly, aes(month, year_label, fill = share_observed)) +
    geom_tile(colour = "white", linewidth = .45) +
    geom_tile(data = filter(monthly, year == 2026, month == 12),
              colour = "#FFD044", linewidth = 1.1, width = .95, height = .93) +
    month_axis +
    scale_y_discrete(expand = expansion(add = .5)) +
    scale_fill_gradientn(colours = c("#F4F7F9", "#A9CFD0", "#478985", "#164E52"),
                         labels = percent, name = "Share of decisions in the year") +
    guides(fill = guide_colourbar(theme = theme(legend.key.width = grid::unit(6, "cm")))) +
    labs(x = NULL, y = NULL, caption = "* Election year     † Early COVID period     ‡ Year to date") +
    seasonality_theme() +
    theme(panel.grid.major.y = element_blank())
}

plot_sitting_intensity <- function(profile, current) {
  baseline <- sum(profile$matched_decisions) / sum(profile$sitting_days)
  data <- bind_rows(
    transmute(profile, month, rush_period, sitting_days = mean_sitting_days, per_sitting_day,
              highlight = FALSE),
    transmute(current, month, rush_period, sitting_days, per_sitting_day, highlight = TRUE)
  ) |>
    pivot_longer(c(sitting_days, per_sitting_day), names_to = "measure") |>
    mutate(measure = factor(measure, levels = c("sitting_days", "per_sitting_day"),
                            labels = c("Sitting days per month", "Decisions per sitting day")))

  ggplot(filter(data, !highlight), aes(month, value, fill = rush_period)) +
    geom_col(width = .73, na.rm = TRUE) +
    geom_hline(data = filter(data, measure == "Decisions per sitting day") |>
                 distinct(measure) |> mutate(baseline = baseline),
               aes(yintercept = baseline), linetype = "dashed", colour = "#344A5E") +
    year_marker(filter(data, highlight, !is.na(value)), aes(month, value)) +
    facet_wrap(vars(measure), ncol = 1, scales = "free_y") +
    month_axis +
    scale_y_continuous(expand = expansion(mult = c(.065, .08))) +
    scale_fill_manual(values = plot_colours, guide = "none") +
    labs(x = NULL, y = NULL, caption = "Dashed line shows the 2004–2025 rate across all months.") +
    seasonality_theme() +
    theme(strip.text = element_text(hjust = 0, face = "bold"))
}

plot_sitting_speeches <- function(year_month) {
  measures <- c(
    median_hours = "Median hours per sitting day",
    median_speech_minutes = "Median minutes per spoken contribution",
    mean_contributions = "Mean spoken contributions per numbered sitting"
  )
  points <- year_month |>
    mutate(rush_period = case_when(
      month %in% 6:7 ~ "June–July",
      month %in% 11:12 ~ "November–December",
      TRUE ~ "Other months"
    )) |>
    pivot_longer(all_of(names(measures)), names_to = "measure") |>
    mutate(measure = factor(measure, levels = names(measures), labels = unname(measures)),
           highlight = year == 2026)

  ggplot(filter(points, !highlight), aes(month, value, group = month)) +
    geom_boxplot(aes(fill = rush_period), width = .56, alpha = .35, linewidth = .45,
                 outlier.shape = NA, na.rm = TRUE) +
    geom_point(position = position_jitter(width = .16, height = 0, seed = 42),
               colour = "#18334B", alpha = .7, size = 1.5, na.rm = TRUE) +
    year_marker(filter(points, highlight, !is.na(value)), aes(month, value)) +
    facet_wrap(vars(measure), ncol = 1, scales = "free_y") +
    month_axis +
    scale_y_continuous(expand = expansion(mult = .08)) +
    scale_fill_manual(values = plot_colours, guide = "none") +
    labs(x = NULL, y = NULL) +
    seasonality_theme() +
    theme(strip.text = element_text(hjust = 0, face = "bold"))
}

plot_periods <- function(profile) {
  profile |>
    mutate(period = str_c(as.roman(legis_period), case_when(
      ongoing ~ " *", legis_period == 22L ~ " †", TRUE ~ ""))) |>
    pivot_longer(c(june_july, nov_dec), names_to = "window", values_to = "share") |>
    mutate(window = recode_values(window, from = c("june_july", "nov_dec"),
                                  to = c("June–July", "November–December"))) |>
    ggplot(aes(share, fct_inorder(period), colour = window, shape = window)) +
    geom_point(size = 3.4, position = position_dodge(width = .5)) +
    scale_x_continuous(labels = percent, limits = c(0, NA),
                       expand = expansion(mult = c(0, .12))) +
    scale_colour_manual(values = plot_colours[1:2]) +
    scale_shape_manual(values = c(16, 17)) +
    labs(x = "Share of decisions in the legislative period", y = NULL,
         colour = NULL, shape = NULL, caption = "* XXVIII includes December 2026.   † Incomplete coverage in 2003.") +
    seasonality_theme() +
    theme(panel.grid.major.x = element_line(colour = "#E8EDF2"))
}
