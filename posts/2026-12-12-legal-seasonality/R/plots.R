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
      plot.caption = element_text(colour = "#4B5563", hjust = 0),
      plot.title = element_text(face = "bold", colour = "#172A3C"),
      axis.text = element_text(colour = "#334155"),
      plot.background = element_rect(fill = "white", colour = NA),
      plot.margin = margin(11, 12, 8, 12)
    )
}

plot_monthly_cycle <- function(profile) {
  ggplot(profile, aes(month, mean_share, fill = rush_period)) +
    geom_col(width = 0.73) +
    month_axis +
    scale_y_continuous(labels = percent, expand = expansion(mult = c(0, .08))) +
    scale_fill_manual(values = plot_colours, guide = "none") +
    labs(x = NULL, y = "Average share of annual decisions") +
    seasonality_theme()
}

plot_monthly_heatmap <- function(monthly) {
  monthly |>
    filter(full_year) |>
    mutate(year_label = str_c(year, if_else(election_year, " *", ""),
                              if_else(covid_2020_2021, " †", ""))) |>
    ggplot(aes(month, fct_rev(fct_inorder(year_label)), fill = share_annual)) +
    geom_tile(colour = "white", linewidth = .45) +
    month_axis +
    scale_y_discrete(expand = expansion(add = .5)) +
    scale_fill_gradientn(colours = c("#F4F7F9", "#A9CFD0", "#478985", "#164E52"),
                         labels = percent, name = "Share of annual decisions") +
    labs(x = NULL, y = NULL, caption = "* Nationalrat election year     † Early COVID period") +
    seasonality_theme() +
    theme(panel.grid.major.y = element_blank())
}

plot_sitting_intensity <- function(profile) {
  baseline <- sum(profile$matched_decisions) / sum(profile$sitting_days)
  data <- profile |>
    select(month, rush_period, sitting_days, per_sitting_day) |>
    pivot_longer(c(sitting_days, per_sitting_day), names_to = "measure") |>
    mutate(measure = factor(measure, levels = c("sitting_days", "per_sitting_day"),
                            labels = c("Sitting days over the full sample", "Decisions per sitting day")))

  ggplot(data, aes(month, value, fill = rush_period)) +
    geom_col(width = .73, na.rm = TRUE) +
    geom_hline(data = tibble(measure = "Decisions per sitting day", baseline = baseline),
               aes(yintercept = baseline), linetype = "dashed", colour = "#344A5E") +
    facet_wrap(vars(measure), ncol = 1, scales = "free_y") +
    month_axis +
    scale_y_continuous(expand = expansion(mult = c(0, .08))) +
    scale_fill_manual(values = plot_colours, guide = "none") +
    labs(x = NULL, y = NULL, caption = "Dashed line shows the overall rate per sitting day.") +
    seasonality_theme() +
    theme(strip.text = element_text(hjust = 0, face = "bold"))
}

plot_sitting_speeches <- function(year_month) {
  measures <- c(
    median_hours = "Median hours per sitting day",
    median_speech_minutes = "Median minutes per spoken contribution",
    mean_contributions = "Mean spoken contributions per numbered sitting"
  )
  year_month |>
    mutate(rush_period = case_when(
      month %in% 6:7 ~ "June–July",
      month %in% 11:12 ~ "November–December",
      TRUE ~ "Other months"
    )) |>
    pivot_longer(all_of(names(measures)), names_to = "measure") |>
    mutate(measure = factor(measure, levels = names(measures), labels = unname(measures))) |>
    ggplot(aes(month, value, group = month)) +
    geom_boxplot(aes(fill = rush_period), width = .56, alpha = .35, linewidth = .45,
                 outlier.shape = NA, na.rm = TRUE) +
    geom_point(position = position_jitter(width = .16, height = 0, seed = 42),
               colour = "#18334B", alpha = .7, size = 1.5, na.rm = TRUE) +
    facet_wrap(vars(measure), ncol = 1, scales = "free_y") +
    month_axis +
    scale_y_continuous(expand = expansion(mult = .08)) +
    scale_fill_manual(values = plot_colours, guide = "none") +
    labs(x = NULL, y = NULL, caption = "Each dot represents one year for that calendar month.") +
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
         colour = NULL, shape = NULL, caption = "* Ongoing at the snapshot date.   † Undercoverage in 2003.") +
    seasonality_theme() +
    theme(panel.grid.major.x = element_line(colour = "#E8EDF2"))
}
