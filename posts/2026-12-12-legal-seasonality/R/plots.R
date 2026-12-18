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

# Reserve the centre for the current year so ties remain visible.
boxplot_points <- function(data) {
  data |>
    mutate(
      year_type = case_when(
        year == 2026 ~ "2026",
        year %in% election_years ~ "Nationalrat election year",
        TRUE ~ "Other years"
      )
    ) |>
    mutate(
      # Spread equal counts across their side of the month, especially at zero.
      offset = if (n() > 1) {
        seq(.11, .38, length.out = n())[row_number(year)]
      } else {
        .13 + (year %% 5) * .045
      },
      x = case_when(
        year == 2026 ~ month,
        year %in% election_years ~ month - offset,
        TRUE ~ month + offset
      ),
      .by = c(month, year_type, value, any_of("measure"))
    )
}

monthly_boxplot <- function(points, background = NULL, current_size = 3.6, box_width = .56,
                            median_key = NULL, seasonal_fill = TRUE) {
  types <- c("Other years", "Nationalrat election year", "2026")
  box_mapping <- if (seasonal_fill) aes(fill = rush_period) else aes(fill = "Other months")
  if (!is.null(median_key)) box_mapping$linetype <- median_key
  ggplot(filter(points, year < 2026), aes(month, value, group = month)) +
    background +
    geom_boxplot(box_mapping, width = box_width, alpha = .35, linewidth = .45,
                 outlier.shape = NA, na.rm = TRUE, key_glyph = "path") +
    geom_point(data = points, aes(x = x, colour = year_type, shape = year_type, size = year_type),
               fill = "#FFD044", stroke = .65, na.rm = TRUE) +
    scale_colour_manual(NULL, limits = types, values = c("#294C69", "#D43819", "#172A3C")) +
    scale_shape_manual(NULL, limits = types, values = c(16, 16, 23)) +
    scale_size_manual(NULL, limits = types, values = c(1.6, 2, current_size)) +
    scale_fill_manual(values = plot_colours, guide = "none") +
    month_axis +
    scale_y_continuous(expand = expansion(mult = c(.065, .08))) +
    labs(x = NULL, y = NULL) +
    seasonality_theme() +
    theme(legend.margin = margin(0, 0, 0, 0))
}

plot_bill_counts <- function(months, measure, title, axis, facet_elections = FALSE) {
  points <- months |>
    mutate(value = {{ measure }}) |>
    boxplot_points()
  background <- NULL
  if (facet_elections) {
    # Leave a gap between months for the median values.
    points <- mutate(points, x = month + .72 * (x - month))
    # Omitting the facet column repeats the same observations behind both groups.
    background <- geom_point(data = points, aes(x = x), colour = "#C4C9CE",
                             size = 1.55, show.legend = FALSE)
    points <- points |>
      mutate(election_group = factor(election_year, levels = c(FALSE, TRUE),
                                     labels = c("Non-election years", "Election years")))
  }
  # Label the most recent maximum within each month and panel.
  maxima <- points |>
    arrange(desc(year)) |>
    slice_max(value, by = c(month, any_of("election_group")), with_ties = FALSE)
  if (facet_elections) {
    selected_peaks <- tribble(
      ~month, ~year,
      5, 2006,
      6, 2017,
      7, 2024,
      7, 2022,
      9, 2005,
      10, 2022,
      11, 2020,
      12, 2007
    )
    maxima <- semi_join(maxima, selected_peaks, by = join_by(month, year))
  }
  gap <- max(points$value) * .06
  plot <- monthly_boxplot(
    points, background, current_size = if (facet_elections) 2.5 else 3.6,
    box_width = if (facet_elections) .36 else .56,
    median_key = if (facet_elections) "Median number of laws passed",
    seasonal_fill = !facet_elections
  ) +
    geom_segment(data = maxima, aes(x = x, xend = x, yend = value + gap * .6),
                 colour = "#6C7E8F", linewidth = .32) +
    geom_text(data = maxima, aes(x = x, y = value + gap, label = year),
              colour = "#18334B", size = 3.2, fontface = if (facet_elections) "plain" else "bold") +
    labs(title = title, y = axis)

  if (facet_elections) {
    # Place the median at the end of the line opposite the coloured circles.
    medians <- points |>
      filter(year < 2026) |>
      summarise(value = median(value), .by = c(month, election_group, election_year)) |>
      mutate(x = month + if_else(election_year, .265, -.265),
             align = if_else(election_year, 0, 1),
             label = if_else(month == 12 & !election_year, str_c("Median ", value), as.character(value)))
    plot <- plot +
      scale_linetype_manual(NULL, values = "solid") +
      guides(
        colour = guide_legend(order = 1), shape = guide_legend(order = 1),
        size = guide_legend(order = 1),
        linetype = guide_legend(order = 2, override.aes = list(linewidth = .9, alpha = 1))
      ) +
      geom_text(data = medians, aes(x = x, label = label, hjust = align),
                size = 3, fontface = "bold", colour = "#172A3C") +
      facet_wrap(vars(election_group), ncol = 1, axes = "all_x") +
      theme(
        plot.subtitle = ggtext::element_textbox_simple(
          hjust = 0, width = grid::unit(.9, "npc"),
          lineheight = 1.15, margin = margin(t = 4, b = 10)
        ),
        legend.position = "top",
        legend.justification = "left",
        legend.location = "plot",
        legend.box.spacing = grid::unit(4, "pt"),
        strip.text = element_text(hjust = 0, face = "bold")
      )
  }
  plot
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
    mutate(measure = factor(measure, levels = names(measures), labels = unname(measures))) |>
    boxplot_points()

  monthly_boxplot(points) +
    facet_wrap(vars(measure), ncol = 1, scales = "free_y") +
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
