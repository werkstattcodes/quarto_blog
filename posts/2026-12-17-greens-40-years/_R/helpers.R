# Shared by both posts on 40 years of Greens in the National Council:
#   posts/2026-12-17-greens-40-years (part 1: the MPs)
#   posts/2027-01-07-greens-40-years-speeches (part 2: speeches and agenda)
# Expects the tidyverse and ParlAT to be attached. Functions that take no data
# frame argument (fn_drop_neos_early(), fn_plot_party_metric()) use `df_gp`
# from the calling post.

# --- theme, colours, captions ------------------------------------------------

theme_post <- function() {
  theme_minimal(base_size = 11) %+replace%
    theme(
      plot.title = element_text(size = rel(1.3), face = "bold", hjust = 0,
                                margin = margin(b = 0.2, unit = "cm")),
      plot.subtitle = element_text(size = rel(0.9), color = "grey30", hjust = 0,
                                   lineheight = 1.1, margin = margin(b = 0.4, unit = "cm")),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.caption = element_text(hjust = 0, color = "grey40", size = rel(0.75),
                                  margin = margin(t = 0.35, unit = "cm")),
      axis.title = element_blank(),
      axis.text = element_text(size = rel(0.8), color = "grey30"),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(color = "grey92", linewidth = 0.3),
      legend.position = "top",
      legend.justification = "left",
      legend.location = "plot",
      legend.title = element_blank(),
      strip.text = element_text(face = "bold", hjust = 0, size = rel(0.95),
                                margin = margin(t = 0.3, b = 0.15, unit = "cm"))
    )
}
theme_set(theme_post())

col_greens <- get_party_colors("GRÜNE")[[1]]
vec_parties <- c("Greens", "SPÖ", "ÖVP", "FPÖ", "NEOS")

# ParlAT's party colours; NEOS and SPÖ are hard to tell apart,
# so lines in single-panel graphs are also labelled directly
vec_party_colors <- get_party_colors(c("GRÜNE", "SPÖ", "ÖVP", "FPÖ", "NEOS")) |>
  set_names(vec_parties)

# the data were downloaded on this day; ongoing mandates end here, so results
# do not depend on the day the post is rendered
date_data <- as.Date("2026-12-11")

# the Greens were in government during the XXVII. period (January 2020 - March 2025)
gp_government <- 27

txt_caption_data <- "Data: Austrian Parliament via {ParlAT}. Analysis: Roland Schmidt | https://werk.statt.codes"
txt_caption <- str_replace(
  txt_caption_data, "\\. Analysis", ". MPs on the first day of each legislative period. Analysis"
)

# --- helpers -----------------------------------------------------------------

# a single value from a summary table, for inline use in the text; fails loudly
# instead of silently printing nothing if the conditions do not match one row
fn_lookup <- function(df, var, ...) {
  x <- filter(df, ...)[[var]]
  if (length(x) != 1) {
    cli::cli_abort("Lookup of {.var {var}} returned {length(x)} values instead of 1.")
  }
  x
}

# "MM:SS" -> minutes (and "HH:MM" -> hours)
fn_minutes <- function(x) {
  as.numeric(str_extract(x, "^\\d+")) + as.numeric(str_extract(x, "\\d+$")) / 60
}

# names without academic titles
fn_clean_name <- function(x) {
  x |>
    str_remove(",.*$") |>                # post-nominal titles (", BA", ", MSc", ...)
    str_remove_all("\\S*\\.\\S*\\s*") |> # pre-nominal titles (Dr., Mag., Dipl.-Ing., ...)
    str_squish()
}

# one row per mandate spell, with a short party label. Party affiliation is taken
# from the parliamentary group where it matters: an MP who left the Green club
# (e.g. Peter Pilz in July 2017) is still labelled "Die Grünen" in `party`.
fn_prepare_spells <- function(df_mps_raw) {
  df_mps_raw |>
    unnest(mp_details, names_sep = ".") |>
    rename_with(\(x) sub("^mp_details\\.", "", x)) |>
    transmute(
      pad_intern, name, gender, party, parl_group,
      start = mandate_date_start,
      end = coalesce(mandate_date_end, date_data) # ongoing mandates end on the download date
    ) |>
    distinct(pad_intern, start, end, .keep_all = TRUE) |>
    mutate(party_s = case_when(
      str_detect(parl_group, "ohne Klub") ~ "no club",
      str_detect(party, "Grün") ~ "Greens",
      str_detect(party, "Sozial") ~ "SPÖ",
      str_detect(party, "Volkspartei") ~ "ÖVP",
      str_detect(party, "Freiheitlich") ~ "FPÖ",
      str_detect(party, "NEOS") ~ "NEOS",
      .default = party
    ))
}

# MPs sitting on the first day of each legislative period since GP XVII (1986)
fn_mps_first_day <- function(df_gp, df_spells) {
  df_gp |>
    filter(gp >= 17) |>
    cross_join(df_spells) |>
    # end > gp_start drops one-day mandates on the first day (e.g. 13 MPs on
    # 15 Jan 1996 who were sworn in and resigned the same day)
    filter(start <= gp_start, end > gp_start) |>
    distinct(gp, pad_intern, .keep_all = TRUE)
}

# NEOS entered parliament in the XXV. period (2013); explicit NA rows created by
# complete() are only needed for the Greens' break 2017-2019
fn_drop_neos_early <- function(df) {
  filter(df, !(party_s == "NEOS" & gp_start < df_gp$gp_start[df_gp$gp == 25]))
}

# plot a metric per party over time, in one panel or one panel per party;
# df needs: gp_start, party_s, value; optionally lo and hi for vertical bars
fn_plot_party_metric <- function(df, title, subtitle, y_labels,
                                 variant = c("one_panel", "facets"), caption = txt_caption) {
  variant <- match.arg(variant)
  df <- df |>
    complete(gp_start, party_s) |>
    fn_drop_neos_early() |>
    mutate(party_s = factor(party_s, levels = vec_parties), is_greens = party_s == "Greens")
  has_bars <- all(c("lo", "hi") %in% names(df))

  if (variant == "one_panel") {
    pos <- position_dodge(width = 500)
    df_labels <- df |> filter(!is.na(value)) |> slice_max(gp_start, by = party_s)
    p <- ggplot(df, aes(x = gp_start, y = value, color = party_s, group = party_s))
    if (has_bars) {
      p <- p + geom_linerange(aes(ymin = lo, ymax = hi), position = pos,
                              linewidth = 0.5, alpha = 0.6, na.rm = TRUE)
    }
    p <- p +
      geom_line(aes(linewidth = is_greens), position = pos, na.rm = TRUE) +
      geom_point(aes(size = is_greens), position = pos, na.rm = TRUE) +
      ggrepel::geom_text_repel(
        data = df_labels, aes(label = party_s),
        position = position_nudge(x = 500), hjust = 0, direction = "y",
        size = 3.2, fontface = "bold", segment.color = NA, seed = 1
      ) +
      scale_linewidth_manual(values = c(`TRUE` = 1.2, `FALSE` = 0.6), guide = "none") +
      scale_size_manual(values = c(`TRUE` = 2.3, `FALSE` = 1.6), guide = "none") +
      scale_x_date(breaks = df_gp$gp_start[df_gp$gp >= 17], labels = \(x) year(x),
                   expand = expansion(mult = c(0.02, 0.07))) +
      theme(axis.text.x = element_text(size = rel(0.75)))
  } else {
    p <- ggplot(df, aes(x = gp_start, y = value, color = party_s))
    if (has_bars) {
      p <- p +
        geom_linerange(aes(ymin = lo, ymax = hi), linewidth = 0.9, alpha = 0.45, na.rm = TRUE)
    }
    p <- p +
      geom_line(linewidth = 0.8, na.rm = TRUE) +
      geom_point(size = 1.8, na.rm = TRUE) +
      facet_wrap(~party_s, nrow = 1) +
      scale_x_date(
        breaks = as.Date(paste0(c(1990, 2005, 2020), "-01-01")), date_labels = "%Y"
      ) +
      theme(panel.spacing = unit(0.4, "cm"))
  }

  p +
    scale_color_manual(values = vec_party_colors, guide = "none") +
    scale_y_continuous(labels = y_labels) +
    labs(title = title, subtitle = subtitle, caption = caption) +
    theme(panel.grid.major.x = element_line(color = "grey95"))
}
