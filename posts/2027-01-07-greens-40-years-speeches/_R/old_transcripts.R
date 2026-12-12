# Speeches of Green MPs in the scanned stenographic records of the XVII. and
# XVIII. legislative period (1986-1994), for which the Parliament provides no
# structured data on speeches.
#
# The records are scanned PDFs with an OCR text layer; the text is extracted with
# `pdftools::pdf_text(raw = TRUE)`. Each speech starts with a line such as
#   12.58
#   Abgeordneter Dr. Pilz (Grüne): Herr Präsident! ...
# The duration is the time between this stamp and the next one.
#
# Expects the tidyverse (stringr, purrr, dplyr, tidyr, tibble, readr) to be attached.

# --- parsing -----------------------------------------------------------------

# a line holding nothing but a time stamp, e.g. "12.58" (OCR: also "12,58", "12. 58")
rx_stamp <- "(?m)^[ \\t]*([0-2]?\\d)[.,] ?([0-5]\\d)[ \\t]*$"

# OCR sometimes splits words ("Abgeord nete"): allow a space between letters
rx_abg <- "A ?b ?g ?e ?o ?r ?d ?n ?e ?t ?e ?r?"

# "Abgeordneter Dr. Pilz (Grüne):" at the start of a line; the name may wrap onto
# one further line; optional second bracket, e.g. "(Grüne) (zur Geschäftsbehandlung):"
rx_speaker <- paste0(
  "(?m)^[ \\t]*(", rx_abg, ")[ \\t]+([^:()\\n]{2,80}?(?:\\n[^:()\\n]{1,50}?)?)",
  "\\s*\\(([^()\\n]{2,40})\\)(?:\\s*\\([^()\\n]{2,40}\\))?\\s*:"
)

# anybody who gives a speech (MPs, members of government, rapporteurs)
rx_any_speaker <- paste0(
  "(?m)^[ \\t]*(", rx_abg, "|Bundesminister(in)?|Staatssekretär(in)?|Bundeskanzler(in)?|",
  "Vizekanzler(in)?|Berichterstatter(in)?)\\b[^:\\n]{0,90}(\\n[^:\\n]{1,50})?:"
)

# question time is not a debate (and not included in the later structured data).
# Words may be hyphenated or broken across lines ("gelan-\ngen", "Frage-\nstunde").
rx_fs <- "Frage(-\\s*)?stunde"
rx_qt_start <- paste0("(gelangen|gelan-\\s*gen|kommen)(\\s+nun|\\s+jetzt)?\\s+zur\\s+", rx_fs)
rx_qt_end <- paste(
  paste0(rx_fs, "\\s+ist\\s+(somit\\s+|damit\\s+|daher\\s+|nunmehr\\s+)?beendet"),
  paste0("(damit|somit)\\s+ist\\s+die\\s+", rx_fs, "\\s+beendet"),
  paste0(rx_fs, "\\s+beendet"),
  paste0("Minuten\\s+der\\s+", rx_fs, "\\s+sind\\s+abgelau"),
  paste0("beende\\s+(jetzt\\s+|nun\\s+)?die\\s+(erste\\s+|zweite\\s+)?", rx_fs),
  sep = "|"
)

fn_parse_sitting <- function(file) {
  txt <- read_file(file)
  stamp_loc <- str_locate_all(txt, rx_stamp)[[1]]
  stamp_val <- str_match_all(txt, rx_stamp)[[1]]
  df_stamps <- tibble(
    pos_start = stamp_loc[, "start"], pos_end = stamp_loc[, "end"],
    minutes = as.numeric(stamp_val[, 2]) * 60 + as.numeric(stamp_val[, 3])
  )
  other_speakers <- str_locate_all(txt, rx_any_speaker)[[1]][, "start"]

  spk_loc <- str_locate_all(txt, rx_speaker)[[1]]
  spk_val <- str_match_all(txt, rx_speaker)[[1]]
  if (nrow(spk_loc) == 0) return(tibble())

  # spans of question time (a sitting can have more than one): from the
  # announcement to "... beendet" before the next announcement; without that
  # phrase, up to the next stamp; without a later stamp, to the end of the text
  qt_start <- str_locate_all(txt, rx_qt_start)[[1]][, "start"]
  qt_end_phrase <- str_locate_all(txt, rx_qt_end)[[1]][, "end"]
  qt_end <- map_dbl(seq_along(qt_start), \(i) {
    s <- qt_start[i]
    next_start <- c(qt_start[-seq_len(i)], Inf)[1]
    c(
      qt_end_phrase[qt_end_phrase > s & qt_end_phrase < next_start],
      df_stamps$pos_start[df_stamps$pos_start > s],
      str_length(txt)
    )[1]
  })
  in_question_time <- \(p) any(p > qt_start & p < qt_end)

  tibble(
    pos = spk_loc[, "start"],
    name_raw = str_squish(spk_val[, 3]),
    party_raw = str_squish(spk_val[, 4])
  ) |>
    filter(!map_lgl(pos, in_question_time)) |>
    mutate(
      # start: a stamp right before the speaker line
      start_min = map_dbl(pos, \(p) {
        s <- df_stamps |> filter(pos_end < p, p - pos_end <= 6)
        if (nrow(s) > 0) s$minutes[nrow(s)] else NA_real_
      }),
      # end: the next stamp - unless somebody else starts speaking before it
      # (otherwise a speech without stamp would be added to the previous one)
      end_pos = map_dbl(pos, \(p) {
        s <- df_stamps |> filter(pos_start > p)
        if (nrow(s) == 0) {
          return(NA_real_)
        }
        next_other <- other_speakers[other_speakers > p + 5][1]
        if (!is.na(next_other) && next_other < s$pos_start[1]) {
          return(NA_real_)
        }
        s$pos_start[1]
      }),
      end_min = df_stamps$minutes[match(end_pos, df_stamps$pos_start)],
      duration = end_min - start_min,
      duration = if_else(!is.na(duration) & duration < -12 * 60, duration + 24 * 60, duration),
      words = map2_int(pos, end_pos, \(p, e) {
        if (is.na(e)) NA_integer_ else str_count(str_sub(txt, p, e), "\\S+")
      })
    )
}

# --- matching speakers to Green MPs -----------------------------------------

fn_surname <- function(x) {
  x |>
    str_remove(",.*$") |>              # post-nominal titles
    str_remove_all("\\S*\\.\\S*\\s*") |> # pre-nominal titles (Dr., Mag., ...)
    str_squish() |>
    word(-1)
}

# OCR errors in short names which the fuzzy matching below cannot resolve.
# Exact lookups, not regexes: "\\Vabl" is the OCR string \Vabl (with a backslash).
ocr_fix <- c(
  "Wahl" = "Wabl", "\\Vabl" = "Wabl", "'Vabl" = "Wabl", "\\-Vabl" = "Wabl",
  "\\rVabl" = "Wabl", "Wabl. Abgeordneter Wahl" = "Wabl",
  "Srh" = "Srb", "8rb" = "Srb", "8rh" = "Srb", "Fox" = "Fux", "Fux." = "Fux",
  "Mag. Marijana Grandi.~s" = "Grandits"
)

# df: speeches with date and name_raw; df_green_mps: pad_intern, name, start, end
fn_match_greens <- function(df, df_green_mps) {
  df_cand <- df_green_mps |>
    mutate(part = str_split(str_to_lower(fn_surname(name)), "-")) |>
    unnest(part)

  df <- mutate(df, row = row_number())

  # 1st pass: surname (or a part of a double name), one OCR error allowed for
  # names with at least five letters
  pass1 <- df |>
    mutate(part_raw = str_split(str_to_lower(fn_surname(name_raw)), "-")) |>
    unnest(part_raw) |>
    select(row, date, part_raw) |>
    inner_join(df_cand, join_by(between(date, start, end)), relationship = "many-to-many") |>
    mutate(dist = map2_int(part_raw, part, \(a, b) as.integer(adist(a, b)))) |>
    filter(dist == 0 | (dist == 1 & nchar(part) >= 5)) |>
    slice_min(dist, by = row, with_ties = TRUE) |>
    summarise(pad1 = if (n_distinct(pad_intern) == 1) first(pad_intern) else NA_integer_, .by = row)

  # 2nd pass: known OCR errors, and names with spaces inside ("Karl Ö l linger")
  pass2 <- df |>
    anti_join(filter(pass1, !is.na(pad1)), by = "row") |>
    mutate(
      collapsed = coalesce(ocr_fix[name_raw], name_raw) |>
        str_remove_all("[^[:alpha:]]") |>
        str_to_lower()
    ) |>
    select(row, date, collapsed) |>
    inner_join(mutate(df_green_mps, surname = str_to_lower(fn_surname(name))),
               join_by(between(date, start, end)), relationship = "many-to-many") |>
    filter(str_detect(collapsed, fixed(surname))) |>
    summarise(pad2 = if (n_distinct(pad_intern) == 1) first(pad_intern) else NA_integer_, .by = row)

  df |>
    left_join(pass1, by = "row") |>
    left_join(pass2, by = "row") |>
    mutate(pad_intern = coalesce(pad1, pad2)) |>
    select(-row, -pad1, -pad2)
}

# --- plausibility of durations -----------------------------------------------

# OCR errors in time stamps produce absurd durations (e.g. "11.38" read for "0.38").
# Durations are kept only if they are positive and the speaking rate is plausible.
# Calibrated against the
# structured data of the XIX. period: correctly measured speeches lie between 95
# and 177 words per minute (1st and 99th percentile).
fn_plausible_duration <- function(duration, words) {
  ok <- !is.na(duration) & duration > 0 &
    ((duration >= 1 & between(words / duration, 80, 200)) | (duration < 1 & words <= 200))
  if_else(ok, duration, NA_real_)
}
