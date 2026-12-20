# Legal Seasonality

This Quarto draft studies the timing of BNR decisions in Austria’s Nationalrat. The main comparison uses complete calendar years from 2004 to 2025. The snapshot closes on 12 December 2026, so the current legislative period and calendar year have partial coverage. The last scheduled Nationalrat sitting was on 11 December. Yellow circles mark 2026 in the election comparison and gold diamonds mark it in the other boxplots and bar charts. The heatmap includes a 2026 row and outlines December. The ongoing term, the busiest-day ranking and the recess analysis include the December sittings. [Nationalrat work plan](https://www.parlament.gv.at/dokument/swbrett/80300/0010/Arbeitsplan_Nationalrat_September_2026_bis_Juli_2027.pdf#page=2)

## Reproduce the analysis

From the post directory, run the analysis against the bundled, compact API snapshots. It writes the tidy tables and audit exports to `data/derived/`.

```sh
Rscript R/run_analysis.R
```

From the blog repository root, start a local Quarto preview and open the URL printed in the terminal. Preview mode displays drafts.

```sh
quarto preview posts/2026-12-12-legal-seasonality/index.qmd
```

Analysis requires R, tidyverse, dplyr 1.2.0 or later, and lubridate. The Quarto document also uses knitr, ragg and ggtext. Refreshing the source data additionally uses httr2 and ParlAT. The snapshot was retrieved with ParlAT 0.1.0 at commit [8a9f8fe](https://github.com/werkstattcodes/ParlAT/tree/8a9f8fec43bc50b183b639d20ee68a13d05cf1e7) and analysed with R 4.6.2. The RDS snapshot records the exact package revision and retrieval time.

To refresh the snapshot, run the four retrieval scripts from the post directory. They query public Parliament data and can take several minutes. They keep resumable caches in `data/raw/`. Use an empty cache directory for a fresh pull of already downloaded records. Set `LEGAL_AS_OF` to an ISO date to advance the cutoff deliberately. The scripts cover XXII through XXVIII and should be updated when a new legislative period begins.

```sh
Rscript R/retrieve_data.R
Rscript R/retrieve_government_bills.R
Rscript R/retrieve_evidence.R
Rscript R/retrieve_sittings.R
Rscript R/run_analysis.R
```

## Source records and unit

- `ParlAT::get_items(institution = "NR", legis_period = gp, item = "RV")` supplies government bills. Count one unique dossier of type `Regierungsvorlage: Bundes(verfassungs)gesetz` on its receipt date, regardless of later adoption. The submission and decision series use different populations. The monthly counts include zeroes and use the same cutoff. [Example receipt record](https://www.parlament.gv.at/gegenstand/XXVIII/I/826)
- `ParlAT::get_items(institution = "NR", legis_period = gp, item = "BNR", type_doc = "BNR")` retrieves candidate Nationalrat decisions by term. The Parliament documents coverage from XXII. The query returned no decision records for XXI. The broader `item = "BNR"` filter also returned other resolution types. Inspect `type_doc`, `item_url`, `date`, `subject`, `topics` and `keywords` before using them. [Parliament’s decision dataset](https://www.parlament.gv.at/recherchieren/open-data/daten-und-lizenz/beschluesse)
- `ParlAT::get_item_details(url, votes = FALSE)` was used to inspect decision detail records. The retrieval script batches requests to the same official JSON endpoint and stores the decision description, stage dates and linked dossiers. The linked-document pass checks years with older metadata, records with conflicting dates, and every candidate whose initial classification is unresolved. It follows a committee report’s primary item where available. To use a linked third-reading date, the source must cite the exact BNR identifier and yield a unique successful third-reading date. [Parliament’s explanation of the Nationalrat stage](https://www.parlament.gv.at/verstehen/gesetzgebung/weg-eines-gesetzes/nationalrat)
- `ParlAT::get_plenary_meetings(institution = "NR", legis_period = gp, meeting_and_activities = "meetings")` supplies the term, sitting number, opening date, title, type and URL. It returns numbered regular, special and follow-on sittings, as well as occasional unnumbered archival supplements. The supplements are excluded. Explicit continuation dates in the sitting titles also count as occupied dates. [Parliament’s plenary dataset](https://www.parlament.gv.at/recherchieren/open-data/daten-und-lizenz/plenarsitzungen)
- `ParlAT::get_legis_periods(legis_period = 22:28)` supplies the term boundaries. Nationalrat election years come from the Interior Ministry. The calendar-year summary gives each year equal weight. The term summary uses all observed dates within each term. [Interior Ministry election archive](https://www.bmi.gv.at/412/nationalratswahlen/historischer_rueckblick.html)

Count every unique `GP/BNR/number` once, including treaties and repeat votes. The narrower federal-law classification is used only for the published benchmarks and the comparison in the appendix. A successful third reading or explicit legislative wording identifies a federal law, excluding repeat votes.

For the adoption date, the code prefers a linked successful vote. Otherwise it uses the decision heading or the Nationalrat stage, giving priority to a date supported by the sitting calendar when the two disagree. A dossier list date is the last fallback. For example, [148/BNR in XXII](https://www.parlament.gv.at/gegenstand/XXII/BNR/148) lists 2 February 2004 in its timeline, while the [linked report](https://www.parlament.gv.at/gegenstand/XXII/I/348) records a successful third reading on 29 January. The audit table retains the competing dates and the chosen source. The raw decision and plenary data are from the Austrian Parliament under CC BY 4.0. [Open-data terms](https://www.parlament.gv.at/recherchieren/open-data/daten-und-lizenz)

## Data outputs and denominators

| Table | Unit | Contents |
| --- | --- | --- |
| `legislation.csv` | One BNR decision | ID, source URL, term, title, calendar and ISO dates, linked meeting when identifiable, topic, partial origin, and seasonal and budget flags |
| `meetings.csv` | One numbered plenary sitting | Opening date, term, meeting number, type, title and source URL |
| `meeting_activity.csv` | One numbered plenary sitting | Linked decisions and a decision count marked missing when decisions could fall in more than one meeting on the same date |
| `day_activity.csv` | One calendar date with a sitting or eligible decision | Numbered sittings on the date, recorded-sitting flag, decision count, and calendar and year flags |
| `bill_months.csv` | Calendar month and year | Government submissions, BNR decisions and a Nationalrat election-year flag |
| `monthly.csv`, `weekly.csv` | One calendar month or Monday-start ISO week | Output, output matched to a sitting date, number of sitting days and output per sitting day, including weeks and months with no decisions |
| `monthly_profile.csv`, `period_monthly.csv`, `period_profile.csv` | One month, term-month, or term | Complete-year monthly cycle, within-term shares and sitting-day rates |
| `sensitivity.csv`, `recess_window.csv`, `recess_weeks.csv`, `busiest_days.csv` | Analytical summaries | Budget, election, early COVID and early-coverage checks, final regular sitting weeks and the ten busiest days |
| `decision_audit.csv`, `benchmark.csv` | Candidate BNR record or published count | Classification, competing dates and date-match status, plus comparisons with selected published Nationalrat counts |

Use the calendar year of each term start from `get_legis_periods()` as the election year. This matches the [Interior Ministry archive](https://www.bmi.gv.at/412/nationalratswahlen/historischer_rueckblick.html) for GP XXII–XXVIII. Recheck for elections and first sittings in different years. All boxplots use red circles for the whole calendar year of each Nationalrat election (2006, 2008, 2013, 2017, 2019 and 2024) and blue circles for other complete years. The election comparison uses transparent boxes for each group and yellow circles for 2026. Other boxplots combine both groups and use gold diamonds for 2026. The monthly maxima on the two count plots include 2026 and use the latest year in a tie.

Multiple numbered sittings on the same date count as one sitting day. Days with a recorded sitting and zero qualifying decisions stay in the denominator. The calendar counts include unmatched decisions. The rate numerator uses only decisions matched to recorded sitting days. Missing sitting numbers on days with multiple sittings preserve uncertainty about attribution by meeting without affecting daily totals. Weekly dates pair ISO week number with ISO week-year. The first and last weeks can be partial.

For 2026, `share_observed` divides each month’s decisions by the total through the cutoff. The complete-year measure `share_annual` stays missing for partial years. The sitting-frequency bars use mean sitting days per calendar month so that one year can be compared with the historical average. The rate bars pool matched decisions and sitting days before dividing. August 2026 has zero sittings and an undefined rate.

The month-window analysis groups June–July and November–December. The alternative window uses the last two ISO weeks with regular sittings in each band and counts every recorded sitting day within those selected week-and-month combinations. The recess table calculates shares separately for the historical sample and 2026 to date. The annual work plans and published session dates would support a deeper audit of recess dates, especially in election years.

Core budget legislation is identified by federal-budget keywords or explicit finance, budget framework and budget implementation act names. The broad definition also removes items tagged `Budget und Finanzen`. Neither changes the sitting calendar. Budget labels and multilingual or historical item descriptions can be incomplete. The main series starts in 2004 because the federal-law subset reconstructs 90 laws in 2003, compared with 110 in Parliament’s published XXII-period statistics. The corresponding 2004, 2005 and 2006 tallies reconstruct the published within-term counts. The 2003 records stay in the data exports and in the XXII term comparison with a coverage flag. The sensitivity table reports what happens when 2003 is included and, separately, when the sample begins in 2007. [XXII-period statistics](https://www.parlament.gv.at/dokument/archiv/01ParlTransparent07-06.pdf#page=14) Origin is populated only where a direct reference or an audited linked document supports it. The draft makes no comparison by government or origin because coverage needs a separate linkage audit. It also leaves procedure times and package size for that next stage.

## Sitting duration and plenary speeches

`get_plenary_meeting_details()` returns opening and closing times. Its `details_on = "speakers"` view supplies the speech status, type and duration. The retrieval script batches the same official JSON requests and retains clock fields and anonymous speech records keyed by sitting, agenda segment and contribution number. A finished speech can contribute to the count even if it has no usable duration. The median uses positive recorded times.

The extension covers regular and special Nationalrat sittings. The day-level calculation merges overlapping intervals, splits overnight sittings at local midnight and uses elapsed opening-to-closing hours. Those hours include breaks. Days with missing or unusable clocks for any eligible sitting are excluded from the time comparison. The clock span must be positive, at most 24 hours, and cover every sitting date named in the register. For example, the June 2025 budget sitting spans 16–18 June in the register while the opening and closing fields cover only 16–17 June. Its dates are excluded from the time comparison. [The June 2025 budget sitting](https://www.parlament.gv.at/gegenstand/XXVIII/NRSITZ/32) Speech contributions are grouped by the calendar month in which the numbered sitting opened. Speech counts include all completed entries in the debate register, including brief interventions and contributions by members of government.

The primary comparison uses the available clock and speech records from 2004–2025. A sensitivity check uses the years in which usable clocks cover at least 95% of eligible dates and the debate register covers at least 95% of eligible numbered sittings. The coverage table gives these denominators for every year. The decision rate sums decisions and recorded hours on the same eligible dates before dividing. [Plenary open-data documentation](https://www.parlament.gv.at/recherchieren/open-data/daten-und-lizenz/plenarsitzungen)

| Table | Unit | Contents |
| --- | --- | --- |
| `floor_days.csv` | Calendar day with a regular or special sitting | Clock availability, elapsed hours and legislative decisions |
| `sitting_duration.csv` | Numbered regular or special sitting | Local opening and closing times, elapsed hours and coverage flags |
| `sitting_coverage.csv` | Calendar year | Coverage of opening and closing times and the speech register |
| `clock_coverage_by_month.csv` | Calendar month | Eligible and timed sitting days across the full sample |
| `sitting_speeches.csv` | Numbered sitting with a debate log | Counts of completed and timed contributions |
| `speeches.csv` | Completed contribution | Sitting, debate segment, contribution number, type and recorded duration in seconds |
| `sitting_year_month.csv` | Year and calendar month | Year-level values and sample sizes for the boxplots. Each point represents one year-month with usable data for the measure. The 2026 rows use the same clock and speech rules through 12 December. They appear as a separate overlay. The pooled summaries and historical clock and speech exports cover 2004–2025. |
| `sitting_monthly.csv`, `sitting_comparison.csv`, `sitting_high_coverage.csv` | Calendar month or seasonal group | Duration, decisions per hour, speech counts per sitting and median speech duration |
