# Legal Seasonality

All code is in `index.qmd`. From the blog root, preview the draft with the four bundled data snapshots.

```sh
quarto preview posts/2026-12-12-legal-seasonality/index.qmd
```

The post uses Quarto, R, tidyverse, dplyr 1.2.0 or later, lubridate, knitr, ragg and ggtext. The original snapshots used [ParlAT 0.1.0](https://github.com/werkstattcodes/ParlAT/tree/8a9f8fec43bc50b183b639d20ee68a13d05cf1e7). The default render works offline.

To export the monthly counts, sitting and speech summaries and legislative period shares to `data/derived/`, run the following command.

```sh
quarto render posts/2026-12-12-legal-seasonality/index.qmd -P export_tables:true
```

To replace the snapshots from Parliament, add `-P refresh:true`. This requires ParlAT, httr2 and jsonlite. The list queries span seven terms. For each BNR, the refresh reads the decision and linked dossier from the official API. It saves the third-reading entry, date, linked document type and backlink check in `third-readings.rds`. Fetching opening times and speech registers takes two further requests per regular or special sitting. Empty speaker lists get an additional register check. A full refresh can take a while and restarts from the beginning if interrupted. This draft fixes the cutoff at 12 December 2026 and covers terms XXII–XXVIII.

## Reading the counts

- Count one bill per linked dossier with an explicit successful third reading. Use the vote date and include all origins. Treaty approvals and repeat decisions without a new third reading are excluded. The code checks the totals against Parliament’s 2024, 2025 and XXVII figures. See [Parliament’s methodology](https://www.parlament.gv.at/recherchieren/open-data/showcases/Welche-Gesetzesinitiativen-sind-erfolgreich).
- Count government bills (RV) classified as federal legislation by receipt date regardless of outcome. The two series do not track the same cohort.
- Include zero months and compare 2026 separately with 2004–2025. Term starts identify election years in this sample.
- Use numbered regular and special sittings for speech registers. Split overnight intervals at Vienna midnight for sitting hours. Exclude days with incomplete clocks and keep valid registers with zero completed contributions.

Source: [Austrian Parliament open data, CC BY 4.0](https://www.parlament.gv.at/recherchieren/open-data/daten-und-lizenz).
