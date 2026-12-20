# The legislative Christmas rush

Run `quarto preview posts/2026-12-12-legal-seasonality/index.qmd` from the blog root with Quarto, ParlAT, tidyverse, lubridate, ggtext, jsonlite, scales, knitr and ragg installed.

All analysis and plotting code lives in the QMD. Each render queries Parliament directly. Allow time for thousands of individual dossier and sitting requests. The draft reads and writes no data snapshots.

The unit is one initiative URL from terms XX–XXVIII. RV, A and BUA cover government, MP and committee bills. The list supplies the tabling date. Only an explicit successful third reading supplies a passage date. An empty date does not imply rejection.

The heatmap and term chart include the partial first year, starting 15 January 1996. Historical comparisons use 1997–2025. The highlighted year is 2026 through the render date in Vienna.
