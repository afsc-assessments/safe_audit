# SAFE audit bundle

Files included:

- `npfmcSAFE.R` — scraper/crawler functions
- `safe_audit.qmd` — Quarto report using the scraper
- `README_SAFE_audit.md` — this note

The NOAA path now crawls both:

- annual NOAA groundfish pages for 2013 onward
- REFM annual assessment pages for 2006-2012
- the NOAA `1998–2012` historical archive page, including any older year pages or direct document links it exposes
- NOAA `resource/data` cover pages are resolved to their underlying downloadable files when possible, so the catalog prefers terminal PDFs over wrapper pages

## Basic use

In R:

```r
source("npfmcSAFE.R")

safe_catalog <- build_safe_catalog(crawl_noaa = TRUE, quietly = FALSE)
write_safe_outputs(safe_catalog, out_dir = "outputs")
```

To render the report:

```bash
quarto render safe_audit.qmd
```

or inside R:

```r
quarto::quarto_render("safe_audit.qmd")
```

## Outputs written by the report

- `outputs/safe_catalog.csv`
- `outputs/safe_stock_inventory.csv`
- `outputs/safe_anomalies.csv`
- `outputs/safe_filename_collisions.csv`
- `outputs/safe_year_source_counts.csv`
- `outputs/safe_resolved_noaa_terminal_links.csv`

## Packages used

The R script expects:

- rvest
- xml2
- dplyr
- stringr
- purrr
- tidyr
- tibble
- readr
- ggplot2

The Quarto document also expects:

- gt
- scales

## Stock-structure evidence

`outputs/safe_stock_structure_evidence.csv` is a curated source register used by
the Stock Structure section. It keeps original evaluations, documented reviews,
historical inventory entries, and requests separate. A row is a source record,
not an additional SAFE assessment. Update it from primary records and retain
links to both the document and the review when available.

## 2026 Council chapter crosswalk

`outputs/safe_2026_council_links.csv` is a reviewed snapshot of
[Council meeting 7163](https://meetings.npfmc.org/Meeting/Details/7163).
Each agenda posting retains its original label, direct attachment URL,
attachment ID, region and product. The two postings for Alaska-wide sablefish
are kept in the crosswalk and deduplicated by attachment ID in the combined
catalog. Stock-chapter counts exclude introductions and supporting products;
catch reports and harvest projections are tagged explicitly. The Ianelli
byline column records verified appearances on these documents; contributions
to the introductions are separate.

To refresh the derived outputs for this crosswalk without re-crawling the
historical archive:

```r
source("npfmcSAFE.R")
safe_catalog <- readr::read_csv("outputs/safe_catalog.csv", show_col_types = FALSE)
write_safe_outputs(add_safe_2026_council(safe_catalog), "outputs")
```

When refreshing the snapshot, reconcile every attachment against the agenda
and confirm product categories against the files. After rendering, publish
both `safe_audit.html` and its identical `index.html` entry point.
