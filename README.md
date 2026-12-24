# datareuseR

**From the search to the report: find, assess, prepare, analyse, cite and share open data, in R.**

*[Guía en español](vignettes/guia.Rmd)*

## Without writing code

```r
library(datareuseR)
dr_app()              # dr_app("es") in Spanish
```

Search for data or open your own file, review it, draw charts, and save clean
data, tables for Word or Excel, charts at 300 dpi, a report, the citation, and
the R code that repeats it all. It runs on your computer.

## Installation

```r
install.packages("remotes")
remotes::install_github("pablosancheznunez/datareuseR")
install.packages(c("shiny", "readxl"))   # for the application and Excel files
```

## In one step

```r
res <- dr_search("bibliobuses", country = "es", format = "CSV", max = 1)
r <- dr_reuse(res, "datos")
browseURL(r$files[["report"]])
```

## What it does

| Step | Functions |
|---|---|
| Find | `dr_search()`, `dr_dataset()`, `dr_download()`: datasets from data.europa.eu, including national catalogues such as datos.gob.es; filters by country, licence, date and high-value datasets; `dr_source()`: data from anywhere else; `dr_check_links()` and `dr_verify()`: broken links, and data that changed after the download |
| Assess | `dr_licence_normalise()`, `dr_format_normalise()`, `dr_stars()` (five-star open data), `dr_metadata_check()` (DCAT-AP checklist by FAIR dimension, with the official MQA score), `dr_profile()` (publishers and infomediaries), `dr_licence_compatible()` (can these data be combined?), `dr_report()` (HTML report) |
| Prepare | `dr_read()`: CSV, Excel, JSON, GeoJSON and ZIP files; `dr_check_csv()` and `dr_clean_csv()`: find and fix problems, with a log of every change |
| Analyse | `dr_describe()`, `dr_aggregate()`, `dr_trend()`, `dr_relations()`; `dr_compare()`: what changed between two versions; `dr_join()`: join data whose keys are written differently |
| Visualise | `dr_plot()`, `dr_plot_search()`: charts with their source; `dr_explore()`: web report on the data |
| Write | `dr_protocol()`: record of the search, with counts and text for the methods section; `dr_codebook()`: data dictionary; `dr_cite()`: citations, as text or BibTeX; `dr_export()`: tables for Word, Excel and LaTeX |
| Share | `dr_replication()`: folder with data, code, dictionary, sources and licences, ready to deposit; `dr_dcat()`, `dr_write_dcat()`, `dr_validate_dcat()`: DCAT-AP metadata |

Licences and formats are kept in tables that `dr_update_tables()` brings up to
date without installing a new version.

## What it does not do

It has no statistical models or hypothesis testing beyond simple associations
and trends: the data it returns are ordinary data frames, ready for the
packages you already use. Licence advice is guidance, not legal advice.

See `vignette("datareuseR")` and, in Spanish, `vignette("guia")`.
