# datareuseR

**From the search to the report: find, assess, prepare, analyse and describe open data, in R.**

| Step | Functions |
|---|---|
| Find | `dr_search()`, `dr_dataset()`, `dr_download()`: datasets from data.europa.eu, including national catalogues such as datos.gob.es (`catalog = "datos-gob-es"`); filters by country, licence, date and high-value datasets; `dr_parse_search()` for saved responses; `dr_check_links()` and `dr_verify()`: broken links, and data that changed after the download |
| Assess | `dr_licence_normalise()`, `dr_format_normalise()`, `dr_stars()` (five-star open data), `dr_metadata_check()` (DCAT-AP checklist by FAIR dimension, with the official MQA score), `dr_profile()` (publishers and infomediaries), `dr_licence_compatible()` (can these data be combined?), `dr_report()` (HTML report) |
| Prepare | `dr_check_csv()`: encoding, separators, headers, numeric formats, total rows; `dr_clean_csv()`: fixes them and logs every change |
| Analyse | `dr_read()`, `dr_describe()`, `dr_aggregate()`, `dr_trend()`, `dr_relations()`; `dr_compare()`: what changed between two versions; `dr_join()`: join data whose keys are written differently |
| Visualise | `dr_plot()`, `dr_plot_search()`: charts with their source; `dr_explore()`: web report on the data |
| Describe | `dr_dcat()`, `dr_write_dcat()`, `dr_validate_dcat()`: DCAT-AP metadata in JSON-LD; `dr_cite()`: attribution in English or Spanish |

Reference tables (`dr_licences()`, `dr_formats()`, `dr_themes()`) are
shipped as CSV files in `inst/extdata/`.

## Installation

```r
install.packages("datareuseR")
```

## Example

The whole journey in one step:

```r
res <- dr_search("bibliobuses", country = "es", format = "CSV", max = 1)
r <- dr_reuse(res, "datos", lang = "es")
browseURL(r$files[["report"]])
```

Step by step:

```r
library(datareuseR)

res <- dr_search("bibliotecas", catalog = "datos-gob-es", max = 200)
table(res$distributions$licence_id, useNA = "ifany")
summary(dr_metadata_check(res)$overall)
dr_profile(res)

dr_report(res, "report.html")

path <- dr_download(res$distributions[res$distributions$format %in% "CSV", ][1, ], "datos")
dr_check_csv(path)
clean <- dr_clean_csv(path, file = "clean.csv")
clean$log

d <- dr_read(path)
dr_describe(d)
dr_plot(d, names(d)[1])
```

See `vignette("datareuseR")`.
