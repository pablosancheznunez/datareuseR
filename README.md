# datareuseR

**Find, assess and describe open data for reuse, in R.**

| Step | Functions |
|---|---|
| Find | `dr_search()`, `dr_dataset()`, `dr_download()`: datasets from data.europa.eu, including national catalogues such as datos.gob.es (`catalog = "datos-gob-es"`); filters by country, licence, date and high-value datasets; `dr_parse_search()` for saved responses; `dr_check_links()` and `dr_verify()`: broken links, and data that changed after the download |
| Assess | `dr_licence_normalise()`, `dr_format_normalise()`, `dr_stars()` (five-star open data), `dr_metadata_check()` (DCAT-AP checklist by FAIR dimension, with the official MQA score), `dr_profile()` (publishers and infomediaries), `dr_licence_compatible()` (can these data be combined?), `dr_report()` (HTML report) |
| Prepare | `dr_check_csv()`: encoding, separators, headers, numeric formats, total rows; `dr_clean_csv()`: fixes them and logs every change |
| Describe | `dr_dcat()`, `dr_write_dcat()`, `dr_validate_dcat()`: DCAT-AP metadata in JSON-LD; `dr_cite()`: attribution in English or Spanish |

Reference tables (`dr_licences()`, `dr_formats()`, `dr_themes()`) are
shipped as CSV files in `inst/extdata/`.

## Installation

```r
install.packages("datareuseR")
```

## Example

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
```

See `vignette("datareuseR")`.
