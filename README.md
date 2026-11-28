# datareuseR

**Find, assess and describe open data for reuse, in R.**

| Step | Functions |
|---|---|
| Find | `dr_search()`, `dr_dataset()`, `dr_download()`: datasets from data.europa.eu, including national catalogues such as datos.gob.es (`catalog = "datos-gob-es"`); `dr_parse_search()` for saved responses |
| Assess | `dr_licence_normalise()`, `dr_format_normalise()`, `dr_stars()` (five-star open data), `dr_metadata_check()` (DCAT-AP checklist by FAIR dimension, with the official MQA score), `dr_profile()` (publishers and infomediaries) |
| Prepare | `dr_check_csv()`: encoding, separators, headers, numeric formats, total rows |
| Describe | `dr_dcat()`, `dr_write_dcat()`: DCAT-AP metadata in JSON-LD |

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

dr_check_csv(dr_download(res$distributions[res$distributions$format %in% "CSV", ][1, ], "datos"))
```

See `vignette("datareuseR")`.
