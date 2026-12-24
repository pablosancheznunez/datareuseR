# datareuseR

**From the search to the report: find, assess, prepare, analyse, cite and share open data, in R.**

*[Guía en español](vignettes/guia.Rmd)*

## Without writing code

```r
library(datareuseR)
dr_app()              # dr_app("es") in Spanish
```

![The application: 499 datasets about libraries in Spain, one mark each, with those of 2024 to 2026 chosen](.github/app.jpg)

Search for a topic and see all its datasets as a field: one mark each, with its
shape for the format and its colour for the licence. Drag to choose a zone,
follow the flows from publisher to licence, see which keywords go together and
compare publishers, themes or countries. Then open a dataset, or your own file,
combine it with another, filter it, draw charts, summarise by groups, measure trends and associations, and gather
the results in a report for Word. It also saves the clean data, the citation
and the R code that repeats it all. It runs on your computer.

To try it without installing anything, open the [web version](https://pablosancheznunez.com/datareuseR/).
Many portals do not allow downloads from a web page: there, download the file
yourself and open it. The installed version has no such limit.

## Installation

```r
install.packages("remotes")
remotes::install_github("pablosancheznunez/datareuseR")
install.packages(c("shiny", "readxl"))   # for the application and Excel files
install.packages("svglite")              # only for SVG charts in a Mac without XQuartz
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
| Map a topic | `dr_landscape()`: the results of a search as one table, with what can be used now; `dr_landscape_by()`: compare publishers, themes, countries or years; `dr_keywords()`: keywords that go together; `dr_plot_landscape()`: field, flows, keywords and comparison |
| Prepare | `dr_read()`: CSV, Excel, JSON, GeoJSON and ZIP files; `dr_check_csv()` and `dr_clean_csv()`: find and fix problems, with a log of every change |
| Analyse | `dr_describe()`, `dr_aggregate()`, `dr_trend()`, `dr_relations()`; `dr_compare()`: what changed between two versions; `dr_stack()`: put together files with the same columns; `dr_join()`: join data whose keys are written differently |
| Visualise | `dr_plot()`, `dr_plot_search()`: charts with their source; `dr_caption()`: description of a chart in words; `dr_explore()`: web report on the data |
| Write | `dr_protocol()`: record of the search, with counts and text for the methods section; `dr_codebook()`: data dictionary; `dr_cite()`: citations, as text or BibTeX; `dr_export()`: tables for Word, Excel and LaTeX, and reports with charts and texts |
| Share | `dr_replication()`: folder with data, code, dictionary, sources and licences, ready to deposit; `dr_dcat()`, `dr_write_dcat()`, `dr_validate_dcat()`: DCAT-AP metadata |

Licences and formats are kept in tables that `dr_update_tables()` brings up to
date without installing a new version.

## Does it read files correctly?

It was tested with 222 real files of 14 countries. In the 212 with data,
10,837,939 values were compared with an independent reading: 3 were different.
See the [method, results and limits](validacion/README.md).

## For class

[Exercises in Spanish](clase), with data, solutions and rubric; they can also
be [opened on the web](https://pablosancheznunez.com/datareuseR/clase/).

## What it does not do

It has no statistical models or hypothesis testing beyond simple associations
and trends: the data it returns are ordinary data frames, ready for the
packages you already use. Licence advice is guidance, not legal advice.

See `vignette("datareuseR")` and, in Spanish, `vignette("guia")`.
