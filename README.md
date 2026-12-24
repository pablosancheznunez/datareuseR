# datareuseR

[![CI](https://github.com/pablosancheznunez/datareuseR/actions/workflows/ci.yml/badge.svg?branch=main)](https://github.com/pablosancheznunez/datareuseR/actions/workflows/ci.yml)
[![License: MIT](https://img.shields.io/badge/license-MIT-1c27c4)](LICENSE.md)

**Know what you can do with any open data, and learn to do it.** Search a topic,
or paste the link or DOI of any dataset, and take it to the chart, the report and
the citation. An R package and an application, in English and Spanish, for doing research with open data
and for learning how it is done.

**[Open the application](https://pablosancheznunez.com/datareuseR/app/)** (nothing to install) |
[Documentation](https://pablosancheznunez.com/datareuseR/) |
[Guía en español](https://pablosancheznunez.com/datareuseR/articles/guia.html)

![The application after searching for libraries: 470 datasets, one mark each by year, with the 180 of 2024 to 2026 chosen](pkgdown/assets/img/field.jpg)

Each mark is a dataset of [data.europa.eu](https://data.europa.eu), which gathers
national catalogues such as datos.gob.es. The shape is the format and the colour
is the licence: yellow means open. Drag to choose a zone, then:

| Follow the flows from publisher to licence | See which keywords go together |
|---|---|
| ![Flow diagram from publishers to themes, formats and licences](pkgdown/assets/img/flows.jpg) | ![Map of linked keywords](pkgdown/assets/img/keywords.jpg) |

Open a dataset, or your own file, to review it, combine it with another, filter
it, draw charts, summarise by groups and measure trends and associations. Charts
are saved in PNG, SVG and PDF, on white or transparent, and tables for Word and
Excel. The application also writes the report and the citation of the data.

**Any dataset.** Besides the European portal, it opens persistent identifiers (DOI, Handle,
ARK, URN, PURL), pages of Zenodo, figshare, Dataverse or OSF, portals that use CKAN,
Opendatasoft or Socrata, and files on GitHub or any website.

**Learn while you work.** Next to every result you can unfold how to read it,
with what it does not prove, and how it is done in R, explained line by line.
There are also [exercises with solutions](https://pablosancheznunez.com/datareuseR/clase/), in Spanish.

> **En español:** busca un tema, o pega el enlace o el DOI de cualquier dataset, mira todos sus conjuntos de datos abiertos,
> averigua cuáles puedes reutilizar y llévatelos a la tabla, el gráfico, el informe
> y la cita. Aprende con tus propios datos: cada resultado explica cómo leerlo y enseña su código. Abre la [aplicación](https://pablosancheznunez.com/datareuseR/app/) o
> lee la [guía](https://pablosancheznunez.com/datareuseR/articles/guia.html).

## Installation

```r
install.packages("remotes")
remotes::install_github("pablosancheznunez/datareuseR")
install.packages(c("shiny", "readxl"))   # for the application and Excel files
install.packages("svglite")              # only for SVG charts in a Mac without XQuartz
```

Then `dr_app()`, or `dr_app("es")` in Spanish. It runs on your computer and your
files stay there. The web version has two limits: many portals do not let a web
page download their files (download them yourself and open them there), and it
reads up to 300 datasets for each search instead of 500.

## With code

```r
library(datareuseR)

s <- dr_search("libraries", max = 500)
l <- dr_landscape(s)                        # one row for each dataset
dr_landscape_by(l, "publisher")             # who publishes, and how much can be used
dr_plot_landscape(l[l$ready, ], "flows", file = "flows.png")
```

Or everything in one step, from the search to a report on the data:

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

## Practise

[Exercises with data and solutions](https://pablosancheznunez.com/datareuseR/clase/),
in Spanish, from the first search to a complete study. Their
[source](clase) includes a rubric.

## What it does not do

It has no statistical models or hypothesis testing beyond simple associations
and trends: the data it returns are ordinary data frames, ready for the
packages you already use. Licence advice is guidance, not legal advice.

## Citation and help

`citation("datareuseR")` gives the citation of the package, and `dr_cite()` that
of the data. Questions and errors go to the
[issues](https://github.com/pablosancheznunez/datareuseR/issues), in English or
Spanish. What changed in each version is in the
[news](https://pablosancheznunez.com/datareuseR/news/).
