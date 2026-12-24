# datareuseR

[![CI](https://github.com/pablosancheznunez/datareuseR/actions/workflows/ci.yml/badge.svg?branch=main)](https://github.com/pablosancheznunez/datareuseR/actions/workflows/ci.yml)
[![License: MIT](https://img.shields.io/badge/license-MIT-1c27c4)](LICENSE.md)

**Learn from any dataset.** Open your own file, or paste the link or DOI of any other,
to study it, combine it, draw it, describe it and cite it. Every result explains how to
read it and shows how it is done. An R package and an application, in English and Spanish,
for research, for teaching and for learning on your own.

**[Open the application](https://pablosancheznunez.com/datareuseR/app/)** (nothing to install) |
[Documentation](https://pablosancheznunez.com/datareuseR/) |
[Guía en español](https://pablosancheznunez.com/datareuseR/articles/guia.html)

![A table open in the application: each column is a stack of marks, and a line chart of loans by year](pkgdown/assets/img/chart.jpg)

**Any dataset.** Files on your computer (CSV, Excel, ODS, JSON, GeoJSON, SPSS, Stata, SAS,
Parquet, ZIP); persistent identifiers (DOI, Handle, ARK, URN, PURL); pages of Zenodo,
figshare, Dataverse or OSF; portals that use CKAN, Opendatasoft or Socrata; and files on
GitHub, public Google Sheets or any website.

**Learn while you work.** Next to every result you can unfold how to read it,
with what it does not prove, and how it is done in R, explained line by line.
There are also [exercises with solutions](https://pablosancheznunez.com/datareuseR/clase/), in Spanish.

**Go on in the tool you prefer.** Charts in 7 image formats and 6 styles, on white or transparent,
and ready for ggplot2, Flourish, Datawrapper, RAWGraphs and Vega-Lite. Data in 19
formats, and to OpenRefine and back. Reports and tables for Word and LibreOffice.

**Study a whole topic.** Search in Zenodo, in the repositories of DataCite and in the public
portals of Europe. Each mark is a dataset: the shape is the format and yellow means
that its licence is open. Drag to choose a zone, then:

| Follow the flows from publisher to licence | See which keywords go together |
|---|---|
| ![Flow diagram from publishers to themes, formats and licences](pkgdown/assets/img/flows.jpg) | ![Map of linked keywords](pkgdown/assets/img/keywords.jpg) |

> **En español:** aprende con cualquier conjunto de datos. Abre un archivo tuyo, o pega el
> enlace o el DOI de cualquier otro, para estudiarlo, combinarlo, dibujarlo, describirlo y
> citarlo. Cada resultado explica cómo leerlo y enseña cómo se hace. Abre la
> [aplicación](https://pablosancheznunez.com/datareuseR/app/) o lee la
> [guía](https://pablosancheznunez.com/datareuseR/articles/guia.html).

## Installation

```r
install.packages("remotes")
remotes::install_github("pablosancheznunez/datareuseR")
install.packages(c("shiny", "readxl"))   # for the application and Excel files
# Only if you need them: ODS, SPSS/Stata/SAS and Parquet files, ggplot2, OpenRefine
install.packages(c("readODS", "haven", "nanoparquet", "ggplot2", "curl"))
install.packages("svglite")              # only for SVG charts in a Mac without XQuartz
```

Then `dr_app()`, or `dr_app("es")` in Spanish. It runs on your computer and your
files stay there. The web version has some limits: many websites do not let a web
page download their files (download them yourself and open them there), it cannot
reach OpenRefine, and it reads fewer datasets for each search.

## With code

```r
library(datareuseR)

d <- dr_read("my_file.xlsx")                       # or .csv, .sav, .dta, .parquet...
dr_describe(d)
p <- dr_plot(d, "year", "loans", style = "journal", file = "loans.tiff")
dr_caption(p)                                      # the chart in words
dr_ggplot(p)                                       # go on in ggplot2
dr_export(d, "loans.sav")                          # or to 18 formats more
```

Or everything in one step, from an identifier to a report on the data:

```r
r <- dr_reuse("10.5281/zenodo.23123025", "data")
browseURL(r$files[["report"]])
```

## What it does

| Step | Functions |
|---|---|
| Open | `dr_read()`: files of many formats, cleaned; `dr_locate()` and `dr_reuse()`: any dataset, by its address or persistent identifier; `dr_search()`: datasets by topic in Zenodo, DataCite and data.europa.eu, with filters by country, licence and date in the last one; `dr_download()`, `dr_source()`; `dr_check_links()` and `dr_verify()`: broken links, and data that changed after the download |
| Assess | `dr_licence_normalise()`, `dr_format_normalise()`, `dr_stars()` (five-star open data), `dr_metadata_check()` (DCAT-AP checklist by FAIR dimension, with the official MQA score), `dr_profile()` (publishers and infomediaries), `dr_licence_compatible()` (can these data be combined?), `dr_report()` (HTML report) |
| Map a topic | `dr_landscape()`: the results of a search as one table, with what can be used now; `dr_landscape_by()`: compare publishers, themes, countries or years; `dr_keywords()`: keywords that go together; `dr_plot_landscape()`: field, flows, keywords and comparison |
| Prepare | `dr_check_csv()` and `dr_clean_csv()`: find and fix problems, with a log of every change; `dr_openrefine()` and `dr_from_openrefine()`: clean in OpenRefine and bring back the data and the changes |
| Analyse | `dr_describe()`, `dr_aggregate()`, `dr_trend()`, `dr_relations()`; `dr_compare()`: what changed between two versions; `dr_stack()`: put together files with the same columns; `dr_join()`: join data whose keys are written differently |
| Visualise | `dr_plot()`: charts with their source, in styles for journals, slides or high contrast; `dr_ggplot()` and `dr_chart_export()`: the chart for other tools; `dr_plot_search()`; `dr_caption()`: description of a chart in words; `dr_explore()`: web report on the data |
| Write | `dr_protocol()`: record of the search, with counts and text for the methods section; `dr_codebook()`: data dictionary; `dr_cite()`: citations, as text or BibTeX; `dr_export()`: data in 19 formats, and reports with charts and texts |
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
