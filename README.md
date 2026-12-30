# datareuseR

[![R-CMD-check](https://github.com/pablosancheznunez/datareuseR/actions/workflows/ci.yml/badge.svg?branch=main)](https://github.com/pablosancheznunez/datareuseR/actions/workflows/ci.yml)
[![Project Status: Active](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active)
[![License: MIT](https://img.shields.io/badge/license-MIT-1c27c4)](LICENSE.md)

**Learn to reuse public data and documents: open their tables, decide whether they are suitable,
adapt them, combine them, understand what they say and cite them well, knowing what their licence lets you do.**

Open a file, or paste a link or a DOI. Every result explains how to read it and shows how it
is done. An R package and an application, in English and Spanish, for research, for teaching
and for learning on your own.

**[Open the application](https://pablosancheznunez.com/datareuseR/app/)** (nothing to install) |
[Documentation](https://pablosancheznunez.com/datareuseR/) |
[Guía en español](https://pablosancheznunez.com/datareuseR/articles/guia.html)

![Connections between the columns of a table, drawn as curves: wider when they are stronger](pkgdown/assets/img/connections.jpg)

## It opens files that others open badly

Many public files have a decimal comma, accents in another encoding, blank rows or a total
at the end. This one has them all:

```
Biblioteca;Municipio;Préstamos;Préstamos;
Biblioteca Central;Getafe;15.230;15.230;
Biblioteca Norte;Leganés;8.920,5;8920;

Biblioteca Sur;Colmenarejo;n.d.;2110;;extra
TOTAL;;26.260;26.260;
```

```r
dr_read(dr_example("bad_csv"))
#>           biblioteca   municipio prestamos prestamos_1 column_6
#> 1 Biblioteca Central      Getafe   15230.0       15230     <NA>
#> 2   Biblioteca Norte     Leganés    8920.5        8920     <NA>
#> 3     Biblioteca Sur Colmenarejo        NA        2110    extra
```

Without being told anything about it, `read.csv()` and `readr::read_delim()` stop with an
error, and `data.table::fread()` warns, keeps two of the three rows and turns one of the 15.230 into
15.23. `dr_read()` reads it all and keeps a list of what it changed.

On 142 public files chosen at random, which the package had never seen, and without any
other instruction, `dr_read()` read 124 completely right, `readr` 94, `data.table` 84 and
`read.csv()` 68. With a tidy file any of them will do, and they are faster:
[comparison with real files](validacion/README.md) (in Spanish).

## What you can do with it

| You want to | It lets you |
|---|---|
| **Open** data | Read CSV, Excel, ODS, JSON, SPSS, Stata, SAS or Parquet files, take the tables out of a Word document, a LibreOffice text or a saved web page, or go to a dataset by its link or DOI |
| **Assess** them | Decide, with evidence, whether they are suitable for your question: licence, origin, bias, errors, people |
| **Clean** them | Find what is wrong in a table, correct it and keep a list of every change |
| **Adapt** them | Take only some rows or columns, put them in another order, rename them or correct a value, without touching the original |
| **Combine** them | See which columns join two or more datasets, put them together and compare their licences |
| **Understand** them | Summarise, draw and test, with the result explained in words |
| **Cite** them | Get the citation, a data dictionary, a report, and a folder to repeat the study |

You can do all of it in the application, without code, or in R.

**It does not** search for data for you, read the text or images of a document, open PDF files, say whether the data are true, fit statistical models or upload anything to a repository.

## In more detail

**From a file or a link.** Files on your computer (CSV, Excel, ODS, JSON, GeoJSON, SPSS, Stata, SAS,
Parquet, ZIP, and the tables of Word documents), the address of a file, a public Google Sheet, or a
persistent identifier (DOI, Handle, ARK, URN, PURL). Some websites and repositories do not give
their files to programs. Then download the file yourself and open it: with its DOI, the citation is kept.

**Look for connections.** Which columns go together, and what two, three or more
datasets have in common, even if one says `LEGANES` and the other `Leganés`. Then combine
them all in one step, and see what matched and what did not.

![Three datasets linked by the columns with the same values, ready to be combined](pkgdown/assets/img/combine.jpg)

**Decide whether data are suitable.** `dr_assess()`, and its page in the application, go through eight
criteria. They show what can be measured in the data, such as gaps concentrated in some groups, sudden jumps or
people who could be recognised, and ask what only a person can judge. The website has the same
[assessment sheet](https://pablosancheznunez.com/datareuseR/#checklist) to fill in without data, on screen or on paper,
with a guide to mark it.

**Learn while you work.** Next to every result you can unfold how to read it,
with what it does not prove, and how it is done in R, explained line by line.
There are also [exercises with solutions](https://pablosancheznunez.com/datareuseR/clase/), in Spanish,
and data to practise with.

**Go on in the tool you prefer.** Charts in 7 image formats and 6 styles, on white or transparent,
and ready for ggplot2, Flourish, Datawrapper, RAWGraphs and Vega-Lite. Data in 19
formats, and to OpenRefine and back. Reports and tables for Word and LibreOffice.

> **En español:** aprende a reutilizar datos y documentos públicos. Abre sus tablas, adáptalas,
> combínalas, entiende qué dicen y cítalas bien, sabiendo qué te permite su licencia. Abre la
> [aplicación](https://pablosancheznunez.com/datareuseR/app/), lee la
> [guía](https://pablosancheznunez.com/datareuseR/articles/guia.html) o usa la
> [hoja de verificación](https://pablosancheznunez.com/datareuseR/#checklist). También hay
> [material de clase](clase/README.md).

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
page download their files (download them yourself and open them there), and it cannot
reach OpenRefine.

## With code

```r
library(datareuseR)

d <- dr_read("my_file.xlsx")                       # or .csv, .sav, .dta, .parquet...
dr_describe(d)
dr_assess(d, "Did loans recover after 2020?")       # are they suitable?
p <- dr_plot(d, "year", "loans", style = "journal", file = "loans.tiff")
dr_caption(p)                                      # the chart in words
dr_ggplot(p)                                       # go on in ggplot2
dr_export(d, "loans.sav")                          # or to 18 formats more

dr_test(d, "loans", "year", id = "library", groups = c(2019, 2020))   # did they change?

dr_connections(d, towns, staff)                    # what they have in common
dr_combine(d, towns, staff)                        # all in one table
```

Or everything in one step, from an identifier to a report on the data:

```r
r <- dr_reuse("10.5281/zenodo.23123025", "data")
browseURL(r$files[["report"]])
```

## Functions for each step

| Step | Functions |
|---|---|
| Open | `dr_read()`: files of many formats, cleaned; `dr_tables()`: the tables inside a document; `dr_locate()` and `dr_reuse()`: a dataset by its address or persistent identifier, if its website lets programs download it; `dr_download()`, `dr_source()`; `dr_verify()`: data that changed after the download |
| Assess | `dr_assess()`: whether the data are suitable for a purpose, with evidence, questions and a reasoned decision |
| Adapt | `dr_adapt()`: correct values, sort, keep some columns and rename them, with a log of every change |
| Prepare | `dr_check_csv()` and `dr_clean_csv()`: find and fix problems, with a log of every change; `dr_openrefine()` and `dr_from_openrefine()`: clean in OpenRefine and bring back the data and the changes |
| Connect | `dr_connections()` and `dr_plot_connections()`: what goes together in one or more datasets; `dr_combine()`: several datasets in one, by what they have in common; `dr_join()` and `dr_stack()`: add columns or rows; `dr_licence_compatible()`: can these data be combined?; `dr_compare()`: what changed between two versions |
| Analyse | `dr_describe()`, `dr_aggregate()`, `dr_trend()`, `dr_relations()`; `dr_test()`: chooses a statistical test, checks whether it can be trusted and explains the result |
| Draw | `dr_plot()`: charts with their source, in styles for journals, slides or high contrast; `dr_ggplot()` and `dr_chart_export()`: the chart for other tools; `dr_caption()`: description of a chart in words; `dr_explore()`: web report on the data |
| Write and repeat | `dr_cite()`: citations, as text or BibTeX; `dr_codebook()`: data dictionary; `dr_export()`: data in 19 formats, and reports with charts and texts; `dr_replication()`: folder with data, code, dictionary, sources and licences, ready to deposit |

Everything works with your own files and without the internet, which is only used
to open links and identifiers.

## Does it read files correctly?

It was tested with 222 real files of 14 countries. In the 212 with data,
10,837,939 values were compared with an independent reading: 3 were different.
See the [method, results and limits](validacion/README.md).

## Practise

[Exercises with data and solutions](https://pablosancheznunez.com/datareuseR/clase/),
in Spanish, from choosing the data to a complete study. Their
[source](clase) includes a rubric.

## Limits

It has no statistical models: beyond the common tests of `dr_test()`, trends and
associations, the data it returns are ordinary data frames, ready for the packages
you already use. Licence advice is guidance, not legal advice.

## Other packages

Many packages do one of these steps, and often go further in it. datareuseR joins the
steps, so that the source, the licence and the log of changes go with the data from
the first file to the last citation, and explains each result. Use the others when
you need only one part, or more of it:

| For | Consider | What is different here |
|---|---|---|
| Reading many formats | [rio](https://cran.r-project.org/package=rio), [readr](https://cran.r-project.org/package=readr) | Decimal commas, notes, totals and units are recognised, and every change is in a log |
| Cleaning tables | [janitor](https://cran.r-project.org/package=janitor), [refinr](https://cran.r-project.org/package=refinr) | Values that can be read in two ways are left as they are and reported |
| Getting data from repositories | [dataverse](https://cran.r-project.org/package=dataverse), [zen4R](https://cran.r-project.org/package=zen4R) | Any persistent identifier, not one platform; it does not search or upload |
| Joining tables | [fuzzyjoin](https://cran.r-project.org/package=fuzzyjoin), [powerjoin](https://cran.r-project.org/package=powerjoin) | Finds which columns connect several datasets, and compares their licences |
| Summaries and reports | [skimr](https://cran.r-project.org/package=skimr), [DataExplorer](https://cran.r-project.org/package=DataExplorer), [dataReporter](https://cran.r-project.org/package=dataReporter) | Charts described in words, with what they do not prove, in English and Spanish |
| Tests and their wording | [report](https://cran.r-project.org/package=report), [statsExpressions](https://cran.r-project.org/package=statsExpressions) | Chooses the test and warns when the rows are not independent |
| Describing and packing data | [codebook](https://cran.r-project.org/package=codebook), [frictionless](https://cran.r-project.org/package=frictionless) | A folder with data, code, dictionary, sources and licences |
| Working without code | [radiant](https://cran.r-project.org/package=radiant), [Rcmdr](https://cran.r-project.org/package=Rcmdr), [esquisse](https://cran.r-project.org/package=esquisse) | Works in the browser without installing R, and explains its code line by line |

## Citation and help

`citation("datareuseR")` gives the citation of the package, and `dr_cite()` that
of the data. Questions and errors go to the
[issues](https://github.com/pablosancheznunez/datareuseR/issues), in English or
Spanish. What changed in each version is in the
[news](https://pablosancheznunez.com/datareuseR/news/). To take part, read
[how to contribute](https://github.com/pablosancheznunez/datareuseR/blob/main/.github/CONTRIBUTING.md) and the
[code of conduct](https://github.com/pablosancheznunez/datareuseR/blob/main/.github/CODE_OF_CONDUCT.md).
