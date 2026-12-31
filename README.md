# datareuseR

[![R-CMD-check](https://github.com/pablosancheznunez/datareuseR/actions/workflows/ci.yml/badge.svg?branch=main)](https://github.com/pablosancheznunez/datareuseR/actions/workflows/ci.yml)
[![License: MIT](https://img.shields.io/badge/license-MIT-1c27c4)](LICENSE.md)

**Learn to reuse public data and documents.** Open a file, find out whether it is suitable for your
question, prepare it, understand what it says and cite it well, knowing what its licence lets you do.
Each result comes with an explanation of how to read it and how it is done.

It is an R package and an application that needs no code, in English and Spanish, for students,
teachers and researchers.

**[Open the application](https://pablosancheznunez.com/datareuseR/app/)** (nothing to install) |
[Website](https://pablosancheznunez.com/datareuseR/) |
[A complete example](https://pablosancheznunez.com/datareuseR/articles/datareuseR.html) |
[Un caso completo, en español](https://pablosancheznunez.com/datareuseR/articles/guia.html)

![Three datasets linked by the columns with the same values, ready to be combined](pkgdown/assets/img/combine.jpg)

## What it does

| | |
|---|---|
| **Open data** | CSV, Excel, ODS, JSON, SPSS, Stata, SAS and Parquet files, and the tables inside Word, ODT and HTML documents |
| **Read documents** | The text of PDF, Word, ODT, HTML and plain text files, by paragraphs, with their page and section |
| **Assess** | Decide, with evidence, whether a file is suitable: licence, origin, gaps, errors, people |
| **Correct** | Find what is wrong, fix it and keep a list of every change |
| **Combine** | See which columns join two or more tables, put them together and compare their licences. Put several documents together |
| **Understand** | Summaries, charts and tests explained in words. In documents, search for words and count the most used ones |
| **Cite** | The citation, a data dictionary, a report, and a folder to repeat the study |

## What it does not do

* It does not use the internet: you download the file and open it. Your files stay on your computer.
* It does not take the tables out of a PDF, nor read scanned pages, which are images without text.
* It does not know whether what a file says is true, and what it says about licences is not legal advice.
* It has no statistical models beyond common tests. The data are ordinary data frames, ready for other packages.

## Install

```r
install.packages("remotes")
remotes::install_github("pablosancheznunez/datareuseR")
install.packages(c("shiny", "readxl", "pdftools"))   # for the application, Excel and PDF files

datareuseR::dr_app()                                 # dr_app("es") in Spanish
```

When another format needs one more package, a message says which one.

## With code

```r
library(datareuseR)

s <- dr_source("Library loans", "Example Institute", "https://example.org/loans",
               licence = "CC-BY-4.0", date = 2025)
d <- dr_read(dr_example("loans_csv"), source = s)     # or the path of your file

dr_assess(d, "Did loans recover after 2020?")         # are they suitable?
p <- dr_plot(d, "year", "loans")                      # a chart that credits its source
dr_caption(p)                                         # what it says, in words
dr_test(d, "loans", "year", id = "library", groups = c(2019, 2020))

towns <- dr_read(dr_example("towns_csv"))
dr_combine(d, towns)                                  # joined by what they have in common
dr_cite(s)                                            # the citation

r <- dr_text(dr_example("report"))                    # a document, by paragraphs
dr_find(r, "loans")                                   # each passage with its section
```

The [list of functions](https://pablosancheznunez.com/datareuseR/reference/) follows the same steps.

## Does it read files correctly?

It was tested with 222 real files of 14 countries. In the 212 with data, 10,837,939 values were
compared with an independent reading: 3 were different. The [method, results and
limits](validacion/README.md) (in Spanish) include a comparison with other packages.

## To teach and to learn

There are [exercises with solutions](https://pablosancheznunez.com/datareuseR/clase/), an
[assessment sheet](https://pablosancheznunez.com/datareuseR/#checklist) with a guide to mark it, and
[class material](clase/README.md). The exercises and the class material are in Spanish.

## Help

Questions and errors go to the [issues](https://github.com/pablosancheznunez/datareuseR/issues), in
English or Spanish. To take part, read [how to contribute](.github/CONTRIBUTING.md).
`citation("datareuseR")` gives the citation of the package.
