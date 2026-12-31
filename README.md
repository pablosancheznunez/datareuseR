# datareuseR

[![R-CMD-check](https://github.com/pablosancheznunez/datareuseR/actions/workflows/ci.yml/badge.svg?branch=main)](https://github.com/pablosancheznunez/datareuseR/actions/workflows/ci.yml)
[![License: MIT](https://img.shields.io/badge/license-MIT-1c27c4)](LICENSE.md)

**Learn to reuse public data and documents.** datareuseR is an R package and an application for assessing,
preparing, analysing and citing information published by public bodies, research centres and other
institutions. It guides the whole process, from checking provenance and licence to presenting the
results, explains the method behind each step and keeps a record of the changes made.

It is meant for students, teachers and researchers. The application needs no code and is available in
English and Spanish.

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
| **Assess** | A reasoned assessment, with eight criteria, of whether a file is suitable for a purpose |
| **Correct** | Format errors found and corrected, with a record of every change |
| **Combine** | Tables joined by the columns they share, documents brought together, and licences compared |
| **Analyse** | Summaries, charts and statistical tests explained in words; search and word frequencies in documents |
| **Document** | The citation, a data dictionary, a report, and a folder to reproduce the study |

## What it does not do

* It does not search for files or download them. The package does not use the internet, and your files stay on your computer.
* It does not extract the tables of a PDF, only its text, nor recognise scanned text.
* It does not certify that the information is true, and what it says about licences does not replace legal advice.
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
