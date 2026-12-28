<div class="hero">
<div>
<h1>Learn what any dataset can tell you, and what it connects to</h1>
<p>Open your own file, or paste a link or a DOI. Study it, combine it with others, draw it and cite it: every result explains how to read it and shows how it is done. An R package and an application, in English and Spanish.</p>
<p class="acts"><a class="key" href="https://pablosancheznunez.com/datareuseR/app/">Open the application</a> <a href="articles/datareuseR.html">Use it in R</a> <a href="articles/guia.html" lang="es">Guía en español</a></p>
</div>
<img src="img/connections.jpg" width="1280" height="800" alt="A table open in the application: each column is a stack of marks, and curves join the columns that vary together">
</div>

## What you can do with it

| You want to | It lets you |
|---|---|
| **Open** data | Read CSV, Excel, ODS, JSON, SPSS, Stata, SAS or Parquet files, or go to a dataset by its link or DOI |
| **Clean** them | Find what is wrong in a table, correct it and keep a list of every change |
| **Combine** them | See which columns join two or more datasets, put them together and compare their licences |
| **Understand** them | Summarise, draw and test, with the result explained in words |
| **Cite** them | Get the citation, a data dictionary, a report, and a folder to repeat the study |
| **Protect** people | See who could be recognised in data of yours, and what the data lose when you avoid it |
| **Share** your data | Explain each column, choose a licence and leave with a folder ready for a repository |

The first five are to **reuse** data; the last two, to **share** your own. You can do
all of it in the application, without code, or in R.

It does not search for data for you, fit statistical models, promise that data are anonymous or
upload anything to a repository.

## Any dataset, from anywhere

- **From your computer:** CSV, Excel, ODS, JSON, GeoJSON, SPSS, Stata, SAS,
  Parquet or ZIP.
- **By link or persistent identifier:** a DOI, Handle, ARK, URN or PURL of any
  repository, a file on GitHub, a public sheet of Google Sheets or any website.

A DOI always leads somewhere: you get its title, authors, licence, citation and the articles that
use it. If its repository does not give the files to programs, download the
file yourself and open it here, and the citation is kept.

## Look for connections

Which columns go together, and what two, three or more datasets have in
common, even when their names and spelling are different. Then combine them all in one step,
and see what matched and what did not.

<figure><img src="img/combine.jpg" width="1280" height="800" loading="lazy" alt="Three datasets in the application, with curves between the columns that have the same values, ready to be combined"></figure>

## Learn with your own data

Next to each chart and table you can unfold how to read it, with what it does
not prove, and how it is done in R, with a line of explanation for each step.

```r
# Combine all the datasets by what they have in common.
d <- dr_combine(list(loans = d, towns = d2, staff = d3))$data
# Look for the columns that go together.
k <- dr_connections(d)
```

Copy it to repeat the work, to change it, or to start writing your own. To go
further, follow a [complete example](articles/datareuseR.html) or the
[exercises](https://pablosancheznunez.com/datareuseR/clase/), with data and
solutions, in Spanish.

## From the data to your own results

<figure><img src="img/chart.jpg" width="1280" height="800" loading="lazy" alt="A chart in the application, with the choices of type, axes, summary and style"></figure>

- **Prepare:** review the file, filter it and combine it with others.
- **Test:** say what you want to compare, and it chooses the statistical test,
  checks whether it can be trusted and explains the result.
- **Analyse:** charts, groups, trends and connections, each with a written
  description and a note on how to read it.
- **Take it with you:** charts in PNG, SVG, PDF, TIFF and more, in six styles, on
  white or transparent; tables in 19 formats; a report with your comments.
- **Show your work:** the citation of the data and a record of every change
  made to them.

## Share your own data

In the application, choose "Share" to go the other way: it turns a table of yours into
 data that someone else can understand and reuse. Each person is a figure, in red
if almost nobody shares their data: group or remove values and see what happens to
them, and what the data lose. Then explain each column, choose a licence and leave
with a folder ready to deposit, with a readme file and metadata for catalogues,
repositories and search engines. No tool can promise that data are anonymous: it
helps you to see the risk and to decide.

## In R

```r
# install.packages("remotes")
remotes::install_github("pablosancheznunez/datareuseR")
```

The application opens with `dr_app()`, or `dr_app("es")` in Spanish. The same
work, with code:

```r
library(datareuseR)

r <- dr_reuse("10.5281/zenodo.23123025", "data")   # or a file of yours, or a link
r$citation

d <- dr_read(dr_example("loans_csv"))
p <- dr_plot(d, "year", "loans", by = "municipality", style = "journal", file = "loans.tiff")
dr_caption(p)                                      # the chart in words
dr_ggplot(p)                                       # go on in ggplot2
```

## Works with the tools you already use

| To | You get |
|---|---|
| ggplot2 | The same chart as a `ggplot2` object, to add layers and scales: `dr_ggplot()` |
| Flourish, Datawrapper, RAWGraphs | The data of the chart, in the shape that each one expects, to upload them: `dr_chart_export()` |
| Vega-Lite | The whole chart, or a web page with the values under the pointer |
| OpenRefine | Your data in a new project, and back with the list of changes: `dr_openrefine()` |
| Excel, LibreOffice (ODS and ODT), SPSS, Stata, SAS, databases, Word, LaTeX | The clean data in their own format: `dr_export()` |

## Repeat and publish

- `dr_replication()` prepares a folder with data, code, dictionary and sources, ready to deposit.
- Reading was [tested with 222 real files of 14 countries](https://github.com/pablosancheznunez/datareuseR/blob/main/validacion/README.md):
  of 10,837,939 values compared, 3 were different.

Advice on licences is guidance, not legal advice.
