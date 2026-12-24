<div class="hero">
<div>
<h1>Learn from any dataset</h1>
<p>Open your own file, or paste the link or DOI of any other. Study it, combine it, draw it, describe it and cite it: every result explains how to read it and shows how it is done. An R package and an application, in English and Spanish.</p>
<p class="acts"><a class="key" href="https://pablosancheznunez.com/datareuseR/app/">Open the application</a> <a href="articles/datareuseR.html">Use it in R</a> <a href="articles/guia.html" lang="es">Guía en español</a></p>
</div>
<img src="img/chart.jpg" width="1280" height="760" alt="A table open in the application: each column is a stack of marks, and a line chart of loans by year">
</div>

## Any dataset, from anywhere

- **From your computer:** CSV, Excel, ODS, JSON, GeoJSON, SPSS, Stata, SAS,
  Parquet or ZIP.
- **By link or persistent identifier:** a DOI, Handle, ARK, URN or PURL; a page
  of Zenodo, figshare, Dataverse or OSF; the portal of a city or a country; a file on
  GitHub, a public sheet of Google Sheets or any website.
- **By topic:** in Zenodo, in the thousands of repositories that register their
  data in DataCite, such as Dryad or figshare, and in the public portals of Europe.

Whatever its origin, a dataset gets the same treatment: its licence, its
review, its charts and its citation. If a page does not give its files to
programs, download the file yourself and open it here.

## Learn with your own data

Next to each chart and table you can unfold how to read it, with what it does
not prove, and how it is done in R, with a line of explanation for each step.

```r
# Keep the chosen datasets.
l <- l[l$format %in% c("CSV"), ]
# Draw the chart. Add file = 'figure.png' to save it.
p <- dr_plot_landscape(l, "flows")
```

Copy it to repeat the work, to change it, or to start writing your own. To go
further, follow a [complete example](articles/datareuseR.html) or the
[exercises](https://pablosancheznunez.com/datareuseR/clase/), with data and
solutions, in Spanish.

## See a whole topic: each mark is a dataset

The shape is the format and the colour is the licence. Yellow means that the
licence is open. Drag across the years to choose a zone and the panel counts
what is in it.

<figure><img src="img/field.jpg" width="1280" height="760" loading="lazy" alt="The application after searching for libraries: 322 datasets, one mark each by year, with the 132 of 2024 to 2026 chosen. 33% of them are ready to use."></figure>

<div class="pair">
<figure><img src="img/flows.jpg" width="1280" height="760" loading="lazy" alt="Flow diagram from publishers to themes, formats and licences"><figcaption><b>Flows.</b> From who publishes to the theme, the format and the licence.</figcaption></figure>
<figure><img src="img/keywords.jpg" width="1280" height="760" loading="lazy" alt="Map of keywords in several languages, linked when they appear in the same datasets"><figcaption><b>Keywords.</b> Those that appear in the same datasets are linked.</figcaption></figure>
</div>

## From the topic to your own results


- **Prepare:** review the file, filter it and combine it with another.
- **Analyse:** charts, groups, trends and associations, each with a written
  description and a note on how to read it.
- **Take it with you:** charts in PNG, SVG, PDF, TIFF and more, in six styles, on
  white or transparent; tables in 19 formats; a report with your comments.
- **Show your work:** the citation of the data and a record of every change
  made to them.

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

s <- dr_search("air quality", max = 200)           # a topic, in several sources
dr_plot_landscape(dr_landscape(s), "flows", file = "flows.png")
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

- `dr_protocol()` records how the data were found, with a paragraph for the
  methods section, and `dr_replication()` prepares a folder to deposit.
- Reading was [tested with 222 real files of 14 countries](https://github.com/pablosancheznunez/datareuseR/blob/main/validacion/README.md):
  of 10,837,939 values compared, 3 were different.

What a source says about a dataset is what its publisher declared, and advice
on licences is guidance, not legal advice.
