<div class="hero">
<div>
<h1>Know what you can do with any open data, and learn to do it</h1>
<p>Search a topic, or paste the link or DOI of any dataset. datareuseR shows what can be reused and takes you to the chart, the report and the citation, and every result teaches you to read it. It is an R package and an application, in English and Spanish.</p>
<p class="acts"><a class="key" href="https://pablosancheznunez.com/datareuseR/app/">Open the application</a> <a href="articles/datareuseR.html">Use it in R</a> <a href="articles/guia.html" lang="es">Guía en español</a></p>
</div>
<img src="img/field.jpg" width="1280" height="760" alt="The application after searching for libraries: 470 datasets, one mark each by year, with the 180 of 2024 to 2026 chosen. 67% of them are ready to use.">
</div>

## Any dataset, from anywhere

- **By topic:** the European portal, with the catalogues of its countries.
- **By link or persistent identifier:** a DOI, Handle, ARK, URN or PURL; a page
  of Zenodo, figshare, Dataverse or OSF; the portal of a city or a country; a file on
  GitHub or on any website.
- **From your computer:** CSV, Excel, JSON, GeoJSON or ZIP.

Whatever its origin, a dataset gets the same treatment: its licence, its
review, its charts and its citation. If a page does not give its files to
programs, download the file yourself and open it here.

## Each mark is a dataset

The shape is the format and the colour is the licence. Yellow means that the
licence is open. Drag across the years to choose a zone and the panel counts
what is in it.

<div class="pair">
<figure><img src="img/flows.jpg" width="1280" height="760" loading="lazy" alt="Flow diagram from publishers to themes, formats and licences"><figcaption><b>Flows.</b> From who publishes to the theme, the format and the licence.</figcaption></figure>
<figure><img src="img/keywords.jpg" width="1280" height="760" loading="lazy" alt="Map of keywords in several languages, linked when they appear in the same datasets"><figcaption><b>Keywords.</b> Those that appear in the same datasets are linked.</figcaption></figure>
</div>

## From the topic to your own results

<div class="pair">
<figure><img src="img/chart.jpg" width="1280" height="760" loading="lazy" alt="A table open in the application: each column is a stack of marks, and a line chart of loans by year"><figcaption><b>Open a dataset or your own file.</b> Files on your computer are not sent anywhere.</figcaption></figure>
<div>

- **Prepare:** review the file, filter it and combine it with another.
- **Analyse:** charts, groups, trends and associations, each with a written
  description and a note on how to read it.
- **Take it with you:** charts in PNG, SVG and PDF, on white or transparent;
  tables for Word and Excel; a report with your comments.
- **Show your work:** the citation of the data and a record of every change
  made to them.

</div>
</div>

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

## In R

```r
# install.packages("remotes")
remotes::install_github("pablosancheznunez/datareuseR")
```

The application opens with `dr_app()`, or `dr_app("es")` in Spanish. The same
work, with code:

```r
library(datareuseR)

s <- dr_search("libraries", max = 500)
l <- dr_landscape(s)                        # one row for each dataset
dr_landscape_by(l, "publisher")             # who publishes, and how much can be used
dr_plot_landscape(l[l$ready, ], "flows", file = "flows.png")

r <- dr_reuse("10.5281/zenodo.23123025", "data")   # any dataset, by its DOI or link
r$data
r$citation
```

## What makes it different

Other packages download data from one portal. [dataeuropa](https://CRAN.R-project.org/package=dataeuropa),
for example, gives complete access to data.europa.eu, with its SPARQL service, and is a better choice for
that. datareuseR is about what comes before and after the download: what can be reused of a
whole topic, whether the licences of several datasets can be combined, what was
changed in the data, and how to explain, cite and repeat the result.

## Repeat and publish

- `dr_protocol()` records how the data were found, with a paragraph for the
  methods section, and `dr_replication()` prepares a folder to deposit.
- Reading was [tested with 222 real files of 14 countries](https://github.com/pablosancheznunez/datareuseR/blob/main/validacion/README.md):
  of 10,837,939 values compared, 3 were different.

What the portal says about a dataset is what its publisher declared, and advice
on licences is guidance, not legal advice.
