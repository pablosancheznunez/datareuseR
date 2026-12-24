<div class="hero">
<div>
<h1>See all the open data on a topic, and use it</h1>
<p>datareuseR searches the European open data portal, shows what can be reused, and takes you to the table, the chart, the report and the citation. It is an R package and an application, in English and Spanish.</p>
<p class="acts"><a class="key" href="https://pablosancheznunez.com/datareuseR/app/">Open the application</a> <a href="articles/datareuseR.html">Use it in R</a> <a href="articles/guia.html" lang="es">Guía en español</a></p>
</div>
<img src="img/field.jpg" width="1280" height="760" alt="The application after searching for libraries: 470 datasets, one mark each by year, with the 180 of 2024 to 2026 chosen. 67% of them are ready to use.">
</div>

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

## Every result shows its reasoning

Next to each chart and table there are two things to unfold: how to interpret
it, with what it does not prove, and the R code that makes it, with a line of
explanation for each step.

```r
# Keep the chosen datasets.
l <- l[l$format %in% c("CSV"), ]
# Draw the chart. Add file = 'figure.png' to save it.
p <- dr_plot_landscape(l, "flows")
```

Copy it to repeat the work, to change it, or to start writing your own.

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
```

## Practise, repeat, publish

- [Exercises with data and solutions](https://pablosancheznunez.com/datareuseR/clase/),
  in Spanish, from the first search to a complete study.
- `dr_protocol()` records how the data were found, with a paragraph for the
  methods section, and `dr_replication()` prepares a folder to deposit.
- Reading was [tested with 222 real files of 14 countries](https://github.com/pablosancheznunez/datareuseR/blob/main/validacion/README.md):
  of 10,837,939 values compared, 3 were different.

What the portal says about a dataset is what its publisher declared, and advice
on licences is guidance, not legal advice.
