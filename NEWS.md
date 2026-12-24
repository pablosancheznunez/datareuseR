# datareuseR 1.0.0

First stable version: names of functions, arguments and columns will not
change without notice.

Any dataset:

* `dr_locate()` finds a dataset by its address or persistent identifier (DOI,
  Handle, ARK, URN:NBN or PURL) in Zenodo, figshare, Dataverse, OSF, portals
  with CKAN, Opendatasoft or Socrata, and pages that describe or link their
  files. `dr_reuse()` accepts the same addresses, and `file` chooses which file.
* `dr_search()` looks for a topic in Zenodo and DataCite too, and not only in
  data.europa.eu. `source` chooses where.
* `dr_read()` also reads ODS, JSON Lines, SPSS, Stata, SAS and Parquet files.
* The application opens all of them from its search box, also to combine them.

Any tool:

* `dr_export()` writes data in 19 formats: also TSV, ODS, ODT, JSON, JSON Lines,
  GeoJSON, XML, SQL, SPSS, Stata, SAS, Parquet, RDS and Markdown.
* `dr_plot()` has six styles (`style`), `colours` and `font`, and also saves
  TIFF, JPEG, BMP and EPS.
* `dr_ggplot()` turns a chart into a 'ggplot2' object, and `dr_chart_export()`
  prepares it for Flourish, Datawrapper, RAWGraphs and Vega-Lite.
* `dr_openrefine()` sends data to OpenRefine and `dr_from_openrefine()` brings
  them back with the list of changes.

Use without code:

* `dr_app()` opens an application, in English and Spanish, to study a topic as a
  whole and to search, combine, filter, analyse and report. The datasets found
  are a field of marks that can be chosen by dragging. Charts show their values
  under the pointer. Next to each result there are notes on how to interpret it
  and its R code, explained line by line. Results are gathered in a report for
  Word or the web. The name takes you to the start without losing the work, and
  the Back button of the browser works. The application is also on the web, without installing
  anything.

Studying a topic and not only one dataset:

* `dr_landscape()` turns a search into one table: publisher, theme, year,
  format, licence and whether each dataset can be used now.
* `dr_landscape_by()` compares publishers, themes, countries, formats or years.
* `dr_keywords()` finds the keywords that go together.
* `dr_plot_landscape()` draws the field, the flows from publisher to licence,
  the keywords and the comparison, and `dr_caption()` describes them.
* `dr_search()` also returns the keywords in the preferred language
  (`keywords_lang`).

Combining datasets and describing charts:

* `dr_stack()` puts together files with the same structure, such as one per
  year, and says which columns are missing from which file.
* `dr_caption()` describes a chart in words, for the figure caption or as
  alternative text, with the figures of the data.

For research:

* `dr_protocol()` records how the datasets were found and chosen, with the
  counts and a paragraph for the methods section. `dr_search()` now returns
  the details of the search.
* `dr_codebook()` writes the data dictionary.
* `dr_source()` describes data from outside the portal, with DOI, so that they
  can be downloaded, analysed and cited like the others.
* `dr_replication()` prepares a folder with everything needed to repeat a
  study, ready to deposit.
* `dr_export()` saves tables for Word, Excel, LaTeX, CSV and HTML. In Word and
  HTML it also takes charts and texts, to put a report together.
* `dr_plot()` and `dr_plot_search()` gain `dpi`, 300 by default, and
  `background`, white or transparent.
* New vignette in Spanish, "Guía de datareuseR".

Reading files, after testing 222 real files of 14 countries:

* `dr_read()` reads Excel files (with 'readxl') and ZIP files, also when the
  portal gives them another extension.
* Titles above the table and notes under it are skipped, in CSV and Excel
  files.
* Numbers with spaces between thousands, or with `%`, are understood, and so
  are files in UTF-16 and the codes `.`, `NaN`, `None` and `null`.
* Names such as `articleId` become `article_id`.
* Large files with dates are read and explored much faster.

Fewer updates needed:

* `dr_update_tables()` downloads the current tables of licences and formats
  without installing a new version.

# datareuseR 0.3.0

The package now covers the whole journey, from the search to the analysis:

* `dr_reuse()` takes a dataset of the portal and, in one step, downloads,
  cleans, explores and cites it.
* `dr_read()` reads CSV, TSV, JSON and GeoJSON files ready for analysis.
* `dr_describe()`, `dr_aggregate()`, `dr_trend()` and `dr_relations()`
  describe columns, summarise by groups, measure trends and find
  associations. They warn when a column mixes different measures.
* `dr_plot()` draws the chart that suits the data, with its source, and
  `dr_plot_search()` the results of a search.
* `dr_explore()` writes a web report on the content of a dataset, with
  warnings about possible personal data.
* `dr_compare()` lists what changed between two versions of a dataset.
* `dr_join()` joins datasets whose keys are written in different ways.
* `dr_clean_csv()` names the Spanish column "Año" `anio`.

# datareuseR 0.2.0

New functions:

* `dr_clean_csv()` fixes the problems that `dr_check_csv()` finds and logs
  every change. Ambiguous values are left as text and reported.
* `dr_licence_compatible()` tells whether data under several licences can be
  combined, with which licences for the result and with which obligations.
* `dr_cite()` writes attributions, in English or Spanish, as text or BibTeX.
* `dr_check_links()` finds broken links and addresses that lead to a web page
  instead of a file.
* `dr_verify()` tells whether downloaded files, or the data of the publisher,
  have changed since the download.
* `dr_validate_dcat()` checks existing DCAT-AP metadata in JSON-LD.
* `dr_report()` writes an HTML report, in English or Spanish.

Changes:

* `dr_search()` gains the filters `country`, `licence`, `high_value`, `from`
  and `to`.
* `dr_download()` records the address, date and hash of each file in
  `provenance.csv`, and no longer confuses files with the same name from
  different addresses.
* `dr_licences()` covers more licences, among them those of Germany, Italy,
  Norway, Switzerland and Flanders. Other versions of the Creative Commons
  licences are no longer reported as version 4.0.
* `dr_formats()` includes the map services WMS and WFS.
* New example, `dr_example("search_europe")`, with data from four countries.
* Searches without results return tables with all their columns.
* `dr_check_csv()` no longer takes decimals such as `0.123` for thousands
  separators, detects `"1,234"` in comma-separated files, and explains empty
  and UTF-16 files instead of failing with an obscure error.
* `dr_dcat()` rejects licences that are neither a URL nor a known
  identifier, and warns when a licence is lost for lack of distributions.
* `dr_download()` deletes partial files of failed downloads.
* `dr_search()` and `dr_dataset()` give an informative error when the portal
  cannot be reached.

# datareuseR 0.1.0

* Initial release: search of data.europa.eu (including datos.gob.es),
  normalisation of licences and formats, five-star levels, DCAT-AP metadata
  checklist and publisher profiles, CSV checker, and DCAT-AP metadata
  generation.
