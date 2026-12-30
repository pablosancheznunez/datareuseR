# datareuseR 2.2.0

* `dr_assess()` prepares a reasoned assessment of whether some data are suitable for a
  purpose, with eight criteria: permission, origin, meaning, who and what is missing, errors,
  comparability, people and traceability. It measures what can be measured, such as gaps
  concentrated in some groups, a 999 that may mean "no data", sudden jumps in a series or
  rows that could single out a person, and leaves the rest as questions. With the answers
  and the decision, it is saved for Word, LibreOffice or the web.
* `dr_read()` opens the tables of a Word document (`.docx`), of a LibreOffice text (`.odt`)
  and of a web page saved as a file, and `dr_tables()` lists them to choose one. A PDF file
  gets an explanation of what to do.
* The application has four steps that are always in view, instead of a menu of thirteen
  sections, a page for the assessment, and a list to choose the table of a document or the
  sheet of an Excel file. It has been redrawn, also for phones.
* The checklist of the website is now a sheet to assess some data with evidence, for
  students, teachers and researchers, which is saved as a PDF.

# datareuseR 2.1.1

* `dr_read()` takes about half the time with a CSV file of 50,000 rows, and writing a CSV file,
  about a fifth. The data are read as before.
* JSON, GeoJSON and JSON Lines files with the name of a CSV file, as some portals serve them,
  are read as what they are. Before, they became a table with thousands of columns, and reading
  them could take minutes.
* A file that would have more than 16,384 columns, the maximum of Excel, stops with a message.

# datareuseR 2.1.0

* `dr_read()` and `dr_clean_csv()` join the names of the columns when they are in two rows,
  such as a year over "men" and "women", in CSV and Excel files. Before, the upper row was
  lost and the columns were called `men`, `women`, `men_1` and `women_1`. They are joined only
  when there is no doubt, and the change is written down with the others.
* Notes under a table that starts with years or codes are taken out also when an empty row or
  their text shows that they are not part of it.
* New exercise for the classroom: adapting data and respecting their licence.

# datareuseR 2.0.0

* The package is now only about reusing data. The part to share data of your own, with the
  functions whose name starts with `ds_`, has been removed. The last version with it is
  1.2.6, in the history of the repository on GitHub.
* `dr_adapt()` corrects values, sorts the rows, keeps some columns and renames them, and
  writes down every change. In the application, the page Filters is now Adapt: it does the
  same, shows how the data look, and any change can be taken away.
* That page also says what the licence of the data lets you do: copy and publish them, change
  or combine them, and use them to earn money.
* When several datasets are combined in the application, the changes made before are part of
  the result.
* The website has a checklist with what a dataset must have, and must not have, to be reused.
* The texts of the application and of the website are clearer, in both languages, and use
  the same words for the same things.
* The help page of `dr_app()` no longer mentions a search for data, which does not exist.

# datareuseR 1.2.5

* Files that are not UTF-8 are also read well when they come from Central Europe, Greece,
  Bulgaria or MS-DOS. Before, all were taken as Western: "Wrocław" became "Wroc³aw". The
  log says which encoding was recognised. Those of the Baltic countries are not recognised yet.
* One broken letter in a UTF-8 file no longer spoils all the others.
* A comma in the title above a table is no longer taken as the separator.

# datareuseR 1.2.4

* `dr_reuse()`, `dr_example()` and `ds_example()` say what they expect when they are given
  something else, such as a table that is already in R.

# datareuseR 1.2.3

* A quotation mark inside a cell, as in `5" pipe`, no longer joins it with the next
  rows, and one that is never closed is not an error. The rows that were lost, without a
  warning, are now read.
* `dr_read()` keeps the time of day, which was lost: it goes to a column of its own, whose
  name ends in `_time`.
* Dates that can be read in two ways, such as `01/02/2024`, are still read as day and
  month, but now with a warning, and the new argument `date_order` says which is the
  order. Dates that can only be month and day, such as `12/31/2024`, are now dates. The
  application asks when there is a doubt.
* Numbers in scientific notation, such as `1.2e-05`, and those with a typographic minus
  sign are read as numbers.
* The line `sep=;`, which Excel understands, is not taken for the names of the columns.
* `ds_read()` keeps the dates of Excel columns that also have text; they were read as
  numbers such as 45292.
* The codes of `ds_protect()` are never equal to an identifier of the original data.
* A column without any value is said to be empty, not to have the wrong type.
* In the application, filtering by an empty column no longer shows an error.

# datareuseR 1.2.2

* Options are not completed any more: `fun = "media"`, the Spanish for "mean", gave the
  median without a warning. Now it is an error that says which word to use.
* Infinite values, as those of a division by zero, are counted as missing, with a
  warning. Before, they stopped charts and tests.
* Clearer errors when data are given instead of a file, when the path is a folder,
  when the folder for a new file does not exist, and when a date is not valid.
* In the application, all the sections are in view, in three groups; on a phone they
  are a list. More errors are explained in Spanish.

# datareuseR 1.2.1

* `ds_protect()` with `small = "drop"` or `"blank"` could leave some people in a
  small group: removing somebody leaves their other groups smaller. Now it is
  repeated until nobody is left in one.
* `ds_privacy()` and `ds_protect()` recognise bank accounts and cards, document
  numbers with dots, more ways of writing a telephone, and names of columns
  written together, such as `lastName`.
* `dr_test()` tells the difference from the larger group to the smaller one, so
  that the interval has the same sign as the sentence.
* Bands of negative numbers are written as `[-5, 0)`, which can be read.
* The application has a link to the website, and the browser asks before closing
  the page with your data open.
* The web version shows what it is doing while it opens.

# datareuseR 1.2.0

datareuseR now also covers the other half of the way: preparing data of your own
so that others can reuse them. These functions come from the package
'datashareR', which was never on CRAN and ends here.

* The application has a new part, "Share", with three steps: protect the people
  in the data, describe them and deliver a folder ready to deposit.
* `ds_privacy()` and `ds_protect()` show the risk and the usefulness of the data
  before and after protecting them. `ds_variables()`, `ds_record()` and
  `ds_licence()` describe them. `ds_metadata()` writes DCAT-AP, DataCite and
  schema.org, `ds_fair()` and `ds_stars()` review the result, and `ds_package()`
  gathers everything.
* Work saved with 'datashareR' can still be opened.

# datareuseR 1.1.0

* `dr_validate()` checks the data against your own rules: cells that cannot be
  empty or repeated, limits, and accepted values. In the application, it is in
  "Rules".
* Months written as `2025-09` are recognised as dates in `dr_trend()`,
  `dr_plot()`, `dr_describe()` and the application. The values are kept as they
  are written.

# datareuseR 1.0.0

First stable version: names of functions, arguments and columns will not
change without notice. The package no longer depends on any data portal: it
works with the files, links and identifiers that you bring, and needs the
internet only to open those.

Any dataset:

* `dr_locate()` finds a dataset by its address or persistent identifier (DOI,
  Handle, ARK, URN:NBN or PURL). It relies on the registries of DOI and on the
  description that pages carry, so it does not depend on a list of
  repositories. A DOI gives at least its title, authors, licence, citation and
  related works.
* `dr_reuse()` accepts the same addresses, and `file` chooses which file. When a
  repository does not let programs read its files, download the file by hand and
  give its path in `file`: the citation is kept.
* `dr_read()` also reads Excel, ODS, ZIP, JSON Lines, SPSS, Stata, SAS and
  Parquet files.
* Titles above a table and notes below it are also recognised in tables of two
  columns, and when the file mixes separators with decimal commas.

Connecting data:

* `dr_connections()` finds which columns go together, and which join several
  datasets, even when their names and spelling are different.
  `dr_plot_connections()` draws them.
* `dr_combine()` puts together two, three or more datasets at once, by what they
  have in common, and says what matched.
* `dr_stack()` puts together files with the same structure, such as one per
  year, and says which columns are missing from which file.

Statistical tests:

* `dr_test()` answers whether something changes with something else. It chooses the test,
  checks whether it can be trusted, explains the result and says how to
  write it in a paper. It warns when the rows repeat the same things, such as the
  same libraries each year, and `id` counts each one once.

Any tool:

* `dr_export()` writes data in 19 formats, and reports with charts and texts for Word,
  LibreOffice and the web.
* `dr_plot()` has six styles (`style`), `colours`, `font`, `dpi` and `background`,
  white or transparent, and also saves TIFF, JPEG, BMP and EPS.
* `dr_ggplot()` turns a chart into a 'ggplot2' object, and `dr_chart_export()`
  prepares it for Flourish, Datawrapper, RAWGraphs and Vega-Lite.
* `dr_openrefine()` sends data to OpenRefine and `dr_from_openrefine()` brings
  them back with the list of changes.
* `dr_caption()` describes a chart in words, for the caption or as alternative text.

Use without code:

* `dr_app()` opens an application, in English and Spanish, to open, combine,
  filter, analyse and report. Next to each result there are notes on how to
  interpret it and its R code, explained line by line. It is also on the web,
  without installing anything.

For research and teaching:

* `dr_codebook()` writes the data dictionary, `dr_source()` describes data by hand,
  and `dr_replication()` prepares a folder with everything needed to repeat a study.
* `dr_example()` has three related datasets to learn with, and there is a guide in Spanish.

Reading files, after testing 222 real files of 14 countries:

* Titles above the table and notes under it are skipped, in CSV and Excel
  files.
* Numbers with spaces between thousands, or with `%`, are understood, and so
  are files in UTF-16 and the codes `.`, `NaN`, `None` and `null`.
* Names such as `articleId` become `article_id`.
* Large files with dates are read and explored much faster.

Removed, because they depended on one portal: `dr_search()`, `dr_dataset()`,
`dr_parse_search()`, `dr_profile()`, `dr_metadata_check()`, `dr_stars()`,
`dr_report()`, `dr_plot_search()`, `dr_check_links()`, `dr_themes()`, `dr_dcat()`,
`dr_write_dcat()` and `dr_validate_dcat()`.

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
