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
