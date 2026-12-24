#' datareuseR: Find, Reuse and Learn from Open Data
#'
#' Tools to find, assess, prepare, analyse and describe open data for reuse:
#'
#' * **Find** - [dr_search()], [dr_dataset()] and [dr_download()] query
#'   data.europa.eu, which harvests national catalogues such as datos.gob.es;
#'   [dr_parse_search()] parses saved responses offline.
#' * **Assess** - [dr_licence_normalise()], [dr_format_normalise()],
#'   [dr_stars()], [dr_metadata_check()] and [dr_profile()].
#' * **Map a topic** - [dr_landscape()], [dr_landscape_by()], [dr_keywords()]
#'   and [dr_plot_landscape()].
#' * **Prepare** - [dr_check_csv()] and [dr_clean_csv()] find and fix problems
#'   in CSV files; [dr_verify()] tells whether the data changed.
#' * **Analyse** - [dr_read()], [dr_describe()], [dr_aggregate()],
#'   [dr_trend()], [dr_relations()] and [dr_compare()].
#' * **Combine** - [dr_stack()] and [dr_join()].
#' * **Visualise** - [dr_plot()], [dr_caption()], [dr_plot_search()] and
#'   [dr_explore()].
#' * **Research** - [dr_protocol()], [dr_codebook()], [dr_source()],
#'   [dr_cite()], [dr_export()] and [dr_replication()].
#' * **Describe** - [dr_dcat()] and [dr_write_dcat()] produce DCAT-AP
#'   metadata.
#'
#' [dr_reuse()] does the whole journey in one step, and [dr_app()] opens an
#' application to do it without code.
#'
#' Reference tables: [dr_licences()], [dr_formats()], [dr_themes()];
#' [dr_update_tables()] brings them up to date.
#'
#' @keywords internal
"_PACKAGE"
