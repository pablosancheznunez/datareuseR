#' datareuseR: Learn to Reuse Public Data and Documents
#'
#' With this package you can open, clean, combine, understand and cite public
#' data, or any other table. Everything works with files of your own and without
#' the internet, which is only used to open links and persistent identifiers.
#' It does not search for data, fit statistical models or upload anything.
#'
#' * **Open** - [dr_read()] for files, [dr_locate()] for web addresses and
#'   persistent identifiers, [dr_source()] to describe data by hand, and
#'   [dr_download()].
#' * **Adapt** - [dr_adapt()] corrects values, sorts, keeps some columns and renames
#'   them, and writes down every change.
#' * **Prepare** - [dr_check_csv()] and [dr_clean_csv()] find and fix problems
#'   in CSV files; [dr_validate()] checks your own rules, and [dr_verify()] tells
#'   whether the data changed.
#' * **Connect** - [dr_connections()] and [dr_plot_connections()] show what
#'   goes together in one or more datasets; [dr_combine()] puts several
#'   together at once, [dr_join()] and [dr_stack()] two or more in one way, and
#'   [dr_compare()] tells two versions apart.
#' * **Analyse** - [dr_describe()], [dr_aggregate()], [dr_trend()],
#'   [dr_relations()] and [dr_test()].
#' * **Draw** - [dr_plot()], [dr_caption()] and [dr_explore()].
#' * **Take it elsewhere** - [dr_export()], [dr_ggplot()],
#'   [dr_chart_export()] and [dr_openrefine()].
#' * **Cite and repeat** - [dr_cite()], [dr_codebook()],
#'   [dr_licence_compatible()] and [dr_replication()].
#'
#' [dr_reuse()] does the whole journey in one step, and [dr_app()] opens an
#' application to do it without code. [dr_example()] has data to learn with.
#'
#' @keywords internal
"_PACKAGE"
