#' Check the data against your own rules
#'
#' Says which rows break the rules that these data should meet, such as a year
#' between 1900 and 2026, a column that cannot be empty or a list of accepted
#' values. It changes nothing: a value that breaks a rule may be a mistake, or
#' the rule may be wrong.
#'
#' Empty cells only count for `required`. To know whether the file itself has
#' problems, before reading it, see [dr_check_csv()].
#'
#' @param data A data frame, e.g. from [dr_read()].
#' @param required Names of the columns that cannot have empty cells.
#' @param unique Columns whose values, together, cannot be repeated, such as
#'   `c("library", "year")`. For several rules of this kind, a list.
#' @param between Named list with the lowest and the highest value accepted in
#'   each column, such as `list(year = c(1900, 2026))`. `NA` sets no limit.
#'   Dates are written as `"2026-01-31"`.
#' @param among Named list with the values accepted in each column.
#' @return A data frame with one row per rule: `column`, `rule`, `expected`,
#'   `checked` (cells or rows compared), `failed`, `pass` and `examples` (the
#'   first values that break it). The attribute `rows` has, for each rule, the
#'   numbers of the rows that break it.
#' @export
#' @examples
#' d <- dr_read(dr_example("loans_csv"))
#' v <- dr_validate(d, required = "loans", unique = c("library", "year"),
#'                  between = list(year = c(2016, 2024)))
#' v
#' d[attr(v, "rows")[[3]], ]
dr_validate <- function(data, required = NULL, unique = NULL, between = NULL, among = NULL) {
  data <- .dr_prepare(data)
  if (!is.null(unique) && !is.list(unique)) unique <- list(unique)
  for (z in list(between, among)) if (length(z) && (!is.list(z) || is.null(names(z)) || !all(nzchar(names(z))))) {
    stop("`between` and `among` must be lists with the names of the columns.", call. = FALSE)
  }
  .dr_need(data, c(required, unlist(unique), names(between), names(among)))
  if (!length(c(required, unique, between, among))) stop("Give at least one rule.", call. = FALSE)
  blank <- function(v) is.na(v) | !nzchar(trimws(as.character(v)))
  rows <- list()
  add <- function(column, rule, expected, checked, bad, shown) {
    bad <- which(bad)
    first <- utils::head(base::unique(.dr_txt(shown)[bad]), 3)
    rows[[length(rows) + 1]] <<- bad
    data.frame(column = column, rule = rule, expected = expected, checked = checked, failed = length(bad),
               pass = !length(bad), examples = if (rule == "required") "" else paste(first, collapse = "; "),
               stringsAsFactors = FALSE)
  }
  out <- c(
    lapply(required, function(k) add(k, "required", "", nrow(data), blank(data[[k]]), data[[k]])),
    lapply(unique, function(k) {
      some <- !Reduce(`&`, lapply(data[k], blank))
      key <- do.call(paste, c(lapply(data[k], .dr_txt), sep = ", "))
      # The parts are kept apart, so that "a, b" and "c" is not "a" and "b, c".
      id <- do.call(paste, c(lapply(data[k], .dr_known), sep = "\r"))
      add(paste(k, collapse = " + "), "unique", "", sum(some), some & (duplicated(id) | duplicated(id, fromLast = TRUE)), key)
    }),
    lapply(names(between), function(k) {
      x <- data[[k]]
      lim <- between[[k]]
      if (length(lim) != 2 || all(is.na(lim))) stop("Give two limits for '", k, "', or one and NA.", call. = FALSE)
      shown <- .dr_txt(x)
      month <- .dr_month(x)
      if (!is.null(month)) x <- month
      if (inherits(x, "Date")) {
        text <- as.character(lim)
        half <- grepl("^[0-9]{4}-[0-9]{2}$", text)
        lim <- as.Date(ifelse(half, paste0(text, "-01"), text), format = "%Y-%m-%d")
        if (anyNA(lim[!is.na(text)])) stop("Write the dates of '", k, "' as 2026-01-31.", call. = FALSE)
      } else if (!is.numeric(x) || !(is.numeric(lim) || is.logical(lim))) {
        stop("Column '", k, "' and its limits must be numbers or dates.", call. = FALSE)
      }
      if (!anyNA(lim) && lim[1] > lim[2]) stop("The lower limit of '", k, "' is above the upper one.", call. = FALSE)
      some <- !is.na(x)
      bad <- some & ((!is.na(lim[1]) & x < lim[1]) | (!is.na(lim[2]) & x > lim[2]))
      say <- function(z) if (inherits(z, "Date")) format(z) else format(z, digits = 15, trim = TRUE, scientific = FALSE)
      add(k, "between", paste(c(if (!is.na(lim[1])) paste(">=", say(lim[1])), if (!is.na(lim[2])) paste("<=", say(lim[2]))),
                              collapse = ", "), sum(some), bad %in% TRUE, shown)
    }),
    lapply(names(among), function(k) {
      x <- .dr_txt(data[[k]])
      some <- !blank(x)
      good <- .dr_txt(among[[k]])
      # "100000" and 100000 are the same value.
      same <- if (is.numeric(data[[k]])) .dr_txt(suppressWarnings(as.numeric(good))) else good
      add(k, "among", paste(good, collapse = "; "), sum(some), some & !x %in% same[!is.na(same)], x)
    }))
  out <- do.call(rbind, out)
  attr(out, "rows") <- rows
  out
}
