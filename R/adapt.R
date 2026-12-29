#' Adapt a table for another use
#'
#' Reusing data often means changing them: correcting a value, sorting the
#' rows, keeping some columns or giving them other names. This function does it
#' without touching the original file, and writes down every change.
#'
#' The changes are always made in the same order: `replace`, `sort`, `columns`
#' and `rename`. So all the names are those that the columns have in `data`.
#' To keep only some rows use `data[condition, ]`, to put several tables together
#' [dr_combine()], and to save the result [dr_export()].
#'
#' Not every licence allows publishing data that have been changed: see
#' [dr_licences()]. If you publish them, say what you changed.
#'
#' @param data A data frame.
#' @param replace Values to correct: a list with a vector for each column,
#'   whose names are the present values and whose contents are the new ones. `NA`
#'   says that the value is not known.
#' @param sort Columns to sort the rows by, the most important first.
#'   Rows without a value go last.
#' @param decreasing Whether to sort from highest to lowest; one value, or one for
#'   each column of `sort`.
#' @param columns Columns to keep, in the order wanted.
#' @param rename New names: a vector whose names are the present ones.
#' @return A data frame. Its attribute `dr_log` has the changes made, after those
#'   of [dr_read()].
#' @seealso [dr_clean_csv()] to correct a whole file that is badly written.
#' @export
#' @examples
#' d <- dr_read(dr_example("loans_csv"))
#' a <- dr_adapt(d, replace = list(library = c(Sur = "South")),
#'               sort = c("year", "loans"), decreasing = c(FALSE, TRUE),
#'               columns = c("year", "library", "loans"),
#'               rename = c(library = "branch"))
#' head(a)
#' attr(a, "dr_log")
dr_adapt <- function(data, replace = NULL, sort = NULL, decreasing = FALSE, columns = NULL, rename = NULL) {
  if (!is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)
  keep <- attributes(data)[c("dr_log", "dr_source")]
  data <- as.data.frame(data, stringsAsFactors = FALSE)
  log <- .dr_log()
  has <- function(k, arg) {
    if (!is.character(k) || anyNA(k)) stop("`", arg, "` must have names of columns.", call. = FALSE)
    if (anyDuplicated(k)) stop("`", arg, "` repeats a column: ", k[anyDuplicated(k)], ".", call. = FALSE)
    bad <- setdiff(k, names(data))
    if (length(bad)) stop("Not in the data: ", paste(bad, collapse = ", "), ".", call. = FALSE)
  }
  if (length(replace)) {
    if (!is.list(replace) || is.null(names(replace))) {
      stop("`replace` must be a list with the name of each column, such as list(town = c(Getaffe = \"Getafe\")).", call. = FALSE)
    }
    has(names(replace), "replace")
    for (k in names(replace)) {
      r <- .dr_replace(data[[k]], replace[[k]], k)
      data[[k]] <- r$value
      log$note("value", k, r$n, paste0(names(replace[[k]]), " \u2192 ", replace[[k]], collapse = "; "))
    }
  }
  if (length(sort)) {
    has(sort, "sort")
    if (!is.logical(decreasing) || anyNA(decreasing) || !length(decreasing) %in% c(1L, length(sort))) {
      stop("`decreasing` must be TRUE or FALSE, one or as many as columns in `sort`.", call. = FALSE)
    }
    down <- rep_len(decreasing, length(sort))
    keys <- Map(function(z, d) {
      if (is.list(z)) stop("Columns that hold lists cannot be sorted.", call. = FALSE)
      r <- rank(xtfrm(z), na.last = "keep", ties.method = "min")
      if (d) -r else r
    }, data[sort], down)
    data <- data[do.call(order, unname(keys)), , drop = FALSE]
    rownames(data) <- NULL
    log$note("sorted", NA_character_, nrow(data), paste0(sort, ifelse(down, " (decreasing)", ""), collapse = ", "))
  }
  if (length(columns)) {
    has(columns, "columns")
    out <- setdiff(names(data), columns)
    data <- data[columns]
    log$note("columns", NA_character_, length(columns), if (length(out)) paste("Removed:", paste(out, collapse = ", ")) else
      paste(columns, collapse = ", "))
  }
  if (length(rename)) {
    if (is.null(names(rename)) || !is.character(rename) || anyNA(rename) || !all(nzchar(trimws(rename)))) {
      stop("`rename` must have the new names, such as c(old = \"new\").", call. = FALSE)
    }
    has(names(rename), "rename")
    new <- names(data)
    new[match(names(rename), new)] <- trimws(rename)
    if (anyDuplicated(new)) stop("There is already a column called '", new[anyDuplicated(new)], "'.", call. = FALSE)
    names(data) <- new
    for (k in names(rename)) log$note("column_name", trimws(rename[[k]]), NA, paste("Original name:", k))
  }
  attr(data, "dr_source") <- keep$dr_source
  attr(data, "dr_log") <- do.call(rbind, c(list(keep$dr_log), log$all()))
  data
}

# Changes some values of a column without changing its type.
.dr_replace <- function(z, new, k) {
  old <- names(new)
  if (is.null(old) || is.list(new) || !all(nzchar(old))) {
    stop("In `replace`, say the present and the new value of '", k, "', such as c(\"999\" = NA).", call. = FALSE)
  }
  wrong <- function(x) stop("'", x, "' does not fit in the column '", k, "'.", call. = FALSE)
  text <- as.character(new)
  if (is.numeric(z) || inherits(z, "Date")) {
    as <- if (is.numeric(z)) function(x) suppressWarnings(as.numeric(x)) else function(x) as.Date(x, format = "%Y-%m-%d")
    from <- as(old)
    to <- as(text)
    if (anyNA(from)) wrong(old[is.na(from)][1])
    if (any(is.na(to) & !is.na(text))) wrong(text[is.na(to) & !is.na(text)][1])
    if (is.integer(z) && all(is.na(to) | to == round(to))) to <- as.integer(to)
    at <- match(z, from)
  } else if (is.logical(z)) {
    to <- as.logical(text)
    if (any(is.na(to) & !is.na(text))) wrong(text[is.na(to) & !is.na(text)][1])
    at <- match(as.character(z), old)
  } else {
    if (is.list(z)) stop("The column '", k, "' holds lists.", call. = FALSE)
    to <- text
    at <- match(as.character(z), old)
    if (is.factor(z)) levels(z) <- unique(c(levels(z), stats::na.omit(to)))
  }
  miss <- setdiff(seq_along(old), at)
  if (length(miss)) stop("'", old[miss[1]], "' is not in the column '", k, "'.", call. = FALSE)
  i <- which(!is.na(at))
  z[i] <- to[at[i]]
  list(value = if (is.factor(z)) droplevels(z) else z, n = length(i))
}
