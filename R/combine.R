#' Compare two versions of a dataset
#'
#' Lists what changed between two editions of the same data: columns, rows
#' and, with a key, each modified value. It complements [dr_verify()], which
#' only tells that a file has changed.
#'
#' @param old,new Data frames.
#' @param key Columns that identify each row. Without them, whole rows are
#'   compared, so a modified row counts as one removed and one added.
#' @return A list with class `dr_comparison`: `columns` (`column` and
#'   `status`: `"added"`, `"removed"` or `"type_changed"`), `added` and
#'   `removed` (rows), `changed` (a data frame with the key, `column`, `old`
#'   and `new`, or `NULL` without key) and `n` (rows of each version).
#' @export
#' @examples
#' old <- dr_read(dr_example("loans_csv"))
#' new <- old[-1, ]
#' new$loans[1] <- 1
#' dr_compare(old, new, key = c("library", "year"))
dr_compare <- function(old, new, key = NULL) {
  old <- .dr_prepare(old)
  new <- .dr_prepare(new)
  .dr_need(old, key)
  .dr_need(new, key)
  common <- intersect(names(old), names(new))
  if (!length(common)) stop("The two versions have no column in common.", call. = FALSE)
  kind <- function(v) if (is.numeric(v)) "number" else if (inherits(v, "Date")) "date" else "text"
  retyped <- common[vapply(common, function(c) kind(old[[c]]) != kind(new[[c]]), logical(1))]
  st <- list(added = setdiff(names(new), names(old)), removed = setdiff(names(old), names(new)), type_changed = retyped)
  columns <- data.frame(column = unlist(st, use.names = FALSE), status = rep(names(st), lengths(st)),
                        stringsAsFactors = FALSE)
  txt <- function(v) ifelse(is.na(v), NA, if (is.numeric(v)) trimws(formatC(v, digits = 15, format = "g")) else
                            as.character(v))
  id <- function(d, cols) do.call(paste, c(lapply(cols, function(c) txt(d[[c]])), sep = "\r"))
  changed <- NULL
  if (is.null(key)) {
    o <- id(old, common); n <- id(new, common)
    # Repeated rows are counted, not only looked up.
    o <- paste(o, stats::ave(seq_along(o), o, FUN = seq_along)); n <- paste(n,
      stats::ave(seq_along(n), n, FUN = seq_along))
  } else {
    o <- id(old, key); n <- id(new, key)
    if (anyDuplicated(o) || anyDuplicated(n)) {
      stop("The key does not identify each row: ", sum(duplicated(o)), " repeated in `old` and ", sum(duplicated(n)),
           " in `new`.", call. = FALSE)
    }
    i <- which(o %in% n)
    j <- match(o[i], n)
    parts <- lapply(setdiff(common, key), function(c) {
      a <- txt(old[[c]])[i]; b <- txt(new[[c]])[j]
      w <- which(is.na(a) != is.na(b) | (!is.na(a) & !is.na(b) & a != b))
      if (!length(w)) return(NULL)
      cbind(old[i[w], key, drop = FALSE], data.frame(column = c, old = a[w], new = b[w], stringsAsFactors = FALSE))
    })
    changed <- do.call(rbind, parts)
    if (is.null(changed)) {
      changed <- cbind(old[0, key, drop = FALSE], data.frame(column = character(), old = character(),
        new = character()))
    }
    rownames(changed) <- NULL
  }
  structure(list(columns = columns, added = new[!n %in% o, , drop = FALSE], removed = old[!o %in% n, , drop = FALSE],
                 changed = changed, n = c(old = nrow(old), new = nrow(new))), class = c("dr_comparison", "list"))
}

#' @export
print.dr_comparison <- function(x, ...) {
  cat(sprintf("Rows: %d before, %d now; %d added, %d removed.\n", x$n[["old"]], x$n[["new"]], nrow(x$added),
              nrow(x$removed)))
  if (!is.null(x$changed)) {
    cat(sprintf("Values changed: %d.\n", nrow(x$changed)))
    if (nrow(x$changed)) print(utils::head(x$changed, 10), row.names = FALSE)
    if (nrow(x$changed) > 10) cat("... see $changed\n")
  }
  if (nrow(x$columns)) print(x$columns, row.names = FALSE)
  invisible(x)
}

#' Join two datasets by a common key
#'
#' Open data from different publishers write the same place in different
#' ways: `"LEGANES"` and `"Leganés"`, `"08001"` and `8001`. This function
#' compares keys without case, accents, punctuation or repeated spaces, and
#' reports what did not match, which is where joined data usually go wrong.
#' When a key is a number on one side only, leading zeros are ignored.
#'
#' Before publishing the result, see [dr_licence_compatible()].
#'
#' @param x,y Data frames. All the rows of `x` are kept.
#' @param by Key columns: names present in both, or a named vector such as
#'   `c(municipality = "town")` when they differ (`x` first).
#' @param suffix Added to the columns of `y` whose name is already in `x`.
#' @return A list with class `dr_join`: `data` (`x` with the columns of `y`), `matched` and `unmatched_x` (rows
#'   of `x`), `unmatched_y` and `unmatched_x_keys`, `unmatched_y_keys` (the
#'   keys, to review them). It stops when a key is repeated in `y`, since the
#'   rows of `x` would be multiplied.
#' @seealso [dr_combine()] for more than two datasets.
#' @export
#' @examples
#' loans <- dr_read(dr_example("loans_csv"))
#' people <- data.frame(town = c("GETAFE", "LEGANES", "Parla"), population = c(185000, 192000, 133000))
#' j <- dr_join(loans, people, by = c(municipality = "town"))
#' j
#' head(j$data)
dr_join <- function(x, y, by, suffix = "_y") {
  x <- .dr_prepare(x)
  y <- .dr_prepare(y)
  bx <- if (is.null(names(by))) by else ifelse(nzchar(names(by)), names(by), by)
  by <- unname(by)
  .dr_need(x, bx)
  .dr_need(y, by)
  key <- function(d, cols, other, ocols) {
    k <- lapply(seq_along(cols), function(i) .dr_key(d[[cols[i]]],
                                                     is.numeric(d[[cols[i]]]) != is.numeric(other[[ocols[i]]])))
    miss <- Reduce(`|`, lapply(k, is.na))
    k <- do.call(paste, c(k, sep = "\r"))
    k[miss] <- NA
    k
  }
  kx <- key(x, bx, y, by)
  ky <- key(y, by, x, bx)
  dup <- unique(ky[!is.na(ky) & duplicated(ky)])
  if (length(dup)) {
    stop("The key is repeated in `y`: ", paste(utils::head(gsub("\r", " / ", dup), 5), collapse = ", "),
         ". Summarise `y` first, e.g. with dr_aggregate().", call. = FALSE)
  }
  m <- match(kx, ky, incomparables = NA)
  add <- y[m, setdiff(names(y), by), drop = FALSE]
  clash <- names(add) %in% names(x)
  names(add)[clash] <- paste0(names(add)[clash], suffix)
  names(add) <- utils::tail(make.unique(c(names(x), names(add)), sep = "_"), length(add))
  data <- cbind(x, add)
  rownames(data) <- NULL
  show <- function(d, cols, i) unique(do.call(paste, c(lapply(cols, function(c) as.character(d[[c]][i])), sep = " / ")))
  left <- !seq_along(ky) %in% m
  structure(list(data = data, matched = sum(!is.na(m)), unmatched_x = sum(is.na(m)), unmatched_y = sum(left),
                 unmatched_x_keys = show(x, bx, is.na(m)), unmatched_y_keys = show(y, by, left)),
            class = c("dr_join", "list"))
}

#' @export
print.dr_join <- function(x, ...) {
  cat(sprintf("Joined: %d of %d rows found a match.\n", x$matched, nrow(x$data)))
  show <- function(lab, k) if (length(k)) {
    cat(lab, paste(utils::head(k, 10), collapse = ", "), if (length(k) > 10) sprintf("... (%d)", length(k)), "\n")
  }
  show("Without match in y:", x$unmatched_x_keys)
  show("Not used from y:", x$unmatched_y_keys)
  invisible(x)
}

#' Put several files with the same structure together
#'
#' Publishers often split a dataset in one file per year or per region. This
#' function puts their rows together. Columns are matched by name, ignoring
#' case, accents and signs, and a new column says where each row comes from.
#'
#' To add columns from another dataset, use [dr_join()]. Before publishing the
#' result, check the licences with [dr_licence_compatible()].
#'
#' @param x A list of data frames, preferably with names, or the paths of the
#'   files, which are read with [dr_read()].
#' @param source Name of the column that identifies the origin of each row,
#'   with the names of the list or of the files. `NULL` to omit it.
#' @param ... Arguments for [dr_read()] when `x` has paths.
#' @return A list with class `dr_stack`: `data`, `columns` (each column, in how
#'   many files it is, from which ones it is missing, and whether it had to be
#'   turned into text) and `repeated` (rows equal in everything but the
#'   origin; they are kept).
#' @export
#' @examples
#' d <- dr_read(dr_example("loans_csv"))
#' s <- dr_stack(list("2024" = d[d$year == 2024, ], "2025" = d[d$year == 2025, ]))
#' s
#' head(s$data)
dr_stack <- function(x, source = "source", ...) {
  if (is.data.frame(x)) stop("`x` must be a list of data frames or several paths.", call. = FALSE)
  if (is.character(x)) {
    n <- basename(x)
    x <- lapply(x, dr_read, ...)
    names(x) <- n
  }
  if (length(x) < 2 || !all(vapply(x, is.data.frame, logical(1)))) stop("Give at least two data frames or files.",
    call. = FALSE)
  if (is.null(names(x))) names(x) <- rep("", length(x))
  names(x)[!nzchar(names(x))] <- seq_along(x)[!nzchar(names(x))]
  names(x) <- make.unique(names(x))
  x <- lapply(x, .dr_prepare)
  keys <- lapply(x, function(d) make.unique(.dr_simple_names(names(d)), sep = "_"))
  all <- unique(unlist(keys))
  name <- vapply(all, function(k) {
    i <- which(vapply(keys, function(v) k %in% v, logical(1)))[1]
    names(x[[i]])[match(k, keys[[i]])]
  }, character(1))
  name <- make.unique(unname(name), sep = "_")
  if (length(Reduce(intersect, keys)) == 0) stop("The files have no column in common.", call. = FALSE)
  kind <- function(v) if (inherits(v, "Date")) "date" else if (is.numeric(v)) "number" else
    if (is.logical(v)) "logical" else "text"
  info <- new.env(parent = emptyenv())
  info$rows <- vector("list", length(all))
  cols <- lapply(seq_along(all), function(j) {
    v <- Map(function(d, k) {
      i <- match(all[j], k)
      if (is.na(i)) NULL else d[[i]]
    }, x, keys)
    here <- !vapply(v, is.null, logical(1))
    # Empty columns do not decide the type.
    full <- here & vapply(v, function(z) any(!is.na(z)), logical(1))
    t <- unique(vapply(v[full], kind, character(1)))
    text <- length(t) > 1
    info$rows[[j]] <- data.frame(column = name[j], files = sum(here),
                                 missing_from = paste(names(x)[!here], collapse = "; "),
                                 as_text = text, stringsAsFactors = FALSE)
    t <- if (length(t) == 1) t else "text"
    blank <- switch(t, date = as.Date(NA), number = NA_real_, logical = NA, NA_character_)
    do.call(c, unname(Map(function(z, d) {
      if (is.null(z) || !any(!is.na(z))) rep(blank, nrow(d)) else if (t == "text") as.character(z) else z
    }, v, x)))
  })
  names(cols) <- name
  data <- as.data.frame(cols, stringsAsFactors = FALSE, optional = TRUE)
  names(data) <- name
  rep <- sum(duplicated(data))
  if (!is.null(source)) {
    if (source %in% name) stop("There is already a column called '", source, "'; choose another name in `source`.",
                               call. = FALSE)
    data <- cbind(stats::setNames(data.frame(rep_len(names(x),
                                                     length(x))[rep.int(seq_along(x), vapply(x, nrow, integer(1)))],
                                             stringsAsFactors = FALSE), source), data)
  }
  rownames(data) <- NULL
  info <- do.call(rbind, info$rows)
  if (any(info$as_text)) {
    warning("Read as text, because the files have different types: ",
            paste(info$column[info$as_text], collapse = ", "), call. = FALSE)
  }
  structure(list(data = data, columns = info, repeated = rep), class = c("dr_stack", "list"))
}

#' @export
print.dr_stack <- function(x, ...) {
  n <- max(x$columns$files)
  cat(sprintf("Stacked: %d rows, %d columns.\n", nrow(x$data), ncol(x$data)))
  part <- x$columns[nzchar(x$columns$missing_from), ]
  if (nrow(part)) cat("Not in all files: ", paste0(part$column, " (missing from ", part$missing_from, ")",
                                                   collapse = "; "), "\n", sep = "")
  if (x$repeated) cat("Repeated rows, kept: ", x$repeated, "\n", sep = "")
  invisible(x)
}

# The datasets given one by one or in a list, with names.
.dr_sets <- function(x, more, said) {
  if (is.data.frame(x)) {
    d <- c(list(x), more)
    given <- if (is.null(names(more))) rep("", length(more)) else names(more)
    given <- c("", given)
    auto <- vapply(seq_along(d), function(i) if (is.symbol(said[[i]])) as.character(said[[i]]) else paste0("data", i),
                   character(1))
    names(d) <- ifelse(nzchar(given), given, auto)
  } else {
    d <- x
    if (is.list(d) && is.null(names(d))) names(d) <- paste0("data", seq_along(d))
  }
  if (!is.list(d) || !length(d) || !all(vapply(d, is.data.frame, NA))) {
    stop("`x` must be a data frame or a list of data frames.", call. = FALSE)
  }
  names(d) <- make.unique(names(d))
  lapply(d, .dr_prepare)
}

#' Combine several datasets at once
#'
#' Puts together two, three or more datasets. Those with the same columns are
#' stacked with the first one, and the columns of the others are added by what they have
#' in common, which is looked for as in [dr_connections()]. The order does not
#' matter: a dataset that only has something in common with the third waits
#' until the third is in.
#'
#' All the rows of the first dataset are kept, so begin with the one that is
#' studied. When a dataset has several rows for each one of the first, such as
#' a detail for each month, summarise it before with [dr_aggregate()].
#'
#' @param x The first data frame, or a list with all of them.
#' @param ... More data frames.
#' @param by How to combine some of them, as a list with their names. For each
#'   one, `"rows"` to stack it, or the key columns as in [dr_join()]: what
#'   is already combined first, `c(municipality = "town")`. What is not said is looked for.
#' @return A list with class `dr_combine`: `data`; `steps`, with a row for each
#'   dataset added (`dataset`, `how`: `"rows"`, `"columns"` or `"left out"`, `by`,
#'   `matched` and `unmatched` rows, and `repeated`, whether a row of the dataset was
#'   used for several rows, so that its amounts cannot be added up); `by`, to
#'   repeat it; and `parts`, what [dr_stack()] and [dr_join()] returned.
#' @seealso [dr_licence_compatible()], before publishing the result.
#' @export
#' @examples
#' loans <- dr_read(dr_example("loans_csv"))
#' towns <- dr_read(dr_example("towns_csv"))
#' staff <- dr_read(dr_example("staff_csv"))
#' k <- dr_combine(loans, towns, staff)
#' k
#' head(k$data)
dr_combine <- function(x, ..., by = NULL) {
  d <- .dr_sets(x, list(...), as.list(substitute(list(x, ...)))[-1])
  if (length(d) < 2) stop("Give at least two data frames.", call. = FALSE)
  first <- names(d)[1]
  rest <- names(d)[-1]
  if (length(by) && (!is.list(by) || is.null(names(by)) || !all(names(by) %in% rest))) {
    stop("`by` must be a list with names of the datasets that are added: ", paste(rest, collapse = ", "), call. = FALSE)
  }
  like <- function(a, b) length(intersect(.dr_simple_names(names(a)),
                                          .dr_simple_names(names(b)))) >= 0.8 * max(length(a), length(b))
  rows <- rest[vapply(rest, function(k) if (is.null(by[[k]])) like(d[[1]], d[[k]]) else
                      identical(unname(by[[k]]), "rows") && !"rows" %in% names(d[[k]]), NA)]
  parts <- used <- list()
  steps <- new.env(parent = emptyenv())
  steps$rows <- list()
  add <- function(k, how, keys = NA_character_, matched = NA_integer_, unmatched = NA_integer_, repeated = FALSE) {
    steps$rows[[k]] <- data.frame(dataset = k, how = how, by = keys, matched = matched, unmatched = unmatched,
                                  repeated = repeated, stringsAsFactors = FALSE)
  }
  data <- d[[1]]
  if (length(rows)) {
    z <- dr_stack(d[c(first, rows)], source = if (any(vapply(d[c(first, rows)],
      function(k) "source" %in% .dr_simple_names(names(k)), NA))) NULL else "source")
    data <- z$data
    parts$rows <- z
    for (k in rows) { add(k, "rows", matched = nrow(d[[k]])); used[[k]] <- "rows" }
  }
  wait <- setdiff(rest, rows)
  repeat {
    before <- length(wait)
    for (k in wait) {
      y <- d[[k]]
      keys <- by[[k]]
      if (is.null(keys)) keys <- .dr_join_keys(data, y, .dr_shared(data, y, .dr_types(data), .dr_types(y), 0.5))
      if (!length(keys)) next
      bx <- if (is.null(names(keys))) keys else ifelse(nzchar(names(keys)), names(keys), keys)
      # The key may be in a dataset that is still waiting.
      if (!all(bx %in% names(data)) && length(wait) > 1) next
      z <- tryCatch(dr_join(data, y, keys, suffix = paste0("_", .dr_simple_names(sub("[.][A-Za-z0-9]+$", "", k)))),
                    error = function(e) stop(k, ": ", conditionMessage(e), call. = FALSE))
      add(k, "columns", paste(ifelse(bx == keys, bx, paste(bx, "=", keys)), collapse = ", "), z$matched, z$unmatched_x,
          anyDuplicated(data[bx]) > 0)
      data <- z$data
      parts[[k]] <- z
      used[[k]] <- stats::setNames(unname(keys), bx)
      wait <- setdiff(wait, k)
    }
    if (!length(wait) || length(wait) == before) break
  }
  for (k in wait) {
    if (!is.null(by[[k]])) stop(k, ": Not a column: ", paste(setdiff(if (is.null(names(by[[k]]))) by[[k]] else
      names(by[[k]]), names(data)), collapse = ", "), call. = FALSE)
    add(k, "left out")
  }
  if (length(wait)) {
    warning("Left out, because nothing in common identifies their rows: ", paste(wait, collapse = ", "),
            ". Say the columns in `by`, or summarise them first with dr_aggregate().", call. = FALSE)
  }
  steps <- do.call(rbind, unname(steps$rows))
  structure(list(data = data, steps = steps, by = used, parts = parts), class = c("dr_combine", "list"))
}

#' @export
print.dr_combine <- function(x, ...) {
  cat(sprintf("Combined: %d rows, %d columns.\n", nrow(x$data), ncol(x$data)))
  s <- x$steps
  cat(paste0("  ", s$dataset, ": ", ifelse(s$how == "rows", paste(s$matched, "rows added"),
    ifelse(s$how == "columns", paste0("columns added by ", s$by, "; ", s$matched, " of ", s$matched + s$unmatched,
                                      " rows matched"), "left out"))), sep = "\n")
  if (any(s$repeated)) cat("Amounts of ", paste(s$dataset[s$repeated], collapse = ", "),
                           " are repeated in several rows: do not add them up.\n", sep = "")
  invisible(x)
}
