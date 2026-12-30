# Checks of what is given to the functions, with an error that says what to do.

# One of the values allowed. Unlike match.arg(), it does not complete a word that
# is only the beginning of another: "media", the Spanish for "mean", is not "median".
.dr_pick <- function(arg, choices) {
  name <- deparse(substitute(arg))[1]
  if (missing(choices)) {
    up <- sys.parent()
    choices <- eval(formals(sys.function(up))[[name]], envir = sys.frame(up))
  }
  if (is.null(arg) || identical(arg, choices)) return(choices[1])
  if (is.character(arg) && length(arg) == 1 && arg %in% choices) return(arg)
  hint <- if (identical(arg, "media") && "mean" %in% choices) " The Spanish \"media\" is \"mean\"." else ""
  stop("`", name, "` must be one of: ", paste0("\"", choices, "\"", collapse = ", "), ".", hint, call. = FALSE)
}

# The path of a file that can be read.
.dr_need_file <- function(path) {
  if (is.data.frame(path)) stop("These data are already open: this function needs the path of a file.", call. = FALSE)
  if (!is.character(path) || length(path) != 1 || is.na(path)) {
    stop("Give the path of one file, between quotes.", call. = FALSE)
  }
  if (grepl("^(https?|ftp)://", path)) {
    stop("datareuseR does not download anything: save the file in your computer and give its path.", call. = FALSE)
  }
  if (!file.exists(path)) stop("File not found: ", path, call. = FALSE)
  if (dir.exists(path)) stop("This is a folder, not a file: ", path, call. = FALSE)
}

.dr_need_folder <- function(dir) {
  if (!is.character(dir) || length(dir) != 1 || is.na(dir)) {
    stop("Give the path of one folder, between quotes.", call. = FALSE)
  }
}

# The path of a file that will be written.
.dr_need_place <- function(file) {
  if (is.null(file)) return(invisible())
  if (!is.character(file) || length(file) != 1 || is.na(file)) {
    stop("`file` must be the path of one file, between quotes.", call. = FALSE)
  }
  if (!dir.exists(dirname(file))) stop("The folder does not exist: ", dirname(file), call. = FALSE)
}

# Infinite values, as those of a division by zero, cannot be drawn or compared.
.dr_finite <- function(data, cols) {
  for (k in unique(cols)) {
    bad <- if (is.numeric(data[[k]])) is.infinite(data[[k]]) else FALSE
    if (!any(bad)) next
    warning("Infinite values of '", k, "' counted as missing: ", sum(bad), ".", call. = FALSE)
    data[[k]][bad] <- NA
  }
  data
}

# A column without any value is read as text: say that it is empty.
.dr_not_numeric <- function(data, column) {
  stop("Column '", column, "' is ", if (all(is.na(data[[column]]))) "empty." else "not numeric.", call. = FALSE)
}
