.ds_pat <- c(
  email = "[[:alnum:]._%+-]+@[[:alnum:].-]+\\.[[:alpha:]]{2,}",
  # IBAN, and cards of 16 figures in groups.
  account = paste0("(?<![[:alnum:]])[A-Z]{2}[0-9]{2}(?:[ -]?[A-Z0-9]{4}){3,7}(?:[ -]?[A-Z0-9]{1,3})?(?![[:alnum:]])|",
                   "(?<![[:alnum:]-])[0-9]{4}(?:[ -][0-9]{4}){3}(?![[:alnum:]-])"),
  phone = paste0("(?<![[:alnum:]])[89][0-9][ .-][0-9]{3}[ .-][0-9]{2}[ .-][0-9]{2}(?![[:alnum:]])|",
                 "(?<![[:alnum:]])(?:\\([0-9]{3}\\) ?|[0-9]{3}-)[0-9]{3}-[0-9]{4}(?![[:alnum:]])|",
                 "(?<![[:alnum:]])(?:(?:\\+|00)34[ .-]?)?[6789][0-9]{2}[ .-]?(?:[0-9]{3}[ .-]?[0-9]{3}|[0-9]{2}[ .-]?[0-9]{2}",
                 "[ .-]?[0-9]{2})(?![[:alnum:]])|\\+[0-9][0-9 .-]{7,}[0-9]"),
  national = "(?<![[:alnum:]])(?:[0-9]{8}|[0-9]{1,2}\\.[0-9]{3}\\.[0-9]{3}|[XYZxyz]-?[0-9]{7})[ -]?[A-Za-z](?![[:alnum:]])")

.ds_plain <- function(x) {
  # "lastName" is "last_name".
  x <- gsub("([a-z])([A-Z])", "\\1_\\2", enc2utf8(x))
  x <- chartr("\u00e1\u00e9\u00ed\u00f3\u00fa\u00fc\u00f1", "aeiouun", tolower(x))
  x <- gsub("([^a-z0-9]|_)+", "_", x)
  paste0("_", x, "_")
}

.ds_by_name <- c(
  direct = paste0("_(nombres?|apellidos?|name|full_?name|first_?name|last_?name|surname|user_?name|correo|e_?mails?|mail|",
                  "telefono|tfno|movil|phone|telephone|mobile|dni|nie|nif|pasaporte|passport|carnet?|card|card_number|",
                  "direccion|domicilio|address|ip|nia|nuss|ssn|iban|orcid|matricula|id_(usuario|alumno|persona|user|student|person)|",
                  "(usuario|alumno|persona|user|student|person)_id)_|",
                  "^_(alumn[oa]|estudiante|student|paciente|patient|emplead[oa]|employee|usuari[oa]|user|persona|person)_$"),
  quasi = paste0("_(nacimiento|birth|born|edad|age|sexo|sex|genero|gender|postal|cp|postcode|zip|municipio|town|city|",
                 "ciudad|localidad|poblacion|provincia|barrio|titulacion|grado|degree|carrera|curso|course|profesion|ocupacion|",
                 "occupation|job|cargo|puesto|departamento|department|nacionalidad|nationality|pais|country|estado_civil|marital_status|latitude?|latitud|longitude?|lat|lon|lng)_"),
  sensitive = paste0("_(materia|subject|topic|tema|titulo|title|obra|libro|book|salud|health|diagnostico|diagnosis|",
                     "enfermedad|discapacidad|disability|religi?on|raza|race|sexualidad|sexuality|ideologia|politica|politics|partido|afiliacion|",
                     "sindicato|union|etnia|ethnicity|orientacion|sancion|sanciones|salario|sueldo|salary|ingresos|income|",
                     "nota|notas|grade)_"))

# Dates as ISO text; NA when they cannot be read. In dates with bars, the day goes first unless that is impossible.
.ds_dates <- function(v) {
  v <- as.character(v)
  # The order of day and month is decided with all the values, repeated or not.
  u <- unique(v)
  if (length(u) < length(v)) return(.ds_dates(u)[match(v, u)])
  out <- rep(NA_character_, length(v))
  ok <- function(y, m, d) {
    s <- sprintf("%04d-%02d-%02d", as.integer(y), as.integer(m), as.integer(d))
    p <- as.Date(s, format = "%Y-%m-%d", optional = TRUE)
    ifelse(is.na(p), NA_character_, s)
  }
  iso <- "^([0-9]{4})[-/]([0-9]{1,2})[-/]([0-9]{1,2})([ T].*)?$"
  i <- grepl(iso, v)
  out[i] <- ok(sub(iso, "\\1", v[i]), sub(iso, "\\2", v[i]), sub(iso, "\\3", v[i]))
  bar <- "^([0-9]{1,2})[-/.]([0-9]{1,2})[-/.]([0-9]{4})([ T].*)?$"
  j <- which(grepl(bar, v))
  if (length(j)) {
    a <- sub(bar, "\\1", v[j])
    b <- sub(bar, "\\2", v[j])
    y <- sub(bar, "\\3", v[j])
    month_first <- any(as.integer(b) > 12) && !any(as.integer(a) > 12)
    out[j] <- if (month_first) ok(y, a, b) else ok(y, b, a)
  }
  out
}

.ds_kind <- function(v, name) {
  x <- as.character(v[!is.na(v)])
  if (!length(x)) return("category")
  n <- length(x)
  u <- length(unique(x))
  whole <- function(p) mean(grepl(paste0("^(?:", p, ")$"), x, perl = TRUE)) >= 0.5
  if (whole(.ds_pat[["email"]])) return("email")
  if (whole(.ds_pat[["account"]])) return("account")
  if (whole(.ds_pat[["national"]])) return("national")
  if (whole(.ds_pat[["phone"]]) && grepl("_(telefono|tfno|movil|phone|telephone|mobile|contacto|contact)_", .ds_plain(name))) {
    return("phone")
  }
  if (mean(!is.na(.ds_dates(utils::head(x, 2000)))) >= 0.8) return("date")
  if (grepl("_(postal|cp|postcode|zip)_", .ds_plain(name))) return("code")
  if (is.numeric(v)) {
    if (all(v[!is.na(v)] %in% 1850:2100)) return("year")
    return("number")
  }
  if (is.logical(v)) return("category")
  if (all(grepl("^[0-9]+$", x))) return("code")
  if (u >= 20 && mean(grepl("^[A-Za-z]{0,3}[-_]?[0-9]{2,}$", x)) > 0.9 && !all(grepl("^[0-9]{4}-[0-9]{2}$", x))) return("identifier")
  words <- lengths(strsplit(x, "[[:space:]]+"))
  if (mean(nchar(x)) > 40 || (u > 20 && u / n > 0.5 && mean(words) >= 4) ||
      grepl("_(observaciones|comentarios?|notas_libres|remarks?|comments?|notes)_", .ds_plain(name))) return("text")
  if (n >= 20 && u / n > 0.9) return("identifier")
  "category"
}

.ds_contact <- c("email", "account", "phone", "national")

# What each column seems to be, and why.
.ds_columns <- function(data, lang) {
  one <- function(j) {
    v <- data[[j]]
    kind <- .ds_kind(v, names(data)[j])
    name <- .ds_plain(names(data)[j])
    hit <- vapply(.ds_by_name, grepl, NA, x = name)
    x <- as.character(v[!is.na(v)])
    inside <- if (is.numeric(v) || kind %in% c("date", .ds_contact)) 0L else
      sum(Reduce(`|`, lapply(.ds_pat, grepl, x = x, perl = TRUE)))
    role <- if (kind %in% .ds_contact || hit[["direct"]]) "direct" else
      if (kind == "text") "text" else if (hit[["quasi"]]) "quasi" else if (hit[["sensitive"]]) "sensitive" else "other"
    why <- if (kind %in% .ds_contact) .ds_w(lang, paste0("r_", kind)) else
      switch(role, direct = .ds_w(lang, "r_name"), text = .ds_w(lang, "r_text"), quasi = .ds_w(lang, "r_quasi"),
             sensitive = .ds_w(lang, "r_sensitive"),
             .ds_w(lang, if (kind == "identifier") "r_unique" else "r_other"))
    if (inside > 0) why <- paste(why, .ds_w(lang, "r_inside", inside))
    data.frame(column = names(data)[j], kind = kind, role = role, distinct = length(unique(x)),
               missing = sum(is.na(v)), reason = why, stringsAsFactors = FALSE)
  }
  do.call(rbind, lapply(seq_along(data), one))
}

.ds_person <- function(data, id) {
  if (is.null(id)) return(as.character(seq_len(nrow(data))))
  p <- as.character(data[[id]])
  # Rows that do not say who they are of count as one person each.
  p[is.na(p)] <- paste0("\u0001", which(is.na(p)))
  p
}

# Counts people, not rows, in each combination of values.
.ds_count <- function(data, person, quasi, sensitive, k) {
  people <- length(unique(person))
  if (!length(quasi)) {
    return(list(people = people, exposed = 0L, groups = NULL, smallest = people, same = 0L, who = character()))
  }
  shown <- lapply(data[quasi], function(v) ifelse(is.na(v), "", as.character(v)))
  # The letter keeps combinations without any value from having an empty name.
  key <- paste0("k", do.call(paste, c(unname(shown), sep = "\u001f")))
  pair <- !duplicated(paste(key, person, sep = "\u001e"))
  size <- table(key[pair])
  first <- match(names(size), key)
  groups <- data.frame(lapply(shown, function(v) v[first]), check.names = FALSE, stringsAsFactors = FALSE)
  groups[["people"]] <- as.integer(size)
  who <- unique(person[size[key] < k])
  # Big enough groups in which everybody has the same private value.
  same <- character()
  big <- names(size)[size >= max(k, 2)]
  for (s in setdiff(sensitive, quasi)) {
    v <- paste0(data[[s]])
    n <- tapply(v, key, function(z) length(unique(z)))
    same <- c(same, person[key %in% intersect(big, names(n)[n == 1])])
  }
  o <- order(groups$people)
  list(people = people, exposed = length(who), groups = `rownames<-`(groups[o, , drop = FALSE], NULL),
       smallest = min(size), same = length(unique(same)), who = who)
}

#' Find what may identify people
#'
#' Looks for columns that identify somebody directly (names, e-mail addresses,
#' document numbers), that identify when combined (year of birth, postcode,
#' degree) or that reveal something private. Then it counts how many *people*
#' share each combination of values: whoever is in a group of fewer than `k`
#' may be recognised by someone who knows those details.
#'
#' The columns are suggested from their names and values, and the list may be
#' incomplete. A result without small groups does not make the data anonymous.
#'
#' @param data A data frame.
#' @param id Name of the column that says who each row is about. Without it,
#'   each row is taken as a different person.
#' @param quasi Names of the columns that may identify when combined; `NULL`
#'   uses the suggested ones, and `character()` none.
#' @param sensitive Names of the columns with private matters; `NULL` uses the
#'   suggested ones.
#' @param k Smallest acceptable group. Five is usual, but it is a decision,
#'   not a rule.
#' @param lang `"en"` or `"es"`.
#' @return A list of class `ds_privacy` with `columns` (what each one seems to
#'   be and why), `people`, `exposed` (people in small groups), `smallest`,
#'   `same` (people in larger groups where everybody shares the private
#'   value), and `groups` (combinations and people in each one).
#' @references Sweeney, L. (2002). k-anonymity: a model for protecting privacy.
#'   International Journal of Uncertainty, Fuzziness and Knowledge-Based
#'   Systems, 10(5), 557-570. \doi{10.1142/S0218488502001648}
#' @export
#' @examples
#' d <- ds_read(ds_example("loans"))
#' p <- ds_privacy(d, id = "carne")
#' p
#' head(p$groups)
ds_privacy <- function(data, id = NULL, quasi = NULL, sensitive = NULL, k = 5, lang = c("en", "es")) {
  lang <- match.arg(lang)
  .ds_need(data, c(id, quasi, sensitive))
  .ds_k(k)
  about <- .ds_columns(data, lang)
  if (is.null(quasi)) quasi <- setdiff(about$column[about$role == "quasi"], id)
  if (is.null(sensitive)) sensitive <- setdiff(about$column[about$role == "sensitive"], c(id, quasi))
  .ds_result(about, .ds_count(data, .ds_person(data, id), quasi, sensitive, k), id, quasi, sensitive, k, lang)
}

.ds_k <- function(k) if (!is.numeric(k) || length(k) != 1 || is.na(k) || k < 1) .ds_stop("`k` must be a number from 1.")

.ds_result <- function(about, n, id, quasi, sensitive, k, lang) {
  structure(list(columns = about, id = id, quasi = quasi, sensitive = sensitive, k = k, people = n$people,
                 exposed = n$exposed, smallest = n$smallest, same = n$same, groups = n$groups, lang = lang),
            class = "ds_privacy")
}

#' @export
print.ds_privacy <- function(x, ...) {
  es <- x$lang == "es"
  t <- x$columns[x$columns$role != "other", ]
  for (i in seq_len(nrow(t))) cat("- ", t$column[i], ": ", t$reason[i], "\n", sep = "")
  if (!length(x$quasi)) {
    cat(.ds_w(x$lang, "d_noq"), "\n")
  } else {
    cat(if (es) "\nPersonas: " else "\nPeople: ", x$people, "\n", if (es) "Combinaci\u00f3n: " else "Combination: ",
        paste(x$quasi, collapse = " + "), "\n", .ds_w(x$lang, "d_groups", x$exposed, as.integer(ceiling(x$k))), "\n", sep = "")
  }
  invisible(x)
}
