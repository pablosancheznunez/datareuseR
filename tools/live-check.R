# Weekly test against the real portal: it warns when data.europa.eu, or the
# reference tables, change. It is not part of the package.
library(datareuseR)
failed <- character()
check <- function(what, expr) {
  why <- tryCatch(if (isTRUE(withCallingHandlers(expr, message = function(m) { cat("  ", conditionMessage(m)); invokeRestart("muffleMessage") },
    warning = function(w) { cat("  ", conditionMessage(w), "\n"); invokeRestart("muffleWarning") }))) "" else "unexpected result",
    error = function(e) conditionMessage(e))
  cat(if (nzchar(why)) "FAIL" else "ok  ", what, why, "\n")
  if (nzchar(why)) failed <<- c(failed, what)
}
all <- dr_search("bibliotecas", max = 5)
check("search", nrow(all$datasets) == 5 && all$count > 5 && nrow(all$distributions) > 0)
check("titles, publishers and dates", !anyNA(all$datasets$title) && mean(!is.na(all$datasets$publisher)) > 0.5 && mean(!is.na(all$datasets$modified)) > 0.5)
narrow <- function(what, ...) check(paste("filter:", what), {
  r <- dr_search("bibliotecas", max = 5, ...)
  r$count > 0 && r$count < all$count
})
narrow("country", country = "es")
narrow("format", format = "CSV")
narrow("licence", licence = "CC-BY-4.0")
narrow("dates", from = "2024-01-01")
narrow("category", category = "EDUC")
check("filter: high value", dr_search("", high_value = TRUE, max = 2)$count > 0)
one <- all$datasets$id[1]
check("one dataset", identical(dr_dataset(one)$datasets$id, one))
r <- dr_search("", format = "CSV", country = "es", max = 60)
known <- mean(!is.na(r$distributions$licence_id))
cat("licences recognised:", round(100 * known), "%\n")
check("licences recognised", known > 0.4)
ok <- 0
for (id in utils::head(unique(r$distributions$dataset_id), 15)) {
  x <- tryCatch(suppressWarnings(dr_reuse(id, tempfile())), error = function(e) { cat("  ", id, conditionMessage(e), "\n"); NULL })
  ok <- ok + !is.null(x)
  if (ok == 3) break
}
check("reuse of three real datasets", ok == 3)
options(datareuseR.tables = tempfile())
check("update of the tables", { dr_update_tables(); nrow(dr_licences()) > 20 && all(file.exists(file.path(getOption("datareuseR.tables"), "licences.csv"))) })
if (length(failed)) stop("The portal or the tables have changed: ", paste(failed, collapse = "; "))
