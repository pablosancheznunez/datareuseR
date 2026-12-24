library(datareuseR); dir.create("out", FALSE); k <- as.integer(commandArgs(TRUE)[1])
f <- list.files("files", full.names=TRUE); f <- f[seq_along(f) %% 5 == k]
for (p in f) { d <- tryCatch(suppressWarnings(dr_read(p)), error=function(e) NULL); if (is.null(d) || !nrow(d)) next
 o <- file.path("out", basename(p)); l <- attr(d,"dr_log"); if (!is.null(l)) write.csv(l, paste0(o,".log"), row.names=FALSE, fileEncoding="UTF-8")
 ty <- vapply(d, function(v) class(v)[1], ""); d[] <- lapply(d, function(v) if (is.numeric(v)) ifelse(is.na(v), NA, sprintf("%.15g", v)) else enc2utf8(as.character(v)))
 con <- file(paste0(o,".tsv"),"wb"); writeLines(enc2utf8(as.character(jsonlite::toJSON(list(types=unname(ty),names=names(d),cols=unname(as.list(d))),na="null"))), con, useBytes=TRUE); close(con) }
