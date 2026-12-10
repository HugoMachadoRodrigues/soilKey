# Fill the WRB 2022 columns of inst/extdata/sk_mksp/mksp2014_wrb.csv
# (soilKey 0.9.508).
#
# Each WRB 2015 name that Saksa & Fulajtar (2017) propose for a class of
# MKSP 2014 (one row per alternative) is read with translate_wrb_label(...,
# from = "2015") and the edition correspondence tables of soilKey 0.9.501
# (branch feat/wrb-correspondence-0501, commit 41b21647d,
# inst/extdata/wrb_correspondence/). The result is stored, so the label reader
# does not depend on that code at run time.
#
# Usage, from the package root (CORR = a folder holding R/wrb-correspondence.R
# and inst/extdata/wrb_correspondence/ of that commit, e.g. extracted with
# git show):
#   Rscript data-raw/sk_mksp_wrb2022.R CORR LIB
args <- commandArgs(trailingOnly = TRUE)
corr <- normalizePath(args[1])
lib <- if (length(args) > 1) args[2] else .libPaths()[1]
library(soilKey, lib.loc = lib)
ns <- asNamespace("soilKey")
ns <- new.env(parent = asNamespace("soilKey"))
sys.source(file.path(corr, "R", "wrb-correspondence.R"), envir = ns)
pkg <- getwd()
f <- file.path(pkg, "inst", "extdata", "sk_mksp", "mksp2014_wrb.csv")
x <- utils::read.csv(f, stringsAsFactors = FALSE, colClasses = "character",
                     encoding = "UTF-8", na.strings = character(0))
setwd(corr)   # .wrbc_tables() falls back to inst/extdata/wrb_correspondence
on.exit(setwd(pkg))
todo <- nzchar(x$wrb2015)
tr <- ns$translate_wrb_label(x$wrb2015[todo], from = "2015")
x$wrb2022_name[todo] <- ifelse(is.na(tr$name_default), "", tr$name_default)
x$wrb2022_rsg[todo] <- ifelse(is.na(tr$rsg_default), "", tr$rsg_default)
x$wrb2022_rsg_candidates[todo] <- ifelse(is.na(tr$rsg_candidates), "", tr$rsg_candidates)
x$wrb2022_ambiguous[todo] <- toupper(as.character(tr$ambiguous))
x$wrb2022_inferred[todo] <- toupper(as.character(tr$inferred | tr$inferred_from_isis))
x$wrb2022_unresolved[todo] <- toupper(as.character(tr$unresolved))
x$wrb2022_notes[todo] <- ifelse(is.na(tr$notes), "", tr$notes)
for (k in grep("^wrb2022_", names(x), value = TRUE)) x[[k]][!todo] <- ""
setwd(pkg)
con <- file(f, open = "w", encoding = "UTF-8")
utils::write.csv(x, con, row.names = FALSE, na = "")
close(con)
cat(sum(todo), "names translated;", sum(tr$ambiguous), "ambiguous;",
    sum(tr$unresolved), "unresolved\n")
