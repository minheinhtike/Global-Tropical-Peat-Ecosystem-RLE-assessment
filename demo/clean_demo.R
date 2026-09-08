#!/usr/bin/env Rscript

source(file.path("R", "utils.R"))
root <- project_root()
target <- normalizePath(file.path(root, "demo", "outputs"), winslash = "/", mustWork = TRUE)
expected <- paste0(normalizePath(root, winslash = "/"), "/demo/outputs")
if (!identical(target, expected)) stop("Refusing to clean unexpected directory: ", target)
items <- list.files(target, full.names = TRUE, all.files = TRUE, no.. = TRUE)
items <- items[basename(items) != "README.md"]
if (length(items)) unlink(items, recursive = TRUE, force = FALSE)
message("Removed generated demonstration outputs; retained demo/outputs/README.md.")
