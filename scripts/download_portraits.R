#!/usr/bin/env Rscript
#
# Download member portraits from unitedstates/images into www/portraits/.
#
# Portraits are fetched, not committed, for the same reason the roll-call data
# is: the source is alive and public domain, so the repository stores the script
# rather than 80 MB of JPEGs. The EU version ships its photos because its source
# went offline; that does not apply here.
#
# Members without a portrait are normal, especially in earlier Congresses. The
# application falls back to a placeholder, as the EU version does.
#
# Usage:
#   Rscript scripts/download_portraits.R

suppressPackageStartupMessages({
  library(data.table)
})

find_root <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- grep("^--file=", args, value = TRUE)
  if (length(file_arg) > 0L) {
    script <- normalizePath(sub("^--file=", "", file_arg[1]), mustWork = FALSE)
    candidate <- dirname(dirname(script))
    if (dir.exists(file.path(candidate, "data"))) return(candidate)
  }
  getwd()
}

ROOT <- find_root()

PORTRAIT_BASE <-
  "https://raw.githubusercontent.com/unitedstates/images/gh-pages/congress/225x275"

OUT_DIR <- file.path(ROOT, "www", "portraits")

# Recorded so the application does not retry a member known to have no portrait
# on every page load.
MISSING_INDEX <- file.path(OUT_DIR, "_missing.txt")


#' Every distinct bioguide id across the derived data.
all_bioguide_ids <- function() {
  files <- list.files(file.path(ROOT, "data"), pattern = "^US_[HS][0-9]+[.](rds|qs)$",
                      full.names = TRUE)
  ids <- unlist(lapply(files, function(f) {
    obj <- if (grepl("[.]qs$", f)) qs::qread(f) else readRDS(f)
    obj$members$bioguide_id
  }))
  ids <- unique(ids[!is.na(ids) & nzchar(ids)])
  sort(ids)
}


main <- function() {
  dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)
  ids <- all_bioguide_ids()
  message(sprintf("[%s] %d distinct members",
                  format(Sys.time(), "%H:%M:%S"), length(ids)))

  known_missing <- if (file.exists(MISSING_INDEX)) {
    readLines(MISSING_INDEX, warn = FALSE)
  } else character(0)

  have <- sub("[.]jpg$", "", list.files(OUT_DIR, pattern = "[.]jpg$"))
  todo <- setdiff(ids, c(have, known_missing))
  message(sprintf("already on disk: %d, known missing: %d, to fetch: %d",
                  length(have), length(known_missing), length(todo)))

  missing <- character(0)
  fetched <- 0L

  for (i in seq_along(todo)) {
    id <- todo[i]
    dest <- file.path(OUT_DIR, paste0(id, ".jpg"))
    tmp <- paste0(dest, ".part")
    url <- sprintf("%s/%s.jpg", PORTRAIT_BASE, id)

    ok <- tryCatch(
      suppressWarnings(
        utils::download.file(url, destfile = tmp, mode = "wb", quiet = TRUE)
      ) == 0L,
      error = function(e) FALSE
    )

    if (ok && file.exists(tmp) && file.size(tmp) > 1000L) {
      file.rename(tmp, dest)
      fetched <- fetched + 1L
    } else {
      unlink(tmp)
      missing <- c(missing, id)
    }

    if (i %% 100L == 0L) {
      message(sprintf("[%s] %d/%d fetched, %d missing",
                      format(Sys.time(), "%H:%M:%S"), i, length(todo),
                      length(missing)))
    }
  }

  writeLines(sort(unique(c(known_missing, missing))), MISSING_INDEX)

  message(sprintf("[%s] done: %d fetched, %d without a portrait",
                  format(Sys.time(), "%H:%M:%S"), fetched, length(missing)))
  message(sprintf("www/portraits is %.0f MB",
                  sum(file.size(list.files(OUT_DIR, full.names = TRUE))) / 1e6))
}

if (!interactive()) main()
