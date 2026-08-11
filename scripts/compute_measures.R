#!/usr/bin/env Rscript
#
# Precompute the per-Congress measures across a grid of roll-call inclusion
# thresholds and both NOMINATE variants.
#
# Precomputed rather than computed on demand for the same reason the EU version
# precomputes its projections: the application must stay responsive while a
# user drags the inclusion threshold, and a Shiny worker is single-threaded, so
# recomputing per slider tick would block every other session on that worker.
# The grid is small enough that the result is a lookup table.
#
# Usage:
#   Rscript scripts/compute_measures.R

suppressPackageStartupMessages({
  library(data.table)
})

find_root <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- grep("^--file=", args, value = TRUE)
  if (length(file_arg) > 0L) {
    script <- normalizePath(sub("^--file=", "", file_arg[1]), mustWork = FALSE)
    candidate <- dirname(dirname(script))
    if (dir.exists(file.path(candidate, "R"))) return(candidate)
  }
  getwd()
}

ROOT <- find_root()
source(file.path(ROOT, "R", "voteview_source.R"))
source(file.path(ROOT, "R", "measures.R"))

# Inclusion thresholds exposed to the user. 0 keeps every recorded vote; 0.20
# keeps only votes where at least a fifth of those voting were on the losing
# side. Beyond that the record thins out too far to be informative.
THRESHOLD_GRID <- seq(0, 0.20, by = 0.01)

# Both variants are carried, since the difference between them separates
# membership turnover from sitting members changing.
SCORES <- c("nokken_poole_dim1", "nominate_dim1")


load_all <- function(data_dir) {
  files <- list.files(data_dir, pattern = "^US_[HS][0-9]+[.](rds|qs)$",
                      full.names = TRUE)
  if (length(files) == 0L) stop("no derived files in ", data_dir, call. = FALSE)
  lapply(files, function(f) if (grepl("[.]qs$", f)) qs::qread(f) else readRDS(f))
}


main <- function() {
  data_dir <- file.path(ROOT, "data")
  objs <- load_all(data_dir)
  vv_log("loaded %d derived files", length(objs))

  grid <- CJ(threshold = THRESHOLD_GRID, score = SCORES, sorted = FALSE)
  vv_log("computing %d measure rows", nrow(grid) * length(objs))

  rows <- vector("list", nrow(grid) * length(objs))
  i <- 0L
  for (obj in objs) {
    for (g in seq_len(nrow(grid))) {
      i <- i + 1L
      rows[[i]] <- congress_measures(
        obj,
        min_minority_share = grid$threshold[g],
        score = grid$score[g]
      )
    }
  }

  measures <- rbindlist(rows)
  setorder(measures, chamber, congress, score, min_minority_share)

  out <- file.path(data_dir, "measures.rds")
  saveRDS(measures, out, compress = "xz")
  vv_log("wrote %s (%d rows, %.2f MB)", basename(out), nrow(measures),
         file.size(out) / 1e6)

  cat("\n=== how much of the record survives each threshold (House) ===\n")
  print(measures[chamber == "House" & score == SCORES[1] &
                   min_minority_share %in% c(0, 0.03, 0.05, 0.10, 0.20),
                 .(median_kept = round(median(rollcalls_included /
                                                rollcalls_total), 3)),
                 by = min_minority_share])

  invisible(measures)
}

if (!interactive()) main()
