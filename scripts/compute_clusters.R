#!/usr/bin/env Rscript
#
# Precompute clustering structure for every Congress at every roll-call
# inclusion threshold.
#
# Stores merge trees rather than fixed labels, so the number of groups stays a
# user control at runtime, as it is in the EU version. Cutting a stored tree is
# instantaneous, so the app can offer any k without recomputation.
#
# The full grid is used here, not a coarse one: clustering on vote agreement
# costs a fraction of a second per Congress, so there is no reason to make the
# user snap between a handful of positions.
#
# Writes two files:
#   data/cluster_trees.rds        trees, member ids, recommended k
#   data/cluster_diagnostics.rds  silhouette and elbow curves, for the app's
#                                 optional diagnostic panels
#
# Usage:
#   Rscript scripts/compute_clusters.R
#   Rscript scripts/compute_clusters.R --congress 119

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
source(file.path(ROOT, "R", "clustering.R"))

# Same grid as the measures, so the slider behaves identically everywhere.
CLUSTER_THRESHOLDS <- seq(0, 0.20, by = 0.01)


load_all <- function(data_dir, congress = NULL) {
  files <- list.files(data_dir, pattern = "^US_[HS][0-9]+[.](rds|qs)$",
                      full.names = TRUE)
  if (!is.null(congress)) {
    files <- files[grepl(sprintf("US_[HS]%d[.]", congress), files)]
  }
  if (length(files) == 0L) stop("no derived files matched", call. = FALSE)
  lapply(files, function(f) if (grepl("[.]qs$", f)) qs::qread(f) else readRDS(f))
}


#' Key identifying one stored tree.
entry_key <- function(e) {
  sprintf("%s%d_%.2f_%s%s",
          substr(e$chamber, 1, 1), e$congress, e$min_minority_share, e$route,
          if (is.na(e$party)) "" else paste0("_", e$party))
}


main <- function(args = commandArgs(trailingOnly = TRUE)) {
  congress <- NULL
  if (length(args) >= 2L && args[1] == "--congress") {
    congress <- as.integer(args[2])
  }

  data_dir <- file.path(ROOT, "data")
  objs <- load_all(data_dir, congress)
  vv_log("loaded %d derived files", length(objs))
  vv_log("thresholds: %d positions from %.2f to %.2f",
         length(CLUSTER_THRESHOLDS), min(CLUSTER_THRESHOLDS),
         max(CLUSTER_THRESHOLDS))

  trees <- list()
  diagnostics <- list()
  started <- Sys.time()

  for (obj in objs) {
    for (threshold in CLUSTER_THRESHOLDS) {
      entries <- tryCatch(
        cluster_congress(obj, threshold),
        error = function(e) {
          vv_log("  FAILED %s %d at %.2f: %s", obj$chamber, obj$congress,
                 threshold, conditionMessage(e))
          list()
        }
      )

      for (e in entries) {
        key <- entry_key(e)
        trees[[key]] <- list(
          icpsr = e$icpsr,
          tree = e$tree,
          recommended_k = e$recommended_k,
          congress = e$congress,
          chamber = e$chamber,
          route = e$route,
          party = e$party,
          min_minority_share = e$min_minority_share,
          rollcalls_included = e$rollcalls_included
        )
        if (nrow(e$diagnostics) > 0L) {
          d <- copy(e$diagnostics)
          d[, `:=`(key = key, congress = e$congress, chamber = e$chamber,
                   route = e$route, party = e$party,
                   min_minority_share = e$min_minority_share)]
          diagnostics[[length(diagnostics) + 1L]] <- d
        }
      }
    }
    vv_log("%s %d done (%.0fs elapsed)", obj$chamber, obj$congress,
           as.numeric(difftime(Sys.time(), started, units = "secs")))
  }

  diagnostics <- rbindlist(diagnostics, fill = TRUE)

  tree_path <- file.path(data_dir, "cluster_trees.rds")
  diag_path <- file.path(data_dir, "cluster_diagnostics.rds")
  saveRDS(trees, tree_path, compress = "xz")
  saveRDS(diagnostics, diag_path, compress = "xz")

  vv_log("wrote %s (%d trees, %.1f MB)", basename(tree_path), length(trees),
         file.size(tree_path) / 1e6)
  vv_log("wrote %s (%d rows, %.1f MB)", basename(diag_path), nrow(diagnostics),
         file.size(diag_path) / 1e6)

  cat("\n=== recommended k by elbow, across Congresses ===\n")
  rec <- rbindlist(lapply(trees, function(t) data.table(
    chamber = t$chamber, route = t$route, party = t$party,
    threshold = t$min_minority_share, k = t$recommended_k)))
  print(rec[threshold %in% c(0, 0.05, 0.10),
            .(median_k = median(k, na.rm = TRUE),
              min_k = min(k, na.rm = TRUE), max_k = max(k, na.rm = TRUE)),
            by = .(chamber, route, party, threshold)][order(chamber, route, party, threshold)])

  invisible(trees)
}

if (!interactive()) main()
