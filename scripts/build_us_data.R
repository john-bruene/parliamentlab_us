#!/usr/bin/env Rscript
#
# Build the derived roll-call data for ParliamentLab US.
#
# Pulls per-Congress files from Voteview and writes one derived file per
# Congress per chamber into data/. Raw downloads are cached in .data_cache/ and
# are not committed; only the derived files are.
#
# The pull range is deliberately wider than the range the application displays.
# Rebuilding the data layer is the expensive step and the display range is a
# parameter, so the earlier Congresses are pulled once and kept on disk.
# See CLAUDE.md, "Scope".
#
# Usage:
#   Rscript scripts/build_us_data.R                      # full pull, both chambers
#   Rscript scripts/build_us_data.R --congress 119       # one Congress
#   Rscript scripts/build_us_data.R --congress 110:119 --chamber House
#   Rscript scripts/build_us_data.R --refresh            # ignore the cache

suppressPackageStartupMessages({
  library(data.table)
})

#' Locate the repository root.
#'
#' Resolved from the script's own path when run with Rscript, so the script
#' works from any working directory; falls back to the working directory when
#' sourced interactively.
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
source(file.path(ROOT, "R", "vote_matrix.R"))

# Pull range, deliberately wider than the 107th-119th display range.
DEFAULT_CONGRESS <- 103:119
DEFAULT_CHAMBERS <- c("House", "Senate")

CHAMBER_TAG <- c(House = "H", Senate = "S")


#' Parse a --congress value of the form "119" or "103:119".
parse_congress <- function(value) {
  if (grepl(":", value, fixed = TRUE)) {
    parts <- as.integer(strsplit(value, ":", fixed = TRUE)[[1]])
    if (length(parts) != 2L || anyNA(parts)) {
      stop("--congress range must look like 103:119", call. = FALSE)
    }
    return(seq(parts[1], parts[2]))
  }
  single <- as.integer(value)
  if (is.na(single)) {
    stop("--congress must be a number or a range like 103:119", call. = FALSE)
  }
  single
}


#' Parse command line arguments into a settings list.
parse_args <- function(args) {
  settings <- list(
    congress = DEFAULT_CONGRESS,
    chambers = DEFAULT_CHAMBERS,
    refresh = FALSE,
    out_dir = file.path(ROOT, "data"),
    cache_dir = file.path(ROOT, ".data_cache")
  )

  i <- 1L
  while (i <= length(args)) {
    arg <- args[i]
    if (arg == "--congress") {
      settings$congress <- parse_congress(args[i + 1L]); i <- i + 2L
    } else if (arg == "--chamber") {
      chamber <- args[i + 1L]
      if (!chamber %in% DEFAULT_CHAMBERS) {
        stop("--chamber must be House or Senate", call. = FALSE)
      }
      settings$chambers <- chamber; i <- i + 2L
    } else if (arg == "--out") {
      settings$out_dir <- args[i + 1L]; i <- i + 2L
    } else if (arg == "--refresh") {
      settings$refresh <- TRUE; i <- i + 1L
    } else {
      stop(sprintf("unknown argument: %s", arg), call. = FALSE)
    }
  }

  settings
}


#' Write one derived object, preferring qs when available.
#'
#' @return Path written.
write_congress <- function(obj, out_dir) {
  tag <- CHAMBER_TAG[[obj$chamber]]
  stem <- sprintf("US_%s%d", tag, obj$congress)
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

  if (requireNamespace("qs", quietly = TRUE)) {
    path <- file.path(out_dir, paste0(stem, ".qs"))
    qs::qsave(obj, path)
  } else {
    path <- file.path(out_dir, paste0(stem, ".rds"))
    saveRDS(obj, path, compress = "xz")
  }
  path
}


main <- function(args = commandArgs(trailingOnly = TRUE)) {
  settings <- parse_args(args)

  vv_log("congresses: %s", paste(range(settings$congress), collapse = "-"))
  vv_log("chambers:   %s", paste(settings$chambers, collapse = ", "))

  built <- list()
  failed <- character(0)

  for (congress in settings$congress) {
    for (chamber in settings$chambers) {
      result <- tryCatch({
        obj <- build_congress(
          congress, chamber,
          cache_dir = settings$cache_dir,
          refresh = settings$refresh
        )
        path <- write_congress(obj, settings$out_dir)
        vv_log("  wrote %s (%.1f MB)", basename(path), file.size(path) / 1e6)
        data.table::data.table(
          congress = congress, chamber = chamber,
          members = nrow(obj$votes), rollcalls = ncol(obj$votes),
          file = basename(path)
        )
      }, error = function(e) {
        vv_log("  FAILED %s %d: %s", chamber, congress, conditionMessage(e))
        failed <<- c(failed, sprintf("%s %d", chamber, congress))
        NULL
      })
      if (!is.null(result)) built[[length(built) + 1L]] <- result
    }
  }

  summary <- data.table::rbindlist(built)
  vv_log("built %d file(s)", nrow(summary))
  print(summary)

  if (length(failed) > 0L) {
    vv_log("failed: %s", paste(failed, collapse = "; "))
    quit(status = 1L)
  }

  invisible(summary)
}

if (!interactive()) main()
