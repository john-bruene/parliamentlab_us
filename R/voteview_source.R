# Voteview source layer.
#
# Fetches the per-Congress bulk CSVs published by Voteview (UCLA) and returns
# them as data.tables. Downloads are cached on disk so a rebuild does not hit
# the network again; the cache is disposable and gitignored.
#
# Access is by direct CSV rather than the Rvoteview package: the bulk files are
# published per Congress at stable URLs, which avoids an API dependency and a
# GitHub-only package install for what is a straightforward bulk pull.
# See CLAUDE.md, "Data sources".

VOTEVIEW_BASE <- "https://voteview.com/static/data/out"

# Files keyed by chamber (votes) versus files covering both chambers (the rest).
VOTEVIEW_KINDS <- c("members", "rollcalls", "votes", "parties")

CHAMBER_PREFIX <- c(House = "H", Senate = "S")


#' Log a build message.
#'
#' Kept as a helper so verbosity is controlled in one place. The build scripts
#' are run non-interactively, so messages go to stderr via message().
vv_log <- function(fmt, ...) {
  message(sprintf("[%s] %s", format(Sys.time(), "%H:%M:%S"), sprintf(fmt, ...)))
}


#' Build the Voteview URL for one file.
#'
#' @param kind One of VOTEVIEW_KINDS.
#' @param congress Congress number, e.g. 119.
#' @param chamber "House" or "Senate". Required for kind = "votes", ignored
#'   otherwise since members/rollcalls/parties files cover both chambers.
#' @return Character URL.
vv_url <- function(kind, congress, chamber = NULL) {
  kind <- match.arg(kind, VOTEVIEW_KINDS)
  stopifnot(is.numeric(congress), length(congress) == 1L)

  if (kind == "votes") {
    if (is.null(chamber)) {
      stop("chamber is required for kind = 'votes'", call. = FALSE)
    }
    prefix <- CHAMBER_PREFIX[[chamber]]
    if (is.null(prefix)) {
      stop(sprintf("unknown chamber: %s", chamber), call. = FALSE)
    }
    stem <- sprintf("%s%d_votes.csv", prefix, congress)
  } else {
    stem <- sprintf("HS%d_%s.csv", congress, kind)
  }

  file.path(VOTEVIEW_BASE, kind, stem)
}


#' Local cache path for one Voteview file.
vv_cache_path <- function(kind, congress, chamber = NULL, cache_dir = ".data_cache") {
  file.path(cache_dir, basename(vv_url(kind, congress, chamber)))
}


#' Download one Voteview file into the cache if not already present.
#'
#' @param refresh If TRUE, re-download even when a cached copy exists.
#' @return Path to the cached file.
vv_download <- function(kind, congress, chamber = NULL,
                        cache_dir = ".data_cache", refresh = FALSE) {
  path <- vv_cache_path(kind, congress, chamber, cache_dir)
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)

  if (file.exists(path) && !refresh && file.size(path) > 0L) {
    return(path)
  }

  url <- vv_url(kind, congress, chamber)
  vv_log("downloading %s", basename(url))

  # Download to a temporary file first so an interrupted transfer never leaves
  # a truncated file in the cache that a later run would treat as complete.
  tmp <- paste0(path, ".part")
  result <- tryCatch(
    utils::download.file(url, destfile = tmp, mode = "wb", quiet = TRUE),
    error = function(e) {
      unlink(tmp)
      stop(sprintf("failed to download %s: %s", url, conditionMessage(e)),
           call. = FALSE)
    }
  )

  if (result != 0L || !file.exists(tmp) || file.size(tmp) == 0L) {
    unlink(tmp)
    stop(sprintf("empty or failed download: %s", url), call. = FALSE)
  }

  file.rename(tmp, path)
  path
}


#' Read one Voteview file, downloading it first if needed.
#'
#' @return data.table with the file's columns as published.
vv_read <- function(kind, congress, chamber = NULL,
                    cache_dir = ".data_cache", refresh = FALSE) {
  path <- vv_download(kind, congress, chamber, cache_dir, refresh)
  data.table::fread(path, showProgress = FALSE)
}


#' Read the member table for one Congress and chamber.
#'
#' The published members file covers both chambers and additionally carries a
#' "President" row, which is not a voting member of either chamber and is
#' dropped here.
#'
#' @return data.table of members for the requested chamber.
vv_members <- function(congress, chamber_name,
                       cache_dir = ".data_cache", refresh = FALSE) {
  members <- vv_read("members", congress, cache_dir = cache_dir, refresh = refresh)
  members[chamber == chamber_name]
}


#' Read the roll-call table for one Congress and chamber.
vv_rollcalls <- function(congress, chamber_name,
                         cache_dir = ".data_cache", refresh = FALSE) {
  rollcalls <- vv_read("rollcalls", congress, cache_dir = cache_dir, refresh = refresh)
  rollcalls[chamber == chamber_name]
}


#' Read the individual vote records for one Congress and chamber.
vv_votes <- function(congress, chamber,
                     cache_dir = ".data_cache", refresh = FALSE) {
  vv_read("votes", congress, chamber = chamber, cache_dir = cache_dir, refresh = refresh)
}


#' Read the party lookup for one Congress and chamber.
vv_parties <- function(congress, chamber_name,
                       cache_dir = ".data_cache", refresh = FALSE) {
  parties <- vv_read("parties", congress, cache_dir = cache_dir, refresh = refresh)
  parties[chamber == chamber_name]
}
