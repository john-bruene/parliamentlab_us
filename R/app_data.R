# Application data access.
#
# Loads the precomputed files and holds recently used Congresses in memory.
#
# The cache is bounded, unlike the EU version's. There the cache is a plain
# environment that grows monotonically as users touch more legislatures and is
# only released when the worker restarts. With 17 Congresses across two
# chambers instead of four legislatures, that would matter considerably more
# here, so entries are evicted least-recently-used once the cap is reached.
# See CLAUDE.md, "Known pitfalls".

CACHE_CAPACITY <- 8L

.congress_cache <- new.env(parent = emptyenv())
.cache_order <- character(0)

# Loaded once at startup and kept: small, and touched by every session.
.measures <- NULL
.cluster_trees <- NULL
.cluster_diagnostics <- NULL


#' Directory holding the derived data.
data_dir <- function() {
  getOption("parliamentlab.data_dir", "data")
}


#' Read one derived file, preferring qs when the file exists in that form.
read_derived <- function(stem) {
  qs_path <- file.path(data_dir(), paste0(stem, ".qs"))
  rds_path <- file.path(data_dir(), paste0(stem, ".rds"))
  if (file.exists(qs_path) && requireNamespace("qs", quietly = TRUE)) {
    return(qs::qread(qs_path))
  }
  if (!file.exists(rds_path)) {
    stop(sprintf("missing derived file: %s", stem), call. = FALSE)
  }
  readRDS(rds_path)
}


#' Load the shared lookup tables once.
init_app_data <- function() {
  if (is.null(.measures)) {
    .measures <<- read_derived("measures")
    .cluster_trees <<- read_derived("cluster_trees")
    .cluster_diagnostics <<- read_derived("cluster_diagnostics")
  }
  invisible(TRUE)
}


#' Which Congresses and chambers exist on disk.
available_congresses <- function() {
  files <- list.files(data_dir(), pattern = "^US_[HS][0-9]+[.](rds|qs)$")
  parts <- regmatches(files, regexec("^US_([HS])([0-9]+)[.]", files))
  out <- data.table::rbindlist(lapply(parts, function(p) {
    data.table::data.table(
      chamber = if (p[2] == "H") "House" else "Senate",
      congress = as.integer(p[3])
    )
  }))
  data.table::setorder(out, chamber, congress)
  out[]
}


#' Evict the least recently used entries until the cache is within capacity.
trim_cache <- function() {
  while (length(.cache_order) > CACHE_CAPACITY) {
    oldest <- .cache_order[1]
    if (exists(oldest, envir = .congress_cache, inherits = FALSE)) {
      rm(list = oldest, envir = .congress_cache)
    }
    .cache_order <<- .cache_order[-1]
  }
  invisible(NULL)
}


#' Load one Congress, through the bounded cache.
#'
#' @param congress Congress number.
#' @param chamber "House" or "Senate".
get_congress <- function(congress, chamber) {
  key <- sprintf("%s%d", substr(chamber, 1, 1), congress)

  # Refresh recency whether or not this is a hit.
  .cache_order <<- c(setdiff(.cache_order, key), key)

  if (exists(key, envir = .congress_cache, inherits = FALSE)) {
    trim_cache()
    return(get(key, envir = .congress_cache))
  }

  obj <- read_derived(sprintf("US_%s", key))
  assign(key, obj, envir = .congress_cache)
  trim_cache()
  obj
}


#' Measures for one chamber and score variant, across Congresses.
get_measures <- function(chamber_name, score_name, threshold = NULL) {
  init_app_data()
  out <- .measures[chamber == chamber_name & score == score_name]
  if (!is.null(threshold)) {
    snapped <- nearest_threshold(threshold, out$min_minority_share)
    out <- out[min_minority_share == snapped]
  }
  out
}


#' Snap a requested threshold to the nearest precomputed one.
nearest_threshold <- function(requested, available) {
  available <- sort(unique(available))
  available[which.min(abs(available - requested))]
}


#' Key identifying one stored cluster tree.
tree_key <- function(chamber, congress, threshold, route, party = NA_character_) {
  sprintf("%s%d_%.2f_%s%s",
          substr(chamber, 1, 1), congress, threshold, route,
          if (is.na(party)) "" else paste0("_", party))
}


#' Retrieve a stored tree, snapping the threshold to the nearest computed one.
#'
#' @return List with icpsr, tree, recommended_k, or NULL when absent.
get_tree <- function(chamber, congress, threshold, route, party = NA_character_) {
  init_app_data()
  thresholds <- unique(.measures$min_minority_share)
  snapped <- nearest_threshold(threshold, thresholds)
  .cluster_trees[[tree_key(chamber, congress, snapped, route, party)]]
}


#' Cluster assignments at a chosen number of groups.
#'
#' Cutting a stored tree is instantaneous, which is why trees are stored rather
#' than fixed labels: any k the user asks for costs nothing at runtime.
#'
#' @return data.table of icpsr, cluster and party, or an empty table.
get_clusters <- function(chamber, congress, threshold, route, k) {
  parties <- if (route == "within_party") {
    c("Democrat", "Republican")
  } else {
    NA_character_
  }

  rows <- lapply(parties, function(p) {
    entry <- get_tree(chamber, congress, threshold, route, p)
    if (is.null(entry)) return(NULL)
    k_use <- max(2L, min(as.integer(k), length(entry$icpsr) - 1L))
    data.table::data.table(
      icpsr = entry$icpsr,
      cluster = as.integer(stats::cutree(entry$tree, k = k_use)),
      cluster_party = if (is.na(p)) NA_character_ else p
    )
  })

  out <- data.table::rbindlist(Filter(Negate(is.null), rows), fill = TRUE)
  if (nrow(out) == 0L) return(out)

  # Cluster numbers restart per party in the within-party route; make them
  # unique so colours and legends do not collide across the two panels.
  if (route == "within_party") {
    out[, cluster_label := paste(substr(cluster_party, 1, 1), cluster, sep = "-")]
  } else {
    out[, cluster_label := as.character(cluster)]
  }
  out[]
}


#' Diagnostics for one tree, across k.
get_diagnostics <- function(chamber, congress, threshold, route,
                            party = NA_character_) {
  init_app_data()
  thresholds <- unique(.measures$min_minority_share)
  snapped <- nearest_threshold(threshold, thresholds)
  wanted <- tree_key(chamber, congress, snapped, route, party)
  .cluster_diagnostics[key == wanted]
}


#' Members of one Congress joined to their cluster assignment.
member_table <- function(congress, chamber, threshold, route, k) {
  obj <- get_congress(congress, chamber)
  clusters <- get_clusters(chamber, congress, threshold, route, k)

  members <- data.table::copy(obj$members)
  members <- merge(members, obj$participation, by = "icpsr", all.x = TRUE)
  if (nrow(clusters) > 0L) {
    members <- merge(members, clusters, by = "icpsr", all.x = TRUE)
  } else {
    members[, `:=`(cluster = NA_integer_, cluster_label = NA_character_)]
  }
  members[]
}
