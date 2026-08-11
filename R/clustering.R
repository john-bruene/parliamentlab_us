# Clustering layer.
#
# Follows the EU version's pattern: the number of groups is a user control, not
# something the code decides. Diagnostics (silhouette, elbow) are computed and
# shipped so the interface can show them on demand, and a recommended default
# is stored per Congress so the app opens on something sensible.
#
# What is precomputed is the merge structure, not a fixed set of labels. Cutting
# a stored tree to k groups is instantaneous, so any k the user asks for is free
# at runtime and nothing constrains them to a range chosen here.
#
# Two routes, both offered rather than one chosen:
#
#   Route A, "within party": split by party, cluster each on how often members
#   vote together. Answers what types exist inside a party. Cannot see a group
#   spanning both parties.
#
#   Route B, "residualised": drop the dominant component of the vote matrix,
#   which in the US is the party axis, then cluster everyone together. Allows
#   cross-party groups to appear.
#
# Clusters live inside one Congress and are never matched across Congresses.

# Range over which diagnostics are computed. The user is not limited to it at
# runtime; it only bounds what the silhouette and elbow curves cover.
K_DIAGNOSTIC_RANGE <- 2:12

# Components retained after dropping the first, for route B.
RESIDUAL_COMPONENTS <- 2:10

# A member voting on fewer than this share of included roll calls is too sparse
# to place, and is left out of the clustering.
MIN_PARTICIPATION <- 0.25

# Pairs sharing fewer than this many roll calls have an unreliable agreement.
MIN_SHARED_VOTES <- 20L


#' Pairwise voting agreement between members.
#'
#' The share of roll calls two members both voted on where they voted alike.
#' Missing votes are excluded pairwise rather than imputed, since an absence
#' carries no position.
agreement_matrix <- function(mat) {
  yea <- matrix(as.numeric(!is.na(mat) & mat == 1), nrow = nrow(mat))
  nay <- matrix(as.numeric(!is.na(mat) & mat == 0), nrow = nrow(mat))
  cast <- yea + nay

  both_agree <- tcrossprod(yea) + tcrossprod(nay)
  both_cast <- tcrossprod(cast)

  agree <- both_agree / both_cast
  agree[both_cast == 0] <- NA_real_
  dimnames(agree) <- list(rownames(mat), rownames(mat))

  list(agreement = agree, shared = both_cast)
}


#' Convert an agreement matrix to a distance object.
agreement_distance <- function(agree, shared) {
  d <- 1 - agree
  unreliable <- is.na(d) | shared < MIN_SHARED_VOTES
  if (any(unreliable)) {
    d[unreliable] <- stats::median(d[!unreliable], na.rm = TRUE)
  }
  diag(d) <- 0
  stats::as.dist(d)
}


#' Average silhouette width for one clustering.
#'
#' Implemented directly rather than taking a dependency, since only the mean is
#' needed. Note that this statistic is biased toward small k on data of this
#' shape, which is why it is reported rather than used to choose k.
average_silhouette <- function(d, labels) {
  m <- as.matrix(d)
  clusters <- unique(labels)
  if (length(clusters) < 2L) return(NA_real_)

  widths <- vapply(seq_along(labels), function(i) {
    own <- labels == labels[i]
    own[i] <- FALSE
    if (!any(own)) return(0)
    a <- mean(m[i, own])
    b <- min(vapply(setdiff(clusters, labels[i]), function(cl) {
      mean(m[i, labels == cl])
    }, numeric(1)))
    (b - a) / max(a, b)
  }, numeric(1))

  mean(widths)
}


#' Total within-cluster dispersion, the quantity the elbow method reads.
within_dispersion <- function(d, labels) {
  m <- as.matrix(d)
  sum(vapply(unique(labels), function(cl) {
    idx <- which(labels == cl)
    if (length(idx) < 2L) return(0)
    sum(m[idx, idx]) / (2 * length(idx))
  }, numeric(1)))
}


#' Diagnostics across a range of k for one tree.
#'
#' @return data.table of k, silhouette, dispersion and smallest cluster size.
cluster_diagnostics <- function(d, tree, k_range = K_DIAGNOSTIC_RANGE) {
  n <- attr(d, "Size")
  k_range <- k_range[k_range < n]
  if (length(k_range) == 0L) return(data.table::data.table())

  rows <- lapply(k_range, function(k) {
    labels <- stats::cutree(tree, k = k)
    data.table::data.table(
      k = k,
      silhouette = average_silhouette(d, labels),
      dispersion = within_dispersion(d, labels),
      min_cluster_size = min(table(labels))
    )
  })
  data.table::rbindlist(rows)
}


#' Recommended k, by the elbow of the dispersion curve.
#'
#' Chosen over the silhouette maximum because that statistic falls monotonically
#' with k here and would return the smallest k in every Congress, making the
#' number of factions an artefact of the criterion. The elbow is located as the
#' point furthest from the straight line joining the ends of the curve.
recommended_k <- function(diagnostics) {
  if (nrow(diagnostics) < 3L) return(NA_integer_)
  x <- as.numeric(diagnostics$k)
  y <- diagnostics$dispersion
  if (any(is.na(y)) || diff(range(y)) == 0) return(NA_integer_)

  x <- (x - min(x)) / diff(range(x))
  y <- (y - min(y)) / diff(range(y))

  # Perpendicular distance from each point to the chord between the endpoints.
  x1 <- x[1]; y1 <- y[1]
  x2 <- x[length(x)]; y2 <- y[length(y)]
  denom <- sqrt((y2 - y1)^2 + (x2 - x1)^2)
  dist <- abs((y2 - y1) * x - (x2 - x1) * y + x2 * y1 - y2 * x1) / denom

  as.integer(diagnostics$k[which.max(dist)])
}


#' Members with enough votes on the included roll calls to be placed.
eligible_members <- function(mat) {
  rowMeans(!is.na(mat)) >= MIN_PARTICIPATION
}


#' Build one tree plus its diagnostics from a member-by-rollcall matrix.
tree_from_votes <- function(mat) {
  a <- agreement_matrix(mat)
  d <- agreement_distance(a$agreement, a$shared)
  tree <- stats::hclust(d, method = "ward.D2")
  diagnostics <- cluster_diagnostics(d, tree)

  list(
    icpsr = as.integer(rownames(mat)),
    tree = tree,
    diagnostics = diagnostics,
    recommended_k = recommended_k(diagnostics)
  )
}


#' Route A: one tree per party.
trees_within_party <- function(obj, keep_rollcalls) {
  parties <- party_rows(obj)
  mat_all <- obj$votes[, keep_rollcalls, drop = FALSE]

  out <- list()
  for (side in c("dem", "rep")) {
    rows_idx <- parties[[side]]
    if (sum(rows_idx) < 10L) next

    mat <- mat_all[rows_idx, , drop = FALSE]
    eligible <- eligible_members(mat)
    if (sum(eligible) < 10L) next
    mat <- mat[eligible, , drop = FALSE]

    entry <- tree_from_votes(mat)
    entry$route <- "within_party"
    entry$party <- if (side == "dem") "Democrat" else "Republican"
    out[[length(out) + 1L]] <- entry
  }
  out
}


#' Route B: one tree over everyone, after removing the dominant component.
#'
#' Missing votes are filled with the roll call's mean before decomposition,
#' which biases a member toward the chamber average on votes they missed.
trees_residualised <- function(obj, keep_rollcalls) {
  mat <- obj$votes[, keep_rollcalls, drop = FALSE]
  eligible <- eligible_members(mat)
  if (sum(eligible) < 20L) return(list())
  mat <- mat[eligible, , drop = FALSE]

  filled <- mat
  col_means <- colMeans(filled, na.rm = TRUE)
  col_means[is.na(col_means)] <- 0.5
  na_idx <- which(is.na(filled), arr.ind = TRUE)
  if (nrow(na_idx) > 0L) filled[na_idx] <- col_means[na_idx[, "col"]]

  keep_var <- apply(filled, 2, stats::sd) > 0
  filled <- filled[, keep_var, drop = FALSE]
  if (ncol(filled) < 10L) return(list())

  decomp <- stats::prcomp(filled, center = TRUE, scale. = FALSE)
  comps <- RESIDUAL_COMPONENTS[RESIDUAL_COMPONENTS <= ncol(decomp$x)]
  if (length(comps) < 2L) return(list())

  coords <- decomp$x[, comps, drop = FALSE]
  d <- stats::dist(coords)
  tree <- stats::hclust(d, method = "ward.D2")
  diagnostics <- cluster_diagnostics(d, tree)

  entry <- list(
    icpsr = as.integer(rownames(mat)),
    tree = tree,
    diagnostics = diagnostics,
    recommended_k = recommended_k(diagnostics),
    route = "residualised",
    party = NA_character_,
    variance_first_component = decomp$sdev[1]^2 / sum(decomp$sdev^2)
  )
  list(entry)
}


#' Both routes for one Congress at one inclusion threshold.
#'
#' @return List of entries, each carrying its own tree, member ids, diagnostics
#'   and recommended k, tagged with the Congress it belongs to.
cluster_congress <- function(obj, min_minority_share) {
  keep <- included_rollcalls(obj, min_minority_share)
  if (sum(keep) < 20L) return(list())

  entries <- c(
    trees_within_party(obj, keep),
    trees_residualised(obj, keep)
  )

  lapply(entries, function(e) {
    e$congress <- obj$congress
    e$chamber <- obj$chamber
    e$min_minority_share <- min_minority_share
    e$rollcalls_included <- sum(keep)
    e
  })
}
