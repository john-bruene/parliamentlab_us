# R/scaling.R
#
# The two reductions the app can run itself, UMAP and MCA. Used twice: by
# scripts/build_app_data.R for the coordinates shipped with the app, and by
# server.R when someone presses "Run UMAP" or "Run MCA". One definition, so a
# live run at the default settings means the same thing as the shipped one.
#
# Vote codes: 1 yea, 2 nay, 3 present, 4 not voting, 0 not in office.

# Share of roll calls on which two members, both voting yea or nay, disagreed.
# This is the Gower distance the EU version uses, except that a vote either of
# them missed is skipped rather than counted as an answer they had in common.
vote_distance <- function(votes) {
  m <- as.matrix(votes)
  yea <- (m == 1) * 1
  nay <- (m == 2) * 1
  both <- tcrossprod(yea + nay)
  d <- 1 - (tcrossprod(yea) + tcrossprod(nay)) / pmax(both, 1)
  d[both == 0] <- stats::median(d[both > 0])
  diag(d) <- 0
  d
}

# Turn a two-dimensional map so that conservative points right. The axes of a
# UMAP have no direction of their own, so this changes nothing but the view.
face_right <- function(xy, position) {
  ok <- is.finite(position)
  if (sum(ok) < 5 || stats::sd(position[ok]) == 0) return(xy)
  b <- stats::cov(xy[ok, 1:2], position[ok])
  if (!all(is.finite(b)) || sum(b^2) == 0) return(xy)
  b <- b / sqrt(sum(b^2))
  xy[, 1:2] <- cbind(xy[, 1:2] %*% b, xy[, 1:2] %*% c(-b[2], b[1]))
  xy
}

umap_votes <- function(votes, n_neighbors = 25, min_dist = 0.3, spread = 1,
                       n_components = 2, position = NULL) {
  d <- vote_distance(votes)
  cfg <- umap::umap.defaults
  cfg$input <- "dist"
  cfg$n_neighbors <- min(n_neighbors, nrow(d) - 1)
  cfg$min_dist <- max(min_dist, 0.001)     # the package refuses exactly 0
  cfg$spread <- max(spread, cfg$min_dist)
  cfg$n_components <- n_components
  cfg$random_state <- 123
  xy <- umap::umap(d, config = cfg)$layout
  if (!is.null(position)) xy <- face_right(xy, position)
  xy
}

# Returns the coordinates and the per-answer contributions Step 4 lists.
mca_votes_xy <- function(votes, ncp = 2, position = NULL) {
  # A vote on which everybody present said the same thing has one level left
  # and carries no information; MCA would stop on it.
  f <- votes[, vapply(votes, function(v) length(unique(v[v %in% 1:3])) > 1, NA),
             drop = FALSE]
  f[] <- lapply(f, factor)
  fit <- mca_votes(f, ncp = ncp)
  xy <- unname(as.matrix(fit$ind$coord))
  if (!is.null(position)) {
    s <- sign(stats::cor(xy[, 1], position, use = "complete.obs"))
    if (is.finite(s) && s != 0) xy[, 1] <- xy[, 1] * s
  }
  list(xy = xy, contrib = as.data.frame(fit$var$contrib))
}

# HDBSCAN on a map with each party on its own has to look at one party at a
# time. Otherwise the gap between the two is the strongest feature on the map
# and the parties are all it finds. The sides are told apart by that gap.
hdbscan_by_side <- function(coords, minPts) {
  x <- sort(unique(coords[, 1]))
  cut <- which.max(diff(x))
  left <- coords[, 1] <= x[cut]
  if (min(sum(left), sum(!left)) <= minPts) return(dbscan::hdbscan(coords, minPts = minPts)$cluster)
  cl <- integer(nrow(coords))
  for (side in c(TRUE, FALSE)) {
    rows <- which(left == side)
    # With no groups to speak of, the whole side is one group
    k <- dbscan::hdbscan(coords[rows, ], minPts = minPts)$cluster
    if (all(k == 0)) k[] <- 1L
    cl[rows] <- ifelse(k == 0, 0, k + max(cl))
  }
  cl
}

# Run `reduce(rows)` once per party and lay the results side by side, Democrats
# on the left. Distances mean something within a side, not across the gap.
inside_party <- function(caucus, reduce, gap = 0.35) {
  out <- NULL
  right_edge <- 0
  for (side in c("Democrat", "Republican")) {
    rows <- which(caucus %in% side)
    if (length(rows) < 10) next
    xy <- reduce(rows)
    xy <- scale(xy, scale = rep(max(abs(scale(xy, scale = FALSE))), ncol(xy)))
    if (is.null(out)) out <- matrix(NA_real_, length(caucus), ncol(xy))
    xy[, 1] <- xy[, 1] - min(xy[, 1]) + right_edge
    right_edge <- max(xy[, 1]) + gap
    out[rows, ] <- xy
  }
  out
}
