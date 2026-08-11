# Per-Congress measures.
#
# Two families, and the distinction between them matters:
#
#   Vote-based measures are computed from the vote matrix itself, so they
#   respond to which roll calls are included. These are the ones the roll-call
#   inclusion threshold acts on.
#
#   Score-based measures are computed from Voteview's published NOMINATE
#   scores. Those are estimated upstream over that Congress's full roll-call
#   record, so filtering roll calls here cannot change them. They therefore do
#   NOT move with the threshold, and serve as the fixed reference the
#   vote-based series is judged against. Fitting a separate agenda-filtered
#   scaling to make them move is deferred, not ruled out; see CLAUDE.md.
#
# Verified against Voteview's documentation: nominate_dim1 is static across a
# member's career, nokken_poole_dim1 is estimated per Congress.
#
# All measures are per Congress per chamber. Nothing is matched across
# Congresses; the time series is carried by these distributional quantities.

PARTY_DEMOCRAT <- 100L
PARTY_REPUBLICAN <- 200L

# Bimodality coefficient above this is conventionally read as evidence of a
# two-lump distribution rather than one.
BIMODALITY_THRESHOLD <- 0.555


#' Roll calls passing an inclusion threshold.
#'
#' @param obj Derived Congress object.
#' @param min_minority_share Minimum share of cast votes on the losing side for
#'   a roll call to count. 0 includes everything; raising it progressively
#'   discards lopsided votes, which are the ones that separate almost nobody.
#' @return Logical vector over the columns of obj$votes.
included_rollcalls <- function(obj, min_minority_share = 0) {
  share <- obj$margins$minority_share
  !is.na(share) & share >= min_minority_share
}


#' Split the vote matrix rows by major party.
#'
#' @return List with logical row indices for each major party, and the count of
#'   members belonging to neither.
party_rows <- function(obj) {
  members <- obj$members
  idx <- match(rownames(obj$votes), as.character(members$icpsr))
  codes <- members$party_code[idx]
  list(
    dem = !is.na(codes) & codes == PARTY_DEMOCRAT,
    rep = !is.na(codes) & codes == PARTY_REPUBLICAN,
    other = sum(is.na(codes) |
                  !codes %in% c(PARTY_DEMOCRAT, PARTY_REPUBLICAN))
  )
}


#' Per-roll-call yea and nay counts for a set of members.
#'
#' @return List of two numeric vectors, one entry per roll call.
yea_nay_counts <- function(mat) {
  list(
    yea = colSums(mat == 1, na.rm = TRUE),
    nay = colSums(mat == 0, na.rm = TRUE)
  )
}


#' Rice cohesion for one party.
#'
#' The Rice index is the absolute difference between a party's yea and nay
#' votes over its total votes cast on that roll call: 1 when the party votes
#' as a bloc, 0 when it splits evenly. Averaged over the included roll calls.
#'
#' Vote-based, so it responds to the inclusion threshold.
rice_cohesion <- function(mat) {
  counts <- yea_nay_counts(mat)
  total <- counts$yea + counts$nay
  keep <- total > 0
  if (!any(keep)) return(NA_real_)
  mean(abs(counts$yea[keep] - counts$nay[keep]) / total[keep])
}


#' Mean distance between the two parties' yea shares.
#'
#' 0 when both parties vote the same way on every roll call, 1 when they vote
#' in perfect opposition. Vote-based, so it responds to the threshold.
party_difference <- function(mat_dem, mat_rep) {
  d <- yea_nay_counts(mat_dem)
  r <- yea_nay_counts(mat_rep)
  d_total <- d$yea + d$nay
  r_total <- r$yea + r$nay
  keep <- d_total > 0 & r_total > 0
  if (!any(keep)) return(NA_real_)
  mean(abs(d$yea[keep] / d_total[keep] - r$yea[keep] / r_total[keep]))
}


#' Bimodality coefficient of a numeric vector.
#'
#' Derived from skewness and kurtosis. Higher values indicate a distribution
#' with two lumps rather than one, which is the aggregate signature of a party
#' splitting into factions.
bimodality_coefficient <- function(x) {
  x <- x[!is.na(x)]
  n <- length(x)
  if (n < 4L) return(NA_real_)
  m <- mean(x)
  s <- sqrt(sum((x - m)^2) / n)
  if (s == 0) return(NA_real_)
  skew <- sum((x - m)^3) / (n * s^3)
  kurt <- sum((x - m)^4) / (n * s^4) - 3
  (skew^2 + 1) / (kurt + 3 * (n - 1)^2 / ((n - 2) * (n - 3)))
}


#' Share of members closer to the other party's median than to their own.
#'
#' The "where did the moderates go" measure. Score-based, so fixed with respect
#' to the threshold.
crossover_share <- function(dem_scores, rep_scores) {
  dem_scores <- dem_scores[!is.na(dem_scores)]
  rep_scores <- rep_scores[!is.na(rep_scores)]
  if (length(dem_scores) == 0L || length(rep_scores) == 0L) return(NA_real_)

  dem_median <- median(dem_scores)
  rep_median <- median(rep_scores)

  crossers <- sum(abs(dem_scores - rep_median) < abs(dem_scores - dem_median)) +
    sum(abs(rep_scores - dem_median) < abs(rep_scores - rep_median))
  crossers / (length(dem_scores) + length(rep_scores))
}


#' All measures for one Congress at one inclusion threshold.
#'
#' @param obj Derived Congress object.
#' @param min_minority_share Roll-call inclusion threshold.
#' @param score Member score column used for the score-based measures.
#' @return Single-row data.table.
congress_measures <- function(obj, min_minority_share = 0,
                              score = "nokken_poole_dim1") {
  keep <- included_rollcalls(obj, min_minority_share)
  parties <- party_rows(obj)

  mat <- obj$votes[, keep, drop = FALSE]
  mat_dem <- mat[parties$dem, , drop = FALSE]
  mat_rep <- mat[parties$rep, , drop = FALSE]

  members <- obj$members
  idx <- match(rownames(obj$votes), as.character(members$icpsr))
  scores <- members[[score]][idx]
  dem_scores <- scores[parties$dem]
  rep_scores <- scores[parties$rep]

  data.table::data.table(
    congress = obj$congress,
    chamber = obj$chamber,
    score = score,
    min_minority_share = min_minority_share,
    rollcalls_included = sum(keep),
    rollcalls_total = ncol(obj$votes),
    members = nrow(mat),
    members_other_party = parties$other,

    # Vote-based: these move with the threshold.
    rice_dem = rice_cohesion(mat_dem),
    rice_rep = rice_cohesion(mat_rep),
    party_difference = party_difference(mat_dem, mat_rep),

    # Score-based: these are fixed with respect to the threshold.
    median_distance = abs(median(rep_scores, na.rm = TRUE) -
                            median(dem_scores, na.rm = TRUE)),
    sd_dem = stats::sd(dem_scores, na.rm = TRUE),
    sd_rep = stats::sd(rep_scores, na.rm = TRUE),
    bimodality_dem = bimodality_coefficient(dem_scores),
    bimodality_rep = bimodality_coefficient(rep_scores),
    crossover_share = crossover_share(dem_scores, rep_scores)
  )
}
