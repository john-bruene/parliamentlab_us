# Vote matrix layer.
#
# Turns Voteview's long vote records into a member x roll-call matrix, one per
# Congress per chamber, and attaches the member and roll-call metadata needed
# downstream.
#
# Deliberately does no filtering beyond what is structurally required. Whether
# to drop low-participation members or near-unanimous roll calls is an analysis
# decision, so the diagnostics those decisions need (participation rate, minority
# margin) are computed and stored here, and the thresholds are applied later.

# Voteview cast codes. See https://voteview.com/articles/data_help_votes
CAST_YEA <- c(1L, 2L, 3L)   # Yea, Paired Yea, Announced Yea
CAST_NAY <- c(4L, 5L, 6L)   # Announced Nay, Paired Nay, Nay
CAST_ABSTAIN <- c(0L, 7L, 8L, 9L)  # Not a member, Present (x2), Not Voting

# ICPSR state codes for DC (55) and the territories (92-96), whose House
# delegates cannot vote on final passage. Identified by state_icpsr because
# state_abbrev and district_code are not coded consistently across Congresses.
DELEGATE_STATE_ICPSR <- c(55L, 92L, 93L, 94L, 95L, 96L)


#' Recode Voteview cast codes to a numeric vote.
#'
#' @param cast_code Integer vector of Voteview cast codes.
#' @param nay_value Value used for a Nay. 0 keeps the matrix in [0, 1], which
#'   suits distance measures for binary data; -1 centres it, which suits scaling
#'   methods. Abstentions and absences are always NA rather than a third
#'   category: not voting is missing data, not a position between Yea and Nay.
#' @return Numeric vector of the same length.
recode_cast <- function(cast_code, nay_value = 0) {
  out <- rep(NA_real_, length(cast_code))
  out[cast_code %in% CAST_YEA] <- 1
  out[cast_code %in% CAST_NAY] <- nay_value
  out[cast_code %in% CAST_ABSTAIN] <- NA_real_
  out
}


#' Assemble the member x roll-call vote matrix for one Congress and chamber.
#'
#' @param votes data.table from vv_votes().
#' @param nay_value Passed to recode_cast().
#' @return Numeric matrix, rows named by ICPSR, columns by roll-call number.
build_vote_matrix <- function(votes, nay_value = 0) {
  stopifnot(all(c("icpsr", "rollnumber", "cast_code") %in% names(votes)))

  long <- data.table::data.table(
    icpsr = votes$icpsr,
    rollnumber = votes$rollnumber,
    vote = recode_cast(votes$cast_code, nay_value = nay_value)
  )

  wide <- data.table::dcast(long, icpsr ~ rollnumber, value.var = "vote")

  icpsr <- wide$icpsr
  mat <- as.matrix(wide[, -"icpsr"])
  rownames(mat) <- as.character(icpsr)

  # dcast orders columns lexically ("10" before "2"); restore numeric order so
  # roll calls stay in chronological sequence.
  ord <- order(as.integer(colnames(mat)))
  mat[, ord, drop = FALSE]
}


#' Per-member participation diagnostics.
#'
#' @param mat Vote matrix from build_vote_matrix().
#' @return data.table with icpsr, votes_cast and participation rate.
member_participation <- function(mat) {
  cast <- rowSums(!is.na(mat))
  data.table::data.table(
    icpsr = as.integer(rownames(mat)),
    votes_cast = cast,
    participation = cast / ncol(mat)
  )
}


#' Per-roll-call margin diagnostics.
#'
#' The minority share is the fraction of cast votes on the losing side. It is
#' near zero for unanimous or near-unanimous votes, which carry no information
#' about how members differ and are the usual candidates for exclusion.
#'
#' @param mat Vote matrix from build_vote_matrix().
#' @return data.table with rollnumber, votes cast, and minority share.
rollcall_margins <- function(mat) {
  cast <- colSums(!is.na(mat))
  yea <- colSums(mat == 1, na.rm = TRUE)
  nay <- cast - yea
  data.table::data.table(
    rollnumber = as.integer(colnames(mat)),
    votes_cast = cast,
    yea = yea,
    nay = nay,
    minority_share = ifelse(cast > 0, pmin(yea, nay) / cast, NA_real_)
  )
}


#' Build the complete derived object for one Congress and chamber.
#'
#' @param congress Congress number.
#' @param chamber "House" or "Senate".
#' @param nay_value Passed to recode_cast().
#' @param cache_dir Download cache directory.
#' @param refresh Force re-download.
#' @return A list with the vote matrix, member table, roll-call table, the two
#'   diagnostic tables, and a provenance record.
build_congress <- function(congress, chamber, nay_value = 0,
                           cache_dir = ".data_cache", refresh = FALSE,
                           drop_delegates = TRUE) {
  vv_log("building %s, Congress %d", chamber, congress)

  members <- vv_members(congress, chamber, cache_dir, refresh)
  rollcalls <- vv_rollcalls(congress, chamber, cache_dir, refresh)
  votes <- vv_votes(congress, chamber, cache_dir, refresh)
  parties <- vv_parties(congress, chamber, cache_dir, refresh)

  # Non-voting delegates are dropped from every Congress, including those where
  # they are present. Their voting rights were granted and repealed with changes
  # in House control, so they appear in Congresses 103, 110, 111 and 116-119 and
  # are absent from the rest. Keeping them would make the chamber's membership
  # definition inconsistent along the time axis, which is the axis the whole
  # project turns on. See CLAUDE.md, "Status".
  if (drop_delegates) {
    n_delegates <- sum(members$state_icpsr %in% DELEGATE_STATE_ICPSR)
    if (n_delegates > 0L) {
      members <- members[!state_icpsr %in% DELEGATE_STATE_ICPSR]
      vv_log("  dropped %d non-voting delegate(s)", n_delegates)
    }
  }

  # Voteview records presidential positions on roll calls inside the votes file
  # (ICPSR 99912 and similar, chamber "President" in the member table). They are
  # not members of either chamber and must not become rows of the vote matrix.
  # Restricting to the chamber's own member list removes them by construction.
  n_records <- nrow(votes)
  votes <- votes[icpsr %in% members$icpsr]
  n_dropped <- n_records - nrow(votes)
  if (n_dropped > 0L) {
    vv_log("  dropped %d non-member vote record(s), e.g. presidential positions",
           n_dropped)
  }

  mat <- build_vote_matrix(votes, nay_value = nay_value)

  # A member who served but cast no recorded vote is absent from the matrix.
  # After the filter above, the reverse should be impossible; check anyway,
  # because it would mean the source files disagree with each other.
  matrix_icpsr <- as.integer(rownames(mat))
  missing_from_matrix <- setdiff(members$icpsr, matrix_icpsr)
  missing_from_members <- setdiff(matrix_icpsr, members$icpsr)

  if (length(missing_from_members) > 0L) {
    warning(sprintf(
      "%d ICPSR in votes but not in members for %s %d: %s",
      length(missing_from_members), chamber, congress,
      paste(head(missing_from_members, 10), collapse = ", ")
    ), call. = FALSE)
  }
  if (length(missing_from_matrix) > 0L) {
    vv_log("  %d member(s) cast no recorded vote", length(missing_from_matrix))
  }

  # Attach the readable party name alongside the numeric party_code.
  members <- merge(
    members,
    parties[, .(party_code, party_name)],
    by = "party_code", all.x = TRUE, sort = FALSE
  )

  vv_log("  %d members x %d roll calls", nrow(mat), ncol(mat))

  list(
    congress = congress,
    chamber = chamber,
    votes = mat,
    members = members,
    rollcalls = rollcalls,
    participation = member_participation(mat),
    margins = rollcall_margins(mat),
    provenance = list(
      source = "Voteview (UCLA), bulk CSV",
      base_url = VOTEVIEW_BASE,
      nay_value = nay_value,
      built_at = Sys.time(),
      r_version = R.version.string
    )
  )
}
