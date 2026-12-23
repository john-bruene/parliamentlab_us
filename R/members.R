# R/members.R
#
# The member table without its vote columns, plus the names the later steps use.

member_frame <- function(d) {
  d <- as.data.frame(d)[, !grepl("^X[0-9]+$", names(d)), drop = FALSE]
  # A position worked out from a handful of votes is noise, so there is none for
  # members who cast fewer than a quarter of them (left early, came in late).
  few <- d$Coverage < 0.25
  d$NP1[few] <- NA
  d$NP2[few] <- NA
  d$Name             <- d$FullName
  d$Age              <- d$Age_At_Start
  d$Experience       <- d$Experience_at_Start
  d$Winning_Index    <- d$Winning_Score
  d$Attendance_Index <- d$Attendance_Score
  d$Loyalty_Index    <- d$loyalty_score
  d
}

# Cluster numbers come out of the algorithms in no particular order. Renumber
# them so that 1 is the most liberal group and the last the most conservative.
# Cluster 0 is HDBSCAN's "belongs nowhere" and keeps its number.
left_to_right <- function(cl, position) {
  cl <- as.integer(as.character(cl))
  ids <- setdiff(sort(unique(cl)), 0L)
  centre <- vapply(ids, function(i) stats::median(position[cl == i], na.rm = TRUE), 0)
  new <- match(cl, ids[order(centre)])
  new[cl == 0L] <- 0L
  factor(new, levels = sort(unique(new)))
}
