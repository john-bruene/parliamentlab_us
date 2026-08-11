#!/usr/bin/env Rscript
#
# Diagnostics over the derived data, reporting the numbers behind the open
# methodological decisions in CLAUDE.md.
#
# Three questions:
#   1. Roll-call composition. How much does the volume and type of recorded
#      voting change across Congresses? This is the artefact a reviewer raises
#      first, so it is measured before any structural claim is made.
#   2. Non-voting delegates. How different is their voting record from that of
#      voting members, and would they survive a participation threshold?
#   3. NOMINATE variant. DW-NOMINATE is near-constant per member by
#      construction; Nokken-Poole re-estimates per Congress. Which one actually
#      carries within-member movement over time?
#
# Usage:
#   Rscript scripts/diagnose_data.R

suppressPackageStartupMessages({
  library(data.table)
})

find_root <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- grep("^--file=", args, value = TRUE)
  if (length(file_arg) > 0L) {
    script <- normalizePath(sub("^--file=", "", file_arg[1]), mustWork = FALSE)
    candidate <- dirname(dirname(script))
    if (dir.exists(file.path(candidate, "data"))) return(candidate)
  }
  getwd()
}

ROOT <- find_root()
DATA_DIR <- file.path(ROOT, "data")

# Congresses the application displays, narrower than the pull range.
DISPLAY_RANGE <- 107:119

# Below this share of roll calls, a member's vote vector is mostly missing.
PARTICIPATION_FLOOR <- 0.25

# Below this share of cast votes on the losing side, a roll call separates
# almost nobody.
UNANIMITY_CEILING <- 0.03


#' Load every derived file into a list.
load_all <- function(data_dir = DATA_DIR) {
  files <- list.files(data_dir, pattern = "^US_[HS][0-9]+[.](rds|qs)$",
                      full.names = TRUE)
  if (length(files) == 0L) stop("no derived files in ", data_dir, call. = FALSE)
  lapply(files, function(f) {
    if (grepl("[.]qs$", f)) qs::qread(f) else readRDS(f)
  })
}


#' Per-Congress composition of the recorded record.
composition_table <- function(objs) {
  rows <- lapply(objs, function(x) {
    data.table(
      congress = x$congress,
      chamber = x$chamber,
      members = nrow(x$votes),
      rollcalls = ncol(x$votes),
      near_unanimous = round(mean(x$margins$minority_share < UNANIMITY_CEILING,
                                  na.rm = TRUE), 3),
      median_participation = round(median(x$participation$participation), 3),
      missing_share = round(mean(is.na(x$votes)), 3)
    )
  })
  rbindlist(rows)[order(chamber, congress)]
}


#' Non-voting delegates versus voting members.
#'
#' Delegates are identified by state_icpsr rather than by state_abbrev or
#' district_code: the abbreviation and district coding are not stable across
#' Congresses, whereas the ICPSR state codes for DC (55) and the territories
#' (92-96) are.
#'
#' Delegates may vote in the Committee of the Whole but not on final passage,
#' so a low participation rate is procedural rather than behavioural. Note that
#' they are not present in every Congress; see the coverage column.
DELEGATE_STATE_ICPSR <- c(55L, 92L, 93L, 94L, 95L, 96L)

delegate_table <- function(objs) {
  house <- Filter(function(x) x$chamber == "House", objs)

  rows <- lapply(house, function(x) {
    m <- merge(x$members[, .(icpsr, state_icpsr)],
               x$participation, by = "icpsr")
    m[, delegate := state_icpsr %in% DELEGATE_STATE_ICPSR]
    n_delegates <- sum(m$delegate)
    data.table(
      congress = x$congress,
      delegates = n_delegates,
      delegate_participation = if (n_delegates > 0L) {
        round(median(m[delegate == TRUE]$participation), 3)
      } else NA_real_,
      member_participation = round(median(m[delegate == FALSE]$participation), 3),
      delegates_below_floor = sum(m$delegate & m$participation < PARTICIPATION_FLOOR),
      members_below_floor = sum(!m$delegate & m$participation < PARTICIPATION_FLOOR)
    )
  })
  rbindlist(rows)[order(congress)]
}


#' Within-member movement of the two NOMINATE variants across Congresses.
#'
#' For members serving several Congresses, the standard deviation of each score
#' across their own Congresses measures how much the series can move at all. A
#' variant with almost no within-member variance cannot answer a question about
#' change over time, whatever its other merits.
nominate_table <- function(objs, min_congresses = 5L) {
  cols <- c("icpsr", "congress", "nominate_dim1", "nokken_poole_dim1")
  pooled <- rbindlist(lapply(objs, function(x) {
    d <- x$members[, ..cols]
    d[, chamber := x$chamber]
    d
  }))

  per_member <- pooled[, .(
    n_congresses = .N,
    sd_dw = sd(nominate_dim1, na.rm = TRUE),
    sd_np = sd(nokken_poole_dim1, na.rm = TRUE)
  ), by = .(chamber, icpsr)]

  long_serving <- per_member[n_congresses >= min_congresses]

  long_serving[, .(
    members = .N,
    median_sd_dw_nominate = round(median(sd_dw, na.rm = TRUE), 4),
    median_sd_nokken_poole = round(median(sd_np, na.rm = TRUE), 4),
    ratio = round(median(sd_np, na.rm = TRUE) / median(sd_dw, na.rm = TRUE), 1)
  ), by = chamber]
}


main <- function() {
  objs <- load_all()
  message(sprintf("loaded %d derived files\n", length(objs)))

  comp <- composition_table(objs)

  cat("=== 1. Roll-call composition, display range ", min(DISPLAY_RANGE), "-",
      max(DISPLAY_RANGE), " ===\n", sep = "")
  print(comp[congress %in% DISPLAY_RANGE])

  cat("\n--- spread within the display range ---\n")
  print(comp[congress %in% DISPLAY_RANGE,
             .(min_rollcalls = min(rollcalls), max_rollcalls = max(rollcalls),
               fold_change = round(max(rollcalls) / min(rollcalls), 2),
               min_near_unanimous = min(near_unanimous),
               max_near_unanimous = max(near_unanimous)),
             by = chamber])

  cat("\n=== 2. Non-voting delegates, House ===\n")
  print(delegate_table(objs))

  cat("\n=== 3. NOMINATE variants, members serving 5+ Congresses ===\n")
  print(nominate_table(objs))

  invisible(NULL)
}

if (!interactive()) main()
