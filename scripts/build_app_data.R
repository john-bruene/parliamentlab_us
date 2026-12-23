#!/usr/bin/env Rscript
#
# Assemble the files the app reads, one per chamber and Congress, in the same
# shape as the EU version's P*_umap.rds: one row per member, one X<n> column
# per roll call, then biography, indices and coordinates.
#
#   data/H119_umap.rds ...   26 files, 107th to 119th, House and Senate
#   data/votes_meta.rds      one row per roll call: question, policy area, final?
#
# Inputs: data/US_*.rds (build_us_data.R), .data_cache/ (download_sources.sh,
# parse_billstatus.py). Eight terms are built at a time, about a minute in all.
#
# Usage: Rscript scripts/build_app_data.R [H119 S119 ...]

invisible(Sys.setlocale("LC_CTYPE", "en_US.UTF-8"))
suppressPackageStartupMessages({ library(data.table); library(jsonlite) })
source("R/mca_specific.R")
source("R/scaling.R")

CACHE <- ".data_cache"
CONGRESSES <- 107:119
MIN_DISSENT <- 0.025        # NOMINATE's own cutoff for lopsided votes
MIN_COVERAGE <- 0.25        # fewer votes than this and a member is not placed

STATES <- setNames(c(state.name, "District of Columbia"), c(state.abb, "DC"))

# CRS policy areas (one per bill, assigned by the Library of Congress) grouped
# into the topics the app shows.
TOPICS <- list(
  Economy        = c("Finance and Financial Sector", "Taxation", "Commerce", "Labor and Employment"),
  Budget         = "Economics and Public Finance",
  Healthcare     = "Health",
  Defense        = "Armed Forces and National Security",
  Foreign_Policy = c("International Affairs", "Foreign Trade and International Finance"),
  Energy_Environment = c("Energy", "Environmental Protection", "Water Resources Development",
                         "Public Lands and Natural Resources"),
  Justice        = c("Crime and Law Enforcement", "Law", "Civil Rights and Liberties, Minority Issues"),
  Immigration    = "Immigration",
  Social         = c("Social Welfare", "Housing and Community Development", "Families", "Education"),
  Agriculture    = c("Agriculture and Food", "Animals"),
  Transport      = "Transportation and Public Works",
  Government     = c("Government Operations and Politics", "Congress", "Emergency Management",
                     "Science, Technology, Communications")
)

ACTIVITY <- c("BILLS", "RESOLUTIONS", "COSPONSORED", "AMENDMENTS", "PASSED", "LAWS")

# ── Biography ────────────────────────────────────────────────────────────────

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

read_legislators <- function() {
  people <- c(read_json(file.path(CACHE, "bio/legislators-current.json")),
              read_json(file.path(CACHE, "bio/legislators-historical.json")))
  people <- Filter(function(p) any(vapply(p$terms, function(t) t$end > "2001-01-03", NA)), people)
  bio <- rbindlist(lapply(people, function(p) data.table(
    bioguide_id = p$id$bioguide,
    FullName = p$name$official_full %||%
      trimws(paste(p$name$nickname %||% p$name$first, p$name$last, p$name$suffix %||% "")),
    birthdate = p$bio$birthday %||% NA_character_,
    Gender = p$bio$gender %||% NA_character_)))
  terms <- rbindlist(lapply(people, function(p) rbindlist(lapply(p$terms, function(t) data.table(
    bioguide_id = p$id$bioguide, type = t$type, start = as.Date(t$start), end = as.Date(t$end),
    class = t$class %||% NA_integer_, caucus = t$caucus %||% NA_character_)))))
  list(bio = bio, terms = terms)
}

# ── Bills ────────────────────────────────────────────────────────────────────

# BILLSTATUS starts with the 108th. For the 107th the Center for Effective
# Lawmaking has bills sponsored, passed and enacted, but nothing on
# cosponsoring or amendments, so those stay empty.
activity_107 <- function(side) {
  file <- file.path(CACHE, "bio", if (side == "House") "CELHouse.xlsx" else "CELSenate.xls")
  d <- as.data.table(suppressMessages(readxl::read_excel(file, .name_repair = "unique_quiet")))
  col <- function(pattern) tail(grep(pattern, names(d), ignore.case = TRUE), 1)
  out <- data.table(icpsr = as.integer(d[[col("^icpsr number")]]),
                    congress = as.integer(d[[col("^congress number")]]),
                    BILLS  = as.numeric(d[[col("^Total number of bills sponsored")]]),
                    PASSED = as.numeric(d[[col("^Total number of standalone bills passing")]]),
                    LAWS   = as.numeric(d[[col("^Total number of standalone bills becoming law")]]))
  unique(out[congress == 107L, -"congress"], by = "icpsr")
}

# ── Roll calls ───────────────────────────────────────────────────────────────

FINAL <- paste(c(
  "^on passage", "suspend the rules and (pass|agree)", "^on agreeing to the (concurrent |joint )?resolution",
  "conference report", "motion to concur in", "^on the (joint |concurrent )?resolution", "^on the nomination",
  "veto|objections of the president"), collapse = "|")
RULE <- "provid(ing|es) for (the )?(further )?(consideration|proceedings)|waiving (a|the) requirement|relating to (the )?consideration"

roll_call_table <- function(x, bills) {
  r <- as.data.table(x$rollcalls)[, .(
    Congress = x$congress, Chamber = x$chamber, Vote_ID = rollnumber, date = as.character(date),
    bill = gsub("[^A-Z0-9]", "", toupper(bill_number)), question = as.character(vote_question),
    description = as.character(vote_desc), result = as.character(vote_result))]
  r <- merge(r, x$margins[, .(Vote_ID = rollnumber, yea, nay, minority_share)], by = "Vote_ID", all.x = TRUE)
  r[, main_policy_name := bills[.(x$congress, r$bill), policy_area]]
  r[main_policy_name %in% "", main_policy_name := NA]
  # The vote that decides the matter, as opposed to amendments and procedure.
  # The rule that sets the terms of a House debate is a resolution too, but it
  # decides nothing on its own.
  r[, final_vote := as.integer(grepl(FINAL, question, ignore.case = TRUE) &
      !(grepl("resolution", question, ignore.case = TRUE) & grepl(RULE, description, ignore.case = TRUE)))]
  setorder(r, Vote_ID)[]
}

# ── One term ─────────────────────────────────────────────────────────────────

build_term <- function(key, legislators, bills, activity) {
  x <- readRDS(sprintf("data/US_%s.rds", key))
  side <- x$chamber
  opening <- as.Date(sprintf("%d-01-03", 1789 + 2 * (x$congress - 1)))
  raw <- fread(file.path(CACHE, sprintf("%s%d_votes.csv", substr(side, 1, 1), x$congress)),
               select = c("rollnumber", "icpsr", "cast_code"))
  m <- as.data.table(x$members)
  raw <- raw[icpsr %in% m$icpsr]
  raw[, code := c(1L, 1L, 1L, 2L, 2L, 2L, 3L, 3L, 4L)[match(cast_code, 1:9)]][is.na(code), code := 0L]

  # Someone who changed party mid-term has two rows in Voteview. Here they are
  # one person with one voting record, listed under the party they cast most of
  # their votes with.
  cast <- raw[code %in% 1:3, .(cast = .N), by = icpsr]
  m <- merge(m, cast, by = "icpsr", all.x = TRUE)[is.na(cast), cast := 0L]
  setorder(m, bioguide_id, -cast)
  raw[, bioguide_id := m$bioguide_id[match(icpsr, m$icpsr)]]
  raw <- raw[, .(code = if (.N == 1L) code else { k <- code[code > 0L]; if (length(k)) min(k) else 0L }),
             by = .(bioguide_id, rollnumber)]
  m <- unique(m, by = "bioguide_id")

  wide <- dcast(raw, bioguide_id ~ rollnumber, value.var = "code", fill = 0L)
  V <- as.matrix(wide[match(m$bioguide_id, wide$bioguide_id), -1])
  V[is.na(V)] <- 0L
  storage.mode(V) <- "integer"
  V <- V[, order(as.integer(colnames(V)))]
  keep <- rowSums(V > 0) > 0            # never on the rolls: nothing to show
  m <- m[keep]; V <- V[keep, ]

  rc <- roll_call_table(x, bills)
  rc <- rc[match(as.integer(colnames(V)), Vote_ID)]

  # Biography
  b <- legislators$bio[match(m$bioguide_id, legislators$bio$bioguide_id)]
  tt <- legislators$terms[bioguide_id %in% m$bioguide_id]
  kind <- if (side == "House") "rep" else "sen"
  now <- tt[type == kind & start < opening + 725 & end > opening, .SD[.N], by = bioguide_id]
  now <- now[match(m$bioguide_id, bioguide_id)]
  before <- tt[start < opening, .(y = sum(as.numeric(pmin(end, opening) - start)) / 365.25), by = bioguide_id]
  party <- m$party_name
  caucus <- fifelse(party %in% c("Democrat", "Republican"), party, now$caucus)
  # No caucus on record: go by the voting record. Dean Barkley (two months in
  # 2002, no score) stays without one.
  caucus[is.na(caucus)] <- fifelse(m$nominate_dim1[is.na(caucus)] < 0, "Democrat", "Republican")

  d <- data.table(
    full = b$FullName, FullName = b$FullName, bioguide = m$bioguide_id, icpsr = m$icpsr,
    title = if (side == "House") "Representative" else "Senator",
    Party = party, Caucus = caucus, State = unname(STATES[m$state_abbrev]), StateCode = m$state_abbrev,
    District = if (side == "House")
      fifelse(m$district_code %in% c(0, 98, 99) | m$state_abbrev %in% c("AK", "DE", "ND", "SD", "VT", "WY"),
              paste(m$state_abbrev, "at large"), sprintf("%s-%d", m$state_abbrev, as.integer(m$district_code)))
      else sprintf("%s (class %s)", m$state_abbrev, now$class),
    birthdate = b$birthdate, Gender = b$Gender,
    CV = paste0("https://bioguide.congress.gov/search/bio/", m$bioguide_id),
    Age_At_Start = floor(as.numeric(opening - as.Date(b$birthdate)) / 365.25),
    Experience_at_Start = round(fcoalesce(before$y[match(m$bioguide_id, before$bioguide_id)], 0), 1))
  # Two members of the same name in one term (the two Mike Rogers, say).
  d[, n := .N, by = FullName][n > 1, FullName := sprintf("%s (%s)", FullName, StateCode)][, full := FullName][, n := NULL]

  # Indices. Definitions follow the EU version; see README for the two changes.
  yn <- V == 1 | V == 2
  present <- matrix(V %in% 1:3, nrow(V)); office <- V > 0
  d[, Attendance_Score := rowSums(present) / rowSums(office)]
  d[, Coverage := rowSums(present) / ncol(V)]
  outcome <- fifelse(rc$yea > rc$nay, 1L, 2L); outcome[!is.finite(outcome) | rc$yea == rc$nay] <- 0L
  O <- matrix(outcome, nrow(V), ncol(V), byrow = TRUE)
  decided <- yn & O > 0
  d[, Winning_Score := (rowSums(decided & V == O) - rowSums(decided & V != O)) / pmax(rowSums(decided), 1)]
  loyal <- matrix(NA, nrow(V), ncol(V))
  for (p in c("Democrat", "Republican")) {
    r <- caucus %in% p
    y <- colSums(V[r, ] == 1); n <- colSums(V[r, ] == 2)
    line <- fifelse(y > n, 1L, fifelse(n > y, 2L, NA_integer_))
    loyal[r, ] <- V[r, ] == matrix(line, sum(r), ncol(V), byrow = TRUE)
  }
  loyal[!yn] <- NA
  d[, loyalty_score := rowMeans(loyal, na.rm = TRUE)][is.nan(loyalty_score), loyalty_score := NA]

  # Activity
  a <- if (x$congress == 107L) activity_107(side)[match(m$icpsr, icpsr)] else
    activity[congress == x$congress & chamber == side][match(m$bioguide_id, bioguide_id)]
  for (v in ACTIVITY) {
    known <- v %in% names(a)
    set(d, j = v, value = if (known) fcoalesce(as.numeric(a[[v]]), 0) else NA_real_)
  }
  counts <- as.matrix(d[, ..ACTIVITY]); counts <- counts[, colSums(!is.na(counts)) > 0]
  d[, Activity_Index := as.numeric(scale(rowMeans(scale(counts), na.rm = TRUE)))]

  # Topic scores: share of yeas on the final votes in each area
  for (topic in names(TOPICS)) {
    cols <- which(rc$final_vote == 1 & rc$main_policy_name %in% TOPICS[[topic]])
    s <- if (length(cols) >= 3) {
      k <- rowSums(yn[, cols, drop = FALSE])
      fifelse(k >= 3, rowSums(V[, cols, drop = FALSE] == 1) / pmax(k, 1), NA_real_)
    } else NA_real_
    set(d, j = paste0(topic, "_Score"), value = s)
  }

  # Published ideology scores
  d[, `:=`(NP1 = m$nokken_poole_dim1, NP2 = m$nokken_poole_dim2, DW1 = m$nominate_dim1, DW2 = m$nominate_dim2)]

  # Coordinates
  votes <- as.data.frame(V); names(votes) <- paste0("X", colnames(V))
  placed <- which(d$Coverage >= MIN_COVERAGE & is.finite(d$NP1))
  usable <- rc$minority_share >= MIN_DISSENT & !is.na(rc$minority_share)
  put <- function(name, xy, rows = placed) for (i in 1:2)
    set(d, j = paste0(sub("#", i, name)), value = replace(rep(NA_real_, nrow(d)), rows, xy[, i]))
  all_votes <- votes[placed, usable]
  finals <- votes[placed, usable & rc$final_vote == 1]
  pos <- d$NP1[placed]; cc <- caucus[placed]
  put("UMAP#",     umap_votes(all_votes, position = pos))
  put("UMAP#_red", umap_votes(finals, position = pos))
  put("UMAP#_in",  inside_party(cc, function(r) umap_votes(all_votes[r, ], n_neighbors = 15, position = pos[r])))
  put("MCA#",      mca_votes_xy(all_votes, position = pos)$xy)
  put("MCA#_red",  mca_votes_xy(finals, position = pos)$xy)
  put("MCA#_in",   inside_party(cc, function(r) mca_votes_xy(all_votes[r, ], position = pos[r])$xy))

  d[, Photo := fifelse(file.exists(sprintf("www/portraits/%s.jpg", bioguide)), sprintf("portraits/%s.jpg", bioguide), NA_character_)]
  out <- as.data.frame(cbind(d, votes))
  saveRDS(out, sprintf("data/%s_umap.rds", key), compress = "xz")
  message(sprintf("%s  %d members (%d placed)  %d votes, %d final, %d%% with a policy area  photo %d%%",
                  key, nrow(d), length(placed), nrow(rc), sum(rc$final_vote),
                  round(100 * mean(!is.na(rc$main_policy_name))), round(100 * mean(!is.na(d$Photo)))))
  rc[, Key := key]
  rc[]
}

main <- function() {
  keys <- commandArgs(TRUE)
  if (!length(keys)) keys <- c(paste0("H", rev(CONGRESSES)), paste0("S", CONGRESSES))
  legislators <- read_legislators()
  bills <- fread(file.path(CACHE, "bills.csv"))[, bill := paste0(type, number)]
  setkey(unique(bills, by = c("congress", "bill")), congress, bill) -> bills
  activity <- fread(file.path(CACHE, "activity.csv"))
  meta <- parallel::mclapply(keys, function(k) tryCatch(build_term(k, legislators, bills, activity),
                             error = function(e) structure(conditionMessage(e), class = "failed")),
                             mc.cores = 8, mc.preschedule = FALSE)
  bad <- vapply(meta, inherits, NA, "failed")
  if (any(bad)) stop(paste(keys[bad], unlist(meta[bad]), sep = ": ", collapse = "\n"))
  meta <- rbindlist(meta)
  old <- "data/votes_meta.rds"
  if (file.exists(old)) meta <- rbind(as.data.table(readRDS(old))[!Key %in% keys], meta)
  setorder(meta, Key, Vote_ID)
  saveRDS(as.data.frame(meta), old, compress = "xz")
}

if (!interactive()) main()
