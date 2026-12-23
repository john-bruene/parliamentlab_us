# Every lookup in server.R keys on a string the data must spell identically,
# and a miss never errors: a party turns grey, a state drops off the map. These
# tests make such a miss loud.

source(proj_path("R/members.R"))
source(proj_path("R/politicians.R"))
states <- readRDS(proj_path("data/states.rds"))
meta   <- readRDS(proj_path("data/votes_meta.rds"))

test_that("every term has a full chamber and one row per person", {
  for (k in KEYS) {
    d <- terms[[k]]
    seats <- if (startsWith(k, "H")) 435 else 100
    expect_gte(nrow(d), seats)
    expect_lte(nrow(d), seats * 1.12)
    expect_false(anyDuplicated(d$bioguide) > 0, info = k)
    expect_false(anyDuplicated(d$FullName) > 0, info = k)   # the search box keys on names
  }
})

test_that("parties, states and flags are spelled the way the app looks them up", {
  for (k in KEYS) {
    d <- terms[[k]]
    expect_true(all(d$Party %in% names(PARTY_COLORS)), info = k)
    expect_true(all(d$State %in% states$State), info = k)
    expect_true(all(d$Gender %in% c("M", "F")), info = k)
    expect_equal(length(unique(d$State)), 50, info = k)
  }
  expect_true(all(file.exists(proj_path("www/state_flags", paste0(tolower(states$StateCode), ".png")))))
})

test_that("vote codes are 0 to 4 and every vote has a description", {
  for (k in KEYS) {
    d <- terms[[k]]
    x <- grep("^X[0-9]+$", names(d), value = TRUE)
    expect_true(all(vapply(d[x], function(v) is.integer(v) && all(v %in% 0:4), NA)), info = k)
    expect_setequal(x, paste0("X", meta$Vote_ID[meta$Key == k]))
  }
})

test_that("indices stay inside their ranges", {
  for (k in KEYS) {
    d <- terms[[k]]
    inside <- function(v, lo, hi) all(is.na(v) | (v >= lo & v <= hi))
    expect_true(inside(d$Attendance_Score, 0, 1), info = k)
    expect_true(inside(d$loyalty_score, 0, 1), info = k)
    expect_true(inside(d$Winning_Score, -1, 1), info = k)
    expect_true(inside(d$NP1, -1, 1), info = k)
    expect_true(inside(d$Age_At_Start, 25, 100), info = k)
    expect_false(anyNA(d$Activity_Index), info = k)
  }
})

test_that("indices reproduce from the raw votes", {
  d <- terms$S119
  V <- as.matrix(d[grep("^X[0-9]+$", names(d))])
  expect_equal(d$Attendance_Score, unname(rowSums(V >= 1 & V <= 3) / rowSums(V > 0)))
  i <- which(d$FullName == "Rand Paul")
  gop <- d$Caucus == "Republican"
  line <- apply(V[gop, ], 2, function(v) { y <- sum(v == 1); n <- sum(v == 2); if (y > n) 1 else if (n > y) 2 else NA })
  mine <- V[i, ]; voted <- mine %in% 1:2 & !is.na(line)
  expect_equal(d$loyalty_score[i], mean(mine[voted] == line[voted]))
})

test_that("our tallies match the official ones", {
  # Voteview counts the Vice President and paired votes slightly differently in
  # places, so allow a small difference on a small share of votes.
  for (k in c("H119", "S119", "H107")) {
    d <- terms[[k]]; m <- meta[meta$Key == k, ]
    yea <- colSums(d[paste0("X", m$Vote_ID)] == 1)
    expect_gt(mean(abs(yea - m$yea) <= 1), 0.98)
  }
})

test_that("recommended clusters are numbered from left to right and stay inside a party", {
  best <- readRDS(proj_path("data/best_defaults.rds"))
  expect_setequal(best$key, KEYS)
  for (k in KEYS) {
    d <- readRDS(proj_path("data", paste0(k, "_best_clusters.rds")))
    expect_equal(nlevels(d$Cluster), best[k, "k"], info = k)
    centre <- tapply(d$NP1, d$Cluster, median)
    expect_false(is.unsorted(centre), info = k)
    purity <- tapply(d$Caucus == "Republican", d$Cluster, function(v) max(mean(v), 1 - mean(v)))
    expect_gt(min(purity), 0.85)
  }
})

test_that("cluster renumbering keeps groups together and leaves outliers at 0", {
  cl <- c(2, 2, 1, 1, 0); pos <- c(-1, -0.8, 0.5, 0.7, 0)
  expect_equal(as.character(left_to_right(cl, pos)), c("1", "1", "2", "2", "0"))
})
