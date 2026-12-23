source(proj_path("R/mca_specific.R"))
source(proj_path("R/scaling.R"))

votes <- data.frame(X1 = c(1L, 1L, 2L, 0L), X2 = c(1L, 2L, 2L, 1L), X3 = c(4L, 1L, 2L, 1L))

test_that("distance counts only votes both members cast", {
  d <- vote_distance(votes)
  expect_equal(d[1, 2], 1 / 2)      # X3 missed by member 1
  expect_equal(d[1, 3], 1)
  expect_equal(d[1, 4], 0)          # only X2 in common
  expect_true(isSymmetric(unname(d)))
})

test_that("a map is turned, never stretched", {
  set.seed(1); xy <- matrix(rnorm(80), 40); pos <- -xy[, 2] + rnorm(40, sd = .1)
  turned <- face_right(xy, pos)
  expect_equal(as.numeric(dist(turned)), as.numeric(dist(xy)))
  expect_gt(cor(turned[, 1], pos), 0.9)
})

test_that("HDBSCAN looks inside each party when the parties sit side by side", {
  set.seed(1)
  blob <- function(x, y, n = 25) cbind(rnorm(n, x, .03), rnorm(n, y, .03))
  xy <- rbind(blob(0, 0), blob(0.3, 1), blob(5, 0), blob(5.3, 1))
  expect_equal(length(setdiff(unique(hdbscan_by_side(xy, 8)), 0)), 4)
  one <- rbind(blob(0, 0), blob(5, 0))
  expect_equal(length(setdiff(unique(hdbscan_by_side(one, 8)), 0)), 2)
})

test_that("each party gets its own side", {
  caucus <- c(rep("Democrat", 12), rep("Republican", 12), NA)
  xy <- inside_party(caucus, function(r) cbind(rnorm(length(r)), rnorm(length(r))))
  expect_lt(max(xy[1:12, 1]), min(xy[13:24, 1]))
  expect_true(all(is.na(xy[25, ])))
})
