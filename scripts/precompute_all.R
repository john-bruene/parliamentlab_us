#!/usr/bin/env Rscript
#
# Everything the app would otherwise work out while a visitor waits. The
# counterpart of the EU version's script of the same name.
#
#   data/<key>_best_clusters.rds   recommended clustering for each term
#   data/best_defaults.rds         how many groups, and how well they hold up
#   data/trend.rds                 party medians per term, for the trend chart
#   data/careers.rds               every member's position term by term
#   data/states.rds                state outlines, Alaska and Hawaii moved in
#
# How the number of groups is chosen. UMAP + HDBSCAN, the EU version's recipe,
# finds two clusters in almost every Congress: the parties. K-Means on the
# published Nokken-Poole scores splits inside them. For 4 to 8 groups we rerun
# it on 100 resampled chambers and measure how much of each group comes back
# (Jaccard; Hennig 2007). The largest number that averages at least 0.80, with
# no single group under 0.60, wins. If none passes, the most stable one does.
#
# Run after build_app_data.R. About half a minute.

invisible(Sys.setlocale("LC_CTYPE", "en_US.UTF-8"))
suppressPackageStartupMessages({ library(data.table); library(sf) })
source("R/members.R")

KS <- 4:8
N_BOOT <- 100

keys <- sub("_umap.rds", "", list.files("data", "^[HS][0-9]+_umap.rds$"))
stopifnot(length(keys) == 26)

recovery <- function(X, cl, k) {
  J <- vapply(seq_len(N_BOOT), function(b) {
    i <- sample.int(nrow(X), replace = TRUE)
    again <- kmeans(X[i, ], k, nstart = 10, iter.max = 50)$cluster
    vapply(seq_len(k), function(g) {
      mine <- unique(i[cl[i] == g])
      if (!length(mine)) return(NA_real_)
      max(vapply(seq_len(k), function(h) {
        theirs <- unique(i[again == h])
        length(intersect(mine, theirs)) / length(union(mine, theirs))
      }, 0))
    }, 0)
  }, numeric(k))
  rowMeans(J, na.rm = TRUE)
}

one_term <- function(key) {
  d <- member_frame(readRDS(sprintf("data/%s_umap.rds", key)))
  d <- d[!is.na(d$NP1) & !is.na(d$NP2) & d$Coverage >= 0.25, ]
  X <- as.matrix(d[, c("NP1", "NP2")])
  set.seed(123)
  runs <- lapply(KS, function(k) {
    cl <- kmeans(X, k, nstart = 50, iter.max = 50)$cluster
    r <- recovery(X, cl, k)
    sil <- mean(cluster::silhouette(cl, dist(X))[, 3])
    list(k = k, cl = cl, mean = mean(r), min = min(r), sil = sil)
  })
  ok <- vapply(runs, function(r) r$mean >= 0.80 && r$min >= 0.60, NA)
  best <- if (any(ok)) runs[[max(which(ok))]] else runs[[which.max(vapply(runs, `[[`, 0, "mean"))]]
  d$Cluster <- left_to_right(best$cl, d$NP1)
  saveRDS(d, sprintf("data/%s_best_clusters.rds", key), compress = "xz")
  data.frame(key = key, method = "K-Means", mapping = "NOMINATE", k = best$k,
             recovery = round(best$mean, 2), weakest = round(best$min, 2),
             silhouette = round(best$sil, 2), passed = any(ok))
}

defaults <- do.call(rbind, parallel::mclapply(keys, one_term, mc.cores = 8, mc.preschedule = FALSE))
rownames(defaults) <- defaults$key
saveRDS(defaults, "data/best_defaults.rds")
print(defaults, row.names = FALSE)

# ── Careers and trend ──
all <- rbindlist(lapply(keys, function(k) {
  d <- as.data.table(readRDS(sprintf("data/%s_umap.rds", k)))
  d[, .(Key = k, Chamber = if (startsWith(k, "H")) "House" else "Senate",
        Congress = as.integer(substring(k, 2)), bioguide, Party, Caucus, Coverage,
        NP1, DW1, loyalty_score)]
}))
all[, Year := 1789L + 2L * (Congress - 1L)]
saveRDS(as.data.frame(all[!is.na(NP1) & Coverage >= 0.25, .(bioguide, Chamber, Congress, Year, Party, NP1, DW1, loyalty_score)]),
        "data/careers.rds", compress = "xz")
trend <- melt(all[Coverage >= 0.25 & Caucus %in% c("Democrat", "Republican")],
              measure.vars = c("NP1", "DW1"), variable.name = "Score", value.name = "v")[
  , .(median = median(v, na.rm = TRUE), lo = quantile(v, .1, na.rm = TRUE), hi = quantile(v, .9, na.rm = TRUE)),
  by = .(Chamber, Congress, Year, Party = Caucus, Score)]
saveRDS(as.data.frame(trend), "data/trend.rds")

# ── Map ──
tmp <- tempfile(); dir.create(tmp)
utils::unzip(".data_cache/bio/states.zip", exdir = tmp)
s <- st_read(list.files(tmp, "shp$", full.names = TRUE), quiet = TRUE)
s <- st_transform(s[s$STUSPS %in% state.abb, c("NAME", "STUSPS")], 5070)
move <- function(g, scale, to) (g - st_centroid(st_union(g))) * scale + to
for (st in list(list("AK", 0.35, c(-1900000, 500000)), list("HI", 1, c(-1000000, 450000)))) {
  i <- s$STUSPS == st[[1]]
  st_geometry(s)[i] <- st_set_crs(move(st_geometry(s)[i], st[[2]], st[[3]]), 5070)
}
names(s)[1:2] <- c("State", "StateCode")
saveRDS(s, "data/states.rds")
