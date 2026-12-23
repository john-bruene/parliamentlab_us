#!/usr/bin/env Rscript
#
# Adapt the EU version's graphics for Congress. Each picture is the original
# with only its European parts exchanged, so the two sites stay recognisably
# the same project.
#
# Usage: Rscript scripts/make_images.R <path to the EU version's www/ folder>

suppressPackageStartupMessages({ library(png); library(grid) })
source("R/parliament_local.R")

eu <- commandArgs(TRUE)[1]
stopifnot(dir.exists(eu))
flag <- readPNG("www/us_flag.png")

# Open an image as a canvas measured in its own pixels, y pointing down.
edit <- function(src, dest, draw, crop = NULL, scale = 1) {
  img <- readPNG(file.path(eu, src))
  if (!is.null(crop)) img <- img[crop[1]:crop[2], , ]
  h <- nrow(img); w <- ncol(img)
  ragg::agg_png(dest, width = w * scale, height = h * scale, units = "px", background = NA)
  pushViewport(viewport(xscale = c(0, w), yscale = c(h, 0)))
  grid.raster(img, width = 1, height = 1)
  draw(function(x) unit(x, "native"), w, h)
  invisible(dev.off())
}

# Hex sticker: the flag on the wall screen
edit("parliamentlab_hex.png", "www/parliamentlab_hex.png", function(u, w, h) {
  grid.rect(u(364), u(124), unit(108 / w, "npc"), unit(73 / h, "npc"), gp = gpar(fill = "#0d1420", col = NA))
  grid.raster(flag, u(364), u(124), width = unit(106 / w, "npc"), height = unit(57 / h, "npc"))
  grid.rect(u(364), u(124), unit(106 / w, "npc"), unit(57 / h, "npc"), gp = gpar(fill = "#00000040", col = NA))
})
invisible(file.copy("www/parliamentlab_hex.png", "docs/parliamentlab_hex.png", overwrite = TRUE))

# Headline picture of Step 5: the cluster cards, above the panel that carries
# the European Parliament's logo and name
edit("Firefly.png", "www/Firefly.png", crop = c(1, 452), draw = function(u, w, h) {
  grid.circle(u(238), u(128), r = unit(24 / h, "npc"), gp = gpar(fill = "#14284f", col = "#e8dfc4", lwd = 3))
  a <- seq(pi / 2, by = pi / 5, length.out = 10); r <- rep(c(15, 6), 5)
  grid.polygon(u(238 + r * cos(a)), u(128 - r * sin(a)), gp = gpar(fill = "#f3ead0", col = NA))
})

# Pipeline chart: the first box says which years
edit("pipeline5.png", "www/pipeline5.png", scale = 0.7, draw = function(u, w, h) {
  grid.rect(u(213), u(840), unit(270 / w, "npc"), unit(215 / h, "npc"), gp = gpar(fill = "#d1d1d1", col = NA))
  grid.text("Congress\n2001 to\n2026", u(213), u(840),
            gp = gpar(fontfamily = "STIX Two Text", fontsize = 40 * 0.98, lineheight = 1.05))
})

# How-to panels: there is no DWNOMINATE run here, Voteview publishes the scores
edit("explanation.png", "www/explanation.png", scale = 0.5, draw = function(u, w, h) {
  grid.rect(u(2880), u(1512), unit(460 / w, "npc"), unit(150 / h, "npc"), gp = gpar(fill = "#fafafa", col = NA))
})

# Chamber logo for the front page: the 435 seats and the flag
seats <- parliament_data_local(data.frame(i = 1:435, one = 1), 9, party_seats = rep(1, 435))
ragg::agg_png("www/congress_logo.png", width = 800, height = 520, units = "px", background = NA)
pushViewport(viewport(xscale = c(-10, 10), yscale = c(-3, 10)))
grid.circle(unit(seats$x, "native"), unit(seats$y, "native"), r = unit(6.5, "bigpts"), gp = gpar(fill = "#7d8794", col = NA))
grid.rect(unit(0.62, "npc") + unit(0.17, "npc"), unit(0.22, "npc"), unit(0.40, "npc"), unit(0.36, "npc"), gp = gpar(fill = "white", col = NA))
grid.raster(flag, unit(0.79, "npc"), unit(0.21, "npc"), width = unit(0.38, "npc"))
invisible(dev.off())
