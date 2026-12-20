#!/usr/bin/env Rscript
# Rebuild the background only when changing the projection or styling:
# Rscript --vanilla tools/visit-analysis/map.R --basemap assets/data/visit-world.png
# Daily refresh: Rscript --vanilla tools/visit-analysis/map.R GROUPS.csv OVERLAY.png
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L) stop("Expected --basemap or GROUPS.csv followed by OUTPUT.png")
Sys.umask("0077")
projection <- "+proj=robin +lon_0=0 +datum=WGS84 +units=m +no_defs"
xy <- function(lon, lat) {
    points <- sf::st_as_sf(data.frame(lon, lat), coords = c("lon", "lat"), crs = 4326)
    sf::st_coordinates(sf::st_transform(points, projection)) / 1e6
}

background <- function() {
    # Natural Earth 1:110m, distributed with rnaturalearthdata.
    countries <- rnaturalearth::ne_countries(scale = 110)
    land <- sf::st_geometry(countries[countries$continent != "Antarctica", ])
    for (lon in seq(-180, 180, 30)) lines(xy(lon, -70:85), col = "#E3EBF0", lwd = .8)
    for (lat in seq(-60, 80, 20)) lines(xy(-180:180, lat), col = "#E3EBF0", lwd = .8)
    plot(sf::st_transform(land, projection) / 1e6, add = TRUE,
         col = "#CFDEE7", border = "white", lwd = .85)
}

markers <- function(path) {
    d <- read.csv(path)
    if (!identical(names(d), c("lat", "lon", "visits"))) stop("Unexpected map columns")
    if (!nrow(d)) return(invisible(NULL))
    if (!all(vapply(d, is.numeric, logical(1))) ||
        any(!is.finite(as.matrix(d))) || any(abs(d$lat) > 90 | abs(d$lon) > 180) ||
        any(d$visits < 1 | d$visits != floor(d$visits))) stop("Invalid map groups")
    d <- d[order(-d$visits), ]
    p <- xy(d$lon, d$lat)
    # Scale all radii together as traffic grows to keep area proportional.
    radius <- .11 * sqrt(d$visits) * min(1, sqrt(60 / max(d$visits)))
    # The preview crops the polar caps. Keep exceptional points on the frame.
    p[, 2] <- pmin(7.9, pmax(-6.45, p[, 2]))
    symbols(p, circles = radius, inches = FALSE, add = TRUE, fg = "white",
            bg = adjustcolor("#CA471C", .84), lwd = 1.1)
}

base <- args[1] == "--basemap"
png(args[2], type = "cairo", width = 2048, height = 858, res = 146,
    bg = if (base) "#F5F9FB" else "transparent")
par(mar = rep(0, 4), xaxs = "i", yaxs = "i")
plot.new()
plot.window(xlim = c(-17.12, 17.12), ylim = c(-6.45, 7.9), asp = 1)
if (base) background() else markers(args[1])
invisible(dev.off())
