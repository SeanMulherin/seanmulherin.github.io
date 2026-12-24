# Run Rscript race.R beside country-years.csv. Requires ragg and FFmpeg with libx264.
d <- read.csv("country-years.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8")
years <- sort(unique(d$Year))
stopifnot(identical(years, 1990:2021), all(table(d$ISO3, d$Year) == 1),
          all(is.finite(d$PerCapita)), all(d$PerCapita >= 0))
n <- length(unique(d$ISO3))
# Order by the underlying numbers, breaking exact ties alphabetically.
leaders <- lapply(years, function(year) {
  a <- d[d$Year == year, c("ISO3", "Country", "PerCapita")]
  a <- a[order(-a$PerCapita, a$Country), ][1:10, ]
  rownames(a) <- a$ISO3
  a$rank <- 1:10
  a
})

width <- 1280
height <- 860
fps <- 20
ink <- "#1D344D"
teal <- "#00756E"
berry <- "#B62F56"
muted <- "#51667A"
axis_max <- 70 # Explicitly flag the single off-scale bar for Kuwait in 1991.

# Render the annual observations exactly. Intervening frames move the bars
# between ranks, with the numerical labels hidden until the next observation.
frame <- function(i, t = 0) {
  a <- leaders[[i]]
  year <- years[i]
  if (t > 0) {
    b <- leaders[[i + 1]]
    # Countries enter and leave at the lower edge of the chart.
    ids <- union(a$ISO3, b$ISO3)
    rank_at <- function(x) match(ids, x$ISO3, nomatch = 11L)
    at <- function(k) {
      rows <- d[d$Year == k, ]
      rows[match(ids, rows$ISO3), ]
    }
    a <- at(year)
    a$rank <- (1 - t) * rank_at(leaders[[i]]) + t * rank_at(b)
    a$PerCapita <- (1 - t) * a$PerCapita + t * at(year + 1)$PerCapita
    a <- a[order(a$rank, decreasing = TRUE), ]
  }
  plot.new()
  plot.window(xlim = c(0, width), ylim = c(height, 0), xaxs = "i", yaxs = "i")
  label <- function(x, y, value, size, color = ink, bold = FALSE, align = 0) {
    text(x, y, value, adj = c(align, .5), cex = size / 12,
         font = if (bold) 2 else 1, col = color)
  }
  label(30, 43, "CO₂ emissions per person", 45, bold = TRUE)
  label(31, 94, sprintf("Top 10 in the sample of %d  •  Metric tonnes per year", n), 28, muted)
  stamp <- if (t == 0) year else paste0(year, "–", year + 1)
  label(1250, 66, stamp, if (t == 0) 74 else 46, berry, TRUE, 1)
  rect(30, 126, 1250, 129, col = "#D9E3E9", border = NA)

  # Use the same horizontal scale every year. Show the full numerical value
  # for any bar extending beyond the display, with a visual break in the bar.
  left <- 382
  name_width <- max(strwidth(a$Country, cex = 28/12, font = 2))
  name_size <- 28 * min(1, (left - 94) / name_width)
  # During a pass, fade a lower label as it meets the one above. A country
  # leaving the top ten also fades before the label reaches the timeline.
  gap <- c(-diff(a$rank), 1)
  fade <- if (t == 0) rep(1, 10) else pmin(1, pmax(0, (gap - .4) * 3),
                                           pmax(0, (10.5 - a$rank) * 2))
  clip(0, width, 776, 136)
  for (j in seq_len(nrow(a))) {
    y <- 173 + (a$rank[j] - 1) * 63
    right <- left + (1130 - left) * min(a$PerCapita[j] / axis_max, 1)
    label(73, y, a$Country[j], name_size, adjustcolor(ink, alpha.f = fade[j]), TRUE)
    rect(left, y - 18, right, y + 18, col = teal, border = "white", lwd = 2)
    if (a$PerCapita[j] > axis_max) {
      segments(right - c(60, 44), y + 18, right - c(44, 28), y - 18,
               col = "white", lwd = 8, lend = "butt")
      if (t == 0) label(right - 90, y, "Bar ends at 70", 22, "white", TRUE, 1)
    }
    if (t == 0) {
      label(51, y, a$rank[j], 25, muted, align = 1)
      label(right + 15, y, sprintf("%.2f", a$PerCapita[j]), 27, bold = TRUE)
    }
  }

  clip(0, width, height, 0)
  timeline <- function(x) 62 + (x - min(years)) * 1156 / diff(range(years))
  ticks <- c(1990, 2000, 2010, 2021)
  rect(62, 791, 1218, 797, col = "#D9E3E9", border = NA)
  x <- timeline(year + t)
  rect(62, 791, x, 797, col = berry, border = NA)
  points(x, 794, pch = 16, cex = 1.8, col = berry)
  label(timeline(ticks), 828, ticks, 24, muted, align = .5)
}

render <- function() {
  capture <- ragg::agg_capture(width, height, res = 72, pointsize = 12)
  on.exit(dev.off())
  par(mar = rep(0, 4), family = "sans")
  # ragg's nativeRaster is packed RGBA in little-endian order.
  command <- sprintf(paste("ffmpeg -nostdin -loglevel error -y -f rawvideo -pix_fmt rgba",
    "-s %dx%d -r %d -i pipe:0 -an -c:v libx264 -crf 18 -preset fast",
    "-pix_fmt yuv420p -movflags +faststart co2_bar_race.mp4"), width, height, fps)
  out <- pipe(command, "wb")
  on.exit(close(out), add = TRUE)
  send <- function(repeats = 1) {
    pixels <- writeBin(as.integer(capture(native = TRUE)), raw(), endian = "little")
    for (r in seq_len(repeats)) writeBin(pixels, out)
  }
  for (i in seq_along(years)) {
    frame(i)
    send(if (i == 1) 40 else if (i == length(years) || i == 2) 60 else 17)
    if (i < length(years)) {
      for (step in 1:9) {
        frame(i, (1 - cos(pi * step / 10)) / 2)
        send()
      }
    }
  }
}
render()
