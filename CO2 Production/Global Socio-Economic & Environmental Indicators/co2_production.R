# Run with Rscript from CO2 Production, or put this script beside the three CSVs.
# Packages for the figures: ggplot2, ragg, maps and scales.
# See sources.R for data provenance and race.R for the animation.
if (!file.exists("world.csv") && file.exists("../world.csv")) setwd("..")
panel <- read.csv("country-years.csv", fileEncoding = "UTF-8")
world <- read.csv("world.csv")
land <- read.csv("land.csv")
stopifnot(identical(world$Year, 1990:2021), identical(land$Year, 1850:2022),
          abs(mean(land$AnomalyC[land$Year %in% 1901:2000])) < 1e-8,
          !anyNA(panel), all(table(panel$ISO3, panel$Year) == 1),
          identical(sort(unique(panel$Year)), 1990:2021))
panel$Group <- factor(panel$Group, levels = c("Low", "Medium", "High", "Very High"))
by_id <- function(year) {
  d <- subset(panel, Year == year)
  d[order(d$ISO3), ]
}
last <- by_id(2021)
first <- by_id(1990)
stopifnot(nrow(last) == 186, identical(first$ISO3, last$ISO3), !anyNA(last))
last$Start <- first$PerCapita
last$Change <- last$PerCapita - last$Start
last$Rate <- last$Change / (2021 - 1990)
last$Mean <- as.numeric(tapply(panel$PerCapita, panel$ISO3, mean)[last$ISO3])
ranked <- last[order(-last$Mean), ]
write.csv(ranked[c("Country","ISO3","HDI","Group","Start","PerCapita","Mean","Change","Rate")],
          "country-summary.csv", row.names = FALSE)
print(head(ranked, 10))
print(head(last[order(-last$Rate), ], 5))
print(head(last[order(last$Rate), ], 5))
print(subset(last, ISO3 %in% c("USA", "CHN")))
print(c(lower = sum(last$Change < 0), higher = sum(last$Change > 0),
        lower_decade = sum(last$PerCapita < by_id(2011)$PerCapita)))
print(aggregate(PerCapita ~ Group, last, function(x) c(n = length(x), median = median(x))))
print(c(Pearson = cor(last$HDI, last$PerCapita),
        Spearman = cor(last$HDI, last$PerCapita, method = "spearman")))
print(world[c(1,30:32), ])
print(100 * diff(tail(world$Gigatonnes, 3)) / world$Gigatonnes[30:31])
print(aggregate(AnomalyC ~ I(Year >= 2013), subset(land, Year %in% c(1951:1960,2013:2022)), mean))
print(tail(land, 3))

# Illustrative trend extrapolations. Fit through the indicated year and
# evaluate at the actual target year. The benchmark repeats the last value.
trends <- function(d, target) {
  stopifnot(all(diff(d$Year) == 1))
  at <- data.frame(Year = target)
  cbind(Last = rep(tail(d$Value, 1), length(target)),
        Linear = predict(lm(Value ~ Year, d), at),
        Quadratic = predict(lm(Value ~ poly(Year, 2), d), at),
        Cubic = predict(lm(Value ~ poly(Year, 3), d), at))
}
carbon <- data.frame(Year = world$Year, Value = world$Gigatonnes)
temp <- data.frame(Year = land$Year, Value = land$AnomalyC)
recent <- subset(temp, Year >= 1971)
# Start with 15 years of training, then advance the origin one year at a
# time. Score the single observation five years ahead in each window.
assess <- function(d) {
  origins <- 15:(nrow(d) - 5)
  errors <- sapply(origins, function(i) {
    target <- d[i + 5, ]
    trends(d[1:i, ], target$Year)[1, ] - target$Value
  })
  rbind(RMSE = sqrt(rowMeans(errors^2)), Projection2050 = trends(d, 2050)[1, ])
}
print(assess(carbon))
print(assess(recent))
print(trends(temp, 2050))
print(trends(subset(carbon, Year <= 2019), 2050))
print(hatvalues(lm(Value ~ Year, data = carbon))[c(1, 2, 31, 32)])

library(ggplot2)
ink <- "#1D344D"
teal <- "#00756E"
berry <- "#B62F56"
blue <- "#32649B"
groups <- c("Low" = blue, "Medium" = teal, "High" = "#AD610A", "Very High" = berry)
theme_set(theme_minimal(base_size = 15) +
  theme(plot.title = element_text(size = 19, face = "bold", color = ink),
        plot.subtitle = element_text(color = "#475D70", size = 13, margin = margin(b = 12)),
        plot.margin = margin(10, 19, 10, 10), axis.text = element_text(color = ink),
        panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(color = "#DAE4EB"), axis.title = element_blank(),
        legend.position = "bottom", legend.title = element_blank()))
save_plot <- function(p, file, height = 4.55) {
  ggsave(file, p, device = ragg::agg_png, width = 8, height = height, dpi = 200, bg = "white")
}

# Match polygons by exact ISO lookup, preserving special territories. A prefix
# search would, for example, inadvertently assign Niger's value to Nigeria.
data("iso3166", package = "maps")
codes <- setNames(iso3166$a3, iso3166$mapname)
codes[c("Finland", "Norway", "UK")] <- c("FIN", "NOR", "GBR")
polys <- map_data("world")
key <- ifelse(is.na(polys$subregion), polys$region,
              paste(polys$region, polys$subregion, sep = ":"))
lookup <- function(k) {
  while (!(k %in% names(codes)) && grepl(":", k)) k <- sub(":[^:]*$", "", k)
  unname(codes[k])
}
keys <- unique(key)
polys$ISO3 <- vapply(keys, lookup, character(1))[match(key, keys)]
stopifnot(all(setdiff(last$ISO3, polys$ISO3) %in% "TUV"))
polys$Rate <- last$Rate[match(polys$ISO3, last$ISO3)]
map <- ggplot(polys, aes(long, lat, group = group)) +
  geom_polygon(aes(fill = Rate), colour = "white", linewidth = .1) +
  scale_fill_gradient2(low = "#114C94", mid = "#F7F4E9", high = "#B41737",
                       midpoint = 0, limits = c(-.6, .6), breaks = seq(-.6, .6, .3),
                       na.value = "#C4CBD2", guide = guide_colourbar(
                         barwidth = grid::unit(12, "cm"), barheight = grid::unit(.4, "cm"))) +
  coord_quickmap(ylim = c(-58, 85), expand = FALSE) +
  labs(title = "Where did emissions per person change?",
       subtitle = "1990–2021   /   Average annual change in tonnes of CO₂ per person") +
  theme(axis.text = element_blank(), panel.grid.major.y = element_blank(), legend.margin = margin(t = 5))
save_plot(map, "co2_map.png", 4.75)

p <- ggplot(world, aes(Year, Gigatonnes)) +
  geom_line(linewidth = 1.2, color = ink) + geom_point(color = teal, size = 2) +
  geom_point(data = subset(world, Year == 2020), size = 3, color = berry) +
  annotate("text", x = 2020, y = 34.3, label = "2020", color = berry, fontface = "bold") +
  scale_x_continuous(breaks = c(1990, 1995, 2000, 2005, 2010, 2015, 2021)) +
  labs(title = "Annual CO₂ emissions worldwide", subtitle = "Billions of tonnes from fossil fuels and industry")
save_plot(p, "World_CO2P.png")

p <- ggplot(last, aes(Group, PerCapita, color = Group)) +
  geom_boxplot(aes(fill = Group), width = .55, outlier.shape = NA, alpha = .12) +
  geom_point(position = position_jitter(width = .18, height = 0, seed = 42), size = 1.5, alpha = .7) +
  scale_fill_manual(values = groups) + scale_colour_manual(values = groups) +
  theme(legend.position = "none") +
  labs(title = "CO₂ emissions by HDI group in 2021", subtitle = "Tonnes per person")
save_plot(p, "boxplot.png")
save_plot(p + scale_y_log10(breaks = c(.03, .1, .3, 1, 3, 10, 30)) +
            labs(subtitle = "Tonnes per person   /   Logarithmic scale"), "boxplot_log.png")

p <- ggplot(last, aes(HDI, PerCapita)) +
  geom_point(aes(color = Group), size = 2.2, alpha = .82) +
  scale_colour_manual(values = groups) +
  labs(title = "HDI and CO₂ emissions in 2021",
       subtitle = "Tonnes per person by Human Development Index score", x = "HDI") +
  theme(axis.title.x = element_text(size = 13, color = ink, margin = margin(t = 6)))
save_plot(p, "corr.png", 5)

p <- ggplot(head(ranked, 10), aes(reorder(Country, Mean), Mean)) +
  geom_col(fill = teal, width = .67) +
  geom_text(aes(label = sprintf("%.2f", Mean)), hjust = -.15, size = 4.5, color = ink) +
  scale_y_continuous(limits = c(0, 55), expand = expansion(mult = 0)) +
  coord_flip() + theme(panel.grid.major.y = element_blank(), axis.text.x = element_blank()) +
  labs(title = "Ten highest annual averages, 1990–2021", subtitle = "Tonnes of CO₂ per person")
save_plot(p, "world_bar.png", 5.2)

p <- ggplot(temp, aes(Year, Value)) +
  geom_col(aes(fill = Value >= 0), width = 1, show.legend = FALSE) +
  scale_fill_manual(values = c(blue, berry)) +
  geom_hline(yintercept = 0, linewidth = .35, color = ink) +
  scale_x_continuous(breaks = c(seq(1850, 2000, 30), 2022)) +
  labs(title = "Annual temperature over land worldwide",
       subtitle = "Degrees Celsius above or below the 1901–2000 average")
save_plot(p, "avg_glob_temp.png")

illustrate <- function(x, title, units, file) {
  fit <- lm(Value ~ Year, data = x)
  y <- data.frame(Year = max(x$Year):2050)
  y$Value <- predict(fit, y)
  p <- ggplot(x, aes(Year, Value)) +
    geom_line(linewidth = .7, color = ink) +
    geom_point(size = 1.4, color = ink) +
    geom_line(aes(y = fitted(fit)), linewidth = 1, color = teal) +
    geom_line(data = y, linewidth = 1, linetype = 2, color = berry) +
    geom_point(data = tail(y, 1), color = berry, size = 2.5) +
    annotate("text", x = 2048, y = tail(y$Value, 1), label = sprintf("%.2f", tail(y$Value, 1)),
             size = 5, fontface = "bold", hjust = 1, vjust = -.45, color = berry) +
    scale_y_continuous(expand = expansion(mult = c(.05, .15))) +
    scale_x_continuous(breaks = seq(2050, min(x$Year), -10)) +
    labs(title = title, subtitle = units)
  save_plot(p, file)
}
illustrate(carbon, "Extending the 1990–2021 emissions trend", "Billions of tonnes of CO₂ per year", "linreg_pred.png")
illustrate(recent, "Extending the 1971–2022 temperature trend", "Land temperature in °C relative to 1901–2000", "temp_reg.png")
