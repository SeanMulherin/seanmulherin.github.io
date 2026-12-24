# Run Rscript "Modeling Eth.R" in the folder containing Updated_ETH.csv.
# Packages: gam (1.22-8), ggplot2, scales, ragg. No data downloads required.
library(gam)
library(ggplot2)

raw <- read.csv("Updated_ETH.csv", fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
prices <- data.frame(Date = as.Date(raw$Date, "%m/%d/%Y"),
                     Price = as.numeric(gsub(",", "", raw$Price)))
# We need the price even when the trading volume is missing.
origin <- min(prices$Date)
start <- as.Date("2017-07-01")
end <- as.Date("2023-12-13")
target <- as.Date("2030-01-01")
day_number <- function(date, first = origin) as.integer(date - first) + 1L
eth <- subset(prices, Date >= start & Date <= end)
eth <- eth[order(eth$Date), ]
eth$Day <- day_number(eth$Date)
stopifnot(origin == as.Date("2016-03-10"), all(eth$Price > 0),
          isTRUE(all.equal(eth$Date, seq(start, end, by = "day"))))

# Use the same spline complexity for all fits. It's deliberately quite flexible.
fit_models <- function(d) {
  list("Linear" = lm(Price ~ Day, data = d),
       "Quadratic" = lm(Price ~ poly(Day, 2), data = d),
       "Cubic" = lm(Price ~ poly(Day, 3), data = d),
       "Logarithmic" = lm(Price ~ log(Day), data = d),
       "Power law" = lm(log(Price) ~ log(Day), data = d),
       "GAM" = gam(Price ~ s(Day, df = 172), data = d),
       "Last price" = tail(d$Price, 1))
}

# Exponentiate the fitted log price directly. This gives a price on the
# original scale, with no additional correction for the mean on that scale.
forecast <- function(models, days) {
  sapply(names(models), function(name) {
    if (name == "Last price") return(rep(models[[name]], length(days)))
    y <- as.numeric(predict(models[[name]], newdata = data.frame(Day = days)))
    if (name == "Power law") exp(y) else y
  })
}

n <- nrow(eth)
cutoff <- floor(0.8 * n)
h <- n - cutoff
evaluate <- function(d, i) {
  training <- d[seq_len(i), ]
  validation <- d[i + seq_len(h), ]
  preds <- forecast(fit_models(training), validation$Day)
  mse <- colMeans((preds - validation$Price)^2)
  scores <- data.frame(Model = names(mse), Through = training$Date[i],
                       Start = validation$Date[1], End = validation$Date[h],
                       MSE = unname(mse), RMSE = sqrt(unname(mse)))
  list(scores = scores[order(mse), ], preds = preds)
}

# Each origin uses only prices available at that point. Keep the horizon
# fixed and move the cutoff back by 472 days at a time.
latest <- evaluate(eth, cutoff)
earlier <- lapply(cutoff - (3:1) * h, function(i) evaluate(eth, i)$scores)
scores <- do.call(rbind, c(earlier, list(latest$scores)))
write.csv(scores, "validation.csv", row.names = FALSE)
print(scores, digits = 10, row.names = FALSE)

# Choose by the final validation window, then refit through December 13.
winner <- latest$scores$Model[1]
full <- fit_models(eth)
fits <- forecast(full, eth$Day)
future <- seq(end, target, by = "day")
projection <- forecast(full, day_number(future))[, winner]
r2 <- 1 - sum((eth$Price - fits[, "GAM"])^2) / sum((eth$Price - mean(eth$Price))^2)
print(c(n = n, training = cutoff, validation = h, last.training = eth$Price[cutoff],
        negative.log.fits = sum(fits[, "Logarithmic"] < 0), GAM.R2 = r2,
        target.day = day_number(target), estimate = tail(projection, 1)), digits = 10)
print(coef(full[["Power law"]]), digits = 10)

# Same prices and cutoff, different Day 1. Log(Day) depends on this choice.
shifted <- transform(eth, Day = day_number(Date, start))
alternate <- evaluate(shifted, cutoff)$scores
alt.winner <- alternate$Model[1]
alt.estimate <- forecast(fit_models(shifted), day_number(target, start))[[alt.winner]]
print(alternate, digits = 10, row.names = FALSE)
print(alt.estimate, digits = 10)

# Figures. Keep the same vertical scale across historical fits so the
# curvature of one model can be compared with that of another.
ink <- "#1D344D"
teal <- "#00756E"
berry <- "#B62F56"
gold <- "#97500F"
usd <- scales::label_dollar(accuracy = 1)
cents <- scales::label_dollar(accuracy = 0.01)
chart <- function(title, series, colors, breaks, labels = "%Y") {
  ggplot(series, aes(Date, Price, color = Series)) +
    geom_hline(yintercept = 0, colour = "#A9B7C0", linewidth = 0.45) +
    geom_line(linewidth = 0.65) +
    scale_color_manual(values = colors, breaks = names(colors)) +
    scale_y_continuous(labels = usd, expand = expansion(mult = c(.03, .06))) +
    scale_x_date(breaks = breaks, date_labels = labels, expand = expansion(mult = .025)) +
    labs(title = title, x = NULL, y = NULL, color = NULL) +
    theme_minimal(base_size = 15) +
    theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
          panel.grid.major.y = element_line(color = "#DDE5EB"),
          axis.text = element_text(color = ink), axis.text.x = element_text(margin = margin(t = 7)),
          plot.title = element_text(face = "bold", color = ink, size = 19),
          plot.margin = margin(12, 20, 10, 12), legend.position = "top",
          legend.justification = "left", legend.margin = margin(0, 0, 4, 0),
          legend.text = element_text(color = ink), legend.key.width = grid::unit(1.15, "cm"))
}
save_chart <- function(p, file) {
  ggsave(file, plot = p, device = ragg::agg_png, width = 8, height = 4.65,
         units = "in", dpi = 200, bg = "white")
}
history <- data.frame(Date = eth$Date, Price = eth$Price, Series = "ETH")
years <- as.Date(paste0(2018:2023, "-01-01"))
overview <- chart("Daily price of ether in U.S. dollars", history, c(ETH = ink), years) +
  guides(color = "none") +
  geom_area(fill = "#D9EFEB", color = NA, alpha = .65) +
  geom_line(linewidth = .65) +
  geom_point(data = tail(history, 1), color = berry, size = 2.5) +
  annotate("text", x = end, y = eth$Price[n] + 390, label = cents(eth$Price[n]),
           hjust = 1, color = berry, fontface = "bold", size = 5.5)
save_chart(overview, "all together.png")

files <- c("Linear" = "linear.png", "Quadratic" = "quadratic.png", "Cubic" = "cubic.png",
           "Logarithmic" = "logarithmic.png", "Power law" = "power-law.png", "GAM" = "gam.png")
for (name in names(files)) {
  title <- switch(name, "Power law" = "Power-law regression", "GAM" = "GAM with a smoothing spline",
                  paste(name, "regression"))
  p <- chart(title, history, c(ETH = ink, Fitted = berry), years) +
    geom_line(data = data.frame(Date = eth$Date, Price = fits[, name], Series = "Fitted"),
              linewidth = 1, alpha = .92) +
    expand_limits(y = c(-500, 5000))
  save_chart(p, files[[name]])
}

observed <- history[(cutoff + 1):n, ]
validation_plot <- chart("The next 472 days", observed,
                         c(ETH = ink, "Power law" = teal, "Last price" = gold),
                         seq(as.Date("2022-09-01"), end, by = "4 months"), "%b %Y") +
  geom_line(data = transform(observed, Price = latest$preds[, "Power law"], Series = "Power law"),
            linewidth = 1.2) +
  geom_line(data = transform(observed, Price = latest$preds[, "Last price"], Series = "Last price"),
            linewidth = 1, linetype = 2)
save_chart(validation_plot, "all crazy.png")

# The solid fit and dashed projection meet at the fitted value on the last
# observed date. Use the actual target date for both the point and its label.
last <- tail(projection, 1)
result <- chart(paste(winner, "through January 1, 2030"), history,
                c(ETH = ink, Fitted = teal, Projected = berry),
                as.Date(paste0(seq(2018, 2030, 2), "-01-01"))) +
  geom_line(data = transform(history, Price = fits[, winner], Series = "Fitted"), linewidth = 1) +
  geom_line(data = data.frame(Date = future, Price = projection, Series = "Projected"),
            linewidth = 1.1, linetype = 2) +
  geom_point(data = data.frame(Date = target, Price = last, Series = "Projected"),
             size = 2.5, show.legend = FALSE) +
  annotate("text", x = target, y = last + 400, hjust = 1, label = cents(last),
           color = berry, fontface = "bold", size = 5.5)
save_chart(result, "projection.png")
