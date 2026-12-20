#!/usr/bin/env Rscript
# Input stays private. The published JSON contains only daily aggregates.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 3L) stop("Usage: fit.R INPUT.csv OUTPUT.json CUTOFF_DATE")
tz <- "America/Los_Angeles"
cutoff <- as.Date(args[3], format = "%Y-%m-%d")
if (is.na(cutoff) || as.character(cutoff) != args[3]) stop("Invalid cutoff date")
midnight <- function(date) as.numeric(as.POSIXct(as.character(date), tz = tz))
raw <- read.csv(args[1], colClasses = "character")
if (!identical(names(raw), "visited_at") || nrow(raw) < 2L) stop("Incomplete input")
events <- as.numeric(as.POSIXct(raw$visited_at, tz = "UTC", format = "%Y-%m-%dT%H:%M:%OSZ"))
if (any(!is.finite(events)) || is.unsorted(events) || max(events) >= midnight(cutoff)) {
    stop("Invalid timestamps, ordering or cutoff")
}

# Start exposure at the first pageview. Resolve each midnight separately so
# spring and fall transitions contribute 23 and 25 hours, respectively.
first <- as.Date(as.POSIXct(events[1], origin = "1970-01-01", tz = tz), tz = tz)
dates <- seq(first, cutoff - 1L, by = "day")
edges <- c(events[1], midnight(dates + 1L))
bins <- findInterval(events, edges)
actual <- tabulate(bins, nbins = length(dates))
stopifnot(sum(actual) == length(events), all(diff(edges) > 0))
x <- (events - events[1]) / 3600
width <- diff(edges) / 3600
remaining <- (edges[bins + 1L] - events) / 3600
H <- sum(width)

# Continuous exponential Hawkes process with no prehistory:
# lambda(t) = mu + eta * beta * sum_{ti<t} exp(-beta * (t-ti)).
# Equal recorded times share the same left-limit intensity.
fit <- function(times, horizon) {
    if (!length(times)) return(c(0, 0, 1))
    if (length(times) == 1L) return(c(1 / horizon, 0, 1))
    groups <- rle(times)
    gaps <- diff(groups$values)
    n <- groups$lengths
    tail_time <- horizon - groups$values
    loss <- function(par) {
        mu <- exp(par[1])
        eta <- par[2]
        beta <- exp(par[3])
        decay <- exp(-beta * gaps)
        state <- numeric(length(n))
        for (j in seq_along(gaps)) state[j + 1L] <- (state[j] + n[j]) * decay[j]
        integral <- mu * horizon + eta * sum(n * -expm1(-beta * tail_time))
        integral - sum(n * log(mu + eta * beta * state))
    }
    starts <- c(1/3600, 10/3600, 1/60, 1/6, 1, 6, 24, 240)
    fits <- lapply(starts, function(delay) {
        optim(c(log(length(times) / horizon), .15, -log(delay)), loss,
              method = "L-BFGS-B", lower = c(-15, 0, -log(720)),
              upper = c(5, .999, log(36000)), control = list(maxit = 1000, factr = 1e5))
    })
    ok <- Filter(function(f) f$convergence == 0 && is.finite(f$value), fits)
    if (!length(ok)) stop("Hawkes optimization failed")
    p <- ok[[which.min(vapply(ok, function(f) f$value, 0))]]$par
    c(exp(p[1]), p[2], exp(p[3]))
}

# Integrate the rate on the original observed history. During a day each
# earlier event's residual contribution decays, and each new event adds 1
# to the state. The loss of state over the day gives the integrated kernel.
daily_counts <- function(p) {
    decay <- exp(-p[3] * width)
    residual <- numeric(length(width))
    residual[unique(bins)] <- rowsum(exp(-p[3] * remaining), bins, reorder = FALSE)[, 1]
    state <- numeric(length(width) + 1L)
    for (j in seq_along(width)) state[j + 1L] <- state[j] * decay[j] + residual[j]
    p[1] * width + p[2] * (actual - diff(state))
}

par_hat <- fit(x, H)
fitted <- daily_counts(par_hat)
total <- par_hat[1] * H + par_hat[2] * sum(-expm1(-par_hat[3] * (H - x)))
stopifnot(all(is.finite(fitted)), all(fitted >= 0), abs(sum(fitted) - total) < 1e-6)
rmse <- sqrt(mean((actual - fitted)^2))

# Parametric bootstrap by Poisson immigration and recursive offspring.
# Simulate first, so scheduling the independent refits cannot affect the RNG.
simulate_history <- function() {
    generation <- runif(rpois(1, par_hat[1] * H), 0, H)
    events <- generation
    while (length(generation)) {
        parents <- rep(generation, rpois(length(generation), par_hat[2]))
        offspring <- parents + rexp(length(parents), par_hat[3])
        generation <- offspring[offspring < H]
        events <- c(events, generation)
    }
    sort(events)
}
set.seed(20261220)
samples <- replicate(2000L, simulate_history(), simplify = FALSE)
refits <- parallel::mclapply(samples, fit, horizon = H, mc.set.seed = FALSE,
                             mc.cores = if (.Platform$OS.type == "unix") 2L else 1L)
if (!all(vapply(refits, function(p) is.numeric(p) && length(p) == 3L && all(is.finite(p)), TRUE))) {
    stop("Incomplete bootstrap")
}
# Re-evaluate every refit on the observed history for pointwise confidence
# intervals on the fitted daily counts.
boot <- vapply(refits, daily_counts, numeric(length(dates)))
dim(boot) <- c(length(dates), length(refits))
stopifnot(all(is.finite(boot)), all(boot >= 0))
limits <- apply(boot, 1L, quantile, probs = c(.025, .975))
history <- data.frame(date = as.character(dates), actual, fitted,
                      lower = limits[1, ], upper = limits[2, ])
result <- list(asOf = as.character(tail(dates, 1L)), count = sum(actual),
               rmse = rmse, history = history)
jsonlite::write_json(result, args[2], auto_unbox = TRUE, digits = 10)
message(sprintf("%d views on %d dates through %s, RMSE %.4f, %d bootstrap refits",
                result$count, nrow(history), result$asOf, rmse, length(refits)))
