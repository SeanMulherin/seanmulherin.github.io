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
edges <- (edges - events[1]) / 3600
H <- max(edges)
N <- length(dates)

# lambda(t) = exp(B(t) %*% theta) + eta * beta * sum_{ti<t} exp(-beta * (t-ti)).
# Penalize second differences of theta, leaving eta and log(beta) unpenalized.
nseg <- 8L
knots <- (-3:(nseg+3))*H/nseg
B <- function(z) splines::splineDesign(knots,z,ord=4)
K <- nseg+3L
ii <- seq_len(K)
D <- diff(diag(K),differences=2)
P <- matrix(0,K+2,K+2)
P[ii,ii] <- crossprod(D)
# Integrate at Gauss-Legendre nodes, splitting at both knots and midnights.
j <- 1:11
M <- matrix(0,12,12)
M[cbind(j,j+1)] <- j/sqrt(4*j*j-1)
eg <- eigen(M+t(M),symmetric=TRUE)
br <- sort(unique(c(edges,knots[knots>0 & knots<H])))
half <- diff(br)/2
z <- as.vector(outer(half,1+eg$values,"*")+head(br,-1))
w <- as.vector(outer(half,2*eg$vectors[1,]^2))
G <- B(z)
day <- findInterval(z,edges)
stopifnot(abs(sum(w)-H)<1e-8)
# Invertible linear reparameterization to condition the optimizer for stiff penalties.
transformer <- function(lam) {
  F <- crossprod(G,G*w)*length(x)/H + lam*crossprod(D)
  T <- diag(K+2)
  T[ii,ii] <- backsolve(chol(F),diag(K))
  T[K+1,K+1] <- .04
  T[K+2,K+2] <- .2
  T
}
objective <- function(times,lam,T) {
  X <- B(times)
  # Tied events see the same left-limit intensity.
  groups <- rle(times)
  gaps <- diff(groups$values)
  n <- groups$lengths
  left <- H-times
  last <- NULL
  value <- NULL
  function(q) {
    if(identical(q,last)) return(value)
    p <- drop(T%*%q)
    eta <- p[K+1]; beta <- exp(p[K+2])
    base <- exp(drop(X%*%p[ii]))
    area <- w*exp(drop(G%*%p[ii]))
    a <- beta*gaps
    dec <- exp(-a)
    # Exponential history and its derivative with respect to log(beta).
    u <- du <- numeric(length(n))
    for(i in seq_along(gaps)){
      u[i+1] <- (u[i]+n[i])*dec[i]
      du[i+1] <- du[i]*dec[i]-a[i]*u[i+1]
    }
    if (length(n) != length(times)) {
      u <- rep(u, n)
      du <- rep(du, n)
    }
    intensity <- base+eta*beta*u
    tail <- beta*left
    mass <- sum(-expm1(-tail))
    pen <- drop(lam*P%*%p)
    score <- c(crossprod(G,area)-crossprod(X,base/intensity),
               mass-sum(beta*u/intensity),
               eta*(sum(tail*exp(-tail))-sum(beta*(u+du)/intensity))) + pen
    loss <- sum(area)+eta*mass-sum(log(intensity))+sum(p*pen)/2
    last <<- q
    value <<- list(loss=loss,grad=drop(crossprod(T,score)))
    value
  }
}
fit <- function(times,lam,delays,full=TRUE){
  T <- transformer(lam)
  obj <- objective(times,lam,T)
  fn <- function(q) obj(q)$loss
  gr <- function(q) obj(q)$grad
  trials <- lapply(delays,function(delay){
    q0 <- drop(solve(T,c(rep(log(.85*length(times)/H),K),.15,-log(delay))))
    optim(q0,fn,gr,method="L-BFGS-B",lower=c(rep(-Inf,K),0,-log(720)/.2),
       upper=c(rep(Inf,K),.999/.04,log(36000)/.2),control=list(factr=if(full)1e4 else 1e6,maxit=400))
  })
  trials <- Filter(function(o)o$convergence==0 && is.finite(o$value),trials)
  if(!length(trials)) stop("Optimization failed")
  best <- trials[[which.min(sapply(trials,function(o)o$value))]]
  p <- drop(T%*%best$par)
  if(!full) return(p)
  # Effective degrees of freedom, including eta and log(beta).
  Hess <- optimHess(best$par,fn,gr)
  if (min(eigen(Hess,symmetric=TRUE)$values) <= 0) return(NULL)
  edf <- sum(diag(solve(Hess,Hess-lam*crossprod(T,P%*%T))))
  ll <- -best$value+lam*sum((D%*%p[ii])^2)/2
  list(p=p, edf=edf, aic=-2*ll+2*edf, penalty=lam)
}
# Integrate on the observed history, including earlier events from the same day.
integrated <- function(p){
  bg <- drop(rowsum(w*exp(drop(G%*%p[ii])),day))
  eta <- p[K+1]; beta <- exp(p[K+2])
  # Each pageview adds one to the state. The mass lost to decay in a
  # day equals the count minus the change in state across its boundaries.
  residual <- numeric(N)
  residual[unique(bins)] <- rowsum(exp(-beta * remaining), bins, reorder = FALSE)[, 1]
  state <- numeric(N + 1L)
  decay <- exp(-beta * width)
  for (j in seq_len(N)) state[j+1] <- state[j] * decay[j] + residual[j]
  bg + eta * (actual - diff(state))
}

# Reselect the penalty every day by AIC using the effective parameter count.
delays <- c(1/3600, 10/3600, 1/60, 1/6, 1, 6, 24, 240)
grid <- 10^seq(-4, 5, by = .5)
fits <- lapply(grid, function(lam) fit(x, lam, delays))
fits <- Filter(Negate(is.null), fits)
if (!length(fits)) stop("No spline candidate has a positive definite Hessian")
best <- fits[[which.min(vapply(fits, function(f) f$aic, 0))]]
p <- best$p
eta <- p[K+1]
beta <- exp(p[K+2])
fitted <- integrated(p)
total <- sum(w * exp(drop(G %*% p[ii]))) + eta * sum(-expm1(-beta * (H - x)))
stopifnot(all(is.finite(fitted)), all(fitted >= 0), abs(sum(fitted) - total) < 1e-6)
rmse <- sqrt(mean((actual - fitted)^2))
message(sprintf("Spline Hawkes penalty %.5g, effective df %.3f, AIC %.3f",
                best$penalty, best$edf, best$aic))

# Thin a homogeneous Poisson process to get immigrants with spline intensity,
# then simulate descendants recursively. Hold the selected penalty fixed.
# Because B-splines form a partition of unity, the largest coefficient
# bounds the log rate. At the edges this bound can be extremely loose.
upper <- exp(max(p[ii]))
if (upper * H > 10 * length(x)) {
  # The log rate on each interval is a cubic Bezier curve. Its four
  # control values bound the whole segment, including interior maxima.
  value <- drop(B(br) %*% p[ii])
  slope <- drop(splines::splineDesign(knots, br, ord = 4,
                                     derivs = rep(1L, length(br))) %*% p[ii])
  upper <- exp(max(value, head(value, -1) + diff(br) * head(slope, -1) / 3,
                   tail(value, -1) - diff(br) * tail(slope, -1) / 3))
}
stopifnot(is.finite(upper), upper * H < 1000 * length(x))
simulate_hawkes <- function(){
  candidates <- runif(rpois(1,H*upper),0,H)
  probs <- exp(drop(B(candidates)%*%p[ii]))/upper
  stopifnot(all(probs<=1+1e-10))
  parents <- candidates[runif(length(candidates)) < probs]
  all_times <- parents
  while(length(parents)){
    descendants <- rep(parents,rpois(length(parents),eta))
    descendants <- descendants+rexp(length(descendants),beta)
    parents <- descendants[descendants<H]
    all_times <- c(all_times,parents)
  }
  sort(all_times)
}
set.seed(20261220)
sims <- replicate(2000L,simulate_hawkes(),simplify=FALSE)
refits <- parallel::mclapply(sims,function(s)fit(s,best$penalty,delays,full=FALSE),
                             mc.cores=if (.Platform$OS.type=="unix") 2L else 1L,mc.set.seed=FALSE)
stopifnot(all(sapply(refits,function(a)is.numeric(a)&&length(a)==K+2&&all(is.finite(a)))))
curves <- vapply(refits,integrated,numeric(N))
stopifnot(all(is.finite(curves)),min(curves)>=0)
limits <- apply(curves, 1L, quantile, probs = c(.025, .975))
history <- data.frame(date = as.character(dates), actual, fitted,
                      lower = limits[1, ], upper = limits[2, ])
result <- list(model = "spline-hawkes-v1", asOf = as.character(tail(dates, 1L)), count = sum(actual),
               rmse = rmse, history = history)
jsonlite::write_json(result, args[2], auto_unbox = TRUE, digits = 10)
message(sprintf("%d views on %d dates through %s, RMSE %.4f, %d bootstrap refits",
                result$count, nrow(history), result$asOf, rmse, length(refits)))
