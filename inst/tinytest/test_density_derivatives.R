library(tinytest)

# Skipped on CRAN: AD compiles are expensive.
if (!at_home()) exit_file("slow: AD compiles; runs at home / CI only")

num_grad <- function(f, x, h = 1e-5) {
  sapply(seq_along(x), function(j) {
    e <- replace(numeric(length(x)), j, h)
    (f(x + e) - f(x - e)) / (2 * h)
  })
}
num_hess <- function(f, x, h = 1e-4) {
  n <- length(x)
  res <- matrix(0, n, n)
  for (i in seq_len(n)) for (j in seq_len(n)) {
    ei <- replace(numeric(n), i, h)
    ej <- replace(numeric(n), j, h)
    res[i, j] <- (f(x + ei + ej) - f(x + ei - ej) - f(x - ei + ej) + f(x - ei - ej)) / (4 * h^2)
  }
  res
}

# theta = c(x, a, b); x is also used as probability
ref <- list(
  dnorm = function(t, log) dnorm(t[1], t[2], t[3], log),
  dunif = function(t, log) dunif(t[1], -t[2], t[3], log),
  dexp = function(t, log) dexp(t[1], t[2], log),
  dgamma_rate = function(t, log) dgamma(t[1], t[2], t[3], log = log),
  dgamma_scale = function(t, log) dgamma(t[1], t[2], scale = t[3], log = log),
  dbeta = function(t, log) dbeta(t[1], t[2], t[3], log = log),
  dlnorm = function(t, log) dlnorm(t[1], t[2], t[3], log),
  dlogis = function(t, log) dlogis(t[1], t[2], t[3], log),
  dcauchy = function(t, log) dcauchy(t[1], t[2], t[3], log),
  dweibull = function(t, log) dweibull(t[1], t[2], t[3], log),
  dt = function(t, log) dt(t[1], t[2], log = log),
  dchisq = function(t, log) dchisq(t[1], t[2], log = log),
  df = function(t, log) df(t[1], t[2], t[3], log = log),
  dpois = function(t, log) dpois(3, t[2], log),
  dbinom = function(t, log) dbinom(3, 7, t[1], log),
  dnbinom_prob = function(t, log) dnbinom(3, t[2], t[1], log = log),
  dnbinom_mu = function(t, log) dnbinom(3, t[2], mu = t[3], log = log),
  dgeom = function(t, log) dgeom(3, t[1], log),
  dhyper = function(t, log) dhyper(2, 10, 7, 8, log)
)
points <- list(c(0.37, 2.3, 1.7), c(0.8, 0.6, 3.1), c(0.05, 4.5, 0.9))

# --- gradients of all families w.r.t. x and the parameters, log = TRUE / FALSE -----

jac <- function(theta, log) {
  argtypes(theta |> type(vec(double)), log |> type(logical))
  loss <- function(theta, log) {
    argtypes(theta |> type(vec(double)), log |> type(logical))
    returntype(vec(double))
    x <- theta[[1L]]
    a <- theta[[2L]]
    b <- theta[[3L]]
    out <- numeric(19L)
    out[[1L]] <- dnorm(x, a, b, log)
    out[[2L]] <- dunif(x, -a, b, log)
    out[[3L]] <- dexp(x, a, log)
    out[[4L]] <- dgamma(x, a, b, log = log)
    out[[5L]] <- dgamma(x, a, scale = b, log = log)
    out[[6L]] <- dbeta(x, a, b, log = log)
    out[[7L]] <- dlnorm(x, a, b, log)
    out[[8L]] <- dlogis(x, a, b, log)
    out[[9L]] <- dcauchy(x, a, b, log)
    out[[10L]] <- dweibull(x, a, b, log)
    out[[11L]] <- dt(x, a, log = log)
    out[[12L]] <- dchisq(x, a, log = log)
    out[[13L]] <- df(x, a, b, log = log)
    out[[14L]] <- dpois(3, a, log)
    out[[15L]] <- dbinom(3, 7, x, log)
    out[[16L]] <- dnbinom(3, a, x, log = log)
    out[[17L]] <- dnbinom(3, a, mu = b, log = log)
    out[[18L]] <- dgeom(3, x, log)
    out[[19L]] <- dhyper(2, 10, 7, 8, log)
    out
  }
  jacobian(loss, theta, log)
}
for (d in c("forward", "reverse")) {
  fcpp <- ast2ast::translate(jac, derivative = d)
  for (theta in points) for (log in c(TRUE, FALSE)) {
    res <- fcpp(theta, log)
    # per family: large gradients would hide errors in small ones
    for (i in seq_along(ref)) {
      expected <- num_grad(function(t) ref[[i]](t, log), theta)
      expect_equal(res[i, ], expected, tolerance = 1e-6,
                   info = paste(d, names(ref)[[i]], "log =", log, "x =", theta[[1L]]))
    }
  }
}

# --- hessians of all families ------------------------------------------------------

hess <- function(theta, flags) {
  argtypes(theta |> type(vec(double)), flags |> type(vec(int)))
  loss <- function(theta, flags) {
    argtypes(theta |> type(vec(double)), flags |> type(vec(int)))
    returntype(double)
    log <- flags[[1L]] == 1L
    test <- flags[[2L]]
    x <- theta[[1L]]
    a <- theta[[2L]]
    b <- theta[[3L]]
    if (test == 1L) return(dnorm(x, a, b, log))
    if (test == 2L) return(dunif(x, -a, b, log))
    if (test == 3L) return(dexp(x, a, log))
    if (test == 4L) return(dgamma(x, a, b, log = log))
    if (test == 5L) return(dgamma(x, a, scale = b, log = log))
    if (test == 6L) return(dbeta(x, a, b, log = log))
    if (test == 7L) return(dlnorm(x, a, b, log))
    if (test == 8L) return(dlogis(x, a, b, log))
    if (test == 9L) return(dcauchy(x, a, b, log))
    if (test == 10L) return(dweibull(x, a, b, log))
    if (test == 11L) return(dt(x, a, log = log))
    if (test == 12L) return(dchisq(x, a, log = log))
    if (test == 13L) return(df(x, a, b, log = log))
    if (test == 14L) return(dpois(3, a, log))
    if (test == 15L) return(dbinom(3, 7, x, log))
    if (test == 16L) return(dnbinom(3, a, x, log = log))
    if (test == 17L) return(dnbinom(3, a, mu = b, log = log))
    return(dgeom(3, x, log))
  }
  hessian(loss, theta, flags)
}
fcpp <- ast2ast::translate(hess)
theta <- points[[1L]]
for (i in 1:18) for (log in c(TRUE, FALSE)) {
  expected <- num_hess(function(t) ref[[i]](t, log), theta)
  expect_equal(fcpp(theta, as.integer(c(log, i))), expected, tolerance = 1e-5, info = paste(names(ref)[[i]], "log =", log))
}

# dlogis at x = location: |z| has a kink there, the density does not
expected <- num_hess(function(t) dlogis(t[1], t[2], t[3], TRUE), c(0.5, 0.5, 1.7))
expect_equal(fcpp(c(0.5, 0.5, 1.7), c(1L, 8L)), expected, tolerance = 1e-5)

# --- boundary of the support: 0 * log(0) -------------------------------------------

# theta = c(a, 0, 1)
jac <- function(theta) {
  argtypes(theta |> type(vec(double)))
  loss <- function(theta) {
    argtypes(theta |> type(vec(double)))
    returntype(vec(double))
    a <- theta[[1L]]
    zero <- theta[[2L]]
    one <- theta[[3L]]
    out <- numeric(20L)
    out[[1L]] <- dgamma(0, 1, a, log = TRUE)
    out[[2L]] <- dgamma(0, 1, scale = a, log = TRUE)
    out[[3L]] <- dweibull(0, 1, a, TRUE)
    out[[4L]] <- dbeta(0, 1, a, log = TRUE)
    out[[5L]] <- dbeta(1, a, 1, log = TRUE)
    out[[6L]] <- dpois(0, zero, TRUE)
    out[[7L]] <- dbinom(0, 5, zero, TRUE)
    out[[8L]] <- dbinom(5, 5, one, TRUE)
    out[[9L]] <- dnbinom(0, 2.5, one, log = TRUE)
    out[[10L]] <- dnbinom(0, 2.5, mu = zero, log = TRUE)
    out[[11L]] <- dgeom(0, one, TRUE)
    out[[12L]] <- dgamma(zero, 1, a, log = TRUE)
    out[[13L]] <- dexp(zero, a, TRUE)
    out[[14L]] <- dweibull(zero, 1, a, TRUE)
    out[[15L]] <- dbeta(zero, 1, a, log = TRUE)
    out[[16L]] <- dchisq(zero, 2, log = TRUE)
    out[[17L]] <- df(zero, 2, a, log = TRUE)
    out[[18L]] <- dgamma(0, 1, a)
    out[[19L]] <- dpois(0, zero)
    out[[20L]] <- dbinom(5, 5, one)
    out
  }
  jacobian(loss, theta)
}
a <- 2
expected <- rbind(
  c(1 / a, 0, 0), c(-1 / a, 0, 0), c(-1 / a, 0, 0), c(1 / a, 0, 0), c(1 / a, 0, 0),
  c(0, -1, 0), c(0, -5, 0), c(0, 0, 5), c(0, 0, 2.5), c(0, -1, 0), c(0, 0, 1),
  c(1 / a, -a, 0), c(1 / a, -a, 0), c(-1 / a, -1 / a, 0), c(1 / a, 1 - a, 0),
  c(0, -0.5, 0), c(0, -(1 + 2 / a), 0), c(1, 0, 0), c(0, -1, 0), c(0, 0, 5)
)
for (d in c("forward", "reverse")) {
  fcpp <- ast2ast::translate(jac, derivative = d)
  res <- fcpp(c(a, 0, 1))
  for (i in seq_len(nrow(expected))) {
    expect_equal(res[i, ], expected[i, ], tolerance = 1e-10, info = paste(d, "row", i))
  }
}

# --- outside the support: gradient 0, not NaN --------------------------------------

jac <- function(theta, log) {
  argtypes(theta |> type(vec(double)), log |> type(logical))
  loss <- function(theta, log) {
    argtypes(theta |> type(vec(double)), log |> type(logical))
    returntype(vec(double))
    x <- theta[[1L]]
    a <- theta[[2L]]
    out <- numeric(7L)
    out[[1L]] <- dgamma(x, a, 2, log = log)
    out[[2L]] <- dbeta(x, a, 2, log = log)
    out[[3L]] <- dexp(x, a, log)
    out[[4L]] <- dlnorm(x, a, 2, log)
    out[[5L]] <- dweibull(x, a, 2, log)
    out[[6L]] <- dunif(x, 0, a, log)
    out[[7L]] <- dpois(-1, a, log)
    out
  }
  jacobian(loss, theta, log)
}
for (d in c("forward", "reverse")) {
  fcpp <- ast2ast::translate(jac, derivative = d)
  for (log in c(TRUE, FALSE)) {
    expect_equal(fcpp(c(-0.5, 1.5), log), matrix(0, 7, 2), info = paste(d, "log =", log))
  }
}
