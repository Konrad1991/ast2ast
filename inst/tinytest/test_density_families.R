library(tinytest)

# --- values: same as R -------------------------------------------------------------
# NOTE: equal, not identical: FMA can change the last bit

f <- function(x, a, b, log, test) {
  argtypes(x |> type(vec(double)), a |> type(vec(double)), b |> type(vec(double)),
           log |> type(logical), test |> type(int))
  if (test == 1L) return(dpois(x, a, log))
  if (test == 2L) return(dbinom(x, a, b, log))
  if (test == 3L) return(dnbinom(x, a, b, log = log))
  if (test == 4L) return(dnbinom(x, a, mu = b, log = log))
  if (test == 5L) return(dgeom(x, b, log))
  if (test == 6L) return(dexp(x, a, log))
  if (test == 7L) return(dgamma(x, a, b, log = log))
  if (test == 8L) return(dgamma(x, a, scale = b, log = log))
  if (test == 9L) return(dbeta(x, a, b, log = log))
  if (test == 10L) return(dlnorm(x, a, b, log))
  if (test == 11L) return(dlogis(x, a, b, log))
  if (test == 12L) return(dcauchy(x, a, b, log))
  if (test == 13L) return(dweibull(x, a, b, log))
  if (test == 14L) return(dt(x, a, log = log))
  if (test == 15L) return(dchisq(x, a, log = log))
  return(df(x, a, b, log = log))
}
fcpp <- ast2ast::translate(f)
counts <- c(-1, 0, 0.5, 1, 2, 3, 7, 12, 50, NA, Inf)
reals <- c(-1, 0, 1e-3, 0.3, 0.5, 0.999, 1, 1.5, 2.5, 7, 30, NA, Inf)
ref <- list(
  function(x, a, b, log) dpois(x, a, log),
  function(x, a, b, log) dbinom(x, a, b, log),
  function(x, a, b, log) dnbinom(x, a, b, log = log),
  function(x, a, b, log) dnbinom(x, a, mu = b, log = log),
  function(x, a, b, log) dgeom(x, b, log),
  function(x, a, b, log) dexp(x, a, log),
  function(x, a, b, log) dgamma(x, a, b, log = log),
  function(x, a, b, log) dgamma(x, a, scale = b, log = log),
  function(x, a, b, log) dbeta(x, a, b, log = log),
  function(x, a, b, log) dlnorm(x, a, b, log),
  function(x, a, b, log) dlogis(x, a, b, log),
  function(x, a, b, log) dcauchy(x, a, b, log),
  function(x, a, b, log) dweibull(x, a, b, log),
  function(x, a, b, log) dt(x, a, log = log),
  function(x, a, b, log) dchisq(x, a, log = log),
  function(x, a, b, log) df(x, a, b, log = log)
)
params <- list(
  list(c(0.7, 40), 0), list(c(5, 12), c(0.2, 0.97)), list(c(0.5, 3), c(0.1, 0.6)), list(c(0.5, 3), c(0.4, 8)),
  list(0, c(0.05, 0.5)), list(c(0.2, 3), 0), list(c(0.4, 2.5), c(0.5, 2)), list(c(0.4, 2.5), c(0.5, 2)),
  list(c(0.5, 2.5), c(0.7, 15)), list(c(0.2, -1), c(1.3, 0.4)), list(c(0.3, -2), c(1.7, 0.5)),
  list(c(0.3, -2), c(1.7, 0.5)), list(c(0.5, 3), c(1.4, 0.3)), list(c(0.5, 4), 0), list(c(1, 5), 0),
  list(c(1, 5), c(6, 1e300))
)
for (i in seq_along(ref)) {
  x <- if (i <= 5L) counts else reals
  for (a in params[[i]][[1L]]) for (b in params[[i]][[2L]]) for (log in c(FALSE, TRUE)) {
    expected <- suppressWarnings(ref[[i]](x, a, b, log))
    res <- suppressWarnings(fcpp(x, a, b, log, i))
    expect_equal(res, expected, info = paste("test", i, a, b, log))
  }
}

# dhyper: four numbers
f <- function(x, m, n, k) {
  argtypes(x |> type(vec(double)), m |> type(double), n |> type(double), k |> type(vec(double)))
  dhyper(x, m, n, k, TRUE)
}
fcpp <- ast2ast::translate(f)
expect_equal(fcpp(c(0, 2, 5, 9), 10, 7, c(8, 3)), dhyper(c(0, 2, 5, 9), 10, 7, c(8, 3), TRUE))

# defaults, integer input, recycling, empty, warnings
f <- function(x, k) {
  argtypes(x |> type(vec(int)), k |> type(double))
  returntype(double)
  sum(dpois(x, 3.5, TRUE)) + dgamma(k, 2) + dexp(k) + dlnorm(k) + dweibull(k, 2) + dt(k, df = 3)
}
fcpp <- ast2ast::translate(f)
x <- c(0L, 4L, 9L)
expect_equal(fcpp(x, 1.3), sum(dpois(x, 3.5, TRUE)) + dgamma(1.3, 2) + dexp(1.3) + dlnorm(1.3) +
  dweibull(1.3, 2) + dt(1.3, df = 3))
f <- function(x, size, prob) {
  argtypes(x |> type(vec(double)), size |> type(vec(double)), prob |> type(vec(double)))
  dbinom(x, size, prob)
}
fcpp <- ast2ast::translate(f)
expect_equal(fcpp(c(1, 2, 3, 4), c(5, 10), 0.3), dbinom(c(1, 2, 3, 4), c(5, 10), 0.3))
expect_identical(fcpp(numeric(0), 5, 0.3), numeric(0))
expect_warning(res <- fcpp(c(1, 2), 5, 1.5), pattern = "NaNs produced")
expect_true(all(is.nan(res)))
expect_warning(fcpp(1.5, 5, 0.3), pattern = "non-integer x")

# noncentral, wilcox, signrank
f <- function(x, a, b, ncp, log, test) {
  argtypes(x |> type(vec(double)), a |> type(double), b |> type(double), ncp |> type(vec(double)),
           log |> type(logical), test |> type(int))
  if (test == 1L) return(dbeta(x, a, b, ncp, log))
  if (test == 2L) return(dchisq(x, a, ncp, log))
  if (test == 3L) return(df(x, a, b, ncp, log))
  if (test == 4L) return(dwilcox(x, a, b, log))
  return(dsignrank(x, a, log))
}
fcpp <- ast2ast::translate(f)
ncp <- c(0, 0.5, 4, 60, 2000)
for (log in c(FALSE, TRUE)) {
  x <- c(-0.1, 0, 0.01, 0.3, 0.7, 1)
  expect_equal(fcpp(rep(x, 5), 2.5, 1.3, rep(ncp, each = 6), log, 1L),
               dbeta(rep(x, 5), 2.5, 1.3, rep(ncp, each = 6), log))
  x <- c(-1, 0, 0.01, 3, 80, 3000)
  expect_equal(fcpp(rep(x, 5), 1.2, 0, rep(ncp, each = 6), log, 2L), dchisq(rep(x, 5), 1.2, rep(ncp, each = 6), log))
  expect_equal(fcpp(rep(x, 5), 3, 7.5, rep(ncp, each = 6), log, 3L), df(rep(x, 5), 3, 7.5, rep(ncp, each = 6), log))
  x <- c(-1, 0, 1, 3.5, 4, 24, 35, 200, 400, NA)
  expect_equal(fcpp(x, 20, 15, 0, log, 4L), dwilcox(x, 20, 15, log))
  expect_equal(fcpp(x, 30, 0, 0, log, 5L), dsignrank(x, 30, log))
}

# dmultinom
f <- function(x, size, prob, log, test) {
  argtypes(x |> type(vec(int)), size |> type(int), prob |> type(vec(double)), log |> type(logical),
           test |> type(int))
  returntype(double)
  if (test == 1L) return(dmultinom(x, prob = prob, log = log))
  return(dmultinom(x, size, prob, log))
}
fcpp <- ast2ast::translate(f)
for (log in c(FALSE, TRUE)) {
  expect_equal(fcpp(c(2L, 0L, 5L), 0L, c(0.2, 0.5, 1.1), log, 1L), dmultinom(c(2, 0, 5), prob = c(0.2, 0.5, 1.1), log = log))
  expect_equal(fcpp(c(2L, 0L, 5L), 7L, c(0.2, 0.5, 1.1), log, 2L), dmultinom(c(2, 0, 5), 7, c(0.2, 0.5, 1.1), log))
  expect_equal(fcpp(c(2L, 0L, 5L), 0L, c(0.3, 0, 0.7), log, 1L), dmultinom(c(2, 0, 5), prob = c(0.3, 0, 0.7), log = log))
  expect_equal(fcpp(c(2L, 1L, 5L), 0L, c(0.3, 0, 0.7), log, 1L), dmultinom(c(2, 1, 5), prob = c(0.3, 0, 0.7), log = log))
}
expect_error(fcpp(c(2L, 0L, 5L), 8L, c(0.2, 0.5, 1.1), FALSE, 2L), pattern = "size != sum")
expect_error(fcpp(c(2L, 0L), 0L, c(0.2, 0.5, 1.1), FALSE, 1L), pattern = "equal length")
expect_error(fcpp(c(2L, 0L, 5L), 0L, c(0.2, -0.5, 1.1), FALSE, 1L), pattern = "non-negative")

# variable named like the function df
f <- function(x, df) {
  argtypes(x |> type(vec(double)), df |> type(double))
  dt(x, df) + df(x, df, 3)
}
fcpp <- ast2ast::translate(f)
expect_equal(fcpp(c(0.5, 2), 4), dt(c(0.5, 2), 4) + df(c(0.5, 2), 4, 3))

# errors
f <- function(x) {
  argtypes(x |> type(vec(double)))
  dgamma(x, 2, rate = 1, scale = 2)
}
expect_error(ast2ast::translate(f), pattern = "dgamma: specify rate or scale but not both")
f <- function(x) {
  argtypes(x |> type(vec(double)))
  dnbinom(x, 2)
}
expect_error(ast2ast::translate(f), pattern = "dnbinom: prob or mu has to be given")
f <- function(x) {
  argtypes(x |> type(vec(double)))
  dt(x, 3, 1)
}
expect_error(ast2ast::translate(f), pattern = "dt: ncp is not supported yet")
f <- function(x) {
  argtypes(x |> type(vec(logical)))
  dpois(x, 2)
}
expect_error(ast2ast::translate(f), pattern = "dpois: x has to be a double vector or scalar")

# --- derivatives -----------------------------------------------------------------

# Skipped on CRAN: AD compiles are expensive.
if (!at_home()) exit_file("slow: AD compiles; runs at home / CI only")

num_jac <- function(f, x, h = 1e-6) {
  sapply(seq_along(x), function(j) {
    e <- replace(numeric(length(x)), j, h)
    (f(x + e) - f(x - e)) / (2 * h)
  })
}

# negative log-likelihoods, theta = parameters; y = data
jac <- function(theta, y) {
  argtypes(theta |> type(vec(double)), y |> type(vec(double)))
  loss <- function(theta, y) {
    argtypes(theta |> type(vec(double)), y |> type(vec(double)) |> const() |> ref())
    returntype(vec(double))
    count <- c(0, 3, 1, 7, 2)
    a <- theta[[1L]]
    b <- theta[[2L]]
    out <- numeric(9L)
    out[[1L]] <- -sum(dpois(count, a, TRUE))
    out[[2L]] <- -sum(dnbinom(count, a, mu = b, log = TRUE))
    out[[3L]] <- -sum(dbinom(count, 20, b / 10, TRUE))
    out[[4L]] <- -sum(dgamma(y, a, b, log = TRUE))
    out[[5L]] <- -sum(dbeta(y / 10, a, b, log = TRUE))
    out[[6L]] <- -sum(dweibull(y, a, b, TRUE))
    out[[7L]] <- -sum(dt(y - b, a, log = TRUE))
    out[[8L]] <- -sum(dlnorm(y, b, a, TRUE))
    out[[9L]] <- -sum(dlogis(y, b, a)) - sum(dcauchy(y, b, a))
    out
  }
  jacobian(loss, theta, y)
}
theta <- c(2.3, 1.7)
y <- c(0.4, 1.3, 2.8, 0.9, 5.1)
count <- c(0, 3, 1, 7, 2)
ref_loss <- function(t) c(
  -sum(dpois(count, t[1], TRUE)), -sum(dnbinom(count, t[1], mu = t[2], log = TRUE)),
  -sum(dbinom(count, 20, t[2] / 10, TRUE)), -sum(dgamma(y, t[1], t[2], log = TRUE)),
  -sum(dbeta(y / 10, t[1], t[2], log = TRUE)), -sum(dweibull(y, t[1], t[2], TRUE)),
  -sum(dt(y - t[2], t[1], log = TRUE)), -sum(dlnorm(y, t[2], t[1], TRUE)),
  -sum(dlogis(y, t[2], t[1])) - sum(dcauchy(y, t[2], t[1]))
)
expected <- num_jac(ref_loss, theta)
for (d in c("forward", "reverse")) {
  fcpp <- ast2ast::translate(jac, derivative = d)
  expect_equal(fcpp(theta, y), expected, tolerance = 1e-7, info = d)
}

hess <- function(theta, y) {
  argtypes(theta |> type(vec(double)), y |> type(vec(double)))
  loss <- function(theta, y) {
    argtypes(theta |> type(vec(double)), y |> type(vec(double)) |> const() |> ref())
    returntype(double)
    -sum(dgamma(y, theta[[1L]], scale = theta[[2L]], log = TRUE)) - sum(dchisq(y, theta[[1L]], log = TRUE)) -
      sum(df(y, theta[[1L]], theta[[2L]], log = TRUE)) - sum(dexp(y, theta[[2L]], TRUE))
  }
  hessian(loss, theta, y)
}
fcpp <- ast2ast::translate(hess)
ref_value <- function(t) -sum(dgamma(y, t[1], scale = t[2], log = TRUE)) - sum(dchisq(y, t[1], log = TRUE)) -
  sum(df(y, t[1], t[2], log = TRUE)) - sum(dexp(y, t[2], TRUE))
ref_grad <- function(t) num_jac(ref_value, t, 1e-5)
expect_equal(fcpp(theta, y), num_jac(ref_grad, theta, 1e-4), tolerance = 1e-5)

# dmultinom: derivatives w.r.t. prob
jac <- function(theta) {
  argtypes(theta |> type(vec(double)))
  loss <- function(theta) {
    argtypes(theta |> type(vec(double)))
    returntype(vec(double))
    out <- numeric(2L)
    out[[1L]] <- dmultinom(c(2L, 0L, 5L), prob = theta, log = TRUE)
    out[[2L]] <- dmultinom(c(2L, 0L, 5L), prob = theta)
    out
  }
  jacobian(loss, theta)
}
theta <- c(0.2, 0.5, 1.1)
ref_multinom <- function(t) c(dmultinom(c(2, 0, 5), prob = t, log = TRUE), dmultinom(c(2, 0, 5), prob = t))
for (d in c("forward", "reverse")) {
  fcpp <- ast2ast::translate(jac, derivative = d)
  expect_equal(fcpp(theta), num_jac(ref_multinom, theta), tolerance = 1e-7, info = d)
}

# ncp: no derivatives, clear error
jac <- function(theta) {
  argtypes(theta |> type(vec(double)))
  loss <- function(theta) {
    argtypes(theta |> type(vec(double)))
    returntype(vec(double))
    out <- numeric(1L)
    out[[1L]] <- dchisq(2.0, theta[[1L]], 1.5, TRUE)
    out
  }
  jacobian(loss, theta)
}
fcpp <- ast2ast::translate(jac, derivative = "reverse")
expect_error(fcpp(3), pattern = "dchisq: no derivatives with ncp")
