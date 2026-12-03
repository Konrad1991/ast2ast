library(tinytest)

# --- values: same as R -------------------------------------------------------------
# NOTE: equal, not identical: FMA can change the last bit

f <- function(x, test) {
  argtypes(x |> type(vec(double)), test |> type(int))
  if (test == 1L) return(lgamma(x))
  if (test == 2L) return(gamma(x))
  if (test == 3L) return(digamma(x))
  if (test == 4L) return(trigamma(x))
  if (test == 5L) return(lfactorial(x))
  if (test == 6L) return(factorial(x))
  if (test == 7L) return(log1p(x))
  return(expm1(x))
}
fcpp <- ast2ast::translate(f)
x <- c(-12.3, -3.7, -2, -0.5, 0, 1e-10, 0.3, 1, 2.5, 7.1, 10.5, 30, 171.5, 1e6, NA, Inf, -Inf)
fs <- list(lgamma, gamma, digamma, trigamma, lfactorial, factorial, log1p, expm1)
for (i in seq_along(fs)) {
  expected <- suppressWarnings(fs[[i]](x))
  res <- suppressWarnings(fcpp(x, i))
  expect_equal(res, expected, info = paste("test", i))
}
expect_identical(fcpp(numeric(0), 1L), numeric(0))

f <- function(a, b, test) {
  argtypes(a |> type(vec(double)), b |> type(vec(double)), test |> type(int))
  if (test == 1L) return(beta(a, b))
  if (test == 2L) return(lbeta(a, b))
  if (test == 3L) return(choose(a, b))
  return(lchoose(a, b))
}
fcpp <- ast2ast::translate(f)
a <- c(0.5, 2, 7.3, 12,  40,   200, -3.5, NA)
b <- c(1.5, 3, 35,  0.1, 20.0, 100, -1,   NA)
fs <- list(beta, lbeta, choose, lchoose)
for (i in seq_along(fs)) {
  expected <- suppressWarnings(fs[[i]](a, b))
  res <- suppressWarnings(fcpp(a, b, i))
  expect_equal(res, expected, info = paste("test", i))
}

# integer input, scalars, named arguments, variables named like the functions
f <- function(n, beta) {
  argtypes(n |> type(int), beta |> type(double))
  returntype(double)
  gamma <- 2.0
  choose(n, 2L) + lchoose(k = 3L, n = n) + lfactorial(n) + lbeta(b = beta, a = gamma)
}
fcpp <- ast2ast::translate(f)
expect_equal(fcpp(7L, 1.5), choose(7L, 2L) + lchoose(7L, 3L) + lfactorial(7L) + lbeta(2.0, 1.5))

# pnorm / plogis / qlogis
f <- function(x, a, b, lower, logp, test) {
  argtypes(x |> type(vec(double)), a |> type(vec(double)), b |> type(vec(double)),
           lower |> type(logical), logp |> type(logical), test |> type(int))
  if (test == 1L) return(pnorm(x, a, b, lower, logp))
  if (test == 2L) return(plogis(x, a, b, lower, logp))
  if (test == 3L) return(qlogis(x, a, b, lower, logp))
  if (test == 4L) return(pnorm(x, lower.tail = lower))
  return(qlogis(x, log.p = logp))
}
fcpp <- ast2ast::translate(f)
x <- c(-1e300, -40, -9, -5.7, -1, -1e-20, 0, 0.3, 1.5, 5.7, 9, 40, NA, Inf, -Inf)
for (lower in c(TRUE, FALSE)) for (logp in c(FALSE, TRUE)) {
  info <- paste(lower, logp)
  expect_equal(fcpp(x, 0.5, 2, lower, logp, 1L), pnorm(x, 0.5, 2, lower, logp), info = info)
  expect_equal(fcpp(x, 0.5, 2, lower, logp, 2L), plogis(x, 0.5, 2, lower, logp), info = info)
  p <- c(0, 1e-300, 1e-10, 0.2, 0.5, 0.9, 1, NA)
  if (logp) p <- c(-Inf, -700, -20, -1, -1e-10, 0, NA)
  expect_equal(fcpp(p, 1, 2, lower, logp, 3L), qlogis(p, 1, 2, lower, logp), info = info)
}
expect_equal(fcpp(x, 0, 1, FALSE, FALSE, 4L), pnorm(x, lower.tail = FALSE))
expect_equal(fcpp(c(-2, -0.1), 0, 1, FALSE, TRUE, 5L), qlogis(c(-2, -0.1), log.p = TRUE))
expect_warning(res <- fcpp(c(1, 2), 0, -1, TRUE, FALSE, 1L), pattern = "NaNs produced")
expect_true(all(is.nan(res)))

# logsumexp: no overflow
f <- function(x) {
  argtypes(x |> type(vec(double)))
  returntype(double)
  logsumexp(x)
}
fcpp <- ast2ast::translate(f)
x <- c(1, -2, 1000, 999)
expect_equal(fcpp(x), 1000 + log(sum(exp(x - 1000))))
expect_identical(fcpp(numeric(0)), -Inf)
expect_identical(fcpp(c(1, Inf)), Inf)
expect_identical(fcpp(c(1, NA)), NA_real_)

# --- derivatives -----------------------------------------------------------------

# Skipped on CRAN: AD compiles are expensive.
if (!at_home()) exit_file("slow: AD compiles; runs at home / CI only")

jac <- function(theta) {
  argtypes(theta |> type(vec(double)))
  loss <- function(theta) {
    argtypes(theta |> type(vec(double)))
    returntype(vec(double))
    a <- theta[[1L]]
    b <- theta[[2L]]
    out <- numeric(12L)
    out[[1L]] <- lgamma(a)
    out[[2L]] <- gamma(a)
    out[[3L]] <- digamma(a)
    out[[4L]] <- trigamma(a)
    out[[5L]] <- lfactorial(a)
    out[[6L]] <- factorial(a)
    out[[7L]] <- log1p(a)
    out[[8L]] <- expm1(a)
    out[[9L]] <- beta(a, b)
    out[[10L]] <- lbeta(a, b)
    out[[11L]] <- choose(a, 3L)
    out[[12L]] <- lchoose(a, 3L)
    out
  }
  jacobian(loss, theta)
}
a <- 4.3
b <- 2.5
d_lchoose <- digamma(a + 1) - digamma(a - 2)
expected <- cbind(
  c(digamma(a), gamma(a) * digamma(a), trigamma(a), psigamma(a, 2),
    digamma(a + 1), gamma(a + 1) * digamma(a + 1), 1 / (1 + a), exp(a),
    beta(a, b) * (digamma(a) - digamma(a + b)), digamma(a) - digamma(a + b),
    choose(a, 3) * d_lchoose, d_lchoose),
  c(rep(0, 8), beta(a, b) * (digamma(b) - digamma(a + b)), digamma(b) - digamma(a + b), 0, 0)
)
for (d in c("forward", "reverse")) {
  fcpp <- ast2ast::translate(jac, derivative = d)
  expect_equal(fcpp(c(a, b)), expected, tolerance = 1e-10, info = d)
}

# choose is a polynomial in n: derivative also where choose(n, k) = 0
jac <- function(theta) {
  argtypes(theta |> type(vec(double)))
  loss <- function(theta) {
    argtypes(theta |> type(vec(double)))
    returntype(vec(double))
    out <- numeric(1L)
    out[[1L]] <- choose(theta[[1L]], 3L)
    out
  }
  jacobian(loss, theta)
}
fcpp <- ast2ast::translate(jac, derivative = "reverse")
expect_equal(c(fcpp(2)), (3 * 2^2 - 6 * 2 + 2) / 6, tolerance = 1e-12)

hess <- function(theta) {
  argtypes(theta |> type(vec(double)))
  loss <- function(theta) {
    argtypes(theta |> type(vec(double)))
    returntype(double)
    a <- theta[[1L]]
    b <- theta[[2L]]
    lgamma(a) + lbeta(a, b) + digamma(a) + log1p(b) + gamma(b)
  }
  hessian(loss, theta)
}
fcpp <- ast2ast::translate(hess)
tab <- trigamma(a + b)
gamma_bb <- gamma(b) * (digamma(b)^2 + trigamma(b))
expected <- matrix(c(trigamma(a) + trigamma(a) - tab + psigamma(a, 2), -tab,
                     -tab, trigamma(b) - tab - 1 / (1 + b)^2 + gamma_bb), 2, 2)
expect_equal(fcpp(c(a, b)), expected, tolerance = 1e-8)

# count-data likelihood from issue #59
nll <- function(theta, y) {
  argtypes(theta |> type(vec(double)), y |> type(vec(double)))
  loss <- function(theta, y) {
    argtypes(theta |> type(vec(double)), y |> type(vec(double)) |> const() |> ref())
    returntype(vec(double))
    k <- exp(theta[[1L]])
    s <- 0
    for (i in seq_along(y)) {
      s <- s + lgamma(y[[i]] + k) - lgamma(k) - lgamma(y[[i]] + 1)
    }
    out <- numeric(1L)
    out[[1L]] <- -s
    out
  }
  jacobian(loss, theta, y)
}
y <- c(0, 3, 1, 7, 2, 12)
theta <- log(2.3)
k <- exp(theta)
grad <- -k * sum(digamma(y + k) - digamma(k))
for (d in c("forward", "reverse")) {
  fcpp <- ast2ast::translate(nll, derivative = d)
  expect_equal(c(fcpp(theta, y)), grad, tolerance = 1e-12, info = d)
}

# pnorm / plogis / qlogis / logsumexp derivatives (issue #58, #61)
jac <- function(theta) {
  argtypes(theta |> type(vec(double)))
  loss <- function(theta) {
    argtypes(theta |> type(vec(double)))
    returntype(vec(double))
    q <- theta[[1L]]
    m <- theta[[2L]]
    s <- theta[[3L]]
    out <- numeric(5L)
    out[[1L]] <- pnorm(q, m, s)
    out[[2L]] <- pnorm(q, m, s, FALSE, TRUE)
    out[[3L]] <- plogis(q, m, s, TRUE, TRUE)
    out[[4L]] <- qlogis(plogis(q), m, s)
    out[[5L]] <- logsumexp(theta)
    out
  }
  jacobian(loss, theta)
}
theta <- c(0.8, 0.3, 1.7)
num_jac <- function(f, x, h = 1e-6) {
  sapply(seq_along(x), function(j) {
    e <- replace(numeric(length(x)), j, h)
    (f(x + e) - f(x - e)) / (2 * h)
  })
}
ref <- function(t) c(pnorm(t[1], t[2], t[3]), pnorm(t[1], t[2], t[3], FALSE, TRUE),
                     plogis(t[1], t[2], t[3], TRUE, TRUE), qlogis(plogis(t[1]), t[2], t[3]),
                     log(sum(exp(t))))
expected <- num_jac(ref, theta)
for (d in c("forward", "reverse")) {
  fcpp <- ast2ast::translate(jac, derivative = d)
  expect_equal(fcpp(theta), expected, tolerance = 1e-7, info = d)
}

hess <- function(theta) {
  argtypes(theta |> type(vec(double)))
  loss <- function(theta) {
    argtypes(theta |> type(vec(double)))
    returntype(double)
    pnorm(theta[[1L]], theta[[2L]], theta[[3L]], TRUE, TRUE) + logsumexp(theta)
  }
  hessian(loss, theta)
}
fcpp <- ast2ast::translate(hess)
ref_grad <- function(t) num_jac(function(u) pnorm(u[1], u[2], u[3], TRUE, TRUE) + log(sum(exp(u))), t, 1e-5)
expect_equal(fcpp(theta), num_jac(ref_grad, theta, 1e-4), tolerance = 1e-5)

# pnorm / plogis / qlogis: all combinations of lower.tail and log.p
jac <- function(theta, flags) {
  argtypes(theta |> type(vec(double)), flags |> type(vec(int)))
  loss <- function(theta, flags) {
    argtypes(theta |> type(vec(double)), flags |> type(vec(int)))
    returntype(vec(double))
    lower <- flags[[1L]] == 1L
    logp <- flags[[2L]] == 1L
    q <- theta[[1L]]
    m <- theta[[2L]]
    s <- theta[[3L]]
    p <- theta[[4L]]
    out <- numeric(3L)
    out[[1L]] <- pnorm(q, m, s, lower, logp)
    out[[2L]] <- plogis(q, m, s, lower, logp)
    out[[3L]] <- qlogis(p, m, s, lower, logp)
    out
  }
  jacobian(loss, theta, flags)
}
for (d in c("forward", "reverse")) {
  fcpp <- ast2ast::translate(jac, derivative = d)
  for (lower in c(TRUE, FALSE)) for (logp in c(TRUE, FALSE)) {
    theta <- c(0.8, 0.3, 1.7, if (logp) -0.9 else 0.35)
    ref <- function(t) c(pnorm(t[1], t[2], t[3], lower, logp), plogis(t[1], t[2], t[3], lower, logp),
                         qlogis(t[4], t[2], t[3], lower, logp))
    expect_equal(fcpp(theta, as.integer(c(lower, logp))), num_jac(ref, theta), tolerance = 1e-7,
                 info = paste(d, "lower =", lower, "log =", logp))
  }
  # far out in the tail: finite, not 0 / 0
  z <- -40
  ratio <- exp(dnorm(z, log = TRUE) - pnorm(z, log.p = TRUE))
  res <- fcpp(c(z, 0, 1, -0.9), c(1L, 1L))
  expect_equal(res[1, ], c(ratio, -ratio, -z * ratio, 0), tolerance = 1e-10, info = d)
  expect_equal(res[2, ], c(1, -1, -z, 0), tolerance = 1e-10, info = d)
}

hess <- function(theta, flags) {
  argtypes(theta |> type(vec(double)), flags |> type(vec(int)))
  loss <- function(theta, flags) {
    argtypes(theta |> type(vec(double)), flags |> type(vec(int)))
    returntype(double)
    lower <- flags[[1L]] == 1L
    logp <- flags[[2L]] == 1L
    if (flags[[3L]] == 1L) return(pnorm(theta[[1L]], theta[[2L]], theta[[3L]], lower, logp))
    if (flags[[3L]] == 2L) return(plogis(theta[[1L]], theta[[2L]], theta[[3L]], lower, logp))
    return(qlogis(theta[[1L]], theta[[2L]], theta[[3L]], lower, logp))
  }
  hessian(loss, theta, flags)
}
fcpp <- ast2ast::translate(hess)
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
fs <- list(pnorm, plogis, qlogis)
for (i in 1:3) for (lower in c(TRUE, FALSE)) for (logp in c(TRUE, FALSE)) {
  theta <- c(if (i < 3L) 0.8 else if (logp) -0.9 else 0.35, 0.3, 1.7)
  expected <- num_hess(function(t) fs[[i]](t[1], t[2], t[3], lower, logp), theta)
  expect_equal(fcpp(theta, as.integer(c(lower, logp, i))), expected, tolerance = 1e-5,
               info = paste("test", i, "lower =", lower, "log =", logp))
}
