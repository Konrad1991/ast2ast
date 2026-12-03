library(tinytest)

# --- r*: same as set.seed + r* --------------------------------------------------
# NOTE: equal, not identical: FMA can change the last bit of continuous draws

f <- function(seed, n, a, b, test) {
  argtypes(seed |> type(int), n |> type(int), a |> type(vec(double)), b |> type(vec(double)),
           test |> type(int))
  e <- mersenne_twister(seed)
  if (test == 1L) return(rnorm(e, n, a, b))
  if (test == 2L) return(runif(e, n, a, b))
  if (test == 3L) return(rexp(e, n, a))
  if (test == 4L) return(rgamma(e, n, a, b))
  if (test == 5L) return(rgamma(e, n, a, scale = b))
  if (test == 6L) return(rbeta(e, n, a, b))
  if (test == 7L) return(rchisq(e, n, a))
  if (test == 8L) return(rt(e, n, a))
  if (test == 9L) return(rf(e, n, a, b))
  if (test == 10L) return(rlnorm(e, n, a, b))
  if (test == 11L) return(rlogis(e, n, a, b))
  if (test == 12L) return(rcauchy(e, n, a, b))
  return(rweibull(e, n, a, b))
}
fcpp <- ast2ast::translate(f)
ref <- list(
  function(n, a, b) rnorm(n, a, b), function(n, a, b) runif(n, a, b), function(n, a, b) rexp(n, a),
  function(n, a, b) rgamma(n, a, b), function(n, a, b) rgamma(n, a, scale = b),
  function(n, a, b) rbeta(n, a, b), function(n, a, b) rchisq(n, a), function(n, a, b) rt(n, a),
  function(n, a, b) rf(n, a, b), function(n, a, b) rlnorm(n, a, b), function(n, a, b) rlogis(n, a, b),
  function(n, a, b) rcauchy(n, a, b), function(n, a, b) rweibull(n, a, b)
)
params <- list(
  list(c(1.5, -2), c(2, 0.3)), list(-1, c(3, 10)), list(c(2.5, 0.1), 0), list(c(0.3, 2.5, 40), c(1.7, 0.2)),
  list(c(0.3, 7), c(1.7, 3)), list(c(0.4, 3), c(0.6, 9)), list(c(3.3, 0.5), 0), list(c(4.5, 1), 0),
  list(c(3, 1), c(7.5, 2)), list(c(0.2, 1), 0.8), list(0.2, c(0.8, 3)), list(0.2, 0.8), list(c(1.7, 0.5), 2.2)
)
for (i in seq_along(ref)) {
  a <- params[[i]][[1L]]
  b <- params[[i]][[2L]]
  set.seed(42)
  expect_equal(fcpp(42L, 200L, a, b, i), ref[[i]](200L, a, b), info = paste("test", i))
}

# integer families: identical (incl. type)
f <- function(seed, n, a, b, test) {
  argtypes(seed |> type(int), n |> type(int), a |> type(vec(double)), b |> type(vec(double)),
           test |> type(int))
  e <- mersenne_twister(seed)
  if (test == 1L) return(rpois(e, n, a))
  if (test == 2L) return(rbinom(e, n, a, b))
  if (test == 3L) return(rgeom(e, n, b))
  if (test == 4L) return(rnbinom(e, n, a, b))
  return(rnbinom(e, n, a, mu = b))
}
fcpp <- ast2ast::translate(f)
for (lambda in list(0.3, 4.2, 9.9, 10, 35, 1e4, c(3, 25, 25))) {
  set.seed(1)
  expect_identical(fcpp(1L, 300L, lambda, 0, 1L), rpois(300L, lambda), info = paste(lambda, collapse = " "))
}
for (size in c(1, 12, 200, 1e5)) {
  set.seed(2)
  expect_identical(fcpp(2L, 300L, size, c(0.03, 0.4, 0.8), 2L), rbinom(300L, size, c(0.03, 0.4, 0.8)))
}
set.seed(3)
expect_identical(fcpp(3L, 300L, 0, 0.2, 3L), rgeom(300L, 0.2))
set.seed(4)
expect_identical(fcpp(4L, 300L, 2.5, 0.3, 4L), rnbinom(300L, 2.5, 0.3))
set.seed(5)
expect_identical(fcpp(5L, 300L, c(2.5, 0.7), 7, 5L), rnbinom(300L, c(2.5, 0.7), mu = 7))

# NA, empty, defaults, consecutive draws advance the engine
set.seed(6)
expect_warning(res <- fcpp(6L, 6L, c(3, -1), 0, 1L), pattern = "NAs produced")
expect_identical(res, suppressWarnings(rpois(6L, c(3, -1))))
expect_identical(fcpp(6L, 0L, 3, 0, 1L), integer(0))
f <- function(seed) {
  argtypes(seed |> type(int))
  e <- mersenne_twister(seed)
  a <- rnorm(e, 3L)
  b <- rexp(e, 2L)
  g <- rgamma(e, 2L, 2.5)
  d <- runif(e, c(1, 2, 3))
  c(a, b, g, d)
}
fcpp <- ast2ast::translate(f)
set.seed(7)
expect_equal(fcpp(7L), c(rnorm(3L), rexp(2L), rgamma(2L, 2.5), runif(c(1, 2, 3))))

# errors
f <- function(x) {
  argtypes(x |> type(double))
  e <- mersenne_twister(1L)
  rgamma(e, 3L, 2, rate = 1, scale = 2)
}
expect_error(ast2ast::translate(f), pattern = "rgamma: specify rate or scale but not both")
f <- function(x) {
  argtypes(x |> type(double))
  e <- mersenne_twister(1L)
  rnbinom(e, 3L, 2)
}
expect_error(ast2ast::translate(f), pattern = "rnbinom: prob or mu has to be given")
f <- function(x) {
  argtypes(x |> type(double))
  rpois(x, 3L, 2)
}
expect_error(ast2ast::translate(f), pattern = "rpois: engine has to be created by mersenne_twister")

# ncp, rhyper, rwilcox, rsignrank
f <- function(seed, n, a, b, ncp, test) {
  argtypes(seed |> type(int), n |> type(int), a |> type(vec(double)), b |> type(vec(double)),
           ncp |> type(vec(double)), test |> type(int))
  e <- mersenne_twister(seed)
  if (test == 1L) return(rchisq(e, n, a, ncp))
  if (test == 2L) return(rbeta(e, n, a, b, ncp))
  if (test == 3L) return(rt(e, n, a, ncp))
  return(rf(e, n, a, b, ncp))
}
fcpp <- ast2ast::translate(f)
set.seed(8)
expect_equal(fcpp(8L, 200L, c(0, 2.5), 0, c(0, 0.7, 12), 1L), rchisq(200L, c(0, 2.5), c(0, 0.7, 12)))
set.seed(8)
expect_equal(fcpp(8L, 200L, c(1.5, 4), 2, 3, 2L), rbeta(200L, c(1.5, 4), 2, ncp = 3))
set.seed(8)
expect_equal(fcpp(8L, 200L, c(1.5, 4), 0, 0.7, 3L), rt(200L, c(1.5, 4), ncp = 0.7))
set.seed(8)
expect_equal(fcpp(8L, 200L, c(1.5, 4), 6, 2, 4L), rf(200L, c(1.5, 4), 6, ncp = 2))

f <- function(seed, n, a, b, k, test) {
  argtypes(seed |> type(int), n |> type(int), a |> type(vec(double)), b |> type(vec(double)),
           k |> type(vec(double)), test |> type(int))
  e <- mersenne_twister(seed)
  if (test == 1L) return(rhyper(e, n, a, b, k))
  if (test == 2L) return(rwilcox(e, n, a, b))
  return(rsignrank(e, n, a))
}
fcpp <- ast2ast::translate(f)
for (m in c(3, 50, 2000)) {
  set.seed(9)
  expect_identical(fcpp(9L, 300L, m, 900, c(1, 7, 40), 1L), rhyper(300L, m, 900, c(1, 7, 40)))
}
set.seed(9)
expect_identical(fcpp(9L, 300L, 5e5, 3e5, 4e5, 1L), rhyper(300L, 5e5, 3e5, 4e5))
set.seed(9)
expect_identical(fcpp(9L, 300L, c(1, 4, 30), 6, 0, 2L), rwilcox(300L, c(1, 4, 30), 6))
set.seed(9)
expect_identical(fcpp(9L, 300L, c(1, 9, 60), 0, 0, 3L), rsignrank(300L, c(1, 9, 60)))

# rmultinom: integer matrix
f <- function(seed, n, size, prob) {
  argtypes(seed |> type(int), n |> type(int), size |> type(int), prob |> type(vec(double)))
  e <- mersenne_twister(seed)
  rmultinom(e, n, size, prob)
}
fcpp <- ast2ast::translate(f)
set.seed(10)
expect_identical(fcpp(10L, 100L, 25L, c(0.1, 0, 0.3, 0.6)), rmultinom(100L, 25L, c(0.1, 0, 0.3, 0.6)))
set.seed(10)
expect_identical(fcpp(10L, 7L, 40L, c(1.5, 4)), rmultinom(7L, 40L, c(1.5, 4)))
expect_error(fcpp(10L, 7L, 40L, c(-1, 4)), pattern = "negative probability")

# --- invalid and degenerate parameters: same as R ----------------------------------

f <- function(seed, n, a, b, test) {
  argtypes(seed |> type(int), n |> type(int), a |> type(vec(double)), b |> type(vec(double)),
           test |> type(int))
  e <- mersenne_twister(seed)
  if (test == 1L) return(rnorm(e, n, a, b))
  if (test == 2L) return(runif(e, n, a, b))
  if (test == 3L) return(rexp(e, n, a))
  if (test == 4L) return(rgamma(e, n, a, b))
  if (test == 5L) return(rgamma(e, n, a, scale = b))
  if (test == 6L) return(rbeta(e, n, a, b))
  if (test == 7L) return(rchisq(e, n, a))
  if (test == 8L) return(rt(e, n, a))
  if (test == 9L) return(rf(e, n, a, b))
  if (test == 10L) return(rlnorm(e, n, a, b))
  if (test == 11L) return(rlogis(e, n, a, b))
  if (test == 12L) return(rcauchy(e, n, a, b))
  return(rweibull(e, n, a, b))
}
fcpp <- ast2ast::translate(f)
# list(a, b): one invalid, then degenerate but valid
params <- list(
  list(c(0, -1), c(2, 0)), list(c(5, 3), c(3, 3)), list(c(-1, 0), c(Inf, 0)), list(c(-1, 1), c(0, 1)),
  list(c(1, -1), c(0, 1)), list(c(-1, 1), c(0, 1)), list(c(-1, 0), c(0, 0)), list(c(-1, 0), c(Inf, 0)),
  list(c(-1, 1), c(Inf, 3)), list(c(0, -1), c(2, 0)), list(c(0, Inf), c(2, 0)), list(c(0, -1), c(2, 0)),
  list(c(-1, 1), c(1, 0))
)
for (i in seq_along(ref)) {
  invalid <- params[[i]][[1L]]
  degenerate <- params[[i]][[2L]]
  set.seed(11)
  expected <- suppressWarnings(ref[[i]](5L, invalid[1], invalid[2]))
  expect_true(all(is.nan(expected)), info = paste("reference", i))
  expect_warning(res <- fcpp(11L, 5L, invalid[1], invalid[2], i), pattern = "NAs produced", info = paste("test", i))
  expect_equal(res, expected, info = paste("invalid", i))
  set.seed(11)
  expected <- suppressWarnings(ref[[i]](5L, degenerate[1], degenerate[2]))
  res <- suppressWarnings(fcpp(11L, 5L, degenerate[1], degenerate[2], i))
  expect_equal(res, expected, info = paste("degenerate", i))
}
# empty parameter
expect_warning(res <- fcpp(11L, 3L, numeric(0), 1, 1L), pattern = "NAs produced")
expect_identical(res, suppressWarnings(rnorm(3L, numeric(0), 1)))
expect_error(fcpp(11L, -1L, 0, 1, 1L), pattern = "n has to be a non-negative number")

f <- function(seed, n, a, b, k, test) {
  argtypes(seed |> type(int), n |> type(int), a |> type(double), b |> type(double), k |> type(double),
           test |> type(int))
  e <- mersenne_twister(seed)
  if (test == 1L) return(rpois(e, n, a))
  if (test == 2L) return(rbinom(e, n, a, b))
  if (test == 3L) return(rgeom(e, n, b))
  if (test == 4L) return(rnbinom(e, n, a, b))
  if (test == 5L) return(rhyper(e, n, a, b, k))
  if (test == 6L) return(rwilcox(e, n, a, b))
  return(rsignrank(e, n, a))
}
fcpp <- ast2ast::translate(f)
ref <- list(
  function(n, a, b, k) rpois(n, a), function(n, a, b, k) rbinom(n, a, b), function(n, a, b, k) rgeom(n, b),
  function(n, a, b, k) rnbinom(n, a, b), function(n, a, b, k) rhyper(n, a, b, k),
  function(n, a, b, k) rwilcox(n, a, b), function(n, a, b, k) rsignrank(n, a)
)
invalid <- list(c(-1, 0, 0), c(5, 1.5, 0), c(0, 0, 0), c(2, 0, 0), c(3, 4, 8), c(-1, 3, 0), c(-1, 0, 0))
degenerate <- list(c(0, 0, 0), c(5, 1, 0), c(0, 1, 0), c(2, 1, 0), c(3, 4, 7), c(0, 3, 0), c(0, 0, 0))
for (i in seq_along(ref)) {
  p <- invalid[[i]]
  set.seed(12)
  expected <- suppressWarnings(ref[[i]](5L, p[1], p[2], p[3]))
  expect_warning(res <- fcpp(12L, 5L, p[1], p[2], p[3], i), pattern = "NAs produced", info = paste("test", i))
  expect_identical(res, expected, info = paste("invalid", i))
  p <- degenerate[[i]]
  set.seed(12)
  expect_identical(fcpp(12L, 5L, p[1], p[2], p[3], i), ref[[i]](5L, p[1], p[2], p[3]), info = paste("degenerate", i))
}

# above .Machine$integer.max: NA instead of R's double
expect_warning(res <- fcpp(13L, 4L, 1e10, 0, 0, 1L), pattern = "NAs produced")
expect_identical(res, rep(NA_integer_, 4L))
expect_warning(res <- fcpp(13L, 4L, 1e3, 1e-9, 0, 4L), pattern = "NAs produced")
expect_identical(res, rep(NA_integer_, 4L))
expect_warning(res <- fcpp(13L, 4L, 3e9, 10, 5, 5L), pattern = "NAs produced")
expect_identical(res, rep(NA_integer_, 4L))

# const engine
f <- function() {
  g <- function(e) {
    argtypes(e |> type(mersenne_twister) |> const())
    returntype(vec(double))
    rnorm(e, 2L)
  }
  g(mersenne_twister(1L))
}
expect_error(ast2ast::translate(f), pattern = "rnorm: engine cannot be const")

# rmultinom
f <- function(n, size, prob) {
  argtypes(n |> type(int), size |> type(int), prob |> type(vec(double)))
  e <- mersenne_twister(1L)
  rmultinom(e, n, size, prob)
}
fcpp <- ast2ast::translate(f)
expect_error(fcpp(-1L, 5L, c(0.5, 0.5)), pattern = "invalid first argument")
expect_error(fcpp(2L, -5L, c(0.5, 0.5)), pattern = "invalid second argument")
expect_error(fcpp(2L, 5L, c(0.5, NA)), pattern = "NA in probability vector")
expect_error(fcpp(2L, 5L, c(0, 0)), pattern = "no positive probabilities")
set.seed(1)
expect_identical(fcpp(2L, 0L, c(0.5, 0.5)), rmultinom(2L, 0L, c(0.5, 0.5)))
