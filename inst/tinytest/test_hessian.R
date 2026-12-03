library(tinytest)

# Skipped on CRAN: AD compiles are expensive.
if (!at_home()) exit_file("slow: AD compiles; runs at home / CI only")

rosenbrock_hessian <- function(x) {
  matrix(c(1200 * x[[1]]^2 - 400 * x[[2]] + 2, -400 * x[[1]],
           -400 * x[[1]], 200), 2, 2)
}

# --- plain translation: rosenbrock, hessian and hvp ---------------------------

f <- function(x, v, test) {
  argtypes(x |> type(vec(double)), v |> type(vec(double)), test |> type(int))
  rosen <- function(x) {
    argtypes(x |> type(vec(double)))
    returntype(double)
    100 * (x[[2L]] - x[[1L]]^2)^2 + (1 - x[[1L]])^2
  }
  if (test == 1L) return(hessian(rosen, x))
  return(matrix(hvp(rosen, x, v), 2L, 1L))
}
fcpp <- ast2ast::translate(f)
x <- c(-1.2, 1.0)
expect_equal(fcpp(x, x, 1L), rosenbrock_hessian(x))
expect_equal(c(fcpp(x, c(0.3, -2), 2L)), c(rosenbrock_hessian(x) %*% c(0.3, -2)))

# --- gradient: plain, forward and reverse translations -------------------------

f <- function(x) {
  argtypes(x |> type(vec(double)))
  rosen <- function(x) {
    argtypes(x |> type(vec(double)))
    returntype(double)
    100 * (x[[2L]] - x[[1L]]^2)^2 + (1 - x[[1L]])^2
  }
  gradient(rosen, x)
}
x <- c(-1.2, 1.0)
rosenbrock_gradient <- c(-400 * x[[1]] * (x[[2]] - x[[1]]^2) - 2 * (1 - x[[1]]), 200 * (x[[2]] - x[[1]]^2))
expect_equal(ast2ast::translate(f)(x), rosenbrock_gradient)
expect_equal(ast2ast::translate(f, derivative = "forward")(x), rosenbrock_gradient)
expect_equal(ast2ast::translate(f, derivative = "reverse")(x), rosenbrock_gradient)

# --- value_and_gradient: slots in the DSL, list in R --------------------------

f <- function(x) {
  argtypes(x |> type(vec(double)))
  rosen <- function(x) {
    argtypes(x |> type(vec(double)))
    returntype(double)
    100 * (x[[2L]] - x[[1L]]^2)^2 + (1 - x[[1L]])^2
  }
  vg <- value_and_gradient(rosen, x)
  c(vg$value, vg$gradient)
}
rosenbrock_value <- 100 * (x[[2]] - x[[1]]^2)^2 + (1 - x[[1]])^2
expect_equal(ast2ast::translate(f)(x), c(rosenbrock_value, rosenbrock_gradient))
expect_equal(ast2ast::translate(f, derivative = "reverse")(x), c(rosenbrock_value, rosenbrock_gradient))

f <- function(x) {
  argtypes(x |> type(vec(double)))
  rosen <- function(x) {
    argtypes(x |> type(vec(double)))
    returntype(double)
    100 * (x[[2L]] - x[[1L]]^2)^2 + (1 - x[[1L]])^2
  }
  value_and_gradient(rosen, x)
}
res <- ast2ast::translate(f)(x)
expect_equal(res$value, rosenbrock_value)
expect_equal(res$gradient, rosenbrock_gradient)

# --- elementwise functions vs finite differences of an analytic gradient ------

g <- function(x) {
  argtypes(x |> type(vec(double)))
  smooth <- function(x) {
    argtypes(x |> type(vec(double)))
    returntype(double)
    t1 <- sin(x[[1L]]) * exp(x[[2L]]) + log(x[[3L]]) * sqrt(x[[4L]])
    t2 <- x[[1L]] / x[[3L]] + atan(x[[2L]] * x[[4L]]) + tanh(x[[1L]] - x[[4L]])
    t3 <- x[[3L]]^x[[2L]] + cos(x[[4L]])^2 + cosh(x[[2L]]) / sinh(x[[3L]])
    t4 <- tan(x[[1L]] / 4) + asin(x[[2L]] / 3) - acos(x[[4L]] / 5) + abs(x[[1L]] - 2) + log(x[[4L]]) / x[[1L]]
    t1 + t2 * t3 - t4
  }
  hessian(smooth, x)
}
smooth_r <- function(x) {
  t1 <- sin(x[1]) * exp(x[2]) + log(x[3]) * sqrt(x[4])
  t2 <- x[1] / x[3] + atan(x[2] * x[4]) + tanh(x[1] - x[4])
  t3 <- x[3]^x[2] + cos(x[4])^2 + cosh(x[2]) / sinh(x[3])
  t4 <- tan(x[1] / 4) + asin(x[2] / 3) - acos(x[4] / 5) + abs(x[1] - 2) + log(x[4]) / x[1]
  t1 + t2 * t3 - t4
}
hessian_fd <- function(f, x, h = 1e-4) {
  n <- length(x)
  H <- matrix(0, n, n)
  for (i in seq_len(n)) for (j in seq_len(n)) {
    ei <- replace(numeric(n), i, h)
    ej <- replace(numeric(n), j, h)
    H[i, j] <- (f(x + ei + ej) - f(x + ei - ej) - f(x - ei + ej) + f(x - ei - ej)) / (4 * h * h)
  }
  H
}
gcpp <- ast2ast::translate(g)
x <- c(0.7, 0.4, 1.3, 0.9)
H <- gcpp(x)
expect_equal(H, hessian_fd(smooth_r, x), tolerance = 1e-5)
expect_equal(H, t(H))

# --- extra data, forward and reverse translations ------------------------------

# data: columns x1, x2, y
nll <- function(beta, data) {
  argtypes(beta |> type(vec(double)), data |> type(mat(double)))
  loglik <- function(beta, data) {
    argtypes(beta |> type(vec(double)), data |> type(mat(double)))
    returntype(double)
    s <- 0
    for (i in 1L:nrow(data)) {
      eta <- beta[[1L]] * data[i, 1L] + beta[[2L]] * data[i, 2L]
      s <- s + data[i, 3L] * eta - log(1 + exp(eta))
    }
    -s
  }
  hessian(loglik, beta, data)
}
X <- cbind(1, c(-1, -0.5, 0, 0.5, 1, 1.5))
y <- c(0, 0, 1, 0, 1, 1)
beta <- c(0.2, 0.8)
p <- 1 / (1 + exp(-(X %*% beta)))
H_ref <- t(X) %*% (X * c(p * (1 - p)))
D <- cbind(X, y, deparse.level = 0)
expect_equal(ast2ast::translate(nll)(beta, D), H_ref)
expect_equal(ast2ast::translate(nll, derivative = "forward")(beta, D), H_ref)
expect_equal(ast2ast::translate(nll, derivative = "reverse")(beta, D), H_ref)

# --- errors --------------------------------------------------------------------

f <- function(x) {
  argtypes(x |> type(vec(double)))
  h <- function(x) {
    argtypes(x |> type(vec(double)))
    returntype(vec(double))
    x * x
  }
  hessian(h, x)
}
expect_error(ast2ast::translate(f), pattern = "has to return a scalar double")

# --- block ops: %*%, crossprod, tcrossprod vs finite differences ----------------

f <- function(x, test) {
  argtypes(x |> type(vec(double)), test |> type(int))
  mm <- function(x) {
    argtypes(x |> type(vec(double)))
    returntype(double)
    a <- matrix(x[1L:6L], 2L, 3L)
    b <- matrix(x[3L:8L], 3L, 2L)
    k <- matrix(c(1, -2, 0.5, 3, 1.5, -1), 3L, 2L)
    p <- a %*% b
    q <- a %*% k
    p[[1L]] * p[[4L]] - p[[2L]] * p[[3L]] + q[[2L]] * q[[3L]]
  }
  cp <- function(x) {
    argtypes(x |> type(vec(double)))
    returntype(double)
    m <- matrix(x[1L:6L], 3L, 2L)
    s <- crossprod(m)
    s[[1L]] * s[[4L]] - s[[2L]] * s[[3L]] + exp(s[[2L]] / 10)
  }
  tcp <- function(x) {
    argtypes(x |> type(vec(double)))
    returntype(double)
    m <- matrix(x[1L:6L], 2L, 3L)
    s <- tcrossprod(m)
    s[[1L]] * s[[4L]] + sin(s[[3L]])
  }
  if (test == 1L) return(hessian(mm, x))
  if (test == 2L) return(hessian(cp, x))
  return(hessian(tcp, x))
}
mm_r <- function(x) {
  a <- matrix(x[1:6], 2, 3)
  b <- matrix(x[3:8], 3, 2)
  k <- matrix(c(1, -2, 0.5, 3, 1.5, -1), 3, 2)
  p <- a %*% b
  q <- a %*% k
  p[1] * p[4] - p[2] * p[3] + q[2] * q[3]
}
cp_r <- function(x) {
  s <- crossprod(matrix(x[1:6], 3, 2))
  s[1] * s[4] - s[2] * s[3] + exp(s[2] / 10)
}
tcp_r <- function(x) {
  s <- tcrossprod(matrix(x[1:6], 2, 3))
  s[1] * s[4] + sin(s[3])
}
fcpp <- ast2ast::translate(f)
x8 <- c(0.3, -0.7, 1.1, 0.4, -0.2, 0.9, 0.6, -1.3)
expect_equal(fcpp(x8, 1L), hessian_fd(mm_r, x8), tolerance = 1e-5)
expect_equal(fcpp(x8[1:6], 2L), hessian_fd(cp_r, x8[1:6]), tolerance = 1e-5)
expect_equal(fcpp(x8[1:6], 3L), hessian_fd(tcp_r, x8[1:6]), tolerance = 1e-5)

# --- block ops: solve, backsolve, forwardsolve vs finite differences -----------
# the unused triangle of backsolve / forwardsolve depends on x too: it must not count

f <- function(x, test) {
  argtypes(x |> type(vec(double)), test |> type(int))
  sv <- function(x) {
    argtypes(x |> type(vec(double)))
    returntype(double)
    a <- matrix(x[1L:4L], 2L, 2L)
    b <- matrix(x[3L:6L], 2L, 2L)
    s <- solve(a, b)
    v <- solve(a, c(1, 2))
    s[[1L]] * s[[4L]] + s[[2L]] + v[[1L]] * v[[2L]]
  }
  bs <- function(x) {
    argtypes(x |> type(vec(double)))
    returntype(double)
    r <- matrix(x[1L:4L], 2L, 2L)
    b <- matrix(x[3L:6L], 2L, 2L)
    s <- backsolve(r, b)
    s[[1L]] * s[[4L]] + exp(s[[3L]] / 5)
  }
  fs <- function(x) {
    argtypes(x |> type(vec(double)))
    returntype(double)
    l <- matrix(x[1L:4L], 2L, 2L)
    b <- matrix(x[3L:6L], 2L, 2L)
    s <- forwardsolve(l, b)
    s[[1L]] * s[[4L]] - s[[2L]] * s[[2L]]
  }
  if (test == 1L) return(hessian(sv, x))
  if (test == 2L) return(hessian(bs, x))
  return(hessian(fs, x))
}
sv_r <- function(x) {
  a <- matrix(x[1:4], 2, 2)
  s <- solve(a, matrix(x[3:6], 2, 2))
  v <- solve(a, c(1, 2))
  s[1] * s[4] + s[2] + v[1] * v[2]
}
bs_r <- function(x) {
  s <- backsolve(matrix(x[1:4], 2, 2), matrix(x[3:6], 2, 2))
  s[1] * s[4] + exp(s[3] / 5)
}
fs_r <- function(x) {
  s <- forwardsolve(matrix(x[1:4], 2, 2), matrix(x[3:6], 2, 2))
  s[1] * s[4] - s[2] * s[2]
}
fcpp <- ast2ast::translate(f)
x6 <- c(2.1, 0.4, -0.3, 1.7, 0.8, -0.6)
expect_equal(fcpp(x6, 1L), hessian_fd(sv_r, x6), tolerance = 1e-5)
expect_equal(fcpp(x6, 2L), hessian_fd(bs_r, x6), tolerance = 1e-5)
expect_equal(fcpp(x6, 3L), hessian_fd(fs_r, x6), tolerance = 1e-5)

# --- block ops: chol, det vs finite differences ---------------------------------
# chol reads only the upper triangle: x[[2L]] in the lower one of a must not count

f <- function(x, test) {
  argtypes(x |> type(vec(double)), test |> type(int))
  ch <- function(x) {
    argtypes(x |> type(vec(double)))
    returntype(double)
    m <- matrix(x[1L:6L], 3L, 2L)
    r <- chol(crossprod(m))
    a <- matrix(c(x[[1L]] + 5, x[[2L]], x[[3L]], x[[4L]] + 5), 2L, 2L)
    r2 <- chol(a)
    r[[1L]] * r[[4L]] + r[[3L]]^2 + r2[[4L]] * r2[[3L]]
  }
  dt_intern <- function(x) {
    argtypes(x |> type(vec(double)))
    returntype(double)
    a <- matrix(x[1L:9L], 3L, 3L)
    det(a) * det(a) + exp(det(matrix(x[1L:4L], 2L, 2L)) / 10)
  }
  if (test == 1L) return(hessian(ch, x))
  return(hessian(dt_intern, x))
}
ch_r <- function(x) {
  r <- chol(crossprod(matrix(x[1:6], 3, 2)))
  r2 <- chol(matrix(c(x[1] + 5, x[2], x[3], x[4] + 5), 2, 2))
  r[1] * r[4] + r[3]^2 + r2[4] * r2[3]
}
dt_r <- function(x) {
  a <- matrix(x[1:9], 3, 3)
  det(a) * det(a) + exp(det(matrix(x[1:4], 2, 2)) / 10)
}
fcpp <- ast2ast::translate(f)
x9 <- c(1.2, -0.4, 0.7, 0.3, 1.5, -0.8, 0.6, 0.2, -1.1)
H_ch <- fcpp(x9[1:6], 1L)
expect_equal(H_ch, hessian_fd(ch_r, x9[1:6]), tolerance = 1e-5)
expect_equal(H_ch, t(H_ch))
expect_equal(fcpp(x9, 2L), hessian_fd(dt_r, x9), tolerance = 1e-5)

f <- function(x) {
  argtypes(x |> type(vec(double)))
  h <- function(x) {
    argtypes(x |> type(vec(double)))
    returntype(double)
    sum(x)
  }
  hvp(h, x, c(1, 2))
}
expect_error(ast2ast::translate(f)(c(1, 2, 3)), pattern = "x and v differ in length")
