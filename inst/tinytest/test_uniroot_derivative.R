library(tinytest)

if (!at_home()) exit_file("slow: AD compiles; runs at home / CI only")

# exp(theta1) * x^2 - exp(theta2) = 0: 3 * x = 3 * exp((theta2 - theta1) / 2)
theta <- c(0.4, 1.1)
value <- 3 * exp((theta[2] - theta[1]) / 2)
expected_gradient <- value * c(-0.5, 0.5)
expected_hessian <- value * matrix(c(0.25, -0.25, -0.25, 0.25), 2)

# --- plain translation: jacobian (forward), gradient / hessian (reverse) ------
f <- function(theta, test) {
  argtypes(theta |> type(vec(double)), test |> type(int))
  scaled_root <- function(theta) {
    argtypes(theta |> type(vec(double)))
    returntype(double)
    parabola <- function(x, p) {
      argtypes(x |> type(double), p |> type(vec(double)))
      returntype(double)
      p[[1L]] * x * x - p[[2L]]
    }
    p <- exp(theta)
    3 * uniroot(parabola, c(0, 10), 1e-12, 100L, p)$root
  }
  scaled_root_vector <- function(theta) {
    argtypes(theta |> type(vec(double)))
    returntype(vec(double))
    parabola <- function(x, p) {
      argtypes(x |> type(double), p |> type(vec(double)))
      returntype(double)
      p[[1L]] * x * x - p[[2L]]
    }
    p <- exp(theta)
    root <- uniroot(parabola, c(0, 10), 1e-12, 100L, p)$root
    c(3 * root, root * root)
  }
  # df/dx = 0 at the root x = 0
  flat_root <- function(theta) {
    argtypes(theta |> type(vec(double)))
    returntype(double)
    cubic <- function(x, p) {
      argtypes(x |> type(double), p |> type(vec(double)))
      returntype(double)
      x * x * x - p[[1L]]
    }
    uniroot(cubic, c(0, 1), 1e-12, 100L, theta)$root
  }
  if (test == 1L) return(gradient(scaled_root, theta))
  if (test == 2L) return(hessian(scaled_root, theta))
  if (test == 3L) return(jacobian(scaled_root_vector, theta))
  gradient(flat_root, theta)
}
fcpp <- ast2ast::translate(f)
expect_equal(as.vector(fcpp(theta, 1L)), expected_gradient)
expect_equal(fcpp(theta, 2L), expected_hessian)
# second row: x^2 = exp(theta2 - theta1)
expect_equal(
  fcpp(theta, 3L),
  rbind(expected_gradient, exp(theta[2] - theta[1]) * c(-1, 1), deparse.level = 0)
)
expect_error(fcpp(c(0, 0), 4L), "not differentiable")

# --- translate(derivative = "forward") ----------------------------------------
f <- function(theta) {
  argtypes(theta |> type(vec(double)))
  parabola <- function(x, p) {
    argtypes(x |> type(double), p |> type(vec(double)))
    returntype(double)
    p[[1L]] * x * x - p[[2L]]
  }
  jac <- matrix(0.0, 1L, 2L)
  for (i in 1L:2L) {
    seed(theta, i)
    p <- exp(theta)
    y <- 3 * uniroot(parabola, c(0, 10), 1e-12, 100L, p)$root
    d <- get_dot(y)
    jac[1L, i] <- d[[1L]]
    unseed(theta, i)
  }
  jac
}
fcpp <- ast2ast::translate(f, derivative = "forward")
expect_equal(fcpp(theta), matrix(expected_gradient, 1))

# --- uniroot inside the rhs of cvode (reverse) --------------------------------
# rate^2 = k: y' = -rate * y, y = exp(-sqrt(k) * t)
times <- c(0, 0.5, 1)
f <- function(theta, times) {
  argtypes(theta |> type(vec(double)), times |> type(vec(double)))
  solution <- function(theta, times) {
    argtypes(theta |> type(vec(double)), times |> type(vec(double)))
    returntype(vec(double))
    decay <- function(t, y, ydot, k) {
      argtypes(
        t |> type(double) |> ref(),
        y |> type(borrow_vec(double)) |> ref(),
        ydot |> type(borrow_vec(double)) |> ref(),
        k |> type(vec(double)) |> ref()
      )
      returntype(void)
      rate_equation <- function(x, k) {
        argtypes(x |> type(double), k |> type(vec(double)))
        returntype(double)
        x * x - k[[1L]]
      }
      rate <- uniroot(rate_equation, c(0, 10), 1e-12, 100L, k)$root
      ydot[[1L]] <- -rate * y[[1L]]
    }
    y0 <- c(1.0)
    c(cvode(decay, y0, times, theta, cvode_options(reltol = 1e-10, abstol = 1e-12, sensitivity = "adjoint")))
  }
  jacobian(solution, theta, times)
}
fcpp <- ast2ast::translate(f, derivative = "reverse")
k <- 0.49
expect_equal(
  as.vector(fcpp(k, times)), -times / (2 * sqrt(k)) * exp(-sqrt(k) * times),
  tolerance = 1e-6
)

# --- uniroot inside nuts: x = theta, standard normal --------------------------
f <- function(theta0) {
  argtypes(theta0 |> type(vec(double)))
  log_posterior <- function(theta) {
    argtypes(theta |> type(vec(double)))
    returntype(double)
    line <- function(x, p) {
      argtypes(x |> type(double), p |> type(vec(double)))
      returntype(double)
      2 * x - 2 * p[[1L]]
    }
    x <- uniroot(line, c(-1000, 1000), 1e-12, 200L, theta)$root
    -0.5 * x * x
  }
  nuts(log_posterior, theta0, 500L, 2000L, 2L, 1L)
}
result <- ast2ast::translate(f)(0.5)
expect_true(abs(mean(result$draws)) < 0.1)
expect_equal(sd(result$draws), 1, tolerance = 0.1)
