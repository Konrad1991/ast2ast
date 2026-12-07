library(ast2ast)

# y ~ normal(a + b * x, sigma)
# a ~ normal(0, 10), b ~ normal(0, 10), sigma ~ exponential(1)
# theta = c(a, b, log_sigma)
types_f <- function() {
  new_type(Data, slots(
    y |> type(vec(double)),
    x |> type(vec(double))
  ))
}

lm_nuts <- function(theta0, data) {
  argtypes(
    theta0 |> type(vec(double)),
    data |> type(Data)
  )

  log_post <- function(theta, data) {
    argtypes(
      theta |> type(vec(double)),
      data |> type(Data)
    )
    returntype(double)

    a <- theta[[1L]]
    b <- theta[[2L]]

    log_sigma <- theta[[3L]]
    sigma <- exp(log_sigma)

    mu <- a + b * data$x

    log_posterior <- sum(dnorm(data$y, mu, sigma, log = TRUE))
    log_posterior <- log_posterior + dnorm(a, 0, 10, log = TRUE)
    log_posterior <- log_posterior + dnorm(b, 0, 10, log = TRUE)
    log_posterior <- log_posterior + dexp(sigma, 1, log = TRUE)
    # Jacobian of sigma = exp(log_sigma)
    log_posterior <- log_posterior + log_sigma
    log_posterior
  }

  nuts(
    log_post, theta0, 1000L, 2000L, 4L, 42L,
    nuts_options(n_threads = 4L), data
  )
}
fcpp <- translate(lm_nuts, types_f = types_f)

set.seed(1234)
x <- rnorm(100)
y <- 1.5 + 2 * x + rnorm(100, sd = 0.7)
d <- structure(list(y = y, x = x), class = "Data")
time <- system.time(
  r <- fcpp(c(0, 0, 0), d)
)
print(time[["elapsed"]])

dimnames(r$draws) <- list(
  NULL, NULL, c("a", "b", "log_sigma")
)
posterior::summarise_draws(
  posterior::as_draws_array(r$draws)
)
sum(r$divergent)

library(brms)
# 0 + Intercept: brms centers x otherwise and
# the prior would not be on a itself
fit <- brm(
  y ~ 0 + Intercept + x,
  data = data.frame(y, x),
  family = gaussian(),
  prior = c(
    prior(normal(0, 10), class = "b"),
    prior(exponential(1), class = "sigma")
  ),
  warmup = 1000,
  iter = 3000,
  chains = 4,
  cores = 4,
  init = 0,
  seed = 42
)
t_chain <- rowSums(
  rstan::get_elapsed_time(fit$fit)
)
max(t_chain)
summary(fit)
fit <- lm(y ~ x)
c(coef(fit), log(sigma(fit)))
