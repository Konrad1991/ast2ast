# IDA: guest varies, host and dye are constant
#
# h: free host, root of free_host
# x[i] = hd / dye: fraction of dye bound to the host
# mu[i, m] = signal_free_dye[m] * (1 - x[i]) +
#            signal_host_dye[m] * x[i]
# signal[i, m] ~ N(mu[i, m], sigma * mu[i, m])
#
# signal_free_dye = I0 + ID * dye
# signal_host_dye = I0 + IHD * dye
ida <- function(theta0, data, n_threads, n_samples, n_warmup, seed) {
  argtypes(
    theta0 |> type(named_vec(Theta)),
    data |> type(ThermoData),
    n_threads |> type(int),
    n_samples |> type(int),
    n_warmup |> type(int),
    seed |> type(int)
  )

  # p(theta|data) = p(data|theta) · p(theta) / p(data)
  # On the log scale:
  # log p(theta|data) = log p(theta) + log p(data|theta) - log p(data)
  # - p(theta|data): posterior
  # - p(theta): prior
  # - p(data|theta): likelihood
  # - p(data): evidence, a normalising constant that
  # doesn't depend on theta. NUTS doesn't need it.

  # log (p(theta | data)) = log(p(theta)) + log(p(data|theta))
  log_posterior <- function(theta, data) {
    argtypes(
      theta |> type(named_vec(Theta)),
      data |> type(ThermoData)
    )
    returntype(double)

    free_host <- function(h, p) {
      argtypes(
        h |> type(double),
        p |> type(named_vec(Binding))
      )
      returntype(double)

      hd <- p[["dye"]] * p[["Ka_dye"]] * h / (1 + p[["Ka_dye"]] * h)
      hg <- p[["guest"]] * p[["Ka_guest"]] * h / (1 + p[["Ka_guest"]] * h)
      h + hd + hg - p[["host"]]
    }
    n <- nrow(data$signal)
    m <- ncol(data$signal)

    log_Ka_ratio <- theta[["log_Ka_ratio"]]
    log_sigma <- theta[["log_sigma"]]
    mean_log_signal_free_dye <- theta[["mean_log_signal_free_dye"]]
    mean_log_signal_host_dye <- theta[["mean_log_signal_host_dye"]]
    log_sd_signal_free_dye <- theta[["log_sd_signal_free_dye"]]
    log_sd_signal_host_dye <- theta[["log_sd_signal_host_dye"]]
    log_host_factor <- theta[["log_host_factor"]]
    log_Ka_dye <- theta[["log_Ka_dye"]]
    # IDA mainly determines the ratio Ka_guest / Ka_dye:
    # sampling Ka_guest directly gives a narrow ridge
    # in the posterior and very long trajectories.
    # The shift is linear, thus no Jacobian is needed.
    log_Ka_guest <- log_Ka_dye + log_Ka_ratio
    # the layout covers only the first 8 entries
    log_signal_free_dye <- numeric(m)
    log_signal_host_dye <- numeric(m)
    for (j in 1L:m) {
      log_signal_free_dye[[j]] <- theta[[8L + j]]
      log_signal_host_dye[[j]] <- theta[[8L + m + j]]
    }
    sigma <- exp(log_sigma)
    Ka_dye <- exp(log_Ka_dye)
    sd_signal_free_dye <- exp(log_sd_signal_free_dye)
    sd_signal_host_dye <- exp(log_sd_signal_host_dye)

    # Calc log(p(theta))
    # -------------------------------------------------
    # priors: placeholder values
    # + log_sigma: log-Jacobian of exp()
    lp <- dnorm(log_Ka_guest, 1, 4, TRUE)
    lp <- lp + dexp(sigma, 10, TRUE) + log_sigma
    lp <- lp + dnorm(mean_log_signal_free_dye, 0, 2, TRUE)
    lp <- lp + dnorm(mean_log_signal_host_dye, 0, 2, TRUE)
    # few measurements barely determine the spread:
    # a prior which allows 0 gives divergent transitions
    lp <- lp + dnorm(log_sd_signal_free_dye, log(0.1), 0.5, TRUE)
    lp <- lp + dnorm(log_sd_signal_host_dye, log(0.1), 0.5, TRUE)
    # host concentration is only known to about 10%
    lp <- lp + dnorm(log_host_factor, 0, 0.1, TRUE)
    # Ka_dye is only known to about 15%
    lp <- lp + dnorm(log_Ka_dye, log(data$Ka_dye), 0.15, TRUE)
    for (j in 1L:m) {
      lp <- lp + dnorm(log_signal_free_dye[[j]], mean_log_signal_free_dye, sd_signal_free_dye, TRUE)
      lp <- lp + dnorm(log_signal_host_dye[[j]], mean_log_signal_host_dye, sd_signal_host_dye, TRUE)
    }

    # Calc log(p(data|theta))
    # -------------------------------------------------
    p <- vector("Binding")
    p[["Ka_dye"]] <- Ka_dye
    p[["Ka_guest"]] <- exp(log_Ka_guest)
    for (i in 1L:n) {
      host <- data$host[[i]] * exp(log_host_factor)
      p[["host"]] <- host
      p[["dye"]] <- data$dye[[i]]
      p[["guest"]] <- data$guest[[i]]
      h <- uniroot(free_host, c(0, host), 1e-12, 200L, p)$root
      x <- Ka_dye * h / (1 + Ka_dye * h)
      for (j in 1L:m) {
        mu <- exp(log_signal_free_dye[[j]]) * (1 - x) + exp(log_signal_host_dye[[j]]) * x
        lp <- lp + dnorm(data$signal[i, j], mu, sigma * mu, TRUE)
      }
    }
    lp
  }

  nuts(
    log_posterior, theta0,
    n_warmup, n_samples, 4L, seed,
    nuts_options(n_threads = n_threads),
    data
  )
}

# m: number of measurements
# same order as the Theta layout
ida_start <- function(m, log_Ka_guest, log_sigma,
                      log_signal_free_dye,
                      log_signal_host_dye,
                      log_Ka_dye) {
  c(
    log_Ka_ratio = log_Ka_guest - log_Ka_dye,
    log_sigma = log_sigma,
    mean_log_signal_free_dye = log_signal_free_dye,
    mean_log_signal_host_dye = log_signal_host_dye,
    log_sd_signal_free_dye = log(0.1),
    log_sd_signal_host_dye = log(0.1),
    log_host_factor = 0,
    log_Ka_dye = log_Ka_dye,
    setNames(
      rep(log_signal_free_dye, m),
      paste0("log_signal_free_dye_", seq_len(m))
    ),
    setNames(
      rep(log_signal_host_dye, m),
      paste0("log_signal_host_dye_", seq_len(m))
    )
  )
}
