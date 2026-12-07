# log likelihood of each data point per draw
# (draws x chains x data points)
ida_log_lik <- function(result, data) {
  draws <- result$draws
  n <- nrow(data$signal)
  m <- ncol(data$signal)
  Ka_guest <- exp(draws[, , "log_Ka_guest"])
  sigma <- exp(draws[, , "log_sigma"])
  host_factor <- exp(draws[, , "log_host_factor"])
  Ka_dye <- exp(draws[, , "log_Ka_dye"])
  log_lik <- array(0, c(dim(draws)[1:2], n * m))
  for (i in seq_len(n)) {
    h <- solve_free_host(
      Ka_guest, data$host[i] * host_factor,
      data$dye[i], data$guest[i], Ka_dye
    )
    x <- Ka_dye * h / (1 + Ka_dye * h)
    for (j in seq_len(m)) {
      free_dye <- exp(
        draws[, , paste0("log_signal_free_dye_", j)]
      )
      host_dye <- exp(
        draws[, , paste0("log_signal_host_dye_", j)]
      )
      mu <- free_dye * (1 - x) + host_dye * x
      log_lik[, , (j - 1) * n + i] <- dnorm(
        data$signal[i, j], mu, sigma * mu, log = TRUE
      )
    }
  }
  log_lik
}

# data points with k > 0.7 are too influential
check_k <- function(result, data, limit = 0.7) {
  log_lik <- ida_log_lik(result, data)
  loo <- loo::loo(
    log_lik,
    r_eff = loo::relative_eff(exp(log_lik))
  )
  k <- loo$diagnostics$pareto_k
  cat(sprintf(
    "largest k: %.2f, %d of %d data points > %.1f\n",
    max(k), sum(k > limit), length(k), limit
  ))
  points <- data.frame(
    measurement = c(col(data$signal)),
    guest = rep(data$guest, ncol(data$signal)),
    k = round(k, 2)
  )
  points <- points[order(-k), ]
  print(head(points, 5), row.names = FALSE)
  invisible(loo)
}
