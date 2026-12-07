library(ggplot2)

# do the chains overlap?
plot_traces <- function(result, data) {
  draws <- result$draws
  chain_values <- list(
    "Ka guest [1/M]" = exp(draws[, , "log_Ka_guest"]) * 1e6,
    "sigma (relative noise)" = exp(draws[, , "log_sigma"]),
    "host [uM]" = data$host[1] * exp(draws[, , "log_host_factor"]),
    "Ka dye [1/M]" = exp(draws[, , "log_Ka_dye"]) * 1e6
  )
  traces <- do.call(rbind, lapply(names(chain_values), function(name) {
    values <- chain_values[[name]]
    data.frame(
      parameter = name,
      draw = c(row(values)),
      chain = factor(col(values)),
      value = c(values)
    )
  }))
  traces$parameter <- factor(traces$parameter, names(chain_values))
  ggplot(traces, aes(draw, value, colour = chain)) +
    geom_line(alpha = 0.5) +
    facet_wrap(~parameter, scales = "free_y", ncol = 1) +
    guides(colour = guide_legend(
      override.aes = list(alpha = 1, linewidth = 1)
    )) +
    labs(y = NULL)
}

# is the noise constant, independent and normal?
plot_diagnostics <- function(result, data) {
  m <- ncol(data$signal)
  theta <- apply(result$draws, 3, median)

  # fitted signals at the posterior median
  Ka_guest <- exp(theta[["log_Ka_guest"]])
  host <- data$host * exp(theta[["log_host_factor"]])
  Ka_dye <- exp(theta[["log_Ka_dye"]])
  h <- solve_free_host(
    Ka_guest, host, data$dye, data$guest, Ka_dye
  )
  x <- Ka_dye * h / (1 + Ka_dye * h)
  fitted <- sapply(seq_len(m), function(j) {
    free_dye <- paste0("log_signal_free_dye_", j)
    host_dye <- paste0("log_signal_host_dye_", j)
    exp(theta[[free_dye]]) * (1 - x) +
      exp(theta[[host_dye]]) * x
  })
  residual <- c((data$signal - fitted) /
    (exp(theta[["log_sigma"]]) * fitted))
  measurement <- factor(c(col(data$signal)))

  residuals <- data.frame(
    fitted = c(fitted),
    guest = rep(data$guest, m),
    quantile = qnorm(ppoints(length(residual)))[rank(residual)],
    residual = residual,
    measurement = measurement
  )
  residual_plot <- function(x, title, xlab) {
    ggplot(residuals, aes({{ x }}, residual, colour = measurement)) +
      geom_hline(yintercept = c(-2, 2), linetype = "dotted") +
      geom_hline(yintercept = 0) +
      geom_point(size = 2) +
      labs(title = title, x = xlab, y = "residual / sigma")
  }
  # residuals are standardised: the ideal qq line is y = x
  qq <- ggplot(residuals, aes(quantile, residual, colour = measurement)) +
    geom_abline(slope = 1, intercept = 0) +
    geom_point(size = 2) +
    labs(
      title = "normal noise?",
      x = "normal quantile", y = "residual / sigma"
    )
  cowplot::plot_grid(
    residual_plot(fitted, "constant noise?", "fitted signal"),
    residual_plot(guest, "independent noise?", "guest [uM]"),
    qq,
    ncol = 1, align = "v"
  )
}
