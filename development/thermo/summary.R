# all parameters are sampled on the log scale,
# the table shows them on the natural scale
report <- function(name, result) {
  draws <- exp(result$draws)
  parameters <- dimnames(draws)[[3]]
  parameters <- sub("mean_log_", "median_", parameters)
  dimnames(draws)[[3]] <- sub("log_", "", parameters)

  table <- as.data.frame(posterior::summarise_draws(
    posterior::as_draws_array(draws),
    median = median,
    ~ quantile(.x, c(0.025, 0.975)),
    Rhat = posterior::rhat,
    ess_bulk = posterior::ess_bulk,
    ess_tail = posterior::ess_tail
  ))
  estimates <- c("median", "2.5%", "97.5%")
  table[estimates] <- signif(table[estimates], 3)
  table$Rhat <- round(table$Rhat, 3)
  first <- intersect(c("Ka_guest", "Ka_dye", "Ka_ratio"), table$variable)
  table <- table[c(
    match(first, table$variable),
    which(!table$variable %in% first)
  ), ]
  ess <- c("ess_bulk", "ess_tail")
  table[ess] <- round(table[ess])

  cat("\n", name, "\n", sep = "")
  printed <- table
  printed[estimates] <- lapply(table[estimates], function(x) {
    vapply(x, format, "", scientific = FALSE)
  })
  print(printed, row.names = FALSE)
  cat(sprintf(
    "divergent: %d, leapfrog steps: median %g, max %g\n",
    sum(result$divergent),
    median(result$n_leapfrog), max(result$n_leapfrog)
  ))
  invisible(table)
}
