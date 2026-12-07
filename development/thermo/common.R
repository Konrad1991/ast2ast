# concentrations in uM, Ka in 1/uM
thermo_types <- function() {
  new_type(
    ThermoData,
    slots(
      host |> type(vec(double)),
      dye |> type(vec(double)),
      guest |> type(vec(double)),
      Ka_dye |> type(double),
      signal |> type(mat(double))
    )
  )
  new_layout(
    Binding, double,
    names = c("Ka_dye", "Ka_guest", "host", "dye", "guest")
  )
  # followed by log_signal_free_dye_1..m,
  # log_signal_host_dye_1..m
  new_layout(
    Theta, double,
    names = c(
      "log_Ka_ratio", "log_sigma",
      "mean_log_signal_free_dye",
      "mean_log_signal_host_dye",
      "log_sd_signal_free_dye",
      "log_sd_signal_host_dye",
      "log_host_factor",
      "log_Ka_dye"
    )
  )
}

# nuts samples log_Ka_ratio: append log_Ka_guest
# to the draws, the plots and summaries use it
with_Ka_guest <- function(result) {
  draws <- result$draws
  log_Ka_guest <- draws[, , "log_Ka_ratio"] + draws[, , "log_Ka_dye"]
  dims <- dim(draws)
  result$draws <- array(
    c(draws, log_Ka_guest),
    c(dims[1:2], dims[3] + 1),
    dimnames = list(NULL, NULL, c(dimnames(draws)[[3]], "log_Ka_guest"))
  )
  result
}

# free host in R, also for many draws at once
# Newton always converges from h = 0
solve_free_host <- function(Ka, host, dye, guest,
                            Ka_dye) {
  h <- 0 * Ka * host
  for (k in 1:50) {
    f <- h + dye * Ka_dye * h / (1 + Ka_dye * h) +
      guest * Ka * h / (1 + Ka * h) - host
    df <- 1 + dye * Ka_dye / (1 + Ka_dye * h)^2 +
      guest * Ka / (1 + Ka * h)^2
    h <- h - f / df
  }
  h
}

# signal: one column per measurement
thermo_data <- function(signal, host, dye,
                        guest = 0,
                        Ka_dye = 0) {
  n <- nrow(signal)
  structure(
    list(
      host = rep_len(host, n),
      dye = rep_len(dye, n),
      guest = rep_len(guest, n),
      Ka_dye = Ka_dye,
      # priors expect signals around 1
      signal = signal / mean(signal)
    ),
    class = "ThermoData"
  )
}
