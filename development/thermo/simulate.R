# nuts with named parameters in the draws
run <- function(model, start, data) {
  n_warmup <- 500L
  n_samples <- 1000L
  seed <- 1L
  result <- model(start, data, 4L, n_warmup, n_samples, seed)
  dimnames(result$draws) <- list(NULL, NULL, names(start))
  with_Ka_guest(result)
}

# simulated data: is the true Ka recovered?
dir <- "development/thermo"
source(file.path(dir, "common.R"))
source(file.path(dir, "ida.R"))
source(file.path(dir, "summary.R"))
source(file.path(dir, "plots.R"))
source(file.path(dir, "loo.R"))
source(file.path(dir, "species.R"))

simulate <- function(Ka_dye, Ka, host, dye,
                     guest, I0, ID, IHD) {
  n <- max(lengths(list(host, dye, guest)))
  host <- rep_len(host, n)
  dye <- rep_len(dye, n)
  guest <- rep_len(guest, n)
  # the host concentration is not exactly known
  host <- host * exp(rnorm(1, 0, 0.05))
  h <- vapply(seq_len(n), function(i) {
    if (host[i] == 0) return(0)
    uniroot(function(h) {
      h + dye[i] * Ka_dye * h / (1 + Ka_dye * h) +
        guest[i] * Ka * h / (1 + Ka * h) - host[i]
    }, c(0, host[i]), tol = 1e-13)$root
  }, 0)
  d <- dye / (1 + Ka_dye * h)
  # each measurement has its own intensities
  sapply(1:3, function(m) {
    f <- exp(rnorm(3, 0, 0.05))
    mu <- I0 * f[1] + ID * f[2] * d +
      IHD * f[3] * (dye - d)
    rnorm(n, mu, 0.01 * mu)
  })
}

# --- IDA ---------------------------------
set.seed(1)
guest <- seq(0, 60, length.out = 15)
signal <- simulate(
  Ka_dye = 1, Ka = 2, host = 10, dye = 10,
  guest = guest, I0 = 5, ID = 3, IHD = 30
)
data <- thermo_data(
  signal, host = 10, dye = 10,
  guest = guest, Ka_dye = 1
)
ida_cpp <- ast2ast::translate(ida, thermo_types)
start <- ida_start(
  m = 3, log_Ka_guest = 0,
  log_sigma = log(0.05),
  log_signal_free_dye = 0,
  log_signal_host_dye = 0,
  log_Ka_dye = 0
)
time <- system.time(
  result <- run(ida_cpp, start, data)
)
report("IDA (true Ka: 2)", result)
print(time[["elapsed"]])
