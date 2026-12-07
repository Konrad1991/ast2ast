# simulated data: is the true Ka recovered?
dir <- "development/thermo"
source(file.path(dir, "common.R"))
source(file.path(dir, "ida.R"))
ida_cpp <- ast2ast::translate(ida, thermo_types)
source(file.path(dir, "summary.R"))
source(file.path(dir, "plots.R"))
source(file.path(dir, "loo.R"))
source(file.path(dir, "species.R"))

# nuts with named parameters in the draws
run <- function(model, start, data) {
  result <- model(start, data, 4L, n_warmup, n_samples, seed)
  dimnames(result$draws) <- list(NULL, NULL, names(start))
  with_Ka_guest(result)
}

# --- IDA: paper data ---------------------
lines <- readLines(
  "~/Documents/Thermosimfit/Paper/IDA.txt"
)
lines <- lines[nzchar(lines)]
d <- read.table(
  text = lines[!grepl("var", lines)]
)
signal <- matrix(d[, 2], ncol = 3)
data <- thermo_data(
  signal, host = 4.3, dye = 6,
  guest = d[seq_len(nrow(signal)), 1] * 1e6,
  Ka_dye = 17
)
start <- ida_start(
  m = 3, log_Ka_guest = log(100),
  log_sigma = log(0.02),
  log_signal_free_dye = -2,
  log_signal_host_dye = 1.4,
  log_Ka_dye = log(17)
)
n_warmup <- 2000L
n_samples <- 4000L
seed <- 1234L
time <- system.time(
  result <- run(ida_cpp, start, data)
)
print(time[["elapsed"]])
name <- "IDA"
report(name, result)
# host concentration in uM
quantile(
  4.3 * exp(result$draws[, , "log_host_factor"]),
  c(0.025, 0.5, 0.975)
)
print(plot_traces(result, data))
print(plot_diagnostics(result, data))
check_k(result, data)
# species <- ida_species(result, data)
# plot_species(species)
# dev.off()
