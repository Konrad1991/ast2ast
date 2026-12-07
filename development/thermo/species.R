# draw with the highest posterior density
map_draw <- function(result) {
  best <- which(
    result$lp == max(result$lp), arr.ind = TRUE
  )[1, ]
  result$draws[best[1], best[2], ]
}

# free dye (d) and bound dye (hd) in uM at the MAP
ida_species <- function(result, data) {
  theta <- map_draw(result)
  Ka_dye <- exp(theta[["log_Ka_dye"]])
  h <- solve_free_host(
    exp(theta[["log_Ka_guest"]]),
    data$host * exp(theta[["log_host_factor"]]),
    data$dye, data$guest, Ka_dye
  )
  d <- data$dye / (1 + Ka_dye * h)
  data.frame(
    guest = data$guest,
    d = d,
    hd = data$dye - d
  )
}

plot_species <- function(species) {
  colours <- c("#257de0", "#f47230")
  ink <- "#666666"
  old <- par(
    mar = c(4, 4.5, 2.5, 1), las = 1, bty = "l",
    col.axis = ink, fg = ink
  )
  on.exit(par(old))
  values <- species[c("d", "hd")]
  matplot(
    species$guest, values,
    type = "b", pch = 16:17, lty = 1, lwd = 2,
    col = colours, ylim = c(0, max(values)),
    main = "dye at the MAP",
    xlab = "guest [uM]", ylab = "concentration [uM]"
  )
  legend(
    "right", c("free dye (d)", "bound dye (hd)"),
    col = colours, pch = 16:17, lwd = 2, bty = "n"
  )
}
