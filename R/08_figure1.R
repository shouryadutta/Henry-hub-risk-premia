# Figure 1 and the list of extreme returns


# mean in %
make_figure1_data <- function(analysis) {
  analysis |>
    dplyr::summarise(n = dplyr::n(), mean = 100 * mean(r),
                     .by = c(dmonth, k)) |>
    dplyr::arrange(k, dmonth)
}


# April to March, winter shaded
plot_figure1 <- function(figure1_data, paths) {
  gas_year_months <- c(4:12, 1:3)

  # delivery months in rows, horizons in columns
  mean_return <- sapply(1:4, function(horizon) {
    one_horizon <- figure1_data[figure1_data$k == horizon, ]
    one_horizon$mean[match(gas_year_months, one_horizon$dmonth)]
  })
  colours <- c("black", "#0072B2", "#D55E00", "#009E73")
  symbols <- c(16, 17, 15, 18)

  for (path in paths) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    if (grepl("\\.pdf$", path)) {
      pdf(path, width = 7, height = 4.5)
    } else {
      png(path, width = 1400, height = 900, res = 200)
    }

    matplot(1:12, mean_return, type = "n", xaxt = "n",
            xlab = "Delivery month", ylab = "Mean log return (%)")
    # Nov-Mar
    rect(7.5, par("usr")[3], 12.5, par("usr")[4], col = "grey92", border = NA)
    abline(h = 0, col = "grey50")
    matlines(1:12, mean_return, type = "b", lty = 1, pch = symbols,
             col = colours)
    axis(1, at = 1:12, labels = month.abb[gas_year_months])
    legend("bottomleft", legend = paste("Horizon", 1:4), col = colours,
           pch = symbols, lty = 1, bty = "n", cex = 0.8)

    dev.off()
  }
  paths
}


# 0.5 in logs is about +65% or -39%
extreme_returns <- function(analysis, limit = 0.5) {
  columns <- c("delivery", "k", "price_date", "price_t", "final", "r")
  extremes <- analysis[abs(analysis$r) > limit, columns]
  extremes[order(extremes$delivery, extremes$k), ]
}
