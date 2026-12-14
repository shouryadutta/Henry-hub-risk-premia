# Figures 2 and 4


# Figure 2 ----

# deviation from the average delivery month, in percent
make_figure2_data <- function(m3, m3_no_season_year, m2) {
  fits <- list(m3 = m3, no_season_year = m3_no_season_year, m2 = m2)
  data <- data.frame(dmonth = 1:12, month = month.abb)
  for (name in names(fits)) {
    effect <- fits[[name]]$summary.random$dmonth
    stopifnot("a seasonal effect is not indexed by months 1-12" =
                identical(as.integer(effect$ID), 1:12))
    data[[paste0(name, "_mean")]] <- 100 * effect$mean
    data[[paste0(name, "_lower")]] <- 100 * effect$`0.025quant`
    data[[paste0(name, "_upper")]] <- 100 * effect$`0.975quant`
  }
  data
}


# same layout as Figure 1
plot_figure2 <- function(figure2_data, paths) {
  gas_year_months <- c(4:12, 1:3)
  d <- figure2_data[match(gas_year_months, figure2_data$dmonth), ]
  x <- 1:12
  blue <- "#0072B2"
  band <- adjustcolor(blue, alpha.f = 0.25)
  y_range <- range(d$m3_lower, d$m3_upper, d$no_season_year_lower,
                   d$no_season_year_upper, d$m2_mean)

  for (path in paths) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    if (grepl("\\.pdf$", path)) {
      pdf(path, width = 7, height = 4.5)
    } else {
      png(path, width = 1400, height = 900, res = 200)
    }

    # room for the legend
    plot(x, d$m3_mean, type = "n", xaxt = "n",
         ylim = c(y_range[1] - 0.45 * diff(y_range), y_range[2]),
         xlab = "Delivery month",
         ylab = "Seasonal effect per month held (% of log return)")
    # Nov-Mar
    rect(7.5, par("usr")[3], 12.5, par("usr")[4], col = "grey92", border = NA)
    abline(h = 0, col = "grey50")
    polygon(c(x, rev(x)), c(d$m3_lower, rev(d$m3_upper)), col = band,
            border = NA)
    lines(x, d$no_season_year_lower, lty = 2, col = blue)
    lines(x, d$no_season_year_upper, lty = 2, col = blue)
    lines(x, d$m2_mean, type = "b", lty = 2, pch = 1, col = "grey35")
    lines(x, d$m3_mean, type = "b", pch = 16, lwd = 2, col = blue)
    axis(1, at = x, labels = month.abb[gas_year_months])
    box()
    legend("bottomleft",
           legend = c("M3, posterior mean", "M3, 95% credible band",
                      "Without the season-year effect, 95% band",
                      "M2 (returns independent), posterior mean"),
           col = c(blue, band, blue, "grey35"), lty = c(1, NA, 2, 2),
           lwd = c(2, NA, 1, 1), pch = c(16, 15, NA, 1),
           pt.cex = c(1, 2, 1, 1), bty = "n", cex = 0.75)

    dev.off()
  }
  paths
}


# Figure 4 ----

# estimate and 95% interval for each effect and method, storage at the groups
# nearest -20 and +20
make_figure4_data <- function(m0, covariances, m3c, m3_no_season_year, m3) {
  groups <- m3$summary.random$stor_grp$ID
  at <- groups[sapply(c(-20, 20), function(x) which.min(abs(groups - x)))]
  effects <- c(paste0("k", 1:4), "winter_minus_summer",
               "storage_low", "storage_high")

  # M0
  b <- coef(m0)
  weights_for <- function(effect) {
    if (effect == "winter_minus_summer") {
      return(winter_minus_summer_weights(names(b)))
    }
    w <- setNames(numeric(length(b)), names(b))
    if (effect %in% paste0("k", 1:4)) w[effect] <- 1
    if (effect == "storage_low") w["stor_dev"] <- at[1]
    if (effect == "storage_high") w["stor_dev"] <- at[2]
    w
  }
  rows <- list()
  for (method in names(covariances)) {
    for (effect in effects) {
      w <- weights_for(effect)
      estimate <- sum(w * b)
      se <- sqrt(drop(w %*% covariances[[method]] %*% w))
      rows[[length(rows) + 1]] <- data.frame(
        effect = effect, method = method, estimate = 100 * estimate,
        lower = 100 * (estimate - 1.96 * se),
        upper = 100 * (estimate + 1.96 * se))
    }
  }

  # INLA fits
  fits <- list(m3c = m3c, m3_no_season_year = m3_no_season_year, m3 = m3)
  for (method in names(fits)) {
    fit <- fits[[method]]
    fixed <- fit$summary.fixed[grepl("^k", rownames(fit$summary.fixed)), ]
    storage <- fit$summary.random$stor_grp
    nearest <- sapply(at, function(x) which.min(abs(storage$ID - x)))
    summaries <- rbind(
      fixed[, c("mean", "0.025quant", "0.975quant")],
      fit$summary.lincomb.derived["winter_minus_summer",
                                  c("mean", "0.025quant", "0.975quant")],
      storage[nearest, c("mean", "0.025quant", "0.975quant")]
    )
    stopifnot("expected seven effects" = nrow(summaries) == 7)
    rows[[length(rows) + 1]] <- data.frame(
      effect = effects, method = method,
      estimate = 100 * summaries$mean,
      lower = 100 * summaries$`0.025quant`,
      upper = 100 * summaries$`0.975quant`)
  }

  data <- do.call(rbind, rows)
  data$storage_at <- ifelse(data$effect == "storage_low", at[1],
                     ifelse(data$effect == "storage_high", at[2], NA))
  rownames(data) <- NULL
  data
}


# one panel per effect, plus one for the legend
plot_figure4 <- function(figure4_data, paths) {
  methods <- c(naive = "Naive OLS", driscoll_kraay = "Driscoll-Kraay",
               clustered = "Two-way clustered", m3c = "M3c (crossed effects)",
               m3_no_season_year = "M3 without season-year effect",
               m3 = "M3")
  colours <- c(naive = "#999999", driscoll_kraay = "black",
               clustered = "#666666", m3c = "#D55E00",
               m3_no_season_year = "#56B4E9", m3 = "#0072B2")
  symbols <- c(naive = 1, driscoll_kraay = 16, clustered = 17, m3c = 15,
               m3_no_season_year = 18, m3 = 16)
  storage_at <- unique(na.omit(figure4_data$storage_at))
  titles <- c(k1 = "1 month", k2 = "2 months", k3 = "3 months",
              k4 = "4 months",
              winter_minus_summer = "Winter minus summer, per month held",
              storage_low = sprintf("Storage at %+.1f points, per month held",
                                    storage_at[1]),
              storage_high = sprintf("Storage at %+.1f points, per month held",
                                     storage_at[2]))
  y <- setNames(rev(seq_along(methods)), names(methods))

  for (path in paths) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    if (grepl("\\.pdf$", path)) {
      pdf(path, width = 9.5, height = 5)
    } else {
      png(path, width = 1900, height = 1000, res = 200)
    }
    par(mfrow = c(2, 4), mar = c(4, 1, 2.5, 1))
    for (effect in names(titles)) {
      d <- figure4_data[figure4_data$effect == effect, ]
      plot(NA, xlim = range(d$lower, d$upper, 0), ylim = c(0.5, 6.5),
           yaxt = "n", xlab = "Effect on log return (%)", ylab = "",
           main = titles[[effect]], cex.main = 1)
      abline(v = 0, col = "grey60")
      segments(d$lower, y[d$method], d$upper, y[d$method], lwd = 2,
               col = colours[d$method])
      points(d$estimate, y[d$method], pch = symbols[d$method],
             col = colours[d$method], cex = 1.2)
    }
    plot.new()
    legend("center", legend = methods, col = colours, pch = symbols,
           lty = 1, lwd = 2, bty = "n", cex = 0.9,
           title = "Estimate and 95% interval")
    dev.off()
  }
  paths
}
