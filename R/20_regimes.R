# M3 split at 2016 (start of the LNG-export era), and Figure 3


period_returns <- function(analysis, period) {
  cut <- as.Date("2016-01-01")
  keep <- switch(period,
                 before_2016 = analysis$delivery < cut,
                 from_2016 = analysis$delivery >= cut)
  analysis[keep, ]
}


# segments and storage groups are rebuilt for each period
fit_m3_period <- function(analysis, trading_days, period) {
  returns <- period_returns(analysis, period)
  segments <- build_segments(returns, trading_days)
  spans <- segment_loadings(returns, segments)
  fit_m3(returns, segment_matrices(spans, nrow(returns), nrow(segments)),
         spans)
}


# separate fits, so the variances just add up for the difference
compare_periods <- function(before, from) {
  effects <- function(fit) {
    fixed <- fit$summary.fixed[paste0("k", 1:4), ]
    storage <- fit$summary.random$stor_grp
    nearest <- sapply(c(-20, 20), function(x) which.min(abs(storage$ID - x)))
    s <- rbind(fixed[, c("mean", "sd", "0.025quant", "0.975quant")],
               fit$summary.lincomb.derived["winter_minus_summer",
                                           c("mean", "sd", "0.025quant",
                                             "0.975quant")],
               storage[nearest, c("mean", "sd", "0.025quant", "0.975quant")])
    data.frame(term = c(paste0("k", 1:4), "winter_minus_summer",
                        "storage_minus_20", "storage_plus_20"),
               storage_at = c(rep(NA, 5), storage$ID[nearest]),
               mean = 100 * s$mean, sd = 100 * s$sd,
               lower = 100 * s$`0.025quant`, upper = 100 * s$`0.975quant`)
  }
  b <- effects(before)
  f <- effects(from)
  difference <- f$mean - b$mean
  difference_sd <- sqrt(f$sd^2 + b$sd^2)
  table <- data.frame(
    panel = "effect", term = b$term,
    before_storage_at = b$storage_at, from_storage_at = f$storage_at,
    before_mean = b$mean, before_lower = b$lower, before_upper = b$upper,
    from_mean = f$mean, from_lower = f$lower, from_upper = f$upper,
    difference = difference,
    difference_lower = difference - 1.96 * difference_sd,
    difference_upper = difference + 1.96 * difference_sd
  )

  sds_before <- hyperparameter_sds(before)
  sds_from <- hyperparameter_sds(from)
  sds_from <- sds_from[match(sds_before$component, sds_from$component), ]
  sds <- data.frame(
    panel = "sd", term = sds_before$component,
    before_storage_at = NA, from_storage_at = NA,
    before_mean = sds_before$median, before_lower = sds_before$lower,
    before_upper = sds_before$upper,
    from_mean = sds_from$median, from_lower = sds_from$lower,
    from_upper = sds_from$upper,
    difference = NA, difference_lower = NA, difference_upper = NA
  )
  rbind(table, sds)
}


stack_storage_curves <- function(fits, analyses, models, m0) {
  curves <- lapply(seq_along(fits), function(i) {
    data.frame(model = models[[i]],
               storage_curve(fits[[i]], analyses[[i]], m0))
  })
  do.call(rbind, curves)
}


# first model shaded, second in orange, M0 dashed grey
plot_storage_curves <- function(curves, analysis, paths) {
  models <- unique(curves$model)
  stopifnot("expected two models" = length(models) == 2)
  first <- curves[curves$model == models[1], ]
  second <- curves[curves$model == models[2], ]
  blue <- "#0072B2"
  orange <- "#D55E00"
  band <- adjustcolor(blue, alpha.f = 0.25)
  storage_by_date <- analysis$stor_dev[!duplicated(analysis$samp_id)]
  m0_line <- curves[!duplicated(curves$stor_dev), ]
  m0_line <- m0_line[order(m0_line$stor_dev), ]

  for (path in paths) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    if (grepl("\\.pdf$", path)) {
      pdf(path, width = 7, height = 4.5)
    } else {
      png(path, width = 1400, height = 900, res = 200)
    }

    plot(first$stor_dev, first$mean, type = "n",
         xlim = range(curves$stor_dev, storage_by_date),
         ylim = range(curves$lower, curves$upper, curves$m0_linear),
         xlab = "Storage deviation from the five-year average (%)",
         ylab = "Storage effect per month held (%)")
    abline(h = 0, col = "grey50")
    abline(v = 0, col = "grey50", lty = 3)
    polygon(c(first$stor_dev, rev(first$stor_dev)),
            c(first$lower, rev(first$upper)), col = band, border = NA)
    lines(second$stor_dev, second$lower, lty = 2, col = orange)
    lines(second$stor_dev, second$upper, lty = 2, col = orange)
    lines(m0_line$stor_dev, m0_line$m0_linear, lty = 2, col = "grey40")
    lines(first$stor_dev, first$mean, type = "b", pch = 16, lwd = 2,
          col = blue)
    lines(second$stor_dev, second$mean, type = "b", pch = 17, lwd = 2,
          col = orange)
    rug(storage_by_date, col = "grey40")
    # legend goes above the plot
    labels <- c(paste0(models[1], ", posterior mean"),
                paste0(models[1], ", 95% band"),
                paste0(models[2], ", posterior mean"),
                paste0(models[2], ", 95% band"), "M0 (OLS, linear)")
    legend("bottom", inset = c(0, 1.02), xpd = NA, ncol = 3,
           legend = labels,
           text.width = 1.15 * max(strwidth(labels, cex = 0.75)),
           col = c(blue, band, orange, orange, "grey40"),
           lty = c(1, NA, 1, 2, 2), lwd = c(2, NA, 2, 1, 1),
           pch = c(16, 15, 17, NA, NA), pt.cex = c(1, 2, 1, 1, 1),
           bty = "n", cex = 0.75)

    dev.off()
  }
  paths
}
