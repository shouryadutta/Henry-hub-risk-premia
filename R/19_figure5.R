# Figure 5 and the era contrasts, from M3b


# one row per gas year and month, one column per draw
sample_m3b_seasonal <- function(m3b, n = 4000, seed = 1) {
  samples <- INLA::inla.posterior.sample(n, m3b,
                                         selection = list(dmonth = 0),
                                         seed = seed)
  100 * sapply(samples, function(s) s$latent[, 1])
}


# a gas year can fall in two eras
era_cells <- function(analysis) {
  d <- unique(analysis[, c("delivery", "era", "gy_idx", "dmonth")])
  data.frame(era = as.character(d$era), dmonth = d$dmonth,
             cell = (d$gy_idx - 1) * 12 + d$dmonth)
}


# average profile of each era, per draw
era_profile_samples <- function(seasonal_samples, analysis) {
  cells <- era_cells(analysis)
  eras <- levels(analysis$era)
  profiles <- lapply(eras, function(era) {
    t(sapply(1:12, function(month) {
      rows <- cells$cell[cells$era == era & cells$dmonth == month]
      colMeans(seasonal_samples[rows, , drop = FALSE])
    }))
  })
  setNames(profiles, eras)
}


make_figure5_data <- function(seasonal_samples, analysis) {
  cells <- era_cells(analysis)
  profiles <- era_profile_samples(seasonal_samples, analysis)
  rows <- lapply(names(profiles), function(era) {
    p <- profiles[[era]]
    data.frame(
      era = era, dmonth = 1:12, month = month.abb,
      delivery_months = as.vector(table(factor(cells$dmonth[cells$era == era],
                                               levels = 1:12))),
      mean = rowMeans(p),
      lower = apply(p, 1, quantile, probs = 0.025),
      upper = apply(p, 1, quantile, probs = 0.975)
    )
  })
  do.call(rbind, rows)
}


# winter minus summer in each era, then the differences between eras
era_contrasts <- function(seasonal_samples, analysis) {
  profiles <- era_profile_samples(seasonal_samples, analysis)
  key <- function(era) gsub("[- ]", "_", tolower(era))
  contrast <- lapply(profiles, function(p) {
    colSums(winter_minus_summer_months() * p)
  })
  summarise <- function(name, x) {
    data.frame(contrast = name, mean = mean(x),
               lower = unname(quantile(x, 0.025)),
               upper = unname(quantile(x, 0.975)), p_positive = mean(x > 0))
  }

  eras <- names(contrast)
  rows <- lapply(eras, function(era) {
    summarise(paste0("winter_minus_summer_", key(era)), contrast[[era]])
  })
  pairs <- utils::combn(eras, 2)
  for (i in seq_len(ncol(pairs))) {
    rows[[length(rows) + 1]] <- summarise(
      paste0(key(pairs[2, i]), "_minus_", key(pairs[1, i])),
      contrast[[pairs[2, i]]] - contrast[[pairs[1, i]]])
  }
  table <- do.call(rbind, rows)
  rownames(table) <- NULL
  table
}


# one panel per era, the last one is rho with its prior
plot_figure5 <- function(figure5_data, m3b, paths) {
  gas_year_months <- c(4:12, 1:3)
  x <- 1:12
  blue <- "#0072B2"
  band <- adjustcolor(blue, alpha.f = 0.25)
  titles <- c("pre-shale" = "Pre-shale (deliveries to 2008)",
              "shale" = "Shale (2009-2015)",
              "LNG export" = "LNG export (2016 on)")
  y_range <- range(figure5_data$lower, figure5_data$upper)

  rho <- INLA::inla.smarginal(m3b$marginals.hyperpar[["GroupRho for dmonth"]])
  grid <- seq(-0.99, 0.99, by = 0.01)
  prior <- INLA::inla.pc.dcor1(grid, u = 0.7, alpha = 0.7)

  for (path in paths) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    if (grepl("\\.pdf$", path)) {
      pdf(path, width = 10, height = 3.4)
    } else {
      png(path, width = 2000, height = 680, res = 200)
    }
    par(mfrow = c(1, 4), mar = c(4, 4, 2.5, 1))

    for (era in unique(figure5_data$era)) {
      d <- figure5_data[figure5_data$era == era, ]
      d <- d[match(gas_year_months, d$dmonth), ]
      plot(x, d$mean, type = "n", xaxt = "n", ylim = y_range,
           xlab = "Delivery month", ylab = "Seasonal effect per month held (%)",
           main = titles[[era]], cex.main = 0.95)
      rect(7.5, par("usr")[3], 12.5, par("usr")[4], col = "grey92",
           border = NA)
      abline(h = 0, col = "grey50")
      polygon(c(x, rev(x)), c(d$lower, rev(d$upper)), col = band,
              border = NA)
      lines(x, d$mean, type = "b", pch = 16, lwd = 2, col = blue)
      axis(1, at = x, labels = substr(month.abb[gas_year_months], 1, 1),
           cex.axis = 0.75, padj = -0.5)
      box()
    }

    plot(rho$x, rho$y, type = "l", lwd = 2, col = blue, xlim = c(-1, 1),
         ylim = c(0, 1.3 * max(rho$y)),
         xlab = expression("Year-to-year correlation " * rho),
         ylab = "Density", main = "Stability of the profile", cex.main = 0.95)
    lines(grid, prior, lty = 2)
    legend("topleft", legend = c("Posterior", "Prior (pc.cor1)"),
           col = c(blue, "black"), lty = c(1, 2), lwd = c(2, 1), bty = "n",
           cex = 0.8)
    dev.off()
  }
  paths
}
