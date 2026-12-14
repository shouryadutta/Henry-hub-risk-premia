# M3c: M2 plus storage and crossed delivery-month and sampling-date effects.
# Only a comparison, its storage curve picks up the price level even when there
# is no storage effect (check 5). M3 uses the storage functions here too.


# 20 equal-width bins, one of them is empty
storage_groups <- function(stor_dev) {
  INLA::inla.group(stor_dev, n = 20)
}


# interpolate between the two groups around zero
normal_storage_weights <- function(groups) {
  weights <- numeric(length(groups))
  below <- max(which(groups <= 0))
  above <- min(which(groups >= 0))
  if (below == above) {
    weights[below] <- 1
  } else {
    weights[below] <- groups[above] / (groups[above] - groups[below])
    weights[above] <- -groups[below] / (groups[above] - groups[below])
  }
  weights
}


# storage is pinned to zero at normal storage, so k1-k4 mean the same as in M0
fit_m3c <- function(analysis) {
  stor_grp <- storage_groups(analysis$stor_dev)
  groups <- sort(unique(stor_grp))
  at_normal <- matrix(normal_storage_weights(groups), nrow = 1)
  contrast <- INLA::inla.make.lincomb(dmonth = winter_minus_summer_months())
  names(contrast) <- "winter_minus_summer"

  d <- data.frame(r = analysis$r, kf = factor(analysis$k, levels = 1:4),
                  dmonth = analysis$dmonth, stor_grp = stor_grp,
                  tau = analysis$tau,
                  deliv_id = analysis$deliv_id, samp_id = analysis$samp_id)
  INLA::inla(r ~ -1 + kf +
               f(dmonth, tau, model = "iid", constr = TRUE, values = 1:12,
                 hyper = free_months()) +
               f(stor_grp, tau, model = "rw2", scale.model = TRUE, values = groups,
                 constr = FALSE, extraconstr = list(A = at_normal, e = 0),
                 hyper = pc_prior()) +
               f(deliv_id, model = "iid", hyper = pc_prior()) +
               f(samp_id, model = "iid", hyper = pc_prior()),
             data = d, family = "gaussian", scale = 1 / analysis$tau,
             lincomb = contrast,
             control.family = list(hyper = pc_prior()),
             control.fixed = list(mean = 0, prec = 0.001),
             control.compute = list(waic = TRUE, dic = TRUE, cpo = TRUE),
             num.threads = "1:1")
}


# in percent, with M0's straight line next to it
storage_curve <- function(fit, analysis, m0) {
  effect <- fit$summary.random$stor_grp
  stopifnot("storage curve not zero at normal storage" =
              abs(sum(normal_storage_weights(effect$ID) * 100 * effect$mean)) <
              0.01)

  # INLA may round the group values, take the nearest
  stor_grp <- storage_groups(analysis$stor_dev)
  group <- sapply(stor_grp, function(x) which.min(abs(effect$ID - x)))
  dates <- !duplicated(analysis$samp_id)
  data.frame(
    stor_dev = effect$ID,
    returns = tabulate(group, nbins = nrow(effect)),
    dates = tabulate(group[dates], nbins = nrow(effect)),
    mean = 100 * effect$mean,
    sd = 100 * effect$sd,
    lower = 100 * effect$`0.025quant`,
    median = 100 * effect$`0.5quant`,
    upper = 100 * effect$`0.975quant`,
    m0_linear = 100 * coef(m0)[["stor_dev"]] * effect$ID
  )
}


# the ticks are the sampling dates
plot_storage_curve <- function(curve, analysis, model, paths) {
  d <- curve
  blue <- "#0072B2"
  band <- adjustcolor(blue, alpha.f = 0.25)
  storage_by_date <- analysis$stor_dev[!duplicated(analysis$samp_id)]

  for (path in paths) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    if (grepl("\\.pdf$", path)) {
      pdf(path, width = 7, height = 4.5)
    } else {
      png(path, width = 1400, height = 900, res = 200)
    }

    plot(d$stor_dev, d$mean, type = "n",
         xlim = range(d$stor_dev, storage_by_date),
         ylim = range(d$lower, d$upper, d$m0_linear),
         xlab = "Storage deviation from the five-year average (%)",
         ylab = "Storage effect per month held (%)")
    abline(h = 0, col = "grey50")
    abline(v = 0, col = "grey50", lty = 3)
    polygon(c(d$stor_dev, rev(d$stor_dev)), c(d$lower, rev(d$upper)),
            col = band, border = NA)
    lines(d$m0_linear ~ d$stor_dev, lty = 2)
    lines(d$stor_dev, d$mean, type = "b", pch = 16, lwd = 2, col = blue)
    rug(storage_by_date, col = "grey40")
    # the curves slope down, so there's room top right
    legend("topright",
           legend = c(paste0(model, ", posterior mean"),
                      "95% credible band", "M0 (OLS, linear)"),
           col = c(blue, band, "black"), lty = c(1, NA, 2),
           lwd = c(2, NA, 1), pch = c(16, 15, NA), pt.cex = c(1, 2, 1),
           bty = "n", cex = 0.8)

    dev.off()
  }
  paths
}
