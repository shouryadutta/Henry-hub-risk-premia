# M2: M1 plus a seasonal profile


# twelve month effects that sum to zero, per month held (weight tau in f()).
# their prior is free_months() in 15_m3.R
fit_m2 <- function(analysis, u = 0.5) {
  d <- data.frame(r = analysis$r, kf = factor(analysis$k, levels = 1:4),
                  dmonth = analysis$dmonth, tau = analysis$tau)
  INLA::inla(r ~ -1 + kf +
               f(dmonth, tau, model = "iid", constr = TRUE, values = 1:12,
                 hyper = free_months()),
             data = d, family = "gaussian",
             control.family = list(hyper = pc_prior(u)),
             control.fixed = list(mean = 0, prec = 0.001),
             control.compute = list(waic = TRUE, dic = TRUE, cpo = TRUE),
             num.threads = "1:1")
}


# prior sensitivity ----

# in percent
m2_summary <- function(m2) {
  fixed <- m2$summary.fixed[paste0("kf", 1:4), ]
  season <- m2$summary.random$dmonth
  sigma <- sd_posterior(m2, "Precision for the Gaussian observations")
  # only there if the sd of the month effects is estimated
  if ("Precision for dmonth" %in% names(m2$marginals.hyperpar)) {
    sigma_season <- sd_posterior(m2, "Precision for dmonth")
  } else {
    sigma_season <- list(mean = NA_real_, quant0.025 = NA_real_,
                         quant0.975 = NA_real_)
  }

  data.frame(
    term = c(paste0("k", 1:4), month.abb, "sigma", "sigma_season"),
    mean = 100 * c(fixed$mean, season$mean, sigma$mean, sigma_season$mean),
    lower = 100 * c(fixed$`0.025quant`, season$`0.025quant`,
                    sigma$quant0.025, sigma_season$quant0.025),
    upper = 100 * c(fixed$`0.975quant`, season$`0.975quant`,
                    sigma$quant0.975, sigma_season$quant0.975)
  )
}


# u halved and doubled against the main fit
compare_m2_priors <- function(m2_prior_half, m2, m2_prior_double) {
  fits <- list(u0.25 = m2_prior_half, u0.5 = m2, u1 = m2_prior_double)
  table <- data.frame(term = m2_summary(m2)$term)
  for (prior in names(fits)) {
    summary <- m2_summary(fits[[prior]])
    for (column in c("mean", "lower", "upper")) {
      table[[paste0(column, "_", prior)]] <- summary[[column]]
    }
  }

  width_main <- table$upper_u0.5 - table$lower_u0.5
  for (prior in c("u0.25", "u1")) {
    table[[paste0("shift_", prior)]] <- table[[paste0("mean_", prior)]] -
      table$mean_u0.5
    table[[paste0("width_ratio_", prior)]] <-
      (table[[paste0("upper_", prior)]] - table[[paste0("lower_", prior)]]) /
      width_main
  }
  table
}
