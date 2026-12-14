# M1: one mean per horizon, to check INLA against OLS


# PC prior, P(sd > u) = alpha
pc_prior <- function(u = 0.5, alpha = 0.01) {
  list(prec = list(prior = "pc.prec", param = c(u, alpha)))
}


# uses the log-precision marginal, the precision one can fail when it's wide
sd_posterior <- function(fit, precision) {
  i <- match(precision, names(fit$marginals.hyperpar))
  stopifnot("no such hyperparameter in the fit" = !is.na(i))
  INLA::inla.zmarginal(
    INLA::inla.tmarginal(function(x) exp(-x / 2),
                         fit$internal.marginals.hyperpar[[i]]),
    silent = TRUE
  )
}


# no intercept, INLA's default prior on the means. one thread so reruns stay
# close
fit_m1 <- function(analysis) {
  d <- data.frame(r = analysis$r, kf = factor(analysis$k, levels = 1:4))
  INLA::inla(r ~ -1 + kf, data = d, family = "gaussian",
             control.family = list(hyper = pc_prior()),
             control.fixed = list(mean = 0, prec = 0.001),
             control.compute = list(waic = TRUE, dic = TRUE, cpo = TRUE),
             num.threads = "1:1")
}


# stops if a mean is off from OLS by 0.01 points or more
compare_m1_ols <- function(m1, analysis) {
  ols <- lm(r ~ 0 + factor(k), data = analysis)
  interval <- confint(ols)
  fixed <- m1$summary.fixed[paste0("kf", 1:4), ]
  sigma <- sd_posterior(m1, "Precision for the Gaussian observations")

  table <- data.frame(
    term = c(paste0("k", 1:4), "sigma"),
    n = c(as.vector(table(analysis$k)), nrow(analysis)),
    ols_estimate = 100 * c(coef(ols), sigma(ols)),
    ols_se = 100 * c(sqrt(diag(vcov(ols))), NA),
    ols_lower = 100 * c(interval[, 1], NA),
    ols_upper = 100 * c(interval[, 2], NA),
    m1_mean = 100 * c(fixed$mean, sigma$mean),
    m1_sd = 100 * c(fixed$sd, sigma$sd),
    m1_lower = 100 * c(fixed$`0.025quant`, sigma$quant0.025),
    m1_upper = 100 * c(fixed$`0.975quant`, sigma$quant0.975)
  )
  table$difference <- table$m1_mean - table$ols_estimate
  table$sd_ratio <- table$m1_sd / table$ols_se
  rownames(table) <- NULL

  stopifnot("M1's horizon effects do not match the OLS horizon means" =
              all(abs(table$difference[1:4]) < 0.01))
  table
}
