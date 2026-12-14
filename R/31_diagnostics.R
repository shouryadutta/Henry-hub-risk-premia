# checks on M3's predictions, marginal likelihood and convexity term


# random returns from each season and horizon
loo_rows <- function(analysis, per_cell = 4, seed = 1) {
  set.seed(seed)
  cells <- split(seq_len(nrow(analysis)), list(analysis$season, analysis$k))
  sort(unlist(lapply(cells, function(rows) sample(rows, per_cell)), use.names = FALSE))
}


# refit without each return in turn and compare with INLA's own PIT and CPO
exact_loo <- function(analysis, segment_A, segment_spans, fit, rows,
                      cores = 8, ...) {
  one <- function(i) {
    left_out <- analysis
    left_out$r[i] <- NA
    refit <- fit_m3(left_out, segment_A, segment_spans, predict = TRUE, ...)
    marginal <- refit$marginals.fitted.values[[i]]
    stopifnot("no predictive marginal for the left-out return" = !is.null(marginal))
    noise <- sqrt(1 / refit$summary.hyperpar[
      "Precision for the Gaussian observations", "mean"])
    y <- analysis$r[i]
    c(pit = INLA::inla.emarginal(function(x) stats::pnorm((y - x) / noise),
                                 marginal),
      density = INLA::inla.emarginal(
        function(x) stats::dnorm((y - x) / noise) / noise, marginal))
  }
  results <- parallel::mclapply(rows, one, mc.cores = cores,
                                mc.preschedule = FALSE)
  failed <- !vapply(results, is.numeric, logical(1))
  if (any(failed)) stop(sum(failed), " refits failed: ",
                        paste(utils::head(unlist(results[failed]), 2), collapse = "; "))
  results <- do.call(rbind, results)
  data.frame(row = rows, k = analysis$k[rows], season = analysis$season[rows],
             exact_pit = results[, "pit"], inla_pit = fit$cpo$pit[rows],
             exact_log_density = log(results[, "density"]),
             inla_log_density = log(fit$cpo$cpo[rows]))
}


# median |z| is 0.67 if the predictions are calibrated
summarise_exact_loo <- function(loo, model) {
  by_season <- lapply(c(W = "W", S = "S"), function(s) {
    p <- loo$exact_pit[loo$season == s]
    c(returns = length(p), middle = sum(p > 0.25 & p < 0.75),
      median_abs_z = stats::median(abs(stats::qnorm(p))))
  })
  difference <- loo$exact_log_density - loo$inla_log_density
  data.frame(model = model, returns = nrow(loo),
             pit_correlation = stats::cor(loo$exact_pit, loo$inla_pit),
             pit_mean_abs_difference = mean(abs(loo$exact_pit - loo$inla_pit)),
             log_density_median_difference = stats::median(difference),
             log_density_largest_difference = difference[which.max(abs(difference))],
             winter_returns = by_season$W[["returns"]],
             winter_middle = by_season$W[["middle"]],
             winter_median_abs_z = by_season$W[["median_abs_z"]],
             summer_returns = by_season$S[["returns"]],
             summer_middle = by_season$S[["middle"]],
             summer_median_abs_z = by_season$S[["median_abs_z"]])
}


# share of PITs in the middle half and in the outer 10%
pit_shares <- function(fit, analysis, model) {
  pit <- fit$cpo$pit
  groups <- c(list(all = rep(TRUE, length(pit)),
                   winter = analysis$season == "W",
                   summer = analysis$season == "S"),
              stats::setNames(lapply(1:4, function(k) analysis$k == k),
                              paste0("k", 1:4)))
  for (s in c("W", "S")) for (k in 1:4) {
    groups[[paste0(s, k)]] <- analysis$season == s & analysis$k == k
  }
  do.call(rbind, lapply(names(groups), function(g) {
    p <- pit[groups[[g]]]
    data.frame(model = model, group = g, returns = length(p),
               middle = mean(p > 0.25 & p < 0.75),
               outer = mean(p < 0.05 | p > 0.95),
               median_abs_z = stats::median(abs(stats::qnorm(p))))
  }))
}


# does the log marginal likelihood depend on the prior of the month effects?
month_prior_check <- function(analysis, segment_A, segment_spans,
                              sds = c(100, 1, 0.1), cores = 8) {
  jobs <- rbind(
    expand.grid(model = c("seasonal", "M3"), form = c("months", "rate"),
                prior_sd = sds, stringsAsFactors = FALSE),
    data.frame(model = c("seasonal", "M3"), form = "none", prior_sd = NA))
  one <- function(i) {
    job <- jobs[i, ]
    full <- job$model == "M3"
    fit <- fit_m3(analysis, segment_A, segment_spans,
                  season = job$form != "none", storage = full,
                  season_year = full, one_rate = job$form == "rate",
                  month_sd = if (is.na(job$prior_sd)) 100 else job$prior_sd)
    contrast <- if (job$form == "none") c(mean = NA, sd = NA) else
      unlist(fit$summary.lincomb.derived["winter_minus_summer", c("mean", "sd")])
    cbind(job, waic = fit$waic$waic, lpml = sum(log(fit$cpo$cpo)),
          log_ml = fit$mlik[1, 1], ws_mean = 100 * contrast[["mean"]],
          ws_sd = 100 * contrast[["sd"]])
  }
  results <- parallel::mclapply(seq_len(nrow(jobs)), one, mc.cores = cores,
                                mc.preschedule = FALSE)
  failed <- !vapply(results, is.data.frame, logical(1))
  if (any(failed)) stop(sum(failed), " fits failed")
  do.call(rbind, results)
}


# premium and hedge ratios with and without the season-year effect
season_year_check <- function(draws, samples, gammas = c(2, 5, 10)) {
  sa2 <- array(samples$variance[, "season_year"], dim(draws$mu))
  given_zero <- exp(draws$mu + (draws$V_add - sa2) / 2) - 1
  ratio <- function(pi, V) {
    variance <- (exp(V) - 1) * (1 + pi)^2
    list(pi = pi, variance = variance)
  }
  published <- ratio(draws$arithmetic, draws$V)
  without <- ratio(given_zero, draws$V - sa2)
  rows <- list()
  for (season in c("winter", "summer", "all")) {
    months <- switch(season, winter = winter_months,
                     summer = setdiff(1:12, winter_months), all = 1:12)
    for (k in 1:4) {
      premium <- 100 * stats::median(season_mean(draws$arithmetic, season, k))
      premium_zero <- 100 * stats::median(season_mean(given_zero, season, k))
      for (gamma in gammas) {
        h <- function(r) stats::median(1 + season_mean(r$pi / r$variance, season, k) / gamma)
        predictive <- mean(sapply(months, function(m) {
          p <- published$pi[, m, k]
          1 + mean(p) / (gamma * (mean(published$variance[, m, k]) + stats::var(p)))
        }))
        rows[[length(rows) + 1]] <- data.frame(
          season = season, horizon = k, gamma = gamma,
          premium = premium, premium_given_zero = premium_zero,
          half_sigma_a2 = 100 * stats::median(samples$variance[, "season_year"]) / 2,
          hedge = h(published), hedge_without_sigma_a2 = h(without),
          hedge_predictive = predictive)
      }
    }
  }
  do.call(rbind, rows)
}


# only the log marginal likelihood is comparable here
structure_check <- function(fits, labels, analysis) {
  do.call(rbind, lapply(seq_along(fits), function(i) {
    fit <- fits[[i]]
    pit <- pit_shares(fit, analysis, labels[i])
    effects <- key_effects(fit, "structure", labels[i])
    cbind(effects[, c("model", "term", "storage_at", "mean", "sd", "lower",
                      "upper")],
          waic = fit$waic$waic, lpml = sum(log(fit$cpo$cpo)),
          log_ml = fit$mlik[1, 1],
          pit_middle_all = pit$middle[pit$group == "all"],
          pit_middle_winter = pit$middle[pit$group == "winter"],
          pit_middle_summer = pit$middle[pit$group == "summer"])
  }))
}


# which shocks' convexity ends up in the seasonal profile? simulated without a
# premium. "strip" has the same market volatility all year, "market" has no
# winter strip, "both" is M3
convexity_attribution <- function(analysis, segment_A, segment_spans,
                                  calibration, m3, seeds = 1:36, cores = 8) {
  base <- m3_volatilities(m3)
  flat <- sqrt((5 * base[["market_w"]]^2 + 7 * base[["market_s"]]^2) / 12)
  worlds <- list(strip = replace(base, c("market_w", "market_s"), flat),
                 market = replace(base, c("strip_w", "strip_s"), 1e-6),
                 both = base)
  jobs <- expand.grid(seed = seeds, world = names(worlds),
                      stringsAsFactors = FALSE)
  one <- function(i) {
    job <- jobs[i, ]
    sim <- simulate_realistic(analysis, calibration, job$seed,
                              sds = worlds[[job$world]])
    fit <- fit_m3(sim$returns, segment_A, segment_spans)
    data.frame(world = job$world, seed = job$seed,
               estimate = 100 * fit$summary.lincomb.derived[
                 "winter_minus_summer", "mean"],
               winter_specific = sim$convexity[["strip"]],
               all = sim$convexity[["all"]])
  }
  results <- do.call(rbind, parallel::mclapply(seq_len(nrow(jobs)), one,
                                               mc.cores = cores,
                                               mc.preschedule = FALSE))
  do.call(rbind, lapply(names(worlds), function(w) {
    r <- results[results$world == w, ]
    data.frame(world = w, simulations = nrow(r), estimate = mean(r$estimate),
               mc_se = stats::sd(r$estimate) / sqrt(nrow(r)),
               winter_specific = mean(r$winter_specific), all = mean(r$all))
  }))
}


# data against the simulations of check 7
check7_kurtosis <- function(analysis, calibration, m3, seeds = 1:20) {
  kurtosis <- function(x) mean((x - mean(x))^4) / stats::var(x)^2
  by_horizon <- function(r, k) sapply(1:4, function(h) kurtosis(r[k == h]))
  sds <- m3_volatilities(m3)
  simulated <- sapply(seeds, function(seed) {
    sim <- simulate_realistic(analysis, calibration, seed, sds = sds)
    by_horizon(sim$returns$r, analysis$k)
  })
  data.frame(horizon = 1:4, data = by_horizon(analysis$r, analysis$k),
             simulated_median = apply(simulated, 1, stats::median))
}
