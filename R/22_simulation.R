# check 5: fit M3 and M3c to simulated returns where the truth is known


# simulated returns on the real dates. the log price is a random walk (14% per
# sqrt(month), half-month steps). storage follows the price level but predicts
# nothing
#   premium              log units per month held, January first
#   independent_storage  storage from a separate price path
#   calibration          storage response from the data, see 24_calibration.R
#   seasonal_volatility  17.3% in Nov-Mar and 13.2% otherwise, with drift
#                        -sigma^2/2 so the arithmetic premium is zero
simulate_returns <- function(analysis, premium, seed,
                             independent_storage = FALSE,
                             calibration = NULL,
                             seasonal_volatility = FALSE) {
  set.seed(seed)
  month_index <- function(date) {
    as.integer(format(date, "%Y")) * 12 + as.integer(format(date, "%m"))
  }
  sampled <- month_index(analysis$samp_date)
  delivered <- month_index(analysis$delivery)
  months <- sort(unique(sampled))
  lags <- if (is.null(calibration)) 0 else length(calibration$response) - 1
  times <- seq(min(sampled) - max(13, lags + 1), max(delivered), by = 0.5)
  random_walk <- if (seasonal_volatility) {
    heating <- ((floor(times) - 1) %% 12 + 1) %in% c(11, 12, 1, 2, 3)
    step_sd <- ifelse(heating, 0.173, 0.132) * sqrt(0.5)
    function() cumsum(rnorm(length(times), mean = -step_sd^2 / 2, sd = step_sd))
  } else {
    function() cumsum(rnorm(length(times), sd = 0.14 * sqrt(0.5)))
  }
  level_at <- function(path, t) path[match(t, times)]

  X <- random_walk()
  if (is.null(calibration)) {
    storage_from <- function(path) {
      trailing <- sapply(months, function(t) {
        mean(level_at(path, seq(t - 12, t, by = 0.5)))
      })
      -30 * (level_at(path, months) - trailing) +
        rnorm(length(months), sd = 5)
    }
  } else {
    # AR(1), starts from its stationary distribution
    span <- seq(min(months), max(months))
    innovations <- c(rnorm(1),
                     sqrt(1 - calibration$ar_rho^2) * rnorm(length(span) - 1))
    ar <- calibration$ar_sd * as.numeric(
      stats::filter(innovations, calibration$ar_rho, method = "recursive"))
    ar <- ar[match(months, span)]
    # storage responds to current and past price changes
    grid <- seq(min(months) - lags - 1, max(months))
    storage_from <- function(path) {
      change <- diff(level_at(path, grid))
      response <- stats::filter(change, calibration$response,
                                method = "convolution", sides = 1)
      calibration$mean + as.numeric(response)[match(months, grid[-1])] + ar
    }
  }
  storage <- storage_from(X)

  simulated <- analysis
  simulated$r <- level_at(X, delivered - 0.5) - level_at(X, sampled) -
    rnorm(nrow(analysis), sd = 0.03) + analysis$tau * premium[analysis$dmonth]
  if (independent_storage) storage <- storage_from(random_walk())
  simulated$stor_dev <- storage[match(sampled, months)]
  simulated
}


# true effects with seasonal volatility. no arithmetic premium, so in logs only
# -sigma^2/2 is left
convexity_truth <- function(analysis) {
  month_index <- function(date) {
    as.integer(format(date, "%Y")) * 12 + as.integer(format(date, "%m"))
  }
  sampled <- month_index(analysis$samp_date)
  delivered <- month_index(analysis$delivery)
  times <- seq(min(sampled) - 13, max(delivered), by = 0.5)
  heating <- ((floor(times) - 1) %% 12 + 1) %in% c(11, 12, 1, 2, 3)
  cumulative <- cumsum(ifelse(heating, 0.173, 0.132)^2 * 0.5)
  V <- cumulative[match(delivered - 0.5, times)] -
    cumulative[match(sampled, times)]
  mean_r <- tapply(-V / 2, list(analysis$dmonth, analysis$k), mean)
  beta <- colMeans(mean_r)
  deviation <- sweep(mean_r, 2, beta)
  tau <- tapply(analysis$tau, list(analysis$dmonth, analysis$k), mean)
  season <- rowSums(deviation * tau) / rowSums(tau^2)
  c(stats::setNames(100 * beta, paste0("k", 1:4)),
    winter_minus_summer = 100 * sum(winter_minus_summer_months() * season))
}


simulation_worlds <- function(m2) {
  list("no effects" = list(premium = rep(0, 12), independent = FALSE),
       "M2 profile" = list(premium = m2$summary.random$dmonth$mean,
                           independent = FALSE),
       "independent storage" = list(premium = rep(0, 12),
                                    independent = TRUE),
       "seasonal volatility" = list(premium = rep(0, 12), independent = FALSE,
                                    seasonal_volatility = TRUE))
}


# one row per world, seed, model and effect
simulation_check <- function(analysis, segment_A, segment_spans, m2,
                             seeds = 1:5) {
  worlds <- simulation_worlds(m2)
  rows <- list()
  for (world in names(worlds)) {
    w <- worlds[[world]]
    true_contrast <- 100 * sum(winter_minus_summer_months() * w$premium)
    truth <- c(winter_minus_summer = true_contrast)
    if (isTRUE(w$seasonal_volatility)) truth <- convexity_truth(analysis)
    for (seed in seeds) {
      simulated <- simulate_returns(
        analysis, w$premium, seed, w$independent,
        seasonal_volatility = isTRUE(w$seasonal_volatility))
      fits <- list(M3 = fit_m3(simulated, segment_A, segment_spans),
                   M3c = fit_m3c(simulated))
      for (model in names(fits)) {
        effects <- key_effects(fits[[model]], world, model)
        effects$seed <- seed
        effects$truth <- unname(ifelse(effects$term %in% names(truth),
                                       truth[effects$term], 0))
        effects$covers <- effects$lower <= effects$truth &
          effects$truth <= effects$upper
        rows[[length(rows) + 1]] <- effects
      }
    }
  }
  do.call(rbind, rows)
}


# covered is the number of seeds whose interval has the truth in it
summarise_simulation <- function(simulation) {
  groups <- unique(simulation[, c("check", "model", "term")])
  rows <- lapply(seq_len(nrow(groups)), function(i) {
    g <- simulation[simulation$check == groups$check[i] &
                      simulation$model == groups$model[i] &
                      simulation$term == groups$term[i], ]
    data.frame(world = groups$check[i], model = groups$model[i],
               term = groups$term[i], truth = g$truth[1],
               mean = mean(g$mean), smallest = min(g$mean),
               largest = max(g$mean), covered = sum(g$covers),
               seeds = nrow(g))
  })
  do.call(rbind, rows)
}


# change in storage over the next month per 10% return
storage_feedback <- function(returns) {
  one <- returns[returns$k == 1, c("samp_date", "r", "stor_dev")]
  one <- one[order(one$samp_date), ]
  month <- as.integer(format(one$samp_date, "%Y")) * 12 +
    as.integer(format(one$samp_date, "%m"))
  following <- match(month + 1, month)
  change <- one$stor_dev[following] - one$stor_dev
  keep <- !is.na(change)
  data.frame(pairs = sum(keep),
             slope_per_10pct = 0.1 * unname(coef(lm(change ~ one$r))[2]),
             correlation = cor(change[keep], one$r[keep]),
             storage_sd = sd(one$stor_dev))
}


# data, simulated prices, independent prices
compare_feedback <- function(analysis, seeds = 1:5) {
  rows <- list(cbind(source = "data", seed = NA, storage_feedback(analysis)))
  for (independent in c(FALSE, TRUE)) {
    for (seed in seeds) {
      simulated <- simulate_returns(analysis, rep(0, 12), seed, independent)
      source <- if (independent) "independent storage" else "simulated prices"
      rows[[length(rows) + 1]] <- cbind(source = source, seed = seed,
                                        storage_feedback(simulated))
    }
  }
  do.call(rbind, rows)
}
