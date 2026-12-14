# check 5 with storage calibrated to the data. there, storage reacts to price
# changes with a delay, mostly after three to four months. doing the same with
# an independent price path shows the bias in M3's storage curve


# s is the storage deviation, dp the monthly log price change (averaged over
# contracts)
monthly_series <- function(returns) {
  month <- function(date) {
    as.integer(format(date, "%Y")) * 12 + as.integer(format(date, "%m"))
  }
  d <- data.frame(delivery = returns$delivery, k = returns$k,
                  t = month(returns$samp_date), r = returns$r,
                  s = returns$stor_dev)
  # same contract one month later
  later <- d[, c("delivery", "k", "r")]
  later$k <- later$k + 1
  pairs <- merge(d[, c("delivery", "k", "t", "r")], later,
                 by = c("delivery", "k"), suffixes = c("", "_later"))
  change <- tapply(pairs$r - pairs$r_later, pairs$t + 1, mean)
  dates <- d[!duplicated(d$t), ]
  t <- seq(min(dates$t), max(dates$t))
  data.frame(t = t, s = dates$s[match(t, dates$t)],
             dp = as.numeric(change[match(t, as.integer(names(change)))]))
}


# regression of storage on this month's price change and the past 18
storage_response <- function(returns, lags = 18) {
  m <- monthly_series(returns)
  past <- sapply(0:lags, function(j) c(rep(NA, j), head(m$dp, nrow(m) - j)))
  fit <- lm(m$s ~ past, na.action = na.exclude)
  e <- residuals(fit)
  list(lags = 0:lags,
       coef = unname(coef(fit)[-1]),
       se = unname(sqrt(diag(vcov(fit)))[-1]),
       r2 = summary(fit)$r.squared,
       months = nobs(fit),
       mean = mean(m$s, na.rm = TRUE),
       resid_sd = sd(e, na.rm = TRUE),
       resid_rho = acf(e, 1, plot = FALSE, na.action = na.pass)$acf[2],
       dp_sd = sd(m$dp, na.rm = TRUE))
}


# response is scaled to the simulated volatility. the AR(1) sd is raised until
# storage varies as much as in the data, the residual sd alone is too small
calibrate_storage <- function(analysis, lags = 18, volatility = 0.14,
                              seeds = 1:20) {
  est <- storage_response(analysis, lags)
  calibration <- list(response = est$coef * est$dp_sd / volatility,
                      ar_sd = est$resid_sd, ar_rho = est$resid_rho,
                      mean = est$mean, data = est)
  dates <- !duplicated(analysis$samp_id)
  target <- sd(analysis$stor_dev[dates])
  simulated_sd <- function(ar_sd) {
    calibration$ar_sd <- ar_sd
    mean(sapply(seeds, function(seed) {
      simulated <- simulate_returns(analysis, rep(0, 12), seed,
                                    calibration = calibration)
      sd(simulated$stor_dev[dates])
    }))
  }
  calibration$ar_sd <- uniroot(function(x) simulated_sd(x) - target,
                               c(est$resid_sd, 2 * est$resid_sd),
                               tol = 1e-4)$root
  calibration$storage_sd <- target
  calibration
}


calibration_table <- function(calibration) {
  d <- calibration$data
  rbind(
    data.frame(parameter = "response", lag = d$lags, data = d$coef,
               se = d$se, simulation = calibration$response),
    data.frame(parameter = c("mean", "ar_sd", "ar_rho", "dp_sd",
                             "storage_sd", "r2", "months"),
               lag = NA,
               data = c(d$mean, d$resid_sd, d$resid_rho, d$dp_sd,
                        calibration$storage_sd, d$r2, d$months),
               se = NA,
               simulation = c(calibration$mean, calibration$ar_sd,
                              calibration$ar_rho, 0.14,
                              calibration$storage_sd, NA, NA))
  )
}


# what the calibration should match
storage_moments <- function(returns, lags = 18) {
  m <- monthly_series(returns)
  change <- c(NA, diff(m$s))
  autocorrelation <- function(j) {
    acf(m$s, j, plot = FALSE, na.action = na.pass)$acf[j + 1]
  }
  response <- storage_response(returns, lags)
  shown <- c(0, 1, 2, 3, 4, 6, 9, 12)
  c(storage_sd = sd(m$s, na.rm = TRUE),
    autocorrelation_1 = autocorrelation(1),
    autocorrelation_12 = autocorrelation(12),
    same_month_slope = 0.1 * unname(coef(lm(change ~ m$dp))[2]),
    one_month_return_slope = storage_feedback(returns)$slope_per_10pct,
    setNames(response$coef[shown + 1], paste0("response_lag_", shown)),
    response_sum_0_5 = sum(response$coef[1:6]),
    response_sum_0_18 = sum(response$coef),
    response_r2 = response$r2)
}


# data next to the two simulations
calibration_moments <- function(analysis, calibration, seeds = 1:20) {
  data <- storage_moments(analysis)
  calibrated <- sapply(seeds, function(seed) {
    storage_moments(simulate_returns(analysis, rep(0, 12), seed,
                                     calibration = calibration))
  })
  design1 <- sapply(seeds, function(seed) {
    storage_moments(simulate_returns(analysis, rep(0, 12), seed))
  })
  data.frame(moment = names(data), data = unname(data),
             calibrated = rowMeans(calibrated),
             calibrated_sd = apply(calibrated, 1, sd),
             design1 = rowMeans(design1),
             design1_sd = apply(design1, 1, sd), row.names = NULL)
}


# M0's linear storage effect with Driscoll-Kraay intervals
ols_storage_effects <- function(returns, at, check) {
  m0 <- fit_m0(returns)
  slope <- coef(m0)[["stor_dev"]]
  se <- sqrt(sandwich::vcovPL(m0, order.by = returns$samp_id,
                              lag = 4)["stor_dev", "stor_dev"])
  data.frame(check = check, model = "M0", returns = nrow(returns),
             term = c("storage_minus_20", "storage_plus_20"),
             storage_at = at,
             mean = 100 * slope * at, sd = 100 * se * abs(at),
             lower = 100 * (slope * at - 1.96 * se * abs(at)),
             upper = 100 * (slope * at + 1.96 * se * abs(at)))
}


# no premium and no storage effect, so the truth is zero everywhere
calibrated_check <- function(analysis, segment_A, segment_spans, calibration,
                             seeds = 1:20) {
  storage_terms <- c("storage_minus_20", "storage_plus_20")
  rows <- list()
  for (design in c("calibrated", "calibrated, independent")) {
    for (seed in seeds) {
      simulated <- simulate_returns(
        analysis, rep(0, 12), seed,
        independent_storage = design == "calibrated, independent",
        calibration = calibration)
      m3 <- key_effects(fit_m3(simulated, segment_A, segment_spans),
                        design, "M3")
      m3c <- key_effects(fit_m3c(simulated), design, "M3c")
      m0 <- ols_storage_effects(
        simulated, m3$storage_at[match(storage_terms, m3$term)], design)
      for (effects in list(m3, m3c, m0)) {
        effects$seed <- seed
        rows[[length(rows) + 1]] <- effects
      }
    }
  }
  out <- do.call(rbind, rows)
  out$covers <- out$lower <= 0 & 0 <= out$upper
  out
}


# same layout as the first version of check 5
calibrated_rows <- function(calibrated_summary) {
  s <- calibrated_summary[calibrated_summary$model %in% c("M3", "M3c"), ]
  data.frame(world = "calibrated", model = s$model, term = s$term,
             truth = 0, mean = s$mean, smallest = NA, largest = NA,
             covered = s$covered, seeds = s$seeds)
}


# bias is the difference between the two designs, seed by seed
summarise_calibrated <- function(calibrated) {
  own <- calibrated[calibrated$check == "calibrated", ]
  other <- calibrated[calibrated$check == "calibrated, independent", ]
  key <- function(d) paste(d$model, d$term, d$seed)
  other <- other[match(key(own), key(other)), ]
  stopifnot("designs do not pair up" = !anyNA(other$mean))
  groups <- unique(own[, c("model", "term")])
  rows <- lapply(seq_len(nrow(groups)), function(i) {
    pick <- own$model == groups$model[i] & own$term == groups$term[i]
    difference <- own$mean[pick] - other$mean[pick]
    data.frame(model = groups$model[i], term = groups$term[i],
               storage_at = mean(own$storage_at[pick]),
               mean = mean(own$mean[pick]),
               covered = sum(own$covers[pick]),
               independent_mean = mean(other$mean[pick]),
               independent_covered = sum(other$covers[pick]),
               bias = mean(difference),
               bias_se = sd(difference) / sqrt(sum(pick)),
               seeds = sum(pick))
  })
  do.call(rbind, rows)
}
