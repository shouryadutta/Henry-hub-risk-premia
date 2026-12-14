# check 7: coverage of the 95% intervals when the data are messier than M3
# assumes. Student-t shocks (6 df), a random volatility factor for each year,
# storage calibrated as in check 5. "effects" has M3's seasonal profile and
# storage slope as the truth, "null" has neither.


# posterior medians, as fractions
m3_volatilities <- function(m3) {
  s <- hyperparameter_sds(m3)
  stats::setNames(s$median / 100, s$component)[
    c("market_w", "market_s", "strip_w", "strip_s", "contract_w",
      "contract_s", "noise")]
}


# winter minus summer that -V/2 alone would give
convexity_contrast <- function(analysis, V) {
  mean_r <- tapply(-V / 2, list(analysis$dmonth, analysis$k), mean)
  deviation <- sweep(mean_r, 2, colMeans(mean_r))
  tau <- tapply(analysis$tau, list(analysis$dmonth, analysis$k), mean)
  season <- rowSums(deviation * tau) / rowSums(tau^2)
  100 * sum(winter_minus_summer_months() * season)
}


# one sample and its true effects
simulate_realistic <- function(analysis, calibration, seed,
                               seasonal = rep(0, 12), slope = 0, df = 6,
                               year_sd = 0.3, sds) {
  contract_sd <- c(W = sds[["contract_w"]], S = sds[["contract_s"]])
  noise_sd <- sds[["noise"]]
  set.seed(seed)
  month_index <- function(date) {
    as.integer(format(date, "%Y")) * 12 + as.integer(format(date, "%m"))
  }
  sampled <- month_index(analysis$samp_date)
  delivered <- month_index(analysis$delivery)
  months <- sort(unique(sampled))
  lags <- length(calibration$response) - 1
  times <- seq(min(sampled) - max(13, lags + 1), max(delivered), by = 0.5)
  t_shocks <- function(n) stats::rt(n, df) * sqrt((df - 2) / df)

  # price path
  year <- (floor(times) - 1) %/% 12
  heating <- ((floor(times) - 1) %% 12 + 1) %in% c(11, 12, 1, 2, 3)
  years <- sort(unique(year))
  factor <- exp(stats::rnorm(length(years), -year_sd^2 / 2, year_sd))
  step_var <- (ifelse(heating, sds[["market_w"]], sds[["market_s"]]) *
                 factor[match(year, years)])^2 * 0.5
  X <- cumsum(-step_var / 2 + sqrt(step_var) * t_shocks(length(times)))
  cumulative <- cumsum(step_var)
  at <- function(t) match(t, times)
  V_market <- cumulative[at(delivered - 0.5)] - cumulative[at(sampled)]

  # storage, as in check 5
  span <- seq(min(months), max(months))
  innovations <- c(stats::rnorm(1), sqrt(1 - calibration$ar_rho^2) *
                     stats::rnorm(length(span) - 1))
  ar <- calibration$ar_sd * as.numeric(
    stats::filter(innovations, calibration$ar_rho, method = "recursive"))
  ar <- ar[match(months, span)]
  grid <- seq(min(months) - lags - 1, max(months))
  change <- diff(X[at(grid)])
  response <- stats::filter(change, calibration$response,
                            method = "convolution", sides = 1)
  storage <- calibration$mean + as.numeric(response)[match(months, grid[-1])] + ar
  stor_dev <- storage[match(sampled, months)]

  # contract shocks, from four months before delivery
  deliveries <- sort(unique(delivered))
  winter_d <- ((deliveries - 1) %% 12 + 1) %in% c(11, 12, 1, 2, 3)
  sd_d <- ifelse(winter_d, contract_sd[["W"]], contract_sd[["S"]]) * sqrt(0.5)
  steps <- matrix(t_shocks(7 * length(deliveries)), ncol = 7) * sd_d - sd_d^2 / 2
  walks <- cbind(0, t(apply(steps, 1, cumsum)))
  d <- match(delivered, deliveries)
  start <- 8 - 2 * (delivered - sampled)  # sampling date's column
  contract <- walks[cbind(d, 8)] - walks[cbind(d, start + 1)]
  V_contract <- (sd_d^2)[d] * (7 - start)

  noise <- stats::rnorm(nrow(analysis), sd = noise_sd)

  # winter strip, one path for all winter contracts
  strip_var <- (ifelse(heating, sds[["strip_w"]], sds[["strip_s"]]) *
                  factor[match(year, years)])^2 * 0.5
  W <- cumsum(-strip_var / 2 + sqrt(strip_var) * t_shocks(length(times)))
  strip_cumulative <- cumsum(strip_var)
  winter_r <- analysis$dmonth %in% c(11, 12, 1, 2, 3)
  strip <- ifelse(winter_r, W[at(delivered - 0.5)] - W[at(sampled)], 0)
  V_strip <- ifelse(winter_r, strip_cumulative[at(delivered - 0.5)] -
                      strip_cumulative[at(sampled)], 0)

  simulated <- analysis
  simulated$stor_dev <- stor_dev
  simulated$r <- X[at(delivered - 0.5)] - X[at(sampled)] + strip + contract +
    noise + analysis$tau * (seasonal[analysis$dmonth] + slope * stor_dev)

  # the true winter contrast includes the convexity of the strip and contract
  # shocks, M3's profile takes that up. the market's part goes to the market
  # shocks
  V <- V_market + V_strip + V_contract
  expected <- -V / 2 + analysis$tau * seasonal[analysis$dmonth]
  mean_r <- tapply(expected, list(analysis$dmonth, analysis$k), mean)
  beta <- colMeans(mean_r)
  premium_contrast <- 100 * sum(winter_minus_summer_months() * seasonal)
  specific <- convexity_contrast(analysis, V_strip + V_contract)
  list(returns = simulated, slope = slope,
       truth = c(stats::setNames(100 * beta, paste0("k", 1:4)),
                 winter_minus_summer = premium_contrast + specific),
       convexity = c(strip = specific,
                     all = convexity_contrast(analysis, V)))
}


# estimate +- 1.96 standard errors
m0_key_effects <- function(returns, at, check) {
  m0 <- fit_m0(returns)
  covariances <- m0_covariances(m0, returns)
  b <- coef(m0)
  weights <- list(k1 = "k1", k2 = "k2", k3 = "k3", k4 = "k4")
  rows <- list()
  for (method in names(covariances)) {
    for (term in c(paste0("k", 1:4), "winter_minus_summer",
                   "storage_minus_20", "storage_plus_20")) {
      w <- stats::setNames(numeric(length(b)), names(b))
      if (term %in% names(weights)) w[term] <- 1
      if (term == "winter_minus_summer") w <- winter_minus_summer_weights(names(b))
      if (term == "storage_minus_20") w["stor_dev"] <- at[1]
      if (term == "storage_plus_20") w["stor_dev"] <- at[2]
      estimate <- sum(w * b)
      se <- sqrt(drop(w %*% covariances[[method]] %*% w))
      rows[[length(rows) + 1]] <- data.frame(
        check = check, model = paste0("M0_", method), term = term,
        storage_at = if (grepl("^storage", term)) at[[1 + (term == "storage_plus_20")]] else NA,
        mean = 100 * estimate, lower = 100 * (estimate - 1.96 * se),
        upper = 100 * (estimate + 1.96 * se))
    }
  }
  do.call(rbind, rows)
}


# "smoothed" and "no_strip" refit the same samples with a smoothed profile or
# without the winter-strip shocks
coverage_check <- function(analysis, segment_A, segment_spans, calibration,
                           m3, seeds = 1:200, cores = 8,
                           variant = c("M3", "smoothed", "no_strip")) {
  variant <- match.arg(variant)
  label <- c(M3 = "M3", smoothed = "M3_smoothed", no_strip = "M3_no_strip")[[variant]]
  sds <- m3_volatilities(m3)
  seasonal <- m3$summary.random$dmonth$mean
  storage <- m3$summary.random$stor_grp
  near <- sapply(c(-20, 20), function(x) which.min(abs(storage$ID - x)))
  slope <- diff(storage$mean[near]) / diff(storage$ID[near])
  designs <- list(effects = list(seasonal = seasonal, slope = slope),
                  null = list(seasonal = rep(0, 12), slope = 0))
  one <- function(job) {
    design <- designs[[job$design]]
    sim <- simulate_realistic(analysis, calibration, job$seed,
                              design$seasonal, design$slope, sds = sds)
    fit <- switch(variant,
      smoothed = fit_m3_horizon(sim$returns, segment_A, segment_spans, "tau",
                                "tau", smooth_season = TRUE),
      no_strip = fit_m3(sim$returns, segment_A, segment_spans, strip = FALSE),
      M3 = fit_m3(sim$returns, segment_A, segment_spans))
    m3_effects <- key_effects(fit, job$design, label)
    at <- m3_effects$storage_at[m3_effects$term %in% c("storage_minus_20",
                                                       "storage_plus_20")]
    m3_effects <- m3_effects[, c("check", "model", "term", "storage_at",
                                 "mean", "lower", "upper")]
    rows <- if (variant != "M3") m3_effects else
      rbind(m3_effects, m0_key_effects(sim$returns, at, job$design))
    rows$truth <- ifelse(rows$term %in% names(sim$truth),
                         sim$truth[rows$term], 100 * sim$slope * rows$storage_at)
    rows$convexity_strip <- sim$convexity[["strip"]]
    rows$convexity_all <- sim$convexity[["all"]]
    rows$seed <- job$seed
    rows
  }
  jobs <- expand.grid(seed = seeds, design = names(designs),
                      stringsAsFactors = FALSE)
  results <- parallel::mclapply(split(jobs, seq_len(nrow(jobs))), one,
                                mc.cores = cores, mc.preschedule = FALSE)
  failed <- !vapply(results, is.data.frame, logical(1))
  if (any(failed)) stop(sum(failed), " simulations failed: ",
                        paste(utils::head(unlist(results[failed]), 2), collapse = "; "))
  out <- do.call(rbind, results)
  out$covers <- out$lower <= out$truth & out$truth <= out$upper
  rownames(out) <- NULL
  out
}


# bias, rmse, coverage and width over the seeds
summarise_coverage <- function(results) {
  groups <- unique(results[, c("check", "model", "term")])
  rows <- lapply(seq_len(nrow(groups)), function(i) {
    g <- results[results$check == groups$check[i] &
                   results$model == groups$model[i] &
                   results$term == groups$term[i], ]
    error <- g$mean - g$truth
    data.frame(design = groups$check[i], method = groups$model[i],
               term = groups$term[i], truth = mean(g$truth),
               bias = mean(error), rmse = sqrt(mean(error^2)),
               coverage = 100 * mean(g$covers), width = mean(g$upper - g$lower),
               simulations = nrow(g))
  })
  do.call(rbind, rows)
}


# Table A3
write_coverage_tex <- function(variance, summary, path) {
  number <- function(x, digits = 2) {
    sub("^-", "$-$", formatC(x, format = "f", digits = digits))
  }
  terms <- c("k1", "k2", "k3", "k4", "winter_minus_summer",
             "storage_minus_20", "storage_plus_20")
  headings <- c("1 month", "2 months", "3 months", "4 months",
                "W $-$ S", "Storage $-20$", "Storage $+20$")
  refits <- c("M3" = "M3",
              "M3, market variance by era and season" =
                "Market variance by era and season",
              "M3, Student-t settlement noise" = "Student-$t$ settlement noise")
  # the smoothed version is only in the csv
  methods <- c(M3 = "M3", M3_no_strip = "M3 without winter-strip shocks",
               M0_naive = "OLS, naive",
               M0_driscoll_kraay = "OLS, Driscoll--Kraay",
               M0_clustered = "OLS, two-way clustered")
  designs <- c(effects = "With M3's seasonal profile and storage slope",
               null = "Without them (the convexity term only)")
  lines <- c("\\begin{threeparttable}", "\\begin{tabular}{l*{7}{c}}",
             "\\toprule",
             paste0(" & \\multicolumn{4}{c}{Horizon effects} & ",
                    "\\multicolumn{3}{c}{Per month held}\\\\"),
             "\\cmidrule(lr){2-5}\\cmidrule(lr){6-8}",
             paste0(" & ", paste(headings, collapse = " & "), "\\\\"),
             "\\midrule",
             "\\multicolumn{8}{l}{\\textit{A. Check 6: refits of M3}}\\\\")
  for (model in names(refits)) {
    r <- variance[variance$model == model, ]
    r <- r[match(terms, r$term), ]
    lines <- c(lines,
      paste0(refits[[model]], " & ", paste(number(r$mean), collapse = " & "),
             "\\\\"),
      paste0(" & ", paste0("[", number(r$lower), ", ", number(r$upper), "]",
                           collapse = " & "), "\\\\"))
  }
  # one OLS row, the estimate is the same for all three
  bias_methods <- c(M3 = "M3", M3_no_strip = "M3 without winter-strip shocks",
                    M0_naive = "OLS")
  # round halves up, formatC rounds them to even
  percent <- function(x) formatC(floor(x + 0.5 + 1e-9), format = "d")
  for (panel in c("coverage", "bias")) {
    rows_of <- if (panel == "coverage") methods else bias_methods
    title <- if (panel == "coverage") {
      # simulation error of a 95% coverage rate
      mc_se <- 100 * sqrt(0.95 * 0.05 / summary$simulations[1])
      paste0("B. Check 7: coverage of the 95\\% intervals in ",
             summary$simulations[1], " simulations (\\%; Monte Carlo ",
             "standard error ", formatC(mc_se, format = "f", digits = 1),
             " points at 95\\%)")
    } else {
      "C. Check 7: mean error, estimate minus true value (points)"
    }
    lines <- c(lines, "\\addlinespace",
               sprintf("\\multicolumn{8}{l}{\\textit{%s}}\\\\", title))
    for (design in names(designs)) {
      lines <- c(lines, sprintf("\\multicolumn{8}{l}{%s}\\\\", designs[[design]]))
      for (method in names(rows_of)) {
        r <- summary[summary$design == design & summary$method == method, ]
        r <- r[match(terms, r$term), ]
        cells <- if (panel == "coverage") percent(r$coverage) else number(r$bias)
        lines <- c(lines, paste0("\\quad ", rows_of[[method]], " & ",
                                 paste(cells, collapse = " & "), "\\\\"))
      }
    }
  }
  note <- paste0(
    "\\textit{Notes:} Panel A: posterior means and 95\\% credible intervals, ",
    "in percent of log return, as in Table~\\ref{tab:robustness}. Panels B ",
    "and C: returns simulated on the sample's own design with Student-$t$ ",
    "price, winter-strip and contract shocks (6 degrees of freedom), M3's ",
    "market and winter-strip volatility by calendar season times a random ",
    "factor for each year, M3's contract volatility and storage calibrated ",
    "to the data; in the ",
    "first design the true premium is M3's seasonal profile and a linear ",
    "storage effect with M3's slope, both per month held; in the second ",
    "there is none. The true horizon effects include the convexity term; ",
    "the true seasonal contrast is the premium's plus the convexity term of ",
    "the winter-strip and contract shocks, which M3 keeps in its profile, ",
    "while it assigns the seasonal part of the market's to its market shocks. ",
    "OLS is M0 with the standard errors of Table~\\ref{tab:baseline} ",
    "(estimate $\\pm 1.96$ standard errors), which share its estimate, so ",
    "Panel C has one OLS row.")
  lines <- c(lines, "\\bottomrule", "\\end{tabular}",
             "\\begin{tablenotes}[flushleft]", "\\footnotesize",
             paste("\\item", note), "\\end{tablenotes}",
             "\\end{threeparttable}")
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  writeLines(lines, path)
  path
}
