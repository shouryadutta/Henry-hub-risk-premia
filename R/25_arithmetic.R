# Table 4: premium on the arithmetic scale, from M3's posterior draws.
# r is normal with mean mu = beta_k + tau * f(month) and variance V, so the
# expected return is exp(mu + V/2) - 1


winter_months <- c(11, 12, 1, 2, 3)


# posterior samples need config = TRUE, so rerun the fit from its mode and keep
# only the draws (the fit is about 120 MB)
sample_m3 <- function(fit, n = 20000, seed = 1) {
  fit$.args$control.compute$config <- TRUE
  rerun <- INLA::inla.rerun(fit)
  draws <- INLA::inla.posterior.sample(
    n, rerun, selection = list(k1 = 1, k2 = 1, k3 = 1, k4 = 1, dmonth = 0),
    seed = seed)
  latent <- sapply(draws, function(d) d$latent[, 1])
  hyper <- sapply(draws, function(d) d$hyperpar)
  season <- t(latent[paste0("dmonth:", 1:12), ])
  stopifnot("seasonal effects do not sum to zero" =
              max(abs(rowSums(season))) < 1e-6)
  precisions <- setdiff(grep("^Precision for ", rownames(hyper), value = TRUE),
                        c("Precision for dmonth", "Precision for stor_grp"))
  variance <- t(1 / hyper[precisions, , drop = FALSE])
  names <- sub("^Precision for ", "", precisions)
  names[names == "the Gaussian observations"] <- "noise"
  names[names == "seas_yr"] <- "season_year"
  colnames(variance) <- names
  list(beta = t(latent[paste0("k", 1:4, ":1"), ]), season = season,
       variance = variance)
}


# delivery month by horizon
mean_tau <- function(analysis) {
  tapply(analysis$tau, list(analysis$dmonth, analysis$k), mean)
}


# sample variance by season and horizon, for the sensitivity version
observed_variance <- function(analysis) {
  winter <- analysis$dmonth %in% winter_months
  by_season <- tapply(analysis$r, list(winter, analysis$k), var)
  t(sapply(1:12, function(m) by_season[as.character(m %in% winter_months), ]))
}


# mu, V and the premium per draw, delivery month and horizon. V_price has only
# the price shocks. `variance` replaces M3's own variance
premium_draws <- function(samples, analysis, variance = NULL,
                          exposure = NULL) {
  tau <- mean_tau(analysis)
  v <- samples$variance
  split <- "market_w" %in% colnames(v)
  has_strip <- "strip_w" %in% colnames(v)
  if ((split || has_strip) && is.null(variance)) {
    stopifnot("seasonal variances need the exposure" = !is.null(exposure))
    heating <- tapply(exposure$tau_heating, list(exposure$dmonth, exposure$k),
                      mean)
  }
  n <- nrow(samples$beta)
  mu <- V <- V_price <- V_market <- array(NA_real_, c(n, 12, 4))
  for (k in 1:4) {
    for (m in 1:12) {
      # per month held
      mu[, m, k] <- samples$beta[, k] + tau[m, k] * samples$season[, m]
      contract <- if (m %in% winter_months) v[, "contract_w"] else
        v[, "contract_s"]
      market <- if (!is.null(variance)) {
        NA
      } else if (split) {
        v[, "market_w"] * heating[m, k] +
          v[, "market_s"] * (tau[m, k] - heating[m, k])
      } else {
        v[, "market"] * tau[m, k]
      }
      # winter delivery only
      strip <- if (has_strip && is.null(variance) && m %in% winter_months) {
        v[, "strip_w"] * heating[m, k] +
          v[, "strip_s"] * (tau[m, k] - heating[m, k])
      } else {
        0
      }
      V[, m, k] <- if (is.null(variance)) {
        v[, "season_year"] + market + strip + contract * tau[m, k] +
          v[, "noise"]
      } else {
        variance[m, k]
      }
      if (is.null(variance)) {
        V_price[, m, k] <- market + strip + contract * tau[m, k]
        V_market[, m, k] <- market
      }
    }
  }
  # V/2 uses the month's own variance, except that the market part is averaged
  # over the months. in simulations the market shocks already take up its
  # seasonal part, so it would count twice (convexity_attribution in
  # 31_diagnostics.R)
  horizon_mean <- function(x) {
    aperm(array(apply(x, c(1, 3), mean), c(dim(x)[1], 4, 12)), c(1, 3, 2))
  }
  if (is.null(variance)) {
    V_add <- V - V_market + horizon_mean(V_market)
    V_price_add <- V_price - V_market + horizon_mean(V_market)
  } else {
    V_add <- horizon_mean(V)
    V_price_add <- V_price
  }
  list(mu = mu, V = V, V_add = V_add, arithmetic = exp(mu + V_add / 2) - 1,
       V_price = V_price, V_price_add = V_price_add, V_market = V_market,
       tau = tau)
}


# medians and 95% intervals, in percent
summarise_premium <- function(draws) {
  groups <- list(winter = winter_months, summer = setdiff(1:12, winter_months),
                 all = 1:12)
  rows <- list()
  for (k in 1:4) {
    average <- function(x) {
      a <- lapply(groups, function(g) rowMeans(x[, g, k, drop = FALSE]))
      a$winter_minus_summer <- a$winter - a$summer
      a
    }
    log_premium <- average(draws$mu)
    convexity <- average(draws$V_add / 2)
    arithmetic <- average(draws$arithmetic)
    for (s in names(arithmetic)) {
      q <- function(x) 100 * unname(quantile(x, c(0.5, 0.025, 0.975)))
      lp <- q(log_premium[[s]])
      ap <- q(arithmetic[[s]])
      rows[[length(rows) + 1]] <- data.frame(
        season = s, horizon = k,
        log_median = lp[1], log_lower = lp[2], log_upper = lp[3],
        convexity = 100 * median(convexity[[s]]),
        median = ap[1], lower = ap[2], upper = ap[3],
        p_positive = mean(arithmetic[[s]] > 0))
    }
  }
  do.call(rbind, rows)
}


# sample variance against the variance M3 implies
variance_check <- function(analysis, single_samples, m3_samples, exposure) {
  V_single <- premium_draws(single_samples, analysis, exposure = exposure)$V
  V_m3 <- premium_draws(m3_samples, analysis, exposure = exposure)$V
  clean <- without_extreme_months(analysis)
  rows <- list()
  for (s in c("winter", "summer")) {
    in_season <- function(d) (d$dmonth %in% winter_months) == (s == "winter")
    months <- if (s == "winter") winter_months else
      setdiff(1:12, winter_months)
    for (k in 1:4) {
      data <- var(analysis$r[in_season(analysis) & analysis$k == k])
      m3 <- median(rowMeans(V_m3[, months, k, drop = FALSE]))
      single <- median(rowMeans(V_single[, months, k, drop = FALSE]))
      rows[[length(rows) + 1]] <- data.frame(
        season = s, horizon = k, data = data,
        data_without_extremes = var(clean$r[in_season(clean) & clean$k == k]),
        m3 = m3, single = single, ratio_m3 = data / m3,
        ratio_single = data / single)
    }
  }
  do.call(rbind, rows)
}


# cost adds Panel C, theta adds Panel D
write_table4_tex <- function(premium, path, cost = NULL, theta = NULL,
                             draws = 20000) {
  number <- function(x, digits = 2) {
    sub("^-", "$-$", formatC(x, format = "f", digits = digits,
                             big.mark = ","))
  }
  interval <- function(lower, upper, digits = 2) {
    paste0("[", number(lower, digits), ", ", number(upper, digits), "]")
  }
  two_lines <- function(label, median, lower, upper, digits = 2) {
    c(paste0(label, " & ", paste(number(median, digits), collapse = " & "),
             "\\\\"),
      paste0(" & ", paste(interval(lower, upper, digits), collapse = " & "),
             "\\\\"))
  }
  labels <- c(winter = "Winter (November--March)",
              summer = "Summer (April--October)",
              all = "All delivery months",
              winter_minus_summer = "Winter $-$ summer")
  lines <- c(
    "\\begin{threeparttable}",
    "\\begin{tabular}{l*{4}{c}}",
    "\\toprule",
    " & 1 month & 2 months & 3 months & 4 months\\\\",
    "\\midrule",
    "\\multicolumn{5}{l}{\\textit{A. Premium on the arithmetic scale (\\%)}}\\\\")
  for (s in names(labels)) {
    r <- premium[premium$season == s, ]
    r <- r[order(r$horizon), ]
    lines <- c(lines, two_lines(labels[[s]], r$median, r$lower, r$upper))
  }
  lines <- c(lines, "\\addlinespace",
             paste0("\\multicolumn{5}{l}{\\textit{B. Posterior probability ",
                    "that the premium is positive}}\\\\"))
  for (s in names(labels)) {
    r <- premium[premium$season == s, ]
    r <- r[order(r$horizon), ]
    lines <- c(lines, paste0(labels[[s]], " & ",
                             paste(formatC(r$p_positive, format = "f",
                                           digits = 2), collapse = " & "),
                             "\\\\"))
  }
  if (!is.null(cost)) {
    eras <- c("pre-shale" = "Pre-shale (deliveries 1994--2008)",
              "shale" = "Shale (2009--2015)",
              "LNG export" = "LNG export (from 2016)")
    # all months is already in Panel A
    short <- c(winter = "Winter", summer = "Summer")
    lines <- c(lines, "\\addlinespace",
               paste0("\\multicolumn{5}{l}{\\textit{C. Premium per ",
                      "10,000-MMBtu contract (\\$), at the era's entry ",
                      "prices}}\\\\"))
    for (era in names(eras)) {
      lines <- c(lines, sprintf("\\multicolumn{5}{l}{%s}\\\\", eras[[era]]))
      for (s in names(short)) {
        r <- cost[cost$era == era & cost$season == s, ]
        r <- r[order(r$horizon), ]
        # mean entry price over the four horizons
        price <- sum(r$price * r$returns) / sum(r$returns)
        label <- sprintf("\\quad %s (\\$%.2f)", short[[s]], price)
        lines <- c(lines, two_lines(label, r$per_contract,
                                    r$per_contract_lower,
                                    r$per_contract_upper, digits = 0))
      }
    }
  }
  if (!is.null(theta)) {
    lines <- c(lines, "\\addlinespace",
               paste0("\\multicolumn{5}{l}{\\textit{D. Market price of risk ",
                      "(per $\\sqrt{\\text{month}}$)}}\\\\"))
    for (s in c("winter", "summer", "all")) {
      r <- theta[theta$season == s, ]
      r <- r[order(r$horizon), ]
      lines <- c(lines, two_lines(labels[[s]], r$median, r$lower, r$upper,
                                  digits = 3))
    }
  }
  note <- paste0(
    "\\textit{Notes:} The premium is the expected arithmetic return of a ",
    "long futures position held from the sampling date to expiry, ",
    "$\\exp(\\mu + \\tfrac12 V^{*}) - 1$, at normal ",
    "storage, computed for each of ", format(draws, big.mark = ","),
    " joint posterior samples of M3 ",
    "and each delivery month, and averaged over the months of each season. ",
    "$\\mu$ is the horizon effect plus the delivery month's seasonal effect ",
    "per month held times its average time to expiry, ",
    "and $V$ is M3's variance of the return given the mean terms ",
    "(Section~\\ref{sec:model}), whose market and winter-strip shocks have ",
    "one variance in November--March and another in April--October, at the ",
    "month's average time to expiry and its average share in ",
    "November--March. $V$ includes the variance of the season-year effect, ",
    "which $\\mu$ leaves out, so the premium averages over season-year ",
    "effects. $V^{*}$ is $V$ with its market part replaced by that part's ",
    "average over the twelve delivery months, because M3's market shocks ",
    "take up the seasonal part of the market's convexity term while its ",
    "seasonal profile keeps that of the winter-strip and contract shocks ",
    "(Section~\\ref{sec:pricing}). Panels A, C ",
    "and D give posterior medians and 95\\% credible intervals; ",
    "for winter $-$ summer, Panel B gives the probability that the winter ",
    "premium is the larger. Between rebuilds of the analysis, which refit ",
    "M3 and redraw the samples, the medians move by up to about 0.05 points ",
    "and the interval bounds by up to about 0.2.",
    if (!is.null(cost)) paste0(
      " Panel C averages, over the era's returns in the season at each ",
      "horizon, 10,000 MMBtu times the futures price on the sampling date ",
      "times the premium of the return's delivery month: the expected gain ",
      "of a long position per contract, a cost to the buyer when negative. ",
      "In brackets, the mean of those futures prices over the four horizons ",
      "(\\$/MMBtu)."),
    if (!is.null(theta)) paste0(
      " Panel D gives the market price of risk $\\Theta$, the drift of the ",
      "futures price per month divided by its volatility per ",
      "square-root month, $(\\mu + \\tfrac12 V_p^{*}) / \\sqrt{V_p \\tau}$, ",
      "where $V_p$ is the part of $V$ from the market, winter-strip and ",
      "contract shocks, $V_p^{*}$ the same part of $V^{*}$, ",
      "and $\\tau$ the time to expiry in months (Section~\\ref{sec:pricing}); ",
      "multiply by $\\sqrt{12}$ for annual units."))
  lines <- c(lines, "\\bottomrule", "\\end{tabular}",
             "\\begin{tablenotes}[flushleft]", "\\footnotesize",
             paste("\\item", note), "\\end{tablenotes}",
             "\\end{threeparttable}")
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  writeLines(lines, path)
  path
}
