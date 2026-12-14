# premium in dollars per contract, and the market price of risk


# MMBtu
contract_size <- 10000


# w1-w12 weight each delivery month by its entry prices
entry_prices <- function(analysis) {
  a <- analysis[!is.na(analysis$r), ]
  a$group <- ifelse(a$dmonth %in% winter_months, "winter", "summer")
  rows <- list()
  for (era in levels(a$era)) {
    for (season in c("winter", "summer", "all")) {
      for (k in 1:4) {
        pick <- a$era == era & a$k == k & (season == "all" | a$group == season)
        sums <- tapply(a$price_t[pick], factor(a$dmonth[pick], levels = 1:12),
                       sum, default = 0)
        weights <- as.list(stats::setNames(as.numeric(sums) / sum(pick),
                                           paste0("w", 1:12)))
        rows[[length(rows) + 1]] <- data.frame(
          era = era, season = season, horizon = k, returns = sum(pick),
          mean_price = mean(a$price_t[pick]), weights)
      }
    }
  }
  do.call(rbind, rows)
}


# average over the season's delivery months, per draw
season_mean <- function(x, season, k) {
  months <- switch(season, winter = winter_months,
                   summer = setdiff(1:12, winter_months), all = 1:12)
  rowMeans(x[, months, k, drop = FALSE])
}


# expected gain of a long position held to expiry, negative is a cost to the
# buyer
cost_per_contract <- function(draws, prices) {
  rows <- list()
  for (i in seq_len(nrow(prices))) {
    k <- prices$horizon[i]
    weights <- unlist(prices[i, paste0("w", 1:12)])
    per_mmbtu <- drop(draws$arithmetic[, , k] %*% weights)
    q <- unname(quantile(per_mmbtu, c(0.5, 0.025, 0.975)))
    rows[[length(rows) + 1]] <- data.frame(
      era = prices$era[i], season = prices$season[i], horizon = k,
      returns = prices$returns[i], price = prices$mean_price[i],
      per_mmbtu = q[1], per_mmbtu_lower = q[2], per_mmbtu_upper = q[3],
      per_contract = contract_size * q[1],
      per_contract_lower = contract_size * q[2],
      per_contract_upper = contract_size * q[3])
  }
  do.call(rbind, rows)
}


# Kolos and Ronn (2008), drift per month over volatility per sqrt(month):
#   Theta = (mu + V_price_add / 2) / sqrt(V_price * tau)
market_price_of_risk <- function(draws) {
  tau <- array(rep(draws$tau, each = dim(draws$mu)[1]), dim(draws$mu))
  # market part averaged in the drift, the month's own in the volatility
  theta <- (draws$mu + draws$V_price_add / 2) / sqrt(draws$V_price * tau)
  rows <- list()
  for (season in c("winter", "summer", "all")) {
    for (k in 1:4) {
      x <- season_mean(theta, season, k)
      q <- unname(quantile(x, c(0.5, 0.025, 0.975)))
      volatility <- sqrt(season_mean(draws$V_price / tau, season, k))
      rows[[length(rows) + 1]] <- data.frame(
        season = season, horizon = k,
        volatility = 100 * median(volatility),
        median = q[1], lower = q[2], upper = q[3],
        p_positive = mean(x > 0),
        annual_median = sqrt(12) * q[1], annual_lower = sqrt(12) * q[2],
        annual_upper = sqrt(12) * q[3])
    }
  }
  do.call(rbind, rows)
}
