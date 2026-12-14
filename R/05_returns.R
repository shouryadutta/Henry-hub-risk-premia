# returns: buy contract k in month d - k and hold it to expiry
#   r = log(final) - log(price on the sampling date)


# first trading day from the 15th on. skip Dec 1993, the data start on the 20th
sampling_dates <- function(trading_days) {
  months <- unique(first_of_month(trading_days))
  months <- months[months > min(trading_days)]

  dates <- rep(as.Date(NA), length(months))
  for (i in seq_along(months)) {
    from_15th <- trading_days[trading_days >= months[i] + 14 &
                                trading_days < first_of_month(months[i], 1)]
    if (length(from_15th) > 0) dates[i] <- min(from_15th)
  }
  dates[!is.na(dates)]
}


build_returns <- function(futures_long, expiries, trading_days) {
  samp <- sampling_dates(trading_days)

  # mid-month, contract k delivers k months later
  returns <- data.frame(samp_date = rep(samp, each = 4),
                        k = rep(1:4, times = length(samp)))
  returns$delivery <- first_of_month(returns$samp_date, returns$k)

  # if the price is blank take the next day that has one
  priced <- futures_long[!is.na(futures_long$price), ]
  returns$price_date <- as.Date(NA)
  returns$price_t <- NA
  for (i in seq_len(nrow(returns))) {
    later <- priced[priced$k == returns$k[i] &
                      priced$date >= returns$samp_date[i], ]
    if (nrow(later) == 0) next
    first <- which.min(later$date)
    returns$price_date[i] <- later$date[first]
    returns$price_t[i] <- later$price[first]
  }
  returns$shifted <- returns$price_date > returns$samp_date

  row <- match(returns$delivery, expiries$delivery)
  returns$expiry <- expiries$expiry[row]
  returns$final <- expiries$final[row]
  returns$final_source <- expiries$final_source[row]
  returns$r <- log(returns$final) - log(returns$price_t)
  returns$tdays <- NA
  has_r <- !is.na(returns$r)
  returns$tdays[has_r] <- trading_days_to_expiry(returns$price_date[has_r],
                                                 returns$expiry[has_r],
                                                 trading_days)
  returns$tau <- returns$tdays / 21  # months of 21 trading days

  returns <- returns[has_r, ]
  returns <- returns[order(returns$delivery, returns$k), ]
  rownames(returns) <- NULL
  returns <- add_index_columns(returns)

  same_contract <- delivery_month(returns$price_date, returns$k, expiries) ==
    returns$delivery
  stopifnot(
    "duplicate delivery-horizon rows" =
      !anyDuplicated(returns[c("delivery", "k")]),
    "a price is on or after its expiry" = all(returns$tdays > 0),
    "a price belongs to another delivery month" = all(same_contract),
    "a price was shifted by more than a week" =
      all(returns$price_date - returns$samp_date <= 7)
  )
  returns
}


# gas years run April to March so that winters stay together
add_index_columns <- function(returns) {
  returns$samp_id <- match(returns$samp_date, sort(unique(returns$samp_date)))
  returns$deliv_id <- match(returns$delivery, sort(unique(returns$delivery)))
  returns$dmonth <- as.integer(format(returns$delivery, "%m"))

  year <- as.integer(format(returns$delivery, "%Y"))
  returns$gas_year <- ifelse(returns$dmonth <= 3, year - 1L, year)
  returns$gy_idx <- returns$gas_year - min(returns$gas_year) + 1L

  returns$season <- ifelse(returns$dmonth %in% c(11, 12, 1, 2, 3), "W", "S")
  season_label <- paste(returns$gas_year, returns$season)
  returns$seas_yr <- match(season_label, unique(season_label))

  era <- ifelse(year <= 2008, "pre-shale",
                ifelse(year <= 2015, "shale", "LNG export"))
  returns$era <- factor(era, levels = c("pre-shale", "shale", "LNG export"))
  returns
}
