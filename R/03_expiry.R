# expiry date and final settlement of each contract, and which delivery month
# each of EIA's four columns holds on a given day


# last trading day is n trading days before the delivery month. n was 6 up to
# Jan 1996, 5 up to May 1997 and 3 since then
expiry_by_rule <- function(delivery, trading_days) {
  expiry <- rep(as.Date(NA), length(delivery))

  for (i in seq_along(delivery)) {
    if (delivery[i] - 1 > max(trading_days)) next

    n <- 3
    if (delivery[i] < as.Date("1997-06-01")) n <- 5
    if (delivery[i] < as.Date("1996-02-01")) n <- 6

    days_before <- sort(trading_days[trading_days < delivery[i]],
                        decreasing = TRUE)
    if (length(days_before) >= n) expiry[i] <- days_before[n]
  }
  expiry
}


# look for the day EIA's columns roll. after a roll, the gap between contracts
# 1 and 2 looks like yesterday's gap between 2 and 3. it's often a few days
# early, so this is only a check on the rule
expiry_from_prices <- function(futures_long, min_score = 0.02) {
  wide <- futures_wide(futures_long)
  gap_12 <- wide$c2 - wide$c1
  gap_23 <- wide$c3 - wide$c2
  gap_34 <- wide$c4 - wide$c3

  # positive if it looks like a roll
  score_12 <- abs(gap_12 - dplyr::lag(gap_12)) -
    abs(gap_12 - dplyr::lag(gap_23))
  score_23 <- abs(gap_23 - dplyr::lag(gap_23)) -
    abs(gap_23 - dplyr::lag(gap_34))
  score <- rowSums(cbind(score_12, score_23), na.rm = TRUE)

  months <- unique(first_of_month(wide$date))
  result <- data.frame(delivery = first_of_month(months, 1),
                       expiry_emp = as.Date(NA))

  for (i in seq_along(months)) {
    rows <- which(first_of_month(wide$date) == months[i])
    last_seven <- tail(rows, 7)
    roll_day <- last_seven[which.max(score[last_seven])]
    if (score[roll_day] >= min_score && roll_day > 1) {
      result$expiry_emp[i] <- wide$date[roll_day - 1]
    }
  }
  result
}


# expiries checked by hand, reasons are in the note column
read_verified_expiries <- function(path) {
  verified <- utils::read.csv(path, na.strings = "")
  verified$delivery <- as.Date(verified$delivery)
  verified$expiry <- as.Date(verified$expiry)
  verified$eia_last_c1 <- as.Date(verified$eia_last_c1)
  verified
}


# last_c1 is the last day EIA's contract 1 column holds the contract. same as
# the expiry except for Dec 2003 and Aug 2004, when EIA rolled early
build_expiry_table <- function(futures_long, trading_days, verified) {
  first_month <- first_of_month(min(trading_days), 1)
  last_month <- first_of_month(max(trading_days), 1)
  expiries <- data.frame(delivery = seq(first_month, last_month, by = "month"))
  expiries$expiry_rule <- expiry_by_rule(expiries$delivery, trading_days)

  # hand-checked dates win over the rule
  checked <- verified[match(expiries$delivery, verified$delivery), ]
  expiries$verified <- !is.na(checked$delivery)
  expiries$expiry <- dplyr::coalesce(checked$expiry, expiries$expiry_rule)
  expiries$last_c1 <- dplyr::coalesce(checked$eia_last_c1, expiries$expiry)

  # roll date seen in the prices
  from_prices <- expiry_from_prices(futures_long)
  expiries$expiry_emp <- from_prices$expiry_emp[match(expiries$delivery,
                                                      from_prices$delivery)]
  expiries$agree <- expiries$last_c1 == expiries$expiry_emp

  # EIA's price on the expiry day, unless the column had already rolled
  contract_1 <- futures_long[futures_long$k == 1, ]
  final_eia <- contract_1$price[match(expiries$expiry, contract_1$date)]
  final_eia[which(expiries$last_c1 < expiries$expiry)] <- NA

  expiries$final <- dplyr::coalesce(checked$final_override, final_eia)
  expiries$final_source <- NA
  expiries$final_source[!is.na(final_eia)] <- "EIA daily"
  expiries$final_source[!is.na(checked$final_override)] <- "EIA weekly update"
  expiries$note <- checked$note

  after_data_end <- expiries$delivery > max(trading_days)
  stopifnot(
    "an expiry is missing" = all(!is.na(expiries$expiry) | after_data_end),
    "expiries are not increasing" =
      all(diff(expiries$last_c1[!is.na(expiries$last_c1)]) > 0)
  )
  expiries
}


# contract 1 is next month's contract until it rolls off
delivery_month <- function(date, k, expiries) {
  next_month <- first_of_month(date, 1)
  last_day <- expiries$last_c1[match(next_month, expiries$delivery)]
  rolled <- !is.na(last_day) & date > last_day
  first_of_month(date, k + rolled)
}


# counts the expiry day but not the start date
trading_days_to_expiry <- function(date, expiry, trading_days) {
  sapply(seq_along(date), function(i) {
    sum(trading_days > date[i] & trading_days <= expiry[i])
  })
}
