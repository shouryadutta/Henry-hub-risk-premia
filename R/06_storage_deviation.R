# how far storage is from its five-year average (%), on each sampling date
#   stor_dev     weekly data, the one used in the models
#   stor_dev_m3  monthly data, three months old
#   stor_dev_m4  monthly data, four months old


# weekly storage ----

# reports come out on Thursday for the week ending the Friday before, so take
# the last week that ended at least 6 days earlier. before 1999 the five-year
# average comes from the monthly series, with a spline because straight lines
# between month ends overstate storage around the spring low
weekly_storage_deviation <- function(samp_date, weekly, monthly,
                                     min_days = 6) {
  result <- data.frame(samp_date = samp_date,
                       stor_week = as.Date(NA),
                       stor_bcf = NA,
                       stor_avg5 = NA,
                       stor_avg5_from = NA)

  for (i in seq_along(samp_date)) {
    released <- weekly$week_ending <= samp_date[i] - min_days
    stopifnot("a sampling date precedes the weekly data" = any(released))
    week <- max(weekly$week_ending[released])
    days <- same_day_in_previous_years(week, 5)

    if (min(days) >= min(weekly$week_ending)) {
      average <- mean(weekly_storage_on(days, weekly))
      from <- "weekly"
    } else {
      average <- mean(monthly_storage_on(days, monthly, "spline"))
      from <- "monthly"
    }

    result$stor_week[i] <- week
    result$stor_bcf[i] <- weekly$storage_bcf[weekly$week_ending == week]
    result$stor_avg5[i] <- average
    result$stor_avg5_from[i] <- from
  }

  result$stor_dev <- 100 * (result$stor_bcf - result$stor_avg5) /
    result$stor_avg5
  result
}


# Feb 29 becomes Feb 28
same_day_in_previous_years <- function(date, years) {
  month_day <- format(date, "%m-%d")
  if (month_day == "02-29") month_day <- "02-28"
  year <- as.integer(format(date, "%Y"))
  as.Date(paste0(year - seq_len(years), "-", month_day))
}


weekly_storage_on <- function(days, weekly) {
  approx(as.numeric(weekly$week_ending), weekly$storage_bcf,
         xout = as.numeric(days))$y
}


# "linear" is only used in the check below
monthly_storage_on <- function(days, monthly, method) {
  month_end <- first_of_month(monthly$month, 1) - 1
  if (method == "spline") {
    spline <- splinefun(as.numeric(month_end), monthly$storage_bcf)
    spline(as.numeric(days))
  } else {
    approx(as.numeric(month_end), monthly$storage_bcf,
           xout = as.numeric(days))$y
  }
}


# monthly storage ----

# NA until there are five earlier years
monthly_storage_deviation <- function(monthly) {
  monthly$avg5 <- NA
  for (i in seq_len(nrow(monthly))) {
    earlier <- first_of_month(monthly$month[i], -12 * (1:5))
    monthly$avg5[i] <- mean(monthly$storage_bcf[match(earlier, monthly$month)])
  }
  monthly$stor_dev <- 100 * (monthly$storage_bcf - monthly$avg5) /
    monthly$avg5
  monthly
}


# month M comes out at the end of month M + 2, so mid-month the latest one is
# three months old
add_storage_deviations <- function(returns, weekly_dev, monthly_dev) {
  row <- match(returns$samp_date, weekly_dev$samp_date)
  returns$stor_week <- weekly_dev$stor_week[row]
  returns$stor_bcf <- weekly_dev$stor_bcf[row]
  returns$stor_avg5 <- weekly_dev$stor_avg5[row]
  returns$stor_avg5_from <- weekly_dev$stor_avg5_from[row]
  returns$stor_dev <- weekly_dev$stor_dev[row]

  lag_3 <- first_of_month(returns$samp_date, -3)
  lag_4 <- first_of_month(returns$samp_date, -4)
  returns$stor_dev_m3 <- monthly_dev$stor_dev[match(lag_3, monthly_dev$month)]
  returns$stor_dev_m4 <- monthly_dev$stor_dev[match(lag_4, monthly_dev$month)]

  stopifnot("storage deviation missing" =
              !anyNA(returns[c("stor_dev", "stor_dev_m3", "stor_dev_m4")]))
  returns
}


# checks ----

# 1999-2008 has both series, so compare the two five-year averages there
check_five_year_averages <- function(samp_date, weekly, monthly,
                                     min_days = 6) {
  dates <- samp_date[samp_date >= as.Date("1999-01-01") &
                       samp_date <= as.Date("2008-12-31")]
  linear_diff <- numeric(length(dates))
  spline_diff <- numeric(length(dates))

  for (i in seq_along(dates)) {
    week <- max(weekly$week_ending[weekly$week_ending <= dates[i] - min_days])
    level <- weekly$storage_bcf[weekly$week_ending == week]
    days <- same_day_in_previous_years(week, 5)

    from_weekly <- mean(weekly_storage_on(days, weekly))
    from_linear <- mean(monthly_storage_on(days, monthly, "linear"))
    from_spline <- mean(monthly_storage_on(days, monthly, "spline"))

    deviation_weekly <- 100 * (level - from_weekly) / from_weekly
    deviation_linear <- 100 * (level - from_linear) / from_linear
    deviation_spline <- 100 * (level - from_spline) / from_spline
    linear_diff[i] <- deviation_linear - deviation_weekly
    spline_diff[i] <- deviation_spline - deviation_weekly
  }

  month <- factor(month.abb[as.integer(format(dates, "%m"))],
                  levels = month.abb)
  by_month <- data.frame(
    month = month.abb,
    n = as.vector(table(month)),
    linear_mean = as.vector(tapply(linear_diff, month, mean)),
    linear_max_abs = as.vector(tapply(abs(linear_diff), month, max)),
    spline_mean = as.vector(tapply(spline_diff, month, mean)),
    spline_max_abs = as.vector(tapply(abs(spline_diff), month, max))
  )
  all_dates <- data.frame(
    month = "All",
    n = length(dates),
    linear_mean = mean(abs(linear_diff)),
    linear_max_abs = max(abs(linear_diff)),
    spline_mean = mean(abs(spline_diff)),
    spline_max_abs = max(abs(spline_diff))
  )
  rbind(by_month, all_dates)
}


# on a Thursday sampling date the report came out that morning. 6 days counts
# it, 7 days doesn't
check_release_timing <- function(samp_date, weekly, monthly) {
  thursdays <- samp_date[format(samp_date, "%u") == "4"]
  six_day <- weekly_storage_deviation(thursdays, weekly, monthly, 6)
  seven_day <- weekly_storage_deviation(thursdays, weekly, monthly, 7)
  data.frame(
    samp_date = thursdays,
    week_incl_same_day_report = six_day$stor_week,
    stor_dev_incl_same_day_report = six_day$stor_dev,
    week_excl_same_day_report = seven_day$stor_week,
    stor_dev_excl_same_day_report = seven_day$stor_dev
  )
}
