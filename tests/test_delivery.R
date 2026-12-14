# date arithmetic on known cases
# run from the project root: source("tests/test_delivery.R")

source("R/00_helpers.R")
source("R/01_futures.R")
source("R/03_expiry.R")
source("R/06_storage_deviation.R")

check <- function(description, passed) {
  if (!isTRUE(passed)) stop("FAILED: ", description, call. = FALSE)
  cat("ok:", description, "\n")
}


# weekdays, minus Good Friday 2024 and Thanksgiving 2008 and the day after
trading_days <- seq(as.Date("1994-10-01"), as.Date("2024-04-30"), by = "day")
weekend <- format(trading_days, "%u") %in% c("6", "7")
holidays <- as.Date(c("2024-03-29", "2008-11-27", "2008-11-28"))
trading_days <- trading_days[!weekend & !trading_days %in% holidays]

# EIA rolled early in Dec 2003, contract 1 is January from 20 Nov
expiries <- data.frame(
  delivery = seq(as.Date("1995-01-01"), as.Date("2024-05-01"), by = "month")
)
expiries$expiry <- expiry_by_rule(expiries$delivery, trading_days)
expiries$last_c1 <- expiries$expiry
expiries$last_c1[expiries$delivery == as.Date("2003-12-01")] <-
  as.Date("2003-11-19")


# months

check("15 Mar 2024 is in March 2024",
      first_of_month(as.Date("2024-03-15")) == as.Date("2024-03-01"))
check("Two months after March 2024 is May 2024",
      first_of_month(as.Date("2024-03-15"), 2) == as.Date("2024-05-01"))
check("Three months before March 2024 is December 2023",
      first_of_month(as.Date("2024-03-15"), -3) == as.Date("2023-12-01"))


# holiday copies. Dec 1993 has only contract 4 with an unchanged price, Good
# Friday 2018 repeats all four
toy_prices <- data.frame(
  date = as.Date(rep(c("1993-12-27", "1993-12-28", "2018-03-29", "2018-03-30"),
                     each = 4)),
  k = rep(1:4, times = 4),
  price = c(NA, NA, NA, 1.965,
            NA, NA, NA, 1.965,
            2.733, 2.778, 2.832, 2.847,
            2.733, 2.778, 2.832, 2.847)
)
check("Good Friday 2018 is a copy row; a single unchanged price is not",
      identical(holiday_copy_dates(toy_prices), as.Date("2018-03-30")))


# expiry rule

check("The Nov 2023 contract expired Fri 27 Oct 2023",
      expiry_by_rule(as.Date("2023-11-01"), trading_days) ==
        as.Date("2023-10-27"))
check("The Apr 2024 contract expired Tue 26 Mar 2024 (Good Friday a holiday)",
      expiry_by_rule(as.Date("2024-04-01"), trading_days) ==
        as.Date("2024-03-26"))
check("Up to Jan 1996: sixth trading day before the delivery month",
      expiry_by_rule(as.Date("1994-11-01"), trading_days) ==
        as.Date("1994-10-24"))
check("Feb 1996 to May 1997: fifth trading day before the delivery month",
      expiry_by_rule(as.Date("1996-09-01"), trading_days) ==
        as.Date("1996-08-26"))
check("Dec 2008: with 27-28 Nov not trading days, 24 Nov",
      expiry_by_rule(as.Date("2008-12-01"), trading_days) ==
        as.Date("2008-11-24"))


# delivery month

check("On 26 Mar 2024 Contract 1 is still April 2024",
      delivery_month(as.Date("2024-03-26"), 1, expiries) ==
        as.Date("2024-04-01"))
check("On 27 Mar 2024 Contract 1 is May 2024",
      delivery_month(as.Date("2024-03-27"), 1, expiries) ==
        as.Date("2024-05-01"))
check("On 27 Mar 2024 Contract 4 is August 2024",
      delivery_month(as.Date("2024-03-27"), 4, expiries) ==
        as.Date("2024-08-01"))
check("On 15 Mar 2024 (a sampling date) Contract 2 is May 2024",
      delivery_month(as.Date("2024-03-15"), 2, expiries) ==
        as.Date("2024-05-01"))
check("EIA's early roll: on 19 Nov 2003 Contract 1 is December 2003",
      delivery_month(as.Date("2003-11-19"), 1, expiries) ==
        as.Date("2003-12-01"))
check("EIA's early roll: on 20 Nov 2003 Contract 1 is January 2004",
      delivery_month(as.Date("2003-11-20"), 1, expiries) ==
        as.Date("2004-01-01"))


# trading days and five-year averages

check("15 to 26 Mar 2024 is 7 trading days (18-22 and 25-26 March)",
      trading_days_to_expiry(as.Date("2024-03-15"), as.Date("2024-03-26"),
                             trading_days) == 7)
check("The five years before 15 Mar 2024 start at 15 Mar 2023",
      identical(same_day_in_previous_years(as.Date("2024-03-15"), 5),
                as.Date(c("2023-03-15", "2022-03-15", "2021-03-15",
                          "2020-03-15", "2019-03-15"))))
check("29 Feb 2008 becomes 28 Feb in earlier years",
      same_day_in_previous_years(as.Date("2008-02-29"), 1) ==
        as.Date("2007-02-28"))

cat("All tests passed\n")
