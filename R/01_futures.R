# EIA daily futures prices, contracts 1-4 ($/MMBtu)


# prices are on sheet "Data 2", three header rows
read_futures_long <- function(path) {
  wide <- readxl::read_excel(
    path,
    sheet = "Data 2",
    skip = 3,
    col_names = c("date", "1", "2", "3", "4"),
    col_types = c("date", rep("numeric", 4))
  )
  wide$date <- as.Date(wide$date)

  long <- tidyr::pivot_longer(
    wide,
    cols = -date,
    names_to = "k",
    values_to = "price",
    names_transform = list(k = as.integer)
  )

  # contracts 1-3 start a bit later than contract 4
  long <- dplyr::filter(long, date >= min(date[!is.na(price)]), .by = k)
  long <- dplyr::arrange(long, date, k)

  stopifnot(
    "unreadable dates" = !anyNA(long$date),
    "weekend dates" = !any(format(long$date, "%u") %in% c("6", "7")),
    "prices outside 0.5-25 US$/MMBtu" =
      all(long$price > 0.5 & long$price < 25, na.rm = TRUE),
    "over 5% of prices blank" = mean(is.na(long$price)) < 0.05
  )
  long
}


# md5 of the prices, not of the file. EIA adds a new spot price every week so
# the file keeps changing, but the futures prices stop in April 2024
futures_checksum <- function(path) {
  long <- read_futures_long(path)
  price <- ifelse(is.na(long$price), "NA", sprintf("%.4f", long$price))
  lines <- paste(format(long$date), long$k, price, sep = ",")
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp))
  con <- file(tmp, "wb")  # binary, keeps "\n" on Windows
  writeLines(lines, con)
  close(con)
  unname(tools::md5sum(tmp))
}


check_futures_file <- function(path, md5) {
  stopifnot(
    "futures file not found: run tools/download_data.R" =
      !is.na(path) && file.exists(path),
    "futures prices differ from those used in the paper" =
      futures_checksum(path) == md5
  )
  path
}


# one column per contract, c1 to c4
futures_wide <- function(futures_long) {
  wide <- tidyr::pivot_wider(
    futures_long,
    names_from = k,
    names_prefix = "c",
    values_from = price
  )
  dplyr::arrange(wide, date)
}


# EIA repeats the previous day's prices on some holidays (e.g. Good Friday
# 2018). needs at least two prices, in Dec 1993 only contract 4 traded
holiday_copy_dates <- function(futures_long) {
  wide <- futures_wide(futures_long)
  prices <- as.matrix(wide[c("c1", "c2", "c3", "c4")])
  copies <- as.Date(character())

  for (i in 2:nrow(prices)) {
    today <- prices[i, ]
    yesterday <- prices[i - 1, ]

    same_blanks <- all(is.na(today) == is.na(yesterday))
    same_prices <- all(today == yesterday, na.rm = TRUE)
    if (sum(!is.na(today)) >= 2 && same_blanks && same_prices) {
      copies <- c(copies, wide$date[i])
    }
  }
  copies
}
