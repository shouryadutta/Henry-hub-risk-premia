# calendar segments on a small example worked out by hand
# run from the project root: source("tests/test_segments.R")

source("R/03_expiry.R")  # for trading_days_to_expiry()
source("R/14_segments.R")

check <- function(description, passed) {
  if (!isTRUE(passed)) stop("FAILED: ", description, call. = FALSE)
  cat("ok:", description, "\n")
}


# weekdays in Jan-Mar 2024, no holidays
days <- seq(as.Date("2024-01-01"), as.Date("2024-03-31"), by = "day")
days <- days[!format(days, "%u") %in% c("6", "7")]

# sampled 15 Jan and 15 Feb, expiries 26 Jan, 26 Feb and 26 Mar. the segments:
#   1  (15 Jan, 26 Jan]   9 days
#   2  (26 Jan, 15 Feb]  14 days
#   3  (15 Feb, 26 Feb]   7 days
#   4  (26 Feb, 26 Mar]  21 days
returns <- data.frame(
  deliv_id = c(1, 2, 2, 3, 3),
  price_date = as.Date(c("2024-01-15", "2024-01-15", "2024-02-15",
                         "2024-02-15", "2024-01-15")),
  expiry = as.Date(c("2024-01-26", "2024-02-26", "2024-02-26",
                     "2024-03-26", "2024-03-26"))
)
returns$tdays <- trading_days_to_expiry(returns$price_date, returns$expiry,
                                        days)

segments <- build_segments(returns, days)
loadings <- segment_loadings(returns, segments)
A <- segment_matrices(loadings, nrow(returns), nrow(segments))


# segments

check("Four segments, cut at the price dates and expiries",
      nrow(segments) == 4 &&
        identical(segments$end, as.Date(c("2024-01-26", "2024-02-15",
                                          "2024-02-26", "2024-03-26"))))
check("Segment lengths 9, 14, 7 and 21 trading days",
      identical(segments$tdays, c(9L, 14L, 7L, 21L)))
check("Lengths in months are trading days / 21",
      isTRUE(all.equal(segments$length, c(9, 14, 7, 21) / 21)))


# segments covered by each return

spans <- split(loadings$segment, loadings$row)
check("Return 1 spans segment 1; 2 spans 1-3; 3 spans 3; 4 spans 3-4; 5 all",
      identical(unname(spans), list(1L, 1:3, 3L, 3:4, 1:4)))
check("Trading days to expiry are 9, 30, 7, 28 and 51",
      identical(returns$tdays, c(9L, 30L, 7L, 28L, 51L)))
check("Every return's segment lengths add up to its trading days to expiry",
      all(tapply(segments$tdays[loadings$segment], loadings$row, sum) ==
            returns$tdays))
check("Squared loadings add up to tau = trading days / 21",
      isTRUE(all.equal(Matrix::rowSums(A$market^2), returns$tdays / 21)))


# contract segments and shared time

check("Eight contract segments: month 1 has 1, month 2 has 3, month 3 has 4",
      max(loadings$contract_segment) == 8 && ncol(A$contract) == 8)
contract_of <- function(row, segment) {
  loadings$contract_segment[loadings$row == row &
                              loadings$segment == segment]
}
check("Returns 2 and 3 (same contract) share the contract segment of 3",
      contract_of(2, 3) == contract_of(3, 3))
check("Returns 2 and 4 (different contracts) do not",
      contract_of(2, 3) != contract_of(4, 3))

shared_market <- as.matrix(A$market %*% Matrix::t(A$market))
shared_contract <- as.matrix(A$contract %*% Matrix::t(A$contract))
check("Returns 2 and 4 share segment 3 in the market matrix: 7/21 months",
      isTRUE(all.equal(shared_market[2, 4], 7 / 21)))
check("... but no contract time, as they are on different contracts",
      shared_contract[2, 4] == 0)
check("Returns 2 and 3 share 7/21 months in both matrices",
      isTRUE(all.equal(c(shared_market[2, 3], shared_contract[2, 3]),
                       c(7, 7) / 21)))
check("Returns 4 and 5 (same contract) share segments 3-4: 28/21 months",
      isTRUE(all.equal(shared_contract[4, 5], 28 / 21)))
check("Returns 1 and 4 do not overlap at all",
      shared_market[1, 4] == 0)

cat("All segment tests passed\n")
