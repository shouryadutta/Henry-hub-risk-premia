# EIA storage data. The monthly file is U.S. working gas in MMcf, the two
# weekly files are Lower 48 in Bcf and get joined into one series.


# from 1976, there are gaps before that
read_storage_monthly <- function(path) {
  raw <- readxl::read_excel(
    path,
    sheet = "Data 1",
    skip = 3,
    col_names = c("date", "value"),
    col_types = c("date", "numeric")
  )
  monthly <- tibble::tibble(
    month = first_of_month(as.Date(raw$date)),
    storage_bcf = raw$value / 1000  # MMcf to Bcf
  )
  monthly <- monthly[monthly$month >= as.Date("1976-01-01"), ]

  all_months <- seq(monthly$month[1], by = "month",
                    length.out = nrow(monthly))
  stopifnot(
    "blank months after 1975" = !anyNA(monthly$storage_bcf),
    "months are not consecutive" = identical(monthly$month, all_months),
    "values are not in Bcf" =
      all(monthly$storage_bcf > 100 & monthly$storage_bcf < 6000)
  )
  monthly
}


# works for both weekly files
read_storage_weekly <- function(path) {
  sheet <- suppressMessages(
    readxl::read_excel(path, sheet = "html_report_history", col_names = FALSE)
  )

  # data start below the header row
  header_row <- which(sheet[[1]] == "Week ending")
  stopifnot("no 'Week ending' header row" = length(header_row) == 1)
  weeks <- sheet[(header_row + 1):nrow(sheet), ]
  names(weeks) <- as.character(unlist(sheet[header_row, ]))
  weeks <- weeks[!is.na(weeks[["Week ending"]]), ]

  weekly <- tibble::tibble(
    # Excel date origin
    week_ending = as.Date(as.numeric(weeks[["Week ending"]]),
                          origin = "1899-12-30"),
    storage_bcf = as.numeric(weeks[["Total Lower 48"]]),
    source = weeks[["Source"]]
  )

  stopifnot(
    "blank weeks" = !anyNA(weekly$storage_bcf),
    "week-ending dates are not Fridays" =
      all(format(weekly$week_ending, "%u") == "5"),
    "weeks are not consecutive" = all(diff(weekly$week_ending) == 7)
  )
  weekly
}


# archive until Dec 2009, then the five-region file
splice_storage_weekly <- function(archive, current) {
  archive_part <- archive[archive$week_ending < min(current$week_ending), ]
  archive_part$file <- "archngshistory.xls"
  current$file <- "ngshistory.xls"

  spliced <- rbind(archive_part, current)
  stopifnot("spliced weeks are not consecutive" =
              all(diff(spliced$week_ending) == 7))
  spliced
}


# both files side by side, to see the 2010-2015 overlap
merged_weekly_storage_table <- function(spliced, archive, current) {
  archive_bcf <- archive$storage_bcf[match(spliced$week_ending,
                                           archive$week_ending)]
  five_region_bcf <- current$storage_bcf[match(spliced$week_ending,
                                               current$week_ending)]
  data.frame(
    week_ending = spliced$week_ending,
    total_lower48_bcf = spliced$storage_bcf,
    from_file = spliced$file,
    eia_source = spliced$source,
    archive_bcf = archive_bcf,
    five_region_bcf = five_region_bcf,
    overlap_diff_bcf = five_region_bcf - archive_bcf
  )
}


# compare the two weekly files where they overlap, and weekly with monthly at
# month ends (monthly includes Alaska)
check_storage_splice <- function(archive, current, weekly, monthly) {
  # overlap weeks
  overlap <- merge(archive, current, by = "week_ending",
                   suffixes = c("_archive", "_current"))
  overlap_diff <- overlap$storage_bcf_current - overlap$storage_bcf_archive
  overlap_period <- paste(format(range(overlap$week_ending)), collapse = " to ")
  rows <- list(summarise_difference(
    "Five-region minus archive, overlap weeks",
    overlap_period,
    overlap_diff,
    100 * overlap_diff / overlap$storage_bcf_archive
  ))

  # month ends
  month_end <- first_of_month(monthly$month, 1) - 1
  inside <- month_end >= min(weekly$week_ending) &
    month_end <= max(weekly$week_ending)
  month_end <- month_end[inside]
  monthly_bcf <- monthly$storage_bcf[inside]

  weekly_bcf <- approx(as.numeric(weekly$week_ending), weekly$storage_bcf,
                       xout = as.numeric(month_end))$y
  diff_bcf <- weekly_bcf - monthly_bcf
  diff_pct <- 100 * diff_bcf / monthly_bcf

  periods <- list(
    "1994-Feb 2002 (reconstruction)" = month_end < as.Date("2002-03-01"),
    "Mar 2002-2009" = month_end >= as.Date("2002-03-01") &
      month_end < as.Date("2010-01-01"),
    "2010 on" = month_end >= as.Date("2010-01-01")
  )
  for (period in names(periods)) {
    selected <- periods[[period]]
    rows[[length(rows) + 1]] <- summarise_difference(
      "Weekly at month end minus monthly",
      period,
      diff_bcf[selected],
      diff_pct[selected]
    )
  }
  do.call(rbind, rows)
}


summarise_difference <- function(check, period, diff_bcf, diff_pct) {
  data.frame(
    check = check,
    period = period,
    n = length(diff_bcf),
    mean_diff = mean(diff_bcf),
    mean_abs_diff = mean(abs(diff_bcf)),
    max_abs_diff = max(abs(diff_bcf)),
    share_within_2bcf = mean(abs(diff_bcf) <= 2),
    mean_abs_pct = mean(abs(diff_pct))
  )
}
