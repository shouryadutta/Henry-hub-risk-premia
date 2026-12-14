# small helpers
# months are stored as their first day (April 2024 = 2024-04-01)


# first day of the month, months_later months on
first_of_month <- function(date, months_later = 0) {
  months <- as.integer(format(date, "%Y")) * 12 +
    as.integer(format(date, "%m")) - 1 + months_later
  as.Date(sprintf("%d-%02d-01", months %/% 12, months %% 12 + 1),
          format = "%Y-%m-%d")
}


# stop if a raw file is missing or isn't the one we used
check_raw_file <- function(path, md5) {
  stopifnot(
    "raw file not found" = file.exists(path),
    "raw file differs from the MD5 in _targets.R" =
      unname(tools::md5sum(path)) %in% md5
  )
  path
}


# file names end in the date, so the last one is the newest
newest_file <- function(dir, pattern) {
  files <- sort(list.files(dir, pattern = pattern, full.names = TRUE))
  if (length(files) == 0) NA_character_ else files[length(files)]
}


save_rds <- function(x, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  saveRDS(x, path)
  path
}


save_csv <- function(x, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(x, path, row.names = FALSE, na = "")
  path
}
