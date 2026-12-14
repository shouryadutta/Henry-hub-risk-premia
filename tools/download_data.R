# gets EIA's futures prices and checks that they are the ones used in the paper
#   Rscript tools/download_data.R
# if the download fails, save the file from
# https://www.eia.gov/dnav/ng/ng_pri_fut_s1_d.htm and pass its path:
#   Rscript tools/download_data.R ~/Downloads/NG_PRI_FUT_S1_D.xls

url <- "https://www.eia.gov/dnav/ng/xls/NG_PRI_FUT_S1_D.xls"

# same md5 as in _targets.R
expected <- "09db82ef20392e0e460f551d5aa032d9"

source("R/00_helpers.R")
source("R/01_futures.R")

dest <- file.path("data", "raw",
                  paste0("NG_PRI_FUT_S1_D_", format(Sys.Date()), ".xls"))
dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)

given <- commandArgs(trailingOnly = TRUE)
if (length(given) > 0) {
  if (!file.exists(given[1])) stop("file not found: ", given[1], call. = FALSE)
  if (normalizePath(given[1]) != normalizePath(dest, mustWork = FALSE)) {
    file.copy(given[1], dest, overwrite = TRUE)
  }
  cat("Copied", given[1], "to", dest, "\n")
} else {
  utils::download.file(url, dest, mode = "wb", quiet = TRUE)
  cat("Downloaded", url, "to", dest, "\n")
}

found <- futures_checksum(dest)
prices <- read_futures_long(dest)
cat(sprintf("Futures prices: Contracts 1-4, %s to %s, %d rows\n",
            format(min(prices$date)), format(max(prices$date)),
            nrow(prices)))
cat("MD5 of the file:          ", unname(tools::md5sum(dest)), "\n")
cat("MD5 of the futures prices:", found, "\n")

if (found != expected) {
  # rename it so the pipeline doesn't pick it up
  kept <- paste0(dest, ".mismatch")
  file.rename(dest, kept)
  stop("The futures prices differ from those used in the paper (expected ",
       expected, "). EIA may have revised its history. The file is kept as ",
       kept, ".", call. = FALSE)
}
cat("OK: these are the futures prices used in the paper.",
    "Next: targets::tar_make()\n")
