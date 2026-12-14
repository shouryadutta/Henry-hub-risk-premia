# Table 1


# naive t, ignores the overlap between returns
describe_returns <- function(r) {
  data.frame(
    n = length(r),
    mean = 100 * mean(r),
    sd = 100 * sd(r),
    t = mean(r) / (sd(r) / sqrt(length(r)))
  )
}


make_table1 <- function(analysis) {
  samples <- list(
    "All"             = rep(TRUE, nrow(analysis)),
    "Winter delivery" = analysis$season == "W",
    "Summer delivery" = analysis$season == "S",
    "Pre-shale"       = analysis$era == "pre-shale",
    "Shale"           = analysis$era == "shale",
    "LNG export"      = analysis$era == "LNG export"
  )

  rows <- list()
  for (sample_name in names(samples)) {
    for (horizon in 1:4) {
      in_cell <- samples[[sample_name]] & analysis$k == horizon
      rows[[length(rows) + 1]] <- cbind(sample = sample_name, k = horizon,
                                        describe_returns(analysis$r[in_cell]))
    }
  }
  do.call(rbind, rows)
}


table1_note <- function() {
  paste0(
    "\\textit{Notes:} Realized log returns, in percent, of a long position ",
    "in the futures contract for delivery month $d$, bought on the sampling ",
    "date in month $d-k$ (horizon $k$) and held to final settlement, for ",
    "deliveries from February 1994 to April 2024. Winter delivery is ",
    "November to March and summer delivery April to October; the eras are ",
    "by year of delivery: pre-shale to 2008, shale 2009--2015 and LNG ",
    "export from 2016. N is the number of returns and SD their standard ",
    "deviation. The naive $t$-statistic is the mean divided by ",
    "SD$/\\sqrt{N}$: it treats the returns as independent, which ",
    "overlapping returns are not (Table~\\ref{tab:baseline} allows for the ",
    "overlap).")
}


# needs booktabs and threeparttable
write_table1_tex <- function(table1, path) {
  number <- function(x) sub("^-", "$-$", sprintf("%.2f", x))
  formatted <- data.frame(
    Sample = ifelse(table1$k == 1, table1$sample, ""),
    Horizon = table1$k,
    N = table1$n,
    "Mean (\\%)" = number(table1$mean),
    "SD (\\%)" = number(table1$sd),
    "Naive $t$" = number(table1$t),
    check.names = FALSE
  )
  latex <- knitr::kable(formatted, format = "latex", booktabs = TRUE,
                        align = "lrrrrr", escape = FALSE,
                        linesep = c("", "", "", "\\addlinespace"))
  lines <- c("\\begin{threeparttable}", trimws(as.character(latex)),
             "\\begin{tablenotes}[flushleft]", "\\footnotesize",
             paste("\\item", table1_note()), "\\end{tablenotes}",
             "\\end{threeparttable}")

  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  writeLines(lines, path)
  path
}
