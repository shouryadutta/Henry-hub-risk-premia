# mean-variance hedge ratios, futures held to expiry (no basis risk)
#   utility   1 + pi / (gamma * sigma^2)
#   producer  1 - pi / (gamma * sigma^2)
# pi is the arithmetic premium, gamma the risk aversion per unit of notional


# one ratio per draw and delivery month, then averaged over the season
hedge_ratios <- function(draws, gammas = c(2, 5, 10)) {
  # variance of a lognormal with mean 1 + pi
  variance <- (exp(draws$V) - 1) * (1 + draws$arithmetic)^2
  ratio <- draws$arithmetic / variance
  rows <- list()
  for (season in c("winter", "summer", "all")) {
    for (k in 1:4) {
      x <- season_mean(ratio, season, k)
      volatility <- 100 * median(sqrt(season_mean(variance, season, k)))
      for (gamma in gammas) {
        utility <- 1 + x / gamma
        q <- unname(quantile(utility, c(0.5, 0.025, 0.975)))
        rows[[length(rows) + 1]] <- data.frame(
          season = season, horizon = k, gamma = gamma,
          volatility = volatility,
          utility = q[1], utility_lower = q[2], utility_upper = q[3],
          producer = 2 - q[1], producer_lower = 2 - q[3],
          producer_upper = 2 - q[2],
          p_utility_below_one = mean(utility < 1))
      }
    }
  }
  do.call(rbind, rows)
}


# Panel E, utility only (producer is 2 minus that)
write_table4_continued_tex <- function(hedge, path, draws = 20000) {
  number <- function(x) sub("^-", "$-$", formatC(x, format = "f", digits = 2))
  seasons <- c(winter = "Winter (November--March)",
               summer = "Summer (April--October)")
  lines <- c(
    "\\begin{threeparttable}",
    "\\begin{tabular}{l*{4}{c}}",
    "\\toprule",
    " & 1 month & 2 months & 3 months & 4 months\\\\",
    "\\midrule",
    paste0("\\multicolumn{5}{l}{\\textit{E. Optimal hedge ratio of a ",
           "utility, $h^*$ (a producer's is $2 - h^*$)}}\\\\"))
  for (s in names(seasons)) {
    lines <- c(lines, sprintf("\\multicolumn{5}{l}{%s}\\\\", seasons[[s]]))
    for (gamma in sort(unique(hedge$gamma))) {
      r <- hedge[hedge$season == s & hedge$gamma == gamma, ]
      r <- r[order(r$horizon), ]
      lines <- c(lines,
        paste0("\\quad $\\gamma = ", gamma, "$ & ",
               paste(number(r$utility), collapse = " & "), "\\\\"),
        paste0(" & ", paste0("[", number(r$utility_lower), ", ",
                             number(r$utility_upper), "]", collapse = " & "),
               "\\\\"))
    }
  }
  note <- paste0(
    "\\textit{Notes:} A utility that must buy gas at delivery buys $h$ ",
    "futures at the sampling date and holds them to expiry. Minimizing the ",
    "mean plus $\\gamma/2$ times the variance of its cost gives ",
    "$h^* = 1 + \\pi / (\\gamma \\sigma^2)$, where $\\pi$ is the premium on ",
    "the arithmetic scale (Panel A), $\\sigma^2$ the variance of the ",
    "arithmetic return to expiry and $\\gamma$ the risk aversion per unit of ",
    "notional (Section~\\ref{sec:pricing}). A producer that sells gas at ",
    "delivery and sells futures has $h^* = 1 - \\pi / (\\gamma \\sigma^2)$, ",
    "the mirror image. Both are computed for each of ",
    format(draws, big.mark = ","), " joint posterior ",
    "samples of M3 and each delivery month, with ",
    "$\\sigma^2 = (e^{V} - 1)(1 + \\pi)^2$, the variance of the ",
    "arithmetic return when the log return is normal with M3's variance $V$ ",
    "and the expected gross return is $1 + \\pi$ (as in the notes to ",
    "Panels A--D), and averaged over ",
    "the months of each season; posterior medians and 95\\% credible ",
    "intervals.")
  lines <- c(lines, "\\bottomrule", "\\end{tabular}",
             "\\begin{tablenotes}[flushleft]", "\\footnotesize",
             paste("\\item", note), "\\end{tablenotes}",
             "\\end{threeparttable}")
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  writeLines(lines, path)
  path
}
