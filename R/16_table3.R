# Table 3 and the PIT histogram


# WAIC and LPML only compare fits with the same shocks
compare_fits <- function(fits, labels) {
  data.frame(
    model = labels,
    waic = sapply(fits, function(fit) fit$waic$waic),
    waic_p = sapply(fits, function(fit) fit$waic$p.eff),
    lpml = sapply(fits, function(fit) sum(log(fit$cpo$cpo))),
    log_ml = sapply(fits, function(fit) fit$mlik[1, 1]),
    cpo_failures = sapply(fits, function(fit) {
      sum(fit$cpo$failure > 0, na.rm = TRUE)
    })
  )
}


# storage at the groups nearest -20 and +20
m3_posterior_summary <- function(m3) {
  summarise <- function(panel, term, s) {
    data.frame(panel = panel, term = term, mean = 100 * s$mean,
               sd = 100 * s$sd, lower = 100 * s$`0.025quant`,
               upper = 100 * s$`0.975quant`)
  }
  horizons <- summarise("horizon", paste0("k", 1:4),
                        m3$summary.fixed[paste0("k", 1:4), ])
  contrast <- summarise("effect", "winter_minus_summer",
                        m3$summary.lincomb.derived["winter_minus_summer", ])
  storage <- m3$summary.random$stor_grp
  nearest <- sapply(c(-20, 20), function(x) which.min(abs(storage$ID - x)))
  storage <- summarise("effect", sprintf("storage_at_%+.1f", storage$ID[nearest]),
                       storage[nearest, ])

  order <- c("seas_yr", "market_w", "market_s", "market", "strip_w",
             "strip_s", "contract_w", "contract_s", "noise", "dmonth",
             "stor_grp")
  sds <- hyperparameter_sds(m3)
  sds <- sds[match(intersect(order, sds$component), sds$component), ]
  sds <- data.frame(panel = "sd", term = sds$component, mean = sds$mean,
                    sd = sds$sd, lower = sds$lower, upper = sds$upper)

  table <- rbind(horizons, contrast, storage, sds)
  rownames(table) <- NULL
  table
}


table3_note <- function(analysis) {
  month_year <- function(date) {
    paste(month.name[as.integer(format(date, "%m"))], format(date, "%Y"))
  }
  paste0(
    "\\textit{Notes:} ", format(nrow(analysis), big.mark = ","),
    " held-to-expiry log returns of Henry Hub futures, ",
    length(unique(analysis$delivery)), " delivery months from ",
    month_year(min(analysis$delivery)), " to ",
    month_year(max(analysis$delivery)), ". Panel A adds M3's mean terms ",
    "one at a time. Every model shares M3's overlap structure: market, ",
    "winter-strip and contract shocks on calendar segments, with separate ",
    "precisions for the market and winter-strip shocks of November--March ",
    "and April--October segments and for the contract shocks of winter and ",
    "summer delivery, and settlement noise. ",
    "WAIC (lower is better) and LPML, the sum of the log conditional ",
    "predictive ordinates (higher is better), are leave-one-out criteria; ",
    "with overlapping returns they partly measure how well a left-out ",
    "return is predicted from the returns it overlaps with, so they compare ",
    "only models with the same overlap structure. Because INLA integrates ",
    "over the hyperparameters numerically, WAIC and LPML vary by up to about ",
    "9 and 2 points between identical refits, so smaller differences are not ",
    "meaningful; the log marginal likelihood varies by less than 0.1. The log ",
    "marginal likelihood is higher for the better model. Panel B gives M3's posterior ",
    "means, standard deviations and 95\\% credible intervals, in percent: ",
    "horizon effects for an average delivery month at normal storage; the ",
    "average winter (November--March) month effect minus the average summer ",
    "(April--October) one and the storage curve relative to normal storage ",
    "at the storage groups nearest $\\pm 20$ points, both per month held ",
    "(the seasonal and storage curves are multiplied by the time to expiry); ",
    "and the standard deviations, those of the segment shocks per ",
    "square-root month."
  )
}


write_table3_tex <- function(comparison, summary, note, path) {
  number <- function(x, digits = 2) {
    sub("^-", "$-$", formatC(x, format = "f", digits = digits, big.mark = ","))
  }
  model_labels <- c("Horizon effects only", "+ seasonal effect",
                    "+ storage curve", "+ season-year effect (M3)")
  term_labels <- c(
    k1 = "1 month", k2 = "2 months", k3 = "3 months", k4 = "4 months",
    winter_minus_summer = "Winter minus summer, per month held",
    seas_yr = "Season-year effect", market = "Market shocks",
    market_w = "Market shocks, November--March",
    market_s = "Market shocks, April--October",
    strip_w = "Winter-strip shocks, November--March",
    strip_s = "Winter-strip shocks, April--October",
    contract_w = "Contract shocks, winter delivery",
    contract_s = "Contract shocks, summer delivery",
    noise = "Settlement noise", dmonth = "Seasonal effect",
    stor_grp = "Storage curve"
  )
  label_of <- function(term) {
    if (grepl("^storage_at_", term)) {
      at <- as.numeric(sub("^storage_at_", "", term))
      return(paste0("Storage, deviation ", sub("^-", "$-$", sprintf("%+.1f", at)),
                    ", per month held"))
    }
    term_labels[[term]]
  }
  panels <- c(horizon = "Horizon effects",
              effect = "Seasonal and storage effects",
              sd = "Standard deviations")

  lines <- c(
    "\\begin{threeparttable}",
    "\\begin{tabular}{lrrrr}",
    "\\toprule",
    "\\multicolumn{5}{l}{\\textit{A. Model comparison}}\\\\",
    " & WAIC & $p_{\\mathrm{WAIC}}$ & LPML & Log marg.\\ lik.\\\\",
    "\\midrule"
  )
  for (i in seq_len(nrow(comparison))) {
    lines <- c(lines, paste0(
      model_labels[i], " & ", number(comparison$waic[i], 1), " & ",
      number(comparison$waic_p[i], 0), " & ", number(comparison$lpml[i], 1),
      " & ", number(comparison$log_ml[i], 1), "\\\\"))
  }
  lines <- c(lines, "\\midrule",
             "\\multicolumn{5}{l}{\\textit{B. Posterior summaries of M3 (\\%)}}\\\\",
             " & Mean & SD & 2.5\\% & 97.5\\%\\\\", "\\midrule")
  for (panel in names(panels)) {
    if (panel != names(panels)[1]) lines <- c(lines, "\\addlinespace")
    lines <- c(lines, sprintf("\\multicolumn{5}{l}{%s}\\\\", panels[panel]))
    rows <- summary[summary$panel == panel, ]
    for (i in seq_len(nrow(rows))) {
      lines <- c(lines, paste0(
        "\\quad ", label_of(rows$term[i]), " & ", number(rows$mean[i]), " & ",
        number(rows$sd[i]), " & ", number(rows$lower[i]), " & ",
        number(rows$upper[i]), "\\\\"))
    }
  }
  lines <- c(lines, "\\bottomrule", "\\end{tabular}",
             "\\begin{tablenotes}[flushleft]", "\\footnotesize",
             paste("\\item", note), "\\end{tablenotes}",
             "\\end{threeparttable}")

  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  writeLines(lines, path)
  path
}


# a hump means the predictions are too wide, a U shape too narrow
plot_pit <- function(fit, analysis, paths) {
  pit <- fit$cpo$pit
  groups <- list("All returns" = rep(TRUE, length(pit)),
                 "Winter delivery" = analysis$season == "W",
                 "Summer delivery" = analysis$season == "S")

  for (path in paths) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    if (grepl("\\.pdf$", path)) {
      pdf(path, width = 9, height = 3.2)
    } else {
      png(path, width = 1800, height = 640, res = 200)
    }
    par(mfrow = c(1, 3), mar = c(4, 4, 2.5, 1))
    for (name in names(groups)) {
      hist(pit[groups[[name]]], breaks = seq(0, 1, by = 0.05), freq = FALSE,
           col = "grey85", border = "white", ylim = c(0, 2.2),
           main = name, xlab = "PIT", ylab = "Density")
      abline(h = 1, lty = 2)
    }
    dev.off()
  }
  paths
}
