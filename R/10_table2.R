# Table 2, M0 with the three sets of standard errors.
# Don't compare horizons with the clustered matrix. It isn't positive
# semi-definite in that direction, and sandwich's fix = TRUE leaves almost no
# variance there (t = -7.8 for k4 - k3, -1.2 with Driscoll-Kraay).


# average Nov-Mar effect minus average Apr-Oct effect
winter_minus_summer_weights <- function(coef_names) {
  winter <- c("Nov", "Dec", "Jan", "Feb", "Mar")
  month_weight <- ifelse(month.abb %in% winter, 1 / 5, -1 / 7)
  names(month_weight) <- month.abb

  weights <- setNames(numeric(length(coef_names)), coef_names)
  free <- month.abb[1:11]
  weights[paste0("dmonth", free)] <- month_weight[free] - month_weight["Dec"]
  weights
}


# in percent, storage per 10 points
make_table2 <- function(m0, covariances) {
  table <- m0_standard_errors(m0, covariances)

  weights <- winter_minus_summer_weights(names(coef(m0)))
  contrast <- data.frame(term = "winter_minus_summer",
                         estimate = sum(weights * coef(m0)))
  for (method in names(covariances)) {
    variance <- drop(weights %*% covariances[[method]] %*% weights)
    contrast[[paste0("se_", method)]] <- sqrt(variance)
  }
  for (method in names(covariances)) {
    contrast[[paste0("t_", method)]] <- contrast$estimate /
      contrast[[paste0("se_", method)]]
  }
  table <- rbind(table, contrast)

  table$term[table$term == "stor_dev"] <- "stor_dev_per_10_points"
  scale <- ifelse(table$term == "stor_dev_per_10_points", 1000, 100)
  in_percent <- c("estimate", grep("^se_", names(table), value = TRUE))
  table[in_percent] <- table[in_percent] * scale

  table$panel <- ifelse(grepl("^k", table$term), "horizon",
                 ifelse(grepl("^dmonth", table$term), "month",
                 ifelse(table$term == "winter_minus_summer", "contrast",
                        "storage")))
  table[c("panel", setdiff(names(table), "panel"))]
}


# Wald tests: all months zero, all horizons equal. NA when the matrix isn't
# positive definite for the test
m0_joint_tests <- function(m0, covariances) {
  b <- coef(m0)
  select <- function(terms) {
    rows <- diag(length(b))[match(terms, names(b)), , drop = FALSE]
    rownames(rows) <- terms
    rows
  }
  hypotheses <- list(
    months_zero = select(paste0("dmonth", month.abb[1:11])),
    horizons_equal = select(c("k2", "k3", "k4")) - select(c("k1", "k1", "k1"))
  )

  rows <- list()
  for (test in names(hypotheses)) {
    R <- hypotheses[[test]]
    difference <- drop(R %*% b)
    row <- data.frame(test = test, df = nrow(R))
    for (method in names(covariances)) {
      V <- R %*% covariances[[method]] %*% t(R)
      values <- eigen(V, symmetric = TRUE, only.values = TRUE)$values
      statistic <- NA_real_
      if (min(values) > 1e-10 * max(values)) {
        statistic <- drop(difference %*% solve(V, difference))
      }
      row[[paste0("chisq_", method)]] <- statistic
      row[[paste0("p_", method)]] <- pchisq(statistic, nrow(R),
                                            lower.tail = FALSE)
    }
    rows[[test]] <- row
  }
  result <- do.call(rbind, rows)
  rownames(result) <- NULL
  result
}


table2_note <- function(m0, analysis, covariance_check) {
  y <- fitted(m0) + residuals(m0)
  r_squared <- 1 - sum(residuals(m0)^2) / sum((y - mean(y))^2)
  month_year <- function(date) {
    paste(month.name[as.integer(format(date, "%m"))], format(date, "%Y"))
  }
  negative <- covariance_check$negative_eigenvalues[
    covariance_check$method == "clustered"]

  note <- paste0(
    "\\textit{Notes:} OLS estimates of M0 on ",
    format(nrow(analysis), big.mark = ","), " held-to-expiry log returns of ",
    "Henry Hub futures, ", length(unique(analysis$delivery)),
    " delivery months from ", month_year(min(analysis$delivery)), " to ",
    month_year(max(analysis$delivery)), ". Horizon effects are the expected ",
    "log return at each horizon for an average delivery month with storage ",
    "at its five-year average. Delivery-month effects are per month held ",
    "(their regressors are multiplied by the time to expiry), as deviations ",
    "from the average month, and sum to zero. Winter minus summer is the ",
    "average November--March effect minus the average April--October ",
    "effect, per month held. Estimates and standard errors are in percent; ",
    "the storage effect is per 10 points of storage deviation and month ",
    "held. Standard errors in parentheses, ",
    "$t$-statistics in brackets. Driscoll--Kraay: sampling date as the time ",
    "index, Bartlett kernel with lag 4. Two-way clustered: by delivery month (",
    length(unique(analysis$deliv_id)), " clusters) and sampling date (",
    length(unique(analysis$samp_id)), " clusters). The joint tests are Wald ",
    "$\\chi^2$ tests that the eleven free month effects are zero and that the ",
    "four horizon effects are equal. "
  )
  if (negative > 0) {
    note <- paste0(note,
      "The two-way clustered covariance matrix is not positive ",
      "semi-definite: it has ", negative, " negative eigenvalues, in ",
      "directions that compare horizon effects. Each clustered standard ",
      "error shown is valid on its own, but the matrix cannot be used to ",
      "compare horizons (--). ")
  }
  paste0(note, sprintf("$R^2 = %.3f$; residual standard error %.1f\\%%.",
                       r_squared, 100 * sigma(m0)))
}


# standard errors in parentheses, t-stats in brackets below
write_table2_tex <- function(table2, tests, note, path) {
  methods <- c("naive", "driscoll_kraay", "clustered")
  number <- function(x) {
    ifelse(is.na(x), "--",
           sub("^-", "$-$", formatC(x, format = "f", digits = 2)))
  }
  p_value <- function(p) {
    ifelse(is.na(p), "--",
           ifelse(p < 0.001, "$<$0.001", formatC(p, format = "f", digits = 3)))
  }
  labels <- c(k1 = "1 month", k2 = "2 months", k3 = "3 months",
              k4 = "4 months", setNames(month.name, paste0("dmonth", month.abb)),
              stor_dev_per_10_points = "Storage deviation (per 10 points)",
              # both per month held, see the note
              winter_minus_summer = "Winter minus summer")
  panels <- c(horizon = "Horizon effects",
              month = "Delivery-month effects, per month held",
              storage = "Storage, per month held",
              contrast = "Seasonal contrast and joint tests")
  test_labels <- c(months_zero = "Month effects all zero",
                   horizons_equal = "Horizon effects all equal")

  lines <- c(
    "\\begin{threeparttable}",
    "\\begin{tabular}{lrccc}",
    "\\toprule",
    " & & \\multicolumn{3}{c}{Standard error [\\textit{t}-statistic]}\\\\",
    "\\cmidrule(l){3-5}",
    " & Estimate & Naive & Driscoll--Kraay & Two-way clustered\\\\",
    "\\midrule"
  )
  for (panel in names(panels)) {
    if (panel != names(panels)[1]) lines <- c(lines, "\\addlinespace")
    lines <- c(lines, sprintf("\\multicolumn{5}{l}{\\textit{%s}}\\\\",
                              panels[panel]))
    rows <- table2[table2$panel == panel, ]
    for (i in seq_len(nrow(rows))) {
      se <- unlist(rows[i, paste0("se_", methods)])
      t <- unlist(rows[i, paste0("t_", methods)])
      lines <- c(lines,
        paste0(labels[rows$term[i]], " & ", number(rows$estimate[i]), " & ",
               paste0("(", number(se), ")", collapse = " & "), "\\\\"),
        paste0(" & & ", paste0("[", number(t), "]", collapse = " & "), "\\\\"))
    }
  }
  for (i in seq_len(nrow(tests))) {
    p <- unlist(tests[i, paste0("p_", methods)])
    lines <- c(lines,
      paste0(test_labels[tests$test[i]], " ($\\chi^2_{", tests$df[i],
             "}$), $p$-value & & ", paste(p_value(p), collapse = " & "), "\\\\"))
  }
  lines <- c(lines, "\\bottomrule", "\\end{tabular}",
             "\\begin{tablenotes}[flushleft]", "\\footnotesize",
             paste("\\item", note), "\\end{tablenotes}",
             "\\end{threeparttable}")

  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  writeLines(lines, path)
  path
}
