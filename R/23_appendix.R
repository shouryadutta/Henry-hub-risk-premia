# Table A1


# columns of the table
appendix_terms <- c(k1 = "1 month", k2 = "2 months", k3 = "3 months",
                    k4 = "4 months", winter_minus_summer = "Winter $-$ summer",
                    storage_minus_20 = "Storage, $-20$",
                    storage_plus_20 = "Storage, $+20$")


# short row labels so it fits on a landscape page
appendix_labels <- c(
  "M3 without Feb 2021 and all of 2022" = "Without Feb.\\ 2021 and all of 2022",
  "M4: without the 29 extreme delivery months" = "M4: without 29 extreme months",
  "M3 on arithmetic returns" = "Arithmetic returns",
  "M3, PC priors with u = 0.25" = "PC priors, $u = 0.25$",
  "M3, PC priors with u = 1" = "PC priors, $u = 1$")


# M3 once, then the checks in order
appendix_panel_a <- function(check1, check2, check3, check4) {
  all <- rbind(check1, check2, check3, check4)
  main <- all[all$check == "main", ]
  main <- main[!duplicated(main$term), ]
  panel <- rbind(main, all[all$check != "main", ])
  rownames(panel) <- NULL
  panel[, c("check", "model", "returns", "term", "storage_at", "mean",
            "lower", "upper")]
}


appendix_note <- function(simulation_summary, calibrated_summary) {
  seeds <- simulation_summary$seeds[1]
  calibrated_seeds <- calibrated_summary$seeds[1]
  sprintf(paste0(
    "\\textit{Notes:} Panel A: posterior means and, below them, 95\\%% ",
    "credible intervals, in percent of log return (Check 3: arithmetic ",
    "return). Horizon effects are for an average delivery month at normal ",
    "storage; winter minus summer is the average November--March month ",
    "effect minus the average April--October one, and the storage effects ",
    "are relative to normal storage, at each fit's storage group nearest ",
    "$\\pm 20$ points, both per month held. Check 4's refit of M3b is ",
    "reported in the text. ",
    "Panel B: M3 and M3c (crossed delivery-month and sampling-date effects) ",
    "fitted to simulated returns, %d times in each of the first four ",
    "designs and %d times in the last; each cell gives the mean estimate ",
    "and, in parentheses, the number of intervals covering the true value, ",
    "which is zero unless the heading gives one. Storage has no effect in ",
    "any design."),
    seeds, calibrated_seeds)
}


write_appendix_tex <- function(panel_a, simulation_summary, note, path) {
  number <- function(x) {
    sub("^-", "$-$", formatC(x, format = "f", digits = 2))
  }
  terms <- names(appendix_terms)
  headings <- c(main = "",
                extremes = "Check 1: extreme months",
                storage = "Check 2: storage measurement",
                arithmetic = "Check 3: arithmetic returns",
                priors = "Check 4: priors")

  lines <- c(
    "\\begin{threeparttable}",
    "\\begin{tabular}{l*{7}{c}}",
    "\\toprule",
    paste0(" & \\multicolumn{4}{c}{Horizon effects} & ",
           "\\multicolumn{3}{c}{Per month held}\\\\"),
    "\\cmidrule(lr){2-5}\\cmidrule(lr){6-8}",
    paste0(" & ", paste(appendix_terms, collapse = " & "), "\\\\"),
    "\\midrule",
    "\\multicolumn{8}{l}{\\textit{A. Main model and Checks 1--4}}\\\\"
  )
  for (check in names(headings)) {
    rows <- panel_a[panel_a$check == check, ]
    if (nrow(rows) == 0) next
    # M3 goes right under the panel heading
    if (check != "main") {
      lines <- c(lines, "\\addlinespace[0.1em]",
                 sprintf("\\multicolumn{8}{l}{%s}\\\\", headings[[check]]))
    }
    for (model in unique(rows$model)) {
      r <- rows[rows$model == model, ]
      r <- r[match(terms, r$term), ]
      label <- if (model %in% names(appendix_labels)) {
        appendix_labels[[model]]
      } else {
        model
      }
      lines <- c(lines,
        paste0("\\quad ", label, " & ", paste(number(r$mean), collapse = " & "),
               "\\\\"),
        paste0("\\quad\\quad ", format(r$returns[1], big.mark = ","),
               " returns & ",
               paste0("[", number(r$lower), ", ", number(r$upper), "]",
                      collapse = " & "), "\\\\"))
    }
  }

  lines <- c(lines, "\\midrule",
             "\\multicolumn{8}{l}{\\textit{B. Check 5: simulated returns}}\\\\")
  contrast <- simulation_summary$truth[
    simulation_summary$world == "M2 profile" &
      simulation_summary$term == "winter_minus_summer"][1]
  volatility <- simulation_summary[
    simulation_summary$world == "seasonal volatility" &
      simulation_summary$model == "M3", ]
  convexity <- stats::setNames(volatility$truth, volatility$term)
  worlds <- c(
    "no effects" = paste("No premium, no seasonality; storage moves with",
                         "past prices"),
    "M2 profile" = paste0("M2's seasonal profile as the true premium ",
                          "(winter minus summer ", number(contrast),
                          " per month held); storage moves with past ",
                          "prices"),
    "independent storage" = paste("No premium, no seasonality; storage from",
                                  "an independent price path"),
    "seasonal volatility" = paste(
      "No premium on the arithmetic scale; market volatility higher in",
      "November--March"),
    "calibrated" = paste("No premium, no seasonality; storage calibrated",
                         "to the data"))
  note <- paste0(note, " In the seasonal-volatility design the true log ",
                 "effects are the convexity term: horizon effects of ",
                 number(convexity[["k1"]]), " to ", number(convexity[["k4"]]),
                 " and winter minus summer ",
                 number(convexity[["winter_minus_summer"]]),
                 " per month held.")
  for (world in names(worlds)) {
    rows <- simulation_summary[simulation_summary$world == world, ]
    lines <- c(lines, "\\addlinespace[0.1em]",
               sprintf("\\multicolumn{8}{l}{%s}\\\\", worlds[[world]]))
    for (model in c("M3", "M3c")) {
      r <- rows[rows$model == model, ]
      r <- r[match(terms, r$term), ]
      lines <- c(lines,
        paste0("\\quad ", model, " & ",
               paste0(number(r$mean), " (", r$covered, "/", r$seeds, ")",
                      collapse = " & "), "\\\\"))
    }
  }
  lines <- c(lines, "\\bottomrule", "\\end{tabular}",
             "\\begin{tablenotes}[flushleft]", "\\scriptsize",
             paste("\\item", note), "\\end{tablenotes}",
             "\\end{threeparttable}")

  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  writeLines(lines, path)
  path
}
