# Table A2: do the seasonal and storage effects change with the horizon?
#   common   same curve at every horizon
#   tau      per month held, as in M3
#   horizon  separate curve for each horizon


# check 6, market variance by era and season
market_effects_by_era <- function(segment_A, segment_spans, segments) {
  heating <- market_heating(segment_spans, ncol(segment_A$market))
  era <- cut(segments$start,
             as.Date(c("1900-01-01", "2009-01-01", "2016-01-01", "2100-01-01")),
             labels = c("pre", "shale", "lng"), right = FALSE)
  group <- paste0("market_", era, ifelse(heating, "_w", "_s"))
  keep <- unique(group)
  list(A = lapply(keep, function(g) segment_A$market[, group == g, drop = FALSE]),
       effects = stats::setNames(lapply(keep, function(g) seq_len(sum(group == g))),
                                 keep))
}


# segments and family = "T" are for check 6, smooth_season for check 7
fit_m3_horizon <- function(analysis, segment_A, segment_spans,
                           season_by = c("common", "tau", "horizon"),
                           storage_by = c("common", "tau", "horizon"),
                           u = 0.5, segments = NULL,
                           family = c("gaussian", "T"),
                           smooth_season = FALSE) {
  season_by <- match.arg(season_by)
  storage_by <- match.arg(storage_by)
  family <- match.arg(family)
  stor_grp <- storage_groups(analysis$stor_dev)
  groups <- sort(unique(stor_grp))
  at_normal <- matrix(normal_storage_weights(groups), nrow = 1)
  market <- if (is.null(segments)) {
    market_effects(segment_A, segment_spans, TRUE)
  } else {
    market_effects_by_era(segment_A, segment_spans, segments)
  }
  # same shocks as M3
  overlap <- overlap_structure(analysis, segment_A, segment_spans, market)
  noise_prior <- if (family == "T") {
    c(pc_prior(u), list(dof = list(prior = "pc.dof", param = c(15, 0.5))))
  } else {
    pc_prior(u)
  }
  # extraconstr is for one curve, INLA repeats it for each horizon
  month_sum <- matrix(1, 1, 12)

  covariates <- data.frame(k1 = as.numeric(analysis$k == 1),
                           k2 = as.numeric(analysis$k == 2),
                           k3 = as.numeric(analysis$k == 3),
                           k4 = as.numeric(analysis$k == 4),
                           dmonth = analysis$dmonth, stor_grp = stor_grp,
                           seas_yr = analysis$seas_yr, tau = analysis$tau,
                           horizon = analysis$k)
  stack <- INLA::inla.stack(
    data = list(r = analysis$r),
    A = c(overlap$A, list(1)),
    effects = c(overlap$effects, list(covariates))
  )

  season_term <- switch(season_by,
    common = paste("f(dmonth, model = 'iid', constr = TRUE, values = 1:12,",
                   "hyper = free_months())"),
    tau = if (smooth_season) {
      # smoothed profile, check 7
      paste("f(dmonth, tau, model = 'rw2', cyclic = TRUE,",
            "scale.model = TRUE, constr = TRUE, values = 1:12,",
            "hyper = pc_prior(u))")
    } else {
      paste("f(dmonth, tau, model = 'iid', constr = TRUE, values = 1:12,",
            "hyper = free_months())")
    },
    horizon = paste("f(dmonth, model = 'iid', constr = FALSE,",
                    "extraconstr = list(A = month_sum, e = 0),",
                    "values = 1:12, group = horizon,",
                    "control.group = list(model = 'iid'),",
                    "hyper = free_months())"))
  storage_term <- switch(storage_by,
    common = paste("f(stor_grp, model = 'rw2', scale.model = TRUE,",
                   "values = groups, constr = FALSE,",
                   "extraconstr = list(A = at_normal, e = 0),",
                   "hyper = pc_prior(u))"),
    tau = paste("f(stor_grp, tau, model = 'rw2', scale.model = TRUE,",
                "values = groups, constr = FALSE,",
                "extraconstr = list(A = at_normal, e = 0),",
                "hyper = pc_prior(u))"),
    horizon = paste("f(stor_grp, model = 'rw2', scale.model = TRUE,",
                    "values = groups, constr = FALSE,",
                    "extraconstr = list(A = at_normal, e = 0),",
                    "group = horizon, control.group = list(model = 'iid'),",
                    "hyper = pc_prior(u))"))
  terms <- c(
    "-1 + k1 + k2 + k3 + k4", season_term, storage_term,
    "f(seas_yr, model = 'iid', hyper = pc_prior(u))",
    overlap$terms
  )
  formula <- as.formula(paste("r ~", paste(terms, collapse = " + ")))

  if (season_by == "horizon") {
    weights <- rbind(kronecker(diag(4), t(winter_minus_summer_months())),
                     c(-t(winter_minus_summer_months()), rep(0, 24),
                       t(winter_minus_summer_months())))
    contrast <- INLA::inla.make.lincombs(dmonth = weights)
    names(contrast) <- c(paste0("winter_minus_summer_k", 1:4),
                         "winter_minus_summer_k4_minus_k1")
  } else {
    contrast <- INLA::inla.make.lincomb(dmonth = winter_minus_summer_months())
    names(contrast) <- "winter_minus_summer"
  }

  INLA::inla(formula, data = INLA::inla.stack.data(stack), family = family,
             lincomb = contrast,
             control.predictor = list(A = INLA::inla.stack.A(stack)),
             control.family = list(hyper = noise_prior),
             control.fixed = list(mean = 0, prec = 0.001),
             control.compute = list(waic = TRUE, dic = TRUE, cpo = TRUE),
             control.inla = list(tolerance = 1e-6),
             num.threads = "1:1")
}


# tau curves are per month held, so multiply by the average tau at each horizon
horizon_effects <- function(fit, analysis, season_by, storage_by, model) {
  tau_bar <- tapply(analysis$tau, analysis$k, mean)
  columns <- c("mean", "sd", "0.025quant", "0.975quant")
  lc <- fit$summary.lincomb.derived
  storage <- fit$summary.random$stor_grp
  n_groups <- length(unique(storage$ID))
  rows <- list()
  add <- function(term, k, s, at = NA) {
    rows[[length(rows) + 1]] <<- data.frame(
      model = model, term = term, horizon = k, storage_at = at,
      mean = 100 * s$mean, sd = 100 * s$sd,
      lower = 100 * s$`0.025quant`, upper = 100 * s$`0.975quant`)
  }
  for (k in 1:4) {
    s <- if (season_by == "horizon") {
      lc[paste0("winter_minus_summer_k", k), columns]
    } else {
      lc["winter_minus_summer", columns] * if (season_by == "tau") tau_bar[[k]] else 1
    }
    add("winter_minus_summer", k, s)
    block <- if (storage_by == "horizon") storage[(k - 1) * n_groups + seq_len(n_groups), ] else storage
    nearest <- sapply(c(-20, 20), function(x) which.min(abs(block$ID - x)))
    scale <- if (storage_by == "tau") tau_bar[[k]] else 1
    add("storage_minus_20", k, block[nearest[1], columns] * scale, block$ID[nearest[1]])
    add("storage_plus_20", k, block[nearest[2], columns] * scale, block$ID[nearest[2]])
  }
  if (season_by == "horizon") {
    add("winter_minus_summer_k4_minus_k1", NA,
        lc["winter_minus_summer_k4_minus_k1", columns])
  }
  effects <- do.call(rbind, rows)
  effects$waic <- fit$waic$waic
  effects$lpml <- sum(log(fit$cpo$cpo))
  effects$log_ml <- fit$mlik[1, 1]
  effects$cpo_failures <- sum(fit$cpo$failure > 0, na.rm = TRUE)
  rownames(effects) <- NULL
  effects
}


write_horizon_tex <- function(effects, path) {
  number <- function(x, digits = 2) {
    sub("^-", "$-$", formatC(x, format = "f", digits = digits, big.mark = ","))
  }
  labels <- c(M3 = "M3: per month held",
              common = "One curve, all horizons",
              season_horizon = "Seasonal curve by horizon",
              storage_horizon = "Storage curve by horizon")
  at <- unique(na.omit(effects$storage_at))
  at <- sub("^-", "$-$", sprintf("%+.1f", sort(at)))
  panels <- list(
    list(term = "winter_minus_summer",
         title = "A. Winter minus summer (\\% of log return)",
         models = c("M3", "common", "season_horizon")),
    list(term = "storage_minus_20",
         title = paste0("B. Storage at ", at[1], " points, relative to ",
                        "normal storage (\\%)"),
         models = c("M3", "common", "storage_horizon")),
    list(term = "storage_plus_20",
         title = paste0("C. Storage at ", at[2], " points (\\%)"),
         models = c("M3", "common", "storage_horizon")))
  lines <- c("\\begin{threeparttable}", "\\begin{tabular}{l*{4}{c}}",
             "\\toprule", " & 1 month & 2 months & 3 months & 4 months\\\\",
             "\\midrule")
  for (p in panels) {
    lines <- c(lines, sprintf("\\multicolumn{5}{l}{\\textit{%s}}\\\\", p$title))
    for (m in p$models) {
      r <- effects[effects$model == m & effects$term == p$term, ]
      r <- r[order(r$horizon), ]
      lines <- c(lines,
        paste0(labels[[m]], " & ", paste(number(r$mean), collapse = " & "),
               "\\\\"),
        paste0(" & ", paste0("[", number(r$lower), ", ", number(r$upper), "]",
                             collapse = " & "), "\\\\"))
    }
    lines <- c(lines, "\\addlinespace")
  }
  lines <- c(lines[-length(lines)], "\\midrule",
             " & WAIC & LPML & Log marginal & CPO\\\\",
             " & & & likelihood & failures\\\\", "\\midrule",
             "\\multicolumn{5}{l}{\\textit{D. Fit}}\\\\")
  for (m in names(labels)) {
    r <- effects[effects$model == m, ][1, ]
    lines <- c(lines, paste0(labels[[m]], " & ", number(r$waic, 1), " & ",
                             number(r$lpml, 1), " & ", number(r$log_ml, 1),
                             " & ", r$cpo_failures, "\\\\"))
  }
  note <- paste0(
    "\\textit{Notes:} Posterior means and 95\\% credible intervals at each ",
    "horizon, in percent of log return. M3's seasonal and storage curves ",
    "are per month held: multiplied by each return's time to expiry, ",
    "here the horizon's average (Section~\\ref{sec:data}). One curve for ",
    "all horizons makes both curves the same at every horizon; ",
    "one seasonal (storage) curve per horizon estimates that curve ",
    "separately for each horizon, the four with one shared precision, and ",
    "keeps M3's other curve. Winter minus summer is the average ",
    "November--March month effect minus the average April--October one; ",
    "the storage effects are relative to normal storage, at the storage ",
    "groups nearest $\\pm 20$ points. Panel D: WAIC (lower is better), LPML ",
    "(the sum of the log conditional predictive ordinates) and the log ",
    "marginal likelihood (both higher is better), and the number of failed ",
    "predictive ordinates, as in Table~\\ref{tab:m3}.")
  lines <- c(lines, "\\bottomrule", "\\end{tabular}",
             "\\begin{tablenotes}[flushleft]", "\\footnotesize",
             paste("\\item", note), "\\end{tablenotes}",
             "\\end{threeparttable}")
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  writeLines(lines, path)
  path
}
