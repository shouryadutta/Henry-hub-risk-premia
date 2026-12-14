# M3, the main model


# market shocks, with their own variance in the heating season
market_effects <- function(segment_A, segment_spans, seasons = TRUE) {
  if (!seasons) {
    return(list(A = list(segment_A$market),
                effects = list(market = seq_len(ncol(segment_A$market)))))
  }
  heating <- market_heating(segment_spans, ncol(segment_A$market))
  list(A = list(segment_A$market[, heating], segment_A$market[, !heating]),
       effects = list(market_w = seq_len(sum(heating)),
                      market_s = seq_len(sum(!heating))))
}


# shock shared by all winter contracts. without it M3 treats their joint moves
# as independent, and the log marginal likelihood drops by about 100
strip_effects <- function(analysis, segment_A, segment_spans) {
  winter_rows <- as.numeric(analysis$season == "W")
  strip <- Matrix::Diagonal(x = winter_rows) %*% segment_A$market
  heating <- market_heating(segment_spans, ncol(segment_A$market))
  list(A = list(strip[, heating], strip[, !heating]),
       effects = list(strip_w = seq_len(sum(heating)),
                      strip_s = seq_len(sum(!heating))))
}


# market, strip and contract shocks, also used by M3b and for Table A2
overlap_structure <- function(analysis, segment_A, segment_spans,
                              market = market_effects(segment_A, segment_spans),
                              strip = TRUE) {
  winter <- contract_seasons(segment_spans, analysis) == "W"
  parts <- list(market)
  if (strip) {
    parts <- c(parts, list(strip_effects(analysis, segment_A, segment_spans)))
  }
  parts <- c(parts, list(list(
    A = list(segment_A$contract[, winter], segment_A$contract[, !winter]),
    effects = list(contract_w = seq_len(sum(winter)),
                   contract_s = seq_len(sum(!winter))))))
  effects <- do.call(c, lapply(parts, `[[`, "effects"))
  list(A = do.call(c, lapply(parts, `[[`, "A")), effects = effects,
       terms = paste0("f(", names(effects),
                      ", model = 'iid', hyper = pc_prior(u))"))
}


# W or S, by contract segment
contract_seasons <- function(segment_spans, analysis) {
  season <- analysis$season[segment_spans$row]
  season[match(seq_len(max(segment_spans$contract_segment)),
               segment_spans$contract_segment)]
}


# Nov-Mar average minus Apr-Oct average
winter_minus_summer_months <- function() {
  ifelse(1:12 %in% c(11, 12, 1, 2, 3), 1 / 5, -1 / 7)
}


# diffuse prior, no smoothing. a cyclic rw2 shrinks winter minus summer by
# about three quarters in simulations (check 7)
free_months <- function(sd = 100) {
  list(prec = list(initial = log(1 / sd^2), fixed = TRUE))
}


# for a single winter-minus-summer rate instead of twelve month effects
one_rate_weights <- function() ifelse(1:12 %in% c(11, 12, 1, 2, 3), 7 / 12, -5 / 12)


# season and storage are per month held (weight tau). The switches are for
# Table 3 and the checks:
#   season, storage, season_year  drop a term
#   strip = FALSE                 no winter-strip shocks
#   market_seasons = FALSE        single market variance
#   one_rate = TRUE               one winter-minus-summer rate
#   predict = TRUE                keep predictive marginals, for exact_loo()
# tolerance is 1e-6, with the default INLA can stop at one of two nearby points
fit_m3 <- function(analysis, segment_A, segment_spans,
                   season = TRUE, storage = TRUE, season_year = TRUE,
                   u = 0.5, market_seasons = TRUE, strip = TRUE,
                   month_sd = 100, one_rate = FALSE, predict = FALSE) {
  stor_grp <- storage_groups(analysis$stor_dev)
  groups <- sort(unique(stor_grp))
  at_normal <- matrix(normal_storage_weights(groups), nrow = 1)
  overlap <- overlap_structure(
    analysis, segment_A, segment_spans,
    market_effects(segment_A, segment_spans, market_seasons), strip = strip)

  covariates <- data.frame(k1 = as.numeric(analysis$k == 1),
                           k2 = as.numeric(analysis$k == 2),
                           k3 = as.numeric(analysis$k == 3),
                           k4 = as.numeric(analysis$k == 4),
                           dmonth = analysis$dmonth, stor_grp = stor_grp,
                           seas_yr = analysis$seas_yr, tau = analysis$tau)
  if (one_rate) {
    covariates$ws_tau <- analysis$tau * one_rate_weights()[analysis$dmonth]
  }
  stack <- INLA::inla.stack(
    data = list(r = analysis$r),
    A = c(overlap$A, list(1)),
    effects = c(overlap$effects, list(covariates))
  )

  terms <- c(
    "-1 + k1 + k2 + k3 + k4",
    if (season && one_rate) "ws_tau",
    if (season && !one_rate) paste("f(dmonth, tau, model = 'iid', constr = TRUE,",
                                   "values = 1:12, hyper = free_months(month_sd))"),
    if (storage) paste("f(stor_grp, tau, model = 'rw2', scale.model = TRUE,",
                       "values = groups, constr = FALSE,",
                       "extraconstr = list(A = at_normal, e = 0),",
                       "hyper = pc_prior(u))"),
    if (season_year) "f(seas_yr, model = 'iid', hyper = pc_prior(u))",
    overlap$terms
  )
  formula <- as.formula(paste("r ~", paste(terms, collapse = " + ")))
  fixed_prec <- if (season && one_rate) {
    list(ws_tau = 1 / month_sd^2, default = 0.001)
  } else {
    0.001
  }

  contrast <- NULL
  if (season) {
    contrast <- if (one_rate) {
      INLA::inla.make.lincomb(ws_tau = 1)
    } else {
      INLA::inla.make.lincomb(dmonth = winter_minus_summer_months())
    }
    names(contrast) <- "winter_minus_summer"
  }

  INLA::inla(formula, data = INLA::inla.stack.data(stack), family = "gaussian",
             lincomb = contrast,
             control.predictor = list(A = INLA::inla.stack.A(stack),
                                      compute = predict),
             control.family = list(hyper = pc_prior(u)),
             control.fixed = list(mean = 0, prec = fixed_prec),
             control.compute = list(waic = TRUE, dic = TRUE, cpo = TRUE,
                                    return.marginals.predictor = predict),
             control.inla = list(tolerance = 1e-6),
             num.threads = "1:1")
}


# in percent, per sqrt(month) for the segment shocks
hyperparameter_sds <- function(fit) {
  precisions <- grep("^Precision for ", names(fit$marginals.hyperpar),
                     value = TRUE)
  rows <- lapply(precisions, function(precision) {
    s <- sd_posterior(fit, precision)
    data.frame(mean = s$mean, sd = s$sd, lower = s$quant0.025,
               median = s$quant0.5, upper = s$quant0.975)
  })
  table <- 100 * do.call(rbind, rows)
  component <- sub("^Precision for ", "", precisions)
  component[component == "the Gaussian observations"] <- "noise"
  cbind(component = component, table)
}
