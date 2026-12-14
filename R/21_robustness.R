# robustness checks 1-4


# rebuilds the segments for the returns that are left
fit_m3_returns <- function(returns, trading_days) {
  segments <- build_segments(returns, trading_days)
  spans <- segment_loadings(returns, segments)
  fit_m3(returns, segment_matrices(spans, nrow(returns), nrow(segments)),
         spans)
}


# check 1, drops 13 delivery months
without_2021_2022 <- function(analysis) {
  drop <- analysis$delivery == as.Date("2021-02-01") |
    format(analysis$delivery, "%Y") == "2022"
  analysis[!drop, ]
}


# for M4, drops 29 delivery months
without_extreme_months <- function(analysis, limit = 0.5) {
  extreme <- unique(analysis$delivery[abs(analysis$r) > limit])
  analysis[!analysis$delivery %in% extreme, ]
}


# check 2, monthly storage at lag 3 or 4
with_storage <- function(analysis, variable) {
  analysis$stor_dev <- analysis[[variable]]
  analysis
}


# also check 2. EIA's first weekly report came out on 9 May 2002, before that
# a buyer didn't have these storage figures
since_weekly_report <- function(analysis) {
  analysis[analysis$samp_date >= as.Date("2002-05-09"), ]
}


# quoted in the text, not in Table A1
compare_since_2002 <- function(m3, m3_since_2002, analysis) {
  dates <- function(returns) length(unique(returns$samp_date))
  rbind(cbind(key_effects(m3, "main", "M3"), sampling_dates = dates(analysis)),
        cbind(key_effects(m3_since_2002, "storage",
                          "M3 on sampling dates since May 2002"),
              sampling_dates = dates(since_weekly_report(analysis))))
}


# check 3
with_arithmetic_returns <- function(analysis) {
  analysis$r <- exp(analysis$r) - 1
  analysis
}


# the effects in Figure 4, in percent
key_effects <- function(fit, check, model) {
  fixed <- fit$summary.fixed[grepl("^kf?[1-4]$", rownames(fit$summary.fixed)), ]
  stopifnot("expected four horizon effects" = nrow(fixed) == 4)
  contrast <- fit$summary.lincomb.derived["winter_minus_summer", ]
  storage <- fit$summary.random$stor_grp
  nearest <- sapply(c(-20, 20), function(x) which.min(abs(storage$ID - x)))
  columns <- c("mean", "sd", "0.025quant", "0.975quant")
  s <- rbind(fixed[, columns], contrast[, columns], storage[nearest, columns])
  data.frame(
    check = check, model = model, returns = length(fit$cpo$cpo),
    term = c(paste0("k", 1:4), "winter_minus_summer", "storage_minus_20",
             "storage_plus_20"),
    storage_at = c(rep(NA, 5), storage$ID[nearest]),
    mean = 100 * s$mean, sd = 100 * s$sd,
    lower = 100 * s$`0.025quant`, upper = 100 * s$`0.975quant`
  )
}


# check 4, priors ----

rho_summary <- function(m3b) {
  rho <- m3b$marginals.hyperpar[["GroupRho for dmonth"]]
  s <- m3b$summary.hyperpar["GroupRho for dmonth", ]
  data.frame(term = c("rho", "p_rho_above_0.7", "p_rho_above_0.9"),
             estimate = c(s$`0.5quant`, 1 - INLA::inla.pmarginal(0.7, rho),
                          1 - INLA::inla.pmarginal(0.9, rho)),
             lower = c(s$`0.025quant`, NA, NA),
             upper = c(s$`0.975quant`, NA, NA))
}


# flatter prior, P(rho > 0.7) = 0.4. keeps only the summaries, the fit is over
# 100 MB
check_m3b_flat_rho <- function(analysis, segment_A, segment_spans) {
  fit <- fit_m3b(analysis, segment_A, segment_spans,
                 rho_prior = pc_rho(0.7, 0.4))
  list(rho = rho_summary(fit),
       contrasts = era_contrasts(sample_m3b_seasonal(fit), analysis))
}


# main prior and flatter one side by side
compare_rho_priors <- function(m3b, m3b_era_contrasts, flat) {
  as_rows <- function(rho, contrasts) {
    rbind(rho, data.frame(term = contrasts$contrast,
                          estimate = contrasts$mean,
                          lower = contrasts$lower, upper = contrasts$upper))
  }
  main <- as_rows(rho_summary(m3b), m3b_era_contrasts)
  alt <- as_rows(flat$rho, flat$contrasts)
  data.frame(term = main$term,
             main = main$estimate, main_lower = main$lower,
             main_upper = main$upper,
             flat = alt$estimate, flat_lower = alt$lower,
             flat_upper = alt$upper)
}
