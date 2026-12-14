# M3 against a version with one market variance for the whole year


# how much of tau falls in the heating season
return_exposure <- function(analysis, segment_A, segment_spans) {
  heating <- market_heating(segment_spans, ncol(segment_A$market))
  squared <- segment_A$market^2
  data.frame(dmonth = analysis$dmonth, k = analysis$k,
             tau = as.vector(Matrix::rowSums(squared)),
             tau_heating = as.vector(squared %*% as.numeric(heating)))
}


# key effects, in percent
compare_market_effects <- function(single, m3) {
  a <- key_effects(single, "market seasons", "single")
  b <- key_effects(m3, "market seasons", "M3")
  data.frame(term = a$term, storage_at = a$storage_at,
             single = a$mean, single_lower = a$lower, single_upper = a$upper,
             m3 = b$mean, m3_lower = b$lower, m3_upper = b$upper,
             shift_sd = (b$mean - a$mean) / a$sd,
             width_ratio = (b$upper - b$lower) / (a$upper - a$lower))
}


# sds (%), log marginal likelihood and CPO failures
compare_market_fit <- function(single, m3) {
  sds <- merge(hyperparameter_sds(single), hyperparameter_sds(m3),
               by = "component", all = TRUE, suffixes = c("_single", "_m3"),
               sort = FALSE)
  sds <- sds[, c("component", "median_single", "lower_single",
                 "upper_single", "median_m3", "lower_m3", "upper_m3")]
  failures <- function(fit) sum(fit$cpo$failure > 0, na.rm = TRUE)
  extra <- data.frame(
    component = c("log_marginal_likelihood", "cpo_failures"),
    median_single = c(single$mlik[1, 1], failures(single)),
    lower_single = NA, upper_single = NA,
    median_m3 = c(m3$mlik[1, 1], failures(m3)),
    lower_m3 = NA, upper_m3 = NA)
  rbind(sds, extra)
}
