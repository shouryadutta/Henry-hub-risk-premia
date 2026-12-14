# M0, the OLS baseline:
#   r ~ factor(k) + tau * (factor(delivery month) + storage deviation)


# coded like the INLA models: k1-k4 are for an average delivery month at normal
# storage, the month effects sum to zero (December is minus the others), and
# months and storage are per month held, hence tau
fit_m0 <- function(analysis) {
  months <- contr.sum(12)[analysis$dmonth, , drop = FALSE] * analysis$tau
  colnames(months) <- paste0("dmonth", month.abb[1:11])

  d <- data.frame(
    r = analysis$r,
    k = factor(analysis$k, levels = 1:4),
    months,
    stor_dev = analysis$stor_dev * analysis$tau
  )
  m0 <- lm(stats::reformulate(c("0", "k", colnames(months), "stor_dev"), "r"),
           data = d)

  stopifnot(
    "a row was dropped from M0 (missing value)" = nobs(m0) == nrow(analysis),
    "a coefficient of M0 cannot be estimated" = !anyNA(coef(m0))
  )
  m0
}


# standard errors ----

# naive, Driscoll-Kraay with 4 lags, and clustered by delivery month and
# sampling date. vcovPL needs order.by, otherwise it makes up a time order from
# the rows
m0_covariances <- function(m0, analysis) {
  stopifnot("M0 and analysis have different rows" =
              nobs(m0) == nrow(analysis))
  list(
    naive = vcov(m0),
    driscoll_kraay = sandwich::vcovPL(m0, order.by = analysis$samp_id,
                                      lag = 4),
    clustered = sandwich::vcovCL(m0,
                                 cluster = analysis[c("deliv_id", "samp_id")])
  )
}


# adds a row for December
m0_standard_errors <- function(m0, covariances) {
  b <- coef(m0)

  # each row of weights gives one reported number
  weights <- diag(length(b))
  rownames(weights) <- names(b)
  december <- ifelse(grepl("^dmonth", names(b)), -1, 0)
  after_nov <- which(names(b) == "dmonthNov")
  weights <- rbind(weights[1:after_nov, ],
                   dmonthDec = december,
                   weights[(after_nov + 1):length(b), , drop = FALSE])

  table <- data.frame(term = rownames(weights),
                      estimate = drop(weights %*% b))
  for (method in names(covariances)) {
    variance <- diag(weights %*% covariances[[method]] %*% t(weights))
    table[[paste0("se_", method)]] <- sqrt(variance)
  }
  for (method in names(covariances)) {
    table[[paste0("t_", method)]] <- table$estimate /
      table[[paste0("se_", method)]]
  }
  rownames(table) <- NULL
  table
}


# a two-way clustered matrix isn't always positive semi-definite
check_covariances <- function(covariances) {
  rows <- list()
  for (method in names(covariances)) {
    values <- eigen(covariances[[method]], symmetric = TRUE,
                    only.values = TRUE)$values
    rows[[method]] <- data.frame(
      method = method,
      smallest_eigenvalue = min(values),
      largest_eigenvalue = max(values),
      negative_eigenvalues = sum(values < -1e-10 * max(values))
    )
  }
  result <- do.call(rbind, rows)
  rownames(result) <- NULL
  result
}
