# calendar segments: overlapping returns share the shocks of the segments they
# have in common


# heating season, the market is more volatile then
heating_months <- c(11, 12, 1, 2, 3)


# cut the calendar at every price date and expiry
build_segments <- function(analysis, trading_days) {
  cuts <- sort(unique(c(analysis$price_date, analysis$expiry)))
  segments <- data.frame(segment = seq_len(length(cuts) - 1),
                         start = cuts[-length(cuts)],
                         end = cuts[-1])
  segments$tdays <- sapply(seq_len(nrow(segments)), function(j) {
    sum(trading_days > segments$start[j] & trading_days <= segments$end[j])
  })
  segments$length <- segments$tdays / 21
  stopifnot("a segment has no trading days" = all(segments$tdays > 0))
  segments
}


# segments covered by each return. loading is sqrt(months), so the squares add
# up to tau
segment_loadings <- function(analysis, segments) {
  first <- match(analysis$price_date, segments$start)
  last <- match(analysis$expiry, segments$end)
  stopifnot("a price date or expiry is not a cut" =
              !anyNA(first) && !anyNA(last) && all(first <= last))

  loadings <- data.frame(row = rep(seq_len(nrow(analysis)), last - first + 1))
  loadings$segment <- unlist(mapply(seq, first, last, SIMPLIFY = FALSE))
  contract <- paste(analysis$deliv_id[loadings$row], loadings$segment)
  loadings$contract_segment <- match(contract, unique(contract))
  loadings$loading <- sqrt(segments$length[loadings$segment])
  # by the segment's midpoint
  midpoint <- segments$start + (segments$end - segments$start) / 2
  heating <- as.integer(format(midpoint, "%m")) %in% heating_months
  loadings$heating <- heating[loadings$segment]

  spanned <- as.vector(tapply(segments$tdays[loadings$segment], loadings$row,
                              sum))
  stopifnot("a return's segments do not add up to its tdays" =
              all(spanned == analysis$tdays))
  loadings
}


# same, per segment
market_heating <- function(loadings, segments) {
  heating <- logical(segments)
  heating[loadings$segment] <- loadings$heating
  heating
}


# returns in rows, segments (or contract x segment) in columns
segment_matrices <- function(loadings, returns, segments) {
  list(
    market = Matrix::sparseMatrix(
      i = loadings$row, j = loadings$segment, x = loadings$loading,
      dims = c(returns, segments)
    ),
    contract = Matrix::sparseMatrix(
      i = loadings$row, j = loadings$contract_segment, x = loadings$loading,
      dims = c(returns, max(loadings$contract_segment))
    )
  )
}


# step between M2 and M3, not in the paper
fit_m3_intermediate <- function(analysis, segment_A) {
  stor_grp <- storage_groups(analysis$stor_dev)
  groups <- sort(unique(stor_grp))
  at_normal <- matrix(normal_storage_weights(groups), nrow = 1)

  # times tau, both curves are per month held
  covariates <- data.frame(k1 = as.numeric(analysis$k == 1),
                           k2 = as.numeric(analysis$k == 2),
                           k3 = as.numeric(analysis$k == 3),
                           k4 = as.numeric(analysis$k == 4),
                           dmonth = analysis$dmonth, stor_grp = stor_grp,
                           tau = analysis$tau)
  stack <- INLA::inla.stack(
    data = list(r = analysis$r),
    A = list(segment_A$market, segment_A$contract, 1),
    effects = list(market = seq_len(ncol(segment_A$market)),
                   contract = seq_len(ncol(segment_A$contract)),
                   covariates)
  )

  INLA::inla(r ~ -1 + k1 + k2 + k3 + k4 +
               f(dmonth, tau, model = "iid", constr = TRUE, values = 1:12,
                 hyper = free_months()) +
               f(stor_grp, tau, model = "rw2", scale.model = TRUE, values = groups,
                 constr = FALSE, extraconstr = list(A = at_normal, e = 0),
                 hyper = pc_prior()) +
               f(market, model = "iid", hyper = pc_prior()) +
               f(contract, model = "iid", hyper = pc_prior()),
             data = INLA::inla.stack.data(stack), family = "gaussian",
             control.predictor = list(A = INLA::inla.stack.A(stack)),
             control.family = list(hyper = pc_prior()),
             control.fixed = list(mean = 0, prec = 0.001),
             control.compute = list(waic = TRUE, dic = TRUE, cpo = TRUE),
             num.threads = "1:1")
}
