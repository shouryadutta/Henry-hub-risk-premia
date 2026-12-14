# M3b: M3 with a seasonal profile for each gas year, AR(1) across years. No
# season-year effect because the yearly profiles cover it.


# P(rho > u) = alpha, with rho = 1 (same profile every year) as the base model.
# alpha has to be above sqrt((1 - u) / 2)
pc_rho <- function(u = 0.7, alpha = 0.7) {
  list(rho = list(prior = "pc.cor1", param = c(u, alpha)))
}


# config = TRUE is for the posterior samples in Figure 5
fit_m3b <- function(analysis, segment_A, segment_spans, rho_prior = pc_rho()) {
  u <- 0.5
  stor_grp <- storage_groups(analysis$stor_dev)
  groups <- sort(unique(stor_grp))
  at_normal <- matrix(normal_storage_weights(groups), nrow = 1)
  # same shocks as M3
  overlap <- overlap_structure(analysis, segment_A, segment_spans)

  covariates <- data.frame(k1 = as.numeric(analysis$k == 1),
                           k2 = as.numeric(analysis$k == 2),
                           k3 = as.numeric(analysis$k == 3),
                           k4 = as.numeric(analysis$k == 4),
                           dmonth = analysis$dmonth, gy_idx = analysis$gy_idx,
                           stor_grp = stor_grp, tau = analysis$tau)
  stack <- INLA::inla.stack(
    data = list(r = analysis$r),
    A = c(overlap$A, list(1)),
    effects = c(overlap$effects, list(covariates))
  )

  # per month held, as in M3
  terms <- c(
    "-1 + k1 + k2 + k3 + k4",
    paste("f(dmonth, tau, model = 'rw2', cyclic = TRUE, scale.model = TRUE,",
          "constr = TRUE, values = 1:12, hyper = pc_prior(u), group = gy_idx,",
          "control.group = list(model = 'ar1', hyper = rho_prior))"),
    paste("f(stor_grp, tau, model = 'rw2', scale.model = TRUE, values = groups,",
          "constr = FALSE, extraconstr = list(A = at_normal, e = 0),",
          "hyper = pc_prior(u))"),
    overlap$terms
  )
  formula <- as.formula(paste("r ~", paste(terms, collapse = " + ")))
  INLA::inla(formula,
             data = INLA::inla.stack.data(stack), family = "gaussian",
             control.predictor = list(A = INLA::inla.stack.A(stack)),
             control.family = list(hyper = pc_prior()),
             control.fixed = list(mean = 0, prec = 0.001),
             control.compute = list(waic = TRUE, dic = TRUE, cpo = TRUE,
                                    config = TRUE),
             control.inla = list(tolerance = 1e-6),
             num.threads = "1:1")
}


# sds in percent, rho not. also checks that every year sums to zero
m3b_hyperparameters <- function(m3b) {
  season <- m3b$summary.random$dmonth
  years <- nrow(season) / 12
  sums <- tapply(100 * season$mean, rep(seq_len(years), each = 12), sum)
  stopifnot("M3b's seasonal values do not sum to zero within a gas year" =
              all(abs(sums) < 0.01))

  rho <- m3b$summary.hyperpar["GroupRho for dmonth", ]
  rbind(hyperparameter_sds(m3b),
        data.frame(component = "rho", mean = rho$mean, sd = rho$sd,
                   lower = rho$`0.025quant`, median = rho$`0.5quant`,
                   upper = rho$`0.975quant`))
}
