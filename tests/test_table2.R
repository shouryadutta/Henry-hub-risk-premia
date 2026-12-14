# Table 2 on a small panel: units, winter minus summer, and the Wald tests
# against R's default factor coding
# run from the project root: source("tests/test_table2.R")

source("R/09_m0.R")
source("R/10_table2.R")

check <- function(description, passed) {
  if (!isTRUE(passed)) stop("FAILED: ", description, call. = FALSE)
  cat("ok:", description, "\n")
}


# same panel as in test_standard_errors.R

set.seed(1)
panel <- expand.grid(k = 1:4, deliv_id = 1:60)
panel$samp_id <- panel$deliv_id - panel$k + 4
panel$dmonth <- (panel$deliv_id - 1) %% 12 + 1
panel$tau <- panel$k - 0.6
panel$stor_dev <- rnorm(60, sd = 15)[panel$samp_id %% 60 + 1]
panel$r <- rnorm(60, sd = 0.1)[panel$deliv_id] +
  rnorm(70, sd = 0.1)[panel$samp_id] + rnorm(nrow(panel), sd = 0.1)

m0 <- fit_m0(panel)
covariances <- m0_covariances(m0, panel)
table2 <- make_table2(m0, covariances)
tests <- m0_joint_tests(m0, covariances)


# rows and units

check("Rows: 4 horizons, 12 months, storage, the contrast",
      identical(table2$term, c(paste0("k", 1:4), paste0("dmonth", month.abb),
                               "stor_dev_per_10_points",
                               "winter_minus_summer")))
check("Horizon effects in percent",
      isTRUE(all.equal(table2$estimate[1:4], 100 * unname(coef(m0)[1:4]))))
check("Storage effect per 10 points, in percent",
      isTRUE(all.equal(table2$estimate[17],
                       1000 * unname(coef(m0)["stor_dev"]))))


# winter minus summer

month <- setNames(table2$estimate[5:16], month.abb)
winter <- c("Nov", "Dec", "Jan", "Feb", "Mar")
check("Winter minus summer is the mean winter minus the mean summer month effect",
      isTRUE(all.equal(table2$estimate[18],
                       mean(month[winter]) - mean(month[!month.abb %in% winter]))))


# Wald tests with the default coding (base is January and horizon 1)

for (m in 2:12) panel[[paste0("tau_month", m)]] <- panel$tau * (panel$dmonth == m)
default <- lm(reformulate(c("factor(k)", paste0("tau_month", 2:12),
                            "I(stor_dev * tau)"), "r"), data = panel)
default_covariances <- list(
  naive = vcov(default),
  driscoll_kraay = sandwich::vcovPL(default, order.by = panel$samp_id, lag = 4),
  clustered = sandwich::vcovCL(default,
                               cluster = panel[c("deliv_id", "samp_id")])
)
wald <- function(terms, V) {
  b <- coef(default)[terms]
  drop(b %*% solve(V[terms, terms], b))
}
month_terms <- paste0("tau_month", 2:12)        # all months equal January
horizon_terms <- paste0("factor(k)", 2:4)
# k1-k4 are for an average month, so horizon j minus horizon 1 is factor(k)j
# plus (j - 1) times the average month coefficient
L <- matrix(0, 3, length(coef(default)),
            dimnames = list(NULL, names(coef(default))))
for (j in 2:4) {
  L[j - 1, horizon_terms[j - 1]] <- 1
  L[j - 1, month_terms] <- (j - 1) / 12
}

for (method in names(covariances)) {
  statistic <- tests[[paste0("chisq_", method)]]
  check(paste("Month test matches the default coding:", method),
        isTRUE(all.equal(statistic[tests$test == "months_zero"],
                         wald(month_terms, default_covariances[[method]]))))
  horizons <- statistic[tests$test == "horizons_equal"]
  LVL <- L %*% default_covariances[[method]] %*% t(L)
  if (is.na(horizons)) {
    check(paste("Horizon test missing only where the matrix is not positive",
                "definite:", method),
          min(eigen(LVL, symmetric = TRUE, only.values = TRUE)$values) <= 0)
  } else {
    x <- L %*% coef(default)
    check(paste("Horizon test matches the default coding:", method),
          isTRUE(all.equal(horizons, drop(t(x) %*% solve(LVL, x)))))
  }
}

bad <- m0_joint_tests(m0, list(bad = -vcov(m0)))
check("A covariance matrix that is not positive definite gives NA",
      all(is.na(bad$chisq_bad)) && all(is.na(bad$p_bad)))

cat("All Table 2 tests passed\n")
