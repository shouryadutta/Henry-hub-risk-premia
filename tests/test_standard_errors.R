# Driscoll-Kraay and clustered standard errors against a direct computation
# run from the project root: source("tests/test_standard_errors.R")

source("R/09_m0.R")

check <- function(description, passed) {
  if (!isTRUE(passed)) stop("FAILED: ", description, call. = FALSE)
  cat("ok:", description, "\n")
}


# small panel shaped like the real one

set.seed(1)
panel <- expand.grid(k = 1:4, deliv_id = 1:60)
panel$samp_id <- panel$deliv_id - panel$k + 4  # sampled k months earlier
panel$dmonth <- (panel$deliv_id - 1) %% 12 + 1
panel$tau <- panel$k - 0.6  # months to expiry
panel$stor_dev <- rnorm(60, sd = 15)[panel$samp_id %% 60 + 1]
# shocks shared by delivery month and by sampling date
panel$r <- rnorm(60, sd = 0.1)[panel$deliv_id] +
  rnorm(70, sd = 0.1)[panel$samp_id] + rnorm(nrow(panel), sd = 0.1)

m0 <- fit_m0(panel)
covariances <- m0_covariances(m0, panel)

X <- model.matrix(m0)
e <- residuals(m0)
n <- nrow(X)
p <- ncol(X)
bread <- solve(crossprod(X))


# Driscoll-Kraay

# sum x * e within each date, then Bartlett weights for 4 lags
by_date <- rowsum(X * e, panel$samp_id)
by_date <- by_date[order(as.integer(rownames(by_date))), ]
dates <- nrow(by_date)
meat <- crossprod(by_date)
for (j in 1:4) {
  lagged <- crossprod(by_date[1:(dates - j), ], by_date[(1 + j):dates, ])
  meat <- meat + (1 - j / 5) * (lagged + t(lagged))
}
by_hand <- bread %*% (n / (n - p) * meat) %*% bread

check("Driscoll-Kraay: vcovPL with order.by = sampling date, lag 4",
      isTRUE(all.equal(covariances$driscoll_kraay, by_hand,
                       check.attributes = FALSE)))


# two-way clustered

# delivery months + sampling dates - intersection (each row is its own here)
cluster_meat <- function(groups) {
  sums <- rowsum(X * e, groups)
  nrow(sums) / (nrow(sums) - 1) * crossprod(sums)
}
meat <- cluster_meat(panel$deliv_id) + cluster_meat(panel$samp_id) -
  cluster_meat(seq_len(n))
by_hand <- (n - 1) / (n - p) * bread %*% meat %*% bread

check("Two-way clustered: vcovCL by delivery month and sampling date",
      isTRUE(all.equal(covariances$clustered, by_hand,
                       check.attributes = FALSE)))


# table of standard errors

table <- m0_standard_errors(m0, covariances)
month_rows <- grepl("^dmonth", table$term)
check("Twelve month effects that sum to zero",
      sum(month_rows) == 12 && abs(sum(table$estimate[month_rows])) < 1e-12)
check("Naive standard errors equal summary(lm)",
      isTRUE(all.equal(table$se_naive[table$term %in% names(coef(m0))],
                       unname(summary(m0)$coefficients[, "Std. Error"]))))

cat("All standard-error tests passed\n")
