# checks that prices are matched to the right contract


# roll days ----

# a contract shouldn't jump when it becomes contract 1. excess is its log move
# minus the median move of contracts 2-4 that day
check_roll_continuity <- function(futures_by_delivery, limit = 0.05) {
  prices <- dplyr::arrange(futures_by_delivery, delivery, date)

  # log move since the contract's previous day
  prices <- dplyr::mutate(
    prices,
    move = log(price / dplyr::lag(price)),
    roll = k == 1 & dplyr::lag(k) == 2,
    .by = delivery
  )
  # rest of the curve
  prices <- dplyr::mutate(
    prices,
    curve_move = median(move[k > 1], na.rm = TRUE),
    .by = date
  )

  rolls <- prices[which(prices$roll),
                  c("date", "delivery", "price", "move", "curve_move")]
  rolls$excess <- rolls$move - rolls$curve_move
  rolls$issue <- "ok"
  rolls$issue[which(abs(rolls$excess) > limit)] <- "jump"
  rolls$issue[is.na(rolls$excess)] <- "blank price"
  rolls
}


plot_roll_continuity <- function(rolls, path, limit = 0.05) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  png(path, width = 1600, height = 700, res = 150)
  plot(rolls$date, 100 * rolls$excess, pch = 16, cex = 0.6,
       col = ifelse(rolls$issue == "jump", "red", "grey20"),
       xlab = "Roll day", ylab = "New Contract 1 minus curve (%)",
       main = "Move of the new Contract 1 on roll days, relative to the curve")
  abline(h = 0, col = "grey80")
  abline(h = c(-100, 100) * limit, lty = 2, col = "grey50")
  dev.off()
  path
}


# random rolls to check by eye. grey is EIA's contract 1, red is the new
# contract
plot_roll_sample <- function(futures_by_delivery, rolls, path, n = 20,
                             seed = 2026) {
  set.seed(seed)
  picked <- rolls[sort(sample(nrow(rolls), n)), ]
  all_days <- sort(unique(futures_by_delivery$date))

  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  png(path, width = 2000, height = 1400, res = 150)
  par(mfrow = c(4, 5), mar = c(2, 2, 2, 0.5))

  for (i in seq_len(n)) {
    roll <- match(picked$date[i], all_days)
    window <- all_days[(roll - 5):min(roll + 4, length(all_days))]
    in_window <- futures_by_delivery$date %in% window
    contract_1 <- futures_by_delivery[in_window & futures_by_delivery$k == 1, ]
    is_new_c1 <- futures_by_delivery$delivery == picked$delivery[i]
    new_c1 <- futures_by_delivery[in_window & is_new_c1, ]

    plot(contract_1$date, contract_1$price, type = "o", pch = 16, cex = 0.5,
         col = "grey60",
         ylim = range(contract_1$price, new_c1$price, na.rm = TRUE),
         main = format(picked$delivery[i], "%b %Y"), xlab = "", ylab = "")
    lines(new_c1$date, new_c1$price, type = "o", pch = 16, cex = 0.5,
          col = "red")
    abline(v = picked$date[i], lty = 2)
  }

  dev.off()
  path
}


# final settlements ----

# compare with the prices in EIA's Natural Gas Weekly Update. EIA's daily file
# is rounded to cents in 2008-10, so allow a bit more there
check_final_settlements <- function(expiries, weekly_finals) {
  checks <- weekly_finals
  checks$delivery <- as.Date(checks$delivery)
  row <- match(checks$delivery, expiries$delivery)
  checks$expiry <- expiries$expiry[row]
  checks$final <- expiries$final[row]
  checks$final_source <- expiries$final_source[row]
  checks$status <- NA

  for (i in seq_len(nrow(checks))) {
    listed <- checks$weekly_update_values[i]
    final <- checks$final[i]

    if (is.na(listed) || listed == "") {
      checks$status[i] <- "no value stated"
    } else if (is.na(final)) {
      checks$status[i] <- "final not observed"
    } else {
      prices <- as.numeric(strsplit(listed, "|", fixed = TRUE)[[1]])
      in_cents <- abs(prices * 100 - round(prices * 100)) < 1e-6 |
        abs(final * 100 - round(final * 100)) < 1e-6
      tolerance <- ifelse(in_cents, 0.006, 0.0005)
      checks$status[i] <- ifelse(any(abs(prices - final) < tolerance),
                                 "match", "differs")
    }
  }

  checks[c("delivery", "expiry", "final", "final_source",
           "weekly_update_values", "status", "review", "url")]
}
