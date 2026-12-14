# Pipeline: raw EIA files to every table and figure in output/
#   targets::tar_make()     run everything
#   targets::tar_read(m3)   look at one result

library(targets)
tar_option_set(packages = c("readxl", "dplyr", "tidyr"))
tar_source()  # everything in R/

# raw files ----
# md5s of the files used in the paper. EIA keeps updating them, so a fresh
# storage download won't match
raw_files <- list(
  # futures: run tools/download_data.R first. the md5 is of the prices in the
  # file, see futures_checksum(). ours was downloaded on 3 Oct 2026
  futures = list(
    path = newest_file("data/raw", "^NG_PRI_FUT_S1_D_.*[.]xls$"),
    md5 = "09db82ef20392e0e460f551d5aa032d9"
  ),
  # weekly storage. the second md5 is the copy in this repo, where Excel's "last
  # opened by" field is blank
  storage_archive = list(
    path = "data/raw/archngshistory.xls",
    md5 = c("57760ff8a8331a89f28b691ecc632f12", "49c2cf595bc80b543d51b829402052af")
  ),
  storage_current = list(
    path = "data/raw/ngshistory.xls",
    md5 = c("e33bb4bc6fd3cc6e900d6375863a29db", "b92100e2277c80f4a6ac928d78fb715a")
  ),
  # monthly storage, EIA's N5020US2m.xls
  storage_monthly = list(path = "data/raw/storage_monthly.xls", md5 = "778eafeb466a8d0ad5c7a07d9fa59b97")
)

list(
  # futures prices ----
  
  tar_target(
    futures_file,
    check_futures_file(raw_files$futures$path, raw_files$futures$md5),
    format = "file"
  ),
  tar_target(futures_raw, read_futures_long(futures_file)),
  tar_target(holiday_copies, holiday_copy_dates(futures_raw)),
  tar_target(futures_long, futures_raw[!futures_raw$date %in% holiday_copies, ]),
  tar_target(trading_days, sort(unique(futures_long$date))),
  tar_target(
    futures_long_rds,
    save_rds(futures_long, "data/derived/futures_long.rds"),
    format = "file"
  ),
  tar_target(
    holiday_copies_csv,
    save_csv(data.frame(date = holiday_copies), "output/tables/holiday_copies.csv"),
    format = "file"
  ),
  
  # storage ----
  # the monthly series is for the five-year averages before 1999 and for check 2
  
  tar_target(
    storage_archive_file,
    check_raw_file(
      raw_files$storage_archive$path,
      raw_files$storage_archive$md5
    ),
    format = "file"
  ),
  tar_target(
    storage_current_file,
    check_raw_file(
      raw_files$storage_current$path,
      raw_files$storage_current$md5
    ),
    format = "file"
  ),
  tar_target(
    storage_monthly_file,
    check_raw_file(
      raw_files$storage_monthly$path,
      raw_files$storage_monthly$md5
    ),
    format = "file"
  ),
  
  tar_target(
    storage_weekly_archive,
    read_storage_weekly(storage_archive_file)
  ),
  tar_target(
    storage_weekly_current,
    read_storage_weekly(storage_current_file)
  ),
  tar_target(
    storage_weekly,
    splice_storage_weekly(storage_weekly_archive, storage_weekly_current)
  ),
  tar_target(storage_monthly, read_storage_monthly(storage_monthly_file)),
  
  tar_target(
    storage_weekly_rds,
    save_rds(storage_weekly, "data/derived/storage_weekly.rds"),
    format = "file"
  ),
  tar_target(
    storage_weekly_csv,
    save_csv(
      merged_weekly_storage_table(
        storage_weekly,
        storage_weekly_archive,
        storage_weekly_current
      ),
      "data/derived/storage_weekly.csv"
    ),
    format = "file"
  ),
  tar_target(
    storage_monthly_rds,
    save_rds(storage_monthly, "data/derived/storage_monthly.rds"),
    format = "file"
  ),
  
  tar_target(
    storage_splice,
    check_storage_splice(
      storage_weekly_archive,
      storage_weekly_current,
      storage_weekly,
      storage_monthly
    )
  ),
  tar_target(
    storage_splice_csv,
    save_csv(storage_splice, "output/tables/storage_splice_check.csv"),
    format = "file"
  ),
  
  # expiries ----

  tar_target(
    verified_expiries_file,
    "data/manual/expiry_verified.csv",
    format = "file"
  ),
  tar_target(
    verified_expiries,
    read_verified_expiries(verified_expiries_file)
  ),
  tar_target(
    expiries,
    build_expiry_table(futures_long, trading_days, verified_expiries)
  ),
  tar_target(
    expiries_csv,
    save_csv(expiries, "output/tables/expiry_table.csv"),
    format = "file"
  ),
  
  tar_target(
    futures_by_delivery,
    dplyr::mutate(futures_long, delivery = delivery_month(date, k, expiries))
  ),
  
  # checks on expiries and prices ----
  
  tar_target(rolls, check_roll_continuity(futures_by_delivery)),
  tar_target(
    roll_anomalies_csv,
    save_csv(rolls[rolls$issue != "ok", ], "output/tables/roll_anomalies.csv"),
    format = "file"
  ),
  tar_target(
    roll_continuity_png,
    plot_roll_continuity(rolls, "output/figures/roll_check.png"),
    format = "file"
  ),
  tar_target(
    roll_sample_png,
    plot_roll_sample(futures_by_delivery, rolls, "output/figures/roll_sample.png"),
    format = "file"
  ),
  
  tar_target(
    weekly_finals_file,
    "data/manual/weekly_update_finals.csv",
    format = "file"
  ),
  tar_target(
    final_checks,
    check_final_settlements(
      expiries,
      utils::read.csv(weekly_finals_file, colClasses = "character")
    )
  ),
  tar_target(
    final_check_csv,
    save_csv(final_checks, "output/tables/final_check.csv"),
    format = "file"
  ),
  
  # returns and storage deviations ----
  
  tar_target(returns, build_returns(futures_long, expiries, trading_days)),
  tar_target(samp_dates, sort(unique(returns$samp_date))),
  
  tar_target(
    storage_dev_weekly,
    weekly_storage_deviation(samp_dates, storage_weekly, storage_monthly)
  ),
  tar_target(
    storage_dev_monthly,
    monthly_storage_deviation(storage_monthly)
  ),
  tar_target(
    analysis,
    add_storage_deviations(returns, storage_dev_weekly, storage_dev_monthly)
  ),
  tar_target(
    analysis_rds,
    save_rds(analysis, "data/derived/analysis.rds"),
    format = "file"
  ),
  
  tar_target(
    storage_avg5_check,
    check_five_year_averages(samp_dates, storage_weekly, storage_monthly)
  ),
  tar_target(
    storage_avg5_check_csv,
    save_csv(storage_avg5_check, "output/tables/storage_avg5_check.csv"),
    format = "file"
  ),
  tar_target(
    storage_release,
    check_release_timing(samp_dates, storage_weekly, storage_monthly)
  ),
  tar_target(
    storage_release_csv,
    save_csv(storage_release, "output/tables/storage_release_check.csv"),
    format = "file"
  ),
  
  # Table 1 ----
  
  tar_target(table1, make_table1(analysis)),
  tar_target(
    table1_csv,
    save_csv(table1, "output/tables/table1.csv"),
    format = "file"
  ),
  tar_target(
    table1_tex,
    write_table1_tex(table1, "output/tables/table1.tex"),
    format = "file"
  ),
  
  # Figure 1 ----
  
  tar_target(figure1_data, make_figure1_data(analysis)),
  tar_target(
    figure1_csv,
    save_csv(figure1_data, "output/tables/figure1_data.csv"),
    format = "file"
  ),
  tar_target(figure1_files, plot_figure1(
    figure1_data,
    c("output/figures/figure1.pdf", "output/figures/figure1.png")
  ), format = "file"),
  tar_target(extremes, extreme_returns(analysis)),
  tar_target(
    extremes_csv,
    save_csv(extremes, "output/tables/extreme_returns.csv"),
    format = "file"
  ),

  # M0 ----

  tar_target(m0, fit_m0(analysis)),

  # standard errors

  tar_target(m0_vcov, m0_covariances(m0, analysis)),
  tar_target(m0_se, m0_standard_errors(m0, m0_vcov)),
  tar_target(
    m0_se_csv,
    save_csv(m0_se, "output/tables/m0_standard_errors.csv"),
    format = "file"
  ),
  tar_target(m0_vcov_check, check_covariances(m0_vcov)),
  tar_target(
    m0_vcov_check_csv,
    save_csv(m0_vcov_check, "output/tables/m0_covariance_check.csv"),
    format = "file"
  ),

  # Table 2 ----

  tar_target(table2, make_table2(m0, m0_vcov)),
  tar_target(table2_tests, m0_joint_tests(m0, m0_vcov)),
  tar_target(
    table2_csv,
    save_csv(table2, "output/tables/table2.csv"),
    format = "file"
  ),
  tar_target(
    table2_tests_csv,
    save_csv(table2_tests, "output/tables/table2_tests.csv"),
    format = "file"
  ),
  tar_target(
    table2_tex,
    write_table2_tex(
      table2,
      table2_tests,
      table2_note(m0, analysis, m0_vcov_check),
      "output/tables/table2.tex"
    ),
    format = "file"
  ),

  # M1 ----
  # m1_check stops the pipeline if the means don't match OLS

  tar_target(m1, fit_m1(analysis)),
  tar_target(m1_check, compare_m1_ols(m1, analysis)),
  tar_target(
    m1_check_csv,
    save_csv(m1_check, "output/tables/m1_check.csv"),
    format = "file"
  ),

  # M2 ----

  tar_target(m2, fit_m2(analysis)),

  # other priors

  tar_target(m2_prior_half, fit_m2(analysis, u = 0.25)),
  tar_target(m2_prior_double, fit_m2(analysis, u = 1)),
  tar_target(
    m2_prior_sensitivity,
    compare_m2_priors(m2_prior_half, m2, m2_prior_double)
  ),
  tar_target(
    m2_prior_sensitivity_csv,
    save_csv(m2_prior_sensitivity, "output/tables/m2_prior_sensitivity.csv"),
    format = "file"
  ),

  # M3c ----
  # only a comparison, its storage curve is biased (check 5)

  tar_target(m3c, fit_m3c(analysis)),
  tar_target(m3c_storage, storage_curve(m3c, analysis, m0)),
  tar_target(
    m3c_storage_csv,
    save_csv(m3c_storage, "output/tables/m3c_storage.csv"),
    format = "file"
  ),
  tar_target(m3c_storage_files, plot_storage_curve(
    m3c_storage,
    analysis,
    "M3c (crossed effects)",
    c("output/figures/m3c_storage.pdf", "output/figures/m3c_storage.png")
  ), format = "file"),

  # calendar segments ----
  # m3_intermediate isn't used in the paper

  tar_target(calendar_segments, build_segments(analysis, trading_days)),
  tar_target(
    calendar_segments_csv,
    save_csv(calendar_segments, "data/derived/calendar_segments.csv"),
    format = "file"
  ),
  tar_target(segment_spans, segment_loadings(analysis, calendar_segments)),
  tar_target(
    segment_A,
    segment_matrices(segment_spans, nrow(analysis), nrow(calendar_segments))
  ),
  tar_target(m3_intermediate, fit_m3_intermediate(analysis, segment_A)),

  # M3 ----

  tar_target(m3, fit_m3(analysis, segment_A, segment_spans)),
  tar_target(m3_sds, hyperparameter_sds(m3)),
  tar_target(
    m3_sds_csv,
    save_csv(m3_sds, "output/tables/m3_standard_deviations.csv"),
    format = "file"
  ),

  # Table 3 and the PIT histogram ----

  tar_target(m3_pit_files, plot_pit(
    m3,
    analysis,
    c("output/figures/m3_pit.pdf", "output/figures/m3_pit.png")
  ), format = "file"),
  tar_target(
    m3_horizons_only,
    fit_m3(analysis, segment_A, segment_spans,
           season = FALSE, storage = FALSE, season_year = FALSE)
  ),
  tar_target(
    m3_season_only,
    fit_m3(analysis, segment_A, segment_spans,
           storage = FALSE, season_year = FALSE)
  ),
  tar_target(
    m3_no_season_year,
    fit_m3(analysis, segment_A, segment_spans, season_year = FALSE)
  ),
  tar_target(
    table3_comparison,
    compare_fits(list(m3_horizons_only, m3_season_only, m3_no_season_year,
                      m3),
                 c("horizons_only", "season", "season_storage", "m3"))
  ),
  tar_target(table3_summary, m3_posterior_summary(m3)),
  tar_target(
    table3_comparison_csv,
    save_csv(table3_comparison, "output/tables/table3_comparison.csv"),
    format = "file"
  ),
  tar_target(
    table3_summary_csv,
    save_csv(table3_summary, "output/tables/table3_summary.csv"),
    format = "file"
  ),
  tar_target(
    table3_tex,
    write_table3_tex(table3_comparison, table3_summary,
                     table3_note(analysis), "output/tables/table3.tex"),
    format = "file"
  ),

  # Figures 2 and 4 ----

  tar_target(figure2_data, make_figure2_data(m3, m3_no_season_year, m2)),
  tar_target(
    figure2_csv,
    save_csv(figure2_data, "output/tables/figure2_data.csv"),
    format = "file"
  ),
  tar_target(figure2_files, plot_figure2(
    figure2_data,
    c("output/figures/figure2.pdf", "output/figures/figure2.png")
  ), format = "file"),
  tar_target(
    figure4_data,
    make_figure4_data(m0, m0_vcov, m3c, m3_no_season_year, m3)
  ),
  tar_target(
    figure4_csv,
    save_csv(figure4_data, "output/tables/figure4_data.csv"),
    format = "file"
  ),
  tar_target(figure4_files, plot_figure4(
    figure4_data,
    c("output/figures/figure4.pdf", "output/figures/figure4.png")
  ), format = "file"),

  # M3b ----

  tar_target(m3b, fit_m3b(analysis, segment_A, segment_spans)),
  tar_target(m3b_hyper, m3b_hyperparameters(m3b)),
  tar_target(
    m3b_hyper_csv,
    save_csv(m3b_hyper, "output/tables/m3b_hyperparameters.csv"),
    format = "file"
  ),

  # Figure 5 ----

  tar_target(m3b_seasonal_samples, sample_m3b_seasonal(m3b)),
  tar_target(figure5_data, make_figure5_data(m3b_seasonal_samples, analysis)),
  tar_target(
    figure5_csv,
    save_csv(figure5_data, "output/tables/figure5_data.csv"),
    format = "file"
  ),
  tar_target(m3b_era_contrasts,
             era_contrasts(m3b_seasonal_samples, analysis)),
  tar_target(
    m3b_era_contrasts_csv,
    save_csv(m3b_era_contrasts, "output/tables/era_contrasts.csv"),
    format = "file"
  ),
  tar_target(figure5_files, plot_figure5(
    figure5_data,
    m3b,
    c("output/figures/figure5.pdf", "output/figures/figure5.png")
  ), format = "file"),

  # 2016 split and Figure 3 ----

  tar_target(m3_before_2016,
             fit_m3_period(analysis, trading_days, "before_2016")),
  tar_target(m3_from_2016, fit_m3_period(analysis, trading_days, "from_2016")),
  tar_target(regime_split, compare_periods(m3_before_2016, m3_from_2016)),
  tar_target(
    regime_split_csv,
    save_csv(regime_split, "output/tables/regime_split.csv"),
    format = "file"
  ),
  tar_target(
    regime_storage,
    stack_storage_curves(
      list(m3_before_2016, m3_from_2016),
      list(period_returns(analysis, "before_2016"),
           period_returns(analysis, "from_2016")),
      list("Deliveries before 2016", "Deliveries from 2016"),
      m0
    )
  ),
  tar_target(regime_storage_files, plot_storage_curves(
    regime_storage,
    analysis,
    c("output/figures/regime_split_storage.pdf",
      "output/figures/regime_split_storage.png")
  ), format = "file"),
  tar_target(
    figure3_data,
    stack_storage_curves(list(m3, m3b), list(analysis, analysis),
                         list("M3", "M3b"), m0)
  ),
  tar_target(
    figure3_csv,
    save_csv(figure3_data, "output/tables/figure3_data.csv"),
    format = "file"
  ),
  tar_target(figure3_files, plot_storage_curves(
    figure3_data,
    analysis,
    c("output/figures/figure3.pdf", "output/figures/figure3.png")
  ), format = "file"),

  # check 1: extreme months ----

  tar_target(m3_without_2021_2022,
             fit_m3_returns(without_2021_2022(analysis), trading_days)),
  tar_target(m4, fit_m3_returns(without_extreme_months(analysis),
                                trading_days)),
  tar_target(
    check1_extremes,
    rbind(key_effects(m3, "main", "M3"),
          key_effects(m3_without_2021_2022, "extremes",
                      "M3 without Feb 2021 and all of 2022"),
          key_effects(m4, "extremes",
                      "M4: without the 29 extreme delivery months"))
  ),
  tar_target(
    check1_csv,
    save_csv(check1_extremes, "output/tables/robustness_check1.csv"),
    format = "file"
  ),

  # checks 2 and 3: monthly storage, arithmetic returns ----

  tar_target(
    m3_storage_lag3,
    fit_m3(with_storage(analysis, "stor_dev_m3"), segment_A, segment_spans)
  ),
  tar_target(
    m3_storage_lag4,
    fit_m3(with_storage(analysis, "stor_dev_m4"), segment_A, segment_spans)
  ),
  tar_target(
    m3_arithmetic,
    fit_m3(with_arithmetic_returns(analysis), segment_A, segment_spans)
  ),
  tar_target(
    check2_storage,
    rbind(key_effects(m3, "main", "M3"),
          key_effects(m3_storage_lag3, "storage",
                      "Monthly survey storage, lag 3"),
          key_effects(m3_storage_lag4, "storage",
                      "Monthly survey storage, lag 4"))
  ),
  tar_target(
    check3_arithmetic,
    rbind(key_effects(m3, "main", "M3"),
          key_effects(m3_arithmetic, "arithmetic",
                      "M3 on arithmetic returns"))
  ),
  tar_target(
    check2_csv,
    save_csv(check2_storage, "output/tables/robustness_check2.csv"),
    format = "file"
  ),
  tar_target(
    check3_csv,
    save_csv(check3_arithmetic, "output/tables/robustness_check3.csv"),
    format = "file"
  ),

  # M3 on the dates when the weekly storage figures were public
  tar_target(m3_since_2002,
             fit_m3_returns(since_weekly_report(analysis), trading_days)),
  tar_target(check2_since_2002,
             compare_since_2002(m3, m3_since_2002, analysis)),
  tar_target(
    check2_since_2002_csv,
    save_csv(check2_since_2002,
             "output/tables/robustness_check2_since_2002.csv"),
    format = "file"
  ),

  # check 4: priors ----

  tar_target(m3_prior_half,
             fit_m3(analysis, segment_A, segment_spans, u = 0.25)),
  tar_target(m3_prior_double,
             fit_m3(analysis, segment_A, segment_spans, u = 1)),
  tar_target(
    check4_priors,
    rbind(key_effects(m3, "main", "M3"),
          key_effects(m3_prior_half, "priors", "M3, PC priors with u = 0.25"),
          key_effects(m3_prior_double, "priors", "M3, PC priors with u = 1"))
  ),
  tar_target(m3b_flat_rho,
             check_m3b_flat_rho(analysis, segment_A, segment_spans)),
  tar_target(check4_rho,
             compare_rho_priors(m3b, m3b_era_contrasts, m3b_flat_rho)),
  tar_target(
    check4_csv,
    save_csv(check4_priors, "output/tables/robustness_check4.csv"),
    format = "file"
  ),
  tar_target(
    check4_rho_csv,
    save_csv(check4_rho, "output/tables/robustness_check4_rho.csv"),
    format = "file"
  ),

  # check 5: simulations, and Table A1 ----

  tar_target(check5_simulation,
             simulation_check(analysis, segment_A, segment_spans, m2)),
  tar_target(check5_summary, summarise_simulation(check5_simulation)),
  tar_target(check5_feedback, compare_feedback(analysis)),
  tar_target(
    check5_feedback_csv,
    save_csv(check5_feedback, "output/tables/robustness_check5_feedback.csv"),
    format = "file"
  ),
  tar_target(
    check5_csv,
    save_csv(check5_simulation, "output/tables/robustness_check5.csv"),
    format = "file"
  ),
  tar_target(
    check5_summary_csv,
    save_csv(check5_summary, "output/tables/robustness_check5_summary.csv"),
    format = "file"
  ),

  # again with storage calibrated to the data
  tar_target(check5_calibration, calibrate_storage(analysis)),
  tar_target(check5_calibration_table, calibration_table(check5_calibration)),
  tar_target(check5_moments,
             calibration_moments(analysis, check5_calibration)),
  tar_target(check5_calibrated,
             calibrated_check(analysis, segment_A, segment_spans,
                              check5_calibration)),
  tar_target(check5_calibrated_summary,
             summarise_calibrated(check5_calibrated)),
  tar_target(
    check5_calibration_csv,
    save_csv(check5_calibration_table,
             "output/tables/robustness_check5_calibration.csv"),
    format = "file"
  ),
  tar_target(
    check5_moments_csv,
    save_csv(check5_moments, "output/tables/robustness_check5_moments.csv"),
    format = "file"
  ),
  tar_target(
    check5_calibrated_csv,
    save_csv(check5_calibrated,
             "output/tables/robustness_check5_calibrated.csv"),
    format = "file"
  ),
  tar_target(
    check5_calibrated_summary_csv,
    save_csv(check5_calibrated_summary,
             "output/tables/robustness_check5_calibrated_summary.csv"),
    format = "file"
  ),

  tar_target(
    appendix_a,
    appendix_panel_a(check1_extremes, check2_storage, check3_arithmetic,
                     check4_priors)
  ),
  tar_target(
    appendix_csv,
    save_csv(appendix_a, "output/tables/appendix_robustness.csv"),
    format = "file"
  ),
  tar_target(
    appendix_tex,
    write_appendix_tex(appendix_a,
                       rbind(check5_summary,
                             calibrated_rows(check5_calibrated_summary)),
                       appendix_note(check5_summary,
                                     check5_calibrated_summary),
                       "output/tables/appendix_robustness.tex"),
    format = "file"
  ),

  # Table 4: premium ----
  # m3_single_market is only a comparison

  tar_target(m3_single_market,
             fit_m3(analysis, segment_A, segment_spans,
                    market_seasons = FALSE)),
  tar_target(m3_exposure,
             return_exposure(analysis, segment_A, segment_spans)),
  tar_target(market_effects_check,
             compare_market_effects(m3_single_market, m3)),
  tar_target(market_fit_check, compare_market_fit(m3_single_market, m3)),
  tar_target(
    market_effects_csv,
    save_csv(market_effects_check,
             "output/tables/market_variance_effects.csv"),
    format = "file"
  ),
  tar_target(
    market_fit_csv,
    save_csv(market_fit_check, "output/tables/market_variance_fit.csv"),
    format = "file"
  ),
  tar_target(m3_samples, sample_m3(m3)),
  tar_target(m3_single_samples, sample_m3(m3_single_market)),
  tar_target(m3_premium_draws,
             premium_draws(m3_samples, analysis, exposure = m3_exposure)),
  tar_target(premium, summarise_premium(m3_premium_draws)),
  tar_target(premium_single,
             summarise_premium(premium_draws(m3_single_samples, analysis,
                                             exposure = m3_exposure))),
  tar_target(premium_variance,
             variance_check(analysis, m3_single_samples, m3_samples,
                            m3_exposure)),
  tar_target(premium_observed,
             summarise_premium(premium_draws(m3_samples, analysis,
                                             observed_variance(analysis)))),
  tar_target(
    premium_csv,
    save_csv(premium, "output/tables/table4_premium.csv"),
    format = "file"
  ),
  tar_target(
    premium_single_csv,
    save_csv(premium_single,
             "output/tables/table4_premium_single_market.csv"),
    format = "file"
  ),
  tar_target(
    premium_variance_csv,
    save_csv(premium_variance, "output/tables/premium_variance_check.csv"),
    format = "file"
  ),
  tar_target(
    premium_observed_csv,
    save_csv(premium_observed,
             "output/tables/premium_observed_variance.csv"),
    format = "file"
  ),

  # Table 4: dollars per contract, market price of risk ----

  tar_target(entry_price_table, entry_prices(analysis)),
  tar_target(cost_contract,
             cost_per_contract(m3_premium_draws, entry_price_table)),
  tar_target(price_of_risk, market_price_of_risk(m3_premium_draws)),
  tar_target(
    entry_prices_csv,
    save_csv(entry_price_table[, c("era", "season", "horizon", "returns",
                                   "mean_price")],
             "output/tables/entry_prices.csv"),
    format = "file"
  ),
  tar_target(
    cost_contract_csv,
    save_csv(cost_contract, "output/tables/table4_cost_per_contract.csv"),
    format = "file"
  ),
  tar_target(
    price_of_risk_csv,
    save_csv(price_of_risk, "output/tables/table4_price_of_risk.csv"),
    format = "file"
  ),
  tar_target(
    table4_tex,
    write_table4_tex(premium, "output/tables/table4.tex",
                     cost = cost_contract, theta = price_of_risk,
                     draws = nrow(m3_samples$beta)),
    format = "file"
  ),

  # Table 4: hedge ratios ----

  tar_target(hedge, hedge_ratios(m3_premium_draws)),
  tar_target(
    hedge_csv,
    save_csv(hedge, "output/tables/table4_hedge_ratios.csv"),
    format = "file"
  ),
  tar_target(
    table4_continued_tex,
    write_table4_continued_tex(hedge, "output/tables/table4_continued.tex",
                               draws = nrow(m3_samples$beta)),
    format = "file"
  ),

  # Table A2: effects by horizon ----

  tar_target(m3_common,
             fit_m3_horizon(analysis, segment_A, segment_spans,
                            season_by = "common", storage_by = "common")),
  tar_target(m3_season_by_horizon,
             fit_m3_horizon(analysis, segment_A, segment_spans,
                            season_by = "horizon", storage_by = "tau")),
  tar_target(m3_storage_by_horizon,
             fit_m3_horizon(analysis, segment_A, segment_spans,
                            season_by = "tau", storage_by = "horizon")),
  tar_target(
    horizon_check,
    rbind(horizon_effects(m3, analysis, "tau", "tau", "M3"),
          horizon_effects(m3_common, analysis, "common", "common", "common"),
          horizon_effects(m3_season_by_horizon, analysis, "horizon", "tau",
                          "season_horizon"),
          horizon_effects(m3_storage_by_horizon, analysis, "tau", "horizon",
                          "storage_horizon"))
  ),
  tar_target(
    horizon_check_csv,
    save_csv(horizon_check, "output/tables/appendix_horizon.csv"),
    format = "file"
  ),
  tar_target(
    appendix_horizon_tex,
    write_horizon_tex(horizon_check, "output/tables/appendix_horizon.tex"),
    format = "file"
  ),

  # checks 6 and 7, and Table A3 ----
  # check 7 is the slow part. cores is the number of processes (1 on Windows)

  tar_target(m3_era_variance,
             fit_m3_horizon(analysis, segment_A, segment_spans, "tau", "tau",
                            segments = calendar_segments)),
  tar_target(m3_student,
             fit_m3_horizon(analysis, segment_A, segment_spans, "tau", "tau",
                            family = "T")),
  tar_target(
    check6_variance,
    rbind(key_effects(m3, "variance", "M3"),
          key_effects(m3_era_variance, "variance",
                      "M3, market variance by era and season"),
          key_effects(m3_student, "variance", "M3, Student-t settlement noise"))
  ),
  tar_target(
    check6_fit,
    compare_fits(list(m3, m3_era_variance, m3_student),
                 c("M3", "M3, market variance by era and season",
                   "M3, Student-t settlement noise"))
  ),
  tar_target(
    check6_csv,
    save_csv(merge(check6_variance, check6_fit, by.x = "model", by.y = "model",
                   all.x = TRUE),
             "output/tables/robustness_check6.csv"),
    format = "file"
  ),
  tar_target(check7_coverage,
             coverage_check(analysis, segment_A, segment_spans,
                            check5_calibration, m3, seeds = 1:200, cores = 8)),
  tar_target(check7_smoothed,
             coverage_check(analysis, segment_A, segment_spans,
                            check5_calibration, m3, seeds = 1:200, cores = 8,
                            variant = "smoothed")),
  tar_target(check7_no_strip,
             coverage_check(analysis, segment_A, segment_spans,
                            check5_calibration, m3, seeds = 1:200, cores = 8,
                            variant = "no_strip")),
  tar_target(check7_summary,
             summarise_coverage(rbind(check7_coverage, check7_smoothed,
                                      check7_no_strip))),
  tar_target(
    check7_csv,
    save_csv(check7_summary, "output/tables/robustness_check7_summary.csv"),
    format = "file"
  ),
  tar_target(
    appendix_coverage_tex,
    write_coverage_tex(check6_variance, check7_summary,
                       "output/tables/appendix_coverage.tex"),
    format = "file"
  ),

  # more checks on M3 ----

  tar_target(m3_no_strip,
             fit_m3(analysis, segment_A, segment_spans, strip = FALSE)),
  tar_target(strip_check,
             structure_check(list(m3_no_strip, m3),
                             c("M3 without winter-strip shocks", "M3"),
                             analysis)),
  tar_target(
    strip_check_csv,
    save_csv(strip_check, "output/tables/strip_check.csv"),
    format = "file"
  ),
  tar_target(pit_check,
             rbind(pit_shares(m3, analysis, "M3"),
                   pit_shares(m3_no_strip, analysis,
                              "M3 without winter-strip shocks"))),
  tar_target(
    pit_check_csv,
    save_csv(pit_check, "output/tables/pit_check.csv"),
    format = "file"
  ),
  tar_target(m3_exact_loo,
             exact_loo(analysis, segment_A, segment_spans, m3,
                       loo_rows(analysis))),
  tar_target(m3_no_strip_exact_loo,
             exact_loo(analysis, segment_A, segment_spans, m3_no_strip,
                       loo_rows(analysis), strip = FALSE)),
  tar_target(exact_loo_summary,
             rbind(summarise_exact_loo(m3_exact_loo, "M3"),
                   summarise_exact_loo(m3_no_strip_exact_loo,
                                       "M3 without winter-strip shocks"))),
  tar_target(
    exact_loo_csv,
    save_csv(exact_loo_summary, "output/tables/exact_loo.csv"),
    format = "file"
  ),
  tar_target(month_prior,
             month_prior_check(analysis, segment_A, segment_spans)),
  tar_target(
    month_prior_csv,
    save_csv(month_prior, "output/tables/month_prior_check.csv"),
    format = "file"
  ),
  tar_target(season_year_sensitivity,
             season_year_check(m3_premium_draws, m3_samples)),
  tar_target(
    season_year_csv,
    save_csv(season_year_sensitivity, "output/tables/season_year_check.csv"),
    format = "file"
  ),
  tar_target(convexity_check,
             convexity_attribution(analysis, segment_A, segment_spans,
                                   check5_calibration, m3)),
  tar_target(
    convexity_check_csv,
    save_csv(convexity_check, "output/tables/convexity_attribution.csv"),
    format = "file"
  ),
  tar_target(check7_kurtosis_table,
             check7_kurtosis(analysis, check5_calibration, m3)),
  tar_target(
    check7_kurtosis_csv,
    save_csv(check7_kurtosis_table, "output/tables/check7_kurtosis.csv"),
    format = "file"
  )
)
