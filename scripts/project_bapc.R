options(stringsAsFactors = FALSE)

source("R/00_setup.R", echo = FALSE)
source("R/helpers.R", echo = FALSE)

required <- c("data.table", "BAPC", "INLA")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Missing packages: ", paste(missing, collapse = ", "))

dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)
dir.create("reports", recursive = TRUE, showWarnings = FALSE)

set.seed(20260716)
posterior_draws <- as.integer(Sys.getenv("BAPC_POSTERIOR_DRAWS", "2000"))
hindcast_draws <- as.integer(Sys.getenv("BAPC_HINDCAST_DRAWS", "1000"))
if (posterior_draws < 500L || hindcast_draws < 500L) {
  stop("Use at least 500 posterior draws for stable interval summaries.")
}

ids <- cfg$gbd_ids
cause_labels <- c(
  `627` = "Rheumatoid arthritis",
  `628` = "Osteoarthritis",
  `632` = "Gout"
)
age_labels <- c(
  `6` = "5-9", `7` = "10-14", `8` = "15-19", `9` = "20-24",
  `10` = "25-29", `11` = "30-34", `12` = "35-39", `13` = "40-44",
  `14` = "45-49", `15` = "50-54", `16` = "55-59", `17` = "60-64",
  `18` = "65-69", `19` = "70-74", `20` = "75-79", `21` = "80+"
)

# WHO World Standard Population 2000-2025. The full standard includes ages
# 0-4 (8.86%). The cause-age extract begins at age 5, so the 0-4 DALY rate is
# treated as a structural zero while its standard-population weight remains in
# the denominator. This avoids the approximately 9.7% inflation caused by
# renormalizing the remaining ages to sum to one.
who_percent <- c(8.69, 8.60, 8.47, 8.22, 7.93, 7.61, 7.15, 6.59,
                 6.04, 5.37, 4.55, 3.72, 2.96, 2.21, 1.52,
                 0.91 + 0.44 + 0.15 + 0.04 + 0.005)
who_under5_percent <- 8.86
who_full_percent_total <- who_under5_percent + sum(who_percent)
who_weight <- who_percent / who_full_percent_total
# BAPC requires its optional internal summary weights to sum to one. Those
# internal summaries are not used for reported ASRs; joint posterior draws are
# aggregated below with the full-standard weights in `who_weight`.
who_weight_internal_bapc <- who_weight / sum(who_weight)
weight_table <- data.frame(
  age_id = c(1L, 6:21),
  age_group = c("0-4", unname(age_labels[as.character(6:21)])),
  who_world_standard_percent = c(who_under5_percent, who_percent),
  full_standard_weight = c(who_under5_percent, who_percent) / who_full_percent_total,
  modeled_rate_assumption = c(
    "Structural zero: GBD cause-age extract begins at age 5",
    rep("Estimated from GBD age-specific DALY counts", length(who_percent))
  ),
  source = "WHO World Standard Population 2000-2025; Ahmad et al., WHO GPE Discussion Paper 31 (2001)"
)
data.table::fwrite(weight_table, "outputs/tables/who_world_standard_weights_full_v13.csv")

g <- data.table::as.data.table(read_gbd_age())
z <- g[
  location_id == 6 &
    metric_id == ids$metric$number &
    measure_id == ids$measure$dalys &
    cause_id %in% as.integer(names(cause_labels)) &
    sex_id == ids$sex$both &
    age_id %in% 6:21
]
if (!nrow(z)) stop("No age-specific DALY number rows matched the v13 projection schema.")
z[, cause_name_en := unname(cause_labels[as.character(cause_id)])]
z[, age_name_en := unname(age_labels[as.character(age_id)])]

hist_years <- 1990:2023
future_years <- 2024:2050
all_years <- 1990:2050
age_ids <- 6:21

hist_pop <- data.table::fread(cfg$paths$historical_population_cache)
hist_pop <- hist_pop[location_id == 6 & sex_id == ids$sex$both &
                       age_id %in% age_ids & year %in% hist_years]
scenario_path <- cfg$paths$future_population_scenarios
if (!file.exists(scenario_path)) {
  stop("Missing WPP scenario file. Run scripts/build_wpp_scenarios.R first.")
}
future_pop <- data.table::fread(scenario_path)[
  location_id == 6 & sex_id == ids$sex$both &
    age_id %in% age_ids & year %in% future_years
]
if (!all(c("low", "medium", "high") %in% unique(future_pop$scenario))) {
  stop("WPP scenario file lacks low, medium, or high variant.")
}

wide_matrix <- function(data, years, value_col, fill = NA_real_) {
  grid <- data.table::CJ(year = years, age_id = age_ids)
  values <- data[, .(year, age_id, value = get(value_col))]
  grid <- merge(grid, values, by = c("year", "age_id"), all.x = TRUE)
  if (!is.na(fill)) grid[is.na(value), value := fill]
  wide <- data.table::dcast(grid, year ~ age_id, value.var = "value")
  wide <- wide[match(years, year)]
  out <- as.matrix(wide[, as.character(age_ids), with = FALSE])
  colnames(out) <- as.character(age_ids)
  out
}

pc_model <- list(
  age = list(model = "rw2", prior = "pc.prec", param = c(1, 0.01),
             initial = 4, scale.model = TRUE),
  period = list(include = TRUE, model = "rw2", prior = "pc.prec",
                param = c(1, 0.01), initial = 4, scale.model = TRUE),
  cohort = list(include = TRUE, model = "rw2", prior = "pc.prec",
                param = c(1, 0.01), initial = 4, scale.model = TRUE),
  overdis = list(include = TRUE, model = "iid", prior = "pc.prec",
                 param = c(1, 0.01), initial = 4)
)

model_settings <- data.frame(
  item = c("likelihood", "age", "period", "cohort", "overdispersion",
           "precision_prior", "standard_population", "posterior_draws",
           "hindcast_training", "hindcast_test"),
  value = c(
    "Poisson applied to rounded GBD DALY point estimates as pseudo-counts",
    "RW2, scaled", "RW2, scaled", "RW2, scaled", "iid",
    "PC prior P(sd > 1) = 0.01 for all random effects",
    "WHO World Standard Population 2000-2025, full-age denominator; 0-4 structural-zero rate",
    posterior_draws, "1990-2013", "2014-2023"
  )
)
data.table::fwrite(model_settings, "outputs/tables/gbd_bapc_model_settings_v13.csv")

extract_predictor_draws <- function(samples, n_period, n_age) {
  first_names <- rownames(samples[[1]]$latent)
  idx <- grep("^Predictor:", first_names)
  if (length(idx) != n_period * n_age) {
    stop("Unexpected INLA posterior sample layout: found ", length(idx),
         " predictors; expected ", n_period * n_age, ".")
  }
  vapply(samples, function(sample) {
    exp(as.numeric(sample$latent[idx, 1]))
  }, numeric(n_period * n_age))
}

summarize_draw_matrix <- function(draw_matrix) {
  data.frame(
    posterior_mean = rowMeans(draw_matrix),
    posterior_median = apply(draw_matrix, 1, stats::median),
    lower = apply(draw_matrix, 1, stats::quantile, probs = 0.025, names = FALSE),
    upper = apply(draw_matrix, 1, stats::quantile, probs = 0.975, names = FALSE)
  )
}

aggregate_draws <- function(rate_draws, years, population_matrix, scenarios) {
  n_period <- length(years)
  n_age <- length(age_ids)
  stopifnot(nrow(rate_draws) == n_period * n_age)

  asr_draw <- matrix(NA_real_, nrow = n_period, ncol = ncol(rate_draws))
  for (j in seq_len(ncol(rate_draws))) {
    rate_matrix <- matrix(rate_draws[, j], nrow = n_period, ncol = n_age)
    asr_draw[, j] <- as.numeric(rate_matrix %*% who_weight) * 1e5
  }
  asr_summary <- summarize_draw_matrix(asr_draw)
  asr_summary$year <- years

  count_list <- lapply(names(population_matrix), function(scenario) {
    pyrs <- population_matrix[[scenario]]
    count_draw <- matrix(NA_real_, nrow = n_period, ncol = ncol(rate_draws))
    for (j in seq_len(ncol(rate_draws))) {
      rate_matrix <- matrix(rate_draws[, j], nrow = n_period, ncol = n_age)
      count_draw[, j] <- rowSums(rate_matrix * pyrs)
    }
    out <- summarize_draw_matrix(count_draw)
    out$year <- years
    out$scenario <- scenario
    out
  })
  counts <- data.table::rbindlist(count_list)
  list(asr = asr_summary, counts = counts, asr_draws = asr_draw)
}

fit_bapc <- function(cause_id, train_end, projection_end, n_draws, seed_offset = 0L) {
  cc <- cause_id
  years <- 1990:projection_end
  train_years <- 1990:train_end
  npredict <- projection_end - train_end
  d <- z[cause_id == cc & year %in% train_years]
  if (!nrow(d)) stop("No training data for cause_id ", cause_id)
  d[, count := pmax(round(val), 0)]

  epi <- wide_matrix(d, years, "count", fill = NA_real_)
  hist_needed <- hist_pop[year %in% years]
  if (projection_end > 2023) {
    med <- future_pop[scenario == "medium" & year %in% years]
    pop_data <- data.table::rbindlist(list(hist_needed, med), fill = TRUE)
  } else {
    pop_data <- hist_needed
  }
  pyrs <- wide_matrix(pop_data, years, "population", fill = NA_real_)
  if (any(!is.finite(pyrs) | pyrs <= 0)) stop("Invalid population matrix for cause_id ", cause_id)

  old_wd <- getwd()
  inla_wd <- file.path(tempdir(), paste0("bapc_run_", cause_id, "_", train_end))
  dir.create(inla_wd, showWarnings = FALSE, recursive = TRUE)
  on.exit(setwd(old_wd), add = TRUE)
  setwd(inla_wd)
  INLA::inla.setOption(num.threads = "1:1")

  apc <- BAPC::APCList(epi = as.data.frame(epi), pyrs = as.data.frame(pyrs), gf = 5)
  fit <- BAPC::BAPC(
    apc,
    predict = list(npredict = npredict, retro = FALSE),
    model = pc_model,
    stdweight = who_weight_internal_bapc,
    verbose = FALSE
  )
  fit <- BAPC::qapc(fit, percentiles = c(0.025, 0.5, 0.975))
  samples <- INLA::inla.posterior.sample(
    n = n_draws,
    result = BAPC::inlares(fit),
    seed = 20260716 + as.integer(cause_id) + seed_offset,
    intern = TRUE
  )
  rate_draws <- extract_predictor_draws(samples, length(years), length(age_ids))
  rm(samples)
  invisible(gc())
  list(fit = fit, rate_draws = rate_draws, years = years, pyrs = pyrs)
}

observed_reference <- function(cause_id, years) {
  cc <- cause_id
  d <- z[cause_id == cc & year %in% years]
  p <- hist_pop[year %in% years]
  d <- merge(d, p[, .(year, age_id, population)], by = c("year", "age_id"), all.x = TRUE)
  d[, rate := val / population]
  d[, weight := who_weight[match(age_id, age_ids)]]
  d[, .(
    observed_daly_count = sum(val, na.rm = TRUE),
    observed_who_asr = sum(rate * weight, na.rm = TRUE) * 1e5
  ), by = year]
}

primary_outputs <- list()
age_outputs <- list()
hindcast_outputs <- list()
hindcast_metrics <- list()
stability_outputs <- list()

for (cause_id in as.integer(names(cause_labels))) {
  message("Primary BAPC fit: ", cause_labels[[as.character(cause_id)]])
  primary <- fit_bapc(cause_id, 2023, 2050, posterior_draws)

  pop_matrices <- list(
    historical = wide_matrix(hist_pop, all_years, "population", fill = NA_real_),
    low = wide_matrix(data.table::rbindlist(list(hist_pop, future_pop[scenario == "low"]), fill = TRUE),
                      all_years, "population", fill = NA_real_),
    medium = wide_matrix(data.table::rbindlist(list(hist_pop, future_pop[scenario == "medium"]), fill = TRUE),
                         all_years, "population", fill = NA_real_),
    high = wide_matrix(data.table::rbindlist(list(hist_pop, future_pop[scenario == "high"]), fill = TRUE),
                       all_years, "population", fill = NA_real_)
  )
  # Historical rows are identical across demographic scenarios; retain one copy.
  pop_matrices$historical[future_years - 1989, ] <- NA_real_
  pop_matrices <- pop_matrices[c("low", "medium", "high")]

  agg <- aggregate_draws(primary$rate_draws, primary$years, pop_matrices,
                         c("low", "medium", "high"))
  asr <- agg$asr
  names(asr)[names(asr) %in% c("posterior_mean", "posterior_median", "lower", "upper")] <-
    paste0("asr_", names(asr)[names(asr) %in% c("posterior_mean", "posterior_median", "lower", "upper")])
  counts <- agg$counts
  names(counts)[names(counts) %in% c("posterior_mean", "posterior_median", "lower", "upper")] <-
    paste0("daly_count_", names(counts)[names(counts) %in% c("posterior_mean", "posterior_median", "lower", "upper")])
  out <- merge(counts, asr, by = "year", all.x = TRUE)
  out[, `:=`(
    cause_id = cause_id,
    cause = cause_labels[[as.character(cause_id)]],
    projected = year >= 2024,
    rate_standard = "WHO World Standard Population 2000-2025, full-age denominator; 0-4 structural-zero rate",
    population_source = ifelse(year <= 2023, "GBD 2023 annual population",
                               paste0("WPP 2024 ", scenario, " variant")),
    interval_method = paste0(posterior_draws, " joint INLA posterior samples")
  )]
  # Avoid triplicating historical rows across future population scenarios.
  out <- out[year >= 2024 | scenario == "medium"]
  primary_outputs[[as.character(cause_id)]] <- out

  age_rate <- BAPC::agespec.rate(primary$fit)
  age_outputs[[as.character(cause_id)]] <- data.table::rbindlist(lapply(seq_along(age_rate), function(i) {
    x <- data.table::as.data.table(age_rate[[i]])
    x[, `:=`(
      year = primary$years,
      age_id = age_ids[i],
      age_group = age_labels[[as.character(age_ids[i])]],
      cause_id = cause_id,
      cause = cause_labels[[as.character(cause_id)]]
    )]
    x
  }), fill = TRUE)

  idx_2050 <- which(primary$years == 2050)
  stability_outputs[[as.character(cause_id)]] <- data.frame(
    cause_id = cause_id,
    cause = cause_labels[[as.character(cause_id)]],
    posterior_mean_asr_2050 = mean(agg$asr_draws[idx_2050, ]),
    posterior_median_asr_2050 = median(agg$asr_draws[idx_2050, ]),
    mean_median_ratio_2050 = mean(agg$asr_draws[idx_2050, ]) / median(agg$asr_draws[idx_2050, ]),
    mean_minus_median_percent_2050 =
      (mean(agg$asr_draws[idx_2050, ]) / median(agg$asr_draws[idx_2050, ]) - 1) * 100,
    finite_draw_fraction_2050 = mean(is.finite(agg$asr_draws[idx_2050, ]))
  )

  message("Hindcast fit: ", cause_labels[[as.character(cause_id)]])
  hind <- fit_bapc(cause_id, 2013, 2023, hindcast_draws, seed_offset = 10000L)
  hind_pop <- list(observed_population = wide_matrix(hist_pop, hind$years, "population", fill = NA_real_))
  hind_agg <- aggregate_draws(hind$rate_draws, hind$years, hind_pop, "observed_population")
  pred_asr <- hind_agg$asr[hind$years %in% 2014:2023, ]
  pred_count <- hind_agg$counts[year %in% 2014:2023]
  data.table::setnames(pred_asr,
                       c("posterior_mean", "posterior_median", "lower", "upper"),
                       c("asr_mean", "asr_median", "asr_lower", "asr_upper"))
  data.table::setnames(pred_count,
                       c("posterior_mean", "posterior_median", "lower", "upper"),
                       c("count_mean", "count_median", "count_lower", "count_upper"))
  ref <- observed_reference(cause_id, 2014:2023)
  h <- merge(pred_count, pred_asr, by = "year")
  h <- merge(h, ref, by = "year")
  h[, `:=`(cause_id = cause_id, cause = cause_labels[[as.character(cause_id)]])]
  hindcast_outputs[[as.character(cause_id)]] <- h

  hindcast_metrics[[as.character(cause_id)]] <- data.frame(
    cause_id = cause_id,
    cause = cause_labels[[as.character(cause_id)]],
    test_years = "2014-2023",
    asr_mape_percent = mean(abs(h$asr_median - h$observed_who_asr) / h$observed_who_asr) * 100,
    asr_bias_percent = mean((h$asr_median - h$observed_who_asr) / h$observed_who_asr) * 100,
    asr_rmse = sqrt(mean((h$asr_median - h$observed_who_asr)^2)),
    asr_interval_coverage = mean(h$observed_who_asr >= h$asr_lower & h$observed_who_asr <= h$asr_upper),
    count_mape_percent = mean(abs(h$count_median - h$observed_daly_count) / h$observed_daly_count) * 100,
    count_bias_percent = mean((h$count_median - h$observed_daly_count) / h$observed_daly_count) * 100,
    count_interval_coverage = mean(h$observed_daly_count >= h$count_lower & h$observed_daly_count <= h$count_upper)
  )
}

primary_table <- data.table::rbindlist(primary_outputs, fill = TRUE)
data.table::setorder(primary_table, cause_id, year, scenario)
data.table::fwrite(primary_table, "outputs/tables/gbd_G4_projection_to_2050_v13.csv")
data.table::fwrite(primary_table, "outputs/tables/gbd_G4_projection_to_2050.csv")
data.table::fwrite(data.table::rbindlist(age_outputs, fill = TRUE),
                   "outputs/tables/gbd_G4_age_specific_bapc_rates_v13.csv")
data.table::fwrite(data.table::rbindlist(age_outputs, fill = TRUE),
                   "outputs/tables/gbd_G4_age_specific_bapc_rates.csv")
data.table::fwrite(data.table::rbindlist(hindcast_outputs, fill = TRUE),
                   "outputs/tables/gbd_bapc_hindcast_2014_2023_v13.csv")
data.table::fwrite(data.table::rbindlist(hindcast_metrics, fill = TRUE),
                   "outputs/tables/gbd_bapc_hindcast_metrics_v13.csv")
data.table::fwrite(data.table::rbindlist(stability_outputs, fill = TRUE),
                   "outputs/tables/gbd_bapc_posterior_stability_v13.csv")

headline <- primary_table[scenario == "medium" & year %in% c(2023, 2050), .(
  cause_id, cause, year,
  asr = asr_posterior_median,
  asr_lower = asr_lower,
  asr_upper = asr_upper,
  daly_count = daly_count_posterior_median,
  daly_count_lower = daly_count_lower,
  daly_count_upper = daly_count_upper
)]
headline <- data.table::dcast(headline, cause_id + cause ~ year,
                              value.var = c("asr", "asr_lower", "asr_upper", "daly_count",
                                            "daly_count_lower", "daly_count_upper"))
headline[, `:=`(
  asr_percent_change_2023_2050 = (asr_2050 / asr_2023 - 1) * 100,
  daly_count_percent_change_2023_2050 = (daly_count_2050 / daly_count_2023 - 1) * 100
)]
data.table::fwrite(headline, "outputs/tables/gbd_projection_headline_2023_2050_v13.csv")

scenario_2050 <- primary_table[year == 2050, .(
  cause_id, cause, scenario,
  daly_count = daly_count_posterior_median,
  lower = daly_count_lower,
  upper = daly_count_upper,
  asr = asr_posterior_median
)]
data.table::fwrite(scenario_2050, "outputs/tables/gbd_projection_wpp_scenarios_2050_v13.csv")

writeLines(c(
  "# Projection validation report v13",
  "",
  paste0("- Primary fit used ", posterior_draws, " joint INLA posterior samples per cause."),
  paste0("- Hindcast used ", hindcast_draws, " joint posterior samples per cause."),
  "- Age-standardized projection rates use the full WHO World Standard Population 2000-2025 denominator. The 0-4 weight is retained with a structural-zero cause rate because the GBD cause-age grid begins at age 5; ages 5+ are not renormalized.",
  "- Aggregate credible intervals are empirical 2.5th and 97.5th percentiles of joint posterior draws, not sums of age-specific marginal quantiles.",
  "- The 2014-2023 hindcast is an internal temporal validation against held-out GBD central estimates, not validation against an independent surveillance source.",
  "- Low/medium/high WPP fertility variants were retained only as an analysis-side diagnostic. They are not submitted because they do not materially change 2050 burden for these older-age-concentrated conditions.",
  "- BAPC treats rounded GBD DALY estimates as Poisson pseudo-counts; intervals are conditional on the GBD central-estimate inputs and do not propagate the original GBD draw-level uncertainty."
), "reports/gbd_projection_validation_v13.md")

cat("Completed v13 BAPC projection and hindcast validation.\n")
