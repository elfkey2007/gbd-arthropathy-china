if (!exists("cfg", inherits = FALSE)) source("R/00_setup.R", echo = FALSE)
if (!exists("read_gbd_age", inherits = FALSE)) source("R/helpers.R", echo = FALSE)

set.seed(20260716)
n_draws <- 2000L
ids <- cfg$gbd_ids
cause_labels <- c(`627` = "Rheumatoid arthritis", `628` = "Osteoarthritis", `632` = "Gout")
age_ids <- 6:21
who <- data.table::fread("outputs/tables/who_world_standard_weights_full_v13.csv")
weights <- who$full_standard_weight[match(age_ids, who$age_id)]

g <- data.table::as.data.table(read_gbd_age())[
  location_id == 6 & measure_id == ids$measure$dalys &
    metric_id == ids$metric$number & sex_id == ids$sex$both &
    cause_id %in% as.integer(names(cause_labels)) & age_id %in% age_ids
]
hist_pop <- data.table::fread(cfg$paths$historical_population_cache)[
  location_id == 6 & sex_id == ids$sex$both & age_id %in% age_ids
]
future_pop <- data.table::fread(cfg$paths$future_population_scenarios)[
  location_id == 6 & sex_id == ids$sex$both & scenario == "medium" & age_id %in% age_ids
]
g <- merge(g, hist_pop[, .(age_id, year, population)], by = c("age_id", "year"), all.x = TRUE)
g[, `:=`(pseudo_count = pmax(val, 0) + 0.5, year_center = year - 2023)]

future_grid <- future_pop[, .(age_id, year, population)]
future_grid[, year_center := year - 2023]

outputs <- lapply(as.integer(names(cause_labels)), function(cc) {
  d <- g[cause_id == cc & year >= 2009]
  d[, age_factor := factor(age_id, levels = age_ids)]
  fit <- stats::glm(
    pseudo_count ~ age_factor + year_center,
    offset = log(population),
    family = stats::quasipoisson(),
    data = d
  )

  nd <- data.table::copy(future_grid)
  nd[, age_factor := factor(age_id, levels = age_ids)]
  mm <- stats::model.matrix(~ age_factor + year_center, data = nd)
  beta_draws <- MASS::mvrnorm(n_draws, mu = stats::coef(fit), Sigma = stats::vcov(fit))
  log_rate <- mm %*% t(beta_draws)
  rate_draws <- exp(log_rate)
  count_draws <- rate_draws * nd$population

  out <- data.table::rbindlist(lapply(sort(unique(nd$year)), function(yy) {
    idx <- which(nd$year == yy)
    asr <- colSums(rate_draws[idx, , drop = FALSE] * weights[match(nd$age_id[idx], age_ids)]) * 1e5
    count <- colSums(count_draws[idx, , drop = FALSE])
    data.frame(
      cause_id = cc,
      cause = cause_labels[[as.character(cc)]],
      year = yy,
      asr_median = median(asr),
      asr_lower = unname(stats::quantile(asr, 0.025)),
      asr_upper = unname(stats::quantile(asr, 0.975)),
      count_median = median(count),
      count_lower = unname(stats::quantile(count, 0.025)),
      count_upper = unname(stats::quantile(count, 0.975))
    )
  }))
  out
})

sens <- data.table::rbindlist(outputs)
data.table::fwrite(sens, "outputs/tables/gbd_age_period_sensitivity_projection_v13.csv")

bapc <- data.table::fread("outputs/tables/gbd_G4_projection_to_2050_v13.csv")[
  scenario == "medium" & year %in% c(2040, 2050)
]
compare <- merge(
  bapc[, .(cause_id, cause, year, bapc_asr = asr_posterior_median,
           bapc_count = daly_count_posterior_median)],
  sens[year %in% c(2040, 2050), .(cause_id, year, age_period_asr = asr_median,
                                  age_period_count = count_median)],
  by = c("cause_id", "year"), all = TRUE
)
compare[, `:=`(
  asr_relative_difference_percent = (age_period_asr / bapc_asr - 1) * 100,
  count_relative_difference_percent = (age_period_count / bapc_count - 1) * 100,
  asr_within_twofold = age_period_asr / bapc_asr > 0.5 & age_period_asr / bapc_asr < 2,
  count_within_twofold = age_period_count / bapc_count > 0.5 & age_period_count / bapc_count < 2
)]
data.table::fwrite(compare, "outputs/tables/gbd_projection_model_sensitivity_concordance_v13.csv")
