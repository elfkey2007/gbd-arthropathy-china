if (!exists("read_gbd_age", inherits = FALSE)) source("R/helpers.R", echo = FALSE)

ids <- cfg$gbd_ids
g <- data.table::as.data.table(read_gbd_age())

z <- g[
  location_id == 6 &
    metric_id == ids$metric$number &
    measure_id == ids$measure$dalys &
    cause_id %in% unlist(ids$cause) &
    sex_id == ids$sex$both &
    age_id %in% 6:21
]
if (!nrow(z)) stop("No age-specific DALY rows matched the configured GBD IDs.")

pop <- read_gbd_population(age_ids = sort(unique(z$age_id)), years = sort(unique(z$year)),
                           sex_ids = ids$sex$both)
z <- merge(z, pop, by = c("sex_id", "age_id", "year"), all.x = TRUE)
if (any(!is.finite(z$population) | z$population <= 0)) {
  stop("Population denominators are missing or non-positive.")
}

z[, age_mid := gbd_age_mid(age_name)]
z[, count := pmax(round(val), 0)]
z[, count_glm := pmax(val, 0) + 0.5]
z[, period5 := floor(year / 5) * 5]
z[, cohort5 := floor((year - age_mid) / 5) * 5]
z[, age_factor := factor(age_id)]
z[, period_factor := factor(year)]
z[, cohort_factor := factor(cohort5)]

fit_cause <- function(cc) {
  d <- z[cause_id == cc]
  cname <- if ("cause_name" %in% names(d)) gbd_first_nonmissing(d$cause_name) else as.character(cc)

  epi_grid <- d[, .(
    A = gbd_first_nonmissing(age_mid),
    P = gbd_first_nonmissing(period5) + 2,
    D = sum(count, na.rm = TRUE),
    Y = sum(population, na.rm = TRUE)
  ), by = .(age_id, period5)]
  epi_data <- as.data.frame(epi_grid[, .(A, P, D, Y)])
  epi_fit <- NULL
  epi_model <- NA_character_
  for (candidate_model in c("ls", "factor", "ns")) {
    tmp <- try(Epi::apc.fit(
      data = epi_data,
      A = "A",
      P = "P",
      D = "D",
      Y = "Y",
      ref.c = stats::median(epi_data$P - epi_data$A, na.rm = TRUE),
      ref.p = stats::median(epi_data$P, na.rm = TRUE),
      dist = "poisson",
      model = candidate_model,
      parm = "APC",
      npar = c(A = 5, P = 5, C = 5),
      scale = 1,
      print.AOV = FALSE
    ), silent = TRUE)
    if (!inherits(tmp, "try-error")) {
      epi_fit <- tmp
      epi_model <- candidate_model
      break
    }
  }
  if (is.null(epi_fit)) stop("Epi::apc.fit failed for cause_id ", cc)

  age_adj <- stats::glm(
    count_glm ~ age_factor + year,
    offset = log(population),
    family = stats::quasipoisson(),
    data = d
  )
  beta <- stats::coef(age_adj)[["year"]]
  se <- summary(age_adj)$coefficients["year", "Std. Error"]
  ci <- beta + c(-1.96, 1.96) * se
  net <- data.frame(
    cause_id = cc,
    cause_name = cname,
    net_drift_percent_per_year = (exp(beta) - 1) * 100,
    lower = (exp(ci[1]) - 1) * 100,
    upper = (exp(ci[2]) - 1) * 100,
    method = paste0("Epi::apc.fit APC model on 5-year period grid (model=", epi_model,
                    "); net drift from age-adjusted Poisson slope")
  )

  local <- data.table::rbindlist(lapply(sort(unique(d$age_id)), function(aa) {
    dd <- d[age_id == aa]
    fit <- stats::glm(count_glm ~ year, offset = log(population),
                      family = stats::quasipoisson(), data = dd)
    b <- stats::coef(fit)[["year"]]
    se <- summary(fit)$coefficients["year", "Std. Error"]
    ci <- b + c(-1.96, 1.96) * se
    data.frame(
      cause_id = cc,
      cause_name = cname,
      age_id = aa,
      age_name = gbd_first_nonmissing(dd$age_name),
      local_drift_percent_per_year = (exp(b) - 1) * 100,
      lower = (exp(ci[1]) - 1) * 100,
      upper = (exp(ci[2]) - 1) * 100
    )
  }), fill = TRUE)

  full_glm <- stats::glm(
    count_glm ~ splines::ns(age_mid, df = 4) + splines::ns(year, df = 4) +
      splines::ns(cohort5, df = 4),
    offset = log(population),
    family = stats::quasipoisson(),
    data = d,
    control = stats::glm.control(maxit = 100)
  )
  effects <- data.frame(
    cause_id = cc,
    cause_name = cname,
    term = names(stats::coef(full_glm)),
    estimate = unname(stats::coef(full_glm)),
    row.names = NULL
  )
  effects$effect_domain <- ifelse(grepl("^age_factor", effects$term), "age",
                                  ifelse(grepl("age_mid", effects$term), "age",
                                         ifelse(grepl("year", effects$term), "period",
                                                ifelse(grepl("cohort5", effects$term), "cohort", "intercept"))))

  pred <- d[, .(year, age_id, age_name, population, observed = count, cause_id, cause_name)]
  pred$fitted <- stats::fitted(full_glm)
  rate <- pred[, .(
    observed_rate = sum(observed, na.rm = TRUE) / sum(population, na.rm = TRUE) * 1e5,
    fitted_rate = sum(fitted, na.rm = TRUE) / sum(population, na.rm = TRUE) * 1e5,
    population_method = "GBD 2023 annual China population, no interpolation"
  ), by = .(cause_id, cause_name, year)]

  list(
    epi_summary = data.frame(cause_id = cc, cause_name = cname,
                             epi_model = epi_model,
                             line = capture.output(print(epi_fit))),
    net = net,
    local = local,
    effects = effects,
    rates = rate
  )
}

fits <- lapply(sort(unique(z$cause_id)), fit_cause)
save_tab(data.table::rbindlist(lapply(fits, `[[`, "epi_summary"), fill = TRUE),
         "gbd_G3_epi_apcfit_summary.csv")
save_tab(data.table::rbindlist(lapply(fits, `[[`, "net"), fill = TRUE),
         "gbd_G3_net_drift.csv")
save_tab(data.table::rbindlist(lapply(fits, `[[`, "local"), fill = TRUE),
         "gbd_G3_local_drift.csv")
save_tab(data.table::rbindlist(lapply(fits, `[[`, "effects"), fill = TRUE),
         "gbd_G3_apc_effects.csv")

rate_out <- data.table::rbindlist(lapply(fits, `[[`, "rates"), fill = TRUE)
save_tab(rate_out, "gbd_G3_apc_fitted_rates.csv")
save_tab(data.table::rbindlist(lapply(fits, `[[`, "effects"), fill = TRUE),
         "gbd_G3_apc_coefficients.csv")

p <- ggplot2::ggplot(rate_out, ggplot2::aes(x = year)) +
  ggplot2::geom_line(ggplot2::aes(y = observed_rate, color = "Observed")) +
  ggplot2::geom_line(ggplot2::aes(y = fitted_rate, color = "APC fitted"), linetype = 2) +
  ggplot2::facet_wrap(~ cause_name, scales = "free_y") +
  ggplot2::labs(x = NULL, y = "DALY rate per 100,000", color = NULL) +
  ggplot2::theme_minimal(base_size = 11)
save_gg(p, "gbd_fig4_apc_fitted_rates", width = 8, height = 4.8)
save_gg(p, "gbd_G3_apc_fitted_rates", width = 8, height = 4.8)
