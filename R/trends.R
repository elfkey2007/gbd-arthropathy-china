if (!exists("read_gbd_age", inherits = FALSE)) source("R/helpers.R", echo = FALSE)

ids <- cfg$gbd_ids
g <- data.table::as.data.table(read_any(cfg$paths$gbd_all_age_file))
required <- c("measure_id", "metric_id", "age_id", "sex_id", "cause_id", "year", "val")
if (!all(required %in% names(g)) || nrow(g) == 0) {
  stop("The all-age GBD file does not contain the required numeric ID fields.")
}

asr <- g[
  metric_id == ids$metric$rate &
    age_id == ids$age$age_std &
    cause_id %in% unlist(ids$cause) &
    sex_id %in% c(ids$sex$male, ids$sex$female, ids$sex$both)
]
if (!nrow(asr)) stop("No age-standardized rate rows matched the configured IDs.")

aapc_one <- function(dat) {
  dat <- dat[order(year)]
  fit <- stats::lm(log(val) ~ year, data = dat)
  beta <- stats::coef(fit)[["year"]]
  ci <- suppressMessages(stats::confint(fit)["year", ])
  out <- data.frame(
    aapc = (exp(beta) - 1) * 100,
    aapc_lower = (exp(ci[1]) - 1) * 100,
    aapc_upper = (exp(ci[2]) - 1) * 100,
    trend_method = "single log-linear AAPC on ln(ASR), 1990-2023"
  )
  out
}

key_cols <- intersect(c("measure_id", "measure_name", "cause_id", "cause_name", "sex_id", "sex_name"),
                      names(asr))
keys <- unique(asr[, ..key_cols])
aapc <- data.table::rbindlist(lapply(seq_len(nrow(keys)), function(i) {
  key <- keys[i]
  by <- names(key)
  dat <- merge(key, asr, by = by)
  cbind(as.data.frame(key), aapc_one(dat))
}), fill = TRUE)
save_tab(aapc, "gbd_G1_aapc.csv")
save_tab(aapc, "gbd_G1_aapc_loglinear.csv")

num <- g[
  metric_id == ids$metric$number &
    age_id == ids$age$all_ages &
    year == 2023 &
    cause_id %in% unlist(ids$cause) &
    sex_id %in% c(ids$sex$male, ids$sex$female, ids$sex$both)
]
rate_2023 <- asr[year == 2023]

num_keep <- intersect(c("measure_id", "measure_name", "cause_id", "cause_name", "sex_id", "sex_name",
                        "val", "lower", "upper"), names(num))
rate_keep <- intersect(c("measure_id", "cause_id", "sex_id", "val", "lower", "upper"), names(rate_2023))
tab1 <- merge(
  num[, ..num_keep],
  rate_2023[, ..rate_keep],
  by = c("measure_id", "cause_id", "sex_id"),
  suffixes = c("_count", "_asr"),
  all.x = TRUE
)
tab1 <- merge(tab1, aapc[, .(measure_id, cause_id, sex_id, aapc, aapc_lower, aapc_upper)],
              by = c("measure_id", "cause_id", "sex_id"), all.x = TRUE)
tab1[, count_2023_ui := gbd_format_ui(val_count, lower_count, upper_count, digits = 0)]
tab1[, asr_2023_ui := gbd_format_ui(val_asr, lower_asr, upper_asr, digits = 1)]
tab1[, aapc_1990_2023_ui := gbd_format_ui(aapc, aapc_lower, aapc_upper, digits = 2)]
data.table::setorder(tab1, cause_id, measure_id, sex_id)
save_tab(tab1, "gbd_table1_2023_burden_aapc.csv")

plotdat <- asr[measure_id == ids$measure$dalys]
if (nrow(plotdat) > 0) {
  p <- ggplot2::ggplot(plotdat, ggplot2::aes(x = year, y = val, color = sex_name)) +
    ggplot2::geom_line(linewidth = 0.7) +
    ggplot2::facet_wrap(~ cause_name, scales = "free_y") +
    ggplot2::labs(x = NULL, y = "Age-standardized DALY rate per 100,000", color = NULL) +
    ggplot2::theme_minimal(base_size = 11)
  save_gg(p, "gbd_fig1_asr_trends_dalys", width = 8, height = 4.8)
  save_gg(p, "gbd_G1_trends", width = 8, height = 4.8)
}
