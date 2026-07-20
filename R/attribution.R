if (!exists("read_gbd_age", inherits = FALSE)) source("R/helpers.R", echo = FALSE)

ids <- cfg$gbd_ids
g <- data.table::as.data.table(read_any(cfg$paths$gbd_all_age_file))
age_g <- data.table::as.data.table(read_gbd_age())
risk <- data.table::as.data.table(read_any(cfg$paths$gbd_risk_file))

valid_pairs <- data.table::data.table(
  cause_id = c(ids$cause$osteoarthritis, ids$cause$gout, ids$cause$gout),
  rei_id = c(ids$rei$high_bmi, ids$rei$high_bmi, ids$rei$impaired_kidney),
  attribution_scope = c("OA attributable to high BMI",
                        "Gout attributable to high BMI",
                        "Gout attributable to kidney dysfunction")
)

total_daly <- g[
  measure_id == ids$measure$dalys &
    metric_id == ids$metric$number &
    age_id == ids$age$all_ages &
    cause_id %in% valid_pairs$cause_id &
    sex_id %in% c(ids$sex$male, ids$sex$female, ids$sex$both) &
    year %in% c(1990, 2023),
  .(cause_id, cause_name, sex_id, sex_name, year, total_daly = val,
    total_daly_lower = lower, total_daly_upper = upper)
]

risk_num <- risk[
  measure_id == ids$measure$dalys &
    metric_id == ids$metric$number &
    age_id == ids$age$all_ages &
    year %in% c(1990, 2023) &
    sex_id %in% c(ids$sex$male, ids$sex$female, ids$sex$both),
]
risk_num <- merge(risk_num, valid_pairs, by = c("cause_id", "rei_id"))
risk_keep <- intersect(c("cause_id", "cause_name", "rei_id", "rei_name", "sex_id", "sex_name",
                         "year", "val", "lower", "upper", "attribution_scope"), names(risk_num))
risk_num <- risk_num[, ..risk_keep]
tab2 <- merge(
  risk_num,
  total_daly,
  by = c("cause_id", "cause_name", "sex_id", "sex_name", "year"),
  all.x = TRUE
)
tab2[, attributable_fraction := val / total_daly]
tab2[, attributable_dalys_ui := gbd_format_ui(val, lower, upper, digits = 0)]
tab2[, attributable_fraction_percent := attributable_fraction * 100]
data.table::setorder(tab2, cause_id, rei_id, sex_id, year)
save_tab(tab2, "gbd_table2_attributable_dalys_fraction.csv")

risk_rate <- risk[
  measure_id == ids$measure$dalys &
    metric_id == ids$metric$rate &
    age_id == ids$age$age_std &
    sex_id == ids$sex$both,
]
risk_rate <- merge(risk_rate, valid_pairs, by = c("cause_id", "rei_id"))
if (nrow(risk_rate)) {
  p_risk <- ggplot2::ggplot(risk_rate, ggplot2::aes(x = year, y = val, color = attribution_scope)) +
    ggplot2::geom_line(linewidth = 0.7) +
    ggplot2::labs(x = NULL, y = "Attributable age-standardized DALY rate per 100,000", color = NULL) +
    ggplot2::theme_minimal(base_size = 11)
  save_gg(p_risk, "gbd_attributable_daly_asr_trends", width = 8, height = 4.8)
}

age_num_2023 <- age_g[
  location_id == 6 &
    metric_id == ids$metric$number &
    measure_id == ids$measure$dalys &
    year == 2023 &
    cause_id %in% unlist(ids$cause) &
    sex_id %in% c(ids$sex$male, ids$sex$female) &
    age_id %in% 6:21
]
pop_2023 <- read_gbd_population(age_ids = 6:21, years = 2023,
                                sex_ids = c(ids$sex$male, ids$sex$female))
age_num_2023 <- merge(age_num_2023, pop_2023, by = c("sex_id", "age_id", "year"), all.x = TRUE)
age_num_2023[, daly_rate := val / population * 1e5]
save_tab(age_num_2023, "gbd_fig2_age_sex_daly_pattern_2023_source.csv")

if (nrow(age_num_2023)) {
  p_age <- ggplot2::ggplot(age_num_2023, ggplot2::aes(x = age_name, y = daly_rate, fill = sex_name)) +
    ggplot2::geom_col(position = "dodge", width = 0.75) +
    ggplot2::facet_wrap(~ cause_name, scales = "free_y") +
    ggplot2::labs(x = NULL, y = "DALY rate per 100,000", fill = NULL) +
    ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
  save_gg(p_age, "gbd_fig2_age_sex_daly_pattern_2023", width = 9, height = 5.2)
}

g2_path <- "outputs/tables/gbd_G2_decomposition.csv"
if (file.exists(g2_path)) {
  d2 <- data.table::fread(g2_path)
  plot_df <- d2[d2$measure_id == ids$measure$dalys & d2$sex_id == ids$sex$both, ]
  if (nrow(plot_df)) {
    plot_long <- tidyr::pivot_longer(
      plot_df,
      cols = c("population_growth", "population_aging", "epidemiological_change"),
      names_to = "component",
      values_to = "contribution"
    )
    p_dg <- ggplot2::ggplot(plot_long, ggplot2::aes(x = cause_name, y = contribution, fill = component)) +
      ggplot2::geom_col() +
      ggplot2::coord_flip() +
      ggplot2::labs(x = NULL, y = "Change in DALYs, 1990-2023", fill = NULL) +
      ggplot2::theme_minimal(base_size = 11)
    save_gg(p_dg, "gbd_fig3_das_gupta_decomposition", width = 7, height = 4.5)
  }
}

supp <- data.frame(
  output = c("gbd_G1_aapc.csv", "gbd_G2_decomposition.csv", "gbd_G3_net_drift.csv",
             "gbd_G3_local_drift.csv", "gbd_G3_apc_effects.csv",
             "gbd_G4_projection_to_2050.csv", "gbd_table2_attributable_dalys_fraction.csv"),
  role = c("AAPC and joinpoint-trend source table",
           "Das Gupta decomposition source table",
           "APC net drift source table",
           "APC local drift source table",
           "APC age-period-cohort effect source table",
           "BAPC projection source table",
           "Attributable DALY and attributable fraction source table")
)
save_tab(supp, "gbd_supplement_output_index.csv")
