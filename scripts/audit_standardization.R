options(stringsAsFactors = FALSE)

source("R/00_setup.R", echo = FALSE)

if (!requireNamespace("data.table", quietly = TRUE)) stop("Missing package: data.table")

dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)
dir.create("reports", recursive = TRUE, showWarnings = FALSE)

cause_labels <- c(
  `627` = "Rheumatoid arthritis",
  `628` = "Osteoarthritis",
  `632` = "Gout"
)

age_ids <- 6:21
who_percent_age5plus <- c(
  8.69, 8.60, 8.47, 8.22, 7.93, 7.61, 7.15, 6.59,
  6.04, 5.37, 4.55, 3.72, 2.96, 2.21, 1.52,
  0.91 + 0.44 + 0.15 + 0.04 + 0.005
)
who_percent_under5 <- 8.86
who_total_from_rounded_cells <- who_percent_under5 + sum(who_percent_age5plus)
v12_inflation_factor_constant <-
  who_total_from_rounded_cells / sum(who_percent_age5plus)

# The full WHO standard includes ages 0-4. The GBD cause-age extract begins at age 5,
# so ages 0-4 contribute zero to these cause-specific DALY rates but remain in the
# denominator of the complete standard population.
weight_full_standard <- who_percent_age5plus / who_total_from_rounded_cells
weight_v12_age5plus <- who_percent_age5plus / sum(who_percent_age5plus)

age <- data.table::fread(cfg$paths$gbd_age_specific_file)
pop <- data.table::fread(cfg$paths$historical_population_cache)
published <- data.table::fread(cfg$paths$gbd_all_age_file)

age <- age[
  location_id == 6 & measure_id == 2 & metric_id == 1 & sex_id == 3 &
    cause_id %in% as.integer(names(cause_labels)) & age_id %in% age_ids &
    year %in% 1990:2023
]
pop <- pop[location_id == 6 & sex_id == 3 & age_id %in% age_ids & year %in% 1990:2023]
age <- merge(age, pop[, .(year, age_id, population)],
             by = c("year", "age_id"), all.x = TRUE)
if (any(!is.finite(age$population) | age$population <= 0)) stop("Invalid historical population bridge.")

age[, rate_per_100k := val / population * 1e5]
age[, `:=`(
  weight_full_standard = weight_full_standard[match(age_id, age_ids)],
  weight_v12_age5plus = weight_v12_age5plus[match(age_id, age_ids)]
)]

bridge <- age[, .(
  who_full_standard_asr = sum(rate_per_100k * weight_full_standard),
  who_v12_age5plus_renormalized_asr = sum(rate_per_100k * weight_v12_age5plus)
), by = .(cause_id, year)]

published <- published[
  location_id == 6 & measure_id == 2 & metric_id == 3 & sex_id == 3 &
    age_id == 27 & cause_id %in% as.integer(names(cause_labels)) &
    year %in% 1990:2023,
  .(cause_id, year, gbd_published_asr = val)
]
bridge <- merge(bridge, published, by = c("cause_id", "year"), all.x = TRUE)
bridge[, `:=`(
  cause = unname(cause_labels[as.character(cause_id)]),
  full_vs_gbd_percent_difference =
    (who_full_standard_asr / gbd_published_asr - 1) * 100,
  v12_vs_gbd_percent_difference =
    (who_v12_age5plus_renormalized_asr / gbd_published_asr - 1) * 100,
  v12_inflation_factor = who_v12_age5plus_renormalized_asr / who_full_standard_asr
)]
data.table::setcolorder(bridge, c(
  "cause_id", "cause", "year", "gbd_published_asr", "who_full_standard_asr",
  "who_v12_age5plus_renormalized_asr", "full_vs_gbd_percent_difference",
  "v12_vs_gbd_percent_difference", "v12_inflation_factor"
))
data.table::setorder(bridge, cause_id, year)
data.table::fwrite(bridge, "outputs/tables/gbd_standardization_bridge_v13.csv")

summary <- bridge[, .(
  years = .N,
  full_standard_mape_percent = mean(abs(full_vs_gbd_percent_difference)),
  full_standard_max_abs_percent_difference = max(abs(full_vs_gbd_percent_difference)),
  v12_mape_percent = mean(abs(v12_vs_gbd_percent_difference)),
  v12_max_abs_percent_difference = max(abs(v12_vs_gbd_percent_difference)),
  full_standard_2023 = who_full_standard_asr[year == 2023],
  v12_2023 = who_v12_age5plus_renormalized_asr[year == 2023],
  gbd_2023 = gbd_published_asr[year == 2023],
  full_vs_gbd_2023_percent_difference = full_vs_gbd_percent_difference[year == 2023]
), by = .(cause_id, cause)]
data.table::fwrite(summary, "outputs/tables/gbd_standardization_bridge_summary_v13.csv")

weight_table <- data.frame(
  age_id = c(1L, age_ids),
  age_group = c("0-4", paste0(seq(5, 75, 5), "-", seq(9, 79, 5)), "80+"),
  who_world_standard_percent = c(who_percent_under5, who_percent_age5plus),
  full_standard_weight = c(who_percent_under5, who_percent_age5plus) /
    who_total_from_rounded_cells,
  modeled_rate_assumption = c(
    "Structural zero: cause-age extract begins at age 5",
    rep("Estimated from GBD age-specific DALY counts", length(age_ids))
  ),
  source = "WHO World Standard Population 2000-2025; Ahmad et al. (2001)"
)
data.table::fwrite(weight_table, "outputs/tables/who_world_standard_weights_full_v13.csv")

report <- c(
  "# Standardization bridge audit v13",
  "",
  sprintf("- Rounded WHO cells sum to %.3f%%; ages 5+ account for %.3f%%.",
          who_total_from_rounded_cells, sum(who_percent_age5plus)),
  sprintf("- The v12 5+ renormalization inflated every projection ASR by %.6f.",
          v12_inflation_factor_constant),
  "- v13 retains the 0-4 standard-population weight and assigns a structural zero rate because the GBD cause-age grid begins at age 5.",
  "- The bridge compares independently reconstructed WHO-standardized historical rates with GBD-published age-standardized rates; small residual differences are expected because WHO and GBD standards are not identical.",
  "",
  capture.output(print(summary, digits = 5, row.names = FALSE))
)
writeLines(report, "reports/gbd_standardization_bridge_v13.md")

cat("Completed full-period standardization bridge audit v13.\n")
