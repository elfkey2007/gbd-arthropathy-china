options(stringsAsFactors = FALSE)

source("R/00_setup.R", echo = FALSE)

required <- c("data.table", "ggplot2", "patchwork", "ragg", "scales")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Missing figure packages: ", paste(missing, collapse = ", "))

dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

cause_labels <- c(`627` = "Rheumatoid arthritis", `628` = "Osteoarthritis", `632` = "Gout")
cause_levels <- unname(cause_labels)
sex_labels <- c(`1` = "Male", `2` = "Female", `3` = "Both sexes")
age_labels <- c("5-9", "10-14", "15-19", "20-24", "25-29", "30-34", "35-39", "40-44",
                "45-49", "50-54", "55-59", "60-64", "65-69", "70-74", "75-79", "80+")

palette_cause <- c(
  "Rheumatoid arthritis" = "#0072B2",
  "Osteoarthritis" = "#D55E00",
  "Gout" = "#009E73"
)
palette_sex <- c("Male" = "#0072B2", "Female" = "#D55E00")

theme_pub <- function() {
  ggplot2::theme_classic(base_size = 9, base_family = "Arial") +
    ggplot2::theme(
      axis.line = ggplot2::element_line(linewidth = 0.45, colour = "black"),
      axis.ticks = ggplot2::element_line(linewidth = 0.45, colour = "black"),
      axis.text = ggplot2::element_text(size = 8, colour = "black"),
      axis.title = ggplot2::element_text(size = 9, colour = "black"),
      legend.title = ggplot2::element_blank(),
      legend.text = ggplot2::element_text(size = 8),
      strip.background = ggplot2::element_rect(fill = "#F2F2F2", colour = "#666666", linewidth = 0.4),
      strip.text = ggplot2::element_text(size = 8.5, face = "bold", colour = "black"),
      plot.title = ggplot2::element_text(size = 9.5, face = "bold"),
      plot.subtitle = ggplot2::element_text(size = 8),
      panel.spacing = grid::unit(5, "pt"),
      plot.margin = ggplot2::margin(5, 6, 5, 5)
    )
}

save_pub <- function(plot, stem, width_mm = 180, height_mm = 110, dpi = 300) {
  width_in <- width_mm / 25.4
  height_in <- height_mm / 25.4
  pdf_path <- file.path("outputs/figures", paste0(stem, ".pdf"))
  tiff_path <- file.path("outputs/figures", paste0(stem, ".tiff"))
  png_path <- file.path("outputs/figures", paste0(stem, "_preview.png"))
  grDevices::cairo_pdf(pdf_path, width = width_in, height = height_in,
                       family = "Arial", onefile = TRUE)
  print(plot)
  grDevices::dev.off()
  ragg::agg_tiff(tiff_path, width = width_in, height = height_in,
                 units = "in", res = dpi, background = "white", compression = "lzw")
  print(plot)
  grDevices::dev.off()
  ragg::agg_png(png_path, width = width_in, height = height_in,
                units = "in", res = 150, background = "white")
  print(plot)
  grDevices::dev.off()
  invisible(c(pdf = pdf_path, tiff = tiff_path, preview = png_path))
}

## Figure 1: GBD age-standardized DALY-rate trends ---------------------------
g1 <- data.table::fread(cfg$paths$gbd_all_age_file)
g1 <- g1[location_id == 6 & measure_id == 2 & metric_id == 3 & age_id == 27 &
           sex_id == 3 & cause_id %in% as.integer(names(cause_labels))]
g1[, cause := factor(unname(cause_labels[as.character(cause_id)]), levels = cause_levels)]
p1 <- ggplot2::ggplot(g1, ggplot2::aes(year, val, colour = cause, linetype = cause)) +
  ggplot2::geom_ribbon(ggplot2::aes(ymin = lower, ymax = upper, fill = cause),
                       alpha = 0.12, colour = NA, show.legend = FALSE) +
  ggplot2::geom_line(linewidth = 0.75) +
  ggplot2::scale_colour_manual(values = palette_cause) +
  ggplot2::scale_fill_manual(values = palette_cause) +
  ggplot2::scale_linetype_manual(values = c("solid", "22", "42")) +
  ggplot2::labs(x = "Year", y = "Age-standardized DALY rate per 100,000") +
  ggplot2::guides(
    colour = ggplot2::guide_legend(nrow = 1, override.aes = list(linetype = c("solid", "22", "42"))),
    linetype = "none"
  ) +
  theme_pub() +
  ggplot2::theme(legend.position = "top")
save_pub(p1, "gbd_fig1_asr_trends_dalys_v13", height_mm = 105)

## Figure 2: age- and sex-specific DALY rates in 2023 ------------------------
g2 <- data.table::fread("outputs/tables/gbd_fig2_age_sex_daly_pattern_2023_source.csv")
g2 <- g2[sex_id %in% c(1, 2) & cause_id %in% as.integer(names(cause_labels))]
g2[, `:=`(
  cause = factor(unname(cause_labels[as.character(cause_id)]), levels = cause_levels),
  sex = factor(unname(sex_labels[as.character(sex_id)]), levels = c("Male", "Female")),
  age_group = factor(unname(age_labels[match(age_id, 6:21)]), levels = age_labels)
)]
p2 <- ggplot2::ggplot(g2, ggplot2::aes(age_group, daly_rate, group = sex,
                                       colour = sex, linetype = sex, shape = sex)) +
  ggplot2::geom_line(linewidth = 0.7) +
  ggplot2::geom_point(size = 1.7, stroke = 0.45) +
  ggplot2::facet_wrap(~cause, scales = "free_y", nrow = 1) +
  ggplot2::scale_colour_manual(values = palette_sex) +
  ggplot2::scale_linetype_manual(values = c("solid", "22")) +
  ggplot2::scale_shape_manual(values = c(16, 17)) +
  ggplot2::labs(x = "Age group (years)", y = "DALY rate per 100,000") +
  theme_pub() +
  ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
                 legend.position = "top")
save_pub(p2, "gbd_fig2_age_sex_daly_pattern_2023_v13", height_mm = 108)

## Figure 3: Das Gupta decomposition by sex ----------------------------------
g3 <- data.table::fread("outputs/tables/gbd_G2_decomposition.csv")
g3 <- g3[measure_id == 2 & sex_id %in% c(1, 2) & cause_id %in% as.integer(names(cause_labels))]
g3[, `:=`(
  cause = factor(unname(cause_labels[as.character(cause_id)]), levels = cause_levels),
  sex = factor(unname(sex_labels[as.character(sex_id)]), levels = c("Male", "Female"))
)]
g3_long <- data.table::melt(
  g3,
  id.vars = c("cause_id", "cause", "sex_id", "sex"),
  measure.vars = c("population_growth", "population_aging", "epidemiological_change"),
  variable.name = "component", value.name = "contribution"
)
g3_long[, component := factor(component,
  levels = c("population_growth", "population_aging", "epidemiological_change"),
  labels = c("Population growth", "Population ageing", "Epidemiological change"))]
p3 <- ggplot2::ggplot(g3_long, ggplot2::aes(contribution / 1e6, component,
                                             colour = sex, shape = sex)) +
  ggplot2::geom_vline(xintercept = 0, colour = "#777777", linewidth = 0.45) +
  ggplot2::geom_segment(ggplot2::aes(x = 0, xend = contribution / 1e6, yend = component),
                        linewidth = 0.65, alpha = 0.75, position = ggplot2::position_dodge(width = 0.42)) +
  ggplot2::geom_point(size = 2.0, position = ggplot2::position_dodge(width = 0.42)) +
  ggplot2::facet_wrap(~cause, scales = "free_x", nrow = 1) +
  ggplot2::scale_colour_manual(values = palette_sex) +
  ggplot2::scale_shape_manual(values = c(16, 17)) +
  ggplot2::labs(x = "Contribution to DALY-count change, 1990-2023 (millions)", y = NULL) +
  theme_pub() +
  ggplot2::theme(legend.position = "top")
save_pub(p3, "gbd_fig3_das_gupta_decomposition_v13", height_mm = 105)

## Figure 4: observed and auxiliary APC spline-fitted all-age rates ----------
g4 <- data.table::fread("outputs/tables/gbd_G3_apc_fitted_rates.csv")
g4[, cause := factor(unname(cause_labels[as.character(cause_id)]), levels = cause_levels)]
g4_long <- data.table::melt(g4, id.vars = c("cause_id", "cause", "year"),
                            measure.vars = c("observed_rate", "fitted_rate"),
                            variable.name = "series", value.name = "rate")
g4_long[, series := factor(series, levels = c("observed_rate", "fitted_rate"),
                            labels = c("GBD central estimate", "Auxiliary APC spline fit"))]
p4 <- ggplot2::ggplot(g4_long, ggplot2::aes(year, rate, colour = series, linetype = series)) +
  ggplot2::geom_line(linewidth = 0.75) +
  ggplot2::facet_wrap(~cause, scales = "free_y", nrow = 1) +
  ggplot2::scale_colour_manual(values = c("GBD central estimate" = "#000000",
                                          "Auxiliary APC spline fit" = "#0072B2")) +
  ggplot2::scale_linetype_manual(values = c("solid", "22")) +
  ggplot2::labs(x = "Year", y = "All-age DALY rate per 100,000") +
  theme_pub() +
  ggplot2::theme(legend.position = "top")
save_pub(p4, "gbd_fig4_apc_auxiliary_spline_rates_v13", height_mm = 105)

## Figure 5: primary BAPC projections, standardized rates and counts ---------
g5 <- data.table::fread("outputs/tables/gbd_G4_projection_to_2050_v13.csv")
g5 <- g5[scenario == "medium"]
g5[, cause := factor(cause, levels = cause_levels)]
p5a <- ggplot2::ggplot(g5, ggplot2::aes(year, asr_posterior_median)) +
  ggplot2::geom_ribbon(ggplot2::aes(ymin = asr_lower, ymax = asr_upper),
                       fill = "#56B4E9", alpha = 0.25) +
  ggplot2::geom_line(colour = "#0072B2", linewidth = 0.75) +
  ggplot2::geom_vline(xintercept = 2023.5, linetype = "22", linewidth = 0.55, colour = "#555555") +
  ggplot2::facet_wrap(~cause, scales = "free_y", nrow = 1) +
  ggplot2::labs(x = NULL, y = "WHO-standardized DALY rate\nper 100,000") +
  theme_pub()
p5b <- ggplot2::ggplot(g5, ggplot2::aes(year, daly_count_posterior_median / 1e6)) +
  ggplot2::geom_ribbon(ggplot2::aes(ymin = daly_count_lower / 1e6,
                                    ymax = daly_count_upper / 1e6),
                       fill = "#E69F00", alpha = 0.25) +
  ggplot2::geom_line(colour = "#D55E00", linewidth = 0.75) +
  ggplot2::geom_vline(xintercept = 2023.5, linetype = "22", linewidth = 0.55, colour = "#555555") +
  ggplot2::facet_wrap(~cause, scales = "free_y", nrow = 1) +
  ggplot2::labs(x = "Year", y = "DALYs (millions)") +
  theme_pub()
p5 <- p5a / p5b + patchwork::plot_annotation(tag_levels = "A") &
  ggplot2::theme(plot.tag = ggplot2::element_text(face = "bold", size = 9))
save_pub(p5, "gbd_fig5_bapc_projection_v13", height_mm = 150)

## Supplementary Figure S1: posterior mean-median stability -----------------
pS1 <- ggplot2::ggplot(g5, ggplot2::aes(year)) +
  ggplot2::geom_ribbon(ggplot2::aes(ymin = asr_lower, ymax = asr_upper),
                       fill = "#56B4E9", alpha = 0.22) +
  ggplot2::geom_line(ggplot2::aes(y = asr_posterior_median, colour = "Posterior median",
                                  linetype = "Posterior median"), linewidth = 0.75) +
  ggplot2::geom_line(ggplot2::aes(y = asr_posterior_mean, colour = "Posterior mean",
                                  linetype = "Posterior mean"), linewidth = 0.7) +
  ggplot2::geom_vline(xintercept = 2023.5, linetype = "13", linewidth = 0.5) +
  ggplot2::facet_wrap(~cause, scales = "free_y", nrow = 1) +
  ggplot2::scale_colour_manual(values = c("Posterior median" = "#0072B2", "Posterior mean" = "#D55E00")) +
  ggplot2::scale_linetype_manual(values = c("Posterior median" = "solid", "Posterior mean" = "22")) +
  ggplot2::labs(x = "Year", y = "WHO-standardized DALY rate per 100,000") +
  ggplot2::guides(
    colour = ggplot2::guide_legend(override.aes = list(linetype = c("22", "solid"))),
    linetype = "none"
  ) +
  theme_pub() + ggplot2::theme(legend.position = "top")
save_pub(pS1, "gbd_figS1_bapc_posterior_stability_v13", height_mm = 105)

## Supplementary Figure S2: age-period sensitivity --------------------------
sens <- data.table::fread("outputs/tables/gbd_age_period_sensitivity_projection_v13.csv")
sens[, cause := factor(cause, levels = cause_levels)]
bapc_future <- g5[year >= 2024, .(cause, year, value = asr_posterior_median)]
bapc_future[, model := "Primary BAPC"]
sens_plot <- sens[, .(cause, year, value = asr_median)]
sens_plot[, model := "Age-period sensitivity"]
s2 <- data.table::rbindlist(list(bapc_future, sens_plot))
pS2 <- ggplot2::ggplot(s2, ggplot2::aes(year, value, colour = model, linetype = model)) +
  ggplot2::geom_line(linewidth = 0.75) +
  ggplot2::facet_wrap(~cause, scales = "free_y", nrow = 1) +
  ggplot2::scale_colour_manual(values = c("Primary BAPC" = "#0072B2",
                                          "Age-period sensitivity" = "#D55E00")) +
  ggplot2::scale_linetype_manual(values = c("Primary BAPC" = "solid",
                                            "Age-period sensitivity" = "22")) +
  ggplot2::labs(x = "Year", y = "WHO-standardized DALY rate per 100,000") +
  theme_pub() + ggplot2::theme(legend.position = "top")
save_pub(pS2, "gbd_figS2_projection_model_sensitivity_v13", height_mm = 105)

## Supplementary Figure S3: temporal hindcast -------------------------------
hind <- data.table::fread("outputs/tables/gbd_bapc_hindcast_2014_2023_v13.csv")
hind[, cause := factor(cause, levels = cause_levels)]
pS3 <- ggplot2::ggplot(hind, ggplot2::aes(year, asr_median)) +
  ggplot2::geom_ribbon(ggplot2::aes(ymin = asr_lower, ymax = asr_upper),
                       fill = "#56B4E9", alpha = 0.25) +
  ggplot2::geom_line(ggplot2::aes(colour = "BAPC hindcast", linetype = "BAPC hindcast"),
                     linewidth = 0.75) +
  ggplot2::geom_point(ggplot2::aes(y = observed_who_asr, shape = "Held-out GBD estimate"),
                      colour = "#000000", fill = "white", size = 1.8, stroke = 0.55) +
  ggplot2::facet_wrap(~cause, scales = "free_y", nrow = 1) +
  ggplot2::scale_colour_manual(values = c("BAPC hindcast" = "#0072B2")) +
  ggplot2::scale_linetype_manual(values = c("BAPC hindcast" = "solid")) +
  ggplot2::scale_shape_manual(values = c("Held-out GBD estimate" = 21)) +
  ggplot2::labs(x = "Held-out year", y = "WHO-standardized DALY rate per 100,000") +
  ggplot2::guides(linetype = "none") +
  theme_pub() + ggplot2::theme(legend.position = "top")
save_pub(pS3, "gbd_figS3_bapc_hindcast_2014_2023_v13", height_mm = 105)

manifest <- data.frame(
  figure = c(paste0("Figure ", 1:5), paste0("Figure S", 1:3)),
  stem = c("gbd_fig1_asr_trends_dalys_v13",
           "gbd_fig2_age_sex_daly_pattern_2023_v13",
           "gbd_fig3_das_gupta_decomposition_v13",
           "gbd_fig4_apc_auxiliary_spline_rates_v13",
           "gbd_fig5_bapc_projection_v13",
           "gbd_figS1_bapc_posterior_stability_v13",
           "gbd_figS2_projection_model_sensitivity_v13",
           "gbd_figS3_bapc_hindcast_2014_2023_v13"),
  width_mm = 180,
  dpi = 300,
  colour_space = "RGB",
  pdf = TRUE,
  tiff = TRUE
)
manifest$png_preview <- TRUE
data.table::fwrite(manifest, "outputs/tables/frontiers_submission_figure_manifest_v13.csv")

cat("Exported eight v13 figure pairs (TIFF + PDF).\n")
