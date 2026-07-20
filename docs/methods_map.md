# Analysis map

1. `scripts/build_population_denominators.R` filters annual GBD 2023 China
   population data and aligns UN WPP 2024 medium-variant projections to GBD
   five-year age groups.
2. `scripts/build_wpp_scenarios.R` prepares low, medium, and high WPP variants.
3. `R/trends.R` estimates 1990-2023 AAPCs with one log-linear model of the
   age-standardized rate for each disease, measure, and sex.
4. `R/decomposition.R` applies an additive Das Gupta decomposition to changes
   in counts.
5. `R/apc.R` uses `Epi::apc.fit` for the APC model and reports net and local
   drift from age-adjusted and age-specific quasi-Poisson slopes.
6. `scripts/project_bapc.R` fits RW2 Bayesian age-period-cohort models with
   BAPC and INLA, propagates joint posterior draws, and performs a 2014-2023
   temporal hindcast.
7. `scripts/projection_sensitivity.R` compares the primary projection with an
   age-factor plus linear-period quasi-Poisson model.
8. `R/attribution.R` produces the risk-attributable DALY summaries.
9. `scripts/audit_standardization.R` checks the full WHO 2000-2025 standard
   population bridge.
10. `scripts/create_figures.R` exports every final figure as TIFF and PDF.

All disease, measure, metric, sex, age, risk, and location filters use numeric
GBD identifiers from `config.R`; translated name fields are not used for
selection.
