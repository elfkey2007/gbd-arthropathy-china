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

## Fixed analysis choices

- Historical denominators are annual GBD 2023 population cells for China;
  projections use UN WPP 2024 cells. No population interpolation or
  carry-forward is allowed.
- WPP low, medium, and high fertility variants are demographic scenarios, not
  uncertainty limits. The medium variant is used for the primary projection.
- The primary BAPC fit uses 2,000 joint INLA posterior samples per cause; the
  2014-2023 hindcast uses 1,000. Aggregate intervals are empirical posterior
  quantiles rather than sums of age-specific marginal limits.
- Rounded GBD DALY estimates enter BAPC as Poisson pseudo-counts. Projection
  intervals are conditional on these inputs and do not propagate original GBD
  draw-level uncertainty.
- WHO 2000-2025 standardization retains the 0-4 weight with a structural-zero
  rate because the cause-age extract begins at age 5. Ages 5+ are not
  renormalized.
- The age-period sensitivity model is a quasi-Poisson model fitted to
  2009-2023 data with 2,000 multivariate-normal coefficient draws.

Model settings and checks are written as CSV files under `outputs/tables`.
These structured files, rather than generated narrative reports, are the audit
record for a run.
