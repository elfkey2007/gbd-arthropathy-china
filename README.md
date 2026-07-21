# Selected arthropathy burden in China: reproducible analysis

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.21452401.svg)](https://doi.org/10.5281/zenodo.21452401)

This repository contains the analysis code for a GBD 2023 study of rheumatoid
arthritis, osteoarthritis, and gout in China from 1990 to 2023, with projections
to 2050. It includes trend estimation, age-sex patterns, Das Gupta
decomposition, age-period-cohort analysis, risk attribution, Bayesian
projection, hindcast validation, sensitivity analysis, and publication figure
export.

## Data

Source data are not included. The analysis uses aggregate GBD 2023 exports and
United Nations World Population Prospects 2024 workbooks. See
`data/input/README.md` for the required files and schemas, then edit
`config.R` if the local filenames differ. `config.yml` is a language-neutral
mirror of the same default paths and numeric identifier map.

## Software

The locked analysis session used R 4.6.0, data.table 1.18.4, ggplot2 4.0.3,
Epi 2.65, INLA 25.10.19, BAPC 0.0.37, haven 2.5.5, readxl 1.5.0, ragg 1.5.2,
and patchwork 1.3.2. Exact session metadata are archived in
`environment/session_info_analysis.txt`.

Install the required packages from CRAN and the official INLA repository. BAPC
must be installed from its official distribution source. The code intentionally
stops when a required package or input is unavailable; no synthetic or fallback
analysis is used.

## Run

From the repository root:

```r
source("run_analysis.R")
```

The primary BAPC run uses 2,000 joint posterior draws and the temporal hindcast
uses 1,000. These can be increased with the `BAPC_POSTERIOR_DRAWS` and
`BAPC_HINDCAST_DRAWS` environment variables. Outputs are written to
`outputs/tables`, `outputs/figures`, and `reports`. Final figures are exported
as 300 dpi LZW-compressed TIFF and vector PDF files.

The exact `v1.0.0` analysis release is permanently archived in Zenodo at
[doi:10.5281/zenodo.21452401](https://doi.org/10.5281/zenodo.21452401).

## Reproducibility notes

- GBD records are selected by numeric identifiers defined in `config.R`.
- Historical denominators use annual GBD 2023 population cells for China.
- Future denominators use UN WPP 2024 age- and sex-specific population cells.
- The reported AAPC is a single log-linear trend estimate, not joinpoint analysis.
- The APC implementation uses `Epi::apc.fit`; drift estimates use explicit
  quasi-Poisson slopes with population offsets.
- Projection intervals are empirical quantiles of joint INLA posterior samples.
- The full WHO World Standard Population 2000-2025 denominator is retained;
  the 0-4 disease rate is structurally zero because the available cause-age
  extract begins at age 5.

## License and contact

Code is released under the MIT License. Source datasets retain their original
terms of use. Contact: Jiali Yu, Central Theater Command General Hospital,
Wuhan, China; `jiali_jlyu@126.com`; ORCID:
[`0009-0000-9547-7642`](https://orcid.org/0009-0000-9547-7642).
