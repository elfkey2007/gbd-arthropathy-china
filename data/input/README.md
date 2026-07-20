# Input data

The repository does not redistribute source data. Place authorised aggregate
exports in this directory using the paths defined in `config.R`.

Required GBD 2023 files:

| Path | Required fields |
|---|---|
| `gbd_china.csv` | `measure_id`, `metric_id`, `location_id`, `sex_id`, `age_id`, `cause_id`, `year`, `val`, `lower`, `upper` |
| `gbd_china_agespecific.csv` | the same fields plus `age_name` |
| `gbd_china_risk.csv` | the same fields plus `rei_id` |
| `GBD_population_2023/*.csv` | `measure_id`, `metric_id`, `location_id`, `sex_id`, `age_id`, `year`, `val` |

Required UN WPP 2024 files are the three sex-specific POP/02 workbooks placed
under `WPP2024/`. The scripts read the low, medium, and high variant sheets and
select China using `ISO3 = CHN` or location code 156.

Access and use of GBD and WPP source files remain subject to their respective
providers' terms. No individual-level records are used by this analysis.
