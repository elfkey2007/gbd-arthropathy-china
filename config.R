cfg <- list(
  seed = 20260716,
  paths = list(
    gbd_all_age_file = "data/input/gbd_china.csv",
    gbd_age_specific_file = "data/input/gbd_china_agespecific.csv",
    gbd_risk_file = "data/input/gbd_china_risk.csv",
    gbd_population_dir = "data/input/GBD_population_2023",
    wpp_dir = "data/input/WPP2024",
    historical_population_cache = "data/derived/pop_china_1990_2023.csv",
    future_population_medium = "data/derived/pop_future_china_2024_2050.csv",
    future_population_scenarios = "data/derived/pop_future_china_wpp2024_scenarios.csv"
  ),
  gbd_ids = list(
    location = list(china = 6L),
    measure = list(
      deaths = 1L, dalys = 2L, ylds = 3L, prevalence = 5L,
      incidence = 6L, population = 44L
    ),
    metric = list(number = 1L, rate = 3L),
    age = list(all_ages = 22L, age_std = 27L, modeled = 6:21),
    sex = list(male = 1L, female = 2L, both = 3L),
    cause = list(
      rheumatoid_arthritis = 627L,
      osteoarthritis = 628L,
      gout = 632L
    ),
    rei = list(high_bmi = 108L, impaired_kidney = 341L)
  )
)
