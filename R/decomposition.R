if (!exists("read_gbd_age", inherits = FALSE)) source("R/helpers.R", echo = FALSE)

ids <- cfg$gbd_ids
g <- read_gbd_age()

z <- data.table::as.data.table(g)
z <- z[
  location_id == 6 &
    metric_id == ids$metric$number &
    measure_id %in% c(ids$measure$deaths, ids$measure$dalys, ids$measure$prevalence) &
    cause_id %in% unlist(ids$cause) &
    sex_id %in% c(ids$sex$male, ids$sex$female, ids$sex$both) &
    !(age_id %in% c(ids$age$all_ages, ids$age$age_std))
]
if (!nrow(z)) stop("No age-specific count rows matched the configured GBD IDs.")

years <- range(z$year, na.rm = TRUE)
pop <- read_gbd_population(age_ids = unique(z$age_id), years = years, sex_ids = unique(z$sex_id))
z <- z[year %in% years]
z <- merge(z, pop, by = c("sex_id", "age_id", "year"), all.x = TRUE)
if (any(!is.finite(z$population) | z$population <= 0)) {
  stop("Population denominators are missing for some age, sex, and year cells.")
}

label_cols <- intersect(c("measure_name", "cause_name", "sex_name", "age_name"), names(z))
keep <- c("measure_id", "cause_id", "sex_id", "age_id", "year", "val", "population", label_cols)
z <- z[, ..keep]

decompose_one <- function(d) {
  d0 <- d[year == years[1], .(age_id, count0 = val, pop0 = population)]
  d1 <- d[year == years[2], .(age_id, count1 = val, pop1 = population)]
  m <- merge(d0, d1, by = "age_id")
  if (nrow(m) < 2) return(NULL)
  if (any(!is.finite(m$count0 + m$count1 + m$pop0 + m$pop1))) return(NULL)
  n0 <- sum(m$count0, na.rm = TRUE)
  n1 <- sum(m$count1, na.rm = TRUE)
  rate0 <- m$count0 / m$pop0
  total_pop0 <- sum(m$pop0, na.rm = TRUE)
  total_pop1 <- sum(m$pop1, na.rm = TRUE)
  growth_scaled <- sum((total_pop1 * m$pop0 / total_pop0) * rate0, na.rm = TRUE)
  aging_scaled <- sum(m$pop1 * rate0, na.rm = TRUE)
  data.frame(
    year_start = years[1],
    year_end = years[2],
    count_start = n0,
    count_end = n1,
    total_change = n1 - n0,
    population_growth = growth_scaled - n0,
    population_aging = aging_scaled - growth_scaled,
    epidemiological_change = n1 - aging_scaled,
    check_sum = (growth_scaled - n0) + (aging_scaled - growth_scaled) + (n1 - aging_scaled)
  )
}

groups <- z[, .(
  measure_name = if ("measure_name" %in% names(.SD)) .SD$measure_name[which(!is.na(.SD$measure_name))[1]] else NA_character_,
  cause_name = if ("cause_name" %in% names(.SD)) .SD$cause_name[which(!is.na(.SD$cause_name))[1]] else NA_character_,
  sex_name = if ("sex_name" %in% names(.SD)) .SD$sex_name[which(!is.na(.SD$sex_name))[1]] else NA_character_
), by = .(measure_id, cause_id, sex_id)]

out <- do.call(rbind, lapply(seq_len(nrow(groups)), function(i) {
  key <- groups[i]
  d <- z[measure_id == key$measure_id & cause_id == key$cause_id & sex_id == key$sex_id]
  ans <- decompose_one(d)
  if (is.null(ans)) return(NULL)
  cbind(as.data.frame(key), ans)
}))
if (is.null(out) || !nrow(out)) stop("The decomposition produced no estimates.")

save_tab(out, "gbd_G2_decomposition.csv")

plot_df <- out[out$measure_id == ids$measure$dalys & out$sex_id == ids$sex$both, ]
if (nrow(plot_df)) {
  plot_long <- tidyr::pivot_longer(
    plot_df,
    cols = c("population_growth", "population_aging", "epidemiological_change"),
    names_to = "component",
    values_to = "contribution"
  )
  p <- ggplot2::ggplot(plot_long, ggplot2::aes(x = cause_name, y = contribution, fill = component)) +
    ggplot2::geom_col() +
    ggplot2::coord_flip() +
    ggplot2::labs(x = NULL, y = "Change in DALYs", fill = NULL) +
    ggplot2::theme_minimal(base_size = 11)
  save_gg(p, "gbd_G2_das_gupta_dalys", width = 7, height = 4.5)
}
