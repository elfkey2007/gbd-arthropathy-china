if (!exists("cfg", inherits = FALSE)) source("R/00_setup.R", echo = FALSE)

read_gbd_age <- function() {
  g <- data.table::fread(cfg$paths$gbd_age_specific_file)
  req <- c("measure_id", "location_id", "sex_id", "age_id", "age_name", "cause_id",
           "metric_id", "year", "val")
  if (!all(req %in% names(g))) stop("GBD age-specific file lacks required schema.")
  g
}

read_gbd_population <- function(age_ids = NULL, years = NULL, sex_ids = NULL,
                                carry_forward_future = FALSE,
                                interpolate_missing = FALSE) {
  if (isTRUE(carry_forward_future) || isTRUE(interpolate_missing)) {
    stop("Population interpolation/carry-forward fallback is disabled. ",
         "Run scripts/build_population_denominators.R and use real denominators.")
  }

  hist_path <- cfg$paths$historical_population_cache
  future_path <- cfg$paths$future_population_medium
  if (!file.exists(hist_path)) {
    stop("Missing historical population cache: ", hist_path,
         ". Run scripts/build_population_denominators.R first.")
  }

  pop <- data.table::fread(hist_path)
  if (!is.null(years) && any(years > max(pop$year, na.rm = TRUE))) {
    if (!file.exists(future_path)) {
      stop("Projection years requested but future population file is missing: ", future_path)
    }
    pop <- data.table::rbindlist(list(pop, data.table::fread(future_path)), fill = TRUE)
  }

  if (!is.null(age_ids)) pop <- pop[age_id %in% age_ids]
  if (!is.null(years)) pop <- pop[year %in% years]
  if (!is.null(sex_ids)) pop <- pop[sex_id %in% sex_ids]
  pop <- pop[, .(population = sum(population, na.rm = TRUE)),
             by = .(location_id, sex_id, age_id, year)]

  if (!nrow(pop)) stop("No population rows after filtering.")
  if (!is.null(years) && !is.null(age_ids) && !is.null(sex_ids)) {
    grid <- data.table::CJ(location_id = 6L, sex_id = sex_ids, age_id = age_ids, year = years)
    chk <- merge(grid, pop, by = c("location_id", "sex_id", "age_id", "year"), all.x = TRUE)
    if (any(!is.finite(chk$population) | chk$population <= 0)) {
      bad <- chk[!is.finite(population) | population <= 0]
      stop("Population cache lacks requested real denominators for ", nrow(bad), " cells.")
    }
  }
  pop[, .(sex_id, age_id, year, population)]
}

gbd_age_mid <- function(x) {
  x <- as.character(x)
  lower <- suppressWarnings(as.numeric(sub(".*?([0-9]+).*", "\\1", x)))
  open_upper <- grepl("^\\s*(>=|>|80\\+|95\\+|100\\+)", x) | grepl("\\+", x)
  lower + ifelse(open_upper, 2.5, 2.5)
}

gbd_first_nonmissing <- function(x) {
  y <- x[!is.na(x) & x != ""]
  if (length(y)) y[1] else NA
}

gbd_format_ui <- function(val, lo = NA_real_, hi = NA_real_, digits = 1) {
  ifelse(
    is.finite(val),
    ifelse(
      is.finite(lo) & is.finite(hi),
      paste0(format(round(val, digits), nsmall = digits), " (",
             format(round(lo, digits), nsmall = digits), ", ",
             format(round(hi, digits), nsmall = digits), ")"),
      format(round(val, digits), nsmall = digits)
    ),
    NA_character_
  )
}
