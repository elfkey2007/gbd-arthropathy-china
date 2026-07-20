options(stringsAsFactors = FALSE)

source("R/00_setup.R", echo = FALSE)

required <- c("data.table", "readxl")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Missing packages: ", paste(missing, collapse = ", "))

dir.create("data/derived", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)
dir.create("reports", recursive = TRUE, showWarnings = FALSE)

gbd_pop_dir <- cfg$paths$gbd_population_dir
if (!dir.exists(gbd_pop_dir)) {
  stop("Cannot find configured GBD population directory: ", gbd_pop_dir)
}

pop_files <- list.files(gbd_pop_dir, pattern = "^IHME-GBD_2023_DATA-a31d9d8d-.*\\.csv$",
                        full.names = TRUE)
if (!length(pop_files)) stop("No GBD population CSV files found in ", gbd_pop_dir)

read_pop_file <- function(f) {
  x <- data.table::fread(
    f,
    select = c("measure_id", "metric_id", "location_id", "sex_id", "age_id", "year", "val")
  )
  x <- x[
    measure_id == 44 & metric_id == 1 & location_id == 6 &
      age_id %in% 6:21 & sex_id %in% c(1, 2, 3)
  ]
  if (!nrow(x)) return(NULL)
  x[, source_file := basename(f)]
  x
}

hist_raw <- data.table::rbindlist(lapply(pop_files, read_pop_file), fill = TRUE)
if (!nrow(hist_raw)) stop("No China historical population rows matched expected GBD ids.")

hist_pop <- hist_raw[, .(population = sum(val, na.rm = TRUE)),
                     by = .(location_id, year, sex_id, age_id)]
data.table::setorder(hist_pop, year, sex_id, age_id)

expected_hist <- data.table::CJ(
  location_id = 6L,
  year = 1990:2023,
  sex_id = c(1L, 2L, 3L),
  age_id = 6:21
)
hist_check <- merge(expected_hist, hist_pop,
                    by = c("location_id", "year", "sex_id", "age_id"), all.x = TRUE)
if (any(!is.finite(hist_check$population) | hist_check$population <= 0)) {
  bad <- hist_check[!is.finite(population) | population <= 0]
  stop("Historical population has missing/invalid cells: ", nrow(bad))
}

data.table::fwrite(hist_pop, cfg$paths$historical_population_cache)

hist_file_qc <- hist_raw[, .(
  rows = .N,
  min_year = min(year),
  max_year = max(year),
  n_year = data.table::uniqueN(year),
  n_sex = data.table::uniqueN(sex_id),
  n_age = data.table::uniqueN(age_id)
), by = source_file]
data.table::fwrite(hist_file_qc, "outputs/tables/pop_china_1990_2023_source_file_qc.csv")

wpp_dir <- cfg$paths$wpp_dir
if (!dir.exists(wpp_dir)) stop("Cannot find WPP directory: ", wpp_dir)
wpp_files <- list.files(wpp_dir, pattern = "\\.xlsx$", full.names = TRUE)
if (!length(wpp_files)) stop("No WPP xlsx files found in ", wpp_dir)

file_to_sex <- function(f) {
  nm <- basename(f)
  if (grepl("BOTH_SEXES", nm, ignore.case = TRUE)) return(3L)
  if (grepl("MALE", nm, ignore.case = TRUE) && !grepl("FEMALE", nm, ignore.case = TRUE)) return(1L)
  if (grepl("FEMALE", nm, ignore.case = TRUE)) return(2L)
  NA_integer_
}

wpp_files <- wpp_files[!is.na(vapply(wpp_files, file_to_sex, integer(1)))]
if (length(wpp_files) < 3) stop("Expected WPP both/male/female xlsx files, found ", length(wpp_files))

age_map <- data.frame(
  age_label = c("5-9", "10-14", "15-19", "20-24", "25-29", "30-34", "35-39", "40-44",
                "45-49", "50-54", "55-59", "60-64", "65-69", "70-74", "75-79"),
  age_id = 6:20,
  stringsAsFactors = FALSE
)
age_80_plus <- c("80-84", "85-89", "90-94", "95-99", "100+")

read_wpp_one <- function(f) {
  sex_id <- file_to_sex(f)
  x <- as.data.frame(readxl::read_excel(f, sheet = "Medium variant", skip = 16,
                                        .name_repair = "minimal"))
  names(x) <- trimws(names(x))
  year_col <- names(x)[tolower(names(x)) == "year"][1]
  iso_col <- grep("ISO3", names(x), value = TRUE)[1]
  loc_col <- grep("^Location code$", names(x), value = TRUE)[1]
  area_col <- grep("Region, subregion, country", names(x), value = TRUE)[1]
  if (is.na(year_col)) stop("WPP file lacks Year column: ", basename(f))

  yr <- suppressWarnings(as.integer(x[[year_col]]))
  base_keep <- yr %in% 2024:2050
  keep <- x[base_keep, , drop = FALSE]
  if (!is.na(iso_col)) {
    keep <- keep[trimws(as.character(keep[[iso_col]])) %in% "CHN", , drop = FALSE]
  }
  if (!nrow(keep) && !is.na(loc_col)) {
    keep <- x[base_keep & suppressWarnings(as.integer(x[[loc_col]])) %in% 156L, , drop = FALSE]
  }
  if (!nrow(keep) && !is.na(area_col)) {
    keep <- x[base_keep & trimws(as.character(x[[area_col]])) %in% "China", , drop = FALSE]
  }
  if (!nrow(keep)) stop("No China 2024-2050 rows found in WPP file: ", basename(f))

  missing_cols <- setdiff(c(age_map$age_label, age_80_plus), names(keep))
  if (length(missing_cols)) {
    stop("WPP file lacks expected age columns in ", basename(f), ": ",
         paste(missing_cols, collapse = ", "))
  }

  out <- data.table::rbindlist(lapply(seq_len(nrow(keep)), function(i) {
    row <- keep[i, , drop = FALSE]
    young <- data.frame(
      location_id = 6L,
      year = as.integer(row[[year_col]]),
      sex_id = sex_id,
      age_id = age_map$age_id,
      population = as.numeric(row[1, age_map$age_label]) * 1000,
      source_file = basename(f),
      stringsAsFactors = FALSE
    )
    old <- data.frame(
      location_id = 6L,
      year = as.integer(row[[year_col]]),
      sex_id = sex_id,
      age_id = 21L,
      population = sum(as.numeric(row[1, age_80_plus]), na.rm = TRUE) * 1000,
      source_file = basename(f),
      stringsAsFactors = FALSE
    )
    rbind(young, old)
  }), fill = TRUE)
  out
}

future_raw <- data.table::rbindlist(lapply(wpp_files, read_wpp_one), fill = TRUE)
future_pop <- future_raw[, .(population = sum(population, na.rm = TRUE)),
                         by = .(location_id, year, sex_id, age_id)]
data.table::setorder(future_pop, year, sex_id, age_id)

expected_future <- data.table::CJ(
  location_id = 6L,
  year = 2024:2050,
  sex_id = c(1L, 2L, 3L),
  age_id = 6:21
)
future_check <- merge(expected_future, future_pop,
                      by = c("location_id", "year", "sex_id", "age_id"), all.x = TRUE)
if (any(!is.finite(future_check$population) | future_check$population <= 0)) {
  bad <- future_check[!is.finite(population) | population <= 0]
  stop("Future population has missing/invalid cells: ", nrow(bad))
}

data.table::fwrite(future_pop, cfg$paths$future_population_medium)

bridge <- data.table::rbindlist(list(
  hist_pop[year == 2023, .(source = "GBD 2023", total_population = sum(population)), by = sex_id],
  future_pop[year == 2024, .(source = "WPP 2024 medium", total_population = sum(population)), by = sex_id]
))
bridge_wide <- data.table::dcast(bridge, sex_id ~ source, value.var = "total_population")
if (all(c("GBD 2023", "WPP 2024 medium") %in% names(bridge_wide))) {
  bridge_wide[, pct_change_2024_vs_2023 := (`WPP 2024 medium` / `GBD 2023` - 1) * 100]
}
data.table::fwrite(bridge_wide, "outputs/tables/pop_china_2023_2024_bridge_qc.csv")

overall_qc <- data.frame(
  item = c("historical_rows", "historical_years", "historical_source_files",
           "future_rows", "future_years", "future_source_files"),
  value = c(nrow(hist_pop), paste(range(hist_pop$year), collapse = "-"), length(unique(hist_raw$source_file)),
            nrow(future_pop), paste(range(future_pop$year), collapse = "-"), length(unique(future_raw$source_file)))
)
write.csv(overall_qc, "outputs/tables/population_denominator_v4_qc.csv", row.names = FALSE)

writeLines(c(
  "# Population denominator notes",
  "",
  "- Historical population: GBD 2023 population CSV files under the user-provided public aggregate folder.",
  "- Historical filter: location_id 6, measure_id 44, metric_id 1, sex_id 1/2/3, age_id 6:21, years 1990-2023.",
  "- Future population: United Nations World Population Prospects 2024 Excel files already downloaded by the user.",
  "- Future filter: China/CHN, medium variant, sex-specific files, years 2024-2050.",
  "- WPP age 80+ for GBD age_id 21 was computed as 80-84 + 85-89 + 90-94 + 95-99 + 100+.",
  "- WPP Excel units are thousands; all future populations were multiplied by 1000 to persons.",
  "- No interpolation or carry-forward population fallback is used."
), "reports/population_denominator_v4_notes.md")

cat("Wrote ", cfg$paths$historical_population_cache, "\n", sep = "")
cat("Wrote ", cfg$paths$future_population_medium, "\n", sep = "")
cat("Wrote population QC tables under outputs/tables\n")
