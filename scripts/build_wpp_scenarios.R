if (!exists("cfg", inherits = FALSE)) source("R/00_setup.R", echo = FALSE)

wpp_dir <- cfg$paths$wpp_dir
wpp_files <- list.files(wpp_dir, pattern = "\\.xlsx$", full.names = TRUE)
if (!length(wpp_files)) stop("No WPP 2024 workbooks found in ", wpp_dir)

file_to_sex <- function(path) {
  nm <- basename(path)
  if (grepl("BOTH_SEXES", nm, ignore.case = TRUE)) return(3L)
  if (grepl("FEMALE", nm, ignore.case = TRUE)) return(2L)
  if (grepl("MALE", nm, ignore.case = TRUE)) return(1L)
  NA_integer_
}

wpp_files <- wpp_files[!is.na(vapply(wpp_files, file_to_sex, integer(1)))]
if (length(wpp_files) != 3L) stop("Expected three WPP sex-specific workbooks.")

age_map <- data.frame(
  age_label = c("5-9", "10-14", "15-19", "20-24", "25-29", "30-34", "35-39", "40-44",
                "45-49", "50-54", "55-59", "60-64", "65-69", "70-74", "75-79"),
  age_id = 6:20
)
age_80_plus <- c("80-84", "85-89", "90-94", "95-99", "100+")
scenario_sheets <- c(low = "Low variant", medium = "Medium variant", high = "High variant")

read_scenario <- function(path, scenario, sheet) {
  sex_id <- file_to_sex(path)
  x <- as.data.frame(readxl::read_excel(path, sheet = sheet, skip = 16,
                                        .name_repair = "minimal"))
  names(x) <- trimws(names(x))
  year_col <- names(x)[tolower(names(x)) == "year"][1]
  iso_col <- grep("ISO3", names(x), value = TRUE)[1]
  loc_col <- grep("^Location code$", names(x), value = TRUE)[1]
  area_col <- grep("Region, subregion, country", names(x), value = TRUE)[1]
  if (is.na(year_col)) stop("WPP workbook lacks Year: ", basename(path), " / ", sheet)

  year <- suppressWarnings(as.integer(x[[year_col]]))
  keep <- x[year %in% 2024:2050, , drop = FALSE]
  if (!is.na(iso_col)) keep <- keep[trimws(as.character(keep[[iso_col]])) %in% "CHN", , drop = FALSE]
  if (!nrow(keep) && !is.na(loc_col)) {
    keep <- x[year %in% 2024:2050 & suppressWarnings(as.integer(x[[loc_col]])) == 156L, , drop = FALSE]
  }
  if (!nrow(keep) && !is.na(area_col)) {
    keep <- x[year %in% 2024:2050 & trimws(as.character(x[[area_col]])) == "China", , drop = FALSE]
  }
  if (!nrow(keep)) stop("No China rows in ", basename(path), " / ", sheet)

  needed <- c(age_map$age_label, age_80_plus)
  absent <- setdiff(needed, names(keep))
  if (length(absent)) stop("Missing WPP age columns: ", paste(absent, collapse = ", "))

  data.table::rbindlist(lapply(seq_len(nrow(keep)), function(i) {
    row <- keep[i, , drop = FALSE]
    young <- data.frame(
      location_id = 6L,
      year = as.integer(row[[year_col]]),
      sex_id = sex_id,
      age_id = age_map$age_id,
      population = as.numeric(unlist(row[1, age_map$age_label], use.names = FALSE)) * 1000,
      scenario = scenario,
      source_file = basename(path),
      source_sheet = sheet
    )
    old <- data.frame(
      location_id = 6L,
      year = as.integer(row[[year_col]]),
      sex_id = sex_id,
      age_id = 21L,
      population = sum(as.numeric(unlist(row[1, age_80_plus], use.names = FALSE)), na.rm = TRUE) * 1000,
      scenario = scenario,
      source_file = basename(path),
      source_sheet = sheet
    )
    rbind(young, old)
  }))
}

future <- data.table::rbindlist(lapply(wpp_files, function(path) {
  data.table::rbindlist(Map(
    function(scenario, sheet) read_scenario(path, scenario, sheet),
    names(scenario_sheets), unname(scenario_sheets)
  ))
}))

future <- future[, .(
  population = sum(population, na.rm = TRUE),
  source_file = paste(unique(source_file), collapse = ";"),
  source_sheet = paste(unique(source_sheet), collapse = ";")
), by = .(location_id, year, sex_id, age_id, scenario)]
data.table::setorder(future, scenario, year, sex_id, age_id)

expected <- data.table::CJ(
  location_id = 6L,
  year = 2024:2050,
  sex_id = c(1L, 2L, 3L),
  age_id = 6:21,
  scenario = names(scenario_sheets)
)
qc <- merge(expected, future,
            by = c("location_id", "year", "sex_id", "age_id", "scenario"), all.x = TRUE)
if (any(!is.finite(qc$population) | qc$population <= 0)) {
  stop("WPP scenario population has invalid cells: ",
       sum(!is.finite(qc$population) | qc$population <= 0))
}

out_path <- cfg$paths$future_population_scenarios
data.table::fwrite(future, out_path)

summary <- future[, .(
  total_population_age5plus = sum(population),
  population_age80plus = sum(population[age_id == 21])
), by = .(scenario, sex_id, year)]
data.table::fwrite(summary, "outputs/tables/wpp2024_scenario_population_summary_v12.csv")
