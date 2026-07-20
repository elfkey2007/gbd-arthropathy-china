options(stringsAsFactors = FALSE)

steps <- c(
  "R/00_setup.R",
  "scripts/build_population_denominators.R",
  "scripts/build_wpp_scenarios.R",
  "R/helpers.R",
  "R/trends.R",
  "R/decomposition.R",
  "R/apc.R",
  "scripts/project_bapc.R",
  "scripts/projection_sensitivity.R",
  "R/attribution.R",
  "scripts/audit_standardization.R",
  "scripts/create_figures.R"
)

status <- data.frame(step = steps, status = NA_character_, message = NA_character_)
for (i in seq_along(steps)) {
  step <- steps[[i]]
  result <- tryCatch({
    source(step, echo = FALSE, local = FALSE)
    list(status = "OK", message = "")
  }, error = function(e) {
    list(status = "FAILED", message = conditionMessage(e))
  })
  status$status[[i]] <- result$status
  status$message[[i]] <- result$message
  data.table::fwrite(status, "outputs/tables/execution_status.csv")
  if (result$status != "OK") stop("Analysis stopped at ", step, ": ", result$message)
}

writeLines(capture.output(sessionInfo()), "reports/session_info_analysis.txt")
cat("Analysis completed successfully.\n")
