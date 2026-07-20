options(stringsAsFactors = FALSE)

required_packages <- c(
  "data.table", "ggplot2", "tidyr", "Epi", "INLA", "BAPC",
  "readxl", "MASS", "patchwork", "ragg", "scales"
)
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages)) {
  stop("Missing required R packages: ", paste(missing_packages, collapse = ", "))
}

source("config.R", local = FALSE)
set.seed(cfg$seed)

dir.create("data/derived", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("reports", recursive = TRUE, showWarnings = FALSE)

read_any <- function(path) {
  if (!file.exists(path)) stop("Missing input file: ", path)
  data.table::fread(path)
}

save_tab <- function(x, name) {
  data.table::fwrite(data.table::as.data.table(x), file.path("outputs/tables", name))
}

save_gg <- function(plot, name, width = 7, height = 5) {
  ggplot2::ggsave(file.path("outputs/figures", paste0(name, ".tiff")), plot,
                  width = width, height = height, dpi = 300,
                  device = "tiff", compression = "lzw")
  ggplot2::ggsave(file.path("outputs/figures", paste0(name, ".pdf")), plot,
                  width = width, height = height)
}
