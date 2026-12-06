packages <- c("tidyverse", "lubridate", "forecast", "caret", "randomForest",
              "xgboost", "car", "imputeTS", "ggplot2")

missing_packages <- packages[!packages %in% rownames(installed.packages())]
if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}

invisible(lapply(packages, library, character.only = TRUE))

set.seed(42)

pal <- c(
  navy = "#1B2A6B",
  maroon = "#800020",
  olive = "#6B8E23",
  cyan = "#00A6B4",
  purple = "#6A1B9A",
  pink = "#E75480",
  yellow = "#E0A800",
  blue = "#1E6FD9",
  red = "#D62828",
  black = "#1A1A1A",
  cream = "#FFF8E7"
)

options(
  ggplot2.discrete.fill = unname(pal[c("navy", "maroon", "olive", "cyan", "purple", "pink", "yellow", "blue", "red")]),
  ggplot2.discrete.colour = unname(pal[c("navy", "maroon", "olive", "cyan", "purple", "pink", "yellow", "blue", "red")])
)

theme_set(
  theme_minimal(base_size = 12) +
    theme(
      plot.background = element_rect(fill = pal[["cream"]], colour = NA),
      panel.background = element_rect(fill = pal[["cream"]], colour = NA),
      panel.grid.major = element_line(colour = "#E8DCC0"),
      panel.grid.minor = element_blank(),
      plot.title = element_text(colour = pal[["navy"]], face = "bold"),
      strip.text = element_text(colour = pal[["maroon"]], face = "bold")
    )
)

dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

save_plot <- function(plot, name, width = 8, height = 5) {
  ggsave(file.path("outputs/figures", name), plot, width = width, height = height, dpi = 300)
  if (interactive()) print(plot)
}

save_table <- function(table, name) {
  write_csv(as_tibble(table), file.path("outputs/tables", name))
}

regression_metrics <- function(actual, predicted) {
  tibble(
    RMSE = sqrt(mean((actual - predicted)^2)),
    MAE = mean(abs(actual - predicted)),
    R2 = 1 - sum((actual - predicted)^2) / sum((actual - mean(actual))^2)
  )
}
