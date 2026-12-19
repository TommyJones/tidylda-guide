# Shared helpers for the guide. Chapters source this file with
# source(here::here("R/helpers.R")) or, from a chapter script, source("R/helpers.R").
#
# These helpers only load data and set a plotting theme. Every analysis step is
# written out in the chapters themselves.

# Data -------------------------------------------------------------------------

# URL of the GitHub Release that holds the full SBIR snapshot.
sbir_release_url <- paste0(
  "https://github.com/TommyJones/tidylda-guide/releases/download/data/",
  "sbir.rds"
)

#' Load the guide's SBIR awards data
#'
#' @param sample If TRUE (the default), the 5,000-award sample from 2019-2023
#'   that ships with the guide. If FALSE, every award from 1983 to 2023,
#'   downloaded from the guide's GitHub Release on first use (about 100 MB).
#' @param data_dir Where the data files live.
#' @return A tibble with one row per award.
load_sbir <- function(sample = TRUE, data_dir = "data") {
  if (sample) {
    return(readr::read_rds(file.path(data_dir, "sbir-sample.rds")))
  }

  path <- file.path(data_dir, "sbir.rds")

  if (!file.exists(path)) {
    message("Downloading the full SBIR snapshot to ", path)
    old <- options(timeout = max(600, getOption("timeout")))
    on.exit(options(old))
    utils::download.file(sbir_release_url, path, mode = "wb")
  }

  readr::read_rds(path)
}

# Plotting ---------------------------------------------------------------------

# Okabe-Ito: a qualitative palette that stays distinguishable for the common
# forms of color-vision deficiency. Use viridis scales for continuous values.
okabe_ito <- c(
  "#E69F00", "#56B4E9", "#009E73", "#F0E442",
  "#0072B2", "#D55E00", "#CC79A7", "#999999"
)

theme_guide <- function(base_size = 12) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(face = "bold", hjust = 0),
      plot.title.position = "plot"
    )
}

# Percent labels for log scales, without padding zeros: 0.001%, 0.1%, 1%
label_log_percent <- function(x) {
  paste0(format(x * 100, scientific = FALSE, drop0trailing = TRUE, trim = TRUE), "%")
}

# Distances --------------------------------------------------------------------

#' Hellinger distance between every row of one matrix and every row of another
#'
#' Chapter 5 introduces this function. Rows must be probability distributions
#' over the same outcomes, such as rows of beta from two models with the same
#' vocabulary.
#'
#' @param a,b Numeric matrices with the same number of columns.
#' @return A matrix with nrow(a) rows and nrow(b) columns.
hellinger_between <- function(a, b) {
  a <- sqrt(a)
  b <- sqrt(b)
  # rows of a against rows of b
  sqrt(pmax(outer(rowSums(a^2), rowSums(b^2), "+") - 2 * a %*% t(b), 0)) / sqrt(2)
}

# Precomputed results ------------------------------------------------------------

# Long fits (the yearly chains of chapter 10) are run once by scripts in
# scripts/ and their results attached to the guide's "results" GitHub Release.
results_release_url <- paste0(
  "https://github.com/TommyJones/tidylda-guide/releases/download/results/"
)

#' Load a precomputed result, downloading it on first use
#'
#' @param file The file name, such as "time-series-a0.8.rds".
#' @param results_dir Where results are kept locally.
#' @return The object stored in the file.
load_result <- function(file, results_dir = "results") {
  path <- file.path(results_dir, file)

  if (!file.exists(path)) {
    dir.create(results_dir, showWarnings = FALSE)
    message("Downloading ", file, " to ", results_dir)
    old <- options(timeout = max(600, getOption("timeout")))
    on.exit(options(old))
    utils::download.file(paste0(results_release_url, file), path, mode = "wb")
  }

  readr::read_rds(path)
}
