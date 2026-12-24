# Build the document-term matrix and run the timing experiments for chapter 14.
#
# Run from the root of the guide's repository, on an otherwise idle machine
# so the timings are not disturbed by other work:
#
#   Rscript scripts/scaling-prepare.R
#
# Writes two files to results/:
#   scaling-dtm.rds      the document-term matrix of all awards from 2013 to
#                        2023, which scripts/scaling-sweep.R fits
#   scaling-timing.rds   how long the matrix took to build, and how fitting
#                        time and model size change with threads and with k

suppressPackageStartupMessages({
  library(tidyverse)
  library(tidylda)
})

source("R/helpers.R")
source("R/sbir-dtm.R")

dir.create("results", showWarnings = FALSE)

sbir <- load_sbir(sample = FALSE) |>
  filter(award_year >= 2013)

build_seconds <- system.time(dtm <- sbir_dtm(sbir))[["elapsed"]]

saveRDS(dtm, "results/scaling-dtm.rds")

# The power-law prior used throughout chapter 14: each word's share of eta
# follows its share of the corpus, with the same total as a flat eta of 0.05
power_law_eta <- function(dtm) {
  frequency <- Matrix::colSums(dtm)
  0.05 * ncol(dtm) * frequency / sum(frequency)
}

eta <- power_law_eta(dtm)

time_fit <- function(k, threads) {
  seconds <- system.time(
    model <- tidylda(
      dtm, k = k, iterations = 100, alpha = 1, eta = eta,
      threads = threads, verbose = FALSE
    )
  )[["elapsed"]]

  tibble(
    k = k,
    threads = threads,
    seconds = seconds,
    size_mb = as.numeric(object.size(model)) / 1e6
  )
}

set.seed(1)

thread_timing <- map_dfr(c(1, 2, 4, 8, 16), \(n) time_fit(k = 50, threads = n))

set.seed(1)

k_timing <- map_dfr(c(25, 50, 100, 200, 300, 500), \(k) time_fit(k = k, threads = 8))

saveRDS(
  list(
    corpus = tibble(
      awards = nrow(dtm),
      terms = ncol(dtm),
      tokens = sum(dtm),
      build_seconds = build_seconds
    ),
    threads = thread_timing,
    k = k_timing
  ),
  "results/scaling-timing.rds"
)
