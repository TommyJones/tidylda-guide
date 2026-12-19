# Fit the yearly chain of models used in chapter 10.
#
# Run from the root of the guide's repository:
#
#   Rscript scripts/fit-time-series.R 0.8
#
# The argument is the prior weight. Chapter 10 uses chains at 0.4, 0.8, and
# 1.2. Each chain takes about half an hour with 6 threads, and the three can
# run at once on a machine with 18 or more cores.
#
# The full models are too large to keep (several gigabytes per chain), so this
# script keeps what the chapter needs from each year:
#   - the topic summary (prevalence, coherence, top terms)
#   - theta, as a matrix of awards by topics
#   - the 25 most probable terms of each topic, with beta
#   - each topic's Hellinger distance from its previous year
#   - R-squared
# and the last model in full. It writes results/time-series-a<weight>.rds.

suppressPackageStartupMessages({
  library(tidyverse)
  library(tidytext)
  library(tidylda)
})

source("R/helpers.R")
source("R/sbir-dtm.R")

args <- commandArgs(trailingOnly = TRUE)

prior_weight <- if (length(args) > 0) as.numeric(args[1]) else 0.8

threads <- 6

base_years <- 1983:1985

base_k <- 25

dir.create("results", showWarnings = FALSE)

# Data -------------------------------------------------------------------------

sbir <- load_sbir(sample = FALSE)

# Tokenize everything once, then build each period's matrix from its awards.
# Vocabulary pruning is done within each period, so each model sees only the
# terms that were in use when it was fitted.
term_counts <- sbir_term_counts(sbir)

award_years <- select(sbir, award_id, award_year)

period_dtm <- function(years, min_docs_word = 5, min_docs_bigram = 10) {
  counts <- term_counts |>
    semi_join(filter(award_years, award_year %in% years), by = "award_id")

  vocabulary <- counts |>
    count(term, name = "n_docs") |>
    filter(n_docs >= if_else(str_detect(term, " "), min_docs_bigram, min_docs_word))

  counts |>
    semi_join(vocabulary, by = "term") |>
    cast_sparse(award_id, term, n)
}

later_years <- setdiff(sort(unique(sbir$award_year)), base_years)

# Summaries kept from each model -------------------------------------------------

top_terms <- function(model, n = 25) {
  tidy(model, matrix = "beta") |>
    group_by(topic) |>
    slice_max(beta, n = n, with_ties = FALSE) |>
    ungroup()
}

# Hellinger distance between each topic and its version in the previous model.
# The previous model has no probability on words added this year, so it gets
# zeros there.
topic_drift <- function(previous, current) {
  k <- nrow(previous$beta)
  before <- matrix(
    0,
    k,
    ncol(current$beta),
    dimnames = list(NULL, colnames(current$beta))
  )
  before[, colnames(previous$beta)] <- previous$beta
  after <- current$beta[seq_len(k), , drop = FALSE]
  tibble(
    topic = seq_len(k),
    drift = sqrt(rowSums((sqrt(before) - sqrt(after))^2)) / sqrt(2)
  )
}

keep <- function(model, year, drift = NULL) {
  list(
    year = year,
    summary = model$summary,
    theta = model$theta,
    top_terms = top_terms(model),
    drift = drift,
    r2 = model$r2,
    vocabulary_size = ncol(model$beta),
    alpha = model$alpha
  )
}

# The chain --------------------------------------------------------------------

started <- Sys.time()

set.seed(1983)

model <- tidylda(
  data = period_dtm(base_years),
  k = base_k,
  iterations = 1000,
  burnin = 800,
  calc_r2 = TRUE,
  threads = threads,
  verbose = FALSE
)

chain <- list(keep(model, year = max(base_years)))

for (year in later_years) {
  previous <- model

  model <- refit(
    object = previous,
    new_data = period_dtm(year),
    iterations = 1000,
    burnin = 800,
    prior_weight = prior_weight,
    additional_k = 1,
    calc_r2 = TRUE,
    threads = threads,
    verbose = FALSE
  )

  chain[[length(chain) + 1]] <- keep(model, year, topic_drift(previous, model))

  message(
    year, ": ", nrow(model$beta), " topics, ",
    ncol(model$beta), " terms, R2 ", round(model$r2, 4),
    " (", round(difftime(Sys.time(), started, units = "mins"), 1), " min)"
  )
}

write_rds(
  list(
    prior_weight = prior_weight,
    base_years = base_years,
    base_k = base_k,
    chain = chain,
    final_model = model
  ),
  file.path("results", paste0("time-series-a", prior_weight, ".rds")),
  compress = "xz"
)
