# Fit the sweep over the number of topics used in chapter 6.
#
# Run from the root of the guide's repository, once for each seed, then once
# more to combine the results:
#
#   Rscript scripts/sweep-k.R 1
#   Rscript scripts/sweep-k.R 2
#   Rscript scripts/sweep-k.R 3
#   Rscript scripts/sweep-k.R combine
#
# Each seed fits 27 models, from 5 to 300 topics, with alpha and eta estimated.
# With 8 threads a seed takes about 40 minutes, and the three can run at once
# on a machine with 24 or more cores.
#
# The full models are too large to keep, so each seed's run keeps, for every
# model, the per-run summaries (R-squared, the estimated priors, the final log
# likelihood), the per-topic summaries (coherence and prevalence), and beta in
# results/k-sweep-runs/, which is not released. The combine step adds each
# topic's Hellinger distance to its closest match in the other seeds' models
# and writes results/k-sweep.rds.

suppressPackageStartupMessages({
  library(tidyverse)
  library(tidylda)
})

source("R/helpers.R")
source("R/sbir-dtm.R")

args <- commandArgs(trailingOnly = TRUE)

ks <- c(seq(5, 100, by = 5), 110, 125, 150, 175, 200, 250, 300)

runs_dir <- "results/k-sweep-runs"

dir.create(runs_dir, showWarnings = FALSE, recursive = TRUE)

if (args[1] != "combine") {
  seed <- as.integer(args[1])

  sbir <- load_sbir()

  dtm <- sbir_dtm(sbir)

  for (k in ks) {
    path <- file.path(runs_dir, sprintf("k%03d-seed%d.rds", k, seed))

    if (file.exists(path)) next

    set.seed(seed)

    model <- tidylda(
      data = dtm,
      k = k,
      iterations = 2000,
      burnin = 1600,
      alpha = 0.1,
      eta = 0.05,
      estimate_alpha = 10,
      estimate_eta = 10,
      calc_r2 = TRUE,
      threads = 8,
      verbose = FALSE
    )

    saveRDS(
      list(
        run = tibble(
          k = k,
          seed = seed,
          r2 = model$r2,
          alpha_sum = sum(model$alpha),
          eta = model$eta,
          log_likelihood = last(model$log_likelihood$log_likelihood)
        ),
        topics = model$summary |>
          transmute(k = k, seed = seed, topic, prevalence, coherence, top_terms),
        beta = model$beta
      ),
      path
    )

    message("k = ", k, ", seed = ", seed, " done")
  }
} else {
  runs <- map(list.files(runs_dir, full.names = TRUE), readRDS)

  # Each topic's Hellinger distance to its closest match in each other seed's
  # model with the same k, averaged over the other seeds
  match_distance <- map_dfr(runs, \(r) {
    others <- keep(runs, \(o) o$run$k == r$run$k && o$run$seed != r$run$seed)

    closest <- map(others, \(o) apply(hellinger_between(r$beta, o$beta), 1, min))

    tibble(
      k = r$run$k,
      seed = r$run$seed,
      topic = seq_len(nrow(r$beta)),
      match_distance = reduce(closest, `+`) / length(closest)
    )
  })

  saveRDS(
    list(
      runs = map_dfr(runs, "run"),
      topics = map_dfr(runs, "topics") |>
        left_join(match_distance, by = c("k", "seed", "topic"))
    ),
    "results/k-sweep.rds"
  )
}
