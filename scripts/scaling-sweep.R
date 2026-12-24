# Fit the sweep over the number of topics for chapter 14, on all awards from
# 2013 to 2023, with a power-law eta and a flat alpha, both estimated.
#
# Run from the root of the guide's repository after scripts/scaling-prepare.R.
# Give a seed, a comma-separated list of k, and a number of threads, so the
# work can be split across processes, then combine:
#
#   taskset -c 0-3   Rscript scripts/scaling-sweep.R 1 500,150,75 4
#   taskset -c 4-7   Rscript scripts/scaling-sweep.R 2 500,150,75 4
#   taskset -c 8-11  Rscript scripts/scaling-sweep.R 1 400,200,100,25 4
#   taskset -c 12-15 Rscript scripts/scaling-sweep.R 2 400,200,100,25 4
#   taskset -c 16-19 Rscript scripts/scaling-sweep.R 1 300,250,125,50 4
#   taskset -c 20-23 Rscript scripts/scaling-sweep.R 2 300,250,125,50 4
#
# then, with four processes of six threads each,
#
#   taskset -c 0-5   Rscript scripts/scaling-sweep.R 1 1000 6
#   taskset -c 6-11  Rscript scripts/scaling-sweep.R 2 1000 6
#   taskset -c 12-17 Rscript scripts/scaling-sweep.R 1 750 6
#   taskset -c 18-23 Rscript scripts/scaling-sweep.R 2 750 6
#
#   Rscript scripts/scaling-sweep.R combine
#
# Threads scale poorly past four (see results/scaling-timing.rds), so six
# processes of four threads each finish sooner on 24 cores than three of
# eight. On Linux, taskset matters: RcppThread pins each process's threads to
# the first cores it may use, so without it all six processes would share
# cores 0 to 3. The first batch took about three hours on my machine and the
# second about two. A fit that has already been saved is skipped, so an
# interrupted run can be restarted.
#
# For every model, results/scaling-runs/ keeps the run's summary (R-squared,
# the estimated priors, time), the per-topic summary, the estimated dollars
# by topic, and beta. beta is large and is not released. The combine step adds
# each topic's closest match in the other seed's model with the same k, and
# the Hellinger distance to it, and writes results/scaling-sweep.rds, which is.

suppressPackageStartupMessages({
  library(tidyverse)
  library(tidylda)
})

source("R/helpers.R")

args <- commandArgs(trailingOnly = TRUE)

runs_dir <- "results/scaling-runs"

dir.create(runs_dir, showWarnings = FALSE, recursive = TRUE)

if (args[1] != "combine") {
  seed <- as.integer(args[1])

  ks <- as.integer(str_split_1(args[2], ","))

  threads <- as.integer(args[3])

  dtm <- readRDS("results/scaling-dtm.rds")

  award_amount <- load_sbir(sample = FALSE) |>
    select(award_id, award_amount)

  amounts <- award_amount$award_amount[match(rownames(dtm), award_amount$award_id)]

  frequency <- Matrix::colSums(dtm)

  eta <- 0.05 * ncol(dtm) * frequency / sum(frequency)

  for (k in ks) {
    path <- file.path(runs_dir, sprintf("k%03d-seed%d.rds", k, seed))

    if (file.exists(path)) next

    set.seed(seed)

    seconds <- system.time(
      model <- tidylda(
        data = dtm,
        k = k,
        iterations = 2000,
        burnin = 1600,
        alpha = 1,
        eta = eta,
        estimate_alpha = 10,
        estimate_eta = 10,
        calc_r2 = TRUE,
        threads = threads,
        verbose = FALSE
      )
    )[["elapsed"]]

    top_terms <- map_chr(seq_len(k), \(topic) {
      paste(names(sort(model$beta[topic, ], decreasing = TRUE))[1:10], collapse = ", ")
    })

    saveRDS(
      list(
        run = tibble(
          k = k,
          seed = seed,
          seconds = seconds,
          r2 = model$r2,
          alpha_sum = sum(model$alpha),
          eta_magnitude = sum(model$eta),
          log_likelihood = last(model$log_likelihood$log_likelihood)
        ),
        topics = model$summary |>
          transmute(
            k = k,
            seed = seed,
            topic,
            prevalence,
            coherence,
            alpha = model$alpha,
            dollars = colSums(model$theta * amounts, na.rm = TRUE),
            top_terms = top_terms
          ),
        trace = model$hyperparameter_trace |>
          mutate(k = k, seed = seed),
        beta = model$beta
      ),
      path
    )

    message("k = ", k, ", seed = ", seed, " done in ", round(seconds / 60), " minutes")
  }
} else {
  runs <- map(list.files(runs_dir, full.names = TRUE), readRDS)

  # Each topic's Hellinger distance to its closest match in the other seed's
  # model with the same k
  match_distance <- map_dfr(runs, \(r) {
    others <- keep(runs, \(o) o$run$k == r$run$k && o$run$seed != r$run$seed)

    if (length(others) == 0) return(NULL)

    # With two seeds there is one other model. Keep the closest topic in it
    # as well as the distance.
    distances <- hellinger_between(r$beta, others[[1]]$beta)

    tibble(
      k = r$run$k,
      seed = r$run$seed,
      topic = seq_len(nrow(r$beta)),
      match_topic = apply(distances, 1, which.min),
      match_distance = apply(distances, 1, min)
    )
  })

  saveRDS(
    list(
      runs = map_dfr(runs, "run"),
      topics = map_dfr(runs, "topics") |>
        left_join(match_distance, by = c("k", "seed", "topic")),
      trace = map_dfr(runs, "trace")
    ),
    "results/scaling-sweep.rds"
  )
}
