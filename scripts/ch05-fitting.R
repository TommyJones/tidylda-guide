# Chapter 5 - Fitting and diagnosing
# Generated from chapters/05-fitting.qmd by scripts/purl-chapters.R. Do not edit by hand.
# Run from the root of the guide's repository.

library(tidyverse)
library(tidytext)
library(tidylda)
library(ggrepel)
library(patchwork)

source("R/helpers.R")
source("R/sbir-dtm.R")
source("R/sbir-labels.R")

sbir <- load_sbir()

dtm <- sbir_dtm(sbir)

set.seed(1983)

fit_time <- system.time(
  model <- tidylda(
    data = dtm,
    k = 50,
    iterations = 1000,
    burnin = 800,
    calc_r2 = TRUE,
    calc_likelihood = 10,
    verbose = FALSE
  )
)

topic_labels <- label_topics(model)

model$log_likelihood

trace_plot <- function(from) {
  model$log_likelihood |>
    filter(iteration >= from) |>
    ggplot(aes(iteration, log_joint)) +
    geom_line(color = okabe_ito[5]) +
    geom_vline(xintercept = 800, linetype = "dashed", color = "gray40") +
    scale_y_continuous(labels = scales::label_comma()) +
    labs(x = "Iteration", y = "Log joint") +
    theme_guide()
}

trace_plot(0) + trace_plot(200)

set.seed(1983)

short_model <- tidylda(
  data = dtm,
  k = 50,
  iterations = 200,
  burnin = 150,
  calc_r2 = TRUE,
  verbose = FALSE
)

tibble(
  iterations = c(200, 1000),
  r2 = c(short_model$r2, model$r2),
  mean_coherence = c(
    mean(short_model$summary$coherence),
    mean(model$summary$coherence)
  )
)

set.seed(1983)

last_draw_model <- tidylda(
  data = dtm,
  k = 50,
  iterations = 1000,
  calc_r2 = TRUE,
  verbose = FALSE
)

# The share of a topic's words that never had a token in it, and so have
# only the prior: they all sit at the smallest value in the topic's row
share_prior_only <- function(beta) {
  mean(sweep(beta, 1, apply(beta, 1, min), "/") < 1 + 1e-6)
}

tibble(
  burnin = c("none (last draw)", "800 (average of 200)"),
  r2 = c(last_draw_model$r2, model$r2),
  share_of_beta_prior_only = c(
    share_prior_only(last_draw_model$beta),
    share_prior_only(model$beta)
  )
)

model$r2

model$summary

model$summary |>
  left_join(topic_labels, by = "topic") |>
  ggplot(aes(prevalence / 100, coherence, label = label)) +
  geom_point(color = okabe_ito[5]) +
  geom_text_repel(size = 3, seed = 1) +
  scale_x_continuous(labels = scales::label_percent()) +
  labs(x = "Prevalence", y = "Probabilistic coherence") +
  theme_guide()

set.seed(1983)

threaded_time <- system.time(
  threaded_model <- tidylda(
    data = dtm,
    k = 50,
    iterations = 1000,
    burnin = 800,
    calc_r2 = TRUE,
    threads = 4,
    verbose = FALSE
  )
)

identical(threaded_model$beta, model$beta)

identical(threaded_model$theta, model$theta)

other_seeds <- list()

for (seed in c(1, 2)) {
  set.seed(seed)

  other_seeds[[seed]] <- tidylda(
    data = dtm,
    k = 50,
    iterations = 1000,
    burnin = 800,
    threads = 4,
    verbose = FALSE
  )
}

hellinger_between <- function(a, b) {
  a <- sqrt(a)
  b <- sqrt(b)
  # rows of a against rows of b
  sqrt(pmax(outer(rowSums(a^2), rowSums(b^2), "+") - 2 * a %*% t(b), 0)) / sqrt(2)
}

closest_match <- map_dfr(seq_along(other_seeds), \(i) {
  distance <- hellinger_between(model$beta, other_seeds[[i]]$beta)

  tibble(
    topic = seq_len(nrow(distance)),
    seed = c(1, 2)[i],
    distance = apply(distance, 1, min)
  )
})

# For reference: how far apart are distinct topics within one model?
within_model <- hellinger_between(model$beta, model$beta)

nearest_distinct <- min(within_model[upper.tri(within_model)])

closest_match |>
  left_join(topic_labels, by = "topic") |>
  mutate(label = fct_reorder(label, distance)) |>
  ggplot(aes(distance, label, color = factor(seed))) +
  geom_vline(xintercept = nearest_distinct, linetype = "dashed", color = "gray40") +
  geom_point(size = 2.5) +
  scale_color_manual(values = okabe_ito[c(1, 5)]) +
  scale_x_continuous(limits = c(0, NA)) +
  labs(x = "Hellinger distance to closest topic", y = NULL, color = "Seed") +
  theme_guide()
