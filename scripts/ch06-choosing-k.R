# Chapter 6 - Choosing the number of topics and the priors
# Generated from chapters/06-choosing-k.qmd by scripts/purl-chapters.R. Do not edit by hand.
# Run from the root of the guide's repository.

library(tidyverse)
library(tidytext)
library(tidylda)
library(patchwork)

source("R/helpers.R")
source("R/sbir-dtm.R")
source("R/sbir-labels.R")

sbir <- load_sbir()

dtm <- sbir_dtm(sbir)

set.seed(1983)

model <- tidylda(
  data = dtm,
  k = 20,
  iterations = 1000,
  burnin = 800,
  calc_r2 = TRUE,
  threads = 4,
  verbose = FALSE
)

topic_labels <- label_topics(model)

sweep <- expand_grid(k = c(5, 10, 20, 30, 40, 60), seed = c(1, 2))

sweep$model <- vector("list", nrow(sweep))

for (i in seq_len(nrow(sweep))) {
  set.seed(sweep$seed[i])

  sweep$model[[i]] <- tidylda(
    data = dtm,
    k = sweep$k[i],
    iterations = 1000,
    burnin = 800,
    calc_r2 = TRUE,
    threads = 4,
    verbose = FALSE
  )
}

stability <- sweep |>
  group_by(k) |>
  summarise(
    instability = {
      distance <- hellinger_between(model[[1]]$beta, model[[2]]$beta)
      mean(c(apply(distance, 1, min), apply(distance, 2, min)))
    }
  )

sweep_metrics <- sweep |>
  mutate(
    r2 = map_dbl(model, "r2"),
    coherence = map_dbl(model, \(m) mean(m$summary$coherence))
  ) |>
  group_by(k) |>
  summarise(r2 = mean(r2), coherence = mean(coherence)) |>
  left_join(stability, by = "k")

sweep_metrics

sweep_metrics |>
  pivot_longer(-k, names_to = "metric") |>
  mutate(
    metric = factor(
      metric,
      levels = c("r2", "coherence", "instability"),
      labels = c("R²", "Mean coherence", "Instability (lower is better)")
    )
  ) |>
  ggplot(aes(k, value)) +
  geom_line(color = okabe_ito[5]) +
  geom_point(color = okabe_ito[5]) +
  facet_wrap(~ metric, scales = "free_y") +
  labs(x = "Number of topics", y = NULL) +
  theme_guide()

model_60 <- sweep$model[[which(sweep$k == 60)[1]]]

software <- key_topic(model, "cybersecurity")

split_distance <- hellinger_between(
  model$beta[software, , drop = FALSE],
  model_60$beta
)[1, ]

closest_60 <- order(split_distance)[1:3]

model_60$summary |>
  filter(topic %in% closest_60) |>
  mutate(distance = split_distance[topic]) |>
  arrange(distance) |>
  select(topic, distance, prevalence, top_terms)

starts <- tribble(
  ~start,                       ~alpha, ~eta,
  "Default (0.1, 0.05)",          0.1,  0.05,
  "Large alpha, small eta",       1,    0.005,
  "Small alpha, large eta",       0.01, 0.5
)

estimated <- starts |>
  mutate(model = vector("list", n()))

for (i in seq_len(nrow(estimated))) {
  set.seed(1983)

  estimated$model[[i]] <- tidylda(
    data = dtm,
    k = 20,
    iterations = 2000,
    burnin = 1600,
    alpha = estimated$alpha[i],
    eta = estimated$eta[i],
    estimate_alpha = 10,
    estimate_eta = 10,
    calc_r2 = TRUE,
    threads = 4,
    verbose = FALSE
  )
}

estimated$model[[1]]$hyperparameter_trace

estimated |>
  mutate(trace = map(model, "hyperparameter_trace")) |>
  select(start, trace) |>
  unnest(trace) |>
  pivot_longer(c(alpha_sum, eta_magnitude), names_to = "prior") |>
  mutate(
    prior = factor(
      prior,
      levels = c("alpha_sum", "eta_magnitude"),
      labels = c("Sum of alpha", "Magnitude of eta")
    )
  ) |>
  ggplot(aes(iteration, value, color = start)) +
  geom_line(linewidth = 0.8) +
  facet_wrap(~ prior, scales = "free_y") +
  scale_y_log10(labels = scales::label_comma(drop0trailing = TRUE)) +
  scale_color_manual(values = okabe_ito[c(5, 1, 6)]) +
  labs(x = "Iteration", y = NULL, color = "Starting priors") +
  theme_guide() +
  theme(legend.position = "bottom")

estimated |>
  mutate(
    alpha_sum = map_dbl(model, \(m) sum(m$alpha)),
    eta = map_dbl(model, \(m) m$eta),
    r2 = map_dbl(model, "r2"),
    coherence = map_dbl(model, \(m) mean(m$summary$coherence))
  ) |>
  select(start, alpha_sum, eta, r2, coherence)

estimated_default <- estimated$model[[1]]

estimated_labels <- label_topics(estimated_default)

tibble(topic = seq_along(estimated_default$alpha), alpha = estimated_default$alpha) |>
  left_join(estimated_labels, by = "topic") |>
  ggplot(aes(alpha, fct_reorder(label, alpha))) +
  geom_col(fill = okabe_ito[5]) +
  labs(x = "Estimated alpha", y = NULL) +
  theme_guide()
