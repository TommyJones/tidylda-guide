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
  k = 50,
  iterations = 1000,
  burnin = 800,
  calc_r2 = TRUE,
  threads = 4,
  verbose = FALSE
)

topic_labels <- label_topics(model)

# for (k in c(seq(5, 100, by = 5), 110, 125, 150, 175, 200, 250, 300)) {
#   set.seed(seed)
# 
#   model <- tidylda(
#     data = dtm,
#     k = k,
#     iterations = 2000,
#     burnin = 1600,
#     alpha = 0.1,
#     eta = 0.05,
#     estimate_alpha = 10,
#     estimate_eta = 10,
#     calc_r2 = TRUE,
#     threads = 8,
#     verbose = FALSE
#   )
# 
#   # Keep R², the estimated priors, the log likelihood, and each topic's
#   # coherence, prevalence, and beta
# }

sweep <- load_result("k-sweep.rds")

sweep$runs

sweep_metrics <- sweep$topics |>
  group_by(k, seed) |>
  summarise(
    coherence = mean(coherence),
    instability = mean(match_distance),
    .groups = "drop"
  ) |>
  left_join(sweep$runs, by = c("k", "seed")) |>
  group_by(k) |>
  summarise(across(c(log_likelihood, r2, coherence, instability), mean))

sweep_metrics |>
  pivot_longer(-k, names_to = "metric") |>
  mutate(
    metric = factor(
      metric,
      levels = c("log_likelihood", "r2", "coherence", "instability"),
      labels = c(
        "Log likelihood", "R²", "Mean coherence",
        "Instability (lower is better)"
      )
    )
  ) |>
  ggplot(aes(k, value)) +
  geom_line(color = okabe_ito[5]) +
  geom_point(color = okabe_ito[5], size = 1) +
  facet_wrap(~ metric, scales = "free_y") +
  scale_x_log10(breaks = c(5, 10, 20, 50, 100, 200, 300)) +
  scale_y_continuous(labels = scales::label_comma(accuracy = NULL)) +
  labs(x = "Number of topics", y = NULL) +
  theme_guide()

coherence_counts <- sweep$topics |>
  group_by(k, seed) |>
  summarise(
    above = sum(coherence > 0.05),
    below = sum(coherence <= 0.05),
    .groups = "drop"
  ) |>
  group_by(k) |>
  summarise(above = mean(above), below = mean(below)) |>
  mutate(share_below = below / k)

coherence_counts |>
  filter(k %in% c(10, 20, 50, 75, 100, 150, 200, 300))

counts_plot <- coherence_counts |>
  ggplot(aes(k, above)) +
  geom_abline(linetype = "dashed", color = "gray60") +
  geom_line(color = okabe_ito[5]) +
  geom_point(color = okabe_ito[5], size = 1) +
  labs(x = "Number of topics", y = "Topics above 0.05") +
  theme_guide()

share_plot <- coherence_counts |>
  ggplot(aes(k, share_below)) +
  geom_line(color = okabe_ito[6]) +
  geom_point(color = okabe_ito[6], size = 1) +
  scale_y_continuous(labels = scales::label_percent()) +
  labs(x = "Number of topics", y = "Share at or below 0.05") +
  theme_guide()

counts_plot + share_plot

sweep$topics |>
  filter(k %in% c(25, 50, 100, 200, 300)) |>
  mutate(coherence = cut(coherence, c(-Inf, 0.05, 0.1, 0.2, Inf))) |>
  group_by(k, coherence) |>
  summarise(match_distance = mean(match_distance), .groups = "drop") |>
  pivot_wider(names_from = coherence, values_from = match_distance)

sweep_priors <- sweep$runs |>
  group_by(k) |>
  summarise(alpha_sum = mean(alpha_sum), eta = mean(eta))

prior_plot <- function(y, label) {
  sweep_priors |>
    ggplot(aes(k, {{ y }})) +
    geom_line(color = okabe_ito[5]) +
    geom_point(color = okabe_ito[5], size = 1) +
    scale_x_log10(breaks = c(5, 10, 20, 50, 100, 300)) +
    scale_y_log10() +
    labs(x = "Number of topics", y = label) +
    theme_guide()
}

prior_plot(alpha_sum, "Sum of alpha") + prior_plot(eta, "eta")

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
    k = 50,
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

# The estimated model's topics are not exactly the topics the label keys
# were written for, so name each by its top three terms
estimated_labels <- estimated_default$summary |>
  mutate(
    label = map_chr(str_split(top_terms, ", "), \(terms) paste(terms[1:3], collapse = ", "))
  ) |>
  select(topic, label)

tibble(topic = seq_along(estimated_default$alpha), alpha = estimated_default$alpha) |>
  left_join(estimated_labels, by = "topic") |>
  ggplot(aes(alpha, fct_reorder(label, alpha))) +
  geom_col(fill = okabe_ito[5]) +
  labs(x = "Estimated alpha", y = NULL) +
  theme_guide()
