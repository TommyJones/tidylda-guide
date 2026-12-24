# Chapter 14 - Scaling up
# Generated from chapters/14-scaling.qmd by scripts/purl-chapters.R. Do not edit by hand.
# Run from the root of the guide's repository.

library(tidyverse)
library(tidylda)

source("R/helpers.R")

# sbir <- load_sbir(sample = FALSE) |>
#   filter(award_year >= 2013)
# 
# dtm <- sbir_dtm(sbir)

timing <- load_result("scaling-timing.rds")

corpus <- timing$corpus

# time_fit <- function(k, threads) {
#   seconds <- system.time(
#     model <- tidylda(
#       dtm, k = k, iterations = 100, alpha = 1, eta = eta,
#       threads = threads, verbose = FALSE
#     )
#   )[["elapsed"]]
# 
#   tibble(
#     k = k,
#     threads = threads,
#     seconds = seconds,
#     size_mb = as.numeric(object.size(model)) / 1e6
#   )
# }
# 
# set.seed(1)
# 
# thread_timing <- map_dfr(c(1, 2, 4, 8, 16), \(n) time_fit(k = 50, threads = n))

library(patchwork)

thread_timing <- timing$threads |>
  mutate(speedup = seconds[1] / seconds)

seconds_plot <- thread_timing |>
  ggplot(aes(threads, seconds)) +
  geom_line(aes(y = seconds[1] / threads), linetype = "dashed", color = "gray50") +
  geom_line(color = okabe_ito[5]) +
  geom_point(color = okabe_ito[5]) +
  scale_x_log10(breaks = thread_timing$threads) +
  scale_y_log10() +
  labs(x = "Threads", y = "Seconds per 100 iterations") +
  theme_guide()

speedup_plot <- thread_timing |>
  ggplot(aes(threads, speedup)) +
  geom_line(aes(y = threads), linetype = "dashed", color = "gray50") +
  geom_line(color = okabe_ito[5]) +
  geom_point(color = okabe_ito[5]) +
  scale_x_log10(breaks = thread_timing$threads) +
  scale_y_log10(breaks = thread_timing$threads) +
  labs(x = "Threads", y = "Speedup over one thread") +
  theme_guide()

seconds_plot + speedup_plot

# # Fit a sweep over k with several models at once, using the parallel package.
# # With this generator, set.seed() gives each worker its own reproducible
# # random number stream.
# library(parallel)
# 
# RNGkind("L'Ecuyer-CMRG")
# set.seed(1983)
# 
# k_values <- c(25, 50, 75, 100)
# threads <- 4
# 
# models <- mclapply(seq_along(k_values), \(i) {
#   # Linux only: move this worker to its own block of cores, so the workers'
#   # threads do not all land on cores 0 to 3.
#   cores <- (i - 1) * threads + seq_len(threads) - 1
#   system(sprintf("taskset -cp %s %d", paste(cores, collapse = ","), Sys.getpid()))
# 
#   tidylda(
#     dtm, k = k_values[i], iterations = 1000, burnin = 800,
#     threads = threads, verbose = FALSE
#   )
# }, mc.cores = length(k_values))

# set.seed(1)
# 
# k_timing <- map_dfr(c(25, 50, 100, 200, 300, 500), \(k) time_fit(k = k, threads = 8))

time_plot <- timing$k |>
  ggplot(aes(k, seconds)) +
  geom_line(color = okabe_ito[5]) +
  geom_point(color = okabe_ito[5]) +
  expand_limits(y = 0) +
  labs(x = "Topics (k)", y = "Seconds per 100 iterations") +
  theme_guide()

size_plot <- timing$k |>
  ggplot(aes(k, size_mb)) +
  geom_line(color = okabe_ito[5]) +
  geom_point(color = okabe_ito[5]) +
  expand_limits(y = 0) +
  scale_y_continuous(labels = scales::label_comma(suffix = " MB")) +
  labs(x = "Topics (k)", y = "Model size") +
  theme_guide()

time_plot + size_plot

# frequency <- Matrix::colSums(dtm)
# 
# # The same total as a flat eta of 0.05, spread in proportion to frequency
# eta <- 0.05 * ncol(dtm) * frequency / sum(frequency)
# 
# fit_k <- function(k, seed, threads) {
#   set.seed(seed)
# 
#   tidylda(
#     data = dtm,
#     k = k,
#     iterations = 2000,
#     burnin = 1600,
#     alpha = 1,
#     eta = eta,
#     estimate_alpha = 10,
#     estimate_eta = 10,
#     calc_r2 = TRUE,
#     threads = threads,
#     verbose = FALSE
#   )
# }

sweep <- load_result("scaling-sweep.rds")

sweep_priors <- sweep$runs |>
  group_by(k) |>
  summarise(alpha_sum = mean(alpha_sum), eta_magnitude = mean(eta_magnitude))

k_breaks <- c(25, 50, 100, 250, 500, 1000)

prior_plot <- function(y, label) {
  sweep_priors |>
    ggplot(aes(k, {{ y }})) +
    geom_line(color = okabe_ito[5]) +
    geom_point(color = okabe_ito[5], size = 1) +
    scale_x_log10(breaks = k_breaks) +
    scale_y_log10(labels = scales::label_comma()) +
    labs(x = "Number of topics", y = label) +
    theme_guide()
}

prior_plot(alpha_sum, "Sum of alpha") +
  prior_plot(eta_magnitude, "Magnitude of eta")

sweep_metrics <- sweep$topics |>
  group_by(k, seed) |>
  summarise(
    above = sum(coherence > 0.05),
    coherence = mean(coherence),
    instability = mean(match_distance),
    matched = mean(match_distance < 0.5),
    .groups = "drop"
  ) |>
  left_join(sweep$runs, by = c("k", "seed")) |>
  group_by(k) |>
  summarise(across(c(r2, coherence, above, instability, matched), mean))

metric_plot <- function(y, label, color = okabe_ito[5], y_scale = scale_y_continuous()) {
  sweep_metrics |>
    ggplot(aes(k, {{ y }})) +
    geom_line(color = color) +
    geom_point(color = color, size = 1) +
    scale_x_log10(breaks = k_breaks) +
    y_scale +
    labs(x = "Number of topics", y = label) +
    theme_guide()
}

r2_plot <- metric_plot(r2, "R²")

above_plot <- metric_plot(above, "Topics above 0.05", y_scale = scale_y_log10(breaks = k_breaks)) +
  geom_abline(linetype = "dashed", color = "gray60")

coherence_plot <- metric_plot(coherence, "Mean coherence") +
  expand_limits(y = 0)

matched_plot <- metric_plot(
  matched, "Topics matched across seeds", okabe_ito[6],
  y_scale = scale_y_continuous(labels = scales::label_percent())
) +
  expand_limits(y = 0)

(r2_plot + above_plot) / (coherence_plot + matched_plot)

sweep$topics |>
  ggplot(aes(factor(k), coherence)) +
  geom_hline(yintercept = 0.05, linetype = "dashed", color = "gray50") +
  geom_boxplot(fill = okabe_ito[2], outlier.size = 0.4, outlier.alpha = 0.5) +
  labs(x = "Number of topics", y = "Coherence") +
  theme_guide()

sweep$topics |>
  mutate(
    coherence = cut(
      coherence, c(-Inf, 0.05, 0.1, 0.2, Inf),
      labels = c("0.05 or less", "0.05 to 0.1", "0.1 to 0.2", "Above 0.2")
    )
  ) |>
  group_by(k, coherence) |>
  summarise(matched = mean(match_distance < 0.5), .groups = "drop") |>
  ggplot(aes(k, matched, color = coherence)) +
  geom_line() +
  geom_point(size = 1) +
  scale_x_log10(breaks = k_breaks) +
  scale_y_continuous(labels = scales::label_percent(), limits = c(0, 1)) +
  scale_color_manual(values = okabe_ito[c(6, 1, 2, 5)]) +
  labs(x = "Number of topics", y = "Topics matched across seeds", color = "Coherence") +
  theme_guide()

working_k <- 100

# # In scripts/scaling-sweep.R, for each model. amounts holds each award's
# # dollars, in the same order as the rows of dtm.
# dollars <- colSums(model$theta * amounts, na.rm = TRUE)

program_dollars <- sweep$topics |>
  filter(k == working_k, seed == 1) |>
  mutate(
    name = map_chr(str_split(top_terms, ", "), \(t) paste(t[1:3], collapse = ", ")),
    share = dollars / sum(dollars)
  ) |>
  arrange(desc(dollars))

program_dollars |>
  slice_max(dollars, n = 25) |>
  ggplot(aes(dollars, fct_reorder(name, dollars))) +
  geom_col(fill = okabe_ito[5]) +
  scale_x_continuous(labels = scales::label_dollar(scale = 1e-9, suffix = "B")) +
  labs(x = "Estimated dollars, 2013-2023", y = NULL) +
  theme_guide()

seed_dollars <- sweep$topics |>
  filter(k == working_k, seed == 1) |>
  left_join(
    sweep$topics |>
      filter(k == working_k, seed == 2) |>
      select(match_topic = topic, dollars_seed_2 = dollars),
    by = "match_topic"
  ) |>
  mutate(
    matched = if_else(match_distance < 0.5, "Close match", "No close match"),
    difference = abs(dollars_seed_2 / dollars - 1)
  )

seed_dollars |>
  ggplot(aes(dollars, dollars_seed_2, color = matched)) +
  geom_abline(linetype = "dashed", color = "gray50") +
  geom_point() +
  scale_x_log10(labels = scales::label_dollar(scale = 1e-9, suffix = "B")) +
  scale_y_log10(labels = scales::label_dollar(scale = 1e-9, suffix = "B")) +
  scale_color_manual(values = okabe_ito[c(5, 1)]) +
  labs(x = "Estimated dollars, first seed", y = "Estimated dollars, second seed", color = NULL) +
  theme_guide()

seed_difference <- seed_dollars |>
  group_by(matched) |>
  summarise(topics = n(), median_difference = median(difference))
