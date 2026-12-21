# Chapter 14 - Scaling up
# Generated from chapters/14-scaling.qmd by scripts/purl-chapters.R. Do not edit by hand.
# Run from the root of the guide's repository.

library(tidyverse)
library(tidytext)
library(tidylda)

source("R/helpers.R")
source("R/sbir-dtm.R")

sbir <- load_sbir(sample = FALSE) |>
  filter(award_year >= 2019)

build_time <- system.time(dtm <- sbir_dtm(sbir))

dim(dtm)

sum(dtm)

set.seed(1)

thread_timing <- tibble(threads = c(1, 2, 4, 8, 16)) |>
  mutate(
    seconds = map_dbl(threads, \(n) {
      system.time(
        tidylda(dtm, k = 20, iterations = 100, threads = n, verbose = FALSE)
      )[["elapsed"]]
    })
  )

thread_timing |>
  ggplot(aes(threads, seconds)) +
  geom_line(
    aes(y = seconds[1] / threads),
    linetype = "dashed",
    color = "gray50"
  ) +
  geom_line(color = okabe_ito[5]) +
  geom_point(color = okabe_ito[5]) +
  scale_x_log10(breaks = thread_timing$threads) +
  scale_y_log10() +
  labs(x = "Threads", y = "Seconds") +
  theme_guide()

thread_timing |>
  mutate(speedup = seconds[1] / seconds)

# # Fit a sweep over k with one model per core, using the parallel package.
# # With this generator, set.seed() gives each worker its own reproducible
# # random number stream.
# library(parallel)
# 
# RNGkind("L'Ecuyer-CMRG")
# set.seed(1983)
# 
# models <- mclapply(c(10, 20, 30, 40), \(k) {
#   tidylda(dtm, k = k, iterations = 1000, burnin = 800, threads = 1, verbose = FALSE)
# }, mc.cores = 4)

set.seed(1)

k_timing <- tibble(k = c(20, 100, 200)) |>
  mutate(
    timed = map(k, \(k) {
      seconds <- system.time(
        model <- tidylda(dtm, k = k, iterations = 100, threads = 8, verbose = FALSE)
      )[["elapsed"]]
      list(seconds = seconds, size_mb = as.numeric(object.size(model)) / 1e6)
    }),
    seconds = map_dbl(timed, "seconds"),
    size_mb = map_dbl(timed, "size_mb")
  ) |>
  select(-timed)

k_timing

set.seed(1983)

fit_time <- system.time(
  model <- tidylda(
    data = dtm,
    k = 20,
    iterations = 1000,
    burnin = 800,
    calc_r2 = TRUE,
    threads = 8,
    verbose = FALSE
  )
)

fit_time[["elapsed"]]

model

topic_names <- model$summary |>
  mutate(name = map_chr(str_split(top_terms, ", "), \(t) paste(t[1:3], collapse = ", "))) |>
  select(topic, name)

program_dollars <- tidy(model, matrix = "theta") |>
  rename(award_id = document) |>
  left_join(select(sbir, award_id, award_amount), by = "award_id") |>
  group_by(topic) |>
  summarise(dollars = sum(theta * award_amount)) |>
  left_join(topic_names, by = "topic")

program_dollars |>
  ggplot(aes(dollars, fct_reorder(name, dollars))) +
  geom_col(fill = okabe_ito[5]) +
  scale_x_continuous(labels = scales::label_dollar(scale = 1e-9, suffix = "B")) +
  labs(x = "Estimated dollars, 2019-2023", y = NULL) +
  theme_guide()

program_dollars |>
  mutate(share = dollars / sum(dollars)) |>
  arrange(desc(dollars)) |>
  head(5)
