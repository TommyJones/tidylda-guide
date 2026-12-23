# Chapter 12 - Pretrain on a large corpus, fine-tune on a small one
# Generated from chapters/12-pretrain.qmd by scripts/purl-chapters.R. Do not edit by hand.
# Run from the root of the guide's repository.

library(tidyverse)
library(tidytext)
library(tidylda)

source("R/helpers.R")
source("R/sbir-dtm.R")

sbir <- load_sbir()

energy <- filter(sbir, agency == "Department of Energy")

other_agencies <- filter(sbir, agency != "Department of Energy")

set.seed(42)

small_ids <- sample(energy$award_id, 100)

c(
  pretraining = nrow(other_agencies),
  small = length(small_ids),
  held_out = nrow(energy) - length(small_ids)
)

dtm_pretrain <- sbir_dtm(other_agencies)

# A small corpus gets smaller pruning thresholds
dtm_small <- energy |>
  filter(award_id %in% small_ids) |>
  sbir_dtm(min_docs_word = 2, min_docs_bigram = 3)

# The held-out awards are not pruned: predict() uses whatever the model knows
dtm_held_out <- energy |>
  filter(!award_id %in% small_ids) |>
  sbir_term_counts() |>
  cast_sparse(award_id, term, n)

set.seed(1983)

pretrained <- tidylda(
  data = dtm_pretrain,
  k = 20,
  iterations = 1000,
  burnin = 800,
  threads = 4,
  verbose = FALSE
)

fine_tuning <- tribble(
  ~approach,                            ~weight, ~additional_k,
  "Fine-tuned, weight 1",               1,       0,
  "Fine-tuned, weight 0.8",             0.8,     0,
  "Fine-tuned, weight 0.6",             0.6,     0,
  "Fine-tuned, weight 0.1",             0.1,     0,
  "Fine-tuned, weight 0.03",            0.03,    0,
  "Fine-tuned, weight 0.1, +10 topics", 0.1,     10
)

approaches <- c("From scratch", fine_tuning$approach)

fit_small <- function(approach) {
  if (approach == "From scratch") {
    return(tidylda(
      dtm_small, k = 20, iterations = 1000, burnin = 800,
      threads = 4, verbose = FALSE
    ))
  }

  settings <- fine_tuning[fine_tuning$approach == approach, ]

  refit(
    pretrained, dtm_small, iterations = 1000, burnin = 800,
    prior_weight = settings$weight, additional_k = settings$additional_k,
    threads = 4, verbose = FALSE
  )
}

small_models <- expand_grid(approach = approaches, seed = c(1, 2))

small_models$model <- vector("list", nrow(small_models))

for (i in seq_len(nrow(small_models))) {
  set.seed(small_models$seed[i])

  small_models$model[[i]] <- fit_small(small_models$approach[i])
}

align_columns <- function(dtm, vocabulary) {
  missing_terms <- setdiff(vocabulary, colnames(dtm))
  cbind(
    dtm[, intersect(colnames(dtm), vocabulary), drop = FALSE],
    Matrix::Matrix(
      0, nrow(dtm), length(missing_terms), sparse = TRUE,
      dimnames = list(NULL, missing_terms)
    )
  )[, vocabulary]
}

common_vocabulary <- colnames(dtm_small)

held_out_counts <- align_columns(dtm_held_out, common_vocabulary)

held_out_r2 <- function(model) {
  theta <- predict(
    model, dtm_held_out, method = "mh",
    iterations = 200, burnin = 150, threads = 4, verbose = FALSE
  )

  beta <- model$beta[, common_vocabulary]
  beta <- beta / rowSums(beta)

  mvrsquared::calc_rsquared(
    y = held_out_counts,
    yhat = list(x = Matrix::rowSums(held_out_counts) * theta, w = beta)
  )
}

held_out_coherence <- function(model) {
  vocabulary <- intersect(colnames(model$beta), colnames(dtm_held_out))

  mean(calc_prob_coherence(
    beta = model$beta[, vocabulary],
    data = dtm_held_out[, vocabulary],
    m = 5
  ))
}

comparison <- small_models |>
  mutate(
    r2 = map_dbl(model, held_out_r2),
    coherence = map_dbl(model, held_out_coherence)
  ) |>
  group_by(approach) |>
  summarise(
    r2 = mean(r2),
    coherence = mean(coherence),
    instability = {
      distance <- hellinger_between(model[[1]]$beta, model[[2]]$beta)
      mean(c(apply(distance, 1, min), apply(distance, 2, min)))
    }
  ) |>
  mutate(approach = factor(approach, levels = approaches)) |>
  arrange(approach)

comparison

comparison |>
  pivot_longer(c(r2, coherence, instability), names_to = "measure") |>
  mutate(
    measure = factor(
      measure,
      levels = c("r2", "coherence", "instability"),
      labels = c("Held-out R²", "Held-out coherence", "Instability (lower is better)")
    )
  ) |>
  ggplot(aes(value, fct_rev(approach))) +
  geom_point(size = 3, color = okabe_ito[5]) +
  facet_wrap(~ measure, scales = "free_x") +
  labs(x = NULL, y = NULL) +
  theme_guide()

fine_tuned <- small_models |>
  filter(approach == "Fine-tuned, weight 0.1", seed == 1) |>
  pull(model) |>
  pluck(1)

pretrained_padded <- matrix(
  0,
  nrow(pretrained$beta),
  ncol(fine_tuned$beta),
  dimnames = list(NULL, colnames(fine_tuned$beta))
)
pretrained_padded[, colnames(pretrained$beta)] <- pretrained$beta

tibble(
  topic = seq_len(nrow(pretrained$beta)),
  drift = sqrt(rowSums((sqrt(pretrained_padded) - sqrt(fine_tuned$beta))^2)) / sqrt(2),
  prevalence_in_energy = colMeans(fine_tuned$theta),
  pretrained_terms = pretrained$summary$top_terms,
  energy_terms = fine_tuned$summary$top_terms
) |>
  arrange(desc(prevalence_in_energy)) |>
  head(5) |>
  print(width = Inf)
