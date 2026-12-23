# Chapter 11 - Seeding topics with expert knowledge
# Generated from chapters/11-seeding.qmd by scripts/purl-chapters.R. Do not edit by hand.
# Run from the root of the guide's repository.

library(tidyverse)
library(tidytext)
library(tidylda)

source("R/helpers.R")
source("R/sbir-dtm.R")

sbir <- load_sbir()

dtm <- sbir_dtm(sbir)

seeds <- list(
  Hypersonics = c("hypersonic", "scramjet", "thermal protection", "hypersonic vehicles"),
  Quantum = c("quantum", "qubit", "qubits", "quantum computing", "entanglement"),
  PFAS = c("pfas", "pfoa", "pfos"),
  `COVID-19` = c("covid", "sars", "cov", "sars cov", "pandemic"),
  Opioids = c("opioid", "opioids", "addiction", "overdose"),
  `Additive manufacturing` = c(
    "additive manufacturing", "3d printing", "additive", "printed", "printing", "powder"
  )
)

seed_awards <- map_int(seeds, \(terms) {
  sum(Matrix::rowSums(dtm[, terms, drop = FALSE]) > 0)
})

seed_awards

k_free <- 20

k <- k_free + length(seeds)

make_eta <- function(strength) {
  eta <- matrix(
    0.05,
    nrow = k,
    ncol = ncol(dtm),
    dimnames = list(NULL, colnames(dtm))
  )

  for (i in seq_along(seeds)) {
    topic <- k_free + i
    eta[topic, seeds[[i]]] <- eta[topic, seeds[[i]]] + strength
  }

  eta
}

strengths <- c(10, 100, 1000)

seeded_models <- list()

for (strength in strengths) {
  set.seed(1983)

  seeded_models[[as.character(strength)]] <- tidylda(
    data = dtm,
    k = k,
    iterations = 1000,
    burnin = 800,
    eta = make_eta(strength),
    calc_r2 = TRUE,
    threads = 4,
    verbose = FALSE
  )
}

diagnose_seeds <- function(model) {
  imap_dfr(seeds, \(terms, subject) {
    topic <- k_free + which(names(seeds) == subject)
    seed_docs <- Matrix::rowSums(dtm[, terms, drop = FALSE]) > 0

    tibble(
      subject = subject,
      seed_tokens_taken = sum(model$counts$Cv[terms, topic]) / sum(dtm[, terms]),
      share_of_seed_awards = mean(model$theta[seed_docs, topic]),
      prevalence = model$summary$prevalence[topic] / 100,
      top_terms = model$summary$top_terms[topic]
    )
  })
}

seed_diagnostics <- map_dfr(seeded_models, diagnose_seeds, .id = "strength") |>
  mutate(strength = as.numeric(strength))

seed_diagnostics |>
  select(strength, subject, seed_tokens_taken, share_of_seed_awards, top_terms) |>
  print(n = Inf, width = Inf)

seed_diagnostics |>
  select(strength, subject, seed_tokens_taken, share_of_seed_awards) |>
  pivot_longer(c(seed_tokens_taken, share_of_seed_awards), names_to = "measure") |>
  mutate(
    measure = recode(
      measure,
      seed_tokens_taken = "Seed terms taken",
      share_of_seed_awards = "Share of awards using the seeds"
    )
  ) |>
  ggplot(aes(value, subject, color = factor(strength))) +
  geom_point(size = 2.5) +
  facet_wrap(~ measure, scales = "free_x") +
  scale_color_manual(values = okabe_ito[c(1, 3, 5)]) +
  scale_x_continuous(labels = scales::label_percent()) +
  labs(x = NULL, y = NULL, color = "Strength") +
  theme_guide() +
  theme(legend.position = "top")

seed_counts <- imap_dfr(seeds, \(terms, subject) {
  tibble(
    subject = subject,
    term = terms,
    count = Matrix::colSums(dtm[, terms, drop = FALSE])
  )
})

token_scale <- imap_dfr(seeded_models, \(model, strength) {
  strength <- as.numeric(strength)
  row_sums <- rowSums(make_eta(strength))

  seed_counts |>
    group_by(subject) |>
    summarise(strength_to_count = median(strength / count)) |>
    mutate(
      strength = strength,
      topic = k_free + match(subject, names(seeds)),
      prior_tokens = row_sums[topic],
      topic_tokens = Matrix::colSums(model$counts$Cv)[topic],
      prior_share = prior_tokens / (prior_tokens + topic_tokens)
    )
}) |>
  left_join(
    select(seed_diagnostics, strength, subject, seed_tokens_taken),
    by = c("strength", "subject")
  )

token_scale |>
  ggplot(aes(strength_to_count, seed_tokens_taken, color = factor(strength))) +
  geom_vline(xintercept = c(1, 10), linetype = "dashed", color = "gray60") +
  geom_point(size = 2.5) +
  ggrepel::geom_text_repel(
    aes(label = subject), size = 3, seed = 1, show.legend = FALSE
  ) +
  scale_x_log10() +
  scale_y_continuous(labels = scales::label_percent()) +
  scale_color_manual(values = okabe_ito[c(1, 3, 5)]) +
  labs(
    x = "Strength / seed-term count (log scale)",
    y = "Seed terms taken",
    color = "Strength"
  ) +
  theme_guide() +
  theme(legend.position = "top")

token_scale |>
  select(subject, strength, prior_share) |>
  pivot_wider(
    names_from = strength,
    values_from = prior_share,
    names_prefix = "strength_"
  )

set.seed(1983)

estimated_model <- tidylda(
  data = dtm,
  k = k,
  iterations = 1000,
  burnin = 800,
  eta = make_eta(100),
  estimate_eta = 10,
  calc_r2 = TRUE,
  threads = 4,
  verbose = FALSE
)

scale_factor <- estimated_model$eta / make_eta(100)

range(scale_factor)
