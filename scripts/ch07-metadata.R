# Chapter 7 - Topics and metadata
# Generated from chapters/07-metadata.qmd by scripts/purl-chapters.R. Do not edit by hand.
# Run from the root of the guide's repository.

library(tidyverse)
library(tidytext)
library(tidylda)
library(broom)

source("R/helpers.R")
source("R/sbir-dtm.R")
source("R/sbir-labels.R")

sbir <- load_sbir()

dtm <- sbir_dtm(sbir)

set.seed(1983)

model <- tidylda(
  data = dtm,
  k = 50,
  iterations = 2000,
  burnin = 1600,
  estimate_alpha = 10,
  estimate_eta = 10,
  calc_r2 = TRUE,
  threads = 4,
  verbose = FALSE
)

topic_labels <- label_topics(model, keys = sbir_estimated_label_keys)

# Topic families, as in chapter 4: Ward's method on an equal mix of
# word-based and document-based Hellinger distances, cut into six
word_distance <- hellinger_between(model$beta, model$beta)

words_per_doc <- Matrix::rowSums(dtm)[rownames(model$theta)]

topic_over_docs <- t(model$theta * words_per_doc)
topic_over_docs <- topic_over_docs / rowSums(topic_over_docs)

document_distance <- hellinger_between(topic_over_docs, topic_over_docs)

topic_tree <- hclust(
  as.dist(sqrt(0.5 * word_distance^2 + 0.5 * document_distance^2)),
  method = "ward.D2"
)

topic_families <- tibble(
  topic = seq_len(nrow(model$beta)),
  cluster = cutree(topic_tree, k = 6)
) |>
  name_families(model, clusters = _, keys = sbir_estimated_family_keys) |>
  left_join(topic_labels, by = "topic")

covariates <- sbir |>
  transmute(
    award_id,
    agency = fct_lump_n(agency, n = 5, other_level = "Other agencies") |>
      fct_relevel("Department of Defense"),
    phase,
    year = award_year,
    award_amount
  )

theta <- tidy(model, matrix = "theta") |>
  rename(award_id = document) |>
  left_join(covariates, by = "award_id")

theta

phase_means <- theta |>
  group_by(topic, phase) |>
  summarise(theta = mean(theta), .groups = "drop") |>
  left_join(topic_labels, by = "topic")

phase_means |>
  ggplot(aes(theta, fct_reorder(label, theta), color = phase)) +
  geom_line(aes(group = label), color = "gray70") +
  geom_point(size = 2.5) +
  scale_color_manual(values = okabe_ito[c(1, 5)]) +
  scale_x_continuous(labels = scales::label_percent()) +
  labs(x = "Average share of an award", y = NULL, color = NULL) +
  theme_guide() +
  theme(legend.position = "top")

phase_means |>
  select(label, phase, theta) |>
  pivot_wider(names_from = phase, values_from = theta) |>
  mutate(difference = `Phase II` - `Phase I`) |>
  arrange(desc(abs(difference))) |>
  head(5)

theta_draws <- posterior(
  model,
  matrix = "theta",
  which = seq_len(nrow(model$theta)),
  times = 100
)

theta_draws

year_effects <- theta_draws |>
  rename(award_id = document) |>
  left_join(covariates, by = "award_id") |>
  group_by(sample, topic) |>
  group_modify(\(draw, key) {
    tidy(lm(theta ~ year + agency + phase, data = draw))
  }) |>
  ungroup() |>
  filter(term == "year")

draws <- n_distinct(year_effects$sample)

year_trends <- year_effects |>
  group_by(topic) |>
  summarise(
    within = mean(std.error^2),
    between = var(estimate),
    estimate = mean(estimate),
    total = within + (1 + 1 / draws) * between
  ) |>
  mutate(
    low = estimate - 1.96 * sqrt(total),
    high = estimate + 1.96 * sqrt(total),
    between_share = (1 + 1 / draws) * between / total
  ) |>
  left_join(topic_labels, by = "topic")

year_trends |>
  ggplot(aes(estimate, fct_reorder(label, estimate))) +
  geom_vline(xintercept = 0, color = "gray50") +
  geom_pointrange(aes(xmin = low, xmax = high), color = okabe_ito[5]) +
  scale_x_continuous(labels = \(x) paste0(x * 100, " pts")) +
  labs(x = "Change in share per year (percentage points)", y = NULL) +
  theme_guide()

summary(year_trends$between_share)

dollars <- theta |>
  group_by(topic) |>
  summarise(dollars = sum(theta * award_amount)) |>
  left_join(topic_labels, by = "topic")

dollar_draws <- theta_draws |>
  rename(award_id = document) |>
  left_join(covariates, by = "award_id") |>
  group_by(sample, topic) |>
  summarise(dollars = sum(theta * award_amount), .groups = "drop")

dollars <- dollars |>
  left_join(
    dollar_draws |>
      group_by(topic) |>
      summarise(
        low = quantile(dollars, 0.025),
        high = quantile(dollars, 0.975)
      ),
    by = "topic"
  )

dollars |>
  ggplot(aes(dollars, fct_reorder(label, dollars))) +
  geom_pointrange(aes(xmin = low, xmax = high), color = okabe_ito[5]) +
  scale_x_continuous(
    labels = scales::label_dollar(scale = 1e-6, suffix = "M"),
    limits = c(0, NA)
  ) +
  labs(x = "Estimated dollars", y = NULL) +
  theme_guide()

family_draws <- dollar_draws |>
  left_join(select(topic_families, topic, family), by = "topic") |>
  group_by(sample, family) |>
  summarise(dollars = sum(dollars), .groups = "drop")

family_draws |>
  group_by(family) |>
  summarise(
    low = quantile(dollars, 0.025),
    high = quantile(dollars, 0.975),
    dollars = mean(dollars)
  ) |>
  mutate(share = dollars / sum(dollars)) |>
  arrange(desc(dollars))

theta |>
  left_join(select(topic_families, topic, family), by = "topic") |>
  group_by(family, agency) |>
  summarise(dollars = sum(theta * award_amount), .groups = "drop") |>
  ggplot(aes(dollars, fct_reorder(family, dollars, sum), fill = agency)) +
  geom_col() +
  scale_fill_manual(
    values = okabe_ito[c(5, 1, 3, 6, 7, 8)],
    labels = scales::label_wrap(30)
  ) +
  scale_x_continuous(labels = scales::label_dollar(scale = 1e-6, suffix = "M")) +
  labs(x = "Estimated dollars", y = NULL, fill = NULL) +
  theme_guide() +
  theme(legend.position = "bottom") +
  guides(fill = guide_legend(ncol = 2))

year_family_draws <- theta_draws |>
  rename(award_id = document) |>
  left_join(covariates, by = "award_id") |>
  left_join(select(topic_families, topic, family), by = "topic") |>
  group_by(sample, family, year) |>
  summarise(dollars = sum(theta * award_amount), .groups = "drop")

year_family_draws |>
  group_by(family, year) |>
  summarise(
    low = quantile(dollars, 0.025),
    high = quantile(dollars, 0.975),
    dollars = mean(dollars),
    .groups = "drop"
  ) |>
  ggplot(aes(year, dollars)) +
  geom_ribbon(aes(ymin = low, ymax = high), fill = okabe_ito[2], alpha = 0.5) +
  geom_line(color = okabe_ito[5]) +
  facet_wrap(~ family, labeller = label_wrap_gen(25)) +
  scale_x_continuous(breaks = c(2019, 2021, 2023)) +
  scale_y_continuous(
    labels = scales::label_dollar(scale = 1e-6, suffix = "M"),
    limits = c(0, NA)
  ) +
  labs(x = NULL, y = "Estimated dollars") +
  theme_guide()
