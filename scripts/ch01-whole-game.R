# Chapter 1 - A topic model in 50 lines
# Generated from chapters/01-whole-game.qmd by scripts/purl-chapters.R. Do not edit by hand.
# Run from the root of the guide's repository.

# The numbers quoted in this chapter's text come from this exact fit: the
# 2026-12 SBIR snapshot, seed 1983, and the tidylda version pinned for the
# guide. Change any of those and the topic numbers will shuffle.

library(tidyverse)
library(tidytext)
library(tidylda)

source("R/helpers.R")

sbir <- load_sbir()

glimpse(sbir)

tidy_docs <- sbir |>
  mutate(text = paste(award_title, abstract)) |>
  unnest_tokens(output = word, input = text) |>
  anti_join(stop_words, by = "word") |>
  filter(!str_detect(word, "[0-9]")) |>
  count(award_id, word)

tidy_docs

vocabulary <- tidy_docs |>
  count(word, name = "n_docs") |>
  filter(n_docs >= 5)

dtm <- tidy_docs |>
  semi_join(vocabulary, by = "word") |>
  cast_sparse(award_id, word, n)

dim(dtm)

set.seed(1983)

model <- tidylda(
  data = dtm,
  k = 20,
  iterations = 1000,
  burnin = 800,
  calc_r2 = TRUE,
  verbose = FALSE
)

model

tidy(model, matrix = "beta")

top_terms <- tidy(model, matrix = "beta") |>
  group_by(topic) |>
  slice_max(beta, n = 8, with_ties = FALSE) |>
  ungroup()

top_terms |>
  mutate(token = reorder_within(token, beta, topic)) |>
  ggplot(aes(beta, token)) +
  geom_col(fill = okabe_ito[5]) +
  facet_wrap(~ topic, scales = "free_y", ncol = 4) +
  scale_y_reordered() +
  labs(x = "P(word | topic)", y = NULL) +
  theme_guide(base_size = 9)

# The text refers to topics by the words they contain rather than by number,
# so it stays correct if a new seed or tidylda version renumbers them.
topic_of <- function(...) {
  tidy(model, matrix = "beta") |>
    filter(token %in% c(...)) |>
    group_by(topic) |>
    summarise(p = sum(beta)) |>
    slice_max(p, n = 1) |>
    pull(topic)
}

topic_labels <- top_terms |>
  group_by(topic) |>
  summarise(label = paste(token[1:3], collapse = " · ")) |>
  mutate(label = paste0(topic, ": ", label))

topic_labels

theta <- tidy(model, matrix = "theta") |>
  rename(award_id = document)

theta

theta |>
  filter(award_id == "sbir013208") |>
  left_join(topic_labels, by = "topic") |>
  mutate(label = fct_reorder(label, theta)) |>
  ggplot(aes(theta, label)) +
  geom_col(fill = okabe_ito[5]) +
  scale_x_continuous(labels = scales::label_percent()) +
  labs(x = "Share of the award's words (theta)", y = NULL) +
  theme_guide()

agency_topics <- theta |>
  left_join(select(sbir, award_id, agency), by = "award_id") |>
  filter(agency %in% names(sort(table(sbir$agency), decreasing = TRUE))[1:5]) |>
  group_by(agency, topic) |>
  summarise(prevalence = mean(theta), .groups = "drop") |>
  left_join(topic_labels, by = "topic")

agency_topics |>
  ggplot(aes(agency, fct_rev(factor(label, levels = topic_labels$label)),
             fill = prevalence)) +
  geom_tile() +
  scale_fill_viridis_c(labels = scales::label_percent()) +
  scale_x_discrete(labels = scales::label_wrap(15), position = "top") +
  labs(x = NULL, y = NULL, fill = "Average share\nof an award") +
  theme_guide(base_size = 10)

nsf_topic <- topic_of("broader")

nsf_share <- agency_topics |>
  filter(agency == "National Science Foundation", topic == nsf_topic) |>
  pull(prevalence)

nsf_sentence <- sbir |>
  filter(agency == "National Science Foundation") |>
  summarise(share = mean(str_detect(abstract, "This award reflects NSF"))) |>
  pull(share)
