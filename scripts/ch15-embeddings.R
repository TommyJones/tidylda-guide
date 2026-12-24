# Chapter 15 - Topic models as embeddings
# Generated from chapters/15-embeddings.qmd by scripts/purl-chapters.R. Do not edit by hand.
# Run from the root of the guide's repository.

library(tidyverse)
library(tidytext)
library(tidylda)
library(patchwork)

source("R/helpers.R")
source("R/sbir-dtm.R")

sbir <- load_sbir()

dtm <- sbir_dtm(sbir)

words <- colnames(dtm)[!str_detect(colnames(dtm), " ")]

tokens <- sbir |>
  select(award_id, abstract) |>
  unnest_tokens(word, abstract) |>
  group_by(award_id) |>
  mutate(position = row_number()) |>
  ungroup() |>
  filter(word %in% words)

window <- 5

co_occurrences <- tokens |>
  inner_join(
    tokens,
    by = "award_id",
    suffix = c("", "_context"),
    relationship = "many-to-many"
  ) |>
  filter(
    abs(position - position_context) <= window,
    position != position_context
  ) |>
  count(word, word_context)

tcm <- cast_sparse(co_occurrences, word, word_context, n)

dim(tcm)

set.seed(1983)

embedding_model <- tidylda(
  data = tcm,
  k = 50,
  iterations = 1000,
  burnin = 800,
  threads = 4,
  verbose = FALSE
)

# Name each topic by its three most probable context words
topic_names <- tidy(embedding_model, matrix = "beta") |>
  group_by(topic) |>
  slice_max(beta, n = 3, with_ties = FALSE) |>
  summarise(name = paste(token, collapse = ", "))

example_topics <- c(23, 22, 26, 20, 34, 43)

tidy(embedding_model, matrix = "beta") |>
  filter(topic %in% example_topics) |>
  group_by(topic) |>
  slice_max(beta, n = 8, with_ties = FALSE) |>
  ungroup() |>
  mutate(
    topic = factor(topic, levels = example_topics, labels = paste("Topic", example_topics)),
    token = reorder_within(token, beta, topic)
  ) |>
  ggplot(aes(beta, token)) +
  geom_col(fill = okabe_ito[5]) +
  facet_wrap(~ topic, scales = "free_y", ncol = 3) +
  scale_y_reordered() +
  labs(x = "Probability of the context word in the topic", y = NULL) +
  theme_guide()

sense_words <- c("cell", "model", "resistance", "agent")

embedding_model$theta[sense_words, ] |>
  as_tibble(rownames = "word") |>
  pivot_longer(-word, names_to = "topic", values_to = "theta") |>
  mutate(topic = as.numeric(topic)) |>
  group_by(word) |>
  slice_max(theta, n = 4, with_ties = FALSE) |>
  ungroup() |>
  left_join(topic_names, by = "topic") |>
  mutate(
    word = factor(word, levels = sense_words),
    name = reorder_within(name, theta, word)
  ) |>
  ggplot(aes(theta, name)) +
  geom_col(fill = okabe_ito[5]) +
  facet_wrap(~ word, scales = "free_y", ncol = 2) +
  scale_y_reordered() +
  labs(x = "Share of the word's embedding", y = NULL) +
  theme_guide()

word_counts <- count(tokens, word)

frequent <- word_counts$word[word_counts$n >= 50]

embeddings <- embedding_model$theta[frequent, ]

nearest_words <- function(word, n = 8) {
  distance <- hellinger_between(embeddings[word, , drop = FALSE], embeddings)[1, ]

  tibble(query = word, neighbor = names(distance), distance = distance) |>
    filter(neighbor != word) |>
    slice_min(distance, n = n, with_ties = FALSE)
}

query_words <- c("battery", "vaccine", "drone", "cancer", "satellite", "quantum")

neighbors <- map_dfr(query_words, nearest_words)

neighbors |>
  mutate(
    query = factor(query, levels = query_words),
    neighbor = reorder_within(neighbor, -distance, query)
  ) |>
  ggplot(aes(distance, neighbor)) +
  geom_col(fill = okabe_ito[5]) +
  facet_wrap(~ query, scales = "free_y", ncol = 3) +
  scale_y_reordered() +
  labs(x = "Hellinger distance", y = NULL) +
  theme_guide()

map_words <- embedding_model$theta[frequent, example_topics] |>
  as_tibble(rownames = "word") |>
  pivot_longer(-word, names_to = "topic", values_to = "theta") |>
  group_by(topic) |>
  slice_max(theta, n = 10, with_ties = FALSE) |>
  ungroup() |>
  distinct(word, .keep_all = TRUE)

components <- prcomp(sqrt(embedding_model$theta[map_words$word, ]))

map_words |>
  mutate(
    pc1 = components$x[word, 1],
    pc2 = components$x[word, 2],
    topic = factor(topic, levels = example_topics, labels = paste("Topic", example_topics))
  ) |>
  ggplot(aes(pc1, pc2, color = topic, label = word)) +
  geom_point(size = 1) +
  ggrepel::geom_text_repel(size = 3, seed = 1, max.overlaps = Inf, show.legend = FALSE) +
  scale_color_manual(values = okabe_ito[c(1, 2, 3, 5, 6, 7)]) +
  labs(x = "First principal component", y = "Second principal component", color = NULL) +
  theme_guide()

dtm_words <- dtm[, intersect(words, colnames(embedding_model$beta))]

document_embeddings <- predict(
  embedding_model,
  new_data = dtm_words,
  method = "mh",
  iterations = 200,
  burnin = 150,
  threads = 4,
  verbose = FALSE
)

example <- "sbir013208"

document_embeddings[example, ] |>
  enframe(name = "topic", value = "theta") |>
  mutate(topic = as.numeric(topic)) |>
  slice_max(theta, n = 8) |>
  left_join(topic_names, by = "topic") |>
  ggplot(aes(theta, fct_reorder(name, theta))) +
  geom_col(fill = okabe_ito[5]) +
  labs(x = "Share of the award's embedding", y = NULL) +
  theme_guide()

distance <- hellinger_between(
  document_embeddings[example, , drop = FALSE],
  document_embeddings
)[1, ]

tibble(award_id = names(distance), distance = distance) |>
  arrange(distance) |>
  slice(2:6) |>
  left_join(select(sbir, award_id, award_title, agency), by = "award_id")
