# Chapter 15 - Topic models as embeddings
# Generated from chapters/15-embeddings.qmd by scripts/purl-chapters.R. Do not edit by hand.
# Run from the root of the guide's repository.

library(tidyverse)
library(tidytext)
library(tidylda)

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

embedding_model$summary |>
  arrange(desc(coherence)) |>
  head(8)

word_counts <- count(tokens, word)

frequent <- word_counts$word[word_counts$n >= 50]

embeddings <- embedding_model$theta[frequent, ]

nearest_words <- function(word, n = 8) {
  distance <- hellinger_between(embeddings[word, , drop = FALSE], embeddings)[1, ]
  names(sort(distance))[2:(n + 1)]
}

tibble(word = c("battery", "vaccine", "drone", "cancer", "satellite", "quantum")) |>
  mutate(neighbors = map_chr(word, \(w) paste(nearest_words(w), collapse = ", ")))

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

distance <- hellinger_between(
  document_embeddings[example, , drop = FALSE],
  document_embeddings
)[1, ]

tibble(award_id = names(distance), distance = distance) |>
  arrange(distance) |>
  slice(2:6) |>
  left_join(select(sbir, award_id, award_title, agency), by = "award_id")
