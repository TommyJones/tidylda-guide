# Chapter 13 - Validating and reporting
# Generated from chapters/13-validation.qmd by scripts/purl-chapters.R. Do not edit by hand.
# Run from the root of the guide's repository.

library(tidyverse)
library(tidytext)
library(tidylda)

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

make_word_intrusion <- function(model, n_words = 5) {
  beta <- tidy(model, matrix = "beta")

  top_words <- beta |>
    group_by(topic) |>
    slice_max(beta, n = n_words, with_ties = FALSE) |>
    ungroup()

  map_dfr(unique(top_words$topic), \(k) {
    own <- filter(top_words, topic == k)$token

    # An intruder: in the top words of another topic, and in the bottom half
    # of this topic's words. Often more than half of a topic's words have only
    # the prior's small share, so the median is also the minimum; hence <=.
    this_topic <- filter(beta, topic == k)
    unlikely_here <- this_topic$token[this_topic$beta <= median(this_topic$beta)]

    candidates <- top_words |>
      filter(topic != k, token %in% unlikely_here) |>
      pull(token)

    intruder <- sample(candidates, 1)

    tibble(
      task = k,
      words = paste(sample(c(own, intruder)), collapse = ", "),
      intruder = intruder
    )
  })
}

set.seed(1)
word_tasks <- make_word_intrusion(model)

head(word_tasks)

# # Each rater's responses: one row per task, with the word they chose
# responses <- read_csv("word-intrusion-responses.csv")
# 
# responses |>
#   left_join(word_tasks, by = "task") |>
#   group_by(task) |>
#   summarise(model_precision = mean(choice == intruder))

make_topic_intrusion <- function(model, documents, n_tasks = 20) {
  topic_words <- model$summary |>
    select(topic, top_terms)

  sampled <- sample(rownames(model$theta), n_tasks)

  map_dfr(sampled, \(doc) {
    shares <- model$theta[doc, ]
    present <- order(shares, decreasing = TRUE)[1:3]
    intruder <- sample(which(shares < 0.01), 1)

    tibble(
      award_id = doc,
      abstract = documents$abstract[documents$award_id == doc],
      topics = list(sample(c(present, intruder))),
      intruder = intruder
    )
  }) |>
    mutate(
      choices = map_chr(topics, \(t) {
        paste(topic_words$top_terms[t], collapse = " | ")
      })
    )
}

set.seed(1)
topic_tasks <- make_topic_intrusion(model, sbir)

topic_tasks |>
  select(award_id, choices, intruder) |>
  head(3)

glance(model)

model$call

packageVersion("tidylda")

# The final estimates of the priors
c(alpha_sum = sum(model$alpha), eta = model$eta)

format(object.size(model), units = "MB")
