# Chapter 2 - From text to a document-term matrix
# Generated from chapters/02-text-to-dtm.qmd by scripts/purl-chapters.R. Do not edit by hand.
# Run from the root of the guide's repository.

# As in chapter 1, the text refers to topics by their words, not their
# numbers, so it stays correct if the topics are renumbered.

library(tidyverse)
library(tidytext)
library(tidylda)

source("R/helpers.R")

sbir <- load_sbir()

raw_words <- sbir |>
  transmute(award_id, text = paste(award_title, abstract)) |>
  unnest_tokens(output = word, input = text)

doc_lengths <- count(raw_words, award_id)

summary(doc_lengths$n)

word_freq <- raw_words |>
  count(word, sort = TRUE) |>
  mutate(rank = row_number(), frequency = n / sum(n))

bigram_freq <- sbir |>
  transmute(award_id, text = paste(award_title, abstract)) |>
  unnest_tokens(output = term, input = text, token = "ngrams", n = 2) |>
  filter(!is.na(term)) |>
  count(term, sort = TRUE)

zipf <- bind_rows(
  "Words" = select(word_freq, term = word, n),
  "Words and bigrams" = bind_rows(select(word_freq, term = word, n), bigram_freq),
  .id = "list"
) |>
  group_by(list) |>
  arrange(desc(n), .by_group = TRUE) |>
  mutate(rank = row_number(), frequency = n / sum(n)) |>
  ungroup()

# Fit a straight line on log scales to points spread evenly in log rank, so
# the long tail does not dominate the fit
zipf_fits <- zipf |>
  group_by(list) |>
  filter(rank %in% unique(round(10^seq(0, log10(n()), length.out = 200)))) |>
  summarise(
    fit = list(lm(log10(frequency) ~ log10(rank))),
    intercept = coef(fit[[1]])[1],
    slope = coef(fit[[1]])[2],
    r_squared = summary(fit[[1]])$r.squared
  ) |>
  select(-fit)

zipf |>
  ggplot(aes(rank, frequency, color = list)) +
  geom_abline(
    data = zipf_fits,
    aes(intercept = intercept, slope = slope, color = list),
    linetype = 2, show.legend = FALSE
  ) +
  geom_line(linewidth = 1) +
  scale_x_log10(labels = scales::label_comma()) +
  scale_y_log10(labels = label_log_percent) +
  scale_color_manual(values = okabe_ito[c(5, 6)], name = NULL) +
  labs(x = "Rank", y = "Share of all terms in the list") +
  theme_guide() +
  theme(legend.position = "top")

zipf_fits

sbir |>
  mutate(text = paste(award_title, abstract)) |>
  unnest_tokens(output = bigram, input = text, token = "ngrams", n = 2) |>
  filter(!is.na(bigram)) |>
  distinct(award_id, bigram) |>
  separate_wider_delim(bigram, " ", names = c("word1", "word2"), cols_remove = FALSE) |>
  filter(!word1 %in% stop_words$word, !word2 %in% stop_words$word) |>
  count(bigram, sort = TRUE) |>
  print(n = 20)

boilerplate <- c(
  "This award reflects NSF.s statutory mission.*?review criteria\\.?",
  "The broader impacts?( ?/ ?commercial potential)? of this",
  "The intellectual merit of this (project|proposal)",
  "Small Business (Innovation Research|Technology Transfer)( \\((SBIR|STTR)\\))?",
  "Project Summary( ?/ ?Abstract)?",
  "Project Narrative",
  "Approved for Public Release[ |]*[0-9]+-MDA-[0-9]+ ?\\([^)]*\\)"
)

sbir_text <- sbir |>
  mutate(
    text = paste(award_title, abstract),
    text = str_remove_all(
      text,
      regex(paste(boilerplate, collapse = "|"), ignore_case = TRUE)
    )
  ) |>
  select(award_id, text)

# How many awards still contain NSF's closing sentence?
sum(str_detect(sbir_text$text, "statutory mission"))

raw_words |>
  anti_join(stop_words, by = "word") |>
  distinct(award_id, word) |>
  count(word, sort = TRUE) |>
  slice_head(n = 25) |>
  mutate(share = n / nrow(sbir), word = fct_reorder(word, share)) |>
  ggplot(aes(share, word)) +
  geom_col(fill = okabe_ito[5]) +
  scale_x_continuous(labels = scales::label_percent()) +
  labs(x = "Share of awards using the word", y = NULL) +
  theme_guide()

proposal_words <- c(
  "phase", "ii", "sbir", "sttr", "project", "proposed", "propose", "proposes",
  "develop", "developed", "developing", "development", "technology",
  "technologies", "commercial", "commercialization", "potential",
  "feasibility", "prototype", "effort", "innovative", "innovation", "aim",
  "aims", "award", "broader", "impact", "impacts", "merit"
)

sbir_stop_words <- bind_rows(
  stop_words,
  tibble(word = proposal_words, lexicon = "sbir")
)

raw_words |>
  filter(str_detect(word, "[0-9]"), str_detect(word, "[a-z]")) |>
  anti_join(stop_words, by = "word") |>
  distinct(award_id, word) |>
  count(word, sort = TRUE) |>
  slice_head(n = 10)

is_number <- function(x) str_detect(x, "^[0-9.,]+$")

unigrams <- sbir_text |>
  unnest_tokens(output = term, input = text) |>
  anti_join(sbir_stop_words, by = c("term" = "word")) |>
  filter(!is_number(term))

bigrams <- sbir_text |>
  unnest_tokens(output = term, input = text, token = "ngrams", n = 2) |>
  filter(!is.na(term)) |>
  separate_wider_delim(term, " ", names = c("word1", "word2"), cols_remove = FALSE) |>
  filter(
    !word1 %in% sbir_stop_words$word, !word2 %in% sbir_stop_words$word,
    !is_number(word1), !is_number(word2)
  ) |>
  select(award_id, term)

term_counts <- bind_rows(unigrams, bigrams) |>
  count(award_id, term)

term_docs <- term_counts |>
  group_by(term) |>
  summarise(n_docs = n(), n_tokens = sum(n))

word_docs <- filter(term_docs, !str_detect(term, " "))

pruning <- tibble(min_docs = c(1, 2, 3, 5, 10, 20)) |>
  mutate(
    vocabulary = map_int(min_docs, \(m) sum(word_docs$n_docs >= m)),
    share_of_text = map_dbl(
      min_docs,
      \(m) sum(word_docs$n_tokens[word_docs$n_docs >= m]) / sum(word_docs$n_tokens)
    )
  )

pruning

vocabulary <- term_docs |>
  filter(n_docs >= if_else(str_detect(term, " "), 10, 5))

dtm <- term_counts |>
  semi_join(vocabulary, by = "term") |>
  cast_sparse(award_id, term, n)

dim(dtm)

# How many of the terms are bigrams?
sum(str_detect(colnames(dtm), " "))

dtm_basic <- raw_words |>
  anti_join(stop_words, by = "word") |>
  filter(!str_detect(word, "[0-9]")) |>
  count(award_id, word) |>
  add_count(word, name = "n_docs") |>
  filter(n_docs >= 5) |>
  cast_sparse(award_id, word, n)

fit_model <- function(data) {
  tidylda(
    data = data,
    k = 50,
    iterations = 1000,
    burnin = 800,
    calc_r2 = TRUE,
    verbose = FALSE
  )
}

set.seed(1983)
model_basic <- fit_model(dtm_basic)

set.seed(1983)
model <- fit_model(dtm)

# The topic in model m with the most probability on the given terms
topic_of <- function(m, ...) {
  tidy(m, matrix = "beta") |>
    filter(token %in% c(...)) |>
    group_by(topic) |>
    summarise(p = sum(beta)) |>
    slice_max(p, n = 1) |>
    pull(topic)
}

# A topic's first few top terms, in italics, for the text
top_words <- function(m, topic, n = 4) {
  m$summary$top_terms[m$summary$topic == topic] |>
    str_remove(", \\.\\.\\.$") |>
    str_split_1(", ") |>
    head(n) |>
    paste0("*", x = _, "*") |>
    paste(collapse = ", ")
}

top_terms <- tidy(model, matrix = "beta") |>
  group_by(topic) |>
  slice_max(beta, n = 8, with_ties = FALSE) |>
  ungroup()

top_terms |>
  mutate(token = reorder_within(token, beta, topic)) |>
  ggplot(aes(beta, token)) +
  geom_col(fill = okabe_ito[5]) +
  facet_wrap(~ topic, scales = "free_y", ncol = 5) +
  scale_y_reordered() +
  scale_x_continuous(breaks = c(0, 0.05)) +
  labs(x = "P(term | topic)", y = NULL) +
  theme_guide(base_size = 8)

tibble(
  matrix = c("chapter 1", "this chapter"),
  terms = c(ncol(dtm_basic), ncol(dtm)),
  mean_coherence = c(
    mean(model_basic$summary$coherence),
    mean(model$summary$coherence)
  ),
  r2 = c(model_basic$r2, model$r2)
)

topic_labels <- top_terms |>
  group_by(topic) |>
  summarise(label = paste(token[1:3], collapse = " · ")) |>
  mutate(label = paste0(topic, ": ", label))

top_agencies <- names(sort(table(sbir$agency), decreasing = TRUE))[1:5]

agency_topics <- tidy(model, matrix = "theta") |>
  rename(award_id = document) |>
  left_join(select(sbir, award_id, agency), by = "award_id") |>
  filter(agency %in% top_agencies) |>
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

nsf_top <- agency_topics |>
  filter(agency == "National Science Foundation") |>
  slice_max(prevalence, n = 1)

library(tok)

gpt2 <- tokenizer$from_pretrained("gpt2")

gpt2$get_vocab_size()

example <- gpt2$encode(
  "An electrolyzer for hydrogen from offshore wind, using CRISPR immunotherapy."
)

map_chr(example$ids, \(id) gpt2$decode(id))

encodings <- gpt2$encode_batch(paste(sbir$award_title, sbir$abstract))

bpe_counts <- tibble(
  award_id = sbir$award_id,
  id = map(encodings, "ids")
) |>
  unnest(id) |>
  count(award_id, id)

bpe_dtm <- Matrix::sparseMatrix(
  i = match(bpe_counts$award_id, sbir$award_id),
  j = bpe_counts$id + 1, # token ids start at 0
  x = bpe_counts$n,
  dims = c(nrow(sbir), gpt2$get_vocab_size()),
  dimnames = list(sbir$award_id, NULL)
)

dim(bpe_dtm)

bpe_freq <- tibble(n = sort(Matrix::colSums(bpe_dtm), decreasing = TRUE)) |>
  filter(n > 0) |>
  mutate(rank = row_number(), frequency = n / sum(n))

bind_rows(
  `Words` = select(word_freq, rank, frequency),
  `GPT-2 tokens` = select(bpe_freq, rank, frequency),
  .id = "tokenizer"
) |>
  ggplot(aes(rank, frequency, color = tokenizer)) +
  geom_line(linewidth = 1) +
  scale_x_log10(labels = scales::label_comma()) +
  scale_y_log10(labels = label_log_percent) +
  scale_color_manual(values = okabe_ito[c(1, 5)]) +
  labs(x = "Rank", y = "Share of all tokens", color = NULL) +
  theme_guide() +
  theme(legend.position = "top")

source("R/sbir-dtm.R")

identical(sbir_dtm(sbir), dtm)
