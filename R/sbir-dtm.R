# The document-term matrix built step by step in chapter 2, as one function.
# Later chapters call sbir_dtm() so they can start where chapter 2 ended.

library(dplyr)
library(stringr)
library(tidyr)
library(tidytext)

# Template sentences that agencies require of applicants
sbir_boilerplate <- c(
  "This award reflects NSF.s statutory mission.*?review criteria\\.?",
  "The broader impacts?( ?/ ?commercial potential)? of this",
  "The intellectual merit of this (project|proposal)",
  "Small Business (Innovation Research|Technology Transfer)( \\((SBIR|STTR)\\))?",
  "Project Summary( ?/ ?Abstract)?",
  "Project Narrative",
  "Approved for Public Release[ |]*[0-9]+-MDA-[0-9]+ ?\\([^)]*\\)"
)

# Words that describe the proposal rather than the research
sbir_proposal_words <- c(
  "phase", "ii", "sbir", "sttr", "project", "proposed", "propose", "proposes",
  "develop", "developed", "developing", "development", "technology",
  "technologies", "commercial", "commercialization", "potential",
  "feasibility", "prototype", "effort", "innovative", "innovation", "aim",
  "aims", "award", "broader", "impact", "impacts", "merit"
)

#' Count the terms in SBIR awards
#'
#' @param sbir A data frame of awards with award_id, award_title, and abstract.
#' @return A tibble with one row per award and term: award_id, term, n.
sbir_term_counts <- function(sbir) {
  sbir_stop_words <- bind_rows(
    stop_words,
    tibble(word = sbir_proposal_words, lexicon = "sbir")
  )

  is_number <- function(x) str_detect(x, "^[0-9.,]+$")

  sbir_text <- sbir |>
    mutate(
      text = paste(award_title, abstract),
      text = str_remove_all(
        text,
        regex(paste(sbir_boilerplate, collapse = "|"), ignore_case = TRUE)
      )
    ) |>
    select(award_id, text)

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

  bind_rows(unigrams, bigrams) |>
    count(award_id, term)
}

#' Build the SBIR document-term matrix
#'
#' @param sbir A data frame of awards with award_id, award_title, and abstract.
#' @param min_docs_word Keep single words used in at least this many awards.
#' @param min_docs_bigram Keep bigrams used in at least this many awards.
#' @return A sparse dgCMatrix with one row per award and one column per term.
sbir_dtm <- function(sbir, min_docs_word = 5, min_docs_bigram = 10) {
  term_counts <- sbir_term_counts(sbir)

  vocabulary <- term_counts |>
    count(term, name = "n_docs") |>
    filter(n_docs >= if_else(str_detect(term, " "), min_docs_bigram, min_docs_word))

  term_counts |>
    semi_join(vocabulary, by = "term") |>
    cast_sparse(award_id, term, n)
}
