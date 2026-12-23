# Chapter 9 - Updating a model
# Generated from chapters/09-refit.qmd by scripts/purl-chapters.R. Do not edit by hand.
# Run from the root of the guide's repository.

library(tidyverse)
library(tidytext)
library(tidylda)

source("R/helpers.R")
source("R/sbir-dtm.R")

sbir <- load_sbir()

train <- filter(sbir, award_year <= 2022)

new_awards <- filter(sbir, award_year == 2023)

dtm_train <- sbir_dtm(train)

set.seed(1983)

base_model <- tidylda(
  data = dtm_train,
  k = 50,
  iterations = 2000,
  burnin = 1600,
  estimate_alpha = 10,
  estimate_eta = 10,
  calc_r2 = TRUE,
  threads = 4,
  verbose = FALSE
)

dtm_new <- sbir_dtm(new_awards, min_docs_word = 2, min_docs_bigram = 3)

new_vocabulary <- setdiff(colnames(dtm_new), colnames(base_model$beta))

c(
  terms_in_2023 = ncol(dtm_new),
  not_in_base_model = length(new_vocabulary)
)

set.seed(1983)

updated_model <- refit(
  object = base_model,
  new_data = dtm_new,
  iterations = 1000,
  burnin = 800,
  prior_weight = 1,
  calc_r2 = TRUE,
  threads = 4,
  verbose = FALSE
)

updated_model

weights <- c(0.01, 0.03, 0.1, 0.3, 1, 3, 10, NA)

weight_sweep <- tibble(prior_weight = weights, model = vector("list", length(weights)))

for (i in seq_along(weights)) {
  set.seed(1983)

  weight_sweep$model[[i]] <- refit(
    object = base_model,
    new_data = dtm_new,
    iterations = 1000,
    burnin = 800,
    prior_weight = weights[i],
    calc_r2 = TRUE,
    threads = 4,
    verbose = FALSE
  )
}

pad_beta <- function(beta, vocabulary) {
  padded <- matrix(0, nrow(beta), length(vocabulary), dimnames = list(rownames(beta), vocabulary))
  padded[, colnames(beta)] <- beta
  padded
}

topic_drift <- function(updated) {
  k <- nrow(base_model$beta)
  before <- pad_beta(base_model$beta, colnames(updated$beta))
  after <- updated$beta[seq_len(k), ]
  sqrt(rowSums((sqrt(before) - sqrt(after))^2)) / sqrt(2)
}

weight_results <- weight_sweep |>
  mutate(
    weight = if_else(is.na(prior_weight), "NA", as.character(prior_weight)),
    weight = fct_inorder(weight),
    drift = map(model, topic_drift),
    r2 = map_dbl(model, "r2")
  )

library(patchwork)

drift_plot <- weight_results |>
  select(weight, drift) |>
  unnest(drift) |>
  ggplot(aes(weight, drift)) +
  geom_point(
    position = position_jitter(width = 0.15, height = 0, seed = 1),
    color = okabe_ito[5], alpha = 0.6
  ) +
  labs(x = "Prior weight", y = "Hellinger distance from base topic") +
  theme_guide()

r2_plot <- weight_results |>
  ggplot(aes(weight, r2, group = 1)) +
  # NA is not on the same scale as the numeric weights, so no line to it
  geom_line(data = \(d) filter(d, !is.na(prior_weight)), color = okabe_ito[5]) +
  geom_point(color = okabe_ito[5]) +
  labs(x = "Prior weight", y = "R² on 2023 awards") +
  theme_guide()

drift_plot + r2_plot

updated_drift <- topic_drift(updated_model)

tibble(
  topic = seq_along(updated_drift),
  drift = updated_drift,
  before = base_model$summary$top_terms,
  after = updated_model$summary$top_terms[seq_along(updated_drift)]
) |>
  arrange(desc(drift)) |>
  head(3) |>
  pivot_longer(c(before, after), names_to = "model", values_to = "top_terms") |>
  print(width = Inf)

new_word_counts <- tibble(
  term = new_vocabulary,
  count = Matrix::colSums(dtm_new[, new_vocabulary])
)

new_word_topics <- tidy(updated_model, matrix = "lambda") |>
  filter(token %in% new_vocabulary) |>
  group_by(token) |>
  slice_max(lambda, n = 1, with_ties = FALSE) |>
  ungroup() |>
  left_join(new_word_counts, by = c("token" = "term")) |>
  left_join(
    updated_model$summary |> select(topic, top_terms),
    by = "topic"
  )

new_word_topics |>
  arrange(desc(count)) |>
  select(token, count, topic, lambda, top_terms) |>
  head(12)

set.seed(1983)

expanded_model <- refit(
  object = base_model,
  new_data = dtm_new,
  iterations = 1000,
  burnin = 800,
  prior_weight = 1,
  additional_k = 2,
  estimate_eta = 10,
  calc_r2 = TRUE,
  threads = 4,
  verbose = FALSE
)

tail(expanded_model$hyperparameter_trace, 3)

added <- seq(nrow(base_model$beta) + 1, nrow(expanded_model$beta))

expanded_topics <- expanded_model$summary |>
  mutate(
    origin = if_else(topic %in% added, "Added", "From base model"),
    label = if_else(
      topic %in% added,
      map_chr(topic, \(k) {
        paste(names(sort(expanded_model$beta[k, ], decreasing = TRUE))[1:5],
              collapse = ", ")
      }),
      NA_character_
    )
  )

expanded_topics |>
  ggplot(aes(prevalence, coherence, color = origin)) +
  geom_point(size = 2.5) +
  # Labels go up into the empty space, with lines down to the points
  ggrepel::geom_label_repel(
    aes(label = label),
    data = \(d) filter(d, origin == "Added"),
    nudge_y = 0.36, direction = "y", size = 3.3, seed = 1,
    label.size = 0, fill = "white", show.legend = FALSE
  ) +
  scale_x_log10(labels = \(x) paste0(x, "%")) +
  scale_color_manual(
    values = c("Added" = okabe_ito[1], "From base model" = okabe_ito[8])
  ) +
  labs(x = "Prevalence (log scale)", y = "Coherence", color = NULL) +
  theme_guide() +
  theme(legend.position = "top")
