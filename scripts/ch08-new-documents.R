# Chapter 8 - New documents
# Generated from chapters/08-new-documents.qmd by scripts/purl-chapters.R. Do not edit by hand.
# Run from the root of the guide's repository.

library(tidyverse)
library(tidytext)
library(tidylda)

source("R/helpers.R")
source("R/sbir-dtm.R")

sbir <- load_sbir()

train <- filter(sbir, award_year <= 2022)

test <- filter(sbir, award_year == 2023)

c(train = nrow(train), test = nrow(test))

dtm_train <- sbir_dtm(train)

test_terms <- sbir_term_counts(test)

dtm_test <- cast_sparse(test_terms, award_id, term, n)

dim(dtm_train)

dim(dtm_test)

set.seed(1983)

model <- tidylda(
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

model

test_known <- test_terms |>
  mutate(known = term %in% colnames(model$beta)) |>
  summarise(share = sum(n[known]) / sum(n)) |>
  pull(share)

# For comparison: the share of training tokens that survived pruning
train_kept <- sum(dtm_train) / sum(sbir_term_counts(train)$n)

c(test_known = test_known, train_kept = train_kept)

theta_mh <- predict(
  model,
  new_data = dtm_test,
  method = "mh",
  iterations = 200,
  burnin = 150,
  threads = 4,
  verbose = FALSE
)

theta_dot <- predict(model, new_data = dtm_test, method = "dot")

dim(theta_mh)

set.seed(1)

check <- sample(rownames(dtm_train), 500)

recovered <- list(
  mh = predict(
    model,
    new_data = dtm_train[check, ],
    method = "mh",
    iterations = 200,
    burnin = 150,
    threads = 4,
    verbose = FALSE
  ),
  dot = predict(model, new_data = dtm_train[check, ], method = "dot")
)

hellinger_rows <- function(a, b) {
  sqrt(rowSums((sqrt(a) - sqrt(b))^2)) / sqrt(2)
}

recovery <- imap_dfr(recovered, \(prediction, method) {
  tibble(
    method = method,
    distance = hellinger_rows(prediction, model$theta[check, ])
  )
})

recovery |>
  group_by(method) |>
  summarise(median_distance = median(distance))

recovery |>
  ggplot(aes(distance)) +
  geom_histogram(binwidth = 0.02, fill = okabe_ito[5]) +
  facet_wrap(~ method, ncol = 1) +
  labs(x = "Hellinger distance from fitted theta", y = "Awards") +
  theme_guide()

tibble(
  method = c("mh", "dot"),
  average_largest_topic = c(
    mean(apply(theta_mh, 1, max)),
    mean(apply(theta_dot, 1, max))
  )
)

vocabulary <- colnames(model$beta)

missing_terms <- setdiff(vocabulary, colnames(dtm_test))

dtm_test_aligned <- cbind(
  dtm_test[, intersect(colnames(dtm_test), vocabulary)],
  Matrix::Matrix(
    0,
    nrow = nrow(dtm_test),
    ncol = length(missing_terms),
    sparse = TRUE,
    dimnames = list(NULL, missing_terms)
  )
)[, vocabulary]

held_out_r2 <- function(theta, dtm) {
  mvrsquared::calc_rsquared(
    y = dtm,
    yhat = list(x = Matrix::rowSums(dtm) * theta[rownames(dtm), ], w = model$beta)
  )
}

tibble(
  data = c("Training (2019-2022)", "Test (2023), mh", "Test (2023), dot"),
  r2 = c(
    model$r2,
    held_out_r2(theta_mh, dtm_test_aligned),
    held_out_r2(theta_dot, dtm_test_aligned)
  )
)

predicted_class <- predict(
  model,
  new_data = dtm_test,
  type = "class",
  method = "mh",
  iterations = 200,
  burnin = 150,
  threads = 4,
  verbose = FALSE
)

head(predicted_class)

predict(
  model,
  new_data = dtm_test[1:2, ],
  type = "distribution",
  method = "mh",
  iterations = 200,
  burnin = 150,
  times = 100,
  verbose = FALSE
)

nonsense <- Matrix::sparseMatrix(
  i = 1,
  j = 1,
  x = 3,
  dims = c(1, 1),
  dimnames = list("new award", "zymurgy")
)

predict(model, new_data = nonsense, method = "dot")

theta_train_mh <- predict(
  model,
  new_data = dtm_train,
  method = "mh",
  iterations = 200,
  burnin = 150,
  threads = 4,
  verbose = FALSE
)

top_three <- model$summary |>
  mutate(name = map_chr(str_split(top_terms, ", "), \(terms) paste(terms[1:3], collapse = ", ")))

bind_rows(
  tibble(period = "2019-2022", topic = seq_len(ncol(theta_train_mh)), share = colMeans(theta_train_mh)),
  tibble(period = "2023", topic = seq_len(ncol(theta_mh)), share = colMeans(theta_mh))
) |>
  left_join(select(top_three, topic, name), by = "topic") |>
  ggplot(aes(share, fct_reorder(name, share), color = period)) +
  geom_line(aes(group = name), color = "gray70") +
  geom_point(size = 2.5) +
  scale_color_manual(values = okabe_ito[c(1, 5)]) +
  scale_x_continuous(labels = scales::label_percent()) +
  labs(x = "Average share of an award", y = NULL, color = NULL) +
  theme_guide() +
  theme(legend.position = "top")
