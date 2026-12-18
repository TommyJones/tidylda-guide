# Topic labels for the 20-topic SBIR model, written by hand in chapter 3.
#
# Each label is keyed to a term that marks its topic, not to a topic number,
# so the labels follow the topics if a new seed or tidylda version renumbers
# them. label_topics() finds each term's topic in a fitted model.

sbir_label_keys <- tibble::tribble(
  ~key,               ~label,
  "requirements",     "Engineering and testing",
  "battery",          "Energy and batteries",
  "sensors",          "Sensors",
  "rf",               "RF and electronics",
  "machine learning", "Machine learning and AI",
  "cells",            "Cell and gene biology",
  "market",           "Markets, farms, and supply",
  "air force",        "Air Force missions",
  "cybersecurity",    "Software and cybersecurity",
  "diagnostic",       "Diagnostics",
  "manufacturing",    "Materials and manufacturing",
  "co2",              "Water, carbon, and chemistry",
  "laser",            "Lasers, optics, and quantum",
  "spacecraft",       "Space",
  "drug",             "Drugs and therapeutics",
  "brain",            "Neuroscience and pain",
  "students",         "Training and education",
  "surgical",         "Medical devices and surgery",
  "propulsion",       "Aircraft and propulsion",
  "mental health",    "Health care and behavior"
)

#' Match hand-written labels to a model's topics
#'
#' @param model A fitted tidylda model.
#' @param keys A tibble with columns key (a term) and label.
#' @return A tibble with columns topic and label, one row per topic.
label_topics <- function(model, keys = sbir_label_keys) {
  beta <- tidylda::tidy(model, matrix = "beta")

  labels <- keys |>
    dplyr::mutate(topic = purrr::map_dbl(key, \(k) {
      beta |>
        dplyr::filter(token == k) |>
        dplyr::slice_max(beta, n = 1, with_ties = FALSE) |>
        dplyr::pull(topic)
    })) |>
    dplyr::select(topic, label) |>
    dplyr::arrange(topic)

  if (anyDuplicated(labels$topic) || nrow(labels) != nrow(model$beta)) {
    stop("The label keys do not pick out one topic each. Check them against the model.")
  }

  labels
}
