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

#' The topic in which a term is most probable
#'
#' @param model A fitted tidylda model.
#' @param term A single term, such as "drug".
#' @return The topic number.
key_topic <- function(model, term) {
  if (!term %in% colnames(model$beta)) {
    stop("'", term, "' is not in the model's vocabulary.")
  }

  unname(which.max(model$beta[, term]))
}

#' Match hand-written labels to a model's topics
#'
#' @param model A fitted tidylda model.
#' @param keys A tibble with columns key (a term) and label.
#' @return A tibble with columns topic and label, one row per topic.
label_topics <- function(model, keys = sbir_label_keys) {
  labels <- keys |>
    dplyr::mutate(topic = purrr::map_dbl(key, \(k) key_topic(model, k))) |>
    dplyr::select(topic, label) |>
    dplyr::arrange(topic)

  if (anyDuplicated(labels$topic) || nrow(labels) != nrow(model$beta)) {
    stop("The label keys do not pick out one topic each. Check them against the model.")
  }

  labels
}

# Names for families of topics, found by clustering topics in chapter 4.
# Each family is named for one topic it contains, again keyed to a term.
sbir_family_keys <- tibble::tribble(
  ~key,               ~family,
  "spacecraft",       "Aerospace and engineering",
  "co2",              "Energy, materials, and environment",
  "laser",            "Sensing, electronics, and photonics",
  "cybersecurity",    "Software, AI, and defense operations",
  "drug",             "Biomedicine",
  "mental health",    "Health and education services"
)

#' Name clusters of topics
#'
#' @param model A fitted tidylda model.
#' @param clusters A tibble with columns topic and cluster, one row per topic.
#' @param keys A tibble with columns key (a term) and family.
#' @return `clusters` with a family column added.
name_families <- function(model, clusters, keys = sbir_family_keys) {
  names <- keys |>
    dplyr::mutate(topic = purrr::map_dbl(key, \(k) key_topic(model, k))) |>
    dplyr::inner_join(clusters, by = "topic") |>
    dplyr::select(cluster, family)

  if (anyDuplicated(names$cluster) || nrow(names) != dplyr::n_distinct(clusters$cluster)) {
    stop("The family keys do not pick out one cluster each. Check them against the clusters.")
  }

  dplyr::left_join(clusters, names, by = "cluster")
}
