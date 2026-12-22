# Chapter 3 - Reading a topic model
# Generated from chapters/03-reading.qmd by scripts/purl-chapters.R. Do not edit by hand.
# Run from the root of the guide's repository.

# The text refers to topics by their words, not their numbers, so it stays
# correct if the topics are renumbered.

library(tidyverse)
library(tidytext)
library(tidylda)
library(ggridges)

source("R/helpers.R")
source("R/sbir-dtm.R")

sbir <- load_sbir()

dtm <- sbir_dtm(sbir)

set.seed(1983)

model <- tidylda(
  data = dtm,
  k = 50,
  iterations = 1000,
  burnin = 800,
  calc_r2 = TRUE,
  verbose = FALSE
)

# The topic with the most probability on the given terms
topic_of <- function(...) {
  tidy(model, matrix = "beta") |>
    filter(token %in% c(...)) |>
    group_by(topic) |>
    summarise(p = sum(beta)) |>
    slice_max(p, n = 1) |>
    pull(topic)
}

t_navigation <- topic_of("navigation")
t_supply <- topic_of("nsn")
t_food <- topic_of("pest")
t_air_force <- topic_of("air force")

tidy(model, matrix = "lambda")

four_topics <- c(t_navigation, t_supply, t_food, t_air_force)

bind_rows(
  tidy(model, matrix = "beta") |> rename(value = beta) |> mutate(measure = "beta"),
  tidy(model, matrix = "lambda") |> rename(value = lambda) |> mutate(measure = "lambda")
) |>
  filter(topic %in% four_topics) |>
  group_by(measure, topic) |>
  slice_max(value, n = 8, with_ties = FALSE) |>
  ungroup() |>
  mutate(
    panel = paste0("topic ", topic, ", by ", measure),
    token = reorder_within(token, value, panel)
  ) |>
  ggplot(aes(value, token)) +
  geom_col(fill = okabe_ito[5]) +
  facet_wrap(~ panel, scales = "free", ncol = 2, dir = "v") +
  scale_y_reordered() +
  labs(x = NULL, y = NULL) +
  theme_guide(base_size = 9)

w <- 0.6

relevance <- tidy(model, matrix = "beta") |>
  left_join(tidy(model, matrix = "lambda"), by = c("topic", "token")) |>
  mutate(relevance = w * log(beta) + (1 - w) * log(lambda))

relevant_terms <- relevance |>
  group_by(topic) |>
  slice_max(relevance, n = 6, with_ties = FALSE) |>
  summarise(terms = paste(token, collapse = ", "))

relevant_terms |>
  print(n = 20)

label_keys <- tribble(
  ~key,                    ~label,
  "vaccine",               "Infectious disease and vaccines",
  "additive manufacturing", "Manufacturing and 3D printing",
  "pest",                  "Food and agriculture",
  "neutron",               "Radiation and detectors",
  "decision makers",       "Data analytics and decision support",
  "spacecraft",            "Space",
  "wastewater",            "Water, waste, and recycling",
  "lithium",               "Batteries; pain and opioids",
  "cmos",                  "Integrated circuits",
  "heat exchanger",        "Heat and thermal systems",
  "cfd",                   "Simulation and modeling",
  "weather",               "Weather and the atmosphere",
  "mass spectrometry",     "Chemical analysis and microscopy",
  "real time",             "Real-time sensing and data",
  "qubits",                "Quantum and photonics",
  "user interface",        "Software platforms and apps",
  "physician",             "Patient care",
  "artificial intelligence", "AI and robotics",
  "uas",                   "Drones and aircraft",
  "extreme environments",  "Hardware for harsh environments",
  "antenna",               "RF and antennas",
  "blockchain",            "Networks and secure communications",
  "design requirements",   "Engineering and testing",
  "supply chain",          "Supply chains and spare parts",
  "caregivers",            "Caregiving and family support",
  "digital twin",          "Maintenance and digital twins",
  "tumor",                 "Cancer",
  "prosthetic",            "Wearable and assistive devices",
  "inflammatory",          "Drug discovery and inflammation",
  "co2",                   "Carbon, gas, and fuels",
  "composites",            "Materials, composites, and coatings",
  "gps",                   "Navigation and control",
  "pharmacokinetics",      "Drugs and clinical trials",
  "assay",                 "Diagnostics",
  "health monitoring",     "Monitoring and sensors",
  "students",              "Training, VR, and education",
  "infrared",              "Radar and infrared sensing",
  "armor",                 "Protection and equipment",
  "brain",                 "Brain and neurology",
  "market",                "Markets and costs",
  "underwater",            "Undersea systems",
  "deep learning",         "Machine learning",
  "sequencing",            "Genomics and cell biology",
  "air force",             "Air Force missions",
  "microscope",            "Imaging",
  "mental health",         "Mental and behavioral health",
  "cyber",                 "Cybersecurity and situational awareness",
  "solar",                 "Solar power and the grid",
  "surgical",              "Surgery and wound healing",
  "heart failure",         "Heart, blood, and organs"
)

topic_labels <- label_keys |>
  mutate(topic = map_dbl(key, \(k) which.max(model$beta[, k]))) |>
  select(topic, label) |>
  arrange(topic)

# Each key should pick out a different topic
stopifnot(!anyDuplicated(topic_labels$topic))

topic_labels |>
  left_join(relevant_terms, by = "topic") |>
  print(n = 50, width = Inf)

source("R/sbir-labels.R")

identical(label_topics(model), topic_labels)

theta <- tidy(model, matrix = "theta") |>
  rename(award_id = document)

theta |>
  filter(topic %in% four_topics) |>
  group_by(topic) |>
  slice_max(theta, n = 3, with_ties = FALSE) |>
  ungroup() |>
  left_join(select(sbir, award_id, award_title), by = "award_id") |>
  left_join(topic_labels, by = "topic") |>
  select(label, theta, award_title) |>
  print(width = Inf)

prevalence <- theta |>
  group_by(topic) |>
  summarise(share_of_awards = mean(theta >= 0.1)) |>
  left_join(select(model$summary, topic, prevalence), by = "topic") |>
  left_join(topic_labels, by = "topic") |>
  mutate(prevalence = prevalence / 100, label = fct_reorder(label, prevalence))

prevalence |>
  ggplot(aes(y = label)) +
  geom_segment(aes(x = prevalence, xend = share_of_awards, yend = label), color = "gray70") +
  geom_point(aes(x = prevalence), color = okabe_ito[5], size = 3) +
  geom_point(aes(x = share_of_awards), color = okabe_ito[2], size = 3) +
  scale_x_continuous(labels = scales::label_percent()) +
  labs(x = NULL, y = NULL) +
  theme_guide()

award <- "sbir013208"

sbir |>
  filter(award_id == award) |>
  pull(award_title)

award_words <- tibble(
  document = award,
  term = colnames(dtm),
  n = dtm[award, ]
) |>
  filter(n > 0) |>
  uncount(n)

augment(model, data = award_words, type = "class") |>
  distinct(term, topic) |>
  left_join(topic_labels, by = "topic") |>
  group_by(label) |>
  summarise(n_words = n(), words = paste(sort(term), collapse = ", ")) |>
  arrange(desc(n_words)) |>
  print(width = Inf)

doc_length <- Matrix::rowSums(dtm)

air_force_awards <- theta |>
  filter(topic == t_air_force, theta > 0.5) |>
  mutate(length = doc_length[award_id])

pair <- bind_rows(
  slice_min(air_force_awards, length, n = 1, with_ties = FALSE),
  slice_max(air_force_awards, length, n = 1, with_ties = FALSE)
)

pair

draws <- posterior(
  model,
  matrix = "theta",
  which = match(pair$award_id, rownames(model$theta)),
  times = 1000
)

top_four <- theta |>
  filter(award_id %in% pair$award_id) |>
  group_by(award_id) |>
  slice_max(theta, n = 4, with_ties = FALSE) |>
  ungroup() |>
  select(award_id, topic)

draws |>
  rename(award_id = document) |>
  semi_join(top_four, by = c("award_id", "topic")) |>
  left_join(topic_labels, by = "topic") |>
  mutate(award = paste0(award_id, " (", doc_length[award_id], " terms)")) |>
  ggplot(aes(theta, label)) +
  geom_density_ridges(fill = okabe_ito[2], alpha = 0.7, scale = 1.2) +
  facet_wrap(~ award, ncol = 2) +
  scale_x_continuous(labels = scales::label_percent()) +
  labs(x = "Share of the award", y = NULL) +
  theme_guide()

air_force_words <- tidy(model, matrix = "beta") |>
  filter(topic == t_air_force) |>
  slice_max(beta, n = 10, with_ties = FALSE) |>
  pull(token)

posterior(model, matrix = "beta", which = t_air_force, times = 1000) |>
  filter(token %in% air_force_words) |>
  group_by(token) |>
  summarise(
    median = median(beta),
    lower = quantile(beta, 0.05),
    upper = quantile(beta, 0.95)
  ) |>
  mutate(token = fct_reorder(token, median)) |>
  ggplot(aes(median, token)) +
  geom_pointrange(aes(xmin = lower, xmax = upper), color = okabe_ito[5]) +
  labs(x = "P(term | topic)", y = NULL) +
  theme_guide()
