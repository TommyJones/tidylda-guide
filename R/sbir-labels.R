# Topic labels for the 50-topic SBIR model, written by hand in chapter 3.
#
# Each label is keyed to a term that marks its topic, not to a topic number,
# so the labels follow the topics if a new seed or tidylda version renumbers
# them. label_topics() finds each term's topic in a fitted model.

sbir_label_keys <- tibble::tribble(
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
  ~key,         ~family,
  "spacecraft", "Aerospace, sensing, and navigation",
  "co2",        "Energy, materials, and environment",
  "antenna",    "Electronics, photonics, and radiation",
  "cyber",      "Software, AI, and defense operations",
  "tumor",      "Biomedicine",
  "caregivers", "Health and education services"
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

# Labels and family names for the 50-topic model with estimated priors, the
# model chapter 6 settles on and chapters 7 onward use. Estimating the priors
# changes the topics, so this model has keys of its own.
sbir_estimated_label_keys <- tibble::tribble(
  ~key,                    ~label,
  "vaccine",               "Vaccines and viral disease",
  "additive manufacturing", "Manufacturing and 3D printing",
  "cost savings",          "Cost and commercialization",
  "neutron",               "Radiation and detectors",
  "decision makers",       "Data analytics and decision support",
  "lunar",                 "Space",
  "pfas",                  "Water, PFAS, and waste",
  "opioid",                "Batteries; pain and opioids",
  "helmet",                "Wearable devices and equipment",
  "heat exchanger",        "Heat and thermal systems",
  "conceptual design",     "Engineering and testing",
  "wireless sensor",       "Measurement and monitoring",
  "magnets",               "Particles and magnetics",
  "real time",             "Real-time systems and software",
  "qubits",                "Lasers and quantum",
  "investors",             "Research programs and partnerships",
  "physician",             "Patient care",
  "artificial intelligence", "AI and robotics",
  "uas",                   "Drones and autonomous vehicles",
  "hyperspectral",         "Optical and infrared imaging",
  "antenna",               "RF and antennas",
  "cyber",                 "Cybersecurity and networks",
  "presently",             "Generic proposal language",
  "antimicrobial",         "Bacterial infections",
  "parents",               "Behavioral health and apps",
  "digital twin",          "Maintenance and supply chains",
  "tumor",                 "Cancer",
  "surgical",              "Surgery and orthopedics",
  "lead compound",         "Drug development",
  "co2",                   "Carbon, gas, and fuels",
  "composites",            "Composites and materials",
  "gps",                   "Navigation and targeting",
  "inflammatory",          "Inflammatory and chronic disease",
  "assay",                 "Diagnostics",
  "microscopy",            "Microscopy and analysis",
  "students",              "Training, VR, and education",
  "cfd",                   "Simulation and modeling",
  "fpga",                  "Integrated circuits",
  "brain",                 "Brain and neurology",
  "crops",                 "Food and agriculture",
  "underwater",            "Undersea systems and acoustics",
  "deep learning",         "Machine learning",
  "sequencing",            "Genomics and cell biology",
  "air force",             "Air Force missions",
  "evtol",                 "Aircraft and propulsion",
  "safety",                "Risk and safety",
  "situational awareness", "Military operations",
  "solar",                 "Solar power and the grid",
  "mri",                   "Medical imaging",
  "platelet",              "Blood, organs, and stem cells"
)

sbir_estimated_family_keys <- tibble::tribble(
  ~key,      ~family,
  "tumor",   "Biomedicine",
  "co2",     "Energy, materials, and environment",
  "cyber",   "Software, data, and engineering",
  "antenna", "Sensing, electronics, and photonics",
  "lunar",   "Aerospace and defense operations",
  "parents", "Health and education services"
)
