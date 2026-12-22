# Chapter 4 - Clustering documents and topics
# Generated from chapters/04-clustering.qmd by scripts/purl-chapters.R. Do not edit by hand.
# Run from the root of the guide's repository.

# The text refers to topics by their words, not their numbers, so it stays
# correct if the topics are renumbered.

library(tidyverse)
library(tidytext)
library(tidylda)
library(cluster)
library(ggdendro)
library(patchwork)

source("R/helpers.R")
source("R/sbir-dtm.R")
source("R/sbir-labels.R")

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

topic_labels <- label_topics(model)

document_distance <- dist(sqrt(model$theta)) / sqrt(2)

document_tree <- hclust(document_distance, method = "ward.D2")

segment(dendro_data(document_tree)) |>
  ggplot() +
  geom_segment(aes(x = x, y = y, xend = xend, yend = yend), linewidth = 0.2) +
  labs(x = NULL, y = "Merge height") +
  theme_guide() +
  theme(axis.text.x = element_blank(), panel.grid.major.x = element_blank())

doc_silhouette <- tibble(clusters = 2:80) |>
  mutate(
    width = map_dbl(clusters, \(k) {
      mean(silhouette(cutree(document_tree, k = k), document_distance)[, "sil_width"])
    })
  )

doc_silhouette |>
  ggplot(aes(clusters, width)) +
  geom_line(color = okabe_ito[5]) +
  geom_point(color = okabe_ito[5]) +
  labs(x = "Number of clusters", y = "Average silhouette width") +
  theme_guide()

doc_peaks <- doc_silhouette |>
  filter(clusters > 2, width > lag(width), width > lead(width))

n_doc_clusters <- doc_peaks$clusters[which.max(doc_peaks$width)]

n_doc_clusters

document_clusters <- tibble(
  award_id = rownames(model$theta),
  cluster = cutree(document_tree, k = n_doc_clusters)
)

count(document_clusters, cluster)

cluster_profiles <- tidy(model, matrix = "theta") |>
  rename(award_id = document) |>
  left_join(document_clusters, by = "award_id") |>
  group_by(cluster, topic) |>
  summarise(theta = mean(theta), .groups = "drop") |>
  left_join(topic_labels, by = "topic")

# Order the clusters by the label of their leading topic, so that the
# leading topics run down the diagonal
cluster_leads <- cluster_profiles |>
  group_by(cluster) |>
  slice_max(theta, n = 1) |>
  ungroup() |>
  arrange(label)

cluster_order <- cluster_leads$cluster

cluster_profiles |>
  ggplot(aes(factor(cluster, levels = cluster_order), fct_rev(label), fill = theta)) +
  geom_tile() +
  scale_fill_viridis_c(labels = scales::label_percent()) +
  scale_x_discrete(guide = guide_axis(angle = 90)) +
  labs(x = "Document cluster", y = NULL, fill = "Average\nshare") +
  theme_guide() +
  theme(axis.text.x = element_text(size = 7))

top_agencies <- names(sort(table(sbir$agency), decreasing = TRUE))[1:5]

document_clusters |>
  left_join(select(sbir, award_id, agency), by = "award_id") |>
  mutate(agency = if_else(agency %in% top_agencies, agency, "Other")) |>
  count(cluster, agency) |>
  complete(cluster, agency, fill = list(n = 0)) |>
  group_by(cluster) |>
  mutate(share = n / sum(n)) |>
  ungroup() |>
  left_join(cluster_leads |> select(cluster, lead = label), by = "cluster") |>
  mutate(
    cluster = factor(cluster, levels = rev(cluster_order)),
    agency = fct_relevel(agency, "Other", after = Inf)
  ) |>
  ggplot(aes(agency, cluster, fill = share)) +
  geom_tile() +
  scale_fill_viridis_c(labels = scales::label_percent()) +
  scale_x_discrete(
    labels = c(
      "Department of Defense" = "Defense",
      "Department of Energy" = "Energy",
      "Department of Health and Human Services" = "HHS",
      "National Aeronautics and Space Administration" = "NASA",
      "National Science Foundation" = "NSF",
      "Other" = "Other"
    ),
    position = "top"
  ) +
  scale_y_discrete(labels = \(x) {
    paste0(cluster_leads$label[match(x, cluster_leads$cluster)], " (", x, ")")
  }) +
  labs(x = NULL, y = "Document cluster, by its leading topic", fill = "Share of\ncluster") +
  theme_guide()

word_distance <- as.matrix(dist(sqrt(model$beta))) / sqrt(2)

# Each topic's distribution over documents: theta weighted by document length,
# then normalized so that each topic's shares sum to one
words_per_doc <- Matrix::rowSums(dtm)[rownames(model$theta)]

topic_over_docs <- t(model$theta * words_per_doc)
topic_over_docs <- topic_over_docs / rowSums(topic_over_docs)

document_distance_topics <- as.matrix(dist(sqrt(topic_over_docs))) / sqrt(2)

topic_distance <- function(w) {
  as.dist(sqrt(w * word_distance^2 + (1 - w) * document_distance_topics^2))
}

cluster_topics <- function(w) {
  hclust(topic_distance(w), method = "ward.D2")
}

plot_tree <- function(tree, title) {
  dendro <- dendro_data(tree)

  dendro$labels$label <- topic_labels$label[as.numeric(as.character(dendro$labels$label))]

  ggplot() +
    geom_segment(
      data = segment(dendro),
      aes(x = x, y = y, xend = xend, yend = yend),
      color = "gray40"
    ) +
    geom_text(
      data = dendro$labels,
      aes(x = x, y = 0, label = label),
      hjust = 0, nudge_y = 0.01, size = 3
    ) +
    coord_flip() +
    scale_y_reverse(expand = expansion(mult = c(0.05, 1.4))) +
    labs(title = title, x = NULL, y = NULL) +
    theme_void(base_size = 11) +
    theme(plot.title = element_text(face = "bold"))
}

plot_tree(cluster_topics(1), "By words") +
  plot_tree(cluster_topics(0), "By co-occurrence")

topic_tree <- cluster_topics(0.5)

plot_tree(topic_tree, "Words and co-occurrence, weighted equally")

topic_silhouette <- tibble(families = 2:25) |>
  mutate(
    width = map_dbl(families, \(k) {
      mean(silhouette(cutree(topic_tree, k = k), topic_distance(0.5))[, "sil_width"])
    })
  )

topic_silhouette |>
  ggplot(aes(families, width)) +
  geom_line(color = okabe_ito[5]) +
  geom_point(color = okabe_ito[5]) +
  scale_x_continuous(breaks = seq(2, 25, 2)) +
  labs(x = "Number of families", y = "Average silhouette width") +
  theme_guide()

topic_peaks <- topic_silhouette |>
  filter(families > 2, width > lag(width), width > lead(width))

n_families <- topic_peaks$families[which.max(topic_peaks$width)]

n_families

topic_families <- tibble(
  topic = as.numeric(topic_tree$labels),
  cluster = cutree(topic_tree, k = n_families)
) |>
  name_families(model, clusters = _) |>
  left_join(topic_labels, by = "topic")

topic_families |>
  group_by(family) |>
  summarise(topics = paste(label, collapse = "; ")) |>
  print(width = Inf)

tidy(model, matrix = "theta") |>
  rename(award_id = document) |>
  left_join(select(topic_families, topic, family), by = "topic") |>
  group_by(award_id, family) |>
  summarise(theta = sum(theta), .groups = "drop") |>
  left_join(select(sbir, award_id, agency), by = "award_id") |>
  filter(agency %in% top_agencies) |>
  group_by(agency, family) |>
  summarise(share = mean(theta), .groups = "drop") |>
  ggplot(aes(share, family, fill = family)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~ agency, ncol = 5, labeller = label_wrap_gen(20)) +
  scale_fill_manual(values = okabe_ito) +
  scale_x_continuous(labels = scales::label_percent(), breaks = c(0, 0.3, 0.6)) +
  labs(x = "Average share of an award", y = NULL) +
  theme_guide(base_size = 10)
