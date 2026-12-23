# Chapter 10 - Topics over time
# Generated from chapters/10-time-series.qmd by scripts/purl-chapters.R. Do not edit by hand.
# Run from the root of the guide's repository.

library(tidyverse)
library(tidylda)
library(ggrepel)

source("R/helpers.R")

# sbir <- load_sbir(sample = FALSE)
# 
# set.seed(1983)
# 
# model <- tidylda(
#   data = period_dtm(1983:1985),
#   k = 25,
#   iterations = 1000,
#   burnin = 800,
#   calc_r2 = TRUE,
#   threads = 6
# )
# 
# for (year in 1986:2023) {
#   model <- refit(
#     object = model,
#     new_data = period_dtm(year),
#     iterations = 1000,
#     burnin = 800,
#     prior_weight = 0.8,
#     additional_k = 1,
#     calc_r2 = TRUE,
#     threads = 6
#   )
# }

chain_results <- load_result("time-series-a0.8.rds")

chain <- chain_results$chain

final_model <- chain_results$final_model

final_model

yearly_summary <- map_dfr(chain, \(period) {
  period$summary |>
    select(topic, prevalence, coherence, top_terms) |>
    mutate(year = period$year)
})

yearly_terms <- map_dfr(chain, \(period) {
  mutate(period$top_terms, year = period$year)
})

yearly_drift <- map_dfr(chain[-1], \(period) {
  mutate(period$drift, year = period$year)
})

# A topic's identity: the topic in which a term is most probable in 2023
chain_topic <- function(term) {
  unname(which.max(final_model$beta[, term]))
}

ai_topic <- chain_topic("expert")

yearly_terms |>
  filter(topic == ai_topic, year %in% c(1985, 1990, 1995, 2000, 2005, 2010, 2015, 2020, 2023)) |>
  group_by(year) |>
  slice_max(beta, n = 5, with_ties = FALSE) |>
  summarise(top_terms = paste(token, collapse = ", "))

ai_terms <- c("expert", "knowledge", "training", "learning", "machine learning")

yearly_terms |>
  filter(topic == ai_topic, token %in% ai_terms) |>
  complete(year = map_dbl(chain, "year"), token = ai_terms) |>
  ggplot(aes(year, beta, color = token)) +
  geom_line(linewidth = 0.9) +
  geom_text_repel(
    # label each line at its last year
    data = \(d) d |> filter(!is.na(beta)) |> group_by(token) |> slice_max(year) |> ungroup(),
    aes(label = token),
    hjust = 0, nudge_x = 1, direction = "y", segment.color = NA, size = 3.5
  ) +
  scale_color_manual(values = okabe_ito[c(1, 2, 3, 5, 6)], guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0.02, 0.15))) +
  labs(x = NULL, y = "Probability in topic (beta)") +
  theme_guide()

births <- yearly_summary |>
  group_by(topic) |>
  summarise(
    born = min(year),
    prevalence_2023 = prevalence[year == max(year)]
  ) |>
  filter(born > 1985) |>
  left_join(
    yearly_summary |> filter(year == 2023) |> select(topic, top_terms),
    by = "topic"
  )

births |>
  filter(born >= 2004) |>
  print(n = Inf, width = Inf)

born_topics <- c(
  Cybersecurity = chain_topic("cyber"),
  `Deep learning` = chain_topic("deep learning"),
  Opioids = chain_topic("opioid"),
  AI = chain_topic("ai"),
  `COVID-19` = chain_topic("covid")
)

yearly_summary |>
  filter(topic %in% born_topics) |>
  mutate(name = names(born_topics)[match(topic, born_topics)]) |>
  ggplot(aes(year, prevalence / 100)) +
  geom_line(color = okabe_ito[5], linewidth = 0.9) +
  geom_point(color = okabe_ito[5], size = 1) +
  facet_wrap(~ name, nrow = 1) +
  scale_y_continuous(labels = scales::label_percent()) +
  labs(x = NULL, y = "Prevalence") +
  theme_guide()

yearly_drift |>
  ggplot(aes(year, drift)) +
  geom_point(
    position = position_jitter(width = 0.2, height = 0, seed = 1),
    alpha = 0.25,
    color = okabe_ito[5]
  ) +
  stat_summary(fun = median, geom = "line", color = "black", linewidth = 0.9) +
  labs(x = NULL, y = "Hellinger distance from previous year") +
  theme_guide()

original_topics <- c(
  chain_topic("expert"),
  chain_topic("treatment"),
  chain_topic("care"),
  chain_topic("battery"),
  chain_topic("laser"),
  chain_topic("flight")
)

# All six must be among the original 25, and distinct
stopifnot(all(original_topics <= chain_results$base_k), !anyDuplicated(original_topics))

topic_names <- yearly_summary |>
  filter(year == 2023, topic %in% original_topics) |>
  mutate(name = map_chr(str_split(top_terms, ", "), \(t) paste(t[1:3], collapse = ", "))) |>
  select(topic, name)

yearly_summary |>
  filter(topic %in% original_topics, year != 2000) |>
  left_join(topic_names, by = "topic") |>
  ggplot(aes(year, prevalence / 100)) +
  geom_line(color = okabe_ito[5], linewidth = 0.9) +
  facet_wrap(~ name, labeller = label_wrap_gen(25)) +
  scale_y_continuous(labels = scales::label_percent(), limits = c(0, NA)) +
  labs(x = NULL, y = "Prevalence") +
  theme_guide()

award_phase <- load_sbir(sample = FALSE) |>
  select(award_id, phase)

phase_prevalence <- map_dfr(chain, \(period) {
  phase <- award_phase$phase[match(rownames(period$theta), award_phase$award_id)]

  means <- rowsum(period$theta, phase) / as.vector(table(phase))

  as_tibble(means, rownames = "phase") |>
    pivot_longer(-phase, names_to = "topic", values_to = "prevalence") |>
    mutate(topic = as.integer(str_remove(topic, "^V")), year = period$year)
})

phase_prevalence |>
  filter(topic %in% original_topics, year >= 2001) |>
  left_join(topic_names, by = "topic") |>
  ggplot(aes(year, prevalence, color = phase)) +
  geom_line(linewidth = 0.8) +
  facet_wrap(~ name, labeller = label_wrap_gen(25)) +
  scale_color_manual(values = okabe_ito[c(1, 5)]) +
  scale_y_continuous(labels = scales::label_percent(), limits = c(0, NA)) +
  labs(x = NULL, y = "Prevalence", color = NULL) +
  theme_guide() +
  theme(legend.position = "top")

phase_series <- phase_prevalence |>
  filter(year >= 2001) |>
  mutate(prevalence = 100 * prevalence) |>
  pivot_wider(names_from = phase, values_from = prevalence) |>
  rename(phase_1 = `Phase I`, phase_2 = `Phase II`) |>
  group_by(topic) |>
  filter(n() >= 12) |>
  arrange(year, .by_group = TRUE) |>
  mutate(
    change_1 = phase_1 - lag(phase_1),
    change_2 = phase_2 - lag(phase_2)
  ) |>
  ungroup()

phase_correlations <- phase_series |>
  group_by(topic) |>
  summarise(
    levels = cor(phase_1, phase_2),
    changes = cor(change_1, change_2, use = "complete.obs")
  )

summary(phase_correlations)

lag_correlations <- map_dfr(-3:3, \(years) {
  phase_series |>
    group_by(topic) |>
    mutate(
      earlier_1 = if (years >= 0) lag(change_1, years) else lead(change_1, -years)
    ) |>
    summarise(correlation = cor(change_2, earlier_1, use = "complete.obs")) |>
    mutate(lag = years)
})

lag_correlations |>
  ggplot(aes(lag, correlation)) +
  geom_hline(yintercept = 0, color = "gray50") +
  stat_summary(fun = mean, geom = "col", fill = okabe_ito[5], alpha = 0.7) +
  geom_point(
    position = position_jitter(width = 0.15, height = 0, seed = 1),
    color = "gray40",
    alpha = 0.5
  ) +
  scale_x_continuous(breaks = -3:3) +
  labs(x = "Lag in years (positive: Phase I first)", y = "Correlation") +
  theme_guide()

lag_correlations |>
  group_by(lag) |>
  summarise(average = mean(correlation), share_positive = mean(correlation > 0))

lagged <- phase_series |>
  group_by(topic) |>
  mutate(
    across(c(change_1, change_2), list(lag1 = \(x) lag(x), lag2 = \(x) lag(x, 2)))
  ) |>
  ungroup() |>
  drop_na(change_1_lag2, change_2_lag2)

granger <- list(
  "Phase II on Phase I's past" = list(
    own = change_2 ~ change_2_lag1 + change_2_lag2,
    full = change_2 ~ change_2_lag1 + change_2_lag2 + change_1_lag1 + change_1_lag2
  ),
  "Phase I on Phase II's past" = list(
    own = change_1 ~ change_1_lag1 + change_1_lag2,
    full = change_1 ~ change_1_lag1 + change_1_lag2 + change_2_lag1 + change_2_lag2
  )
)

granger_fits <- map(granger, \(f) map(f, \(formula) lm(formula, data = lagged)))

granger_coefficients <- imap_dfr(granger_fits, \(fits, model) {
  full <- fits$full
  se <- sqrt(diag(sandwich::vcovCL(full, cluster = ~topic)))
  tibble(
    model = model,
    term = names(coef(full)),
    estimate = coef(full),
    low = estimate - 1.96 * se,
    high = estimate + 1.96 * se
  )
}) |>
  filter(term != "(Intercept)") |>
  mutate(
    phase = if_else(str_detect(term, "change_1"), "Phase I", "Phase II"),
    lag = paste(str_extract(term, "[12]$"), if_else(str_ends(term, "1"), "year", "years"), "before"),
    source = if_else(
      (model == "Phase II on Phase I's past") == (phase == "Phase I"),
      "Other phase", "Own past"
    )
  )

granger_coefficients |>
  mutate(
    term = factor(
      paste(source, lag, sep = ", "),
      levels = c(
        "Other phase, 1 year before", "Other phase, 2 years before",
        "Own past, 1 year before", "Own past, 2 years before"
      )
    ),
    model = factor(model, levels = names(granger))
  ) |>
  ggplot(aes(estimate, fct_rev(term), color = source)) +
  geom_vline(xintercept = 0, color = "gray60") +
  geom_pointrange(aes(xmin = low, xmax = high)) +
  facet_wrap(~model) +
  scale_color_manual(values = c("Other phase" = okabe_ito[1], "Own past" = okabe_ito[8])) +
  labs(x = "Coefficient", y = NULL, color = NULL) +
  theme_guide() +
  theme(legend.position = "top")

imap_dfr(granger_fits, \(fits, model) {
  full <- fits$full
  other <- names(coef(full))[4:5]
  b <- coef(full)[other]
  V <- sandwich::vcovCL(full, cluster = ~topic)[other, other]
  wald <- drop(t(b) %*% solve(V) %*% b)
  tibble(
    model = model,
    r2_own_past = summary(fits$own)$r.squared,
    r2_with_other = summary(full)$r.squared,
    wald = wald,
    p.value = pchisq(wald, df = 2, lower.tail = FALSE)
  )
})

chains <- c(0.4, 0.8, 1.2) |>
  set_names() |>
  map(\(a) load_result(paste0("time-series-a", a, ".rds"))$chain)

weight_comparison <- imap_dfr(chains, \(weight_chain, weight) {
  tibble(
    prior_weight = weight,
    year = map_dbl(weight_chain, "year"),
    r2 = map_dbl(weight_chain, "r2"),
    coherence = map_dbl(weight_chain, \(p) mean(p$summary$coherence, na.rm = TRUE)),
    median_drift = map_dbl(weight_chain, \(p) {
      if (is.null(p$drift)) NA else median(p$drift$drift)
    })
  )
})

weight_comparison |>
  filter(year != 2000) |>
  pivot_longer(c(r2, coherence, median_drift), names_to = "measure") |>
  mutate(
    measure = factor(
      measure,
      levels = c("r2", "coherence", "median_drift"),
      labels = c("R²", "Mean coherence", "Median drift")
    )
  ) |>
  ggplot(aes(year, value, color = prior_weight)) +
  geom_line(linewidth = 0.8) +
  facet_wrap(~ measure, scales = "free_y") +
  scale_color_manual(values = okabe_ito[c(1, 5, 6)]) +
  labs(x = NULL, y = NULL, color = "Prior weight") +
  theme_guide() +
  theme(legend.position = "top")

weight_comparison |>
  filter(year != 2000) |>
  group_by(prior_weight) |>
  summarise(across(c(r2, coherence, median_drift), \(x) mean(x, na.rm = TRUE)))
