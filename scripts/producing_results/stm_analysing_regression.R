source(here::here("scripts", "paths_and_packages.R"))
source(here::here("scripts", "producing_results", "_functions_for_tm.R"))

structured_topic_model <- readRDS(here(intermediate_data_path, "structured_topic_model.rds")) 
corpus_in_stm <- readRDS(here::here(intermediate_data_path, "corpus_in_stm.rds"))
corpus <- readRDS(here(clean_corpus_path, "re_metadata_1950_2024.rds")) 

### Basic regression using stats functions

# Variance Inflation Factor (VIF) between year and has_female 

gamma <- readRDS(here(intermediate_data_path, "gamma.rds")) %>% 
  rename(theta = gamma) %>% 
  ungroup

# Create a model matrix for VIF calculation


list_lm <- list()

for (i in 1:50) {
  data <- gamma %>% filter(topic == i)
  
  lm <- lm(
    formula = theta ~ has_female + is_varia + splines::bs(year, df = 10),
    data = data
  )
  
  list_lm[[i]] <- lm
  
}

summary(list_lm[[24]])

# Calculate VIF

car::vif(list_lm[[48]])
   


# independent variables correlation matrix 

# test correlation between year and has_female

correlation_matrix <- cor(gamma %>% select(year), 
                          gamma %>% select(has_female))


### Run linear regression with account of theta uncertainty 

jobRunScript(here("scripts", "producing_results", "background_scripts", "stm_estimate_effect.R"),
             importEnv = TRUE)

estimate_effect_interaction <- readRDS(here::here(intermediate_data_path, "estimate_effect_Local_interaction.rds"))
estimate_effect <- readRDS(here::here(intermediate_data_path, "estimate_effect_Local.rds"))


summary <- summary(estimate_effect)

summary_tibble <- summary$tables %>% 
  purrr::imap_dfr(~ {
    tibble(
      topic = .y,  # Extract topic number
      term = rownames(.x),  # Covariate names
      estimate = .x[, 1],  # Coefficients
      std_error = .x[, 2],  # Standard errors
      t_value = .x[, 3],  # Confidence interval lower bound
      p_value = .x[, 4]   # Confidence interval upper bound
    )
  })


summary_tibble %>% filter(topic == 24) %>%view

#### exploring gamma and beta distribution ####

label_topic <- labelTopics(structured_topic_model, n = 10)

meta <- corpus_in_stm$meta %>%
  mutate(document = row_number()) %>%
  left_join(corpus %>% select(id, ))

top_terms_prob <- label_topic %>% .[[1]] %>%
  as_tibble() %>%
  reframe(topic_label_prob = pmap_chr(., ~ paste(c(...), collapse = ", "))) %>%
  mutate(topic = row_number())

top_terms_frex <- label_topic %>% .[[2]] %>%
  as_tibble() %>%
  reframe(topic_label_frex = pmap_chr(., ~ paste(c(...), collapse = ", "))) %>%
  mutate(topic = row_number())


#### estimate effect year ####

ee_date <- tidystm::extract.estimateEffect(
  estimate_effect_interaction,
  "year",
  structured_topic_model,
  method = "continuous",
  moderator = "has_female",
  moderator.value = c("1", "0")
) %>%
  left_join(top_terms_prob, by = "topic")

topic_per_year <- ee_date %>%
  filter(topic == 32)

topic_per_year %>%
  ggplot(aes(
    x = covariate.value,
    y = estimate,
    ymin = ci.lower,
    ymax = ci.upper,
    fill = moderator.value,
    color = moderator.value
  )) +
  geom_ribbon(alpha = .5, show.legend = FALSE) +
  geom_line() +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(title = topic_per_year$topic_label,
       y = "Expected topic prevalence",
       color = "gender") +
  theme_light() + 
  theme(strip.text = element_text(size = 3))



topics <- c(1:nb_topics)

for (selected_topic in topics) {
  cat(paste("Plotting graph for the topic:", selected_topic), fill = TRUE)
  
  topic_per_year <- ee_date %>%
    filter(topic == selected_topic)
  
  gg <- topic_per_year %>%
    ggplot(aes(
      x = covariate.value,
      y = estimate,
      ymin = ci.lower,
      ymax = ci.upper,
      group = factor(topic),
    )) +
    scale_fill_identity() +
    geom_ribbon(alpha = .5, show.legend = FALSE) +
    geom_line() +
    # add an horizontal bar at 0
    geom_hline(yintercept = 0, linetype = "dashed") +
    labs(title = paste(selected_topic, "-",
                       topic_per_year$topic_label),
         y = "Expected topic prevalence") +
    theme(strip.text = element_text(size = 3))
  
  ggsave(
    paste0("topic", selected_topic, "_per_year.png"),
    device = ragg::agg_png,
    plot = gg,
    path = here(figures_path, "year_ee"),
    width = 50,
    height = 40,
    units = "cm",
    res = 300
  )
  
}


# top 5 of declining and increasing topics overtime


variation <- ee_date %>%
  # average 
  group_by(topic, topic_label_prob) %>%
  # calculate the average variation over time of prevalence 
  mutate(estimate_lag = lag(estimate, n = 99),
         diff = estimate - estimate_lag) %>%
  ungroup() %>%
  # remove the first year
  filter(!is.na(diff)) 
  # %>%
  # # percentage %>% 
  # mutate(perc = diff / estimate_lag * 100) %>% 
  # # mean 
  # group_by(topic, topic_label_prob) %>%
  # reframe(perc = mean(perc))


# min and max 

top5_increasing <- variation %>%
  slice_max(diff, n = 5) 

top5_declining <- variation %>%
  slice_min(diff, n = 5) 


# plot

gg_max <- ee_date %>% 
  filter(topic %in% top5_increasing$topic) %>%
  ggplot(aes(
    x = covariate.value,
    y = estimate,
    group = paste(topic, topic_label_prob),
    color = paste(topic, topic_label_prob)
  )) +
  geom_line(size = 1) +
  labs(title = "Top 5 increasing topics over time",
       x = "Year",
       y = "Expected topic proportion",
       color = "Topic") +
  theme_minimal() +
  theme(legend.position = "bottom") +
  guides(color = guide_legend(nrow = 5))


gg_min <- ee_date %>%
  filter(topic %in% top5_declining$topic) %>%
  ggplot(aes(
    x = covariate.value,
    y = estimate,
    group = paste(topic, topic_label_prob),
    color = paste(topic, topic_label_prob)
  )) +
  geom_line(size = 1) +
  labs(title = "Top 5 declining topics over time",
       x = "Year",
       y = "Expected topic proportion",
       color = "Topic") +
  theme_minimal() +
  theme(legend.position = "bottom") +
  guides(color = guide_legend(nrow = 5))




#### estimate effect gender ####

has_female_significant <- summary_tibble %>% 
  filter(p_value < 0.10, 
         term == "has_female1")

gg <- has_female_significant %>%
  left_join(top_terms_prob, by = "topic") %>%
  mutate(topic = reorder(topic, estimate),
         effect = ifelse(estimate > 0, "Positive", "Negative")) %>%
  ggplot(aes(x = topic, y = estimate, label = paste(topic, "-", topic_label_prob), fill = effect)) +
  geom_col() +
  geom_text(size = 2.5,
            position = position_stack(vjust = .5)) +
  scale_fill_manual(name = "Significance",
                    values = c("Negative" = "#FFFFB3", "Positive" = "#8DD3C7", "Not Significant" = "lightgrey")) +
  coord_flip() +
  ggthemes::theme_hc() +
  theme(plot.title = element_text(size = 15)) +
  labs(
    x = NULL,
    y = "Estimate effect of having a women in the author list on topic prevalence",
  )

ee <- tidystm::extract.estimateEffect(
  estimate_effect,
  "has_female",
  structured_topic_model,
  method = "difference",
  cov.value1 = "1",
  cov.value2 = "0") %>%
  left_join(top_terms_prob, by = "topic") 


# Define significant values
ee_max <- ee %>%
  filter(estimate > 0) %>%
  mutate(significance = ifelse(topic %in% has_female_significant$topic, "Positive", "Not Significant"))

ee_min <- ee %>%
  filter(estimate < 0) %>%
  mutate(significance = ifelse(topic %in% has_female_significant$topic, "Negative", "Not Significant"))

# Combine and plot
gg <- bind_rows(ee_max, ee_min) %>%
  mutate(topic = reorder(topic, estimate)) %>%
  ggplot(aes(x = topic, y = estimate, label = paste(topic, "-", topic_label_prob), fill = significance)) +
  geom_col(aes(fill = significance)) +
  geom_text(size = 2.5,
            position = position_stack(vjust = .5)) +
  scale_fill_manual(name = "Significance",
                    values = c("Negative" = "#FFFFB3", "Positive" = "#8DD3C7", "Not Significant" = "lightgrey")) +
  coord_flip() +
  ggthemes::theme_hc() +
  theme(plot.title = element_text(size = 15)) +
  labs(
    x = NULL,
    y = "Estimate effect of having a women in the author list on topic prevalence",
  )


ggsave(
  paste0("topic_gender_regression.png"),
  device = ragg::agg_png,
  plot = gg,
  path = here(figures_path),
  width = 20,
  height = 20,
  units = "cm",
  res = 300
)


#### estimate effect gender ####


is_varia_significant <- summary_tibble %>% 
  filter(p_value < 0.10, 
         term == "is_varia1")

ee <- tidystm::extract.estimateEffect(
  estimate_effect,
  "is_varia",
  structured_topic_model,
  method = "difference",
  cov.value1 = "1",
  cov.value2 = "0") %>%
  left_join(top_terms_prob, by = "topic")

# Define significant values
ee_max <- ee %>%
  filter(estimate > 0) %>%
  mutate(significance = ifelse(topic %in% is_varia_significant$topic, "Positive", "Not Significant"))

ee_min <- ee %>%
  filter(estimate < 0) %>%
  mutate(significance = ifelse(topic %in% is_varia_significant$topic, "Negative", "Not Significant"))

# Combine and plot
gg <- bind_rows(ee_max, ee_min) %>%
  mutate(topic = reorder(topic, estimate)) %>%
  ggplot(aes(x = topic, y = estimate, label = paste(topic, "-", topic_label_prob), fill = significance)) +
  geom_col(aes(fill = significance)) +
  geom_text(size = 2.5,
            position = position_stack(vjust = .5)) +
  scale_fill_manual(name = "Significance",
                    values = c("Negative" = "#1B9E77", "Positive" = "#D95F02", "Not Significant" = "grey")) +
  coord_flip() +
  ggthemes::theme_hc() +
  theme(plot.title = element_text(size = 15)) +
  labs(
    x = NULL,
    y = "Estimate effect of document being varia on topic prevalence",
  )


ggsave(
  paste0("topic_issue_regression.png"),
  device = ragg::agg_png,
  plot = gg,
  path = here(figures_path),
  width = 20,
  height = 20,
  units = "cm",
  res = 300
)






