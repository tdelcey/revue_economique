source(here::here("scripts", "paths_and_packages.R"))
source(here::here("scripts", "producing_results", "_functions_for_tm.R"))


structured_topic_model <- readRDS(here(intermediate_data_path, "structured_topic_model.rds")) 
estimate_effect <- readRDS(here::here(intermediate_data_path, "estimate_effect_Global.rds"))
corpus_in_stm <- readRDS(here::here(intermediate_data_path, "corpus_in_stm.rds"))
corpus <- readRDS(here(clean_corpus_path, "re_metadata_1950_2024.rds")) 


nb_topics <-  50


#### exploring gamma and beta distribution ####

label_topic <- labelTopics(structured_topic_model, n = 10) 
sage_label_topics <- sageLabels(structured_topic_model)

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

gamma <- tidy(structured_topic_model,
     matrix = "gamma") %>% 
  left_join(meta) %>% 
  left_join(top_terms_prob, by = "topic") %>% 
  left_join(top_terms_frex, by = "topic") 



beta <- tidy(structured_topic_model, matrix = "beta")

frex <- tidy(structured_topic_model, matrix = "frex")


saveRDS(gamma, here(intermediate_data_path, "gamma.rds"))
saveRDS(beta, here(intermediate_data_path, "beta.rds"))
saveRDS(frex, here(intermediate_data_path, "frex.rds"))

#### plot summary of topics ####

display_topics <- nb_topics

gamma_mean <- gamma %>%
  group_by(topic, topic_label) %>%
  summarise(gamma = mean(gamma)) %>%
  top_n(display_topics, gamma) %>% 
  ungroup %>% 
  mutate(topic = reorder(topic, gamma))
  
gamma_mean %>% arrange(desc(gamma)) %>% 
  mutate(index = row_number()) %>% 
  relocate(index) %>% 
  arrange(desc(as.numeric(topic)))

gg <- gamma_mean %>%
  ggplot() +
  geom_segment(
    aes(x = 0, xend = gamma, y = topic, yend = topic
  ),
  color = "black",
  size = 0.5) +
  geom_text(
    aes(x = gamma, y = topic, label = topic_label),
    hjust = -.01,
    nudge_y = 0.0005,
    size = 4
  ) +
  scale_x_continuous(
    expand = c(0, 0),
    limits = c(0, max(gamma_mean$gamma) + 0.1),
    labels = percent_format()
  ) +
  theme_light() +
  theme(plot.title = element_text(size = 8)) +
  labs(
    y = expression(beta),
    x = NULL,
    title = glue::glue("Top {display_topics} topics by prevalence"),
    subtitle =  "Words are the words within each topic with the highest probability "
  )

ggsave(
  "gamma_summary.png",
  device = ragg::agg_png,
  plot = gg,
  path = here(figures_path),
  width = 30, 
  height = 40,
  units = "cm", 
  res = 300
  )


#### estimate effect year ####

ee_date <- tidystm::extract.estimateEffect(
  estimate_effect,
  "year",
  structured_topic_model,
  method = "continuous",
  # moderator = "has_female",
  # moderator.value = c("1", "0")
  ) %>%
  left_join(top_terms, by = "topic")

topic_per_year <- ee_date %>%
  filter(topic == 22)

gg <- topic_per_year %>%
  ggplot(aes(
    x = covariate.value,
    y = estimate,
    ymin = ci.lower,
    ymax = ci.upper,
    # colour = moderator.value
    )) +
  scale_fill_identity() +
  geom_ribbon(alpha = .5, show.legend = FALSE) +
  geom_line() +
  labs(title = topic_per_year$topic_label,
       color = "") +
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
    labs(title = topic_per_year$topic_label) +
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


#### estimate effect gender ####

ee <- tidystm::extract.estimateEffect(
  estimate_effect,
  "has_female",
  structured_topic_model,
  method = "difference",
  cov.value1 = "1",
  cov.value2 = "0") %>%
  left_join(top_terms, by = "topic")

# plot(
#   estimate_effect,
#   covariate = "has_female",
#   topics = c(6, 28, 22, 36),
#   method = "difference",
#   cov.value1 = "Liberal",
#   cov.value2 = "Conservative",
#   xlab = "More Male ... More Female",
#   main = "Effect of gender",
#   xlim = c(-0.1, 0.1),
#   labeltype = "custom",
#   custom.labels = c("Theorie", "Théorie hétérodoxe", "Taux de change", "Santé")
# )

# Define significant values
ee_max <- ee %>%
  filter(estimate > 0) %>%
  mutate(significance = ifelse(estimate - std.error > 0, "Positive", "Not Significant"))

ee_min <- ee %>%
  filter(estimate < 0) %>%
  mutate(significance = ifelse(estimate + std.error < 0, "Negative", "Not Significant"))

# Combine and plot
gg <- bind_rows(ee_max, ee_min) %>%
  mutate(topic = reorder(topic, estimate)) %>%
  ggplot(aes(x = topic, y = estimate, label = paste(topic, "-", topic_label), fill = significance)) +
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
    y = "Expected topic proportion",
    title =  paste0("Expected topic proportion difference betwee female and male")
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



#### estimate effect of varia ####


ee <- tidystm::extract.estimateEffect(
  estimate_effect,
  "is_varia",
  structured_topic_model,
  method = "difference",
  cov.value1 = "1",
  cov.value2 = "0") %>%
  left_join(top_terms, by = "topic") %>% view

# plot(
#   estimate_effect,
#   covariate = "has_female",
#   topics = c(6, 28, 22, 36),
#   method = "difference",
#   cov.value1 = "Liberal",
#   cov.value2 = "Conservative",
#   xlab = "More Male ... More Female",
#   main = "Effect of gender",
#   xlim = c(-0.1, 0.1),
#   labeltype = "custom",
#   custom.labels = c("Theorie", "Théorie hétérodoxe", "Taux de change", "Santé")
# )

# Define significant values
ee_max <- ee %>%
  filter(estimate > 0) %>%
  mutate(significance = ifelse(estimate - std.error > 0, "Positive", "Not Significant"))

ee_min <- ee %>%
  filter(estimate < 0) %>%
  mutate(significance = ifelse(estimate + std.error < 0, "Negative", "Not Significant"))

# Combine and plot
gg <- bind_rows(ee_max, ee_min) %>%
  mutate(topic = reorder(topic, estimate)) %>%
  ggplot(aes(x = topic, y = estimate, label = paste(topic, "-", topic_label), fill = significance)) +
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
    y = "Expected topic proportion",
    title =  paste0("Expected topic proportion difference betwee varia and special issue")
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




#### META CLUSTERS ANALYSIS ####


meta_topics <- xlsx::read.xlsx(here(intermediate_data_path, "evaluation_tm", "topics.xlsx"), sheetIndex = 2)

meta_topics %>% get_dupes(topic)

saveRDS(meta_gamma, here(intermediate_data_path, "evaluation_tm", "STM_50_gamma.rds"))

# meta_gamma_sum <- meta_gamma %>%
#   group_by(meta_topic) %>%
#   summarise(gamma = mean(gamma)) %>% 
#   ungroup %>% 
#   mutate(meta_topic = reorder(meta_topic, gamma))
# 
# gg <- meta_gamma_sum %>%
#   ggplot() +
#   geom_segment(
#     aes(
#       x = 0,
#       xend = gamma,
#       y = meta_topic,
#       yend = meta_topic
#     ),
#     color = "black",
#     size = 0.5
#   ) +
#   scale_x_continuous(
#     expand = c(0, 0),
#     limits = c(0, max(meta_gamma_sum$gamma) + 0.1),
#     labels = percent_format()
#   ) +
#   theme_light() +
#   theme(text = element_text(size = 12)) +
#   labs(
#     y = expression(beta),
#     x = NULL,
#     title = glue::glue("Meta topics by prevalence"),
#   )
# 
# ggsave(
#   "meta_gamma.jpeg",
#   device = ragg::agg_jpeg,
#   plot = gg,
#   path = here(figures_path),
#   width = 16,
#   height = 9,
#   units = "cm",
#   res = 300
# )

meta_gamma_sum_year <- meta_gamma %>%
  select(meta_topic, gamma, year) %>% 
  group_by(year, meta_topic) %>%
  reframe(gamma = mean(gamma)) %>% 
  group_by(year) %>%
  mutate(total = sum(gamma)) %>% 
  group_by(year, meta_topic) %>%
  reframe(gamma = gamma / total * 100) 


# c25 <- c(
#   "dodgerblue2", "#E31A1C", # red
#   "green4",
#   "#6A3D9A", # purple
#   "#FF7F00", # orange
#   "black", "gold1",
#   "skyblue2", "#FB9A99", # lt pink
#   "palegreen2",
#   "#CAB2D6", # lt purple
#   "#FDBF6F", # lt orange
#   "gray70", "khaki2",
#   "maroon", "orchid1", "deeppink1", "blue1", "steelblue4",
#   "darkturquoise", "green1", "yellow4", "yellow3",
#   "darkorange4", "brown"
# )


gg <- meta_gamma_sum_year %>% 
  ggplot(aes(
    x = year,
    y = gamma,
    group = meta_topic,
    fill = meta_topic
  )) +
  # geom_area() +
  stat_smooth(geom = 'area',
              position = 'stack',
              method = 'loess',
              span = 0.50) +
  scale_fill_manual(values = pals::kelly()) +
  labs(title = "Average prevalence of meta topics over the period (% of total)",
       x = "",
       y = "",
       fill = "") +
  theme(text = element_text(size = 12)) +
  theme_minimal() 

ggsave(
  "meta_gamma_year.jpeg",
  device = ragg::agg_jpeg,
  plot = gg,
  path = here(figures_path),
  width = 16,
  height = 9,
  units = "cm",
  res = 300
)

# zoom for each topic 

metatopics <- meta_gamma %>% distinct(meta_topic) %>% pull(meta_topic)

for (metatopic in metatopics) {
  
  cat(paste("Plotting graph for the meta topic:", metatopic), fill = TRUE)
  
  gg <- meta_gamma %>% 
    filter(meta_topic == metatopic) %>%
    group_by(meta_topic, label, year) %>%
    mutate(gamma = mean(gamma)) %>%
    ggplot(aes(
      x = year,
      y = gamma,
      colour = label,
      # text = topic_label
    )) +
    geom_smooth(formula = y ~ x, method = "loess", se = FALSE, span = 0.75) +
    labs(title = metatopic,
         color = "") +
    # put legend bottom
    theme_minimal() +
    theme(legend.position="bottom") +
    guides(color = guide_legend(nrow = 1))
  
  ggsave(
    paste("meta_gamma_", metatopic, ".jpeg"),
    device = ragg::agg_jpeg,
    plot = gg,
    path = here(figures_path, "meta_gamma_zoom"),
    width = 16,
    height = 9,
    units = "cm",
    res = 300
  )
  
}




# average gamma / year


topics <- c(1:nb_topics)

for (selected_topic in topics) {

  cat(paste("Plotting graph for the topic:", selected_topic),
      fill = TRUE)

  topic_per_year <- gamma %>%
    filter(topic == 30) %>%
    group_by(year) %>%
    reframe(gamma = mean(gamma),
            topic_label = topic_label) %>%
    unique

  gg <- topic_per_year %>%
    ggplot(aes(
      x = year,
      y = gamma,
    )) +
    scale_fill_identity() +
    geom_line(color = "black") +
    geom_smooth(se=T, method = 'loess', span = 0.33,
                linewidth= 1,
                color = "black",
                fill = "grey",
                alpha = 0.2) +
    labs(title = topic_per_year$topic_label) +
    theme(strip.text = element_text(size = 3))

  ggsave(
    paste0("gamma_topic", selected_topic, "_per_year.png"),
    device = ragg::agg_png,
    plot = gg,
    path = here(figures_path, "gamma"),
    width = 50,
    height = 40,
    units = "cm",
    res = 300
  )

}


# average gamma by gender 
# 
# gender_gamma <- gamma %>%
#   group_by(has_female, topic_label, topic) %>%
#   summarise(gamma = mean(gamma)) %>%
#   ungroup() %>%
#   group_by(has_female, topic_label, topic) %>%
#   reframe(gamma = mean(gamma)) %>%
#   group_by(topic, topic_label) %>%
#   reframe(gamma_diff = diff(gamma)) %>%
#   mutate(topic = reorder(topic, gamma_diff))
# 
# # Créer le plot
# gg <- ggplot(gender_gamma, aes(x = topic, y = gamma_diff, label = paste(topic, "-", topic_label))) +
#   geom_col() +
#   geom_text(size = 3, aes(y = 0),
#             hjust = ifelse(gender_gamma$gamma_diff > 0, 1.01, -0.01)) +
#   coord_flip() +
#   theme_light() +
#   theme(plot.title = element_text(size = 15),
#         legend.title = element_text(size = 10),
#         legend.text = element_text(size = 8),
#         axis.text.y = element_blank()) +
#   labs(
#     x = NULL,
#     y = "Gamma Difference",
#     title = "Average difference of topic prevalence between gender"
#   ) 
# 
# ggsave(
#   paste0("topic_gender_diff2.png"),
#   device = ragg::agg_png,
#   plot = gg,
#   path = here(figures_path),
#   width = 20,
#   height = 20,
#   units = "cm",
#   res = 300
# )


# # # estimate effect varia
# # 
# ee <- tidystm::extract.estimateEffect(
#   estimate_effect,
#   "is_varia",
#   structured_topic_model,
#   method = "difference",
#   cov.value1 = "1",
#   cov.value2 = "0") %>%
#   left_join(top_terms, by = "topic")
# 
# ee_max <- ee %>%
#   filter(estimate > 0) %>%
#   mutate(field = "1") %>%
#   slice_max(estimate, n = 5)
# 
# ee_min <- ee %>%
#   filter(estimate < 0) %>%
#   slice_min(estimate, n = 5) %>%
#   mutate(field = "0")
# 
# gg_ee <- rbind(ee_min, ee_max) %>%
#   mutate(topic = reorder(topic, estimate)) %>%
#   ggplot(aes(x = topic, y = estimate, label = paste(topic, "-", topic_label), fill = field)) +
#   geom_col() +
#   geom_errorbar(aes(ymin = estimate - std.error, ymax = estimate + std.error), width = 0.2) +
#   geom_text(size = 3,
#             position = position_stack(vjust = .5)) +
#   scale_fill_brewer(name = "Varia",
#                     palette = "Dark2")+
#   coord_flip() +
#   ggthemes::theme_hc() +
#   theme(plot.title = element_text(size = 15)) +
#   labs(
#     x = NULL,
#     y = "Expected topic proportion difference",
#     title =  paste0("Topics by type of document")
#     # caption = paste("Words are top", expression(beta)
#   )



  