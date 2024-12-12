#' SCRIPT FOR CHOOSING K 

# Load packages and data 
source(here::here("scripts","0_paths_and_packages.R"))

#' `saveRDS(term_list, here(intermediate_data_path, "term_lists_abstracts.rds"))`
#' `term_list <- readRDS(here(intermediate_data_path, "term_lists_abstracts.rds"))`


#term frequency 
threshold_abstract <- 0.003

terms_frequency <- term_list %>%
  count(term, name = "frequency") %>%
  filter(frequency <= distinct(term_list, id) %>% 
           nrow() * threshold_abstract)

#remove words 
terms_list_filtered <- term_list %>%
  anti_join(terms_frequency, by = "term")


# tf idf by date

date_documents <- readRDS(here(clean_corpus_path, "cairn_persee.rds")) %>%
  select(id, date)

terms_list_filtered <- terms_list_filtered %>% 
  left_join(date_documents) %>%
  filter(!is.na(date),
         date > 1970) %>%
  mutate(decade = paste0((floor(as.numeric(date) / 10) * 10), "s")) 

tf_idf <- terms_list_filtered %>%
  group_by(decade) %>%
  count(term) %>%
  bind_tf_idf(term, decade, n)

top_terms_by_decade <- tf_idf %>%
  group_by(decade) %>%
  top_n(10, tf_idf) %>%
  arrange(decade, desc(tf_idf))

p <- ggplot(top_terms_by_decade, aes(x = reorder(term, tf_idf), y = tf_idf, fill = decade)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~decade, scales = "free", ncol = 2) +
  coord_flip() +
  labs(x = "Termes", y = "Score TF-IDF", title = "Top 10 des termes par décennie basé sur le TF-IDF") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave("tf_idf_by_decade.jpg", device = "jpg", plot = p, path = here(exploration_path), width=20, height=10, dpi=300)




