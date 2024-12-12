# Load packages and data 
source(here::here("scripts","0_paths_and_packages.R"))

full_text <- readRDS(here(clean_corpus_path, "full_text.rds"))
cairn_persee <- readRDS(here(clean_corpus_path, "cairn_persee.rds")) %>%
  filter(type == "article") %>% 
  select(id, title, authors) 

authors <- cairn_persee %>%
  unnest(authors) %>%
  reframe(id = id,
          last_name = str_extract(authors, ".*,") %>% str_remove_all(., ",") %>% str_to_lower(.))

data <- full_text %>%
  mutate(year = str_extract(id, "[:digit:]{4}(?=\\.txt)")) %>%
  mutate(id = str_remove_all(id, "_[:digit:]{4}.txt$")) %>%
  right_join(cairn_persee %>% select(id, title), by = "id") %>%
  filter(year %in% c(1950:1959))

# # prepare stop_words
# stop_words <- bind_rows(get_stopwords(language = "fr", source = "stopwords-iso"),
#                         get_stopwords(language = "fr", source = "snowball")) %>% 
#   distinct(word) %>% 
#   pull(word)
# 
# uninformative_words <- c("article")
# 
# custom_stop_words <- c(stop_words, uninformative_words) %>% 
#   unique

#' To install spacy: `spacy_install()`
#' `spacy_download_langmodel("fr_core_news_md")`
# spacy_initialize("fr_core_news_md")
# 
# parsed <- data %>% 
#   mutate(text = str_replace_all(text, "’", "'") %>% # problematic character for lemmatisation
#            tolower(),
#          # text = str_remove_all(text, "[>]{1,2}"),
#          text = str_trim(text, "both")) %>% 
#   pull(text) %>% 
#   spacy_parse()
# 

#' `saveRDS(parsed, here(intermediate_data_path, "parsed.rds"), compress = TRUE)`

parsed <- readRDS(here(intermediate_data_path, "parsed.rds"))

id <- data %>% 
  distinct(id, year) %>% 
  mutate(doc_id = paste0("text", 1:n()))

term_list <- parsed %>% 
  left_join(id) %>% 
  select(-doc_id)

# keep names 

# names_to_keep <- c("say")
names_list <- term_list %>% 
  as.data.table %>% 
  # mutate(entity = ifelse(token %in% names_to_keep, "PER", entity)) %>%
  filter(str_detect(entity, "PER"),
         str_detect(token, ".{3,}")) %>% 
         # !token %in% names_to_delete) %>%
  distinct(token, id, year) 


names_to_keep <- c("keynes", "perroux", "marx", "marchai", "marshall",
                     "hicks", "robinson", "smith", "say", "ricardo",
                     "schumpeter", "monnet", "lhomme", "guitton", "robertson",
                     "dieterlen", "roosevelt", "simiand", "kaldor", "lecaillon",
                     "napoléon", "pen", "rueff")


#delete author names 
xlsx::write.xlsx(names_list %>% 
                   count(token, sort = TRUE), here(exploration_path, "list_proper_nouns_1950_1959.xlsx"))


# token_yearly_count <- names_list %>%
#   group_by(year, token) %>%
#   summarize(yearly_count = n(), .groups = 'drop')

# # Calculer le nombre total de documents par année
# total_docs_per_year <- names_list %>%
#   distinct(id, year) %>%
#   group_by(year) %>%
#   summarize(total_docs = n(), .groups = 'drop')
# 
# token_yearly_proportion <- token_yearly_count %>%
#   inner_join(total_docs_per_year, by = "year") %>%
#   mutate(proportion = yearly_count / total_docs) %>%
#   filter(proportion >= 0.20) %>%
#   select(year, token)
# 
# filtered_names_list <- names_list %>%
#   inner_join(token_yearly_proportion, by = c("year", "token")) %>%
#   count(token, sort = TRUE)
