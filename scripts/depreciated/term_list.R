#' SCRIPT FOR CREATING THE LIST OF TERMS 
#' TERMS CAN BE UNIGRAM OR BIGRAM

# Load packages and data 
source(here::here("scripts","0_paths_and_packages.R"))

cairn_persee_text <- readRDS(here(clean_corpus_path, "cairn_persee_text.rds"))

corpus <- cairn_persee_text %>%
  select(id, abstract_fr, date) %>%
  filter(!is.na(abstract_fr)) %>%
  mutate(abstract_fr = str_remove(abstract_fr, "^[Rr]ésumé"),
         abstract_fr = str_remove(abstract_fr, ". JEL.*$")
  ) %>%
  mutate(text = abstract_fr) %>%
  mutate(text = ifelse(is.na(text), "", text))

# prepare stop_words
stop_words <- bind_rows(get_stopwords(language = "fr", source = "stopwords-iso"),
                        get_stopwords(language = "fr", source = "snowball")) %>% 
  distinct(word) %>% 
  pull(word)

uninformative_words <- c("article")

custom_stop_words <- c(stop_words, uninformative_words) %>% 
  unique

#' To install spacy: `spacy_install()`
#' `spacy_download_langmodel("fr_core_news_md")`
spacy_initialize("fr_core_news_md")

parsed <- corpus %>% 
  mutate(text = str_replace_all(text, "’", "'") %>% # problematic character for lemmatisation
           tolower(),
         # text = str_remove_all(text, "[>]{1,2}"),
         text = str_trim(text, "both")) %>% 
  pull(text) %>% 
  spacy_parse()

parsed_filtered <- parsed %>% 
  as.data.table %>% 
  filter(! pos %in% c("PUNCT", "SYM", "SPACE", "X"),
         token != "-",
         ! str_detect(token, "^\\d+$")) %>%
  mutate(lemma = str_remove_all(lemma, "^[ld]'")) %>%
  mutate(lemma = str_remove_all(lemma, "[[:punct:]]")) %>% 
  filter(str_detect(lemma, "[[:letter:]]")) %>% 
  .[, `:=`(bigram = ifelse(token_id < lead(token_id), str_c(lemma, lead(lemma), sep = "_"), NA),
           trigram = ifelse(token_id + 1 < lead(token_id, 2), str_c(lemma, lead(lemma), lead(lemma, 2), sep = "_"), NA)),
    by = .(doc_id, sentence_id)] %>% 
  filter(! lemma %in% custom_stop_words) 

bigrams <- parsed_filtered %>% 
  select(doc_id, sentence_id, token_id, bigram) %>% 
  filter(!is.na(bigram)) %>% 
  mutate(window_id = 1:n()) %>%
  add_count(bigram) %>% 
  filter(n > 10) %>% 
  separate(bigram, c("word_1", "word_2"), sep = "_") %>% 
  filter(if_all(starts_with("word"), ~ ! . %in% custom_stop_words))

#trigrams <- parsed_filtered %>% 
# select(id, sentence_id, token_id, trigram) %>% 
#  filter(! is.na(trigram)) %>% 
# mutate(window_id = 1:n()) %>%
#add_count(trigram) %>% 
#  filter(n > 10) %>% 
# separate(trigram, c("word_1", "word_2", "word_3"), sep = "_") %>% 
#filter(if_all(starts_with("word"), ~ ! . %in% custom_stop_words))

bigram_pmi_values <- bigrams %>% 
  pivot_longer(cols = starts_with("word"), names_to = "rank", values_to = "word") %>% 
  mutate(word = paste0(rank, "_", word)) %>% # We do that because pmi does not take into account the order of words
  select(window_id, word, rank) %>% 
  widyr::pairwise_pmi(word, window_id) %>% 
  arrange(item1, pmi) %>% 
  filter(str_detect(item1, "word_1")) %>% 
  mutate(across(starts_with("item"), ~str_remove(., "word_(1|2)_"))) %>% 
  rename(word_1 = item1,
         word_2 = item2,
         pmi_bigram = pmi) %>% 
  group_by(word_1) %>% 
  mutate(rank_pmi_bigram = 1:n())

#trigram_pmi_values <- trigrams %>% 
# pivot_longer(cols = starts_with("word"), names_to = "rank", values_to = "word") %>% 
#  mutate(word = paste0(rank, "_", word)) %>% # We do that because pmi does not take into account the order of words
# select(window_id, word, rank) %>% 
#  widyr::pairwise_pmi(word, window_id) %>% 
# arrange(item1, pmi) %>% 
#filter(str_detect(item1, "word_1")) %>% 
#mutate(across(starts_with("item"), ~str_remove(., "word_(1|2)_"))) %>% 
#rename(wor d_1 = item1,
#       word_2 = item2,
#      pmi_bigram = pmi) %>% 
#group_by(word_1) %>% 
#mutate(rank_pmi_bigram = 1:n())

bigrams_to_keep <- bigrams %>% 
  left_join(bigram_pmi_values) %>% 
  filter(pmi_bigram > 3,
         rank_pmi_bigram < 10) %>%
  mutate(bigram = paste0(word_1, "_", word_2)) %>% 
  distinct(bigram) %>% 
  mutate(keep_bigram = TRUE)

parsed_final <- parsed_filtered %>% 
  left_join(bigrams_to_keep) %>% 
  mutate(lemma = if_else(keep_bigram, bigram, lemma, missing = lemma),
         lemma = if_else(lag(keep_bigram), lag(bigram), lemma, missing = lemma),
         token_id = if_else(lag(keep_bigram), token_id - 1, token_id, missing = token_id)) %>% 
  distinct(doc_id, sentence_id, token_id, lemma)

id <- corpus %>% 
  distinct(id) %>% 
  mutate(doc_id = paste0("text", 1:n()))

term_list <- parsed_final %>% 
  left_join(id) %>% 
  select(-doc_id) %>%
  rename(term = lemma)


saveRDS(term_list, here(intermediate_data_path, "term_list.rds"))


