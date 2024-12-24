#' SCRIPT FOR CHOOSING K 

# Load packages and data 
source(here::here("scripts","paths_and_packages.R"))
source(here::here("scripts", "producing_results", "_functions_for_tm.R"))

corpus <- readRDS(here(clean_corpus_path, "re_metadata_1950_2024.rds")) 
authors <- read_xlsx(here(clean_corpus_path, "re_authors_1950_2024_clean.xlsx"))


# join corpus and authors info 

authors_info_to_join <- authors %>%
  select(id_document, authors, gender, institution, `Type d'institution`, Localisation)

corpus_with_authors <- corpus %>% 
  left_join(authors_info_to_join, by = c("id" = "id_document")) %>% 
  group_by(id) %>%
  mutate(authors_information = list(tibble(authors = authors,
                               gender = gender,
                               institution, 
                               `Type d'institution` = `Type d'institution`,
                               Localisation = Localisation))) %>%
  select(-authors, -gender, -institution, -`Type d'institution`, -Localisation) %>% 
  unique 

# prepare covariate and text for stm 
  
df_text <- corpus_with_authors %>% 
  # create a variable has female = 1 if at least one author is female 
  mutate(has_female = map_int(authors_information, ~ as.integer(any(.x$gender == "F")))) %>% 
  # unnest authors name in a variable
  unnest(authors_information) %>%
  group_by(id) %>%
  mutate(authors = list(authors)) %>%
  select(-c(gender, institution, "Type d'institution", Localisation)) %>% 
  unique %>% 
  select(id, authors, title, abstract_fr, abstract_en, year, has_female, type) %>%
  filter(!is.na(abstract_fr) & !abstract_fr == "", #only text with abstract
         !is.na(has_female), # only text with gender identified 
         year %in% c(1969:2024), # only text after 1969 (introduction of abstract in re)
         type %in% c("varia", "numéro spécial", "") #only scientific articles (either varia or special issue)
         ) %>% 
  mutate(is_varia = ifelse(type == "varia", 1, 0)) %>% 
  # filter english abstract 
  mutate(language = cld2::detect_language(abstract_fr, plain_text = TRUE)) %>%
  filter(language == "fr" | is.na(language)) %>% 
  group_by(id) %>% 
  mutate(
         # remove double space
         abstract_fr = str_squish(abstract_fr),
         abstract_fr = str_remove_all(abstract_fr, "^[Rr]ésumé") %>% str_trim(.),
         # remove anything after "Classification  JEL"
         abstract_fr = str_remove_all(abstract_fr, "Classification JEL.*$"),
         abstract_fr = str_remove_all(abstract_fr, "JEL [Cc]ode(s)?.*$"),
         abstract_fr = str_remove_all(abstract_fr, "JEL [Cc]lassification.*$"),
         abstract_fr = str_remove_all(abstract_fr, "(JEL : D11, L13, Q42.)|(Classification jel : A14, B10, F13)"),
         ) %>%
  mutate(text = paste(title, ".", abstract_fr)) %>% 
  ungroup %>% 
  unique
  
#check abstract distribution 
ggplot(df_text, aes(x = as.integer(year))) +
  geom_histogram(binwidth = 1, fill = "grey", color = "black") +
  labs(title = "Distribution",
       x = "Year",
       y = "Frequency") +
  theme_minimal()


saveRDS(df_text, here(intermediate_data_path, "df_text.rds"), compress = TRUE)
 

#' To install spacy: 
#' `Sys.setenv(SPACY_PYTHON = "C:/Users/thomd/Documents/.virtualenvs/r-spacyr")`
#' `spacy_install(force = TRUE)`
#' `spacy_download_langmodel("fr_core_news_lg", force = TRUE)`

spacy_initialize("fr_core_news_lg") 

parsed <- df_text %>%
  mutate(text = str_replace_all(text, "’", "'") %>% # problematic character for lemmatisation
           tolower(),
         text = str_trim(text, "both")) %>%
  pull(text) %>%
  spacyr::spacy_parse(multithread = TRUE)

id <- df_text %>% 
  distinct(id) %>% 
  ungroup %>% 
  mutate(doc_id = paste0("text", 1:n()))

parsed <- parsed %>% 
  left_join(id) %>% 
  select(-doc_id)


saveRDS(parsed, here(intermediate_data_path, "parsed.rds"), compress = TRUE)

# FILTERING TOKENS 

parsed <- readRDS(here(intermediate_data_path, "parsed.rds"))

# prepare stop_words
stop_words <- bind_rows(get_stopwords(language = "fr", source = "stopwords-iso"),
                        get_stopwords(language = "fr", source = "snowball")) %>% 
  distinct(word) %>% 
  pull(word)

uninformative_words <- c(
  "the",
  "of",
  "and",
  "do",
  "not",
  "résumé", 
  "article",
  "analyse",
  "analyser",
  "analysons",
  "analysent",
  "approche",
  "étude",
  "étudie",
  "étudions",
  "étudient",
  "montrons",
  "montrer",
  "montre",
  "montrent",
  "permettre",
  "permet",
  "permettent",
  "proposer",
  "propose",
  "proposons",
  "proposent",
  "utiliser",
  "mettre",
  "présente",
  "présentons",
  "présenter",
  "jel",
  "codes",
  "role",
  "rôle"
)

custom_stop_words <- c(stop_words, uninformative_words) %>% 
  unique


parsed_filtered <- parsed %>%
  # adjust lemma 
  # mutate(lemma = ifelse(str_detect(lemma, "priver"), "privé", lemma),
  #        lemma = ifelse(str_detect(token, "sous"), "sous", lemma)) %>% 
  # filter empty tokens 
  filter(!pos %in% c("PUNCT", "SYM", "SPACE"),
         !token %in% c("-", "δ", "α", "σ", "γ", "東一"),
         !str_detect(token, "^\\d+$")) %>%
  # remove pronoms 
  mutate(token = str_remove_all(token, "^[ld]'"),
         token = str_remove_all(token, "[[:punct:]]")) %>%
  # remove single letter 
  filter(str_detect(token, "[[:letter:]]")) %>%
  # create bigram 
  group_by(id, sentence_id) %>%
  mutate(bigram = ifelse(token_id < lead(token_id), str_c(token, lead(token), sep = "_"), NA)) %>% 
         #trigram = ifelse(token_id + 1 < lead(token_id, 2), str_c(token, lead(token), lead(token, 2), sep = "_"), NA)) %>%
  ungroup() %>%
  # remove stopwords 
  filter(!token %in% custom_stop_words)

parsed_filtered <- parsed %>%
  # Count original ids
  mutate(original_count = n_distinct(id)) %>% 
  # Filter empty tokens and track removed ids
  filter(!pos %in% c("PUNCT", "SYM", "SPACE")) %>% 
  mutate(after_filter1 = n_distinct(id)) %>%
  { message("Doc removed after first filter: ", unique(.$original_count) - unique(.$after_filter1)); . } %>% 
  filter(!token %in% c("-", "δ", "α", "σ", "γ", "東一")) %>% 
  mutate(after_filter2 = n_distinct(id)) %>%
  { message("Doc removed after second filter: ", unique(.$after_filter2) - unique(.$after_filter1)); . } %>%
  filter(!str_detect(token, "^\\d+$")) %>%
  mutate(after_filter3 = n_distinct(id)) %>%
  { message("Doc removed after second filter: ", unique(.$after_filter3) - unique(.$after_filter2)); . } %>%
  # Remove pronouns and special characters
  mutate(token = str_remove_all(token, "^[ld]'"),
         token = str_remove_all(token, "[[:punct:]]")) %>%
  # Filter single letters and stopwords
  filter(str_detect(token, "[[:letter:]]")) %>%
  mutate(after_filter4 = n_distinct(id)) %>%
  { message("Doc removed after second filter: ", unique(.$after_filter3) - unique(.$after_filter4)); . } %>%
  filter(!token %in% custom_stop_words) %>%
  mutate(after_filter5 = n_distinct(id)) %>%
  { message("Doc removed after second filter: ", unique(.$after_filter5) - unique(.$after_filter4)); . } %>%
  # Create bigrams
  group_by(id, sentence_id) %>%
  mutate(bigram = ifelse(token_id < lead(token_id), str_c(token, lead(token), sep = "_"), NA)) %>%
  ungroup()



bigrams <- parsed_filtered %>% 
  select(id, sentence_id, token_id, bigram) %>% 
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
  mutate(word = paste0(rank, "_", word)) %>% 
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
  filter(pmi_bigram > 3) %>%
  mutate(bigram = paste0(word_1, "_", word_2)) %>% 
  distinct(bigram) %>% 
  mutate(keep_bigram = TRUE)

parsed_final <- parsed_filtered %>% 
  left_join(bigrams_to_keep) %>% 
  mutate(token = if_else(keep_bigram, bigram, token, missing = token),
         token = if_else(lag(keep_bigram), lag(bigram), token, missing = token),
         token_id = if_else(lag(keep_bigram), token_id - 1, token_id, missing = token_id)) %>% 
  distinct(id, sentence_id, token_id, token)

term_list <- parsed_final %>% 
  rename(term = token)

saveRDS(term_list, here(intermediate_data_path, "term_list.rds"))
term_list <- readRDS(here(intermediate_data_path, "term_list.rds"))


# create stm objects diff pre-processing

corpora_in_dfm <- list()
corpora_in_stm <- list()

treshsholds <- c(0.001, 0.003, 0.005, 0.007, 0.01)

for (treshold in treshsholds) {

terms_frequency <- term_list %>%
  count(term, name = "frequency") %>%
  filter(frequency <= distinct(term_list, id) %>% 
           nrow() * treshold) 


#remove words 
terms_list_filtered <- term_list %>%
  anti_join(terms_frequency, by = "term")

#transform list of terms into stm object 
corpus_in_dfm <- terms_list_filtered %>%
  add_count(term, id) %>%
  cast_dfm(id, term, n)

treshold <- treshold %>% as.character()


# dfm object 
corpora_in_dfm[[treshold]] <- corpus_in_dfm


# stm object with covariate 
metadata <- terms_list_filtered %>%
  select(id) %>% 
  left_join(df_text, by = "id") %>% 
  mutate(year = as.numeric(year)) %>% 
  distinct(id, text, year, has_female, is_varia) %>%
  filter(!is.na(text))

corpus_in_stm <- quanteda::convert(corpus_in_dfm, to = "stm",  docvars = metadata)

corpora_in_stm[[treshold]] <- corpus_in_stm

}

saveRDS(corpora_in_dfm, here(intermediate_data_path, "corpora_in_dfm.rds"))
saveRDS(corpora_in_stm, here(intermediate_data_path, "corpora_in_stm.rds"))

# evaluate with a classic lda 

# k_result_lda <- ldatuning::FindTopicsNumber(
#   corpus_in_dfm,
#   topics = seq(10, 100, by = 5),
#   metrics = c("Griffiths2004", "CaoJuan2009", "Arun2010", "Deveaud2014"),
#   method = "Gibbs",
#   control = list(seed = 123, verbose = TRUE, best = TRUE),
#   mc.cores = availableCores()/2
# )
# 
# saveRDS(lda_results, here(intermediate_data_path, "k_result_lda.rds"))
# 
# k_result_lda <- readRDS(here(intermediate_data_path, "k_result_lda.rds")) 
# 
# FindTopicsNumber_plot(k_result_lda)


#' Running the script to choose the number of topics
#set.seed(123)

seed <- c(123)
nb_cores <- availableCores() * 3/4

#' Run the topic model in background
jobRunScript(here("scripts", "producing_results", "background_scripts", "stm_choosing_model.R"),
             importEnv = TRUE)



#' searching k

many_stm <- readRDS(here::here(intermediate_data_path, "many_stm.rds"))
corpora_in_stm <- readRDS(here(intermediate_data_path, "corpora_in_stm.rds"))

#prepare evaluation

evaluation_result <- many_stm %>%
  mutate(corpus_in_stm = corpora_in_stm, .by = K) %>%
  mutate(
    heldout = map(corpus_in_stm, ~ make.heldout(.x$documents, .x$vocab)),
    exclusivity = map(st_models, exclusivity),
    semantic_coherence = map2(
      st_models,
      corpus_in_stm,
      ~ semanticCoherence(.x, .y$documents)
    ),
    eval_heldout = map2(st_models, heldout, ~ eval.heldout(.x, .y$missing)),
    residual = map2(st_models, corpus_in_stm, ~ checkResiduals(.x, .y$documents)),
    bound = map_dbl(st_models, ~ max(.x$convergence$bound)),
    lfact = map_dbl(st_models, ~ lfactorial(.x$settings$dim$K)),
    lbound = bound + lfact
  ) %>%
  reframe(
    K,
    preprocessing,
    heldout = map_dbl(eval_heldout, "expected.heldout"),
    residual = map_dbl(residual, "dispersion"),
    semantic_coherence = map_dbl(semantic_coherence, mean),
    exclusivity = map_dbl(exclusivity, mean),
    lbound,
  )
 

#intemerdiate saving
#' `saveRDS(evaluation_result, here(intermediate_data_path, "evaluation_result.rds"), compress = TRUE)`
#' `evaluation_result <- readRDS(here(intermediate_data_path, "evaluation_result.rds"))`



# plotting general metrics and choose a preprocessing treshold 

k_metric_summary <- evaluation_result %>%
  rename(`Heldout` = heldout) %>%
  gather(Metric, Value, -K, -preprocessing)

gg <- k_metric_summary %>%
  ggplot(aes(K, Value, color = preprocessing, linetype = preprocessing)) +  # Include preprocessing in aes()
  geom_point(size = 1) +                                             # Removed show.legend = FALSE
  geom_line(linewidth = 1.5, alpha = 0.7, show.legend = FALSE) +                          # Removed show.legend = FALSE
  facet_wrap(~ Metric, scales = "free_y") +
  labs(
    x = "K (number of topics)",
    y = NULL,
    color = "Metric",
    linetype = "Preprocessing",
    title = "Model diagnostics by number of topics",
  ) +
  theme(text = element_text(face = "bold")) +
  theme_minimal() 

ggsave(
  "K_eval.jpg",
  device = "jpg",
  plot = gg,
  path = here(figures_path),
  width = 10,
  height = 10,
  dpi = 300
)


# save the corpus in stm with the chosen preprocessing treshold 


# filter the list 

corpus_in_stm <- corpora_in_stm %>% .[[2]]

saveRDS(corpus_in_stm, here(intermediate_data_path, "corpus_in_stm.rds"))

# now choose K 


# average exlusivity and coherence 
chosen_preprocessing <- evaluation_result %>%
  filter(preprocessing  == "0.003")

gg <- chosen_preprocessing %>%
  select(K, exclusivity, semantic_coherence) %>%
  unnest(cols = c()) %>%
  mutate(K = as.factor(K)) %>%
  ggplot(aes(semantic_coherence, exclusivity, color = K)) +
  geom_point(size = 5, alpha = 0.7) +
  scale_color_brewer(palette = "Paired") +
  labs(
    x = "Semantic coherence",
    y = "Exclusivity",
    title = "Comparing exclusivity and semantic coherence",
    subtitle = "Models with fewer topics have higher semantic coherence for more topics, but lower exclusivity"
  ) +
  theme_minimal()

ggsave(
  "K_coherence_&_exclu.jpg",
  device = "jpg",
  plot = gg,
  path = here(figures_path),
  width = 20,
  height = 10,
  dpi = 300
)

# exclusitity and coherence for each topic for each chosen K

exclusivity_coherence_by_topic <- many_stm %>%
  mutate(corpus_in_stm = corpora_in_stm, .by = K) %>%
  filter(preprocessing == "0.003") %>%
  filter(K %in% c(30, 50, 70)) %>%
  mutate(
    exclusivity = map(st_models, exclusivity),
    coherence = map2(
      st_models,
      corpus_in_stm,
      ~ semanticCoherence(.x, .y$documents)
    )
  ) %>% reframe(
    K,
    coherence = map(coherence, function(coherence) {
      tibble(topic = 1:length(coherence), coherence = coherence)
    }),
    exclusivity = map(exclusivity, function(exclus) {
      tibble(exclusivity = exclus)
    })
  ) %>%
  unnest(cols = c(coherence, exclusivity))

gg <- exclusivity_coherence_by_topic %>%
  select(K, exclusivity, coherence) %>%
  unnest(cols = c()) %>%
  mutate(K = as.factor(K)) %>%
  ggplot(aes(coherence, exclusivity, color = K)) +
  geom_point(size = 5, alpha = 0.7) +
  labs(
    x = "Semantic coherence",
    y = "Exclusivity",
    title = "Comparing exclusivity and semantic coherence",
    subtitle = "Models with fewer topics have higher semantic coherence but lower exclusivity"
  ) +
  theme_minimal()


ggsave(
  "Topic_coherence_&_exclu.jpg",
  device = "jpg",
  plot = gg,
  path = here(figures_path),
  width = 20,
  height = 10,
  dpi = 300
)



# #testing different exclusivity parameters
# weight_1 <- 0.3
# weight_2 <- 0.5
# weight_3 <- 0.7
# 
# # mix_measure <- tuning_results %>% 
# mix_measure <- many_stm %>%
#   mutate(
#     frex_1 = map(st_models, average_frex, w = weight_1, nb_terms = 10),
#     frex_2 = map(st_models, average_frex, w = weight_2, nb_terms = 10),
#     frex_3 = map(st_models, average_frex, w = weight_3, nb_terms = 10)
#   ) %>%
#   select(K, frex_1, frex_2, frex_3)
# 
# setnames(mix_measure,
#          c("frex_1",
#            "frex_2",
#            "frex_3"),
#          c(
#            paste0("frex_mean_", weight_1),
#            paste0("frex_mean_", weight_2),
#            paste0("frex_mean_", weight_3)
#          ))
# 
# gg  <- mix_measure %>%
#   pivot_longer(cols = starts_with("frex"),
#                names_to = "measure",
#                values_to = "measure_value") %>%
#   mutate(measure_value = unlist(measure_value)) %>%
#   ggplot(aes(K, measure_value)) +
#   geom_point(size = 2, alpha = 0.7) +
#   geom_line() +
#   facet_wrap( ~ measure, scales = "free_y") +
#   theme_bw() +
#   labs(x = "Number of topics",
#        y = "Frex mean",
#        title = "Frex mean value for different number of topics and preprocessing steps")
# 
# ggsave(
#   "plot_mix_exclusivity.jpg",
#   device = "jpg",
#   plot = gg,
#   path = here(figures_path, "tm"),
#   width = 20,
#   height = 10,
#   dpi = 300
# )

#' #'choose and save the topic model 
#' 
#' many_stm <- readRDS(here(intermediate_data_path, "many_stm.rds"))
#' 
#' 
#' ks <- many_stm %>% pull(K)
#' 
#' for (k in ks) {
#' 
#'   stm <- filter(many_stm, K == k) %>%  pull(st_models) %>% .[[1]]
#'   
#'   gamma <- tidy(stm, matrix = "gamma")
#'   
#'   label_topic <- labelTopics(stm, n = 20)
#'   
#'   meta <- prepped_docs$meta %>% 
#'     mutate(document = row_number())
#'   
#'   top_terms <- label_topic %>% .[[1]] %>% 
#'     as_tibble() %>% 
#'     reframe(topic_label = pmap_chr(., ~ paste(c(...), collapse = ", "))) %>% 
#'     mutate(topic = row_number()) 
#'   
#'   
#'   gamma <- tidy(stm,
#'                 matrix = "gamma") %>% 
#'     left_join(meta) %>% 
#'     left_join(top_terms, by = "topic") 
#'   
#'   saveRDS(gamma, here(intermediate_data_path, "evaluation_tm", glue::glue("gamma_{k}.rds")))
#'   
#'   display_topics <- k
#'   
#'   gamma_mean <- gamma %>%
#'     group_by(topic, topic_label) %>%
#'     summarise(gamma = mean(gamma)) %>%
#'     top_n(display_topics, gamma) %>% 
#'     ungroup %>% 
#'     mutate(topic = reorder(topic, gamma))
#'   
#'   gg <- gamma_mean %>%
#'     ggplot() +
#'     geom_segment(
#'       aes(x = 0, xend = gamma, y = topic, yend = topic
#'       ),
#'       color = "black",
#'       size = 0.5) +
#'     geom_text(
#'       aes(x = gamma, y = topic, label = topic_label),
#'       hjust = -.01,
#'       nudge_y = 0.0005,
#'       size = 4
#'     ) +
#'     scale_x_continuous(
#'       expand = c(0, 0),
#'       limits = c(0, max(gamma_mean$gamma) + 0.1),
#'       labels = percent_format()
#'     ) +
#'     theme_light() +
#'     theme(plot.title = element_text(size = 8)) +
#'     labs(
#'       y = expression(beta),
#'       x = NULL,
#'       title = glue::glue("Top {display_topics} topics by prevalence"),
#'       subtitle =  "Words are the words within each topic with the highest probability "
#'     )
#'   
#'   ggsave(
#'     glue::glue("gamma_summary_{display_topics}.png"),
#'     device = ragg::agg_png,
#'     plot = gg,
#'     path = here(intermediate_data_path, "evaluation_tm"),
#'     width = 30, 
#'     height = 40,
#'     units = "cm", 
#'     res = 300
#'   )
#' }
#' 
#' 
#' # saveRDS(filter(many_stm, K == 50), 
#' #         here(intermediate_data_path, 
#' #              "chosen_topic_models.rds"))
#' 
