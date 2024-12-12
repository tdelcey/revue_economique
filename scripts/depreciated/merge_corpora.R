  source(here::here("scripts","0_paths_and_packages.R"))


# load data 
documents_persee <- readRDS(here(persee_data_path, "documents_persee_aoi.rds"))
documents_cairn <- readRDS(here(cairn_data_path, "documents_cairn.rds"))
cairn_ref <- read_xlsx(here(cairn_data_path,"RECO_31-01-2024_références_sortantes.xlsx"))
cairn_citations <- read_xlsx(here(cairn_data_path,"RECO_31-01-2024_références_entrantes.xlsx"))

################
# PERSEE CAIRN #
################

# bind persee and cairn data 
cairn_persee <- documents_persee %>%
  filter(date < 2001) %>%
  mutate(doi = str_remove_all(doi, "doi\\:")) %>%
  mutate(source_data_extraction = "Persée") %>%
  bind_rows(documents_cairn) %>%
  mutate(source_data_extraction = ifelse(is.na(source_data_extraction), "cairn", source_data_extraction))

saveRDS(cairn_persee, here(clean_corpus_path, "cairn_persee.rds"))
saveRDS(cairn_persee, here(app_path, "cairn_persee.rds"))

xlsx::write.xlsx(cairn_persee %>% unnest(authors), here(exploration_path, "cairn_persee.xlsx"), showNA = TRUE)

# distribution 

gg <- cairn_persee %>%
  count(date) %>%
  ggplot(aes(x = as.integer(date), y = n)) +
  geom_line() + 
  geom_point() +
  labs(title = "Distribution des documents",
      caption = "Note: Inclus les articles en peer review et les autres types de documents (note, essai, revue d'un livre, etc.).",
      y = "",
      x = "") +
  theme_light()

ggsave("Distrubtion.jpg", device = "jpg", plot = gg, path = here(exploration_path), width=20, height=10, dpi=300)


type_cairn_persee <- cairn_persee %>%
  mutate(type2 = case_when(is.na(type) ~ "cairn", 
                           !str_detect(type, "article") ~ "autres",
                           .default = "article")) %>%
  add_count(type2, date)

gg <- type_cairn_persee %>%
  ggplot(aes(x = as.integer(date),
         y = n,
         color = type2))  +
  geom_line() + 
  labs(
    title = "Distribution des documents",
    caption = "Note: Les données de cairns ne distinguent pas les articles des autres types de documents.",
    y = "",
    x = ""
  ) +
  theme_light()

ggsave("Distrubtion_selon_le_type.jpg", device = "jpg", plot = gg, path = here(exploration_path), width=20, height=10, dpi=300)


gg <- cairn_persee %>%
  filter(type == "article" | is.na(type)) %>%
  reframe(date = date, 
            has_abstract = ifelse(is.na(abstract_fr), "no", "yes")) %>%
  count(date, has_abstract) %>%
  ggplot(aes(x = as.integer(date), y = n, fill = has_abstract, group = has_abstract)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Évolution du nombre d'abstracts disponibles par date",
       x = "",
       y = "",
       caption = "Note: Les documents issus de persée qui ne sont pas des articles sont exclus.",
       fill = "Abstract disponible") +
  theme_minimal()

ggsave("asbtracts_disponibles.jpg", device = "jpg", plot = gg, path = here(exploration_path), width=20, height=10, dpi=300)


# top authors 
top_authors <- cairn_persee %>%
  # filter(type == "article" | is.na(type)) %>%
  unnest(authors) %>%
  mutate(authors = str_trim(authors, "both")) %>%
  count(authors, type) %>%
  arrange(desc(n))

xlsx::write.xlsx(top_authors, here(exploration_path, "top_auteurs.xlsx"))


# co-authors 
articles_normalises  <- cairn_persee %>% 
  filter(type == "article" | is.na(type)) %>%
  mutate(auteurs = map(authors, ~ tolower(.x))) %>%
  unnest(auteurs) %>%
  select(id, auteurs)

# nodes <- articles_normalises %>%
#   rename(source_id = auteurs) %>%
#   select(source_id) %>% 
#   filter(!is.na(source_id)) %>%
#   unique 

# edges <- articles_normalises %>%
#   rename(source_id = auteurs,
#          target_id = id) %>%
#   filter(!is.na(source_id))
# 
# network <- build_network(nodes = nodes,
#               directed_edges = edges,
#               source_id = "source_id",
#               target_id = "target_id",
#               cooccurrence_method = "coupling_angle")
# 
# network %>%
#   activate(edges) %>%
#   as_tibble() %>% view()

edges <- biblionetwork::coauth_network(
  articles_normalises,
  authors =  "auteurs",
  articles =  "id",
  method = "fractional_counting",
  cosine_normalized = FALSE) %>%
  arrange(desc(weight))

  

xlsx::write.xlsx(edges, here(exploration_path, "top_co-auteurs.xlsx"))


##########################
# Extract textual values #
##########################

my.profiles <- ECIMCI_profiles[names(ECIMCI_profiles) %in% c("en", "fr")]


cairn_persee_text <- cairn_persee %>%
  filter(type == "article" | is.na(type)) %>%
  mutate(title_language = textcat::textcat(title, p = my.profiles)) %>%
  select(id, title, abstract_fr, abstract_en, title_language, date) 

saveRDS(cairn_persee_text, here(clean_corpus_path, "cairn_persee_text.rds"))



###################
# P&C + OPEN ALEX #
################### 


# re_filtered_openalex <- readRDS(here(openalex_data_path, "re_filtered_openalex.rds")) 
cairn_persee <- readRDS(here(clean_corpus_path, "cairn_persee.rds"))

re_filtered_openalex <- readRDS(here(openalex_data_path, "re_filtered_openalex.rds")) 

re_filtered_openalex <- re_filtered_openalex %>%
  select(doi, ab, cited_by_count, cited_by_api_url, referenced_works, display_name) %>%
  mutate(doi = str_remove(doi, "https://doi.org/")) %>%
  rename_with(~paste0("openalex_", .x)) 

doi_match <- cairn_persee %>%
  inner_join(re_filtered_openalex, 
             by = c("doi" = "openalex_doi"),
             na_matches = "never")

no_doi_match <- cairn_persee %>%
  filter(!id %in% doi_match$id)



