source(here::here("scripts","0_paths_and_packages.R"))


######################
##### OPEN ALEX ######
######################

options(openalexR.mailto = "thomdelcey@gmail.com")
options(openalexR.apikey = "tdelcey")


# # download papers from revue économique 
# 
# re_open_alex <- openalexR::oa_fetch(
#   journal = "https://openalex.org/sources/s115516397",
#   entity = "works",
#   abstract = TRUE,
#   verbose = TRUE
# )
# 
# saveRDS(re_open_alex, here(openalex_data_path, "re_open_alex.rds"))



# filtering   
re_filtered_openalex <- re_papers %>%
  # has an author 
  filter(!is.na(author))  



saveRDS(re_filtered_openalex, here(openalex_data_path, "re_filtered_openalex.rds"))
re_filtered_openalex <- readRDS(here(openalex_data_path, "re_filtered_openalex.rds"))

#distribution 


re_filtered_openalex %>%
  count(publication_year) %>%
  ggplot(aes(
    x = as.integer(publication_year),
    y = n
  )) + 
  geom_line() + 
  geom_point() + 
  labs(title = "Document par années",
       y = "%",
       x = "") +
  theme_light()


# evaluation references 

re_filtered_openalex %>%
  mutate(has_reference = ifelse(referenced_works == "NA", "no", "yes")) %>%
  select(has_reference, publication_year) %>%
  add_count(publication_year) %>%
  add_count(has_reference, publication_year) %>%
  mutate(n_perc  = nn/n*100) %>% 
  unique() %>%
  filter(has_reference == "yes") %>%
  ggplot(aes(
    x = as.integer(publication_year),
    y = n_perc,
    group = has_reference,
    color = has_reference
  )) + 
  geom_line() + 
  geom_point() + 
  labs(title = "Documents avec les métadonnées sur les références",
       y = "%",
       x = "") +
  theme_light()


re_filtered_openalex %>%
  mutate(has_abstract = ifelse(is.na(ab), "no", "yes")) %>%
  select(has_abstract, publication_year) %>%
  add_count(publication_year) %>%
  add_count(has_abstract, publication_year) %>%
  mutate(n_perc  = nn/n*100) %>% 
  unique() %>%
  filter(has_abstract == "yes") %>%
  ggplot(aes(
    x = as.integer(publication_year),
    y = n_perc,
    group = has_abstract,
    color = has_abstract
  )) + 
  geom_line() + 
  geom_point() + 
  labs(title = "Documents avec les métadonnées sur les abstracts",
       y = "%",
       x = "") + 
  theme_light()


re_filtered_openalex %>%
  select(publication_year, language) %>%
  add_count(publication_year) %>%
  add_count(language, publication_year) %>%
  mutate(n_perc  = nn/n*100) %>% 
  unique() %>%
  filter(language %in% c("en", "fr")) %>%
  ggplot(aes(
    x = as.integer(publication_year),
    y = n_perc,
    group = language,
    color = language
  )) + 
  geom_line() + 
  geom_point() + 
  labs(title = "Langues des documents",
       y = "%",
       x = "") + 
  theme_light()


# download references of papers from revue économique 

re_filtered_openalex <- re_filtered_openalex %>%
  select(id, referenced_works) %>%
  unnest_longer(referenced_works)



saveRDS(ref_re_openalex, here(openalex_data_path, "ref_re_openalex.rds"))



