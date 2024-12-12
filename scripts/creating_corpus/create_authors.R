source(here::here("scripts","0_paths_and_packages.R"))


persee_authors <- readRDS(here(persee_data_path, "documents_persee_aoi.rds")) %>% 
  select(id, authors) %>%
  unnest(authors)

# # persee 
# 
rdf_data_authors <- rdflib::rdf_parse(here(persee_data_path, "PERSEE_reco_persons_2021-09-22.rdf"))
query_result_authors <- rdf_query(rdf_data_authors, "SELECT ?s ?p ?o WHERE { ?s ?p ?o }")


# cairn rdf data
persee_links <- query_result_authors %>%
  as_tibble() %>%
  filter(str_detect(s, "Person")) %>%
  mutate(columns_name = basename(p)) %>%
  filter(str_detect(columns_name, "^(givenName|name|familyName|biography|birthDate|deathDate|depiction|page|owl#sameAs)$")) %>%
  filter(!is.na(o)) %>%
  pivot_wider(names_from = columns_name,
              values_from = o,
              id_cols = "s",
              values_fn = list(o = function(x) paste(x, collapse = "+")))  %>% # Concatenate unique values, replacing              values_fill = list(o = NA)) %>%
  rename(id = s,
         pro_pages = page,
         data_pages = "owl#sameAs") %>%
  mutate(id_ref = str_extract(data_pages, "http://www.idref.fr/[0-9]+/id")) %>%
  mutate(authors = paste(familyName, givenName, sep = ", "))


persee_authors_information <- persee_authors %>%
  rename(id_document = id) %>%
  left_join(persee_links, by = "authors") %>%
  rename(Persee_FullName = name,
         Persee_GivenName = givenName,
         Persee_FamilyName = familyName,
         id_persee = id)

# add gender 

gender <- readRDS(here(clean_corpus_path, "re_metadata_1950_2024.rds")) %>%
  select(id, authors, year) %>%
  unnest(authors) %>%
  select(id, authors, gender, institution, year) %>%
  rename(id_document = id) %>% 
  mutate(name_match = paste(str_extract(authors, ".*,"), str_extract(authors, ", [A-z]{1}")),
         name_match = ifelse(str_detect(name_match, "NA"), NA, name_match)) 


authors_information <- persee_authors_information %>%
  mutate(name_match = paste(str_extract(authors, ".*,"), str_extract(authors, ", [A-z]{1}")),
         name_match = ifelse(str_detect(name_match, "NA"), NA, name_match)) %>%
  right_join(gender, by = c("id_document", "name_match"))

authors_nested <- authors_information %>%
  select(-authors.x, -name_match) %>%
  rename(authors = authors.y) %>%
  group_by(across(-c(id_document, institution, year))) %>%
  mutate(documents = list(tibble(id_document = id_document,
                                 institution = institution,
                                 year = year)),
         n_documents  = n()) %>%
  select(-c(id_document, institution, year)) %>%
  unique() %>% 
  ungroup()


# Define the first_non_na function
first_non_na <- function(x) {
  non_na_values <- x[!is.na(x)]
  if(length(non_na_values) > 0) {
    return(non_na_values[1])
  } else {
    return(NA)
  }
}

# Use summarize() to merge the tibbles and keep non-NA values
authors <- authors_nested %>%
  group_by(authors) %>%
  mutate(documents = list(bind_rows(documents)), 
         n_documents = sum(n_documents)) %>% 
  mutate_at(vars(-c("authors", "documents")), first_non_na) %>%
  unique %>% 
  ungroup() %>%
  mutate(id_authors = paste0("auth_", row_number())) %>% 
  relocate(id_authors, authors, authors, n_documents, documents, gender, birthDate, deathDate, biography, id_persee, id_ref, pro_pages, data_pages) %>% 
  arrange(authors) %>%
  unique


# some last name and first name are reversed

standardize_name <- function(name) {
  # Split the name into parts
  parts <- str_split(name, ", ") %>% unlist()
  # Sort the parts and paste them back together
  sorted_name <- sort(parts) %>% paste(collapse = ", ")
  return(sorted_name)
}

# Identify duplicates
duplicates <- authors %>%
  mutate(standardized_name = sapply(authors, standardize_name)) %>%
  group_by(standardized_name) %>%
  filter(n() > 1) %>%
  ungroup()

authors <- authors %>%
  mutate(standardized_name = sapply(authors, standardize_name)) %>%
  group_by(standardized_name) %>% 
  mutate(documents = list(bind_rows(documents)), 
         n_documents = sum(n_documents)) %>% 
  mutate_at(vars(-c("documents")), first_non_na) %>% 
  unique %>% 
  ungroup %>% 
  select(-standardized_name)

# final cleaning 

authors <- authors %>% 
  mutate(across(where(is.character), ~ str_trim(.)))

#' `saveRDS(authors, here(clean_corpus_path, "re_authors_1950_2024.rds"))`

authors <- readRDS(here(clean_corpus_path, "re_authors_1950_2024.rds"))

authors_unnest <- authors2 %>% 
  unnest(documents) %>% 
  select(-biography, -Persee_FamilyName, -Persee_GivenName, -Persee_FullName, -depiction)

xlsx::write.xlsx2(authors_unnest, here(clean_corpus_path, "re_authors_1950_2024.xlsx"), showNA = TRUE)


gg <- authors_unnest %>%
  filter(!is.na(gender)) %>% 
  add_count(year) %>% 
  add_count(year, gender) %>% 
  group_by(year, gender) %>% 
  summarise(freq = nn / n) %>% 
  unique %>% 
  ggplot(aes(x = as.integer(year), y = freq, fill = gender)) +
  geom_col() +
  labs(title = "Genre de l'auteur",
       x = "",
       y = "",
       fill = "Genre") +
    scale_fill_brewer(name = "Genre",
                      palette = "Dark2") +
  theme_light()


ggsave(
  "Genre_auteur.jpg",
  device = "jpg",
  plot = gg,
  path = here(figures_path),
  width = 20,
  height = 10,
  dpi = 300
)
