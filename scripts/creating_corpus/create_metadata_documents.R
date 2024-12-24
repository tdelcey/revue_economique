source(here::here("scripts","paths_and_packages.R"))


metadata <- xlsx::read.xlsx(here(exploration_path, "Contenu_de_la_revue_economique.xlsx"), sheetIndex = 1, showNA = TRUE)
  
metadata %>% 
  # filter(!is.na(Titre) | is.na(Nom)) %>% 
  # count(Civilité) %>% 
  view()
  
metadata_clean <- metadata %>%
  filter(!is.na(Titre),
         !is.na(Nom),
         !is.na(Prénom)) %>% 
  add_count(NA.) %>%
  mutate(type = case_when(
    str_detect(NA., "Note bibliographique") ~ "note bibliographique",
    str_detect(NA., "Compte rendu") ~ "compte rendu",
    str_detect(NA., "article court") ~ "article court",
    str_detect(NA., "Note de lecture") ~ "note de lecture",
    str_detect(NA., "Chronique") ~ "chronique",
    str_detect(NA., "Commentaire") ~ "commentaire",
    is.na(NA.) ~ "varia",
    n == 1 ~ "others",
    .default = "numéro spécial"
  )) %>%
  mutate(titre_numero_special = ifelse(type == "numéro spécial", NA., NA),
         is_afse = ifelse(Mélange == "Afse", 1, 0),  
         is_afse = ifelse(is.na(is_afse), 0, 1)) %>% 
  rename(jel = Codes.JEL..à.partir.de.1995.,
         institution = Appartenance.des.auteurs..à.partir.de.1995.) %>%
  select(-starts_with("NA")) %>%
  mutate(Numéro.de.volume = str_remove_all(Numéro.de.volume, "vol\\.") %>% str_trim()) %>%
  rename(title = Titre, 
         volume = Numéro.de.volume,
         issue = Numéro,
         year = Année,
         n_authors = Nombre.d.auteurs) %>%
  select(-c(Classement, Mélange, Nombre.d.auteurs.1, showNA, n)) %>%
  mutate(gender = case_when(str_detect(Civilité, "Monsieur") ~ "H",
                            str_detect(Civilité, "Madame") ~ "F",
                            .default = NA)) %>% 
  mutate(authors = str_c(Nom, Prénom, sep = ", ")) %>%
  select(-Nom, -Prénom, -Civilité) %>% 
  mutate(across(where(is.character), str_trim)) %>% 
  group_by(across(-c(authors, institution, gender))) %>%
  mutate(authors = list(tibble(authors = authors, 
                               institution = institution, 
                               gender = gender))) %>%
  select(-institution, -gender) %>% 
  ungroup() %>% 
  unique() %>%
  mutate(id_temp = row_number())
  

metadata_clean %>% get_dupes(title) %>% view



# load data 
documents_persee <- readRDS(here(persee_data_path, "documents_persee_aoi.rds"))
documents_cairn <- readRDS(here(cairn_data_path, "documents_cairn.rds"))
# cairn_ref <- read_xlsx(here(cairn_data_path,"RECO_31-01-2024_références_sortantes.xlsx"))
# cairn_citations <- read_xlsx(here(cairn_data_path,"RECO_31-01-2024_références_entrantes.xlsx"))

documents_cairn <- documents_cairn %>%
  mutate(
    volume = str_extract(source, "\\|\\s*\\d+\\s*\\|") %>%
      str_replace_all("\\|", "") %>%
      str_trim() %>%
      as.character(),
    issue = str_extract(source, "\\|\\s*\\d+\\s*\\|\\s*\\d") %>%
      str_extract(., "\\d+$") %>% 
      str_trim(),
    issue = if_else(str_detect(source, "HS"), "Hors série", issue),
    issue = ifelse(str_detect(source, " Pub. aticipées"), "Forthcoming", issue)
  )


# bind persee and cairn data 
cairn_persee <- documents_persee %>%
  filter(date < 2001) %>%
  mutate(doi = str_remove_all(doi, "doi\\:")) %>%
  mutate(source_data_extraction = "Persée") %>%
  mutate(
    num_parts = str_extract(id, "num_[0-9]+_[0-9]+") %>%
      str_remove("num_") %>%
      str_split("_", simplify = TRUE),
    volume = as.character(num_parts[, 1]),
    issue = as.character(num_parts[, 2]),
    issue = if_else(str_detect(id, "hos"), "Hors série", issue) 
    
  ) %>%
  select(-num_parts)%>%
  bind_rows(documents_cairn) %>%
  mutate(source_data_extraction = ifelse(is.na(source_data_extraction), "cairn", source_data_extraction))

# saveRDS(cairn_persee, here(clean_corpus_path, "cairn_persee.rds"))
# saveRDS(cairn_persee, here(app_path, "cairn_persee.rds"))
# 
# xlsx::write.xlsx(cairn_persee %>% unnest(authors), here(exploration_path, "cairn_persee.xlsx"), showNA = TRUE)
# 

to_match <- cairn_persee %>%
  select(-c(type, source)) %>%
  unnest(authors) %>%
  mutate(
    title = str_to_lower(title) %>%
      stri_trans_general(., "Latin-ASCII") %>%
      str_remove_all("(<<|>>)") %>%
      str_replace_all("[:punct:]", " ") %>%
      str_remove_all("\\b(l|d)\\b") %>%
      str_replace_all("\\s\\s+", " ") %>%
      str_trim(),
    name_match = str_extract(authors, "^[^,]+") %>%
      str_to_lower() %>%
      stri_trans_general(., "Latin-ASCII") %>%
      str_remove_all("(<<|>>)") %>%
      str_replace_all("[:punct:]", " ") %>%
      str_remove_all("\\b(l|d)\\b") %>%
      str_replace_all("\\s\\s+", " ") %>%
      str_trim(),
    year = as.numeric(date)
  ) %>%
  select(id, name_match, title, abstract_fr, abstract_en, volume, issue, year, authors, doi, url)

re <- metadata_clean %>%
  unnest(authors) %>%
  mutate(
    title = str_to_lower(title) %>%
      stri_trans_general(., "Latin-ASCII") %>%
      str_remove_all("(<<|>>)") %>%
      str_replace_all("[:punct:]", " ") %>%
      str_remove_all("\\b(l|d)\\b") %>%
      str_replace_all("\\s\\s+", " ") %>%
      str_trim(),
    name_match = str_extract(authors, "^[^,]+") %>%
      str_to_lower() %>%
      stri_trans_general(., "Latin-ASCII") %>%
      str_remove_all("(<<|>>)") %>%
      str_replace_all("[:punct:]", " ") %>%
      str_remove_all("\\b(l|d)\\b") %>%
      str_replace_all("\\s\\s+", " ") %>%
      str_trim(),
  ) %>%
  unique


match_get_id <- function(df_main, df_match, variable_list_for_match, id = "id", title_col = "title", threshold = 10) {
  
  # Ensure data is clean and ready for matching
  df_main <- df_main %>% filter_at(vars(variable_list_for_match), all_vars(!is.na(.)))
  df_match <- df_match %>% filter_at(vars(variable_list_for_match), all_vars(!is.na(.)))
  
  # Create a unique identifier by uniting relevant columns
  match_variable_name <- paste0(variable_list_for_match, collapse = "_")
  df_main <- df_main %>% unite("combined_match_var", variable_list_for_match, sep = "_", remove = FALSE)
  df_match <- df_match %>% unite("combined_match_var", variable_list_for_match, sep = "_", remove = TRUE)
  
  # Join dataframes by combined match variable
  matched_df <- df_main %>% inner_join(df_match, by = "combined_match_var", suffix = c(".main", ".match"))
  
  # Calculate Levenshtein distance for titles and filter based on the threshold
  matched_df <- matched_df %>%
    mutate(levenshtein_dist = stringdist::stringdist(!!sym(paste0(title_col, ".main")), !!sym(paste0(title_col, ".match")), method = "lv")) %>%
    filter(levenshtein_dist <= threshold)
  
  # Clean the data to keep only one title column
  matched_df <- matched_df %>%
    select(-contains("combined_match_var"), -contains(".match"), -levenshtein_dist) %>%
    rename_with(~ str_remove_all(., ".main"), contains("main"))
  
  return(matched_df)
}

match1 <- c("volume", "issue", "year", "name_match")
matched <- match_get_id(df_main = re, df_match = to_match, variable_list_for_match = match1, id = "id")

# hand cleaning 

#' `xlsx::write.xlsx(matched %>% filter(!id_temp %in% metadata_clean$id_temp),here(exploration_path, "id_match_by_hand.xlsx"), sheetIndex = 1, showNA = TRUE)`
  
metadata_hand <- xlsx::read.xlsx(here(exploration_path, "id_match_by_hand.xlsx"), sheetIndex = 1, showNA = TRUE) %>%
  select(id, id_temp) %>%
  filter(!is.na(id))

matched_id <- matched %>% select(id, id_temp) %>%
  bind_rows(metadata_hand) %>% unique


df <- matched_id %>%
  select(-authors) %>%
  mutate(id_temp = as.integer(id_temp)) %>% 
  left_join(metadata_clean %>% select(id_temp, authors)) %>%
  select(-n_authors) %>%
  left_join(to_match %>% select(id, abstract_fr, abstract_en, url, doi)) %>%
  unique %>%
  filter(!str_detect(id, "RECO_P[:digit:]{4}"))

# add 2022 and 2023 re docs that are not in the original xlsx

too_add <- to_match %>% 
  filter(year > 2021) %>% 
  filter(!id %in% corpus$id) %>% 
  mutate(year = as.character(year)) %>% 
  group_by(id) %>% 
  mutate(authors = list(tibble(authors = authors,
                               institution = NA, 
                               gender = NA))) %>% 
  unique

df <- bind_rows(df, too_add) %>% 
  select(-name_match)


#' `saveRDS(df, here(clean_corpus_path, "re_metadata_1950_2024.rds"))`
#' `xlsx::write.xlsx2(df, here(clean_corpus_path, "re_metadata_1950_2024.xlsx"), showNA = TRUE)`

data <- readRDS(here(clean_corpus_path, "re_metadata_1950_2024.rds"))