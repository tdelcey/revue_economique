source(here::here("scripts","0_paths_and_packages.R"))


# references 
cairn_ref <- read_xlsx(here(cairn_data_path,"RECO_31-01-2024_références_sortantes.xlsx"))

ref_journals <- cairn_ref %>%
  rename(journal = `Titre revue citée`) %>% 
  mutate(journal = str_to_lower(journal) %>% 
           str_remove(., "\\s?the") %>% 
           str_trim(., "both")) %>%
  count(journal) %>%
  arrange(desc(n)) %>% 
  filter(!is.na(journal)) %>% 
  mutate(is_international = NA)


wos_discipline <- readRDS(here(wos_all, "disciplines.rds"))
wos_journal <- readRDS(here(wos_all, "revues.rds"))

wos_classification <- wos_journal %>% 
  left_join(wos_discipline, by = "Code_Discipline") %>% 
  rename(journal = Revue) 

wos_classification <- wos_classification %>% 
  mutate(journal = journal %>% str_to_lower() %>% str_remove("\\s?the") %>% str_trim())


ref_journals_wfield <- ref_journals %>% 
  left_join(wos_classification, by = c("journal" = "journal")) %>% 
  rename(field = ESpecialite) %>% 
  select(-Code_Revue, -Code_Discipline)


#' `xlsx::write.xlsx(ref_journals_wfield, here(clean_corpus_path, "ref_journals.xlsx"), showNA = TRUE)` 



# citations
cairn_citations <- read_xlsx(here(cairn_data_path,"RECO_31-01-2024_références_entrantes.xlsx"))

citations_journals <- cairn_citations %>%
  rename(journal = `Titre revue soure`) %>% 
  mutate(journal = str_to_lower(journal) %>% 
           str_remove(., "\\s?the") %>% 
           str_trim(., "both")) %>%
  count(journal) %>%
  arrange(desc(n)) %>% 
  filter(!is.na(journal)) %>% 
  mutate(is_international = NA,
         field = NA)


cairn_ref_unclean <- cairn_ref %>% 
  filter(is.na(DOI)) %>% 
  select(`ID_ARTICLE source`, `Chaîne de la référence`) %>%
  rename(id = `ID_ARTICLE source`,
         reference = `Chaîne de la référence`) 


cairn_ref_unclean %>% 
  head() %>%
  pull(reference)


