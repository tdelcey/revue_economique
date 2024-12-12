source(here::here("scripts","0_paths_and_packages.R"))


# persee 
rdf_data_documents <- rdflib::rdf_parse(here(persee_data_path, "PERSEE_reco_doc_2021-08-27.rdf"))
query_result_documents <- rdf_query(rdf_data_documents, "SELECT ?s ?p ?o WHERE { ?s ?p ?o }")


documents <- query_result_documents %>%
  as_tibble() %>%
  filter(str_detect(s, "Web")) %>%
  mutate(columns_name = basename(p)) %>%
  filter(columns_name == "tableOfContents") %>%
  pivot_wider(
    names_from = columns_name,
    values_from = o,
    id_cols = "s",
    values_fn = list(
      o = function(x)
        paste(x, collapse = "+")
    ),
    values_fill = list(o = NA)
  )

documents <- documents %>%
  mutate(toc = map(tableOfContents, function(html_text) {
    if (length(html_text) == 0) {
      return(NA)
    } else {
      
      # Lire le HTML et extraire les éléments 'li'
      items <- read_html(html_text) %>% html_nodes("li")
      titles <- html_text(items) %>% str_trim() %>%
        str_remove_all(., "(  |\\n).*")
      
      # Calculer le niveau en fonction du nombre de balises 'ol' parentes
      levels <- map(items, function(item) {
        length(html_nodes(item, xpath = "ancestor::ol"))
      })
      
      # Créer un tibble avec les titres et leurs niveaux
      toc <- tibble(title = titles, level = levels)
      return(toc)
    }
  }))


documents <- documents %>%
  select(-tableOfContents)


saveRDS(documents, here(persee_data_path, "persee_toc.rds"))
persee_toc <- readRDS(here(persee_data_path, "persee_toc.rds"))


## cairn
xml_files <- fs::dir_ls(here(cairn_data_path, "RECO"), recurse = TRUE, glob = "*.xml")

# Fonction pour extraire les titres de sections et leurs niveaux
extract_sections <- function(file_path) {
  xml_doc <- read_xml(file_path)
  
  sections <- xml_find_all(xml_doc, ".//section1 | .//section2 | .//section3 | .//section4 | .//section5 | .//section6")
  
  data <- map_df(sections, ~{
    section_title <- xml_text(xml_find_first(.x, "titre"))
    section_level <- xml_name(.x) %>% gsub("section", "", .) %>% as.integer()
    
    tibble(
      title = section_title,
      level = section_level
    )
  })
  
  return(data)
}

plan(multisession)  # Utilise des sessions multiples pour le parallélisme


sections_data <- furrr::future_map(xml_files, extract_sections, .progress = TRUE)
names(sections_data) <- basename(xml_files) %>% str_remove(".xml")

cairn_toc <- tibble(
  id = names(sections_data),
  toc = sections_data
)


# merge

persee_toc <- persee_toc %>%
  mutate(toc = map(toc, ~ .x %>% mutate(level = as.integer(level))))

toc <- persee_toc %>%
  rename(id = s) %>%
  mutate(year = str_extract(id, "_([0-9]{4})_") %>% str_remove_all(., "_")) %>%
  filter(year %in% c(1950:2000)) %>%
  select(-year) %>%
  bind_rows(cairn_toc)

saveRDS(toc, here(clean_corpus_path, "toc.rds"))

toc_unnest <- toc %>% 
  unnest(toc)

xlsx::write.xlsx(toc_unnest, here(clean_corpus_path, "toc.xlsx"), showNA = TRUE)



