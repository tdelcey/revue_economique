source(here::here("scripts","0_paths_and_packages.R"))


######################
###### PERSEE ########
######################

# two options for persee, use the aoi (simpler) or download the rdf file from data.persee (more complex but more metadata: iscitedby and toc)


# with oai 

files_names <- list.files(path = here(data_path, "raw_source", "gallicagram", "RECO_Persee"), pattern = "\\.txt$", full.names = FALSE)

ids <- str_remove_all(files_names, "\\.txt") %>%
  str_remove_all(., "_[:digit:]{4}$")

extract_nodes_text <- function(html, node) {
  text <- html %>%
    html_nodes(node) %>%
    html_text(trim = TRUE) # Ajout de trim pour nettoyer le texte
  
  # Remplacer character(0) par NA
  if (length(text) == 0) {
    text <- NA
  }
  
  return(text)
}


tibble <- tibble()
list_errors <- list()
pb <- txtProgressBar(min = 0, max = length(ids), initial = 0)

for (i in 1:length(ids)) {
  setTxtProgressBar(pb, i)
  tryCatch({
    url <-
      paste0(
        "http://oai.persee.fr/oai?verb=GetRecord&metadataPrefix=oai_dc&identifier=oai:persee:article/", 
        ids[[i]]
      )
    
    page <- read_html(url)
    
    metadata <- html_node(page, "metadata")
    
    row <- tibble(
      id = ids[[i]],
      url = extract_nodes_text(metadata, "identifier") %>% list(),
      title = extract_nodes_text(metadata, "title"),
      abstract_fr = extract_nodes_text(metadata, "description[xml\\:lang=fr]"),
      abstract_en = extract_nodes_text(metadata, "description[xml\\:lang=en]"),
      authors = extract_nodes_text(metadata, "creator") %>% list(),
      date = extract_nodes_text(metadata, "date"),
      language = extract_nodes_text(metadata, "language"),
      type = extract_nodes_text(metadata, "type"),
      source = html_nodes(metadata, xpath = "//description[not(@*)]") %>% html_text() #description node with no attribute 
    )
    
    row <- row %>% 
      mutate(across(everything(), ~ifelse(length(.x) == 0, NA_character_, .x)))
    
    
    tibble <- bind_rows(tibble, row)
    
  },
  error = function(e) {
    message(paste("Erreur pour l'ID :", ids[[i]], "- Message d'erreur :", e$message))
  })
close(pb)
}

tibble <- tibble %>%
  mutate(doi = map_chr(url, ~ifelse(length(.x) > 1, .x[2], NA)),
         url = map_chr(url, ~ifelse(length(.x) > 0, .x[1], NA)))


saveRDS(tibble, here(persee_data_path, "documents_persee_aoi.rds"))


# tibble <- readRDS(here(persee_data_path, "documents_persee_aoi.rds"))


# with rdf from data.persee

# re_persee <- data.table::fread(here(persee_data_path, "PERSEE_reco_doc_2021-08-27.rdf"), sep = "\t",
#                                header = FALSE,
#                                fill = TRUE)

rdf_data_documents <- rdflib::rdf_parse(here(persee_data_path, "PERSEE_reco_doc_2021-08-27.rdf"))
query_result_documents <- rdf_query(rdf_data_documents, "SELECT ?s ?p ?o WHERE { ?s ?p ?o }")

# list of metadata available
# query_result %>% pull(p) %>% unique()


rdf_data_authors <- rdflib::rdf_parse(here(persee_data_path, "PERSEE_reco_persons_2021-09-22.rdf"))
query_result_authors <- rdf_query(rdf_data_authors, "SELECT ?s ?p ?o WHERE { ?s ?p ?o }")


#transform rdf authors into tibble
authors <- query_result_authors %>%
  as_tibble() %>%
  filter(str_detect(s, "Person")) %>%
  mutate(columns_name = basename(p)) %>%
  filter(str_detect(columns_name, "^(givenName|name|familyName|biography|birthDate|deathDate|depiction|page|owl#sameAs)$")) %>%
  filter(!is.na(o)) %>% 
  pivot_wider(names_from = columns_name, 
              values_from = o, 
              id_cols = "s", 
              values_fn = list(o = function(x) paste(x, collapse = "+")))  %>% # Concatenate unique values, replacing              values_fill = list(o = NA)) %>%
  rename(id = s) 

saveRDS(authors, here(persee_data_path, "authors.rds"))
xlsx::write.xlsx(authors, here(persee_data_path, "authors.xlsx"))


#transform rdf documents into tibble
# documents <- query_result_documents %>%
#   as_tibble() %>%
#   filter(str_detect(s, "Web")) %>%
#   mutate(columns_name = basename(p)) %>%
#   filter(str_detect(columns_name, "^(doi|identifier|language|isCitedBy|aut|title|dateOfPrintPublication|abstract|tableOfContents|22-rdf-syntax-ns#type)$")) %>%
#   filter(!(columns_name == "22-rdf-syntax-ns#type" & !str_detect(o, "persee-ontology"))) %>%
#   pivot_wider(names_from = columns_name, 
#               values_from = o, 
#               id_cols = "s",
#               values_fn = list(o = function(x) paste(x, collapse = "+")), 
#               values_fill = list(o = NA)) %>%
#   rename(url = s,
#          type = "22-rdf-syntax-ns#type") %>%
#   mutate(type = ifelse(str_detect(type, "http://data.persee.fr/ontology/persee-ontology"), str_extract(type, "[^/]+$"), NA),
#          id = str_remove_all(url, "http\\://data.persee.fr/doc/") %>% str_remove(., "\\#Web$"))
# 
# 
# # # 
# # #add author's tibble as col of document's tibble
# # document_with_authors <- re_persee %>%
# #   mutate(authors = map(aut, function(x) {
# #     if (length(x) == 0) {
# #       NA
# #     } else {
# #       return(tibble(id = unlist(x),
# #                     order = seq_along(x)) %>%
# #                left_join(authors))
# #     }
# #   }))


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








