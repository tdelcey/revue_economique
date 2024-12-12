source(here::here("scripts","0_paths_and_packages.R"))


######################
###### CAIRNS ########
######################

ids <- read_xlsx(here(cairn_data_path,"RECO_31-01-2024_références_sortantes.xlsx")) %>%
  pull(`ID_ARTICLE source`) %>% unique

ids2 <- fs::dir_ls(here(cairn_data_path, "RECO"), recurse = TRUE, glob = "*.xml") %>% 
  basename(.) %>% str_remove_all(".xml") %>% 
  unique()

ids <- union(ids, ids2)

# files_names <- list.files(path = here(data_path, "gallicagram", "RECO_Cairn"), pattern = "\\.txt$", full.names = FALSE)
# ids <- str_remove_all(files_names, "\\.txt") %>%
#   str_remove_all(., "_[:digit:]{4}$")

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
pb = txtProgressBar(min = 0, max = length(ids), initial = 0)

for (i in 1:length(ids)) {
  setTxtProgressBar(pb, i)
  tryCatch({
    url <-
      paste0(
        "https://oai.cairn.info/oai.php?verb=GetRecord&metadataPrefix=oai_dc&identifier=",
        ids[[i]]
      )

    page <- read_html(url)
    
    metadata <- html_node(page, "metadata")
    
    
    row <- tibble(
      id =  ids[[i]],
      url = extract_nodes_text(metadata, "identifier"),
      title = extract_nodes_text(metadata, "title"),
      abstract_fr = extract_nodes_text(metadata, "description[xml\\:lang=fr]"),
      abstract_en = extract_nodes_text(metadata, "description[xml\\:lang=en]"),
      authors = extract_nodes_text(metadata, "creator") %>% list(),
      date = extract_nodes_text(metadata, "date"),
      language = extract_nodes_text(metadata, "language"),
      source = extract_nodes_text(metadata, "source")
    )
    
    tibble <- bind_rows(tibble, row)
    
  },
  error = function(e) {
    message(paste("Erreur pour l'ID :",  ids[[i]], "- Message d'erreur :", e$message))
  })
close(pb)
}

# add doi for cairn papers from cairn_ref and number of references
cairn_ref <- read_xlsx(here(cairn_data_path,"RECO_31-01-2024_références_sortantes.xlsx"))

cairn_ref <- cairn_ref %>% 
  add_count(`ID_ARTICLE source`, name = "references_count") %>%
  select("ID_ARTICLE source", "DOI source", references_count) %>% 
  rename(id = "ID_ARTICLE source",
         doi = "DOI source") %>%
  unique()

documents_cairn <- tibble %>%
  left_join(cairn_ref)

saveRDS(documents_cairn, here(cairn_data_path, "documents_cairn.rds"))
