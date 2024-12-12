source(here::here("scripts", "0_paths_and_packages.R"))

# load data 

cairn_ref <- read_xlsx(here(cairn_data_path, "RECO_31-01-2024_références_sortantes.xlsx"))
cairn_persee <- readRDS(here(clean_corpus_path, "cairn_persee.rds"))

cairn_citation <- read_xlsx(here(cairn_data_path, "RECO_31-01-2024_références_entrantes.xlsx")) 

n_citations_df <- cairn_citation %>%
  select("DOI cible") %>%
  rename(doi = "DOI cible") %>%
  mutate(doi = str_remove(doi, "^https\\://doi\\.org/")) %>%
  count(doi, name = "n_citations") 


# keep only ref with a doi 
cairn_ref_filtered <- cairn_ref %>%
  filter(!is.na(DOI))

# a look at nodes and edges distribution

cairn_persee %>%
  filter(date %in% c(2000:2023)) %>%
  count(date) %>% 
  ggplot(aes(x = as.integer(date), y = n)) + 
  geom_line() 

# references by year 
cairn_ref_filtered %>%
  left_join(cairn_persee %>% select(c(id, date)), by = c("ID_ARTICLE source" = "id")) %>%
  count("DOI source", date) %>%
  group_by(date) %>%
  reframe(nn = mean(n)) %>%
  ggplot(aes(x = as.integer(date), y = nn)) + 
  geom_line() +
  theme_light() + 
  labs(x = "",
       y = "",
       title = "Average number of references in a document") 


cairn_citation %>%
  count(`Année source`) %>% 
  ggplot(aes(x = as.integer(`Année source`), y = n)) + 
  geom_line() 

#loop 
# graphs <- list()
# windows <- list(c(2001:2010), c(2006:2015), c(2011:2020))
# 
# for (window in  windows) {

  edges_of_the_year <- cairn_ref_filtered %>%
    select(`ID_ARTICLE source`, DOI) %>%
    mutate(DOI = paste0("DOI_", DOI)) %>%
    rename(source_id = `ID_ARTICLE source`,
           target_id = DOI) 
  
  
  nodes_of_the_year <- cairn_ref_filtered %>%
    select("ID_ARTICLE source", "DOI source", "Année source", "Titre article source") %>%
    rename(source_id = "ID_ARTICLE source",
           publication_year = "Année source",
           title = "Titre article source",
           doi = "DOI source") %>%
    # mutate(text = title) %>%
    left_join(edges_of_the_year %>% count(source_id, name = "n_ref")) %>%
    unique() %>%
    left_join(n_citations_df, by = c("doi" = "doi")) %>%
    left_join(cairn_persee %>%
                select(id, authors, abstract_fr, date) %>%
                mutate(first_author = map(authors, ~ .x[1]) %>% unlist),
              by = c("source_id" = "id")) %>%
    filter(!str_detect(source_id, "PR")) %>%
    mutate(n_citations = ifelse(is.na(n_citations), 0, n_citations)) %>%
    unique()
  # %>%
  #   filter(publication_year %in% window)

  edges_of_the_year <- edges_of_the_year %>%
    #delete na 
    filter(!is.na(source_id), !is.na(target_id)) %>%
    #keep edges in time window 
    filter(source_id %in% nodes_of_the_year$source_id) %>%
    #remove duplicates 
    unique()
  
  # # is bipartite 
  # net2 <- igraph::graph_from_edgelist(as.matrix(edges_of_the_year)) 
  # igraph::is_bipartite(net2)
  # 
  # 
  # agents <- unique(edges_of_the_year[,1]) %>% pull
  # artifacts <- unique(edges_of_the_year[,2]) %>% pull
  # common_elements <- intersect(agents, artifacts)
  # 
  
  # build backbone network
  graphs <- build_dynamic_networks_bb(
    nodes = nodes_of_the_year,
    directed_edges = edges_of_the_year,
    source_id = "source_id",
    target_id = "target_id",
    backbone_method = "statistical",
    # backbone_method = "structured",
    # cooccurrence_method = "coupling_angle",
    # edges_threshold = 1,
    statistical_method = "sdsm",
    alpha = 0.05,
    time_variable = "date",
    time_window = 10,
    overlapping_window = TRUE,
    filter_components = TRUE,
    nb_components = 5,
    keep_singleton = TRUE)

# 
#   
#   graphs[[paste0(min(window), "-", max(window))]] <- graph
# 
# }

  
saveRDS(graphs, here(intermediate_data_path, "graphs.rds"))
graphs <- readRDS(here(intermediate_data_path, "graphs.rds"))
  
  

graphs_with_cluster <- add_clusters(graphs, 
                                   clustering_method = "leiden",
                                   objective_function = "modularity", 
                                   resolution = 1,
                                   seed = 123)


similarity_type <- "partial"

graphs_with_dynamic_cluster <- networkflow::merge_dynamic_clusters(graphs_with_cluster, 
                                                                  cluster_id = 'cluster_leiden',
                                                                  node_id = "source_id",
                                                                  similarity_type = similarity_type)

saveRDS(graphs_with_dynamic_cluster, here(intermediate_data_path, "graphs_with_dynamic_cluster.rds"))
graphs_with_dynamic_cluster <- readRDS(here(intermediate_data_path, "graphs_with_dynamic_cluster.rds"))



