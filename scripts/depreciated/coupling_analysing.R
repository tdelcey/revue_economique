source(here::here("scripts", "0_paths_and_packages.R"))

# load data 

cairn_ref <- read_xlsx(here(cairn_data_path, "RECO_31-01-2024_références_sortantes.xlsx"))
corpus <- readRDS(here(clean_corpus_path, "re_metadata_1950_2021.rds"))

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

corpus %>%
  filter(type == "varia" | type == "numéro spécial") %>%
  filter(year %in% c(2001:2021)) %>%
  count(year, type) %>% 
  ggplot(aes(x = as.integer(year), y = n, color = type)) + 
  geom_line() 

# references by year 
cairn_ref_filtered %>%
  left_join(corpus %>% select(c(id, year)), by = c("ID_ARTICLE source" = "id")) %>%
  unique %>% 
  count(`DOI source`, year) %>% 
  group_by(year) %>%
  reframe(nn = mean(n)) %>%
  ggplot(aes(x = as.integer(year), y = nn)) + 
  geom_line() +
  theme_light() + 
  labs(x = "",
       y = "",
       title = "Average number of references in a document") 

cairn_citation %>%
  count(`Année source`) %>% 
  ggplot(aes(x = as.integer(`Année source`), y = n)) + 
  geom_line() 

# loop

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
    left_join(edges_of_the_year %>% count(source_id, name = "n_ref")) %>%
    unique() %>%
    left_join(n_citations_df, by = c("doi" = "doi")) %>% 
    left_join(corpus %>%
                select(id, authors, abstract_fr, year, type),
              by = c("source_id" = "id")) %>%
    filter(!str_detect(source_id, "PR")) %>%
    mutate(n_citations = ifelse(is.na(n_citations), 0, n_citations)) %>%
    unique() %>%
    filter(type == "numéro spécial")
    #filter(publication_year %in% window)

  edges_of_the_year <- edges_of_the_year %>%
    #delete na 
    filter(!is.na(source_id), !is.na(target_id)) %>%
    #keep edges in time window 
    filter(source_id %in% nodes_of_the_year$source_id) %>%
    #remove duplicates 
    unique()
  
  # build backbone network
  graphs <- build_dynamic_networks_bb(
    nodes = nodes_of_the_year,
    directed_edges = edges_of_the_year,
    source_id = "source_id",
    target_id = "target_id",
    backbone_method = "statistical",
    statistical_method = "sdsm",
    alpha = 0.05,
    filter_components = TRUE,
    nb_components = 1,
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


# similarity_type <- "partial"
# 
# graphs_with_dynamic_cluster <- networkflow::merge_dynamic_clusters(graphs_with_cluster, 
#                                                                   cluster_id = 'cluster_leiden',
#                                                                   node_id = "source_id",
#                                                                   similarity_type = similarity_type)
# 
# saveRDS(graphs_with_dynamic_cluster, here(intermediate_data_path, "graphs_with_dynamic_cluster.rds"))
# graphs_with_dynamic_cluster <- readRDS(here(intermediate_data_path, "graphs_with_dynamic_cluster.rds"))

# label_cluster <- graph_with_cluster %>%
#   activate(nodes) %>%
#   distinct(cluster_leiden) %>%
#   mutate(label_cluster = "")

#' `xlsx::write.xlsx(label_cluster, here (clean_data_path, "label_cluster.xlsx"),   row.names = FALSE)`

#' cluster_label <- xlsx::read.xlsx(here (clean_data_path, "label_cluster.xlsx"), sheetIndex = 1)

graph_with_handmade_cluster <- graphs_with_cluster %>%
  activate(nodes) %>%
  # left_join(cluster_label, by = "cluster_leiden") %>%
  mutate(cluster_label = cluster_leiden)
# mutate(cluster_label2 = paste0(cluster_leiden, "-", cluster_label))


#color 

graph_with_color <- networkflow::color_networks(graph_with_handmade_cluster,
                                                column_to_color = "cluster_leiden") 

# grey small communities and unlabel 

# graph_with_color <- graph_with_color %>%
#   activate(nodes) %>%
#   mutate(color = ifelse(cluster_leiden %in% c("05", "07", "08", "15", "17", "19"), "grey", color),
#          cluster_label = ifelse(cluster_leiden %in% c("05", "07", "08", "15", "17", "19"), NA, cluster_label),
#          cluster_label2 = ifelse(cluster_leiden %in% c("05", "07", "08", "15", "17", "19"), NA, cluster_label2)
#          )

#   
# graph_with_color <- graph_with_color %>%
#   activate(edges) %>%
#     mutate(color = ifelse(cluster_leiden %in% c("05", "07", "08", "15", "17", "19"), "grey", color))
# 

# graphs_with_layout <- list()

# layout

graph_with_layout <- vite::complete_forceatlas2(graph_with_color,
                                                kgrav = 1,
                                                first.iter = 10000,
                                                overlap.method = "repel",
                                                overlap.iter = 1000)

# for (i in 1:length(graphs_with_color)) {
#   time_window <- names(graphs_with_color)[[i]]
# 
#   message(paste0("Running Force Atlas for the ", time_window, " window."))
#   if (i == 1) {
#     graphs_with_layout[[time_window]] <-
#       vite::complete_forceatlas2(graphs_with_color[[i]],
#                                  kgrav = 1,
#                                  first.iter = 1000,
#                                  overlap.method = "repel",
#                                  overlap.iter = 1000
#                                  )
#   } else {
#     past_position <-
#       graphs_with_layout[[i - 1]] %>% activate(nodes) %>% as.data.table()
#     past_position <- past_position[, .(source_id, x, y)]
# 
#     tbl <- graphs_with_color[[i]] %>%
#       activate(nodes) %>%
#       left_join(past_position, by = "source_id")
# 
#     graphs_with_layout[[time_window]] <-
#       vite::complete_forceatlas2(tbl,
#                                  kgrav = 1,
#                                  first.iter = 1000,
#                                  overlap.method = "repel",
#                                  overlap.iter = 1000
#                                  )
#   }
# }



# list_ggraph_coupling <- list()

# for (i in 1:length(graphs_with_layout)) {
#   time_window <- names(graphs_with_layout)[[i]]
# 
#   cat(paste("Plotting graph for the time window:", time_window),
#       fill = TRUE)

labels_xy <- graph_with_layout %>% #graphs_with_layout[[i]] %>%
  activate(nodes) %>%
  select(x , y , color, cluster_leiden, cluster_label) %>%
  as_tibble %>%
  group_by(cluster_leiden) %>%
  reframe(label_x = mean(x),
          label_y = mean(y),
          color = color,
          cluster_label = cluster_label) %>%
  unique()


gg <- ggraph(graph_with_layout, 
             "manual", 
             x = x, 
             y = y) +
  geom_edge_arc0(aes(color = color, width = weight), alpha = 0.5, strength = 0.2, show.legend = FALSE) +
  scale_edge_width_continuous(range = c(0.1,0.8)) +
  scale_edge_colour_identity() +
  geom_point_interactive(aes(x = x,
                             y = y,
                             size = n_citations,
                             fill = color,
                             tooltip = paste0(title, "-", publication_year),
                             data_id = source_id
  ),
  pch = 21, alpha = 0.7, show.legend = FALSE) +
  scale_size_continuous(range = c(0.5,3)) +
  scale_fill_identity() +
  geom_label_interactive(
    data = labels_xy,
    aes(
      x = label_x,
      y = label_y,
      fill = color,
      label = cluster_label,
      tooltip = "Click to show documents in the community",
      data_id = cluster_leiden,
    ),
    alpha = 0.9,
    size = 2,
    fontface = "bold"
  ) +
  theme_void()


ggsave(
  paste0("coupling", 
         ".jpg"),
  device = "jpg",
  plot = gg,
  path = figures_path,
  width = 8,
  height = 4.5,
  dpi = 300)

list_ggraph_coupling <- girafe(ggobj = gg,
                               width_svg  = 8,
                               height_svg = 4.5)


# list_ggraph_coupling[[as.character(time_window)]] <- girafe(ggobj = gg,
#                                                    width_svg  = 8,
#                                                    height_svg = 4.5)
# }


# saveRDS(map(graphs_with_layout, ~ .x %>% activate(nodes) %>% as_tibble) %>% bind_rows, here(app_path, "corpus.rds"))
saveRDS(graph_with_layout, here(clean_corpus_path, "graph_with_layout"))

saveRDS(graph_with_layout %>% activate(nodes) %>% as_tibble, here(app_path, "corpus.rds"))
saveRDS(list_ggraph_coupling, here(app_path, "list_ggraph_coupling.rds"))





