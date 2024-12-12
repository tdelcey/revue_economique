source(here::here("scripts", "0_paths_and_packages.R"))

# load data 

cairn_persee <- readRDS(here(clean_corpus_path, "cairn_persee.rds"))

# co-authors 
articles_normalises  <- cairn_persee %>% 
  filter(type == "article" | is.na(type)) %>%
  mutate(auteurs = map(authors, ~ tolower(.x))) %>%
  unnest(auteurs) %>%
  select(id, auteurs, title, date, authors) %>%
  rename(article_id = id,
         coauteurs = authors) %>%
  mutate(auteur_id = as.integer(factor(auteurs))) %>%
  filter(!is.na(article_id) | !is.na(auteur_id))


graphs <- list()
windows <- list(c(1970:1990), c(1980:2000), c(1990:2010), c(2000:2020))
for (window in  windows) {

#select window
nodes <- articles_normalises %>%
  select(auteur_id, auteurs, date) %>%
  filter(date %in% window) %>%
  filter(!is.na(auteur_id)) %>%
  add_count(auteur_id) %>% as.data.table()

edges <- articles_normalises %>%
  select(auteur_id, article_id) %>%
  filter(!is.na(auteur_id),
         !is.na(article_id)) %>%
  filter(auteur_id %in% nodes$auteur_id) %>% as.data.table()


nodes_of_the_year <- nodes %>% rename(source_id = auteur_id)
edges_of_the_year <- edges %>% rename(source_id = auteur_id,
                                      target_id = article_id)

# graphs <- dynamics_backbone_networks(
#   corpus = nodes,
#   references = edges,
#   source = "auteur_id",
#   target = "article_id",
#   backbone_method = "sdsm",
#   # alpha = 0.05,
#   time_variable = "date",
#   time_window = 10,
#   keep_singleton = FALSE,
#   significance_level = .05,
# )


# build backbone network
graph <- build_dynamic_networks_bb(
  nodes = nodes_of_the_year,
  directed_edges = edges_of_the_year,
  source_id = "source_id",
  target_id = "target_id",
  backbone_method = "statistical",
  statistical_method = "sdsm",
  alpha = 0.05,
  filter_components = TRUE,
  nb_components = 5,
  keep_singleton = TRUE)

  graphs[[paste0(min(window), "-", max(window))]] <- graph

}

graphs_with_cluster <- list()
for (window in  windows) {

graph_with_cluster <- add_clusters(graphs[[paste0(min(window), "-", max(window))]],
                                     clustering_method = "leiden",
                                     objective_function = "modularity",
                                     resolution = 1,
                                     seed = 123)
  
  graphs_with_cluster[[paste0(min(window), "-", max(window))]] <- graph_with_cluster
  
}

  

# 
# similarity_type <- "partial"
# 
# graphs_with_dynamic_cluster <- networkflow::merge_dynamic_clusters(graphs_with_cluster, 
#                                                                    cluster_id = 'cluster_leiden',
#                                                                    node_id = "auteur_id",
#                                                                    similarity_type = similarity_type)
# 

#color 
# 
# nb_community <- 
#   lapply(graphs_with_dynamic_cluster, function(graph)
#     graph %>%
#       activate(nodes) %>%
#       select(dynamic_cluster_leiden) %>% as_tibble()) %>%
#   bind_rows(.) %>%
#   unique() %>%
#   nrow
# 
# cat(paste("The number of remaining community to color is", nb_community))
# 
# color <-
#   scico::scico(n = nb_community, palette = "roma") %>% 
#   sample()


graphs_with_color <- networkflow::color_networks(graphs_with_cluster,
                                                column_to_color = "cluster_leiden")


graphs_with_layout <- list()
list_ggraph_coauteurs <- list()

# layout 

for (i in 1:length(graphs_with_color)) {
  time_window <- names(graphs_with_color)[[i]]
  
  message(paste0("Running Force Atlas for the ", time_window, " window."))
  if (i == 1) {
    graphs_with_layout[[time_window]] <-
      vite::complete_forceatlas2(graphs_with_color[[i]], 
                                 kgrav = 5,
                                 first.iter = 1000, 
                                 overlap.method = "repel", 
                                 overlap.iter = 20000)
  } else {
    past_position <-
      graphs_with_layout[[i - 1]] %>% activate(nodes) %>% as.data.table()
    past_position <- past_position[, .(source_id, x, y)]
    
    tbl <- graphs_with_color[[i]] %>%
      activate(nodes) %>%
      left_join(past_position, by = "source_id")
    
    graphs_with_layout[[time_window]] <-
      vite::complete_forceatlas2(tbl, 
                                 kgrav = 5,
                                 first.iter = 1000, 
                                 overlap.method = "repel", 
                                 overlap.iter = 1000000)
  }
}




for (i in 1:length(graphs_with_layout)) {
  time_window <- names(graphs_with_layout)[[i]]
  
  cat(paste("Plotting graph for the time window:", time_window),
      fill = TRUE)

# labels_xy <- graphs_with_layout[[i]] %>%
#   activate(nodes) %>%
#   select(x , y , color, dynamic_cluster_leiden ) %>%
#   as_tibble %>%
#   group_by(dynamic_cluster_leiden) %>%
#   reframe(label_x = mean(x),
#           label_y = mean(y),
#           color = color,
#           cluster_label = dynamic_cluster_leiden) %>%
#   unique()


gg <- ggraph(graphs_with_layout[[i]], "manual", x = x, y = y) +
  geom_edge_arc0(aes(color = color, width = weight), alpha = 0.5, strength = 0.2, show.legend = FALSE) +
  scale_edge_width_continuous(range = c(0.1,0.8)) +
  scale_edge_colour_identity() +
  geom_point_interactive(aes(x = x,
                             y = y,
                             size = n,
                             fill = color,
                             tooltip = auteurs,
                             data_id = source_id
                             ),
                         pch = 21, alpha = 0.7, show.legend = FALSE) +
  scale_size_continuous(range = c(1,4)) +
  scale_fill_identity() +
  # ggrepel::geom_label_repel(
  #   data = labels_xy,
  #   aes(
  #     x = label_x,
  #     y = label_y,
  #     fill = color,
  #     label = cluster_label
  #     ),
  #   alpha = 0.9,
  #   size = 2,
  #   fontface = "bold"
  # ) +
  theme_void()


ggsave(
  paste0("co_auteurs", time_window, ".jpg"),
  device = "jpg",
  plot = gg,
  path = here(figures_path, "spacialization"),
  width = 8,
  height = 4.5,
  dpi = 300
)

list_ggraph_coauteurs[[as.character(time_window)]] <- girafe(ggobj = gg,
                                                   width_svg  = 8,
                                                   height_svg = 4.5)
}



saveRDS(list_ggraph_coauteurs, here(intermediate_data_path, "list_ggraph_coauteurs.rds"))
saveRDS(list_ggraph_coauteurs, here(app_path, "list_ggraph_coauteurs.rds"))
saveRDS(articles_normalises, here(app_path, "list_coauteurs.rds"))



