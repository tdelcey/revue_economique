source(here::here("scripts", "0_paths_and_packages.R"))

#load data
graphs_with_cluster_label <- readRDS(here(intermediate_data_path, "graphs_with_cluster_label.rds"))

# # initialize
time_window <- names(graphs_with_cluster_label)
graphs_with_layout <- list()

#loop
for (i in 1:length(graphs_with_cluster_label)){
  message(paste0("Running Force Atlas for the ", time_window[[i]], " window."))
  if(i == 1){
    graphs_with_layout[[i]] <- vite::complete_forceatlas2(graphs_with_cluster_label[[i]], 
                                                          first.iter = 10000,
                                                          kgrav = 5,
                                                          overlap.method = "repel", overlap.iter = 1000)
  } else {
    past_position <- graphs_with_layout[[i-1]] %>% activate(nodes) %>% as.data.table()
    past_position <- past_position[,.(source_id,x,y)]

    tbl <- graphs_with_cluster_label[[i]] %>%
      activate(nodes) %>%
      left_join(past_position, by = "source_id")

    graphs_with_layout[[i]] <- vite::complete_forceatlas2(tbl, 
                                                          first.iter = 10000,
                                                          kgrav = 5,
                                                          overlap.method = "repel", overlap.iter = 1000)
  }
}

saveRDS(graphs_with_layout, here(app_path, "graphs_with_layout.rds"))



# # load data
graphs_with_layout <- readRDS(here(app_path, "graphs_with_layout.rds"))



# initialize 
list_ggraph <- list()

for (i in 1:length(graphs_with_layout)){
  
  time_window <- graphs_with_layout[[i]] %>%
    activate(nodes) %>%
    as_tibble %>%
    select(time_window) %>%
    unique %>% pull()
  
  cat(paste("Plotting graph for the time window:", time_window), fill = TRUE)
  
  labels_xy <- graphs_with_layout[[i]] %>%
    activate(nodes) %>%
    select(cluster_label, x , y , color, dynamic_cluster_leiden) %>%
    as_tibble %>%
    group_by(cluster_label) %>%
    reframe(label_x = mean(x),
            label_y = mean(y),
            color = color,
            dynamic_cluster_leiden = dynamic_cluster_leiden,
            cluster_label = cluster_label) %>%
    unique()
  
  
  gg <- ggraph(graphs_with_layout[[i]], "manual", x = x, y = y) +
    geom_edge_arc0(
      aes(color = color, width = weight),
      alpha = 0.5,
      strength = 0.2,
      show.legend = FALSE
    ) +
    scale_edge_width_continuous(range = c(0.1, 1)) +
    scale_edge_colour_identity() +
    geom_point_interactive(
      aes(
        x = x,
        y = y,
        size = n_citations,
        fill = color,
        tooltip = long_label_node,
        data_id = source_id
      ),
      pch = 21,
      alpha = 0.7,
      show.legend = FALSE
    ) +
    scale_size_continuous(range = c(2, 6)) +
    scale_fill_identity() +
    # ggnewscale::new_scale("cited_by_count") +
    geom_label_interactive(
      data = labels_xy,
      aes(
        x = label_x, 
        y = label_y, 
        label = dynamic_cluster_leiden, 
        tooltip = cluster_label,
        fill = color, 
        data_id = dynamic_cluster_leiden
      ),
      alpha = 0.9,
      size = 4,
      fontface = "bold"
    ) +
    theme_void()
  
  
  ggsave(
    paste0("Coupling_", time_window, ".jpg"),
    device = "jpg",
    plot = gg,
    path = here(figures_path, "spacialization"),
    width = 16,
    height = 9,
    dpi = 300
  )
  
  
  list_ggraph[[as.character(time_window)]] <- girafe(ggobj = gg,
                                                     width_svg = 16,
                                                     height_svg = 9)
  
}

saveRDS(list_ggraph, here(intermediate_data_path, "list_ggraph.rds"))
saveRDS(list_ggraph, here(app_path, "list_ggraph.rds"))






