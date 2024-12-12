source(here::here("scripts", "0_paths_and_packages.R"))

# # load data
list_ggraph <- readRDS(here(app_path, "list_ggraph.rds"))
tfidf_bigram <- readRDS(here(app_path, "tfidf_bigram.rds"))
nodes_filtered <- readRDS(here(app_path, "nodes_filtered.rds"))


# initialize 
list_plots <- list()
clusters <- str_sort(unique(nodes_filtered$dynamic_cluster_leiden),   numeric = TRUE)

# loop 
for (cluster in clusters) {
  
  cluster_data <- filter(nodes_filtered, dynamic_cluster_leiden == cluster)
  tfidf_data <- filter(tfidf_bigram, dynamic_cluster_leiden == cluster)
  
  
  cat(paste("Plotting standard indicators for the cluster", cluster), fill = TRUE)
  
  # Initialize a list to store plots for this cluster
  cluster_plots <- list()
  
  
  cluster_plots$plot_tfidf <- tfidf_data %>%
    group_by(dynamic_cluster_leiden) %>%
    slice_max(tf_idf, n = 15) %>%
    left_join(select(cluster_data,
                     c(
                       dynamic_cluster_leiden, color, cluster_label
                     ))  %>%  unique,
              by = "dynamic_cluster_leiden") %>%
    ggplot(aes(
      x = tidytext::reorder_within(term, tf_idf, cluster_label),
      y = tf_idf,
      fill = color
    )) +
    geom_col(show.legend = FALSE) +
    scale_fill_identity() +
    coord_flip() +
    tidytext::scale_x_reordered() +
    #facet_wrap(~ cluster_label, scales = "free") +
    labs(title = "Top tf-idf unigram & bigram",
         x = "",
         y = "tf-idf",
         y = NULL) +
    theme_classic(base_size = 9) +
    theme(axis.text.x = element_text(size = 20),
          text = element_text(size = 30))
  
  ggsave(paste0("tfidf_cluster_", cluster, ".png"), cluster_plots$plot_tfidf, path = here(figures_path, "community_analysis"), width = 10, height = 8)
  
  
  # cluster_plots$plot_citations <- cluster_data %>%
  #   slice_max(cited_by_count, n = 10)  %>%
  #   select(dynamic_cluster_leiden,
  #          short_label_node,
  #          cited_by_count,
  #          cluster_label,
  #          color,
  #          doi) %>%
  #   unique %>%
  #   ggplot(aes(
  #     x = tidytext::reorder_within(short_label_node, cited_by_count, cluster_label),
  #     y = cited_by_count,
  #     fill = color
  #   )) +
  #   geom_col(show.legend = FALSE) +
  #   scale_fill_identity() +
  #   coord_flip() +
  #   tidytext::scale_x_reordered() +
  #   #facet_wrap(~ cluster_label, scales = "free") +
  #   labs(title = "Most cited papers",
  #        x = "",
  #        y = "Number of citations",
  #        y = NULL) +
  #   theme_classic(base_size = 9) +
  #   theme(axis.text.x = element_text(size = 20), text = element_text(size = 20))
  
  # ggsave(paste0("plot_citations_", cluster, ".png"),  cluster_plots$plot_citations, path = here(figures_path, "community_analysis"), width = 10, height = 8)
  
  
  # cluster_plots$plot_journals <- cluster_data %>%
  #   select(so, dynamic_cluster_leiden, color) %>%
  #   add_count(so, dynamic_cluster_leiden) %>%
  #   unique() %>%
  #   slice_max(n, n = 10) %>%
  #   ggplot(aes(
  #     x = tidytext::reorder_within(so, n, dynamic_cluster_leiden),
  #     y = n,
  #     fill = color
  #   )) +
  #   geom_col(show.legend = FALSE) +
  #   scale_fill_identity() +
  #   coord_flip() +
  #   tidytext::scale_x_reordered() +
  #   #facet_wrap(~ cluster_label, scales = "free") +
  #   labs(title = "Top journal",
  #        x = "",
  #        y = "Number of documents",
  #        y = NULL) +
  #   theme_classic(base_size = 9) +
  #   theme(text = element_text(size = 20))
  # 
  # ggsave(paste0("plot_journals_", cluster, ".png"),  cluster_plots$plot_journals, path = here(figures_path, "community_analysis"), width = 10, height = 8)
  # 
  
  cluster_plots$plot_years <- nodes_filtered %>%
    ungroup() %>%
    add_count(publication_year) %>%
    add_count(dynamic_cluster_leiden, publication_year, name = "nn") %>%
    select(dynamic_cluster_leiden, publication_year, cluster_label, color, n, nn) %>%
    mutate(n_year = nn / n * 100) %>%
    unique %>%
    filter(dynamic_cluster_leiden == cluster) %>%
    ggplot(aes(
      x = as.integer(publication_year),
      y = n_year,
      fill = color
    )) +
    geom_col(show.legend = FALSE) +
    scale_fill_identity() +
    labs(title = "Distribution of documents over the period (% of total documents)",
         x = "",
         y = "%",
         y = NULL) +
    theme_classic(base_size = 9) +
    theme(text = element_text(size = 20))
  
  ggsave(paste0("plot_years_", cluster, ".png"), cluster_plots$plot_years, path = here(figures_path, "community_analysis"), width = 10, height = 8)
  
  
  list_plots[[cluster]] <- cluster_plots 
}

saveRDS(list_plots, here(app_path, "list_plots.rds"))

