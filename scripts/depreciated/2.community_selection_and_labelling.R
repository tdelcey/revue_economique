source(here::here("scripts", "0_paths_and_packages.R"))

# load data
graphs_with_dynamic_cluster <- readRDS(here(intermediate_data_path, "graphs_with_dynamic_cluster.rds"))


tfidf_bigram <- map(graphs_with_dynamic_cluster, function(graph)
  graph %>%
    activate(nodes) %>%
    as_tibble()) %>%
  bind_rows(.)

# filter network by selecting the bigger community 
# color graphs

cat(paste("The number of total community",   lapply(graphs_with_dynamic_cluster, function(graph)
  graph %>%
    activate(nodes) %>%
    select(dynamic_cluster_leiden) %>% as_tibble()) %>%
    bind_rows(.) %>%
    unique() %>%
    nrow))

graphs_filtered <- map(graphs_with_dynamic_cluster, function(graph)
  graph %>%
    activate(nodes) %>%
    # calculate the max value of size cluster
    group_by(dynamic_cluster_leiden) %>%
    mutate(share_cluster_max = round(max(size_cluster_leiden)*100, digits = 2)) %>%
    ungroup() %>%
    # # delete cluster if max(size) is less than 5% of the network 
    filter(share_cluster_max > 3))

community_to_delete <- map(graphs_filtered, function(graph)
  graph %>%
    activate(nodes) %>%
    as_tibble()) %>%
  bind_rows(.) %>%
  group_by(dynamic_cluster_leiden) %>%
  reframe(length_cluster = n_distinct(time_window)) %>%
  # delete cluster if appears only in one time window
  filter(length_cluster == 1)

graphs_filtered <- lapply(graphs_filtered, function(graph)
  graph %>%
    activate(nodes) %>%
    anti_join(community_to_delete, by = "dynamic_cluster_leiden"))


# add color to the network 

# color graphs
nb_community <- 
  lapply(graphs_filtered, function(graph)
    graph %>%
      activate(nodes) %>%
      select(dynamic_cluster_leiden) %>% as_tibble()) %>%
  bind_rows(.) %>%
  unique() %>%
  nrow

cat(paste("The number of remaining community to color is", nb_community))

color <-
  scico::scico(n = nb_community, palette = "roma") %>% # creating a color palette
  sample()

graphs_with_color <- networkflow::color_networks(graphs_filtered,
                                                column_to_color = "dynamic_cluster_leiden",
                                                color = color)


#create a label for each node 
graphs_with_node_label <- map(graphs_with_color, function(graph)
  graph %>%
    activate(nodes) %>%
    mutate(short_label_node = paste0(first_author, "-", date),
           long_label_node = paste0(first_author, "-", date, "-", str_to_title(title))) 
)



#create a label for each community based on tf-idf 

# compiled tf idf 
term_list <- readRDS(here(intermediate_data_path, "term_list.rds"))

tfidf_bigram <- map(graphs_with_node_label, function(graph)
  graph %>%
    activate(nodes) %>%
    as_tibble()) %>%
  bind_rows(.) %>%
  select(-cluster_leiden,-time_window, -date, -size_cluster_leiden, -share_cluster_max, -long_label_node, -short_label_node) %>%
  unique() %>%
  left_join(term_list, by = c("source_id" = "id")) %>%
  ungroup() %>%
  add_count(term, name = "n_corpus") %>%
  add_count(term, dynamic_cluster_leiden, name = "n_cluster") %>%
  #if the word appear less than n times, delete it
  filter(n_corpus >= 10) %>%
  select(dynamic_cluster_leiden, term, n_cluster) %>%
  unique() %>%
  bind_tf_idf(term, dynamic_cluster_leiden, n_cluster)

saveRDS(tfidf_bigram, here(intermediate_data_path, "tfidf_bigram.rds"))
saveRDS(tfidf_bigram, here(app_path, "tfidf_bigram.rds"))


# create a label for the community with the top 5 tf idf score 
cluster_label <- tfidf_bigram %>%
  group_by(dynamic_cluster_leiden) %>%
  slice_max(tf_idf, n = 5) %>%
  group_by(dynamic_cluster_leiden) %>%
  reframe(dynamic_cluster_leiden = dynamic_cluster_leiden,
          cluster_label = paste0(term, collapse = "-")) %>%
  unique()

# add to the graph list 
graphs_with_cluster_label <- lapply(graphs_with_node_label, function(graph)
  graph %>%
    activate(nodes) %>%
    left_join(cluster_label)) 


saveRDS(graphs_with_cluster_label, here(intermediate_data_path, "graphs_with_cluster_label.rds"))


# Prepare a tibble to apply some metrics to cluster  
nodes_binded <-
  # create a single tibble with all nodes (it creates duplicates)
  lapply(graphs_with_cluster_label, function(graph)
    graph %>%
      activate(nodes) %>%
      as_tibble()) %>%
  bind_rows(.) %>%
  #min and max year each cluster exists
  group_by(dynamic_cluster_leiden) %>%
  mutate(length_cluster = n_distinct(time_window), 
         year1 = str_extract(time_window, "^[:digit:]{4}"),
         year2 = str_extract(time_window, "[:digit:]{4}$"),
         cluster_time_window = paste(min(year1), "-", max(year2)),
         # max proportion in the network of each cluster 
         share_cluster_max = round(max(size_cluster_leiden)*100, digits = 2)
  ) %>%
  # estimate for each nodes the "presence" in the cluster, that is the number of times the nodes is in the cluster
  add_count(dynamic_cluster_leiden, source_id, name = "presence_in_cluster") %>%
  mutate("presence_rate_in_cluster" = round(presence_in_cluster/length_cluster*100, digits = 2)) %>%
  # cleaning 
  select(-cluster_leiden, -time_window, -size_cluster_leiden, -year1, -year2) %>%
  unique() %>%
  #remove duplicates 
  mutate(cluster_label = paste("Cluster: ", dynamic_cluster_leiden, "\n", 
                               "Max cluster size: ", share_cluster_max, "% \n", 
                               "Existing between", cluster_time_window)) 

# filtering 
nodes_filtered <- nodes_binded %>%
  # delete cluster if max(size) is less than 5% of the network 
  # filter(share_cluster_max > 3) %>%
  # # delete cluster if appears only in one time window
  # filter(length_cluster > 1) %>% 
  ungroup %>%
  select(source_id, title, first_author, publication_year, presence_rate_in_cluster, dynamic_cluster_leiden, color, cluster_label, abstract_fr) %>%
  arrange(-presence_rate_in_cluster)

saveRDS(nodes_filtered, here(app_path, "nodes_filtered.rds"))


