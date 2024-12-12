#' TOPIC ANALYSIS
source(here::here("scripts", "0_paths_and_packages.R"))
source(here("scripts", "textual_analysis", "functions_for_tm.R"))

prepped_docs <- readRDS(here(intermediate_data_path, "prepped_docs.rds"))


structured_topic_model <- readRDS(here(intermediate_data_path, "structured_topic_model.rds")) 

# cosine similarity 

beta_matrix <- tidy(structured_topic_model, matrix = "beta")


topic_word_matrix  <- beta_matrix %>%
  spread(term, beta, fill = 0) %>%
  column_to_rownames(var = "topic") %>%
  as.matrix() 


# Function to calculate cosine similarity
calculate_similarity <- function(matrix) {
  
  # Normalize rows to unit vectors
  normalize_rows <- function(x) {
    x / sqrt(rowSums(x^2))
  }
  
  # Normalize the matrix
  normalized_matrix <- normalize_rows(matrix)
  
  # Compute cosine similarity matrix
  cosine_similarity <- normalized_matrix %*% t(normalized_matrix)
  
  return(cosine_similarity)
}


cos <- calculate_similarity(topic_word_matrix)

melted_cos <- reshape2::melt(cos)


melted_cos <- melted_cos %>%
  mutate(
    Var1 = as.factor(Var1),
    Var2 = as.factor(Var2),
    similarity_category = factor(case_when(
      value < 0.25 ~ "< 0.25",
      value >= 0.25 & value < 0.5 ~ "0.25 - 0.5",
      value >= 0.5 & value < 0.75 ~ "0.5 - 0.75",
      value >= 0.75 ~ "> 0.75"
    ), levels = c("< 0.25", "0.25 - 0.5", "0.5 - 0.75", "> 0.75"))
  )

colors <- c("< 0.25" = "white", "0.25 - 0.5" = "lightblue", "0.5 - 0.75" = "blue", "> 0.75" = "darkblue")

# Create the heatmap with ggplot2
gg <- ggplot(melted_cos, 
             aes(x = Var1, 
                 y = Var2, 
                 fill = as.factor(similarity_category))) +
  geom_tile(color = "grey") +
  scale_fill_manual(values = colors) +
  labs(title = "Cosine Similarity Matrix",
       x = "",
       y = "",
       fill = "Similarity") +
  theme_light() 
  

ggsave(
  "cos_heatmap.png",
  device = ragg::agg_png,
  plot = gg,
  path = here(figures_path),
  width = 40, 
  height = 40,
  units = "cm", 
  res = 300
)




# classification ascendante hierarchique 


# transformation of cos in distance  

cosine_distance <- cos - 1

tolerance <- 1e-10

cosine_distance <- ifelse(abs(cosine_distance) < tolerance, 0, cosine_distance)

hc <- hclust(as.dist(cosine_distance), method = "ward.D2")




# Choisir le nombre de méta-clusters
num_clusters <- 23 # Exemple : 5 méta-clusters

# Couper l'arbre hiérarchique
clusters <- cutree(hc, k = num_clusters)

# Ajouter les clusters aux données d'origine
beta_matrix_with_clusters <- data.frame(t(beta_matrix), cluster = clusters)

# Créer un dendrogramme
dend <- as.dendrogram(hc)

# Colorier les branches selon les clusters
dend <- color_branches(dend, k = num_clusters)

# Afficher le dendrogramme
plot(dend, main = "Dendrogram of Topic Meta-Clusters")

# 
# gg <-  ggdendrogram(dend,
#              labels = FALSE) +
#   theme_minimal() +
#   labs(title = "Dendrogram of Topic Meta-Clusters",
#        x = "",
#        y = "")


# 
# ggsave(
#   "cos_heatmap.png",
#   device = ragg::agg_png,
#   plot = gg,
#   path = here(figures_path),
#   width = 40,
#   height = 40,
#   units = "cm",
#   res = 300
# )
# 


