library(tidyverse)
library(stm) 

#' Running Topic model
corpus_in_stm <- readRDS(here::here(intermediate_data_path, "corpus_in_stm.rds")) 


#run a structured topic model with data as covariate
vars <- corpus_in_stm$meta %>%
  select(has_female, is_varia) %>%
  colnames()

formula_str <- paste("~", paste(vars, collapse = " + "), "+ s(year)")
formula_obj <- as.formula(formula_str)

structured_topic_model <-
  stm(
    documents = corpus_in_stm$documents,
    vocab = corpus_in_stm$vocab,
    prevalence = formula_obj,
    data = corpus_in_stm$meta,
    K = nb_topics,
    init.type = "Spectral",
    verbose = TRUE,
    seed = seed
  )

saveRDS(structured_topic_model, here::here(intermediate_data_path, "structured_topic_model.rds"))
