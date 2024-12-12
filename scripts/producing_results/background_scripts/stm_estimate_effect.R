library(stm)
library(tidyverse)

structured_topic_model <- readRDS(here::here(intermediate_data_path, "structured_topic_model.rds"))

# covariate
corpus_in_stm <- readRDS(here::here(intermediate_data_path, "corpus_in_stm.rds"))

vars <- corpus_in_stm$meta %>%
  select(has_female, is_varia) %>%
  colnames()

formula_str <- paste("~", paste(vars, collapse = " + "), "+ s(year)")
formula_obj <- as.formula(formula_str)

uncertainty <- c("None", "Local", "Global")

for (i in uncertainty) {
  estimate_effect <- estimateEffect(formula_obj,
                                    structured_topic_model,
                                    metadata = corpus_in_stm$meta %>% as_tibble,
                                    documents = corpus_in_stm$documents,
                                    uncertainty = i,
                                    nsims = 25)
  
  saveRDS(estimate_effect, here::here(intermediate_data_path, paste0("estimate_effect_", i, ".rds")))
  
  message(paste0("Estimate effect for ", i, " uncertainty saved"))
}
