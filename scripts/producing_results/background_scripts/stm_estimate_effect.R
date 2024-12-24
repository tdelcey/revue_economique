library(stm)
library(tidyverse)

structured_topic_model <- readRDS(here::here(intermediate_data_path, "structured_topic_model.rds"))

# data 
corpus_in_stm <- readRDS(here::here(intermediate_data_path, "corpus_in_stm.rds"))

# create covariates and check level 

metadata <- corpus_in_stm$meta %>% as_tibble %>% 
  mutate(year = as.numeric(year),
         has_female = as.factor(has_female),
         is_varia = as.factor(is_varia),
         has_female = relevel(has_female, ref = "0"),
         is_varia = relevel(is_varia, ref = "0")
  )


# check level factor variable
levels(metadata$has_female)
levels(metadata$is_varia)

# create regression formula 

vars <- corpus_in_stm$meta %>%
  select(has_female, is_varia) %>%
  colnames()

formula_str <- paste("~", paste(vars, collapse = " + "), 
                     "+ s(year)")

# interaction date & gender
# formula_str <- paste("~", paste(vars, collapse = " + "), 
#                      "+ s(year)",
#                      "+ s(year):has_female")

formula_obj <- as.formula(formula_str)

uncertainty <- c("None", "Local", "Global")

for (i in uncertainty) {
  estimate_effect <- estimateEffect(formula_obj,
                                    structured_topic_model,
                                    metadata = metadata,
                                    documents = corpus_in_stm$documents,
                                    uncertainty = i,
                                    nsims = 25)
  
  saveRDS(estimate_effect, here::here(intermediate_data_path, paste0("estimate_effect_", i, ".rds")))
  
  message(paste0("Estimate effect for ", i, " uncertainty saved"))
}


# estimate with interaction 


# interaction date & gender
formula_str <- paste("~", paste(vars, collapse = " + "),
                     "+ s(year)",
                     "+ s(year):has_female")

formula_obj <- as.formula(formula_str)

estimate_effect <- estimateEffect(formula_obj,
                                  structured_topic_model,
                                  metadata = metadata,
                                  documents = corpus_in_stm$documents,
                                  uncertainty = "Local",
                                  nsims = 25)

saveRDS(estimate_effect, here::here(intermediate_data_path, "estimate_effect_Local_interaction.rds"))

