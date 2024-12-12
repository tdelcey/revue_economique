#' ##  K evaluation ## TO FINISH
#' to start the session open: 
library(stm)
library(future)
library(furrr)
library(tidyverse)

corpora_in_stm <- readRDS(here::here(intermediate_data_path, "corpora_in_stm.rds"))

#prepare furrr parallélisation

plan(multisession, workers = nb_cores)

#run multiple correlated topic models

many_stm <- tibble::tibble(
  K = seq(10, 200, by = 20),
  preprocessing = list(names(corpora_in_stm))) %>%
  tidyr::unnest(cols = c(K, preprocessing)) %>%
  dplyr::mutate(st_models = future_map2(
    K,
    preprocessing,
    ~ {
      prepped_docs <- corpora_in_stm[[.y]]
      stm::stm(
        documents = prepped_docs$documents,
        vocab = prepped_docs$vocab,
        K = .x,
        init.type = "Spectral",
        max.em.its = 800,
        verbose = FALSE,
        seed = seed
      )
    },
    .progress = TRUE,
    .options = furrr_options(seed = seed)
  ))

saveRDS(many_stm, here::here(intermediate_data_path, "many_stm.rds"), compress = TRUE)

