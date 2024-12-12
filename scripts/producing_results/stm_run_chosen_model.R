#' TOPIC ANALYSIS

source(here::here("scripts", "paths_and_packages.R"))
source(here("scripts", "producing_results", "_functions_for_tm.R"))

seed <- c(123)
nb_topics <- 50


#' batching the data to accelerate the computation (see doc)
#' Run the topic model in background

jobRunScript(here("scripts", "producing_results", "background_scripts", "stm_running_model.R"),
               importEnv = TRUE)

jobRunScript(here("scripts", "producing_results", "background_scripts", "stm_estimate_effect.R"),
                         importEnv = TRUE)

