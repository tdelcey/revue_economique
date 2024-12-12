source(here::here("scripts","0_paths_and_packages.R"))


# references 
cairn_ref <- read_xlsx(here(cairn_data_path,"RECO_31-01-2024_références_sortantes.xlsx"))
documents_cairn <- readRDS(here(cairn_data_path, "documents_cairn.rds"))

re_filtered_openalex <- readRDS(here(openalex_data_path, "re_filtered_openalex.rds")) 


# citations
cairn_citations <- read_xlsx(here(cairn_data_path,"RECO_31-01-2024_références_entrantes.xlsx"))

