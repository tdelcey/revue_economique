pacman::p_load(
  "reticulate",
  "reshape",
  "SnowballC",
  "ggnewscale",
  "tidyverse",
  "tidytext",
  "textcat",
  "dplyr",
  'readxl',
  'stringr',
  'stringi',
  'rscopus',
  'here',
  'biblionetwork',
  "networkflow",
  "tidygraph",
  "networkflow",
  'janitor',
  'ggsci',
  'ggraph',
  'ggiraph',
  'gganimate',
  'plotly',
  'av',
  'xtable',
  'text2vec',
  'tm',
  'ggrepel',
  "spacyr",
  "quanteda",
  "reshape2",
  "scico",
  "vite",
  "oaqc",
  "graphlayouts",
  "xml2",
  "XML",
  "jstor",
  "arrow",
  "data.table",
  "stm",
  "broom",
  "patchwork",
  "rvest",
  "KeyboardSimulator",
  "openalexR",
  "flexdashboard",
  "shiny",
  "shinyWidgets",
  "rsconnect",
  "DT",
  "scales",
  "transformr",
  "ragg",
  "shinylive",
  "httpuv",
  "pdftools",
  "tesseract",
  "fst",
  "rdflib",
  "RWDataPlyr",
  "pdftools",
  "future",
  "rstudioapi",
  "ggthemes",
  "huge",
  "igraph",
  "bibliometrix",
  "backbone",
  "fs",
  "stringdist",
  "RSelenium",
  "pheatmap",
  "dendextend",
  "ggdendro",
  "topicmodels",
  "ldatuning"
  )


#functions


if(str_detect(getwd(), "Admin")){
  project_path <- "C:/Users/Admin/MEGA/github/revue_economique"
} else {
  if(str_detect(getwd(), "thomd")) {
    project_path <- "C:/Users/thomd/MEGA/github/revue_economique"
  } else {
    project_path <- "path_"
  }
}


if(str_detect(getwd(), "Admin")){
  data_path <- "C:/Users/Admin/MEGA/data/revue_economique_project"
} else {
  if(str_detect(getwd(), "thomd")) {
    data_path <- "C:/Users/thomd/MEGA/data/revue_economique_project"
  } else {
    data_path <- "path_"
  }
}

if(str_detect(getwd(), "Admin")){
  wos_all <- "C:/Users/Admin/MEGA/data/wos"
} else {
  if(str_detect(getwd(), "th5858de")) {
    wos_all <- "C:/Users/th5858de/MEGA/data/wos"
  } else {
    wos_all <- "path_"
  }
}


wos_data_path <- here(data_path, "raw_source", "wos")
openalex_data_path <- here(data_path, "raw_source", "openalex")
persee_data_path <-  here(data_path, "raw_source", "persee")
econlit_data_path <-  here(data_path, "raw_source", "econlit")
cairn_data_path <-  here(data_path, "raw_source", "cairn")
clean_corpus_path <- here(data_path, "clean_corpus")
exploration_path <-  here(data_path, "exploration")


intermediate_data_path <- here(data_path, "intermediate_data")
grobid_path <- here(data_path, "intermediate_data", "grobid")


figures_path <- here(data_path, "figures")
app_path <- here(project_path, "app")




