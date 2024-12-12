#' SCRIPT FOR CHOOSING K 

# Load packages and data 
source(here::here("scripts","paths_and_packages.R"))
source(here::here("scripts", "producing_results", "_functions_for_tm.R"))

corpus <- readRDS(here(clean_corpus_path, "re_metadata_1950_2024.rds")) 

# descriptive analysis of document type 

# distribution document


corpus %>%
  mutate(type = ifelse(str_detect(type, "varia|numéro spécial") | type == "", "article", "other")) %>%
  group_by(id) %>% 
  slice(1) %>%
  group_by(type) %>%
  summarise(n = n()) %>%
  # add a col with total number of documents
  mutate(total = sum(n)) %>%
  # add a col with percentage of each group
  mutate(percentage = n/total) %>%
  ggplot(aes(x = type, y = percentage, fill = type)) +
  geom_col() +
  geom_text(aes(label = n), position = position_stack(vjust = 0.5)) +
  theme_light() 


authors <- read_xlsx(here(clean_corpus_path, "re_authors_1950_2024_clean.xlsx")) %>% 
  select(-1) %>% 
  unique %>% 
  rename(institution_type = "Type d'institution",
         field1 = "Discipline 1",
         field2 = "Discipline 2") %>% 
  mutate(field1 = ifelse(str_detect(field1, "^Géographie$"), "Geographie", field1),
         field1 = ifelse(str_detect(field1, "^Ecconomie$"), "Economie", field1))


# descriptive statistics

# number of authors by document 

authors %>%
  group_by(id_document) %>%
  mutate(n_authors = n()) %>%
  group_by(year) %>% 
  summarise(mean_authors = mean(n_authors)) %>% 
  ggplot(aes(x = as.integer(year), y = mean_authors)) +
  geom_line() +
  theme_light() +
  labs(title = "Nombre moyen d'auteurs par document",
       x = "Année",
       y = "Nombre moyen d'auteurs") 
  
# authors institution type  
  

authors %>%
  filter(!is.na(institution_type)) %>%
  group_by(institution_type, year) %>% 
  summarise(n = n()) %>%
  ggplot(aes(x = as.integer(year), y = n, fill = institution_type)) +
  geom_col() +
  theme_light() +
  labs(title = "Auteurs par type d'institution",
       x = "Année",
       y = "Nombre d'auteurs",
       fill = "Type d'institution") +
  scale_fill_brewer(palette = "Set3")

# authors discipline

authors %>%
  filter(!is.na(field1)) %>%
  group_by(field1, year) %>% 
  summarise(n = n()) %>% 
  ungroup %>% 
  mutate(field1 = factor(field1, levels = c(setdiff(unique(field1), "Economie"), "Economie"))) %>% 
  ggplot(aes(x = as.integer(year), y = n, fill = field1)) +
  geom_col() +
  theme_light() +
  labs(title = "Auteurs par discipline",
       x = "Année",
       y = "Nombre d'auteurs",
       fill = "Discipline") +
  scale_fill_brewer(palette = "Set3")

# authors localisation

authors %>%
  filter(!is.na(Localisation)) %>%
  group_by(Localisation, year) %>% 
  summarise(n = n()) %>%
  # percentage of each group by year 
  group_by(year) %>%
  mutate(n = n/sum(n)) %>%
  ggplot(aes(x = as.integer(year), y = n, color = Localisation)) +
  geom_smooth(method = "loess", se = FALSE, linewidth = 1.5) +
  labs(title = "Auteurs par localisation",
       x = "Année",
       y = "Nombre d'auteurs",
       fill = "Localisation") +
  scale_fill_brewer(palette = "Set3") +
  theme_light() 



authors %>%
  filter(!is.na(gender)) %>%
  group_by(gender, year) %>% 
  summarise(n = n()) %>% 
  ungroup %>% 
  ggplot(aes(x = as.integer(year), y = n, fill = gender)) +
  geom_col() +
  theme_light() +
  labs(title = "Auteurs par discipline",
       x = "Année",
       y = "Nombre d'auteurs",
       fill = "Genre") +
  scale_fill_brewer(palette = "Set3") +
  theme_light()
